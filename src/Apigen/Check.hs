{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Check header conventions required by the bindings. This prevents headers
-- from drifting unnoticed.
module Apigen.Check (check) where

import qualified Apigen.Knowledge          as K
import           Apigen.Model              (mappingOf, shownName,
                                            sizeCompanions)
import           Apigen.Namespace          (rootNamespace)
import qualified Apigen.Parser.AST         as T
import           Apigen.Parser.Semantic    (flattenName, getLoc)
import           Apigen.Parser.SymbolTable (Name)
import qualified Apigen.Semantic           as S
import           Apigen.Types              (BitSize (..), BuiltinType (..))
import qualified Data.List                 as List
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (fromMaybe, listToMaybe)
import           Data.Ord                  (Down (..))
import           Data.Set                  (Set)
import qualified Data.Set                  as Set
import           Data.Text                 (Text)
import qualified Data.Text                 as Text
import           Language.Cimple           (Lexeme (..))
import           System.FilePath           (dropExtension, takeFileName)

type Decl = T.Decl (Lexeme Name)

-- | The cross-declaration lookup tables for the check rules.
data Env = Env
    { envFunctions :: Set Text
    , envHandles   :: Set Text
    , envIds       :: Set Text
    , envEnums     :: Map.Map Text [Text]
    , envParams    :: Map.Map Text [Decl]
    , envTakers    :: Map.Map Text Int
    , envArrays    :: Set Text
    , envUnlisted  :: Set Text
    , envAnnotated :: Set FilePath
    }

check :: S.SemanticModel -> T.Model (Lexeme Name) -> [S.SDiagnostic]
check sem model = List.nub $
    [ diagnostic (Just (getLoc fp d)) (nameOf d) problem
    | (d, fp) <- decls, problem <- problems env d
    ]
    ++ [ diagnostic (locationOf n) n problem | (n, problem) <- eventProblems (envFunctions env) sem ]
    ++ [ diagnostic (Just (getLoc fp d)) (nameOf d) problem | (d, fp) <- decls, problem <- integerProblems d ]
    ++ [ diagnostic (Just (getLoc fp d)) (nameOf d) problem | (d, fp) <- decls, problem <- sizeT fp d ++ writtenSizes fp d ++ prefixes fp d ++ nullability env fp d ]
  where
    decls =
        [ (d, T.moduleFile m)
        | m <- T.modelMods model, d <- flatten (T.moduleDecls m)
        , nameOf d `Set.notMember` oldGroupCalls
        ]
    integerProblems = integerTypes decls
    env = Env
        { envFunctions = Set.fromList [ name n | (T.Function _ n _ _ _, _) <- decls ]
        , envHandles   = Set.fromList [ name n | (T.TypeDecl n, _) <- decls ]
        , envIds       = Set.fromList (map S.idCName (S.idTypes sem))
        , envEnums     = Map.fromList [ (name n, [ name v | T.EnumMember v _ <- vs ]) | (T.Enumeration _ n vs, _) <- decls ]
        , envParams    = Map.fromList [ (name n, ps) | (T.Function _ n ps _ _, _) <- decls ]
        , envArrays    = Set.fromList [ name n | (T.ArrayTypeDecl n _, _) <- decls ]
        , envUnlisted  = Set.fromList [ S.enumName e | e <- S.enums sem, S.enumKind e `elem` [S.OpenEnum, S.FlagsEnum] ]
        , envAnnotated = Set.fromList [ fp | (d, fp) <- decls, not (null (nullables d)) ]
        , envTakers    = Map.fromListWith (+)
            [ (cb, 1) | (T.Function _ _ ps _ _, _) <- decls, T.Var ty _ <- ps, Just cb <- [callbackName ty] ]
        }

    flatten = concatMap $ \d -> d : case d of
        T.Namespace _ ms -> flatten ms
        T.ClassDecl _ ms -> flatten ms
        _                -> []

    nameOf d = maybe "" name (declName d)
    locationOf n = listToMaybe [ getLoc fp d | (d, fp) <- decls, nameOf d == n ]
    diagnostic loc n problem = S.SDiagnostic S.Error loc (n <> ": " <> problem)

declName :: Decl -> Maybe (Lexeme Name)
declName = \case
    T.Function _ n _ _ _     -> Just n
    T.CallbackTypeDecl _ n _ _ -> Just n
    T.Enumeration _ n _      -> Just n
    T.Define n _             -> Just n
    _                        -> Nothing

name :: Lexeme Name -> Text
name (L _ _ n) = flattenName n

problems :: Env -> Decl -> [Text]
problems env = \case
    T.Enumeration _ n members ->
        [ p | isErrorEnum (name n), p <- errorEnum members ]
        ++ valueNames (name n) members
        ++ toString env (name n)
    T.Function ret n params _ _ ->
        errorParam params
        ++ toStringParam (envEnums env) (name n) params
        ++ handleFirst (envHandles env) params
        ++ accessor (envHandles env) (name n) params
        ++ registration (name n) params
        ++ lengths params
        ++ outputs env (name n) params
        ++ idParams (envIds env) (name n) params
        ++ notFound env (name n) params
        ++ reason env (name n) ret params
        ++ sizeGetter (envFunctions env) (name n) ret
        ++ constructor (envFunctions env) (name n) ret
    T.CallbackTypeDecl _ n params _ ->
        callbackType params
        ++ lengths params
        ++ idParams (envIds env) (name n) params
        ++ takers (Map.findWithDefault 0 (name n) (envTakers env))
    T.Define n _ -> constant (envFunctions env) (name n)
    _ -> []

-- | The old ToxAV group calls, to be removed (see toxav.h). We skip them in
-- these rules.
oldGroupCalls :: Set Text
oldGroupCalls = Set.fromList
    [ "toxav_add_av_groupchat"
    , "toxav_audio_data_cb"
    , "toxav_group_send_audio"
    , "toxav_groupchat_av_enabled"
    , "toxav_groupchat_disable_av"
    , "toxav_groupchat_enable_av"
    , "toxav_join_av_groupchat"
    ]

isErrorEnum :: Text -> Bool
isErrorEnum = ("_Err_" `Text.isInfixOf`)

-- | Check that the first error enum value is @..._OK@ (0).
errorEnum :: [Decl] -> [Text]
errorEnum = \case
    T.EnumMember first value : _
        | "_OK" `Text.isSuffixOf` name first && maybe True isZero value -> []
    _ -> ["first value of an error enum must be ..._OK (0)"]
  where
    isZero (T.IntVal v) = name v == "0"
    isZero _            = False

-- | Check that enum values start with the full enum name (e.g.
-- @TOX_MESSAGE_TYPE_NORMAL@ in @Tox_Message_Type@). tokstyle lets internal
-- enums drop @_Type@, but public enums must retain it.
valueNames :: Text -> [Decl] -> [Text]
valueNames n members =
    [ "value " <> name v <> " must start with " <> prefix
    | T.EnumMember v _ <- members
    , not (prefix `Text.isPrefixOf` name v)
    ]
  where
    prefix = Text.toUpper n <> "_"

-- | Require @..._to_string@ on closed enums for consistent formatting across
-- bindings. We skip unlisted enums (like @Tox_File_Kind@ or bitflags) because
-- clients can pass values outside the enum definition.
toString :: Env -> Text -> [Text]
toString env n =
    [ "enum is missing " <> f
    | f `Set.notMember` envFunctions env
    , n `Set.notMember` envUnlisted env
    ]
  where
    f = Text.toLower n <> "_to_string"

-- | Check that @tox_connection_to_string@ accepts @Tox_Connection value@.
toStringParam :: Map.Map Text [Text] -> Text -> [Decl] -> [Text]
toStringParam enums n params =
    [ "must take only " <> e <> " value"
    | Just stem <- [Text.stripSuffix "_to_string" n]
    , e <- filter ((== stem) . Text.toLower) (Map.keys enums)
    , not (takesValue e)
    ]
  where
    takesValue e = case params of
        [T.Var ty p] | T.Typename t <- stripNull ty -> name t == e && name p == "value"
        _                                           -> False

-- | Check that the error is the last parameter and is named @error@.
errorParam :: [Decl] -> [Text]
errorParam params =
    [ "error parameter must be last and named error"
    | (i, T.Var ty n) <- zip [1 :: Int ..] params
    , Just t <- [pointee ty], isErrorEnum t
    , i /= length params || name n /= "error"
    ]

-- | Check that any handle parameter appears first (e.g.
-- @tox_self_get_name(tox, ...)@).
handleFirst :: Set Text -> [Decl] -> [Text]
handleFirst handles params = case params of
    first : rest | not (isHandle first), any isHandle rest -> ["handle must be the first parameter"]
    _ -> []
  where
    isHandle (T.Var ty _) = maybe False (`Set.member` handles) (pointee ty)
    isHandle _            = False

-- | Check that getters use a @const@ handle and setters do not.
accessor :: Set Text -> Text -> [Decl] -> [Text]
accessor handles n = \case
    T.Var ty _ : _ | Just h <- pointee ty, h `Set.member` handles ->
        [ "getter must take a const " <> h | "_get_" `Text.isInfixOf` n, not (isConst ty) ]
        ++ [ "setter must take a non-const " <> h | "_set_" `Text.isInfixOf` n, isConst ty ]
    _ -> []
  where
    isConst ty = case stripNull ty of
        T.ConstPointerType _ -> True
        _                    -> False

-- | @tox_callback_friend_message@ expects @tox_friend_message_cb *callback@.
registration :: Text -> [Decl] -> [Text]
registration n params = case Text.breakOn "_callback_" n of
    (prefix, rest) | not (Text.null prefix), Just event <- Text.stripPrefix "_callback_" rest ->
        let cb = prefix <> "_" <> event <> "_cb"
        in [ "callback registration must take " <> cb <> " *callback" | not (any (takes cb) params) ]
    _ -> []
  where
    takes cb (T.Var ty p) = callbackName ty == Just cb && name p == "callback"
    takes _ _             = False

-- | The callback type of a parameter (e.g. @tox_friend_message_cb@ for
-- @tox_friend_message_cb *callback@).
callbackName :: Decl -> Maybe Text
callbackName ty = case stripNull ty of
    T.CallbackType t                                 -> Just (name t)
    T.PointerType t | "_cb" `Text.isSuffixOf` name t -> Just (name t)
    _                                                -> Nothing

-- | Require exactly one setter function per callback type.
takers :: Int -> [Text]
takers n = [ "exactly one function must take this callback type, not " <> Text.pack (show n) | n /= 1 ]

-- | Check that every unsized input array is followed by a length parameter
-- (e.g. @const uint8_t message[], size_t length@ or @message_len@).
lengths :: [Decl] -> [Text]
lengths params =
    [ "array " <> name a <> " must be followed by a length parameter"
    | (T.Var ty a, next) <- zip params (map Just (drop 1 params) ++ [Nothing])
    , isInputArray ty
    , not (maybe False isLength next)
    ]
  where
    isInputArray ty = case stripNull ty of
        T.ConstArrayType _ -> True
        _                  -> False

-- | Check that variable-length output arrays specify a buffer size, either as a
-- following length parameter or via a companion size function like
-- @tox_self_get_name_size@ for @tox_self_get_name@ (@tox_events_bytes_size@ for
-- @tox_events_get_bytes@).
--
-- The size function must match the main function parameters (minus the output
-- array, length, and error) because bindings pass the same arguments to both
-- calls.
outputs :: Env -> Text -> [Decl] -> [Text]
outputs env n params = concat
    [ case filter (`Map.member` envParams env) sizeFunctions of
        [] -> [ "array " <> name a <> " needs a following length parameter or " <> n <> "_size"
              | not sized ]
        s : _ ->
            [ "parameters other than " <> name a <> " must match " <> s
            | Just ps <- [Map.lookup s (envParams env)]
            , arguments ps /= arguments [ p | p <- params, not (isArray a p), not (sized && Just p == next) ]
            ]
    | (T.Var ty a, next) <- zip params (map Just (drop 1 params) ++ [Nothing])
    , isOutputArray ty
    , let sized = maybe False isLength next
    ]
  where
    isArray a = \case
        T.Var _ p -> name p == name a
        _         -> False
    arguments ps = [ (fmap name (stripNull ty), name p) | T.Var ty p <- ps, not (isErrorVar ty) ]
    isErrorVar = maybe False isErrorEnum . pointee
    sizeFunctions = (n <> "_size") : [ Text.replace "_get_" "_" n <> "_size" | "_get_" `Text.isInfixOf` n ]

-- | Whether a type is an unsized output array.
isOutputArray :: Decl -> Bool
isOutputArray ty = case stripNull ty of
    T.ArrayType _ -> True
    _             -> False

-- | The legacy headers exempt from new-header rules until an ABI break.
oldHeaders :: [FilePath]
oldHeaders = ["tox.h", "tox_options.h", "toxav.h", "toxencryptsave.h"]

-- | Require a size parameter after output arrays in new headers because a
-- separate @..._size@ query can become stale before the call (e.g. if the
-- client does not lock around Tox).
writtenSizes :: FilePath -> Decl -> [Text]
writtenSizes file = \case
    T.Function _ _ params _ _ | takeFileName file `notElem` oldHeaders ->
        [ "output array " <> name a <> " must be followed by a size parameter"
        | (T.Var ty a, next) <- zip params (map Just (drop 1 params) ++ [Nothing])
        , isOutputArray ty
        , not (maybe False isLength next)
        ]
    _ -> []

-- | Whether a parameter is a length for the preceding array (e.g.
-- @message[], size_t length@ or @message_len@).
isLength :: Decl -> Bool
isLength = \case
    T.Var ty n -> isInteger ty && any (`Text.isSuffixOf` name n) ["length", "size", "_len"]
    _          -> False
  where
    isInteger ty = case stripNull ty of
        T.BuiltinType (UInt _) -> True
        T.BuiltinType (SInt _) -> True
        T.BuiltinType SizeT    -> True
        _                      -> False

-- | @X_get_Y_size@ returns the size of the output of @X_get_Y@.
sizeGetter :: Set Text -> Text -> Decl -> [Text]
sizeGetter functions n ret = case Text.stripSuffix "_size" n of
    Just getter | "_get_" `Text.isInfixOf` getter, isSizeT ret, getter `Set.notMember` functions ->
        ["size getter is missing matching getter " <> getter]
    _ -> []
  where
    isSizeT t = case stripNull t of
        T.BuiltinType SizeT -> True
        _                   -> False

-- | Check that every @X_new@ constructor has a matching @X_kill@ or @X_free@.
constructor :: Set Text -> Text -> Decl -> [Text]
constructor functions n ret = case (Text.stripSuffix "_new" n, pointee ret) of
    (Just prefix, Just _) | not (any (`Set.member` functions) [prefix <> "_kill", prefix <> "_free"]) ->
        ["constructor is missing destructor " <> prefix <> "_kill or " <> prefix <> "_free"]
    _ -> []

-- | Check that the last callback parameter is user data. Callback names end in
-- @_cb@ because cimple requires that for function types.
callbackType :: [Decl] -> [Text]
callbackType params =
    [ "last callback parameter must be void *user_data" | not (lastIsUserData params) ]
  where
    lastIsUserData ps = case reverse ps of
        T.Var ty n : _ | T.BuiltinType VoidPtr <- stripNull ty -> name n == "user_data"
        _                                                      -> False

-- | Check that ID parameter names match the type with an optional prefix (e.g.
-- @Tox_Friend_Number friend_number@ or
-- @Tox_Group_Peer_Number source_peer_number@).
idParams :: Set Text -> Text -> [Decl] -> [Text]
idParams ids fn params =
    [ t <> " parameter name must end in " <> want
    | T.Var ty n <- params
    , T.Typename tn <- [stripNull ty]
    , let t = name tn
    , t `Set.member` ids
    , let want = Text.toLower (Text.intercalate "_" (lastTwo (Text.splitOn "_" t)))
    , not (want `Text.isSuffixOf` name n)
    , (fn, name n) `notElem` exceptions
    ]
  where
    lastTwo ws = drop (length ws - 2) ws

    -- Skip these because they match existing event getters (TODO in tox.h).
    exceptions =
        [ (cb, "peer_id")
        | cb <- [ "tox_group_peer_name_cb", "tox_group_peer_status_cb", "tox_group_topic_cb"
                , "tox_group_message_cb", "tox_group_private_message_cb", "tox_group_custom_packet_cb"
                , "tox_group_custom_private_packet_cb", "tox_group_peer_join_cb", "tox_group_peer_exit_cb" ]
        ]
        ++ [ ("tox_group_moderation_cb", "source_peer_id"), ("tox_group_moderation_cb", "target_peer_id") ]

-- | Check that a given parameter name uses the same integer type across all
-- headers (for example, if a peer limit is 16 bits in one function, it should
-- be 16 bits everywhere). We treat @size_t@ as @uint32_t@ because new headers
-- use @uint32_t@ instead.
integerTypes :: [(Decl, FilePath)] -> Decl -> [Text]
integerTypes decls = \d ->
    [ "parameter " <> p <> " is " <> have <> ", but " <> want <> " in " <> example
    | (p, have) <- integerParams d
    , Just uses <- [Map.lookup p usesOf]
    , let (want, example) = mostCommon uses
    , sameAs have /= sameAs want
    ]
  where
    -- Map parameter names to types and declaring functions.
    usesOf = Map.fromListWith (Map.unionWith (flip (++)))
        [ (p, Map.singleton (sameAs t) [(t, maybe "" name (declName decl))])
        | (decl, _) <- decls, (p, t) <- integerParams decl
        ]
    mostCommon uses = case List.sortOn (Down . length . snd) (Map.toList uses) of
        (_, (t, f) : _) : _ -> (t, f)
        _                   -> ("", "")
    sameAs t = if t == "size_t" then "uint32_t" else t

-- | Collect integer parameter names and C types, skipping known legacy
-- mismatches that we can't change yet.
integerParams :: Decl -> [(Text, Text)]
integerParams d =
    [ (name p, t)
    | T.Var ty p <- params
    , Just t <- [integer ty]
    , (fn, name p) `notElem` exceptions
    ]
  where
    fn = maybe "" name (declName d)
    params = case d of
        T.Function _ _ ps _ _       -> ps
        T.CallbackTypeDecl _ _ ps _ -> ps
        _                           -> []

    integer ty = case stripNull ty of
        T.BuiltinType (UInt b) -> Just ("uint" <> bits b <> "_t")
        T.BuiltinType (SInt b) -> Just ("int" <> bits b <> "_t")
        T.BuiltinType SizeT    -> Just "size_t"
        _                      -> Nothing
    bits = \case
        B8  -> "8"
        B16 -> "16"
        B32 -> "32"
        B64 -> "64"

    -- In the ABI until 0.3.0. Each has a TODO in its header.
    exceptions =
        [ ("tox_group_peer_limit_cb", "peer_limit")
        ]

-- | A function taking an ID must be able to report that it doesn't exist,
-- because IDs go stale when a friend is deleted or a peer leaves. The error
-- enum has @..._FRIEND_NOT_FOUND@ for a friend number, or @..._NOT_FOUND@ if
-- the error is about files and the ID is a file number.
notFound :: Env -> Text -> [Decl] -> [Text]
notFound env n params
    | "_exists" `Text.isSuffixOf` n = []
    | otherwise =
        [ problem
        | T.Var ty p <- params
        , T.Typename t <- [stripNull ty]
        , name t `Set.member` envIds env
        , (n, name p) `notElem` exceptions
        , problem <- case errorOf params of
            Nothing -> [ "takes " <> name p <> ", so it needs an error parameter to report that it doesn't exist" ]
            Just e  -> [ e <> " must have a not-found value for " <> name p | not (canSay e (name t)) ]
        ]
  where
    canSay e t = any (says e t) (Map.findWithDefault [] e (envEnums env))
    says e t member = case Text.stripPrefix (Text.toUpper e <> "_") member of
        Just "NOT_FOUND" -> any (`elem` Text.splitOn "_" e) (idWords t)
        Just v           -> any (\w -> (Text.toUpper w <> "_NOT_FOUND") `Text.isSuffixOf` v) (take 1 (reverse (idWords t)))
        Nothing          -> False
    -- @Tox_Conference_Peer_Number@: Conference, Peer.
    idWords = drop 1 . reverse . drop 1 . reverse . Text.splitOn "_"

    -- Legacy conference API remains in the ABI until 0.3.0. All entries have
    -- header TODOs.
    exceptions =
        [ ("tox_conference_get_id", "conference_number")
        , ("tox_conference_invite", "friend_number")
        ]

-- | Check that functions writing to a buffer return an error reason rather
-- than just a bool. If a function can't fail, it should return void.
reason :: Env -> Text -> Decl -> [Decl] -> [Text]
reason env n ret params =
    [ "returns bool and writes " <> name a <> ", so it needs an error parameter to report why it failed"
    | isBool ret
    , not (any isError params)
    , T.Var _ a : _ <- [filter writes params]
    , n `notElem` exceptions
    ]
  where
    isBool t = case stripNull t of
        T.BuiltinType Bool -> True
        _                  -> False
    isError = \case
        T.Var ty _ -> maybe False isErrorEnum (pointee ty)
        _          -> False
    writes = \case
        T.Var ty _ -> case dropNullable ty of
            T.ArrayType _                       -> True
            T.SizedArrayType (T.ConstType _) _ -> False
            T.SizedArrayType _ _                -> True
            T.Typename t                        -> name t `Set.member` envArrays env
            _                                   -> False
        _ -> False
    dropNullable = \case
        T.NullableType t -> dropNullable t
        t                -> t

    -- In the ABI until 0.3.0. Each has a TODO in its header.
    exceptions =
        [ "tox_conference_get_id"
        , "tox_hash"
        ]

-- | Check that declarations use the header filename as prefix (e.g.
-- @tox_options_new@, @TOX_OPTIONS_*@, and @Tox_Err_Options_*@ in
-- @tox_options.h@). A @_private.h@ header shares the base prefix. We skip type
-- declarations because headers can redeclare types from other headers, and we
-- check functions using those types instead.
prefixes :: FilePath -> Decl -> [Text]
prefixes file d =
    [ what <> " must start with " <> own <> ", like the rest of " <> Text.pack (takeFileName file)
    | header `notElem` ["toxencryptsave"]
    , (what, n) <- names
    , not (any (`starts` Text.toLower n) allowed)
    ]
  where
    header = Text.pack (dropExtension (takeFileName file))
    own = fromMaybe header (Text.stripSuffix "_private" header)
    allowed = own : errors ++ Map.findWithDefault [] header exceptions
    errors = case Text.breakOn "_" own of
        (root, rest) | not (Text.null rest) -> [root <> "_err" <> rest]
        _                                   -> []
    starts p n = n == p || (p <> "_") `Text.isPrefixOf` n

    names = case d of
        T.Function _ n _ _ _     -> [("name", name n)]
        T.CallbackTypeDecl _ n _ _ -> [("name", name n)]
        T.Enumeration _ n vs     -> ("name", name n) : [ ("value " <> name v, name v) | T.EnumMember v _ <- vs ]
        T.Define n _             -> [("name", name n)]
        _                        -> []

    -- In the ABI until 0.3.0 with header TODOs. We skip toxencryptsave.h
    -- because it has no consistent prefix (tox_pass_* and tox_get_salt).
    exceptions = Map.fromList
        [ ("tox_options", ["tox_proxy_type", "tox_savedata_type", "tox_log_cb"])
        ]

-- | Check that callback buffer parameters paired with a length are @_Nullable@,
-- because events pass NULL for empty buffers.
--
-- If an error enum includes a @..._NULL@ value, pointer parameters must be
-- marked @_Nullable@ as well (marking them @_Nonnull@ would turn a documented
-- error return into a crash).
--
-- We skip unannotated headers because the parser cannot distinguish @_Nonnull@
-- from missing annotations.
nullability :: Env -> FilePath -> Decl -> [Text]
nullability env file = \case
    T.CallbackTypeDecl _ n params nulls | file `Set.member` envAnnotated env ->
        [ name p <> " is _Nonnull, but events pass NULL when the length is 0"
        | (T.Var ty p, next) <- zip params (drop 1 params)
        , isBuffer ty, isLength next
        , name p `notElem` map name nulls
        , (name n, name p) `notElem` neverEmpty
        ]
    T.Function _ n params _ nulls | file `Set.member` envAnnotated env, Just e <- errorOf params
                                  , value : _ <- filter ("_NULL" `Text.isSuffixOf`) (Map.findWithDefault [] e (envEnums env)) ->
        [ name p <> " is _Nonnull, but " <> value <> " documents passing NULL"
        | T.Var ty p <- params
        , pointer env (name n) ty
        , name p `notElem` map name nulls
        ]
    _ -> []
  where
    -- Skip buffers that are never empty and never receive NULL from events.
    neverEmpty =
        [ ("tox_conference_invite_cb", "cookie")  -- the invite packet has a fixed size
        ]

-- | True for pointer parameters other than the error output or owning handle (a
-- NULL handle is undefined behaviour, not a @_NULL@ error).
pointer :: Env -> Text -> Decl -> Bool
pointer env fn ty
    | Just t <- pointee ty, isErrorEnum t || owns t = False
    | otherwise = isBuffer ty || isSized ty || isString ty
  where
    owns h = h `Set.member` envHandles env && (Text.toLower h <> "_") `Text.isPrefixOf` fn
    isSized d = case stripNull d of
        T.SizedArrayType _ _ -> True
        T.Typename t         -> name t `Set.member` envArrays env
        _                    -> False
    isString d = stripNull d == T.BuiltinType String

isBuffer :: Decl -> Bool
isBuffer ty = case stripNull ty of
    T.ArrayType _        -> True
    T.ConstArrayType _   -> True
    T.PointerType _      -> True
    T.ConstPointerType _ -> True
    _                    -> False

-- | The parameters marked @_Nullable@.
nullables :: Decl -> [Lexeme Name]
nullables = \case
    T.Function _ _ _ _ ns       -> ns
    T.CallbackTypeDecl _ _ _ ns -> ns
    _                           -> []

-- | Reject @size_t@ in new headers because its width varies by platform; use
-- @uint32_t@ instead.
sizeT :: FilePath -> Decl -> [Text]
sizeT file d =
    [ "size_t is platform-dependent; use uint32_t"
    | takeFileName file `notElem` oldHeaders
    , any isSizeT types
    ]
  where
    types = case d of
        T.Function ret _ ps _ _       -> ret : [ ty | T.Var ty _ <- ps ]
        T.CallbackTypeDecl ret _ ps _ -> ret : [ ty | T.Var ty _ <- ps ]
        _                             -> []
    isSizeT ty = case stripNull ty of
        T.BuiltinType SizeT -> True
        _                   -> False

-- | Bindings that can't read macros call @tox_public_key_size()@ for
-- @TOX_PUBLIC_KEY_SIZE@.
constant :: Set Text -> Text -> [Text]
constant functions n =
    [ "constant is missing matching function " <> Text.toLower n
    | Text.toLower n `Set.notMember` functions
    ]

-- | Check that every event matches a callback with the same fields, because
-- bindings convert between them. Also check that registration groups like
-- @tox_callback_*@ and @tox_dispatch_callback_*@ cover all events defined in
-- the checked headers.
eventProblems :: Set Text -> S.SemanticModel -> [(Text, Text)]
eventProblems functions sem = maybe [] (\v -> concatMap member (S.variantMembers v) ++ eventless) (K.eventsVariant sem)
  where
    -- Require @friend_message@ for @tox_callback_friend_message@ in the events
    -- API.
    eventless =
        [ (f, "callback is missing matching event " <> e)
        | f <- Set.toList functions
        , Just e <- [Text.stripPrefix (rootNamespace sem <> "_callback_") f]
        , e `notElem` events
        ]

    events = maybe [] (map (Text.toLower . S.memberName) . S.variantMembers) (K.eventsVariant sem)
    registrations = List.nub
        [ prefix
        | f <- Set.toList functions, e <- events
        , Just prefix <- [Text.stripSuffix ("_callback_" <> e) f]
        ]

    member m = registered ++ case K.rootEvent sem event of
        Just e
            | fields /= map S.paramName (S.eventParams e) ->
                [ (S.cCallback e, "parameters must match event fields: " <> Text.intercalate ", " fields) ]
            | otherwise -> []
        Nothing
            | cb `notElem` callbacks -> [ (S.memberGetter m, "event is missing matching callback " <> cb) ]
            | otherwise -> []
      where
        event = Text.toLower (S.memberName m)
        cb = rootNamespace sem <> "_" <> event <> "_cb"
        registered =
            [ (S.memberGetter m, "event is missing registration function " <> r)
            | cb `elem` map S.cbCName (S.callbacks sem)
            , prefix <- registrations
            , let r = prefix <> "_callback_" <> event
            , r `Set.notMember` functions
            ]
        fields = maybe [] eventFields (List.find ((== S.memberType m) . S.resourceName) (S.resources sem))
            List.\\ keys
        -- Callbacks don't get keys.
        keys =
            [ k
            | Just r <- [List.find ((== S.memberType m) . S.resourceName) (S.resources sem)]
            , Just e <- [K.rootEvent sem event]
            , p <- S.eventParams e
            , Just g <- [K.eventKey sem r p]
            , Just k <- [Text.stripPrefix (S.cPrefix r <> "get_") (S.methodName g)]
            ]

    callbacks = map S.cbCName (S.callbacks sem ++ S.contextCallbacks (S.context sem))

    eventFields r =
        [ f
        | meth <- S.methods r
        , let c = S.cFunctionName (mappingOf sem r meth)
        , c `notElem` sizeCompanions sem
        , Just f <- [Text.stripPrefix "get_" =<< Text.stripPrefix (S.cPrefix r) (shownName sem r meth)]
        ]

-- | The error enum of a function (e.g. @Tox_Err_Bootstrap@ for
-- @Tox_Err_Bootstrap *error@).
errorOf :: [Decl] -> Maybe Text
errorOf params = listToMaybe [ e | T.Var ty p <- params, name p == "error", Just e <- [pointee ty], isErrorEnum e ]

-- | The pointee type of a pointer (e.g. @Tox_Err_Bootstrap@ for
-- @Tox_Err_Bootstrap *@).
pointee :: Decl -> Maybe Text
pointee ty = case stripNull ty of
    T.PointerType t      -> Just (name t)
    T.ConstPointerType t -> Just (name t)
    _                    -> Nothing

stripNull :: Decl -> Decl
stripNull = \case
    T.NullableType t -> stripNull t
    T.ConstType t    -> stripNull t
    t                -> t
