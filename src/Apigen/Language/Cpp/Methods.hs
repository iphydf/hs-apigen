{-# LANGUAGE OverloadedStrings #-}
-- | C++ classes for the root and secondary library handles, generating one
-- method per C function.
module Apigen.Language.Cpp.Methods
    ( Method (..)
    , rootMethods
    , libraryMethods
    , cErrorEnum
    , rootHeader
    , rootSource
    , libraryHeader
    , librarySource
    ) where

import           Apigen.Inference          (resolvePathTarget)
import qualified Apigen.Knowledge          as K
import           Apigen.Language.Cpp.Lib
import           Apigen.Language.Cpp.Names
import           Apigen.Language.Cpp.Text
import           Apigen.Language.Cpp.Types
import           Apigen.Lowering           (LowArg (..), Lowered (..),
                                            SizeCheck (..), lowerMapping)
import           Apigen.Model
import           Apigen.Namespace          (namespaces, resourceNamespace,
                                            rootNamespace)
import           Apigen.Semantic
import           Apigen.SizeExpr           (SizeExpr)
import           Apigen.Types              (Constness (..))
import           Data.List                 (find, sortOn)
import           Data.Maybe                (fromMaybe, isNothing)
import           Data.Text                 (Text)
import qualified Data.Text                 as Text

data Param = Param
    { paramVar :: Text
    , paramCpp :: CppType
    } deriving (Show, Eq)

data Method = Method
    { methodVar    :: Text          -- ^ @friend_get_name@
    , methodCName  :: Text
    , methodArgs   :: [Param]
    , methodValue  :: CppType       -- ^ Return value type, or 'TVoid' for none
    , methodError  :: Maybe Text    -- ^ Error enum, if C has one
    , methodConst  :: Bool          -- ^ Whether C takes a const handle
    , methodChecks :: [Text]        -- ^ Before taking the handle
    , methodBody   :: [Text]        -- ^ After taking the handle
    } deriving (Show, Eq)

-- | A C++ class wrapping a single C handle and selected resource methods.
data Class = Class
    { classResources :: [SResource]
    , classLibrary   :: Text  -- ^ Function prefix word (e.g. @tox@)
    , classHandle    :: Text  -- ^ Expression for the handle (e.g. @use.tox()@)
    }

-- | Get root and child resource methods in the root library. Other libraries
-- (e.g. toxav) belong in separate classes.
rootMethods :: SemanticModel -> [Method]
rootMethods model = classMethods model $
    Class (rootMembers model) (rootNamespace model) ("use." <> rootVar (lib model) <> "()")

-- | Get secondary library handle methods (e.g. toxav) if present.
libraryMethods :: SemanticModel -> [Method]
libraryMethods model = case K.handlesOfKind model LibraryHandle of
    res : _ | Just ns <- resourceNamespace (namespaces model) res ->
        classMethods model (Class [res] ns ("use." <> avVar (lib model) <> "()"))
    _ -> []

classMethods :: SemanticModel -> Class -> [Method]
classMethods model cls =
    [ c | (r, m) <- allMethods model
        , resourceName r `elem` map resourceName (classResources cls)
        , methodRole m `notElem` [StaticRole, Destructor, RegistrarRole, IterateRole]
        , let mapping = mappingOf model r m
              fn = cFunctionName mapping
        , take 1 (words' fn) == [classLibrary cls]
        , not (K.isLoopFunction model fn)
        , not (isSizeCompanion model fn)
        , isNothing (K.failureReturn model fn)
        , Just c <- [method model (classHandle cls) r m mapping] ]

cErrorEnum :: SemanticModel -> Text -> Maybe (Text, Text)
cErrorEnum model e = do
    enum <- findEnum model e
    ok <- lookup "OK" [ (enumMemberName mem, enumMemberCName mem) | mem <- enumMembers enum ]
    return (enumName enum, ok)

data Arg = Arg
    { argParams :: [Param]
    , argExprs  :: [Text]                 -- ^ C arguments, one per covered 'LowArg'
    , argSize   :: Maybe (Text, SizeExpr) -- ^ Span name and the size C reads from it
    }

-- | An argument without a size to check.
arg :: [Param] -> [Text] -> Arg
arg ps es = Arg ps es Nothing

method :: SemanticModel -> Text -> SResource -> SMethod -> CFunctionMapping -> Maybe Method
method model handle res m mapping = do
    let fn = cFunctionName mapping
        params = cSemParams mapping
        lowered = lowerMapping model mapping
        grouped = group (zip (cArgNames mapping) (lowArgs lowered))
        var = unwords' (functionWords (namespaces model) (shownName model res m))
    args <- mapM (argOf model res fn handle params) grouped
    out <- outputOf model m mapping
    let cArgs = concatMap argExprs args
        value = outType out
        err = enumCppName model <$> methodErrorType m
        -- Cast another argument to size_t to avoid product overflow or return a
        -- constant.
        sizeVar v = case [ e | ([(n, LowInput _ _)], Arg _ (e : _) _) <- zip grouped args, n == v ] of
            e : _ -> "size_t{" <> e <> "}"
            []    -> v
        checks = concat [ check var n size sizeVar | Arg _ _ (Just (n, size)) <- args ]
    body <- bodyOf model m mapping (returnType value err) cArgs out
    return Method
        { methodVar    = var
        , methodCName  = fn
        , methodArgs   = concatMap argParams args
        , methodValue  = value
        , methodError  = err
        , methodConst  = isConst (lowArgs lowered)
        , methodChecks = checks
        , methodBody   = body
        }
  where
    isConst srcs = case [ c | src <- srcs, Just c <- [handleConstness src] ] of
        c : _ -> c == ConstThis
        []    -> False
    handleConstness src = case src of
        LowThis c     -> Just c
        LowObject _ c -> Just c
        _             -> Nothing

-- | Stop the program if C would read past the end of a span.
check :: Text -> Text -> SizeExpr -> (Text -> Text) -> [Text]
check var n size sizeVar = braced ("if (" <> n <> ".size() < " <> sizeExpr sizeVar size <> ")")
    [ "detail::panic(\"" <> var <> ": " <> n <> " is shorter than " <> sizeExpr id size <> "\");" ]

-- | Return @Result<T, E>@ if C has an error, or the value type alone.
returnType :: CppType -> Maybe Text -> Text
returnType value err = case err of
    Just e  -> "Result<" <> render value <> ", " <> e <> ">"
    Nothing -> render value

-- | Group C arguments per C++ parameter: a byte buffer with length or a single
-- argument.
group :: [(Text, LowArg)] -> [[(Text, LowArg)]]
group args = case args of
    []                                                -> []
    (a@(_, LowInput _ _) : b@(_, LowLength _) : rest) -> [a, b] : group rest
    (a : rest)                                        -> [a] : group rest

argOf :: SemanticModel -> SResource -> Text -> Text -> [SParameter] -> [(Text, LowArg)] -> Maybe Arg
argOf model res fn handle params grouped = case grouped of
    [(_, LowThis _)] -> Just (arg [] [handle])
    [(_, LowObject _ _)] -> Just (arg [] [handle])
    [(n, LowId i)] -> do
        idTy <- idModel model (resolvePathTarget (resources model) res i)
        Just (arg [Param n (TId (idTypeName (idName idTy)))] [n <> ".value"])
    [(n, LowInput i sizeCheck)] -> do
        p : _ <- Just (drop i params)
        a <- semanticArg model fn n p
        sized n sizeCheck a
    [(n, LowInput _ _), (_, LowLength _)] ->
        Just (arg [Param n TBytes] [n <> ".data()", n <> ".size()"])
    -- Derive a count from array size (e.g. @sample_count@ from @pcm@).
    [(_, LowCount _ a per)] -> do
        arr : _ <- Just (drop a params)
        perParam : _ <- Just (drop per params)
        perArg <- semanticArg model fn (paramName perParam) perParam
        perValue : _ <- Just (argExprs perArg)
        Just (arg [] ["c::count_of(" <> paramName arr <> ", " <> perValue <> ")"])
    [(_, LowError)] -> Just (arg [] ["&err"])
    [(n, LowOutput _)] -> Just (arg [] [n <> "Ptr"])  -- 'bodyOf' fills it in
    [(_, LowConstant v)] -> Just (arg [] [Text.pack (show v)])
    _ -> Nothing

-- | Check a span against the size C reads from it. Spans of unknown size are
-- rejected.
sized :: Text -> SizeCheck -> Arg -> Maybe Arg
sized n sizeCheck a = case (map paramCpp (argParams a), sizeCheck) of
    ([t], _) | not (isSpan t) -> Just a
    (_, GivesCount)           -> Just a
    (_, SizedBy size)         -> Just a { argSize = Just (n, size) }
    (_, ConstantSize size _)  -> Just a { argSize = Just (n, size) }
    (_, Unsized)              -> Nothing
  where
    isSpan t = case t of
        TSpan _ -> True
        TBytes  -> True
        _       -> False

semanticArg :: SemanticModel -> Text -> Text -> SParameter -> Maybe Arg
semanticArg model fn n p
    | Just e <- K.enumParam model (fn, n) =
        Just (arg [Param n (TEnum (enumCppName model e))] ["static_cast<uint32_t>(" <> n <> ")"])
    | otherwise = case paramType p of
        SBool -> plain TBool
        SInt k -> plain (TInt k)
        SUInt k -> plain (TUInt k)
        SSizeT -> plain TSize
        SString
            | paramNullable p -> Just (arg [Param n (TOptional TString)] [n <> " ? " <> n <> "->c_str() : nullptr"])
            | otherwise       -> Just (arg [Param n TString] [n <> ".c_str()"])
        SEnum e -> do
            enum <- findEnum model e
            Just (arg [Param n (TEnum (enumCppName model e))] ["static_cast<" <> enumName enum <> ">(" <> n <> ")"])
        SResourceId _ -> do
            ty <- typeOf model (paramType p)
            Just (arg [Param n ty] [n <> ".value"])
        SScalar _ _ -> do
            ty <- typeOf model (paramType p)
            Just (arg [Param n ty] [n <> ".value"])
        SFixedBytes size _
            | Just a <- arrayTypeOf model size ->
                if paramNullable p
                    then Just (arg [Param n (TOptional (TArray (arrayTypeName a)))]
                                   [n <> " ? " <> n <> "->data.data() : nullptr"])
                    else Just (arg [Param n (TArray (arrayTypeName a))] [n <> ".data.data()"])
            | not (paramNullable p) -> Just (arg [Param n TBytes] [n <> ".data()"])
        SFixedList e _ _ | not (paramNullable p) -> do
            ty <- typeOf model e
            Just (arg [Param n (TSpan ty)] [n <> ".data()"])
        _ -> Nothing
  where
    plain t = Just (arg [Param n t] [n])

data Output
    = OutValue CppType           -- ^ Return value
    | OutNone                    -- ^ Nothing, or a bool indicating success
    | OutArray CppType Text Bool -- ^ Fixed-size buffer name, and whether the C bool indicates presence
    | OutSized CppType Text Text -- ^ Buffer name and the companion function returning its size

outType :: Output -> CppType
outType o = case o of
    OutValue t        -> t
    OutNone           -> TVoid
    OutArray t _ True -> TOptional t
    OutArray t _ _    -> t
    OutSized t _ _    -> t

outputOf :: SemanticModel -> SMethod -> CFunctionMapping -> Maybe Output
outputOf model m mapping
    | [n] <- [ n | (n, LowOutput _) <- zip (cArgNames mapping) (lowArgs (lowerMapping model mapping)) ] =
        case (output m, cSizeFunctionName mapping) of
            (SFixedBytes size _, _) | Just a <- arrayTypeOf model size ->
                Just (OutArray (TArray (arrayTypeName a)) n
                               (cReturnType mapping == SBool && isNothing (methodErrorType m)))
            (SBytes, Just sizeFn) | K.isSecretBytes (cFunctionName mapping) -> Just (OutSized TSecretBytes n sizeFn)
            (t, Just sizeFn) -> (\ct -> OutSized ct n sizeFn) <$> typeOf model t
            _ -> Nothing
    | methodResultStrategy m == IgnoreReturn = Just OutNone
    | output m == SVoid = Just OutNone
    | otherwise = OutValue <$> typeOf model (output m)

bodyOf :: SemanticModel -> SMethod -> CFunctionMapping -> Text -> [Text] -> Output -> Maybe [Text]
bodyOf model m mapping resultTy cArgs out = do
    errDecl <- case methodErrorType m of
        Nothing -> Just Nothing
        Just e  -> Just <$> cErrorEnum model e
    let fn = cFunctionName mapping
        call extra = fn <> "(" <> Text.intercalate ", " (map (fill extra) cArgs) <> ")"
        fill extra a = fromMaybe a (lookup a extra)
        declErr = [ cTy <> " err = " <> ok <> ";" | Just (cTy, ok) <- [errDecl] ]
        -- Return value or C error.
        ret value = case errDecl of
            Just (_, ok) -> ["return c::result<" <> resultTy <> ">(err, " <> ok <> maybe "" (", " <>) value <> ");"]
            Nothing      -> [ "return " <> v <> ";" | Just v <- [value] ]
    case out of
        OutNone -> Just $ declErr ++ [call [] <> ";"] ++ ret Nothing
        OutValue t -> Just $ declErr ++
            [ "const auto value = " <> call [] <> ";" ]
            ++ ret (Just (fromC t "value"))
        OutArray t n present -> Just $ declErr ++
            if present
                then [ render (unOpt t) <> " " <> local <> "{};"
                     , "const bool present = " <> call [(n <> "Ptr", local <> ".data.data()")] <> ";"
                     ] ++ ret (Just ("present ? std::optional{" <> local <> "} : std::nullopt"))
                else [ render t <> " " <> local <> "{};"
                     , call [(n <> "Ptr", local <> ".data.data()")] <> ";"
                     ] ++ ret (Just local)
          where
            -- Name the local from the type because @id@ clashes with methods.
            local = unwords' (words' (Text.concatMap snake (render (unOpt t))))
            snake ch = if ch >= 'A' && ch <= 'Z' then Text.pack ['_', ch] else Text.singleton ch
        OutSized t n sizeFn -> do
            (sizeRes, sizeMethod) <- find' sizeFn
            let sizeMapping = mappingOf model sizeRes sizeMethod
                sizeArgs = [ a | (a, src) <- zip cArgs (lowArgs (lowerMapping model mapping)), keep src ]
                keep src = case src of
                    LowOutput _ -> False
                    LowError    -> sizeTakesError
                    _           -> True
                sizeTakesError = LowError `elem` lowArgs (lowerMapping model sizeMapping)
                sizeCall = sizeFn <> "(" <> Text.intercalate ", " sizeArgs <> ")"
                (raw, value) = case t of
                    TVector (TId idTy) -> ("std::vector<uint32_t>", "c::ids<" <> idTy <> ">(" <> n <> ")")
                    -- C++ moves a local variable automatically on a direct
                    -- return, but we need @std::move@ when wrapping it in a
                    -- Result.
                    _ | isNothing errDecl -> (render t, n)
                      | otherwise         -> (render t, "std::move(" <> n <> ")")
                fetch = call [(n <> "Ptr", n <> ".data()")] <> ";"
            Just $ declErr
                ++ (case errDecl of
                        -- C returns SIZE_MAX on error, so we allocate nothing
                        -- then. Empty vector data is NULL and C may reject NULL
                        -- as an error, so we skip the fetch for empty values.
                        Just (_, ok) | sizeTakesError ->
                            [ "const size_t " <> n <> "_size = " <> sizeCall <> ";"
                            , raw <> " " <> n <> "(err == " <> ok <> " ? " <> n <> "_size : 0);"
                            , "if (err == " <> ok <> " && " <> n <> "_size != 0) {", "    " <> fetch, "}" ]
                        _ -> [raw <> " " <> n <> "(" <> sizeCall <> ");", fetch])
                ++ ret (Just value)
  where
    unOpt (TOptional t) = t
    unOpt t             = t
    find' fn = case [ (r, sm) | (r, sm) <- allMethods model, cFunctionName (mappingOf model r sm) == fn ] of
        x : _ -> Just x
        []    -> Nothing

-- | Format a method parameter: pass bytes and arrays by view or reference and
-- numbers or IDs by value.
paramDecl :: Param -> Text
paramDecl (Param n t) = case t of
    TBytes      -> "std::span<const uint8_t> " <> n
    TString     -> "const std::string& " <> n
    TArray a    -> "const " <> a <> "& " <> n
    TOptional _ -> "const " <> render t <> "& " <> n
    _           -> render t <> " " <> n

signature :: Text -> Method -> Text
signature scope mt =
    returnType (methodValue mt) (methodError mt) <> " " <> scope <> methodVar mt
    <> "(" <> Text.intercalate ", " (map paramDecl (methodArgs mt)) <> ")"
    <> (if methodConst mt then " const" else "")

-- | Method declarations sorted by name.
methodDeclarations :: (Text -> Maybe Text) -> [Method] -> [Text]
methodDeclarations doc ms =
    concat [ docBlock (("@brief " <>) . summary <$> doc (methodCName mt))
             ++ [nodiscard mt <> signature "" mt <> ";", ""]
           | mt <- sortOn methodVar ms ]
  where
    -- Mark infallible non-void methods nodiscard because ignoring the return
    -- value is pointless.
    nodiscard mt
        | isNothing (methodError mt) && methodValue mt /= TVoid = "[[nodiscard]] "
        | otherwise = ""

-- | Generate method definitions that wrap C calls in a handle guard.
methodDefinitions :: Text -> [Method] -> [Text]
methodDefinitions cls ms = concat
    [ braced (signature (cls <> "::") mt)
        (methodChecks mt ++ ["const detail::Use use(core_.get());"] ++ methodBody mt)
      ++ [""]
    | mt <- sortOn methodVar ms ]

-- | @tox/generated/tox.hpp@: the root handle class.
rootHeader :: Lib -> (Text -> Maybe Text) -> [Method] -> Text
rootHeader l doc ms = header l
    [ own l "errors.hpp", own l "generated/events.hpp", own l "generated/options.hpp"
    , own l "result.hpp", own l "types.hpp"
    , "<chrono>", "<cstdint>", "<memory>", "<optional>", "<span>", "<string>", "<vector>" ]
    $ namespaced l
    $ [ "namespace detail {", "struct Core;", "} // namespace detail", "" ]
    ++ docBlock (Just (Text.intercalate "\n"
        [ "@brief A " <> cls <> " instance."
        , ""
        , "Each call runs on the calling thread and returns the result."
        , "Events that happen meanwhile are returned by iterate(), which should"
        , "be called again after iteration_interval()."
        , ""
        , "A " <> cls <> " may be moved to another thread, but two threads can't use it"
        , "at once; doing so stops the program with a message."
        ]))
    ++ declaration ("class " <> cls)
        ( ["public:"]
        ++ docBlock (Just (Text.intercalate "\n"
            [ "@brief Starts a " <> cls <> " instance. If a " <> word <> " level is given, " <> cls
            , word <> " messages at that level and above are emitted as events."
            ]))
        ++ [ "static Result<" <> cls <> ", " <> newErrorType l <> "> make(const Options& options, std::optional<"
             <> logLevelType l <> "> " <> unwords' (words' (Text.concatMap snake (logLevelType l))) <> " = std::nullopt);"
           , "" ]
        ++ moves cls
        ++ docBlock (Just "@brief How long to wait before calling iterate() again.")
        ++ [ "[[nodiscard]] std::chrono::milliseconds iteration_interval() const;", "" ]
        ++ docBlock (Just ("@brief Runs " <> cls <> " work and returns events since the last call."))
        ++ [ "[[nodiscard]] std::vector<Event> iterate();", "" ]
        ++ methodDeclarations doc ms
        ++ ["private:"]
        ++ [ "friend class " <> avClass l <> ";" | not (Text.null (avClass l)) ]
        ++ [ ""
           , "explicit " <> cls <> "(std::shared_ptr<detail::Core> core) noexcept;"
           , ""
           , "std::shared_ptr<detail::Core> core_;"
           ] )
    ++ [""]
  where
    cls = rootType l
    word = callbackWord l
    snake ch = if ch >= 'A' && ch <= 'Z' then Text.pack ['_', ch] else Text.singleton ch

-- | Emit destructor and move operations without copies.
moves :: Text -> [Text]
moves cls =
    [ "~" <> cls <> "();"
    , cls <> "(" <> cls <> "&& other) noexcept;"
    , cls <> "& operator=(" <> cls <> "&& other) noexcept;"
    , cls <> "(const " <> cls <> "&) = delete;"
    , cls <> "& operator=(const " <> cls <> "&) = delete;"
    , "" ]

-- | @src/generated/tox.cpp@: the root handle methods.
rootSource :: Lib -> [Method] -> Text
rootSource l ms = source l
    [ own l ("generated/" <> rootVar l <> ".hpp"), "core.hpp", "generated/c_values.hpp"
    , "<cstdint>", "<optional>", "<span>", "<string>", rootInclude l, "<utility>", "<vector>" ]
    $ namespaced l
    $ methodDefinitions (rootType l) ms

-- | @tox/generated/av.hpp@: the secondary library functions as a base class.
-- The hand-written class derives from it to start and stop the library.
libraryHeader :: Lib -> (Text -> Maybe Text) -> [Method] -> Text
libraryHeader l doc ms = header l
    [ own l "errors.hpp", own l "result.hpp", own l "types.hpp"
    , "<cstdint>", "<memory>", "<span>", "<utility>" ]
    $ namespaced l
    $ [ "class " <> avClass l <> ";", ""
      , "namespace detail {", "struct Core;", "} // namespace detail", ""
      , "namespace generated {", "" ]
    ++ docBlock (Just (Text.intercalate "\n"
        [ "@brief " <> avType l <> " functions for " <> libNamespace l <> "::" <> avClass l <> "."
        , ""
        , "Like " <> rootType l <> " methods, each call runs on the calling thread."
        , "Concurrent use from two threads stops the program."
        ]))
    ++ declaration ("class " <> cls)
        ( ["public:"]
        ++ [ cls <> "(const " <> cls <> "&) = delete;"
           , cls <> "& operator=(const " <> cls <> "&) = delete;"
           , "" ]
        ++ methodDeclarations doc ms
        ++ ["protected:"]
        ++ [ "explicit " <> cls <> "(std::shared_ptr<detail::Core> core) noexcept"
           , "    : core_(std::move(core))"
           , "{"
           , "}"
           , ""
           , "~" <> cls <> "() = default;"
           , cls <> "(" <> cls <> "&& other) noexcept = default;"
           , cls <> "& operator=(" <> cls <> "&& other) noexcept = default;"
           , ""
           , "private:"
           , "friend class " <> libNamespace l <> "::" <> avClass l <> ";"
           , ""
           , "std::shared_ptr<detail::Core> core_;"
           ] )
    ++ ["", "} // namespace generated", ""]
  where
    cls = libraryClass l

-- | Secondary library method class name (@AvFunctions@).
libraryClass :: Lib -> Text
libraryClass l = avClass l <> "Functions"

-- | Generate @src/generated/av.cpp@ for secondary library methods.
librarySource :: Lib -> [Method] -> Text
librarySource l ms = source l
    ( [ own l ("generated/" <> avVar l <> ".hpp"), "core.hpp", "generated/c_values.hpp" ]
      ++ [ "panic.hpp" | any (not . null . methodChecks) ms ]
      ++ [ "<cstddef>", "<cstdint>", "<span>", avInclude l ] )
    $ ["namespace " <> libNamespace l <> "::generated {", ""]
    ++ methodDefinitions (libraryClass l) ms
    ++ ["} // namespace " <> libNamespace l <> "::generated"]
