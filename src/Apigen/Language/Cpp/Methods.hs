{-# LANGUAGE OverloadedStrings #-}
-- | The root handle and the other library's handle as classes: a method per
-- function of their library, which calls C on the calling thread and
-- returns what C gives.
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
    , methodValue  :: CppType       -- ^ What it gives, 'TVoid' for nothing
    , methodError  :: Maybe Text    -- ^ Its error enum, if C has one
    , methodConst  :: Bool          -- ^ Whether C takes a const handle
    , methodChecks :: [Text]        -- ^ Before taking the handle
    , methodBody   :: [Text]        -- ^ After taking the handle
    } deriving (Show, Eq)

-- | A class over one C handle: the functions of its library on some
-- resources.
data Class = Class
    { classResources :: [SResource]
    , classLibrary   :: Text  -- ^ The functions' first word: @tox@
    , classHandle    :: Text  -- ^ How a method gets the handle: @use.tox()@
    }

-- | The root's functions and its members', of its own library: another
-- library's functions on the root, like toxav's, are its own class's.
rootMethods :: SemanticModel -> [Method]
rootMethods model = classMethods model $
    Class (rootMembers model) (rootNamespace model) ("use." <> rootVar (lib model) <> "()")

-- | The other library's handle's functions, like toxav's, if it has one.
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
    , argExprs  :: [Text]                -- ^ The C arguments, one per 'LowArg' it covers
    , argSize   :: Maybe (Text, SizeExpr) -- ^ A span and the size C reads of it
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
        -- Another argument as a size_t, so that products don't overflow, or
        -- a constant.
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

-- | @Result<T, E>@, or the value alone when C has no error.
returnType :: CppType -> Maybe Text -> Text
returnType value err = case err of
    Just e  -> "Result<" <> render value <> ", " <> e <> ">"
    Nothing -> render value

-- | C arguments in the groups one C++ parameter holds: bytes with their
-- length, or one.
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
    -- A count worked out from an array's size: @sample_count@ from @pcm@.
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

-- | Check a span against the size C reads of it. A span of unknown size
-- isn't taken at all.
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
    = OutValue CppType           -- ^ Its return value
    | OutNone                    -- ^ Nothing, or a bool saying it worked
    | OutArray CppType Text Bool -- ^ A fixed-size buffer, by name; whether C's bool says it's there
    | OutSized CppType Text Text -- ^ A buffer of the size another function gives, by name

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
        -- The value, or C's error.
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
            -- By its type: a C name like @id@ is the method's.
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
                    -- A local is moved on return anyway; into a Result it isn't.
                    _ | isNothing errDecl -> (render t, n)
                      | otherwise         -> (render t, "std::move(" <> n <> ")")
                fetch = call [(n <> "Ptr", n <> ".data()")] <> ";"
            Just $ declErr
                ++ (case errDecl of
                        -- C's size is SIZE_MAX on an error: nothing is allocated then.
                        -- An empty vector's data is NULL, which C may take as an error,
                        -- so nothing is fetched for an empty value.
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

-- | A parameter as the method takes it: bytes and arrays by view or
-- reference, numbers and IDs by value.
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

-- | The methods' declarations, by name.
methodDeclarations :: (Text -> Maybe Text) -> [Method] -> [Text]
methodDeclarations doc ms =
    concat [ docBlock (("@brief " <>) . summary <$> doc (methodCName mt))
             ++ [nodiscard mt <> signature "" mt <> ";", ""]
           | mt <- sortOn methodVar ms ]
  where
    -- A value without an error to look at is the call's whole point.
    nodiscard mt
        | isNothing (methodError mt) && methodValue mt /= TVoid = "[[nodiscard]] "
        | otherwise = ""

-- | The methods' definitions, each a C call under the handle's guard.
methodDefinitions :: Text -> [Method] -> [Text]
methodDefinitions cls ms = concat
    [ braced (signature (cls <> "::") mt)
        (methodChecks mt ++ ["const detail::Use use(core_.get());"] ++ methodBody mt)
      ++ [""]
    | mt <- sortOn methodVar ms ]

-- | @tox/generated/tox.hpp@: the root handle's class.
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
        , "Each call does its work on the calling thread and returns the result."
        , "What happens meanwhile comes back from iterate(), which is to be"
        , "called again after iteration_interval()."
        , ""
        , "A " <> cls <> " may move to another thread, but two threads can't use it"
        , "at once: that stops the program with a message."
        ]))
    ++ declaration ("class " <> cls)
        ( ["public:"]
        ++ docBlock (Just (Text.intercalate "\n"
            [ "@brief Starts a " <> cls <> " instance. With a " <> word <> " level, " <> cls <> "'s"
            , word <> " messages of that level and above are events."
            ]))
        ++ [ "static Result<" <> cls <> ", " <> newErrorType l <> "> make(const Options& options, std::optional<"
             <> logLevelType l <> "> " <> unwords' (words' (Text.concatMap snake (logLevelType l))) <> " = std::nullopt);"
           , "" ]
        ++ moves cls
        ++ docBlock (Just "@brief How long to wait before calling iterate() again.")
        ++ [ "[[nodiscard]] std::chrono::milliseconds iteration_interval() const;", "" ]
        ++ docBlock (Just ("@brief Does " <> cls <> "'s work, and returns what happened since the last call."))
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

-- | The destructor, and moves but no copies.
moves :: Text -> [Text]
moves cls =
    [ "~" <> cls <> "();"
    , cls <> "(" <> cls <> "&& other) noexcept;"
    , cls <> "& operator=(" <> cls <> "&& other) noexcept;"
    , cls <> "(const " <> cls <> "&) = delete;"
    , cls <> "& operator=(const " <> cls <> "&) = delete;"
    , "" ]

-- | @src/generated/tox.cpp@: the root handle's methods.
rootSource :: Lib -> [Method] -> Text
rootSource l ms = source l
    [ own l ("generated/" <> rootVar l <> ".hpp"), "core.hpp", "generated/c_values.hpp"
    , "<cstdint>", "<optional>", "<span>", "<string>", rootInclude l, "<utility>", "<vector>" ]
    $ namespaced l
    $ methodDefinitions (rootType l) ms

-- | @tox/generated/av.hpp@: the other library's functions, as a base class.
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
        [ "@brief " <> avType l <> "'s functions, for " <> libNamespace l <> "::" <> avClass l <> "."
        , ""
        , "Like " <> rootType l <> "'s methods, each runs on the calling thread, and two"
        , "threads at once stop the program."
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

-- | The other library's functions' class: @AvFunctions@.
libraryClass :: Lib -> Text
libraryClass l = avClass l <> "Functions"

-- | @src/generated/av.cpp@: the other library's handle's methods.
librarySource :: Lib -> [Method] -> Text
librarySource l ms = source l
    ( [ own l ("generated/" <> avVar l <> ".hpp"), "core.hpp", "generated/c_values.hpp" ]
      ++ [ "panic.hpp" | any (not . null . methodChecks) ms ]
      ++ [ "<cstddef>", "<cstdint>", "<span>", avInclude l ] )
    $ ["namespace " <> libNamespace l <> "::generated {", ""]
    ++ methodDefinitions (libraryClass l) ms
    ++ ["} // namespace " <> libNamespace l <> "::generated"]
