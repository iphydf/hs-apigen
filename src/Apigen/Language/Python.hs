{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms   #-}

-- | Cython binding generator.
module Apigen.Language.Python (generate) where

import qualified Apigen.Inference              as I
import qualified Apigen.Knowledge              as K
import           Apigen.Language.Cpp.Names     (enumTypeName)
import           Apigen.Language.Python.AST
import qualified Apigen.Language.Python.Pretty as Pretty
import           Apigen.Lowering               (LowArg (..), Lowered (..),
                                                SizeCheck (..), checkOf,
                                                lowerMapping,
                                                pattern LowAnyInput)
import           Apigen.Model                  (cFunctionOf, derivedCounts,
                                                derivedName, findEnum, headerOf,
                                                isEnumNamer, isNumber,
                                                membersOf, sizeOfType)
import           Apigen.Namespace              (namespaces, rootNamespace)
import           Apigen.Semantic
import           Apigen.SizeExpr               (SizeExpr (..), sizeExprVars)
import qualified Apigen.Types                  as T
import           Control.Applicative           ((<|>))
import           Data.Char                     (isAlphaNum, isDigit, isUpper)
import           Data.Function                 (on)
import qualified Data.List                     as List
import           Data.Maybe                    (fromMaybe, isJust, isNothing,
                                                listToMaybe, mapMaybe)
import           Data.Text                     (Text)
import qualified Data.Text                     as Text
import           System.FilePath               (takeBaseName, takeDirectory,
                                                takeFileName, (</>))

--------------------------------------------------------------------------------
-- Packages
--------------------------------------------------------------------------------

data Pkg = Pkg
    { pkgBase   :: FilePath           -- ^ Path stem: @toxcore/tox@.
    , pkgHeader :: Text               -- ^ C header for the @cdef extern@ block.
    , pkgName   :: Text               -- ^ Package id: @toxcore@.
    , pkgFiles  :: [Text]             -- ^ Headers bound by this package.
    }

-- | One package per library, covering all headers in that directory except
-- event headers.
packages :: SemanticModel -> [Pkg]
packages model = List.nubBy ((==) `on` pkgName)
    [ Pkg
        { pkgBase   = Text.unpack dir </> takeBaseName (Text.unpack (resourceFile r))
        , pkgHeader = includeDir (targets model) <> "/" <> headerOf (resourceFile r)
        , pkgName   = dir
        , pkgFiles  = List.nub
            [ headerOf f
            | x <- resources model, let f = resourceFile x, dirOf f == dir, f `notElem` eventHeaders ]
        }
    | kind <- [RootHandle, LibraryHandle, StandaloneHandle]
    , r <- K.handlesOfKind model kind
    , let dir = dirOf (resourceFile r)
    ]
  where
    dirOf = Text.pack . takeFileName . takeDirectory . Text.unpack
    eventHeaders = [ resourceFile x | x <- resources model, K.isView model x || K.isViewList model x ]

-- | Check if a package contains a library handle.
holdsLibrary :: SemanticModel -> [SResource] -> Bool
holdsLibrary model = any ((== LibraryHandle) . K.resourceKind model)

-- | Python module for the root package: @pytox.toxcore.tox@.
rootModule :: SemanticModel -> Text
rootModule model = case [ p | r <- resources model, isRoot r, p <- packages model, headerOf (resourceFile r) `elem` pkgFiles p ] of
    p : _ -> pythonPackage (targets model) <> "." <> Text.replace "/" "." (Text.pack (pkgBase p))
    []    -> error "rootModule: no package contains the root"

filePkg :: SemanticModel -> Text -> Maybe Text
filePkg model file = pkgName <$> List.find ((headerOf file `elem`) . pkgFiles) (packages model)

resourcePkg :: SemanticModel -> SResource -> Maybe Text
resourcePkg model = filePkg model . resourceFile

generate :: SemanticModel -> [(FilePath, Text)]
generate model = concatMap (genPkg model) (packages model)

genPkg :: SemanticModel -> Pkg -> [(FilePath, Text)]
genPkg model pkg =
    [ (pkgBase pkg ++ ".pxd", Pretty.render (genPxd model pkg pkgRes))
    , (pkgBase pkg ++ ".pyx", Pretty.render pyx)
    , (pkgBase pkg ++ ".pyi", genStub model pkg pkgRes pyx)
    ]
    ++ [ (takeDirectory (pkgBase pkg) </> "events.py", genEvents model evs) | not (null evs) ]
  where
    pyx = withoutUnusedOptional (genPyx model pkg pkgRes)
    evs = pkgEvents model pkgRes
    pkgRes = filter ((== Just (pkgName pkg)) . resourcePkg model) (resources model)

-- | Drop the @Optional@ import when unused in the module.
withoutUnusedOptional :: Module -> Module
withoutUnusedOptional (Module h items)
    | "Optional[" `Text.isInfixOf` Pretty.render (Module h rest) = Module h items
    | otherwise = Module h rest
  where
    rest = filter (not . isOptionalImport) items
    isOptionalImport = \case
        Import "typing" ["Optional"] -> True
        _                            -> False

cythonHeader :: Text
cythonHeader = "cython: language_level=3, linetrace=True"

--------------------------------------------------------------------------------
-- Model lookups
--------------------------------------------------------------------------------

tshow :: Show a => a -> Text
tshow = Text.pack . show

enumCName :: SemanticModel -> Text -> Text
enumCName model n =
    maybe n enumName (List.find ((== n) . enumSemanticName) (enums model))

-- | Cython struct name for a handle, avoiding clashes with the Python class
-- (@CTox@ for @Tox@).
resCName :: SemanticModel -> Text -> Text
resCName model n = maybe n structName (List.find ((== n) . resourceName) (resources model))

structName :: SResource -> Text
structName r
    | pyClass r == cName r = "C" <> cName r
    | otherwise            = cName r

-- | Python class name for a handle (e.g. @Tox@, @Options@, @ToxAv@,
-- @PassKey@).
pyClass :: SResource -> Text
pyClass = pascalName . resourceName

-- | Cython name for an id type (@Tox_Friend_Number@).
idCNameOf :: SemanticModel -> Text -> Text
idCNameOf model n = maybe n idCName (List.find ((== n) . idName) (idTypes model))

-- | C name of a resource ID type (e.g. @Tox_Friend_Number@ for @Friend@,
-- @Tox_Group_Peer_Id@ for @Group_Peer@).
resourceIdCName :: SemanticModel -> Text -> Text
resourceIdCName model r = maybe (r <> "_Number") idCName (K.resourceIdType model r)

-- | Python name for an ID type, a NewType of int (e.g. @FriendNumber@).
idPyName :: SemanticModel -> Text -> Text
idPyName model n = maybe n (pascalName . idName) (List.find ((== n) . idName) (idTypes model))

pascalName :: Text -> Text
pascalName = Text.concat . map capitalise . Text.splitOn "_"
  where
    capitalise w = Text.toUpper (Text.take 1 w) <> Text.drop 1 w

findRes :: SemanticModel -> Text -> Maybe SResource
findRes model n = List.find ((== n) . resourceName) (resources model)

callbackCName :: SemanticModel -> Text -> Text
callbackCName model n =
    maybe n cbCName
        (List.find (\c -> cbName c == n || cbCName c == n) (callbacks model))

-- | Method return type: @SVoid@ for a @bool@ that only reports an error,
-- because errors raise exceptions.
result :: SMethod -> SType
result m
    | methodResultStrategy m == IgnoreReturn = SVoid
    | otherwise                              = output m

-- | Allocate a buffer of @size@ elements, raising if allocation fails. We
-- allocate at least one element because @malloc(0)@ may return @NULL@.
allocBuffer :: Text -> [Stmt]
allocBuffer elemC =
    [ SCdef (elemC <> "*") "buf"
        (Just (ECast (elemC <> "*") (ECall (EName "malloc")
            [EBinOp "*" (ECall (EName "max") [EName "size", EInt 1]) (ECall (EName "sizeof") [EName elemC])])))
    , SIf (EBinOp "is" (EName "buf") (EName "NULL")) [SRaise (ECall (EName "MemoryError") [])]
    ]

okMember :: SemanticModel -> Text -> Text
okMember model errC =
    case List.find ((== errC) . enumName) (enums model) of
        Just e | (m : _) <- enumMembers e -> enumMemberCName m
        _                                 -> errC <> "_OK"

-- | Getter, setter, and size function can each have a different error enum.
accessorErr :: SResource -> Maybe Text -> Maybe Text
accessorErr res mfn = do
    fn <- mfn
    m  <- List.find ((== fn) . methodName) (methods res)
    methodErrorType m

isHandle :: SResource -> Bool
isHandle r = case resourceType r of
    ResHandle -> True
    _         -> False

isResId :: SResource -> Bool
isResId = not . isHandle

cmOf :: SMethod -> CFunctionMapping
cmOf meth = case methodMapping meth of
    CustomMapping c -> c
    StandardMapping -> CFunctionMapping (methodName meth) [] Nothing Nothing
                                        (methodErrorType meth) (inputs meth) (output meth) []

--------------------------------------------------------------------------------
-- Type rendering
--------------------------------------------------------------------------------

cType :: SemanticModel -> SType -> Text
cType model ty = case ty of
    SScalar _ b      -> cType model b
    SVoid            -> "void"
    SBool            -> "bool"
    SInt n           -> "int" <> tshow n <> "_t"
    SUInt n          -> "uint" <> tshow n <> "_t"
    SSizeT           -> "size_t"
    SString          -> "char*"
    SBytes           -> "uint8_t*"
    SFixedBytes{}    -> "uint8_t*"
    SFixedList t _ _ -> cType model t <> "*"
    SEnum n          -> enumCName model n
    SHandle "void"   -> "void*"
    SHandle n        -> resCName model n <> "*"
    SCallback n      -> callbackCName model n <> "*"
    SResourceId n    -> idCNameOf model n
    SList t          -> cType model t <> "*"

pyType :: SemanticModel -> SType -> Text
pyType model ty = case ty of
    SScalar _ b      -> pyType model b
    SVoid            -> "None"
    SBool            -> "bool"
    SInt _           -> "int"
    SUInt _          -> "int"
    SSizeT           -> "int"
    SString          -> "str"
    SBytes           -> "bytes"
    SFixedBytes{}    -> "bytes"
    SFixedList t _ _ | isNumericElem t -> "array"
                     | otherwise       -> "list[" <> pyType model t <> "]"
    SEnum n          -> pyEnumName model (enumCName model n)
    SHandle "void"   -> "object"
    SHandle n        -> maybe n pyClass (findRes model n)
    SCallback _      -> "object"
    SResourceId n    -> idCNameOf model n
    SList t          -> "list[" <> pyType model t <> "]"

-- | Unlike a parameter, a returned string or bytes is @const@.
cRetText :: SemanticModel -> SType -> Text
cRetText model t = case t of
    SString -> "const char*"
    SBytes  -> "const uint8_t*"
    _       -> cType model t

-- | Restore the @size_t@ lengths that the model drops. A sized array (such as
-- a video plane) has its size expression instead.
expandedCbParams :: SemanticModel -> [SParameter] -> [Param]
expandedCbParams model = concatMap expand
  where
    expand p =
        cParam model (paramConstness p) (paramType p) (paramName p)
        : [ Param (paramName p <> "_length") (cType model len) Nothing | Just len <- [paramLength p] ]

isPtrType :: SType -> Bool
isPtrType = \case
    SString -> True; SBytes -> True; SFixedBytes{} -> True
    SHandle{} -> True; SList{} -> True; SFixedList{} -> True
    SCallback{} -> True; _ -> False

cParam :: SemanticModel -> T.Constness -> SType -> Text -> Param
cParam model cns ty name = Param name tyText Nothing
  where
    base = cType model ty
    -- Byte-array parameters are always inputs, hence always const.
    constByte = case ty of
        SBytes -> True; SString -> True; SFixedBytes{} -> True; _ -> False
    tyText | constByte                            = "const " <> base
           | cns == T.ConstThis && isPtrType ty  = "const " <> base
           | otherwise                            = base

--------------------------------------------------------------------------------
-- Hierarchy helpers
--------------------------------------------------------------------------------

rootHandle :: SemanticModel -> [SResource] -> SResource -> SResource
rootHandle model allRes res = fromMaybe res (findRes model (I.findRoot allRes res))

pathIdResources :: SemanticModel -> [SResource] -> SResource -> [SResource]
pathIdResources model allRes res =
    [ r | nm <- I.getHierarchy allRes res, Just r <- [findRes model nm], isResId r ]

-- | Parameter name for a resource id (@friend_number@, @group_peer_id@).
idParamName :: SemanticModel -> SResource -> Text
idParamName model = idParamName' model . resourceName

--------------------------------------------------------------------------------
-- .pxd generation
--------------------------------------------------------------------------------

genPxd :: SemanticModel -> Pkg -> [SResource] -> Module
genPxd model pkg pkgRes = Module cythonHeader $
    [ CImport "libcpp" ["bool"]
    , CImport "libc.stdint"
        ["uint8_t", "uint16_t", "uint32_t", "uint64_t", "int16_t", "int32_t", "int64_t"]
    , CImport "libc.stdlib" ["malloc", "free"]
    , Import "typing" ["Optional"]
    ]
    ++ [ CImport "cpython.pythread" ["PyThread_type_lock"] | any (isShared allRes) pkgRes ]
    -- Non-root library packages import the root handle, wrapper class, and id
    -- types.
    ++ [ CImport (rootModule model) (structName root : pyClass root : map idCName (idTypes model))
       | holdsLibrary model pkgRes, root <- filter isRoot allRes ]
    ++ [ Extern (pkgHeader pkg) externDecls ]
    ++ map (pxdClass model allRes) (filter isHandle pkgRes)
  where
    allRes = resources model
    pkgCbs = [ cb | cb <- callbacks model, filePkg model (cbFile cb) == Just (pkgName pkg) ]
    externDecls =
        [ ExEnum (enumName e) (map enumMemberCName (enumMembers e))
        | e <- enumsFor model pkgRes pkgCbs ]
        ++ [ ExOpaque (structName r) (cName r) | r <- pkgRes, isHandle r ]
        ++ [ ExAlias "uint32_t" (idCName it) (idCName it)
           | any isRoot pkgRes, it <- idTypes model ]
        ++ [ ExCallback (cbCName cb) (expandedCbParams model (cbParams cb))
           | cb <- pkgCbs ]
        ++ map ExFunc (nubByName (concatMap (resExternFuncs model allRes) pkgRes))

-- | C functions do not raise or need the GIL. Event trampolines run no user
-- code and send unraisable exceptions to @sys.unraisablehook@.
externFunc :: Text -> Text -> [Param] -> Func
externFunc name ret params = Func
    { fnKind = KindCdef, fnName = name, fnRet = ret, fnParams = params
    , fnParamStyle = CStyle, fnExcept = NoExceptNogil, fnDoc = Nothing
    , fnDecorators = [], fnBody = []
    }

-- | List methods bound here. We skip old @Tox@ group calls, @tox_events_init@,
-- and @*_to_string@.
ownMethods :: SemanticModel -> SResource -> [SMethod]
ownMethods model r = filter ok (methods r)
  where
    ok m = filePkg model (methodFile m) == resourcePkg model r
           && not (isEnumNamer m)

nubByName :: [Func] -> [Func]
nubByName = List.nubBy (\a b -> fnName a == fnName b)

resExternFuncs :: SemanticModel -> [SResource] -> SResource -> [Func]
resExternFuncs model allRes r =
    -- Getter/setter functions are declared via 'propExterns' instead.
    map (methodExtern model allRes r)
        [ m | m <- ownMethods model r, methodRole m `notElem` [GetterRole, SetterRole] ]
    ++ concatMap (propExterns model allRes r) (properties r)
    ++ map (eventExtern model r) (events r)

-- | Enums referenced by the package plus non-error enums declared in the
-- package headers (like call states or file kinds), excluding unbound error
-- enums.
enumsFor :: SemanticModel -> [SResource] -> [SCallbackTypeModel] -> [SEnumModel]
enumsFor model pkgRes pkgCbs = filter used (enums model)
  where
    used e = enumName e `elem` refs
        || (enumKind e /= ErrorEnum && filePkg model (enumFile e) == (resourcePkg model =<< listToMaybe pkgRes))
    refs = List.nub $ concatMap resRefs pkgRes ++ concatMap cbRefs pkgCbs
    cbRefs cb = concatMap (typeEnums . paramType) (cbParams cb)
    resRefs r =
        mapMaybe methodErrorType (ownMethods model r)
        ++ mapMaybe propErrorType (properties r)
        ++ concatMap (typeEnums . output) (ownMethods model r)
        ++ concatMap (concatMap (typeEnums . paramType) . inputs) (ownMethods model r)
        ++ concatMap (typeEnums . propType) (properties r)
        ++ concatMap (concatMap (typeEnums . paramType) . eventParams) (events r)
    typeEnums = \case
        SEnum n -> [enumCName model n]
        _       -> []

methodExtern :: SemanticModel -> [SResource] -> SResource -> SMethod -> Func
methodExtern model allRes res meth =
    externFunc (cFunctionName cm) (cRetText model (cReturnType cm))
               (reconArgs model allRes res cm bufElemC)
  where
    cm = cmOf meth
    bufElemC = case output meth of
        SList el          -> cType model el
        SFixedList el _ _ -> cType model el
        _                 -> "uint8_t"

propExterns :: SemanticModel -> [SResource] -> SResource -> SProperty -> [Func]
propExterns model allRes res prop =
    [ externFunc fn (propRet model prop rErr) (propParams model allRes res prop PRead rErr)
    | Just fn <- [cGetter res prop] ]
    ++ [ externFunc fn "size_t" (propParams model allRes res prop PSize rErr)
       | Just fn <- [propSize prop] ]
    ++ [ externFunc fn (if wErr /= Nothing then "bool" else "void")
                       (propParams model allRes res prop PWrite wErr)
       | Just fn <- [propWrite prop] ]
  where
    rErr = accessorErr res (propRead prop)
    wErr = accessorErr res (propWrite prop)

-- | Look up the C function for a property getter, respecting any custom binding
-- name.
cGetter :: SResource -> SProperty -> Maybe Text
cGetter res prop = (\fn -> maybe fn cFunctionOf (List.find ((== fn) . methodName) (methods res))) <$> propRead prop

eventExtern :: SemanticModel -> SResource -> SEvent -> Func
eventExtern model res ev = externFunc
    (eventRegistrar ev) "void"
    ( [ cParam model T.MutableThis (SHandle (resourceName res)) "self"
      , Param "callback" (cCallback ev <> "*") Nothing
      ]
      ++ [ Param "user_data" "void*" Nothing | eventHasUserData ev ] )

-- | @bufElemC@ is the output buffer element type, if any. The buffer uses the C
-- parameter name (@hash@ for @tox_hash@).
reconArgs :: SemanticModel -> [SResource] -> SResource -> CFunctionMapping -> Text -> [Param]
reconArgs model allRes res cm bufElemC =
    snd (List.mapAccumL step Nothing (lowArgs (lowerMapping model cm)))
  where
    semP  = cSemParams cm
    bufName = fromMaybe "data" (lookup True (zip (map isBufPtr (lowArgs (lowerMapping model cm))) (cArgNames cm)))
    isBufPtr LowOutput{} = True
    isBufPtr _           = False
    errTy = fromMaybe "void" (cErrorType cm)
    step prev = \case
        LowThis cns ->
            (prev, cParam model cns (SHandle (resourceName res)) "self")
        LowObject n cns ->
            let tgt = I.resolvePathTarget allRes res n
            in (prev, cParam model cns (SHandle tgt) (Text.toLower tgt))
        LowId n ->
            let tgt = I.resolvePathTarget allRes res n
            in (prev, Param (idParamName' model tgt)
                            (resourceIdCName model tgt) Nothing)
        LowAnyInput n | n < length semP ->
            let p = semP !! n
            in (Just (paramName p), cParam model (paramConstness p) (paramType p) (paramName p))
        LowAnyInput _ ->
            (prev, Param "arg" "void*" Nothing)
        LowLength t ->
            (prev, Param (maybe "length" (<> "_len") prev) (cType model t) Nothing)
        LowError ->
            (prev, Param "error" (errTy <> "*") Nothing)
        LowOutput _ ->
            (prev, Param bufName (bufElemC <> "*") Nothing)
        LowUserData ->
            (prev, Param "user_data" "void*" Nothing)
        LowConstant v ->
            (prev, Param "value" "int" (Just (tshow v)))

data PropKind = PRead | PSize | PWrite

propParams :: SemanticModel -> [SResource] -> SResource -> SProperty -> PropKind -> Maybe Text -> [Param]
propParams model allRes res prop kind mErr =
    selfP : idParams ++ valueParams ++ errParams
  where
    root  = rootHandle model allRes res
    cns   = case kind of PWrite -> T.MutableThis; _ -> T.ConstThis
    selfP = cParam model cns (SHandle (resourceName root)) "self"
    idParams =
        [ Param (idParamName model r) (resourceIdCName model (resourceName r)) Nothing
        | r <- pathIdResources model allRes res ]
    errParams =
        [ Param "error" (errC <> "*") Nothing | Just errC <- [mErr] ]
    bufElem = case propType prop of
        SList el          -> cType model el
        SFixedList el _ _ -> cType model el
        _                 -> "uint8_t"
    valueParams = case kind of
        PSize  -> []
        PRead
            | isBufferType (propType prop) -> [Param (propName prop) (bufElem <> "*") Nothing]
            | otherwise                    -> []
        PWrite
            | isBufferType (propType prop) ->
                [ Param (propName prop) ("const " <> bufElem <> "*") Nothing
                , Param "length" "size_t" Nothing ]
            | otherwise ->
                [ cParam model T.ConstThis (propType prop) (propName prop) ]

propRet :: SemanticModel -> SProperty -> Maybe Text -> Text
propRet model prop mErr
    | isBufferType (propType prop) =
        if mErr /= Nothing then "bool" else "void"
    | otherwise = cRetText model (propType prop)

-- | Types returned by the size-then-fill idiom. This excludes 'SString',
-- because a @char *@ getter returns its pointer.
isBufferType :: SType -> Bool
isBufferType = \case
    SBytes -> True; SFixedBytes{} -> True
    SList{} -> True; SFixedList{} -> True; _ -> False

isNumericElem :: SType -> Bool
isNumericElem = \case
    SInt n  -> n > 8
    SUInt n -> n > 8
    _       -> False

numericArray :: SType -> Maybe (SType, SizeExpr)
numericArray t = case t of
    SFixedList el sz _ | isNumericElem el -> Just (el, sz)
    _                                     -> Nothing

arrayTypecode :: SType -> Text
arrayTypecode = \case
    SInt 8  -> "b"; SUInt 8  -> "B"
    SInt 16 -> "h"; SUInt 16 -> "H"
    SInt 32 -> "i"; SUInt 32 -> "I"
    SInt 64 -> "q"; SUInt 64 -> "Q"
    _       -> "B"

pxdClass :: SemanticModel -> [SResource] -> SResource -> Item
pxdClass model allRes r = ClassDef Class
    { clsDecorators = []
    , clsCdef   = True
    , clsName   = pyClass r
    , clsBases  = []
    , clsFields =
        [(structName r <> "*", "_ptr")]
        ++ [ (pyClass p, parentField p) | Just p <- [owner] ]
        ++ [ ("object", childField r c) | c <- childrenOf model allRes r ]
        ++ concat [ [("PyThread_type_lock", "_lock"), ("object", "_events")] | isShared allRes r ]
    , clsItems  =
        Decl (sigFunc "_get" [self] (structName r <> "*") True)
        : [ Decl closeSig | hasDtor r ]
        ++ [ Decl (ctorSig model allRes r m) | m <- ctorsOf r ]
        ++ concat [ [ Decl acquireSig, Decl releaseSig ] | isShared allRes r ]
    }
  where
    self = Param "self" "" Nothing
    owner = parentOf model allRes r

-- | True if a handle or member defines events.
hasEvents :: [SResource] -> SResource -> Bool
hasEvents allRes h = any (not . null . events) (membersOf allRes h)

-- | True if other threads may access a handle during iteration (C callbacks, AV
-- threads), requiring a lock and GIL release.
isShared :: [SResource] -> SResource -> Bool
isShared = hasEvents

-- | Find the parent handle (e.g. @Tox@ for @ToxAv@). The parent must outlive
-- the child.
parentOf :: SemanticModel -> [SResource] -> SResource -> Maybe SResource
parentOf model allRes r = listToMaybe
    [ p | c <- ctorsOf r, LowObject n _ <- lowArgs (lowerMapping model (cmOf c))
        , Just p <- [findRes model (I.resolvePathTarget allRes r n)] ]

childrenOf :: SemanticModel -> [SResource] -> SResource -> [SResource]
childrenOf model allRes r =
    [ c | c <- K.handlesOfKind model LibraryHandle, fmap resourceName (parentOf model allRes c) == Just (resourceName r) ]

-- | Field name referencing the parent handle (@_tox@).
parentField :: SResource -> Text
parentField p = "_" <> Text.toLower (resourceName p)

-- | Field name for a child handle (@_av@ for @Tox_Av@ on @Tox@). Parent and
-- child reference each other so GC only collects them together; freeing a child
-- inside a live parent callback would deadlock on the parent lock.
childField :: SResource -> SResource -> Text
childField p c = "_" <> Text.toLower (fromMaybe (resourceName c) (Text.stripPrefix (resourceName p <> "_") (resourceName c)))

sigFunc :: Text -> [Param] -> Text -> Bool -> Func
sigFunc name params ret excpt = Func
    { fnKind = KindCdef, fnName = name, fnRet = ret, fnParams = params
    , fnParamStyle = CStyle, fnExcept = if excpt then ExcStar else ExcDefault, fnDoc = Nothing
    , fnDecorators = [], fnBody = []
    }

ctorSig :: SemanticModel -> [SResource] -> SResource -> SMethod -> Func
ctorSig model allRes r m =
    sigFunc ("_" <> shortName r m)
            (Param "self" "" Nothing : ctorParams model allRes r (cmOf m))
            (structName r <> "*")
            False

-- | With @optional@ (for @__init__@), handles default to @None@, which @.pxd@
-- declarations can't do.
ctorParamsWith :: Bool -> SemanticModel -> [SResource] -> SResource -> CFunctionMapping -> [Param]
ctorParamsWith optional model allRes res cm = mapMaybe pick (lowArgs (lowerMapping model cm))
  where
    semP = cSemParams cm
    pick = \case
        -- Required parent handle; passing NULL only triggers a C error.
        LowObject n _ ->
            let tgt = I.resolvePathTarget allRes res n
            in Just (Param (Text.toLower tgt) (maybe tgt pyClass (findRes model tgt)) Nothing)
        LowId n ->
            let tgt = I.resolvePathTarget allRes res n
            in Just (Param (idParamName' model tgt)
                           (resourceIdCName model tgt) Nothing)
        LowAnyInput n | n < length semP ->
            let p = semP !! n
            in Just (case paramType p of
                -- C accepts NULL here (like @tox_new@ options).
                SHandle _ | optional ->
                    Param (paramName p)
                          ("Optional[" <> pyType model (paramType p) <> "]")
                          (Just "None")
                _ | optional -> pyParam model p
                -- A cdef signature cannot use Optional. Byte parameters accept
                -- None directly.
                  | otherwise -> Param (paramName p) (pyType model (paramType p)) Nothing)
        _ -> Nothing

ctorParams :: SemanticModel -> [SResource] -> SResource -> CFunctionMapping -> [Param]
ctorParams = ctorParamsWith False

initParams :: SemanticModel -> [SResource] -> SResource -> CFunctionMapping -> [Param]
initParams = ctorParamsWith True

ctorsOf :: SResource -> [SMethod]
ctorsOf r =
    [ m | m <- methods r
        , methodRole m == Constructor
        , cPrefix r `Text.isPrefixOf` methodName m  -- exclude cross-package ctors
        , output m /= SVoid                         -- exclude copy-style "ctors"
    ]

--------------------------------------------------------------------------------
-- .pyx generation
--------------------------------------------------------------------------------

genPyx :: SemanticModel -> Pkg -> [SResource] -> Module
genPyx model pkg pkgRes = Module cythonHeader $
    [ RawItem "cimport cython" | hasChild ]
    ++ [ Import "array" ["array"] | usesArrays ]
    ++ [ CImport "cpython" ["array as c_array"] | not (null copiedArrays) ]
    ++ [ CImport "cpython.bytes" ["PyBytes_FromStringAndSize", "PyBytes_AS_STRING"] | copiesPlanes ]
    ++ [ Import "enum" bases | not (null bases) ]
    ++ [ CImport "libc.string" ["memcpy"] | copiesPlanes || not (null copiedArrays) ]
    ++ [ Import (pythonPackage (targets model)) ["common"] ]
    ++ [ Import (pythonPackage (targets model) <> "." <> pkgName pkg) ["events"] | anyEvents ]
    ++ [ CImport "cpython.pythread" ["PyThread_allocate_lock", "PyThread_free_lock", "PyThread_acquire_lock", "PyThread_release_lock", "WAIT_LOCK"] | anyEvents ]
    ++
    [ Import "types" ["TracebackType"]
    , Import "typing" ["Optional"]
    , Import "typing" ["TypeVar"]
    ]
    ++ [ Import "typing" ["NewType"] | any isRoot pkgRes ]
    ++ [ CImport (rootModule model) [structName root, pyClass root] | holdsLibrary model pkgRes, root <- filter isRoot (resources model) ]
    ++ [ Assign "T" "" (ECall (EName "TypeVar") [EStr "T"]) ]
    -- C treats IDs as ints. A type checker sees distinct NewType wrappers.
    ++ [ Assign (pascalName (idName it)) "" (ECall (EName "NewType") [EStr (pascalName (idName it)), EName "int"])
       | any isRoot pkgRes, it <- idTypes model ]
    ++ [ RawItem t | copiesPlanes, t <- planeHelpers ]
    ++ [ RawItem t | el <- copiedArrays, t <- arrayCopier el ]
    ++ [ RawItem t | el <- takenBuffers, t <- bufferTaker el ]
    ++ [ ClassDef (Class [] False "ApiException" ["common.ApiException"] [] []) ]
    ++ concatMap (\e -> [Blank, pyEnum model e]) pkgEnums
    ++ concatMap (pyxClass model allRes) handles
    ++ moduleConsts model handles
    ++ concatMap (map FuncDef . moduleFns model allRes) pkgRes
  where
    allRes  = resources model
    handles = filter isHandle pkgRes
    pkgCbs  = [ cb | cb <- callbacks model, filePkg model (cbFile cb) == Just (pkgName pkg) ]
    pkgEnums = enumsFor model pkgRes pkgCbs
    bases = List.nub [ if enumKind e == FlagsEnum then "IntFlag" else "IntEnum" | e <- pkgEnums ]
    hasChild = any (isJust . parentOf model allRes) handles
    anyEvents = any (isShared allRes) handles
    pkgEvents' = pkgEvents model pkgRes
    takenBuffers = List.nub
        [ el | h <- handles, isShared allRes h, r <- membersOf allRes h, m <- methods r
        , any isBufferPtr (lowArgs (lowerMapping model (cmOf m))), Just el <- [bufferElem (output m)] ]
    pkgMethods = concatMap (ownMethods model) pkgRes
    eventTypes = [ paramType p | ev <- pkgEvents', p <- eventParams ev ]
    usesArrays = any (isJust . numericArray) (eventTypes ++ [ paramType p | m <- pkgMethods, p <- inputs m ])
    copiedArrays = List.nub [ el | t <- eventTypes, Just (el, _) <- [numericArray t] ]
    copiesPlanes = any (isJust . planeOf) eventTypes


-- | Copy a video plane into tightly packed bytes (stride equal to width).
-- Negative strides (bottom-up planes) are flipped to top-down.
planeHelpers :: [Text]
planeHelpers =
    [ ""
    , "cdef bytes _copy_plane(const uint8_t* ptr, size_t width, size_t height, int32_t stride):"
    , "    if ptr is NULL or width == 0 or height == 0:"
    , "        return b\"\""
    , "    if stride == <Py_ssize_t> width:"
    , "        return PyBytes_FromStringAndSize(<const char*> ptr, width * height)"
    , "    cdef bytes out = PyBytes_FromStringAndSize(NULL, width * height)"
    , "    cdef char* dst = PyBytes_AS_STRING(out)"
    , "    cdef size_t row"
    , "    for row in range(height):"
    , "        memcpy(dst + row * width, ptr + (<Py_ssize_t> row) * stride, width)"
    , "    return out"
    ]

-- | Event fields: all event parameters except plane strides (planes are packed)
-- and array counts (implied by array length).
eventFields :: SEvent -> [SParameter]
eventFields ev =
    [ p | p <- eventParams ev
        , paramName p `notElem` [ stride | q <- eventParams ev, Just (_, _, stride) <- [planeOf (paramType q)] ]
        , paramName p `notElem` map derivedName (derivedCounts (eventParams ev)) ]

-- | Copy a received numeric array into an @array@ in one go.
arrayCopier :: SType -> [Text]
arrayCopier el =
    [ ""
    , "cdef c_array.array " <> arrayCopierName el <> "(const " <> c <> "* data, size_t count):"
    , "    cdef c_array.array out = c_array.clone(array(\"" <> arrayTypecode el <> "\"), count, zero=False)"
    , "    if count != 0:"
    , "        memcpy(out.data.as_voidptr, data, count * sizeof(" <> c <> "))"
    , "    return out"
    ]
  where
    c = elemCType el

arrayCopierName :: SType -> Text
arrayCopierName el = "_copy_" <> elemCType el

elemCType :: SType -> Text
elemCType = \case
    SInt n  -> "int" <> tshow n <> "_t"
    SUInt n -> "uint" <> tshow n <> "_t"
    _       -> "uint8_t"

-- | Extract the width, height, and stride of a received video plane (bytes
-- sized @max(width, abs(stride)) * height@).
planeOf :: SType -> Maybe (SizeExpr, SizeExpr, Text)
planeOf = \case
    SFixedBytes (SizeOp '*' (SizeCall "max" [w, SizeCall "abs" [SizeVar stride]]) h) _ -> Just (w, h, stride)
    _ -> Nothing

pyxClass :: SemanticModel -> [SResource] -> SResource -> [Item]
pyxClass model allRes h =
    [ CdefBlock (trampolines ++ [installHandlers model h evs]) | not (null evs) ]
    ++ [ ClassDef Class
        -- Do not let cyclic GC clear the parent before freeing.
        { clsDecorators = [ "cython.no_gc_clear" | isJust (parentOf model allRes h) ]
        , clsCdef   = True
        , clsName   = pyClass h
        , clsBases  = []
        , clsFields = []
        , clsItems  = map FuncDef classFuncs
        } ]
  where
    mems        = membersOf allRes h
    evs         = concatMap events mems
    trampolines = concatMap (eventTrampolines model allRes h) evs
    classFuncs  =
        [ getMethod h ]
        ++ concat [ [cinitMethod, acquireMethod, releaseMethod] | isShared allRes h ]
        ++ concat [ [closeMethod model allRes h d, deallocMethod allRes h] | d <- take 1 (dtorsOf h) ]
        ++ [ enterMethod ]
        ++ [ exitMethod | hasDtor h ]
        ++ [ ctorMethod model allRes h c | c <- ctorsOf h ]
        ++ initMethods model allRes h
        ++ concatMap (resMethods model allRes h) mems

dtorsOf :: SResource -> [SMethod]
dtorsOf h = [ m | m <- methods h, methodRole m == Destructor ]

hasDtor :: SResource -> Bool
hasDtor = not . null . dtorsOf

resMethods :: SemanticModel -> [SResource] -> SResource -> SResource -> [Func]
resMethods model allRes h res =
    concatMap member
        [ m | m <- ownMethods model res
            , methodRole m `elem` roles
            , not (touchesOpaque m)
            , methodName m `notElem` accessorFns    -- exposed via a property
            , methodName m `notElem` sizeSetters
            , not (partLoop m) ]
    -- Hide owned data and C locking because we enable them internally (see
    -- 'K.alwaysOnOptions' and 'K.lockingOptions').
    ++ concatMap (if isShared allRes h then lockedPropertyFuncs model allRes h res else propertyFuncs model allRes h res)
        (filter (`notElem` (K.alwaysOnOptions model ++ K.lockingOptions model)) (properties res))
  where
    member m
        | isShared allRes h = [ lockedMember model allRes h res (isNullaryGetter m) m ]
        | otherwise         = memberFunc m
    -- Assigning savedata updates the length: tox_options_set_savedata_length.
    sizeSetters = [ Text.replace "_get_" "_set_" sz | p <- properties res, Just sz <- [propSize p] ]
    -- Handle constructors and destructors become __init__/__exit__; for
    -- sub-resources they are ordinary methods (friend_add, ...).
    roles | resourceName res == resourceName h = [ActionRole, IterateRole]
          | otherwise = [Constructor, Destructor, ActionRole, IterateRole]
    accessorFns = mapMaybe id
        (concatMap (\p -> [propRead p, propWrite p, propSize p]) (properties res))
    -- Only expose the main iterate loop per handle; partial loops (like
    -- @toxav_audio_iterate@) cannot separate events produced on other threads.
    partLoop m = K.isLoopFunction model (methodName m) && methodName m `notElem` wholeLoop
    wholeLoop = concat
        [ [n, Text.replace "_iterate" "_iteration_interval" n]
        | m <- methods res, methodRole m == IterateRole, let n = methodName m ]

    memberFunc m
        | isNullaryGetter m =
            [ (defFunc (flatName h res m) [Param "self" "" Nothing]
                       (pyType model (result m)))
                { fnDecorators = ["property"]
                , fnBody = callBody model allRes res m } ]
        | otherwise = [ actionMethod model allRes h res m ]
    -- E.g. iteration_interval. A sub-resource getter still takes an id.
    isNullaryGetter m =
        methodRole m `elem` [ActionRole, IterateRole]
        && null (inputs m)
        && not (any isPathId (lowArgs (lowerMapping model (cmOf m))))
        && (output m) /= SVoid
        && methodErrorType m == Nothing
    isPathId LowId{} = True
    isPathId _       = False

touchesOpaque :: SMethod -> Bool
touchesOpaque m = any bad (output m : map paramType (inputs m))
  where
    bad t = case t of
        SCallback{}    -> True
        SHandle "void" -> True
        _              -> False

--------------------------------------------------------------------------------
-- Fixed class members
--------------------------------------------------------------------------------

getMethod :: SResource -> Func
getMethod r = (sigFunc "_get" [Param "self" "" Nothing] (structName r <> "*") True)
    { fnBody =
        [ SIf (EBinOp "is" (EAttr (EName "self") "_ptr") (EName "NULL"))
              [ SRaise (ECall (EAttr (EName "common") "UseAfterFreeException") []) ]
        , SReturn (Just (EAttr (EName "self") "_ptr"))
        ]
    }

selfAttr :: Text -> Expr
selfAttr = EAttr (EName "self")

-- | Initialise the lock and event list in @__cinit__@.
cinitMethod :: Func
cinitMethod = (defFunc "__cinit__" [Param "self" "" Nothing] "")
    { fnBody =
        [ SAssign (selfAttr "_lock") (ECall (EName "PyThread_allocate_lock") [])
        , SIf (EBinOp "is" (selfAttr "_lock") (EName "NULL")) [SRaise (ECall (EName "MemoryError") [])]
        , SAssign (selfAttr "_events") (EList [])
        ]
    }

-- | Acquire the handle lock without the GIL; raise if closed.
acquireSig, releaseSig, acquireMethod, releaseMethod :: Func
acquireSig = (sigFunc "_acquire" [Param "self" "" Nothing] "int" False) { fnExcept = ExceptNogil "-1" }
releaseSig = (sigFunc "_release" [Param "self" "" Nothing] "void" False) { fnExcept = NoExceptNogil }
acquireMethod = acquireSig
    { fnBody =
        [ lockAcquire (selfAttr "_lock")
        , SIf (EBinOp "is" (selfAttr "_ptr") (EName "NULL"))
              [ lockRelease (selfAttr "_lock")
              , SGil [SRaise (ECall (EAttr (EName "common") "UseAfterFreeException") [])] ]
        , SReturn (Just (EInt 0)) ]
    }
releaseMethod = releaseSig { fnBody = [ lockRelease (selfAttr "_lock") ] }

-- | Free the handle safely. Both @__exit__@ and @__dealloc__@ call this.
closeSig :: Func
closeSig = sigFunc "_close" [Param "self" "" Nothing] "void" True

closeMethod :: SemanticModel -> [SResource] -> SResource -> SMethod -> Func
closeMethod model allRes h dtor = closeSig { fnBody = closeStmts model allRes h dtor }

-- | Detach children before freeing in C while retaining the parent reference.
-- Parents close all children first, because C asserts that order.
closeStmts :: SemanticModel -> [SResource] -> SResource -> SMethod -> [Stmt]
closeStmts model allRes h dtor
    | isShared allRes h = lockedClose model allRes h dtor
    | otherwise = case parentOf model allRes h of
    Just p ->
        [ SCdef (structName h <> "*") "ptr" (Just (selfAttr "_ptr"))
        , SCdef (pyClass p) "parent" (Just (selfAttr (parentField p)))
        , SAssign (selfAttr "_ptr") (EName "NULL")
        , SAssign (selfAttr (parentField p)) (EName "None")
        , SIf (EBinOp "is not" (EName "parent") (EName "None"))
              [SAssign (EAttr (EName "parent") (childField p h)) (EName "None")]
        , SIf (EBinOp "is not" (EName "ptr") (EName "NULL")) [kill] ]
    Nothing ->
        [ SCdef (structName h <> "*") "ptr" (Just (selfAttr "_ptr"))
        , SAssign (selfAttr "_ptr") (EName "NULL") ]
        ++ closeChildren model allRes h
        ++ [ SIf (EBinOp "is not" (EName "ptr") (EName "NULL")) [kill] ]
  where
    kill = SExpr (ECall (EName (cFunctionName (cmOf dtor))) [EName "ptr"])

closeChildren :: SemanticModel -> [SResource] -> SResource -> [Stmt]
closeChildren model allRes h =
    [ SIf (EBinOp "is not" (selfAttr ref) (EName "None"))
          [SExpr (ECall (EAttr (selfAttr ref) "__exit__") [EName "None", EName "None", EName "None"])]
    | c <- childrenOf model allRes h, let ref = childField h c ]

-- | Clear the pointer under the handle lock so no C call runs or starts during
-- teardown. Free in C under the parent lock because destruction mutates parent
-- state while other threads may iterate.
lockedClose :: SemanticModel -> [SResource] -> SResource -> SMethod -> [Stmt]
lockedClose model allRes h dtor =
    [ SIf (EBinOp "is" (selfAttr "_lock") (EName "NULL")) [SReturn Nothing]
    , SCdef (structName h <> "*") "ptr" (Just (EName "NULL")) ]
    ++ concat
        [ [ SCdef (pyClass p) "parent" (Just (selfAttr (parentField p)))
          , SCdef "PyThread_type_lock" "parent_lock" (Just (EName "NULL"))
          , SAssign (selfAttr (parentField p)) (EName "None")
          , SIf (EBinOp "is not" (EName "parent") (EName "None"))
                [ SAssign (EAttr (EName "parent") (childField p h)) (EName "None")
                , SAssign (EName "parent_lock") (EAttr (EName "parent") "_lock") ] ]
        | Just p <- [owner] ]
    ++ (if null children
        then [ SNogil (underParent (takeOut ++ [kill])) ]
        else [ SNogil takeOut ] ++ children ++ [ SNogil (underParent [kill]) ])
  where
    owner = parentOf model allRes h
    children = closeChildren model allRes h
    takeOut =
        [ lockAcquire (selfAttr "_lock")
        , SAssign (EName "ptr") (selfAttr "_ptr")
        , SAssign (selfAttr "_ptr") (EName "NULL")
        , lockRelease (selfAttr "_lock") ]
    kill = SIf (EBinOp "is not" (EName "ptr") (EName "NULL"))
               [SExpr (ECall (EName (cFunctionName (cmOf dtor))) [EName "ptr"])]
    underParent body
        | isJust owner =
            [ SIf (EBinOp "is not" (EName "parent_lock") (EName "NULL")) [lockAcquire (EName "parent_lock")] ]
            ++ body
            ++ [ SIf (EBinOp "is not" (EName "parent_lock") (EName "NULL")) [lockRelease (EName "parent_lock")] ]
        | otherwise = body

lockAcquire, lockRelease :: Expr -> Stmt
lockAcquire l = SExpr (ECall (EName "PyThread_acquire_lock") [l, EName "WAIT_LOCK"])
lockRelease l = SExpr (ECall (EName "PyThread_release_lock") [l])

deallocMethod :: [SResource] -> SResource -> Func
deallocMethod allRes h = (defFunc "__dealloc__" [Param "self" "" Nothing] "None")
    { fnBody = SExpr (ECall (selfAttr "_close") [])
        : [ s' | isShared allRes h
               , s' <- [ SIf (EBinOp "is not" (selfAttr "_lock") (EName "NULL"))
                             [ SExpr (ECall (EName "PyThread_free_lock") [selfAttr "_lock"])
                             , SAssign (selfAttr "_lock") (EName "NULL") ] ] ] }

enterMethod :: Func
enterMethod = (defFunc "__enter__" [Param "self" "T" Nothing] "T")
    { fnBody = [ SReturn (Just (EName "self")) ] }

exitMethod :: Func
exitMethod = (defFunc "__exit__" params "None")
    { fnBody = [ SExpr (ECall (selfAttr "_close") []) ] }
  where
    params =
        [ Param "self" "" Nothing
        , Param "exc_type" "type[BaseException] | None" Nothing
        , Param "exc_value" "BaseException | None" Nothing
        , Param "exc_traceback" "TracebackType | None" Nothing
        ]

ctorMethod :: SemanticModel -> [SResource] -> SResource -> SMethod -> Func
ctorMethod model allRes r m =
    (sigFunc ("_" <> shortName r m)
             (Param "self" "" Nothing : ctorParams model allRes r cm)
             (structName r <> "*")
             False)
    { fnBody = case lockedParent of
        Just (p, n) -> lockedCreate p n
        Nothing ->
            checkLenStmts model m ++ defaultOptions ++ argChecksOr model maybeNone (inputs m)
            ++ parentStmts ++ lockingStmts ++ cValueDecls model cm ++ errLeadIn ++ create
            ++ errCheck ++ [ SReturn (Just (EName "ptr")) ]
    }
  where
    cm = cmOf m
    call = ECall (EName (cFunctionName cm)) callArgs
    -- Lock the shared parent handle because C creation mutates parent state.
    lockedParent = listToMaybe
        [ (p, Text.toLower (I.resolvePathTarget allRes r t))
        | LowObject t _ <- lowArgs (lowerMapping model cm)
        , Just p <- [findRes model (I.resolvePathTarget allRes r t)]
        , isShared allRes p ]
    lockedCreate p n =
        errLeadIn
        ++ [ SCdef (structName p <> "*") (n <> "_ptr") (Just (EName "NULL"))
           , SCdef (structName r <> "*") "ptr" (Just (EName "NULL"))
           , SNogil
               [ lockAcquire (EAttr (EName n) "_lock")
               , SAssign (EName (n <> "_ptr")) (EAttr (EName n) "_ptr")
               , SIf (EBinOp "is not" (EName (n <> "_ptr")) (EName "NULL"))
                     [ SAssign (EName "ptr") call
                     -- Register with the parent before unlocking so a
                     -- concurrent close cannot free the parent first.
                     , SIf (EBinOp "is not" (EName "ptr") (EName "NULL"))
                           [ SAssign (selfAttr "_ptr") (EName "ptr")
                           , SGil ([ SAssign (selfAttr (parentField p)) (EName n)
                                   , SAssign (EAttr (EName n) (childField p r)) (EName "self") ]
                                   ++ installHandlersStmts allRes r) ] ]
               , lockRelease (EAttr (EName n) "_lock") ]
           , SIf (EBinOp "is" (EName (n <> "_ptr")) (EName "NULL"))
                 [SRaise (ECall (EAttr (EName "common") "UseAfterFreeException") [])] ]
        ++ errCheck ++ [ SReturn (Just (EName "ptr")) ]
    create
        | withoutGil model cm = [ SCdef (structName r <> "*") "ptr" Nothing, SNogil [SAssign (EName "ptr") call] ]
        | otherwise     = [ SCdef (structName r <> "*") "ptr" (Just call) ]
    -- Raise @UseAfterFreeException@ if the parent handle is already closed.
    parentStmts = concat
        [ [ SIf (EBinOp "is" (EAttr (EName n) "_ptr") (EName "NULL"))
                [SRaise (ECall (EAttr (EName "common") "UseAfterFreeException") [])]
          , SCdef (structName p <> "*") (n <> "_ptr") (Just (EAttr (EName n) "_ptr")) ]
        | LowObject t _ <- lowArgs (lowerMapping model cm)
        , Just p <- [findRes model (I.resolvePathTarget allRes r t)]
        , let n = Text.toLower (I.resolvePathTarget allRes r t) ]
    -- Always enable C locking (see 'K.lockingOptions'); allocate default
    -- options if @None@ was passed, then enable locking.
    lockingSetters = [ w | o <- K.lockingOptions model, Just w <- [propWrite o] ]
    defaultOptions =
        [ SIf (EBinOp "is" (EName n) (EName "None"))
              [SAssign (EName n) (ECall (EName (pyClass settings)) [])]
        | (n, settings) <- lockedOptions ]
    lockingStmts =
        [ SExpr (ECall (EName w) [EAttr (EName n) "_ptr", EName "True"])
        | (n, _) <- lockedOptions, w <- lockingSetters ]
    -- Pass NULL for other C handles.
    maybeNone =
        [ paramName p | p <- inputs m, SHandle h <- [paramType p], h /= "void"
        , paramName p `notElem` map fst lockedOptions ]
    lockedOptions =
        [ (paramName p, settings)
        | not (null lockingSetters)
        , p <- inputs m
        , SHandle h <- [paramType p]
        , settings <- K.handlesOfKind model SettingsHandle
        , resourceName settings == h ]
    callArgs =
        [ case src of
            LowAnyInput i | i < length semP, n <- paramName (semP !! i), n `elem` maybeNone ->
                ECond (EBinOp "is not" (EName n) (EName "None")) (EAttr (EName n) "_ptr") (EName "NULL")
            _ -> e
        | (src, e) <- zip (lowArgs (lowerMapping model cm)) (genCallArgs model allRes r cm "ptr" "error" True) ]
    semP = cSemParams cm
    (errLeadIn, errCheck) = case methodErrorType m of
        Just errC ->
            ( [ SCdef errC "error" (Just (EName (okMember model errC))) ]
            , [ SIf (EName "error") [ SRaise (raiseExc model errC "error") ] ] )
        Nothing -> ([], [])

-- | Several (prefix-nested) constructors become one @__init__@ with optional
-- tail parameters.
initMethods :: SemanticModel -> [SResource] -> SResource -> [Func]
initMethods model allRes r =
    case List.sortOn (length . inputs) (ctorsOf r) of
        []          -> []
        [c]         -> [ initMethod model allRes r c ]
        (c0 : rest)-> [ overloadedInit model allRes r c0 (last rest) ]

initMethod :: SemanticModel -> [SResource] -> SResource -> SMethod -> Func
initMethod model allRes r m = (defFunc "__init__" params "None")
    { fnBody =
        initGuard r
        ++ (if madeUnderParentLock model allRes r
            -- The helper constructor handles setup under the parent lock.
            then [ SExpr create ]
            else [ SAssign (EAttr (EName "self") "_ptr") create ]
                 ++ keepParentStmts model allRes r
                 ++ installHandlersStmts allRes r)
    }
  where
    cps = initParams model allRes r (cmOf m)
    params = Param "self" "" Nothing : cps
    create = ECall (EAttr (EName "self") ("_" <> shortName r m)) (map (EName . pmName) cps)

-- | True when construction must run under a shared parent lock.
madeUnderParentLock :: SemanticModel -> [SResource] -> SResource -> Bool
madeUnderParentLock model allRes r = maybe False (isShared allRes) (parentOf model allRes r)

overloadedInit :: SemanticModel -> [SResource] -> SResource -> SMethod -> SMethod -> Func
overloadedInit model allRes r short long = (defFunc "__init__" params "None")
    { fnBody =
        initGuard r
        ++ [ SIfElse (EBinOp "is not" (EName disc) (EName "None"))
              [ assignTo (shortName r long) longArgs ]
              [ assignTo (shortName r short) shortArgs ] ]
        ++ keepParentStmts model allRes r
        ++ installHandlersStmts allRes r
    }
  where
    minN     = length (inputs short)
    longP    = initParams model allRes r (cmOf long)
    params   = Param "self" "" Nothing : zipWith optionalise [0 ..] longP
    optionalise i p
        | i >= minN = optionalParam p
        | otherwise = p
    disc      = pmName (longP !! minN)
    longArgs  = map (EName . pmName) longP
    shortArgs = map (EName . pmName) (take minN longP)
    assignTo nm args =
        SAssign (EAttr (EName "self") "_ptr")
                (ECall (EAttr (EName "self") ("_" <> nm)) args)

optionalParam :: Param -> Param
optionalParam (Param n t _) =
    Param n (if "Optional[" `Text.isPrefixOf` t then t else "Optional[" <> t <> "]")
            (Just "None")

-- | Guard against initialising an instance more than once.
initGuard :: SResource -> [Stmt]
initGuard r =
    [ SIf (EBinOp "is not" (selfAttr "_ptr") (EName "NULL"))
          [SRaise (ECall (EName "RuntimeError") [EStr (pyClass r <> " can't be initialised twice")])] ]

-- | Store mutual references between child and parent (see 'childField') so the
-- parent closes the child first. Shared parents set this under lock in the
-- constructor.
keepParentStmts :: SemanticModel -> [SResource] -> SResource -> [Stmt]
keepParentStmts model allRes r =
    concat
        [ [ SAssign (selfAttr (parentField p)) (EName n)
          , SAssign (EAttr (EName n) (childField p r)) (EName "self") ]
        | Just p <- [parentOf model allRes r]
        , not (isShared allRes p)
        , let n = Text.toLower (resourceName p) ]

installHandlersStmts :: [SResource] -> SResource -> [Stmt]
installHandlersStmts allRes r =
    [ SExpr (ECall (EName "install_handlers") [EName "self", selfAttr "_ptr"])
    | hasEvents allRes r ]

--------------------------------------------------------------------------------
-- Action methods
--------------------------------------------------------------------------------

actionMethod :: SemanticModel -> [SResource] -> SResource -> SResource -> SMethod -> Func
actionMethod model allRes h res m = (defFunc (flatName h res m) params ret)
    { fnBody = loop (callBody model allRes res m) }
  where
    loop body
        | not (K.isLoopFunction model (methodName m)) || output m /= SVoid || not (hasEvents allRes h) = body
        | otherwise = body ++ [raisePending]
    raisePending = SExpr (ECall (selfAttr "_raise_pending") [])
    cm     = cmOf m
    params = Param "self" "" Nothing : callerParams model allRes res cm
    ret    = pyType model (result m)

--------------------------------------------------------------------------------
-- Calls on shared handles
--------------------------------------------------------------------------------

-- | Emit a method or property for a shared handle. The loop returns events
-- produced by callbacks.
lockedMember :: SemanticModel -> [SResource] -> SResource -> SResource -> Bool -> SMethod -> Func
lockedMember model allRes h res asProperty m
    | asProperty = (defFunc (flatName h res m) [Param "self" "" Nothing] (pyType model (result m)))
        { fnDecorators = ["property"], fnBody = lockedBody model allRes h res Nothing m }
    | otherwise = (defFunc (flatName h res m) (Param "self" "" Nothing : callerParams model allRes res (cmOf m)) ret)
        { fnBody = lockedBody model allRes h res Nothing m }
  where
    ret | isLoop model m = "list[events.Event]"
        | otherwise      = pyType model (result m)

isLoop :: SemanticModel -> SMethod -> Bool
isLoop model m = K.isLoopFunction model (methodName m) && output m == SVoid

lockedPropertyFuncs :: SemanticModel -> [SResource] -> SResource -> SResource -> SProperty -> [Func]
lockedPropertyFuncs model allRes h res prop
    | badPropType (propType prop) = []
    | otherwise = getter ++ setter
  where
    method fn = List.find ((== fn) . methodName) (methods res)
    selfP = Param "self" "" Nothing
    idParams = [ Param (idParamName model r) (resourceIdCName model (resourceName r)) Nothing
               | r <- pathIdResources model allRes res ]
    asProp = isHandle res && null idParams
    ty = pyType model (propType prop)
    getter = case propRead prop >>= method of
        Nothing -> []
        Just r
            | asProp -> [ (defFunc (propPyName prop) [selfP] ty)
                            { fnDecorators = ["property"], fnBody = body r } ]
            | otherwise -> [ (defFunc (flatPrefix h res <> "get_" <> propName prop) (selfP : idParams) ty)
                               { fnBody = body r } ]
    setter = case propWrite prop >>= method of
        Just w | valueP : _ <- map (pyParam model) (inputs w) ->
            if asProp
                then [ (defFunc (propPyName prop) [selfP, valueP] "None")
                         { fnDecorators = [propPyName prop <> ".setter"], fnBody = body w } ]
                else [ (defFunc (flatPrefix h res <> "set_" <> propName prop) (selfP : idParams ++ [valueP]) "None")
                         { fnBody = body w } ]
        _ -> []
    body = lockedBody model allRes h res (propSize prop)

-- | Emit a call on a shared handle. We prepare C arguments under the GIL,
-- release the GIL to call C under the handle lock (raising if closed), and
-- build the result under the GIL. Buffers are sized, allocated, and filled
-- under one lock to prevent size changes between calls.
lockedBody :: SemanticModel -> [SResource] -> SResource -> SResource -> Maybe Text -> SMethod -> [Stmt]
lockedBody model allRes _h res sizeFn m =
    sizingDecls model m ++ checkLenStmts model m ++ argChecks model (inputs m)
    ++ cArgDecls model allRes res cm
    ++ outDecls
    ++ [ SNogil ( SExpr (ECall (selfAttr "_acquire") []) : cBody ++ [ SExpr (ECall (selfAttr "_release") []) ] ) ]
    ++ post
  where
    cm = cmOf m
    call = ECall (EName (cFunctionName cm)) args
    args = cCallArgs model allRes res cm
    errC = methodErrorType m
    errDecl = [ SCdef e "err" (Just (EName (okMember model e))) | Just e <- [errC] ]
    hasBuffer = any isBufferPtr (lowArgs (lowerMapping model cm))
    -- Returning @false@ without an error enum means the lookup failed (missing
    -- conference).
    missing = hasBuffer && cReturnType cm == SBool && errC == Nothing && not (null pathIds)
    elemC = maybe "uint8_t" elemCType (bufferElem (output m))
    outDecls
        | hasBuffer =
            errDecl
            ++ [ SCdef "size_t" "size" (Just (EInt 0))
               , SCdef (elemC <> "*") "buf" (Just (EName "NULL")) ]
            ++ [ SCdef "bool" "found" (Just (EName "False")) | missing ]
        | result m /= SVoid = errDecl ++ [ SCdef (cType model (output m)) "res" (Just (ECast (cType model (output m)) (EInt 0))) ]
        | otherwise = errDecl
    cBody
        | hasBuffer =
            SAssign (EName "size") sizeExpr
            : unlessErr
                [ SAssign (EName "buf") (ECast (elemC <> "*") (ECall (EName "malloc")
                      [EBinOp "*" (ECond (EBinOp ">" (EName "size") (EInt 0)) (EName "size") (EInt 1))
                                  (ECall (EName "sizeof") [EName elemC])]))
                , SIf (EBinOp "is not" (EName "buf") (EName "NULL"))
                      [ if missing then SAssign (EName "found") call else SExpr call ] ]
        | result m /= SVoid = [ SAssign (EName "res") call ]
        | otherwise = [ SExpr call ]
    -- Skip buffer allocation if the size query failed.
    unlessErr body
        | isJust errC && sizerFails = [ SIf (ENot (EName "err")) body ]
        | otherwise                 = body
    (sizeExpr, sizerFails) = case output m of
        SFixedBytes sz _  -> (cSizer sz, False)
        SFixedList _ sz _ -> (cSizer sz, False)
        _ -> case cSizeFunctionName cm <|> sizeFn of
            Just f  -> (ECall (EName f) [ e | (src, e) <- zip (lowArgs (lowerMapping model cm)) args, structuralArg src ], True)
            Nothing -> (EInt 0, False)
    pathIds = [ EName (idParamName' model (I.resolvePathTarget allRes res n)) | LowId n <- lowArgs (lowerMapping model cm) ]
    freeing e = [ SExpr (ECall (EName "free") [EName "buf"]), SRaise e ]
    post
        | hasBuffer =
            [ SIf (EName "err") (freeing (raiseExc model e "err")) | Just e <- [errC] ]
            ++ [ SIf (ENot (EName "found")) (freeing (ECall (EName "KeyError") (case pathIds of
                    [i] -> [i]
                    is  -> [ETuple is | not (null is)]))) | missing ]
            ++ [ SReturn (Just (ECall (EName (bufferTakerName elemC)) [EName "buf", EName "size"])) ]
        | isLoop model m =
            [ SCdef "object" "result" (Just (selfAttr "_events"))
            , SAssign (selfAttr "_events") (EList [])
            , SReturn (Just (EName "result")) ]
        | result m /= SVoid =
            [ SIf (EName "err") [SRaise (raiseExc model e "err")] | Just e <- [errC] ]
            ++ [ SReturn (Just (wrapResult model (output m) (EName "res"))) ]
        | otherwise = [ SIf (EName "err") [SRaise (raiseExc model e "err")] | Just e <- [errC] ]

isBufferPtr :: LowArg -> Bool
isBufferPtr = \case
    LowOutput{} -> True
    _           -> False

-- | C output buffer element type: bytes or integers (ids are @uint32_t@).
bufferElem :: SType -> Maybe SType
bufferElem = \case
    SBytes            -> Just (SUInt 8)
    SFixedBytes{}     -> Just (SUInt 8)
    SList el          -> Just (number el)
    SFixedList el _ _ -> Just (number el)
    _                 -> Nothing
  where
    number = \case
        SResourceId _ -> SUInt 32
        SScalar _ b   -> b
        t             -> t

bufferTakerName :: Text -> Text
bufferTakerName c = "_take_" <> c

-- | Convert a C buffer to @bytes@ or @list@, then free it.
bufferTaker :: SType -> [Text]
bufferTaker el =
    [ ""
    , "cdef " <> ty <> " " <> bufferTakerName c <> "(" <> c <> "* buf, size_t size):"
    , "    if buf is NULL:"
    , "        raise MemoryError()"
    , "    try:"
    , "        return " <> (if el == SUInt 8 then "buf[:size]" else "[buf[i] for i in range(size)]")
    , "    finally:"
    , "        free(buf)"
    ]
  where
    c = elemCType el
    ty = if el == SUInt 8 then "bytes" else "list"

-- | Python name for an ID parameter (e.g. @friend_number@).
idParamName' :: SemanticModel -> Text -> Text
idParamName' model r = Text.toLower (maybe (r <> "_Number") idName (K.resourceIdType model r))

-- | Prepare C argument values under the GIL. Convert bytes, numbers, IDs,
-- strings, and handles into C parameters.
cArgDecls :: SemanticModel -> [SResource] -> SResource -> CFunctionMapping -> [Stmt]
cArgDecls model _allRes _res cm =
    take 1 [ SCdef "void*" "me" (Just (ECast "void*" (EName "self"))) | LowUserData <- lowArgs (lowerMapping model cm) ]
    ++ concatMap decl (cSemParams cm)
  where
    sized = map paramName (sizingParams (cSemParams cm))
    decl p = case paramType p of
        t | Just (el, _) <- numericArray t ->
            [ SCdef ("const " <> cType model el <> "[::1]") (n <> "_arr") (Just (EName n))
            , SCdef ("const " <> cType model el <> "*") (n <> "_ptr")
                (Just (ECond (EBinOp ">" (EIndex (EAttr (EName (n <> "_arr")) "shape") (EInt 0)) (EInt 0))
                             (EAddr (EIndex (EName (n <> "_arr")) (EInt 0))) (EName "NULL"))) ]
        t | isBytes t ->
            SCdef "const uint8_t*" (n <> "_ptr")
                (Just (if optionalBytes p
                       then ECond (isNotNone p) (ECast "const uint8_t*" (EName n)) (EName "NULL")
                       else EName n))
            : [ SCdef "size_t" (n <> "_len")
                    (Just (if optionalBytes p
                           then ECond (isNotNone p) (ECall (EName "len") [EName n]) (EInt 0)
                           else ECall (EName "len") [EName n]))
              | t == SBytes ]
        SString -> [ SCdef "const char*" (n <> "_cstr") (Just (if optionalString p
            then ECond (isNotNone p) (ECast "const char*" (EName (n <> "_bytes"))) (EName "NULL")
            else EName (n <> "_bytes"))) ]
        SEnum _ -> []
        SResourceId _ -> []
        SHandle h' ->
            [ SCdef (resCName model h' <> "*") (n <> "_ptr") (Just (EAttr (EName n) "_ptr")) ]
        t | n `elem` sized -> []
          | otherwise      -> [ SCdef (cType model t) (n <> "_c") (Just (EName n)) ]
      where
        n = paramName p

-- | Call arguments built from 'cArgDecls' values.
cCallArgs :: SemanticModel -> [SResource] -> SResource -> CFunctionMapping -> [Expr]
cCallArgs model allRes res cm = snd (List.mapAccumL step Nothing (lowArgs (lowerMapping model cm)))
  where
    semP = cSemParams cm
    step prev = \case
        LowThis _ -> (prev, selfAttr "_ptr")
        LowObject _ _ -> (prev, selfAttr "_ptr")
        LowId n -> (prev, EName (idParamName' model (I.resolvePathTarget allRes res n)))
        LowAnyInput i
            | i < length semP -> let p = semP !! i in (Just (paramName p), cArg p)
            | otherwise       -> (prev, EName "NULL")
        LowLength _ -> (prev, EName (fromMaybe "data" prev <> "_len"))
        LowError -> (prev, EAddr (EName "err"))
        LowOutput _ -> (prev, EName "buf")
        LowUserData -> (prev, EName "me")
        LowConstant v -> (prev, EInt (fromIntegral v))
    cArg p = case paramType p of
        t | isJust (numericArray t) || isBytes t -> EName (n <> "_ptr")
        SString -> EName (n <> "_cstr")
        SEnum e -> ECast (enumCName model e) (EName (n <> "_val"))
        SHandle _ -> EName (n <> "_ptr")
        SResourceId _ -> EName n
        _ -> EName (n <> "_c")
      where
        n = paramName p

-- | Compute a constant size expression matching C.
cSizer :: SizeExpr -> Expr
cSizer = \case
    SizeNum n -> EInt n
    SizeVar v
        | isUpperConst v -> ECall (EName (Text.toLower v)) []
        | otherwise      -> EName (v <> "_c")
    SizeOp op a b -> EBinOp (Text.singleton op) (cSizer a) (cSizer b)
    SizeCall f as -> ECall (EName f) (map cSizer as)

moduleFns :: SemanticModel -> [SResource] -> SResource -> [Func]
moduleFns model allRes r =
    [ (defFunc (modName m) (callerParams model allRes r (cmOf m)) (pyType model (result m)))
        { fnBody = callBody model allRes r m }
    | m <- ownMethods model r
    , methodRole m == StaticRole
    , not (null (inputs m))
    , not (touchesOpaque m)
    ]
  where
    modName m = fromMaybe (methodName m) (Text.stripPrefix (rootNamespace model <> "_") (methodName m))

callerParams :: SemanticModel -> [SResource] -> SResource -> CFunctionMapping -> [Param]
callerParams model allRes res cm = mapMaybe pick (lowArgs (lowerMapping model cm))
  where
    semP = cSemParams cm
    derived = [ paramName (semP !! i) | LowCount i _ _ <- lowArgs (lowerMapping model cm) ]
    pick = \case
        LowId n ->
            let tgt = I.resolvePathTarget allRes res n
            in Just (Param (idParamName' model tgt)
                           (resourceIdCName model tgt) Nothing)
        LowAnyInput n | n < length semP, paramName (semP !! n) `notElem` derived -> Just (pyParam model (semP !! n))
        _ -> Nothing

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

badPropType :: SType -> Bool
badPropType = \case
    SCallback{} -> True
    SHandle{}   -> True
    _           -> False

propertyFuncs :: SemanticModel -> [SResource] -> SResource -> SResource -> SProperty -> [Func]
propertyFuncs model allRes h res prop
    | propRead prop == Nothing    = []
    | badPropType (propType prop) = []
    | otherwise                   = getter ++ setter
  where
    ty       = (propType prop)
    isBuf    = isBufferType ty
    rErr     = accessorErr res (propRead prop)
    wErr     = accessorErr res (propWrite prop)
    -- Match buffer getters filling a buffer or returning a pointer
    -- (tox_options_get_savedata_data).
    getterNullable = maybe False methodReturnNullable
        (propRead prop >>= \fn -> List.find ((== fn) . methodName) (methods res))
    getterReturnsPtr = case propRead prop of
        Just fn -> case List.find ((== fn) . methodName) (methods res) of
            Just m  -> isBufferType (cReturnType (cmOf m))
            Nothing -> False
        Nothing -> False
    idParams = [ Param (idParamName model r) (resourceIdCName model (resourceName r)) Nothing
               | r <- pathIdResources model allRes res ]
    idArgs   = map (EName . pmName) idParams
    asProp   = isHandle res && null idParams
    selfP    = Param "self" "" Nothing
    selfGet  = ECall (EAttr (EName "self") "_get") []

    errArg  e = [ EAddr (EName "err") | e /= Nothing ]
    errDecl e = [ SCdef ec "err" (Just (EName (okMember model ec))) | Just ec <- [e] ]
    errChk  e = [ SIf (EName "err") [ SRaise (raiseExc model ec "err") ] | Just ec <- [e] ]

    getter
        | asProp =
            [ (defFunc (propPyName prop) [selfP] (pyType model ty))
                { fnDecorators = ["property"], fnBody = readBody } ]
        | otherwise =
            [ (defFunc (flatPrefix h res <> "get_" <> propName prop)
                       (selfP : idParams) (pyType model ty))
                { fnBody = readBody } ]

    setter = case propWrite prop of
        Nothing          -> []
        Just fn | asProp ->
            [ (defFunc (propPyName prop) [selfP, valueP] "None")
                { fnDecorators = [propPyName prop <> ".setter"]
                , fnBody = writeBody fn } ]
        Just fn ->
            [ (defFunc (flatPrefix h res <> "set_" <> propName prop)
                       (selfP : idParams ++ [valueP]) "None")
                { fnBody = writeBody fn } ]
    valueP = Param (propName prop) (pyType model ty) Nothing

    readBody = case (cGetter res prop, isBuf) of
        (Nothing, _)     -> [ SPass ]
        (Just fn, False) | ty == SString, getterNullable ->
            [ SCdef (cRetText model ty) "res" (Just (ECall (EName fn) (selfGet : idArgs)))
            , SReturn (Just (ECond (EBinOp "is not" (EName "res") (EName "NULL")) (wrapResult model ty (EName "res")) (EStr "")))
            ]
        (Just fn, False) -> case rErr of
            Nothing ->
                [ SReturn (Just (wrapResult model ty
                    (ECall (EName fn) (selfGet : idArgs)))) ]
            Just _ ->
                errDecl rErr
                ++ [ SCdef (cType model ty) "res"
                       (Just (ECall (EName fn) (selfGet : idArgs ++ errArg rErr))) ]
                ++ errChk rErr
                ++ [ SReturn (Just (wrapResult model ty (EName "res"))) ]
        (Just fn, True) | getterReturnsPtr ->
            [ SCdef "const uint8_t*" "data" (Just (ECall (EName fn) (selfGet : idArgs)))
            , SCdef "size_t" "length" (Just sizeExpr)
            , SIf (EBinOp "or" (EBinOp "is" (EName "data") (EName "NULL")) (EBinOp "==" (EName "length") (EInt 0)))
                  [SReturn (Just (EBytes ""))]
            , SReturn (Just (ESlice (EName "data") Nothing (Just (EName "length")))) ]
        (Just _, True) ->
            errDecl rErr
            ++ [ SCdef "size_t" "size" (Just sizeExpr) ]
            -- Only a size function can have set the error.
            ++ (if sizeChecks then errChk rErr else [])
            ++ allocBuffer bufElemC
            ++ [ STryFinally
                   ( fill
                     ++ errChk rErr
                     ++ [ SReturn (Just bufResult) ] )
                   [ SExpr (ECall (EName "free") [EName "buf"]) ] ]
      where
        (bufElemC, bufIsList) = case ty of
            SList el          -> (cType model el, True)
            SFixedList el _ _ -> (cType model el, True)
            _                 -> ("uint8_t", False)
        reader = propRead prop >>= \f -> List.find ((== f) . methodName) (methods res)
        fillCall = ECall (EName (fromMaybe "" (cGetter res prop))) (selfGet : idArgs ++ [EName "buf"] ++ errArg rErr)
        -- Returning @false@ with no error enum means there is no such item.
        fill = case reader of
            Just r | cReturnType (cmOf r) == SBool, rErr == Nothing ->
                [ SIf (ENot fillCall) [SRaise (ECall (EName "KeyError") (case idArgs of
                    [i] -> [i]
                    is  -> [ETuple is | not (null is)]))] ]
            _ -> [ SExpr fillCall ]
        bufResult | bufIsList = EListComp (EIndex (EName "buf") (EName "i")) "i" (ECall (EName "range") [EName "size"])
                  | otherwise = ESlice (EName "buf") Nothing (Just (EName "size"))
        sizeChecks = case (ty, propSize prop) of
            (SFixedBytes{}, _) -> False
            (_, Just _)        -> True
            _                  -> False
        -- Only a variable-length buffer needs its size function.
        sizeExpr = case ty of
            SFixedBytes s _ -> sizerExpr s
            _ -> case propSize prop of
                Just sz -> ECall (EName sz) (selfGet : idArgs ++ errArg rErr)
                Nothing -> EInt 0

    writeBody fn
        -- Make C copy the strings and bytes first (Python frees its buffer after
        -- this).
        | borrows, Just owned <- ownedSetter =
            prologue
            ++ [ SExpr (ECall (EName owned) [selfGet, EName "True"])
               , SIf (ENot call) [SRaise (ECall (EName "MemoryError") [])]
               ]
        | otherwise = prologue ++ errDecl wErr ++ [SExpr call] ++ errChk wErr
      where
        valueParam = SParameter { paramName = propName prop, paramType = ty, paramConstness = T.ConstThis, paramConstants = [], paramNullable = False, paramLength = Nothing }
        prologue = argChecks model [valueParam]
        call = ECall (EName fn) (selfGet : idArgs ++ valueArgs ++ errArg wErr)
        borrows = ty `elem` [SString, SBytes] && setterFails fn
        setterFails f = maybe False ((== SBool) . output) (List.find ((== f) . methodName) (methods res))
        ownedSetter = List.find (`elem` K.alwaysOnOptions model) (properties res) >>= propWrite
        -- Pass NULL for empty buffers so C avoids @malloc(0)@ failures.
        valueArgs
            | isBuf, borrows, isJust ownedSetter = [ ECond (EBinOp "!=" (ECall (EName "len") [EName (propName prop)]) (EInt 0))
                                       (ECast "const uint8_t*" (EName (propName prop))) (EName "NULL")
                               , ECall (EName "len") [EName (propName prop)] ]
            | isBuf     = [ EName (propName prop), ECall (EName "len") [EName (propName prop)] ]
            | otherwise = [ argExpr model valueParam ]

propPyName :: SProperty -> Text
propPyName prop = fromMaybe nm (Text.stripPrefix "self_" nm)
  where nm = propName prop

wrapResult :: SemanticModel -> SType -> Expr -> Expr
wrapResult model ty e = case ty of
    SEnum n -> ECall (EName (pyEnumName model (enumCName model n))) [e]
    SString -> ECall (EAttr e "decode") [EStr "utf-8"]
    _       -> e

-- | Validate call arguments up front: open handles, valid enum values, and
-- strings without NUL bytes.
argChecks :: SemanticModel -> [SParameter] -> [Stmt]
argChecks model = argChecksOr model []

-- | Like 'argChecks', also taking the handles that may be @None@ (a
-- constructor's @Optional@ ones). Cython disallows @None@ for all others.
argChecksOr :: SemanticModel -> [Text] -> [SParameter] -> [Stmt]
argChecksOr model maybeNone ps =
    [ SIf (if n `elem` maybeNone then EBinOp "and" (EBinOp "is not" (EName n) (EName "None")) closed else closed)
          [SRaise (ECall (EAttr (EName "common") "UseAfterFreeException") [])]
    | p <- ps, SHandle h <- [paramType p], h /= "void"
    , let n = paramName p
          closed = EBinOp "is" (EAttr (EName n) "_ptr") (EName "NULL") ]
    ++ [ SCdef "int" (paramName p <> "_val") (Just (ECall (EName (pyEnumName model (enumCName model n))) [EName (paramName p)]))
    | p <- ps, SEnum n <- [paramType p] ]
    ++ [ SCdef "bytes" (paramName p <> "_bytes")
               (Just (if optionalString p
                      then ECond (isNotNone p) encoded (EName "None")
                      else encoded))
       | p <- ps, paramType p == SString
       , let encoded = ECall (EAttr (EName "common") "encode_cstr") [EStr (paramName p), EName (paramName p)] ]

-- | C expression for a parameter after 'argChecks'.
argExpr :: SemanticModel -> SParameter -> Expr
argExpr model p = case paramType p of
    SEnum n -> ECast (enumCName model n) (EName (paramName p <> "_val"))
    SString -> EName (paramName p <> "_bytes")
    t       -> coerceArg model t (EName (paramName p))

coerceArg :: SemanticModel -> SType -> Expr -> Expr
coerceArg model ty e = case ty of
    SEnum n        -> ECast (enumCName model n) e
    SString        -> ECall (EAttr e "encode") [EStr "utf-8"]
    SHandle "void" -> e
    -- Not @_get()@: calling a @cdef@ method across modules trips UBSan's
    -- @-fsanitize=function@ (SIGILL). 'argChecks' already raised for a freed
    -- one.
    SHandle _      -> EAttr e "_ptr"
    _              -> e

--------------------------------------------------------------------------------
-- Events
--------------------------------------------------------------------------------

-- | Generate @handle_*@ C callbacks that acquire the GIL (C may invoke them
-- from another thread) and append Python events to @_events@. User code never
-- runs inside C callbacks; the iterate loop returns events afterwards.
-- Unraisable exceptions (like out-of-memory) go to @sys.unraisablehook@.
eventTrampolines :: SemanticModel -> [SResource] -> SResource -> SEvent -> [Func]
eventTrampolines model _allRes h ev =
    [ (sigFunc ("handle_" <> eventName ev) cParams "void" False)
        { fnExcept = NoExceptWithGil
        , fnBody =
            -- Build the event before looking up the list. The event loop may
            -- replace the list while Python runs.
            [ SAssign (EName "event") (ECall (EAttr (EName "events") (eventClassName ev)) (map eventArg (eventFields ev)))
            , SExpr (ECall (EAttr (EAttr (ECast (pyClass h) (EName userData)) "_events") "append") [EName "event"])
            ]
        }
    ]
  where
    cParams = case List.find ((== cCallback ev) . cbCName) (callbacks model) of
        Just cb -> expandedCbParams model (cbParams cb)
        Nothing ->
            cParam model T.MutableThis (SHandle (resourceName h)) (Text.toLower (resourceName h))
            : expandedCbParams model (eventParams ev)
            ++ [ Param "user_data" "void*" Nothing ]
    userData = maybe "user_data" pmName (listToMaybe (reverse cParams))
    orEmpty p e = ECond (EBinOp "is not" (EName (paramName p)) (EName "NULL")) e (EBytes "")
    eventArg p = case paramType p of
        SBytes -> orEmpty p (ESlice (EName (paramName p)) Nothing (Just (EName (paramName p <> "_length"))))
        t | Just (w, ht, stride) <- planeOf t ->
            ECall (EName "_copy_plane") [EName (paramName p), sizerExpr w, sizerExpr ht, EName stride]
        SFixedBytes sz _ -> orEmpty p (ESlice (EName (paramName p)) Nothing (Just (sizerExpr sz)))
        t | Just (el, sz) <- numericArray t ->
            ECall (EName (arrayCopierName el)) [EName (paramName p), sizerExpr sz]
        SEnum n -> ECall (EName (pyEnumName model (enumCName model n))) [EName (paramName p)]
        _ | Just e <- flagsParam model ev p ->
            ECall (EName (pyEnumName model (enumName e))) [EName (paramName p)]
        _ -> EName (paramName p)

installHandlers :: SemanticModel -> SResource -> [SEvent] -> Func
installHandlers _model h evs =
    (sigFunc "install_handlers"
             [ Param "self" (pyClass h) Nothing, Param "ptr" (structName h <> "*") Nothing ]
             "void" False)
    { fnExcept = NoExcept
    , fnBody =
        [ SExpr (ECall (EName (eventRegistrar ev))
                       ( [ EName "ptr", EName ("handle_" <> eventName ev) ]
                         ++ [ ECast "void*" (EName "self") | eventHasUserData ev ] ))
        | ev <- evs ]
    }

-- | Event class name: @FriendMessageEvent@.
eventClassName :: SEvent -> Text
eventClassName ev = pascalName (eventName ev) <> "Event"

-- | List events for package handles.
pkgEvents :: SemanticModel -> [SResource] -> [SEvent]
pkgEvents model pkgRes =
    concatMap events (concatMap (membersOf (resources model)) (filter isHandle pkgRes))

-- | Generate plain Python @events.py@ (directly readable by mypy) with frozen
-- dataclasses for @match@ support and the event union type.
genEvents :: SemanticModel -> [SEvent] -> Text
genEvents model evs = Text.unlines $
    [ "from __future__ import annotations"
    , ""
    , "from dataclasses import dataclass"
    , "from typing import TYPE_CHECKING"
    , "from typing import Union"
    , ""
    , "if TYPE_CHECKING:" ]
    ++ [ "    from " <> m <> " import " <> n | (m, n) <- imports ]
    ++ concat
        [ [ "", "", "@dataclass(frozen=True, slots=True)"
          , "class " <> eventClassName ev <> ":" ]
          ++ [ "    " <> paramName p <> ": " <> fieldType ev p | p <- eventFields ev ]
        | ev <- evs ]
    ++ [ "", "", "Event = Union[" ]
    ++ [ "    " <> eventClassName ev <> "," | ev <- evs ]
    ++ [ "]" ]
  where
    fieldType ev p = case paramType p of
        t | isJust (numericArray t)         -> "array[int]"
        SResourceId n                       -> idPyName model n
        _ | Just e <- flagsParam model ev p -> pyEnumName model (enumName e)
        t                                   -> pyType model t
    imports = List.sort $ List.nub $ concat
        [ case paramType p of
            SResourceId n -> [(rootModule model, idPyName model n)]
            SEnum n -> [ (moduleOf (enumFile e), pyEnumName model (enumName e)) | Just e <- [findEnum model n] ]
            t | isJust (numericArray t) -> [("array", "array")]
            _ | Just e <- flagsParam model ev p -> [(moduleOf (enumFile e), pyEnumName model (enumName e))]
            _ -> []
        | ev <- evs, p <- eventFields ev ]
    moduleOf f = case List.find ((headerOf f `elem`) . pkgFiles) (packages model) of
        Just pkg -> pythonPackage (targets model) <> "." <> Text.replace "/" "." (Text.pack (pkgBase pkg))
        Nothing  -> rootModule model

-- | Find the @FlagsEnum@ backing a callback integer parameter (like call
-- state). Value enums stay @int@ because clients use custom values.
flagsParam :: SemanticModel -> SEvent -> SParameter -> Maybe SEnumModel
flagsParam model ev p = do
    e <- K.enumParam model (cCallback ev, paramName p) >>= findEnum model
    if enumKind e == FlagsEnum then Just e else Nothing

--------------------------------------------------------------------------------
-- Stubs
--------------------------------------------------------------------------------

-- | Generate @.pyi@ type stubs for the @.pyx@ extension, including @def@
-- methods, properties, constants, @NewType@ ids, and package enums.
genStub :: SemanticModel -> Pkg -> [SResource] -> Module -> Text
genStub model pkg pkgRes (Module _ items) = Text.unlines $
    List.sort (List.nub (fixedImports ++ rootImports)) ++ body
  where
    allRes = resources model
    pkgCbs = [ cb | cb <- callbacks model, filePkg model (cbFile cb) == Just (pkgName pkg) ]
    pkgEnums = enumsFor model pkgRes pkgCbs
    body =
        concat [ stubEnum e | e <- pkgEnums ]
        ++ concatMap stubItem items
    stubEnum e
        | enumKind e == ErrorEnum =
            [ "", "class " <> name <> "(ApiException):", "    class Code(enum.IntEnum):" ]
            ++ members "        "
            ++ [ "    code: " <> name <> ".Code" ]
        | otherwise =
            [ "", "class " <> name <> "(enum." <> (if enumKind e == FlagsEnum then "IntFlag" else "IntEnum") <> "):" ]
            ++ members "    "
      where
        name = pyEnumName model (enumName e)
        members ind =
            [ ind <> enumMemberName m <> " = " <> tshow (enumMemberValue m)
            | m <- enumMembers e, not (enumKind e == ErrorEnum && enumMemberValue m == 0) ]
    stubItem = \case
        ClassDef c
            | not (clsCdef c) -> [ "", "class " <> clsName c <> "(" <> Text.intercalate ", " (clsBases c) <> "): ..." ]
            | otherwise -> [ "", "class " <> clsName c <> ":" ]
                ++ concat [ map ("    " <>) (stubFunc f) | FuncDef f <- clsItems c, isStubbed f ]
        FuncDef f | isStubbed f -> "" : stubFunc f
        Assign n ann e
            | ECall (EName "NewType") _ <- e -> [ n <> " = NewType(\"" <> n <> "\", int)" ]
            | not (Text.null ann) -> [ n <> ": " <> ann ]
        _ -> []
    isStubbed f = fnKind f == KindDef && fnName f `notElem` ["__cinit__", "__dealloc__"]
    stubFunc f =
        map ("@" <>) (fnDecorators f)
        ++ [ "def " <> fnName f <> "(" <> Text.intercalate ", " (map stubParam (fnParams f)) <> ") -> " <> ret f <> ": ..." ]
    ret f
        | fnName f == "__enter__" = "Self"
        | Text.null (fnRet f)     = "None"
        | otherwise               = stubType model (fnRet f)
    stubParam (Param n t d)
        | n == "self" = n
        | otherwise   = n <> (if Text.null t then "" else ": " <> stubType model t) <> maybe "" (const " = ...") d
    fixedImports =
        [ "import enum" | not (null pkgEnums) ]
        ++ [ "from array import array" | uses "array[" ]
        ++ [ "from types import TracebackType" | uses "TracebackType" ]
        ++ [ "from typing import NewType" | uses "NewType(" ]
        ++ [ "from typing import Optional" | uses "Optional[" ]
        ++ [ "from typing import Self" | uses "Self" ]
        ++ [ "from " <> pythonPackage (targets model) <> " import common" ]
        ++ [ "from " <> pythonPackage (targets model) <> "." <> pkgName pkg <> " import events" | uses "events." ]
    -- Import the root class and ids for non-root packages.
    rootImports =
        [ "from " <> rootModule model <> " import " <> n
        | not (any isRoot pkgRes)
        , n <- pyClass' : map (pascalName . idName) (idTypes model)
        , usesWord n ]
    pyClass' = maybe "" pyClass (List.find isRoot allRes)
    rendered = Text.unlines (concatMap stubItem items)
    uses t = t `Text.isInfixOf` rendered
    usesWord n = n `elem` stubWords rendered

-- | Extract identifier words to find names used in a stub.
stubWords :: Text -> [Text]
stubWords = Text.split (\c -> not (isAlphaNum c || c == '_'))

-- | Format a type for Python type checkers. This maps IDs to NewTypes and
-- numeric arrays to ints.
stubType :: SemanticModel -> Text -> Text
stubType model t = Text.concat (map word (Text.groupBy sameKind t))
  where
    sameKind a b = isIdent a == isIdent b
    isIdent c = isAlphaNum c || c == '_'
    word w
        | Just it <- List.find ((== w) . idCName) (idTypes model) = pascalName (idName it)
        | w == "array" = "array[int]"
        | otherwise = w

--------------------------------------------------------------------------------
-- Module-level constants
--------------------------------------------------------------------------------

-- | Emit @VERSION@ (when @lib_version_major@ exists) and integer constants from
-- zero-argument C size and limit functions.
moduleConsts :: SemanticModel -> [SResource] -> [Item]
moduleConsts model handles =
    [ Assign "VERSION" "str" (EBinOp "%" (EStr "%d.%d.%d") (ETuple [ ECall (EName v) [] | v <- versionParts ]))
    | hasVersion ]
    ++ [ Assign (Text.toUpper (stripRoot (methodName m))) "int"
                (ECall (EName (methodName m)) [])
       | m <- consts, not (isVersionPart m) ]
  where
    consts =
        [ m | h <- handles, m <- methods h
        , methodRole m == StaticRole, null (inputs m), isUIntOut (output m) ]
    root = rootNamespace model
    versionParts = K.versionParts model
    hasVersion = any ((`elem` take 1 versionParts) . methodName) consts
    isVersionPart m = methodName m `elem` versionParts
    stripRoot n = fromMaybe n (Text.stripPrefix (root <> "_") n)
    isUIntOut = \case SUInt _ -> True; _ -> False

--------------------------------------------------------------------------------
-- Method body shapes
--------------------------------------------------------------------------------

callBody :: SemanticModel -> [SResource] -> SResource -> SMethod -> [Stmt]
callBody model allRes res m = sizingDecls model m ++ checkLenStmts model m ++ argChecks model (inputs m) ++ viewDecls ++ cValueDecls model cm ++ body
  where
    body | hasBuffer = bufferShape
         | otherwise = case methodErrorType m of
             Just errC -> scalarErrShape errC
             Nothing   -> noErrShape
    -- Pass a pointer to the first element because the buffer is contiguous.
    viewDecls =
        [ SCdef ("const " <> cType model el <> "[::1]") (paramName p <> "_arr")
                (Just (EName (paramName p)))
        | p <- inputs m, Just (el, _) <- [numericArray (paramType p)] ]
    cm        = cmOf m
    cfunc     = cFunctionName cm
    hasBuffer = any isBufPtr (lowArgs (lowerMapping model cm))
    isBufPtr (LowOutput _) = True
    isBufPtr _             = False

    sizeInit = case output m of
        SFixedBytes s _ -> sizerExpr s
        _ -> case cSizeFunctionName cm of
            Just sz -> ECall (EName sz) sizeArgs
            Nothing -> EInt 0
    sizeArgs =
        [ e | (src, e) <- zip (lowArgs (lowerMapping model cm)) (genCallArgs model allRes res cm "buf" "err" False)
            , structuralArg src ]

    args v = genCallArgs model allRes res cm "buf" v False

    (bufElemC, bufIsList) = case output m of
        SList el          -> (cType model el, True)
        SFixedList el _ _ -> (cType model el, True)
        _                 -> ("uint8_t", False)
    bufResult | bufIsList = EListComp (EIndex (EName "buf") (EName "i")) "i" (ECall (EName "range") [EName "size"])
              | otherwise = ESlice (EName "buf") Nothing (Just (EName "size"))

    -- With path ids, returning @false@ without an error enum means missing
    -- entry (unknown conference); without path ids (@tox_hash@), @false@ only
    -- checks NULL.
    missing = cReturnType cm == SBool && methodErrorType m == Nothing && not (null pathIds)
    pathIds = [ EName (idParamName' model (I.resolvePathTarget allRes res n)) | LowId n <- lowArgs (lowerMapping model cm) ]
    keyError = SRaise (ECall (EName "KeyError") (case pathIds of
        [i] -> [i]
        is  -> [ETuple is | not (null is)]))

    bufferShape =
        [ SCdef errC "err" (Just (EName (okMember model errC))) | Just errC <- [methodErrorType m] ]
        ++ [ SCdef "size_t" "size" (Just sizeInit) ]
        ++ [ SCdef "bool" "found" Nothing | missing ]
        ++ allocBuffer bufElemC
        ++ [ STryFinally
               ( fill
                 ++ [ SIf (EName "err") [ SRaise (raiseExc model errC "err") ]
                    | Just errC <- [methodErrorType m] ]
                 ++ [ SReturn (Just bufResult) ] )
               [ SExpr (ECall (EName "free") [EName "buf"]) ]
           ]
    fill
        | missing   = cCallStmts model cm [SAssign (EName "found") (ECall (EName cfunc) (args "err"))]
                      ++ [SIf (ENot (EName "found")) [keyError]]
        | otherwise = cCallStmts model cm [SExpr (ECall (EName cfunc) (args "err"))]

    scalarErrShape errC = case result m of
        SVoid ->
            SCdef errC "err" (Just (EName (okMember model errC)))
            : cCallStmts model cm [SExpr (ECall (EName cfunc) (args "err"))]
            ++ [ SIf (EName "err") [ SRaise (raiseExc model errC "err") ] ]
        _ ->
            [ SCdef errC "err" (Just (EName (okMember model errC))) ]
            ++ resultOf (ECall (EName cfunc) (args "err"))
            ++ [ SIf (EName "err") [ SRaise (raiseExc model errC "err") ]
               , SReturn (Just (wrapResult model (output m) (EName "res"))) ]

    noErrShape =
        let call = ECall (EName cfunc) (args "err")
        in case result m of
            SVoid -> cCallStmts model cm [SExpr call]
            _ | withoutGil model cm -> resultOf call ++ [SReturn (Just (wrapResult model (output m) (EName "res")))]
              | otherwise     -> [ SReturn (Just (wrapResult model (output m) call)) ]

    resultOf call
        | withoutGil model cm = [ SCdef (cType model (output m)) "res" Nothing, SNogil [SAssign (EName "res") call] ]
        | otherwise     = [ SCdef (cType model (output m)) "res" (Just call) ]

-- | In constructors, pass the parent handle ('LowObject') via a parameter
-- instead of @self@.
genCallArgs :: SemanticModel -> [SResource] -> SResource -> CFunctionMapping -> Text -> Text -> Bool -> [Expr]
genCallArgs model allRes res cm bufVar errVar isCtor =
    snd (List.mapAccumL step Nothing (lowArgs (lowerMapping model cm)))
  where
    cvals = withoutGil model cm
    sized = map paramName (sizingParams semP)
    semP = cSemParams cm
    step prev = \case
        LowThis _   -> (prev, ECall (EAttr (EName "self") "_get") [])
        LowObject n _
            -- Not @_get()@: see 'coerceArg'.
            | isCtor    -> (prev, EName (Text.toLower (I.resolvePathTarget allRes res n) <> "_ptr"))
            | otherwise -> (prev, ECall (EAttr (EName "self") "_get") [])
        LowId n       -> let tgt = I.resolvePathTarget allRes res n
                          in (prev, EName (idParamName' model tgt))
        LowAnyInput n
            | n < length semP ->
                let p = semP !! n
                    e = case numericArray (paramType p) of
                            Just _  -> ECond (EBinOp ">" (EIndex (EAttr (EName (paramName p <> "_arr")) "shape") (EInt 0)) (EInt 0))
                                             (EAddr (EIndex (EName (paramName p <> "_arr")) (EInt 0))) (EName "NULL")
                            Nothing
                                | cvals, isBytes (paramType p) -> EName (paramName p <> "_ptr")
                                | optionalBytes p ->
                                    ECond (isNotNone p)
                                          (ECast "const uint8_t*" (EName (paramName p)))
                                          (EName "NULL")
                                | paramName p `elem` sized -> EName (paramName p <> "_c")
                                | otherwise -> argExpr model p
                in (Just (paramName p), e)
            | otherwise -> (prev, EName "None")
        LowLength _
            | cvals        -> (prev, EName (fromMaybe "data" prev <> "_len"))
            | otherwise    -> (prev, ECall (EName "len") [EName (fromMaybe "data" prev)])
        LowError       -> (prev, EAddr (EName errVar))
        LowOutput _    -> (prev, EName bufVar)
        LowUserData       -> (prev, ECast "void*" (EName "self"))
        LowConstant v     -> (prev, EInt (fromIntegral v))

-- | True if a call can release the GIL: pure byte operations (hashing,
-- encrypting, key derivation) with no shared handle arguments.
withoutGil :: SemanticModel -> CFunctionMapping -> Bool
withoutGil model cm = not (null (cSemParams cm)) && not (any usesHandle (lowArgs (lowerMapping model cm)))
    && all (isBytes . paramType) (cSemParams cm)
  where
    usesHandle = \case
        LowThis{} -> True
        LowObject{} -> True
        LowUserData     -> True
        _            -> False

isBytes :: SType -> Bool
isBytes = \case
    SBytes        -> True
    SFixedBytes{} -> True
    _             -> False

-- | Extract C byte pointers and lengths needed for a nogil call.
cValueDecls :: SemanticModel -> CFunctionMapping -> [Stmt]
cValueDecls model cm =
    concat
        [ SCdef "const uint8_t*" (paramName p <> "_ptr")
              (Just (if optionalBytes p
                     then ECond (isNotNone p) (ECast "const uint8_t*" (EName (paramName p))) (EName "NULL")
                     else EName (paramName p)))
          : [ SCdef "size_t" (paramName p <> "_len") (Just (ECall (EName "len") [EName (paramName p)]))
            | paramType p == SBytes ]
        | withoutGil model cm, p <- cSemParams cm, isBytes (paramType p) ]

-- | Emit a C call without the GIL when possible.
cCallStmts :: SemanticModel -> CFunctionMapping -> [Stmt] -> [Stmt]
cCallStmts model cm body
    | withoutGil model cm = [SNogil body]
    | otherwise     = body

-- | Construct @FriendAddError(FriendAddError.Code(err))@. Using distinct
-- exception classes lets type checkers narrow error codes on catch.
raiseExc :: SemanticModel -> Text -> Text -> Expr
raiseExc model errC var = ECall (EName exc) [ECall (EName (exc <> ".Code")) [EName var]]
  where exc = pyEnumName model errC

-- | Python name for a C enum matching other bindings: @Connection@,
-- @FriendAddError@, @AvCallControl@.
pyEnumName :: SemanticModel -> Text -> Text
pyEnumName model = enumTypeName (namespaces model)

-- | Emit a Python enum for a C enum (e.g. @Connection.TCP@) or flag set. Error
-- enums become exception classes with a @Code@ enum
-- (@FriendAddError.Code.ALREADY_SENT@) omitting OK. We use the functional enum
-- form because Cython forbids a @NULL@ member in class bodies, and pass the
-- module name explicitly because Cython cannot infer it.
pyEnum :: SemanticModel -> SEnumModel -> Item
pyEnum model e
    | enumKind e == ErrorEnum = RawItem $
        "class " <> name <> "(ApiException):\n    Code = "
        <> functional "    " "Code" (", qualname=\"" <> name <> ".Code\"")
    | otherwise = RawItem $ name <> " = " <> functional "" name ""
  where
    name = pyEnumName model (enumName e)
    base = if enumKind e == FlagsEnum then "IntFlag" else "IntEnum"
    functional ind n extra =
        base <> "(\"" <> n <> "\", [\n"
        <> Text.concat [ ind <> "    (\"" <> enumMemberName m <> "\", " <> enumMemberCName m <> "),\n"
                       | m <- enumMembers e, not (enumKind e == ErrorEnum && enumMemberValue m == 0) ]
        <> ind <> "], module=__name__" <> extra <> ")"

isNotNone :: SParameter -> Expr
isNotNone p = EBinOp "is not" (EName (paramName p)) (EName "None")

-- | Convert size-controlling parameters to C integers early so out-of-range
-- values raise before computing buffer sizes.
sizingDecls :: SemanticModel -> SMethod -> [Stmt]
sizingDecls model m =
    [ SCdef (cType model (paramType p)) (paramName p <> "_c") (Just (EName (paramName p)))
    | p <- sizingParams ps, paramName p `notElem` [ paramName d | (d, _, _) <- counts ] ]
    ++ [ SCdef (cType model (paramType d)) (paramName d <> "_c")
               (Just (ECall (EAttr (EName "common") "count_of") [EStr (paramName a), EName (paramName a), EName (paramName per)]))
       | (d, a, per) <- counts ]
  where
    ps = inputs m
    counts = [ (ps !! i, ps !! a, ps !! per) | LowCount i a per <- lowArgs (lowerMapping model (cmOf m)) ]

sizingParams :: [SParameter] -> [SParameter]
sizingParams ps =
    [ p | p <- ps, isNumber (paramType p), paramName p `elem` sizeVars ]
  where
    sizeVars = concat [ sizeExprVars sz | q <- ps, Just sz <- [sizeOfType (paramType q)] ]

-- | Validate buffer lengths: exact for fixed constants (keys), minimum for
-- argument-derived sizes (video planes) or C lower bounds (encrypted data).
checkLenStmts :: SemanticModel -> SMethod -> [Stmt]
checkLenStmts model m =
    [ if optionalBytes p then SIf (isNotNone p) [check] else check
    | (i, p) <- zip [0 ..] (inputs m)
    -- 'common.count_of' checks arrays that a count is derived from.
    , (sz, exact) <- case checkOf (lowerMapping model (cmOf m)) i of
        ConstantSize sz atLeast -> [(sz, not atLeast)]
        SizedBy sz              -> [(sz, False)]
        _                       -> []
    , let checker = if exact then "check_exact_len" else "check_len"
          check = SExpr (ECall (EAttr (EName "common") checker)
                                [ EStr (paramName p), EName (paramName p), sizerExpr sz ])
    ]

structuralArg :: LowArg -> Bool
structuralArg LowThis{}   = True
structuralArg LowObject{} = True
structuralArg LowId{}     = True
structuralArg LowError    = True
structuralArg _           = False

--------------------------------------------------------------------------------
-- Naming & misc helpers
--------------------------------------------------------------------------------

defFunc :: Text -> [Param] -> Text -> Func
defFunc name params ret = Func
    { fnKind = KindDef, fnName = name, fnRet = ret, fnParams = params
    , fnParamStyle = PyStyle, fnExcept = ExcDefault, fnDoc = Nothing
    , fnDecorators = [], fnBody = []
    }

pyParam :: SemanticModel -> SParameter -> Param
pyParam model p
    | optionalBytes p = Param (paramName p) "Optional[bytes]" Nothing
    | optionalString p = Param (paramName p) "Optional[str]" Nothing
    | otherwise = Param (paramName p) (pyType model (paramType p)) Nothing

-- | Whether a string parameter may be NULL (Python @None@).
optionalString :: SParameter -> Bool
optionalString p = paramNullable p && paramType p == SString

-- | Whether a byte array parameter may be NULL (Python @None@).
optionalBytes :: SParameter -> Bool
optionalBytes p = paramNullable p && case paramType p of
    SBytes        -> True
    SFixedBytes{} -> True
    _             -> False

shortName :: SResource -> SMethod -> Text
shortName r m = fromMaybe (methodName m) (Text.stripPrefix (cPrefix r) (methodName m))

flatName :: SResource -> SResource -> SMethod -> Text
flatName h _res m =
    -- No @self_@ on a top-level @tox_self_*@: set_typing, not self_set_typing.
    let n = fromMaybe (methodName m) (Text.stripPrefix (cPrefix h) (methodName m))
    in fromMaybe n (Text.stripPrefix "self_" n)

flatPrefix :: SResource -> SResource -> Text
flatPrefix h res =
    fromMaybe "" (Text.stripPrefix (cPrefix h) (cPrefix res))

sizerExpr :: SizeExpr -> Expr
sizerExpr = expr
  where
    expr e = case e of
        SizeNum n -> EInt n
        SizeVar v
            | isUpperConst v             -> ECall (EName (Text.toLower v)) []
            | "_len" `Text.isSuffixOf` v -> ECall (EName "len") [EName (Text.dropEnd 4 v)]
            | otherwise                  -> EName v
        -- C checks the size, but negative values raise before entering C. We
        -- use signed arithmetic so 32-bit @len(x) - uint32_t@ does not wrap.
        SizeOp '-' a b -> ECall (EName "max") [EInt 0, EBinOp "-" (expr a) (ECast "Py_ssize_t" (expr b))]
        -- C @/@ is Python integer division (@//@).
        SizeOp '/' a b -> EBinOp "//" (expr a) (expr b)
        SizeOp op a b  -> EBinOp (Text.singleton op) (expr a) (expr b)
        SizeCall f as  -> ECall (EName f) (map expr as)
-- | Match size constants like @TOX_PUBLIC_KEY_SIZE@.
isUpperConst :: Text -> Bool
isUpperConst t' =
    not (Text.null t')
    && Text.any isUpper t'
    && Text.all (\c -> isUpper c || isDigit c || c == '_') t'
