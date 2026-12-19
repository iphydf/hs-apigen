{-# LANGUAGE OverloadedStrings #-}
-- | Generate the Go options struct for the root constructor. @DefaultOptions@
-- loads C defaults and @toC@ builds the C options struct. Bindings populate
-- callback fields manually because C invokes callbacks through hand-written
-- glue code.
module Apigen.Language.Go.Options
    ( optionsFile
    ) where

import qualified Apigen.Knowledge             as K
import           Apigen.Language.Go.Names
import           Apigen.Language.Go.Package
import           Apigen.Language.Go.Resources (goParamType, goSource, paramVar,
                                               params)
import           Apigen.Model                 (cFunctionOf, findEnum)
import           Apigen.Namespace             (nameWords, namespaces)
import           Apigen.Semantic
import           Data.Function                (on)
import           Data.List                    (find, groupBy, isPrefixOf,
                                               partition)
import           Data.Maybe                   (fromMaybe, isJust, listToMaybe)
import           Data.Text                    (Text)
import qualified Data.Text                    as Text

-- | A struct field and the C functions to read and write it.
data Field = Field
    { fName     :: Text
    , fWords    :: [Text]
    , fType     :: SType
    , fGoType   :: Text
    , fCType    :: Maybe Text  -- ^ Conversion type for a plain value (e.g. @C.bool@).
    , fGetter   :: Text
    , fSetter   :: Text
    , fNullable :: Bool        -- ^ Go's empty value maps to C's NULL.
    , fCopied   :: Bool        -- ^ The setter copies, so it can run out of memory.
    }

-- | Generate @options.go@. Returns 'Nothing' if any field doesn't have a Go
-- type yet.
optionsFile :: SemanticModel -> Package -> Maybe (FilePath, Text)
optionsFile model p = do
    s <- K.rootSettings model
    new <- find ((== Constructor) . methodRole) (methods s)
    free <- cFunctionOf <$> find ((== Destructor) . methodRole) (methods s)
    newErr <- findEnum model =<< methodErrorType new
    fields <- mapM (field model s) (filter wanted (properties s))
    let name = pascal (nameWords (resourceName s))
        cType = "*C." <> cName s
        newC = "newC" <> name
        (copies, values) = partition fCopied fields
        alwaysOn = [ w | p' <- K.alwaysOnOptions model, Just w <- [setterOf s p'] ]
    toC <- if null copies
        then Just (toCFunc name cType newC alwaysOn values Nothing)
        else toCFunc name cType newC alwaysOn values . Just . (,) copies <$> mallocError model s
    goSource model p "options.go" [resourceFile s] [(name, "toC")] $
        structDecl name fields
        ++ defaultFunc name newC free values
        ++ newFunc cType newC (cFunctionOf new) (enumName newErr) (errorTypeName nss (enumName newErr))
        ++ toC free
  where
    nss = namespaces model
    -- The binding enables some options itself, and locks each instance itself
    -- instead of C (see 'K.alwaysOnOptions' and 'K.lockingOptions'). User data
    -- is for the callback, which the binding sets.
    wanted p' = p' `notElem` (K.alwaysOnOptions model ++ K.lockingOptions model)
        && propType p' /= SHandle "void"

-- | Get the C setter of a property.
setterOf :: SResource -> SProperty -> Maybe Text
setterOf s p = cFunctionOf <$> (methodOf s =<< propWrite p)

methodOf :: SResource -> Text -> Maybe SMethod
methodOf s n = find ((== n) . methodName) (methods s)

field :: SemanticModel -> SResource -> SProperty -> Maybe Field
field model s p = do
    setter <- methodOf s =<< propWrite p
    getter <- methodOf s =<< propRead p
    value <- listToMaybe (inputs setter)
    goTy <- case propType p of
        SCallback cb -> callbackType model cb
        _            -> goParamType model (methodName setter) value
    -- Only plain values are copied as they are. Strings and bytes default to
    -- NULL in C, which is the empty value in Go, and Go can't call a C
    -- callback.
    cTy <- case propType p of
        SBool               -> Just (Just "C.bool")
        SEnum e             -> Just . ("C." <>) . enumName <$> findEnum model e
        SScalar _ (SUInt n) -> Just (Just ("C.uint" <> tshow n <> "_t"))
        SScalar _ (SInt n)  -> Just (Just ("C.int" <> tshow n <> "_t"))
        _                   -> Just Nothing
    -- Take the field name from the setter (@SavedataData@ for @savedata_data@).
    let ws = fromMaybe (nameWords (propName p)) (stripPrefix (nameWords (cPrefix s) ++ ["set"]) (nameWords (cFunctionOf setter)))
    return Field
        { fName = pascal ws
        , fWords = ws
        , fType = propType p
        , fGoType = goTy
        , fCType = cTy
        , fGetter = cFunctionOf getter
        , fSetter = cFunctionOf setter
        , fNullable = paramNullable value
        , fCopied = output setter == SBool
        }
  where
    stripPrefix pre ws
        | pre `isPrefixOf` ws, length ws > length pre = Just (drop (length pre) ws)
        | otherwise = Nothing

-- | Get the Go function type for a callback. This drops the root instance and
-- user data parameters that C passes to every callback.
callbackType :: SemanticModel -> Text -> Maybe Text
callbackType model n = do
    cb <- find (\c -> cbName c == n || cbCName c == n) (callbacks model)
    ps <- mapM (\pm -> (,) (paramVar pm) <$> goParamType model (cbCName cb) pm)
        [ pm | pm <- cbParams cb, not (passedToAll (paramType pm)) ]
    return ("func(" <> params ps <> ")")
  where
    passedToAll (SHandle h) = h == "void" || h `elem` [ resourceName r | r <- resources model, isRoot r ]
    passedToAll _           = False

-- | Get the error returned by the root constructor when it runs out of
-- memory. A setter fails to copy for the same reason.
mallocError :: SemanticModel -> SResource -> Maybe Text
mallocError model s = do
    r <- find isRoot (resources model)
    new <- find (\m -> methodRole m == Constructor && SHandle (resourceName s) `elem` map paramType (inputs m)) (methods r)
    e <- findEnum model =<< methodErrorType new
    m <- find ((== "MALLOC") . enumMemberName) (enumMembers e)
    return (errorValueName (namespaces model) (enumName e) (enumMemberName m))

-- | Declare the struct. Fields sharing a first word form a group, and so do
-- adjacent fields of the same type. A blank line separates the groups.
structDecl :: Text -> [Field] -> [Text]
structDecl name fields =
    [ "", "type " <> name <> " struct {" ]
    ++ drop 1 (concat [ "" : [ "\t" <> fName f <> " " <> fGoType f | f <- g ] | g <- groups ])
    ++ [ "}" ]
  where
    byWord = groupBy ((==) `on` (take 1 . fWords)) fields
    groups = concatMap mergeSingles (groupBy (\a b -> single a && single b) byWord)
    single g = length g == 1
    mergeSingles gs@(g : _) | single g = groupBy ((==) `on` fGoType) (concat gs)
    mergeSingles gs = gs

defaultFunc :: Text -> Text -> Text -> [Field] -> [Text]
defaultFunc name newC free fields =
    [ ""
    , "func Default" <> name <> "() *" <> name <> " {"
    , "\tc := " <> newC <> "()"
    , "\tdefer C." <> free <> "(c)"
    , "\treturn &" <> name <> "{"
    ]
    ++ [ "\t\t" <> fName f <> ": " <> fGoType f <> "(C." <> fGetter f <> "(c))," | f <- fields, isJust (fCType f) ]
    ++ [ "\t}", "}" ]

newFunc :: Text -> Text -> Text -> Text -> Text -> [Text]
newFunc cType newC new errC errGo =
    [ ""
    , "// " <> newC <> " allocates the C options. Like Go's own allocation, it panics"
    , "// when there is no memory."
    , "func " <> newC <> "() " <> cType <> " {"
    , "\tvar err C." <> errC
    , "\tc := C." <> new <> "(&err)"
    , "\tif c == nil {"
    , "\t\tpanic(" <> errGo <> "(err))"
    , "\t}"
    , "\treturn c"
    , "}"
    ]

-- | Generate @toC@. Setters that copy may fail, so they run last and free the
-- options on failure.
toCFunc :: Text -> Text -> Text -> [Text] -> [Field] -> Maybe ([Field], Text) -> Text -> [Text]
toCFunc name cType newC alwaysOn values copying free =
    [ "" ]
    ++ doc
    ++ [ "func (o *" <> name <> ") toC() " <> result <> " {"
       , "\tc := " <> newC <> "()"
       ]
    ++ [ "\tC." <> w <> "(c, true)" | w <- alwaysOn ]
    ++ concatMap set values
    ++ body
    ++ [ "}" ]
  where
    v f = "o." <> fName f
    call f args = "C." <> fSetter f <> "(c, " <> Text.intercalate ", " args <> ")"
    set f = [ "\t" <> call f [conv <> "(" <> v f <> ")"] | Just conv <- [fCType f] ]
    (result, doc, body) = case copying of
        Nothing ->
            ( cType
            , ["// toC builds the C options. The caller frees them with C." <> free <> "."]
            , ["\treturn c"] )
        Just (copies, err) ->
            ( "(" <> cType <> ", error)"
            , [ "// toC builds the C options with copies of the strings and bytes. The caller"
              , "// must free them with C." <> free <> "."
              ]
            , copied copies ++
              [ "\tif !ok {"
              , "\t\tC." <> free <> "(c)"
              , "\t\treturn nil, " <> err
              , "\t}"
              , "\treturn c, nil"
              ] )
    -- Bytes go first in one expression. A string needs a C copy for the call,
    -- and stays NULL when empty if C allows that.
    copied copies =
        let (plain, blocks) = partition ((/= SString) . fType) copies
        in [ "" ]
           ++ (case plain of
                [] -> ["\tok := true"]
                _  -> ["\tok := " <> Text.intercalate " && " (map bytesCall plain)])
           ++ concatMap stringBlock blocks
    bytesCall f = call f ["cBytes(" <> v f <> ")", "C.size_t(len(" <> v f <> "))"]
    stringBlock f =
        let tmp = camel (take 1 (reverse (fWords f)))
            cond = if fNullable f then " && " <> v f <> " != \"\"" else ""
        in [ "\tif ok" <> cond <> " {"
           , "\t\t" <> tmp <> " := C.CString(" <> v f <> ")"
           , "\t\tok = " <> call f [tmp]
           , "\t\tC.free(unsafe.Pointer(" <> tmp <> "))"
           , "\t}"
           ]

tshow :: Int -> Text
tshow = Text.pack . show
