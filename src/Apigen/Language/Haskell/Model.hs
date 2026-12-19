{-# LANGUAGE OverloadedStrings #-}
-- | Shared semantic model lookups for the Haskell backend.
module Apigen.Language.Haskell.Model
    ( mappingOf
    , allMethods
    , findEnum
    , isErrorEnum
    , enumValued
    , idNewtype
    , idUnderlying
    , unitNewtype
    , arrayType
    , handleName
    , handlePtr
    , handleStruct
    , callbackType
    , callbackTypeOf
    , rawModuleFor
    , rawModuleName
    , safeModule
    , rawModule
    , handleResources
    , foreignPtrHandles
    , cErrorEnumName
    , callRaw
    , rawFunction
    , sizeCompanions
    , defineValue
    ) where

import qualified Apigen.Knowledge              as K
import           Apigen.Language.Haskell.AST
import           Apigen.Language.Haskell.Names (typeName)
import           Apigen.Model                  (allMethods, arrayTypeOf,
                                                defineValue, findEnum, idModel,
                                                mappingOf, sizeCompanions)
import           Apigen.Namespace              (libraryHandle, namespaceOf,
                                                namespaces, resourceNamespace)
import           Apigen.Semantic
import           Apigen.SizeExpr               (SizeExpr)
import           Data.List                     (find)
import           Data.Text                     (Text)
import qualified Data.Text                     as Text
import           System.FilePath               (takeFileName)

isErrorEnum :: SEnumModel -> Bool
isErrorEnum e = enumKind e == ErrorEnum

-- | Look up the Haskell open enum type for a C integer parameter (e.g. @kind@
-- in @tox_file_send@ is @FileKind@).
enumValued :: SemanticModel -> Text -> Text -> Maybe Text
enumValued model fn param =
    typeName . enumSemanticName <$> (K.enumParam model (fn, param) >>= findEnum model)

idNewtype :: SemanticModel -> Text -> Maybe Text
idNewtype model name = typeName . idName <$> idModel model name

-- | Unit newtype name: @AvBitRate@.
unitNewtype :: Text -> Text
unitNewtype = typeName

idUnderlying :: SemanticModel -> Text -> SType
idUnderlying model name = maybe (SUInt 32) idType (idModel model name)

arrayType :: SemanticModel -> SizeExpr -> Maybe Text
arrayType model size = typeName <$> arrayTypeOf model size

-- | The Haskell name of a handle resource: @Tox@, @ToxAv@, @PassKey@.
handleName :: SResource -> Text
handleName = typeName . resourceName

handlePtr :: SemanticModel -> Text -> Text
handlePtr model name = handleNamed model name <> "Ptr"

-- | Opaque struct type name (e.g. @ToxStruct@).
handleStruct :: SemanticModel -> Text -> Text
handleStruct model name = handleNamed model name <> "Struct"

handleNamed :: SemanticModel -> Text -> Text
handleNamed model name = maybe (typeName name) handleName (find ((== name) . resourceName) (resources model))

callbackType :: Text -> Text
callbackType = typeName

callbackTypeOf :: SemanticModel -> Text -> Text
callbackTypeOf model name =
    case find (\cb -> cbName cb == name || cbCName cb == name) (callbacks model) of
        Just cb -> callbackType (cbName cb)
        Nothing -> callbackType name

-- | Get the raw module importing a function. Uses the secondary library
-- header if the namespaces differ.
rawModuleFor :: SemanticModel -> SResource -> Text -> Text
rawModuleFor model res fn = rawModuleName model $ case namespaceOf nss fn of
    Just ns | Just ns /= resourceNamespace nss res, Just lib <- libraryHandle model ns -> resourceFile lib
    _ -> resourceFile res
  where
    nss = namespaces model

rawModuleName :: SemanticModel -> Text -> Text
rawModuleName model file = rawModule model $ case lookup base (headerModuleNames (targets model)) of
    Just m  -> m
    -- Root library main header.
    Nothing | Text.null word -> maybe "" handleName (find isRoot (resources model))
            | otherwise      -> typeName word
  where
    base = Text.pack (takeFileName (Text.unpack file))
    root = K.rootLibrary model
    word = stripPrefixes (Text.dropEnd 2 base)
    stripPrefixes t = maybe (maybe t id (Text.stripPrefix root t)) id (Text.stripPrefix (root <> "_") t)

-- | A safe module (e.g. @Network.Tox.C.Friend@), or the top module if empty.
safeModule :: SemanticModel -> Text -> Text
safeModule model w = Text.intercalate "." (filter (not . Text.null) [haskellModules (targets model), w])

-- | A raw module: @FFI.Tox.Friend@.
rawModule :: SemanticModel -> Text -> Text
rawModule model w = haskellRawModules (targets model) <> "." <> w

-- | Handles that have a type in the safe API: the root, secondary library,
-- and standalone handles. The rest are internal to a module.
handleResources :: SemanticModel -> [Text]
handleResources model =
    [ resourceName r | r <- resources model
    , K.resourceKind model r `elem` [RootHandle, LibraryHandle, StandaloneHandle] ]

-- | Get standalone handles that the safe API frees with a finaliser. Raw
-- bindings import destructor function pointers for these.
foreignPtrHandles :: SemanticModel -> [Text]
foreignPtrHandles model = map resourceName (K.handlesOfKind model StandaloneHandle)

-- | Build a raw function call with all arguments. This unwraps @ConstPtr@
-- results to plain pointers. The raw API uses @ConstPtr@ for C type checking,
-- while the safe API only passes pointers back to C.
callRaw :: SemanticModel -> Text -> [Expr] -> Expr
callRaw model c args
    | returnsConst model c = Op (Var "unConstPtr") "<$>" call
    | otherwise            = call
  where
    call = App (Var ("Raw." <> c)) args

-- | Build a raw function expression with n arguments via 'callRaw'.
rawFunction :: SemanticModel -> Text -> Int -> Expr
rawFunction model c n
    | returnsConst model c = Lam (map PVar vars) (callRaw model c (map Var vars))
    | otherwise            = Var ("Raw." <> c)
  where
    vars = [ "a" <> Text.pack (show i) | i <- [1 .. n] ]

returnsConst :: SemanticModel -> Text -> Bool
returnsConst model c = or [ methodReturnConst m | (r, m) <- allMethods model, cFunctionName (mappingOf model r m) == c ]

-- | C enum name of an error type, for messages about unknown values.
cErrorEnumName :: SemanticModel -> Text -> Text
cErrorEnumName model name = maybe name enumName (findEnum model name)
