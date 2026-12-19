{-# LANGUAGE OverloadedStrings #-}
-- | Naming helpers for TypeScript and C++ (C++ types drop the library prefix
-- from the C name).
module Apigen.Language.Js.Names
    ( camel
    , pascal
    , handleClass
    , handleType
    , ownerProperty
    , objectClass
    , objectType
    , enumClass
    , errorClass
    , constantName'
    , libraryConstants
    , quote
    , commaSep
    ) where

import           Apigen.Handles   (Handle (..), headerDir)
import qualified Apigen.Knowledge as K
import           Apigen.Namespace (errorStem, nameWords, namespaceOf,
                                   namespaces, rootNamespace, shortNamespace,
                                   stripNamespace)
import           Apigen.Semantic
import           Data.Maybe       (fromMaybe)
import           Data.Text        (Text)
import qualified Data.Text        as Text

pascal :: [Text] -> Text
pascal = Text.concat . map (\w -> Text.toUpper (Text.take 1 w) <> Text.drop 1 w)

camel :: [Text] -> Text
camel []       = ""
camel (w : ws) = w <> pascal ws

handleClass :: Handle -> Text
handleClass = pascal . hWords

handleType :: Handle -> Text
handleType = resourceName . hResource

ownerProperty :: Handle -> Text
ownerProperty h = camel (maybe (hRoot h) hWords (hOwner h))

-- | TypeScript class name for a C object (e.g. @PassKey@). Names without
-- underscores like @LibAV@ stay unchanged.
objectClass :: SemanticModel -> SResource -> Text
objectClass model r
    | "_" `Text.isInfixOf` cName r = pascal (nameWords (stripNamespace (namespaces model) (cName r)))
    | otherwise                    = cName r

objectType :: SResource -> Text
objectType r
    | "_" `Text.isInfixOf` cName r = resourceName r
    | otherwise                    = cName r

enumClass :: SEnumModel -> Text
enumClass = pascal . nameWords . enumSemanticName

-- | Error class for an error enum (e.g. @Lib_Err_Friend_Add@ becomes
-- @FriendAddError@). Other libraries keep a short prefix, like @AvNewError@ for
-- @Libav_Err_New@.
errorClass :: SemanticModel -> Text -> Text
errorClass model e = pascal (library ++ nameWords (fromMaybe e (errorStem nss e))) <> "Error"
  where
    nss = namespaces model
    library = [ w | Just ns <- [namespaceOf nss e], ns /= rootNamespace model, w <- nameWords (shortNamespace nss ns) ]

constantName' :: SemanticModel -> Text -> Text
constantName' = stripNamespace . namespaces

-- | Constants of a library, excluding version constants.
libraryConstants :: SemanticModel -> Text -> [SConstantModel]
libraryConstants model lib = [ c | c <- constants model, headerDir (constantFile c) == lib, not (K.isVersionConstant model (constantName c)) ]

quote :: Text -> Text
quote t = "\"" <> t <> "\""

commaSep :: [Text] -> Text
commaSep = Text.intercalate ", "
