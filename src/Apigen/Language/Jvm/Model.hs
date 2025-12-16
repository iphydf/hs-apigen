{-# LANGUAGE OverloadedStrings #-}
-- | JVM binding model derived from API knowledge (resources per JNI class and
-- library-prefixed names).
module Apigen.Language.Jvm.Model
    ( Subsystem (..)
    , isShortList
    , subsystems
    , rootSubsystem
    , subsystemOf
    , fileSubsystem
    , typeClassName
    , jvmName
    , jniPrefix
    , nativeHelper
    , optionsClass
    , rootVar
    , native
    , intervalNative
    , jvmSource
    , rootLibraryName
    , coreResourceNames
    , avResourceNames
    , cryptoResourceNames
    , exceptionClassFor
    , libraryClassPrefix
    , libraryMethodName
    , jniMethodName
    , classPrefix
    , standalonePrefix
    , selfPrefix
    , isSettingsName
    , rootIterate
    , rootNew
    ) where

import qualified Apigen.Knowledge          as K
import           Apigen.Language.Jvm.Names (camelCase, pascalCase)
import           Apigen.Model              (rootMembers)
import           Apigen.Namespace          (errorStem, shortNamespace,
                                            splitNamespace)
import           Apigen.Semantic
import           Data.List                 (find)
import           Data.Maybe                (fromMaybe)
import           Data.Text                 (Text)
import qualified Data.Text                 as Text
import           System.FilePath           (takeDirectory, takeFileName)

-- | Return root and id-based core resource names. Skip settings (the root
-- constructor accepts them over JNI as a message).
coreResourceNames :: SemanticModel -> [Text]
coreResourceNames = map resourceName . rootMembers

-- | Return handle names for secondary libraries.
avResourceNames :: SemanticModel -> [Text]
avResourceNames = map resourceName . K.libraryHandles

-- | The standalone handles.
cryptoResourceNames :: SemanticModel -> [Text]
cryptoResourceNames model = map resourceName (K.handlesOfKind model StandaloneHandle)

-- | An error enum's exception: @Tox_Err_Friend_Add@ is
-- @ToxFriendAddException@, and @Toxav_Err_Call@ @ToxAvCallException@.
exceptionClassFor :: SemanticModel -> (Text -> Text) -> Text -> Text
exceptionClassFor model pascal err = case (splitNamespace nss err, errorStem nss err) of
    (Just (ns, _), Just stem) -> libraryClassPrefix model ns <> pascal stem <> "Exception"
    _                         -> err
  where
    nss = K.libraryWords model

-- | Class name prefix for a library (e.g. @Tox@ for root, @ToxAv@ for toxav).
libraryClassPrefix :: SemanticModel -> Text -> Text
libraryClassPrefix model ns
    | ns == K.rootLibrary model = classPrefix model
    | otherwise                 = classPrefix model <> capitalise (shortNamespace (K.libraryWords model) ns)
  where
    capitalise w = Text.toUpper (Text.take 1 w) <> Text.drop 1 w

-- | Build a JNI function name from the library prefix plus PascalCase remainder
-- (e.g. @toxFriendAdd@, @toxavCall@).
libraryMethodName :: SemanticModel -> (Text -> Text) -> (Text -> Text) -> Text -> Text
libraryMethodName model pascalRest otherwise' n = case splitNamespace (K.libraryWords model) n of
    Just (ns, rest) -> ns <> pascalRest rest
    Nothing         -> otherwise' n

-- | Build a JNI method name: @toxFriendAdd@.
jniMethodName :: SemanticModel -> Text -> Text
jniMethodName model = libraryMethodName model pascalCase camelCase

-- | Prefix generated class names with the root name: @ToxFriendNumber@.
classPrefix :: SemanticModel -> Text
classPrefix model = maybe "" resourceName (find isRoot (resources model))

-- | Common prefix for standalone handle functions and constants minus the last
-- word (e.g. @tox_pass_@ from @tox_pass_key_@, @TOX_PASS_@ uppercase).
standalonePrefix :: SemanticModel -> Text
standalonePrefix model = case K.handlesOfKind model StandaloneHandle of
    r : _ -> Text.intercalate "_" (init' (Text.splitOn "_" (Text.dropWhileEnd (== '_') (cPrefix r)))) <> "_"
    []    -> ""
  where
    init' xs = take (length xs - 1) xs

-- | Prefix for root self functions (e.g. @tox_self_@).
selfPrefix :: SemanticModel -> Text
selfPrefix model = K.rootLibrary model <> "_self_"

-- | True for settings handle names.
isSettingsName :: SemanticModel -> Text -> Bool
isSettingsName model n = n `elem` map resourceName (K.handlesOfKind model SettingsHandle)

-- | Return the root constructor name: @tox_new@.
rootNew :: SemanticModel -> Text
rootNew model = case [ methodName m | r <- resources model, isRoot r, m <- methods r, methodRole m == Constructor ] of
    f : _ -> f
    []    -> ""

-- | Return the root iterate function: @tox_iterate@.
rootIterate :: SemanticModel -> Text
rootIterate model = case [ methodName m | r <- resources model, isRoot r, m <- methods r, methodRole m == IterateRole ] of
    f : _ -> f
    []    -> ""

-- | API subsystem with dedicated classes: root (@core@), secondary library
-- (@av@), or standalone handle (@crypto@).
data Subsystem = Subsystem
    { subWord      :: Text           -- ^ @core@
    , subClass     :: Text           -- ^ @ToxCore@
    , subHandle    :: SResource
    , subKind      :: SResourceKind
    , subResources :: [Text]         -- ^ Those whose functions it binds.
    }

-- | List subsystems in order: root, secondary libraries, then standalone
-- handles.
subsystems :: SemanticModel -> [Subsystem]
subsystems model =
    [ sub RootHandle r (map resourceName (rootMembers model)) | r <- filter isRoot (resources model) ]
    ++ [ sub LibraryHandle r [resourceName r] | r <- K.libraryHandles model ]
    ++ [ sub StandaloneHandle r [resourceName r] | r <- K.handlesOfKind model StandaloneHandle ]
  where
    sub kind r rs = Subsystem
        { subWord      = word r
        , subClass     = classPrefix model <> capitalise (word r)
        , subHandle    = r
        , subKind      = kind
        , subResources = rs
        }
    -- Header directory minus the root prefix: @toxcore@ becomes @core@.
    word r =
        let dir = Text.pack (takeFileName (takeDirectory (Text.unpack (resourceFile r))))
        in fromMaybe (fromMaybe dir (Text.stripPrefix (K.rootLibrary model) dir)) (lookup dir (jvmSubsystems (targets model)))
    capitalise w = Text.toUpper (Text.take 1 w) <> Text.drop 1 w

rootSubsystem :: SemanticModel -> Subsystem
rootSubsystem model = case subsystems model of
    s : _ -> s
    []    -> error "Jvm: no root"

-- | Find the subsystem that binds a resource.
subsystemOf :: SemanticModel -> Text -> Maybe Subsystem
subsystemOf model name = find ((name `elem`) . subResources) (subsystems model)

-- | Find the subsystem for a header file (e.g. @av@ for @toxav.h@), or default
-- to root.
fileSubsystem :: SemanticModel -> Text -> Subsystem
fileSubsystem model file = fromMaybe (rootSubsystem model) $
    find ((== file) . resourceFile . subHandle) (subsystems model)

-- | Map a type to a class: @ToxAvCallControl@ (@Av_Call_Control@) or @ToxPort@
-- (@Port@).
typeClassName :: SemanticModel -> Text -> Text
typeClassName model n = case splitNamespace (K.libraryWords model) n of
    Just (ns, rest) -> libraryClassPrefix model ns <> pascalCase rest
    Nothing         -> classPrefix model <> pascalCase n

-- | A name in the package: @im.tox.tox4j.core.data@.
jvmName :: SemanticModel -> Text -> Text
jvmName model rest = Text.intercalate "." (filter (not . Text.null) [jvmPackage (targets model), rest])

-- | Format the JVM package prefix for JNI: @im_tox_tox4j_@.
jniPrefix :: SemanticModel -> Text
jniPrefix model = Text.replace "." "_" (jvmPackage (targets model)) <> "_"

-- | A helper of the hand-written C++, named for the package: @tox4j_fatal@.
nativeHelper :: SemanticModel -> Text -> Text
nativeHelper model name = last (Text.splitOn "." (jvmPackage (targets model))) <> "_" <> name

-- | Root library directory name, e.g. @toxcore@.
rootLibraryName :: SemanticModel -> Text
rootLibraryName model =
    Text.pack (takeFileName (takeDirectory (Text.unpack (resourceFile (subHandle (rootSubsystem model))))))

-- | The hand-written options class: @ToxOptions@.
optionsClass :: SemanticModel -> Text
optionsClass model = classPrefix model <> "Options"

-- | Root instance variable name, e.g. @tox@.
rootVar :: SemanticModel -> Text
rootVar model = Text.toLower (Text.take 1 c) <> Text.drop 1 c
  where
    c = classPrefix model

-- | JNI method name for a subsystem handle role (e.g. @toxNew@).
native :: SemanticModel -> Subsystem -> SMethodRole -> Text
native model s role =
    maybe "" (jniMethodName model . methodName) (find ((== role) . methodRole) (methods (subHandle s)))

-- | The native of how long to wait before iterating: @toxIterationInterval@.
intervalNative :: SemanticModel -> Subsystem -> Text
intervalNative model s = maybe "" (jniMethodName model . methodName) $
    find (\m -> K.isLoopFunction model (methodName m) && output m `elem` [SUInt 32, SInt 32]) (methods (subHandle s))

-- | A source file in a package under the root, in a source set:
-- @lib/src/main/java/im/tox/tox4j/impl/jni/ToxCoreImpl.kt@.
jvmSource :: SemanticModel -> Text -> Text -> Text -> FilePath
jvmSource model set pkg file =
    Text.unpack ("lib/src/main/" <> set <> "/" <> Text.replace "." "/" (jvmName model pkg) <> "/" <> file)

-- | Check whether a list type maps to 16-bit shorts.
isShortList :: SType -> Bool
isShortList ty = case ty of
    SList (SInt 16)           -> True
    SList (SUInt 16)          -> True
    SFixedList (SInt 16) _ _  -> True
    SFixedList (SUInt 16) _ _ -> True
    _                         -> False
