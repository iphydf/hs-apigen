{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

-- | jvm-toxcore-c conventions the c-toxcore headers don't express (yet).
module Apigen.Language.Jvm.Conventions
    ( -- * Interface annotations & factories
      interfaceExtraMembers
    , interfaceGenericParams

      -- * Impl-class extras
    , implExtraMembers

      -- * Synthetic exceptions
    , syntheticExceptionFor
    , syntheticExceptionEnums

      -- * Error enums and options
    , errorEnumIsReachable
    , optionsWireFields

      -- * Hand-curated callback documentation

      -- * Exception class extras
    , exceptionExtraCodes

      -- * Additional constants
    , constantsExtraMembers

      -- * Sealed option groups
    , SealedGroup (..)
    , sealedGroups
    , lookupSealedGroup
    , sealedGroupAccess

      -- * Additional JNI
    , cppExtraNativeRefs
    , jniExtraNatives
    , jniExtraJavaImports

      -- * Public-API filtering
    , isLifecycleConstructor
    , isHiddenFromPublicApi
    , interfaceAllowsStatics
    , bindsStatic
    , interfaceSelfResource
    , hasNoJniShim

      -- * Constants
    , isCryptoConstant
    , subsystemConstants

    ) where

import qualified Apigen.Knowledge          as K
import           Apigen.Language.Jvm.Model (OptionEvent (..), Subsystem (..),
                                            avResourceNames, classPrefix,
                                            coreResourceNames, jniPrefix,
                                            native, optionEvents,
                                            standalonePrefix, subsystems)
import           Apigen.Language.Jvm.Names (camelCase, pascalCase)
import           Apigen.Model              (declaredElsewhere, isEnumNamer,
                                            returnsBorrowed)
import           Apigen.Namespace          (namespaces, resourceNamespace)
import           Apigen.Semantic
import qualified Data.List                 as List
import           Data.Maybe                (fromMaybe, listToMaybe)
import           Data.Text                 (Text)
import qualified Data.Text                 as Text

--------------------------------------------------------------------------------
-- Interface annotations & factories
--------------------------------------------------------------------------------

-- | Look up hand-written subsystem extras from a class name.
extrasOf :: SemanticModel -> Text -> SJvmExtras
extrasOf model cls = maybe noJvmExtras (\s -> fromMaybe noJvmExtras (lookup (subWord s) (jvmExtras (targets model)))) (ownerOf model cls)

-- | Find the owning subsystem for a class (e.g. @ToxCoreJni@).
ownerOf :: SemanticModel -> Text -> Maybe Subsystem
ownerOf model cls = List.find (\s -> any (\suffix -> subClass s <> suffix == cls) ["", "Impl", "Jni", "Constants"]) (subsystems model)

interfaceExtraMembers :: SemanticModel -> Text -> [Text]
interfaceExtraMembers model = jxInterfaceMembers . extrasOf model

-- | Interface type parameters for @ToxCrypto@ implementations to choose
-- @PassKey@.
interfaceGenericParams :: SemanticModel -> Text -> [Text]
interfaceGenericParams model = jxInterfaceGenerics . extrasOf model

-- | Return the handle finaliser and hand-written subsystem members.
implExtraMembers :: SemanticModel -> Text -> [Text]
implExtraMembers model cls =
    [ "    protected fun finalize() {\n\
      \        runCatching {\n\
      \            " <> jni <> "." <> native model s Destructor <> "(instanceNumber)\n\
      \            " <> jni <> "." <> fin <> "(instanceNumber)\n\
      \        }\n\
      \    }"
    | Just s <- [ownerOf model cls], Just fin <- [finalizeNative model s], let jni = subClass s <> "Jni" ]
    ++ jxImplMembers (extrasOf model cls)

-- | Kill first (it's idempotent): @toxFinalize@ throws on a live instance,
-- and an exception thrown from a finaliser gets swallowed. A standalone handle
-- has none.
finalizeNative :: SemanticModel -> Subsystem -> Maybe Text
finalizeNative model s
    | subKind s `elem` [RootHandle, LibraryHandle] =
        (<> "Finalize") <$> resourceNamespace (namespaces model) (subHandle s)
    | otherwise = Nothing

-- Additional constants

constantsExtraMembers :: SemanticModel -> Text -> [Text]
constantsExtraMembers model = jxConstants . extrasOf model

-- Sealed option groups

-- | C fields that become one Kotlin field of a sealed type: @proxy_type@,
-- @proxy_host@, and @proxy_port@ become @proxy: ProxyOptions.Type@.
data SealedGroup = SealedGroup
    { sealedGroupFieldName :: Text    -- ^ On @ToxOptions@.
    , sealedGroupClass     :: Text    -- ^ @ProxyOptions@.
    , sealedGroupTypeName  :: Text
    , sealedGroupDefault   :: Text
    , sealedGroupCFields   :: [Text]
    } deriving (Show, Eq)

-- | @Tox_Options@ fields with a common first word @X@, if there are 2 or
-- more and one is an enum @X_type@.
sealedGroups :: SemanticModel -> [SealedGroup]
sealedGroups model = case K.handlesOfKind model SettingsHandle of
    [] -> []
    options : _ ->
        [ SealedGroup
            { sealedGroupFieldName = camelCase prefix
            , sealedGroupClass     = pascalCase prefix <> "Options"
            , sealedGroupTypeName  = pascalCase prefix <> "Options.Type"
            , sealedGroupDefault   = pascalCase prefix <> "Options.None"
            , sealedGroupCFields   = map propName groupProps
            }
        | (prefix, groupProps) <- groupedByPrefix options
        , isQualifiedGroup prefix groupProps
        ]
  where

    -- Exclude the log callback and user data.
    groupedByPrefix options =
        let visible = filter (visiblePropType . propType)
                            (properties options)
            firstToken p = case Text.splitOn "_" (propName p) of
                (t : _) -> t
                []      -> propName p
            keyOf p = (firstToken p, [p])
            merged = List.foldl' insertOrAppend [] (map keyOf visible)
            insertOrAppend acc (k, ps) =
                case List.lookup k acc of
                    Just existing -> (k, existing ++ ps) : filter ((/= k) . fst) acc
                    Nothing       -> acc ++ [(k, ps)]
        in merged

    visiblePropType (SHandle _)   = False
    visiblePropType (SCallback _) = False
    visiblePropType _             = True

    isQualifiedGroup prefix ps =
        length ps >= 2
        && any (\p -> propName p == prefix <> "_type"
                   && isEnumType (propType p)) ps

    isEnumType (SEnum _) = True
    isEnumType _         = False

lookupSealedGroup :: SemanticModel -> Text -> Maybe SealedGroup
lookupSealedGroup model pname =
    case filter (\g -> pname `elem` sealedGroupCFields g) (sealedGroups model) of
        (g : _) -> Just g
        []      -> Nothing

-- | Access expression for a grouped C field (e.g. @proxy.proxyHost@).
sealedGroupAccess :: SemanticModel -> Text -> Maybe Text
sealedGroupAccess model cField = (\g -> sealedGroupFieldName g <> "." <> camelCase cField) <$> lookupSealedGroup model cField

-- Additional JNI

-- | Return extra JNI natives beyond generated methods (finaliser and
-- hand-written subsystem natives).
jniExtraNatives :: SemanticModel -> Text -> [SJvmNative]
jniExtraNatives model cls =
    [ SJvmNative fin "void" [("int", "instanceNumber")] Nothing | Just fin <- [finalizeOf model cls] ]
    ++ jxNatives (extrasOf model cls)

jniExtraJavaImports :: SemanticModel -> Text -> [Text]
jniExtraJavaImports model = jxJavaImports . extrasOf model

finalizeOf :: SemanticModel -> Text -> Maybe Text
finalizeOf model cls = ownerOf model cls >>= finalizeNative model

-- | Additional @natives.h@ pairs without a resource.
cppExtraNativeRefs :: SemanticModel -> Text -> [(Text, Text)]
cppExtraNativeRefs model = jxNativeRefs . extrasOf model

--------------------------------------------------------------------------------
-- Exception class extras
--------------------------------------------------------------------------------

exceptionExtraCodes :: SemanticModel -> Text -> [(Text, Maybe Text)]
exceptionExtraCodes model errEnum =
    [ (codeMember, Just (codeKdoc ownerName))
    | (methodNm, synth) <- syntheticExceptionMethods model
    , synth == errEnum
    , let ownerName = ownerResourceName model methodNm
    , let codeMember = Text.toUpper ownerName <> "_NOT_FOUND"
    ]
  where
    codeKdoc r = "The " <> Text.toLower r
              <> " number passed did not designate a valid "
              <> Text.toLower r <> "."

--------------------------------------------------------------------------------
-- Synthetic exceptions
--------------------------------------------------------------------------------

-- | Exception for a public function that fills a byte buffer and returns
-- @bool@ with no @Tox_Err_*@, so failing throws instead of tripping a value
-- class's size check.
syntheticExceptionFor :: SemanticModel -> Text -> Maybe Text
syntheticExceptionFor model mn =
    case [ enumNm | (m, enumNm) <- syntheticExceptionMethods model, m == mn ] of
        (e : _) -> Just e
        []      -> Nothing

syntheticExceptionEnums :: SemanticModel -> [SEnumModel]
syntheticExceptionEnums model =
    [ SEnumModel
        { enumName         = enumNm
        , enumSemanticName = stripToxErrPrefix enumNm
        , enumMembers      = []
        , enumKind         = ErrorEnum
        , enumFile         = file
        }
    | (mn, enumNm) <- syntheticExceptionMethods model
    , file <- take 1
        [ resourceFile r
        | r <- resources model
        , any ((== mn) . methodName) (methods r)
        ]
    ]
  where
    stripToxErrPrefix n = case Text.stripPrefix (classPrefix model <> "_") n of
        Just rest -> rest
        Nothing   -> n

syntheticExceptionMethods :: SemanticModel -> [(Text, Text)]
syntheticExceptionMethods model =
    [ (methodName m, deriveEnumName (methodName m))
    | r <- resources model
    , resourceName r `elem` publicApiResources model
    , m <- methods r
    , needsSyntheticException m
    ]
  where
    needsSyntheticException m =
        methodErrorType m == Nothing
        && methodRole m /= StaticRole
        && cReturnTypeOf m == Just SBool
        && isByteOutput (output m)

    cReturnTypeOf m = case methodMapping m of
        CustomMapping cmap -> Just (cReturnType cmap)
        _                  -> Nothing

    isByteOutput (SFixedBytes _ _) = True
    isByteOutput SBytes            = True
    isByteOutput _                 = False

    -- Map @tox_hash@ to @Tox_Err_Hash@.
    errPrefix = classPrefix model <> "_Err_"
    deriveEnumName mn = case Text.stripPrefix (K.rootLibrary model <> "_") mn of
        Just rest -> errPrefix <> Text.intercalate "_" (map pascalCase (Text.splitOn "_" rest))
        Nothing   -> errPrefix <> pascalCase mn

ownerResourceName :: SemanticModel -> Text -> Text
ownerResourceName model mn =
    case [ r | r <- resources model
             , resourceName r `elem` publicApiResources model
             , m <- methods r
             , methodName m == mn
         ] of
        (r : _) -> resourceName r
        []      -> classPrefix model

--------------------------------------------------------------------------------
-- Error enums and options
--------------------------------------------------------------------------------

-- | Whether a public method throws this error enum. The C++ @HANDLE@s use it
-- too (a @HANDLE@ for a missing Kotlin class fails at runtime).
errorEnumIsReachable :: SemanticModel -> Text -> Bool
errorEnumIsReachable model name = name `elem`
    [ ref
    | r <- resources model
    , m <- methods r
    , not (isHiddenFromPublicApi model (methodName m))
    , Just ref <- [methodErrorType m]
    ]

-- | List @Tox_Options@ fields passed to @toxNew@ for Kotlin, Java native, and
-- C++ setters. We exclude C locking because C++ always enables it. A callback
-- in 'optionEvents' becomes a @bool@ field (true sets the callback).
optionsWireFields :: SemanticModel -> [SProperty]
optionsWireFields model =
    case K.handlesOfKind model SettingsHandle of
        [] -> []
        options : _ ->
            [ wired p
            | p <- properties options
            , visible p
            , p `notElem` K.lockingOptions model
            ]
  where
    delivered = [ optProperty o | r <- filter isRoot (resources model), o <- optionEvents model r ]
    wired p = if p `elem` delivered then p { propType = SBool } else p
    visible p = case propType p of
        SHandle _   -> False
        SCallback _ -> p `elem` delivered
        _           -> True

--------------------------------------------------------------------------------
-- Public-API filtering
--------------------------------------------------------------------------------

-- | Resources in the public API: core and AV, excluding settings (Kotlin has
-- @ToxOptions@) and standalone handles.
publicApiResources :: SemanticModel -> [Text]
publicApiResources model = coreResourceNames model ++ avResourceNames model

-- | Check if an interface binds a static function (runtime version getters, or
-- standalone handle functions like @ToxCrypto@ apart from enum namers and
-- constants-object sizes).
bindsStatic :: SemanticModel -> Text -> SMethod -> Bool
bindsStatic model iface m =
    methodName m `elem` K.versionParts model
        || interfaceAllowsStatics model iface && not (isEnumNamer m || "_length" `Text.isSuffixOf` methodName m)

interfaceAllowsStatics :: SemanticModel -> Text -> Bool
interfaceAllowsStatics model iface = any ((== StandaloneHandle) . subKind) (ownerOf model iface)

-- | Resource bound as the implicit receiver of an interface.
interfaceSelfResource :: SemanticModel -> Text -> Maybe Text
interfaceSelfResource model iface = listToMaybe
    [ resourceName (subHandle s) | s <- subsystems model, subClass s == iface, subKind s `elem` [RootHandle, LibraryHandle] ]

-- | True for Impl lifecycle constructors (root and library handles, not
-- standalone handles like @tox_pass_key_derive@).
isLifecycleConstructor :: SemanticModel -> Text -> Bool
isLifecycleConstructor model n = n `elem`
    [ methodName m | r <- resources model
    , K.resourceKind model r `elem` [RootHandle, LibraryHandle]
    , m <- methods r, methodRole m == Constructor ]

-- | Whether a method has no JNI native: old group calls in toxav.h (they work
-- on a Tox), @toxav_get_tox@ (a Tox that ToxAV doesn't own), and the separate
-- audio and video loops.
hasNoJniShim :: SemanticModel -> SMethod -> Bool
hasNoJniShim model m = any shimless [ r | r <- resources model, m `elem` methods r ]
  where
    shimless r = declaredElsewhere r m || returnsBorrowed r m || partLoop r
    partLoop r =
        any (`Text.isSuffixOf` methodName m) ["_iterate", "_iteration_interval"]
        && methodName m `notElem` map (cPrefix r <>) ["iterate", "iteration_interval"]

isHiddenFromPublicApi :: SemanticModel -> Text -> Bool
isHiddenFromPublicApi model n =
    n `elem` jvmHidden (targets model)
    || setsUpEvents
    || returnsOthers
    || isOptionsHidden model n
    || isFriendPollingGetter model n
    || isPairedSizeGetter model n
    || isCallbackSetterOnOptionsHandle model n
  where
    -- Root initialisation for event lists (e.g. @tox_events_init@).
    setsUpEvents = or
        [ cPrefix v `Text.isPrefixOf` n
        | r <- resources model, isRoot r, m <- methods r, methodName m == n
        , v <- K.handlesOfKind model ViewList ]
    -- Non-owning handle returned by @toxav_get_tox@.
    returnsOthers = or
        [ True | r <- resources model, m <- methods r, methodName m == n, returnsBorrowed r m
        , SHandle h <- [output m]
        , o <- resources model, resourceName o == h, K.resourceKind model o `elem` [RootHandle, LibraryHandle] ]

-- | Hide settings functions other than property setters, because Kotlin passes
-- @ToxOptions@ fields directly to @toxNew@.
isOptionsHidden :: SemanticModel -> Text -> Bool
isOptionsHidden model n = or
    [ n `notElem` [ w | p <- properties r, Just w <- [propWrite p] ]
    | r <- K.handlesOfKind model SettingsHandle, m <- methods r, methodName m == n ]

-- | True for polling getters replaced by a callback on event-driven resources
-- (e.g. @tox_friend_get_name@ and @tox_friend_name_cb@).
isFriendPollingGetter :: SemanticModel -> Text -> Bool
isFriendPollingGetter model methodN = or
    [ True
    | (resName, kept) <- jvmEventOnly (targets model)
    , r <- resources model, resourceName r == resName
    , Just stateName <- [Text.stripPrefix (cPrefix r <> "get_") methodN]
    , stateName `notElem` kept
    , cPrefix r <> stateName <> "_cb" `elem` map cbCName (callbacks model) ]

isPairedSizeGetter :: SemanticModel -> Text -> Bool
isPairedSizeGetter model methodN =
    case Text.stripSuffix "_size" methodN of
        Just base
            -> base `elem` allMethodNames
        Nothing
            -> False
  where
    allMethodNames =
        [ methodName m
        | r <- resources model
        , m <- methods r
        ]

-- | Whether a method is a setter for an option with no @ToxOptions@ field
-- (e.g. @log_user_data@).
isCallbackSetterOnOptionsHandle :: SemanticModel -> Text -> Bool
isCallbackSetterOnOptionsHandle model methodN =
    case Text.stripPrefix setPrefix methodN of
        Just propRaw ->
            case [ propType p
                 | r <- resources model
                 , K.isSettings model r
                 , p <- properties r
                 , propName p == propRaw
                 ] of
                (SHandle _   : _) -> True
                (SCallback _ : _) -> True
                _                 -> False
        Nothing -> False
  where
    setPrefix = maybe "" ((<> "set_") . cPrefix) (listToMaybe (K.handlesOfKind model SettingsHandle))


--------------------------------------------------------------------------------
-- Constants
--------------------------------------------------------------------------------

-- | Return constants for a subsystem class: standalone crypto constants (like
-- @TOX_PASS_KEY_LENGTH@) or remaining root constants. We skip runtime version
-- constants ('K.isVersionConstant').
subsystemConstants :: SemanticModel -> Subsystem -> [SConstantModel]
subsystemConstants model s = filter (not . K.isVersionConstant model . constantName) $ case subKind s of
    RootHandle       -> filter (not . isCryptoConstant model . constantName) (constants model)
    StandaloneHandle -> filter (isCryptoConstant model . constantName) (constants model)
    _                -> []

isCryptoConstant :: SemanticModel -> Text -> Bool
isCryptoConstant model n =
    Text.toUpper (standalonePrefix model) `Text.isPrefixOf` n || n `elem` jvmStandaloneConstants (targets model)
