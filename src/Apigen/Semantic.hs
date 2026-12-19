{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}

module Apigen.Semantic where

import           Apigen.SizeExpr (SizeExpr)
import           Apigen.Types    (Constness)
import           Data.Aeson      (FromJSON, ToJSON)
import           Data.Text       (Text)
import           GHC.Generics    (Generic)

data SType
    = SVoid
    | SBool
    | SInt Int           -- ^ Bit size (8, 16, 32, 64)
    | SUInt Int          -- ^ Bit size
    | SSizeT             -- ^ C size_t type
    | SString            -- ^ High-level UTF-8 string
    | SBytes             -- ^ High-level byte array
    | SFixedBytes SizeExpr Bool -- ^ Fixed-size byte array, flag for explicit size arg
    | SFixedList SType SizeExpr Bool -- ^ Fixed-size list of any type, flag for explicit size arg
    | SEnum Text         -- ^ Reference to an enum name
    | SHandle Text       -- ^ Opaque C handle
    | SCallback Text     -- ^ Function pointer / Callback
    | SResourceId Text   -- ^ Semantic ID of a resource (e.g. "FriendId")
    | SScalar Text SType -- ^ Typedef'd numeric unit (e.g. @Av_Bit_Rate@ over @SUInt 32@)
    | SList SType        -- ^ Homogeneous collection
    deriving (Show, Eq, Generic)

instance ToJSON SType
instance FromJSON SType

data CArgSource
    = ThisObject Constness -- ^ The primary instance pointer
    | PathObject Int Constness -- ^ Pointer to the N-th owning resource in hierarchy (0 = Root)
    | PathId Int           -- ^ The N-th identifier in hierarchy path
    | SemanticArg Int    -- ^ Maps to the N-th high-level argument
    | ErrorPtr           -- ^ Automatically handled output error pointer
    | BufferPtr (Maybe SizeExpr) -- ^ Output buffer (e.g. for getters), optional fixed size
    | BufferSize SType   -- ^ Length parameter (maps to length of SBytes/SString), of this C type
    | UserData           -- ^ Closure context pointer for callbacks
    | Constant Int       -- ^ Literal value required by the C API
    deriving (Show, Eq, Generic)

instance ToJSON CArgSource
instance FromJSON CArgSource

data SMethodRole
    = Constructor   -- ^ Creates a new resource instance
    | Destructor    -- ^ Destroys a resource instance
    | GetterRole    -- ^ Retrieves a property or state
    | SetterRole    -- ^ Modifies a property or state
    | ActionRole    -- ^ Performs a general operation
    | RegistrarRole -- ^ Registers a callback/event handler
    | StaticRole    -- ^ Global utility or constant provider
    | IterateRole   -- ^ Drives an event loop, flushing accumulated events to the binding
    deriving (Show, Eq, Generic)

instance ToJSON SMethodRole
instance FromJSON SMethodRole

data SMapping
    = StandardMapping -- ^ Follows the resource/role convention
    | CustomMapping CFunctionMapping -- ^ Irregular mapping requiring explicit detail
    deriving (Show, Eq, Generic)

instance ToJSON SMapping
instance FromJSON SMapping

data CFunctionMapping = CFunctionMapping
    { cFunctionName     :: Text
    , argMapping        :: [CArgSource]     -- ^ Positional mapping for C arguments
    , returnMapping     :: Maybe CArgSource   -- ^ How the C return maps to semantic result
    , cSizeFunctionName :: Maybe Text       -- ^ Function to call to get buffer size (for size-then-get)
    , cErrorType        :: Maybe Text       -- ^ The C error enum name
    , cSemParams        :: [SParameter]     -- ^ Semantic parameters for this C call
    , cReturnType       :: SType            -- ^ Original C return type
    , cArgNames         :: [Text]           -- ^ C parameter names, one per 'argMapping'
    } deriving (Show, Eq, Generic)

instance ToJSON CFunctionMapping
instance FromJSON CFunctionMapping

-- | Mapping between C return values and error enums.
data SResultStrategy
    = IgnoreReturn          -- ^ High-level API ignores the C return value
    | ReturnIsValue         -- ^ C return value is the semantic result
    | ReturnIsErrorCode     -- ^ C return value IS the error code itself
    | ReturnIsResult        -- ^ C return value is the success payload of a Result<T, E>
    deriving (Show, Eq, Generic)

instance ToJSON SResultStrategy
instance FromJSON SResultStrategy

data SMethod = SMethod
    { methodName           :: Text
    , methodRole           :: SMethodRole       -- ^ Semantic intent
    , inputs               :: [SParameter]
    , output               :: SType
    , methodConstness      :: Constness         -- ^ Derived from 'ThisObject' constness
    , methodErrorType      :: Maybe Text        -- ^ Linked Error Enum for exceptions/results
    , methodResultStrategy :: SResultStrategy  -- ^ How to interpret return vs error
    , methodMapping        :: SMapping          -- ^ How to call this in C
    , methodHasUserData    :: Bool              -- ^ Whether the C function takes UserData
    , methodConstants      :: [Text]            -- ^ Related #defines
    , methodReturnNullable :: Bool              -- ^ C return type was `_Nullable`
    , methodReturnConst    :: Bool              -- ^ C return type points to const
    , methodFile           :: Text              -- ^ Header file declaring it
    } deriving (Show, Eq, Generic)

instance ToJSON SMethod
instance FromJSON SMethod

data SParameter = SParameter
    { paramName      :: Text
    , paramType      :: SType
    , paramConstness :: Constness
    , paramConstants :: [Text]            -- ^ Related #defines
    , paramNullable  :: Bool              -- ^ A NULL pointer means "none"
    , paramLength    :: Maybe SType       -- ^ Type of the C length parameter after an array
    } deriving (Show, Eq, Generic)

instance ToJSON SParameter
instance FromJSON SParameter

data SProperty = SProperty
    { propName      :: Text
    , propType      :: SType
    , propRead      :: Maybe Text        -- ^ Name of the getter method
    , propWrite     :: Maybe Text        -- ^ Name of the setter method
    , propSize      :: Maybe Text        -- ^ Name of the size method (if any/separate)
    , propErrorType :: Maybe Text
    , propConstants :: [Text]            -- ^ Related #defines
    } deriving (Show, Eq, Generic)

instance ToJSON SProperty
instance FromJSON SProperty

data SResourceType
    = ResHandle
    | ResId SType -- ^ The ID type
    deriving (Show, Eq, Generic)

instance ToJSON SResourceType
instance FromJSON SResourceType

data SResource = SResource
    { resourceName    :: Text
    , cName           :: Text             -- ^ Original C type name
    , resourceType    :: SResourceType    -- ^ Handle-based or ID-based
    , cPrefix         :: Text             -- ^ C function prefix (e.g. "resource_")
    , isRoot          :: Bool             -- ^ True if this is the root context object (e.g. Tox)
    , parent          :: Maybe Text       -- ^ Hierarchical owner
    , lifecycleParent :: Maybe Text       -- ^ Resource required for creation (RAII dependency)
    , resourceFile    :: Text             -- ^ Header file declaring this resource's type
    , properties      :: [SProperty]
    , methods         :: [SMethod]
    , traits          :: [SResourceTrait] -- ^ Resource capabilities
    , events          :: [SEvent]         -- ^ High-level callbacks
    } deriving (Show, Eq, Generic)

instance ToJSON SResource
instance FromJSON SResource

data SResourceTrait
    = Iterable { iterElement :: SType, iterSize :: Text, iterAccessor :: Text }
    deriving (Show, Eq, Generic)

instance ToJSON SResourceTrait
instance FromJSON SResourceTrait

data SEvent = SEvent
    { eventName        :: Text
    , eventRegistrar   :: Text              -- ^ C function registering the callback
                                            -- (e.g. @tox_callback_friend_name@).
    , eventParams      :: [SParameter]
    , cCallback        :: Text              -- ^ The C typedef name for the callback
    , eventHasUserData :: Bool
    } deriving (Show, Eq, Generic)

instance ToJSON SEvent
instance FromJSON SEvent

data SVariant = SVariant
    { variantName     :: Text
    , variantTypeEnum :: Text
    , variantMembers  :: [SVariantMember]
    } deriving (Show, Eq, Generic)

instance ToJSON SVariant
instance FromJSON SVariant

data SVariantMember = SVariantMember
    { memberName   :: Text
    , memberType   :: Text
    , memberGetter :: Text
    } deriving (Show, Eq, Generic)

instance ToJSON SVariantMember
instance FromJSON SVariantMember

data SemanticModel = SemanticModel
    { enums        :: [SEnumModel]
    , constants    :: [SConstantModel]
    , idTypes      :: [SIdTypeModel]    -- ^ Mapping of semantic IDs to C types
    , scalarTypes  :: [SScalarTypeModel] -- ^ Other typedef'd numbers (units)
    , callbacks    :: [SCallbackTypeModel] -- ^ C Callback typedefs
    , resources    :: [SResource]
    , variants     :: [SVariant]
    , arrayTypes   :: [(Text, Text)]   -- ^ @(sizeConstant, semanticTypeName)@ for
                                       -- each @typedef uint8_t X[SIZE]@ array type.
    , commonPrefix :: Text             -- ^ Common prefix shared by resources/functions
    , diagnostics  :: [SDiagnostic]
    , knowledge    :: SKnowledge       -- ^ Inferred generator knowledge and its sources.
    , targets      :: STargets         -- ^ Output layout for each binding.
    , context      :: SContext         -- ^ Declarations from headers read only for name lookup.
    } deriving (Show, Eq, Generic)

-- | Type context from unbound headers (e.g. @tox_private.h@) for public
-- bindings.
data SContext = SContext
    { contextEnums     :: [SEnumModel]
    , contextCallbacks :: [SCallbackTypeModel]
    } deriving (Show, Eq, Generic)

instance ToJSON SContext
instance FromJSON SContext

emptyContext :: SContext
emptyContext = SContext [] []

-- | Target repository layout and per-language names not present in the C API.
data STargets = STargets
    { haskellModules         :: Text            -- ^ Root module of the safe API (e.g. @Network.Tox.C@).
    , haskellRawModules      :: Text            -- ^ Root module of the raw bindings (e.g. @FFI.Tox@).
    , haskellModuleDocs      :: [(Text, Text)]  -- ^ Safe module descriptions, keyed by last component.
    , headerModuleNames      :: [(Text, Text)]  -- ^ Module name overrides for headers that don't split
                                                -- (e.g. @toxencryptsave.h@ -> @EncryptSave@).
    , includeDir             :: Text            -- ^ Installed header directory (e.g. @tox@).
    , pythonPackage          :: Text            -- ^ Python package name (e.g. @pytox@).
    , cppNamespace           :: Text            -- ^ C++ namespace and header directory (e.g. @tox@).
    , dartPackage            :: Text            -- ^ Dart package name (e.g. @toxcore@).
    , dartLibrary            :: (Text, Text)    -- ^ Hand-written module and class loading the C library.
    , dartFfi                :: (Text, Text)    -- ^ Module and class generated by ffigen.
    , dartKeyClasses         :: [(Text, Text)]  -- ^ Hand-written classes for array types, by model name.
    , rustWrappers           :: [Text]          -- ^ Functions left to hand-written Rust resource wrappers.
    , rustPrivateEnums       :: [Text]          -- ^ Context enums used by the Rust crate itself.
    , rustCorePaths          :: [(Text, Text)]  -- ^ Field path from a hand-written handle struct to its
                                                -- core handle, per resource (e.g. @inner.core@).
    , rustWrapperNotes       :: [(Text, [Text])] -- ^ Notes in a resource wrapper file listing what stays
                                                 -- in hand-written code.
    , jvmPackage             :: Text            -- ^ JVM package name (e.g. @im.tox.tox4j@).
    , jvmNativeLibrary       :: Text            -- ^ JNI library name (e.g. @tox4j-c@).
    , jvmSubsystems          :: [(Text, Text)]  -- ^ Subsystem name overrides by header directory
                                                -- (e.g. @crypto@ for @toxencryptsave@).
    , jvmHidden              :: [Text]          -- ^ Functions omitted from the JVM API.
    , jvmEventOnly           :: [(Text, [Text])] -- ^ Resources with state delivered only via events,
                                                 -- plus any getters retained anyway.
    , jvmStandaloneConstants :: [Text]          -- ^ Root constants included in a standalone subsystem.
    , jvmExtras              :: [(Text, SJvmExtras)] -- ^ Hand-written members, by subsystem name.
    , goModule               :: Text            -- ^ Go module path (e.g. @github.com/TokTok/go-toxcore-c@).
    } deriving (Show, Eq, Generic)

-- | Hand-written JVM subsystem code added to generated classes.
data SJvmExtras = SJvmExtras
    { jxInterfaceGenerics :: [Text]          -- ^ Interface type parameters.
    , jxInterfaceMembers  :: [Text]
    , jxImplMembers       :: [Text]
    , jxConstants         :: [Text]
    , jxNatives           :: [SJvmNative]    -- ^ Natives in the JNI class.
    , jxJavaImports       :: [Text]
    , jxNativeRefs        :: [(Text, Text)]  -- ^ Natives and the C functions they call.
    } deriving (Show, Eq, Generic)

instance ToJSON SJvmExtras
instance FromJSON SJvmExtras

-- | Hand-written JNI native signature in Java types. We emit both the Java
-- declaration and javah header entry from it.
data SJvmNative = SJvmNative
    { jnName   :: Text
    , jnReturn :: Text           -- ^ A Java type, like @byte[]@.
    , jnParams :: [(Text, Text)] -- ^ Java type and name for each parameter.
    , jnThrows :: Maybe Text
    } deriving (Show, Eq, Generic)

instance ToJSON SJvmNative
instance FromJSON SJvmNative

noJvmExtras :: SJvmExtras
noJvmExtras = SJvmExtras [] [] [] [] [] [] []

instance ToJSON STargets
instance FromJSON STargets

emptyTargets :: STargets
emptyTargets = STargets "" "" [] [] "" "" "" "" ("", "") ("", "") [] [] [] [] [] "" "" [] [] [] [] [] ""

instance ToJSON SemanticModel
instance FromJSON SemanticModel

data SCallbackTypeModel = SCallbackTypeModel
    { cbName   :: Text
    , cbCName  :: Text
    , cbParams :: [SParameter]
    , cbFile   :: Text              -- ^ Header file declaring it
    } deriving (Show, Eq, Generic)

instance ToJSON SCallbackTypeModel
instance FromJSON SCallbackTypeModel

data SIdTypeModel = SIdTypeModel
    { idName  :: Text
    , idCName :: Text                  -- ^ Original C type name
    , idType  :: SType                  -- ^ Underlying integer type (e.g. SUInt 32)
    } deriving (Show, Eq, Generic)

instance ToJSON SIdTypeModel
instance FromJSON SIdTypeModel

-- | @typedef uint32_t Toxav_Bit_Rate;@
data SScalarTypeModel = SScalarTypeModel
    { scalarName  :: Text
    , scalarCName :: Text
    , scalarType  :: SType
    , scalarFile  :: Text   -- ^ The header declaring it.
    } deriving (Show, Eq, Generic)

instance ToJSON SScalarTypeModel
instance FromJSON SScalarTypeModel

data SEnumModel = SEnumModel
    { enumName         :: Text
    , enumSemanticName :: Text
    , enumMembers      :: [SEnumMember]
    , enumKind         :: SEnumKind
    , enumFile         :: Text      -- ^ Header file declaring it
    } deriving (Show, Eq, Generic)

instance ToJSON SEnumModel
instance FromJSON SEnumModel

data SEnumKind
    = ErrorEnum   -- ^ Function error enum with an OK member
    | ClosedEnum  -- ^ One of the listed members
    | OpenEnum    -- ^ Listed members or a client-defined value
    | FlagsEnum   -- ^ Any combination of member bits
    deriving (Show, Eq, Generic)

instance ToJSON SEnumKind
instance FromJSON SEnumKind

-- | A C enumerator storing the actual integer value rather than index (e.g.
-- @Toxav_Friend_Call_State@ bit flags).
data SEnumMember = SEnumMember
    { enumMemberCName :: Text -- ^ C enumerator name (e.g. TOX_FILE_KIND_DATA)
    , enumMemberName  :: Text -- ^ Semantic name with prefix stripped (e.g. DATA)
    , enumMemberValue :: Int
    } deriving (Show, Eq, Generic)

instance ToJSON SEnumMember
instance FromJSON SEnumMember

data SConstantModel = SConstantModel
    { constantName  :: Text
    , constantValue :: Int
    , constantFile  :: Text      -- ^ Header file declaring it
    } deriving (Show, Eq, Generic)

instance ToJSON SConstantModel
instance FromJSON SConstantModel

data SDiagnostic = SDiagnostic
    { severity :: SIsError
    , location :: Maybe SLocation
    , message  :: Text
    } deriving (Show, Eq, Generic)

instance ToJSON SDiagnostic
instance FromJSON SDiagnostic

data SIsError = Warning | Error deriving (Show, Eq, Generic, Ord)

instance ToJSON SIsError
instance FromJSON SIsError

data SLocation = SLocation
    { locFile   :: Text
    , locLine   :: Int
    , locColumn :: Int
    } deriving (Show, Eq, Generic)

instance ToJSON SLocation
instance FromJSON SLocation

-- | Source of inferred knowledge. Facts record details missing from C headers
-- and suggest header annotations.
data SSource
    = FromTypedef       -- ^ Inferred from a C type.
    | FromNaming        -- ^ Inferred from a header naming convention.
    | FromStructure     -- ^ Inferred from the shape of declarations.
    | FromFact Text     -- ^ Hardcoded fact, and how a header could express it.
    deriving (Show, Eq, Generic)

instance ToJSON SSource
instance FromJSON SSource

data SKnown a = SKnown
    { knownValue  :: a
    , knownSource :: SSource
    } deriving (Show, Eq, Generic)

instance ToJSON a => ToJSON (SKnown a)
instance FromJSON a => FromJSON (SKnown a)

-- | Role of a resource in generated bindings.
data SResourceKind
    = RootHandle        -- ^ The root handle (e.g. Tox).
    | LibraryHandle     -- ^ Handle for another library (e.g. ToxAV).
    | SettingsHandle    -- ^ Settings to fill in (e.g. Tox_Options).
    | ViewList          -- ^ A list of views (e.g. Tox_Events).
    | View              -- ^ A view of C-owned data (e.g. an event).
    | StandaloneHandle  -- ^ A handle created on its own (e.g. Tox_Pass_Key).
    | OtherHandle       -- ^ Any other handle.
    | IdResource        -- ^ A resource identified by an ID (e.g. a friend).
    deriving (Show, Eq, Generic)

instance ToJSON SResourceKind
instance FromJSON SResourceKind

-- | A C library prefix word and optional handle resource name.
data SLibrary = SLibrary
    { libWord   :: Text         -- ^ @tox@, @toxav@.
    , libHandle :: Maybe Text   -- ^ Resource prefixed by just 'libWord'.
    } deriving (Show, Eq, Generic)

instance ToJSON SLibrary
instance FromJSON SLibrary

-- | All Tox-specific generator metadata. We infer most rules from header
-- conventions and record remaining facts explicitly.
data SKnowledge = SKnowledge
    { kLibraries       :: [SLibrary]                         -- ^ Root library first.
    , kResourceKinds   :: [(Text, SKnown SResourceKind)]
    , kBorrows         :: [(Text, SKnown Text)]              -- ^ Resource and the resource it cannot outlive.
    , kHandlerKeepers  :: [SKnown Text]                      -- ^ Handles storing a callback handler.
    , kHandedOutBy     :: [(Text, SKnown Text)]              -- ^ Resource returned only by the paired resource.
    , kVariantTags     :: [SKnown Text]                      -- ^ Enums tagging which variant member a value is.
    , kIdScopes        :: [(Text, SKnown (Text, Text))]      -- ^ Resource, plus the owner resource and ID scoping its ID.
    , kIdEnders        :: [SKnown Text]                      -- ^ Functions that invalidate their ID.
    , kLengths         :: [((Text, Text), SKnown Text)]      -- ^ C length parameter and the parameter it sizes.
    , kEnumParams      :: [((Text, Text), SKnown Text)]      -- ^ Integer parameters holding enum values.
    , kFailureReturns  :: [(Text, SKnown Integer)]           -- ^ Functions returning this integer on failure.
    , kSecretArrays    :: [SKnown Text]                      -- ^ Array types holding secrets.
    , kArrayPrefixes   :: [(Text, SKnown Text)]              -- ^ Array type and the prefix array type it starts with.
    , kMinimumSizes    :: [((Text, Text), SKnown Text)]      -- ^ Minimum-sized inputs mapped to the failure result for shorter inputs.
    , kLoopFunctions   :: [SKnown Text]                      -- ^ Event-loop functions that bindings call themselves.
    , kFrames          :: [SKnown (Text, [Text])]            -- ^ Frame name and its parameter names.
    , kUnixTimes       :: [SKnown Text]                      -- ^ Functions returning a Unix time in seconds.
    , kSpecialValues   :: [((Text, Text), SKnown (Text, Text))] -- ^ Parameter, plus a name and value with a special meaning.
    , kMeaningfulNulls :: [SKnown (Text, Text)]              -- ^ Parameters where NULL is meaningful.
    , kMilliseconds    :: [SKnown Text]                      -- ^ Functions returning a duration in milliseconds.
    } deriving (Show, Eq, Generic)

instance ToJSON SKnowledge
instance FromJSON SKnowledge

emptyKnowledge :: SKnowledge
emptyKnowledge = SKnowledge [] [] [] [] [] [] [] [] [] [] [] [] [] [] [] [] [] [] [] []
