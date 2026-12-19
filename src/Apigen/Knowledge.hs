{-# LANGUAGE OverloadedStrings #-}
-- | Centralise Tox-specific metadata for all generators. We infer most rules
-- from header conventions and record remaining facts explicitly. Generators
-- should query this module instead of inspecting C names directly.
module Apigen.Knowledge
    ( infer
      -- * Libraries
    , libraryWords
    , rootLibrary
    , versionParts
    , isVersionConstant
    , libraryHandles
      -- * Resources
    , resourceKind
    , isView
    , isViewList
    , isSettings
    , keepsHandler
    , borrowed
    , handedOutBy
    , variantTags
    , idScope
    , resourceIdType
    , resourceKey
    , eventKey
      -- * Functions
    , endsId
    , namedFor
    , lengthOf
    , enumParam
    , failureReturn
    , secretArrays
    , arrayPrefixes
    , minimumSize
    , eventsVariant
    , handlesOfKind
    , rootEvent
    , rootSettings
    , registeredCallbacks
    , isLoopFunction
    , isRawPointer
    , alwaysOnOptions
    , lockingOptions
    , isLockingAccessor
    , isSecretBytes
    , toStringFunction
    , isUnixTime
    , specialValues
    , nullMeans
    , isMilliseconds
    , isText
    , frames
    , frameIn
      -- * Facts
    , factReport
    ) where

import qualified Apigen.Facts    as Facts
import           Apigen.Semantic
import           Apigen.SizeExpr (SizeExpr (..), sizeExprVars)
import           Control.Monad   (guard)
import           Data.List       (find, isPrefixOf, isSuffixOf, nub, sortOn,
                                  tails)
import           Data.Maybe      (fromMaybe, isJust, isNothing, listToMaybe,
                                  mapMaybe)
import           Data.Text       (Text)
import qualified Data.Text       as Text

-- | Infer knowledge from the model and facts.
infer :: SemanticModel -> SKnowledge
infer model = SKnowledge
    { kLibraries      = libs
    , kResourceKinds  = [ (resourceName r, kindOf r) | r <- res ]
    , kBorrows        = [ (resourceName r, SKnown p FromStructure)
                        | r <- res, resourceType r == ResHandle, not (isRoot r)
                        , any ((== Constructor) . methodRole) (methods r)
                        , Just p <- [parent r] ]
    , kHandlerKeepers = [ SKnown (resourceName r) FromStructure
                        | r <- res, resourceType r == ResHandle, not (isRoot r), not (null (events r)) ]
    , kHandedOutBy    = nub $
        [ (memberType m, SKnown (variantName v) FromStructure) | v <- variants model, m <- variantMembers v ]
        ++ [ (e, SKnown (resourceName c) FromStructure) | c <- res, Iterable (SHandle e) _ _ <- traits c ]
    , kVariantTags    = [ SKnown (enumName e) FromStructure
                        | v <- variants model, Just e <- [findEnum (variantTypeEnum v)] ]
    , kIdScopes       = [ (resourceName r, SKnown s FromStructure) | r <- res, Just s <- [idScopeOf r] ]
    , kIdEnders       = [ SKnown f (FromFact "a naming convention for functions that invalidate an ID")
                        | f <- Facts.idDestructors ]
    , kLengths        = concatMap lengths [ cm | r <- res, m <- methods r, CustomMapping cm <- [methodMapping m] ]
    , kEnumParams     = [ (k, SKnown e (FromFact "an integer typedef named after the enum"))
                        | (k, e) <- Facts.enumValuedParams ]
    , kFailureReturns = [ (f, SKnown v (FromFact "an error enum parameter"))
                        | (f, v) <- Facts.failureReturns ]
    , kSecretArrays   = [ SKnown a (FromFact "a naming convention or qualifier for secrets")
                        | a <- Facts.secretArrays ]
    , kArrayPrefixes  = [ (a, SKnown p (FromFact "a typedef describing the array parts"))
                        | (a, p) <- Facts.arrayPrefixes ]
    , kMinimumSizes   = [ (k, SKnown v (FromFact "a minimum-size qualifier on the array"))
                        | (k, v) <- Facts.minimumSizes ]
    -- Collect iterate, iteration interval, and root view-list setup (e.g.
    -- tox_events_init).
    , kLoopFunctions  = nub $
        [ SKnown f FromNaming | f <- functionNames
        , any (`Text.isSuffixOf` f) ["_iterate", "_iteration_interval"] ]
        ++ [ SKnown (methodName m) FromStructure
           | r <- res, isRoot r, m <- methods r
           , Just o <- [find (\o -> cPrefix o `Text.isPrefixOf` methodName m && o /= r) res]
           , knownValue (kindOf o) == ViewList ]
    , kFrames         = [ SKnown f FromStructure | f <- inferFrames (map libWord libs) model ]
    , kUnixTimes      = [ SKnown f (FromFact "a Unix time typedef for the integer")
                        | f <- Facts.unixTimes ]
    , kSpecialValues  = [ (k, SKnown v (FromFact "a #define for the value"))
                        | (k, v) <- Facts.specialValues ]
    , kMeaningfulNulls = [ SKnown k (FromFact "a requirement describing what NULL does")
                         | k <- Facts.meaningfulNulls ]
    , kMilliseconds   = [ SKnown f (FromFact "a millisecond typedef for the integer")
                        | f <- Facts.millisecondDurations ]
    }
  where
    res = resources model
    findEnum n = find (\e -> enumSemanticName e == n || enumName e == n) (enums model)

    libs = [ SLibrary w (resourceName <$> find ((== w <> "_") . cPrefix) res) | w <- words' ]
    words' = sortOn (/= root) . nub $ mapMaybe firstWord functionNames
    root = maybe "" (Text.toLower . Text.dropWhileEnd (== '_') . cPrefix) (find isRoot res)
    functionNames = [ methodName m | r <- res, m <- methods r ] ++ map cbCName (callbacks model)
    firstWord n = case Text.breakOn "_" n of
        (w, rest) | not (Text.null w), not (Text.null rest) -> Just (Text.toLower w)
        _ -> Nothing

    -- Scope a root child id to a sibling if that sibling id always precedes it
    -- (e.g. friend number before file number).
    idScopeOf r = do
        ResId (SResourceId i) <- Just (resourceType r)
        guard (parent r == (resourceName <$> find isRoot res))
        let before ps = listToMaybe [ paramType a | (a, b) <- zip ps (drop 1 ps), paramType b == SResourceId i ]
            holding = [ ps | ps <- paramLists, SResourceId i `elem` map paramType ps ]
        [Just (SResourceId j)] <- Just (nub (map before holding))
        owner <- find (\o -> resourceType o == ResId (SResourceId j) && parent o == parent r) res
        return (resourceName owner, j)
    paramLists = [ inputs m | r <- res, m <- methods r ] ++ map cbParams (callbacks model)

    views = [ memberType m | v <- variants model, m <- variantMembers v ] ++ map variantName (variants model)
    kindOf r
        | isRoot r = SKnown RootHandle FromStructure
        | ResId _ <- resourceType r = SKnown IdResource FromStructure
        | resourceName r `elem` views = SKnown View FromStructure
        | or [ e `elem` views | Iterable (SHandle e) _ _ <- traits r ] = SKnown ViewList FromStructure
        | any ((== Just (resourceName r)) . libHandle) libs = SKnown LibraryHandle FromNaming
        | isNothing (parent r)
        , any ((`elem` [Constructor, Destructor]) . methodRole) (methods r)
        , any (isJust . propWrite) (properties r) = SKnown SettingsHandle FromStructure
        | isNothing (parent r)
        , any ((== Constructor) . methodRole) (methods r) = SKnown StandaloneHandle FromStructure
        | otherwise = SKnown OtherHandle FromStructure

    -- Match a length parameter immediately following a buffer.
    lengths cm =
        [ ((cFunctionName cm, len), SKnown (paramName p) FromStructure)
        | ((SemanticArg k, _), (BufferSize _, len)) <- zip args (drop 1 args)
        , Just p <- [listToMaybe (drop k (cSemParams cm))] ]
      where
        args = zip (argMapping cm) (cArgNames cm)

-- | Get lowercase library prefixes with root first (@tox@, @toxav@).
libraryWords :: SemanticModel -> [Text]
libraryWords = map libWord . kLibraries . knowledge

-- | Return the root library word.
rootLibrary :: SemanticModel -> Text
rootLibrary = maybe "" libWord . listToMaybe . kLibraries . knowledge

-- | Return root library version functions, major first (e.g.
-- @tox_version_major@). Bindings call these at runtime.
versionParts :: SemanticModel -> [Text]
versionParts model = [ rootLibrary model <> "_version_" <> p | p <- ["major", "minor", "patch"] ]

-- | Check whether a constant is a header version macro (e.g.
-- @TOX_VERSION_MAJOR@). These change every release, so bindings should not
-- hardcode the header value.
isVersionConstant :: SemanticModel -> Text -> Bool
isVersionConstant model n = n `elem` map Text.toUpper (versionParts model)

-- | Get handles for all non-root libraries.
libraryHandles :: SemanticModel -> [SResource]
libraryHandles model =
    [ r | l <- drop 1 (kLibraries (knowledge model)), Just h <- [libHandle l]
        , Just r <- [find ((== h) . resourceName) (resources model)] ]

resourceKind :: SemanticModel -> SResource -> SResourceKind
resourceKind model r = maybe OtherHandle knownValue (lookup (resourceName r) (kResourceKinds (knowledge model)))

isView, isViewList, isSettings :: SemanticModel -> SResource -> Bool
isView model r = resourceKind model r == View
isViewList model r = resourceKind model r == ViewList
isSettings model r = resourceKind model r == SettingsHandle

-- | Check whether a handle stores a callback handler (e.g. ToxAV).
keepsHandler :: SemanticModel -> SResource -> Bool
keepsHandler model r = resourceName r `elem` map knownValue (kHandlerKeepers (knowledge model))

-- | Get the parent resource that a handle cannot outlive.
borrowed :: SemanticModel -> SResource -> Maybe Text
borrowed model r = knownValue <$> lookup (resourceName r) (kBorrows (knowledge model))

-- | Get the variant or list resource that exposes this view.
handedOutBy :: SemanticModel -> Text -> Maybe Text
handedOutBy model n = knownValue <$> lookup n (kHandedOutBy (knowledge model))

-- | Return tag enums identifying variant members.
variantTags :: SemanticModel -> [Text]
variantTags = map knownValue . kVariantTags . knowledge

-- | The ID type of a resource (e.g. @Friend_Number@ for @Friend@ and
-- @Group_Peer_Id@ for @Group_Peer@).
resourceIdType :: SemanticModel -> Text -> Maybe SIdTypeModel
resourceIdType model r =
    find (\t -> any (\s -> idName t == r <> s) ["_Number", "_Id"]) (idTypes model)

-- | Get the owner resource and id type for a scoped id (e.g. @Friend@,
-- @Friend_Number@ for @File@).
idScope :: SemanticModel -> Text -> Maybe (Text, Text)
idScope model n = knownValue <$> lookup n (kIdScopes (knowledge model))

-- | Whether a function invalidates a resource ID.
endsId :: SemanticModel -> Text -> Bool
endsId model f = f `elem` map knownValue (kIdEnders (knowledge model))

-- | Match a root function to a resource by prefix (e.g. @tox_file_@ matches
-- File).
namedFor :: SemanticModel -> Text -> Maybe Text
namedFor model f = resourceName <$> find ((`Text.isPrefixOf` f) . cPrefix) others
  where
    others = sortOn (negate . Text.length . cPrefix) [ r | r <- resources model, not (isRoot r) ]

-- | Find the buffer parameter sized by a C length parameter.
lengthOf :: SemanticModel -> Text -> Text -> Maybe Text
lengthOf model f len = knownValue <$> lookup (f, len) (kLengths (knowledge model))

enumParam :: SemanticModel -> (Text, Text) -> Maybe Text
enumParam model k = knownValue <$> lookup k (kEnumParams (knowledge model))

failureReturn :: SemanticModel -> Text -> Maybe Integer
failureReturn model f = knownValue <$> lookup f (kFailureReturns (knowledge model))

secretArrays :: SemanticModel -> [Text]
secretArrays = map knownValue . kSecretArrays . knowledge

arrayPrefixes :: SemanticModel -> [(Text, Text)]
arrayPrefixes model = [ (a, knownValue p) | (a, p) <- kArrayPrefixes (knowledge model) ]

minimumSize :: SemanticModel -> (Text, Text) -> Maybe Text
minimumSize model k = knownValue <$> lookup k (kMinimumSizes (knowledge model))

-- | Find the getter for the stable key of an ID resource. The key stays the
-- same even if the library reuses the ID for something else. It is an array or
-- a typedef'd number. If there are several candidates, we prefer one that
-- events record alongside the ID (e.g. @file_serial@ with @file_number@), or
-- else one used to look up the ID (e.g. @friend_by_public_key@).
resourceKey :: SemanticModel -> SResource -> Maybe SMethod
resourceKey model r = do
    ResId (SResourceId i) <- Just (resourceType r)
    case candidates of
        [m] -> Just m
        cs  -> listToMaybe (filter (recorded model r) cs ++ filter (looked i) cs)
  where
    candidates =
        [ m
        | m <- methods r, methodRole m == ActionRole
        , isKey (output m)
        , all isId (inputs m) ]
    isKey (SFixedBytes (SizeVar size) _) = isJust (lookup size (arrayTypes model))
    isKey (SScalar _ _)                  = True
    isKey _                              = False
    isId p = case paramType p of
        SResourceId _ -> True
        _             -> False
    looked i m = case output m of
        SFixedBytes (SizeVar size) _ -> size `elem` lookups i
        _                            -> False
    lookups i =
        [ size | r' <- resources model, m <- methods r'
        , output m == SResourceId i
        , SParameter { paramType = SFixedBytes (SizeVar size) _ } <- inputs m ]

-- | Check whether an event records this key alongside an ID of the resource.
recorded :: SemanticModel -> SResource -> SMethod -> Bool
recorded model r k = or
    [ has ev (paramName p) && maybe False (has ev) (keyField r k (paramName p))
    | ResId i <- [resourceType r]
    , h <- handlesOfKind model RootHandle, e <- events h
    , p <- eventParams e, paramType p == i
    , ev <- resources model ]
  where
    has ev name = any ((== cPrefix ev <> "get_" <> name) . methodName) (methods ev)

-- | Name the key field for an ID field. We drop the last word of the field and
-- append the key name (e.g. @friend_public_key@ for @friend_number@, and
-- @file_id@ rather than @file_file_id@ for @file_number@).
keyField :: SResource -> SMethod -> Text -> Maybe Text
keyField r k field = do
    key <- Text.splitOn "_" <$> Text.stripPrefix (cPrefix r <> "get_") (methodName k)
    let own = filter (not . Text.null) (Text.splitOn "_" (cPrefix r))
        shared = fromMaybe 0 (find (\n -> take n key `isSuffixOf` own) [length key - 1, length key - 2 .. 1])
        stem = reverse (drop 1 (reverse (Text.splitOn "_" field)))
    return (Text.intercalate "_" (stem ++ drop shared key))

-- | Find the getter for the key of an ID field in an event. The library reads
-- the key when the event happens, before it can reuse the ID for something
-- else.
eventKey :: SemanticModel -> SResource -> SParameter -> Maybe SMethod
eventKey model ev p = do
    SResourceId i <- Just (paramType p)
    r <- find ((== ResId (SResourceId i)) . resourceType) (resources model)
    k <- resourceKey model r
    name <- keyField r k (paramName p)
    find ((== cPrefix ev <> "get_" <> name) . methodName) (methods ev)

-- | Find the view variant (such as events).
eventsVariant :: SemanticModel -> Maybe SVariant
eventsVariant model = find isViews (variants model)
  where
    isViews v = any (\r -> resourceName r == variantName v && isView model r) (resources model)

-- | Look up a root event by name (e.g. @friend_name@).
rootEvent :: SemanticModel -> Text -> Maybe SEvent
rootEvent model name = listToMaybe [ e | r <- handlesOfKind model RootHandle, e <- events r, eventName e == name ]

-- | All resources of the given kind.
handlesOfKind :: SemanticModel -> SResourceKind -> [SResource]
handlesOfKind model k = filter ((== k) . resourceKind model) (resources model)

-- | Find the root constructor settings handle (others may exist).
rootSettings :: SemanticModel -> Maybe SResource
rootSettings model = listToMaybe
    [ s | root <- filter isRoot (resources model), m <- methods root, methodRole m == Constructor
        , p <- inputs m, s <- handlesOfKind model SettingsHandle, paramType p == SHandle (resourceName s) ]

-- | List callback types that a resource registers (e.g. settings log callback).
registeredCallbacks :: SemanticModel -> SResource -> [SCallbackTypeModel]
registeredCallbacks model r = nub
    [ cb | m <- methods r, methodRole m == RegistrarRole, p <- inputs m, SCallback n <- [paramType p]
         , cb <- callbacks model, cbName cb == n || cbCName cb == n ]

-- | Settings options that make C copy input data (see 'Facts.alwaysOnOptions').
alwaysOnOptions :: SemanticModel -> [SProperty]
alwaysOnOptions model =
    [ p | r <- handlesOfKind model SettingsHandle, p <- properties r, propName p `elem` Facts.alwaysOnOptions ]

-- | Settings options that make C lock each call. Bindings enable these before
-- creating the root handle, except Go, which uses one shared mutex in Go (see
-- 'Facts.lockingOptions').
lockingOptions :: SemanticModel -> [SProperty]
lockingOptions model =
    [ p | r <- handlesOfKind model SettingsHandle, p <- properties r, propName p `elem` Facts.lockingOptions ]

-- | Whether a method reads or writes one of 'lockingOptions' (bindings don't
-- expose these).
isLockingAccessor :: SemanticModel -> SMethod -> Bool
isLockingAccessor model m =
    methodName m `elem` [ n | p <- lockingOptions model, Just n <- [propRead p, propWrite p] ]

-- | Check if function byte buffers contain secret data.
isSecretBytes :: Text -> Bool
isSecretBytes f = f `elem` Facts.secretBytes

-- | Find the to_string function for an enum, e.g. @lib_connection_to_string@
-- for @Lib_Connection@.
toStringFunction :: SemanticModel -> SEnumModel -> Maybe Text
toStringFunction model e = find (== f) [ methodName m | r <- resources model, m <- methods r ]
  where
    f = Text.toLower (enumName e) <> "_to_string"

-- | Check whether a function drives an event loop that bindings call directly.
isLoopFunction :: SemanticModel -> Text -> Bool
isLoopFunction model f = f `elem` map knownValue (kLoopFunctions (knowledge model))

-- | Check whether a function returns a Unix time in seconds.
isUnixTime :: SemanticModel -> Text -> Bool
isUnixTime model f = f `elem` map knownValue (kUnixTimes (knowledge model))

-- | Parameters of a function that have a special value, returning the
-- parameter name, the name of that meaning, and the C value.
specialValues :: SemanticModel -> Text -> [(Text, (Text, Text))]
specialValues model f = [ (p, knownValue v) | ((f', p), v) <- kSpecialValues (knowledge model), f' == f ]

-- | Check whether a function returns a duration in milliseconds.
isMilliseconds :: SemanticModel -> Text -> Bool
isMilliseconds model f = f `elem` map knownValue (kMilliseconds (knowledge model))

-- | Check whether NULL is a meaningful value for a parameter.
nullMeans :: SemanticModel -> (Text, Text) -> Bool
nullMeans model k = k `elem` map knownValue (kMeaningfulNulls (knowledge model))

-- | Check whether a byte array holds text (names, messages, titles, topics,
-- and passwords). These stay bytes as sent by peers, though Go can still
-- expose them as strings.
isText :: Text -> Bool
isText n = any (`Text.isSuffixOf` n) ["name", "message", "title", "topic", "password"]

-- | True for untyped C pointers (callbacks and @void *@).
isRawPointer :: SType -> Bool
isRawPointer (SCallback _)    = True
isRawPointer (SHandle "void") = True
isRawPointer _                = False

-- | Format a report of hardcoded facts and suggested header annotations.
factReport :: SemanticModel -> Text
factReport model = Text.unlines $ concat
    [ section "Id scopes" [ (r <> ": " <> f <> " " <> t, s) | (r, SKnown (f, t) s) <- kIdScopes k ]
    , section "Functions invalidating an ID" [ (v, s) | SKnown v s <- kIdEnders k ]
    , section "Enum-valued integers" [ (f <> " " <> p <> ": " <> v, s) | ((f, p), SKnown v s) <- kEnumParams k ]
    , section "Integer failure returns" [ (f <> ": " <> tshow v, s) | (f, SKnown v s) <- kFailureReturns k ]
    , section "Secret arrays" [ (v, s) | SKnown v s <- kSecretArrays k ]
    , section "Array prefixes" [ (a <> " starts with " <> v, s) | (a, SKnown v s) <- kArrayPrefixes k ]
    , section "Minimum sizes" [ (f <> " " <> p <> ": " <> v, s) | ((f, p), SKnown v s) <- kMinimumSizes k ]
    , section "Unix times" [ (f, s) | SKnown f s <- kUnixTimes k ]
    , section "Millisecond durations" [ (f, s) | SKnown f s <- kMilliseconds k ]
    , section "Meaningful NULLs" [ (f <> " " <> p, s) | SKnown (f, p) s <- kMeaningfulNulls k ]
    , section "Special values" [ (f <> " " <> p <> ": " <> v <> " is " <> n, s) | ((f, p), SKnown (n, v) s) <- kSpecialValues k ]
    ]
  where
    k = knowledge model
    tshow :: Show a => a -> Text
    tshow = Text.pack . show
    section title entries = case [ (e, how) | (e, FromFact how) <- entries ] of
        []  -> []
        fs  -> ("# " <> title) : [ "- " <> e <> " (" <> how <> ")" | (e, how) <- fs ] ++ [""]

-- | Detect frame parameter groups shared by a function and callback. A frame
-- contains a data array plus dimension parameters. The name is derived from
-- shared words (e.g. @toxav_audio_send_frame@ and
-- @toxav_audio_receive_frame_cb@ produce @Audio_Frame@).
inferFrames :: [Text] -> SemanticModel -> [(Text, [Text])]
inferFrames libWords model =
    [ (name, run)
    | run <- nub (map fst candidates)
    , let names = [ n | (r, n) <- candidates, r == run ]
    , name : _ <- [sortOn (negate . length . Text.splitOn "_") names]
    ]
  where
    candidates =
        [ (run, Text.intercalate "_" (map capital words'))
        | r <- resources model, m <- methods r
        , c <- callbacks model
        , Just run <- [frameRun (inputs m) (cbParams c)]
        , let words' = commonWords (nameWords (methodName m)) (nameWords (cbCName c))
        , not (null words')
        ]
    nameWords n = [ w | w <- Text.splitOn "_" (Text.toLower n), w `notElem` libWords, w /= "cb" ]
    capital w = Text.toUpper (Text.take 1 w) <> Text.drop 1 w

-- | Find the longest shared parameter run starting at the first array or size
-- variable.
frameRun :: [SParameter] -> [SParameter] -> Maybe [Text]
frameRun ps qs = listToMaybe
    [ drop start run
    | run <- sortOn (negate . length) (commonRuns (map paramName ps) (map paramName qs))
    , let sized = [ (paramName p, sizeExprVars s) | p <- ps, paramName p `elem` run, Just s <- [sizeOf (paramType p)] ]
    , not (null sized)
    , all (\(_, vs) -> not (null vs) && all (`elem` run) vs) sized
    , let used = map fst sized ++ concatMap snd sized
    , start : _ <- [[ i | (i, n) <- zip [0 :: Int ..] run, n `elem` used ]]
    , length (drop start run) >= 2
    ]
  where
    sizeOf t = case t of
        SFixedList _ s _ -> Just s
        SFixedBytes s _  -> Just s
        _                -> Nothing

-- | Find all common contiguous sublists of length two or more.
commonRuns :: Eq a => [a] -> [a] -> [[a]]
commonRuns xs ys = nub
    [ run
    | xt <- tails xs, yt <- tails ys
    , let run = map fst (takeWhile (uncurry (==)) (zip xt yt))
    , length run >= 2
    ]

-- | Words that appear in both lists, in order.
commonWords :: [Text] -> [Text] -> [Text]
commonWords (x : xs) ys
    | x `elem` ys = x : commonWords xs (drop 1 (dropWhile (/= x) ys))
    | otherwise   = commonWords xs ys
commonWords [] _ = []

-- | Get frame names and parameters (e.g. @Audio_Frame@).
frames :: SemanticModel -> [(Text, [Text])]
frames = map knownValue . kFrames . knowledge

-- | Match a frame in a parameter list. Returns the frame name, start index,
-- and parameter count including trailing array size variables (e.g. video
-- frame strides).
frameIn :: SemanticModel -> [SParameter] -> Maybe (Text, Int, Int)
frameIn model ps = listToMaybe
    [ (name, i, length run + length extra)
    | (name, run) <- frames model
    , (i, rest) <- zip [0 ..] (tails ps)
    , run `isPrefixOf` map paramName rest
    , let after = drop (length run) rest
          sizeVars = concat [ sizeExprVars s | p <- take (length run) rest, Just s <- [sizeOf (paramType p)] ]
          extra = takeWhile ((`elem` sizeVars) . paramName) after
    ]
  where
    sizeOf t = case t of
        SFixedList _ s _ -> Just s
        SFixedBytes s _  -> Just s
        _                -> Nothing
