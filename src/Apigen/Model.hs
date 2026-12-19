{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Lookups in the semantic model that every backend needs.
module Apigen.Model
    ( mappingOf
    , allMethods
    , findEnum
    , findResource
    , idModel
    , sizeCompanions
    , defineValue
    , errorMembers
    , isSizeCompanion
    , eventFieldType
    , nameAfterType
    , nameIdsAfterTypes
    , shownName
    , docsAfterTypes
    , headerOf
    , enumIn
    , callbackIn
    , isEnumNamer
    , isOpenEnum
    , ignoresReturn
    , arrayTypeOf
    , unitBase
    , declaredElsewhere
    , returnsBorrowed
    , membersOf
    , rootMembers
    , variantTags
    , cFunctionOf
    , derivedCounts
    , derivedName
    , sizeOfType
    , isNumber
    ) where

import           Apigen.Inference   (findRoot, inferCFunctionMapping)
import qualified Apigen.Knowledge   as Knowledge
import           Apigen.Parser.Docs (Docs (..))
import           Apigen.Semantic
import           Apigen.SizeExpr    (SizeExpr (..), sizeExprVars, sizeName)
import           Data.List          (find)
import qualified Data.Map.Strict    as Map
import           Data.Maybe         (mapMaybe)
import           Data.Text          (Text)
import qualified Data.Text          as Text
import           System.FilePath    (takeFileName)

mappingOf :: SemanticModel -> SResource -> SMethod -> CFunctionMapping
mappingOf model res m = case methodMapping m of
    StandardMapping  -> inferCFunctionMapping (resources model) res m
    CustomMapping cm -> cm

-- | Get the C function name. 'nameIdsAfterTypes' renames methods
-- (@tox_group_self_get_peer_number@) while preserving the C mapping name.
cFunctionOf :: SMethod -> Text
cFunctionOf m = case methodMapping m of
    CustomMapping cm -> cFunctionName cm
    StandardMapping  -> methodName m

allMethods :: SemanticModel -> [(SResource, SMethod)]
allMethods model = [ (r, m) | r <- resources model, m <- methods r ]

-- | By semantic or C name.
findEnum :: SemanticModel -> Text -> Maybe SEnumModel
findEnum model name =
    find (\e -> enumSemanticName e == name || enumName e == name) (enums model)

findResource :: SemanticModel -> Text -> Maybe SResource
findResource model name = find ((== name) . resourceName) (resources model)

-- | Find by id or resource name.
idModel :: SemanticModel -> Text -> Maybe SIdTypeModel
idModel model name = case find ((== name) . idName) (idTypes model) of
    Just i -> Just i
    Nothing -> case findResource model name of
        Just SResource{resourceType = ResId (SResourceId i)} ->
            find ((== i) . idName) (idTypes model)
        _ -> Nothing

-- | List companion functions that query buffer sizes.
sizeCompanions :: SemanticModel -> [Text]
sizeCompanions model =
    mapMaybe (\(r, m) -> cSizeFunctionName (mappingOf model r m)) (allMethods model)

isSizeCompanion :: SemanticModel -> Text -> Bool
isSizeCompanion model name = name `elem` sizeCompanions model

defineValue :: SemanticModel -> Text -> Maybe Int
defineValue model name = constantValue <$> find ((== name) . constantName) (constants model)

-- | Exclude the OK enumerator.
errorMembers :: SEnumModel -> [SEnumMember]
errorMembers e = filter ((/= "OK") . enumMemberName) (enumMembers e)

-- | Look up an event field type from the matching callback parameter (e.g.
-- @tox_event_friend_message_get_friend_number@ uses @friend_number@ from
-- @friend_message@). Also search unbound context callbacks. A key that events
-- record next to an ID has the type of the resource's key.
eventFieldType :: SemanticModel -> SResource -> SMethod -> SType
eventFieldType model r m = case map paramType (filter named params) ++ keys of
    t : _ -> t
    []    -> output m
  where
    field = Text.stripPrefix (cPrefix r <> "get_") (methodName m)
    params =
        [ p
        | root <- filter isRoot (resources model)
        , e <- events root
        , cPrefix r == eventPrefix root (eventName e)
        , p <- eventParams e
        ]
        ++
        [ p
        | root <- filter isRoot (resources model)
        , c <- contextCallbacks (context model)
        , Just e <- [Text.stripPrefix (cPrefix root) (cbCName c) >>= Text.stripSuffix "_cb"]
        , cPrefix r == eventPrefix root e
        , p <- cbParams c
        ]
    keys =
        [ output key
        | p <- params
        , (methodName <$> Knowledge.eventKey model r p) == Just (methodName m)
        , owner <- resources model
        , resourceType owner == ResId (paramType p)
        , Just key <- [Knowledge.resourceKey model owner]
        ]
    -- Exact names win: @get_peer_number@ reads @peer_number@. A getter for
    -- @peer_id@ only reads it if there is no @peer_number@ getter, so
    -- @file_id@ can be a key alongside @file_number@.
    named p = field == Just (paramName p)
        || (fmap (nameAfterType (paramType p)) field == Just (paramName p)
            && all ((/= cPrefix r <> "get_" <> paramName p) . methodName) (methods r))
    eventPrefix root e = cPrefix root <> "event_" <> e <> "_"

-- | Align an id suffix with the type name: rename @peer_id@ for
-- @Group_Peer_Number@ to @peer_number@ (including suffixes like
-- @source_peer_id@ or @tox_group_self_get_peer_id@). Leave other names
-- unchanged.
nameAfterType :: SType -> Text -> Text
nameAfterType (SResourceId t) n
    | [kind, want] <- lastTwo (Text.splitOn "_" (Text.toLower t))
    , want `elem` idWords
    , let ws = Text.splitOn "_" n
    , [k, have] <- lastTwo ws
    , k == kind
    , have `elem` idWords
    , have /= want
    = Text.intercalate "_" (init ws ++ [want])
  where
    idWords = ["id", "number"]
    lastTwo ws = drop (length ws - 2) ws
nameAfterType _ n = n

-- | Rename exposed IDs in the model to match their ID types. We keep the
-- original C names for calls where C still differs (e.g. @peer_id@ in group
-- events; see the TODO in tox.h).
nameIdsAfterTypes :: SemanticModel -> SemanticModel
nameIdsAfterTypes model = model
    { callbacks = map callback (callbacks model)
    , resources = map resource (resources model)
    }
  where
    param p = p { paramName = nameAfterType (paramType p) (paramName p) }
    callback c = c { cbParams = map param (cbParams c) }
    resource r = r
        { methods = map (method r) (methods r)
        , properties = map (property r) (properties r)
        , events = [ e { eventParams = map param (eventParams e) } | e <- events r ]
        }
    renamed r m = nameAfterType (eventFieldType model r m) (methodName m)
    method r m
        | renamed r m == methodName m = m
        | otherwise = m { methodName = renamed r m, methodMapping = CustomMapping (mappingOf model r m) }
    property r p = case find ((propRead p ==) . Just . methodName) (methods r) of
        Just m | renamed r m /= methodName m -> p
            { propName = nameAfterType (eventFieldType model r m) (propName p)
            , propRead = Just (renamed r m)
            }
        _ -> p

-- | Strip directory from a header path (@toxav.h@).
headerOf :: Text -> Text
headerOf = Text.pack . takeFileName . Text.unpack

enumIn :: Text -> SEnumModel -> Bool
enumIn h e = headerOf (enumFile e) == h

callbackIn :: Text -> SCallbackTypeModel -> Bool
callbackIn h cb = headerOf (cbFile cb) == h

-- | Whether a method is a static function from an enum to a string (e.g.
-- @tox_err_set_info_to_string@).
isEnumNamer :: SMethod -> Bool
isEnumNamer m = case map paramType (inputs m) of
    [SEnum _] -> methodRole m == StaticRole && output m == SString
    _         -> False

-- | Check if a method is in another header (e.g. toxav.h group calls on Tox).
declaredElsewhere :: SResource -> SMethod -> Bool
declaredElsewhere r m = headerOf (methodFile m) /= headerOf (resourceFile r)

-- | Check for borrowed handle returns (e.g. @toxav_get_tox@).
returnsBorrowed :: SResource -> SMethod -> Bool
returnsBorrowed r m = methodRole m /= Constructor && case output m of
    SHandle h -> h /= resourceName r
    _         -> False

-- | Get a handle with all id-backed child resources (e.g. Tox friends, files,
-- groups, and peers).
membersOf :: [SResource] -> SResource -> [SResource]
membersOf allRes h = h :
    [ r | r@SResource{resourceType = ResId _} <- allRes, findRoot allRes r == resourceName h ]

-- | C enums that tag which member of a variant a value is (e.g. the event
-- type). Clients don't pass these values.
variantTags :: SemanticModel -> [Text]
variantTags = Knowledge.variantTags

-- | Get root handles and child resources exposed on a Tox instance.
rootMembers :: SemanticModel -> [SResource]
rootMembers model = concatMap (membersOf (resources model)) (filter isRoot (resources model))

-- | Check for open enums and flags. C passes these as integers that may contain
-- unnamed values.
isOpenEnum :: SEnumModel -> Bool
isOpenEnum e = enumKind e `elem` [OpenEnum, FlagsEnum]

-- | Check if the @bool@ return only duplicates the error enum.
ignoresReturn :: SMethod -> Bool
ignoresReturn m = methodResultStrategy m == IgnoreReturn

-- | Unwrap scalar unit types to the underlying type (e.g. @Av_Bit_Rate@ to
-- @SUInt 32@).
unitBase :: SType -> SType
unitBase t = case t of
    SScalar _ b -> unitBase b
    _           -> t

-- | The byte array type for a size constant (e.g. @TOX_PUBLIC_KEY_SIZE@ maps
-- to @Public_Key@).
arrayTypeOf :: SemanticModel -> SizeExpr -> Maybe Text
arrayTypeOf model size = sizeName size >>= (`lookup` arrayTypes model)

-- | Get the exposed name after 'nameIdsAfterTypes' (e.g.
-- @tox_group_self_get_peer_number@ for @tox_group_self_get_peer_id@).
shownName :: SemanticModel -> SResource -> SMethod -> Text
shownName model r m = nameAfterType (eventFieldType model r m) (cFunctionName (mappingOf model r m))

-- | Update docs for 'nameIdsAfterTypes'. This copies docs to renamed function
-- names and updates callback parameter docs (e.g. @peer_id@ to @peer_number@).
-- For undocumented constant-getter functions like @tox_version_major@, it falls
-- back to the constant doc (@TOX_VERSION_MAJOR@).
docsAfterTypes :: SemanticModel -> Docs -> Docs
docsAfterTypes model docs = docs
    { funcDocs = Map.unions [Map.mapWithKey params (funcDocs docs), renamed, constantVariants] }
  where
    constantVariants = Map.fromList
        [ (c, d)
        | (r, m) <- allMethods model
        , let c = cFunctionName (mappingOf model r m)
        , Map.notMember c (funcDocs docs)
        , Just d <- [Map.lookup (Text.toUpper c) (funcDocs docs)]
        ]
    renamed = Map.fromList
        [ (shownName model r m, d)
        | (r, m) <- allMethods model
        , let c = cFunctionName (mappingOf model r m)
        , shownName model r m /= c
        , Just d <- [Map.lookup c (funcDocs docs)]
        ]
    callbackParams = Map.fromList
        [ (cbCName c, cbParams c) | c <- callbacks model ++ contextCallbacks (context model) ]
    params name d = case Map.lookup name callbackParams of
        Nothing -> d
        Just ps -> foldr rename d
            [ (old, paramName p)
            | p <- ps
            , old <- documented d
            , old /= paramName p
            , nameAfterType (paramType p) old == paramName p
            ]
    documented d = [ w | ("@param", w) <- pairs (Text.words d) ]
    pairs ws = zip ws (drop 1 ws)
    rename (old, new) =
        Text.replace ("@param " <> old <> " ") ("@param " <> new <> " ")
            . Text.replace ("`" <> old <> "`") ("`" <> new <> "`")

-- | Find count parameters used only on the left of @count * per@ in a single
-- array size (e.g. @sample_count@ in @pcm[sample_count * channels]@). Bindings
-- compute the count from array length divided by @per@. We leave dimensions
-- like @width * height@ explicit because they lack the @_count@ suffix.
derivedCounts :: [SParameter] -> [(SParameter, SParameter, SParameter)]
derivedCounts ps =
    [ (d, a, per)
    | a <- ps, Just (SizeOp '*' (SizeVar dn) (SizeVar pn)) <- [sizeOfType (paramType a)]
    , d <- ps, paramName d == dn, "_count" `Text.isSuffixOf` dn, isCount (paramType d)
    , per <- ps, paramName per == pn, isNumber (paramType per)
    , length [ () | b <- ps, Just sz <- [sizeOfType (paramType b)], dn `elem` sizeExprVars sz ] == 1 ]
  where
    isCount = \case
        SScalar _ b -> isCount b
        SSizeT      -> True
        SUInt _     -> True
        _           -> False

derivedName :: (SParameter, SParameter, SParameter) -> Text
derivedName (d, _, _) = paramName d

-- | The size expression of an array type, if it has one.
sizeOfType :: SType -> Maybe SizeExpr
sizeOfType = \case
    SFixedBytes sz _  -> Just sz
    SFixedList _ sz _ -> Just sz
    _                 -> Nothing

isNumber :: SType -> Bool
isNumber = \case
    SScalar _ b -> isNumber b
    SInt _      -> True
    SUInt _     -> True
    SSizeT      -> True
    _           -> False
