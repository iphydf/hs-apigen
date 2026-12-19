{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections     #-}
-- | Assign C functions to objects for object-oriented bindings. ID resources
-- such as friends get a handle with the number and a key. C can reuse the number
-- for something else, but the key doesn't change.
module Apigen.Handles
    ( Handle (..)
    , handles
    , handleOfId
    , handleGroups
    , localWords
    , idWord
    , rootOf
    , rootWords
    , instanceWords
    , Receiver (..)
    , receiverHandle
    , ownedResult
    , heldBy
    , handleMembers
    , rootFunctions
    , instanceFunctions
    , standaloneFunctions
    , memberWords
    , paramWords
    , handleFieldWords
    , headerDir
    ) where

import qualified Apigen.Knowledge   as K
import           Apigen.Model       (isSizeCompanion)
import           Apigen.Namespace   (nameWords)
import           Apigen.Parser.Docs (Docs (..))
import           Apigen.Semantic
import           Control.Monad      (guard)
import           Data.List          (find, isPrefixOf, nub, partition,
                                     stripPrefix)
import qualified Data.Map.Strict    as Map
import           Data.Maybe         (fromMaybe, isJust, isNothing, mapMaybe,
                                     maybeToList)
import           Data.Text          (Text)
import qualified Data.Text          as Text
import           System.FilePath    (takeDirectory, takeFileName)

-- | An ID resource that has functions.
data Handle = Handle
    { hResource :: SResource
    , hWords    :: [Text]       -- ^ @conference@, @peer@
    , hId       :: SIdTypeModel
    , hOwner    :: Maybe Handle -- ^ 'Nothing' for handles owned by the root.
    , hRoot     :: [Text]       -- ^ Root name words (e.g. @tox@).
    }

-- | Get the handles. Owners come first.
handles :: SemanticModel -> [Handle]
handles model = mapMaybe (handle model) (resources model)

handle :: SemanticModel -> SResource -> Maybe Handle
handle model r = do
    ResId (SResourceId idN) <- Just (resourceType r)
    guard (not (null (methods r) && null (properties r)))
    i <- find ((== idN) . idName) (idTypes model)
    o <- ownerName model r >>= \n -> find ((== n) . resourceName) (resources model)
    owner <- if isRoot o then Just Nothing else Just <$> handle model o
    return Handle
        { hResource = r
        , hWords = nameWords (resourceName r)
        , hId = i
        , hOwner = owner
        , hRoot = rootWords model
        }

-- | Get the resource that owns the ids of @r@. File numbers are only unique
-- per friend, so the friend owns them. Without such a scope, the parent does.
ownerName :: SemanticModel -> SResource -> Maybe Text
ownerName model r = maybe (parent r) (Just . fst) (K.idScope model (resourceName r))

handleOfId :: SemanticModel -> Text -> Maybe Handle
handleOfId model i = find ((== i) . idName . hId) (handles model)

-- | Group handles by the first word, e.g. @conference@ and @conference_peer@.
handleGroups :: SemanticModel -> [[Handle]]
handleGroups model = [ [ h | h <- hs, take 1 (hWords h) == [w] ] | w <- nub (concatMap (take 1 . hWords) hs) ]
  where
    hs = handles model

-- | Drop the owner words from a handle name: @conference_peer@ becomes @peer@.
localWords :: SemanticModel -> Handle -> [Text]
localWords model h = fromMaybe (hWords h) (stripWords ownerWords (hWords h))
  where
    ownerWords = maybe (rootWords model) hWords (hOwner h)

-- | Get the last word of an id type: @number@.
idWord :: Text -> [Text]
idWord = take 1 . reverse . nameWords

rootWords :: SemanticModel -> [Text]
rootWords = nameWords . resourceName . rootOf

-- | Get the words of an instance type: @av@ for @Tox_Av@.
instanceWords :: SemanticModel -> SResource -> [Text]
instanceWords model r = fromMaybe ws (stripWords (rootWords model) ws)
  where
    ws = nameWords (resourceName r)

stripWords :: [Text] -> [Text] -> Maybe [Text]
stripWords prefix ws
    | prefix `isPrefixOf` ws, length ws > length prefix = Just (drop (length prefix) ws)
    | otherwise = Nothing

-- | Get the instance that has everything else, such as the Tox.
rootOf :: SemanticModel -> SResource
rootOf model = fromMaybe (error "the library has no root") (find isRoot (resources model))

-- | The receiver of a function. Functions that create or list handles belong to
-- the owner. A function on a single owned handle belongs to that handle (e.g.
-- a group's @kick_peer@ becomes @kick@ on the peer).
--
-- Instance functions go on the root type, and functions without an instance
-- become free functions. Both carry the root name words.
data Receiver = Self Handle | Owner Handle | Moved Handle | Root [Text] | Free [Text]
    | Inst SResource [Text]  -- ^ Secondary library instance and its words (e.g. @av@).

-- | Get the handle of a receiver. The root has none.
receiverHandle :: Receiver -> Maybe Handle
receiverHandle (Self h)  = Just h
receiverHandle (Owner h) = hOwner h
receiverHandle (Moved h) = Just h
receiverHandle (Root _)  = Nothing
receiverHandle (Free _)  = Nothing
receiverHandle Inst{}    = Nothing

-- | Find the handle for an owned id: a group owns its peers.
ownedResult :: SemanticModel -> Receiver -> Text -> Maybe Handle
ownedResult model rcv i = do
    h <- handleOfId model i
    rh <- receiverHandle rcv
    o <- hOwner h
    if hWords o == hWords rh then Just h else Nothing

-- | Find the handle that knows an ID: the receiver or one of its owners. File
-- functions don't take a friend parameter, because the file knows its friend.
heldBy :: Receiver -> Text -> Maybe Handle
heldBy rcv i = receiverHandle rcv >>= go
  where
    go h
        | idName (hId h) == i = Just h
        | otherwise           = hOwner h >>= go

-- | Get all functions for a handle. The first list contains functions of the
-- owner that create or list handles.
handleMembers :: Docs -> SemanticModel -> Handle -> ([(Receiver, SMethod)], [(Receiver, SMethod)])
handleMembers docs model h = (map (Owner h,) (makers ++ lists), map (Self h,) others ++ map (Moved h,) movedHere)
  where
    r = hResource h
    ownerRes = maybe (rootOf model) hResource (hOwner h)
    wanted m = methodRole m /= StaticRole && bound docs model r m
    (makers, others) = partition ((== Constructor) . methodRole)
        [ m | m <- methods r, wanted m, isNothing (aboutOwned model r m) ]
    lists = [ m | m <- methods ownerRes, wanted m, output m == SList (SResourceId (idName (hId h))) ]
    movedHere = [ m | isJust (hOwner h), m <- methods ownerRes, wanted m
                , fmap hWords (aboutOwned model ownerRes m) == Just (hWords h) ]

-- | Find the owned handle that a method of @r@ operates on. Constructors
-- return 'Nothing'; other methods match if they take a single owned handle.
aboutOwned :: SemanticModel -> SResource -> SMethod -> Maybe Handle
aboutOwned model r m = case [ h | h <- owned, i <- ids, i == idName (hId h) ] of
    [h] | methodRole m /= Constructor -> Just h
    _                                 -> Nothing
  where
    owned = [ h | h <- handles model, fmap (resourceName . hResource) (hOwner h) == Just (resourceName r) ]
    ids = [ i | SParameter { paramType = SResourceId i } <- inputs m ]

-- | Get the instance methods and free functions of the root. This doesn't
-- include the constructor, destructor and event loop. Bindings write these by
-- hand.
rootFunctions :: Docs -> SemanticModel -> [(Receiver, SMethod)]
rootFunctions docs model =
    [ (if methodRole m == StaticRole then Free ws else Root ws, m)
    | m <- methods r, bound docs model r m, not (lists m), not (ownCalls m), not (isConstant model m)
    , methodRole m `notElem` [Constructor, Destructor, IterateRole] ]
  where
    r = rootOf model
    ws = rootWords model
    handleIds = map (idName . hId) (handles model)
    -- Lists of handles are among the functions of the handle.
    lists m = case output m of
        SList (SResourceId i) -> i `elem` handleIds
        _                     -> False
    -- The binding calls these itself.
    ownCalls m = K.isLoopFunction model (methodName m) && output m == SVoid

-- | Get the methods of a secondary library instance (like toxav).
instanceFunctions :: Docs -> SemanticModel -> SResource -> [(Receiver, SMethod)]
instanceFunctions docs model r =
    [ (Inst r (instanceWords model r), m)
    | m <- methods r, bound docs model r m, methodRole m == ActionRole
    , not (partLoop m), output m `notElem` map SHandle (maybeToList (lifecycleParent r)) ]
  where
    -- Only bind the whole loop. With one part (@toxav_audio_iterate@), we
    -- can't tell which events came from it.
    partLoop m = K.isLoopFunction model (methodName m) && methodName m `notElem` wholeLoop
    wholeLoop = concat
        [ [n, Text.replace "_iterate" "_iteration_interval" n]
        | m <- methods r, methodRole m == IterateRole, let n = methodName m ]

-- | Get all functions for a standalone handle (like a pass key). The first
-- list contains constructors and free functions.
standaloneFunctions :: Docs -> SemanticModel -> SResource -> ([(Receiver, SMethod)], [(Receiver, SMethod)])
standaloneFunctions docs model r =
    ( [ (Free (rootWords model), m) | m <- mine, freeFunction m ]
    , [ (Inst r (instanceWords model r), m) | m <- mine, methodRole m == ActionRole ] )
  where
    mine = filter (bound docs model r) (methods r)
    freeFunction m = (methodRole m == StaticRole && not (isConstant model m)) || methodRole m == Constructor

-- | Check whether a function just returns a constant value. Bindings can then
-- use the constant directly.
isConstant :: SemanticModel -> SMethod -> Bool
isConstant model m = methodRole m == StaticRole && null (inputs m)
    && Text.toUpper (methodName m) `elem` map constantName (constants model)

-- | Check whether a method of @r@ belongs in a binding at all.
bound :: Docs -> SemanticModel -> SResource -> SMethod -> Bool
bound docs model r m = not (isSizeCompanion model (methodName m)) && methodRole m /= RegistrarRole
    && not namesValue && not deprecated
    && headerDir (methodFile m) == headerDir (resourceFile r)
  where
    -- Skip the @_to_string@ functions. Bindings use them for errors and enums.
    namesValue = methodRole m == StaticRole && output m == SString
    deprecated = maybe False ("@deprecated" `Text.isInfixOf`) (Map.lookup (methodName m) (funcDocs docs))

-- | Get the directory of a header: @toxav@.
headerDir :: Text -> Text
headerDir = Text.pack . takeFileName . takeDirectory . Text.unpack

-- | Get the words for a method name without @get@.
--
-- Strip the prefix of the receiver, or else the root prefix. Drop @self@
-- only after the root prefix: @tox_self_set_typing@ becomes @set typing@
-- on a friend, but @tox_group_self_get_name@ becomes @self name@.
memberWords :: SemanticModel -> Receiver -> SMethod -> [Text]
memberWords model rcv m = dropResult (dropOwnId (dropMovedTo (noRepeats (dropGets (dropSelf stripped)))))
  where
    n = methodName m
    rootPrefix = cPrefix (rootOf model)
    prefix = case rcv of
        Self h   -> cPrefix (hResource h)
        Owner _  -> rootPrefix
        Moved h  -> maybe rootPrefix (cPrefix . hResource) (hOwner h)
        Root _   -> rootPrefix
        Free _   -> rootPrefix
        Inst r _ -> cPrefix r
    (byRoot, stripped) = case Text.stripPrefix prefix n of
        Just rest | prefix /= rootPrefix -> (False, nameWords rest)
        _ -> (True, nameWords (fromMaybe n (Text.stripPrefix rootPrefix n)))
    dropSelf ("self" : rest) | byRoot = rest
    dropSelf ws = ws
    -- On a peer, @peer_number_is_ours@ becomes @is ours@.
    dropOwnId ws = case (rcv, ws) of
        (Self h, w : rest@(_ : _)) | [w] == idWord (idName (hId h)) -> rest
        _                                                           -> ws
    -- On a peer, @kick_peer@ becomes @kick@.
    dropMovedTo ws = case rcv of
        Moved h | ws' <- filter (`notElem` localWords model h) ws, not (null ws') -> ws'
        _ -> ws
    -- Drop the trailing id word when returning a handle (e.g.
    -- @self_peer_number@ becomes @self peer@).
    dropResult ws = case output m of
        SResourceId i | isJust (ownedResult model rcv i), take 1 (reverse ws) == idWord i, length ws > 1 -> init ws
        _ -> ws

-- | Get the words of a parameter. A handle is named without its id word:
-- @friend_number@ is @friend@.
paramWords :: SParameter -> [Text]
paramWords p = case paramType p of
    SResourceId i | ws'@(_ : _) <- dropSuffix (idWord i) ws -> ws'
    _                                                       -> ws
  where
    ws = nameWords (paramName p)

-- | Get the words of a handle in an event. For example, @source_peer_number@ is
-- @source@ and @peer_number@ is @peer@.
handleFieldWords :: SemanticModel -> Handle -> SParameter -> [Text]
handleFieldWords model h p = case dropSuffix (localWords model h) (paramWords p) of
    [] -> localWords model h
    ws -> ws

dropSuffix :: [Text] -> [Text] -> [Text]
dropSuffix suffix ws = maybe ws reverse (stripPrefix (reverse suffix) (reverse ws))

-- | Drop any @get@: @conference_get_chatlist@ becomes @conference_chatlist@.
dropGets :: [Text] -> [Text]
dropGets ws = case filter (/= "get") ws of
    []  -> ws
    ws' -> ws'

-- | Drop consecutive duplicate words (e.g. @group_group_list@ becomes
-- @group_list@).
noRepeats :: [Text] -> [Text]
noRepeats (a : rest@(b : _)) | a == b = noRepeats rest
noRepeats (a : rest) = a : noRepeats rest
noRepeats [] = []
