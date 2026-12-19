{-# LANGUAGE OverloadedStrings #-}
-- | Go event bindings. @Iterate@ copies collected C events into structs using
-- handles instead of raw ids (e.g. a friend and file number become one @File@).
-- Related handle families get separate event files; the rest share @events.go@.
module Apigen.Language.Go.Events
    ( eventFiles
    , callbackEventFiles
    ) where

import qualified Apigen.Knowledge             as K
import           Apigen.Language.Go.Names
import           Apigen.Language.Go.Package
import           Apigen.Language.Go.Resources (Handle (..), Key (..),
                                               goParamType, goSource, handleAt,
                                               handleKey, handleType, handles,
                                               localWords, receiver)
import           Apigen.Language.Go.Types     (idTypeName)
import           Apigen.Model                 (cFunctionOf, findEnum)
import           Apigen.Namespace             (namespaces)
import           Apigen.Semantic
import           Apigen.SizeExpr              (SizeExpr (..), sizeExprVars)
import           Control.Monad                (guard)
import           Data.List                    (find, isPrefixOf, nub, nubBy)
import           Data.Maybe                   (fromMaybe, isJust, isNothing,
                                               listToMaybe, mapMaybe)
import           Data.Text                    (Text)
import qualified Data.Text                    as Text

-- | The Go declaration of an event and the C calls to read it.
data Event = Event
    { evType   :: Text             -- ^ @EventFriendName@
    , evFamily :: Text             -- ^ First word of the event name (e.g. @friend@).
    , evTag    :: Text             -- ^ @TOX_EVENT_TYPE_FRIEND_NAME@
    , evGetter :: Text             -- ^ @tox_event_get_friend_name@
    , evBinds  :: [(Handle, Ref)]  -- ^ Owner handles, read once each.
    , evFields :: [Field]
    }

data Field = Field
    { fName :: Text
    , fType :: Text
    , fRead :: Reader
    }

-- | Reader for a field. An array is copied into the struct after the struct is
-- created.
data Reader
    = Value Text
    | Array Text
    | HandleOf Handle Ref

-- | C calls that read a handle from an event. The owner is bound to a variable
-- first.
data Ref
    = Bound                   -- ^ Already-bound variable, named like the receiver.
    | Calls Text (Maybe Text) -- ^ The ID and optional key.

-- | Check whether a key is present. A bound handle has its key checked where
-- it is bound.
hasKey :: Ref -> Bool
hasKey Bound         = True
hasKey (Calls _ key) = maybe False (const True) key

-- | Generate the event files if every root event can be read.
eventFiles :: SemanticModel -> Package -> [(FilePath, Text)]
eventFiles model p = fromMaybe [] $ do
    v <- K.eventsVariant model
    tagEnum <- findEnum model (variantTypeEnum v)
    evRes <- find ((== variantName v) . resourceName) (resources model)
    typeGetter <- cFunctionOf <$> find ((== SEnum (variantTypeEnum v)) . output) (methods evRes)
    evs <- find (any (isOf v) . traits) (resources model)
    iter <- find (\m -> methodRole m == Constructor && K.isLoopFunction model (methodName m)) (methods evs)
    es <- sequence [ event model tagEnum m e | m <- variantMembers v, Just e <- [K.rootEvent model (Text.toLower (memberName m))] ]
    let refs = [ hr | e <- es, hr <- evBinds e ++ [ (h, r) | Field _ _ (HandleOf h r) <- evFields e ] ]
        keyed h = and [ hasKey r | (h', r) <- refs, resourceName (hResource h') == resourceName (hResource h) ]
        ctx = Ctx model typeGetter ("*C." <> cName evRes) iface keyed (not (all (keyed . fst) refs))
        others = [ f | f <- multiFamilies, any ((== f) . evFamily) es ]
        mine f = [ e | e <- es, evFamily e == f ]
        shared = [ e | e <- es, evFamily e `notElem` others ]
    loopCode <- iterate' ctx evs iter
    main <- goSource model p "events.go" [resourceFile evRes, resourceFile evs] [(rootType, "Iterate"), (rootType, "goEvent")] $
        [ "", "type " <> iface <> " interface {", "\tevent()", "}" ]
        ++ decls shared
        ++ loopCode
        ++ [ ""
           , "// goEvent copies an event out of C memory. It returns nil for an event this"
           , "// package doesn't know, such as one from a newer C library."
           ]
        ++ dispatch ctx "goEvent" shared (map funcName others)
    subs <- mapM (\f -> goSource model p (Text.unpack f <> "_events.go") [resourceFile evRes] [(rootType, funcName f)] $
                    decls (mine f) ++ [""] ++ dispatch ctx (funcName f) (mine f) []) others
    return (main : subs)
  where
    iface = maybe "Event" (pascal . words' . variantName) (K.eventsVariant model)
    rootType = "*" <> pascal (rootWords' model)
    families = nub (concatMap (take 1 . hWords) (handles model))
    familySize f = length [ h | h <- handles model, take 1 (hWords h) == [f] ]
    multiFamilies = [ f | f <- families, familySize f > 1 ]
    funcName f = f <> "Event"
    isOf v (Iterable (SHandle e) _ _) = e == variantName v
    isOf _ _                          = False

    decls es =
        concat [ "" : ("type " <> evType e <> " struct {") : [ "\t" <> fName f <> " " <> fType f | f <- evFields e ] ++ ["}"] | e <- es ]
        ++ [""]
        ++ [ "func (*" <> evType e <> ") event() {}" | e <- es ]

    -- Generate the iterate method. It reads the events from C under the lock.
    iterate' ctx evs iter = do
        (size, accessor) <- listToMaybe [ (cPrefix evs <> s, cPrefix evs <> a) | Iterable _ s a <- traits evs ]
        free <- cFunctionOf <$> find ((== Destructor) . methodRole) (methods evs)
        errType <- methodErrorType iter
        -- Pass NULL for each input, so C uses the defaults. That only works if
        -- they are all optional.
        guard (all paramNullable (inputs iter))
        let var = camel (words' (resourceName evs))
            name = pascal (dropPrefix (words' (cPrefix evs)) (words' (methodName iter)))
            args = "p" : map (const "nil") (inputs iter) ++ ["&err"]
        return
            [ ""
            , "func (" <> rootVar <> " " <> rootType <> ") " <> name <> "() ([]" <> iface <> ", error) {"
            , "\tp := " <> rootVar <> ".lock()"
            , "\tdefer " <> rootVar <> ".h.Unlock()"
            , "\tvar err C." <> errType
            , "\t" <> var <> " := C." <> cFunctionOf iter <> "(" <> Text.intercalate ", " args <> ")"
            , "\tdefer C." <> free <> "(" <> var <> ")"
            , ""
            , "\tsize := C." <> size <> "(" <> var <> ")"
            , "\tout := make([]" <> iface <> ", 0, size)"
            , "\tfor i := range size {"
            , "\t\tif ev := " <> rootVar <> ".goEvent(" <> (if cLocked ctx then "p, " else "") <> "C." <> accessor <> "(" <> var <> ", i)); ev != nil {"
            , "\t\t\tout = append(out, ev)"
            , "\t\t}"
            , "\t}"
            , "\treturn out, toError[" <> errorTypeName (namespaces model) errType <> "](uint32(err))"
            , "}"
            ]
    rootVar = Text.take 1 (camel (rootWords' model))
    dropPrefix pre ws = if pre `isPrefixOf` ws then drop (length pre) ws else ws

data Ctx = Ctx
    { cModel      :: SemanticModel
    , cTypeGetter :: Text
    , cEventType  :: Text
    , cIface      :: Text
    , cKeyed      :: Handle -> Bool -- ^ Every event includes the handle key.
    , cLocked     :: Bool           -- ^ Some handle reads its key from C.
    }

-- | Generate the function that reads events for a set of families. It passes
-- unknown events on to the next function.
dispatch :: Ctx -> Text -> [Event] -> [Text] -> [Text]
dispatch ctx name es next =
    [ "func (" <> rootVar <> " " <> rootType <> ") " <> name <> "(" <> pArg <> "ev " <> cEventType ctx <> ") " <> cIface ctx <> " {" ]
    ++ helpers
    ++ [ "\tswitch C." <> cTypeGetter ctx <> "(ev) {" ]
    ++ concatMap caseOf es
    ++ [ "\t}" ]
    ++ fallback next
    ++ [ "}" ]
  where
    model = cModel ctx
    rootVar = Text.take 1 (camel (rootWords' model))
    rootType = "*" <> pascal (rootWords' model)
    rootCType = maybe "" cName (find isRoot (resources model))
    (pArg, pCall) = if cLocked ctx then ("p *C." <> rootCType <> ", ", "p, ") else ("", "")

    fallback []       = ["\treturn nil"]
    fallback [f]      = ["\treturn " <> rootVar <> "." <> f <> "(" <> pCall <> "ev)"]
    fallback (f : fs) = [ "\tif e := " <> rootVar <> "." <> f <> "(" <> pCall <> "ev); e != nil {", "\t\treturn e", "\t}" ] ++ fallback fs

    same a b = resourceName (hResource a) == resourceName (hResource b)

    -- Generate a helper for each handle used by these events, owners first.
    -- Each takes the owner, the C ID, and the key from the event.
    helpers
        | null used = []
        | otherwise = concatMap helper used ++ [""]
      where
        used = nubBy same [ h | e <- es, h <- map fst (evBinds e) ++ [ h | Field _ _ (HandleOf h _) <- evFields e ] ]
    helper h
        | cKeyed ctx h, Just (_, NumberKey ty b) <- handleKey model h =
            [ "\t" <> helperName h <> " := func(" <> ownerParam <> "n " <> cId h <> ", key C.uint" <> Text.pack (show b) <> "_t) " <> handleType h <> " {"
            , "\t\treturn " <> handleType h <> "{" <> ownerField <> ": " <> ownerVal <> ", number: " <> goId h <> "(n), key: " <> ty <> "(key)}"
            , "\t}"
            ]
        | cKeyed ctx h =
            [ "\t" <> helperName h <> " := func(" <> ownerParam <> "n " <> cId h <> ", key *C.uint8_t) " <> handleType h <> " {"
            , "\t\tv := " <> handleType h <> "{" <> ownerField <> ": " <> ownerVal <> ", number: " <> goId h <> "(n)}"
            , "\t\tcopyFromC(v.key[:], key)"
            , "\t\treturn v"
            , "\t}"
            ]
        | otherwise =
            [ "\t" <> helperName h <> " := func(" <> ownerParam <> "n " <> cId h <> ") " <> handleType h
                <> " { return " <> ownerVal <> "." <> handleAt model h <> "(p, " <> goId h <> "(n)) }" ]
      where
        (ownerParam, ownerVal, ownerField) = case hOwner h of
            Nothing -> ("", rootVar, camel (hRoot h))
            Just o  -> (receiver o <> " " <> handleType o <> ", ", receiver o, camel (hWords o))

    caseOf e =
        [ "\tcase C." <> evTag e <> ":" ]
        ++ (if null (evFields e) then ["\t\treturn &" <> evType e <> "{}"] else body)
      where
        body =
            [ "\t\te := C." <> evGetter e <> "(ev)" ]
            ++ [ "\t\t" <> receiver h <> " := " <> expr h r | (h, r) <- evBinds e ]
            ++ case arrays of
                [] -> [ "\t\treturn &" <> evType e <> "{" ] ++ values ++ [ "\t\t}" ]
                _ ->
                    [ "\t\tr := &" <> evType e <> "{" ] ++ values ++ [ "\t\t}" ]
                    ++ [ "\t\tcopyFromC(r." <> fName f <> "[:], " <> a <> ")" | (f, a) <- arrays ]
                    ++ [ "\t\treturn r" ]
        arrays = [ (f, a) | f <- evFields e, Array a <- [fRead f] ]
        values = [ "\t\t\t" <> fName f <> ": " <> x <> "," | f <- evFields e, Just x <- [valueOf (fRead f)] ]
    valueOf (Value x)      = Just x
    valueOf (Array _)      = Nothing
    valueOf (HandleOf h r) = Just (expr h r)

    -- Build the call that reads a handle from an event.
    expr h Bound = receiver h
    expr h (Calls i key) = helperName h <> "(" <> Text.intercalate ", " (ownerArg ++ [i] ++ keyArg) <> ")"
      where
        ownerArg = maybe [] (pure . receiver) (hOwner h)
        keyArg = if cKeyed ctx h then maybe [] pure key else []

    helperName = camel . localWords model
    goId = idTypeName . idName . hId
    cId h = case idType (hId h) of
        SInt n  -> "C.int" <> tshow n <> "_t"
        SUInt n -> "C.uint" <> tshow n <> "_t"
        _       -> "C." <> idCName (hId h)

-- | Read an event. The C getters give the fields, and the callback
-- parameters give their types.
event :: SemanticModel -> SEnumModel -> SVariantMember -> SEvent -> Maybe Event
event model tagEnum m ev = do
    res <- find ((== memberType m) . resourceName) (resources model)
    tag <- enumMemberCName <$> find ((== memberName m) . enumMemberName) (enumMembers tagEnum)
    let getter pm = find ((== cPrefix res <> "get_" <> paramName pm) . methodName) (methods res)
        call g = "C." <> cFunctionOf g <> "(e)"
        callOf pm = call <$> getter pm
        sizeOf pm = do
            g <- getter pm
            CustomMapping cm <- Just (methodMapping g)
            s <- cSizeFunctionName cm
            return ("C." <> s <> "(e)")
        -- Owned handles take the owner id from the event. A shared owner id is
        -- read once.
        ownerParam h = do
            o <- hOwner h
            find (\pm -> fmap (resourceName . hResource) (handleOf pm) == Just (resourceName (hResource o))) ps
        ownedBy pm = [ q | q <- ps, Just h <- [handleOf q], Just o <- [ownerParam h], paramName o == paramName pm ]
        merged pm = length (ownedBy pm) == 1
        shared pm = length (ownedBy pm) > 1
        -- Read the handle ID, and the key if the event has one. The event must
        -- also include the owner.
        refOf pm = do
            h <- handleOf pm
            own <- callOf pm
            guard (isNothing (hOwner h) || isJust (ownerParam h))
            return (Calls own (call <$> K.eventKey model res pm))
        field pm = case handleOf pm of
            Just h -> do
                r <- if shared pm then Just Bound else refOf pm
                return (Field (handleField model h (words' (paramName pm))) (handleType h) (HandleOf h r))
            Nothing -> do
                ty <- goType pm
                c <- callOf pm
                let name = pascal (words' (paramName pm))
                rd <- case paramType pm of
                    SFixedBytes _ _ -> Just (Array c)
                    SBytes -> do
                        size <- sizeOf pm
                        Just (Value ((if ty == "string" then "goString(" else "goBytes(") <> c <> ", " <> size <> ")"))
                    _ -> Just (Value (ty <> "(" <> c <> ")"))
                return (Field name ty rd)
    binds <- sequence [ (,) h <$> refOf pm | pm <- ps, not (null (ownedBy pm)), Just h <- [handleOf pm] ]
    fields <- mapM field [ pm | pm <- ps, not (merged pm) ]
    return Event
        { evType = pascal (words' (memberType m))
        , evFamily = Text.concat (take 1 (words' (eventName ev)))
        , evTag = tag
        , evGetter = memberGetter m
        , evBinds = binds
        , evFields = fields
        }
  where
    ps = eventParams ev
    handleOf pm = case paramType pm of
        SResourceId i -> find ((== i) . idName . hId) (handles model)
        _             -> Nothing
    goType pm = case paramType pm of
        SResourceId i -> Just (idTypeName i)
        SSizeT        -> Just "int"
        _             -> goParamType model (cCallback ev) pm

-- | Name a handle field after the ID. For example, @source_peer_number@ gives
-- @Source@ and @peer_number@ gives @Peer@.
handleField :: SemanticModel -> Handle -> [Text] -> Text
handleField model h ws =
    let ws' = dropSuffix (localWords model h) (dropSuffix (take 1 (reverse (words' (idName (hId h))))) ws)
    in pascal (if null ws' then localWords model h else ws')
  where
    dropSuffix suffix xs
        | not (null suffix), reverse suffix `isPrefixOf` reverse xs = take (length xs - length suffix) xs
        | otherwise = xs

-- | Generate @events.go@ for a secondary library instance (like toxav). It
-- only declares the event types; the callbacks queuing them stay hand-written.
callbackEventFiles :: SemanticModel -> [(FilePath, Text)]
callbackEventFiles model = mapMaybe file (K.handlesOfKind model LibraryHandle)
  where
    file r = do
        let pkg = packageOf model (resourceFile r)
        guard (not (null (events r)))
        es <- mapM (callbackEvent model) (events r)
        goSource model pkg "events.go" [] [] $
            [ "", "type Event interface {", "\tevent()", "}" ]
            ++ concat [ "" : ("type " <> name <> " struct {") : [ "\t" <> f <> " " <> t | (f, t) <- fs ] ++ ["}"] | (name, fs) <- es ]
            ++ [""]
            ++ [ "func (*" <> name <> ") event() {}" | (name, _) <- es ]

-- | Read the fields of an event from its callback. A count or stride that only
-- sizes an array is omitted, because the Go slice holds the data.
callbackEvent :: SemanticModel -> SEvent -> Maybe (Text, [(Text, Text)])
callbackEvent model ev = do
    fields <- mapM field [ pm | pm <- ps, not (sizesOnly pm) ]
    return (pascal ("event" : words' (eventName ev)), fields)
  where
    ps = eventParams ev
    sizeVars = concat [ sizeExprVars s | pm <- ps, Just s <- [arraySize (paramType pm)] ]
    sizesOnly pm = paramName pm `elem` sizeVars && case paramType pm of
        SSizeT  -> True
        SInt _  -> True
        SUInt _ -> True
        _       -> False
    arraySize ty = case ty of
        SFixedBytes s@SizeOp{} _ -> Just s
        SFixedList _ s _         -> Just s
        _                        -> Nothing
    field pm = case paramType pm of
        SResourceId i | Just h <- find ((== i) . idName . hId) (handles model) ->
            Just (handleField model h (words' (paramName pm)), qualified h)
        SFixedList (SInt n) _ _ -> Just (name, "[]int" <> tshow n)
        SFixedList (SUInt n) _ _ -> Just (name, "[]uint" <> tshow n)
        SFixedBytes SizeOp{} _ -> Just (name, "[]byte")
        _ -> (,) name <$> goParamType model (cCallback ev) pm
      where
        name = pascal (words' (paramName pm))
    qualified h = pkgName (packageOf model (resourceFile (hResource h))) <> "." <> handleType h

rootWords' :: SemanticModel -> [Text]
rootWords' model = maybe [] (words' . resourceName) (find isRoot (resources model))

tshow :: Int -> Text
tshow = Text.pack . show
