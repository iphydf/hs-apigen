{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Go files for ID-indexed C resources: each handle (such as @Friend{tox,
-- number}@) followed by methods. The @friend@ file groups handles starting with
-- that prefix.
--
-- A file is generated only when all methods in it are supported, so packages
-- never mix generated and hand-written code in one file.
module Apigen.Language.Go.Resources
    ( resourceFiles
    , Key (..)
    , handleAt
    , handleKey
    , handleType
    , receiver
    , goSource
    , goParamType
    , params
    , paramVar
    ) where

import           Apigen.Handles
import qualified Apigen.Knowledge           as K
import           Apigen.Language.Go.Names
import           Apigen.Language.Go.Package
import           Apigen.Language.Go.Types   (arrayTypeName, enumTypeName,
                                             idTypeName, unitTypeName)
import           Apigen.Model               (allMethods, findEnum)
import           Apigen.Namespace           (errorStem, nameWords, namespaces,
                                             stripNamespace)
import           Apigen.Parser.Docs         (Docs)
import           Apigen.Semantic
import           Apigen.SizeExpr            (SizeExpr (..), renderSizeExpr,
                                             sizeExprVars)
import           Control.Applicative        ((<|>))
import           Control.Monad              (when)
import           Data.Char                  (isAlphaNum)
import           Data.Function              (on)
import           Data.List                  (find, groupBy, isPrefixOf,
                                             isSuffixOf, nub)
import           Data.Maybe                 (fromMaybe, isJust, isNothing,
                                             listToMaybe, mapMaybe, maybeToList)
import           Data.Text                  (Text)
import qualified Data.Text                  as Text

-- | Generate the resource files. A file is omitted while any of its methods
-- can't be generated yet.
resourceFiles :: Docs -> SemanticModel -> [(FilePath, Text)]
resourceFiles docs model = case packages model of
    p : _ -> mapMaybe (handleFile docs model p) (handleGroups model) ++ maybe [] pure (rootFile docs model p)
        ++ mapMaybe (instanceFile docs model) (K.handlesOfKind model LibraryHandle)
        ++ mapMaybe (\(q, rs) -> standaloneFile docs model q rs)
            [ (q, rs) | q <- packages model
            , let rs = [ r | r <- K.handlesOfKind model StandaloneHandle, packageOf model (resourceFile r) == q ]
            , not (null rs) ]
    []    -> []

handleFile :: Docs -> SemanticModel -> Package -> [Handle] -> Maybe (FilePath, Text)
handleFile docs model p hs = do
    (names, bodies) <- unzip <$> mapM (handleCode docs model) hs
    let name = Text.unpack (Text.concat (take 1 (concatMap hWords hs))) <> ".go"
    goSource model p name (map (resourceFile . hResource) hs) (concat names) (concat bodies)

-- | Generate @tox.go@ with the instance methods and free functions. The
-- instance type, @New@, and @Close@ stay hand-written because they are how
-- the binding runs the library.
rootFile :: Docs -> SemanticModel -> Package -> Maybe (FilePath, Text)
rootFile docs model p = do
    made <- mapM (uncurry (method model)) (rootFunctions docs model)
    goSource model p (Text.unpack (Text.concat (rootWords model)) <> ".go") [resourceFile (rootOf model)]
        (map fst made) (concatMap snd made)

-- | Generate the file for a secondary library instance (like @av.go@ for
-- toxav). It only contains methods. As for the root, we write the type,
-- @New@, @Close@, and the loop by hand. The loop also returns the events.
instanceFile :: Docs -> SemanticModel -> SResource -> Maybe (FilePath, Text)
instanceFile docs model r = do
    made <- mapM (uncurry (method model)) (instanceFunctions docs model r)
    goSource model (packageOf model (resourceFile r)) (Text.unpack (Text.concat (instanceWords model r)) <> ".go")
        [resourceFile r] (map fst made) (concatMap snd made)

-- | Generate the file for a package of standalone handles (like
-- @toxencryptsave.go@). It contains the functions and methods; the handle
-- types and @Close@ are hand-written.
standaloneFile :: Docs -> SemanticModel -> Package -> [SResource] -> Maybe (FilePath, Text)
standaloneFile docs model p rs = do
    made <- mapM (uncurry (method model)) (concatMap fst functions ++ concatMap snd functions)
    goSource model p (Text.unpack (pkgName p) <> ".go") (map resourceFile rs) (map fst made) (concatMap snd made)
  where
    functions = map (standaloneFunctions docs model) rs

-- | Build a Go source file from its methods.
goSource :: SemanticModel -> Package -> FilePath -> [Text] -> [(Text, Text)] -> [Text] -> Maybe (FilePath, Text)
goSource model p name files methodsOn code = do
    -- Two methods share a name on one type: dropping @self@ and @get@ isn't
    -- enough to tell the C names apart.
    when (length (nub methodsOn) /= length methodsOn) Nothing
    let used = [ pkg | pkg <- ["fmt", "math", "time", "unsafe"], any ((pkg <> ".") `Text.isInfixOf`) code ]
        rootPkg = [ pkgName r <> " \"" <> goModule (targets model) <> "\""
                  | r : _ <- [packages model], r /= p, any (usesPackage (pkgName r)) code ]
        imports = case (used, rootPkg) of
            ([], [])    -> []
            ([one], []) -> ["import \"" <> one <> "\""]
            ([], [one]) -> ["import " <> one]
            _           -> ["import ("] ++ [ "\t\"" <> pkg <> "\"" | pkg <- used ]
                ++ [ "" | not (null used), not (null rootPkg) ] ++ map ("\t" <>) rootPkg ++ [")"]
        system = [ "stdlib.h" | any ("C.free(" `Text.isInfixOf`) code ]
    return (goFile p name, Text.unlines $
        fileHeaderWith model p system (nub (map fileName files))
        ++ imports
        ++ code)
  where
    fileName = last . Text.splitOn "/"
    -- Whether a line references package @n@ (e.g. @tox.Friend@, not
    -- @C.tox_new@).
    usesPackage n line = any (\(before, _) -> Text.null before || not (wordChar (Text.last before)))
        (Text.breakOnAll (n <> ".") line)
    wordChar c = isAlphaNum c || c == '_' || c == '.'

-- | Generate the code for a handle. This emits the type first, followed by
-- constructors and list methods, and then the remaining methods.
handleCode :: Docs -> SemanticModel -> Handle -> Maybe ([(Text, Text)], [Text])
handleCode docs model h = do
    methods' <- mapM (uncurry (method model)) (made ++ own)
    consts <- mapM (special model) (nub [ (m, sv) | (_, m) <- made ++ own, sv <- K.specialValues model (methodName m) ])
    decl <- handleDecl model h
    return (declared ++ map fst methods', decl ++ concat consts ++ concatMap snd methods')
  where
    (made, own) = handleMembers docs model h
    -- List the methods of the type declaration, by receiver type and name.
    declared = (recvType model (Owner h), pascal (localWords model h))
        : (recvType model (Owner h), handleAt model h)
        : [ (handleType h, n) | n <- ["Number", "String", "c", "valid", "root"] ++ [ ownerName' | Just o <- [hOwner h], let ownerName' = handleType o ] ]

-- | Generate a constant for a special value (e.g. @FileSizeUnknown@ for a
-- file of unknown size).
special :: SemanticModel -> (SMethod, (Text, (Text, Text))) -> Maybe [Text]
special model (m, (p, (meaning, value))) = do
    pm <- find ((== p) . paramName) (inputs m)
    ty <- goParamType model (methodName m) pm
    v <- lookup value [("UINT64_MAX", "math.MaxUint64"), ("UINT32_MAX", "math.MaxUint32"), ("UINT16_MAX", "math.MaxUint16")]
    return ["", "const " <> pascal (nameWords p ++ nameWords meaning) <> " " <> ty <> " = " <> v]

handleDecl :: SemanticModel -> Handle -> Maybe [Text]
handleDecl model h = do
    (getter, key) <- handleKey model h
    (readKey, checkKey) <- keyCode getter key
    let keyType = keyTypeName key
    return $
      [ ""
      , "type " <> name <> " struct {"
      , "\t" <> ownerField h <> " " <> ownerType
      , "\tnumber " <> goId
      , "\tkey    " <> keyType
      , "}"
      , ""
      , "func (" <> owner <> " " <> ownerType <> ") " <> local <> "(number " <> goId <> ") " <> name <> " {"
      , "\tp := " <> rootExpr (Owner h) <> ".lock()"
      , "\tdefer " <> rootExpr (Owner h) <> ".h.Unlock()"
      , "\treturn " <> owner <> "." <> handleAt model h <> "(p, number)"
      , "}"
      , ""
      , "// " <> handleAt model h <> " builds a handle using the current C key for number."
      , "// The caller holds the lock."
      , "func (" <> owner <> " " <> ownerType <> ") " <> handleAt model h <> "(p *C." <> rootCType <> ", number " <> goId <> ") " <> name <> " {"
      , "\tv := " <> name <> "{" <> ownerField h <> ": " <> owner <> ", number: number}"
      , "\t" <> readKey
      , "\treturn v"
      , "}"
      , ""
      , "// valid checks that C hasn't reused the number for something else. The"
      , "// caller holds the lock."
      , "func (" <> recv <> " " <> name <> ") valid(p *C." <> rootCType <> ") bool {"
      ]
      ++ checkKey
      ++
      [ "}"
      , ""
      , "func (" <> recv <> " " <> name <> ") root() *" <> pascal (rootWords model) <> " {"
      , "\treturn " <> rootExpr (Self h)
      , "}"
      ]
      ++ ownerAccessor
        ++
      [ ""
      , "func (" <> recv <> " " <> name <> ") Number() " <> goId <> " {"
      , "\treturn " <> recv <> ".number"
      , "}"
      , ""
      , "func (" <> recv <> " " <> name <> ") String() string {"
      , "\treturn fmt.Sprintf(" <> description <> ")"
      , "}"
      , ""
      , "func (" <> recv <> " " <> name <> ") c() C." <> idCName (hId h) <> " {"
      , "\treturn C." <> idCName (hId h) <> "(" <> recv <> ".number)"
      , "}"
      ]
  where
    owner = recvOf (Owner h)
    rootCType = cName (rootOf model)
    -- Read the key into handle @v@ and check the receiver key. Array keys are
    -- read into a buffer, while numeric keys come from the return value (and
    -- the error tells us whether C returned one).
    keyCode getter = \case
        ArrayKey ty -> do
            readKey <- keyCall model h getter "v" (Just "v.key") "nil"
            checkKey <- keyCall model h getter recv (Just "key") "nil"
            return
                ( readKey
                , [ "\tvar key " <> ty
                  , "\treturn " <> ownerValid <> "bool(" <> checkKey <> ") && key == " <> recv <> ".key"
                  ] )
        NumberKey ty _ -> do
            CustomMapping cm <- Just (methodMapping getter)
            e <- cErrorType cm
            readKey <- keyCall model h getter "v" Nothing "nil"
            checkKey <- keyCall model h getter recv Nothing "&err"
            return
                ( "v.key = " <> ty <> "(" <> readKey <> ")"
                , [ "\tvar err C." <> e
                  , "\tkey := " <> ty <> "(" <> checkKey <> ")"
                  , "\treturn " <> ownerValid <> "toError[" <> errorTypeName (namespaces model) e <> "](uint32(err)) == nil && key == " <> recv <> ".key"
                  ] )
    ownerValid = case hOwner h of
        Nothing -> ""
        Just _  -> recv <> "." <> ownerField h <> ".valid(p) && "
    name = handleType h
    recv = receiver h
    goId = idTypeName (idName (hId h))
    ownerType = recvType model (Owner h)
    ownerWords = maybe (rootWords model) hWords (hOwner h)
    local = pascal (localWords model h)
    ownerAccessor = case hOwner h of
        Nothing -> []
        Just _ ->
            [ ""
            , "func (" <> recv <> " " <> name <> ") " <> pascal ownerWords <> "() " <> ownerType <> " {"
            , "\treturn " <> recv <> "." <> ownerField h
            , "}"
            ]
    description = case hOwner h of
        Nothing -> quote (phrase (localWords model h) <> " %d") <> ", " <> recv <> ".number"
        Just _ -> quote (phrase (localWords model h) <> " %d of " <> phrase ownerWords <> " %d")
            <> ", " <> recv <> ".number, " <> recv <> "." <> ownerField h <> ".number"

-- | Go types for handle keys.
data Key
    = ArrayKey Text      -- ^ Array type (e.g. @PublicKey@).
    | NumberKey Text Int -- ^ Numeric type and bit width (e.g. @FileSerial@, 64).

keyTypeName :: Key -> Text
keyTypeName (ArrayKey ty)    = ty
keyTypeName (NumberKey ty _) = ty

-- | Find the key getter of a handle and the Go type of the key.
handleKey :: SemanticModel -> Handle -> Maybe (SMethod, Key)
handleKey model h = do
    m <- K.resourceKey model (hResource h)
    key <- case output m of
        SFixedBytes (SizeVar size) _ -> ArrayKey . arrayTypeName <$> lookup size (arrayTypes model)
        SScalar n (SUInt b)          -> Just (NumberKey (unitTypeName model n) b)
        _                            -> Nothing
    return (m, key)

-- | Build the key-getter call for the handle named @v@. An array key is
-- written to @out@; a number key is the result. @err@ is the error argument.
keyCall :: SemanticModel -> Handle -> SMethod -> Text -> Maybe Text -> Text -> Maybe Text
keyCall model h m v out err = do
    CustomMapping cm <- Just (methodMapping m)
    guard' (isJust out == (cReturnType cm == SBool))
    args <- mapM arg (argMapping cm)
    return ("C." <> cFunctionName cm <> "(" <> Text.intercalate ", " args <> ")")
  where
    guard' ok = if ok then Just () else Nothing
    arg src = case src of
        ThisObject _   -> Just "p"
        PathObject _ _ -> Just "p"
        PathId k       -> do
            target <- listToMaybe (drop (k - 1) lineage)
            a <- find ((== resourceName target) . resourceName . hResource) (h : owners h)
            idOf (idName (hId a))
        SemanticArg k  -> do
            pm <- listToMaybe (drop k (inputs m))
            SResourceId i <- Just (paramType pm)
            idOf i
        BufferPtr _    -> (\o -> "cOut(" <> o <> "[:])") <$> out
        ErrorPtr       -> Just err
        _              -> Nothing
    -- Resources on the C path, outermost first. A conference peer has the
    -- conference first. In C, files belong to the instance, so a file has only
    -- itself.
    lineage = reverse (parents (hResource h))
    parents r = r : maybe [] parents (parent r >>= \n -> find (\r' -> resourceName r' == n && not (isRoot r')) (resources model))
    owners a = maybe [] (\o -> o : owners o) (hOwner a)
    idOf i = go [] h
      where
        go fields a
            | idName (hId a) == i = Just (Text.intercalate "." (v : reverse fields) <> ".c()")
            | otherwise = hOwner a >>= go (ownerField a : fields)

-- | Name of the helper that builds a handle under the lock (e.g. @friendAt@).
handleAt :: SemanticModel -> Handle -> Text
handleAt model h = camel (localWords model h) <> "At"

recvOf :: Receiver -> Text
recvOf rcv = maybe (rootReceiver rcv) receiver (receiverHandle rcv)

-- | Get the receiver name for the root: the first letter, @t@.
rootReceiver :: Receiver -> Text
rootReceiver (Self h)     = Text.take 1 (camel (hRoot h))
rootReceiver (Owner h)    = rootReceiver (Self h)
rootReceiver (Moved h)    = rootReceiver (Self h)
rootReceiver (Root ws)    = Text.take 1 (camel ws)
rootReceiver (Free ws)    = Text.take 1 (camel ws)
rootReceiver (Inst _ [w]) = w
rootReceiver (Inst _ ws)  = Text.concat (map (Text.take 1) ws)

recvType :: SemanticModel -> Receiver -> Text
recvType _ (Inst _ ws) = "*" <> pascal ws
recvType model rcv     = maybe ("*" <> pascal (rootWords model)) handleType (receiverHandle rcv)

-- | Get the expression for the root from a receiver: @cp.conference.tox@.
rootExpr :: Receiver -> Text
rootExpr rcv = case receiverHandle rcv of
    Nothing -> rootReceiver rcv
    Just h  -> Text.intercalate "." (receiver h : fieldsUp h)
  where
    fieldsUp h = ownerField h : maybe [] fieldsUp (hOwner h)

-- | Get the expression for the id of the receiver or one of its owners:
-- @f.friend.c()@ for the friend of a file.
heldId :: Handle -> (Handle -> Bool) -> Maybe Text
heldId h wanted = go [] h
  where
    go fields a
        | wanted a = Just (Text.intercalate "." (receiver h : reverse fields) <> ".c()")
        | otherwise = hOwner a >>= go (ownerField a : fields)

-- | Get the expression for the ID at position @k@ of the C path. The path
-- follows the parents from the top (e.g. a conference peer starts with the
-- conference).
pathId :: SemanticModel -> Receiver -> Int -> Maybe Text
pathId model rcv k = do
    h <- receiverHandle rcv
    target <- listToMaybe (drop (k - 1) (reverse (lineage (hResource h))))
    heldId h ((== resourceName target) . resourceName . hResource)
  where
    lineage r = r : maybe [] lineage (parentOf r)
    parentOf r = do
        n <- parent r
        p <- find ((== n) . resourceName) (resources model)
        if isRoot p then Nothing else Just p

-- | Generate a Go method for a C function. Returns 'Nothing' if we can't bind
-- the function signature yet.
method :: SemanticModel -> Receiver -> SMethod -> Maybe ((Text, Text), [Text])
method model rcv m = do
    CustomMapping cm <- Just (methodMapping m)
    let explicit = [ pm | pm <- inputs m, isNothing (held pm), paramName pm `notElem` map fst hidden ]
    ins <- mapM paramOf explicit
    pre <- concat <$> mapM (fmap fst . cArgOf) explicit
    let errDecl = maybe [] (\e -> ["\tvar err C." <> e]) (cErrorType cm)
        errRet = (\e -> "toError[" <> errorTypeName nss e <> "](uint32(err))") <$> cErrorType cm
        sig results = case rcv of
            Free _ -> "func " <> goName <> "(" <> params ins <> ")" <> results <> " {"
            _      -> "func (" <> recvOf rcv <> " " <> recvType model rcv <> ") " <> goName <> "(" <> params ins <> ")" <> results <> " {"
        lock = case rcv of
            Free _   -> []
            Inst _ _ -> ["\tp := " <> rootExpr rcv <> ".lock()", "\tdefer " <> rootExpr rcv <> ".unlock()"]
            _        -> ["\tp := " <> rootExpr rcv <> ".lock()", "\tdefer " <> rootExpr rcv <> ".h.Unlock()"]
        call buf errArg = do
            args <- mapM (arg buf errArg) (zip (argMapping cm) (cArgNames cm))
            return ("C." <> cFunctionName cm <> "(" <> Text.intercalate ", " args <> ")")
    body <- case (methodRole m, methodResultStrategy m, output m) of
        (Constructor, _, SResourceId i) | Just h <- made i -> do
            c <- call "" "&err"
            let make v = recvOf rcv <> "." <> handleAt model h <> "(p, " <> idTypeName i <> "(" <> v <> "))"
            return $ case errRet of
                Just e  -> (" (" <> handleType h <> ", error)", errDecl ++ ["\tn := " <> c, "\treturn " <> make "n" <> ", " <> e])
                Nothing -> (" " <> handleType h, ["\treturn " <> make c])
        (_, _, SList (SResourceId i)) | Just h <- made i, Nothing <- errRet -> do
            size <- sizeCall cm
            c <- call "&numbers[0]" "nil"
            let v = camel (nameWords (handleType h)) <> "s"
            return (" []" <> handleType h,
                [ "\tnumbers := make([]C." <> idCName' i <> ", " <> size <> ")"
                , "\tif len(numbers) == 0 {"
                , "\t\treturn nil"
                , "\t}"
                , "\t" <> c
                , "\t" <> v <> " := make([]" <> handleType h <> ", len(numbers))"
                , "\tfor i, n := range numbers {"
                , "\t\t" <> v <> "[i] = " <> recvOf rcv <> "." <> handleAt model h <> "(p, " <> idTypeName i <> "(n))"
                , "\t}"
                , "\treturn " <> v
                ])
        (_, strategy, out) | strategy == IgnoreReturn || out == SVoid -> do
            c <- call "" "&err"
            return $ case errRet of
                Just e  -> (" error", errDecl ++ ["\t" <> c, "\treturn " <> e])
                Nothing -> ("", ["\t" <> c])
        (Constructor, _, SHandle n) | Just r <- standalone n, isJust errRet -> do
            c <- call "" "&err"
            let ty = pascal (instanceWords model r)
            return (" (*" <> ty <> ", error)", errDecl ++ ["\treturn new" <> ty <> "(" <> c <> ", err)"])
        (_, ReturnIsValue, SFixedBytes size@SizeOp{} _) | Just e <- errRet -> do
            out <- listToMaybe (bufferName cm)
            n <- goSize size
            c <- call ("cBytes(" <> out <> ")") "&err"
            -- C itself rejects a length too short for the size. The Go size
            -- must still not be negative.
            let n' = case size of
                    SizeOp '-' _ _ -> "max(" <> n <> ", 0)"
                    _              -> n
            return (" ([]byte, error)",
                [ "\t" <> out <> " := make([]byte, " <> n' <> ")" ] ++ errDecl ++
                [ "\t" <> c
                , "\tif err := " <> e <> "; err != nil {"
                , "\t\treturn nil, err"
                , "\t}"
                , "\treturn " <> out <> ", nil"
                ])
        (_, ReturnIsValue, SFixedBytes (SizeVar size) _) -> do
            ty <- arrayType size
            c <- call "cOut(v[:])" "&err"
            return $ case (errRet, cReturnType cm) of
                (Just e, _) -> (" (" <> ty <> ", error)", ["\tvar v " <> ty] ++ errDecl ++ ["\t" <> c, "\treturn v, " <> e])
                (Nothing, SBool) | not free -> (" (" <> ty <> ", bool)", ["\tvar v " <> ty, "\tok := " <> c, "\treturn v, bool(ok)"])
                (Nothing, _) -> (" " <> ty, ["\tvar v " <> ty, "\t" <> c, "\treturn v"])
        (_, ReturnIsValue, SUInt 64) | K.isUnixTime model (methodName m), Just e <- errRet -> do
            c <- call "" "&err"
            return (" (time.Time, error)", errDecl ++
                [ "\tseconds := " <> c
                , "\tif err := " <> e <> "; err != nil {"
                , "\t\treturn time.Time{}, err"
                , "\t}"
                , "\treturn time.Unix(int64(seconds), 0), nil"
                ])
        (_, ReturnIsValue, SUInt _) | K.isMilliseconds model fn, Nothing <- errRet -> do
            c <- call "" "nil"
            return (" time.Duration", ["\treturn time.Duration(" <> c <> ") * time.Millisecond"])
        (_, strategy, out)
            | strategy `elem` [ReturnIsValue, ReturnIsResult], Just ty <- valueType out
            , not (K.isUnixTime model fn), not (K.isMilliseconds model fn) -> do
                c <- call "" "&err"
                return $ case errRet of
                    Just e  -> (" (" <> ty <> ", error)", errDecl ++ ["\tv := " <> c, "\treturn " <> ty <> "(v), " <> e])
                    Nothing -> (" " <> ty, ["\treturn " <> ty <> "(" <> c <> ")"])
        (_, ReturnIsValue, SBytes) | any K.isText (bufferName cm) -> do
            size <- sizeCall cm
            c <- call "buf" "nil"
            let readFrom sizeArg = "readString(" <> sizeArg <> ", func(buf *C.uint8_t) {"
                fill = "\t\t" <> c
            return $ case errRet of
                Just e ->
                    (" (string, error)", errDecl ++
                        [ "\tsize := " <> size
                        , "\tif err := " <> e <> "; err != nil {"
                        , "\t\treturn \"\", err"
                        , "\t}"
                        , "\treturn " <> readFrom "size"
                        , fill
                        , "\t}), nil"
                        ])
                Nothing -> (" string", ["\treturn " <> readFrom size, fill, "\t})"])
        (_, ReturnIsValue, SBytes) | Nothing <- errRet -> do
            size <- sizeCall cm
            c <- call "cOut(v)" "nil"
            return (" []byte", ["\tv := make([]byte, " <> size <> ")", "\tif len(v) != 0 {", "\t\t" <> c, "\t}", "\treturn v"])
        (_, _, SResourceId i) | Just h <- ownedResult model rcv i, Just e <- errRet -> do
            c <- call "" "&err"
            return (" (" <> handleType h <> ", error)", errDecl ++
                ["\tn := " <> c, "\treturn " <> recvOf rcv <> "." <> handleAt model h <> "(p, " <> idTypeName i <> "(n)), " <> e])
        (_, ReturnIsResult, SResourceId i) | Just e <- errRet -> do
            c <- call "" "&err"
            return (" (" <> idTypeName i <> ", error)", errDecl ++ ["\tid := " <> c, "\treturn " <> idTypeName i <> "(id), " <> e])
        _ -> Nothing
    guards <- concat <$> sequence
        ([ guard' pm size | pm <- explicit, Just size <- [arraySize (paramType pm)] ]
         ++ [ minimumGuard (fst body) pm n failure | pm <- explicit, Just (n, failure) <- [minimum' pm] ])
    let key = case rcv of
            Free _ -> ""
            _      -> recvType model rcv
    checks <- concat <$> sequence (receiverCheck (fst body) cm ++ map (paramCheck (fst body) cm) explicit)
    return ((key, goName), [""] ++ [sig (fst body)] ++ guards ++ lock ++ checks ++ pre ++ snd body ++ ["}"])
  where
    fn = methodName m
    nss = namespaces model
    -- File methods don't take a friend parameter because the file handle
    -- already holds its friend.
    held pm = case paramType pm of
        SResourceId i -> receiverHandle rcv >>= \h -> heldId h ((== i) . idName . hId)
        _             -> Nothing
    goName = pascal (notAType (memberWords model rcv m))
      where
        -- Append the input name when a free function would clash with a type
        -- name (e.g. @tox_hash@ becomes @HashData@).
        notAType ws = case inputs m of
            pm : _ | free, pascal ws `elem` goTypes model -> ws ++ nameWords (paramName pm)
            _ -> ws
    made = handleOfId model
    idCName' i = maybe i idCName (find ((== i) . idName) (idTypes model))
    arrayType size = arrayTypeName <$> lookup size (arrayTypes model)

    arg buf errArg (src, cname) = case src of
        PathObject _ _ -> Just "p"
        ThisObject _   -> Just "p"
        PathId k       -> pathId model rcv k
        SemanticArg k  -> do
            pm <- listToMaybe (drop k (inputs m))
            held pm <|> (snd <$> cArgOf pm)
        BufferSize _   -> do
            of' <- K.lengthOf model (methodName m) cname
            return ("C.size_t(len(" <> goParam of' <> "))")
        BufferPtr _    -> if Text.null buf then Nothing else Just buf
        ErrorPtr       -> Just errArg
        _              -> Nothing

    -- Call the size getter. It writes its error to @err@.
    sizeCall cm = do
        s <- cSizeFunctionName cm
        sm <- find ((== s) . methodName) (map snd (allMethods model))
        CustomMapping scm <- Just (methodMapping sm)
        args <- mapM (\(src, cname) -> case src of
                    ErrorPtr -> Just "&err"
                    _        -> arg "" "&err" (src, cname))
                (zip (argMapping scm) (cArgNames scm))
        return ("C." <> s <> "(" <> Text.intercalate ", " args <> ")")

    free = case rcv of
        Free _ -> True
        _      -> False

    -- A handle from another package (e.g. @tox.Friend@ in toxav).
    pkg = packageOf model (methodFile m)
    fromOtherPackage pm = case paramType pm of
        SResourceId i | Just h <- made i, packageOf model (resourceFile (hResource h)) /= pkg -> Just h
        _ -> Nothing
    -- Get the size of an array given by other parameters (e.g.
    -- @width * height@).
    arraySize ty = case ty of
        SFixedBytes size _ | sized size  -> Just size
        SFixedList _ size _ | sized size -> Just size
        _                                -> Nothing
    sized size = case size of
        SizeVar v -> v `elem` map paramName (inputs m)
        _         -> any (`elem` map paramName (inputs m)) (sizeExprVars size)
    paramOf pm = case (fromOtherPackage pm, paramType pm) of
        (Just h, _) -> Just (paramVar pm, pkgName (packageOf model (resourceFile (hResource h))) <> "." <> handleType h)
        _ | Just _ <- minimum' pm -> Just (paramVar pm, "[]byte")
        (_, SFixedBytes size _) | sized size -> Just (paramVar pm, "[]byte")
        (_, SFixedList el size _) | sized size -> (,) (paramVar pm) . ("[]" <>) <$> elemType el
        _ -> param model fn pm
    cArgOf pm = case (fromOtherPackage pm, paramType pm) of
        (Just h, _) -> Just ([], "C." <> idCName (hId h) <> "(" <> paramVar pm <> ".Number())")
        _ | Just _ <- minimum' pm -> Just ([], "cBytes(" <> paramVar pm <> ")")
        (_, SFixedBytes size _) | sized size -> Just ([], "cBytes(" <> paramVar pm <> ")")
        (_, SFixedList el size _) | sized size -> do
            e <- elemType el
            return ([], "c" <> pascal [e] <> "s(" <> paramVar pm <> ")")
        _ | Just (arr, per) <- lookup (paramName pm) hidden -> do
            n <- goSize per
            return ([], "C.size_t(countOf(len(" <> goParam arr <> "), " <> n <> "))")
        _ -> cArg model fn pm
    -- Treat a handle from another instance as not found. We do the same if C
    -- has reused the underlying number for a different handle.
    receiverCheck results cm = case (rcv, receiverHandle rcv) of
        (Free _, _)  -> []
        (_, Just h') -> [notFoundCheck results cm h' ("!" <> recvOf rcv <> ".valid(p)")]
        _            -> []
    paramCheck results cm pm = case paramType pm of
        SResourceId i | Just h' <- made i, isNothing (held pm), not free ->
            let v = paramVar pm
                cond = case fromOtherPackage pm of
                    Just _  -> "!" <> recvOf rcv <> ".holds(" <> v <> ")"
                    Nothing -> v <> ".root() != " <> rootExpr rcv <> " || !" <> v <> ".valid(p)"
            in notFoundCheck results cm h' cond
        _ -> Just []
    notFoundCheck results cm h' cond = do
        zeros <- mapM (zeroValue (notFound cm h')) (resultTypes results)
        return
            [ "\tif " <> cond <> " {"
            , "\t\treturn" <> (if null zeros then "" else " " <> Text.intercalate ", " zeros)
            , "\t}"
            ]
    -- Find the not-found error for a handle. This is either @FRIEND_NOT_FOUND@
    -- or a plain @NOT_FOUND@ in the handle's error enum (e.g.
    -- @Err_File_Control@).
    notFound cm h' = do
        e <- cErrorType cm >>= findEnum model
        let ws = map Text.toUpper
            own = case errorStem nss (enumName e) of
                Just stem | hWords h' `isPrefixOf` nameWords stem -> [["NOT", "FOUND"]]
                _ -> []
            -- The last word says what the handle is. For an offline peer,
            -- the error is @PEER_NOT_FOUND@.
            names = [ Text.intercalate "_" (ws ns ++ ["NOT", "FOUND"])
                    | ns <- [localWords model h', hWords h', take 1 (reverse (hWords h'))] ]
                ++ map (Text.intercalate "_") own
        em <- listToMaybe [ em | n <- names, em <- enumMembers e, enumMemberName em == n ]
        return (errorValueName nss (enumName e) (enumMemberName em))
    zeroValue err ty = case ty of
        "error" -> err
        "bool" -> Just "false"
        "string" -> Just "\"\""
        "time.Time" -> Just "time.Time{}"
        _ | "[]" `Text.isPrefixOf` ty || "*" `Text.isPrefixOf` ty -> Just "nil"
          | ty `elem` goTypes model, not (isNumeric ty) -> Just (ty <> "{}")
          | otherwise -> Just "0"
    isNumeric ty = ty `elem` (map (idTypeName . idName) (idTypes model)
        ++ map (unitTypeName model . scalarName) (scalarTypes model)
        ++ map (enumTypeName model . enumName) (enums model))
    -- Get the minimum size of an array (see 'K.minimumSize') and the value C
    -- returns for fewer bytes.
    minimum' pm = case paramType pm of
        SFixedBytes (SizeVar n) _ | Just failure <- K.minimumSize model (fn, paramName pm) -> Just (n, failure)
        _ -> Nothing
    minimumGuard results pm n failure = do
        size <- goSize (SizeVar n)
        zeros <- mapM (zeroOf failure) (resultTypes results)
        return
            [ "\tif len(" <> paramVar pm <> ") < " <> size <> " {"
            , "\t\treturn " <> Text.intercalate ", " zeros
            , "\t}"
            ]
    resultTypes = map Text.strip . Text.splitOn "," . Text.dropAround (`elem` (" ()" :: String))
    zeroOf failure ty = case ty of
        "error" -> errorValue failure
        "bool" | failure == "false" -> Just "false"
        "[]byte" -> Just "nil"
        _ | ty `elem` map (arrayTypeName . snd) (arrayTypes model) -> Just (ty <> "{}")
        _ -> Nothing
    errorValue c = listToMaybe
        [ errorValueName nss (enumName e) (enumMemberName em) | e <- enums model, em <- enumMembers e, enumMemberCName em == c ]
    standalone n = find (\r -> resourceName r == n) (K.handlesOfKind model StandaloneHandle)
    elemType = \case
        SInt n  -> Just ("int" <> bits n)
        SUInt n -> Just ("uint" <> bits n)
        _       -> Nothing
    -- Find a count parameter that C pairs with an array (like @sample_count@
    -- in @pcm[sample_count * channels]@). We compute this in Go from the slice
    -- length.
    hidden =
        [ (n, (paramName pm, per))
        | pm <- inputs m, Just size <- [arraySize (paramType pm)]
        , (n, per) <- case size of
            SizeOp '*' (SizeVar a) b -> [(a, b)]
            SizeOp '*' a (SizeVar b) -> [(b, a)]
            _                        -> []
        , Just c <- [find ((== n) . paramName) (inputs m)], paramType c == SSizeT ]
    -- TODO(iphydf): Don't panic. A caller's mistake must give an error the
    -- caller can handle, in every binding. Only C may crash when it's used
    -- wrong. Rust (assert!), Haskell (an InvalidArgument exception) and C++
    -- (detail::panic) do the same today, so all of them need fixing.
    guard' pm size
        | any (`elem` map fst hidden) (sizeExprVars size) = Just []
        | otherwise = do
            n <- goSize size
            return
                [ "\tif len(" <> paramVar pm <> ") < " <> n <> " {"
                , "\t\tpanic(\"" <> pkgName pkg <> ": " <> phrase (nameWords goNameWords) <> ": " <> paramVar pm
                    <> " is shorter than " <> renderSizeExpr size <> "\")"
                , "\t}"
                ]
    goNameWords = fromMaybe fn (Text.stripPrefix (cPrefixOf rcv) fn)
    cPrefixOf (Inst r _) = cPrefix r
    cPrefixOf (Self h)   = cPrefix (hResource h)
    cPrefixOf _          = cPrefix (rootOf model)
    -- Render a size expression in Go (parameters as ints, constants from C).
    goSize = go' (0 :: Int)
      where
        go' ctx e = case e of
            SizeNum n -> Just (Text.pack (show n))
            SizeVar v
                | v `elem` map paramName (inputs m) -> Just ("int(" <> goParam v <> ")")
                | Just of' <- K.lengthOf model fn v -> Just ("len(" <> goParam of' <> ")")
                | v `elem` map constantName (constants model) -> Just (pascal (nameWords (stripNamespace nss v)))
                | otherwise -> Just ("C." <> v)
            SizeOp op a b -> do
                let p = if op `elem` ("*/" :: String) then 2 else 1
                l <- go' p a
                r <- go' (p + 1) b
                let t = l <> " " <> Text.singleton op <> " " <> r
                return (if p < ctx then "(" <> t <> ")" else t)
            SizeCall _ _ -> Nothing

    -- Get the Go type of a plain C return value.
    valueType = \case
        SScalar n _ -> Just (unitTypeName model n)
        SBool   -> Just "bool"
        SUInt n -> Just ("uint" <> bits n)
        SInt n  -> Just ("int" <> bits n)
        SEnum e -> Just (enumTypeName model e)
        _       -> Nothing

    -- Get the C names of the buffers to fill.
    bufferName cm = [ cname | (BufferPtr _, cname) <- zip (argMapping cm) (cArgNames cm) ]

-- | Get the name and type of a parameter.
param :: SemanticModel -> Text -> SParameter -> Maybe (Text, Text)
param model fn pm = (,) (paramVar pm) <$> goParamType model fn pm

-- | Format a Go parameter list, collapsing adjacent parameters with the same
-- type (e.g. @name, password string@).
params :: [(Text, Text)] -> Text
params = Text.intercalate ", " . map declare . groupBy ((==) `on` snd)
  where
    declare ps = Text.intercalate ", " (map fst ps) <> " " <> snd (last ps)

goParamType :: SemanticModel -> Text -> SParameter -> Maybe Text
goParamType model fn pm = case paramType pm of
    SBytes | K.isText (paramName pm) -> Just "string"
    SBytes -> Just "[]byte"
    SFixedBytes (SizeVar size) _ -> do
        ty <- arrayTypeName <$> lookup size (arrayTypes model)
        return (if optional then "*" <> ty else ty)
    SString -> Just "string"
    SScalar n _ -> Just (unitTypeName model n)
    SBool -> Just "bool"
    SEnum e -> Just (enumTypeName model e)
    SResourceId i -> handleType <$> find ((== i) . idName . hId) (handles model)
    SUInt n | Just e <- K.enumParam model (fn, paramName pm) -> Just (enumTypeName model e)
            | otherwise -> Just ("uint" <> bits n)
    SInt n -> Just ("int" <> bits n)
    _ -> Nothing
  where
    optional = K.nullMeans model (fn, paramName pm)

-- | Build the C argument for a parameter and any setup statements needed before
-- the call.
cArg :: SemanticModel -> Text -> SParameter -> Maybe ([Text], Text)
cArg model fn pm = case paramType pm of
    SBytes | K.isText (paramName pm) -> plain ("cString(" <> v <> ")")
    SBytes -> plain ("cBytes(" <> v <> ")")
    SFixedBytes _ _
        | K.nullMeans model (fn, paramName pm) -> Just
            ( [ "\tvar " <> c <> " *C.uint8_t"
              , "\tif " <> v <> " != nil {"
              , "\t\t" <> c <> " = cBytes(" <> v <> "[:])"
              , "\t}"
              ]
            , c )
        | otherwise -> plain ("cBytes(" <> v <> "[:])")
    -- Free the copy after the call, because C doesn't keep a pointer to it.
    SString -> Just (["\t" <> c <> " := C.CString(" <> v <> ")", "\tdefer C.free(unsafe.Pointer(" <> c <> "))"], c)
    SScalar _ (SUInt n) -> plain ("C.uint" <> bits n <> "_t(" <> v <> ")")
    SBool -> plain ("C.bool(" <> v <> ")")
    SEnum e -> do
        en <- find (\x -> enumSemanticName x == e || enumName x == e) (enums model)
        plain ("C." <> enumName en <> "(" <> v <> ")")
    SResourceId _ -> plain (v <> ".c()")
    SUInt n -> plain ("C.uint" <> bits n <> "_t(" <> v <> ")")
    SInt n -> plain ("C.int" <> bits n <> "_t(" <> v <> ")")
    _ -> Nothing
  where
    v = paramVar pm
    c = "c" <> pascal (nameWords (paramName pm))
    plain e = Just ([], e)

bits :: Int -> Text
bits = Text.pack . show

-- | Get the Go name for a parameter. Go reserves @type@ and @func@, so they
-- become @kind@ and @function@.
goParam :: Text -> Text
goParam n = case camel (nameWords n) of
    "type" -> "kind"
    "func" -> "function"
    x      -> x

-- | Get the Go name of a parameter. A handle is named without its id word:
-- @friend_number@ is @friend@.
paramVar :: SParameter -> Text
paramVar pm = case paramType pm of
    SResourceId i | Just ws <- stripSuffix (idWord i) (nameWords (paramName pm)) -> camel ws
    _ -> goParam (paramName pm)
  where
    stripSuffix suffix ws
        | not (null suffix), suffix `isSuffixOf` ws, length ws > length suffix = Just (take (length ws - length suffix) ws)
        | otherwise = Nothing

-- | Get the Go names of the generated types.
goTypes :: SemanticModel -> [Text]
goTypes model =
    map (arrayTypeName . snd) (arrayTypes model)
    ++ map (idTypeName . idName) (idTypes model)
    ++ map (unitTypeName model . scalarName) (scalarTypes model)
    ++ map (enumTypeName model . enumName) (enums model)
    ++ map handleType (handles model)

handleType :: Handle -> Text
handleType = pascal . hWords

ownerField :: Handle -> Text
ownerField h = maybe (camel (hRoot h)) (camel . hWords) (hOwner h)

-- | Build the receiver name from the initials (e.g. @cp@ for
-- @ConferencePeer@).
receiver :: Handle -> Text
receiver = Text.concat . map (Text.take 1) . hWords

quote :: Text -> Text
quote t = "\"" <> t <> "\""
