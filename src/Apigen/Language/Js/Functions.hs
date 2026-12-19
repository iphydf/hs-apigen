{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Functions exported by the Node-API addon, in the same argument order as C.
module Apigen.Language.Js.Functions
    ( Function (..)
    , Value (..)
    , function
    , iterateFunction
    , lookupFunction
    , isGetter
    , value
    , typedArray
    , integerType
    , elementType
    ) where

import           Apigen.Handles
import qualified Apigen.Knowledge         as K
import           Apigen.Language.Js.Names
import           Apigen.Lowering          (LowArg (..), SizeCheck (..), lowArgs,
                                           lowerMapping)
import           Apigen.Model             (cFunctionOf, findEnum, ignoresReturn,
                                           sizeOfType, unitBase)
import           Apigen.Semantic
import           Apigen.SizeExpr          (SizeExpr (..), renderSizeExpr,
                                           sizeExprVars)
import qualified Apigen.SizeExpr          as SizeExpr
import           Apigen.Types             (Constness (..))
import           Data.List                (dropWhileEnd, find)
import           Data.Maybe               (fromMaybe, isJust, isNothing,
                                           listToMaybe)
import           Data.Text                (Text)
import qualified Data.Text                as Text

-- | TypeScript type of a value and C++ type to convert it.
data Value = Value
    { tsType  :: Text
    , cppType :: Text
    }

data Function = Function
    { fName    :: Text             -- ^ @lib_friend_add@
    , fArgs    :: [(Text, Text)]   -- ^ TypeScript expression and C++ type.
    , fResult  :: Value
    , fParams  :: [(Text, Text)]   -- ^ TypeScript parameter name and type.
    , fThrows  :: [Text]           -- ^ Error classes.
    , fGuards  :: [Text]           -- ^ TypeScript code to check minimum array sizes.
    , fSizes   :: [(Text, Text)]   -- ^ C++ functions to calculate array sizes.
    , fConvert :: Text -> Text     -- ^ Convert the C++ result in TypeScript.
    }

-- | A C argument.
data Raw
    = Instance
    | Held Handle              -- ^ ID stored in the receiver.
    | Given Bool (Text, Text)  -- ^ True for handles, TypeScript expression, C++ type.

-- | Check whether a method can be a property in TypeScript.
isGetter :: Receiver -> SMethod -> Function -> Bool
isGetter rcv m f = case rcv of
    Free _ -> False
    _      -> null (fParams f) && methodConstness m == ConstThis
        && methodRole m /= Constructor && tsType (fResult f) /= "void"

function :: SemanticModel -> Receiver -> SMethod -> Function
function model rcv m = Function
    { fName = fn
    , fArgs = arguments model rcv raw
    , fResult = result
    , fParams = [ (expr p, tsType (input p c n)) | (LowInput i c, n) <- lowered, let p = param i, isNothing (held p) ]
    , fThrows = throws
    , fGuards = concat [ guards (param i) c | (LowInput i c, _) <- lowered ]
    , fSizes = [ (sizeName n, sizeFunction e) | (n, e) <- sizes ]
    , fConvert = if unixTime then \v -> "new Date(Number(" <> v <> ") * 1000)" else id
    }
  where
    cm = case methodMapping m of
        CustomMapping c -> c
        StandardMapping -> error ("JavaScript: no C mapping for " <> show (methodName m))
    fn = cFunctionOf m
    lowered = zip (lowArgs (lowerMapping model cm)) (cArgNames cm)
    param i = cSemParams cm !! i
    expr = camel . paramWords
    unixTime = K.isUnixTime model fn
    throws = [ errorClass model e | Just e <- [cErrorType cm] ]

    held p = case paramType p of
        SResourceId i -> heldBy rcv i
        _             -> Nothing
    raw = concatMap arg lowered
    arg = \case
        (LowThis _, _)        -> [Instance]
        (LowObject _ _, _)    -> [Instance]
        (LowId k, _)          -> [Held (pathHandle k)]
        (LowInput i c, n)     -> let p = param i in [maybe (Given (isHandle p) (expr p, cppType (input p c n))) Held (held p)]
        (LowCount i a per, n) ->
            [Given False (expr (param a) <> ".length / " <> expr (param per), cppType (input (param i) Unsized n))]
        _                     -> []
    isHandle p = case paramType p of
        SResourceId i -> isJust (handleOfId model i)
        _             -> False
    -- Resolve a handle from the C ancestor path (e.g. a conference peer has the
    -- conference first).
    pathHandle k = fromMaybe (error ("JavaScript: no handle for an id of " <> show fn)) $ do
        h <- receiverHandle rcv
        r <- listToMaybe (drop (k - 1) (reverse (lineage (hResource h))))
        SResourceId i <- Just (case resourceType r of ResId t -> t; ResHandle -> SVoid)
        heldBy rcv i
    lineage r = r : maybe [] lineage (parent r >>= \n -> find (\r' -> resourceName r' == n && not (isRoot r')) (resources model))

    input p c n
        | K.nullMeans model (fn, paramName p) = Value (tsType v <> " | undefined") ("Optional<" <> cppType v <> ">")
        | otherwise = v
      where
        v = case (c, sizeOfType (paramType p)) of
            (ConstantSize (SizeVar s) True, _) -> sized s
            (SizedBy _, _)                     -> sized (sizeName n)
            (GivesCount, _)                    -> sized (sizeName n)
            _                                  -> value model (paramType p)
        sized s = Value (typedArray (elementType (paramType p)))
            ("Sized_Array<" <> integerType (elementType (paramType p)) <> ", " <> s <> ">")

    result
        | ignoresReturn m = Value "void" "void"
        | unixTime        = (value model (output m)) { tsType = "Date" }
        | otherwise       = case output m of
            SFixedBytes e _ | not (isConstant e)           -> Value "Uint8Array" ("Buffer<" <> sizeName outName <> ">")
            SBytes                                         -> Value "Uint8Array" ("Sized<" <> getSize <> ">")
            SList (SResourceId i) | Just h <- handleOfId model i ->
                Value (handleClass h <> "[]") ("List<" <> handleType h <> ", " <> getSize <> ">")
            SResourceId i | Just h <- handleOfId model i   -> Value (handleClass h) ("New<" <> handleType h <> ">")
            t                                              -> value model t
    getSize = fromMaybe (error ("JavaScript: nothing gives the size of " <> show fn)) (cSizeFunctionName cm)
    outName = Text.concat [ n | (LowOutput _, n) <- lowered ]

    -- Array sizes calculated from other arguments.
    sizes = [ (n, e) | (LowInput _ (SizedBy e), n) <- lowered ]
        ++ [ (n, e) | (LowInput i GivesCount, n) <- lowered, Just e <- [sizeOfType (paramType (param i))] ]
        ++ [ (n, e) | (LowOutput (Just e), n) <- lowered, not (isConstant e) ]
    isConstant e = maybe False (`elem` map constantName (constants model)) (SizeExpr.sizeName e)
    sizeName n = fn <> "_" <> n <> "_size"
    -- Takes all C input arguments and leaves unused parameters unnamed.
    sizeFunction e = "[](" <> commaSep (map name used ++ [ "auto..." | used /= names ]) <> ") { return " <> renderSizeExpr e <> "; }"
      where
        names = [ n | (a, n) <- lowered, isInput a ]
        used = dropWhileEnd (not . needed) names
        needed = (`elem` sizeExprVars e)
        name n = if needed n then "auto " <> n else "auto"
    isInput = \case
        LowOutput _ -> False
        LowError    -> False
        _           -> True

    guards p c = case (c, K.minimumSize model (fn, paramName p)) of
        (ConstantSize (SizeVar s) True, Just failure) ->
            [ "if (" <> expr p <> ".length < " <> constantName' model s <> ") {", failed failure, "}" ]
        _ -> []
    failed "false" = "return false;"
    failed failure = "throw new " <> Text.concat throws <> "(" <> commaSep [quote (member failure), quote fn] <> ");"
    member c = fromMaybe c $ listToMaybe
        [ enumMemberName e | Just en <- [findEnum model =<< cErrorType cm], e <- enumMembers en, enumMemberCName e == c ]

-- | Iteration function for an instance (the root one returns recorded events).
iterateFunction :: SemanticModel -> SResource -> Maybe Function
iterateFunction model r = listToMaybe
    [ Function (cFunctionOf m) [] (Value "" "") [] [ errorClass model e | Just e <- [methodErrorType m] ] [] [] id
    | m <- recorders ++ loops ]
  where
    recorders = [ m | isRoot r, l <- K.handlesOfKind model ViewList, m <- methods l, methodRole m == Constructor, K.isLoopFunction model (methodName m) ]
    loops = [ m | m <- methods r, methodRole m == IterateRole ]

-- | Look up a handle by number via the C key lookup function.
lookupFunction :: SemanticModel -> Handle -> Maybe Function
lookupFunction model h = do
    k <- K.resourceKey model (hResource h)
    o <- hOwner h
    return (function model (Self h) k)
        { fArgs = [("this", handleType o), ("number", integerType (idType (hId h)))]
        , fParams = [("number", "number")]
        , fResult = Value (handleClass h) ("By_Number<" <> handleType h <> ">")
        }

-- | Replace all IDs stored in the receiver with @this@. C++ gets the instance
-- from the first handle. We only need to pass it if that's another handle.
arguments :: SemanticModel -> Receiver -> [Raw] -> [(Text, Text)]
arguments model rcv raw = case receiverHandle rcv of
    Nothing -> [ ("this", instanceType) | Instance <- raw ] ++ [ a | Given _ a <- raw ]
    Just rh -> concatMap (argument rh) kept
      where
        kept = [ a | a <- raw, not (isOwner a && any isReceiver raw) ]
        isReceiver a = or [ hWords h == hWords rh | Held h <- [a] ]
        isOwner a = or [ hWords h /= hWords rh | Held h <- [a] ]
        argument h = \case
            Instance  -> [ (path h Nothing, objectType (rootOf model)) | take 1 (filter isHandle kept) `isn't` isReceiver ]
            Held o    -> [ (path h (Just o), handleType o) ]
            Given _ a -> [a]
        as `isn't` p = not (any p as)
  where
    instanceType = case rcv of
        Inst r _ -> objectType r
        _        -> objectType (rootOf model)
    isHandle = \case
        Held _    -> True
        Given x _ -> x
        Instance  -> False
    -- Property chain from @this@ to an ancestor handle ('Nothing' walks all the
    -- way to the root instance).
    path from to = Text.intercalate "." ("this" : steps from)
      where
        steps h | fmap hWords to == Just (hWords h) = []
                | otherwise = ownerProperty h : maybe [] steps (hOwner h)

-- | TypeScript and C++ types for a value. Arrays returned by C also need a size
-- (computed in 'function').
value :: SemanticModel -> SType -> Value
value model = \case
    SVoid                   -> Value "void" "void"
    SBool                   -> Value "boolean" "bool"
    SSizeT                  -> Value "number" "Length"
    SString                 -> Value "string" "String"
    SBytes                  -> Value "Bytes" "Bytes"
    SFixedBytes (SizeVar s) _ -> Value "Uint8Array" ("Fixed<" <> s <> ">")
    SEnum e | Just en <- findEnum model e -> Value (enumClass en) (enumName en)
    SHandle n | Just r <- find ((== n) . resourceName) (resources model) -> Value (objectClass model r) (objectType r)
    SResourceId i -> case (handleOfId model i, find ((== i) . idName) (idTypes model)) of
        (Just h, _) -> Value (handleClass h) (handleType h)
        (_, Just t) -> value model (idType t)
        _           -> error ("JavaScript: no type for the id " <> show i)
    t -> case unitBase t of
        b@(SUInt n) -> Value (if n == 64 then "bigint" else "number") (integerType b)
        b@(SInt n)  -> Value (if n == 64 then "bigint" else "number") (integerType b)
        _           -> error ("JavaScript: no type for " <> show t)

elementType :: SType -> SType
elementType = \case
    SFixedList t _ _ -> t
    _                -> SUInt 8

integerType :: SType -> Text
integerType = \case
    SInt n  -> "std::int" <> tshow n <> "_t"
    SUInt n -> "std::uint" <> tshow n <> "_t"
    t       -> error ("JavaScript: " <> show t <> " isn't an integer")

typedArray :: SType -> Text
typedArray = \case
    SInt n  -> "Int" <> tshow n <> "Array"
    SUInt n -> "Uint" <> tshow n <> "Array"
    t       -> error ("JavaScript: no typed array for " <> show t)

tshow :: Int -> Text
tshow = Text.pack . show
