{-# LANGUAGE LambdaCase      #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns    #-}
-- | How a function's C arguments are made, decided once for every binding:
-- which the binding takes, which it works out, which it allocates, and what
-- the C API says about their sizes. Backends render it; they don't decide
-- it again.
module Apigen.Lowering
    ( Lowered (..)
    , LowArg (..)
    , pattern LowAnyInput
    , SizeCheck (..)
    , lower
    , lowerMapping
    , takenInputs
    , inCOrder
    , takenInCOrder
    , countOf
    , checkOf
    ) where

import qualified Apigen.Knowledge as K
import           Apigen.Model     (derivedCounts, mappingOf, sizeOfType)
import           Apigen.Semantic
import           Apigen.SizeExpr  (SizeExpr, sizeExprVars)
import           Apigen.Types     (Constness)
import           Data.Char        (isDigit, isUpper)
import           Data.List        (elemIndex, find)
import           Data.Maybe       (isJust, mapMaybe)
import           Data.Text        (Text)
import qualified Data.Text        as Text

-- | A function's C arguments, in C's order, one each.
newtype Lowered = Lowered { lowArgs :: [LowArg] }
    deriving (Show, Eq)

data LowArg
    = LowThis Constness          -- ^ The object the function is on.
    | LowObject Int Constness    -- ^ The @n@th object on its path, the root first.
    | LowId Int                  -- ^ The @n@th id on its path.
    | LowInput Int SizeCheck     -- ^ Input @i@, which the binding takes.
    | LowCount Int Int Int       -- ^ Input @i@, worked out from array @a@ over @per@.
    | LowLength SType            -- ^ The length of the input before it, as this C type.
    | LowOutput (Maybe SizeExpr) -- ^ A buffer C writes, of this size if C says.
    | LowError                   -- ^ The error C reports.
    | LowUserData                -- ^ A callback's context.
    | LowConstant Int            -- ^ A value C requires.
    deriving (Show, Eq)

-- | Input @i@, whether the binding takes it or works it out.
pattern LowAnyInput :: Int -> LowArg
pattern LowAnyInput i <- (anyInput -> Just i)

-- 'LowAnyInput' stands for 'LowInput' and 'LowCount'.
{-# COMPLETE LowThis, LowObject, LowId, LowAnyInput, LowLength, LowOutput, LowError, LowUserData, LowConstant #-}

anyInput :: LowArg -> Maybe Int
anyInput = \case
    LowInput i _   -> Just i
    LowCount i _ _ -> Just i
    _              -> Nothing

-- | What the C API says about an input array's size.
data SizeCheck
    = Unsized                  -- ^ Nothing, or its length goes with it.
    | ConstantSize SizeExpr Bool -- ^ This many by constants, and whether that's a minimum.
    | SizedBy SizeExpr         -- ^ As many as other arguments say.
    | GivesCount               -- ^ Its length is where a count comes from.
    deriving (Show, Eq)

lower :: SemanticModel -> SResource -> SMethod -> Lowered
lower model res = lowerMapping model . mappingOf model res

lowerMapping :: SemanticModel -> CFunctionMapping -> Lowered
lowerMapping model cm = Lowered (map arg (argMapping cm))
  where
    ps = cSemParams cm
    counts = derivedCounts ps
    index p = elemIndex (paramName p) (map paramName ps)
    countFor i = find (\(d, _, _) -> Just i == index d) counts
    arg = \case
        ThisObject c   -> LowThis c
        PathObject n c -> LowObject n c
        PathId n       -> LowId n
        SemanticArg i
            | Just (_, a, per) <- countFor i, Just ai <- index a, Just pi' <- index per -> LowCount i ai pi'
            | otherwise -> LowInput i (check (ps !! i))
        BufferSize t   -> LowLength t
        BufferPtr s    -> LowOutput s
        ErrorPtr       -> LowError
        UserData       -> LowUserData
        Constant v     -> LowConstant v
    derivedNames = [ paramName d | (d, _, _) <- counts ]
    check p = case sizeOfType (paramType p) of
        Nothing -> Unsized
        Just sz
            | any (`elem` derivedNames) (sizeExprVars sz) -> GivesCount
            | all isConstantName (sizeExprVars sz) ->
                ConstantSize sz (isJust (K.minimumSize model (cFunctionName cm, paramName p)))
            | otherwise -> SizedBy sz

-- | A constant's name: @TOX_PUBLIC_KEY_SIZE@.
isConstantName :: Text -> Bool
isConstantName t = Text.any isUpper t && Text.all (\c -> isUpper c || isDigit c || c == '_') t

-- | A function's path ids (@LowId 1@ on) and inputs in C's order: a file's
-- friend comes before the file. As given if the lowering doesn't name each
-- once.
inCOrder :: Lowered -> [a] -> [a] -> [a]
inCOrder = ordered True

-- | 'inCOrder' without the inputs the binding works out ('LowCount').
takenInCOrder :: Lowered -> [a] -> [a] -> [a]
takenInCOrder = ordered False

ordered :: Bool -> Lowered -> [a] -> [a] -> [a]
ordered withCounts l paths ins
    | length picked == length paths + length kept = picked
    | otherwise                                   = paths ++ kept
  where
    counted = [ i | LowCount i _ _ <- lowArgs l, not withCounts ]
    kept = [ x | (i, x) <- zip [0 ..] ins, i `notElem` counted ]
    picked = concat
        [ case a of
            LowId n | n >= 1, n <= length paths         -> [paths !! (n - 1)]
            LowInput i _ | i < length ins               -> [ins !! i]
            LowCount i _ _ | withCounts, i < length ins -> [ins !! i]
            _                                           -> []
        | a <- lowArgs l ]

-- | The inputs the binding takes, by position.
takenInputs :: Lowered -> [Int]
takenInputs = mapMaybe (\case LowInput i _ -> Just i; _ -> Nothing) . lowArgs

-- | Input @i@'s count, if the binding works it out: its array and per.
countOf :: Lowered -> Int -> Maybe (Int, Int)
countOf l i = case [ (a, p) | LowCount j a p <- lowArgs l, j == i ] of
    c : _ -> Just c
    []    -> Nothing

-- | What C says about input @i@'s size.
checkOf :: Lowered -> Int -> SizeCheck
checkOf l i = case [ c | LowInput j c <- lowArgs l, j == i ] of
    c : _ -> c
    []    -> Unsized
