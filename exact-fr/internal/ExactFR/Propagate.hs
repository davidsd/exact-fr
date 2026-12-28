{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | Exact linear equations that every exposing direction d satisfies. They follow from the one fact
-- that Z = W^T D(d) W is positive semidefinite, and cut down the space U in which the solver has to
-- search.
--
-- * If a diagonal entry Z_ii vanishes for every d in U, then so does its row, since
--   Z_ij^2 <= Z_ii Z_jj.
-- * If sum_i w_i Z_ii = 0 for every d in U, with positive weights w_i, then every Z_ii in the sum
--   vanishes for an exposing direction. HiGHS proposes the weights. They are then made exact: with
--   weights that hold only approximately the equations could be false.
--
-- The two rules are applied until they give nothing new. The number -c.d takes part as one more
-- diagonal entry.
--
-- No certificate depends on this. A wrong equation would hide directions, and would show up as a
-- witness that fails.
module ExactFR.Propagate
  ( DirectionSpace (..)
  , allDirections
  , Propagation (..)
  , propagate
  ) where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import System.OsPath (OsPath)

import ExactFR.DirectionMatrix
import ExactFR.LinearAlgebra
import ExactFR.LinearProgram (Weight (..), proposeWeights)
import ExactFR.Spawn (Command)

-- | A space U of directions.
data DirectionSpace = MkDirectionSpace
  { dimension :: Int
    -- | For each component of d, its values on the basis vectors, where they are not zero.
  , basisRows :: Vector (IntMap Rational)
  }

allDirections :: DirectionMatrix -> DirectionSpace
allDirections matrix = MkDirectionSpace
  { dimension = numDirections matrix
  , basisRows = Vector.generate (numDirections matrix) (`IntMap.singleton` 1)
  }

data Propagation = MkPropagation
  { space            :: DirectionSpace
    -- | The dimension after the first rule alone.
  , dimensionBeforeLP :: Maybe Int
    -- | How many diagonal entries vanish by the second rule.
  , numFromLP         :: Int
    -- | How many HiGHS proposed beside them, but without exact positive weights.
  , numRejected       :: Int
    -- | Whether HiGHS ended a linear program without an optimum. Then the second rule stopped
    -- there.
  , withoutOptimum    :: Bool
  }

-- | A diagonal entry: the block and the row.
data Diagonal = InBlock Int Int | OfObjective
  deriving stock (Eq, Ord)

-- | HiGHS writes its files to the folder.
propagate :: Command -> OsPath -> DirectionMatrix -> IO (Either String Propagation)
propagate highs folder matrix = go [] Set.empty MkPropagation
  { space = allDirections matrix, dimensionBeforeLP = Nothing, numFromLP = 0, numRejected = 0
  , withoutOptimum = False }
  where
    diagonal =
      [ (InBlock b i, entryAt matrix b i i)
      | (b, size) <- zip [0 ..] (Vector.toList matrix.blockSizes), i <- [0 .. size - 1] ]
      ++ [ (OfObjective, form) | Just form <- [matrix.objective] ]
    restOfRow = \case
      InBlock b i -> [ entryAt matrix b i j | j <- [0 .. matrix.blockSizes Vector.! b - 1], j /= i ]
      OfObjective -> []

    -- the equations so far, which are independent, and the diagonal entries that vanish by them
    go :: [LinearForm] -> Set Diagonal -> Propagation -> IO (Either String Propagation)
    go equations vanishing before
      | before.space.dimension == 0 = pure (Right before)
      | not (null fromRows') = extended fromRows' before
      | null live = pure (Right beforeLP)
      | otherwise = positiveCombination highs folder before.space.dimension (map snd live) >>= \case
          Nothing -> pure (Right beforeLP { withoutOptimum = True })
          Just combination
            | null new -> pure (Right after)
            | otherwise -> extended new after
            where
              found = [ key | (i, (key, _)) <- zip [0 ..] live
                      , IntSet.member i combination.members ]
              new = independentOf equations [ form | (key, form) <- diagonal, key `elem` found ]
              after = beforeLP
                { numFromLP = before.numFromLP + length found
                , numRejected = before.numRejected + combination.numRejected }
      where
        onSpace = substitute before.space.basisRows
        vanishing' = foldr Set.insert vanishing
          [ key | (key, form) <- diagonal, Set.notMember key vanishing, IntMap.null (onSpace form) ]
        -- There are many of these forms, and after the first round nearly all vanish by the
        -- equations so far. So they are tested modulo the prime only. This can only lose equations,
        -- with a probability of about 1/prime each, and then U stays larger than necessary.
        fromRows' = independentOf equations
          [ form | key <- Set.toList vanishing', form <- restOfRow key
          , isNonzero form ]
        isNonzero = isNonzeroAfterSubstitution matrix.prime before.space.basisRows
        live = [ (key, onSpace form) | (key, form) <- diagonal, Set.notMember key vanishing' ]
        beforeLP = before
          { dimensionBeforeLP = Just (fromMaybe before.space.dimension before.dimensionBeforeLP) }
        extended new stats = case solutionSpace (numDirections matrix) (equations ++ new) of
          Left why -> pure (Left why)
          Right space -> go (equations ++ new) vanishing' stats { space = space }

    -- The new equations that are independent of the old ones and of each other modulo the prime. At
    -- worst this loses one, and U stays larger than necessary.
    independentOf old new = case pivotsModP matrix.prime (length equations) (numDirections matrix)
      (residueEntries matrix.prime equations) of
      Right pivots -> [ equations !! i | i <- pivots.rows, i >= length old ]
      Left _ -> new
      where equations = old ++ new

-- | The vectors with this many components on which the forms vanish.
solutionSpace :: Int -> [LinearForm] -> Either String DirectionSpace
solutionSpace numComponents equations = do
  basis <- orMessage $ nullSpace $ fromRows (length equations) numComponents
    [ [ IntMap.findWithDefault 0 c equation | c <- [0 .. numComponents - 1] ]
    | equation <- equations ]
  pure MkDirectionSpace
    { dimension = basis.numColumns
    , basisRows = Vector.fromList
        [ IntMap.fromList [ (j, value) | (j, value) <- zip [0 ..] row, value /= 0 ]
        | row <- toRows basis ]
    }

data PositiveCombination = MkPositiveCombination
  { -- | The numbers of the forms in it.
    members     :: IntSet.IntSet
    -- | How many more HiGHS proposed.
  , numRejected :: Int
  }

-- | Forms in so many variables of which a combination with positive weights is zero, as many as
-- HiGHS finds. The weights are made exact: they are rounded within the space of all weights for
-- which the combination vanishes. If they are not all positive then, the others are left out, at
-- most twice. 'Nothing' if HiGHS found no optimum.
positiveCombination
  :: Command -> OsPath -> Int -> [LinearForm] -> IO (Maybe PositiveCombination)
positiveCombination highs folder numVariables forms =
  fmap madeExact <$> proposeWeights highs folder (zipWith (\norm -> map (/ norm)) norms rows)
  where
    rows = [ [ fromRational (IntMap.findWithDefault 0 c form) | c <- [0 .. numVariables - 1] ]
           | form <- forms ]
    norms =
      [ if norm == 0 then 1 else norm
      | row <- rows, let norm = sqrt (sum (map (^ (2 :: Int)) row)) ]

    madeExact weights = go (3 :: Int) 0
      [ (i, w.weight / norm) | (i, w, norm) <- zip3 [0 ..] weights norms, w.canBePositive ]
    formAt = (Vector.fromList forms Vector.!)

    -- the forms that are left, with their weights
    go _ numRejected [] = MkPositiveCombination IntSet.empty numRejected
    go 0 numRejected _ = MkPositiveCombination IntSet.empty numRejected
    go tries numRejected proposed = case exactWeights [ (formAt i, w) | (i, w) <- proposed ] of
      Left _ -> MkPositiveCombination IntSet.empty numRejected
      Right candidates
        | Just _ <- find (all (> 0)) candidates ->
            MkPositiveCombination (IntSet.fromList (map fst proposed)) numRejected
        | first : _ <- candidates
        , kept <- [ p | (p, exact) <- zip proposed first, exact > 0, snd p > 1e-6 * largest ]
        , not (null kept), length kept < length proposed ->
            go (tries - 1) (numRejected + length proposed - length kept) kept
        | otherwise -> MkPositiveCombination IntSet.empty (numRejected + length proposed)
      where largest = maximum (1e-300 : map (abs . snd) proposed)

    -- Weights near the given ones for which the combination vanishes exactly, one list for each of
    -- three precisions; none if only zero weights do it.
    exactWeights :: [(LinearForm, Double)] -> Either LinearAlgebraError [[Rational]]
    exactWeights proposed = do
      let size = length proposed
          -- the columns are the forms, so the null space consists of the weights
          matrix = fromRows numVariables size
            [ [ IntMap.findWithDefault 0 c form | (form, _) <- proposed ]
            | c <- [0 .. numVariables - 1] ]
      basis <- nullSpace matrix
      (_, pivots) <- reducedRowEchelon matrix
      let basisOfWeights = toRows basis
          pivotSet = IntSet.fromList pivots
          largest = maximum (1e-300 : map (abs . snd) proposed)
          -- the basis is the identity on the rows without a pivot: the coordinates are the weights
          -- there
          coordinates = [ w / largest | (i, (_, w)) <- zip [0 ..] proposed
                        , IntSet.notMember i pivotSet ]
          rounded bits c = toRational (fromInteger
            (round (c * 2 ^^ bits)) :: Double) / 2 ^^ (bits :: Int)
      pure
        [ [ sum (zipWith (*) row (map (rounded bits) coordinates)) | row <- basisOfWeights ]
        | basis.numColumns > 0, length coordinates == basis.numColumns, bits <- [20, 40, 80] ]
