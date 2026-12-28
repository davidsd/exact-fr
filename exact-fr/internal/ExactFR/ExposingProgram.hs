{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | The auxiliary semidefinite program that looks for an exposing direction d in a space U with the
-- basis u_1, u_2, ...:
--
-- > minimize  s  over alpha and s,  such that  sum_j alpha_j D(u_j) + s 1  is positive semidefinite
-- >                                 and        sum_j alpha_j tr D(u_j) = 1.
--
-- For d = sum_j alpha_j u_j, scaled to tr D(d) = 1, the smallest eigenvalue that D(d) can have at
-- best is -s. So there are three cases, which 'classifyMargin' tells apart in floating point:
--
-- * s < 0: some D(d) is positive definite, and everything that is left can be removed.
-- * s = 0: some D(d) is positive semidefinite with a kernel. It is an exposing direction.
-- * s > 0: U has no exposing direction, and the solution of the dual proves it.
--
-- Each basis vector is scaled by a power of 2 so that its matrix has a Frobenius norm of about 1.
-- The equation for the trace is used to eliminate the alpha_j with the largest trace. So the
-- solver's variables are the other alpha_j and then s. The blocks on which every D(u_j) vanishes
-- only demand s >= 0, and are written as one block of size 1.
module ExactFR.ExposingProgram
  ( ExposingProgram (..)
  , ProgramBlock (..)
  , exposingProgram
  , exposingProgramText
  , coordinatesFrom
  , scaledForm
  , scaleToOne
  , Margin (..)
  , MarginSign (..)
  , classifyMargin
  ) where

import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LazyByteString
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import Data.Vector (Vector)
import Data.Vector qualified as Vector

import ExactFR.DirectionMatrix (DirectionMatrix (..), LinearForm, substitute)
import ExactFR.Propagate (DirectionSpace (..))
import ExactFR.Sdpa (SdpaMatrix, sdpaIdentity, sdpaText)
import ExactFR.Solver (Solution (..))

-- | What a block of the program is.
data ProgramBlock
  = -- | The matrix D(d) in this block of the problem.
    DirectionBlock Int
  | -- | The number -c.d.
    ObjectiveBlock
  | -- | Stands for the blocks in which D(d) vanishes for every d.
    ZeroBlock
  deriving stock (Eq, Show)

data ExposingProgram = MkExposingProgram
  { -- | The dimension of U.
    dimension  :: Int
    -- | For each basis vector, the power of 2 with which it was multiplied.
  , scales     :: Vector Rational
    -- | For each scaled basis vector, the trace of its matrix.
  , traces     :: Vector Rational
    -- | The number of the basis vector whose coefficient is eliminated.
  , eliminated :: Int
    -- | With their sizes.
  , blocks     :: Vector (ProgramBlock, Int)
    -- | For each scaled basis vector, its matrix.
  , matrices   :: Vector SdpaMatrix
  }

-- | 'Nothing' if every matrix in U has trace 0. Then U has no exposing direction, since a positive
-- semidefinite matrix with trace 0 is 0.
exposingProgram :: DirectionMatrix -> DirectionSpace -> Maybe ExposingProgram
exposingProgram matrix space
  | all (== 0) traces = Nothing
  | otherwise = Just MkExposingProgram
      { dimension = space.dimension
      , scales = scales
      , traces = traces
      , eliminated = snd (maximum [ (abs t, j) | (j, t) <- zip [0 ..] (Vector.toList traces) ])
      , blocks = Vector.fromList $
          [ (DirectionBlock b, size) | (b, size) <- present ]
          ++ [ (ObjectiveBlock, 1) | Just _ <- [matrix.objective] ]
          ++ [ (ZeroBlock, 1) | not (null vanishing) ]
      , matrices = Vector.zipWith (\scale -> IntMap.map (Map.map (scale *))) scales unscaled
      }
  where
    -- the entries of each block as forms in the coefficients of the basis, and the number -c.d last
    formsByBlock = map (Map.map (substitute space.basisRows)) (Vector.toList matrix.entries)
    sizesAndForms = zip3 [0 ..] (Vector.toList matrix.blockSizes) formsByBlock
    present = [ (b, size) | (b, size, forms) <- sizesAndForms, size > 0
              , not (all IntMap.null forms) ]
    vanishing = [ b | (b, size, forms) <- sizesAndForms, size > 0, all IntMap.null forms ]
    formsOfProgram =
      [ forms | (_, size, forms) <- sizesAndForms, size > 0, not (all IntMap.null forms) ]
      ++ [ Map.singleton (0, 0) (substitute space.basisRows form)
         | Just form <- [matrix.objective] ]

    byVector = IntMap.fromListWith (IntMap.unionWith Map.union)
      [ (j, IntMap.singleton block (Map.singleton place value))
      | (block, forms) <- zip [0 ..] formsOfProgram
      , (place, form) <- Map.toList forms, (j, value) <- IntMap.toList form ]
    unscaled = Vector.generate space.dimension
      (\j -> IntMap.findWithDefault IntMap.empty j byVector)
    scales = Vector.map scaleToOne unscaled
    traces = Vector.zipWith (\scale m -> scale * traceOf m) scales unscaled
    traceOf m = sum [ value | block <- IntMap.elems m, ((i, j), value) <- Map.toList block, i == j ]

-- | The power of 2 that brings the Frobenius norm of the matrix closest to 1.
scaleToOne :: SdpaMatrix -> Rational
scaleToOne m
  | norm == 0 = 1
  | otherwise = 2 ^^ negate (round (logBase 2 norm) :: Int)
  where
    norm = sqrt $ sum
      [ (if i == j then 1 else 2) * (fromRational value :: Double) ^ (2 :: Int)
      | block <- IntMap.elems m, ((i, j), value) <- Map.toList block ]

-- | A form in the components of d, as one in the coefficients alpha_j of the scaled basis. For many
-- forms, apply it to the space and the program once, as 'substitute' to the rows.
scaledForm :: DirectionSpace -> ExposingProgram -> LinearForm -> LinearForm
scaledForm space program = IntMap.mapWithKey scaled . onSpace
  where
    onSpace = substitute space.basisRows
    scaled j value = value * (program.scales Vector.! j)

-- | The program as SDPA's text, with this many decimal digits.
exposingProgramText :: Int -> ExposingProgram -> LazyByteString.ByteString
exposingProgramText digits program =
  sdpaText digits sizes costs (constant : others ++ [sdpaIdentity sizes])
  where
    sizes = map snd (Vector.toList program.blocks)
    costs = map Builder.char7 (replicate (program.dimension - 1) '0' ++ "1")
    eliminatedTrace = program.traces Vector.! program.eliminated
    eliminatedMatrix = program.matrices Vector.! program.eliminated
    timesEliminated factor = IntMap.map (Map.map (factor *)) eliminatedMatrix
    constant = timesEliminated (-1 / eliminatedTrace)
    others =
      [ IntMap.unionWith (Map.unionWith (+)) (program.matrices Vector.! j)
          (timesEliminated (negate (program.traces Vector.! j) / eliminatedTrace))
      | j <- [0 .. program.dimension - 1], j /= program.eliminated ]

-- | The coefficients alpha_j of the scaled basis, with the eliminated one. 'Nothing' if the
-- solution has another number of variables than the program.
coordinatesFrom :: ExposingProgram -> Solution -> Maybe (Vector Rational)
coordinatesFrom program solution
  | length solution.x /= program.dimension = Nothing
  | otherwise = Just (Vector.generate program.dimension coordinate)
  where
    others = IntMap.fromList (zip (filter (/= program.eliminated) [0 .. program.dimension - 1])
      solution.x)
    coordinate j
      | j == program.eliminated =
          (1 - sum [ (program.traces Vector.! i) * a | (i, a) <- IntMap.toList others ])
            / (program.traces Vector.! j)
      | otherwise = others IntMap.! j

data MarginSign = Positive | Zero | Negative
  deriving stock (Eq, Show)

-- | The solver's s.
data Margin = MkMargin
  { sign  :: MarginSign
  , value :: Double
    -- | The duality gap, or the solver's tolerance if that is larger.
  , gap   :: Double
  }

-- | From the solver's tolerance, as the n of 10^-n. The number s counts as zero up to four times
-- the gap. A feasible side is a bound on the optimum, whatever the gap: a dual value above four
-- times the tolerance is positive, and a primal value below minus that is negative. The sign only
-- decides what is tried next: whatever comes of it is tested exactly.
classifyMargin :: Int -> Solution -> Margin
classifyMargin gapDigits solution = MkMargin { sign = sign, value = s, gap = gap }
  where
    s = fromRational solution.primalObjective
    dualValue = fromRational solution.dualObjective
    tolerance = 10 ** negate (fromIntegral gapDigits)
    gap = max (abs (s - dualValue)) tolerance
    sign
      | solution.dualFeasible && dualValue > 4 * tolerance = Positive
      | solution.primalFeasible && s < -4 * tolerance = Negative
      | s > 4 * gap = Positive
      | s < -4 * gap = Negative
      | otherwise = Zero
