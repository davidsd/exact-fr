{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | The steps of a reduction: taking one, and testing and repeating those of a certificate.
--
-- 'replay' uses only the directions of the exposing steps, and computes the rest again on the given
-- problem, which can be another one than that of the certificate. 'replayStated' computes nothing
-- again: it tests the steps as they are stated, for a certificate about its own problem.
module ExactFR.Replay
  ( -- * Taking a step
    tryExposingStep
  , ExposedStep (..)
  , objectiveAlong
  , afterStep
  , Rejection (..)
    -- * The steps so far
  , ReduceResult (..)
  , beforeFirstStep
  , withStep
    -- * The steps of a certificate
  , ReplayResult (..)
  , StepReport (..)
  , noDualSolution
  , replay
  , replayStated
  , subspacesAfter
  ) where

import Control.Exception (Exception (..))
import Control.Monad (foldM, forM_, unless, when)
import Data.Bifunctor (first)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Vector (Vector)
import Data.Vector qualified as Vector

import ExactFR.DirectionMatrix (commonKernels, defaultPrime, primes, residueEntries, vanishesOn)
import ExactFR.LinearAlgebra
import ExactFR.Restrict
import ExactFR.Sparse
import ExactFR.Types hiding (Certificate (..))

-- | Why a step cannot be taken.
data Rejection
  = -- | In this block, the matrix of the direction is not positive semidefinite.
    NotSemidefiniteIn Int PsdRejection
  | NothingRemoved
  | -- | c.d > 0.
    ObjectiveIncreases Rational
  | -- | There is nothing for a quotient step to set aside.
    NoCommonNullVector
  | -- | The common null vectors could not be computed.
    QuotientFailed String
  | -- | In this block.
    LinearAlgebraFailed Int LinearAlgebraError
  | -- | The step before has c.d < 0: the dual has no solution, and no step may follow.
    AfterTheEnd
  deriving stock (Eq, Show)

instance Exception Rejection where
  displayException = \case
    NotSemidefiniteIn b why ->
      "the direction's matrix is not positive semidefinite in block " <> show b <> ": "
        <> case why of
        NegativePivot row -> "negative pivot in row " <> show row
        ZeroDiagonalNonzeroRow row column ->
          "zero on the diagonal in row " <> show row <> ", but not in column " <> show column
    NothingRemoved -> "it removes nothing"
    ObjectiveIncreases change -> "c.d > 0 (" <> show (fromRational change :: Double) <> ")"
    NoCommonNullVector -> "there is no common null vector"
    QuotientFailed why -> why
    LinearAlgebraFailed b e -> "block " <> show b <> ": " <> displayException e
    AfterTheEnd -> "the step before has c.d < 0, so the dual has no solution"

-- | An exposing step, and what it does.
data ExposedStep = MkExposedStep
  { step            :: Step
  , keptSubspace    :: Subspace
  , numRemoved      :: Int
    -- | c.d.
  , objectiveChange :: Rational
  }

-- | Take the exposing step with this direction from the subspace W, if it is one: W^T D(d) W is
-- positive semidefinite, c.d <= 0, and something is removed.
tryExposingStep :: Problem -> Subspace -> Direction -> Either Rejection ExposedStep
tryExposingStep problem subspace direction = do
  let change = objectiveAlong problem direction
  when (change > 0) $ Left (ObjectiveIncreases change)
  kernels <- Vector.fromList <$> mapM kernelIn
    (zip3 [0 ..] (Vector.toList problem.blocks) (Vector.toList subspace))
  let step = Expose direction kernels
      kept = afterStep step subspace
      numRemoved = totalDimension subspace - totalDimension kept
  when (numRemoved == 0 && change == 0) $ Left NothingRemoved
  pure MkExposedStep
    { step = step, keptSubspace = kept, numRemoved = numRemoved, objectiveChange = change }
  where
    kernelIn (b, block, w)
      | size == 0 = Right Nothing
      | otherwise = do
          z <- first (LinearAlgebraFailed b) (restrictedDirection block w direction)
          first (LinearAlgebraFailed b) (testPositiveSemidefinite z) >>= \case
            PositiveDefinite -> Right (Just (MkKernel [0 .. size - 1] (noColumns size)))
            PositiveSemidefinite pivots basis ->
              Right (Just (MkKernel pivots (fromDense size (size - length pivots) basis)))
            NotSemidefinite why -> Left (NotSemidefiniteIn b why)
      where size = w.numColumns

-- | c.d
objectiveAlong :: Problem -> Direction -> Rational
objectiveAlong problem direction = sum (IntMap.intersectionWith (*) problem.objective direction)

-- | What is kept after the step: W K for an exposing step, and W without the deleted columns for a
-- quotient step.
afterStep :: Step -> Subspace -> Subspace
afterStep = \case
  Expose _ kernels -> Vector.zipWith (\kernel w -> maybe w (multiplySparse w . (.basis)) kernel)
    kernels
  Quotient commons -> Vector.zipWith (\common w -> maybe w (deleteColumns w . (.deletedColumns))
    common) commons
  where
    deleteColumns w deleted =
      let deletedSet = IntSet.fromList deleted
      in selectColumns (filter (`IntSet.notMember` deletedSet) [0 .. w.numColumns - 1]) w

-- | What is set aside after the step, from what was before it: W R' is added for the common null
-- vectors R'. The second argument is W before the step.
setAsideAfter :: Step -> Subspace -> Subspace -> Subspace
setAsideAfter = \case
  Expose _ _ -> \_ setAside -> setAside
  Quotient commons -> Vector.zipWith3
    (\common w r -> maybe r (concatColumns r . multiplySparse w . (.basis)) common) commons

-- | What is kept after each step, by the kernels that the steps state.
subspacesAfter :: Subspace -> [Step] -> [Subspace]
subspacesAfter start = drop 1 . scanl (flip afterStep) start

-- | The steps of a reduction, and what they leave.
data ReduceResult = MkReduceResult
  { steps        :: [Step]
  , keptSubspace :: Subspace
  , setAside     :: Subspace
  , end          :: End
  }

-- | A reduction from this subspace that has not made a step.
beforeFirstStep :: Subspace -> ReduceResult
beforeFirstStep start = MkReduceResult
  { steps = [], keptSubspace = start, setAside = Vector.map (noColumns . (.numRows)) start
  , end = Unfinished }

-- | The reduction with one step more.
withStep :: Step -> ReduceResult -> ReduceResult
withStep step before = before
  { steps = before.steps ++ [step]
  , keptSubspace = afterStep step before.keptSubspace
  , setAside = setAsideAfter step before.keptSubspace before.setAside }

data ReplayResult = MkReplayResult
  { -- | The steps taken and what they leave. The end is 'DualInfeasible' if the last one has
    -- c.d < 0, and 'Unfinished' otherwise.
    taken   :: ReduceResult
    -- | One for each step.
  , reports :: [StepReport]
    -- | Why the next step could not be taken, if there is one.
  , stopped :: Maybe Rejection
  }

data StepReport = MkStepReport
  { numRemoved      :: Int
  , keptAfter       :: Subspace
    -- | c.d.
  , objectiveChange :: Rational
    -- | Whether the direction was changed to one that exposes on this problem ('correctDirection').
  , corrected       :: Bool
  }

-- | Whether the last step has c.d < 0, so that the dual has no solution.
noDualSolution :: ReplayResult -> Bool
noDualSolution result = result.taken.end == DualInfeasible

beforeSteps :: Subspace -> ReplayResult
beforeSteps start =
  MkReplayResult { taken = beforeFirstStep start, reports = [], stopped = Nothing }

-- | A step that was found to be one.
data TestedStep = MkTestedStep
  { step            :: Step
    -- | c.d, which is 0 for a quotient step.
  , objectiveChange :: Rational
    -- | Whether the direction was changed ('correctDirection').
  , corrected       :: Bool
  }

-- | The result with one step more.
withTestedStep :: TestedStep -> ReplayResult -> ReplayResult
withTestedStep tested before = MkReplayResult
  { taken = if tested.objectiveChange < 0 then after { end = DualInfeasible } else after
  , reports = before.reports ++ [report]
  , stopped = Nothing }
  where
    after = withStep tested.step before.taken
    report = MkStepReport
      { numRemoved = totalDimension before.taken.keptSubspace - totalDimension after.keptSubspace
      , keptAfter = after.keptSubspace, objectiveChange = tested.objectiveChange
      , corrected = tested.corrected }

-- | Take the steps in order from this subspace, as far as it goes. The kernels are computed on this
-- problem. A quotient step sets aside all common null vectors that there are here.
replay :: Problem -> Subspace -> [Step] -> ReplayResult
replay problem start = go (beforeSteps start)
  where
    go before [] = before
    go before (step : rest)
      | noDualSolution before = before { stopped = Just AfterTheEnd }
      | otherwise = case again before.taken.keptSubspace step of
          Left why -> before { stopped = Just why }
          Right tested -> go (withTestedStep tested before) rest

    again kept = \case
      Quotient _ -> do
        step <- quotientStep kept
        pure MkTestedStep { step = step, objectiveChange = 0, corrected = False }
      Expose direction kernels -> case tryExposingStep problem kept direction of
        Right exposed -> Right MkTestedStep
          { step = exposed.step, objectiveChange = exposed.objectiveChange, corrected = False }
        Left why -> case correctDirection problem kept direction kernels of
          Right found | Right exposed <- tryExposingStep problem kept found -> Right MkTestedStep
            { step = exposed.step, objectiveChange = exposed.objectiveChange, corrected = True }
          _ -> Left why

    quotientStep kept = do
      restricted <- first (QuotientFailed . displayException) (restrict problem kept)
      commons <- first QuotientFailed (commonKernels primes restricted)
      when (all isNothing commons) $ Left NoCommonNullVector
      pure (Quotient commons)

-- | Test these steps as they are stated, from this subspace. A quotient step may take any of the
-- common null vectors, and delete any columns of W on whose rows they are the identity. 'Left': the
-- first step that is false, and why.
replayStated :: Problem -> Subspace -> [Step] -> Either String ReplayResult
replayStated problem start steps = foldM next (beforeSteps start) (zip [1 :: Int ..] steps)
  where
    next before (n, step) = first (("step " ++ show n ++ ": ") ++) $ do
      when (noDualSolution before) $ Left "no step may follow one with c.d < 0"
      change <- testStep before.taken.keptSubspace step
      let tested = MkTestedStep { step = step, objectiveChange = change, corrected = False }
      pure (withTestedStep tested before)

    -- c.d of the step, if it is one
    testStep subspace = \case
      Expose direction kernels -> do
        let change = objectiveAlong problem direction
        when (change > 0) $ Left "c.d > 0"
        inBlocks (Vector.zip3 problem.blocks subspace kernels) (testKernel direction)
        when (change == 0 && all (all (null . (.pivotRows))) kernels) $ Left "it removes nothing"
        pure change
      Quotient commons -> do
        restricted <- orMessage (restrict problem subspace)
        inBlocks (Vector.zip restricted.blocks commons)
          (\(block, common) -> forM_ common (testCommon block))
        pure 0

    inBlocks :: Vector a -> (a -> Either String ()) -> Either String ()
    inBlocks blocks test = forM_ (zip [0 :: Int ..] (Vector.toList blocks)) $ \(b, block) ->
      first (("block " ++ show b ++ ": ") ++) (test block)

    -- Z K = 0, K is the identity on the rows that are no pivots, and Z is positive definite on the
    -- pivots. Then Z is positive semidefinite, and the columns of K are a basis of its kernel.
    testKernel _ (_, w, Nothing) = unless (w.numColumns == 0) $ Left "no kernel is stated"
    testKernel direction (block, w, Just kernel) = do
      let size = w.numColumns
          pivotSet = IntSet.fromList kernel.pivotRows
          onPivots :: [a] -> [a]
          onPivots xs = [ x | (i, x) <- zip [0 ..] xs, IntSet.member i pivotSet ]
          numPivots = length kernel.pivotRows
      unless (kernel.basis.numRows == size && increasingBelow size kernel.pivotRows) $
        Left "the kernel does not fit the rows that are left"
      unless (isIdentityOn (filter (`IntSet.notMember` pivotSet) [0 .. size - 1]) kernel.basis) $
        Left "the basis of the kernel is not the identity on the rows that are no pivots"
      z <- orMessage (restrictedDirection block w direction)
      product' <- orMessage (multiply z (toDense kernel.basis))
      unless (all (all (== 0)) (toRows product')) $
        Left "the stated kernel is not in the kernel of the direction's matrix"
      definite <- if numPivots == 0 then Right True else orMessage $
        positiveDefinite (fromRows numPivots numPivots (map onPivots (onPivots (toRows z))))
      unless definite $ Left "the direction's matrix is not positive definite on the pivots"

    testCommon block common = do
      unless (common.basis.numRows == block.size && not (null common.deletedColumns)
              && increasingBelow block.size common.deletedColumns) $
        Left "the common vectors do not fit the rows that are left"
      unless (isIdentityOn common.deletedColumns common.basis) $
        Left "the common vectors are not the identity on the rows of the deleted columns"
      unless (all (vanishesOn common.basis) (blockMatrices block)) $
        Left "a matrix does not vanish on the common vectors"

    increasingBelow size rows =
      and (zipWith (<) rows (drop 1 rows)) && all (\row -> 0 <= row && row < size) rows
    isIdentityOn rows basis = basis.numColumns == length rows && and
      [ IntMap.lookup row basis.entries == Just (IntMap.singleton column 1)
      | (column, row) <- zip [0 ..] rows ]

-- | Correct a direction that does not expose on this problem although the kernel of its step may
-- still be right: two problems of a family can eliminate different variables and yet reduce to the
-- same subspace. The corrected direction d' has W^T D(d') W K = 0 for the stated kernels K, and
-- differs from d in as few variables as there are independent equations. It may still not expose.
correctDirection
  :: Problem -> Subspace -> Direction -> Vector (Maybe Kernel) -> Either String Direction
correctDirection problem subspace direction kernels = do
  restricted <- orMessage (restrict problem subspace)
  let equations = Vector.fromList $ concat
        [ equationsIn block kernel
        | (block, Just kernel) <- zip (Vector.toList restricted.blocks) (Vector.toList kernels)
        , kernel.basis.numColumns > 0 ]
      rightHandSide = Vector.map (negate . sum . IntMap.intersectionWith (*) direction) equations
  when (all (== 0) rightHandSide) $ Left "nothing to correct"
  pivots <- orMessage $ pivotsModP defaultPrime (Vector.length equations) (numVariables problem)
    (residueEntries defaultPrime (Vector.toList equations))
  let rank = length pivots.rows
      coefficients = fromRows rank rank
        [ [ IntMap.findWithDefault 0 k (equations Vector.! i) | k <- pivots.columns ]
        | i <- pivots.rows ]
  solution <- orMessage (solve coefficients (fromRows rank 1 [ [rightHandSide Vector.! i]
    | i <- pivots.rows ]))
  case solution of
    Nothing -> Left "a matrix is singular that is invertible modulo a prime"
    Just change -> Right $ IntMap.filter (/= 0) $
      IntMap.unionWith (+) direction (IntMap.fromList (zip pivots.columns (concat (toRows change))))
  where
    -- the entries of W^T F_k W K, collected into one equation in the d_k for each row and column
    equationsIn block kernel = Map.elems $ Map.fromListWith (IntMap.unionWith (+))
      [ ((row, column), IntMap.singleton k (entry.value * z))
      | (k, entries) <- IntMap.toList block.variableMatrices
      , entry <- entries
      , (row, inner) <- (entry.row, entry.column) : [ (entry.column, entry.row)
                                                    | entry.row /= entry.column ]
      , (column, z) <- maybe [] IntMap.toList (IntMap.lookup inner kernel.basis.entries) ]
