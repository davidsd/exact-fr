{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | Completing the direction of another problem with the variables that the other problem lacks.
--
-- The direction d exposes on the blocks that it comes from, but D(d) can fail to be positive
-- semidefinite on blocks that only this problem has. An exposing direction is then looked for among
--
-- > t d + sum_j d_j e_j,  with j over the variables that the other problems lack.
--
-- That is one step of a reduction, of a problem with the variable t in place of d and these
-- variables: the same blocks and the matrices D(d) and F_j. So the reducer makes it. No common null
-- vectors are set aside, since the matrices of this problem are only some of those of the original
-- one.
module ExactFR.CompleteDirection
  ( completeDirection
  ) where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import Data.Vector qualified as Vector
import System.OsPath (OsPath)

import ExactFR.OtherProblems (CompletedDirection (..))
import ExactFR.Reduce
import ExactFR.Replay (objectiveAlong)
import ExactFR.Restrict (directionEntries)
import ExactFR.Types

-- | Complete a direction on this subspace with these variables, in this folder. 'Left': why no
-- exposing direction was found. What is found must still pass the exact test on the original
-- problem.
completeDirection
  :: ReduceSettings -> Problem -> [Int] -> OsPath -> Subspace -> Direction
  -> IO (Either String CompletedDirection)
completeDirection settings problem variables folder subspace direction = do
  result <- reduceFrom oneStep (completionProblem problem variables direction)
    (beforeFirstStep subspace)
  pure $ case result.steps of
    [Expose found _] ->
      let factor = IntMap.findWithDefault 0 0 found
          others = IntMap.fromList
            [ (k, d) | (i, k) <- numbered variables, Just d <- [IntMap.lookup i found] ]
      in Right MkCompletedDirection
        { direction = IntMap.filter (/= 0) (IntMap.unionWith (+) (IntMap.map (* factor) direction)
          others)
        , factor = factor }
    _ -> Left ("no exposing direction was found (" ++ showEnd result.end ++ ")")
  where
    oneStep = settings
      { workFolder = folder, maxSteps = Just 1, prediction = Nothing, saveProgress = \_ -> pure ()
      , quotientSteps = False, logLine = settings.logLine . ("  completion: " ++) }

-- | The variables of the completion problem beside t, which has the number 0.
numbered :: [Int] -> [(Int, Int)]
numbered = zip [1 ..]

completionProblem :: Problem -> [Int] -> Direction -> Problem
completionProblem problem variables direction = problem
  { variableNames = Vector.fromList names
  , variableIndex = Map.fromList (zip names [0 ..])
  , objective = IntMap.filter (/= 0) $
      withFirst (Just (objectiveAlong problem direction)) problem.objective
  , blocks = Vector.map completionBlock problem.blocks
  , symmetryLines = []
  , hash = "completion-of-" <> problem.hash
  }
  where
    names = "the given direction" : map (problem.variableNames Vector.!) variables
    completionBlock block = block
      { variableMatrices = withFirst
          (case directionEntries block direction of
             [] -> Nothing
             entries -> Just (Vector.fromList entries))
          block.variableMatrices }
    -- the value for t, and those of the variables
    withFirst :: Maybe a -> IntMap a -> IntMap a
    withFirst ofDirection byVariable = IntMap.fromList $
      [ (0, value) | Just value <- [ofDirection] ]
      ++ [ (i, value) | (i, k) <- numbered variables, Just value <- [IntMap.lookup k byVariable] ]
