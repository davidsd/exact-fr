{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | Steps of other problems, tried at the start of a reduction.
--
-- If the blocks of this problem contain those of another one, on variables that satisfy the same
-- equations, then a direction that exposes there can expose here too, and the reduction of the
-- smaller problem is much cheaper. Only the directions are taken over. Their variables are found
-- here by name ('directionHere'). The kernels are computed again, and each direction has to pass
-- the exact test on this problem.
--
-- If this problem has variables that the others lack, a direction that does not expose here is
-- completed with components along these variables ("ExactFR.CompleteDirection").
module ExactFR.OtherProblems
  ( OtherReduction (..)
  , shiftIndices
  , variablesWithoutCounterpart
  , CompletedDirection (..)
  , DirectionCompleter
  , takeStepsOfOthers
  ) where

import Control.Exception (displayException)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Vector qualified as Vector

import ExactFR.Replay
  (ExposedStep (..), ReduceResult (..), beforeFirstStep, tryExposingStep, withStep)
import ExactFR.Types hiding (Certificate (..))

-- | The reduction of another problem.
data OtherReduction = MkOtherReduction
  { -- | For the log.
    name        :: String
    -- | Is added to the two indices in the names of the variables ('shiftIndices').
  , offset      :: Int
  , problem     :: Problem
  , steps       :: [Step]
  }

-- | Add the offset to the indices s and t in a name of the form @M[a; m; n; s t]@. The name
-- @M[a; m; n]@ stands for s = t = 0. (So a problem that is a direct sum of others names the
-- variables of its parts.) 'Nothing' for another name, unless the offset is 0: then every name
-- stays as it is.
shiftIndices :: Int -> ByteString -> Maybe ByteString
shiftIndices 0 name = Just name
shiftIndices offset name = do
  inner <- Char8.stripSuffix "]" =<< Char8.stripPrefix "M[" name
  case Char8.split ';' inner of
    [a, m, n] -> Just (shifted [a, m, n] 0 0)
    [a, m, n, indices] | [s, t] <- wholeNumbers indices -> Just (shifted [a, m, n] s t)
    _ -> Nothing
  where
    wholeNumbers text = [ value | word <- Char8.words text
                        , Just (value, _) <- [Char8.readInt word] ]
    shifted start s t = "M[" <> Char8.intercalate ";" (start ++ [indices | indices /= " 0 0"])
      <> "]"
      where indices = Char8.pack (" " ++ show (s + offset) ++ " " ++ show (t + offset))

-- | The variables of the other problem that this one has too: their numbers there and here.
counterparts :: Problem -> OtherReduction -> IntMap Int
counterparts here other = IntMap.fromList
  [ (k, numberHere)
  | (k, name) <- zip [0 ..] (Vector.toList other.problem.variableNames)
  , Just numberHere <- [shiftIndices other.offset name >>= (`Map.lookup` here.variableIndex)] ]

-- | The variables of this problem that none of the others has, increasing.
variablesWithoutCounterpart :: Problem -> [OtherReduction] -> [Int]
variablesWithoutCounterpart here others =
  filter (`IntSet.notMember` known) [0 .. numVariables here - 1]
  where known = IntSet.fromList (concatMap (IntMap.elems . counterparts here) others)

-- ------------------------------------------------------------ directions

-- | A direction of the other problem in the variables of this one. 'Left': a variable has no
-- counterpart, and what the others say of it does not help.
--
-- Two problems can have the same matrix and yet eliminate different variables. A variable x_k that
-- is missing here is then a combination c_0 + sum_j c_kj x_j of the variables here. It is read off
-- from an entry of a block that both problems have, by the names of the block and the labels of the
-- rows, if the entry is a multiple of x_k alone in the other problem. The direction here must then
-- satisfy sum_j c_kj d'_j = d_k. That is solved for the components along the variables without a
-- counterpart. As with every direction from elsewhere, the exact test decides.
directionHere :: Problem -> OtherReduction -> Direction -> Either String Direction
directionHere here other
  | null missing = Right . byName
  | otherwise = \direction -> case throughEntries direction of
      Right found -> Right found
      Left why -> case filter (`IntMap.member` direction) missing of
        [] -> Right (byName direction)
        k : _ -> Left ("variable " ++ nameOf k ++ " has no counterpart here" ++ why)
  where
    there = other.problem
    numberHere = counterparts here other
    missing = filter (`IntMap.notMember` numberHere) [0 .. numVariables there - 1]
    nameOf k = Char8.unpack (there.variableNames Vector.! k)
    byName direction = IntMap.fromListWith (+)
      [ (k', d) | (k, d) <- IntMap.toList direction, Just k' <- [IntMap.lookup k numberHere] ]

    throughEntries direction
      | other.offset /= 0 = Left "" -- the blocks have other names here
      | otherwise = do
          forms <- formsOfMissing
          let known = IntSet.fromList (IntMap.elems numberHere)
              named = byName direction
              equations =
                [ ( IntMap.withoutKeys form known
                  , IntMap.findWithDefault 0 k direction
                    - sum (IntMap.intersectionWith (*) (IntMap.restrictKeys form known) named) )
                | (k, form) <- forms ]
          case solveSparse equations of
            Just others -> Right (IntMap.filter (/= 0) (IntMap.union named others))
            Nothing -> Left ", and its component cannot be given by other variables"
    -- each missing variable as a linear form in the variables here (without the constant)
    formsOfMissing = traverse formOf missing
    formOf k = case IntMap.lookup k foundForms of
      Just form -> Right (k, form)
      Nothing -> Left (", and no entry that both problems have is a multiple of " ++ nameOf k
        ++ " alone")
    foundForms = IntMap.fromList $ concat
      [ formsFromBlock (IntSet.fromList missing) blockThere blockHere
      | blockThere <- Vector.toList there.blocks
      , Just blockHere <- [Map.lookup blockThere.name blocksHere] ]
    blocksHere = Map.fromList [ (block.name, block) | block <- Vector.toList here.blocks ]

-- | For the variables of this set that some entry of the first block is a multiple of: the same
-- entry of the second block, divided by this multiple, as a linear form.
formsFromBlock :: IntSet.IntSet -> Block -> Block -> [(Int, IntMap Rational)]
formsFromBlock wanted there here =
  [ (k, IntMap.map (/ factor) (Map.findWithDefault IntMap.empty placeHere formsHere))
  | (k, factor, placeHere) <- entries ]
  where
    places = Map.fromList
      [ ((entry.row, entry.column), ())
      | matrix <- IntMap.elems (IntMap.restrictKeys there.variableMatrices wanted)
      , entry <- Vector.toList matrix ]
    entries =
      [ (k, factor, (min row column, max row column))
      | ((i, j), form) <- Map.toList (entriesAt places there)
      , [(k, factor)] <- [IntMap.toList form], IntSet.member k wanted
      , Just row <- [rowHere i], Just column <- [rowHere j] ]
    formsHere = entriesAt (Map.fromList [ (place, ()) | (_, _, place) <- entries ]) here
    numberOfLabel = Map.fromList (zip (Vector.toList here.labels) [0 ..])
    rowHere i = Map.lookup (there.labels Vector.! i) numberOfLabel

-- | The entries of sum_k x_k F_k at these places, as linear forms in x.
entriesAt :: Map (Int, Int) () -> Block -> Map (Int, Int) (IntMap Rational)
entriesAt places block = Map.fromListWith IntMap.union
  [ ((entry.row, entry.column), IntMap.singleton k entry.value)
  | (k, matrix) <- IntMap.toList block.variableMatrices, entry <- Vector.toList matrix
  , Map.member (entry.row, entry.column) places ]

-- | One solution of a few sparse equations, form and right-hand side, with 0 for what they leave
-- open. 'Nothing' if there is none.
solveSparse :: [(IntMap Rational, Rational)] -> Maybe (IntMap Rational)
solveSparse = go IntMap.empty
  where
    -- the equations so far, solved for the unknown that is their key, which is in no other of them
    go solved [] = Just (IntMap.map snd solved)
    go solved (equation : rest) = case IntMap.lookupMin form of
      Nothing | side == 0 -> go solved rest
              | otherwise -> Nothing
      Just (unknown, factor) ->
        let new = (IntMap.map (/ factor) form, side / factor)
        in go (IntMap.insert unknown new (IntMap.map (eliminate unknown new) solved)) rest
      where (form, side) = IntMap.foldlWithKey'
              (\e unknown by -> eliminate unknown by e) equation solved
    eliminate unknown (formOfUnknown, sideOfUnknown) (form, side) =
      case IntMap.lookup unknown form of
      Nothing -> (form, side)
      Just factor ->
        ( IntMap.filter (/= 0) (IntMap.unionWith (+) form
          (IntMap.map (negate . (factor *)) formOfUnknown))
        , side - factor * sideOfUnknown )

-- ------------------------------------------------------------ the steps

data CompletedDirection = MkCompletedDirection
  { direction :: Direction
    -- | The factor of the given direction in it.
  , factor    :: Rational
  }

-- | Complete a direction for the step with this number from this subspace. 'Left': why it failed.
type DirectionCompleter = Int -> Subspace -> Direction -> IO (Either String CompletedDirection)

-- | What happened to the steps of one of the other problems.
data Counts = MkCounts
  { taken     :: Int
  , completed :: Int
  , dropped   :: Int
  }

-- | Try the exposing steps of the other problems in order, from this subspace. Each step that
-- exposes here is taken; the first one with c.d < 0 ends everything.
--
-- Without a completer, the first direction that does not expose ends the steps of its problem. With
-- one, it is completed. If the completed direction has the factor 0, it says nothing about the
-- given one, which is tried again after it, up to 8 times. A direction that cannot be completed is
-- dropped, and two such directions in a row end the steps of their problem. So does a quotient
-- step.
--
-- The steps so far are saved after each one (but not after one with c.d < 0, which ends the
-- reduction), since a completion solves a semidefinite program. The end of the result is
-- 'Unfinished', or 'DualInfeasible' after a step with c.d < 0.
takeStepsOfOthers
  :: Maybe DirectionCompleter
  -> (String -> IO ()) -- ^ the log
  -> (ReduceResult -> IO ()) -- ^ saves the steps
  -> Problem -> Subspace -> [OtherReduction] -> IO ReduceResult
takeStepsOfOthers completer logLine save here = go . beforeFirstStep
  where
    go progress [] = pure progress
    go progress (other : rest) = do
      after <- stepsOf other progress
      if after.end == DualInfeasible then pure after else go after rest

    stepsOf other = tryStep (zip [1 :: Int ..] other.steps) (MkCounts 0 0 0) False 0
      where
        translate = directionHere here other
        say what = logLine ("steps of " ++ other.name ++ what)

        -- whether the step before was dropped, and how often this one was completed with the factor
        -- 0
        tryStep [] counts _ _ progress = ended counts "end of its steps" progress
        tryStep remaining@((n, step) : more) counts droppedBefore numWithout progress = case step of
          Quotient _ -> stop "a quotient step, which is not taken over"
          Expose theirs _ -> case translate theirs of
            Left why -> stop why
            Right direction -> case tryExposingStep here progress.keptSubspace direction of
              Right exposed -> takeStep exposed counts { taken = counts.taken + 1 } $
                tryStep more counts { taken = counts.taken + 1 } False 0
              Left why -> maybe (stop ("does not expose here: " ++ displayException why))
                (complete direction why) completer
          where
            stop why = ended counts ("stopped at step " ++ show n ++ " (" ++ why ++ ")") progress
            stepName = " step " ++ show n

            takeStep exposed countsAfter next
              | exposed.objectiveChange < 0 = ended countsAfter
                  ("c.d < 0 at step " ++ show n ++ ", so the dual has no solution")
                  after { end = DualInfeasible }
              | otherwise = save after >> next after
              where after = withStep exposed.step progress

            complete direction why completeWith = do
              say (stepName ++ " does not expose here (" ++ take 200 (displayException why)
                   ++ "); completing it with the variables that the other problems lack")
              result <- completeWith (length progress.steps + 1) progress.keptSubspace direction
              case result of
                Left whyNot -> dropStep whyNot
                Right found -> case tryExposingStep here progress.keptSubspace found.direction of
                  Left _ -> dropStep "the completed direction does not expose here"
                  Right exposed -> do
                    say (stepName ++ " completed (factor "
                      ++ show (fromRational found.factor :: Double)
                         ++ "), removed " ++ show exposed.numRemoved ++ ", rows left "
                         ++ show (totalDimension exposed.keptSubspace))
                    let after = counts
                          { taken = counts.taken + 1, completed = counts.completed + 1 }
                    takeStep exposed after $
                      if found.factor == 0 && numWithout + 1 < 8
                        then tryStep remaining after droppedBefore (numWithout + 1)
                        else tryStep more after False (0 :: Int)
            dropStep why = do
              say (stepName ++ " dropped: " ++ why)
              let after = counts { dropped = counts.dropped + 1 }
              if droppedBefore
                then ended after ("stopped at step " ++ show n
                       ++ " (two directions in a row neither expose nor can be completed)") progress
                else tryStep more after True 0 progress

        ended counts how progress = do
          say (": " ++ show counts.taken ++ " steps taken (" ++ show counts.completed
            ++ " completed), "
               ++ show counts.dropped ++ " dropped, " ++ how ++ ", rows "
                 ++ show (totalDimension progress.keptSubspace))
          pure progress
