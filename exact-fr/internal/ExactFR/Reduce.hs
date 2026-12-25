{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | The reduction, step by step. (The interface of the library is the function @reduce@ of
-- "ExactFR".)
--
-- The program is: minimize c_0 + sum_k c_k x_k such that F_0 + sum_k x_k F_k is positive
-- semidefinite. Its dual asks for a positive semidefinite Y with <F_k, Y> = c_k for every k. The
-- columns of W are, block by block, a basis of a subspace to which the dual can be restricted: Y =
-- W Y' W^T.
--
-- /Why a step may remove something./ Let d be a direction such that Z = W^T D(d) W is positive
-- semidefinite, for D(d) = sum_k d_k F_k, and c.d <= 0. For a solution Y = W Y' W^T of the dual,
-- <Z, Y'> = sum_k d_k <F_k, Y> = c.d <= 0. But <Z, Y'> >= 0, since both are positive semidefinite.
-- So <Z, Y'> = 0, hence Z Y' = 0, and the range of Y' is in the kernel of Z: W can be replaced by W
-- K, where the columns of K are a basis of this kernel. If c.d < 0 this is a contradiction, and the
-- dual has no solution. Such a d is called an exposing direction. In the auxiliary programs the
-- number -c.d is one more block of size 1.
--
-- /When it ends./ Positive definite Y_b and y0 > 0 with sum_b <W^T F_{k,b} W, Y_b> = y0 c_k for
-- every k show that there is no further exposing direction ("ExactFR.Witness").
--
-- One step goes as follows:
--
-- 1. Restrict the matrices to W. If they have common null vectors, set these aside
--    ('quotientStep'). That is all of this step.
-- 2. Find independent variables among them ('prepareSearch').
-- 3. Cut down the directions by exact linear equations ("ExactFR.Propagate"), to a space U.
-- 4. Solve the auxiliary program in U ("ExactFR.ExposingProgram"), whose optimum s tells whether
--    there is an exposing direction ('attempt').
-- 5. If there seems to be one, make rational directions from the solution, and take the first one
--    that passes the exact test. If there seems to be none, solve in the space of all directions,
--    and make a witness from that solution.
-- 6. If nothing passes, go to the next precision, and after the last one give up. If the solver
--    did not work at any precision, nothing is known about the problem, and the run ends with an
--    exception ('reasonUnlessBroken').
--
-- With a predicted subspace, steps 3 and 4 first look only for directions that vanish on it
-- ("ExactFR.Prediction").
--
-- A solve that led to nothing is recorded in its folder ("ExactFR.FailureMarker"), and not
-- repeated.
module ExactFR.Reduce
  ( ReduceSettings (..)
  , defaultPrecisions
  , ReduceResult (..)
  , reduceFrom
  , beforeFirstStep
  ) where

import Control.Exception (displayException, evaluate, throwIO)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as Text
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Word (Word64)
import System.Directory.OsPath (createDirectoryIfMissing)
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))

import ExactFR.CandidateDirections
import ExactFR.DirectionMatrix
import ExactFR.ExposingProgram
import ExactFR.Failure (ReductionFailure, orFail)
import ExactFR.FailureMarker
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Path (pathString, toPath)
import ExactFR.Prediction
import ExactFR.Propagate
import ExactFR.Replay
  (ExposedStep (..), ReduceResult (..), Rejection, afterStep, beforeFirstStep, tryExposingStep
  , withStep)
import ExactFR.Restrict
import ExactFR.Solver
import ExactFR.Sparse (identityMatrix)
import ExactFR.Spawn (Command)
import ExactFR.Time (timed)
import ExactFR.Types hiding (Certificate (..))
import ExactFR.Witness (checkWitness, identityWitness, witnessFrom)

data ReduceSettings = MkReduceSettings
  { solver        :: Solver
    -- | To try in turn, for each step from the first one on.
  , precisions    :: [Precision]
  , highs         :: Command
    -- | For the solvers' files.
  , workFolder    :: OsPath
    -- | For computations modulo a prime. Another one than the first is used only if that fails.
  , primes        :: [Word64]
    -- | Without a limit the reduction ends too, since every step removes a row.
  , maxSteps      :: Maybe Int
  , logLine       :: String -> IO ()
    -- | Is called after every step, with the end 'Unfinished'.
  , saveProgress  :: ReduceResult -> IO ()
    -- | It only guides the search.
  , prediction    :: Maybe Prediction
    -- | Whether to repeat solves that are recorded as failed.
  , retryFailed   :: Bool
    -- | Whether to set aside common null vectors. "ExactFR.CompleteDirection" does not, since its
    -- problem has only some of the matrices.
  , quotientSteps :: Bool
  }

defaultPrecisions :: [Precision]
defaultPrecisions =
  [ MkPrecision 128 15, MkPrecision 256 30, MkPrecision 512 60, MkPrecision 1024 120
  , MkPrecision 2048 200 ]

-- | Where the reduction stands.
data Progress = MkProgress
  { result     :: ReduceResult
    -- | The restricted matrices of some independent variables, from the step before. What depended
    -- on them still does on a smaller subspace, and their common null vectors are those of all
    -- matrices. 'Nothing': they have to be made from the problem.
  , carried    :: Maybe CarriedMatrices
    -- | 'Nothing' also when the prediction was given up.
  , prediction :: Maybe Prediction
  }

data CarriedMatrices = MkCarriedMatrices
  { restricted :: RestrictedProblem
  , variables  :: IntSet
  }

-- | Continue a reduction whose steps so far are known. The choices of the loop depend only on the
-- two subspaces and the number of steps, so a reduction that was interrupted makes the same steps
-- as one that was not.
reduceFrom :: ReduceSettings -> Problem -> ReduceResult -> IO ReduceResult
reduceFrom settings problem start =
  go MkProgress { result = start, carried = Nothing, prediction = settings.prediction }
  where
    go progress
      | maybe False (length progress.result.steps >=) settings.maxSteps =
          pure (ended progress (Unresolved "step limit reached"))
      | otherwise = do
          (matrices, time) <- timed (restrictedMatrices problem progress)
          let numEntries = sum (map (sum . map length . blockMatrices)
                (Vector.toList matrices.restricted.blocks))
          (commons, timeOfCommons) <- timed $ if settings.quotientSteps
            then orFail (commonKernels settings.primes matrices.restricted)
            else pure (Vector.map (const Nothing) matrices.restricted.blocks)
          settings.logLine $ "  time: restriction " ++ time ++ " (" ++ show numEntries
            ++ " entries), common null vectors " ++ timeOfCommons
          if any isJust commons
            then quotientStep settings progress matrices commons >>= go
            else exposingStep settings problem progress matrices
              >>= either (pure . ended progress) goOn
    goOn progress = case progress.result.end of
      Unfinished -> go progress
      _ -> pure progress.result
    ended progress end = progress.result { end = end }

-- | The matrices on the kept subspace.
restrictedMatrices :: Problem -> Progress -> IO CarriedMatrices
restrictedMatrices problem progress = case progress.carried of
  Just matrices -> pure matrices
  Nothing -> do
    restricted <- orFail (orMessage (restrict problem progress.result.keptSubspace))
    pure MkCarriedMatrices
      { restricted = restricted, variables = IntSet.fromList [0 .. numVariables problem - 1] }


-- | Set the common null vectors aside.
quotientStep
  :: ReduceSettings -> Progress -> CarriedMatrices -> Vector (Maybe CommonKernel) -> IO Progress
quotientStep settings progress matrices commons = do
  let step = Quotient commons
      after = withStep step progress.result
      number = length after.steps
      numRemoved = totalDimension progress.result.keptSubspace - totalDimension after.keptSubspace
      complement = afterStep step (Vector.map (identityMatrix . (.size)) matrices.restricted.blocks)
  settings.logLine $
    "step " ++ show number ++ ": quotient step, " ++ show numRemoved
      ++ " common null vectors set aside"
  settings.saveProgress after
  restricted <- orFail $ orMessage $
    restrictFurther complement (IntSet.toList matrices.variables) matrices.restricted
  pure progress { result = after, carried = Just matrices { restricted = restricted } }

-- ------------------------------------------------------------ the exposing step

-- | What the search for an exposing direction starts from.
data Search = MkSearch
  { number         :: Int
    -- | For the solvers' files of this step.
  , folder         :: OsPath
  , subspace       :: Subspace
    -- | The matrices of all variables, for the exact test of a witness. Computed only if needed.
  , allMatrices    :: ~(Either String RestrictedProblem)
  , matrix         :: DirectionMatrix
  }

data StepOutcome
  = -- | With how it was found.
    StepTaken ExposedStep String
  | -- | There is no exposing direction, and how this was found.
    NoneLeft Witness String

-- | Find an exposing direction and take the step, or prove that there is none. 'Left': the end if
-- there is no further step.
exposingStep :: ReduceSettings -> Problem -> Progress -> CarriedMatrices -> IO (Either End Progress)
exposingStep settings problem progress matrices = do
  search <- prepareSearch settings problem progress matrices
  if all (== 0) search.matrix.blockSizes && not (hasObjective problem)
    then pure (Left (Minimal MkWitness { y0 = 1
      , matrices = Vector.map (const []) search.subspace }))
    else do
      createDirectoryIfMissing True search.folder
      ((outcome, prediction), time) <- timed (findStep settings problem progress search)
      let say what = settings.logLine ("step " ++ show search.number ++ ": " ++ what ++ " ["
            ++ time ++ "]")
      case outcome of
        Left why -> do
          say ("unresolved: " ++ why)
          pure (Left (Unresolved (Text.pack why)))
        Right (NoneLeft witness how) -> do
          say how
          pure (Left (Minimal witness))
        Right (StepTaken exposed how) -> do
          let noSolution = exposed.objectiveChange < 0
          say $ "exposed, removed " ++ show exposed.numRemoved
            ++ (if noSolution then ", and c.d < 0: the dual has no solution" else "")
            ++ ", " ++ how ++ ", rows left " ++ show (totalDimension exposed.keptSubspace)
          let after = withStep exposed.step progress.result
          if noSolution
            then pure (Right progress { result = after { end = DualInfeasible } })
            else do
              settings.saveProgress after
              carried <- carriedAfter search exposed.step
              pure (Right MkProgress { result = after, carried = Just carried
                                     , prediction = prediction })
  where
    carriedAfter search step = do
      let kernels = afterStep step (Vector.map identityMatrix search.matrix.blockSizes)
          variables = Vector.toList search.matrix.variables
      restricted <- orFail (orMessage (restrictFurther kernels variables matrices.restricted))
      pure MkCarriedMatrices { restricted = restricted, variables = IntSet.fromList variables }

prepareSearch :: ReduceSettings -> Problem -> Progress -> CarriedMatrices -> IO Search
prepareSearch settings problem progress matrices = do
  -- only for the variables whose matrices are here: the coefficient of another one would look like
  -- a direction in which only the objective changes
  let objective = IntMap.restrictKeys (negatedObjective problem) matrices.variables
  (independent, time) <- timed
    (orFail (independentVariables settings.primes matrices.restricted objective))
  let matrix = directionMatrix matrices.restricted objective independent
  (_, timeOfMatrix) <- timed (evaluate (sum (Vector.map Map.size matrix.entries)))
  settings.logLine $
    "  time: independent variables " ++ time ++ ", the direction's matrix " ++ timeOfMatrix
  settings.logLine $
    "step " ++ show number ++ ": rows " ++ show (totalDimension subspace)
      ++ ", independent variables "
    ++ show (numDirections matrix)
    ++ (if independent.numCorrected > 0
          then " (" ++ show independent.numCorrected ++ " more were dependent only modulo a prime)"
            else "")
  pure MkSearch
    { number = number
    , folder = settings.workFolder </> toPath ("step" ++ show number)
    , subspace = subspace
    , allMatrices = case progress.carried of
        Nothing -> Right matrices.restricted
        Just _ -> orMessage (restrict problem subspace)
    , matrix = matrix
    }
  where
    subspace = progress.result.keptSubspace
    number = length progress.result.steps + 1

-- | The outcome, or why there is none, and the prediction if it is still useful.
findStep
  :: ReduceSettings -> Problem -> Progress -> Search
  -> IO (Either String StepOutcome, Maybe Prediction)
findStep settings problem progress search = case progress.prediction of
  Nothing -> withoutPrediction
  Just prediction -> do
    part <- orFail (predictedPart prediction search.subspace progress.result.setAside)
    let numOutside = sum (Vector.map length part.outside)
    if numOutside > 0
      then stepTowardPrediction settings problem search part >>= \case
        Right outcome -> pure (Right outcome, Just prediction)
        Left why -> do
          say $ "the prediction is not reached: " ++ why ++ "; " ++ show numOutside
            ++ " rows outside it stay: " ++ intercalate "; "
              [ "block " ++ block ++ ": " ++ intercalate ", " labels
              | (block, labels) <- labelsOutside problem search.subspace part ]
          giveUp
      else do
        say "the predicted subspace is reached; one solve over all directions (is it minimal?)"
        attempt settings problem search AllDirections search.matrix (allDirections search.matrix)
          firstPrecision >>= \case
          Right taken@(StepTaken _ _) -> do
            say "the prediction keeps too much: more can be removed"
            pure (Right taken, Nothing)
          Right none -> pure (Right none, Just prediction)
          Left failed -> do
            settings.logLine ("  " ++ whyNoStep failed)
            giveUp
  where
    say what = settings.logLine ("step " ++ show search.number ++ ": " ++ what)
    withoutPrediction = (, Nothing) <$> stepInAllDirections settings problem search
    giveUp = do
      say "going on without the prediction"
      withoutPrediction
    firstPrecision = case settings.precisions of
      precision : _ -> precision
      [] -> MkPrecision 128 15

-- | A step without a prediction: the exact propagation, and then one precision after another. When
-- the space that is left has no exposing direction, the space of all directions is searched from
-- there on, at the same precision first.
stepInAllDirections :: ReduceSettings -> Problem -> Search -> IO (Either String StepOutcome)
stepInAllDirections settings problem search = do
  (propagation, time) <- timed (orFail =<< propagate settings.highs search.folder search.matrix)
  settings.logLine $
    "step " ++ show search.number ++ ": all exposing directions are in a space of dimension "
    ++ show propagation.space.dimension
    ++ maybe "" (\dimension -> " (" ++ show dimension ++ " from zeros on the diagonal alone)")
      propagation.dimensionBeforeLP
    ++ ", from linear programs " ++ show propagation.numFromLP ++ " rows, and "
      ++ show propagation.numRejected
    ++ " without exact weights" ++ (if propagation.withoutOptimum
      then ", the last one without an optimum" else "")
    ++ " [" ++ time ++ "]"
  go [] propagation.space settings.precisions
  where
    everything = allDirections search.matrix
    -- the solves before, the last one first
    go _ _ [] = pure (Left "there is no precision to try")
    go earlier space (precision : rest) = do
      let isWhole = space.dimension == everything.dimension
          searchSpace = if isWhole then AllDirections else InSubspace
      attempt settings problem search searchSpace search.matrix space precision >>= \case
        Right outcome -> pure (Right outcome)
        Left failed | not isWhole, Just why <- noDirectionBecause failed -> do
          settings.logLine $ "  " ++ showBits precision
            ++ ": no exposing direction in this space; solving again over all directions ("
            ++ why ++ ")"
          attempt settings problem search AllDirections search.matrix everything precision >>= \case
            Right outcome -> pure (Right outcome)
            Left failedToo -> next (failed : earlier) everything failedToo
        Left failed -> next earlier space failed
      where
        next before nextSpace failed = do
          settings.logLine ("  " ++ showBits precision ++ ": " ++ whyNoStep failed)
          if null rest
            then Left . ("no candidate passed the exact test at any precision. The last one: " ++)
              <$> reasonUnlessBroken (failed :| before)
            else go (failed : before) nextSpace rest

-- | A step with a direction that vanishes on the predicted subspace. The auxiliary program is
-- written on the rows outside it. A positive margin ends the search at once: there is no such
-- direction.
stepTowardPrediction
  :: ReduceSettings -> Problem -> Search -> PredictedPart -> IO (Either String StepOutcome)
stepTowardPrediction settings problem search part = do
  settings.logLine $
    "step " ++ show search.number ++ ": rows outside the prediction "
      ++ show (map length (Vector.toList part.outside))
  (restriction, time) <- timed
    (restrictToPrediction settings.highs search.folder search.matrix part)
  case restriction of
    Left why -> pure (Left why)
    Right outside -> do
      settings.logLine $
        "  directions vanishing on the prediction: dim " ++ show outside.dimensionBefore
        ++ ", after propagation " ++ show outside.space.dimension ++ " [" ++ time ++ "]"
      go outside settings.precisions
  where
    -- If the solver never worked, the search over all directions follows and says so.
    go _ [] = pure (Left "no candidate passed the exact test at any precision")
    go outside (precision : rest) =
      attempt settings problem search TowardPrediction outside.matrix outside.space precision
        >>= \case
        Right outcome -> pure (Right outcome)
        Left failed
          | Just why <- noDirectionBecause failed -> pure $
              Left ("no exposing direction vanishes on it (" ++ why ++ ")")
          | otherwise -> do
              settings.logLine ("  " ++ showBits precision ++ ": " ++ whyNoStep failed)
              go outside rest

-- ------------------------------------------------------------ one solve

data SearchSpace
  = -- | The directions that satisfy some equations.
    InSubspace
  | -- | All of them. If the margin is positive, the solution is a witness.
    AllDirections
  | -- | Those that vanish on the predicted subspace.
    TowardPrediction

-- | Why an attempt gave no step.
data NoStep
  = -- | The solver answered, or failed for a numerical reason. This is recorded in the folder.
    Tried FailedAttempt
  | -- | Every direction of the space has trace 0, so there was no program for the solver.
    NothingToSolve String
  | -- | The solver did not work.
    SolverFailed ReductionFailure

whyNoStep :: NoStep -> String
whyNoStep = \case
  Tried failed -> reasonOf failed
  NothingToSolve why -> why
  SolverFailed failure -> displayException failure

-- | If the attempt found that its space has no exposing direction: why.
noDirectionBecause :: NoStep -> Maybe String
noDirectionBecause = \case
  Tried (PositiveMargin why) -> Just why
  Tried (NothingAccepted _) -> Nothing
  NothingToSolve why -> Just why
  SolverFailed _ -> Nothing

-- | The reason of the last attempt, which is the first in this list of all attempts of a step. If
-- the solver was started, but worked in none of them, its last failure is thrown.
reasonUnlessBroken :: NonEmpty NoStep -> IO String
reasonUnlessBroken attempts = case [ failure | SolverFailed failure <- toList attempts ] of
  failure : _ | null [ () | Tried _ <- toList attempts ] -> throwIO failure
  _ -> pure (whyNoStep (NonEmpty.head attempts))

-- | Solve the auxiliary program in one space at one precision, and make a step or a witness from
-- the solution. The matrix is that of the search, or the part of it that belongs to a prediction.
attempt
  :: ReduceSettings -> Problem -> Search -> SearchSpace -> DirectionMatrix -> DirectionSpace
  -> Precision
  -> IO (Either NoStep StepOutcome)
attempt settings problem search searchSpace matrix space precision =
  case (exposingProgram matrix space, searchSpace) of
    (Nothing, AllDirections) -> do
      allMatrices <- orFail search.allMatrices
      let witness = identityWitness matrix
      pure $ case checkWitness problem allMatrices witness of
        Right () ->
          Right (NoneLeft witness
            "no direction has a trace; the identity is the witness, checked exactly")
        Left why -> Left (NothingToSolve ("the identity is not a witness: " ++ why))
    (Nothing, _) -> pure (Left (NothingToSolve "every direction of the space has trace 0"))
    (Just program, _) -> do
      createDirectoryIfMissing True folder
      File.writeFile programFile (exposingProgramText (decimalDigits precision) program)
      sha <- fileSha256 programFile
      let key = MkSolveKey { programSha = sha, precision = precision }
      recorded <- if settings.retryFailed then pure Nothing else readMarker folder key
      case recorded of
        Just failed -> do
          say $ "skipped: the same solve led to nothing before (" ++ pathString (markerFile folder)
            ++ ", aux.dat-s sha256 " ++ take 16 sha ++ "): " ++ reasonOf failed
          pure (Left (Tried (alreadyRecorded failed)))
        Nothing -> do
          (solveResult, time) <- timed $ settings.solver.solve MkSolveRequest
            { problemFile = programFile, workFolder = folder, precision = precision }
          case solveResult of
            Solved solution -> do
              outcome <- fromSolution settings problem search searchSpace precision
                (\coefficients -> MkSolvedProgram
                  { matrix = matrix, space = space, program = program
                  , coefficients = coefficients })
                program solution time
              either (writeMarker folder key) (const (clearMarker folder)) outcome
              pure (first Tried outcome)
            FailedNumerically why -> do
              let failed = NothingAccepted ("the solver found no solution: " ++ why)
              writeMarker folder key failed
              pure (Left (Tried failed))
            FailedOtherwise failure -> do
              say $ "not recorded as failed, since the solver reported no numerical failure: a "
                ++ "later run solves it again"
              pure (Left (SolverFailed failure))
  where
    say what = settings.logLine ("  " ++ showBits precision ++ ": " ++ what)
    folder = search.folder </> toPath ("precision" ++ show precision.bits ++ case searchSpace of
      AllDirections -> "-all-directions"
      InSubspace -> ""
      TowardPrediction -> "-prediction")
    programFile = folder </> toPath "aux.dat-s"
    alreadyRecorded = \case
      PositiveMargin why -> PositiveMargin (why ++ note)
      NothingAccepted why -> NothingAccepted (why ++ note)
    note = " [recorded by an earlier run]"

-- | What follows from a solution of the auxiliary program.
fromSolution
  :: ReduceSettings -> Problem -> Search -> SearchSpace -> Precision
  -> (Vector Rational -> SolvedProgram) -> ExposingProgram -> Solution -> String
  -> IO (Either FailedAttempt StepOutcome)
fromSolution settings problem search searchSpace precision solvedProgram program solution
  timeOfSolve = do
  settings.logLine $
    "  " ++ showBits precision ++ ": " ++ solution.status ++ ", s = " ++ show margin.value
      ++ ", gap " ++ show margin.gap ++ " (directions in a space of dimension "
      ++ show program.dimension ++ ") [solve " ++ timeOfSolve ++ "]"
  case (coordinatesFrom program solution, margin.sign, searchSpace) of
    (Nothing, _, _) -> nothingAccepted "the solution does not fit the program"
    (_, Positive, AllDirections) -> do
      allMatrices <- orFail search.allMatrices
      (witness, time) <- timed $ evaluate $
        witnessFrom problem allMatrices search.matrix program solution
      settings.logLine ("  time: witness made exact and tested " ++ time)
      case witness of
        Right exact -> pure (Right (NoneLeft exact
          ("no exposing direction is left (s = " ++ show margin.value ++ " over all directions at "
           ++ showBits precision ++ "); witness made exact and tested")))
        Left why -> nothingAccepted ("witness rejected: " ++ why)
    (_, Positive, _) -> pure (Left (PositiveMargin ("positive margin s = " ++ show margin.value)))
    (Just coefficients, _, _) -> do
      (accepted, time) <- timed (firstAccepted settings problem search (solvedProgram coefficients))
      settings.logLine ("  time: candidate directions and their exact tests " ++ time)
      case accepted of
        Just (exposed, how) -> pure (Right (StepTaken exposed
          (how ++ ", at " ++ showBits precision ++ ", s = " ++ show margin.value)))
        Nothing -> nothingAccepted
          ("s = " ++ show margin.value ++ ", but no candidate direction passed the exact test")
  where
    margin = classifyMargin precision.gapDigits solution
    nothingAccepted = pure . Left . NothingAccepted

-- | The first candidate direction that passes the exact test, with its description. The simple ones
-- come first.
firstAccepted
  :: ReduceSettings -> Problem -> Search -> SolvedProgram -> IO (Maybe (ExposedStep, String))
firstAccepted settings problem search solved = case acceptedAmong simple of
  Just accepted -> pure (Just accepted)
  Nothing -> do
    settings.logLine $
      "    block kernels: " ++ blockReport solved ++ concatMap rejection (take 2 byBlock)
    settings.logLine $
      "    coordinate kernels: " ++ coordinateReport solved
        ++ concatMap rejection (take 3 byCoordinate)
    let bySpectrum = spectrumCandidates solved
    settings.logLine $
      "    none of these was accepted; from the whole spectrum: " ++ show (length bySpectrum)
        ++ " candidate directions"
    pure (acceptedAmong bySpectrum)
  where
    byCoordinate = coordinateCandidates solved
    byBlock = blockCandidates solved
    simple = roundedDirection solved 12 : byCoordinate ++ byBlock ++ map (roundedDirection solved)
      [24, 48, 96]

    test :: Candidate -> Either Rejection ExposedStep
    test candidate = tryExposingStep problem search.subspace candidate.direction
    acceptedAmong candidates = case
      [ (exposed, candidate.description)
      | candidate <- candidates, not (IntMap.null candidate.direction)
      , Right exposed <- [test candidate] ] of
        accepted : _ -> Just accepted
        [] -> Nothing
    rejection candidate = case test candidate of
      Left why -> "; " ++ candidate.description ++ " rejected: " ++ take 300 (displayException why)
      Right _ -> ""

-- ------------------------------------------------------------ the log

showBits :: Precision -> String
showBits precision = show precision.bits ++ " bits"
