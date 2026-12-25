{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE StrictData          #-}

-- | Which precisions are tried when a solve fails, and which failures are recorded for a restart.
-- The solver is a function here. The next precision is tried after every failure. A failure is
-- recorded only if the solver came to an end of its own, and a solver that never did ends the
-- computation with its exception. HiGHS is a stand-in that finds no optimum.
module PrecisionTests (precisionTests) where

import Control.Exception (try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.List (isInfixOf)
import Data.Vector qualified as Vector
import System.Directory.OsPath (doesFileExist)
import System.OsPath ((</>))
import TestTools (checks, withTemporaryFolder)
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck (conjoin, counterexample, (===))
import Toy (problemOf)

import ExactFR.Certify (CertifySettings (..), CertifyResult (..), certify)
import ExactFR.DirectionMatrix (primes)
import ExactFR.Failure (ReductionFailure (..))
import ExactFR.Path (pathString, toPath)
import ExactFR.Prediction (Prediction (..))
import ExactFR.Reduce (ReduceSettings (..), ReduceResult (..), beforeFirstStep, defaultPrecisions
                      , reduceFrom)
import ExactFR.Solver (SolveRequest (..), SolveResult (..), Solver (..))
import ExactFR.Sparse (identityMatrix, noColumns)
import ExactFR.Spawn (Command (..))
import ExactFR.Types (Block (..), End (..), Entry (..), Precision (..), Problem (..), Sense (..)
                      , Subspace)

precisionTests :: TestTree
precisionTests = checks "the precisions that are tried" $
  withTemporaryFolder "exact-fr-precisions" $ \root -> do
    let
      neverWorks name given prediction = checkReduction (root </> toPath name) given prediction
        (const notWorking) (Left failure) (const False)
    broken <- neverWorks "broken" problem Nothing allBits
    -- no solver is needed to see that no direction is left, but one is to prove it
    brokenEnd <- neverWorks "broken-end" reduced Nothing allBits
    brokenPrediction <- neverWorks "broken-prediction" problem (Just nothingKept)
      (allBits <> allBits)
    numeric <- checkReduction (root </> toPath "numeric") problem Nothing (const breakdown)
      (Right ()) (const True) allBits
    -- one solve says something about the problem, although not the last one
    mixed <- checkReduction (root </> toPath "mixed") problem Nothing
      (\bits -> if bits == 256 then breakdown else notWorking) (Right ()) (== 256) allBits
    noReserve <- checkCertify (root </> toPath "certify") breakdown
    certifyBroken <- checkCertify (root </> toPath "certify-broken") notWorking
    pure $ conjoin
      [ counterexample "the solver does not work" broken
      , counterexample "the solver does not work, and only the proof of the end is left" brokenEnd
      , counterexample "the solver does not work, with a prediction" brokenPrediction
      , counterexample "the solver broke down" numeric
      , counterexample "the solver broke down once and else did not work" mixed
      , counterexample "certify" (noReserve === (attemptsTwice, Right True))
      , counterexample "certify with a solver that does not work"
          (certifyBroken === (attemptsTwice, Left failure)) ]
  where
    attemptsTwice = concatMap (replicate 2) allBits
    allBits = map (.bits) defaultPrecisions
    noOptimum = MkCommand
      { executable = toPath "sh", arguments = map toPath ["-c", "echo Infeasible > lp.sol"
        , "solver"], environmentVariables = mempty }
    problem = withoutObjective { sense = Feasibility }
    withoutObjective = problemOf 2 0 IntMap.empty
      [ ("A", 2, [MkEntry 0 0 1], IntMap.fromList [(0, [MkEntry 0 1 0.5]), (1, [MkEntry 1 1 (-3)])])
      , ("B", 1, [MkEntry 0 0 2], IntMap.fromList [(0, [MkEntry 0 0 (-1)])]) ]
    -- D(d) = d ((0, 1), (1, 1)) is positive semidefinite only for d = 0, as its first entry shows
    reduced = problemOf 1 0 IntMap.empty
      [("A", 2, [MkEntry 0 0 1], IntMap.fromList [(0, [MkEntry 0 1 1, MkEntry 1 1 1])])]
    nothingKept = MkPrediction
      { source = "test", subspace = Vector.map (noColumns . (.size)) problem.blocks }
    wholeSpaceOf :: Problem -> Subspace
    wholeSpaceOf given = Vector.map (\block -> identityMatrix block.size) given.blocks
    failure = SdpbFailed "no answer" (toPath "sdpb.log")
    notWorking = FailedOtherwise failure
    breakdown = FailedNumerically "Cholesky in iteration 1"

    tried :: IO a -> IO (Either ReductionFailure a)
    tried = try

    -- the answer of the solver and whether it is recorded, for a number of bits, and the numbers of
    -- bits of all solves
    checkReduction dir given prediction answer end marked solves = do
      calls <- newIORef []
      let fake = MkSolver $ \req -> do
            modifyIORef' calls (req :)
            pure (answer req.precision.bits)
          cfg = MkReduceSettings
            { solver = fake, precisions = defaultPrecisions, workFolder = dir
            , highs = noOptimum, primes = primes, maxSteps = Just 1
            , logLine = const (pure ()), saveProgress = const (pure ())
            , prediction = prediction, retryFailed = False, quotientSteps = True }
      result <- tried (reduceFrom cfg given (beforeFirstStep (wholeSpaceOf given)))
      requests <- reverse <$> readIORef calls
      markers <- mapM (\req -> doesFileExist (req.workFolder </> toPath "failed")) requests
      pure $ conjoin
        [ fmap isUnresolved result === fmap (const True) end
        , map (\req -> req.precision.bits) requests === solves
        , markers === map marked solves ]
    isUnresolved result = case result.end of { Unresolved _ -> True; _ -> False }

    -- A first solve with no bound or point leads to a second solve without the
    -- reserve at the same precision. If that one fails too, the next precision
    -- is tried. The second solve never works. The precisions of the solves, and whether the end is
    -- undecided.
    checkCertify dir firstAnswer = do
      calls <- newIORef []
      let fake = MkSolver $ \req -> do
            modifyIORef' calls (req.precision.bits :)
            pure (if "without-reserve" `isInfixOf` pathString req.workFolder then notWorking
              else firstAnswer)
          cfg = MkCertifySettings
            { solver = fake, precisions = defaultPrecisions, reserveFactor = 1000
            , workFolder = dir, useSymmetry = False, logLine = const (pure ()) }
      result <- tried (certify cfg problem (wholeSpaceOf problem))
      attempts <- reverse <$> readIORef calls
      pure (attempts, fmap (("undecided" `isInfixOf`) . (.note)) result)
