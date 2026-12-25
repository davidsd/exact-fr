{-# LANGUAGE OverloadedRecordDot #-}

-- | The command @replay@.
module Commands.Replay
  ( runReplay
  ) where

import Control.Exception (displayException)
import Control.Monad (forM_, unless, when)
import Data.ByteString.Char8 qualified as Char8
import Data.Maybe (isJust)
import Data.Vector qualified as Vector
import System.Exit (ExitCode (..), exitWith)
import System.OsPath (OsPath)

import Commands.Common
import ExactFR.Canonical (sameSpan)
import ExactFR.Format.Certificate (writeCertificateFile)
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Replay (StepReport (..))
import ExactFR.ReplayCertificate
import ExactFR.Types
import Options (ReplayOptions (..), ReplayOutput (..))

runReplay :: ReplayOptions -> IO ()
runReplay options = do
  file <- loadProblemFile options.problem
  certificate <- loadCertificate file.problem options.certificate
  connected <- maybe (pure True) (checkParent file certificate) ((.parent) =<< options.output)
  accepted <- if connected then replayAndReport file certificate ((.file) <$> options.output)
    else pure False
  putStrLn (if accepted then "replay: accepted" else "replay: refused")
  exitWith (if accepted then ExitSuccess else ExitFailure 1)

-- | Whether the parent is a true certificate from the whole space, whose end spans the start of the
-- other one. The new certificate still starts from the supplied subspace, so on every other problem
-- the parent has to be given again.
checkParent :: ProblemFile -> Certificate -> OsPath -> IO Bool
checkParent file child path = do
  parent <- loadCertificate file.problem path
  case (parent.start, child.start) of
    (Whole, FromSubspace start) -> do
      matches <- orExit $ orMessage $ and <$> Vector.zipWithM sameSpan parent.keptSubspace start
      verified <- if matches then replayAndReport file parent Nothing else pure False
      putStrLn (if verified then "parent: verified" else "parent: refused")
      pure verified
    _ -> exitWithMessage
      "--parent needs a certificate from the whole space, and one with a supplied start"

-- | Replay the certificate, say what came of it, and write that as a certificate if a file is
-- given. Whether it is accepted.
replayAndReport :: ProblemFile -> Certificate -> Maybe OsPath -> IO Bool
replayAndReport file stated output = do
  replayed <- timedStep "replay" (orExit (replayCertificate file stated))
  case replayed.ownProblem of
    FalseOfOwnProblem why -> putStrLn ("certificate: FALSE about its own problem: " ++ why)
    _ -> pure ()
  forM_ (zip [1 :: Int ..] replayed.steps) $ \(n, step) -> putStrLn $
    "step " ++ show n ++ ": removed " ++ show step.report.numRemoved
    ++ ", rows left " ++ show (totalDimension step.report.keptAfter)
    ++ ", face " ++ (if step.asStated then "reproduced" else "DIFFERS")
    ++ (if step.report.corrected then " (direction corrected to this problem)" else "")
  let numSteps = length replayed.steps
  forM_ replayed.stopped $ \why ->
    putStrLn ("step " ++ show (numSteps + 1) ++ ": NOT REPLAYED: " ++ displayException why)
  putStrLn $ "final: " ++ show numSteps ++ "/" ++ show (length stated.steps)
    ++ " steps replayed, rows "
    ++ show (totalDimension replayed.keptSubspace) ++ ", kept rows "
    ++ (if replayed.keptAsStated then "span the stated space" else "DO NOT SPAN the stated space")
    ++ ", facehash " ++ Char8.unpack replayed.faceHash
    ++ (if replayed.faceHashAsStated then " (= stated)"
        else " (stated " ++ maybe "none" Char8.unpack stated.faceHash ++ ")")
  unless (replayed.noDualSolution == (stated.end == DualInfeasible)) $ putStrLn $ "dual: " ++
    (if replayed.noDualSolution
      then "c.d < 0 in the last step taken, so it has no solution here"
      else "not proved here to have no solution, since no step has c.d < 0")
  when (isTrueOfOwn replayed.ownProblem || isJust output) $ do
    here <- orExit replayed.certificate
    reportWitness stated.start here
    forM_ output $ \path -> writeCertificateFile path here.certificate
  pure replayed.accepted
  where
    isTrueOfOwn = \case { TrueOfOwnProblem -> True; _ -> False }

reportWitness :: Start -> HereCertificate -> IO ()
reportWitness start here = do
  case here.witness of
    NoWitness -> pure ()
    WitnessFails why -> putStrLn $
      "witness: fails on this problem (" ++ why
        ++ ") and is dropped: no proof here that nothing more can be removed"
    HoldsHere -> holds "tested exactly on this problem"
    MovedOntoEquations -> holds "moved onto this problem's equations and tested exactly"
  when here.commonNullVectorLeft $ putStrLn $
    "common null vector: one is left on this problem, which a quotient step sets aside: "
    ++ "the end is not Minimal here"
  where
    holds how = putStrLn $ "witness: " ++ how ++ ": "
      ++ (if here.commonNullVectorLeft then "no further exposing step exists here"
        else "the face is minimal here")
      ++ onSuppliedStart start
