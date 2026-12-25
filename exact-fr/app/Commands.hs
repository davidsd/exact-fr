{-# LANGUAGE OverloadedRecordDot #-}

-- | What each command of the program does.
module Commands
  ( run
  ) where

import Control.Exception (catch, displayException)
import Control.Monad (unless)
import Data.ByteString.Char8 qualified as Char8
import System.Exit (ExitCode (..), exitWith)

import Commands.Certify (runCertify, runSolverFile, runProveMinimal)
import Commands.Common
import Commands.Reduce (runReduce)
import Commands.Replay (runReplay)
import Commands.Status (runStatus)
import ExactFR.Canonical (faceHash)
import ExactFR.Failure (ReductionFailure)
import ExactFR.Format.Problem (writeProblemFile)
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Sdpb (sharedMemoryLimit)
import ExactFR.SdpbLog (SolverError (..), SolverErrorKind (..), solverErrorAfter)
import ExactFR.Types
import Options
  (ConvertProblemOptions (..), FaceHashOptions (..), SolverErrorOptions (..), Subcommand (..))

-- | A computation that cannot go on, for example without HiGHS, ends the program with a message and
-- the exit code 1.
run :: Subcommand -> IO ()
run subcommand = runSubcommand subcommand `catch` \failure -> do
  note (displayException (failure :: ReductionFailure))
  exitWith (ExitFailure 1)

runSubcommand :: Subcommand -> IO ()
runSubcommand = \case
  Reduce options -> runReduce options
  Certify options -> runCertify options
  ProveMinimal options -> runProveMinimal options
  Replay options -> runReplay options
  Status options -> runStatus options
  SolverFile options -> runSolverFile options
  FaceHash options -> printFaceHash options
  ConvertProblem options -> convertProblem options
  SolverError options -> printSolverError options
  SharedMemoryLimit -> putStrLn =<< sharedMemoryLimit

printFaceHash :: FaceHashOptions -> IO ()
printFaceHash options = do
  problem <- loadProblem options.problem
  certificate <- loadCertificate problem options.certificate
  Char8.putStrLn =<< orExit
    (orMessage (faceHash problem certificate.keptSubspace certificate.setAside))

convertProblem :: ConvertProblemOptions -> IO ()
convertProblem options = do
  file <- timedStep "read the problem" (loadProblemFile options.input)
  hash <- writeProblemFile options.output file
  readBack <- loadProblemFile options.output
  unless (readBack.problem.hash == hash && readBack.metadata == file.metadata
          && readBack.problem { hash = file.problem.hash } == file.problem) $
    exitWithMessage "the written file does not read back as the same problem"
  Char8.putStrLn hash

printSolverError :: SolverErrorOptions -> IO ()
printSolverError options = do
  solverError <- solverErrorAfter options.numBytesToIgnore options.logFile
  putStrLn solverError.message
  putStrLn $ "kind|" ++ case solverError.kind of
    LostPositivity -> "lost-positivity"
    CheckpointRefused -> "checkpoint-refused"
    OtherError -> "other"
