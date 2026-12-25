{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | The commands about the rows that a certificate keeps: @certify@, @prove-minimal@ and
-- @solver-file@.
module Commands.Certify
  ( runCertify
  , runProveMinimal
  , runSolverFile
  ) where

import Control.Monad (forM, unless, when)
import Data.ByteString.Char8 qualified as Char8
import Data.Maybe (fromMaybe, isJust)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Vector qualified as Vector
import System.Directory.OsPath (doesFileExist, makeAbsolute)
import System.Exit (ExitCode (..), exitWith)
import System.File.OsPath qualified as File
import System.OsPath (OsPath, takeFileName, (</>))

import Commands.Common
import ExactFR.Canonical (faceHash, spanHash)
import ExactFR.Certify
import ExactFR.Format.Certificate (oneField)
import ExactFR.Format.Objective (parseObjective)
import ExactFR.Format.Rational (showRational)
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.ObjectiveProgram
import ExactFR.Outcome (pointGivesOneOfWholeProblem)
import ExactFR.Path (pathString, toPath)
import ExactFR.Sdpb (readMatrixFile, sdpb)
import ExactFR.Time (secondsBetween)
import ExactFR.Types
import ExactFR.Verify (checkCertificate, commonKernelLeft)
import ExactFR.Witness (carryWitness)
import Launch (SdpbLaunch (..), sdpbCommand)
import Options
  (CertifyOptions (..), NamedObjective (..), ProveMinimalOptions (..), SolverFileOptions (..))

-- | Find a proof that there is no x, or a point, on the kept subspace. The output is the
-- certificate with this outcome, so that exact-fr-check judges the steps and the new claim
-- together.
runCertify :: CertifyOptions -> IO ()
runCertify options = do
  problem <- timedStep "read the problem" (loadProblem options.problem)
  certificate <- loadCertificate problem options.certificate
  requireSameProblem problem certificate options.certificate
  started <- getCurrentTime
  folder <- makeAbsolute (fromMaybe (options.output <> toPath ".work") options.work)
  lockingFolder folder (certifyInFolder options problem certificate started folder)

certifyInFolder :: CertifyOptions -> Problem -> Certificate -> UTCTime -> OsPath -> IO ()
certifyInFolder options problem certificate started folder = do
  requireTrue "nothing is certified" problem certificate options.certificate
  putStrLn $ "certify " ++ pathString (takeFileName options.problem) ++ " on what "
    ++ pathString (takeFileName options.certificate) ++ " keeps ("
    ++ show (totalDimension certificate.keptSubspace) ++ " rows); "
      ++ show options.sdpb.numProcesses ++ " cores"
  result <- case options.solution of
    Just solutionFolder ->
      pointFromSolution sayLine options.symmetry solutionFolder problem certificate.keptSubspace
    Nothing -> do
      command <- sdpbCommand options.sdpb
      certify MkCertifySettings
        { solver = sdpb command, precisions = options.precisions
        , reserveFactor = options.reserveFactor
        , workFolder = folder, useSymmetry = options.symmetry, logLine = sayLine }
        problem certificate.keptSubspace
  finished <- getCurrentTime
  let provenance =
        [ ("certified-by", "exact-fr certify"), ("certify-started", Char8.pack (show started))
        , ("certify-note", Char8.pack result.note) ] ++ result.provenanceLines
      certified = certificate
        { outcome = result.outcome
        , provenance = certificate.provenance ++ [ (oneField key, oneField value)
                                                 | (key, value) <- provenance ] }
      verdict
        | isJust result.outcome.bound = "infeasible"
        | isJust result.outcome.pointOnKept =
          if givesPointOfProblem then "feasible" else "feasible_on_kept_subspace"
        | otherwise = "undecided"
      givesPointOfProblem = certificate.start == Whole
        && pointGivesOneOfWholeProblem certificate.steps
  writeAndReadBack problem options.output certified
  putStrLn $ "certify: " ++ verdict ++ " (" ++ result.note ++ "); margin s = "
    ++ maybe "?" show result.margin
    ++ ", time " ++ secondsBetween started finished
  putStrLn ("written " ++ pathString options.output ++ ": " ++ summary certified)
  reportMemory
  when (result.outcome == noOutcome) $ exitWith (ExitFailure 4)

-- | End the program if the certificate is false, or ends in 'Minimal' although a common null vector
-- is left. The first argument says what does not happen then.
requireTrue :: String -> Problem -> Certificate -> OsPath -> IO ()
requireTrue consequence problem certificate file = do
  _ <- timedStep "test the certificate" $
    either (\why -> refuse (" is false: " ++ why)) pure (checkCertificate problem certificate)
  case certificate.end of
    Minimal _ -> do
      left <- orExit (commonKernelLeft problem certificate)
      when left $ refuse $
        " ends in Minimal, but a common null vector is left, which a quotient step sets "
        ++ "aside. `exact-fr replay` with a file OUT writes the same steps with the end Unresolved"
    _ -> pure ()
  where
    refuse :: String -> IO a
    refuse why = exitWithMessage (pathString file ++ why ++ "; " ++ consequence)

-- | Prove that no further exposing step exists, by a witness ("ExactFR.Witness") from the dual
-- solution of a finished solve on the kept subspace. A point x does not prove it: with x, also x
-- plus a multiple of an exposing direction is one.
runProveMinimal :: ProveMinimalOptions -> IO ()
runProveMinimal options = do
  problem <- timedStep "read the problem" (loadProblem options.problem)
  certificate <- loadCertificate problem options.certificate
  requireSameProblem problem certificate options.certificate
  let numRows = dimensions certificate.keptSubspace
      blockFile b = options.dual </> toPath ("Y_matrix_" ++ show b ++ ".txt")
  blocks <- forM (zipWith const [0 :: Int ..] numRows) (readMatrixFile . blockFile)
  hasMore <- doesFileExist (blockFile (length numRows))
  let isSquare size block = map length block == replicate size size
  unless (not hasMore && and (zipWith isSquare numRows blocks)) $
    notProved $ "the dual in " ++ pathString options.dual ++ " has blocks of "
      ++ show (map length blocks)
      ++ " rows" ++ (if hasMore then " and more" else "") ++ ", and the certificate keeps "
        ++ show numRows
  -- everything that the certificate says goes into the new one
  _ <- timedStep "test the certificate" $
    either (notProved . ("the certificate is false: " ++)) pure
      (checkCertificate problem certificate)
  left <- orExit (commonKernelLeft problem certificate)
  when left $ notProved "a common null vector is left, which a quotient step sets aside"
  witness <- either notProved pure $
    carryWitness problem certificate.keptSubspace MkWitness
      { y0 = 1, matrices = Vector.fromList blocks }
  face <- orExit (orMessage (faceHash problem certificate.keptSubspace certificate.setAside))
  setAsideHash <- orExit (orMessage (spanHash problem certificate.setAside))
  let proved = certificate
        { end = Minimal witness, faceHash = Just face, setAsideHash = Just setAsideHash
        , provenance = certificate.provenance
            ++ [("minimality-proved-by"
                , "the dual of a solve on these rows, made exact (exact-fr prove-minimal)")] }
  writeAndReadBack problem options.output proved
  putStrLn $ "the rows are proved to be the smallest face" ++ onSuppliedStart certificate.start
    ++ "; written " ++ pathString options.output ++ ": " ++ summary proved
  where notProved why = exitWithMessage ("the rows are not proved to be the smallest face: " ++ why)

-- | Write a program for the solver without solving it: the one of @certify@, or that of an
-- objective.
runSolverFile :: SolverFileOptions -> IO ()
runSolverFile options = do
  problem <- timedStep "read the problem" (loadProblem options.problem)
  certificate <- loadCertificate problem options.certificate
  case options.objective of
    Nothing -> writeFeasibilityProgram sayLine options.symmetry options.reserveFactor
      options.precision
      options.output problem certificate.keptSubspace
    Just named -> do
      text <- File.readFile' named.file
      objective <- orExit $
        either (Left . ((pathString named.file ++ ": ") ++)) Right
          (parseObjective problem named.name text)
      offset <- writeObjectiveProgram MkObjectiveProgramSettings
        { extremum = options.extremum, useSymmetry = options.symmetry, precision = options.precision
        , output = options.output, logLine = sayLine }
        problem certificate.keptSubspace objective
      File.writeFile' (options.output <> toPath ".offset") (showRational offset <> "\n")
      let (what, sign) = case options.extremum of
            { Minimum -> ("minimum", "+"); Maximum -> ("maximum", "-") }
      putStrLn $ "objective " ++ Char8.unpack named.name ++ ": written "
        ++ pathString options.output
        ++ "; the " ++ what ++ " is " ++ Char8.unpack (showRational offset) ++ " " ++ sign
        ++ " the primal objective"
  reportMemory
