{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | The command @reduce@. Its exit code is 4 if the reduction is not finished at the end.
module Commands.Reduce
  ( runReduce
  ) where

import Control.Monad (forM, forM_, unless)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Vector qualified as Vector
import System.Directory.OsPath (makeAbsolute)
import System.Exit (ExitCode (..), exitWith)
import System.OsPath (OsPath, takeFileName, (</>))

import Commands.Common
import ExactFR.Checkpoint
import ExactFR.CompleteDirection (completeDirection)
import ExactFR.DirectionMatrix (primes)
import ExactFR.Format.Certificate (writeCertificateFile)
import ExactFR.OtherProblems
import ExactFR.Path (pathString, toPath)
import ExactFR.Prediction (Prediction (..), readPrediction)
import ExactFR.Reduce
import ExactFR.ReplayCertificate (problemProvenance)
import ExactFR.Sdpb (sdpb)
import ExactFR.Time (secondsBetween)
import ExactFR.Types
import ExactFR.Verify (independentColumns, wholeSpace)
import Launch (SdpbLaunch (..), highsCommand, sdpbCommand)
import Options (ReduceOptions (..), StepSource (..), StepSources (..), showPrecision)

-- | What the reduction is about.
data Task = MkTask
  { options       :: ReduceOptions
  , file          :: ProblemFile
  , start         :: Start
  , startSubspace :: Subspace
  , started       :: UTCTime
  , folder        :: OsPath
  }

runReduce :: ReduceOptions -> IO ()
runReduce options = do
  file <- timedStep "read the problem" (loadProblemFile options.problem)
  (start, startSubspace) <- case options.start of
    Nothing -> pure (Whole, wholeSpace file.problem)
    Just startFile -> do
      certificate <- loadCertificate file.problem startFile
      independent <- orExit (independentColumns certificate.keptSubspace)
      unless independent $ exitWithMessage "the supplied start has dependent columns"
      pure (FromSubspace certificate.keptSubspace, certificate.keptSubspace)
  started <- getCurrentTime
  folder <- makeAbsolute (fromMaybe (options.output <> toPath ".work") options.work)
  lockingFolder folder $ reduceInFolder MkTask
    { options = options, file = file, start = start, startSubspace = startSubspace
    , started = started, folder = folder }

reduceInFolder :: Task -> IO ()
reduceInFolder task = do
  earlier <- if task.options.resume then readEarlier problem task.start output
    else pure NoEarlierRun
  case earlier of
    Finished certificate -> do
      putStrLn ("resume: " ++ pathString output
        ++ " is a finished reduction of this problem; kept as it is")
      putStrLn (endLine task.start certificate.end (length certificate.steps)
        certificate.keptSubspace
        ++ ", finished earlier")
      putStrLn ("written " ++ pathString output ++ ": " ++ summary certificate)
    Interrupted certificate -> reduceFromEarlier (Just certificate) =<< readInputs task
    NoEarlierRun -> reduceFromEarlier Nothing =<< readInputs task
    NotOurs foreignFile -> do
      -- the file is renamed only now, since it can be one of these inputs
      inputs <- readInputs task
      renamed <- setAside output foreignFile
      putStrLn ("resume: " ++ foreignMessage output renamed foreignFile)
      warnIfFinished problem output renamed foreignFile
      reduceFromEarlier Nothing inputs
  where
    problem = task.file.problem
    output = task.options.output
    reduceFromEarlier interrupted inputs = do
      result <- reduceTask task interrupted inputs
      finished <- getCurrentTime
      putStrLn (endLine task.start result.end (length result.steps) result.keptSubspace
        ++ ", time " ++ secondsBetween task.started finished)
      certificate <- loadCertificate problem output
      putStrLn ("written " ++ pathString output ++ ": " ++ summary certificate)
      reportMemory
      unless (isFinished certificate.end) $ exitWith (ExitFailure 4)

endLine :: Start -> End -> Int -> Subspace -> String
endLine start end numSteps kept = "end: " ++ endText start end ++ ", steps " ++ show numSteps
  ++ ", rows " ++ show (dimensions kept) ++ " (" ++ show (totalDimension kept) ++ ")"

-- | What the search starts from beside the problem.
data Inputs = MkInputs
  { prediction :: Maybe Prediction
  , others     :: [OtherReduction]
  }

readInputs :: Task -> IO Inputs
readInputs task = do
  prediction <- forM task.options.prediction $ \path -> do
    prediction <- readPrediction problem path
      >>= either (\why -> exitWithMessage (pathString path ++ ": " ++ why)) pure
    putStrLn $ "prediction: " ++ prediction.source ++ ", rows "
      ++ show (dimensions prediction.subspace)
      ++ " (" ++ show (totalDimension prediction.subspace) ++ ")"
    pure prediction
  others <- case task.options.stepsOf of
    Nothing -> pure []
    Just given -> do
      unless (task.start == Whole) $
        exitWithMessage "--steps-of starts from the whole space; it cannot be combined with --start"
      mapM otherReduction given.sources
  pure MkInputs { prediction = prediction, others = others }
  where
    problem = task.file.problem
    otherReduction source = do
      other <- loadProblem source.problem
      certificate <- loadCertificate other source.certificate
      unless (certificate.start == Whole) $ exitWithMessage $
        pathString source.certificate
          ++ ": only the steps of a reduction from the whole space can be used"
      pure MkOtherReduction
        { name = pathString (takeFileName source.certificate), offset = source.offset
        , problem = other, steps = certificate.steps }

-- | Reduce, and write the certificate after every step and at the end.
reduceTask :: Task -> Maybe Certificate -> Inputs -> IO ReduceResult
reduceTask task interrupted inputs = do
  command <- sdpbCommand task.options.sdpb
  let settings = MkReduceSettings
        { solver = sdpb command, precisions = task.options.precisions, highs = highsCommand
        , workFolder = task.folder, primes = maybe primes (: primes) task.options.prime
        , maxSteps = task.options.maxSteps, logLine = sayLine, saveProgress = write
        , prediction = inputs.prediction, retryFailed = task.options.retryFailed
        , quotientSteps = True }
  putStrLn $ "reduce " ++ pathString (takeFileName task.options.problem) ++ ": "
    ++ show (sum (Vector.map (.size) problem.blocks)) ++ " rows, " ++ show (numVariables problem)
    ++ " variables; start " ++ show (totalDimension task.startSubspace) ++ " rows"
  before <- case interrupted of
    Just certificate -> do
      putStrLn $ "resume: continuing " ++ pathString task.options.output ++ " after its step "
        ++ show (length certificate.steps) ++ " (end " ++ showEnd certificate.end ++ "), rows "
        ++ show (dimensions certificate.keptSubspace)
      pure (continued certificate)
    Nothing
      | null inputs.others -> pure (beforeFirstStep task.startSubspace)
      | otherwise -> stepsOfOthers settings
  result <- case before.end of
    DualInfeasible -> pure before
    _ -> reduceFrom settings problem before
  write result
  pure result
  where
    problem = task.file.problem
    write result = do
      now <- getCurrentTime
      certificate <- orExit $ assembleCertificate problem
        (Char8.pack (pathString (takeFileName task.options.problem)))
        (provenanceOf task interrupted now) task.start result
      writeCertificateFile task.options.output certificate

    stepsOfOthers settings = do
      let new = variablesWithoutCounterpart problem inputs.others
          complete number = completeDirection settings problem new
            (task.folder </> toPath ("completion" ++ show number))
      unless (null new) $ putStrLn $ "steps of other problems: they lack " ++ show (length new)
        ++ " of the variables here; directions that do not expose here are completed with them"
      transferred <- timedStep "steps of other problems" $ takeStepsOfOthers
        (if null new then Nothing else Just complete) sayLine write problem task.startSubspace
          inputs.others
      putStrLn $ "steps of other problems: " ++ show (length transferred.steps) ++ " taken, rows "
        ++ show (dimensions transferred.keptSubspace) ++ " ("
          ++ show (totalDimension transferred.keptSubspace) ++ ")"
      pure transferred

-- | Notes on how the certificate was made.
provenanceOf :: Task -> Maybe Certificate -> UTCTime -> [(ByteString, ByteString)]
provenanceOf task interrupted now =
  [ ("tool", "exact-fr reduce")
  , ("solver", Char8.pack ("sdpb, " ++ show task.options.sdpb.numProcesses ++ " ranks"))
  , ("precisions", Char8.pack (intercalate "," (map showPrecision task.options.precisions)))
  , ("started", Char8.pack (show task.started))
  , ("written", Char8.pack (show now)) ]
  ++ problemProvenance task.file
  ++ [ ("steps-of", Char8.pack sources.given) | Just sources <- [task.options.stepsOf] ]
  ++ [ resumedProvenance certificate | Just certificate <- [interrupted] ]

-- | A finished reduction that is set aside can be hours lost, so it is mentioned where the error
-- log of a batch job shows it.
warnIfFinished :: Problem -> OsPath -> OsPath -> ForeignFile -> IO ()
warnIfFinished problem output renamed = \case
  OtherProblem certificate | isFinished certificate.end -> forM_
    [ "WARNING: " ++ pathString output ++ " is a FINISHED reduction (end "
      ++ showEnd certificate.end
        ++ ") of a problem file with other bytes"
    , "(sha256 " ++ Char8.unpack certificate.problemHash ++ "; this file's "
      ++ Char8.unpack problem.hash ++ ")."
    , "It is kept as " ++ pathString renamed
      ++ ", and the reduction starts afresh. If the problem is the same up to"
    , "its bytes, `exact-fr replay` of that file on this problem uses its steps and tests its"
    , "witness without solving again." ]
    note
  _ -> pure ()
