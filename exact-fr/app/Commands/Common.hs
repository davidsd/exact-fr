{-# LANGUAGE OverloadedRecordDot #-}

-- | What several commands of the program do.
module Commands.Common
  ( -- * Files
    loadProblem
  , loadProblemFile
  , loadCertificate
  , requireSameProblem
  , writeAndReadBack
  , lockingFolder
    -- * Messages
  , exitWithMessage
  , orExit
  , note
  , sayLine
  , timedStep
  , reportMemory
    -- * Certificates in words
  , summary
  , endText
  , onSuppliedStart
  ) where

import Control.Exception (catch, displayException)
import Control.Monad (unless, when)
import Data.ByteString.Char8 qualified as Char8
import Data.Maybe (isJust)
import GHC.Stats (getRTSStats, getRTSStatsEnabled, max_live_bytes, max_mem_in_use_bytes)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.OsPath (OsPath)

import ExactFR.Checkpoint (FolderInUse, withLockedFolder)
import ExactFR.Format.Certificate (readCertificateFile, writeCertificateFile)
import ExactFR.Format.Problem (readProblemFile)
import ExactFR.Path (pathString)
import ExactFR.Time (timed)
import ExactFR.Types

loadProblemFile :: OsPath -> IO ProblemFile
loadProblemFile file = readProblemFile file >>= either (failedIn file) pure

loadProblem :: OsPath -> IO Problem
loadProblem file = (.problem) <$> loadProblemFile file

loadCertificate :: Problem -> OsPath -> IO Certificate
loadCertificate problem file = readCertificateFile problem file >>= either (failedIn file) pure

failedIn :: OsPath -> String -> IO a
failedIn file why = exitWithMessage (pathString file ++ ": " ++ why)

-- | A certificate speaks only of the problem that it names.
requireSameProblem :: Problem -> Certificate -> OsPath -> IO ()
requireSameProblem problem certificate file =
  unless (certificate.problemHash == problem.hash) $
    exitWithMessage (pathString file ++ " is not a certificate of this problem: replay it first")

writeAndReadBack :: Problem -> OsPath -> Certificate -> IO ()
writeAndReadBack problem file certificate = do
  writeCertificateFile file certificate
  readBack <- loadCertificate problem file
  unless (readBack == certificate) $
    exitWithMessage "the written certificate does not read back as the same one"

-- | Keep other processes out of the work folder during the action.
lockingFolder :: OsPath -> IO a -> IO a
lockingFolder folder action = withLockedFolder note folder action
  `catch` \inUse -> exitWithMessage $
  displayException (inUse :: FolderInUse)
    ++ " (one process per work folder; wait for it to end, or give this run another --work)"

-- | End the program with a message and the exit code 2.
exitWithMessage :: String -> IO a
exitWithMessage message = note message >> exitWith (ExitFailure 2)

orExit :: Either String a -> IO a
orExit = either exitWithMessage pure

-- | A line on the standard error output.
note :: String -> IO ()
note message = hPutStrLn stderr ("exact-fr: " ++ message)

-- | A line of the log, which is seen at once.
sayLine :: String -> IO ()
sayLine message = putStrLn message >> hFlush stdout

-- | Run an action, evaluate its result, and say how long it took.
timedStep :: String -> IO a -> IO a
timedStep what action = do
  (result, time) <- timed action
  note (what ++ ": " ++ time)
  pure result

reportMemory :: IO ()
reportMemory = do
  enabled <- getRTSStatsEnabled
  when enabled $ do
    stats <- getRTSStats
    let mebibytes bytes = show (bytes `div` 1048576) ++ " MiB"
    note $ "memory: at most " ++ mebibytes (max_live_bytes stats) ++ " live, "
      ++ mebibytes (max_mem_in_use_bytes stats) ++ " in use (Haskell heap)"

-- | One line about a certificate.
summary :: Certificate -> String
summary certificate =
  "steps " ++ show (length certificate.steps) ++ ", kept rows "
    ++ show (dimensions certificate.keptSubspace)
  ++ ", end " ++ endText certificate.start certificate.end
  ++ foldMap (\bound -> ", bound " ++ show (fromRational bound.value :: Double))
    certificate.outcome.bound
  ++ (if isJust certificate.outcome.pointOnKept then ", point on the kept rows" else "")
  ++ ", facehash " ++ maybe "none" Char8.unpack certificate.faceHash

-- | The end, and how far it reaches. From a supplied start, 'Minimal' says nothing about what the
-- start leaves out, and 'DualInfeasible' only that no Y on the supplied subspace satisfies the
-- equations.
endText :: Start -> End -> String
endText start end = showEnd end ++ case end of
  Minimal _ -> onSuppliedStart start
  DualInfeasible -> onSuppliedStart start
  _ -> ""

onSuppliedStart :: Start -> String
onSuppliedStart = \case
  Whole -> ""
  FromSubspace _ -> " (on the supplied rows only)"
