{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | 'runLogged': where the command runs, what it sees, and what comes back.
module SpawnTests (spawnTests) where

import Data.ByteString.Char8 qualified as ByteString
import Data.Map.Strict qualified as Map
import System.Directory.OsPath (createDirectory, doesFileExist)
import System.Exit (ExitCode (..))
import System.File.OsPath qualified as File
import System.OsPath ((</>))
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck (conjoin, counterexample, (===))

import ExactFR.Path (pathString, toPath)
import ExactFR.Spawn (Command (..), command, runLogged)
import TestTools (checks, withTemporaryFolder)

spawnTests :: TestTree
spawnTests = checks "starting a command" $ withTemporaryFolder "exact-fr-spawn" $ \root -> do
  let
    folder = root </> toPath "folder"
    logFile = root </> toPath "log"
    shell = (command (toPath "sh")) { environmentVariables = Map.fromList
      [(toPath "EFR_A", toPath "x y"), (toPath "EFR_B", mempty)] }
    run script = runLogged folder shell [toPath "-c", toPath script] logFile
  createDirectory folder
  good <- run "pwd; echo \"[$EFR_A][${EFR_B-unset}]\" >&2; cat; touch here"
  output <- ByteString.lines <$> File.readFile' logFile
  inFolder <- doesFileExist (folder </> toPath "here")
  failed <- run "exit 7"
  killed <- run "kill -9 $$"
  absent <- runLogged folder (command (toPath "no-such-program-efr")) [] logFile
  pure $ conjoin
    [ counterexample "folder, environment and output" $
        (good, output, inFolder) === (ExitSuccess, [ByteString.pack (pathString folder), "[x y][]"]
                                     , True)
    , counterexample "a failure" (failed === ExitFailure 7)
    , counterexample "a signal" (killed === ExitFailure (-9))
    , counterexample "no such program" (absent === ExitFailure 127) ]
