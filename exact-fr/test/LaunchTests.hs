{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Which programs are started as the solvers. They are stand-ins, on a PATH of our own.
module LaunchTests
  ( launchTests
  ) where

import Control.Exception (bracket_)
import Data.ByteString.Char8 (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.Foldable (for_)
import Launch (SdpbLaunch (..), highsCommand, sdpbCommand)
import System.Directory.OsPath (createDirectory, getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (getEnv, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))
import TestTools (checks, withTemporaryFolder)
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck

import ExactFR.Path (pathString, toPath)
import ExactFR.Spawn (Command (..), runLogged)

launchTests :: TestTree
launchTests = checks "the programs that are started as the solvers" $
  withTemporaryFolder "exact-fr-launch" $ \folder -> do
  path <- getEnv "PATH"
  let
    programs = folder </> toPath "programs"
    given = folder </> toPath "given"
    environmentFile = folder </> toPath "environment.sh"
    started place environment ranks = do
      sdpb <- sdpbCommand (MkSdpbLaunch place environment ranks)
      code <- runLogged folder sdpb [toPath "-s", toPath "problem"] (folder </> toPath "log")
      text <- File.readFile' (folder </> toPath "log")
      pure (code, ByteString.lines text)
    ran place mark ranks =
      (ExitSuccess, [ByteString.pack (pathString (place </> toPath "sdpb")) <> " " <> mark <> " "
        <> ranks <> " -s problem"])
  mapM_ createDirectory [programs, given]
  File.writeFile' environmentFile "export MARK=sourced\n"
  -- mpirun --oversubscribe --host HOST -np RANKS SDPB ARGUMENTS
  program (programs </> toPath "mpirun")
    "ranks=$5; shift 5; sdpb=$1; shift; exec \"$sdpb\" \"$ranks\" \"$@\"\n"
  for_ [programs, given] $ \place -> program (place </> toPath "sdpb")
    "echo \"$0\" \"${MARK:-nothing}\" \"$@\"\n"
  let with variables = withVariables (("MARK", Nothing) : variables)
      ours = ("PATH", Just (pathString programs <> ":" <> path))
  fromPath <- with [ours] (started Nothing Nothing 2)
  fromFolder <- with [ours] (started (Just given) Nothing 1)
  sourced <- with [ours] (started (Just given) (Just environmentFile) 1)
  File.writeFile' environmentFile ("export MARK=sourced PATH="
    <> ByteString.pack (pathString programs) <> ":$PATH\n")
  -- the folders of bash and its tools only: no sdpb there
  pathSourced <- with [("PATH", Just "/usr/bin:/bin")] (started Nothing (Just environmentFile) 1)
  noEnvironment <- with [ours] (started Nothing (Just (folder </> toPath "absent.sh")) 1)
  missing <- with [("PATH", Just "/usr/bin:/bin")] (started Nothing Nothing 1)
  pure $ conjoin
    [ counterexample "HiGHS" ((pathString highsCommand.executable, length highsCommand.arguments)
      === ("highs", 0))
    , counterexample "sdpb on the PATH" (fromPath === ran programs "nothing" "2")
    , counterexample "sdpb in a folder" (fromFolder === ran given "nothing" "1")
    , counterexample "an environment file" (sourced === ran given "sourced" "1")
    , counterexample "sdpb on the PATH of the environment file" (pathSourced
      === ran programs "sourced" "1")
    , counterexample "an environment file that is not there" (fst noEnvironment =/= ExitSuccess)
    , counterexample "no sdpb" (missing === (ExitFailure 127, ["sdpb not found: sdpb"])) ]

program :: OsPath -> ByteString -> IO ()
program file text = do
  File.writeFile' file ("#!/bin/bash\n" <> text)
  setPermissions file . setOwnerExecutable True =<< getPermissions file

-- | Set these environment variables, or unset them, during the action.
withVariables :: [(String, Maybe String)] -> IO a -> IO a
withVariables variables action = do
  before <- traverse (\(name, _) -> (,) name <$> lookupEnv name) variables
  bracket_ (mapM_ set variables) (mapM_ set before) action
  where
    set (name, value) = maybe (unsetEnv name) (setEnv name) value
