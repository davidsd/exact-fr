{-# LANGUAGE OverloadedStrings #-}

-- | The program exact-fr-check. The README has its use and its exit codes.
module Main (main) where

import Data.Text (Text)
import Data.Text.IO.Utf8 qualified as Utf8
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)
import System.OsPath (encodeFS)

import ExactFRCheck.Check (checkFiles, exitCode, renderVerdict)
import ExactFRCheck.SelfTest (selfTest)

main :: IO ()
main = do
  either (stopWith 3 . ("the test of itself failed: " <>)) pure selfTest
  getArgs >>= \case
    ["--self-test"] -> Utf8.putStrLn "exact-fr-check: self-test passed"
    [problem, certificate] -> do
      problemPath <- encodeFS problem
      certificatePath <-
        if certificate == "-" then pure Nothing else Just <$> encodeFS certificate
      verdict <- checkFiles problemPath certificatePath
      Utf8.putStr (renderVerdict verdict)
      case exitCode verdict of
        0 -> pure ()
        code -> exitWith (ExitFailure code)
    _ -> stopWith 2 usage

stopWith :: Int -> Text -> IO ()
stopWith code message = do
  Utf8.hPutStrLn stderr ("exact-fr-check: " <> message)
  exitWith (ExitFailure code)

usage :: Text
usage = "usage: exact-fr-check PROBLEM.qsdp CERTIFICATE.qcert (- for the standard input)\n"
  <> "       exact-fr-check --self-test"
