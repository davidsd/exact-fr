{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | Records the answers of the real solvers on the problems of "Toy" for the tests, with the
-- problems and the certificates as files for exact-fr-check: the program
-- exact-fr-record FOLDER [SDPB-ENVIRONMENT].
module Main (main) where

import Data.Maybe (listToMaybe)
import Data.Text.IO qualified as Text
import Launch (SdpbLaunch (..), highsCommand, sdpbCommand)
import System.Environment (getArgs)
import System.OsPath ((</>))
import Toy (commonKernel, noDualSolution, twoSteps)

import ExactFR
import ExactFR.Path (toPath)

main :: IO ()
main = getArgs >>= \case
  folder : environment | length environment <= 1 -> do
    sdpb <- sdpbCommand (MkSdpbLaunch Nothing (toPath <$> listToMaybe environment) 1)
    let record name problem = do
          let subfolder = toPath folder </> toPath name
          _ <- reduce MkSolvers { highs = keepingAnswers highsCommand, sdpb = sdpb } Text.putStrLn
            subfolder problem
          writeProblem (subfolder </> toPath "problem.qsdp") problem
    record "two-steps" twoSteps
    record "no-dual-solution" noDualSolution
    record "common-kernel" commonKernel
  _ -> ioError (userError "usage: exact-fr-record FOLDER [SDPB-ENVIRONMENT]")
  where
    -- several linear programs are solved in one folder: keep each solution under the hash of
    -- its problem
    keepingAnswers highs = MkCommand
      { executable = toPath "sh"
      , arguments =
          [ toPath "-c", toPath "\"$@\" && cp lp.sol lp-$(sha256sum lp.lp | cut -c1-16).sol"
          , toPath "sh", highs.executable ]
      , environmentVariables = mempty }
