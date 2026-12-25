{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}

-- | The command line: what is understood, and that everything else is refused with exit code 2.
module OptionsTests
  ( optionsTests
  ) where

import Launch (SdpbLaunch (..))
import Options
import Options.Applicative (ParserResult (..), renderFailure)
import System.Exit (ExitCode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import ExactFR.ObjectiveProgram (Extremum (..))
import ExactFR.Path (toPath)
import ExactFR.Reduce (defaultPrecisions)
import ExactFR.Types (Precision (..))

optionsTests :: TestTree
optionsTests = testGroup "the command line"
  [ testGroup "understood"
      [ testCase arguments $ case parseOptions (words arguments) of
          Success command -> command @?= expected
          Failure failure -> assertFailure (fst (renderFailure failure "exact-fr"))
          CompletionInvoked _ -> assertFailure "a completion"
      | (arguments, expected) <- understood ]
  , testGroup "refused" [ testCase arguments (arguments `endsWith` ExitFailure 2)
                        | arguments <- refused ]
  , testGroup "help" [ testCase arguments (arguments `endsWith` ExitSuccess)
                     | arguments <- ["--help", "reduce --help"] ]
  ]
  where
    endsWith arguments code = exitCode (words arguments) @?= Just code
    exitCode arguments = case parseOptions arguments of
      Failure failure -> Just (snd (renderFailure failure "exact-fr"))
      _ -> Nothing

understood :: [(String, Subcommand)]
understood =
  [ ("reduce P OUT", Reduce plain)
  , ( "reduce P OUT --resume --work w --cores 8 --sdpb dir --sdpb-environment env.sh"
        <> " --precisions 160:15,256:30 --resume --retry-failed"
    , Reduce plain
        { resume = True, retryFailed = True, work = Just (toPath "w")
        , sdpb = MkSdpbLaunch (Just (toPath "dir")) (Just (toPath "env.sh")) 8
        , precisions = [MkPrecision 160 15, MkPrecision 256 30] })
  , ( "reduce --max-steps 0 P --start S OUT --prime 5"
    , Reduce plain { maxSteps = Just 0, start = Just (toPath "S"), prime = Just 5 })
  , ( "reduce P OUT --prediction T.face --steps-of A:B,C:D:3"
    , Reduce plain
        { prediction = Just (toPath "T.face")
        , stepsOf = Just $ MkStepSources "A:B,C:D:3"
            [ MkStepSource (toPath "A") (toPath "B") 0, MkStepSource (toPath "C") (toPath "D") 3 ]
        })
  , ("certify P C OUT", Certify certified)
  , ( "certify P C OUT --solution d --symmetry off --reserve-factor 0"
    , Certify certified { solution = Just (toPath "d"), symmetry = False, reserveFactor = 0 })
  , ("prove-minimal P C OUT --dual d", ProveMinimal MkProveMinimalOptions
      { problem = problemFile, certificate = certificateFile, output = out, dual = toPath "d" })
  , ("replay P C", replaying Nothing)
  , ("replay P C OUT", replaying (Just (MkReplayOutput out Nothing)))
  , ("replay P C OUT --parent Q", replaying (Just (MkReplayOutput out (Just (toPath "Q")))))
  , ("status C", Status (MkStatusOptions certificateFile Nothing))
  , ("status C P", Status (MkStatusOptions certificateFile (Just problemFile)))
  , ( "solver-file P C OUT --precision 256:30 --objective a:b.obj:r1 --sense max"
    , SolverFile $ MkSolverFileOptions problemFile certificateFile out (MkPrecision 256 30) 1000
        True (Just (MkNamedObjective (toPath "a:b.obj") "r1")) Maximum)
  , ( "solver-file P C OUT"
    , SolverFile $ MkSolverFileOptions problemFile certificateFile out (MkPrecision 128 15) 1000
        True Nothing Minimum)
  , ("shared-memory-limit", SharedMemoryLimit)
  , ("solver-error LOG", SolverError (MkSolverErrorOptions (toPath "LOG") 0))
  , ("solver-error LOG 120", SolverError (MkSolverErrorOptions (toPath "LOG") 120))
  , ("face-hash P C", FaceHash (MkFaceHashOptions problemFile certificateFile))
  , ("convert-problem P OUT", ConvertProblem (MkConvertProblemOptions problemFile out))
  ]
  <>
  [ ("reduce P OUT --prime " <> show prime, Reduce plain { prime = Just prime })
  | prime <- [3, 41, 4611686018427387847, 9223372036854775783] ]
  where
    problemFile = toPath "P"
    certificateFile = toPath "C"
    out = toPath "OUT"
    replaying = Replay . MkReplayOptions problemFile certificateFile
    onPath = MkSdpbLaunch Nothing Nothing 1
    plain = MkReduceOptions
      { problem = problemFile, output = out, start = Nothing, work = Nothing
      , maxSteps = Nothing, precisions = defaultPrecisions, prime = Nothing, sdpb = onPath
      , prediction = Nothing, stepsOf = Nothing, resume = False, retryFailed = False }
    certified = MkCertifyOptions
      { problem = problemFile, certificate = certificateFile, output = out, work = Nothing
      , sdpb = onPath, precisions = defaultPrecisions, reserveFactor = 1000, symmetry = True
      , solution = Nothing }

refused :: [String]
refused =
  [ "", "reduse P OUT", "reduce P", "reduce P OUT stray", "reduce P OUT --resme"
  , "reduce P OUT --max-step 1"
  , "reduce P OUT --precisions 1", "reduce P OUT --precisions 128:15,"
  , "reduce P OUT --steps-of A", "reduce P OUT --steps-of A:B:18446744073709551617"
  , "certify P C", "certify P C OUT --symmetry no", "prove-minimal P C OUT"
  , "replay P C --parent Q", "status", "solver-error LOG x", "solver-file P C O --sense up"
  ]
  <>
  [ "reduce P OUT --cores " <> number | number <- ["", "two", "-1", "2x", "99999999999999999999"] ]
  <>
  -- 3215031751 passes the test of Miller and Rabin with the bases 2, 3, 5 and 7, and the last one
  --    is a prime above 2^63
  [ "reduce P OUT --prime " <> number
  | number <- ["0", "1", "2", "4", "1681", "3215031751", "9223372036854775837"] ]
