{-# LANGUAGE OverloadedRecordDot #-}

-- | What is taken over from an earlier run of SDPB in the same folder, and which output is a
-- solution. SDPB is a stand-in, a shell script.
module SdpbTests
  ( sdpbTests
  ) where

import Data.ByteString.Char8 qualified as Char8
import System.Directory.OsPath (createDirectory)
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))
import TestTools (checks, withTemporaryFolder)
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck hiding (again)

import ExactFR.Path (toPath)
import ExactFR.Sdpb (sdpb)
import ExactFR.Solver
import ExactFR.Spawn (Command (..), command)
import ExactFR.Types (Precision (..))

sdpbTests :: TestTree
sdpbTests = checks "the files of SDPB" $ withTemporaryFolder "exact-fr-sdpb" $ \root ->
  conjoin <$> traverse (\(name, test) -> counterexample name <$> test (root </> toPath name))
    [ ("old-output", oldOutput), ("old-checkpoint", oldCheckpoint), ("cut-output", cutOutput) ]

-- | A solution is used again for the same problem at the same precision. For another precision or
-- another problem it must not be taken for the result of an SDPB that wrote nothing.
oldOutput :: OsPath -> IO Property
oldOutput folder = do
  solve <- solverIn folder
  first <- solve problemA low (writes solution)
  again <- solve problemA low fails
  higher <- solve problemA high fails
  _ <- solve problemA low (writes solution)
  other <- solve problemB low fails
  pure ((first, again, higher, other) === (solved, solved, Nothing, Nothing))

-- | A checkpoint that an interrupted run left is given to the next one only for the same problem
-- and precision.
oldCheckpoint :: OsPath -> IO Property
oldCheckpoint folder = do
  solve <- solverIn folder
  let interrupted = "mkdir sdpb-ck; echo > sdpb-ck/checkpoint; exit 1"
      continuing = "test -e sdpb-ck/checkpoint || exit 1; " <> writes solution
  _ <- solve problemA low interrupted
  same <- solve problemA low continuing
  _ <- solve problemB low interrupted
  higher <- solve problemB high continuing
  _ <- solve problemB low interrupted
  other <- solve problemA low continuing
  pure ((same, higher, other) === (solved, Nothing, Nothing))

-- | Every file must be there up to its last line end, and out.txt must state both objectives.
cutOutput :: OsPath -> IO Property
cutOutput root = do
  createDirectory root
  results <- traverse
    (\(name, output) -> do
      solve <- solverIn (root </> toPath name)
      counterexample name . (=== Nothing) <$> solve problemA low (writes output))
    [ ("x", solution { xText = "1 1\\n0.5" })
    , ("Y", solution { yText = "1 1\\n0.2" })
    , ("no-Y", solution { yText = "" })
    , ("no-objective", solution { reportText = "terminateReason = " <> optimal <> ";\\n" }) ]
  pure (conjoin results)

-- | The files of a solution, as printf takes them.
data Output = MkOutput { reportText :: String, xText :: String, yText :: String }

solution :: Output
solution = MkOutput
  { reportText = "terminateReason = " <> optimal
      <> ";\\nprimalObjective = 0.5;\\ndualObjective = 0.5;\\n"
  , xText = "1 1\\n0.5\\n", yText = "1 1\\n0.25\\n" }

optimal :: String
optimal = "\"found primal-dual optimal solution\""

-- | What the solver returns for 'solution': x and Y.
solved :: Maybe ([Rational], [[[Rational]]])
solved = Just ([0.5], [[[0.25]]])

-- | A script that writes these files where SDPB does.
writes :: Output -> String
writes output = concat
  [ "mkdir -p sdpb-out; "
  , concat [ "printf '" <> text <> "' > sdpb-out/" <> file <> "; "
           | (file, text) <- [ ("out.txt", output.reportText), ("x.txt", output.xText)
                             , ("Y_matrix_0.txt", output.yText) ] ] ]

fails :: String
fails = "exit 1"

low, high :: Precision
low = MkPrecision 128 15
high = MkPrecision 256 30

-- | Two problems in SDPA's format with one variable and one block.
problemA, problemB :: String
problemA = "1\n1\n1\n1.0e+0\n0 1 1 1 5.0e-1\n1 1 1 1 1.0e+0\n"
problemB = "1\n1\n1\n2.0e+0\n0 1 1 1 5.0e-1\n1 1 1 1 1.0e+0\n"

-- | Solve this problem in the folder, at this precision, with this script as SDPB. 'Nothing': there
-- was no solution.
solverIn
  :: OsPath -> IO (String -> Precision -> String -> IO (Maybe ([Rational], [[[Rational]]])))
solverIn folder = do
  createDirectory folder
  pure $ \problem precision script -> do
    let problemFile = folder </> toPath "problem.dat-s"
        solver = sdpb (command (toPath "sh")) { arguments = map toPath ["-c", script, "sdpb"] }
    File.writeFile' problemFile (Char8.pack problem)
    result <- solver.solve
      MkSolveRequest { problemFile = problemFile, workFolder = folder, precision = precision }
    pure $ case result of
      Solved found -> Just (found.x, found.y)
      _ -> Nothing
