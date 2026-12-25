-- | The tests of the library and of the program. The library's exact linear algebra is compared
-- with slow versions of the same algorithms in plain Haskell, each exact check is given input that
-- it must refuse, and whole reductions run with recorded answers of the solvers.
--
-- Some tests need the program, or a program that gets a signal or runs out of memory, as a process
-- of its own. For them the suite starts itself again.
module Main (main) where

import System.Environment (getArgs)
import System.IO (hSetEncoding, stdout, utf8)
import Test.Tasty (defaultMain, localOption, testGroup)
import Test.Tasty.Runners (NumThreads (..))

import CheckpointTests (checkpointTests)
import CommandsTests (commandsTests, runProgram)
import ExactCheckTests (exactCheckTests)
import FormatTests (formatTests)
import LaunchTests (launchTests)
import LibraryTests (libraryTests)
import LinearAlgebraTests (linearAlgebraTests)
import NewProblemTests (newProblemTests)
import MemoryTests (memoryTests, runOutOfMemory)
import OptionsTests (optionsTests)
import ParallelTests (parallelTests)
import PrecisionTests (precisionTests)
import SdpbTests (sdpbTests)
import SignalTests (signalTests, stopWithSignal)
import SpawnTests (spawnTests)
import SymmetryTests (symmetryTests)

main :: IO ()
main = getArgs >>= \case
  ["stop-with-signal", signal] -> stopWithSignal signal
  ["run-out-of-memory", place] -> runOutOfMemory place
  "program" : arguments -> runProgram arguments
  _ -> do
    hSetEncoding stdout utf8
    -- one test at a time: some of them change the environment of the process
    defaultMain $ localOption (NumThreads 1) $ testGroup "exact-fr"
      [ linearAlgebraTests
      , formatTests
      , newProblemTests
      , symmetryTests
      , exactCheckTests
      , precisionTests
      , sdpbTests
      , checkpointTests
      , parallelTests
      , spawnTests
      , signalTests
      , memoryTests
      , launchTests
      , libraryTests
      , optionsTests
      , commandsTests
      ]
