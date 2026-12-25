-- | What a signal does to the program. The signal ends the process that gets it, so the test suite
-- starts itself once more for each one.
module SignalTests
  ( signalTests
  , stopWithSignal
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (uninterruptibleMask_)
import Signals (stoppingSolvers)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.OsPath ((</>))
import System.Posix.Signals (raiseSignal, sigHUP, sigINT, sigTERM)
import System.Timeout (timeout)
import TestTools (checks, withTemporaryFolder)
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck

import ExactFR.Path (toPath)
import ExactFR.Spawn (command, runLogged)

-- | Each signal ends the program after the seconds given, although its computation cannot be
-- interrupted.
signalTests :: TestTree
signalTests = checks "a signal ends the program in time" $ withTemporaryFolder "exact-fr-signals" $
  \folder -> do
  suite <- toPath <$> getExecutablePath
  let
    ended signal = timeout 20_000_000 $
      runLogged folder (command suite) [toPath "stop-with-signal", toPath (show signal)]
        (folder </> toPath "log")
  conjoin <$> traverse
    (\signal -> counterexample ("signal " <> show signal)
      . (=== Just (ExitFailure (negate (fromIntegral signal)))) <$> ended signal)
    [sigINT, sigTERM, sigHUP]

-- | What the second process does: it gets the signal in a computation of a minute that nothing
-- can interrupt.
stopWithSignal :: String -> IO ()
stopWithSignal signal = stoppingSolvers 1 $ uninterruptibleMask_ $ do
  raiseSignal (read signal)
  threadDelay 60_000_000
