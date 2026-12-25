{-# LANGUAGE OverloadedRecordDot #-}

-- | A caller that interrupts 'reduce' also stops the solver and what the solver has started.
module StopTests
  ( stopTests
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (void)
import Data.ByteString.Char8 qualified as ByteString
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory.OsPath (doesFileExist)
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))
import System.Timeout (timeout)
import TestTools (withTemporaryFolder)
import Test.Tasty.QuickCheck hiding (again)
import Toy (twoSteps)

import ExactFR
import ExactFR.Path (toPath)
import ExactFR.Spawn (runLogged)

-- | The solvers given must be able to reduce 'twoSteps'.
stopTests :: Solvers -> IO Property
stopTests good = withTemporaryFolder "exact-fr-stop" $ \folder -> inTime 90 $ do
  let
    -- both write their process ids; the first also starts a process
    waiting = shell folder "echo $$ > \"$PIDS/solver\"; sleep 300 & echo $! > \"$PIDS/child\"; wait"
    stubborn =
      shell folder
      "echo $$ > \"$PIDS/stubborn\"; trap '' TERM; for i in $(seq 120); do sleep 1; done"
    pid name = folder </> toPath name
  (result, seconds) <- timed (timeout 3_000_000 (reduce good { sdpb = waiting } (const (pure ()))
    (folder </> toPath "work") twoSteps))
  left <- traverse (isRunning . pid) ["solver", "child"]
  again <- reduce good (const (pure ())) (folder </> toPath "work") twoSteps
  (stopped, longer) <- timed (timeout 1_000_000
    (runLogged folder stubborn [] (folder </> toPath "log")))
  stubbornLeft <- isRunning (pid "stubborn")
  pure $ conjoin
    [ counterexample "interrupted" (isNothing result)
    , counterexample ("after " <> show seconds <> " s") (seconds < 10)
    , counterexample "the solver and its child are gone" (left === [Just False, Just False])
    , counterexample "the folder can be used again" $ case again of
        Reduced _ -> property True
        _         -> property False
    , counterexample "a solver that ignores SIGTERM" $ conjoin
        [ isNothing stopped === True, stubbornLeft === Just False
        , counterexample ("after " <> show longer <> " s") (longer < 20) ] ]

-- | The test runs in a thread of its own, which is left behind if it has not ended after this
-- number of seconds: when a solver cannot be stopped, the thread that waits for it cannot be
-- interrupted.
inTime :: Int -> IO Property -> IO Property
inTime seconds test = do
  ended <- newEmptyMVar
  void (forkIO (try test >>= putMVar ended))
  result <- timeout (seconds * 1_000_000) (takeMVar ended)
  case result of
    Nothing              -> pure (counterexample ("not finished after " <> show seconds <> " s")
      False)
    Just (Left failure)  -> throwIO (failure :: SomeException)
    Just (Right stopped) -> pure stopped

shell :: OsPath -> String -> Command
shell folder script = MkCommand
  { executable = toPath "sh", arguments = [toPath "-c", toPath script, toPath "sh"]
  , environmentVariables = Map.singleton (toPath "PIDS") folder }

timed :: IO a -> IO (a, Double)
timed action = do
  before <- getCurrentTime
  result <- action
  after <- getCurrentTime
  pure (result, realToFrac (diffUTCTime after before))

-- | Whether the process whose id is in the file is running; nothing if there is no such file.
isRunning :: OsPath -> IO (Maybe Bool)
isRunning file = do
  started <- doesFileExist file
  if not started then pure Nothing else do
    pid <- ByteString.unpack . ByteString.strip <$> File.readFile' file
    let status = toPath ("/proc/" <> pid <> "/status")
    exists <- doesFileExist status
    if not exists then pure (Just False) else do
      text <- File.readFile' status
      -- a process that has ended can stay in the table until its parent asks for its exit code
      pure (Just (not (any (\line -> take 2 (ByteString.words line) == [ByteString.pack "State:"
        , ByteString.pack "Z"]) (ByteString.lines text))))
