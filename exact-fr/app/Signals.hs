{-# LANGUAGE OverloadedRecordDot #-}

-- | What the command-line program does when it is told to stop (by @kill@, @timeout@, Ctrl-C, a
-- batch system, or a terminal that is closed). The solver runs in a process group of its own and
-- would go on without it.
module Signals
  ( stoppingSolvers
  ) where

import Control.Concurrent (forkIO, myThreadId, threadDelay, throwTo)
import Control.Exception
  (Exception (..), asyncExceptionFromException, asyncExceptionToException, handle)
import Control.Monad (forever, unless, void)
import Data.Bits (testBit)
import Data.ByteString.Char8 qualified as ByteString
import Data.Foldable (for_)
import Numeric (readHex)
import System.File.OsPath qualified as File
import System.IO (hFlush, stdout)
import System.Posix.Signals
  (Handler (..), Signal, installHandler, raiseSignal, sigHUP, sigINT, sigTERM)

import ExactFR.Path (toPath)

newtype Stopped = MkStopped Signal
  deriving stock Show

instance Exception Stopped where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

-- | Run the program so that SIGTERM, SIGHUP and SIGINT (Ctrl-C) first stop a running solver and
-- then end the program, as they do without this. An exact computation cannot be interrupted: if the
-- program has not ended after this number of seconds, it is ended all the same (no solver is
-- running then).
stoppingSolvers :: Int -> IO a -> IO a
stoppingSolvers seconds program = do
  main <- myThreadId
  for_ [sigTERM, sigHUP, sigINT] $ \signal -> do
    ignored <- isIgnored signal
    let stop = do
          void (forkIO (threadDelay (seconds * 1_000_000) >> dieFrom signal))
          throwTo main (MkStopped signal)
    unless ignored (void (installHandler signal (Catch stop) Nothing))
  handle (\(MkStopped signal) -> hFlush stdout >> dieFrom signal) program

-- | End this process by the signal, as if it had not been caught.
dieFrom :: Signal -> IO a
dieFrom signal = do
  void (installHandler signal Default Nothing)
  raiseSignal signal
  forever (threadDelay 1_000_000)

-- | Whether this process was started with the signal ignored, as @nohup@ does with SIGHUP.
isIgnored :: Signal -> IO Bool
isIgnored signal = do
  status <- ByteString.lines <$> File.readFile' (toPath "/proc/self/status")
  pure $ case [ mask | line <- status, [name, value] <- [ByteString.words line]
              , name == ByteString.pack "SigIgn:"
                     , (mask, "") <- readHex (ByteString.unpack value) ] of
    mask : _ -> testBit (mask :: Integer) (fromIntegral signal - 1)
    []       -> False
