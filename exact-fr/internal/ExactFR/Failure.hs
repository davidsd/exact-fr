{-# LANGUAGE StrictData #-}

-- | The exception with which a computation ends that cannot go on.
module ExactFR.Failure
  ( ReductionFailure (..)
  , failWith
  , orFail
  ) where

import Control.Exception (Exception (..), throwIO)
import Data.Text (Text)
import Data.Text qualified as Text
import System.OsPath (OsPath)

import ExactFR.Path (pathString)

-- | Nothing is known after it that was not known before. The steps taken so far are in the
-- certificate.
data ReductionFailure
  = -- | HiGHS could not be started or gave no solution: why, and the file with what it wrote.
    HighsFailed Text OsPath
  | -- | SDPB could not be started: why, and the file with what it or its launcher wrote.
    SdpbNotStarted Text OsPath
  | -- | SDPB gave no solution at any precision, and never named a numerical reason: why it failed
    -- the last time, with its own error message or else the last lines of its log, and the log.
    SdpbFailed Text OsPath
  | -- | An exact computation could not be done.
    ComputationFailed Text
  deriving stock (Eq, Show)

instance Exception ReductionFailure where
  displayException = \case
    HighsFailed why logFile -> "HiGHS " <> Text.unpack why <> " (see " <> pathString logFile <> ")"
    SdpbNotStarted why logFile ->
      "SDPB could not be started: " <> Text.unpack why <> " (see " <> pathString logFile <> ")"
    SdpbFailed why logFile ->
      "SDPB failed: " <> Text.unpack why <> " (see " <> pathString logFile <> ")"
    ComputationFailed why -> Text.unpack why

-- | Throw 'ComputationFailed'.
failWith :: String -> IO a
failWith = throwIO . ComputationFailed . Text.pack

orFail :: Either String a -> IO a
orFail = either failWith pure
