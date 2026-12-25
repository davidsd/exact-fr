{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE StrictData          #-}

-- | SDPB's error messages.
module ExactFR.SdpbLog
  ( SolverError (..)
  , SolverErrorKind (..)
  , solverErrorIn
  , solverErrorAfter
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Data.Text.Encoding.Error (lenientDecode)
import System.File.OsPath qualified as File
import System.OsPath (OsPath)

-- | Why SDPB left no result.
data SolverError = MkSolverError
  { kind    :: SolverErrorKind
    -- | One line without @|@, as certificates and "ExactFR.FailureMarker" need it.
  , message :: String
  }

data SolverErrorKind
  = -- | A matrix lost its positive definiteness in a Cholesky factorization: the one failure that
    -- belongs to the problem and the precision, so that the same solve would fail again. (A phrase
    -- that is not recognized costs one more solve.)
    LostPositivity
  | -- | SDPB stopped on its checkpoint: the files were cut short, or written by another number of
    -- processes.
    CheckpointRefused
  | -- | Lack of memory, a full disk or a crash, say.
    OtherError
  deriving stock (Eq, Show)

-- | The error in the output of one launch.
solverErrorIn :: ByteString -> SolverError
solverErrorIn = describe . textLines

-- | The error in a file to which several launches append: that of the last one, in the part after
-- so many bytes.
solverErrorAfter :: Int -> OsPath -> IO SolverError
solverErrorAfter numBytes file =
  describe . lastLaunch . textLines . Char8.drop numBytes <$> File.readFile' file
  where
    lastLaunch logLines = case break isStart (reverse logLines) of
      (afterStart, _ : _) -> reverse afterStart
      (_, []) -> logLines
    isStart line = "Start SDPB" `Text.isSuffixOf` Text.stripEnd line

-- | A program can be killed in the middle of a character.
textLines :: ByteString -> [Text]
textLines = Text.lines . Encoding.decodeUtf8With lenientDecode

describe :: [Text] -> SolverError
describe logLines = MkSolverError
  { kind = kindOf (dropWhile (not . isErrorReport) logLines), message = messageOf logLines }

kindOf :: [Text] -> SolverErrorKind
kindOf errorLines
  | says ["not positive definite", "not numerically HPD"] = LostPositivity
  -- A failed rename while saving mentions checkpoint.json too. Only the JSON parser gives a line
  -- number in parentheses. A binary read can also fail for lack of memory, so these are the
  -- specific errors.
  | says [ "Corrupted binary checkpoint file", "Incompatible binary checkpoint file"
         , "Cannot find checkpoint file", "unexpected checkpoint file"
         , "Invalid or missing element 'current' in ", "checkpoint.json(" ] = CheckpointRefused
  | otherwise = OtherError
  where says phrases = or [ phrase `Text.isInfixOf` line | line <- errorLines, phrase <- phrases ]

-- | The line with which each failing process of SDPB begins its error report.
isErrorReport :: Text -> Bool
isErrorReport line = "caught error message:" `Text.isSuffixOf` Text.stripEnd line

-- | SDPB's first error report without the stack trace, or else the last lines of its output, where
-- the launcher or the shell complains.
messageOf :: [Text] -> String
messageOf logLines = oneLine $ case filter (any (not . Text.all isSpace)) (reportsIn logLines) of
  report : _ -> report
  [] -> lastFew (filter (\line -> not (isRule line || isErrorReport line)) logLines)
  where
    -- the reports of several processes can arrive mixed, some of them empty
    reportsIn logged = case dropWhile (not . isErrorReport) logged of
      _ : rest -> takeWhile (not . endsReport) rest : reportsIn rest
      [] -> []
    lastFew logged = drop (length logged - 4) logged
    endsReport line = isRule line || isErrorReport line || Text.strip line == "Stacktrace:"
    isRule = Text.all (\c -> c == '-' || isSpace c)
    oneLine = Text.unpack . Text.take 600 . Text.map clean . Text.unwords . concatMap Text.words
    clean c = if c == '|' || c == '\0' then '/' else c
