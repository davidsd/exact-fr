{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE StrictData          #-}

-- | A note in the folder of a solve that led to no step, so that a later run does not repeat it.
module ExactFR.FailureMarker
  ( FailedAttempt (..)
  , reasonOf
  , SolveKey (..)
  , fileSha256
  , markerFile
  , readMarker
  , writeMarker
  , clearMarker
  ) where

import Control.Exception (evaluate)
import Control.Monad (when)
import Crypto.Hash (Digest, SHA256, hashlazy)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory.OsPath (doesFileExist, removeFile)
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))

import ExactFR.Path (toPath)
import ExactFR.Types (Precision (..))

-- | Why a solve gave no step, which decides what is tried next.
data FailedAttempt
  = -- | The space that was searched has no exposing direction. A larger one is tried at the same
    -- precision.
    PositiveMargin String
  | -- | No candidate passed the exact test, or there was no solution. The next precision is tried.
    NothingAccepted String

reasonOf :: FailedAttempt -> String
reasonOf = \case
  PositiveMargin why -> why
  NothingAccepted why -> why

-- | What was solved.
data SolveKey = MkSolveKey
  { -- | The SHA-256 of the file with the auxiliary program.
    programSha :: String
  , precision  :: Precision
  }

-- | The SHA-256 of a file, which is read piece by piece.
fileSha256 :: OsPath -> IO String
fileSha256 path = do
  contents <- File.readFile path
  let sha = show (hashlazy contents :: Digest SHA256)
  _ <- evaluate (length sha)
  pure sha

-- | One line: @v3@, the key, 1 for a positive margin and 0 otherwise, and the reason. (Markers of
-- another version are not used.)
markerFile :: OsPath -> OsPath
markerFile folder = folder </> toPath "failed"

keyWords :: SolveKey -> [String]
keyWords key = [key.programSha, show key.precision.bits, show key.precision.gapDigits]

-- | The failure of the same solve, if one is recorded.
readMarker :: OsPath -> SolveKey -> IO (Maybe FailedAttempt)
readMarker folder key = do
  exists <- doesFileExist (markerFile folder)
  if exists
    then parse . Text.unpack . Encoding.decodeUtf8With lenientDecode
      <$> File.readFile' (markerFile folder)
    else pure Nothing
  where
    parse contents = case words (takeWhile (/= '\n') contents) of
      "v3" : sha : bits : gapDigits : flag : why
        | [sha, bits, gapDigits] == keyWords key, not (null why) ->
        case flag of
          "1" -> Just (PositiveMargin (unwords why))
          "0" -> Just (NothingAccepted (unwords why))
          _ -> Nothing
      _ -> Nothing

writeMarker :: OsPath -> SolveKey -> FailedAttempt -> IO ()
writeMarker folder key failed =
  File.writeFile' (markerFile folder) . Encoding.encodeUtf8 . Text.pack $
    unwords (["v3"] ++ keyWords key ++ [flag] ++ words (reasonOf failed)) ++ "\n"
  where flag = case failed of { PositiveMargin _ -> "1"; NothingAccepted _ -> "0" }

clearMarker :: OsPath -> IO ()
clearMarker folder = do
  exists <- doesFileExist (markerFile folder)
  when exists $ removeFile (markerFile folder)
