{-# LANGUAGE OverloadedRecordDot #-}

-- | The command @status@.
module Commands.Status
  ( runStatus
  ) where

import Control.Monad (unless)
import Data.ByteString.Char8 qualified as Char8
import Data.Maybe (isNothing)
import System.Directory.OsPath (doesFileExist)
import System.Exit (ExitCode (..), exitWith)
import System.OsPath (OsPath)

import Commands.Common (endText)
import ExactFR.Checkpoint (isFinished)
import ExactFR.Format.Certificate (parseCertificateAlone)
import ExactFR.Format.Problem (hasParameter, readPossiblyCompressed, sha256Hex)
import ExactFR.Path (pathString)
import ExactFR.Types
import Options (StatusOptions (..))

-- | Whether the certificate says that its reduction is finished. The whole file must follow the
-- format, but nothing in it is proved here, and the problem's file is only compared by its hash.
runStatus :: StatusOptions -> IO ()
runStatus options = do
  exists <- doesFileExist options.certificate
  unless exists $ say "no such file" >> exitWith (ExitFailure 2)
  parseCertificateAlone <$> readPossiblyCompressed options.certificate >>= \case
    Left why -> do
      say ("cut short, or not a certificate: " ++ why)
      exitWith (ExitFailure 1)
    Right certificate -> do
      mismatch <- maybe (pure Nothing) (mismatchWith certificate) options.problem
      let finished = isFinished certificate.end
      say $ (if finished then "finished: " else "unfinished: ")
        ++ endText certificate.start certificate.end
        ++ foldMap ("; but " ++) mismatch
        ++ " (problem " ++ Char8.unpack (Char8.take 16 certificate.problemHash) ++ ")"
      exitWith (if finished && isNothing mismatch then ExitSuccess else ExitFailure 1)
  where say what = putStrLn ("status: " ++ pathString options.certificate ++ ": " ++ what)

-- | Why it is not a certificate of the problem in this file.
mismatchWith :: Certificate -> OsPath -> IO (Maybe String)
mismatchWith certificate file = do
  text <- readPossiblyCompressed file
  pure $ if sha256Hex text /= certificate.problemHash
    then Just ("of another problem than " ++ pathString file)
    else if hasParameter text
      then Just (pathString file ++ " depends on a parameter, which exact-fr does not support")
    else Nothing
