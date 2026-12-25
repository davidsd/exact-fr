{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | What a reduction keeps on disk: a folder that one process at a time may use, and the
-- certificate, which is written after every step and from which an interrupted reduction
-- continues.
module ExactFR.Checkpoint
  ( -- * The folder
    withLockedFolder
  , FolderInUse (..)
    -- * The certificate of an earlier run
  , EarlierRun (..)
  , ForeignFile (..)
  , readEarlier
  , isFinished
  , foreignMessage
  , setAside
    -- * Writing the certificate
  , assembleCertificate
  , continued
  , resumedProvenance
  ) where

import Control.Exception (Exception (..), IOException, bracket, evaluate, throwIO, try)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.Maybe (fromMaybe)
import Data.Time.Clock (getCurrentTime)
import GHC.IO.Handle.Lock (FileLockingNotSupported, LockMode (..), hTryLock)
import System.Directory.OsPath (createDirectoryIfMissing, doesFileExist, doesPathExist, renameFile)
import System.Environment (lookupEnv)
import System.File.OsPath qualified as File
import System.IO (Handle, IOMode (..), hClose)
import System.IO.Error (isAlreadyInUseError)
import System.OsPath (OsPath, (</>))

import ExactFR.Canonical (faceHash, spanHash)
import ExactFR.DirectionMatrix (hasCommonNullVector)
import ExactFR.Format.Certificate (oneField, readCertificateFile)
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Path (pathString, toPath)
import ExactFR.Reduce (ReduceResult (..))
import ExactFR.Restrict (restrict)
import ExactFR.Types
import ExactFR.Verify (checkCertificate, commonKernelLeft)

-- | Another process, or another thread of this one, is using the folder.
data FolderInUse = MkFolderInUse
  { folder :: OsPath
    -- | The process, its machine and when it started, or @?@.
  , user   :: String
  }
  deriving stock (Eq, Show)

instance Exception FolderInUse where
  displayException inUse =
    "the folder " <> pathString inUse.folder <> " is in use by another reduction: " <> inUse.user

-- | Create the folder if necessary and keep others out of it during the action, by a lock on
-- the file @lock@ in it. Throws 'FolderInUse'. The lock goes when the process and the solvers
-- it started have ended, however they end. The first argument is told when the file system has
-- no locks between machines.
withLockedFolder :: (String -> IO ()) -> OsPath -> IO a -> IO a
withLockedFolder warn path action = do
  createDirectoryIfMissing True path
  bracket acquire hClose (const (writeUser >> action))
  where
    userFile = path </> toPath "lock.who"
    inUse = do
      user <- firstLine <$> readIfPossible userFile
      throwIO MkFolderInUse { folder = path, user = user }

    -- Within a process, the Haskell runtime refuses to open a file twice for writing; the lock
    -- is for the other processes.
    acquire :: IO Handle
    acquire = try (File.openFile (path </> toPath "lock") ReadWriteMode) >>= \case
      Left e | isAlreadyInUseError e -> inUse
             | otherwise             -> throwIO e
      Right handle -> try (hTryLock handle ExclusiveLock) >>= \case
        Right True  -> pure handle
        Right False -> hClose handle >> inUse
        Left (_ :: FileLockingNotSupported) -> do
          warn ("warning: no file locks on this file system; " <> pathString path
                <> " is protected only within this machine")
          pure handle

    writeUser = do
      host <- firstLine <$> readIfPossible (toPath "/proc/sys/kernel/hostname")
      process <- takeWhile (/= ' ') <$> readIfPossible (toPath "/proc/self/stat")
      job <- lookupEnv "SLURM_JOB_ID"
      time <- getCurrentTime
      File.writeFile' userFile $ ByteString.pack $
        "pid " <> process <> " on " <> host <> maybe "" (" job " <>) job
          <> ", since " <> show time <> "\n"

    firstLine = takeWhile (/= '\n')

-- | The file's text, or @?@ if it cannot be read.
readIfPossible :: OsPath -> IO String
readIfPossible path =
  either (\(_ :: IOException) -> "?") ByteString.unpack <$> try (File.readFile' path)

-- | What an earlier run left in the certificate's file.
data EarlierRun
  = NoEarlierRun
  | -- | A reduction of this problem from the same start, not finished: it can be continued.
    -- Its steps have passed the exact checks again.
    Interrupted Certificate
  | -- | The same, finished: what its end claims has been proved again too.
    Finished Certificate
  | -- | Something else, to be 'setAside'.
    NotOurs ForeignFile

-- | A file that is not a certificate of this reduction.
data ForeignFile
  = -- | It cannot be read as a certificate of this problem, and why.
    Unreadable String
  | OtherProblem Certificate
  | -- | The reduction of this problem from another start.
    OtherStart
  | -- | A certificate that was replayed, converted or extended after its reduction.
    NotFromReduce
  | -- | It claims to be this reduction, but the exact checks refuse it, and why.
    Refuted String

-- | Look at the certificate in the file: does it belong to the reduction of this problem from
-- this start, and is what it says true? Nothing in the file is believed: see 'checkAgain'.
readEarlier :: Problem -> Start -> OsPath -> IO EarlierRun
readEarlier problem start file = do
  exists <- doesFileExist file
  if exists
    then evaluate . either (NotOurs . Unreadable) classify =<< readCertificateFile problem file
    else pure NoEarlierRun
  where
    classify certificate
      | certificate.problemHash /= problem.hash            = NotOurs (OtherProblem certificate)
      | certificate.start /= start                         = NotOurs OtherStart
      | not (writtenByReduce certificate)                  = NotOurs NotFromReduce
      | Left why <- checkAgain problem certificate           = NotOurs (Refuted why)
      | isFinished certificate.end                         = Finished certificate
      | otherwise                                          = Interrupted certificate
    writtenByReduce certificate =
      let provenance = certificate.provenance
      in maybe False (ByteString.isPrefixOf "exact-fr reduce") (lookup "tool" provenance)
         && all ((`notElem` ["replayed-by", "converted-by", "certified-by"]) . fst) provenance

-- | Whether the end is proved: 'Minimal' or 'DualInfeasible'.
isFinished :: End -> Bool
isFinished = \case
  Minimal _ -> True
  DualInfeasible -> True
  Unresolved _ -> False
  Unfinished -> False
  NotReduced -> False

-- | Prove again what the certificate of a reduction says ('checkCertificate'). At the end 'Minimal'
-- no common null vector may be left either, since a reduction would set it aside. 'Left' says what
-- is wrong.
checkAgain :: Problem -> Certificate -> Either String ()
checkAgain problem certificate = do
  _ <- checkCertificate problem certificate
  case certificate.end of
    Minimal _ -> do
      left <- commonKernelLeft problem certificate
      when left $ Left "a common null vector is left, which a quotient step sets aside"
    _ -> pure ()

-- | Rename a foreign certificate, so that the reduction can use its name. The new name, which is
-- returned, ends in @.other@ or @.unreadable@, or in @.other.2@ and so on if there are such files
-- already: an earlier one can hold hours of work too.
setAside :: OsPath -> ForeignFile -> IO OsPath
setAside file foreignCertificate = do
  newName <- firstFree 1
  renameFile file newName
  pure newName
  where
    ending = file <> case foreignCertificate of
      Unreadable _ -> toPath ".unreadable"
      _            -> toPath ".other"
    firstFree :: Int -> IO OsPath
    firstFree n = do
      let name = if n == 1 then ending else ending <> toPath ('.' : show n)
      taken <- doesPathExist name
      if taken then firstFree (n + 1) else pure name

-- | What 'setAside' did with the file, which has the second name now, and why, for the log.
foreignMessage :: OsPath -> OsPath -> ForeignFile -> String
foreignMessage file renamed foreignCertificate = pathString file <> case foreignCertificate of
  Unreadable e   -> " not used (" <> take 200 e <> "); kept as " <> newName
  OtherProblem _ -> " is another problem's; kept as " <> newName <> ", starting afresh"
  OtherStart     -> " is from another start; kept as " <> newName <> ", starting afresh"
  NotFromReduce  -> " was not written by exact-fr reduce (a replay or a conversion); kept as "
                    <> newName <> ", starting afresh"
  Refuted e      -> " fails the exact checks (" <> take 200 e <> "); kept as " <> newName
                    <> ", starting afresh"
  where
    newName = pathString renamed

-- | The certificate of a reduction, finished or not, from the problem's name, the provenance
-- and the start. The first entry of the provenance must be @tool@, beginning with @exact-fr
-- reduce@: without it, 'readEarlier' does not continue the reduction. 'Left' means that the
-- result is not one of this problem, or that its end is 'Minimal' although the matrices on the
-- kept subspace have a common null vector, which a quotient step can set aside. The witness
-- does not exclude that: it is about exposing steps only.
assembleCertificate
  :: Problem
  -> ByteString
  -> [(ByteString, ByteString)]
  -> Start
  -> ReduceResult
  -> Either String Certificate
assembleCertificate problem name provenance start result = do
  face <- orMessage (faceHash problem result.keptSubspace result.setAside)
  setAsideHash <- case result.end of
    Minimal _ -> do
      left <- hasCommonNullVector =<< orMessage (restrict problem result.keptSubspace)
      when left $ Left "the end is Minimal, but a common null vector is left"
      Just <$> orMessage (spanHash problem result.setAside)
    _ -> pure Nothing
  pure MkCertificate
    { problemHash   = problem.hash
    , problemName   = name
    , variableNames = problem.variableNames
    , provenance    = [ (oneField key, oneField value) | (key, value) <- provenance ]
    , start         = start
    , steps         = result.steps
    , keptSubspace  = result.keptSubspace
    , setAside      = result.setAside
    , faceHash      = Just face
    , setAsideHash  = setAsideHash
    , outcome       = noOutcome
    , end           = result.end
    }

-- | The reduction of a certificate that is not finished, to be continued.
continued :: Certificate -> ReduceResult
continued certificate = MkReduceResult
  { steps = certificate.steps, keptSubspace = certificate.keptSubspace
  , setAside = certificate.setAside, end = Unfinished }

-- | The entry of the provenance that says which certificate was continued.
resumedProvenance :: Certificate -> (ByteString, ByteString)
resumedProvenance certificate =
  ( "resumed"
  , ByteString.pack ("after step " <> show (length certificate.steps) <> " of a run started ")
    <> fromMaybe "?" (lookup "started" certificate.provenance) )
