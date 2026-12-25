{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | SDPB as the solver of the auxiliary problems, on files in SDPA's sparse format (@sdpb -s
-- FILE@).
--
-- A finished solve is not repeated, and one that was interrupted continues from SDPB's checkpoint.
-- Both are tied to their problem and precision by a stamp, a file with one line.
module ExactFR.Sdpb
  ( sdpb
  , sharedMemoryLimit
  , readMatrixFile
  ) where

import Control.Exception (Exception (..), IOException, throwIO, try)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isSpace)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Directory.OsPath
  ( createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive )
import System.Exit (ExitCode (..))
import System.File.OsPath qualified as File
import System.IO (IOMode (..))
import System.OsPath (OsPath, (</>))

import ExactFR.Failure (ReductionFailure (..))
import ExactFR.FailureMarker (fileSha256)
import ExactFR.MemoryLimit (memoryLimitBytes)
import ExactFR.Path (pathString, toPath)
import ExactFR.Sdpa (readDecimal)
import ExactFR.SdpbLog
import ExactFR.Solver
import ExactFR.Spawn (Command, commandString, runLogged)
import ExactFR.Types (Precision (..))

-- | SDPB started with this command. If it cannot be started at all, 'SdpbNotStarted' is thrown.
sdpb :: Command -> Solver
sdpb command = MkSolver $ \request -> do
  let
    folder = request.workFolder
    output = folder </> toPath "sdpb-out"
    checkpoint = folder </> toPath "sdpb-ck"
    outputStamp = output </> toPath "problem.sha256"
    -- written before the solve, next to the checkpoint
    checkpointStamp = folder </> toPath "sdpb-ck.stamp"
    logFile = folder </> toPath "sdpb.log"
  createDirectoryIfMissing True folder
  options <- sdpbOptions request.precision
  sha <- fileSha256 request.problemFile
  let
    arguments =
      [toPath "-s", request.problemFile, toPath "-o", output, toPath "-c", checkpoint]
        ++ map toPath options
    solver = "sdpb (SDPA mode), " ++ show request.precision.bits ++ " bits, thresholds "
      ++ threshold request.precision ++ ": " ++ unwords
        (commandString command : map pathString arguments)
    stamp = Char8.pack (unwords [sha, show request.precision.bits, threshold request.precision])
  earlier <- hasStamp stamp outputStamp
  readBack <- if earlier then readOutput request.problemFile output else pure NoReport
  case readBack of
    Complete solution -> do
      discardFolder checkpoint
      pure $ Solved solution
        { status = solution.status ++ " [reused: solved earlier in this folder, "
          ++ pathString logFile ++ "]"
        , solver = solver ++ " (reused solve, stamp " ++ take 16 sha ++ ")" }
    _ -> do
      -- an older solution must not be read as that of this solve
      discardFolder output
      usable <- hasStamp stamp checkpointStamp
      when (not usable) $ do
        discardFolder checkpoint
        -- (the stamp of a usable checkpoint is not written again: the disk could be full)
        File.writeFile' checkpointStamp (stamp <> "\n")
      launched <- try (runLogged folder command arguments logFile)
      readOutput request.problemFile output >>= \case
        -- The exit code does not matter: the launcher can fail after SDPB has written everything,
        -- and whatever comes of the solution is tested exactly.
        Complete solution -> do
          File.writeFile' outputStamp (stamp <> "\n")
          discardFolder checkpoint
          pure (Solved solution { solver = solver })
        StoppedBySigterm -> pure (FailedOtherwise (SdpbFailed "it received SIGTERM" logFile))
        noSolution -> do
          exitCode <- startedOr logFile launched
          logged <- try (File.readFile' logFile)
          let solverError = solverErrorIn (either (\(_ :: IOException) -> Char8.empty) id logged)
              cutOff = case noSolution of
                Incomplete file -> pathString file ++ " is missing or incomplete; "
                _ -> ""
              failure = SdpbFailed
                (Text.pack (show exitCode ++ ": " ++ cutOff ++ solverError.message)) logFile
          -- After lack of memory, a full disk or a kill, the next run continues from the
          -- checkpoint. It goes if it is of no use: SDPB refuses it, or it leads to the same
          -- failure.
          case solverError.kind of
            LostPositivity ->
              FailedNumerically (displayException failure) <$ discardFolder checkpoint
            CheckpointRefused -> FailedOtherwise failure <$ discardFolder checkpoint
            OtherError -> pure (FailedOtherwise failure)
  where
    -- the shell's exit code for a program that it does not find is 127
    startedOr logFile = \case
      Left e -> throwIO (SdpbNotStarted (Text.pack (displayException (e :: IOException))) logFile)
      Right (ExitFailure 127) -> throwIO (SdpbNotStarted "the program was not found" logFile)
      Right exitCode -> pure exitCode

-- | Checkpoints every 10 minutes, so that an interruption loses at most that much of a solve.
sdpbOptions :: Precision -> IO [String]
sdpbOptions precision = do
  sharedMemory <- sharedMemoryLimit
  pure
    [ "--precision", show precision.bits, "--maxIterations", "1000", "--noFinalCheckpoint"
    , "--writeSolution", "x,Y", "--procGranularity", "1", "--maxSharedMemory", sharedMemory
    , "--checkpointInterval", "600"
    , "--initialMatrixScalePrimal", "1e4", "--initialMatrixScaleDual", "1e4"
    , "--dualityGapThreshold", threshold precision, "--primalErrorThreshold", threshold precision
    , "--dualErrorThreshold", threshold precision
    , "--feasibleCenteringParameter", "0.1", "--infeasibleCenteringParameter", "0.3"
    , "--stepLengthReduction", "0.9" ]

threshold :: Precision -> String
threshold precision = "1e-" ++ show precision.gapDigits

hasStamp :: ByteString -> OsPath -> IO Bool
hasStamp stamp file = (== stamp) . Char8.takeWhile (/= '\n') <$> readOrEmpty file

readOrEmpty :: OsPath -> IO ByteString
readOrEmpty file = do
  exists <- doesFileExist file
  if exists then File.readFile' file else pure Char8.empty

discardFolder :: OsPath -> IO ()
discardFolder folder = do
  exists <- doesDirectoryExist folder
  when exists $ removeDirectoryRecursive folder

-- | The value of SDPB's option @--maxSharedMemory@, a limit for the memory that its processes share
-- on a node: a tenth of the memory that this process may use. A smaller limit only makes SDPB
-- compute one of its matrix products in more passes, with the same result.
--
-- Without it SDPB derives this limit from @--maxMemory@ alone, and on these problems its other
-- matrices then need more memory than there is. SDPB also accepts a percentage, but takes that of
-- the memory that is free when it starts: on a busy node this can be too little, and SDPB stops
-- with "Partition point not found!".
sharedMemoryLimit :: IO String
sharedMemoryLimit = do
  limit <- memoryLimitBytes
  pure (show (max 1024 (limit `div` 10 `div` 1048576)) ++ "M")

-- ------------------------------------------------------------ SDPB's output

-- | What SDPB left in its output folder.
data SdpbOutput
  = -- | The caller adds the solver's name.
    Complete Solution
  | -- | SDPB was told to stop, and says so.
    StoppedBySigterm
  | -- | SDPB reports its end, but this file is missing, cut off, or without an objective.
    Incomplete OsPath
  | NoReport

-- | SDPB writes out.txt first, then x.txt, then one file for each block of Y from several
-- processes, so a solution is complete only with all of them.
readOutput :: OsPath -> OsPath -> IO SdpbOutput
readOutput problemFile folder = do
  let reportFile = folder </> toPath "out.txt"
  report <- readOrEmpty reportFile
  case terminateReason report of
    Nothing -> pure NoReport
    Just "SIGTERM signal received" -> pure StoppedBySigterm
    Just reason -> do
      numBlocks <- sdpaBlockCount problemFile
      let files = map ((folder </>) . toPath) $
            "x.txt" : [ "Y_matrix_" ++ show b ++ ".txt" | b <- [0 .. numBlocks - 1] ]
      matrices <- mapM (fmap parseMatrix . readOrEmpty) files
      let objectives = (,) <$> value "primalObjective" report <*> value "dualObjective" report
      pure $ case (listToMaybe [ file | (file, []) <- zip files matrices ], matrices, objectives) of
        (Just file, _, _) -> Incomplete file
        (_, _, Nothing) -> Incomplete reportFile
        (Nothing, x : y@(_ : _), Just (primal, dual)) -> Complete MkSolution
          { status = shortName reason ++ " (" ++ Text.unpack reason ++ ")"
          , primalFeasible = reason `elem` [optimal, foundPrimal]
          , dualFeasible = reason `elem` [optimal, foundDual]
          , x = concat x, y = y
          , primalObjective = primal
          , dualObjective = dual
          , solver = "" }
        _ -> NoReport -- the problem file names no blocks
  where
    optimal = "found primal-dual optimal solution"
    foundPrimal = "found primal feasible solution"
    foundDual = "found dual feasible solution"
    shortName reason
      | reason == optimal = "pdOPT"
      | reason == foundPrimal = "pFEAS"
      | reason == foundDual = "dFEAS"
      | otherwise = "noINFO" :: String
    value key report = readDecimal . Char8.filter (not . isSpace) =<< field key report

    terminateReason :: ByteString -> Maybe Text
    terminateReason report = do
      quoted <- field "terminateReason" report
      reason <- Char8.stripSuffix "\"" =<< Char8.stripPrefix "\"" quoted
      pure (Text.pack (Char8.unpack reason))
    -- the lines are: key = value;
    field key report = listToMaybe
      [ Char8.takeWhile (/= ';') (Char8.dropWhile (`elem` (" =" :: String)) afterKey)
      | line <- Char8.lines report, Just afterKey <- [Char8.stripPrefix key line] ]

-- | The number of blocks of an SDPA file written by this package, from its second line, or 0.
sdpaBlockCount :: OsPath -> IO Int
sdpaBlockCount file = do
  start <- File.withFile file ReadMode (\handle -> Char8.hGet handle 64)
  pure $ case Char8.lines start of
    _ : blocks : _ | Just (count, _) <- Char8.readInt blocks -> count
    _ -> 0

-- | The rows of a matrix that SDPB wrote (x.txt, Y_matrix_0.txt, ...), or none if the file is cut
-- off.
readMatrixFile :: OsPath -> IO [[Rational]]
readMatrixFile file = parseMatrix <$> File.readFile' file

-- | The numbers of rows and columns, then the values by rows. SDPB ends the last line, so a file
-- without that line end was cut, perhaps inside its last number.
parseMatrix :: ByteString -> [[Rational]]
parseMatrix text = fromMaybe [] $ do
  rows : columns : given <- Just (Char8.words text)
  (numRows, _) <- Char8.readInt rows
  (numColumns, _) <- Char8.readInt columns
  values <- if length given == numRows * numColumns && "\n" `Char8.isSuffixOf` text
    then traverse readDecimal given
    else Nothing
  pure (chunks numColumns values)
  where
    chunks _ [] = []
    chunks size values = let (chunk, rest) = splitAt size values in chunk : chunks size rest
