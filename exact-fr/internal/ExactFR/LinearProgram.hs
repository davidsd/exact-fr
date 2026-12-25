{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | The linear program of "ExactFR.Propagate", solved by HiGHS.
module ExactFR.LinearProgram
  ( Weight (..)
  , proposeWeights
  ) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.List (transpose)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import System.Directory.OsPath (createDirectoryIfMissing, doesFileExist, removeFile)
import System.Exit (ExitCode (..))
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))
import Text.Read (readMaybe)

import ExactFR.Failure (ReductionFailure (..))
import ExactFR.Path (pathString, toPath)
import ExactFR.Spawn (Command (..), runLogged)

-- | What the linear program says about a row.
data Weight = MkWeight
  { -- | Whether the weight can be positive.
    canBePositive :: Bool
  , weight        :: Double
  }

-- | Weights w_i >= 0 with sum_i w_i a_i = 0, for vectors a_i that are given as the rows of a
-- matrix, such that as many as possible are positive:
--
-- > maximize  sum_i z_i  such that  sum_i w_i a_i = 0,  z_i <= w_i,  0 <= z_i <= 1.
--
-- 'Nothing' if HiGHS ends without an optimum. There is one, but HiGHS can stop early or lose its
-- way numerically. If HiGHS itself fails, 'HighsFailed' is thrown. Its files are kept in the
-- folder.
proposeWeights :: Command -> OsPath -> [[Double]] -> IO (Maybe [Weight])
proposeWeights highs folder rows = do
  createDirectoryIfMissing True folder
  File.writeFile' problemFile (Char8.pack (programText rows))
  -- several programs are solved in one folder: the solution of an earlier one must not be read
  oldSolution <- doesFileExist solutionFile
  when oldSolution $ removeFile solutionFile
  result <- try $
    runLogged folder highs [toPath "--model_file", problemFile, toPath "--solution_file"
                           , solutionFile] logFile
  case result of
    Left e -> failed ("could not be run: " ++ show (e :: IOException))
    -- the shell's exit code for a program that it does not find, and that of a missing shared
    -- library
    Right (ExitFailure 127) ->
      failed ("could not be started: is " ++ pathString highs.executable
        ++ " installed and on the PATH?")
    Right (ExitFailure code) -> failed ("failed with exit code " ++ show code)
    Right ExitSuccess -> do
      exists <- doesFileExist solutionFile
      if exists
        then parseSolution (length rows) <$> File.readFile' solutionFile
        else failed "wrote no solution"
  where
    problemFile = folder </> toPath "lp.lp"
    solutionFile = folder </> toPath "lp.sol"
    logFile = folder </> toPath "lp.out"
    failed why = throwIO (HighsFailed (Text.pack why) logFile)

-- | The program in the LP format.
programText :: [[Double]] -> String
programText rows = unlines $
  [ "Maximize", " obj:" ++ concat [ " + z" ++ show i | i <- numbers ], "Subject To" ]
  ++ [ " e" ++ show c ++ ":" ++ concat (zipWith term numbers column) ++ " = 0"
     | (c, column) <- zip [0 :: Int ..] (transpose rows), any (/= 0) column ]
  ++ [ " l" ++ show i ++ ": z" ++ show i ++ " - w" ++ show i ++ " <= 0" | i <- numbers ]
  ++ [ "Bounds" ]
  ++ [ " 0 <= z" ++ show i ++ " <= 1" | i <- numbers ]
  ++ [ "End" ]
  where
    numbers = [0 .. length rows - 1]
    term i x
      | x == 0 = ""
      | otherwise = (if x > 0 then " + " else " - ") ++ show (abs x) ++ " w" ++ show i

-- | The weights of so many rows from HiGHS's solution file.
parseSolution :: Int -> ByteString -> Maybe [Weight]
parseSolution numRows text
  | "Optimal" `elem` allLines = Just
      [ MkWeight { canBePositive = valueOf ("z" ++ show i) > 0.5, weight = valueOf ("w" ++ show i) }
      | i <- [0 .. numRows - 1] ]
  | otherwise = Nothing
  where
    allLines = Char8.lines text
    columns = takeWhile (not . Char8.isPrefixOf "# Rows")
      (drop 1 (dropWhile (not . Char8.isPrefixOf "# Columns") allLines))
    values = Map.fromList
      [ (Char8.unpack name, value)
      | line <- columns, [name, number] <- [Char8.words line]
      , Just value <- [readDouble (Char8.unpack number)] ]
    valueOf name = Map.findWithDefault 0 name values

-- | A number as C++ prints it, which can be @.5@ or @1e+20@.
readDouble :: String -> Maybe Double
readDouble = readMaybe . withZero . filter (/= '+')
  where
    withZero = \case
      '.' : digits -> "0." ++ digits
      '-' : '.' : digits -> "-0." ++ digits
      number -> number
