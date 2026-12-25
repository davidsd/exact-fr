{-# LANGUAGE OverloadedStrings #-}

-- | A lack of memory in the C++ code ends the process with a message and the exit code 70. The test
-- suite starts itself once more for each function.
module MemoryTests
  ( memoryTests
  , runOutOfMemory
  ) where

import Control.Exception (evaluate)
import Control.Monad (void)
import Data.ByteString.Char8 qualified as ByteString
import Data.Vector.Storable qualified as Vector
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.File.OsPath qualified as File
import System.OsPath ((</>))
import System.Posix.Resource
import TestTools (checks, withTemporaryFolder)
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck

import ExactFR.DirectionMatrix (defaultPrime)
import ExactFR.Float (rightSingular)
import ExactFR.LinearAlgebra (pivotColumnsModP)
import ExactFR.Path (toPath)
import ExactFR.Spawn (command, runLogged)

memoryTests :: TestTree
memoryTests = checks "the end when the C++ code has no memory" $
  withTemporaryFolder "exact-fr-memory" $ \folder -> do
  suite <- toPath <$> getExecutablePath
  let
    logFile = folder </> toPath "log"
    ended place = do
      code <- runLogged folder (command suite) (map toPath ["run-out-of-memory", place]) logFile
      logged <- File.readFile' logFile
      pure $ counterexample (place <> ": " <> ByteString.unpack logged) $ conjoin
        [ code === ExitFailure 70
        , property ("out of memory" `ByteString.isInfixOf` logged) ]
  conjoin <$> traverse ended ["exact", "float"]

-- | What the second process does: it calls a function that needs a large array, and may not take
-- any more memory from the system.
runOutOfMemory :: String -> IO ()
runOutOfMemory place = do
  large <- evaluate (Vector.replicate 10_000_000 1)
  -- the runtime needs a second thread for such a call, and must start it before the limit
  call (Vector.replicate 10 1)
  limits <- getResourceLimit ResourceTotalMemory
  setResourceLimit ResourceTotalMemory limits { softLimit = ResourceLimit 1 }
  call large
  where
    call column = case place of
      "exact" -> void (evaluate (pivotColumnsModP defaultPrime numRows 1 [(0, 0, 1)]))
      _ -> void (evaluate (fst (rightSingular numRows 1 column)))
      where numRows = Vector.length column
