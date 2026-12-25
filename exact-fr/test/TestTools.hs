module TestTools
  ( checks
  , withTemporaryFolder
  ) where

import Control.Exception (bracket)
import System.Directory.OsPath (getTemporaryDirectory, removeDirectoryRecursive)
import System.OsPath (OsPath, (</>))
import System.Posix.Temp (mkdtemp)
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck (Property, ioProperty, once, testProperty)

import ExactFR.Path (pathString, toPath)

-- | One test of several checks that share what they need. Each check has its name
-- ('counterexample'), which is printed if it fails.
checks :: String -> IO Property -> TestTree
checks name = testProperty name . once . ioProperty

-- | A new folder whose name starts as given, deleted afterwards.
withTemporaryFolder :: String -> (OsPath -> IO a) -> IO a
withTemporaryFolder prefix = bracket create removeDirectoryRecursive
  where
    create = do
      parent <- getTemporaryDirectory
      toPath <$> mkdtemp (pathString (parent </> toPath prefix))
