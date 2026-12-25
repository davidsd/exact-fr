-- | exact-fr: the command line of the exact facial-reduction tool.
module Main (main) where

import Commands (run)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import Options (readOptions)
import Signals (stoppingSolvers)
import System.IO (hSetEncoding, stderr, stdout, utf8)

main :: IO ()
main = do
  -- before anything is read or written: batch jobs often run under the C locale
  setLocaleEncoding utf8
  setFileSystemEncoding utf8
  mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  readOptions >>= stoppingSolvers 15 . run
