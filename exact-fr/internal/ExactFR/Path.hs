-- | Between 'OsPath' and text: names of files that the package makes up, and paths in messages.
module ExactFR.Path
  ( toPath
  , pathString
  ) where

import Control.Exception (SomeException)
import System.OsPath (OsPath)
import System.OsPath qualified as OsPath

-- | A path from text, in UTF-8.
toPath :: String -> OsPath
toPath = OsPath.unsafeEncodeUtf

-- | A path as text for messages and certificates. A name that is not valid UTF-8 is written
-- with escapes.
pathString :: OsPath -> String
pathString path = either (const (show path) :: SomeException -> String) id (OsPath.decodeUtf path)
