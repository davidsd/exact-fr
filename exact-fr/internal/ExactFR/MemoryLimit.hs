{-# LANGUAGE OverloadedStrings #-}

-- | How much memory this process may use.
module ExactFR.MemoryLimit
  ( memoryLimitBytes
  ) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isDigit)
import Data.List (inits)
import System.File.OsPath qualified as File

import ExactFR.Path (toPath)

-- | The least of the machine's memory and the limits of this process's cgroup and those above it.
-- What cannot be read is skipped; 16 GiB if nothing can be read.
memoryLimitBytes :: IO Integer
memoryLimitBytes = do
  machine <- machineMemory <$> readOrEmpty "/proc/meminfo"
  limitFiles <- cgroupLimitFiles <$> readOrEmpty "/proc/self/cgroup"
  limits <- concat <$> mapM (fmap wholeFile . readOrEmpty) limitFiles
  pure $ case machine ++ limits of
    [] -> 16 * 1024 ^ (3 :: Int)
    found -> minimum found
  where
    machineMemory text =
      [ kilobytes * 1024
      | line <- Char8.lines text, "MemTotal:" : amount : _ <- [Char8.words line]
      , Just kilobytes <- [digits amount] ]
    -- a cgroup without a limit has the word "max" there
    wholeFile text = [ limit | [word] <- [Char8.words text], Just limit <- [digits word] ]
    digits word
      | Char8.all isDigit word = fst <$> Char8.readInteger word
      | otherwise = Nothing

-- | The files with the limits, from the contents of /proc/self/cgroup. Its lines are
-- @number:controllers:path@, with no controllers in version 2.
cgroupLimitFiles :: ByteString -> [FilePath]
cgroupLimitFiles text = concat
  [ case Char8.split ',' controllers of
      _ | Char8.null controllers -> [ "/sys/fs/cgroup" ++ group ++ "/memory.max" | group <- groups ]
      names | "memory" `elem` names ->
        [ "/sys/fs/cgroup/memory" ++ group ++ "/memory.limit_in_bytes" | group <- groups ]
      _ -> []
  | line <- Char8.lines text
  , (_, afterNumber) <- [Char8.break (== ':') line]
  , (controllers, path) <- [Char8.break (== ':') (Char8.drop 1 afterNumber)]
  , not (Char8.null path)
  , let groups = withAncestors (Char8.unpack (Char8.drop 1 path)) ]

-- | A path and all above it, down from the empty one.
withAncestors :: FilePath -> [FilePath]
withAncestors path = map (concatMap ('/' :)) (inits (filter (not . null) (pieces path)))
  where
    pieces text = case break (== '/') text of
      (piece, _ : rest) -> piece : pieces rest
      (piece, []) -> [piece]

readOrEmpty :: FilePath -> IO ByteString
readOrEmpty path =
  either (\(_ :: IOException) -> Char8.empty) id <$> try (File.readFile' (toPath path))
