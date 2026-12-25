-- | Maps evaluated in parallel.
module ExactFR.Parallel
  ( parallelMap
  , mapInParallel
  , filterInParallel
  ) where

import Control.Concurrent (forkIO, getNumCapabilities, myThreadId, throwTo)
import Control.Concurrent.MVar
  ( modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, swapMVar, takeMVar )
import Control.Exception (SomeException, evaluate, throwIO, try)
import Control.Monad (forM_, replicateM)
import Data.IntMap.Strict qualified as IntMap
import System.IO.Unsafe (unsafePerformIO)

-- | 'parallelMap' as a pure function.
mapInParallel :: (a -> b) -> [a] -> [b]
mapInParallel f xs = unsafePerformIO (parallelMap f xs)
{-# NOINLINE mapInParallel #-}

-- | 'filter', where one thread tests this many elements at a time.
filterInParallel :: Int -> (a -> Bool) -> [a] -> [a]
filterInParallel sizeOfChunk test = concat . mapInParallel filterChunk . chunks
  where
    filterChunk chunk = let passed = filter test chunk in length passed `seq` passed
    chunks [] = []
    chunks xs = let (chunk, rest) = splitAt sizeOfChunk xs in chunk : chunks rest

-- | The results, in order, each evaluated to weak head normal form by one thread per capability. An
-- exception in one is thrown here.
--
-- An asynchronous exception in the calling thread, from @timeout@ say, goes on at once. The other
-- threads then take no further element, but each finishes the one that it has: a call into C cannot
-- be interrupted.
parallelMap :: forall a b. (a -> b) -> [a] -> IO [b]
parallelMap f xs = do
  numThreads <- max 1 <$> getNumCapabilities
  results <- newMVar IntMap.empty
  let
    run = do
      finished <- readMVar results
      queue <- newMVar [ job | job <- zip [0 :: Int ..] xs, fst job `IntMap.notMember` finished ]
      ends <- replicateM numThreads newEmptyMVar
      waited <- try $ do
        forM_ ends (forkIO . work queue)
        mapM_ takeMVar ends
      case waited of
        Right () -> pure ()
        Left (interruption :: SomeException) -> do
          _ <- swapMVar queue []
          me <- myThreadId
          -- Thrown asynchronously again, and not with throwIO: if this runs in the evaluation of a
          -- pure value, the evaluation then stops here and can go on from here, when the value is
          -- asked for once more. With throwIO the exception would become the value.
          throwTo me interruption
          run
    work queue end = do
      next <- modifyMVar queue (\jobs -> pure (drop 1 jobs, take 1 jobs))
      case next of
        [(i, x)] -> do
          y <- try (evaluate (f x))
          modifyMVar_ results (pure . IntMap.insert i y)
          work queue end
        _ -> putMVar end ()
  run
  readMVar results >>= mapM (either (throwIO :: SomeException -> IO b) pure) . IntMap.elems
