-- | 'parallelMap', and what an exception in the calling thread does to it.
module ParallelTests
  ( parallelTests
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (evaluate)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck hiding (again)

import ExactFR.Parallel (parallelMap)
import TestTools (checks)

parallelTests :: TestTree
parallelTests = checks "the parallel map, interrupted and asked again" $ do
  started <- newIORef (0 :: Int)
  let
    slowly x = unsafePerformIO $ do
      atomicModifyIORef' started (\n -> (n + 1, ()))
      threadDelay 20_000
      pure (2 * x)
    -- a pure value, as the restrictions of a problem are
    doubled = unsafePerformIO (parallelMap slowly [1 .. 100 :: Int])
  interrupted <- timeout 100_000 (evaluate (length doubled))
  threadDelay 100_000 -- the elements that were being computed
  soon <- readIORef started
  threadDelay 200_000
  later <- readIORef started
  again <- timeout 60_000_000 (evaluate (sum doubled))
  pure $ conjoin
    [ counterexample "interrupted" (interrupted === Nothing)
    , counterexample "no element is begun afterwards" (later === soon)
    , counterexample "some were left" (property (later < 100))
    , counterexample "the value can be asked for again" (again === Just 10_100) ]
