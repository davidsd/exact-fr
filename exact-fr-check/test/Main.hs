module Main (main) where

import System.IO (hSetEncoding, stdout, utf8)
import Test.Tasty (defaultMain, testGroup)

import FixtureTests (readFixtureTests)
import IntervalTests (intervalTests)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  fixtureTests <- readFixtureTests
  defaultMain (testGroup "exact-fr-check" [fixtureTests, intervalTests])
