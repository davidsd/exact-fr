-- | How long an action takes, for the log.
module ExactFR.Time
  ( timed
  , secondsBetween
  ) where

import Control.Exception (evaluate)
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)

-- | An action's result, evaluated to weak head normal form, and the time that it took, as @1.2 s@.
timed :: IO a -> IO (a, String)
timed action = do
  before <- getCurrentTime
  result <- evaluate =<< action
  after <- getCurrentTime
  pure (result, secondsBetween before after)

secondsBetween :: UTCTime -> UTCTime -> String
secondsBetween before after = show (fromIntegral (round (seconds * 10) :: Int) / 10 :: Double)
  ++ " s"
  where seconds = realToFrac (diffUTCTime after before) :: Double
