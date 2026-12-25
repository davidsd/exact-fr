{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | Reading files with objectives (docs/formats.md): a line @objective|NAME|c_0|k:c_k k:c_k ...@
-- for each, where k is the number of a variable.
module ExactFR.Format.Objective
  ( parseObjective
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.IntMap.Strict qualified as IntMap

import ExactFR.Format.Rational (FormatVersion (..), parseNatural, parseRational)
import ExactFR.ObjectiveProgram (Objective (..))
import ExactFR.Types

-- | The objective with this name for this problem. Other lines are not looked at.
parseObjective :: Problem -> ByteString -> ByteString -> Either String Objective
parseObjective problem name text =
  case [ rest | line <- Char8.lines text, "objective" : found : rest <- [Char8.split '|' line]
       , found == name ] of
    [[constant, terms]] -> do
      c0 <- number constant
      coefficients <- IntMap.fromList <$> traverse term (Char8.words terms)
      pure MkObjective { constant = c0, coefficients = coefficients }
    _ -> Left ("there is not one line for the objective " ++ Char8.unpack name)
  where
    number = parseRational Version1
    term field = do
      let (k, coefficient) = Char8.break (== ':') field
      (,) <$> variable k <*> number (Char8.drop 1 coefficient)
    variable field = case parseNatural field of
      Right k | k < numVariables problem -> Right k
      _ -> Left ("there is no variable " ++ Char8.unpack field)
