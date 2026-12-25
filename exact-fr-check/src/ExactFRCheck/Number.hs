{-# LANGUAGE OverloadedStrings #-}

-- | Rational numbers as the formats write them (docs/formats.md).
--
-- Version 1: a whole number (@0@, @3@, @-3@), or @p/q@ with q > 1 in lowest terms. Nothing else
-- (@3/1@, @-0@, @+3@, @03@, @1/-2@, @2/4@) is accepted. Problem files of version 0 may also write
-- @p/1@.
module ExactFRCheck.Number
  ( FormatVersion (..)
  , parseNumber
  , showNumber
  , showText
  , parseIndex
  , parseSignedIndex
  ) where

import Data.Bits (toIntegralSized)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Ratio (denominator, numerator, (%))
import Data.Text (Text)
import Data.Text qualified as Text

data FormatVersion = Version0 | Version1
  deriving stock (Eq, Show)

-- | A whole number without a sign or leading zeros.
parseNatural :: ByteString -> Either Text Integer
parseNatural text
  | Char8.null text = Left "empty number"
  | not (Char8.all (\c -> c >= '0' && c <= '9') text) = Left ("not a number: " <> showText text)
  | Char8.length text > 1 && Char8.head text == '0' = Left ("leading zero: " <> showText text)
  | otherwise = case Char8.readInteger text of
      Just (n, rest) | Char8.null rest -> Right n
      _ -> Left ("not a number: " <> showText text)

-- | A whole number, with a leading @-@ if it is negative.
parseWhole :: ByteString -> Either Text Integer
parseWhole text = case Char8.uncons text of
  Just ('-', digits) -> do
    n <- parseNatural digits
    if n == 0 then Left "-0 is not canonical" else Right (negate n)
  _ -> parseNatural text

-- | An index, a size or a power: a natural number that fits in an 'Int'. (Converted without this
-- test, a larger one would be another number, equal to it modulo 2^64.)
parseIndex :: ByteString -> Either Text Int
parseIndex text = asInt =<< parseNatural text

-- | The same with a sign, for the index -1 of F_0.
parseSignedIndex :: ByteString -> Either Text Int
parseSignedIndex text = asInt =<< parseWhole text

asInt :: Integer -> Either Text Int
asInt n = maybe (Left ("number too large: " <> showText n)) Right (toIntegralSized n)

parseNumber :: FormatVersion -> ByteString -> Either Text Rational
parseNumber version text
  | Char8.elem ';' text =
      Left ("polynomial value " <> showText text <> ": not supported by this version")
  | otherwise = case Char8.split '/' text of
      [whole] -> fromInteger <$> parseWhole whole
      [top, bottom] -> do
        p <- parseWhole top
        q <- parseNatural bottom
        if q < smallestDenominator
          then Left ("denominator " <> showText q <> " in " <> showText text)
          else if gcd p q /= 1
            then Left ("not in lowest terms: " <> showText text)
            else Right (p % q)
      _ -> Left ("not a rational number: " <> showText text)
  where smallestDenominator = case version of { Version0 -> 1; Version1 -> 2 }

-- | As version 1 writes it. The hashes depend on this.
showNumber :: Rational -> Text
showNumber x
  | denominator x == 1 = showText (numerator x)
  | otherwise = showText (numerator x) <> "/" <> showText (denominator x)

-- | As 'show' writes it: the bytes of a file with their escapes, a list with brackets.
showText :: Show a => a -> Text
showText = Text.pack . show
