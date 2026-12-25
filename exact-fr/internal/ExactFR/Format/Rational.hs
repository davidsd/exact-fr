{-# LANGUAGE OverloadedStrings #-}

-- | Numbers in the text formats (docs/formats.md).
module ExactFR.Format.Rational
  ( FormatVersion (..)
  , showRational
  , rationalBuilder
  , parseRational
  , parseInt
  , parseNatural
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Char (isDigit)
import Data.Ratio (denominator, numerator, (%))

-- | Version 0 is that of the problem files without a @format@ line.
data FormatVersion = Version0 | Version1
  deriving stock (Eq, Show)

-- | The canonical form: an integer, or p/q in lowest terms with q > 1.
showRational :: Rational -> ByteString
showRational = LazyByteString.toStrict . Builder.toLazyByteString . rationalBuilder

rationalBuilder :: Rational -> Builder
rationalBuilder q
  | denominator q == 1 = Builder.integerDec (numerator q)
  | otherwise =
      Builder.integerDec (numerator q) <> Builder.char7 '/' <> Builder.integerDec (denominator q)

-- | An integer without a @+@, without leading zeros, and other than @-0@.
canonicalInteger :: ByteString -> Maybe Integer
canonicalInteger text
  | text == "0" = Just 0
  | Just digits <- Char8.stripPrefix "-" text = negate <$> positiveInteger digits
  | otherwise = positiveInteger text

-- | Digits, of which the first is not 0.
positiveInteger :: ByteString -> Maybe Integer
positiveInteger digits
  | Char8.all isDigit digits, Just (first, _) <- Char8.uncons digits, first /= '0' =
      fst <$> Char8.readInteger digits
  | otherwise = Nothing

-- | Version 1 has only canonical rationals. Version 0 has every p/q in lowest terms, also 1/1.
parseRational :: FormatVersion -> ByteString -> Either String Rational
parseRational version text = case Char8.split '/' text of
  [whole] | Just p <- canonicalInteger whole -> Right (fromInteger p)
  [top, bottom] | Just p <- canonicalInteger top, Just q <- positiveInteger bottom -> fraction p q
  _ -> Left ("not a rational: " ++ show (Char8.unpack text))
  where
    fraction p q
      | gcd p q /= 1 = Left ("rational not in lowest terms: " ++ Char8.unpack text)
      | q == 1 && version == Version1 =
          Left ("non-canonical rational (denominator 1): " ++ Char8.unpack text)
      | otherwise = Right (p % q)

parseInt :: ByteString -> Either String Int
parseInt text = case canonicalInteger text of
  Just n | Char8.length text < 19 -> Right (fromInteger n)
  _ -> Left ("not a canonical integer: " ++ show (Char8.unpack text))

-- | An integer that is not negative.
parseNatural :: ByteString -> Either String Int
parseNatural text = parseInt text >>= \n ->
  if n < 0 then Left ("negative: " ++ Char8.unpack text) else Right n
