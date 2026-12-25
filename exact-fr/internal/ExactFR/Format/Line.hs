{-# LANGUAGE OverloadedStrings #-}

-- | Lines of the text formats (docs/formats.md), as they are written.
module ExactFR.Format.Line
  ( fields
  , number
  , matrixRow
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as Char8
import Data.List (intersperse)

import ExactFR.Format.Rational (rationalBuilder)

-- | A line of fields with @|@ between them.
fields :: [ByteString] -> Builder
fields = line . intersperse (Builder.char7 '|') . map Builder.byteString

number :: Int -> ByteString
number = Char8.pack . show

-- | A row of a matrix: its values with spaces between them.
matrixRow :: [Rational] -> Builder
matrixRow = line . intersperse (Builder.char7 ' ') . map rationalBuilder

line :: [Builder] -> Builder
line parts = mconcat parts <> Builder.char7 '\n'
