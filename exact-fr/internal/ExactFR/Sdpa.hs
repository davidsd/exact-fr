-- | The sparse format of SDPA for a semidefinite program,
--
-- > minimize  c.x  such that  x_1 F_1 + ... + x_m F_m - F_0  is positive semidefinite,
--
-- with decimal numbers. Only the solver reads these files, so the rounding does no harm.
module ExactFR.Sdpa
  ( SdpaMatrix
  , sdpaText
  , sdpaIdentity
  , showDecimal
  , readDecimal
  ) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Char (isDigit)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (intersperse)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator, numerator)

-- | Block -> (row, column) -> value, with row <= column, all counted from 0.
type SdpaMatrix = IntMap (Map (Int, Int) Rational)

-- | The text, from the number of decimal digits of an entry, the sizes of the blocks, the costs
-- c_1, ..., c_m as they are to be printed, and the matrices F_0, ..., F_m.
sdpaText :: Int -> [Int] -> [Builder] -> [SdpaMatrix] -> LazyByteString.ByteString
sdpaText digits sizes costs matrices = Builder.toLazyByteString $
  line [Builder.intDec (length costs)]
  <> line [Builder.intDec (length sizes)]
  <> line (map Builder.intDec sizes)
  <> line costs
  <> mconcat
    [ line (map Builder.intDec [k, b + 1, row + 1, column + 1] ++ [showDecimal digits value])
    | (k, matrix) <- zip [0 ..] matrices
    , (b, entries) <- IntMap.toList matrix
    , ((row, column), value) <- Map.toList entries
    , value /= 0 ]
  where
    line parts = mconcat (intersperse (Builder.char7 ' ') parts) <> Builder.char7 '\n'

-- | The identity on blocks of these sizes.
sdpaIdentity :: [Int] -> SdpaMatrix
sdpaIdentity sizes = IntMap.fromList
  [ (b, Map.fromList [ ((i, i), 1) | i <- [0 .. size - 1] ]) | (b, size) <- zip [0 ..] sizes ]

-- | A rational as a decimal with this many significant digits.
showDecimal :: Int -> Rational -> Builder
showDecimal digits q
  | q == 0 = Builder.char7 '0'
  | otherwise =
      (if q < 0 then Builder.char7 '-' else mempty)
      <> Builder.string7 (take 1 mantissa) <> Builder.char7 '.' <> Builder.string7 (drop 1 mantissa)
      <> Builder.char7 'e' <> Builder.intDec (exponent10 - (digits - 1) + length mantissa - 1)
  where
    size = abs q
    guess = length (show (numerator size)) - length (show (denominator size))
    exponent10 = if size < 10 ^^ guess then guess - 1 else guess
    -- one digit more if the rounding reaches the next power of ten
    mantissa = show (round (size * 10 ^^ (digits - 1 - exponent10)) :: Integer)

-- | A decimal, plain or as @d.ddde+E@, read exactly. A number with a larger exponent than any
-- solver means is refused, since writing it out would take all the memory.
readDecimal :: ByteString -> Maybe Rational
readDecimal text = do
  digits <- nonempty (whole <> fraction)
  mantissa <- if Char8.all isDigit digits then fst <$> Char8.readInteger digits else Nothing
  exponent10 <- if Char8.null exponentPart then Just 0
    else wholeInt (dropPlus (Char8.drop 1 exponentPart))
  guard (abs exponent10 <= 100_000)
  pure (sign * fromInteger mantissa * 10 ^^ (exponent10 - Char8.length fraction))
  where
    sign = if "-" `isStart` text then -1 else 1
    unsigned = if "-" `isStart` text then Char8.drop 1 text else dropPlus text
    (number, exponentPart) = Char8.break (`elem` "eE") unsigned
    (whole, afterWhole) = Char8.break (== '.') number
    fraction = Char8.drop 1 afterWhole
    isStart start = Char8.isPrefixOf (Char8.pack start)
    dropPlus digits = fromMaybe digits (Char8.stripPrefix (Char8.pack "+") digits)
    nonempty digits = if Char8.null digits then Nothing else Just digits
    wholeInt digits = case Char8.readInt digits of
      Just (n, rest) | Char8.null rest -> Just n
      _ -> Nothing
