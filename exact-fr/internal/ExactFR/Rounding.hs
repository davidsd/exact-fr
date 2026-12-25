-- | Rationals near given numbers.
module ExactFR.Rounding
  ( roundTo
  , rationalRowEchelon
  ) where

import Data.Ratio (denominator, numerator, (%))
import Data.Vector.Storable ((!))
import Data.Vector.Storable qualified as Storable

-- | Round to a multiple of 2^-bits.
roundTo :: Int -> Rational -> Rational
roundTo bits q = (round (q * 2 ^ bits) :: Integer) % (2 ^ bits)

-- | The reduced row echelon form of these rows, by complete pivoting, with entries recognized as
-- rationals up to this denominator, and the pivot column of each row. 'Nothing' if a pivot is tiny,
-- or if |x - p/q| q^2 >= 1e-3 for an entry x and its rational p/q.
rationalRowEchelon :: Integer -> [[Double]] -> Maybe ([[Rational]], [Int])
rationalRowEchelon maxDenominator givenRows = go 0 (map Storable.fromList givenRows) []
  where
    go :: Int -> [Storable.Vector Double] -> [Int] -> Maybe ([[Rational]], [Int])
    go step rows pivots
      | step == length givenRows = recognized rows pivots
      | null candidates || largest < 1e-6 = Nothing
      | otherwise = go (step + 1) eliminated (column : pivots)
      where
        candidates =
          [ (abs (values ! j), i, j)
          | (i, values) <- drop step (zip [0 ..] rows)
          , j <- [0 .. Storable.length values - 1], j `notElem` pivots ]
        (largest, row, column) = maximum candidates
        swapped = swap step row rows
        pivotRow = let values = swapped !! step in Storable.map (/ (values ! column)) values
        eliminated =
          [ if i == step then pivotRow
            else Storable.zipWith (\x y -> x - (values ! column) * y) values pivotRow
          | (i, values) <- zip [0 ..] swapped ]

    recognized rows pivots
      | maximum (0 : concat (zipWith (zipWith distance) floats rationals)) < 1e-3 =
          Just (rationals, reverse pivots)
      | otherwise = Nothing
      where
        floats = map Storable.toList rows
        rationals = map (map (limitDenominator maxDenominator . toRational)) floats

    distance x q = abs (x - fromRational q) * fromIntegral (denominator q) ^ (2 :: Int)

    swap a b xs
      | a == b = xs
      | otherwise =
          [ if i == a then xs !! b else if i == b then xs !! a else x | (i, x) <- zip [0 ..] xs ]

-- | The closest rational with at most this denominator, from the continued fraction.
limitDenominator :: Integer -> Rational -> Rational
limitDenominator maxDenominator x
  | denominator x <= maxDenominator = x
  | otherwise = go 0 1 1 0 (numerator x) (denominator x)
  where
    -- p0/q0 and p1/q1 are the last two convergents, n/d is what is left to expand
    go p0 q0 p1 q1 n d
      | q0 + a * q1 <= maxDenominator = go p1 q1 (p0 + a * p1) (q0 + a * q1) d (n - a * d)
      | abs (convergent - x) <= abs (between - x) = convergent
      | otherwise = between
      where
        a = n `div` d
        k = (maxDenominator - q0) `div` q1
        between = (p0 + k * p1) % (q0 + k * q1)
        convergent = p1 % q1
