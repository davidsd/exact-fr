{-# LANGUAGE StrictData #-}

-- | Interval arithmetic with dyadic endpoints, rounded outward, and the LDL^T factorization of a
-- symmetric rational matrix in it: the checker's proof of positive definiteness. Every operation
-- returns an interval that contains the exact result of the same operation on any points of its
-- argument intervals, so a pivot whose interval is positive is a positive pivot. Pure Haskell on
-- GHC's Integer. It shares no code with exact-fr.
--
-- The primitives are exported so that the test suite can check each one against exact rational
-- arithmetic: the checker is only as sound as their rounding directions.
module ExactFRCheck.Interval
  ( -- * Dyadic numbers
    Dyadic (..)
  , dyadicToRational
  , roundDyadicDown
  , roundDyadicUp
  , rationalDown
  , rationalUp
    -- * Intervals
  , Interval (..)
  , intervalOfRational
  , subInterval
  , mulInterval
  , divByPositive
    -- * Positive definiteness
  , IntervalVerdict (..)
  , intervalLDL
  , precisions
  ) where

import Data.Bits (shiftL, shiftR)
import Data.Ratio (denominator, numerator)

-- | The exact number @mantissa * 2^exponent@.
data Dyadic = MkDyadic Integer Int
  deriving stock (Show)

-- | Convert the dyadic to its exact rational value.
dyadicToRational :: Dyadic -> Rational
dyadicToRational (MkDyadic m e)
  | e >= 0 = fromInteger (m `shiftL` e)
  | otherwise = fromInteger m / fromInteger (1 `shiftL` negate e)

addDyadic :: Dyadic -> Dyadic -> Dyadic
addDyadic (MkDyadic a e) (MkDyadic b f)
  | e <= f = MkDyadic (a + (b `shiftL` (f - e))) e
  | otherwise = MkDyadic ((a `shiftL` (e - f)) + b) f

negateDyadic :: Dyadic -> Dyadic
negateDyadic (MkDyadic m e) = MkDyadic (negate m) e

mulDyadic :: Dyadic -> Dyadic -> Dyadic
mulDyadic (MkDyadic a e) (MkDyadic b f) = MkDyadic (a * b) (e + f)

-- | -1, 0 or 1.
signDyadic :: Dyadic -> Int
signDyadic (MkDyadic m _) = fromInteger (signum m)

isAtMost :: Dyadic -> Dyadic -> Bool
isAtMost x y = signDyadic (addDyadic y (negateDyadic x)) >= 0

-- | The number of bits of |x| (0 for 0).
bitLength :: Integer -> Int
bitLength = go 0 . abs
  where go n y | y >= 18446744073709551616 = go (n + 64) (y `shiftR` 64)
               | y > 0 = go (n + 1) (y `shiftR` 1)
               | otherwise = n

-- | The largest dyadic with at most @bits@ significant bits that is <= x. 'shiftR' on a negative
-- Integer rounds toward minus infinity, so this rounds down for either sign. Zero is written with
-- exponent 0: products and sums keep the smaller exponent, so an exact zero carried along a long
-- elimination would otherwise drift to exponents far below its neighbors', and every later sum
-- would shift the other operand by that many bits.
roundDyadicDown :: Int -> Dyadic -> Dyadic
roundDyadicDown _ (MkDyadic 0 _) = MkDyadic 0 0
roundDyadicDown bits x@(MkDyadic m e)
  | excess <= 0 = x
  | otherwise = MkDyadic (m `shiftR` excess) (e + excess)
  where excess = bitLength m - bits

-- | The smallest dyadic with at most @bits@ significant bits that is >= x.
roundDyadicUp :: Int -> Dyadic -> Dyadic
roundDyadicUp bits = negateDyadic . roundDyadicDown bits . negateDyadic

-- | A rational rounded down to a dyadic with at least @bits@ significant bits: floor(x 2^s) 2^-s,
-- with 'div' (floor) for either sign.
rationalDown :: Int -> Rational -> Dyadic
rationalDown bits x
  | s >= 0 = MkDyadic ((a `shiftL` s) `div` b) (negate s)
  | otherwise = MkDyadic (a `div` (b `shiftL` negate s)) (negate s)
  where
    a = numerator x
    b = denominator x
    s = bits + bitLength b - bitLength a + 64

-- | Round a rational up using the same binary scale as 'rationalDown'.
rationalUp :: Int -> Rational -> Dyadic
rationalUp bits = negateDyadic . rationalDown bits . negate

-- | The closed interval [lower, upper], lower <= upper.
data Interval = MkInterval Dyadic Dyadic
  deriving stock (Show)

-- | Enclose a rational by rounding it down and up at the given precision.
intervalOfRational :: Int -> Rational -> Interval
intervalOfRational bits x = MkInterval (rationalDown bits x) (rationalUp bits x)

-- | Enclose all differences of a point in the first interval minus one in the second.
subInterval :: Int -> Interval -> Interval -> Interval
subInterval bits (MkInterval a b) (MkInterval c d) =
  MkInterval (roundDyadicDown bits (addDyadic a (negateDyadic d)))
             (roundDyadicUp bits (addDyadic b (negateDyadic c)))

-- | The product: the least and the greatest of the four products of endpoints, rounded outward.
mulInterval :: Int -> Interval -> Interval -> Interval
mulInterval bits (MkInterval a b) (MkInterval c d) =
  MkInterval (roundDyadicDown bits (extreme isAtMost))
    (roundDyadicUp bits (extreme (flip isAtMost)))
  where
    endpointProducts = [mulDyadic a c, mulDyadic a d, mulDyadic b c, mulDyadic b d]
    extreme comesFirst = foldr1 (\x y -> if comesFirst x y then x else y) endpointProducts

-- | x / y for an interval y of positive numbers (the caller has proved its lower end positive).
divByPositive :: Int -> Interval -> Interval -> Interval
divByPositive bits (MkInterval a b) (MkInterval c d) =
  MkInterval (rationalDown bits (minimum quotients)) (rationalUp bits (maximum quotients))
  where quotients = [ dyadicToRational x / dyadicToRational y | x <- [a, b], y <- [c, d] ]

-- | The precisions at which 'intervalLDL' is tried before the exact elimination: 128 bits, doubled
-- while a pivot's interval contains 0, up to 4096. An undecided pivot at p bits is within about
-- 2^-p (relative to the entries) of 0, so each doubling decides every matrix whose smallest pivot
-- is that much further from 0, for about twice the work of the precision before; what is still
-- undecided at 4096 bits is singular or within ~2^-4000 of it, where the exact elimination is
-- cheap enough or the only way. The program exact-fr uses the same precisions, so that a witness
-- it proved by balls is proved here by intervals at a similar one.
precisions :: [Int]
precisions = takeWhile (<= 4096) (iterate (* 2) 128)

-- | What the pivot intervals prove at a single precision.
data IntervalVerdict = PositiveDefinite | NotPositiveDefinite | Undecided
  deriving stock (Eq, Show)

-- | LDL^T of a symmetric matrix (rows of equal length n) in interval arithmetic at @bits@ bits,
-- left-looking:
--
--   d_j = a_jj - sum_k l_jk w_jk,  w_ij = a_ij - sum_k l_ik w_jk,  l_ij = w_ij / d_j  (k < j),
--
-- where w_ik = l_ik d_k. The interval of d_j contains the exact pivot
-- det(A_[0..j]) / det(A_[0..j-1]).
--
-- * 'PositiveDefinite' means all pivots have strictly positive lower bounds.
-- * 'NotPositiveDefinite' means a strictly negative pivot follows positive ones.
-- * 'Undecided' means a pivot interval contains zero.
--
-- Rows of L and W are kept reversed (newest first), and the sums run over k in the same order.
intervalLDL :: Int -> [[Rational]] -> IntervalVerdict
intervalLDL bits rows0 = go [ (map (intervalOfRational bits) row, ([], [])) | row <- rows0 ]
  where
    dot acc ls ws = foldl' (\s (l, w) -> subInterval bits s (mulInterval bits l w)) acc (zip ls ws)
    go [] = PositiveDefinite
    go ((rowj, (lj, wj)) : rest)
      | signDyadic dLower > 0 = foldr seq () next `seq` go next
      | signDyadic dUpper < 0 = NotPositiveDefinite
      | otherwise = Undecided
      where
        j = length lj
        -- rowj has n > j entries: every row has n, and j counts the rows already eliminated
        pivot@(MkInterval dLower dUpper) = dot (rowj !! j) lj wj
        next = map eliminate rest
        eliminate (rowi, (li, wi)) =
          let w = dot (rowi !! j) li wj
              l = divByPositive bits w pivot
          in w `seq` l `seq` (rowi, (l : li, w : wi))
