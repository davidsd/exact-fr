{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | The interval arithmetic of the checker against exact rational arithmetic that is written here,
-- with nothing from the checker's own exact routines. Each operation must enclose the exact result,
-- and the factorization must never contradict the exact pivots, at any precision.
--
-- Among the matrices are nearly singular ones, B B^T +- 2^-k with k around each precision that the
-- checker tries and beyond the last one. There the directions of rounding decide the answer. The
-- certificates of the fixtures are decided at 128 bits and cannot show such a mistake.
module IntervalTests (intervalTests) where

import Data.List (transpose)
import Data.Ratio ((%))
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Test.Tasty.QuickCheck

import ExactFRCheck.Interval
import ExactFRCheck.Matrix (Matrix, fromRows, positiveDefinite, positiveDefiniteByElimination)

intervalTests :: TestTree
intervalTests = testGroup "intervals"
  [ testGroup "each operation encloses the exact result" (map (repeated 20000)
      [ testProperty "a rational number, closely" rationalEnclosed
      , testProperty "rounding of a dyadic number" dyadicEnclosed
      , testProperty "difference" (encloses subInterval (-))
      , testProperty "product" (encloses mulInterval (*))
      , testProperty "quotient by a positive interval" quotientEnclosed ])
  , testGroup "positive definiteness agrees with the exact pivots" (map (repeated 6000)
      [ testProperty "intervals, at every precision, where they decide" intervalsAgree
      , testProperty "elimination" (agrees positiveDefiniteByElimination)
      , testProperty "intervals and then elimination" (agrees positiveDefinite) ])
  , testCase "128 bits decide at least half of a fixed sample" $ do
      -- elimination would hide intervals that never decide anything, at an enormous cost
      let matrices = unGen (vectorOf 2000 anySymmetric) (mkQCGen 1) 30
          decided = length [ () | m <- matrices, intervalLDL 128 m.rows /= Undecided ]
      assertBool (show decided <> " of 2000") (2 * decided >= 2000)
  ]
  where repeated n = localOption (QuickCheckTests n)

-- ------------------------------------------------------------ the operations

newtype Bits = MkBits Int
  deriving stock (Show)

instance Arbitrary Bits where
  arbitrary = MkBits <$> choose (2, 140)

rationalEnclosed :: Bits -> Property
rationalEnclosed (MkBits bits) = forAll anyRational $ \x ->
  let lower = dyadicToRational (rationalDown bits x)
      upper = dyadicToRational (rationalUp bits x)
  in counterexample "not enclosed" (lower <= x && x <= upper)
       .&&. counterexample "too wide" (x == 0 || upper - lower <= abs x * 2 ^^ negate (bits - 2))

dyadicEnclosed :: Bits -> Property
dyadicEnclosed (MkBits bits) = forAll (rationalDown 400 <$> anyRational) $ \x ->
  dyadicToRational (roundDyadicDown bits x) <= dyadicToRational x
    && dyadicToRational x <= dyadicToRational (roundDyadicUp bits x)

encloses
  :: (Int -> Interval -> Interval -> Interval) -> (Rational -> Rational -> Rational) -> Bits ->
    Property
encloses operation exact (MkBits bits) =
  forAll ((,) <$> pointInInterval bits <*> pointInInterval bits) $ \((x, i), (y, j)) ->
    exact x y `isIn` operation bits i j

quotientEnclosed :: Bits -> Property
quotientEnclosed (MkBits bits) =
  forAll ((,) <$> pointInInterval bits <*> pointInInterval bits) $ \((x, i), (y, j)) ->
    lowerEnd j > 0 ==> (x / y) `isIn` divByPositive bits i j

lowerEnd, upperEnd :: Interval -> Rational
lowerEnd (MkInterval lower _) = dyadicToRational lower
upperEnd (MkInterval _ upper) = dyadicToRational upper

isIn :: Rational -> Interval -> Bool
isIn x interval = lowerEnd interval <= x && x <= upperEnd interval

-- | An interval and a point in it. In two of three cases the point is an end: the products and
-- quotients of the ends are what decides the result.
pointInInterval :: Int -> Gen (Rational, Interval)
pointInInterval bits = do
  x <- anyRational
  width <- abs <$> anyRational
  let interval = MkInterval (rationalDown bits x) (rationalUp bits (x + width))
      (lower, upper) = (lowerEnd interval, upperEnd interval)
  part <- choose (0, 1000)
  point <- elements [lower, upper, lower + (upper - lower) * (part % 1000)]
  pure (point, interval)

-- | Zero, small integers, dyadic numbers with about 128 bits, and fractions of numbers with up to
-- 300 bits, of both signs.
anyRational :: Gen Rational
anyRational = do
  sign <- elements [1, -1]
  size <- frequency
    [ (1, pure 0)
    , (1, fromInteger <$> choose (1, 20))
    , (1, (\m e -> fromInteger m * 2 ^^ e) <$> (withBits =<< choose (120, 136))
      <*> choose (-300, 300 :: Int))
    , (3, (%) <$> (withBits =<< choose (1, 300)) <*> (withBits =<< choose (1, 300)))
    ]
  pure (sign * size)

-- | A positive number with exactly so many bits.
withBits :: Int -> Gen Integer
withBits bits = choose (2 ^ (bits - 1), 2 ^ bits - 1)

-- ------------------------------------------------------------ matrices

data Symmetric = MkSymmetric
  { madeAs :: String
  , rows   :: [[Rational]]
  }

instance Show Symmetric where
  show matrix = matrix.madeAs <> ": " <> show matrix.rows

intervalsAgree :: Property
intervalsAgree = forAll anySymmetric $ \m ->
  let expected = if isPositiveDefinite m.rows then PositiveDefinite else NotPositiveDefinite
  in conjoin
       [ counterexample (show bits <> " bits")
         (intervalLDL bits m.rows `elem` [Undecided, expected])
       | bits <- 8 : 64 : precisions ]

agrees :: (Matrix -> Bool) -> Property
agrees decide = forAll anySymmetric $ \m ->
  let n = length m.rows
  in decide (fromRows n n m.rows) === isPositiveDefinite m.rows

-- | By Gaussian elimination over the rational numbers: all pivots are positive.
isPositiveDefinite :: [[Rational]] -> Bool
isPositiveDefinite = \case
  (pivot : right) : below -> pivot > 0 && isPositiveDefinite
    [ zipWith (\a b -> a - factor * b / pivot) row right | factor : row <- below ]
  _ -> True

-- | A matrix with random entries; B B^T, singular if B has fewer columns than rows; the same, or a
-- Hilbert matrix, plus or minus 2^-k.
anySymmetric :: Gen Symmetric
anySymmetric = do
  n <- choose (1, 9)
  numColumns <- choose (1, n)
  b <- vectorOf n (vectorOf numColumns smallRational)
  k <- elements distances
  sign <- elements [1, -1]
  let square = [ [ sum (zipWith (*) u v) | v <- b ] | u <- b ]
      hilbert = [ [ 1 % toInteger (i + j - 1) | j <- [1 .. n] ] | i <- [1 .. n] ]
      shifted = plusIdentity (sign * 2 ^^ negate k)
      shift = (if sign > 0 then " + 2^-" else " - 2^-") <> show k
  entries <- vectorOf n (vectorOf n anyRational)
  elements
    [ MkSymmetric "random" (zipWith (zipWith (\x y -> (x + y) / 2)) entries (transpose entries))
    , MkSymmetric "B B^T" square
    , MkSymmetric ("B B^T" <> shift) (shifted square)
    , MkSymmetric ("Hilbert" <> shift) (shifted hilbert)
    ]
  where
    smallRational = (%) <$> choose (-50, 50) <*> choose (1, 7)
    -- around each precision from 128 to 4096 bits, and beyond, where only elimination decides
    distances =
      [ 20, 60, 100, 118, 122, 126, 128, 130, 134, 140, 200, 250, 256, 262, 300, 500, 506, 510, 512
      , 514, 520, 600, 1020, 1024, 1030, 2040, 2048, 2056, 4090, 4096, 4100, 5000 ] :: [Int]

plusIdentity :: Rational -> [[Rational]] -> [[Rational]]
plusIdentity x rows =
  [ [ if i == j then entry + x else entry | (j, entry) <- zip [1 ..] row ]
  | (i, row) <- zip [1 :: Int ..] rows ]
