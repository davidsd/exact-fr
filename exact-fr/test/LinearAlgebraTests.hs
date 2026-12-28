{-# LANGUAGE OverloadedRecordDot #-}

-- | The library's exact linear algebra on random matrices: the results are those of
-- "PureLinearAlgebra", and they satisfy their definitions.
module LinearAlgebraTests (linearAlgebraTests) where

import Data.IntMap.Strict qualified as IntMap
import Data.List (subsequences, transpose)
import Data.Vector qualified as Vector
import Data.Vector.Storable qualified as Storable
import Data.Word (Word64)
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck

import ExactFR.Canonical (canonicalBasis, sameSpan)
import ExactFR.DirectionMatrix
  (IndependentVariables (..), defaultPrime, independentVariables, isNonzeroAfterSubstitution
  , substitute)
import ExactFR.Format.Rational (FormatVersion (..), parseRational, showRational)
import ExactFR.LinearAlgebra
import ExactFR.Restrict (RestrictedBlock (..), RestrictedProblem (..))
import ExactFR.Sparse (sparseFromRows, symmetricToRows)
import ExactFR.Types (Entry (..))
import PureLinearAlgebra qualified as Pure

linearAlgebraTests :: TestTree
linearAlgebraTests = localOption (QuickCheckTests 400) $ testGroup "exact linear algebra"
  [ testProperty "a matrix is stored and read back" $ forAll anyMatrix $ \m ->
      toRows (dense m) === m.rows
  , testProperty "a rational number is written and read back" $ forAll anyRational $ \x ->
      parseRational Version1 (showRational x) === Right x
  , testProperty "reduced row echelon form" $ forAll anyMatrix $ \m ->
      succeeds (reducedRowEchelon (dense m)) $ \(echelon, pivots) ->
        (toRows echelon, pivots) === Pure.reducedRowEchelon m.numColumns m.rows
  , testProperty "null space" nullSpaceTest
  , testProperty "linear systems" solveTest
  , testProperty "products" productTest
  , testProperty "W^T S W" congruenceTest
  , testProperty "positive semidefinite, by elimination" semidefiniteTest
  , testProperty "positive definite, in ball arithmetic" ballTest
  , testProperty "pivot columns modulo a prime" pivotColumnsTest
  , testProperty "pivots modulo a prime, single entries first or not" pivotsTest
  , testProperty "independent variables" independentTest
  , testProperty "a linear form in new variables" substituteTest
  , testProperty "whether it vanishes, modulo a prime" isNonzeroTest
  , testCase "whether x_0 - x_1 vanishes, and a denominator that is the prime" $ do
      let isNonzero = isNonzeroAfterSubstitution defaultPrime
            (nonzeroRows (MkRows 2 2 [[1, 0], [0, 1]]))
      isNonzero (nonzero [1, -1]) @?= True
      isNonzero (nonzero [1 / fromIntegral defaultPrime, 1]) @?= False
  , testCase "the canonical basis of a span" $ do
      let basis = sparseFromRows 3 2 [[1, 0], [2, 1], [0, 3]]
      sameSpan basis (sparseFromRows 3 2 [[1, 1], [3, 2], [3, 0]]) @?= Right True
      sameSpan basis (sparseFromRows 3 2 [[1, 0], [2, 1], [0, 4]]) @?= Right False
      canonicalBasis basis @?= Right [[1, 0, -6], [0, 1, 3]]
  ]

succeeds :: Either LinearAlgebraError a -> (a -> Property) -> Property
succeeds result check = either (\failure -> counterexample (show failure) False) check result

-- | The form in y for x = B y is the row vector of the form times B.
substituteTest :: Property
substituteTest = forAll formAndBasis $ \(form, b) ->
  substitute (nonzeroRows b) (nonzero form)
    === nonzero [ sum (zipWith (*) form column) | column <- transpose b.rows ]

isNonzeroTest :: Property
isNonzeroTest = forAll formAndBasis $ \(form, b) ->
  let vanishes = all (\column -> sum (zipWith (*) form column) == 0) (transpose b.rows)
  in cover 5 vanishes "vanishes" $
       isNonzeroAfterSubstitution defaultPrime (nonzeroRows b) (nonzero form) === not vanishes

-- | A form in x and the matrix B of x = B y. In at least half of the cases the form vanishes on B's
-- columns.
formAndBasis :: Gen ([Rational], Rows)
formAndBasis = do
  m <- anyMatrix
  form <- vectorOf m.numRows anyRational
  let column j = [ row !! j | row <- m.rows ]
      valueOnColumns = [ sum (zipWith (*) form (column j)) | j <- [0 .. m.numColumns - 1] ]
  elements
    [ (form, m)
    , (form ++ [-1], MkRows (m.numRows + 1) m.numColumns (m.rows ++ [valueOnColumns])) ]

nonzero :: [Rational] -> IntMap.IntMap Rational
nonzero row = IntMap.fromList [ (i, x) | (i, x) <- zip [0 ..] row, x /= 0 ]

nonzeroRows :: Rows -> Vector.Vector (IntMap.IntMap Rational)
nonzeroRows b = Vector.fromList (map nonzero b.rows)

-- ------------------------------------------------------------ random matrices

-- | A matrix by rows. The numbers of rows and columns are kept, since either can be 0.
data Rows = MkRows
  { numRows    :: Int
  , numColumns :: Int
  , rows       :: [[Rational]]
  }
  deriving stock (Show)

dense :: Rows -> DenseMatrix
dense m = fromRows m.numRows m.numColumns m.rows

square :: [[Rational]] -> DenseMatrix
square m = fromRows (length m) (length m) m

-- | Some are zero, most are small, and some have about 200 bits above and below.
anyRational :: Gen Rational
anyRational = frequency
  [ (3, pure 0)
  , (6, quotient <$> choose (-9, 9) <*> choose (0, 5))
  , (2, quotient <$> large <*> large) ]
  where
    quotient a b = fromInteger a / fromInteger (1 + abs b)
    large = choose (-(2 ^ (200 :: Int)), 2 ^ (200 :: Int))

mostlyZero :: Gen Rational
mostlyZero = frequency [(5, pure 0), (1, anyRational)]

rowsOf :: Gen Rational -> Int -> Int -> Gen [[Rational]]
rowsOf entry n k = vectorOf n (vectorOf k entry)

-- | A product with a smaller size in between.
lowRank :: Int -> Int -> Gen [[Rational]]
lowRank n k = do
  between <- choose (0, max 0 (min n k - 1))
  if between == 0 then pure (replicate n (replicate k 0)) else
    Pure.multiply k <$> rowsOf anyRational n between <*> rowsOf anyRational between k

anyMatrix :: Gen Rows
anyMatrix = do
  n <- choose (0, 7)
  k <- choose (0, 7)
  MkRows n k <$> oneof [rowsOf anyRational n k, rowsOf mostlyZero n k, lowRank n k]

symmetric :: Gen Rational -> Int -> Gen [[Rational]]
symmetric entry n = do
  m <- rowsOf entry n n
  pure [ [ m !! min i j !! max i j | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

-- | B^T D B, where D is diagonal and has some zeros. Most have a kernel.
semidefinite :: Int -> Gen [[Rational]]
semidefinite n = do
  k <- choose (0, n + 1)
  b <- rowsOf anyRational k n
  weights <- vectorOf k (frequency [(1, pure 0), (3, fromInteger <$> choose (1, 7))])
  pure $ if k == 0 then replicate n (replicate n 0) else
    Pure.multiply n (Pure.transpose n b) (zipWith (\weight -> map (* weight)) weights b)

-- | Semidefinite, semidefinite with one smaller diagonal entry (usually indefinite), or arbitrary.
anySymmetric :: Gen [[Rational]]
anySymmetric = do
  n <- choose (0, 8)
  oneof
    [ semidefinite n, semidefinite n, symmetric anyRational n, symmetric mostlyZero n
    , if n == 0 then pure [] else do
        i <- choose (0, n - 1)
        x <- fromInteger <$> choose (1, 5)
        addToDiagonal (\j -> if j == i then -x / 3 else 0) <$> semidefinite n ]

addToDiagonal :: (Int -> Rational) -> [[Rational]] -> [[Rational]]
addToDiagonal term m =
  [ [ if i == j then x + term i else x | (j, x) <- zip [0 ..] row ] | (i, row) <- zip [0 ..] m ]

entriesOf :: [[Rational]] -> [Entry]
entriesOf m =
  [ MkEntry i j x | (i, row) <- zip [0 ..] m, (j, x) <- zip [0 ..] row, i <= j, x /= 0 ]

isZero :: [[Rational]] -> Bool
isZero = all (all (== 0))

-- ------------------------------------------------------------ the tests

nullSpaceTest :: Property
nullSpaceTest = forAll anyMatrix $ \m -> succeeds (nullSpace (dense m)) $ \found ->
  let basis = toRows found
      dimension = length (concat (take 1 basis))
  in conjoin
    [ basis === Pure.nullSpace m.numColumns m.rows
    , counterexample "A N is not zero" (isZero (Pure.multiply dimension m.rows basis)) ]

solveTest :: Property
solveTest = forAll (choose (0, 6)) $ \n -> forAll (choose (0, 4)) $ \k ->
  forAll (oneof [rowsOf anyRational n n, lowRank n n]) $ \a -> forAll (rowsOf anyRational n k) $
    \b ->
    succeeds (solve (square a) (fromRows n k b)) $ \found -> conjoin
      [ fmap toRows found === Pure.solve n k a b
      , maybe (property True) (\x -> Pure.multiply k a (toRows x) === b) found ]

productTest :: Property
productTest =
  forAll (choose (0, 6)) $ \n -> forAll (choose (0, 6)) $ \m -> forAll (choose (0, 6)) $ \k ->
    forAll (rowsOf anyRational n m) $ \a -> forAll (rowsOf mostlyZero m k) $ \b ->
      succeeds (multiply (fromRows n m a) (fromRows m k b)) $ \found ->
        toRows found === Pure.multiply k a b

congruenceTest :: Property
congruenceTest = forAll (choose (0, 7)) $ \n -> forAll (choose (0, 5)) $ \k ->
  forAll (rowsOf mostlyZero n k) $ \w ->
    forAll (listOf1 (oneof [symmetric anyRational n, symmetric mostlyZero n])) $ \matrices ->
      succeeds (congruences (sparseFromRows n k w) (map entriesOf matrices)) $ \found ->
        map (symmetricToRows k) found
          === [ if k == 0 then [] else Pure.congruence k w s | s <- matrices ]

-- | A symmetric matrix is positive semidefinite if and only if no principal minor is negative, and
-- positive definite if and only if the leading principal minors are positive, in any order of the
-- rows.
semidefiniteTest :: Property
semidefiniteTest = forAll anySymmetric $ \z ->
  succeeds (testPositiveSemidefinite (square z)) $ \found -> conjoin
    [ asPure found === Pure.testPositiveSemidefinite z
    , case found of
        PositiveDefinite ->
          counterexample "not definite" (leadingMinorsPositive [0 .. length z - 1] z)
        PositiveSemidefinite pivots kernel ->
          let k = toRows kernel
              others = filter (`notElem` pivots) [0 .. length z - 1]
              numVectors = length others
          in conjoin
            [ counterexample "Z K is not zero" (isZero (Pure.multiply numVectors z k))
            , [ k !! i | i <- others ]
                === [ [ if i == j then 1 else 0 | j <- others ] | i <- others ]
            , counterexample "not definite on the pivots" (leadingMinorsPositive pivots z)
            , counterexample "not semidefinite" (minorsNonnegative z) ]
        NotSemidefinite _ -> counterexample "semidefinite" (not (minorsNonnegative z)) ]
  where
    asPure = \case
      PositiveDefinite -> Pure.Definite
      PositiveSemidefinite pivots kernel -> Pure.Semidefinite pivots (toRows kernel)
      NotSemidefinite (NegativePivot i) -> Pure.NegativePivotAt i
      NotSemidefinite (ZeroDiagonalNonzeroRow i j) -> Pure.ZeroDiagonalAt i j
    minor m chosen = Pure.determinant [ [ m !! i !! j | j <- chosen ] | i <- chosen ]
    minorsNonnegative m = all ((>= 0) . minor m) (subsequences [0 .. length m - 1])
    leadingMinorsPositive order m =
      and [ minor m (take size order) > 0 | size <- [1 .. length order] ]

-- | What ball arithmetic proves agrees with the exact elimination: at 8 bits, which leave many
-- cases undecided, and at 128. 'positiveDefinite' tries up to 4096 bits and then eliminates, and
-- must always decide as the elimination does. Some of the matrices are changed by 2^-300 or 2^-5000
-- on the diagonal. The balls decide the first ones only beyond 300 bits, and the second ones never.
ballTest :: Property
ballTest = forAll (oneof [anySymmetric, nearly]) $ \m ->
  let exact = testPositiveSemidefinite (square m) == Right PositiveDefinite
      agrees bits = counterexample (show bits <> " bits") $
        succeeds (testPositiveDefiniteByBalls bits (square m)) $ \case
          BallPositiveDefinite -> property exact
          BallNegativePivot _ -> property (not exact)
          BallUndecided _ -> property True
  in conjoin [agrees 8, agrees 128, positiveDefinite (square m) === Right exact]
  where
    nearly = do
      x <- elements [2 ^^ (-300 :: Int), -(2 ^^ (-300 :: Int)), 2 ^^ (-5000 :: Int)]
      addToDiagonal (const x) <$> anySymmetric

-- | Small primes make matrices dependent that are not so over the rational numbers.
pivotColumnsTest :: Property
pivotColumnsTest = forAll (elements [3, 5, 7, 101, largePrime]) $ \p ->
  forAll (choose (0, 6)) $ \n -> forAll (choose (0, 6)) $ \k ->
    forAll (if n == 0 || k == 0 then pure [] else listOf (entryBelow n k (choose (0, p - 1)))) $
      \entries -> succeeds (pivotColumnsModP p n k entries)
        (=== Pure.pivotColumnsModP p n k entries)

-- | Many rows, of which many are repeated or have a single entry. Taking the rows with a single
-- entry first, and testing several rows at once, changes neither the rank nor the pivot columns,
-- and the chosen rows alone have that rank.
pivotsTest :: Property
pivotsTest = forAll (elements [101, largePrime]) $ \p ->
  forAll (choose (1, 60)) $ \n -> forAll (choose (1, 12)) $ \k ->
    forAll (listOf (entryBelow n k (choose (1, 5)))) $ \entries ->
      let
        singlesFirst = pivotsModPSinglesFirst p n k
          (Storable.fromList [ fromIntegral i | (i, _, _) <- entries ])
          (Storable.fromList [ fromIntegral j | (_, j, _) <- entries ])
          (Storable.fromList [ x | (_, _, x) <- entries ])
        columns = pivotColumnsModP p n k entries
        agrees pivots = conjoin
          [ Right pivots.columns === columns
          , length pivots.rows === length pivots.columns
          , fmap length (pivotColumnsModP p n k [ e
                                                | e@(i, _, _) <- entries, i `elem` pivots.rows ])
              === Right (length pivots.columns) ]
      in succeeds singlesFirst agrees .&&. succeeds (pivotsModP p n k entries) agrees

largePrime :: Word64
largePrime = 4611686018427387847

entryBelow :: Int -> Int -> Gen a -> Gen (Int, Int, a)
entryBelow n k value = (,,) <$> choose (0, n - 1) <*> choose (0, k - 1) <*> value

-- | The chosen variables have independent matrices, as many as there can be.
independentTest :: Property
independentTest = forAll (choose (1, 4)) $ \n -> forAll (choose (1, 6)) $ \numVariables ->
  forAll (vectorOf numVariables (symmetric mostlyZero n)) $ \matrices ->
    let
      variableMatrices =
        IntMap.filter (not . null) (IntMap.fromList (zip [0 ..] (map entriesOf matrices)))
      restricted = MkRestrictedProblem (Vector.singleton (MkRestrictedBlock n [] variableMatrices))
      rankOf chosen = length (snd (Pure.reducedRowEchelon (n * n) (map concat chosen)))
    in case independentVariables [largePrime] restricted IntMap.empty of
      Left why -> counterexample why False
      Right independent -> conjoin
        [ length independent.variables === rankOf matrices
        , rankOf [ matrices !! k | k <- independent.variables ]
            === length independent.variables ]
