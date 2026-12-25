{-# LANGUAGE StrictData #-}

-- | The library's exact linear algebra once more: textbook algorithms on lists of rows, in plain
-- Haskell and slow. The functions have the names of the library's, and the tests require the same
-- results.
module PureLinearAlgebra
  ( transpose
  , multiply
  , reducedRowEchelon
  , nullSpace
  , solve
  , testPositiveSemidefinite
  , Definiteness (..)
  , congruence
  , pivotColumnsModP
  , determinant
  ) where

import Data.List qualified as List
import Data.Word (Word64)

-- | The first argument is the number of columns, for a matrix without rows.
transpose :: Int -> [[a]] -> [[a]]
transpose numColumns = \case
  [] -> replicate numColumns []
  rows -> List.transpose rows

-- | A B, where B has this number of columns.
multiply :: Int -> [[Rational]] -> [[Rational]] -> [[Rational]]
multiply numColumns a b = [ [ sum (zipWith (*) row column) | column <- columns ] | row <- a ]
  where columns = transpose numColumns b

-- | The reduced row echelon form, with its zero rows, and the pivot columns.
reducedRowEchelon :: Int -> [[Rational]] -> ([[Rational]], [Int])
reducedRowEchelon = eliminate id recip

-- | The null space as the columns of a matrix, given by rows, that is the identity on the rows of
-- the free columns.
nullSpace :: Int -> [[Rational]] -> [[Rational]]
nullSpace numColumns a =
  [ [ component i j | j <- free ] | i <- [0 .. numColumns - 1] ]
  where
    (echelon, pivots) = reducedRowEchelon numColumns a
    free = [ j | j <- [0 .. numColumns - 1], j `notElem` pivots ]
    component i j = case lookup i (zip pivots echelon) of
      Just row -> negate (row !! j)
      Nothing -> if i == j then 1 else 0

-- | X with A X = B, where A is n x n; nothing if A is singular.
solve :: Int -> Int -> [[Rational]] -> [[Rational]] -> Maybe [[Rational]]
solve n numColumns a b
  | take n pivots == [0 .. n - 1] = Just (map (drop n) echelon)
  | otherwise = Nothing
  where (echelon, pivots) = reducedRowEchelon (n + numColumns) (zipWith (<>) a b)

data Definiteness
  = Definite
    -- | The pivots, and a basis of the kernel that is the identity on the other rows.
  | Semidefinite [Int] [[Rational]]
  | NegativePivotAt Int
  | ZeroDiagonalAt Int Int
  deriving stock (Eq, Show)

-- | Symmetric elimination that takes the first nonzero diagonal entry of what is left as its pivot.
testPositiveSemidefinite :: [[Rational]] -> Definiteness
testPositiveSemidefinite a = go [0 .. n - 1] a []
  where
    n = length a
    go left m pivots = case [ i | i <- left, m !! i !! i /= 0 ] of
      [] -> case [ (i, j) | i <- left, j <- left, i < j, m !! i !! j /= 0 ] of
        (i, j) : _ -> ZeroDiagonalAt i j
        [] -> finish (List.sort pivots)
      p : _
        | m !! p !! p < 0 -> NegativePivotAt p
        | otherwise ->
            let pivotRow = m !! p
                clear row = zipWith (\x y -> x - row !! p * y / pivotRow !! p) row pivotRow
            in go (filter (/= p) left) (map clear m) (p : pivots)
    finish pivots
      | length pivots == n = Definite
      | otherwise = Semidefinite pivots (nullSpaceOn pivots)
    -- the rows of the pivots span the row space, so the other columns are the free ones
    nullSpaceOn pivots =
      let free = filter (`notElem` pivots) [0 .. n - 1]
          order = pivots <> free
          permuted = [ [ a !! i !! j | j <- order ] | i <- pivots ]
          kernel = nullSpace n permuted
      in [ row | i <- [0 .. n - 1], (j, row) <- zip order kernel, i == j ]

-- | W^T S W, where W has this number of columns.
congruence :: Int -> [[Rational]] -> [[Rational]] -> [[Rational]]
congruence numColumns w s =
  multiply numColumns (transpose numColumns w) (multiply numColumns s w)

-- | The pivot columns modulo p of the matrix with these entries (row, column, value), where entries
-- at the same place are added.
pivotColumnsModP :: Word64 -> Int -> Int -> [(Int, Int, Word64)] -> [Int]
pivotColumnsModP p numRows numColumns entries =
  snd (eliminate (`mod` modulus) inverse numColumns rows)
  where
    modulus = toInteger p
    rows =
      [ [ sum [ toInteger v | (i', j', v) <- entries, (i', j') == (i, j) ] `mod` modulus
        | j <- [0 .. numColumns - 1] ]
      | i <- [0 .. numRows - 1] ]
    -- by Fermat's little theorem
    inverse x = power x (modulus - 2)
    power :: Integer -> Integer -> Integer
    power _ 0 = 1
    power x n
      | even n = power (x * x `mod` modulus) (n `div` 2)
      | otherwise = x * power x (n - 1) `mod` modulus

-- | Gauss-Jordan elimination: the echelon form and its pivot columns. The first argument is applied
-- to the result of each operation, and the second one gives the inverse of a number.
eliminate :: (Eq a, Num a) => (a -> a) -> (a -> a) -> Int -> [[a]] -> ([[a]], [Int])
eliminate normalize inverse numColumns = go 0 [] []
  where
    go j pivots done left
      | j >= numColumns = (reverse done <> left, reverse pivots)
      | otherwise = case break (\row -> row !! j /= 0) left of
          (_, []) -> go (j + 1) pivots done left
          (before, pivotRow : after) ->
            let scaled = map (\x -> normalize (x * inverse (pivotRow !! j))) pivotRow
                clear row = zipWith (\x y -> normalize (x - row !! j * y)) row scaled
            in go (j + 1) (j : pivots) (scaled : map clear done) (map clear (before <> after))

determinant :: [[Rational]] -> Rational
determinant rows = case span ((== [0]) . take 1) rows of
  (before, (pivot : right) : after) ->
    (if even (length before) then pivot else negate pivot) * determinant
      [ zipWith (\x y -> x - first * y / pivot) row right | first : row <- before <> after ]
  _ -> if null rows then 1 else 0
