{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | Exact matrices as lists of rows, and the checker's algorithms, the simplest ones that do.
--
-- Positive definiteness: LDL^T in interval arithmetic, which is a proof either way when every
-- pivot's interval is positive or the first other one is negative, and fraction-free elimination
-- when the intervals leave it open. Ranks, null spaces and canonical bases: the reduced row echelon
-- form.
module ExactFRCheck.Matrix
  ( -- * Dense matrices
    Matrix (numRows, numColumns, rows)
  , fromRows
  , identity
  , noColumns
  , multiply
  , transpose
  , isZero
  , isSymmetric
  , selectRows
  , selectColumns
  , dropColumns
  , joinColumns
    -- * Symmetric matrices by their entries
  , Entry (..)
  , denseSymmetric
  , multiplySymmetric
  , pairing
    -- * Decisions
  , positiveDefinite
  , positiveDefiniteByElimination
  , echelonForm
  , rank
  , nullSpace
  ) where

import Data.IntMap.Strict qualified as IntMap
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ratio (denominator, numerator)
import Data.Set qualified as Set

import ExactFRCheck.Interval (IntervalVerdict (..), intervalLDL, precisions)

-- | Made by 'fromRows' and the functions below. The shape is kept, so that an n x 0 matrix and a 0
-- x n matrix are different ones.
data Matrix = MkMatrix
  { numRows    :: Int
  , numColumns :: Int
  , rows       :: ~[[Rational]]
  }
  deriving stock (Eq, Show)

-- | The matrix with so many rows and columns and these rows. It is an error of the program if they
-- do not fit.
fromRows :: Int -> Int -> [[Rational]] -> Matrix
fromRows n k entries
  | length entries == n && all ((== k) . length) entries = MkMatrix n k entries
  | otherwise = error ("fromRows: the rows do not make a matrix of " ++ show (n, k))

identity :: Int -> Matrix
identity n = fromRows n n [ [ if i == j then 1 else 0 | j <- [1 .. n] ] | i <- [1 .. n] ]

-- | The matrix with n rows and no column.
noColumns :: Int -> Matrix
noColumns n = fromRows n 0 (replicate n [])

transpose :: Matrix -> Matrix
transpose matrix = MkMatrix matrix.numColumns matrix.numRows $
  if matrix.numRows == 0 then replicate matrix.numColumns [] else List.transpose matrix.rows

multiply :: Matrix -> Matrix -> Matrix
multiply a b
  | a.numColumns /= b.numRows = error "multiply: the shapes do not fit"
  | otherwise = MkMatrix a.numRows b.numColumns
      [ [ sum (zipWith (*) row column) | column <- columnsOfB ] | row <- a.rows ]
  where columnsOfB = (transpose b).rows

isZero :: Matrix -> Bool
isZero matrix = all (all (== 0)) matrix.rows

isSymmetric :: Matrix -> Bool
isSymmetric matrix = matrix == transpose matrix

selectRows :: [Int] -> Matrix -> Matrix
selectRows chosen matrix =
  MkMatrix (length chosen) matrix.numColumns [ matrix.rows !! i | i <- chosen ]

selectColumns :: [Int] -> Matrix -> Matrix
selectColumns chosen matrix =
  MkMatrix matrix.numRows (length chosen) [ [ row !! j | j <- chosen ] | row <- matrix.rows ]

dropColumns :: [Int] -> Matrix -> Matrix
dropColumns dropped matrix =
  selectColumns [ j | j <- [0 .. matrix.numColumns - 1], Set.notMember j set ] matrix
  where set = Set.fromList dropped

-- | The columns of the first matrix and then those of the second one.
joinColumns :: Matrix -> Matrix -> Matrix
joinColumns a b
  | a.numRows /= b.numRows = error "joinColumns: the numbers of rows differ"
  | otherwise = MkMatrix a.numRows (a.numColumns + b.numColumns) (zipWith (++) a.rows b.rows)

-- ------------------------------------------------------------ symmetric matrices by their entries

-- | An entry with row <= column of a symmetric matrix. It stands for (column, row) too.
data Entry = MkEntry
  { row    :: Int
  , column :: Int
  , value  :: Rational
  }
  deriving stock (Eq, Show)

-- | The matrix with n rows from its entries. Entries at the same place are added.
denseSymmetric :: Int -> [Entry] -> Matrix
denseSymmetric n entries =
  fromRows n n [ [ Map.findWithDefault 0 (min i j, max i j) places | j <- [0 .. n - 1] ]
               | i <- [0 .. n - 1] ]
  where places = Map.fromListWith (+) [ ((entry.row, entry.column), entry.value)
                                      | entry <- entries ]

-- | F V, for a symmetric F.
multiplySymmetric :: [Entry] -> Matrix -> Matrix
multiplySymmetric entries matrix = MkMatrix matrix.numRows matrix.numColumns
  [ IntMap.findWithDefault (replicate matrix.numColumns 0) i products
  | i <- [0 .. matrix.numRows - 1] ]
  where
    rowsOfMatrix = IntMap.fromList (zip [0 ..] matrix.rows)
    products = List.foldl' addEntry IntMap.empty entries
    addEntry sums entry
      | entry.row == entry.column = addRow entry.row entry.column entry.value sums
      | otherwise =
          addRow entry.column entry.row entry.value (addRow entry.row entry.column entry.value sums)
    addRow i j x = IntMap.insertWith (zipWith (+)) i (map (x *) (rowsOfMatrix IntMap.! j))

-- | <F, Y> = tr F Y, for a symmetric F.
pairing :: [Entry] -> Map (Int, Int) Rational -> Rational
pairing entries y = sum
  [ entry.value * (if i == j then at (i, i) else at (i, j) + at (j, i))
  | entry <- entries, let { i = entry.row; j = entry.column } ]
  where at place = Map.findWithDefault 0 place y

-- ------------------------------------------------------------ decisions

-- | Whether a symmetric matrix is positive definite. (The caller tests that it is symmetric.) The
-- matrix without rows is. The numbers of the elimination grow to n times the size of the entries,
-- which is hours for 1,000 rows, and those of the intervals keep their size.
positiveDefinite :: Matrix -> Bool
positiveDefinite matrix = matrix.numRows == matrix.numColumns && decide precisions
  where
    decide [] = positiveDefiniteByElimination matrix
    decide (bits : higher) = case intervalLDL bits matrix.rows of
      PositiveDefinite -> True
      NotPositiveDefinite -> False
      Undecided -> decide higher

-- | The same by Bareiss' fraction-free elimination of the matrix times a common denominator. Its
-- pivots are the leading principal minors, and the matrix is positive definite if and only if all
-- are positive.
positiveDefiniteByElimination :: Matrix -> Bool
positiveDefiniteByElimination matrix = go 1 (map (map toWhole) matrix.rows)
  where
    common = List.foldl' lcm 1 [ denominator x | row <- matrix.rows, x <- row ]
    toWhole x = numerator x * (common `div` denominator x)
    go :: Integer -> [[Integer]] -> Bool
    go previous ((pivot : firstRow) : below)
      | pivot <= 0 = False
      | otherwise = go pivot
          [ zipWith (\a b -> (pivot * a - factor * b) `quot` previous) row firstRow
          | factor : row <- below ]
    go _ _ = True

-- | The reduced row echelon form: its nonzero rows, and its pivot columns.
echelonForm :: Matrix -> ([[Rational]], [Int])
echelonForm matrix = go 0 matrix.rows [] []
  where
    go j left done pivots
      | j >= matrix.numColumns || null left = (reverse done, reverse pivots)
      | otherwise = case break (\row -> row !! j /= 0) left of
          (_, []) -> go (j + 1) left done pivots
          (before, pivotRow : after) ->
            let scaled = map (/ (pivotRow !! j)) pivotRow
                clear row = case row !! j of
                  0 -> row
                  factor -> zipWith (\a b -> a - factor * b) row scaled
            in go (j + 1) (map clear (before ++ after)) (scaled : map clear done) (j : pivots)

rank :: Matrix -> Int
rank = length . snd . echelonForm

-- | A basis of the vectors v with M v = 0, as the columns of a matrix.
nullSpace :: Matrix -> Matrix
nullSpace matrix = transpose (fromRows (length free) n [ map (component j) [0 .. n - 1]
                                                       | j <- free ])
  where
    n = matrix.numColumns
    (echelon, pivots) = echelonForm matrix
    rowWithPivot = IntMap.fromList (zip pivots echelon)
    free = [ j | j <- [0 .. n - 1], IntMap.notMember j rowWithPivot ]
    -- of the vector that is 1 in the free column j
    component j i = case IntMap.lookup i rowWithPivot of
      Just row -> negate (row !! j)
      Nothing -> if i == j then 1 else 0
