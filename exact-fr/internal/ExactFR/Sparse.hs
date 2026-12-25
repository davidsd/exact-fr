{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}

-- | Sparse rational matrices, for the bases of subspaces. Plain Haskell: the heavy exact work goes
-- through "ExactFR.LinearAlgebra".
module ExactFR.Sparse
  ( -- * Making
    sparseFromRows
  , fromDense
  , identityMatrix
  , diagonalMatrix
  , noColumns
    -- * Reading
  , sparseToRows
  , toDense
    -- * Computing
  , multiplySparse
  , transposeSparse
  , selectColumns
  , concatColumns
    -- * Lists of rows
  , identityRows
  , transposeRows
  , symmetricToRows
  ) where

import Data.IntMap.Strict qualified as IntMap

import ExactFR.LinearAlgebra (DenseMatrix, fromRows, toRows)
import ExactFR.Types (Entry (..), SparseMatrix (..))

-- | The matrix with this many rows and columns and these rows.
sparseFromRows :: Int -> Int -> [[Rational]] -> SparseMatrix
sparseFromRows numRows numColumns rows = MkSparseMatrix numRows numColumns $
  IntMap.filter (not . IntMap.null) (IntMap.fromList (zip [0 ..] (map nonzero rows)))
  where nonzero = IntMap.filter (/= 0) . IntMap.fromList . zip [0 ..]

fromDense :: Int -> Int -> DenseMatrix -> SparseMatrix
fromDense numRows numColumns = sparseFromRows numRows numColumns . toRows

identityMatrix :: Int -> SparseMatrix
identityMatrix size = diagonalMatrix (replicate size 1)

diagonalMatrix :: [Rational] -> SparseMatrix
diagonalMatrix values = MkSparseMatrix size size $
  IntMap.fromList [ (i, IntMap.singleton i value) | (i, value) <- zip [0 ..] values, value /= 0 ]
  where size = length values

-- | The matrix with this many rows and no columns.
noColumns :: Int -> SparseMatrix
noColumns numRows = MkSparseMatrix numRows 0 IntMap.empty

sparseToRows :: SparseMatrix -> [[Rational]]
sparseToRows matrix =
  [ [ IntMap.findWithDefault 0 column entries | column <- [0 .. matrix.numColumns - 1] ]
  | row <- [0 .. matrix.numRows - 1]
  , let entries = IntMap.findWithDefault IntMap.empty row matrix.entries ]

toDense :: SparseMatrix -> DenseMatrix
toDense matrix = fromRows matrix.numRows matrix.numColumns (sparseToRows matrix)

-- | A B.
multiplySparse :: SparseMatrix -> SparseMatrix -> SparseMatrix
multiplySparse a b
  | a.numColumns /= b.numRows =
      error ("multiplySparse: shapes " ++ show (a.numRows, a.numColumns) ++ " "
             ++ show (b.numRows, b.numColumns))
  | otherwise = MkSparseMatrix a.numRows b.numColumns $
      IntMap.filter (not . IntMap.null) (IntMap.map timesB a.entries)
  where
    timesB row = IntMap.filter (/= 0) $ IntMap.unionsWith (+)
      [ IntMap.map (* value) (IntMap.findWithDefault IntMap.empty k b.entries)
      | (k, value) <- IntMap.toList row ]

transposeSparse :: SparseMatrix -> SparseMatrix
transposeSparse matrix = MkSparseMatrix matrix.numColumns matrix.numRows $
  IntMap.fromListWith IntMap.union
    [ (column, IntMap.singleton row value)
    | (row, entries) <- IntMap.toList matrix.entries, (column, value) <- IntMap.toList entries ]

-- | The columns with these numbers, in this order.
selectColumns :: [Int] -> SparseMatrix -> SparseMatrix
selectColumns columns matrix = MkSparseMatrix matrix.numRows (length columns) $
  IntMap.filter (not . IntMap.null) (IntMap.map select matrix.entries)
  where
    select row = IntMap.fromList
      [ (new, value) | (new, old) <- zip [0 ..] columns, Just value <- [IntMap.lookup old row] ]

-- | [A, B], for two matrices with the same number of rows.
concatColumns :: SparseMatrix -> SparseMatrix -> SparseMatrix
concatColumns a b
  | a.numRows /= b.numRows = error "concatColumns: the numbers of rows differ"
  | otherwise = MkSparseMatrix a.numRows (a.numColumns + b.numColumns) $
      IntMap.unionWith IntMap.union a.entries
        (IntMap.map (IntMap.mapKeysMonotonic (+ a.numColumns)) b.entries)

-- | The rows of the identity.
identityRows :: Int -> [[Rational]]
identityRows size = [ [ if i == j then 1 else 0 | j <- [1 .. size] ] | i <- [1 .. size] ]

-- | The transpose of a matrix with this many columns, which its rows alone do not say if there are
-- none.
transposeRows :: Int -> [[a]] -> [[a]]
transposeRows numColumns = foldr (zipWith (:)) (replicate numColumns [])

-- | The rows of the symmetric matrix of this size with these entries, row <= column.
symmetricToRows :: Int -> [Entry] -> [[Rational]]
symmetricToRows size entries = sparseToRows $ MkSparseMatrix size size $
  IntMap.fromListWith IntMap.union $ concat
    [ [(row, IntMap.singleton column value), (column, IntMap.singleton row value)]
    | MkEntry row column value <- entries ]
