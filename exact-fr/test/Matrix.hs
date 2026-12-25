{-# LANGUAGE OverloadedRecordDot #-}

-- | Matrix products from their definition, to compare the library's with.
module Matrix
  ( Matrix
  , asMatrix
  , matricesOf
  , combine
  , restrictTo
  ) where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

import ExactFR

-- | A symmetric matrix by its nonzero entries with row <= column.
type Matrix = Map (Int, Int) Rational

asMatrix :: [Entry] -> Matrix
asMatrix entries = Map.fromList [ ((i, j), v) | MkEntry i j v <- entries ]

-- | F_0 under -1 and each F_k under k, for one block.
matricesOf :: Block -> IntMap [Entry]
matricesOf block = IntMap.insert (-1) (constantMatrix block) (variableMatrices block)

combine :: [(Rational, Matrix)] -> Matrix
combine terms = Map.filter (/= 0) (Map.unionsWith (+) [ Map.map (a *) m | (a, m) <- terms ])

-- | W^T F W.
restrictTo :: SparseMatrix -> [Entry] -> Matrix
restrictTo w entries = Map.filter (/= 0) $ Map.fromListWith (+)
  [ ((a, b), x * v * y)
  | MkEntry i j v <- entries, (r, c) <- if i == j then [(i, j)] else [(i, j), (j, i)]
  , (a, x) <- row r, (b, y) <- row c, a <= b ]
  where
    row r = IntMap.toList (IntMap.findWithDefault IntMap.empty r w.entries)
