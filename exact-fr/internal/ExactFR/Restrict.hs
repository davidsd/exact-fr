{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | A problem restricted to a subspace, W^T F_k W, and the matrices D(d) of directions.
--
-- The restricted matrices are kept sparse. A dense matrix is formed only for one direction and one
-- block, for the exact test of definiteness.
module ExactFR.Restrict
  ( RestrictedProblem (..)
  , RestrictedBlock (..)
  , blockMatrices
  , restrict
  , restrictFurther
  , directionEntries
  , restrictedDirection
  , pairing
  ) where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Vector (Vector)
import Data.Vector qualified as Vector

import ExactFR.LinearAlgebra (DenseMatrix, LinearAlgebraError (..), congruences, fromRows)
import ExactFR.Parallel (mapInParallel)
import ExactFR.Sparse (symmetricToRows)
import ExactFR.Types

newtype RestrictedProblem = MkRestrictedProblem
  { blocks :: Vector RestrictedBlock
  }

-- | The matrices W^T F_k W of one block, by their nonzero entries with row <= column, in increasing
-- order.
data RestrictedBlock = MkRestrictedBlock
  { size             :: Int
  , constantMatrix   :: [Entry]
  , variableMatrices :: IntMap [Entry]
  }

-- | F_0 and every F_k of the block.
blockMatrices :: RestrictedBlock -> [[Entry]]
blockMatrices block = block.constantMatrix : IntMap.elems block.variableMatrices

-- | W^T F_k W for every matrix of the problem.
restrict :: Problem -> Subspace -> Either LinearAlgebraError RestrictedProblem
restrict problem subspace =
  restrictBlocks (zip (map unrestricted (Vector.toList problem.blocks)) (Vector.toList subspace))
  where
    unrestricted block = MkRestrictedBlock
      { size = block.size
      , constantMatrix = Vector.toList block.constantMatrix
      , variableMatrices = IntMap.map Vector.toList block.variableMatrices
      }

-- | Restrict a restricted problem once more, and keep only the matrices of these variables. (They
-- are independent ones, and the others are combinations of them, also on a smaller subspace.)
restrictFurther
  :: Subspace -> [Int] -> RestrictedProblem -> Either LinearAlgebraError RestrictedProblem
restrictFurther subspace variables restricted =
  restrictBlocks (zip (map select (Vector.toList restricted.blocks)) (Vector.toList subspace))
  where
    wanted = IntSet.fromList variables
    select block = MkRestrictedBlock
      { size = block.size
      , constantMatrix = block.constantMatrix
      , variableMatrices = IntMap.restrictKeys block.variableMatrices wanted
      }

restrictBlocks
  :: [(RestrictedBlock, SparseMatrix)] -> Either LinearAlgebraError RestrictedProblem
restrictBlocks = fmap (MkRestrictedProblem . Vector.fromList) . sequence
  . mapInParallel (uncurry restrictBlock)

restrictBlock :: RestrictedBlock -> SparseMatrix -> Either LinearAlgebraError RestrictedBlock
restrictBlock block w
  | w.numColumns == 0 = Right (restrictedBlock [] [])
  | Just newRow <- selectedRows w =
      let select entries =
            [ MkEntry row column entry.value
            | entry <- entries
            , Just row <- [IntMap.lookup entry.row newRow]
            , Just column <- [IntMap.lookup entry.column newRow] ]
          selected = restrictedBlock (select block.constantMatrix) (map select variableMatrices)
      in length (concat (blockMatrices selected)) `seq` Right selected
  | otherwise = congruences w (block.constantMatrix : variableMatrices) >>= \case
      constant : others -> Right (restrictedBlock constant others)
      [] -> Left (BadInput "congruences returned nothing")
  where
    (variables, variableMatrices) = unzip (IntMap.toList block.variableMatrices)
    restrictedBlock constant others = MkRestrictedBlock
      { size = w.numColumns
      , constantMatrix = constant
      , variableMatrices = IntMap.filter (not . null) (IntMap.fromList (zip variables others))
      }

-- | If the columns of W are different unit vectors, in increasing order: the column of each row
-- that is one of them. To restrict is then to select entries.
selectedRows :: SparseMatrix -> Maybe (IntMap Int)
selectedRows w
  | all isUnit w.entries, IntMap.elems columns == [0 .. w.numColumns - 1] = Just columns
  | otherwise = Nothing
  where
    isUnit row = IntMap.elems row == [1]
    columns = IntMap.mapMaybe (fmap fst . IntMap.lookupMin) w.entries

-- | The nonzero entries of D(d) = sum_k d_k F_k in one block of the problem. F_0 is not in it.
directionEntries :: Block -> Direction -> [Entry]
directionEntries block direction =
  [ MkEntry row column value | ((row, column), value) <- Map.toList total, value /= 0 ]
  where
    total = Map.unionsWith (+)
      [ Map.fromList [ ((entry.row, entry.column), d * entry.value)
                     | entry <- Vector.toList matrix ]
      | (k, d) <- IntMap.toList direction, Just matrix <- [IntMap.lookup k block.variableMatrices] ]

-- | W^T D(d) W in one block.
restrictedDirection
  :: Block -> SparseMatrix -> Direction -> Either LinearAlgebraError DenseMatrix
restrictedDirection block w direction = do
  restricted <- congruences w [directionEntries block direction]
  pure (fromRows size size (symmetricToRows size (concat restricted)))
  where size = w.numColumns

-- | <F, Y> = tr F Y, for a symmetric matrix F by its entries with row <= column.
pairing :: [Entry] -> Vector (Vector Rational) -> Rational
pairing entries y = sum
  [ (if entry.row == entry.column then 1 else 2) * entry.value
      * (y Vector.! entry.row Vector.! entry.column)
  | entry <- entries ]
