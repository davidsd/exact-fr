{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}

-- | Canonical bases and hashes of subspaces, as in docs/formats.md.
--
-- The canonical basis of a subspace of Q^n is the matrix whose transpose is in reduced row
-- echelon form. The canonical form of one subspace for each block has, block after block, the
-- line @block|<b>|<name>|<size>|<dimension>@, a line @label|<row>|<label>@ for each row, and the
-- rows of the basis (none if the dimension is 0). The hash is the SHA-256 of this text.
module ExactFR.Canonical
  ( canonicalBasis
  , faceHash
  , spanHash
  , sameSpan
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List (transpose)
import Data.Vector qualified as Vector

import ExactFR.Format.Line (fields, matrixRow, number)
import ExactFR.Format.Problem (sha256Hex)
import ExactFR.LinearAlgebra
import ExactFR.Sparse (concatColumns, toDense, transposeSparse)
import ExactFR.Types

-- | The vectors of the canonical basis of the span of the columns.
canonicalBasis :: SparseMatrix -> Either LinearAlgebraError [[Rational]]
canonicalBasis matrix
  | matrix.numColumns == 0 = Right []
  | otherwise = do
      (echelon, pivots) <- reducedRowEchelon (toDense (transposeSparse matrix))
      pure (take (length pivots) (toRows echelon))

canonicalForm :: Problem -> Subspace -> Either LinearAlgebraError Builder
canonicalForm problem subspace = do
  bases <- mapM canonicalBasis (Vector.toList subspace)
  pure (mconcat (zipWith3 blockForm [0 ..] (Vector.toList problem.blocks) bases))
  where
    blockForm :: Int -> Block -> [[Rational]] -> Builder
    blockForm b block basis =
      fields ["block", number b, block.name, number block.size, number (length basis)]
      <> mconcat [ fields ["label", number i, label]
                 | (i, label) <- zip [0 ..] (Vector.toList block.labels) ]
      <> foldMap matrixRow (transpose basis)

-- | The hash of the sum of the kept subspace and the one that was set aside.
faceHash :: Problem -> Subspace -> Subspace -> Either LinearAlgebraError ByteString
faceHash problem kept setAside = spanHash problem (Vector.zipWith concatColumns kept setAside)

spanHash :: Problem -> Subspace -> Either LinearAlgebraError ByteString
spanHash problem subspace =
  sha256Hex . LazyByteString.toStrict . Builder.toLazyByteString <$> canonicalForm problem subspace

-- | Whether the columns of the two matrices span the same subspace.
sameSpan :: SparseMatrix -> SparseMatrix -> Either LinearAlgebraError Bool
sameSpan a b = (==) <$> canonicalBasis a <*> canonicalBasis b
