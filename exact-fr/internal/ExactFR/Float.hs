-- | Eigenvalues and singular values in double precision, by cbits/efr_float.cpp. They only suggest
-- directions, so rounding errors do no harm.
module ExactFR.Float
  ( symmetricEigen
  , rightSingular
  ) where

import Data.Int (Int64)
import Data.Vector.Storable (Vector, (!))
import Data.Vector.Storable qualified as Vector
import Data.Vector.Storable.Mutable qualified as Mutable
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr)
import System.IO.Unsafe (unsafePerformIO)

foreign import ccall safe "efr_sym_eigen_d" c_eigen
  :: Int64 -> Ptr Double -> Ptr Double -> Ptr Double -> IO CInt
foreign import ccall safe "efr_svd_right_d" c_svd
  :: Int64 -> Int64 -> Ptr Double -> Ptr Double -> Ptr Double -> IO CInt

-- | The eigenvalues, increasing, and their eigenvectors, of the symmetric matrix of this size,
-- given row by row.
symmetricEigen :: Int -> Vector Double -> (Vector Double, [Vector Double])
symmetricEigen size matrix
  | size == 0 = (Vector.empty, [])
  | Vector.length matrix /= size * size = error "symmetricEigen: shape"
  | otherwise = (values, [ Vector.generate size (\k -> vectors ! (k * size + j))
                         | j <- [0 .. size - 1] ])
  where
    (values, vectors) = filled size (size * size) $ \pValues pVectors ->
      Vector.unsafeWith matrix $ \pMatrix -> c_eigen (fromIntegral size) pMatrix pValues pVectors

-- | The singular values, decreasing, and the right singular vectors, of the matrix with this many
-- rows and columns, given row by row.
rightSingular :: Int -> Int -> Vector Double -> (Vector Double, [Vector Double])
rightSingular numRows numColumns matrix
  | numColumns == 0 = (Vector.empty, [])
  | Vector.length matrix /= numRows * numColumns = error "rightSingular: shape"
  | otherwise =
      (values, [ Vector.slice (k * numColumns) numColumns vectors | k <- [0 .. numColumns - 1] ])
  where
    (values, vectors) = filled numColumns (numColumns * numColumns) $ \pValues pVectors ->
      Vector.unsafeWith matrix $ \pMatrix ->
        c_svd (fromIntegral numRows) (fromIntegral numColumns) pMatrix pValues pVectors

-- | Two vectors of these lengths, filled by the C function.
filled :: Int -> Int -> (Ptr Double -> Ptr Double -> IO CInt) -> (Vector Double, Vector Double)
filled length1 length2 fill = unsafePerformIO $ do
  vector1 <- Mutable.replicate length1 0
  vector2 <- Mutable.replicate length2 0
  _ <- Mutable.unsafeWith vector1 $ \p1 -> Mutable.unsafeWith vector2 $ \p2 -> fill p1 p2
  (,) <$> Vector.unsafeFreeze vector1 <*> Vector.unsafeFreeze vector2
