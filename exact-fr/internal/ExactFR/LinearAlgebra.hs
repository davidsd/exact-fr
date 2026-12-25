{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | Exact linear algebra over the rationals, by FLINT behind the C boundary of
-- cbits/efr_kernel.cpp.
--
-- Equal inputs give equal outputs: the C code keeps no state between calls. Each call is a @safe@
-- foreign call, so that a long one does not stop the runtime. The parallelism is over blocks, in
-- Haskell. Errors come back as 'LinearAlgebraError'. A failure inside FLINT, which cannot return
-- after one, ends the process with a message and the exit code 70.
module ExactFR.LinearAlgebra
  ( DenseMatrix (..)
  , fromRows
  , toRows
  , LinearAlgebraError (..)
  , orMessage
    -- * Over the rationals
  , reducedRowEchelon
  , nullSpace
  , solve
  , multiply
  , congruences
    -- * Definiteness
  , Definiteness (..)
  , PsdRejection (..)
  , testPositiveSemidefinite
  , BallVerdict (..)
  , testPositiveDefiniteByBalls
  , positiveDefinite
    -- * Modulo a prime
  , Pivots (..)
  , pivotColumnsModP
  , pivotsModP
  , pivotsModPSinglesFirst
  ) where

import Control.Exception (Exception (..))
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LazyByteString
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Int (Int32, Int64)
import Data.Vector.Storable qualified as Storable
import Data.Word (Word64, Word8)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray, withArrayLen)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek, peekByteOff, pokeByteOff)
import System.IO.Unsafe (unsafePerformIO)

import ExactFR.LinearAlgebra.Encode
import ExactFR.Types (Entry, SparseMatrix (..))

data LinearAlgebraError = BadInput String | TooLarge String
  deriving stock (Eq, Show)

instance Exception LinearAlgebraError where
  displayException = \case
    BadInput why -> "exact linear algebra: " <> why
    TooLarge why -> "exact linear algebra: too large: " <> why

-- | The error as its message.
orMessage :: Exception e => Either e a -> Either String a
orMessage = first displayException

-- ------------------------------------------------------------ the C boundary

-- | efr_buf: { uint8_t *data; int64_t len; }, 16 bytes.
type Buffer = Ptr ()

foreign import ccall safe "efr_init" c_init :: IO CInt
foreign import ccall unsafe "efr_buf_free" c_buf_free :: Buffer -> IO ()
foreign import ccall safe "efr_rref" c_rref
  :: Ptr Word8 -> Int64 -> Buffer -> Buffer -> CString -> Int64 -> IO CInt
foreign import ccall safe "efr_nullspace" c_nullspace
  :: Ptr Word8 -> Int64 -> Buffer -> CString -> Int64 -> IO CInt
foreign import ccall safe "efr_solve" c_solve
  :: Ptr Word8 -> Int64 -> Ptr Word8 -> Int64 -> Buffer -> CString -> Int64 -> IO CInt
foreign import ccall safe "efr_mul" c_mul
  :: Ptr Word8 -> Int64 -> Ptr Word8 -> Int64 -> Buffer -> CString -> Int64 -> IO CInt
foreign import ccall safe "efr_ldlt_psd" c_ldlt
  :: Ptr Word8 -> Int64 -> Ptr Int32 -> Ptr Int64 -> Ptr Int64 -> Buffer -> Buffer
  -> CString -> Int64 -> IO CInt
foreign import ccall safe "efr_pd_balls" c_pd_balls
  :: Ptr Word8 -> Int64 -> Int64 -> Ptr Int32 -> Ptr Int64 -> CString -> Int64 -> IO CInt
foreign import ccall safe "efr_congruences" c_congruences
  :: Ptr Word8 -> Int64 -> Int64 -> Ptr Word8 -> Int64 -> Buffer -> CString -> Int64 -> IO CInt
foreign import ccall safe "efr_rank_mod_p" c_rank_mod_p
  :: Word64 -> Int64 -> Int64 -> Int64 -> Ptr Int64 -> Ptr Int64 -> Ptr Word64
  -> Ptr Int64 -> Ptr Int64 -> CString -> Int64 -> IO CInt
foreign import ccall safe "efr_rank_mod_p_rows" c_rank_mod_p_rows
  :: Word64 -> Int64 -> Int64 -> Int64 -> Ptr Int64 -> Ptr Int64 -> Ptr Word64
  -> Ptr Int64 -> Ptr Int64 -> Ptr Int64 -> Int64 -> CString -> Int64 -> IO CInt

-- | The length of the buffer for an error message.
messageLength :: Int
messageLength = 1024

{-# NOINLINE initialized #-}
initialized :: ()
initialized = unsafePerformIO $ do
  code <- c_init
  unless (code == 0) $ error "efr_init failed"

-- | The result of calls into the C code, as a pure value.
runExact :: IO a -> a
runExact action = initialized `seq` unsafePerformIO action
{-# NOINLINE runExact #-}

withBytes :: ByteString -> (Ptr Word8 -> Int64 -> IO a) -> IO a
withBytes bytes go =
  unsafeUseAsCStringLen bytes $ \(pointer, size) -> go (castPtr pointer) (fromIntegral size)

withMatrix :: DenseMatrix -> (Ptr Word8 -> Int64 -> IO a) -> IO a
withMatrix = withBytes . (.bytes)

-- | Give the action a buffer that the C code fills, and return what it holds afterwards.
withBuffer :: (Buffer -> IO a) -> IO (a, ByteString)
withBuffer go = allocaBytes 16 $ \buffer -> do
  pokeByteOff buffer 0 nullPtr
  pokeByteOff buffer 8 (0 :: Int64)
  result <- go buffer
  pointer <- peekByteOff buffer 0 :: IO (Ptr Word8)
  size <- peekByteOff buffer 8 :: IO Int64
  bytes <- if pointer == nullPtr
    then pure ByteString.empty
    else ByteString.packCStringLen (castPtr pointer, fromIntegral size)
  c_buf_free buffer
  pure (result, bytes)

-- | The exit code of a C function and its message.
withMessage :: (CString -> Int64 -> IO CInt) -> IO (CInt, String)
withMessage call = allocaBytes messageLength $ \buffer -> do
  pokeByteOff buffer 0 (0 :: Word8)
  code <- call buffer (fromIntegral messageLength)
  (,) code <$> peekCString buffer

-- | Call a C function for which every code but 0 is an error.
withError :: (CString -> Int64 -> IO CInt) -> IO (Either LinearAlgebraError ())
withError call = do
  (code, message) <- withMessage call
  pure $ case code of
    0 -> Right ()
    2 -> Left (BadInput ("singular: " ++ message))
    3 -> Left (TooLarge message)
    _ -> Left (BadInput message)

denseFromBytes :: ByteString -> DenseMatrix
denseFromBytes bytes = case decodeInts (ByteString.take 16 bytes) of
  [numRows, numColumns] -> MkDenseMatrix numRows numColumns bytes
  _ -> error "exact linear algebra: short output buffer"

-- ------------------------------------------------------------ over the rationals

-- | The reduced row echelon form and its pivot columns.
reducedRowEchelon :: DenseMatrix -> Either LinearAlgebraError (DenseMatrix, [Int])
reducedRowEchelon a = runExact $ withMatrix a $ \pa la -> do
  ((result, echelon), pivots) <- withBuffer $ \pivotBuffer -> withBuffer $ \echelonBuffer ->
    withError (c_rref pa la echelonBuffer pivotBuffer)
  pure $ (denseFromBytes echelon, decodeInts pivots) <$ result

-- | Columns spanning {v : A v = 0}, the identity on the rows that are not pivots.
nullSpace :: DenseMatrix -> Either LinearAlgebraError DenseMatrix
nullSpace a = runExact $ withMatrix a $ \pa la -> do
  (result, bytes) <- withBuffer $ \buffer -> withError (c_nullspace pa la buffer)
  pure $ denseFromBytes bytes <$ result

-- | A X = B for a square matrix A, or 'Nothing' if A is singular.
solve :: DenseMatrix -> DenseMatrix -> Either LinearAlgebraError (Maybe DenseMatrix)
solve a b = runExact $ withMatrix a $ \pa la -> withMatrix b $ \pb lb -> do
  ((code, message), bytes) <- withBuffer $ \buffer -> withMessage (c_solve pa la pb lb buffer)
  pure $ case code of
    0 -> Right (Just (denseFromBytes bytes))
    2 -> Right Nothing
    3 -> Left (TooLarge message)
    _ -> Left (BadInput message)

multiply :: DenseMatrix -> DenseMatrix -> Either LinearAlgebraError DenseMatrix
multiply a b = runExact $ withMatrix a $ \pa la -> withMatrix b $ \pb lb -> do
  (result, bytes) <- withBuffer $ \buffer -> withError (c_mul pa la pb lb buffer)
  pure $ denseFromBytes bytes <$ result

-- | W^T S W for many symmetric matrices S at once. The matrices are given and returned by their
-- nonzero entries with row <= column, in increasing order.
congruences :: SparseMatrix -> [[Entry]] -> Either LinearAlgebraError [[Entry]]
congruences w matrices = runExact $
  withBytes (built (encodeSparse w)) $ \pw lw -> withBytes encodedMatrices $ \ps ls -> do
    (result, bytes) <- withBuffer $ \buffer ->
      withError (c_congruences pw lw (fromIntegral (length matrices)) ps ls buffer)
    pure $ map decodeEntries (decodeList bytes) <$ result
  where
    built = LazyByteString.toStrict . Builder.toLazyByteString
    encodedMatrices = built (foldMap withLength matrices)
    withLength entries =
      let bytes = built (encodeEntries w.numRows w.numRows entries)
      in Builder.int64LE (fromIntegral (ByteString.length bytes)) <> Builder.byteString bytes

-- ------------------------------------------------------------ definiteness

data PsdRejection
  = -- | The remainder's pivot at this row is negative.
    NegativePivot Int
  | -- | Every remaining diagonal entry is zero, but not the entry at this row and column.
    ZeroDiagonalNonzeroRow Int Int
  deriving stock (Eq, Show)

data Definiteness
  = PositiveDefinite
  | -- | The pivot rows, on which the matrix is positive definite, and a basis of the null space
    -- that is the identity on the other rows.
    PositiveSemidefinite [Int] DenseMatrix
  | NotSemidefinite PsdRejection
  deriving stock (Eq, Show)

-- | Decide exactly whether a symmetric matrix is positive definite or semidefinite, by LDL^T.
testPositiveSemidefinite :: DenseMatrix -> Either LinearAlgebraError Definiteness
testPositiveSemidefinite a = runExact $ withMatrix a $ \pa la ->
  with (0 :: Int32) $ \pVerdict -> with (0 :: Int64) $ \pRow -> with (0 :: Int64) $ \pColumn -> do
    ((result, nullVectors), pivots) <- withBuffer $ \pivotBuffer -> withBuffer $ \nullBuffer ->
      withError (c_ldlt pa la pVerdict pRow pColumn pivotBuffer nullBuffer)
    verdict <- peek pVerdict
    row <- fromIntegral <$> peek pRow
    column <- fromIntegral <$> peek pColumn
    pure $ result >> case verdict of
      0 -> Right PositiveDefinite
      1 -> Right (PositiveSemidefinite (decodeInts pivots) (denseFromBytes nullVectors))
      2 -> Right (NotSemidefinite (NegativePivot row))
      3 -> Right (NotSemidefinite (ZeroDiagonalNonzeroRow row column))
      _ -> Left (BadInput ("efr_ldlt_psd: verdict " ++ show verdict))

-- | What LDL^T in ball arithmetic proves: that the matrix is positive definite, or that it is not,
-- since the pivot at this row is negative, or nothing, since the ball of the pivot at this row
-- contains 0.
data BallVerdict = BallPositiveDefinite | BallNegativePivot Int | BallUndecided Int
  deriving stock (Eq, Show)

-- | LDL^T of a symmetric matrix in ball arithmetic with this many bits.
testPositiveDefiniteByBalls :: Int -> DenseMatrix -> Either LinearAlgebraError BallVerdict
testPositiveDefiniteByBalls bits a = runExact $ withMatrix a $ \pa la ->
  with (0 :: Int32) $ \pVerdict -> with (0 :: Int64) $ \pRow -> do
    result <- withError (c_pd_balls pa la (fromIntegral bits) pVerdict pRow)
    verdict <- peek pVerdict
    row <- fromIntegral <$> peek pRow
    pure $ result >> case verdict of
      0 -> Right BallPositiveDefinite
      2 -> Right (BallNegativePivot row)
      4 -> Right (BallUndecided row)
      _ -> Left (BadInput ("efr_pd_balls: verdict " ++ show verdict))

-- | Whether the symmetric matrix is positive definite. Every answer is a proof either way.
--
-- It is decided by LDL^T in ball arithmetic at 128 bits, then at twice the precision while a
-- pivot's ball contains 0, up to 4096 bits. Only a matrix that is still undecided there (a pivot
-- within about 2^-4000 of 0, relative to the entries) goes to the exact elimination
-- 'testPositiveSemidefinite', whose numbers grow to n times the size of the entries: hours on
-- blocks of 1,000 rows, where the balls cost n^3/6 multiply-adds at a fixed precision.
--
-- The independent checker tries the same precisions in its own interval arithmetic, so that what
-- is proved here by balls is proved there by intervals at a similar precision, not by its exact
-- elimination.
positiveDefinite :: DenseMatrix -> Either LinearAlgebraError Bool
positiveDefinite a = go 128
  where
    go bits
      | bits > 4096 = (== PositiveDefinite) <$> testPositiveSemidefinite a
      | otherwise = testPositiveDefiniteByBalls bits a >>= \case
          BallPositiveDefinite -> Right True
          BallNegativePivot _ -> Right False
          BallUndecided _ -> go (2 * bits)

-- ------------------------------------------------------------ modulo a prime

-- | The pivot columns, and as many rows that are independent. Both are increasing, and the number
-- of each is the rank.
data Pivots = MkPivots
  { columns :: [Int]
  , rows    :: [Int]
  }
  deriving stock (Eq, Show)

-- | The pivot columns modulo the prime of a sparse matrix with this many rows and columns, given
-- by its entries (row, column, value modulo the prime).
pivotColumnsModP
  :: Word64 -> Int -> Int -> [(Int, Int, Word64)] -> Either LinearAlgebraError [Int]
pivotColumnsModP prime numRows numColumns entries = runExact $
  withArrayLen [ fromIntegral row | (row, _, _) <- entries ] $ \numEntries pRows ->
  withArrayLen [ fromIntegral column | (_, column, _) <- entries ] $ \_ pColumns ->
  withArrayLen [ value | (_, _, value) <- entries ] $ \_ pValues ->
  allocaArray (max 1 numColumns) $ \pPivots -> with (0 :: Int64) $ \pRank -> do
    result <- withError $ c_rank_mod_p prime (fromIntegral numRows) (fromIntegral numColumns)
      (fromIntegral numEntries) pRows pColumns pValues pRank pPivots
    rank <- fromIntegral <$> peek pRank
    pivots <- map fromIntegral <$> peekArray rank pPivots
    pure (pivots <$ result)

-- | The pivot columns modulo the prime and the rows that are independent of all rows before them.
pivotsModP :: Word64 -> Int -> Int -> [(Int, Int, Word64)] -> Either LinearAlgebraError Pivots
pivotsModP prime numRows numColumns entries = pivotsOfVectors 0 prime numRows numColumns
  (Storable.fromList [ fromIntegral row | (row, _, _) <- entries ])
  (Storable.fromList [ fromIntegral column | (_, column, _) <- entries ])
  (Storable.fromList [ value | (_, _, value) <- entries ])

-- | The same for tens of millions of entries, given by the vectors of their rows, columns and
-- values. The rows with a single nonzero entry are taken first, then the others in order: the pivot
-- columns are the same, the rows are others, and it is far less work.
pivotsModPSinglesFirst
  :: Word64 -> Int -> Int -> Storable.Vector Int64 -> Storable.Vector Int64
  -> Storable.Vector Word64 -> Either LinearAlgebraError Pivots
pivotsModPSinglesFirst = pivotsOfVectors 1

-- | The first argument is that of efr_rank_mod_p_rows: 1 to take the rows with one entry first.
pivotsOfVectors
  :: Int64 -> Word64 -> Int -> Int -> Storable.Vector Int64 -> Storable.Vector Int64
  -> Storable.Vector Word64 -> Either LinearAlgebraError Pivots
pivotsOfVectors singlesFirst prime numRows numColumns rowNumbers columnNumbers values = runExact $
  Storable.unsafeWith rowNumbers $ \pRows -> Storable.unsafeWith columnNumbers $ \pColumns ->
  Storable.unsafeWith values $ \pValues ->
  allocaArray (max 1 numColumns) $ \pPivotColumns ->
  allocaArray (max 1 (min numRows numColumns)) $ \pPivotRows -> with (0 :: Int64) $ \pRank -> do
    result <- withError $ c_rank_mod_p_rows prime (fromIntegral numRows) (fromIntegral numColumns)
      (fromIntegral (Storable.length values)) pRows pColumns pValues pRank pPivotColumns pPivotRows
      singlesFirst
    rank <- fromIntegral <$> peek pRank
    columns <- map fromIntegral <$> peekArray rank pPivotColumns
    rows <- map fromIntegral <$> peekArray rank pPivotRows
    pure (MkPivots { columns = columns, rows = rows } <$ result)
