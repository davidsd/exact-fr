{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MagicHash             #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | The byte encoding of rational matrices at the boundary to the C code, described in
-- cbits/efr_kernel.h. The integers in it are the bytes of GMP's mpz_import and mpz_export, the most
-- significant one first.
module ExactFR.LinearAlgebra.Encode
  ( DenseMatrix (..)
  , fromRows
  , toRows
  , encodeEntries
  , encodeSparse
  , decodeEntries
  , decodeInts
  , decodeList
  ) where

import Control.Monad (replicateM)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Internal (unsafeCreate)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.ByteString.Unsafe (unsafeIndex, unsafeUseAsCStringLen)
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IntMap
import Data.Ratio (denominator, numerator, (%))
import GHC.Exts (Int (..), Ptr (..), int2Word#, word2Int#)
import GHC.Num.Integer (integerFromAddr, integerSizeInBase#, integerToAddr)
import System.IO.Unsafe (unsafeDupablePerformIO)

import ExactFR.Types (Entry (..), SparseMatrix (..))

-- | A dense rational matrix in the C code's encoding, with its header.
data DenseMatrix = MkDenseMatrix
  { numRows    :: Int
  , numColumns :: Int
  , bytes      :: ByteString
  }
  deriving stock Eq

instance Show DenseMatrix where
  show matrix = unwords ["fromRows", show matrix.numRows, show matrix.numColumns
                        , show (toRows matrix)]

-- ------------------------------------------------------------ encoding

encodeInt :: Int -> Builder
encodeInt = Builder.int64LE . fromIntegral

-- | The bytes of the absolute value.
magnitude :: Integer -> ByteString
magnitude 0 = ByteString.empty
magnitude n = unsafeCreate count $ \(Ptr address) -> () <$ integerToAddr (abs n) address 1#
  where count = I# (word2Int# (integerSizeInBase# 256## (abs n)))

encodeRational :: Rational -> Builder
encodeRational q =
  encodeInt (if numerator q < 0 then negate size else size) <> Builder.byteString top
  <> encodeInt (ByteString.length bottom) <> Builder.byteString bottom
  where
    top = magnitude (numerator q)
    bottom = magnitude (denominator q)
    size = ByteString.length top

-- | The matrix with this many rows and columns and these rows.
fromRows :: Int -> Int -> [[Rational]] -> DenseMatrix
fromRows numRows numColumns rows
  | length rows /= numRows || any ((/= numColumns) . length) rows =
      error ("fromRows: shape " ++ show (numRows, numColumns) ++ " does not match the rows")
  | otherwise = MkDenseMatrix numRows numColumns $
      LazyByteString.toStrict $ Builder.toLazyByteString $
        encodeInt numRows <> encodeInt numColumns <> foldMap (foldMap encodeRational) rows

-- | A sparse matrix with this many rows and columns, by its entries in increasing order.
encodeEntries :: Int -> Int -> [Entry] -> Builder
encodeEntries numRows numColumns entries =
  encodeInt numRows <> encodeInt numColumns <> encodeInt (length entries)
    <> foldMap encodeEntry entries
  where
    encodeEntry entry = encodeInt entry.row <> encodeInt entry.column <> encodeRational entry.value

encodeSparse :: SparseMatrix -> Builder
encodeSparse matrix = encodeEntries matrix.numRows matrix.numColumns
  [ MkEntry row column value
  | (row, columns) <- IntMap.toList matrix.entries, (column, value) <- IntMap.toList columns ]

-- ------------------------------------------------------------ decoding

-- | A reader of bytes: from the bytes and a position in them, the value and the position after it.
newtype Reader a = MkReader { run :: ByteString -> Int -> (a, Int) }

instance Functor Reader where
  fmap f reader = MkReader $ \bytes start -> let (a, end) = reader.run bytes start in (f a, end)

instance Applicative Reader where
  pure a = MkReader $ \_ start -> (a, start)
  readFunction <*> readArgument = MkReader $ \bytes start ->
    let (f, middle) = readFunction.run bytes start
        (a, end) = readArgument.run bytes middle
    in (f a, end)

instance Monad Reader where
  reader >>= next = MkReader $ \bytes start ->
    let (a, middle) = reader.run bytes start in (next a).run bytes middle

-- | The value at the beginning of the bytes.
decode :: Reader a -> ByteString -> a
decode reader bytes = fst (reader.run bytes 0)

decodeInt :: Reader Int
decodeInt = MkReader $ \bytes start ->
  if start + 8 > ByteString.length bytes then error "matrix buffer: truncated int64" else
  let addByte k word = (word `shiftL` 8) .|. fromIntegral (unsafeIndex bytes (start + k))
  in (fromIntegral (foldr addByte (0 :: Int64) [0 .. 7]), start + 8)

-- | A nonnegative integer of this many bytes.
decodeMagnitude :: Int -> Reader Integer
decodeMagnitude 0 = pure 0
decodeMagnitude size = MkReader $ \bytes start ->
  if start + size > ByteString.length bytes then error "matrix buffer: truncated integer" else
  let slice = ByteString.take size (ByteString.drop start bytes)
      value = unsafeDupablePerformIO $ unsafeUseAsCStringLen slice $ \(Ptr address, I# count) ->
        integerFromAddr (int2Word# count) address 1#
  in value `seq` (value, start + size)

decodeRational :: Reader Rational
decodeRational = do
  signedSize <- decodeInt
  top <- decodeMagnitude (abs signedSize)
  bottom <- decodeMagnitude =<< decodeInt
  let !value = (if signedSize < 0 then negate top else top) % bottom
  pure value

toRows :: DenseMatrix -> [[Rational]]
toRows matrix = decode readRows matrix.bytes
  where
    readRows = do
      numRows <- decodeInt
      numColumns <- decodeInt
      replicateM numRows (replicateM numColumns decodeRational)

-- | The entries of a sparse matrix.
decodeEntries :: ByteString -> [Entry]
decodeEntries = decode $ do
  _ <- decodeInt
  _ <- decodeInt
  count <- decodeInt
  replicateM count (MkEntry <$> decodeInt <*> decodeInt <*> decodeRational)

decodeInts :: ByteString -> [Int]
decodeInts bytes = decode (replicateM (ByteString.length bytes `div` 8) decodeInt) bytes

-- | A list of buffers, each with its length before it.
decodeList :: ByteString -> [ByteString]
decodeList = decode $ do
  count <- decodeInt
  replicateM count $ do
    size <- decodeInt
    MkReader $ \bytes start -> (ByteString.take size (ByteString.drop start bytes), start + size)
