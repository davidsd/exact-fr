{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | The checker's own reader of certificates (.qcert, docs/formats.md). Whatever breaks the grammar
-- is an error. What depends on the problem, such as the sizes of the matrices, is tested in
-- "ExactFRCheck.Check".
module ExactFRCheck.Certificate
  ( Certificate (..)
  , BlockMatrices
  , Start (..)
  , Step (..)
  , ExposingStep (..)
  , Kernel (..)
  , QuotientStep (..)
  , CommonKernel (..)
  , Validity (..)
  , DualMatrices (..)
  , Point (..)
  , End (..)
  , readCertificate
  ) where

import Control.Monad (replicateM, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8Lenient)

import ExactFRCheck.Matrix
import ExactFRCheck.Number
import ExactFRCheck.Problem (splitLines)

data Certificate = MkCertificate
  { -- | The SHA-256 that the certificate states for its problem.
    problemHash         :: Text
    -- | The value of the parameter, for a problem with one.
  , parameter           :: Maybe Rational
  , start               :: Start
  , steps               :: [Step]
    -- | W at the end, as stated.
  , support             :: BlockMatrices
    -- | R at the end, as stated.
  , setAside            :: BlockMatrices
  , faceHash            :: Maybe Text
  , setAsideHash        :: Maybe Text
    -- | Its value is y0.
  , witness             :: Maybe DualMatrices
    -- | Its value is the bound.
  , bound               :: Maybe DualMatrices
  , infeasible          :: Maybe BlockMatrices
  , pointOnKeptSubspace :: Maybe Point
  , point               :: Maybe Point
  , end                 :: End
  }
  deriving stock (Show)

-- | Matrices, each with the number of its block, as they stand in the file.
type BlockMatrices = [(Int, Matrix)]

-- | The whole problem, or only the rows that W0 supplies.
data Start = StartWhole | StartSupport BlockMatrices
  deriving stock (Show)

data Step = Expose ExposingStep | Quotient QuotientStep
  deriving stock (Show)

data ExposingStep = MkExposingStep
  { -- | d, by the names of the variables.
    direction :: [(ByteString, Rational)]
    -- | By block.
  , kernels   :: [(Int, Kernel)]
  }
  deriving stock (Show)

-- | The kernel of W^T D(d) W on a block: everything, or the pivot rows P and the matrix K.
data Kernel = KernelSame | KernelMatrix [Int] Matrix
  deriving stock (Show)

data QuotientStep = MkQuotientStep
  { validity      :: Validity
  , commonKernels :: [CommonKernel]
  }
  deriving stock (Show)

-- | For which values of the parameter the vectors are in the kernels of all matrices.
data Validity = EveryParameter | OnlyAt Rational
  deriving stock (Eq, Show)

data CommonKernel = MkCommonKernel
  { block   :: Int
    -- | Q: the columns of W that are deleted.
  , deleted :: [Int]
    -- | The vectors, as columns, in the basis W.
  , vectors :: Matrix
  }
  deriving stock (Show)

-- | One Y for each block, with the value that the certificate states.
data DualMatrices = MkDualMatrices
  { value    :: Rational
  , matrices :: BlockMatrices
  }
  deriving stock (Show)

-- | x, by the names of the variables, and the value of the objective there, as stated.
data Point = MkPoint
  { value       :: Rational
  , coordinates :: [(ByteString, Rational)]
  }
  deriving stock (Show)

data End = Minimal | DualInfeasible | Unresolved Text | NotReduced
  deriving stock (Eq, Show)

-- ------------------------------------------------------------ parsing by lines

-- | Reads from the lines that are left, which carry their numbers.
newtype LineParser a = MkLineParser ([NumberedLine] -> Either Text (a, [NumberedLine]))

type NumberedLine = (Int, ByteString)

runLineParser :: LineParser a -> [NumberedLine] -> Either Text (a, [NumberedLine])
runLineParser (MkLineParser run) = run

instance Functor LineParser where
  fmap f parser = parser `andThen` (pure . f)

instance Applicative LineParser where
  pure a = MkLineParser (\left -> Right (a, left))
  functions <*> arguments = functions `andThen` \f -> arguments `andThen` (pure . f)

instance Monad LineParser where
  (>>=) = andThen

andThen :: LineParser a -> (a -> LineParser b) -> LineParser b
andThen parser next = MkLineParser $ \left -> do
  (a, left') <- runLineParser parser left
  runLineParser (next a) left'

refuse :: Text -> LineParser a
refuse reason = MkLineParser $ \left -> Left $ case left of
  (n, line) : _ -> "at or just before certificate line " <> showText n
    <> " (" <> showText (Char8.take 60 line) <> "): " <> reason
  [] -> "end of certificate: " <> reason

orRefuse :: Either Text a -> LineParser a
orRefuse = either refuse pure

nextLine :: LineParser ByteString
nextLine = MkLineParser $ \case
  (_, line) : left -> Right (line, left)
  [] -> Left "unexpected end of certificate"

nextFields :: LineParser [ByteString]
nextFields = Char8.split '|' <$> nextLine

-- | The fields of the next line, which stays. Empty at the end of the file.
peekFields :: LineParser [ByteString]
peekFields = MkLineParser $ \left ->
  Right (case left of { (_, line) : _ -> Char8.split '|' line; [] -> [] }, left)

-- | Reads as long as the next line has this key. The argument gets the fields after the key.
whileKey :: ByteString -> ([ByteString] -> LineParser a) -> LineParser [a]
whileKey key item = peekFields >>= \case
  found : fields | found == key -> do
    _ <- nextLine
    a <- item fields
    (a :) <$> whileKey key item
  _ -> pure []

malformed :: ByteString -> LineParser a
malformed key = refuse ("malformed " <> decodeUtf8Lenient key <> " line")

number :: ByteString -> LineParser Rational
number = orRefuse . parseNumber Version1

index :: ByteString -> LineParser Int
index = orRefuse . parseIndex

-- | Increasing row or column numbers, separated by spaces.
indices :: ByteString -> LineParser [Int]
indices text
  | Char8.null text = pure []
  | otherwise = do
      list <- traverse index (Char8.split ' ' text)
      unless (increasing list) $ refuse "row list not strictly increasing"
      pure list

increasing :: [Int] -> Bool
increasing list = and (zipWith (<) list (drop 1 list))

-- | The rows of a matrix. A matrix without rows or columns has no lines.
matrix :: Int -> Int -> LineParser Matrix
matrix n k
  | n == 0 || k == 0 = pure (fromRows n k (replicate n []))
  | otherwise = fromRows n k <$> replicateM n row
  where
    row = do
      values <- Char8.split ' ' <$> nextLine
      when (length values /= k) $ refuse $
        "matrix row with " <> showText (length values) <> " values, expected " <> showText k
      traverse number values

-- ------------------------------------------------------------ the parts of a certificate

readCertificate :: ByteString -> Either Text Certificate
readCertificate text = do
  allLines <- splitLines text
  (certificate, left) <- runLineParser parseCertificate (zip [1 ..] allLines)
  case left of
    [] -> Right certificate
    (n, _) : _ -> Left ("certificate line " <> showText n <> ": text after the end line")

parseCertificate :: LineParser Certificate
parseCertificate = do
  format <- nextLine
  when (format /= "format|exact-fr-certificate|1") $
    refuse "the first line must be format|exact-fr-certificate|1"
  problemHash <- nextFields >>= \case
    ["problem", hash, _] -> pure (decodeUtf8Lenient hash)
    _ -> refuse "expected problem|<sha256>|<file name>"
  _ <- whileKey "provenance" (const (pure ()))
  parameter <- nextFields >>= \case
    ["scope", "none"] -> pure Nothing
    ["scope", "point", value] -> Just <$> number value
    "scope" : "interval" : _ -> refuse "interval scope: not supported by this version"
    _ -> refuse "expected scope|none or scope|point|<t0>"
  start <- nextFields >>= \case
    ["start", "whole"] -> pure StartWhole
    ["start", "support"] -> StartSupport <$> blockMatrices "W0"
    "start" : "certificate" : _ -> refuse "start|certificate: not supported by this version"
    _ -> refuse "expected start|whole or start|support"
  steps <- parseSteps
  support <- blockMatrices "support"
  setAside <- blockMatrices "setaside"
  faceHash <- hashLine "facehash"
  setAsideHash <- hashLine "kernelhash"
  witness <- dualMatrices "witness"
  bound <- dualMatrices "bound"
  infeasible <- peekFields >>= \case
    ["infeasible"] -> nextLine *> (Just <$> squareMatrices)
    "infeasible" : _ -> malformed "infeasible"
    _ -> pure Nothing
  pointOnKeptSubspace <- parsePoint "support"
  point <- parsePoint "full"
  end <- nextFields >>= \case
    ["end", "Minimal"] -> pure Minimal
    ["end", "DualInfeasible"] -> pure DualInfeasible
    ["end", "NotReduced"] -> pure NotReduced
    ["end", "Unresolved", reason] -> pure (Unresolved (decodeUtf8Lenient reason))
    _ -> refuse ("expected end|Minimal, end|Unresolved|<reason>, end|DualInfeasible or "
                   <> "end|NotReduced (are the parts out of order?)")
  when (isJust witness /= (end == Minimal)) $
    refuse "there is a witness if and only if the end is Minimal"
  when (end == NotReduced && not (null steps)) $ refuse "end|NotReduced with steps"
  pure MkCertificate
    { problemHash = problemHash, parameter = parameter, start = start, steps = steps
    , support = support, setAside = setAside, faceHash = faceHash, setAsideHash = setAsideHash
    , witness = witness, bound = bound, infeasible = infeasible
    , pointOnKeptSubspace = pointOnKeptSubspace, point = point, end = end }

-- | Lines @KEY|b|r|c@, each with its r x c matrix.
blockMatrices :: ByteString -> LineParser BlockMatrices
blockMatrices key = whileKey key $ \case
  [block, numRows, numColumns] -> do
    b <- index block
    n <- index numRows
    k <- index numColumns
    (,) b <$> matrix n k
  _ -> malformed key

-- | Lines @Y|b|k@, each with its k x k matrix.
squareMatrices :: LineParser BlockMatrices
squareMatrices = whileKey "Y" $ \case
  [block, size] -> do
    b <- index block
    k <- index size
    (,) b <$> matrix k k
  _ -> refuse ("malformed Y line (matrices for an interval of the parameter are not supported by "
                 <> "this version)")

dualMatrices :: ByteString -> LineParser (Maybe DualMatrices)
dualMatrices key = peekFields >>= \case
  [found, value] | found == key ->
    nextLine *> (Just <$> (MkDualMatrices <$> number value <*> squareMatrices))
  found : _ | found == key -> malformed key
  _ -> pure Nothing

parsePoint :: ByteString -> LineParser (Maybe Point)
parsePoint kind = peekFields >>= \case
  ["point", found, value] | found == kind ->
    nextLine *> (Just <$> (MkPoint <$> number value <*> namedNumbers "x"))
  _ -> pure Nothing

hashLine :: ByteString -> LineParser (Maybe Text)
hashLine key = nextFields >>= \case
  [found, "none"] | found == key -> pure Nothing
  [found, hash] | found == key -> do
    unless (Char8.length hash == 64 && Char8.all (`Char8.elem` "0123456789abcdef") hash) $
      refuse "a hash is 64 lowercase hexadecimal digits"
    pure (Just (decodeUtf8Lenient hash))
  _ -> refuse ("expected " <> name <> "|<sha256> or " <> name <> "|none")
  where name = decodeUtf8Lenient key

-- | Lines @KEY|NAME|VALUE@. No name may be there twice.
namedNumbers :: ByteString -> LineParser [(ByteString, Rational)]
namedNumbers key = do
  list <- whileKey key $ \case
    [name, value] -> (,) name <$> number value
    _ -> malformed key
  when (Set.size (Set.fromList (map fst list)) /= length list) $
    refuse ("the " <> decodeUtf8Lenient key <> " lines name a variable twice")
  pure list

parseSteps :: LineParser [Step]
parseSteps = do
  numbered <- whileKey "step" $ \case
    [n, "expose"] -> do
      i <- index n
      step <- MkExposingStep <$> namedNumbers "d" <*> whileKey "kernel" parseKernel
      pure (i, Expose step)
    n : "quotient" : fields -> do
      i <- index n
      validity <- case fields of
        ["all"] -> pure EveryParameter
        ["point", value] -> OnlyAt <$> number value
        _ -> refuse "expected quotient|all or quotient|point|<t0>"
      commonKernels <- whileKey "common" parseCommonKernel
      when (null commonKernels) $ refuse "a quotient step without common lines"
      unless (increasing [ block | MkCommonKernel block _ _ <- commonKernels ]) $
        refuse "common lines not in increasing order of the blocks"
      pure (i, Quotient (MkQuotientStep validity commonKernels))
    _ -> malformed "step"
  unless (map fst numbered == [1 .. length numbered]) $
    refuse "the steps must be numbered 1, 2, ... without gaps"
  pure (map snd numbered)

parseKernel :: [ByteString] -> LineParser (Int, Kernel)
parseKernel = \case
  [block, "same"] -> do
    b <- index block
    pure (b, KernelSame)
  [block, numRows, numColumns, pivots] -> do
    b <- index block
    n <- index numRows
    k <- index numColumns
    pivotRows <- indices pivots
    (,) b . KernelMatrix pivotRows <$> matrix n k
  _ -> malformed "kernel"

parseCommonKernel :: [ByteString] -> LineParser CommonKernel
parseCommonKernel = \case
  [block, numRows, numColumns, deletedColumns] -> do
    b <- index block
    n <- index numRows
    k <- index numColumns
    deleted <- indices deletedColumns
    when (length deleted /= k) $
      refuse "common: the number of deleted columns differs from the number of vectors"
    when (k < 1) $ refuse "common: at least one vector"
    MkCommonKernel b deleted <$> matrix n k
  _ -> malformed "common"
