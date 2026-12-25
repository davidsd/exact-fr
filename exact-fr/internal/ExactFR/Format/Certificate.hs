{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}

-- | Reading and writing certificate files (docs/formats.md, version 1). The reader of
-- exact-fr-check is written separately, so that the two are independent readings of the format.
--
-- The format also has certificates of problems with a parameter (a scope other than @none@,
-- quotient steps at a @point@, polynomials as values) and the start @certificate@. The reader
-- refuses these.
module ExactFR.Format.Certificate
  ( renderCertificate
  , writeCertificateFile
  , parseCertificate
  , parseCertificateAlone
  , readCertificateFile
  , oneField
  ) where

import Control.Monad (forM, replicateM, unless, when, zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT (..), get, put)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Char (isDigit)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text.Encoding qualified as Encoding
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import System.Directory.OsPath (renameFile)
import System.File.OsPath qualified as File
import System.OsPath (OsPath)

import ExactFR.Format.Line (fields, matrixRow, number)
import ExactFR.Format.Problem (readPossiblyCompressed)
import ExactFR.Format.Rational
import ExactFR.Path (toPath)
import ExactFR.Sparse (identityMatrix, sparseFromRows, sparseToRows)
import ExactFR.Types

-- | The text of the end 'Unfinished'.
unfinished :: ByteString
unfinished = "in progress"

-- ------------------------------------------------------------ writing

renderCertificate :: Certificate -> LazyByteString.ByteString
renderCertificate certificate = Builder.toLazyByteString $
  fields ["format", "exact-fr-certificate", "1"]
  <> fields ["problem", certificate.problemHash, certificate.problemName]
  <> mconcat [ fields ["provenance", key, value] | (key, value) <- certificate.provenance ]
  <> fields ["scope", "none"]
  <> (case certificate.start of
        Whole -> fields ["start", "whole"]
        FromSubspace subspace -> fields ["start", "support"] <> bases "W0" subspace)
  <> mconcat (zipWith step [1 ..] certificate.steps)
  <> bases "support" certificate.keptSubspace
  <> bases "setaside" certificate.setAside
  <> fields ["facehash", fromMaybe "none" certificate.faceHash]
  <> fields ["kernelhash", fromMaybe "none" certificate.setAsideHash]
  <> (case certificate.end of
        Minimal witness -> fields ["witness", showRational witness.y0] <> duals witness.matrices
        _ -> mempty)
  <> foldMap (\bound -> fields ["bound", showRational bound.value] <> duals bound.dual)
    outcome.bound
  <> foldMap (\dual -> fields ["infeasible"] <> duals dual) outcome.infeasible
  <> foldMap (point "support") outcome.pointOnKept
  <> foldMap (point "full") outcome.point
  <> fields ("end" : case certificate.end of
        Minimal _ -> ["Minimal"]
        DualInfeasible -> ["DualInfeasible"]
        Unresolved why -> ["Unresolved", oneField (Encoding.encodeUtf8 why)]
        Unfinished -> ["Unresolved", unfinished]
        NotReduced -> ["NotReduced"])
  where
    outcome = certificate.outcome
    numbered xs = zip [0 ..] (Vector.toList xs)

    matrix :: [ByteString] -> [[Rational]] -> Builder
    matrix header rows = fields header <> (if any null rows then mempty else foldMap matrixRow rows)

    sparse key b extra basis =
      matrix ([key, number b, number basis.numRows, number basis.numColumns] ++ extra)
        (sparseToRows basis)
    bases key subspace = mconcat [ sparse key b [] basis | (b, basis) <- numbered subspace ]
    duals ys = mconcat [ matrix ["Y", number b, number (length y)] y | (b, y) <- numbered ys ]

    point which p =
      fields ["point", which, showRational p.value]
      <> mconcat [ fields ["x", name, showRational x] | (name, x) <- p.coordinates ]

    step n = \case
      Expose direction kernels ->
        fields ["step", number n, "expose"]
        <> mconcat
          [ fields ["d", certificate.variableNames Vector.! k, showRational d]
          | (k, d) <- IntMap.toList direction ]
        <> mconcat [ kernelLines b kernel | (b, Just kernel) <- numbered kernels ]
      Quotient commons ->
        fields ["step", number n, "quotient", "all"]
        <> mconcat
          [ sparse "common" b [numberList common.deletedColumns] common.basis
          | (b, Just common) <- numbered commons ]
    kernelLines b kernel
      | null kernel.pivotRows = fields ["kernel", number b, "same"]
      | otherwise = sparse "kernel" b [numberList kernel.pivotRows] kernel.basis
    numberList = Char8.unwords . map number

-- | The file is written under another name first, so that a run that is killed while writing leaves
-- the previous certificate whole.
writeCertificateFile :: OsPath -> Certificate -> IO ()
writeCertificateFile path certificate = do
  File.writeFile temporary (renderCertificate certificate)
  renameFile temporary path
  where temporary = path <> toPath ".writing"

-- | The text as one field of a line: what would end the field is replaced.
oneField :: ByteString -> ByteString
oneField = Char8.map (\c -> if c `elem` ['|', '\n', '\r'] then '/' else c)

-- ------------------------------------------------------------ reading

-- | A parser of the lines that are left, with their numbers.
type LineParser = StateT [(Int, ByteString)] (Either String)

-- | Fail at the present line.
refuse :: String -> LineParser a
refuse why = get >>= \case
  (n, _) : _ -> lift (Left ("line " ++ show n ++ ": " ++ why))
  [] -> lift (Left ("at the end of the file: " ++ why))

orRefuse :: Either String a -> LineParser a
orRefuse = either refuse pure

nextLine :: LineParser ByteString
nextLine = get >>= \case
  (_, line) : rest -> line <$ put rest
  [] -> lift (Left "unexpected end of the certificate")

nextFields :: LineParser [ByteString]
nextFields = Char8.split '|' <$> nextLine

-- | The fields of the next line, which stays; none at the end of the file.
peekFields :: LineParser [ByteString]
peekFields = maybe [] (Char8.split '|' . snd) . firstOf <$> get
  where firstOf = \case { line : _ -> Just line; [] -> Nothing }

-- | The next line if it has this key, read by the function of its other fields.
optional :: ByteString -> ([ByteString] -> LineParser a) -> LineParser (Maybe a)
optional key parse = peekFields >>= \case
  key' : _ | key' == key -> do
    values <- drop 1 <$> nextFields
    Just <$> parse values
  _ -> pure Nothing

-- | All following lines with this key.
many :: ByteString -> ([ByteString] -> LineParser a) -> LineParser [a]
many key parse = optional key parse >>= \case
  Just a -> (a :) <$> many key parse
  Nothing -> pure []

rational :: ByteString -> LineParser Rational
rational text
  | Char8.elem ';' text = refuse "polynomial values are not supported by this version"
  | otherwise = orRefuse (parseRational Version1 text)

natural :: ByteString -> LineParser Int
natural = orRefuse . parseNatural

naturals :: ByteString -> LineParser [Int]
naturals text
  | Char8.null text = pure []
  | otherwise = mapM natural (Char8.split ' ' text)

-- | A matrix with this many rows and columns. An empty one has no lines.
matrixRows :: Int -> Int -> LineParser [[Rational]]
matrixRows numRows numColumns
  | numRows == 0 || numColumns == 0 = pure (replicate numRows [])
  | otherwise = replicateM numRows $ do
      values <- Char8.split ' ' <$> nextLine
      unless (length values == numColumns) $ refuse $
        "a matrix row with " ++ show (length values) ++ " values, expected " ++ show numColumns
      mapM rational values

-- | What a certificate is read against.
data Shape = MkShape
  { variableNames :: Vector ByteString
  , variableIndex :: Map ByteString Int
  , blockSizes    :: [Int]
  }

parseCertificate :: Problem -> ByteString -> Either String Certificate
parseCertificate problem = parseWithShape MkShape
  { variableNames = problem.variableNames
  , variableIndex = problem.variableIndex
  , blockSizes = map (.size) (Vector.toList problem.blocks)
  }

-- | Read a certificate without its problem, for a program that only asks how it ends. The grammar
-- is checked in full, with the names of the variables and the sizes of the blocks taken from the
-- certificate itself. Whether they are those of the problem is not known.
parseCertificateAlone :: ByteString -> Either String Certificate
parseCertificateAlone bytes = parseWithShape shape bytes
  where
    allFields = map (Char8.split '|') (Char8.lines bytes)
    names = Set.toList (Set.fromList [ name | [key, name, _] <- allFields, key `elem` ["d", "x"] ])
    shape = MkShape
      { variableNames = Vector.fromList names
      , variableIndex = Map.fromList (zip names [0 ..])
      , blockSizes = [ size | ["support", _, rows, _] <- allFields
                     , Just (size, "") <- [Char8.readInt rows] ]
      }

readCertificateFile :: Problem -> OsPath -> IO (Either String Certificate)
readCertificateFile problem path = parseCertificate problem <$> readPossiblyCompressed path

parseWithShape :: Shape -> ByteString -> Either String Certificate
parseWithShape shape bytes = do
  when (Char8.null bytes || Char8.last bytes /= '\n') $
    Left "the last line does not end with a newline"
  when (Char8.elem '\r' bytes) $ Left "carriage return in the file"
  let allLines = zip [1 ..] (Char8.lines bytes)
  case [ n | (n, line) <- allLines, Char8.null line ] of
    n : _ -> Left ("empty line " ++ show n)
    [] -> pure ()
  (certificate, rest) <- runStateT (certificateParser shape) allLines
  case rest of
    [] -> pure certificate
    (n, _) : _ -> Left ("line " ++ show n ++ ": text after the end line")

certificateParser :: Shape -> LineParser Certificate
certificateParser shape = do
  nextFields >>= \case
    ["format", "exact-fr-certificate", "1"] -> pure ()
    _ -> refuse "expected format|exact-fr-certificate|1"
  (problemHash, problemName) <- nextFields >>= \case
    ["problem", problemHash, problemName] -> pure (problemHash, problemName)
    _ -> refuse "expected `problem|<sha256>|<name>`"
  provenance <- many "provenance" $ \case
    [key, value] -> pure (key, value)
    _ -> refuse "provenance lines have three fields"
  nextFields >>= \case
    ["scope", "none"] -> pure ()
    "scope" : _ -> refuse
      "the certificate is about values of a parameter, and exact-fr only supports scope|none"
    _ -> refuse "expected a scope line"
  start <- nextFields >>= \case
    ["start", "whole"] -> pure Whole
    ["start", "support"] -> FromSubspace <$> subspaceParser shape "W0"
    ["start", "certificate", _] -> refuse "start|certificate is not supported by this version"
    _ -> refuse "expected a start line"
  steps <- stepsParser shape 1 $ case start of
    Whole -> shape.blockSizes
    FromSubspace subspace -> dimensions subspace
  keptSubspace <- subspaceParser shape "support"
  setAside <- subspaceParser shape "setaside"
  faceHash <- hashParser "facehash"
  setAsideHash <- hashParser "kernelhash"
  let dual = dualParser (dimensions keptSubspace)
  witness <- optional "witness" $ \case
    [y0] -> MkWitness <$> rational y0 <*> dual
    _ -> refuse "expected `witness|<y0>`"
  bound <- optional "bound" $ \case
    [value] -> MkBound <$> rational value <*> dual
    _ -> refuse "expected `bound|<value>`"
  infeasible <- optional "infeasible" $ \case
    [] -> dual
    _ -> refuse "expected `infeasible`"
  pointOnKept <- pointParser shape "support"
  point <- pointParser shape "full"
  endFields <- nextFields
  end <- case (endFields, witness) of
    (["end", "Minimal"], Just w) -> pure (Minimal w)
    _ | (endFields == ["end", "Minimal"]) /= (witness /= Nothing) ->
          refuse "a witness section is present if and only if the end is Minimal"
    (["end", "DualInfeasible"], _) -> pure DualInfeasible
    (["end", "Unresolved", why], _)
      | why == unfinished -> pure Unfinished
      | otherwise -> pure (Unresolved (Encoding.decodeUtf8With lenientDecode why))
    (["end", "NotReduced"], _)
      | null steps -> pure NotReduced
      | otherwise -> refuse "end|NotReduced with steps"
    _ -> refuse "expected an end line"
  pure MkCertificate
    { problemHash = problemHash
    , problemName = problemName
    , variableNames = shape.variableNames
    , provenance = provenance
    , start = start
    , steps = steps
    , keptSubspace = keptSubspace
    , setAside = setAside
    , faceHash = faceHash
    , setAsideHash = setAsideHash
    , outcome = MkOutcome
        { bound = bound, infeasible = infeasible, pointOnKept = pointOnKept, point = point }
    , end = end
    }

-- | A matrix for each block of the problem, with as many rows as the block.
subspaceParser :: Shape -> ByteString -> LineParser Subspace
subspaceParser shape key = Vector.fromList <$> zipWithM one [0 ..] shape.blockSizes
  where
    one b size = nextFields >>= \case
      [key', block, rows, columns] | key' == key -> do
        expectBlock key b block
        numRows <- natural rows
        numColumns <- natural columns
        values <- matrixRows numRows numColumns
        unless (numRows == size) $ refuse $
          Char8.unpack key ++ " for block " ++ show b ++ " with " ++ show numRows
          ++ " rows, but the block has " ++ show size
        pure (sparseFromRows numRows numColumns values)
      _ -> refuse ("expected a `" ++ Char8.unpack key ++ "|" ++ show b ++ "|...` line")

expectBlock :: ByteString -> Int -> ByteString -> LineParser ()
expectBlock key expected text = do
  b <- natural text
  unless (b == expected) $ refuse
    (Char8.unpack key ++ " for block " ++ show b ++ ", expected " ++ show expected)

hashParser :: ByteString -> LineParser (Maybe ByteString)
hashParser key = nextFields >>= \case
  [key', "none"] | key' == key -> pure Nothing
  [key', hash] | key' == key -> do
    unless (Char8.length hash == 64 && Char8.all isHexDigit hash) $
      refuse "a hash has 64 lowercase hexadecimal digits"
    pure (Just hash)
  _ -> refuse ("expected a " ++ Char8.unpack key ++ " line")
  where isHexDigit c = isDigit c || c `elem` ['a' .. 'f']

-- | The matrices Y_b, for blocks of these dimensions.
dualParser :: [Int] -> LineParser (Vector [[Rational]])
dualParser sizes = fmap Vector.fromList $ forM (zip [0 :: Int ..] sizes) $ \(b, size) ->
  nextFields >>= \case
    ["Y", block, sizeText] -> do
      b' <- natural block
      size' <- natural sizeText
      unless (b' == b && size' == size) $ refuse ("expected Y|" ++ show b ++ "|" ++ show size)
      matrixRows size size
    _ -> refuse "expected a Y line"

-- | A point of this kind, if there is one next.
pointParser :: Shape -> ByteString -> LineParser (Maybe Point)
pointParser shape kind = peekFields >>= \case
  ["point", kind', valueText] | kind' == kind -> do
    _ <- nextFields
    value <- rational valueText
    coordinates <- many "x" $ \case
      [name, x] -> do
        unless (Map.member name shape.variableIndex) $
          refuse ("unknown variable " ++ Char8.unpack name)
        (,) name <$> rational x
      _ -> refuse "expected `x|<name>|<rational>`"
    unless (Set.size (Set.fromList (map fst coordinates)) == length coordinates) $
      refuse "a variable named twice in one point"
    pure (Just MkPoint { value = value, coordinates = coordinates })
  _ -> pure Nothing

-- | The steps from this number on. The other argument is what is left of each block before them.
stepsParser :: Shape -> Int -> [Int] -> LineParser [Step]
stepsParser shape expected sizes = peekFields >>= \case
  "step" : numberText : kind -> do
    _ <- nextFields
    n <- natural numberText
    unless (n == expected) $
      refuse ("steps must be numbered 1, 2, ... (expected " ++ show expected ++ ")")
    (step, sizesAfter) <- case kind of
      ["expose"] -> exposingStepParser shape sizes
      ["quotient", "all"] -> quotientStepParser sizes
      "quotient" : _ -> refuse "the step is about one value of a parameter"
      _ -> refuse "unknown step kind"
    (step :) <$> stepsParser shape (expected + 1) sizesAfter
  _ -> pure []

-- | The step and what it leaves of each block.
exposingStepParser :: Shape -> [Int] -> LineParser (Step, [Int])
exposingStepParser shape sizes = do
  terms <- many "d" $ \case
    [name, value] -> case Map.lookup name shape.variableIndex of
      Just k -> (,) k <$> rational value
      Nothing -> refuse ("unknown variable " ++ Char8.unpack name)
    _ -> refuse "expected `d|<name>|<value>`"
  let direction = IntMap.fromList terms
  unless (IntMap.size direction == length terms) $
    refuse "a variable named twice in one direction"
  kernels <- zipWithM kernelParser [0 ..] sizes
  pure ( Expose direction (Vector.fromList kernels)
       , map (maybe 0 (\kernel -> kernel.basis.numColumns)) kernels )

kernelParser :: Int -> Int -> LineParser (Maybe Kernel)
kernelParser _ 0 = pure Nothing
kernelParser b size = nextFields >>= \case
  ["kernel", block, "same"] -> do
    expectBlock "kernel" b block
    pure (Just MkKernel { pivotRows = [], basis = identityMatrix size })
  ["kernel", block, rows, columns, pivots] -> do
    expectBlock "kernel" b block
    numRows <- natural rows
    numColumns <- natural columns
    pivotRows <- naturals pivots
    unless (numRows == size) $ refuse "kernel rows differ from the support's dimension"
    unless (increasing pivotRows && all (< size) pivotRows) $
      refuse "pivot rows not strictly increasing in range"
    unless (numColumns == size - length pivotRows) $
      refuse "kernel columns differ from rows minus pivots"
    basis <- sparseFromRows numRows numColumns <$> matrixRows numRows numColumns
    pure (Just MkKernel { pivotRows = pivotRows, basis = basis })
  _ -> refuse ("expected a kernel line for block " ++ show b)

quotientStepParser :: [Int] -> LineParser (Step, [Int])
quotientStepParser sizes = do
  commons <- many "common" $ \case
    [block, rows, columns, deleted] -> do
      b <- natural block
      numRows <- natural rows
      numColumns <- natural columns
      deletedColumns <- naturals deleted
      unless (lookup b (zip [0 ..] sizes) == Just numRows
              && numColumns == length deletedColumns && numColumns >= 1) $
        refuse "bad common header"
      basis <- sparseFromRows numRows numColumns <$> matrixRows numRows numColumns
      pure (b, MkCommonKernel { basis = basis, deletedColumns = deletedColumns })
    _ -> refuse "expected `common|<block>|<rows>|<columns>|<deleted columns>`"
  when (null commons) $ refuse "a quotient step needs at least one common matrix"
  unless (increasing (map fst commons)) $ refuse "common matrices not in increasing block order"
  let common b = lookup b commons
      sizeAfter b size = size - maybe 0 (\c -> length c.deletedColumns) (common b)
  pure ( Quotient (Vector.generate (length sizes) common)
       , zipWith sizeAfter [0 ..] sizes )

increasing :: [Int] -> Bool
increasing ns = and (zipWith (<) ns (drop 1 ns))
