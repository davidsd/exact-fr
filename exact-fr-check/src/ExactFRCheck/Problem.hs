{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | The checker's own reader of problem files (.qsdp, docs/formats.md). It shares no code with the
-- library's reader. Whatever breaks the grammar is an error, and nothing is repaired.
module ExactFRCheck.Problem
  ( Problem (..)
  , Sense (..)
  , Block (..)
  , Polynomial (..)
  , hasObjective
  , coefficientOf
  , readProblem
  , splitLines
  , sha256Hex
    -- * The matrices
  , WhichMatrix (..)
  , showWhichMatrix
  , namedMatrices
  , valuesAt
  , coefficientsOfPower
  , powers
  ) where

import Control.Monad (foldM, unless, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Digest.Pure.SHA (sha256, showDigest)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)

import ExactFRCheck.Matrix (Entry (..))
import ExactFRCheck.Number

data Problem = MkProblem
  { -- | The SHA-256 of the file.
    hash              :: Text
  , sense             :: Sense
    -- | The name of the parameter t, if the matrices depend on one.
  , parameter         :: Maybe ByteString
  , variableNames     :: [ByteString]
  , variableIndex     :: Map ByteString Int
    -- | c_k, where it is not zero.
  , objective         :: IntMap Rational
    -- | c_0.
  , objectiveConstant :: Rational
  , blocks            :: [Block]
  }
  deriving stock (Show)

data Sense = Feasibility | Minimize
  deriving stock (Eq, Show)

data Block = MkBlock
  { name             :: ByteString
  , size             :: Int
  , labels           :: [ByteString]
    -- | F_0.
  , constantMatrix   :: [Polynomial]
    -- | F_k, for each variable k that appears in the block.
  , variableMatrices :: IntMap [Polynomial]
  }
  deriving stock (Show)

-- | An entry with row <= column of a matrix: its coefficient of each power of the parameter.
-- Without a parameter there is only the power 0.
data Polynomial = MkPolynomial
  { row          :: Int
  , column       :: Int
  , coefficients :: IntMap Rational
  }
  deriving stock (Show)

-- | Whether some c_k is not zero.
hasObjective :: Problem -> Bool
hasObjective problem = not (IntMap.null problem.objective)

-- | c_k.
coefficientOf :: Problem -> Int -> Rational
coefficientOf problem k = IntMap.findWithDefault 0 k problem.objective

sha256Hex :: ByteString -> Text
sha256Hex = Text.pack . showDigest . sha256 . LazyByteString.fromStrict

-- ------------------------------------------------------------ the matrices

-- | F_0 or the F_k of a variable.
data WhichMatrix = ConstantMatrix | VariableMatrix Int
  deriving stock (Eq, Show)

showWhichMatrix :: WhichMatrix -> Text
showWhichMatrix = \case
  ConstantMatrix -> "F_0"
  VariableMatrix k -> "the matrix of variable " <> showText k

-- | All matrices of the block that are not zero.
namedMatrices :: Block -> [(WhichMatrix, [Polynomial])]
namedMatrices block = (ConstantMatrix, block.constantMatrix)
  : [ (VariableMatrix k, matrix) | (k, matrix) <- IntMap.toList block.variableMatrices ]

-- | The matrix at this value of the parameter. 'Nothing': the problem has none.
valuesAt :: Maybe Rational -> [Polynomial] -> [Entry]
valuesAt parameter entries =
  [ MkEntry entry.row entry.column value
  | entry <- entries, let value = valueOf entry.coefficients, value /= 0 ]
  where
    valueOf coefficients = case parameter of
      Nothing -> IntMap.findWithDefault 0 0 coefficients
      Just t -> sum [ c * t ^ power | (power, c) <- IntMap.toList coefficients ]

-- | The matrix of the coefficients of this power of the parameter.
coefficientsOfPower :: Int -> [Polynomial] -> [Entry]
coefficientsOfPower power entries =
  [ MkEntry entry.row entry.column c
  | entry <- entries, Just c <- [IntMap.lookup power entry.coefficients], c /= 0 ]

-- | The powers of the parameter that can appear in the block.
powers :: Problem -> Block -> [Int]
powers problem block
  | isNothing problem.parameter = [0]
  | otherwise = [0 .. maximum (0 : [ power | (_, entries) <- namedMatrices block, entry <- entries
                                           , power <- IntMap.keys entry.coefficients ])]

-- ------------------------------------------------------------ reading

-- | The lines of a file. Each must end with a newline, and none may be empty or have a carriage
-- return. (They are cut while they are read: a problem file can have 10^8.)
splitLines :: ByteString -> Either Text [ByteString]
splitLines text
  | Char8.null text = Left "empty file"
  | Char8.last text /= '\n' = Left "the last line does not end with a newline"
  | Char8.elem '\r' text = Left "carriage return in the file"
  | "\n" `Char8.isPrefixOf` text || "\n\n" `Char8.isInfixOf` text = Left "empty line"
  | otherwise = Right (Char8.split '\n' (Char8.init text))

-- | What has been read. The entries are kept in their final form, so that a file of several
-- gigabytes is read in a few times its size.
data ReaderState = MkReaderState
  { version        :: FormatVersion
  , senseLine      :: Maybe Sense
  , parameterLine  :: Maybe ByteString
  , nfreeLine      :: Maybe Int
    -- | The last one first, and how many there are.
  , namesRead      :: [ByteString]
  , numNames       :: Int
  , objectiveLines :: IntMap Rational
  , constantLine   :: Maybe Rational
    -- | The names and sizes, by number.
  , blockLines     :: IntMap (ByteString, Int)
    -- | block -> row -> label.
  , labelLines     :: IntMap (IntMap ByteString)
    -- | block -> matrix (-1 for F_0, as in the file) -> its entries, the last one first.
  , entryLines     :: IntMap (IntMap [Polynomial])
    -- | The block, row, column, matrix and power of the last entry.
  , lastEntry      :: Maybe EntryPosition
  }

-- | In the order of the file.
data EntryPosition = MkEntryPosition Int Int Int Int Int
  deriving stock (Eq, Ord)

readProblem :: ByteString -> Either Text Problem
readProblem text = do
  allLines <- splitLines text
  let allNumbered = zip [1 :: Int ..] allLines
  (version, body) <- case allLines of
    "format|exact-fr-problem|1" : _ -> Right (Version1, drop 1 allNumbered)
    line : _ | "format|" `Char8.isPrefixOf` line ->
      Left ("unknown problem format line: " <> showText line)
    _ -> Right (Version0, allNumbered)
  finish (sha256Hex text) =<< foldM numberedLine (startState version) body
  where
    numberedLine state (number, line) =
      first (("problem line " <> showText number <> ": ") <>)
        (readLine state (Char8.split '|' line))

startState :: FormatVersion -> ReaderState
startState version = MkReaderState
  { version = version, senseLine = Nothing, parameterLine = Nothing, nfreeLine = Nothing
  , namesRead = [], numNames = 0, objectiveLines = IntMap.empty, constantLine = Nothing
  , blockLines = IntMap.empty, labelLines = IntMap.empty, entryLines = IntMap.empty
  , lastEntry = Nothing }

-- | One line, by its fields.
readLine :: ReaderState -> [ByteString] -> Either Text ReaderState
readLine state = \case
  "format" : _ -> Left "format line not first"
  ["sense", text] -> do
    unless (isNothing state.senseLine) $ Left "repeated sense line"
    sense <- case text of
      "feasibility" -> Right Feasibility
      "minimize" -> Right Minimize
      "minimise" -> Right Minimize
      _ -> Left ("unknown sense " <> showText text)
    pure state { senseLine = Just sense }
  ["param", name] -> do
    unless (isNothing state.parameterLine) $ Left "repeated param line"
    when (Char8.null name) $ Left "empty parameter name"
    pure state { parameterLine = Just $! Char8.copy name }
  ["nfree", text] -> do
    unless (isNothing state.nfreeLine) $ Left "repeated nfree line"
    n <- parseIndex text
    pure state { nfreeLine = Just n }
  ["free", number, name] -> do
    n <- declaredVariables
    k <- parseIndex number
    when (k /= state.numNames) $
      Left ("free lines out of order (expected index " <> showText state.numNames <> ")")
    when (k >= n) $ Left "more free lines than nfree"
    pure state { namesRead = Char8.copy name : state.namesRead, numNames = k + 1 }
  ["c", number, text] -> do
    n <- declaredVariables
    k <- parseIndex number
    when (k >= n) $ Left "c index out of range"
    when (IntMap.member k state.objectiveLines) $ Left "repeated c line"
    value <- rational text
    pure state { objectiveLines = IntMap.insert k value state.objectiveLines }
  ["c0", text] -> do
    unless (isNothing state.constantLine) $ Left "repeated c0 line"
    value <- rational text
    pure state { constantLine = Just value }
  ["block", number, name, size] -> do
    b <- parseIndex number
    when (b /= IntMap.size state.blockLines) $ Left "block lines out of order"
    n <- parseIndex size
    let copied = Char8.copy name
    pure (copied `seq` state { blockLines = IntMap.insert b (copied, n) state.blockLines })
  ["label", block, number, text] -> do
    (b, n) <- declaredBlock block
    i <- parseIndex number
    when (i >= n) $ Left "label row out of range"
    let ofBlock = IntMap.findWithDefault IntMap.empty b state.labelLines
    when (IntMap.member i ofBlock) $ Left "repeated label line"
    let extended = IntMap.insert i (Char8.copy text) ofBlock
    pure state { labelLines = IntMap.insert b extended state.labelLines }
  -- the symmetries that the file claims are never used here
  "sym" : block : _ -> state <$ declaredBlock block
  ["F", block, i, j, matrix, text] -> readEntry block i j matrix 0 text
  ["P", block, i, j, matrix, power, text] -> do
    when (isNothing state.parameterLine) $ Left "P line without a param line"
    e <- parseIndex power
    when (e < 1) $ Left "P line with power < 1"
    readEntry block i j matrix e text
  key : _ | key `elem` ownKeys -> Left ("malformed " <> decodeUtf8Lenient key <> " line")
  -- lines about the origin of the file
  _ -> pure state
  where
    ownKeys = ["sense", "param", "nfree", "free", "c", "c0", "block", "label", "sym", "F", "P"]
    rational = parseNumber state.version
    declaredVariables = maybe (Left "it comes before the nfree line") Right state.nfreeLine
    declaredBlock text = do
      b <- parseIndex text
      (_, n) <- maybe (Left "block not declared yet") Right (IntMap.lookup b state.blockLines)
      pure (b, n)

    readEntry block rowText columnText matrixText power text = do
      (b, n) <- declaredBlock block
      i <- parseIndex rowText
      j <- parseIndex columnText
      k <- parseSignedIndex matrixText
      when (i > j) $ Left "entry with i > j"
      when (j >= n) $ Left "entry index out of range"
      m <- declaredVariables
      when (k < -1 || k >= m) $ Left "variable index out of range"
      let position = MkEntryPosition b i j k power
      when (maybe False (>= position) state.lastEntry) $ Left $
        "F and P lines not strictly increasing in (b, i, j, k, power); a repeated entry is an error"
      value <- rational text
      let ofBlock = IntMap.findWithDefault IntMap.empty b state.entryLines
          ofMatrix = addPower i j power value (IntMap.findWithDefault [] k ofBlock)
      pure (ofMatrix `seq` state
        { entryLines = IntMap.insert b (IntMap.insert k ofMatrix ofBlock) state.entryLines
        , lastEntry = Just position })

-- | In the order of the file, the powers of one entry follow each other, and the entries of one
-- matrix come by rows.
addPower :: Int -> Int -> Int -> Rational -> [Polynomial] -> [Polynomial]
addPower i j power value = \case
  entry : before | entry.row == i && entry.column == j ->
    added (MkPolynomial i j (IntMap.insert power value entry.coefficients)) before
  before -> added (MkPolynomial i j (IntMap.singleton power value)) before
  where added entry before = entry `seq` (entry : before)

-- | What can only be tested at the end. The first argument is the hash.
finish :: Text -> ReaderState -> Either Text Problem
finish hash state = do
  n <- maybe (Left "no nfree line") Right state.nfreeLine
  let names = reverse state.namesRead
      objective = IntMap.filter (/= 0) state.objectiveLines
      constant = fromMaybe 0 state.constantLine
  when (state.numNames /= n) $ Left "the number of free lines differs from nfree"
  unless (allDifferent names) $ Left "variable names are not unique"
  sense <- case (state.version, state.senseLine) of
    (_, Just sense) -> Right sense
    (Version0, Nothing) -> Right Feasibility
    (Version1, Nothing) -> Left "no sense line"
  when (sense == Feasibility && not (IntMap.null objective && constant == 0)) $
    Left "sense|feasibility with an objective"
  unless (allDifferent (map fst (IntMap.elems state.blockLines))) $ Left "block names are not unique"
  blocks <- traverse makeBlock (IntMap.toList state.blockLines)
  pure MkProblem
    { hash = hash, sense = sense, parameter = state.parameterLine, variableNames = names
    , variableIndex = Map.fromList (zip names [0 ..]), objective = objective
    , objectiveConstant = constant, blocks = blocks }
  where
    makeBlock (b, (name, size)) = do
      let labels = IntMap.findWithDefault IntMap.empty b state.labelLines
          matrices = IntMap.map reverse (IntMap.findWithDefault IntMap.empty b state.entryLines)
      unless (IntMap.keys labels == [0 .. size - 1]) $
        Left ("block " <> showText b <> ": not every row has a label line")
      unless (allDifferent (IntMap.elems labels)) $
        Left ("block " <> showText b <> ": labels are not unique")
      pure MkBlock
        { name = name, size = size, labels = IntMap.elems labels
        , constantMatrix = IntMap.findWithDefault [] (-1) matrices
        , variableMatrices = IntMap.delete (-1) matrices }

allDifferent :: [ByteString] -> Bool
allDifferent names = Set.size (Set.fromList names) == length names
