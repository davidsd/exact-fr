{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | Reading and writing problem files (docs/formats.md): version 1, and version 0, which has no
-- @format@ line. The reader of exact-fr-check is written separately, so that the two are
-- independent readings of the format.
--
-- The reader refuses every file that breaks a rule of the format, and repairs nothing silently:
--
--  * Only version 0 may leave out the @sense@ line. The problem then has no objective.
--  * The labels of a block may come in any order, but every row has exactly one.
--  * An entry with the value 0 is accepted, and says nothing.
--  * A problem with a parameter (a line @param@) is refused.
module ExactFR.Format.Problem
  ( readProblemFile
  , parseProblem
  , parseInOrder
  , parseInPieces
  , hasParameter
  , renderProblem
  , writeProblemFile
  , sha256Hex
  , readPossiblyCompressed
  ) where

import Codec.Compression.GZip (decompress)
import Control.Monad (foldM, guard, unless, when)
import Crypto.Hash (Digest, SHA256, hash)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Foldable (toList)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Vector qualified as Vector
import System.File.OsPath qualified as File
import System.OsPath (OsPath)
import System.OsString qualified as OsString

import ExactFR.Format.Line (fields, number)
import ExactFR.Format.Rational
import ExactFR.Parallel (mapInParallel)
import ExactFR.Path (toPath)
import ExactFR.Types

-- | The SHA-256 in lower-case hexadecimal digits.
sha256Hex :: ByteString -> ByteString
sha256Hex bytes = Char8.pack (show (hash bytes :: Digest SHA256))

-- | A file's bytes, uncompressed if its name ends in .gz.
readPossiblyCompressed :: OsPath -> IO ByteString
readPossiblyCompressed path
  | toPath ".gz" `OsString.isSuffixOf` path =
      LazyByteString.toStrict . decompress <$> File.readFile path
  | otherwise = File.readFile' path

readProblemFile :: OsPath -> IO (Either String ProblemFile)
readProblemFile path = parseProblem <$> readPossiblyCompressed path

-- | Whether a problem file has a line @param@, found without reading the rest.
hasParameter :: ByteString -> Bool
hasParameter bytes = "param|" `ByteString.isPrefixOf` bytes
  || "\nparam|" `ByteString.isInfixOf` bytes

-- ------------------------------------------------------------ reading

parseProblem :: ByteString -> Either String ProblemFile
parseProblem bytes = maybe (parseInOrder bytes) Right (parseInPieces sizeOfPiece bytes)
  where sizeOfPiece = max 1000000 (ByteString.length bytes `div` 256)

-- | One line after another. This is the meaning of the format, and gives the error messages with
-- the numbers of their lines.
parseInOrder :: ByteString -> Either String ProblemFile
parseInOrder bytes = do
  allLines <- splitLines bytes
  (version, rest) <- splitVersion allLines
  let firstNumber = case version of { Version0 -> 1; Version1 -> 2 }
      next state (n, line) = inLine n (readLine state line)
  state <- foldM next (startState version) (zip [firstNumber ..] rest)
  finish bytes state
  where
    inLine :: Int -> Either String a -> Either String a
    inLine n = either (\why -> Left ("line " ++ show n ++ ": " ++ why)) Right

-- | Every line ends with a newline, none is empty, and there is no carriage return.
splitLines :: ByteString -> Either String [ByteString]
splitLines bytes
  | ByteString.null bytes = Left "empty file"
  | Char8.last bytes /= '\n' = Left "the last line does not end with a newline"
  | Char8.elem '\r' bytes = Left "carriage return in the file"
  | n : _ <- [ n | (n, line) <- zip [1 :: Int ..] allLines, ByteString.null line ] =
      Left ("empty line " ++ show n)
  | otherwise = Right allLines
  where allLines = Char8.lines bytes

-- | The version, and the lines after the @format@ line.
splitVersion :: [ByteString] -> Either String (FormatVersion, [ByteString])
splitVersion allLines = case allLines of
  first : rest
    | first == "format|exact-fr-problem|1" -> Right (Version1, rest)
    | "format|" `ByteString.isPrefixOf` first ->
        Left ("unsupported format line: " ++ Char8.unpack first)
  _ -> Right (Version0, allLines)

-- | What the lines so far have said. Lists are in reverse order.
data ReaderState = MkReaderState
  { version               :: FormatVersion
  , metadataRead          :: [(ByteString, ByteString)]
  , senseRead             :: Maybe Sense
  , numVariables          :: Maybe Int
  , namesRead             :: [ByteString]
  , numNames              :: Int
  , objectiveRead         :: IntMap Rational
  , objectiveConstantRead :: Maybe Rational
    -- | Name and size.
  , blocksRead            :: [(ByteString, Int)]
  , sizes                 :: IntMap Int
    -- | Block -> row -> label.
  , labelsRead            :: IntMap (IntMap ByteString)
  , symmetryLinesRead     :: [(Int, ByteString)]
    -- | Block -> variable, or -1 for the constant matrix -> entries.
  , entriesRead           :: IntMap (IntMap [Entry])
    -- | Block, row, column and variable of the last @F@ line.
  , lastEntry             :: Maybe (Int, Int, Int, Int)
  }

startState :: FormatVersion -> ReaderState
startState version = MkReaderState
  { version = version
  , metadataRead = []
  , senseRead = Nothing
  , numVariables = Nothing
  , namesRead = []
  , numNames = 0
  , objectiveRead = IntMap.empty
  , objectiveConstantRead = Nothing
  , blocksRead = []
  , sizes = IntMap.empty
  , labelsRead = IntMap.empty
  , symmetryLinesRead = []
  , entriesRead = IntMap.empty
  , lastEntry = Nothing
  }

-- | The same as 'parseInOrder', with the runs of @F@ lines read in pieces of about this many bytes,
-- in parallel: a file can have gigabytes. A run goes from the first @F@ line after other lines to
-- the next @block@ line, and each piece is read in the state that the lines before its run leave.
-- 'Nothing' for a file with another layout, and for any error: 'parseInOrder' then decides.
parseInPieces :: Int -> ByteString -> Maybe ProblemFile
parseInPieces sizeOfPiece bytes = do
  guard (not (ByteString.null bytes) && Char8.last bytes == '\n' && not (Char8.elem '\r' bytes))
  let (first, rest) = Char8.break (== '\n') bytes
      hasFormatLine = "format|" `ByteString.isPrefixOf` first
  version <- if hasFormatLine then fst <$> orNothing (splitVersion [first]) else Just Version0
  (state, pieces) <-
    collectPieces (startState version) [] (if hasFormatLine then ByteString.drop 1 rest else bytes)
  results <- sequence (mapInParallel (uncurry readPiece) pieces)
  guard (and (zipWith (\before after -> before.lastKey < after.firstKey) results (drop 1 results)))
  orNothing (finish bytes state { entriesRead = foldl' append IntMap.empty
    (map (.entries) results) })
  where
    orNothing = either (const Nothing) Just

    collectPieces state collected text
      | ByteString.null text = Just (state, reverse collected)
      | otherwise = do
          let (header, afterHeader) = splitBefore "F|" text
              (run, next) = splitBefore "block|" afterHeader
              headerLines = Char8.lines header
          guard (not (any ByteString.null headerLines))
          state' <- orNothing (foldM readLine state headerLines)
          collectPieces state' (reverse (map (state',) (cut run)) ++ collected) next

    -- the lines before the first later line that begins so, and the rest
    splitBefore start text = case ByteString.breakSubstring ("\n" <> start) text of
      (before, after)
        | ByteString.null after -> (text, ByteString.empty)
        | otherwise -> ByteString.splitAt (ByteString.length before + 1) text

    cut text
      | ByteString.null text = []
      | Just i <- Char8.elemIndex '\n' (ByteString.drop sizeOfPiece text)
      , end <- sizeOfPiece + i + 1, end < ByteString.length text =
          let (piece, rest) = ByteString.splitAt end text in piece : cut rest
      | otherwise = [text]

    readPiece state text = do
      let empty = state { lastEntry = Nothing, entriesRead = IntMap.empty }
      afterFirst <- orNothing (readEntryLine empty (Char8.takeWhile (/= '\n') text))
      afterAll <- orNothing (foldM readEntryLine empty (Char8.lines text))
      MkPiece <$> afterFirst.lastEntry <*> afterAll.lastEntry <*> Just afterAll.entriesRead

    readEntryLine state line = case Char8.split '|' line of
      ["F", block, row, column, variable, value] -> readEntry state block row column variable value
      _ -> Left "not an entry line"

    -- entries are in reverse order, so those of a later piece go in front
    append = IntMap.unionWith (IntMap.unionWith (flip (++)))

-- | The entries of a piece, and the places of its first and last line.
data Piece = MkPiece
  { firstKey :: (Int, Int, Int, Int)
  , lastKey  :: (Int, Int, Int, Int)
  , entries  :: IntMap (IntMap [Entry])
  }

readLine :: ReaderState -> ByteString -> Either String ReaderState
readLine state line = case Char8.split '|' line of
  "format" : _ -> Left "a format line must be the first line"
  "sense" : values -> do
    word <- one "sense" values
    when (isJust state.senseRead) $ Left "repeated sense line"
    sense <- case word of
      "feasibility" -> Right Feasibility
      "minimize" -> Right Minimize
      "minimise" -> Right Minimize
      _ -> Left ("unknown sense " ++ Char8.unpack word)
    pure state { senseRead = Just sense }
  "param" : _ -> Left $
    "the problem depends on a parameter (" ++ Char8.unpack line
    ++ "), and exact-fr only supports problems without one: replace it by its value"
  "nfree" : values -> do
    count <- one "nfree" values
    when (isJust state.numVariables) $ Left "repeated nfree line"
    n <- parseNatural count
    pure state { numVariables = Just n }
  "free" : values -> do
    (numberText, name) <- two "free" values
    count <- declaredVariables "free line"
    k <- parseNatural numberText
    unless (k == state.numNames) $
      Left ("free lines out of order: expected k = " ++ show state.numNames)
    unless (k < count) $ Left "more free lines than nfree"
    pure state { namesRead = name : state.namesRead, numNames = k + 1 }
  "c" : values -> do
    (numberText, valueText) <- two "c" values
    k <- parseInt numberText
    value <- parseRational state.version valueText
    count <- declaredVariables "c line"
    unless (k >= 0 && k < count) $ Left "c index out of range"
    when (IntMap.member k state.objectiveRead) $ Left "repeated c line"
    pure state { objectiveRead = IntMap.insert k value state.objectiveRead }
  "c0" : values -> do
    valueText <- one "c0" values
    when (isJust state.objectiveConstantRead) $ Left "repeated c0 line"
    value <- parseRational state.version valueText
    pure state { objectiveConstantRead = Just value }
  "block" : values -> do
    (numberText, name, sizeText) <- case values of
      [b, name, size] -> Right (b, name, size)
      _ -> wrongCount "block" 4
    b <- parseNatural numberText
    let expected = IntMap.size state.sizes
    unless (b == expected) $ Left ("block lines out of order: expected " ++ show expected)
    size <- parseNatural sizeText
    pure state
      { blocksRead = (name, size) : state.blocksRead, sizes = IntMap.insert b size state.sizes }
  "label" : values -> do
    (blockText, rowText, label) <- case values of
      [b, row, label] -> Right (b, row, label)
      _ -> Left "a label contains '|' or the line has too few fields"
    b <- parseNatural blockText
    row <- parseNatural rowText
    size <- sizeOfBlock state b
    unless (row < size) $ Left "label row out of range"
    let labels = IntMap.findWithDefault IntMap.empty b state.labelsRead
    when (IntMap.member row labels) $ Left "repeated label line"
    pure state { labelsRead = IntMap.insert b (IntMap.insert row label labels) state.labelsRead }
  "sym" : values -> case values of
    blockText : _ : _ -> do
      b <- parseNatural blockText
      _ <- sizeOfBlock state b
      let rest = ByteString.drop (ByteString.length "sym||" + ByteString.length blockText) line
      pure state { symmetryLinesRead = (b, rest) : state.symmetryLinesRead }
    _ -> Left "short sym line"
  "F" : values -> case values of
    [block, row, column, variable, value] -> readEntry state block row column variable value
    _ -> wrongCount "F" 6
  "P" : _ -> Left "P line without a param line"
  key : _ -> pure state
    { metadataRead = (key, ByteString.drop (ByteString.length key + 1) line) : state.metadataRead }
  [] -> Left "empty line"
  where
    one key values = case values of { [a] -> Right a; _ -> wrongCount key 2 }
    two key values = case values of { [a, b] -> Right (a, b); _ -> wrongCount key 3 }
    wrongCount :: String -> Int -> Either String a
    wrongCount key count = Left ("expected " ++ show count ++ " fields in a `" ++ key ++ "` line")
    declaredVariables what = maybe (Left (what ++ " before nfree")) Right state.numVariables

sizeOfBlock :: ReaderState -> Int -> Either String Int
sizeOfBlock state b =
  maybe (Left ("block " ++ show b ++ " used before its block line")) Right
    (IntMap.lookup b state.sizes)

-- | An @F@ line, by its fields: block, row, column, variable and value.
readEntry
  :: ReaderState -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString
  -> Either String ReaderState
readEntry state blockText rowText columnText variableText valueText = do
  b <- parseNatural blockText
  row <- parseNatural rowText
  column <- parseNatural columnText
  k <- parseInt variableText
  size <- sizeOfBlock state b
  count <- maybe (Left "entry before nfree") Right state.numVariables
  unless (row <= column && column < size) $
    Left "entry index out of range (need 0 <= i <= j < n)"
  unless (k >= -1 && k < count) $ Left "variable index out of range"
  let key = (b, row, column, k)
  when (maybe False (>= key) state.lastEntry) $
    Left "F lines not strictly increasing in (b, i, j, k)"
  value <- parseRational state.version valueText
  let entriesRead
        | value == 0 = state.entriesRead
        | otherwise = IntMap.alter (Just . addToBlock . fromMaybe IntMap.empty) b state.entriesRead
      addToBlock = IntMap.alter (Just . (MkEntry row column value :) . fromMaybe []) k
  pure state { entriesRead = entriesRead, lastEntry = Just key }

finish :: ByteString -> ReaderState -> Either String ProblemFile
finish bytes state = do
  count <- maybe (Left "no nfree line") Right state.numVariables
  unless (state.numNames == count) $
    Left ("nfree is " ++ show count ++ " but there are " ++ show state.numNames ++ " free lines")
  let names = reverse state.namesRead
      index = Map.fromList (zip names [0 ..])
  unless (Map.size index == count) $ Left "variable names are not unique"
  let headers = reverse state.blocksRead
  unless (unique (map fst headers)) $ Left "block names are not unique"
  sense <- case (state.senseRead, state.version) of
    (Just sense, _) -> Right sense
    (Nothing, Version0) -> Right Feasibility
    (Nothing, Version1) -> Left "no sense line"
  let constant = fromMaybe 0 state.objectiveConstantRead
  when (sense == Feasibility) $ do
    unless (all (== 0) state.objectiveRead) $ Left "sense feasibility with a nonzero c"
    unless (constant == 0) $ Left "sense feasibility with a nonzero c0"
  blocks <- sequence (mapInParallel finishBlock (zip [0 ..] headers))
  pure MkProblemFile
    { metadata = reverse state.metadataRead
    , problem = MkProblem
        { hash = sha256Hex bytes
        , sense = sense
        , variableNames = Vector.fromList names
        , variableIndex = index
        , objective = IntMap.filter (/= 0) state.objectiveRead
        , objectiveConstant = constant
        , blocks = Vector.fromList blocks
        , symmetryLines = reverse state.symmetryLinesRead
        }
    }
  where
    finishBlock (b, (name, size)) = do
      let inBlock why = Left ("block " ++ show b ++ ": " ++ why)
          labels = IntMap.findWithDefault IntMap.empty b state.labelsRead
          matrices = IntMap.map (Vector.fromList . reverse)
            (IntMap.findWithDefault IntMap.empty b state.entriesRead)
      unless (IntMap.size labels == size) $
        inBlock (show (IntMap.size labels) ++ " label lines for " ++ show size ++ " rows")
      unless (unique (toList labels)) $ inBlock "labels are not unique"
      pure MkBlock
        { name = name
        , labels = Vector.fromList (toList labels)
        , size = size
        , constantMatrix = IntMap.findWithDefault Vector.empty (-1) matrices
        , variableMatrices = IntMap.delete (-1) matrices
        }
    unique names = Set.size (Set.fromList names) == length names

-- ------------------------------------------------------------ writing

-- | The text in version 1, with the lines in the order of docs/formats.md and the entries sorted.
renderProblem :: ProblemFile -> LazyByteString.ByteString
renderProblem file = Builder.toLazyByteString $
  fields ["format", "exact-fr-problem", "1"]
  <> mconcat [ fields [key, rest] | (key, rest) <- file.metadata ]
  <> fields ["sense", case problem.sense of
    { Feasibility -> "feasibility"; Minimize -> "minimize" }]
  <> fields ["nfree", number (Vector.length problem.variableNames)]
  <> mconcat [ fields ["free", number k, name] | (k, name) <- numbered problem.variableNames ]
  <> mconcat [ fields ["c", number k, showRational c] | (k, c) <- IntMap.toList problem.objective ]
  <> (if problem.objectiveConstant == 0 then mempty
      else fields ["c0", showRational problem.objectiveConstant])
  <> foldMap blockHeader (numbered problem.blocks)
  <> foldMap blockEntries (numbered problem.blocks)
  where
    problem = file.problem
    numbered xs = zip [0 ..] (Vector.toList xs)
    blockHeader (b, block) =
      fields ["block", number b, block.name, number block.size]
      <> mconcat [ fields ["label", number b, number row, label]
                 | (row, label) <- numbered block.labels ]
      <> mconcat [ fields ["sym", number b, rest] | (b', rest) <- problem.symmetryLines, b' == b ]
    blockEntries (b, block) = mconcat
      [ fields ["F", number b, number row, number column, number k, showRational value]
      | (row, column, k, value) <- sort
          [ (entry.row, entry.column, k, entry.value)
          | (k, matrix) <- (-1, block.constantMatrix) : IntMap.toList block.variableMatrices
          , entry <- Vector.toList matrix ] ]

-- | Write the file and return the hash of its bytes.
writeProblemFile :: OsPath -> ProblemFile -> IO ByteString
writeProblemFile path file = do
  let text = renderProblem file
  File.writeFile path text
  pure (sha256Hex (LazyByteString.toStrict text))
