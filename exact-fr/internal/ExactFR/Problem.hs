{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | Problems made from Haskell values, and their contents as Haskell values.
--
-- What the reader of problem files refuses is refused here too, so that every problem can be
-- written to a file and read back, by this package and by exact-fr-check.
module ExactFR.Problem
  ( -- * Building
    mkBlock
  , mkProblem
  , ProblemError (..)
  , BlockError (..)
  , MatrixIndex (..)
    -- * Contents
  , variableNames
  , objectiveConstant
  , objectiveCoefficients
  , problemBlocks
  , blockName
  , rowLabels
  , constantMatrix
  , variableMatrices
    -- * Writing
  , writeProblem
  ) where

import Control.Exception (Exception (..))
import Control.Monad (unless, when)
import Crypto.Hash (Digest, SHA256, hashlazy)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Foldable (for_, traverse_)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import System.File.OsPath qualified as File
import System.OsPath (OsPath)

import ExactFR.Format.Problem (renderProblem)
import ExactFR.Types

-- | Why there is no such block or problem.
data ProblemError
  = -- | This name has a @|@ or the end of a line in it, which the file format cannot hold.
    BadName Text
  | -- | Two variables have this name.
    RepeatedVariable Text
  | -- | Two blocks have this name.
    RepeatedBlock Text
  | -- | The objective has a coefficient for a variable that does not exist.
    CoefficientOfNoVariable Int
  | -- | Something is wrong in the block with this name.
    InBlock Text BlockError
  deriving stock (Eq, Show)

data BlockError
  = -- | Two rows have this label.
    RepeatedLabel Text
  | -- | This entry of the matrix is below the diagonal or outside the block.
    EntryOutOfRange MatrixIndex Entry
  | -- | This entry of the matrix is the second one at its row and column.
    RepeatedEntry MatrixIndex Entry
  | -- | There is a matrix for a variable that does not exist.
    MatrixOfNoVariable Int
  deriving stock (Eq, Show)

-- | One of the matrices of a block.
data MatrixIndex
  = -- | F_0.
    ConstantMatrix
  | -- | F_k for this variable k.
    MatrixOfVariable Int
  deriving stock (Eq, Show)

instance Exception ProblemError where
  displayException = \case
    BadName name -> "the name " <> show name <> " contains '|' or a line break"
    RepeatedVariable name -> "two variables are named " <> show name
    RepeatedBlock name -> "two blocks are named " <> show name
    CoefficientOfNoVariable variable ->
      "the objective has a coefficient for variable " <> show variable <> ", which does not exist"
    InBlock block failure -> "block " <> show block <> ": " <> case failure of
      RepeatedLabel label -> "two rows are labeled " <> show label
      EntryOutOfRange index entry ->
        matrixName index <> " has an entry at " <> show (entry.row, entry.column)
          <> ", which is below the diagonal or outside the block"
      RepeatedEntry index entry ->
        matrixName index <> " has two entries at " <> show (entry.row, entry.column)
      MatrixOfNoVariable variable -> "there is no variable " <> show variable
    where
      matrixName = \case
        ConstantMatrix -> "F_0"
        MatrixOfVariable variable -> "F_" <> show variable

-- | One block, from its name, a label for each row, the entries of F_0, and those of F_k for
-- each variable k that appears in the block. Rows, columns and variables are counted from 0.
-- The matrices are symmetric, and are given by their entries with row <= column, in any order;
-- zeros are dropped.
mkBlock :: Text -> Vector Text -> [Entry] -> IntMap [Entry] -> Either ProblemError Block
mkBlock name labels constant matrices = do
  traverse_ checkName (name : Vector.toList labels)
  for_ (firstRepeated (Vector.toList labels)) (inBlock . RepeatedLabel)
  constantEntries <- symmetric ConstantMatrix constant
  variableEntries <- IntMap.traverseWithKey (symmetric . MatrixOfVariable) matrices
  pure MkBlock
    { name             = Encoding.encodeUtf8 name
    , labels           = Vector.map Encoding.encodeUtf8 labels
    , size             = size
    , constantMatrix   = constantEntries
    , variableMatrices = IntMap.filter (not . Vector.null) variableEntries
    }
  where
    size = Vector.length labels
    inBlock = Left . InBlock name
    symmetric index entries = do
      for_ entries $ \entry ->
        unless (0 <= entry.row && entry.row <= entry.column && entry.column < size) $
          inBlock (EntryOutOfRange index entry)
      let sorted = sort entries
      for_ (zip sorted (drop 1 sorted)) $ \(entry, next) ->
        when ((entry.row, entry.column) == (next.row, next.column)) $
          inBlock (RepeatedEntry index next)
      pure (Vector.fromList (filter ((/= 0) . (.value)) sorted))

-- | A problem, from the names of its variables, c_0, the other coefficients c_k of the
-- objective, and its blocks.
mkProblem :: Vector Text -> Rational -> IntMap Rational -> Vector Block
  -> Either ProblemError Problem
mkProblem names constant coefficients blocks = do
  traverse_ checkName names
  for_ (firstRepeated (Vector.toList names)) (Left . RepeatedVariable)
  for_ (firstRepeated (map blockName (Vector.toList blocks))) (Left . RepeatedBlock)
  for_ (IntMap.keys coefficients) $ \variable ->
    unless (exists variable) $ Left (CoefficientOfNoVariable variable)
  for_ blocks $ \block -> for_ (IntMap.keys block.variableMatrices) $ \variable ->
    unless (exists variable) $ Left (InBlock (blockName block) (MatrixOfNoVariable variable))
  pure problem { hash = hashOfText problem }
  where
    exists variable = 0 <= variable && variable < Vector.length names
    encodedNames = Vector.map Encoding.encodeUtf8 names
    problem = MkProblem
      { hash              = ""
      , sense             = Minimize
      , variableNames     = encodedNames
      , variableIndex     = Map.fromList (zip (Vector.toList encodedNames) [0 ..])
      , objective         = IntMap.filter (/= 0) coefficients
      , objectiveConstant = constant
      , blocks            = blocks
      , symmetryLines     = []
      }

-- | The SHA-256 of the problem's text, by which a certificate names its problem.
hashOfText :: Problem -> ByteString
hashOfText problem = Char8.pack (show (hashlazy (render problem) :: Digest SHA256))

render :: Problem -> LazyByteString.ByteString
render problem = renderProblem MkProblemFile { metadata = [], problem = problem }

checkName :: Text -> Either ProblemError ()
checkName name = when (Text.any (`elem` ['|', '\n', '\r']) name) (Left (BadName name))

-- | The first element that has occurred before.
firstRepeated :: Ord a => [a] -> Maybe a
firstRepeated = go Set.empty
  where
    go _ [] = Nothing
    go seen (x : xs)
      | Set.member x seen = Just x
      | otherwise = go (Set.insert x seen) xs

variableNames :: Problem -> Vector Text
variableNames problem = Vector.map decode problem.variableNames

-- | c_0.
objectiveConstant :: Problem -> Rational
objectiveConstant problem = problem.objectiveConstant

-- | c_k for each variable k, where it is not zero.
objectiveCoefficients :: Problem -> IntMap Rational
objectiveCoefficients problem = problem.objective

problemBlocks :: Problem -> Vector Block
problemBlocks problem = problem.blocks

blockName :: Block -> Text
blockName block = decode block.name

rowLabels :: Block -> Vector Text
rowLabels block = Vector.map decode block.labels

-- | The nonzero entries of F_0 with row <= column, in increasing order.
constantMatrix :: Block -> [Entry]
constantMatrix block = Vector.toList block.constantMatrix

-- | The same for F_k, for each variable k that appears in the block.
variableMatrices :: Block -> IntMap [Entry]
variableMatrices block = IntMap.map Vector.toList block.variableMatrices

decode :: ByteString -> Text
decode = Encoding.decodeUtf8With lenientDecode

-- | Write a problem made by 'mkProblem' to a file that exact-fr-check reads.
writeProblem :: OsPath -> Problem -> IO ()
writeProblem path = File.writeFile path . render
