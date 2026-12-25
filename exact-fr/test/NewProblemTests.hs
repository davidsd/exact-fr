{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedLists       #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | Problems from Haskell values: they agree with the file format, and what the format's
-- reader refuses is refused.
module NewProblemTests
  ( newProblemTests
  , ProblemValues (..)
  , buildProblem
  ) where

import Data.ByteString.Lazy qualified as LazyByteString
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck

import ExactFR.Format.Problem (parseProblem, renderProblem)
import ExactFR.Problem
import ExactFR.Types (Entry (..), Problem, ProblemFile (..))

-- | The arguments of 'mkProblem' and, for each block, of 'mkBlock'.
data ProblemValues = MkProblemValues
  { names        :: Vector Text
  , constant     :: Rational
  , coefficients :: IntMap Rational
  , blocks       :: [(Text, Vector Text, [Entry], IntMap [Entry])]
  }
  deriving stock Show

buildProblem :: ProblemValues -> Either ProblemError Problem
buildProblem values = do
  built <- traverse (\(name, labels, f0, fs) -> mkBlock name labels f0 fs) values.blocks
  mkProblem values.names values.constant values.coefficients (Vector.fromList built)

-- | Valid values: entries in any order, some of them zero, also blocks without rows and
-- problems without variables.
instance Arbitrary ProblemValues where
  arbitrary = do
    names <- distinctNames =<< choose (0, 5)
    constant <- rational
    coefficients <- matrixMap (Vector.length names) rational
    blockNames <- distinctNames =<< choose (0, 4)
    blocks <- traverse (block (Vector.length names)) (Vector.toList blockNames)
    pure MkProblemValues
      { names = names, constant = constant, coefficients = coefficients, blocks = blocks }
    where
      block variables name = do
        labels <- distinctNames =<< choose (0, 4)
        f0 <- matrix (Vector.length labels)
        fs <- matrixMap variables (matrix (Vector.length labels))
        pure (name, labels, f0, fs)
      matrix size = do
        positions <- sublistOf [ (i, j) | i <- [0 .. size - 1], j <- [i .. size - 1] ] >>= shuffle
        traverse (\(i, j) -> MkEntry i j <$> rational) positions
      matrixMap variables value = do
        chosen <- sublistOf [0 .. variables - 1]
        IntMap.fromList <$> traverse (\k -> (,) k <$> value) chosen
      rational = frequency
        [ (1, pure 0), (4, (%) <$> choose (-99, 99) <*> choose (1, 30))
        , (1, (%) <$> choose (-10 ^ (40 :: Int), 10 ^ (40 :: Int))
          <*> choose (1, 10 ^ (30 :: Int))) ]

distinctNames :: Int -> Gen (Vector Text)
distinctNames n = Vector.generate n <$> numbered
  where
    numbered = do
      stem <- elements ["x", "tr(X^2)", "σ ε", " two words ", "\t"]
      pure (\i -> if i == 0 then "" else stem <> Text.pack (show i))

newProblemTests :: TestTree
newProblemTests = testGroup "problems from Haskell values"
  [ testProperty "the file that is written has the same problem" parsesBack
  , testProperty "the contents are the values given" givesItsContents
  , testGroup "refused"
      [ testCase (show expected) (buildProblem values @?= Left expected)
      | (expected, values) <- bad ]
  ]

parsesBack :: ProblemValues -> Property
parsesBack values = case buildProblem values of
  Left e        -> counterexample (show e) False
  Right problem -> parseProblem (LazyByteString.toStrict (renderProblem file)) === Right file
    where file = MkProblemFile { metadata = [], problem = problem }

-- | Building again from the contents gives the same problem, and the contents are the values
-- given.
givesItsContents :: ProblemValues -> Property
givesItsContents values = case buildProblem values of
  Left e -> counterexample (show e) False
  Right problem ->
    let contents = MkProblemValues
          { names = variableNames problem
          , constant = objectiveConstant problem
          , coefficients = objectiveCoefficients problem
          , blocks = [ (blockName b, rowLabels b, constantMatrix b, variableMatrices b)
                     | b <- Vector.toList (problemBlocks problem) ] }
    in conjoin
      [ buildProblem contents === Right problem
      , contents.names === values.names
      , contents.constant === values.constant
      , contents.coefficients === IntMap.filter (/= 0) values.coefficients
      , map meaning contents.blocks === map meaning values.blocks ]
  where
    meaning (name, labels, f0, fs) =
      ( name, labels, asMap f0, IntMap.filter (not . null) (IntMap.map asMap fs) )
    asMap es = [ (i, j, v) | i <- [0 .. 4], j <- [i .. 4 :: Int], MkEntry i' j' v <- es
               , (i, j) == (i', j'), v /= 0 ]

-- | One fault each, in a problem that is otherwise good.
bad :: [(ProblemError, ProblemValues)]
bad =
  [ (BadName "a|b", good { names = ["a|b", "y"] })
  , (BadName "a\nb", good { blocks = [("a\nb", ["r"], [], IntMap.empty)] })
  , (BadName "a\r", good { blocks = [("B", ["a\r"], [], IntMap.empty)] })
  , (RepeatedVariable "x", good { names = ["x", "x"] })
  , (RepeatedBlock "B", good { blocks = [("B", ["r"], [], IntMap.empty)
                                        , ("B", ["s"], [], IntMap.empty)] })
  , (InBlock "B" (RepeatedLabel "r"), good { blocks = [("B", ["r", "r"], [], IntMap.empty)] })
  , ( InBlock "B" (EntryOutOfRange ConstantMatrix (MkEntry 1 0 1))
    , inBlock [MkEntry 1 0 1] IntMap.empty )
  , ( InBlock "B" (EntryOutOfRange (MatrixOfVariable 1) (MkEntry 0 2 1))
    , inBlock [] (IntMap.singleton 1 [MkEntry 0 2 1]) )
  , ( InBlock "B" (EntryOutOfRange ConstantMatrix (MkEntry (-1) 0 1))
    , inBlock [MkEntry (-1) 0 1] IntMap.empty )
  , ( InBlock "B" (RepeatedEntry (MatrixOfVariable 0) (MkEntry 0 1 2))
    , inBlock [] (IntMap.singleton 0 [MkEntry 0 1 1, MkEntry 0 0 1, MkEntry 0 1 2]) )
  , ( InBlock "B" (RepeatedEntry ConstantMatrix (MkEntry 0 0 1))
    , inBlock [MkEntry 0 0 0, MkEntry 0 0 1] IntMap.empty )
  , (InBlock "B" (MatrixOfNoVariable 2), inBlock [] (IntMap.singleton 2 [MkEntry 0 0 1]))
  , (InBlock "B" (MatrixOfNoVariable (-1)), inBlock [] (IntMap.singleton (-1) [MkEntry 0 0 1]))
  , (CoefficientOfNoVariable 2, good { coefficients = IntMap.singleton 2 1 })
  ]
  where
    good = MkProblemValues
      { names = ["x", "y"], constant = 0, coefficients = IntMap.empty, blocks = [] }
    inBlock f0 fs = good { blocks = [("B", ["r", "s"], f0, fs)] }
