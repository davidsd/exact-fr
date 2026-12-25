{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | How the symmetries that a problem states are used, without a solver, and which lines @sym@ are
-- refused.
module SymmetryTests (symmetryTests) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.IntMap.Strict qualified as IntMap
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import Data.Vector qualified as Vector
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase)

import ExactFR.DirectionMatrix (IndependentVariables (..), independentVariables, primes)
import ExactFR.Format.Problem (parseProblem)
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Restrict (restrict)
import ExactFR.Sparse (identityMatrix, sparseFromRows)
import ExactFR.Symmetry (SymmetryBasis (..), symmetryBasis)
import ExactFR.Types hiding (Certificate (..))

symmetryTests :: TestTree
symmetryTests = testGroup "symmetries that a problem states"
  [ testCase "a block is split into even and odd combinations" $
      notesOf stated `mention` "split into even and odd combinations"
  , testCase "a pair of blocks" $
      notesOf stated `mention` "the second is written as the image of the first"
  , testCase "variables that do not change" $ notesOf stated `mention` "every variable is unchanged"
  , testCase "a kept subspace that is not invariant" $
      notesOn [(0, sparseFromRows 3 2 [[1, 0], [0, 1], [0, 0]])] stated
        `mention` "so this symmetry is not used"
  , testCase "variables that are exchanged" $
      notesOf exchanged `mention` "the solver's variables are the"
  , testGroup "refused"
      [ testCase name (refused (withLines first second "1") why)
      | (name, first, second, why) <-
          [ ("not its own inverse", "sym|0|0|1 2 0", [], "not its own inverse")
          , ("signs that are not their own inverse", "sym|0|0|0 2 1|1 1 -1", []
            , "not its own inverse")
          , ("no target block", "sym|0||0 2 1", [], oneBlock)
          , ("two target blocks", "sym|0|0 1|0 2 1", [], oneBlock)
          , ("a target with a letter", "sym|0|0x|0 2 1", [], "\"0x\"")
          , ("a row with a letter", "sym|0|0|0 2x 1", [], "\"2x\"")
          , ("a sign with a letter", "sym|0|0|0 2 1|1 1 1x", [], "\"1x\"")
          , ("a block in two lines", "sym|0|0|0 2 1", ["sym|1|2|0", "sym|1|1|0"], "in two of them")
          ] ]
  , testCase "a problem without the symmetry" $
      refused (withLines "sym|0|0|0 2 1" ["sym|1|2|0"] "2") "does not have the symmetries"
  , testCase "a pair of blocks stated from the second one" $
      refused (withSecondBlock ["sym|2|1|0"]) "from the one with the smaller number"
  ]
  where
    oneBlock = "the target must be the number of one block"
    stated = withLines "sym|0|0|0 2 1" ["sym|1|2|0"] "1"

mention :: Either String [String] -> String -> Assertion
mention notes text = case notes of
  Left why -> assertFailure why
  Right found -> assertBool (unlines found) (any (text `isInfixOf`) found)

refused :: ByteString -> String -> Assertion
refused text why = case notesOf text of
  Left found -> assertBool found (why `isInfixOf` found)
  Right _ -> assertBool "accepted" False

-- | What 'symmetryBasis' says that it did for the problem in this file.
notesOf :: ByteString -> Either String [String]
notesOf = notesOn []

-- | The same with a kept subspace that is not everything in these blocks.
notesOn :: [(Int, SparseMatrix)] -> ByteString -> Either String [String]
notesOn subspaces text = do
  problem <- (.problem) <$> parseProblem text
  let keptSubspace = Vector.imap
        (\b block -> fromMaybe (identityMatrix block.size) (lookup b subspaces)) problem.blocks
  restricted <- orMessage (restrict problem keptSubspace)
  independent <- independentVariables primes restricted IntMap.empty
  (.notes) <$> symmetryBasis problem keptSubspace restricted independent.variables

-- | Block A has the rows 1, 2 and 3, and exchanging 2 and 3 leaves its matrices as they are if the
-- last argument is 1. The blocks B and C are the same. The first two arguments are the lines @sym@
-- of A and of B.
withLines :: ByteString -> [ByteString] -> ByteString -> ByteString
withLines first second entry = ByteString.unlines $
  variables ["x", "y", "z"] <> blockA <> [first]
    <> [ "F|0|0|0|-1|1", "F|0|0|1|0|1", "F|0|0|2|0|1", "F|0|1|1|1|1", "F|0|1|2|2|1"
       , "F|0|2|2|1|" <> entry ]
    <> ["block|1|B|1", "label|1|0|1"] <> second <> ["F|1|0|0|0|1"]
    <> ["block|2|C|1", "label|2|0|1", "F|2|0|0|0|1"]

-- | The first of these with lines @sym@ for block C.
withSecondBlock :: [ByteString] -> ByteString
withSecondBlock lines_ = ByteString.unlines $ concatMap
  (\line -> if line == "F|2|0|0|0|1" then lines_ <> [line] else [line])
  (ByteString.lines (withLines "sym|0|0|0 2 1" [] "1"))

-- | The same exchange, but it also exchanges the variables x and w.
exchanged :: ByteString
exchanged = ByteString.unlines $
  variables ["x", "w", "y", "z"] <> blockA <> ["sym|0|0|0 2 1"]
    <> [ "F|0|0|0|-1|1", "F|0|0|1|0|1", "F|0|0|2|1|1", "F|0|1|1|2|1", "F|0|1|2|3|1"
       , "F|0|2|2|2|1" ]
    <> ["block|1|B|1", "label|1|0|1", "sym|1|2|0", "F|1|0|0|0|1"]
    <> ["block|2|C|1", "label|2|0|1", "F|2|0|0|1|1"]

variables :: [ByteString] -> [ByteString]
variables names =
  ["format|exact-fr-problem|1", "sense|feasibility", "nfree|" <> decimal (length names)]
    <> [ "free|" <> decimal k <> "|" <> name | (k, name) <- zip [0 ..] names ]
  where decimal = ByteString.pack . show

blockA :: [ByteString]
blockA = ["block|0|A|3", "label|0|0|1", "label|0|1|2", "label|0|2|3"]
