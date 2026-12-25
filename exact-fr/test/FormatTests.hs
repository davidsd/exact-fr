{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | Problems and certificates are written and read back, and files that break the format are
-- refused.
module FormatTests (formatTests) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Either (isLeft)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (isNothing)
import Data.Vector qualified as Vector
import System.File.OsPath qualified as File
import System.OsPath ((</>))
import TestTools (withTemporaryFolder)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

import ExactFR.Canonical (faceHash)
import ExactFR.Format.Certificate (parseCertificate, renderCertificate)
import ExactFR.Format.Problem
import ExactFR.Path (toPath)
import ExactFR.Prediction (Prediction (..), readPrediction)
import ExactFR.Sdpa (readDecimal)
import ExactFR.Sparse (identityMatrix, sparseFromRows)
import ExactFR.Types

formatTests :: TestTree
formatTests = testGroup "file formats"
  [ testCase "a problem is written as it was read" $
      LazyByteString.toStrict . renderProblem <$> parseProblem problemText @?= Right problemText
  , testCase "minimise is read, and written as minimize" $ do
      let withSense word = ByteString.unlines (replaced "sense|feasibility" ("sense|" <> word))
          written word = LazyByteString.toStrict . renderProblem <$> parseProblem (withSense word)
      written "minimise" @?= Right (withSense "minimize")
      written "minimize" @?= Right (withSense "minimize")
  , testCase "version 0 of the problem format" $ assertBool "refused" $ not $ isLeft $
      parseProblem (ByteString.unlines (drop 1 (replaced "F|0|0|0|-1|1" "F|0|0|0|-1|1/1")))
  , testGroup "problems that are refused"
      [ testCase name (assertBool "accepted" (isLeft (parseProblem text)))
      | (name, text) <- badProblems ]
  , testCase "the reader in pieces agrees with the one in order" readersAgree
  , testGroup "the decimals of a solver"
      [ testCase (ByteString.unpack text) (readDecimal text @?= Just value)
      | (text, value) <- [("-0.25", -1 / 4), ("1.5e+2", 150), ("+2e-3", 1 / 500), ("7", 7)] ]
  , testGroup "decimals that are refused"
      -- (the last two would take all the memory if they were written out)
      [ testCase (ByteString.unpack text) (assertBool "accepted" (isNothing (readDecimal text)))
      | text <- ["", "nan", "1.5x", "1e", "1e999999999", "1e-999999999"] ]
  , testGroup "a prediction file"
      [ testCase (ByteString.unpack name) (predictionIsRead name)
      | name <- ["exact-fr-prediction", "exact-fr-target"] ]
  , testCase "a certificate is written and read back" certificateReadBack
  , testCase "a certificate that is accepted" (isRead goodCertificate True)
  , testGroup "certificates that are refused"
      [ testCase name (isRead text False) | (name, text) <- badCertificates ]
  ]

-- | The format has two names. The first block keeps its second row, and the other one everything.
predictionIsRead :: ByteString -> Assertion
predictionIsRead name = withTemporaryFolder "exact-fr-prediction" $ \folder -> do
  let file = folder </> toPath "prediction"
  File.writeFile' file $ ByteString.unlines
    ["format|" <> name <> "|1", "source|by hand", "rows|0|2|1", "span|1|1|1", "1"]
  problem <- either assertFailure (pure . (.problem)) (parseProblem problemText)
  prediction <- either assertFailure pure =<< readPrediction problem file
  (prediction.source, prediction.subspace)
    @?= ("by hand", Vector.fromList [sparseFromRows 2 1 [[0], [1]], identityMatrix 1])

-- ------------------------------------------------------------ problems

problemText :: ByteString
problemText = ByteString.unlines problemLines

problemLines :: [ByteString]
problemLines =
  [ "format|exact-fr-problem|1", "name|toy", "sense|feasibility", "nfree|2"
  , "free|0|x", "free|1|y (a name)"
  , "block|0|A|2", "label|0|0|1", "label|0|1|r", "block|1|B|1", "label|1|0|s"
  , "F|0|0|0|-1|1", "F|0|0|1|0|1/2", "F|0|1|1|1|-3", "F|1|0|0|-1|2", "F|1|0|0|0|-1" ]

replaced :: ByteString -> ByteString -> [ByteString]
replaced old new = replaceIn problemLines old new

replaceIn :: [ByteString] -> ByteString -> ByteString -> [ByteString]
replaceIn allLines old new = map (\line -> if line == old then new else line) allLines

-- | The problem with one fault each.
badProblems :: [(String, ByteString)]
badProblems =
  [ (name, ByteString.unlines edited)
  | (name, edited) <-
      [ ("1/1", replaced "F|0|0|0|-1|1" "F|0|0|0|-1|1/1")
      , ("row > column", replaced "F|0|0|1|0|1/2" "F|0|1|0|0|1/2")
      , ("a repeated entry", problemLines <> ["F|1|0|0|0|-1"])
      , ("entries that are not sorted"
        , take 11 problemLines <> [problemLines !! 12, problemLines !! 11] <> drop 13 problemLines)
      , ("a repeated sense", insertedAt 3 "sense|feasibility")
      , ("a repeated label", replaced "label|0|1|r" "label|0|1|1")
      , ("a missing label", filter (/= "label|1|0|s") problemLines)
      , ("a repeated name", replaced "free|1|y (a name)" "free|1|x")
      , ("another number of variables", replaced "nfree|2" "nfree|3")
      , ("an index out of range", replaced "F|1|0|0|0|-1" "F|1|0|1|0|-1")
      , ("a line P", problemLines <> ["P|1|0|0|0|1|1"])
      , ("a parameter", insertedAt 3 "param|t")
      , ("feasibility with a coefficient of the objective", insertedAt 6 "c|0|1")
      , ("feasibility with a constant of the objective", insertedAt 6 "c0|5")
      , ("an empty line", insertedAt 2 "")
      , ("-0", replaced "F|0|0|0|-1|1" "F|0|0|0|-1|-0")
      , ("1/-2", replaced "F|0|0|1|0|1/2" "F|0|0|1|0|1/-2")
      , ("2/4", replaced "F|0|0|1|0|1/2" "F|0|0|1|0|2/4")
      , ("+3", replaced "F|0|0|0|-1|1" "F|0|0|0|-1|+3")
      , ("the format line at the end", drop 1 problemLines <> take 1 problemLines)
      ] ]
  <> [ ("carriage returns", ByteString.concat [ line <> "\r\n" | line <- problemLines ])
     , ("no newline at the end", ByteString.init problemText) ]
  where insertedAt n line = take n problemLines <> [line] <> drop n problemLines

-- | For every number of bytes in a piece, and for both layouts: all entries at the end of the file,
-- or the entries of each block after its lines. On files that the reader in order refuses, the
-- other one gives up.
readersAgree :: Assertion
readersAgree = do
  assertBool "the layouts are the same" (byBlock /= problemText)
  sequence_
    [ fmap Right (parseInPieces size text) @?= Just (parseInOrder text)
    | text <- [problemText, byBlock], size <- [0 .. 60] ]
  sequence_
    [ parseInPieces size text @?= Nothing
    | allLines <- [problemLines, ByteString.lines byBlock]
    , bad <- ["F|0|1|0|0|1/2", "F|0|0|0|-1|1", "F|0|0|1|0|2/4"]
    , let text = ByteString.unlines (replaceIn allLines "F|0|0|1|0|1/2" bad)
    , size <- [0, 10, 40] ]
  where
    byBlock = ByteString.unlines
      ([ line | line <- problemLines, not (any (`ByteString.isPrefixOf` line) blockKeys) ]
        <> linesOf "0" <> linesOf "1")
    blockKeys = ["block|", "label|", "sym|", "F|"]
    linesOf b =
      [ line | line <- problemLines
      , any (`ByteString.isPrefixOf` line) [ key <> b <> "|" | key <- blockKeys ] ]

-- ------------------------------------------------------------ certificates

theProblem :: IO Problem
theProblem = either assertFailure (pure . (.problem)) (parseProblem problemText)

certificateReadBack :: Assertion
certificateReadBack = do
  problem <- theProblem
  let
    keptSubspace = Vector.fromList [sparseFromRows 2 1 [[1], [2]], sparseFromRows 1 1 [[1]]]
    setAside = Vector.fromList [MkSparseMatrix 2 0 IntMap.empty, MkSparseMatrix 1 0 IntMap.empty]
    kernels = Vector.fromList
      [ Just (MkKernel [0] (sparseFromRows 2 1 [[-1 / 2], [1]]))
      , Just (MkKernel [] (identityMatrix 1)) ]
  hash <- either (assertFailure . show) pure (faceHash problem keptSubspace setAside)
  let
    certificate = MkCertificate
      { problemHash = problem.hash
      , problemName = "toy.qsdp"
      , variableNames = problem.variableNames
      , provenance = [("tool", "test")]
      , start = Whole
      , steps = [Expose (IntMap.fromList [(0, 1), (1, -3 / 7)]) kernels]
      , keptSubspace = keptSubspace
      , setAside = setAside
      , faceHash = Just hash
      , setAsideHash = Nothing
      , outcome = noOutcome
          { bound = Just (MkBound (5 / 2) (Vector.fromList [[[1]], [[1]]]))
          , pointOnKept = Just (MkPoint 0 [("x", 1)]) }
      , end = Minimal (MkWitness 1 (Vector.fromList [[[2]], [[1 / 3]]]))
      }
    text = LazyByteString.toStrict (renderCertificate certificate)
  parseCertificate problem text @?= Right certificate
  LazyByteString.toStrict . renderCertificate <$> parseCertificate problem text @?= Right text

-- | Whether this certificate can be read. The line @problem@ gets the hash of the problem.
isRead :: [ByteString] -> Bool -> Assertion
isRead allLines expected = do
  problem <- theProblem
  let text = ByteString.unlines
        (replaceIn allLines "problem" ("problem|" <> problem.hash <> "|toy.qsdp"))
  case parseCertificate problem text of
    Left why -> assertBool why (not expected)
    Right _ -> assertBool "accepted" expected

goodCertificate :: [ByteString]
goodCertificate =
  [ "format|exact-fr-certificate|1", "problem", "scope|none", "start|whole"
  , "step|1|expose", "d|x|1", "kernel|0|2|1|0", "-1", "1", "kernel|1|same"
  , "support|0|2|1", "1", "2", "support|1|1|1", "1", "setaside|0|2|0", "setaside|1|1|0"
  , faceHashLine 'a', "kernelhash|none"
  , "point|support|0", "x|x|1", "x|y (a name)|2", "end|Unresolved|by hand" ]

faceHashLine :: Char -> ByteString
faceHashLine digit = "facehash|" <> ByteString.replicate 64 digit

badCertificates :: [(String, [ByteString])]
badCertificates =
  [ ("a variable twice in a point", changed "x|y (a name)|2" "x|x|2")
  , ("a hash in capitals", changed (faceHashLine 'a') (faceHashLine 'A'))
  , ("a short hash", changed "kernelhash|none" "kernelhash|abc")
  , ("NotReduced after a step", changed "end|Unresolved|by hand" "end|NotReduced")
  , ("a reason with a bar", changed "end|Unresolved|by hand" "end|Unresolved|by|hand")
  , ("a support of another size", concatMap
      (\line -> if line == "support|1|1|1" then ["support|1|2|1", "0"] else [line]) goodCertificate)
  , ("a set-aside part of another size", changed "setaside|0|2|0" "setaside|0|3|0")
  ]
  where changed = replaceIn goodCertificate
