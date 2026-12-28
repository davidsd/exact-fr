{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE OverloadedLists     #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | Each exact check is given input that is wrong in one way, and must refuse it. The reduction
-- itself seldom does so: its proposals are nearly always good, and a check that accepted
-- everything would go unnoticed.
module ExactCheckTests
  ( exactCheckTests
  ) where

import Control.Exception (try)
import Data.ByteString.Char8 (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Either (isLeft, isRight)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Matrix (restrictTo)
import System.File.OsPath qualified as File
import System.OsPath ((</>))
import TestTools (checks, withTemporaryFolder)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck
import Toy (problemOf)

import ExactFR
import ExactFR.Certify (projectDual)
import ExactFR.DirectionMatrix
  (IndependentVariables (..), commonKernels, defaultPrime, directionMatrix, independentVariables)
import ExactFR.Format.Certificate (parseCertificate, renderCertificate)
import ExactFR.Format.Problem (parseProblem, renderProblem)
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Outcome (acceptBound, checkOutcome, checkPoint)
import ExactFR.Path (toPath)
import ExactFR.Propagate (DirectionSpace (..), Propagation (..), propagate)
import ExactFR.Replay
  (ExposedStep (..), ReduceResult (..), Rejection (..), ReplayResult (..), StepReport (..), replay
  , tryExposingStep)
import ExactFR.Restrict (RestrictedBlock (..), RestrictedProblem (..), restrict)
import ExactFR.Sparse (sparseFromRows, identityMatrix)
import ExactFR.Types
import ExactFR.Verify (checkCertificate)
import ExactFR.Witness (checkWitness)

exactCheckTests :: TestTree
exactCheckTests = testGroup "the exact checks"
  [ checks "exposing directions" (pure exposingTests)
  , checks "corrected directions" (pure correctionTest)
  , checks "witnesses" (pure witnessTests)
  , checks "independent variables" (pure independenceTest)
  , checks "common kernels" (pure commonKernelTests)
  , checks "restriction" (pure restrictionTest)
  , checks "propagation" propagationTests
  , checks "allowed points" (pure pointTests)
  , checks "bounds" (pure boundTests)
  , checks "what certificates state" outcomeTests
  , checks "whole certificates" fixtureTests
  ]

-- | One block of size n without an objective.
oneBlock :: Int -> [Entry] -> [[Entry]] -> Problem
oneBlock n constant matrices = problemOf (length matrices) 0 []
  [("P", n, constant, numbered matrices)]

numbered :: [a] -> IntMap a
numbered = IntMap.fromList . zip [0 ..]

allRows :: Problem -> Subspace
allRows = Vector.map (identityMatrix . length . rowLabels) . problemBlocks

exposingTests :: Property
exposingTests = conjoin
  [ counterexample "positive semidefinite" $ case expose good [(0, 1)] of
      Right support -> support === [sparseFromRows 2 1 [[0], [1]]]
      Left why      -> counterexample why False
  , counterexample "c.d > 0" (refused good [(1, 1)] isIncrease)
  , counterexample "indefinite" (refused indefinite [(0, 1)] isIndefinite)
  , counterexample "nothing removed" (refused good [] isNothing) ]
  where
    -- the direction x_0 exposes the first row; x_1 has the coefficient 1
    good = problemOf 2 0 [(1, 1)] [("P", 2, [], [(0, [MkEntry 0 0 1]), (1, [MkEntry 1 1 1])])]
    -- the first block alone would accept the direction
    indefinite = problemOf 1 0 []
      [("P", 1, [], [(0, [MkEntry 0 0 1])]), ("Q", 2, [], [(0, [MkEntry 0 0 1, MkEntry 1 1 (-1)])])]
    expose problem d = either (Left . show) (Right . (.keptSubspace)) (exposed problem d)
    exposed problem = tryExposingStep problem (allRows problem)
    refused problem d expected = case exposed problem d of
      Left why -> counterexample (show why) (expected why)
      Right _  -> counterexample "accepted" False
    isIncrease why = case why of { ObjectiveIncreases _ -> True; _ -> False }
    isIndefinite why = case why of { NotSemidefiniteIn 1 _ -> True; _ -> False }
    isNothing why = case why of { NothingRemoved -> True; _ -> False }

-- | The direction x_0 - x_1 gives the indefinite matrix diag(1, -1), but the kernel stated with
-- it is that of the direction x_0. A replay finds x_0 from the kernel, and a kernel that belongs
-- to no direction is refused.
correctionTest :: Property
correctionTest = conjoin
  [ counterexample "corrected" $ conjoin
      [ replayed.taken.steps === [Expose [(0, 1)] [Just kernel]]
      , map (.corrected) replayed.reports === [True]
      , replayed.taken.keptSubspace === [sparseFromRows 2 1 [[0], [1]]] ]
  , counterexample "no such direction" $
      (length other.taken.steps, isJust other.stopped) === (0, True) ]
  where
    problem = oneBlock 2 [] [[MkEntry 0 0 1], [MkEntry 1 1 1]]
    kernel = MkKernel [0] (sparseFromRows 2 1 [[0], [1]])
    replayed = replay problem (allRows problem) [Expose [(0, 1), (1, -1)] [Just kernel]]
    other = replay problem (allRows problem)
      [Expose [(0, 1), (1, -1)] [Just (MkKernel [] (identityMatrix 2))]]

witnessTests :: Property
witnessTests = conjoin
  [ counterexample "good" (accepted (check trace2 [[1, 0], [0, 1]] 1))
  , counterexample "singular" (refused (check trace2 [[1, 1], [1, 1]] 1))
  , counterexample "indefinite" (refused (check trace2 [[3, 0], [0, -1]] 1))
  , counterexample "not symmetric" (refused (check trace2 [[1, 1 / 2], [0, 1]] 1))
  , counterexample "equality" (refused (check trace2 [[2, 0], [0, 1]] 1))
    -- all equalities hold, with y_0 < 0
  , counterexample "negative y_0" (refused (check negative [[1]] (-1)))
  , counterexample "y_0 = 1 without an objective" $ conjoin
      [ accepted (check feasibility [[1, 0], [0, 1]] 1)
      , refused (check feasibility [[1, 0], [0, 1]] 2) ] ]
  where
    trace2 = problemOf 1 0 [(0, 2)] [("P", 2, [], [(0, [MkEntry 0 0 1, MkEntry 1 1 1])])]
    negative = problemOf 1 0 [(0, -1)] [("P", 1, [], [(0, [MkEntry 0 0 1])])]
    feasibility = oneBlock 2 [] [[MkEntry 0 1 1]]
    check problem y y0 =
      let restricted = wholeRestriction problem
      in checkWitness problem restricted MkWitness { y0 = y0, matrices = [y] }
    accepted = either (`counterexample` False) (const (property True))
    refused result = property (isLeft result)

-- | F_1 = 1 and F_2 = 4 in one place are the same modulo 3, but F_2 has another entry 3
-- elsewhere: only modulo 3 is it a multiple of F_1.
independenceTest :: Property
independenceTest = fmap (\found -> (found.variables, found.prime, found.numCorrected))
  (independentVariables [3, 5] restricted []) === Right ([0, 1], 5, 1)
  where
    restricted = MkRestrictedProblem
      [MkRestrictedBlock 2 [] [(0, [MkEntry 0 0 1]), (1, [MkEntry 0 0 4, MkEntry 1 1 3])]]

commonKernelTests :: Property
commonKernelTests = conjoin
  [ counterexample "second row empty" $
      commonKernels [defaultPrime] (block [MkEntry 0 0 2])
        === Right [Just (MkCommonKernel (sparseFromRows 2 1 [[0], [1]]) [1])]
  , counterexample "F_0 has an entry there" $
      commonKernels [defaultPrime] (block [MkEntry 1 1 3]) === Right [Nothing]
    -- the entry vanishes modulo 3, not in rationals: modulo 3 nothing is decided
  , counterexample "F_0 has an entry there, modulo 3" $
      commonKernels [3, 5] (block [MkEntry 1 1 3]) === Right [Nothing]
  , counterexample "only the prime 3" (isLeft (commonKernels [3] (block [MkEntry 1 1 3])))
  , counterexample "a kernel that is too large modulo 3" $
      commonKernels [3, 5] (MkRestrictedProblem [MkRestrictedBlock 2 [MkEntry 0 0 3] []])
        === Right [Just (MkCommonKernel (sparseFromRows 2 1 [[0], [1]]) [1])]
    -- with 0 in place of 1/3 the matrix would have full rank
  , counterexample "a denominator 3" $
      commonKernels [3, 5] (MkRestrictedProblem
        [MkRestrictedBlock 2 [MkEntry 0 0 (1 / 3), MkEntry 0 1 1, MkEntry 1 1 3] []])
        === Right [Just (MkCommonKernel (sparseFromRows 2 1 [[-3], [1]]) [1])] ]
  where
    block constant = MkRestrictedProblem [MkRestrictedBlock 2 constant [(0, [MkEntry 0 0 1])]]

-- | A line of the MANIFEST of the certificates that exact-fr-check is tested with, and its files.
data Fixture = MkFixture
  { name            :: String
  , expectedCode    :: ByteString
    -- | The letters of the claims that must fail.
  , mustFail        :: ByteString
  , problemText     :: ByteString
  , certificateText :: ByteString
  }

readFixtures :: IO [Fixture]
readFixtures = do
  manifest <- ByteString.lines <$> File.readFile' (folder </> toPath "MANIFEST")
  sequence
    [ MkFixture (ByteString.unpack name) code failing <$> readIn problem <*> readIn certificate
    | name : problem : certificate : code : failing : _ <- map (ByteString.split '|') manifest ]
  where
    folder = toPath "../test-fixtures/certificates"
    readIn file = File.readFile' (folder </> toPath (ByteString.unpack file))

-- | What the files say, if the library's reader accepts both. It refuses those about a value of a
-- parameter.
parsed :: Fixture -> Maybe (ProblemFile, Certificate)
parsed fixture = either (const Nothing) Just $ do
  file <- parseProblem fixture.problemText
  (,) file <$> parseCertificate file.problem fixture.certificateText

-- | 'checkCertificate' accepts a certificate exactly if exact-fr-check does. The files are also
-- written again, byte for byte the same but for the word minimise, except for a problem file of
-- version 0.
fixtureTests :: IO Property
fixtureTests = do
  fixtures <- readFixtures
  let
    judged =
      [ counterexample (fixture.name <> either (": " <>) (const "") answer) $
          isRight answer === (fixture.expectedCode == "0")
      | fixture <- fixtures, Just (file, certificate) <- [parsed fixture]
      , let answer = checkCertificate file.problem certificate ]
    writtenAgain =
      [ counterexample (fixture.name <> ", written again") $ conjoin
          [ LazyByteString.toStrict (renderProblem file) === withMinimize fixture.problemText
          , LazyByteString.toStrict (renderCertificate certificate) === fixture.certificateText ]
      | fixture <- fixtures, "format|" `ByteString.isPrefixOf` fixture.problemText
      , Just (file, certificate) <- [parsed fixture] ]
    withMinimize = ByteString.unlines . map newWord . ByteString.lines
    newWord line = if line == "sense|minimise" then "sense|minimize" else line
  pure $ conjoin $
    [ counterexample "certificates read" (length judged >= 45)
    , counterexample "files written again" (length writtenAgain >= 45) ]
    <> judged <> writtenAgain

-- | 'checkOutcome' refuses the bounds, points and proofs that are listed as false in the MANIFEST,
-- and no others. Then the same with one value changed.
outcomeTests :: IO Property
outcomeTests = do
  fixtures <- readFixtures
  let
    readable =
      [ (fixture.name, ByteString.any (`ByteString.elem` "CNDE") fixture.mustFail, file.problem
        , certificate)
      | fixture <- fixtures, fixture.expectedCode /= "2"
        -- where A fails, the rows can be others than those that exact-fr-check computes
      , ByteString.notElem 'A' fixture.mustFail
      , Just (file, certificate) <- [parsed fixture] ]
    isRefused problem certificate = isLeft $ do
      restricted <- orMessage (restrict problem certificate.keptSubspace)
      checkOutcome problem restricted certificate.outcome
    movedPoints =
      [ counterexample (name <> ", another value")
          (isRefused problem certificate { outcome = outcome })
      | (name, False, problem, certificate) <- readable
      , Just stated <- [certificate.outcome.pointOnKept]
      , let other = Just (MkPoint { value = stated.value + 1, coordinates = stated.coordinates })
      , outcome <-
          [certificate.outcome { pointOnKept = other }, certificate.outcome { point = other }] ]
    numFalse = length [ () | (_, True, _, _) <- readable ]
    -- F_0 = 1 and no variable: Y = 1 satisfies all equations, but <F_0, Y> = 1 excludes nothing
    one = (oneBlock 1 [MkEntry 0 0 1] []) { sense = Feasibility }
    excludesNothing outcome = isLeft (checkOutcome one (wholeRestriction one) outcome)
  pure $ conjoin $
    [ counterexample "claims in the files" (numFalse >= 7 && not (null movedPoints))
    , counterexample "a bound that is not positive" $
        excludesNothing noOutcome { bound = Just (MkBound (-1) [[[1]]]) }
    , counterexample "<F_0, Y> > 0" (excludesNothing noOutcome { infeasible = Just [[[1]]] }) ]
    <> [ counterexample name (isRefused problem certificate === isFalse)
       | (name, isFalse, problem, certificate) <- readable ]
    <> map property movedPoints

-- | W^T F W for supports that select rows, in order or not, and for a general one.
restrictionTest :: Property
restrictionTest = conjoin
  [ counterexample (show w) $ case restrict problem [w] of
      Left e           -> counterexample (show e) False
      Right restricted -> conjoin
        [ Map.fromList [ ((i, j), v) | MkEntry i j v <- entries ] === restrictTo w matrix
        | block <- Vector.toList restricted.blocks
        , (entries, matrix) <- [(block.constantMatrix, constant)
                               , (IntMap.findWithDefault [] 0 block.variableMatrices, term)] ]
  | w <- supports ]
  where
    constant = [MkEntry 0 0 1, MkEntry 0 1 2, MkEntry 1 2 3, MkEntry 2 2 4]
    term = [MkEntry 0 2 5, MkEntry 1 1 6]
    problem = oneBlock 3 constant [term]
    supports =
      [ sparseFromRows 3 2 [[1, 0], [0, 0], [0, 1]], sparseFromRows 3 2 [[0, 1], [0, 0], [1, 0]]
      , sparseFromRows 3 3 [[0, 1, 0], [0, 0, 1], [1, 0, 0]]
      , sparseFromRows 3 2 [[1, 0], [2, 1], [0, -1]] ]

-- | The linear program proposes diagonal entries whose combination with positive weights is
-- zero. These answers propose both entries, with the weights 1 and 1.
propagationTests :: IO Property
propagationTests = withTemporaryFolder "exact-fr-propagate" $ \folder -> do
  let
    run name script second = do
      let restricted = wholeRestriction (oneBlock 2 [] [[MkEntry 0 0 1, MkEntry 1 1 second]])
          highs = (command (toPath "sh")) { arguments = map toPath ["-c", script, "sh"] }
          matrix = directionMatrix restricted [] onlyVariable
      result <- try (propagate highs (folder </> toPath name) matrix)
      pure (summary <$> (result :: Either ReductionFailure (Either String Propagation)))
    summary = fmap (\found -> (found.space.dimension, found.withoutOptimum))
    onlyVariable = MkIndependentVariables
      { variables = [0], prime = defaultPrime, numCorrected = 0, combinations = [] }
    answer status = "printf 'Model status\\n" <> status
      <> "\\n# Columns 4\\nz0 1\\nz1 1\\nw0 1\\nw1 1\\n# Rows 0\\n' > lp.sol"
    logged name = (folder </> toPath name </> toPath "lp.out")
  cancels <- run "cancels" (answer "Optimal") (-1)
  adds <- run "adds" (answer "Optimal") 1
  noOptimum <- run "no-optimum" (answer "Time limit reached") (-1)
  -- in the folder that has the solution of the first program
  silent <- run "cancels" "true" (-1)
  failing <- run "failing" (answer "Optimal" <> "; exit 3") (-1)
  let absent = command (toPath "exact-fr-no-such-solver")
      whole = wholeRestriction (oneBlock 2 [] [[MkEntry 0 0 1, MkEntry 1 1 1]])
      -- [[0, d_0], [d_0, d_1]]
      withZero = wholeRestriction (oneBlock 2 [] [[MkEntry 0 1 1], [MkEntry 1 1 1]])
      bothVariables = onlyVariable { variables = [0, 1] }
  zeroRow <- propagate (command (toPath "sh"))
    { arguments = map toPath ["-c", answer "Time limit reached", "sh"] }
    (folder </> toPath "zero-row") (directionMatrix withZero [] bothVariables)
  notThere <- try $
    propagate absent (folder </> toPath "not-there") (directionMatrix whole [] onlyVariable)
  pure $ conjoin
    [ counterexample "no HiGHS" $ (() <$ notThere) === Left (HighsFailed
        "could not be started: is exact-fr-no-such-solver installed and on the PATH?"
          (logged "not-there"))
    , counterexample "a zero on the diagonal makes its row vanish"
      (summary zeroRow === Right (1, True))
    , counterexample "x - x = 0 leaves no direction" (cancels === Right (Right (0, False)))
    , counterexample "x + x = 0 is false for x > 0" (adds === Right (Right (1, False)))
    , counterexample "no optimum, nothing concluded" (noOptimum === Right (Right (1, True)))
    , counterexample "no solution, only an old one"
      (silent === Left (HighsFailed "wrote no solution" (logged "cancels")))
    , counterexample "a failure after the solution"
      (failing === Left (HighsFailed "failed with exit code 3" (logged "failing"))) ]

pointTests :: Property
pointTests = conjoin
  [ counterexample "definite" (accept 1 === Right ())
  , counterexample "singular" (property (isLeft (accept 0)))
  , counterexample "indefinite" (property (isLeft (accept (-1)))) ]
  where
    -- [[1, 1], [1, 1 + x]]
    problem = oneBlock 2 [MkEntry 0 0 1, MkEntry 0 1 1, MkEntry 1 1 1] [[MkEntry 1 1 1]]
    accept x = checkPoint (wholeRestriction problem) [(0, x)]

boundTests :: Property
boundTests = conjoin
  [ counterexample "bound" (accept (-1) y === Right 2)
  , counterexample "<F_0, Y> > 0" (property (isLeft (accept 1 y)))
  , counterexample "<F_0, Y> = 0" (property (isLeft (accept 0 y)))
  , counterexample "<F_1, Y> /= 0" (property (isLeft (accept (-1) [[[2, 0], [0, 1]]])))
  , counterexample "projected, both variables" (property (not (isLeft (project [0, 1]))))
    -- <F_2, Y> = 1 stays unnoticed by the equalities that are solved
  , counterexample "projected, one variable left out" (property (isLeft (project [0]))) ]
  where
    y = [[[1, 0], [0, 1]]] :: Vector [[Rational]]
    excluded f = withoutObjective $ oneBlock 2 [MkEntry 0 0 f, MkEntry 1 1 f]
      [[MkEntry 0 0 1, MkEntry 1 1 (-1)], [MkEntry 0 1 1]]
    withoutObjective problem = problem { sense = Feasibility }
    accept f = fmap (.value) . acceptBound (excluded f) (wholeRestriction (excluded f))
    project variables = projectDual (excluded (-1)) (wholeRestriction (excluded (-1)))
      MkIndependentVariables
        { variables = variables, prime = defaultPrime, numCorrected = 0, combinations = [] }
      [[[1, 1 / 2], [1 / 2, 1]]]

wholeRestriction :: Problem -> RestrictedProblem
wholeRestriction problem = either (error . show) id (restrict problem (allRows problem))
