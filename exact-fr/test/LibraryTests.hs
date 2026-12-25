{-# LANGUAGE OverloadedLists     #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | 'reduce' from beginning to end on the problems of "Toy". The solvers are stand-ins, which
-- copy the answers that the real solvers once gave ("test/record-answers.sh").
module LibraryTests
  ( libraryTests
  ) where

import Control.Exception (ErrorCall (..), displayException, throwIO, try)
import Control.Monad (when)
import Data.ByteString.Char8 qualified as ByteString
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Vector qualified as Vector
import Matrix
import StopTests (stopTests)
import System.Directory.OsPath (doesFileExist, makeAbsolute)
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))
import TestTools (checks, withTemporaryFolder)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck hiding (again)
import Toy (commonKernel, noDualSolution, twoSteps)

import ExactFR
import ExactFR.DirectionMatrix (IndependentVariables (..), independentVariables, primes)
import ExactFR.Format.Certificate (parseCertificateAlone)
import ExactFR.Path (toPath)
import ExactFR.Restrict (RestrictedBlock (..), RestrictedProblem (..))
import ExactFR.Sparse (sparseFromRows)
import ExactFR.Types (Certificate (..))

libraryTests :: TestTree
libraryTests = testGroup "the library"
  [ checks "reductions with recorded answers of the solvers" recordedReductions
  , checks "an interrupted reduction stops its solver" $
      stopTests . recordedSolvers =<< makeAbsolute (toPath "../test-fixtures/library/two-steps")
  , testProperty "dependent matrices as combinations of the chosen ones" combinationsHold
  ]

recordedReductions :: IO Property
recordedReductions = do
  answers <- makeAbsolute (toPath "../test-fixtures/library")
  let good = recordedSolvers (answers </> toPath "two-steps")
      noDual = recordedSolvers (answers </> toPath "no-dual-solution")
      kernel = recordedSolvers (answers </> toPath "common-kernel")
  withTemporaryFolder "exact-fr-library" $ \root -> do
    let run solvers name = reduce solvers (const (pure ())) (root </> toPath name)
    whole <- run good "whole" twoSteps
    readBack <- run brokenSolvers "whole" twoSteps
    edited <- editedCertificate (root </> toPath "whole")
    afresh <- run good "whole" twoSteps
    infeasible <- run noDual "infeasible" noDualSolution
    withKernel <- run kernel "kernel" commonKernel
    recorded <- conjoin <$> sequence
      [ sameAsRecorded (answers </> toPath name) (root </> toPath folder)
      | (name, folder) <-
          [("two-steps", "whole"), ("no-dual-solution", "infeasible")
          , ("common-kernel", "kernel")] ]
    alone <- readAlone (answers </> toPath "two-steps") whole
    unsolved <- run good { sdpb = lostPositivity } "unsolved" twoSteps
    broken <- brokenSdpb good root
    withoutSdpb <- try (run good { sdpb = missing } "without-sdpb" twoSteps)
    interrupted <- interruptedRun good (root </> toPath "interrupted")
    replaced <- run good "infeasible" twoSteps
    setAside <- doesFileExist (root </> toPath "infeasible" </> toPath "certificate.qcert.other")
    setAsideCut <-
      doesFileExist (root </> toPath "infeasible" </> toPath "certificate.qcert.unreadable")
    busy <- busyFolder good (root </> toPath "busy")
    pure $ conjoin
      [ counterexample "result" (isReduced whole checkReduction)
      , counterexample "read back" (sameChain readBack whole)
      , counterexample "an edited certificate" (conjoin [edited, sameChain afresh whole])
      , counterexample "infeasible" $ case infeasible of
          DualInfeasible certificate -> length certificate.steps === 1
          other                      -> unexpected other
      , counterexample "common kernel" $ isReduced withKernel $ \reduction -> conjoin
          [ reduction.setAsideSubspace === [sparseFromRows 2 1 [[0], [1]]]
          , reduction.keptSubspace === [sparseFromRows 2 1 [[1], [0]]] ]
      , counterexample "the certificates that exact-fr-check accepts" recorded
      , counterexample "a certificate without its problem" alone
      , counterexample "unsolved" $ case unsolved of
          Unresolved why certificate ->
            property (not (Text.null why)) .&&. certificate.steps === []
          other                      -> unexpected other
      , counterexample "an SDPB that does not work" broken
      , counterexample "without SDPB" $ case withoutSdpb of
          Left (SdpbNotStarted why _) -> property (not (Text.null why))
          Left failure -> counterexample (displayException failure) False
          Right other -> unexpected other
      , counterexample "interrupted" (either property (`sameChain` whole) interrupted)
      , counterexample "in the folder of another problem" $
          conjoin [ sameChain replaced whole, setAside .||. setAsideCut ]
      , counterexample "folder in use" busy ]

-- | Set one entry 1 of the kept rows to 0 in the certificate of the folder. The file can still
-- be read, but it does not say the truth.
editedCertificate :: OsPath -> IO Property
editedCertificate folder = do
  (before, after) <- break ("support|" `ByteString.isPrefixOf`) . ByteString.lines
    <$> File.readFile' file
  let (untouched, entry) = break ("1" `elem`) (map ByteString.words after)
      changed = case entry of
        row : rest -> replaceFirst "1" "0" row : rest
        []         -> []
  File.writeFile' file $
    ByteString.unlines (before <> map ByteString.unwords (untouched <> changed))
  pure (counterexample "nothing to edit" (not (null entry)))
  where
    file = folder </> toPath "certificate.qcert"
    replaceFirst old new row = case break (== old) row of
      (front, _ : back) -> front <> [new] <> back
      (front, [])       -> front

-- | The certificate in the folder is the recorded one, apart from its provenance.
sameAsRecorded :: OsPath -> OsPath -> IO Property
sameAsRecorded recorded folder = do
  expected <- File.readFile' (recorded </> toPath "certificate.qcert")
  written <- File.readFile' (folder </> toPath "certificate.qcert")
  pure (filter (not . ByteString.isPrefixOf "provenance|") (ByteString.lines written)
    === ByteString.lines expected)

-- | What a certificate says can be read without its problem, but only from a whole file: its last
-- line is not enough.
readAlone :: OsPath -> ReductionResult -> IO Property
readAlone recorded result = do
  text <- ByteString.lines <$> File.readFile' (recorded </> toPath "certificate.qcert")
  let alone = parseCertificateAlone . ByteString.unlines
      withoutWitness = takeWhile (/= "witness|1") text <> ["end|Minimal"]
  pure $ isReduced result $ \reduction -> conjoin
    [ fmap (\c -> (c.end, c.keptSubspace, c.problemHash)) (alone text)
        === Right (reduction.certificate.end, reduction.certificate.keptSubspace
                  , reduction.certificate.problemHash)
    , counterexample "without the witness" (isLeft (alone withoutWitness))
    , counterexample "cut short" (isLeft (alone (init text))) ]

-- | Stop during the second step, then go on with solvers that have no answers for the first
-- one.
interruptedRun :: Solvers -> OsPath -> IO (Either Bool ReductionResult)
interruptedRun solvers folder = do
  first <- try (reduce solvers stopAtStep2 folder twoSteps)
  case first of
    Right _              -> pure (Left False)
    Left (ErrorCall _) -> do
      let later = MkSolvers { highs = notInStep1 solvers.highs, sdpb = notInStep1 solvers.sdpb }
      seen <- newIORef []
      result <- reduce later (\l -> modifyIORef' seen (l :)) folder twoSteps
      logged <- readIORef seen
      pure (if "continuing after step 1" `elem` logged then Right result else Left False)
  where
    stopAtStep2 l = when ("step 2:" `Text.isPrefixOf` l) (throwIO (ErrorCall "stopped by the test"))
    notInStep1 = shell "case $PWD in */step1*) exit 1;; esac; exec \"$0\" \"$@\""

-- | An SDPB that does not work ends the reduction with an exception that has its last words and the
-- path of its log. It must not look like a result.
brokenSdpb :: Solvers -> OsPath -> IO Property
brokenSdpb solvers root = do
  File.writeFile' notExecutable "#!/bin/sh\n"
  conjoin <$> traverse failsWith
    [ ("launcher", says "mpirun could not find the executable" "exit 66"
      , "mpirun could not find the executable")
    , ("not-executable", command notExecutable, "ermission denied")
    , ("no-sdpa", says "x caught error message:\nUnsupported input: aux.dat-s" "exit 1"
      , "Unsupported input: aux.dat-s")
    , ("silent", command (toPath "false"), "ExitFailure 1") ]
  where
    notExecutable = root </> toPath "sdpb-without-permission"
    failsWith (name, sdpb, words') = do
      let folder = root </> toPath name
      result <- try (reduce solvers { sdpb = sdpb } (const (pure ())) folder twoSteps)
      fmap (counterexample name) $ case result of
        Left (SdpbFailed why logFile) -> do
          logged <- doesFileExist logFile
          pure (counterexample (Text.unpack why) (words' `Text.isInfixOf` why) .&&. logged)
        Left failure -> pure (counterexample (displayException failure) False)
        Right other -> pure (unexpected other)

-- | A second call on the same folder while the first is running.
busyFolder :: Solvers -> OsPath -> IO Property
busyFolder solvers folder = do
  refusals <- newIORef []
  let again _ = do
        second <- try (reduce solvers (const (pure ())) folder twoSteps)
        modifyIORef' refusals (either (\(inUse :: FolderInUse) -> inUse.folder == folder)
          (const False) second :)
  _ <- reduce solvers again folder twoSteps
  seen <- readIORef refusals
  pure (conjoin [ property (not (null seen)), property (and seen) ])

-- | The same steps, support and witness.
sameChain :: ReductionResult -> ReductionResult -> Property
sameChain a b = isReduced a $ \x -> isReduced b $ \y ->
  let chain r = ( r.certificate.steps, r.certificate.keptSubspace, r.certificate.setAside
                , r.certificate.faceHash
                , r.certificate.end )
  in conjoin
    [ chain x === chain y, x.reducedProblem === y.reducedProblem, x.keptSubspace === y.keptSubspace
    , x.eliminatedVariables === y.eliminatedVariables ]

isReduced :: ReductionResult -> (Reduction -> Property) -> Property
isReduced (Reduced reduction) check = check reduction
isReduced other _                   = unexpected other

unexpected :: ReductionResult -> Property
unexpected result = counterexample description False
  where
    description = case result of
      Reduced _        -> "reduced"
      DualInfeasible _ -> "dual infeasible"
      Unresolved why _ -> "unresolved: " <> Text.unpack why

-- | The reduction of 'twoSteps' is the one that its description says, and the reduced problem
-- is W^T F W, computed here from the definition.
checkReduction :: Reduction -> Property
checkReduction reduction = conjoin
  [ counterexample "set aside" $
      map (.numColumns) (Vector.toList reduction.setAsideSubspace) === [0, 0, 0]
  , counterexample "steps" (length reduction.certificate.steps === 2)
  , counterexample "eliminated" $ reduction.eliminatedVariables
      === [(0, []), (1, []), (3, [(2, 2)]), (4, []), (6, [(2, 1), (5, 1)]), (7, [])]
  , counterexample "names" (variableNames reduced === ["x2", "x5"])
  , counterexample "objective" $
      (objectiveConstant reduced, objectiveCoefficients reduced) === (3, [(0, 1), (1, 1)])
  , counterexample "blocks" $
      map (\b -> (blockName b, rowLabels b)) (Vector.toList (problemBlocks reduced))
      === [("A", ["1"]), ("B", ["1", "2"])]
  , counterexample "matrices" $
      map (IntMap.map asMatrix . matricesOf) (Vector.toList (problemBlocks reduced))
      === [ IntMap.fromList [ (new, m) | (new, old) <- [(-1, -1), (0, 2), (1, 5)]
                            , Just m <- [IntMap.lookup old block]
                                       , new < 0 || not (Map.null m) ]
          | (block, w) <- zip restricted (Vector.toList reduction.keptSubspace), w.numColumns > 0 ]
  , counterexample "combinations" $ conjoin
      [ counterexample (show k) $ [ matrixOf k block | block <- restricted ]
          === [ combine [ (a, matrixOf j block) | (j, a) <- IntMap.toList combination ]
              | block <- restricted ]
      | (k, combination) <- IntMap.toList reduction.eliminatedVariables ]
  ]
  where
    reduced = reduction.reducedProblem
    restricted = zipWith (\block w -> IntMap.map (restrictTo w) (matricesOf block))
      (Vector.toList (problemBlocks twoSteps)) (Vector.toList reduction.keptSubspace)
    matrixOf k block = IntMap.findWithDefault Map.empty k block

-- | Solvers that copy the answers in this folder. The linear programs of a step are told apart
-- by their hashes.
recordedSolvers :: OsPath -> Solvers
recordedSolvers answers = MkSolvers
  { highs = recorded
    "cp \"$ANSWERS/$(basename \"$PWD\")/lp-$(sha256sum lp.lp | cut -c1-16).sol\" lp.sol"
  , sdpb = recorded
    "cp -r \"$ANSWERS/$(basename \"$(dirname \"$PWD\")\")/$(basename \"$PWD\")/sdpb-out\" ."
  }
  where
    recorded script = MkCommand
      { executable = toPath "sh"
      , arguments = map toPath ["-c", script, "solver"]
      , environmentVariables = [(toPath "ANSWERS", answers)]
      }

-- | Neither solver starts.
brokenSolvers :: Solvers
brokenSolvers = MkSolvers { highs = missing, sdpb = missing }

-- | An SDPB that fails for a numerical reason, and says so.
lostPositivity :: Command
lostPositivity = says "x caught error message:\nThe matrix is not positive definite" "exit 1"

-- | A program that prints these lines and then does this.
says :: String -> String -> Command
says output after = (command (toPath "sh"))
  { arguments = map toPath ["-c", "echo \"$0\"; " <> after, output] }

missing :: Command
missing = command (toPath "exact-fr-no-such-solver")

-- | Run a command from a shell script, which has it as @$0@ and its arguments as @$\@@.
shell :: String -> Command -> Command
shell script inner = inner
  { executable = toPath "sh"
  , arguments = [toPath "-c", toPath script, inner.executable] <> inner.arguments }

-- | Matrices and coefficients of which some are combinations of others, and some zero.
newtype Dependent = MkDependent (IntMap Matrix, IntMap Rational)
  deriving stock Show

instance Arbitrary Dependent where
  arbitrary = do
    independentOnes <- vectorOf 3 generator
    others <- listOf (vectorOf 3 small >>= \as -> pure (combined as independentOnes))
    zeros <- choose (0, 2)
    shuffled <- shuffle (independentOnes <> others <> replicate zeros (Map.empty, 0))
    pure (MkDependent ( IntMap.fromList (zip [0 ..] (map fst shuffled))
                      , IntMap.filter (/= 0) (IntMap.fromList (zip [0 ..] (map snd shuffled))) ))
    where
      generator = (,) . Map.filter (/= 0) . Map.fromList
        <$> traverse (\p -> (,) p <$> small) [ (i, j) | i <- [0 .. 2], j <- [i .. 2] ] <*> small
      small = elements [0, 0, 1, -1, 2, 1 / 3]
      combined as ones = (combine (zip as (map fst ones)), sum (zipWith (*) as (map snd ones)))

-- | Every matrix that is not chosen is the combination that 'independentVariables' gives, and
-- so is its coefficient; the chosen ones are at most as many as they can be.
combinationsHold :: Dependent -> Property
combinationsHold (MkDependent (matrices, coefficients)) =
  case independentVariables primes (MkRestrictedProblem [block]) coefficients of
    Left e -> counterexample e False
    Right MkIndependentVariables { variables = chosen, combinations = dependent } -> conjoin
      [ counterexample "all variables" $
          [ k | k <- IntMap.keys matrices, k `elem` chosen || IntMap.member k dependent ]
            === nonzero
      , property (length chosen <= 3)
      , conjoin
          [ counterexample (show k) $ conjoin
              [ property (all (`elem` chosen) (IntMap.keys combination))
              , combine [ (a, matrixAt j) | (j, a) <- IntMap.toList combination ] === matrixAt k
              , sum [ a * coefficientAt j | (j, a) <- IntMap.toList combination ]
                === coefficientAt k ]
          | (k, combination) <- IntMap.toList dependent ] ]
  where
    block = MkRestrictedBlock
      { size = 3, constantMatrix = []
      , variableMatrices = IntMap.filter (not . null) (IntMap.map entriesOf matrices) }
    entriesOf m = [ MkEntry i j v | ((i, j), v) <- Map.toList m ]
    nonzero = [ k | k <- IntMap.keys matrices, not (Map.null (matrixAt k)) || coefficientAt k /= 0 ]
    matrixAt k = IntMap.findWithDefault Map.empty k matrices
    coefficientAt k = IntMap.findWithDefault 0 k coefficients
