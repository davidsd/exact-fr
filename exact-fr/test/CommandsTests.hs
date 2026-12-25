{-# LANGUAGE OverloadedLists     #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | The commands of the program on small files: the exit code, and what the certificate that they
-- write says. No solver runs here.
module CommandsTests
  ( commandsTests
  , runProgram
  ) where

import Commands (run)
import Control.Exception (catch, displayException, fromException)
import Data.ByteString.Char8 (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.Either (isRight)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import Options (readOptions)
import System.Directory.OsPath (createDirectoryIfMissing, doesFileExist, getCurrentDirectory)
import System.Environment (getExecutablePath, withArgs)
import System.Exit (ExitCode (..), exitWith)
import System.File.OsPath qualified as File
import System.IO (hPutStrLn, stderr)
import System.OsPath (OsPath, (</>))
import TestTools (checks, withTemporaryFolder)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck hiding (again, vector)
import Toy (noDualSolution, problemOf, writeToyProblem)

import ExactFR.Canonical (faceHash, spanHash)
import ExactFR.Checkpoint (withLockedFolder)
import ExactFR.Format.Certificate (readCertificateFile, writeCertificateFile)
import ExactFR.Format.Problem (readProblemFile)
import ExactFR.OtherProblems
  (CompletedDirection (MkCompletedDirection), OtherReduction (MkOtherReduction), takeStepsOfOthers)
import ExactFR.Path (pathString, toPath)
import ExactFR.Reduce qualified as Reduce (ReduceResult (..))
import ExactFR.Replay (Rejection (..), ReplayResult (stopped), replay)
import ExactFR.Sparse (identityMatrix, sparseFromRows)
import ExactFR.Spawn (command, runLogged)
import ExactFR.Types
import ExactFR.Verify (checkCertificate)

commandsTests :: TestTree
commandsTests = testGroup "the commands"
  [ checks name (withTemporaryFolder "exact-fr-commands" test)
  | (name, test) <-
      [ ("a parameter", parameterTests)
      , ("a reduction that is not finished", notFinishedTest)
      , ("the end after a replay", replayedEndTests)
      , ("a common kernel after a replay", replayedKernelTests)
      , ("a replay on its own problem", replayedStatementTests)
      , ("status", statusTests)
      , ("solver-error", solverErrorTests)
      , ("prove-minimal", proveMinimalTests)
      , ("certify", certifyTests)
      , ("another quotient step", quotientTests)
      , ("the objective of solver-file", objectiveTests)
      , ("steps of another problem", stepsOfTests)
      , ("a start with dependent columns", startTest)
      , ("a work folder in use", lockedFolderTest)
      ] ]

-- | What the suite does when it is started again as the program. An exception that is no exit code
-- gets one that the program never has.
runProgram :: [String] -> IO ()
runProgram arguments = withArgs arguments (readOptions >>= run) `catch` \failure ->
  case fromException failure of
    Just code -> exitWith code
    Nothing -> do
      hPutStrLn stderr (displayException failure)
      exitWith (ExitFailure 99)

-- | Run the program with these arguments.
program :: [String] -> IO ExitCode
program arguments = fst <$> programWithOutput arguments

-- | The exit code of the program, and the lines that it printed.
programWithOutput :: [String] -> IO (ExitCode, [String])
programWithOutput arguments = withTemporaryFolder "exact-fr-program" $ \folder -> do
  suite <- toPath <$> getExecutablePath
  here <- getCurrentDirectory
  let logFile = folder </> toPath "log"
  code <- runLogged here (command suite) (map toPath ("program" : arguments)) logFile
  (,) code . lines . ByteString.unpack <$> File.readFile' logFile

fixture :: String -> OsPath
fixture name = toPath "../test-fixtures/certificates" </> toPath name

-- | "toy-point.qsdp" depends on t: its first block is [[x, 0], [0, t - 2]], and its second one
-- [t - x]. The certificate is about t = 2. Every command refuses both.
parameterTests :: OsPath -> IO Property
parameterTests folder = do
  let
    new = pathString . (folder </>) . toPath
    given = pathString . fixture
    refused arguments = counterexample (unwords arguments) . (=== ExitFailure 2)
      <$> program arguments
    point = given "toy-point.qsdp"
    excluded = given "toy-excluded.qsdp"
    withoutScope = new "without-scope.qcert"
    withScope = new "with-scope.qcert"
  certificateText <- File.readFile' (fixture "toy-point.qcert")
  otherText <- File.readFile' (fixture "toy-excluded.qcert")
  File.writeFile' (toPath withoutScope) (replaceLine "scope|point|2" "scope|none" certificateText)
  File.writeFile' (toPath withScope) (replaceLine "scope|none" "scope|point|2" otherText)
  commands <- traverse refused
    [ ["convert-problem", point, new "out.qcert"]
    , ["face-hash", point, withoutScope]
    , ["reduce", point, new "out.qcert"]
    , ["replay", point, given "toy-point.qcert", new "out.qcert"]
    , ["replay", point, withoutScope, new "out.qcert"]
    , ["replay", excluded, withScope, new "out.qcert"]
    , ["certify", point, withoutScope, new "out.qcert"]
    , ["prove-minimal", point, withoutScope, new "out.qcert", "--dual", pathString folder]
    , ["solver-file", point, withoutScope, new "out.dat-s"] ]
  somethingWritten <- doesFileExist (toPath (new "out.qcert"))
  statuses <- traverse program ([["status", given "toy-point.qcert"]
                                , ["status", withoutScope, point]
                                , ["status", withScope]] :: [[String]])
  pure $ conjoin (commands <>
    [ counterexample "something was written" (not somethingWritten)
    , counterexample "status" (statuses === [ExitFailure 1, ExitFailure 1, ExitFailure 1]) ])

-- | Whether the dual has a solution depends on c, so the end @DualInfeasible@ is not carried to a
-- problem with another c without asking.
replayedEndTests :: OsPath -> IO Property
replayedEndTests folder = do
  let
    -- the certificate of "minimize -x, x >= 0", whose only step has c.d = -1
    certificate end = written (folder </> toPath "no-dual") noDualSolution unfinished
      { steps = [Expose (IntMap.singleton 0 1) [Just (MkKernel [0] nothingLeft)]]
      , keptSubspace = [nothingLeft]
      , setAside = [nothingLeft], end = end }
    nothingLeft = MkSparseMatrix 1 0 IntMap.empty
    replayed problem given = do
      let out = folder </> toPath "replayed.qcert"
      code <- program ["replay", pathString problem, pathString given, pathString out]
      withoutOut <- program ["replay", pathString problem, pathString given]
      p <- loadProblem problem
      c <- either fail pure =<< readCertificateFile p out
      pure (code, withoutOut, c.end)
    saysUnresolved = \case { Unresolved _ -> True; _ -> False }
  (own, ownCertificate) <- certificate DualInfeasible
  onOwn <- replayed own ownCertificate
  -- minimize 0 with x >= 0: the dual has the solution Y = 0
  let other = folder </> toPath "feasible.qsdp"
  _ <- writeToyProblem other (problemOf 1 0 [] [("P", 1, [], [(0, [MkEntry 0 0 1])])])
  onOther <- replayed other ownCertificate
  -- the same steps, but the end says less than they show; and more than they show
  (_, unresolved) <- certificate (Unresolved "by hand")
  onOwnUnresolved <- replayed own unresolved
  otherProblem <- loadProblem other
  c <- either fail pure =<< readCertificateFile otherProblem ownCertificate
  let claimsTooMuch = folder </> toPath "claims-too-much.qcert"
  writeCertificateFile claimsTooMuch c { problemHash = otherProblem.hash, end = DualInfeasible }
  tooMuch <- replayed other claimsTooMuch
  pure $ conjoin
    [ counterexample "its own problem" (onOwn === (ExitSuccess, ExitSuccess, DualInfeasible))
    , counterexample "a problem whose dual has a solution" $ case onOther of
        (code, withoutOut, end) -> conjoin
          [ (code, withoutOut) === (ExitSuccess, ExitSuccess)
          , counterexample (show end) (saysUnresolved end) ]
    , counterexample "called unresolved" (onOwnUnresolved
      === (ExitFailure 1, ExitFailure 1, DualInfeasible))
    , counterexample "called infeasible" $ case tooMuch of
        (code, withoutOut, end) -> conjoin
          [ (code, withoutOut) === (ExitFailure 1, ExitFailure 1)
          , counterexample (show end) (saysUnresolved end) ]
    , counterexample "a step after the end" $
        (replay twoRows [identityMatrix 2] [exposing 0, exposing 1]).stopped === Just AfterTheEnd ]
  where
    -- minimize -x with x >= 0 and y >= 0
    twoRows = problemOf 2 0 [(0, -1)] [("P", 2, [], [(0, [MkEntry 0 0 1]), (1, [MkEntry 1 1 1])])]
    exposing k = Expose (IntMap.singleton k 1) [Nothing]

-- | @replay@ states the end @Minimal@ and the hash of the set-aside part only if no common kernel
-- is left. The first problem has F_0 = 1 and F_1 = diag(1, -1), and the second one only the first
-- entry of F_0. The identity matrix is a witness for both.
replayedKernelTests :: OsPath -> IO Property
replayedKernelTests folder = do
  let
    witnessed name diagonal terms = written (folder </> toPath name)
      (problemOf 1 0 [] [("P", 2, [ MkEntry i i 1 | i <- diagonal ], terms)])
      unfinished { keptSubspace = [identityMatrix 2], setAside = [MkSparseMatrix 2 0 IntMap.empty]
                 , end = Minimal (MkWitness 1 [[[1, 0], [0, 1]]]) }
    replayed name problem certificate = do
      let out = folder </> toPath (name <> "-replayed.qcert")
      code <- program ["replay", pathString problem, pathString certificate, pathString out]
      p <- loadProblem problem
      c <- either fail pure =<< readCertificateFile p out
      pure (code, isMinimal c.end, c.setAsideHash, either (error . show) id (spanHash p c.setAside))
  (full, certificate) <- witnessed "full" [0, 1] [(0, [MkEntry 0 0 1, MkEntry 1 1 (-1)])]
  (gap, _) <- witnessed "gap" [0] []
  onFull <- replayed "full" full certificate
  onGap <- replayed "gap" gap certificate
  pure $ conjoin
    [ counterexample "none is left" $ case onFull of
        (code, minimal, stated, hash) -> (code, minimal, stated) === (ExitSuccess, True, Just hash)
    , counterexample "one is left" $ case onGap of
        (code, minimal, stated, _) -> (code, minimal, stated) === (ExitSuccess, False, Nothing) ]

-- | A file that is there but cannot be read as a certificate is not a finished reduction, and
-- neither is one that is cut short before its last line.
statusTests :: OsPath -> IO Property
statusTests folder = do
  whole <- File.readFile' (fixture "toy-excluded.qcert")
  let
    file = folder </> toPath "status.qcert"
    status text = File.writeFile' file text *> program ["status", pathString file]
  finished <- status whole
  garbage <- status "no certificate\n"
  cut <- status (ByteString.unlines (init (ByteString.lines whole)))
  empty <- status ""
  absent <- program ["status", pathString (folder </> toPath "absent.qcert")]
  pure (([finished, garbage, cut, empty, absent] :: [ExitCode])
    === [ExitSuccess, ExitFailure 1, ExitFailure 1, ExitFailure 1, ExitFailure 2])

-- | The second line names the kind of the error.
solverErrorTests :: OsPath -> IO Property
solverErrorTests folder = conjoin <$> traverse kindIn
  [ ("A was not numerically HPD", "kind|lost-positivity")
  , ("Corrupted binary checkpoint file", "kind|checkpoint-refused")
  , ("std::bad_alloc", "kind|other") ]
  where
    kindIn (message, kind) = do
      File.writeFile' logFile $ ByteString.unlines
        ["Start SDPB", "Process 0 caught error message:", message]
      (code, output) <- programWithOutput ["solver-error", pathString logFile]
      pure ((code, output) === (ExitSuccess, [ByteString.unpack message, kind]))
    logFile = folder </> toPath "sdpb.log"

-- | A dual solution proves that the rows are minimal only if the steps of the certificate lead to
-- these rows. The problem is: minimize x + y with x >= 0 and y >= 0, or only y.
proveMinimalTests :: OsPath -> IO Property
proveMinimalTests folder = do
  let
    twoRows objective = problemOf 2 0 objective
      [("P", 2, [], [(0, [MkEntry 0 0 1]), (1, [MkEntry 1 1 1])])]
    both = twoRows [(0, 1), (1, 1)]
    second = twoRows [(1, 1)]
    indefinite = problemOf 2 0 []
      [("P", 2, [MkEntry 1 1 1], [(0, [MkEntry 0 0 1]), (1, [MkEntry 0 1 1])])]
    secondRow = sparseFromRows 2 1 [[0], [1]]
    nothing = MkSparseMatrix 2 0 IntMap.empty
    step = Expose (IntMap.singleton 0 1) [Just (MkKernel [0] secondRow)]
    attempt name problem c = do
      let out = folder </> toPath (name <> "-minimal.qcert")
      (problemFile, certificateFile) <- written (folder </> toPath name) problem c
      code <- program ["prove-minimal", pathString problemFile, pathString certificateFile
                      , pathString out, "--dual", pathString folder]
      exists <- doesFileExist out
      hashes <- if not exists then pure (Nothing, Nothing) else do
        p <- loadProblem problemFile
        proof <- either fail pure =<< readCertificateFile p out
        pure (proof.faceHash, proof.setAsideHash)
      pure (code, hashes)
  File.writeFile' (folder </> toPath "Y_matrix_0.txt") "1 1\n1\n"
  proved <- attempt "proved" second
    unfinished { steps = [step], keptSubspace = [secondRow], setAside = [nothing] }
  noStep <- attempt "no-step" both unfinished { keptSubspace = [secondRow], setAside = [nothing] }
  wrongStep <- attempt "wrong-step" both
    unfinished { steps = [step], keptSubspace = [secondRow], setAside = [nothing] }
  -- x + y does not expose, but x does, with this kernel
  falseStep <- attempt "false-step" indefinite unfinished
    { steps = [Expose [(0, 1), (1, 1)] [Just (MkKernel [0] secondRow)]], keptSubspace = [secondRow]
    , setAside = [nothing] }
  -- the kernel is that of the step, but the pivots are not
  falsePivot <- attempt "false-pivot" second
    unfinished { steps = [Expose [(0, 1)] [Just (MkKernel [1] secondRow)]]
               , keptSubspace = [secondRow], setAside = [nothing] }
  -- the second step removes nothing, so that the rows are right although it is refused
  idleStep <- attempt "idle-step" second
    unfinished
      { steps = [step, Expose (IntMap.singleton 0 1) [Just (MkKernel [] (identityMatrix 1))]]
      , keptSubspace = [secondRow], setAside = [nothing] }
  wrongSetAside <- attempt "wrong-set-aside" second
    unfinished { steps = [step], keptSubspace = [secondRow]
               , setAside = [sparseFromRows 2 1 [[1], [0]]] }
  -- the same rows and steps as in the first attempt, with a statement that is false: the
  -- minimum is 0
  let
    right = unfinished { steps = [step], keptSubspace = [secondRow], setAside = [nothing] }
    bound value = noOutcome { bound = Just (MkBound value [[[1]]]) }
    wrongHash = Just (ByteString.replicate 64 'a')
  rightBound <- attempt "right-bound" second right { outcome = bound 0 }
  wrongBound <- attempt "wrong-bound" second right { outcome = bound 5 }
  wrongFace <- attempt "wrong-face" second right { faceHash = wrongHash }
  wrongKernel <- attempt "wrong-kernel" second right { setAsideHash = wrongHash }
  -- minimize x >= 0 in a block whose second row has no entries
  File.writeFile' (folder </> toPath "Y_matrix_0.txt") "2 2\n1 0\n0 1\n"
  kernelLeft <- attempt "kernel-left" (problemOf 1 0 [(0, 1)]
    [("P", 2, [], [(0, [MkEntry 0 0 1])])])
    unfinished { keptSubspace = [identityMatrix 2], setAside = [nothing] }
  let
    face = either (error . show) Just (faceHash second [secondRow] [nothing])
    kernel = either (error . show) Just (spanHash second [nothing])
    refused = (ExitFailure 2, (Nothing, Nothing))
  -- minimize x with [[x, -x], [-x, x]] >= 0: either row can be deleted, and the first one is
  let
    equalRows =
      problemOf 1 0 [(0, 1)] [("P", 2, [], [(0, [MkEntry 0 0 1, MkEntry 0 1 (-1), MkEntry 1 1 1])])]
    ones = sparseFromRows 2 1 [[1], [1]]
    deleting = unfinished { steps = [Quotient [Just (MkCommonKernel ones [0])]], setAside = [ones] }
    withDual y name c = do
      File.writeFile' (folder </> toPath "Y_matrix_0.txt") ("1 1\n" <> y <> "\n")
      fst <$> attempt name equalRows c
  otherRow <- withDual "1" "other-row" deleting { keptSubspace = [secondRow] }
  otherBasis <- withDual "0.25" "other-basis" deleting
    { keptSubspace = [sparseFromRows 2 1 [[0], [2]]] }
  setAsideBasis <- withDual "1" "set-aside-basis" deleting
    { keptSubspace = [secondRow], setAside = [sparseFromRows 2 1 [[2], [2]]] }
  -- minimize -x with x >= 0: the only row goes with c.d < 0, and nothing is left to be minimal
  File.writeFile' (folder </> toPath "Y_matrix_0.txt") "0 0\n"
  noDual <- attempt "no-dual" (problemOf 1 0 [(0, -1)] [("P", 1, [], [(0, [MkEntry 0 0 1])])])
    unfinished
      { steps = [Expose [(0, 1)] [Just (MkKernel [0] (MkSparseMatrix 1 0 IntMap.empty))]]
      , keptSubspace = [MkSparseMatrix 1 0 IntMap.empty]
      , setAside = [MkSparseMatrix 1 0 IntMap.empty], end = DualInfeasible }
  pure $ conjoin
    [ counterexample "another row deleted" (otherRow === ExitSuccess)
    , counterexample "the support in another basis" (otherBasis === ExitFailure 2)
    , counterexample "the set-aside part in another basis" (setAsideBasis === ExitFailure 2)
    , counterexample "no solution of the dual" (noDual === refused)
    , counterexample "proved" (proved === (ExitSuccess, (face, kernel)))
    , counterexample "no step leads to the rows" (noStep === refused)
    , counterexample "a step with c.d > 0" (wrongStep === refused)
    , counterexample "a false direction" (falseStep === refused)
    , counterexample "false pivots" (falsePivot === refused)
    , counterexample "a step that removes nothing" (idleStep === refused)
    , counterexample "the set-aside part" (wrongSetAside === refused)
    , counterexample "a bound" (rightBound === (ExitSuccess, (face, kernel)))
    , counterexample "a wrong bound" (wrongBound === refused)
    , counterexample "a wrong facehash" (wrongFace === refused)
    , counterexample "a wrong kernelhash" (wrongKernel === refused)
    , counterexample "a common kernel is left" (kernelLeft === refused) ]

-- | What a certificate says about its own problem beside its steps is tested by @replay@, with and
-- without a file to write. The problem is: minimize x with x >= 0.
replayedStatementTests :: OsPath -> IO Property
replayedStatementTests folder = do
  let
    attempt name statements = do
      let out = folder </> toPath (name <> "-stated.qcert")
      (problem, certificate) <- written (folder </> toPath name)
        (problemOf 1 0 [(0, 1)] [("P", 1, [], [(0, [MkEntry 0 0 1])])])
        (statements unfinished { keptSubspace = [identityMatrix 1]
                               , setAside = [MkSparseMatrix 1 0 IntMap.empty] })
      code <- program ["replay", pathString problem, pathString certificate, pathString out]
      withoutOut <- program ["replay", pathString problem, pathString certificate]
      p <- loadProblem problem
      c <- either fail pure =<< readCertificateFile p out
      pure ((code, withoutOut), (c.outcome, c.end))
    bound value = noOutcome { bound = Just (MkBound value [[[1]]]) }
    nothingStated = noOutcome
    accepted = (ExitSuccess, ExitSuccess)
    refused = (ExitFailure 1, ExitFailure 1)
  rightBound <- attempt "stated-bound" (\c -> c { outcome = bound 0 })
  wrongBound <- attempt "stated-wrong-bound" (\c -> c { outcome = bound 5 })
  wrongKernel <- attempt "stated-wrong-kernel"
    (\c -> c { setAsideHash = Just (ByteString.replicate 64 'a') })
  let witnessed y0 y c = c { end = Minimal (MkWitness y0 [[[y]]]) }
  rightWitness <- attempt "stated-witness" (witnessed 1 1)
  wrongWitness <- attempt "stated-wrong-witness" (witnessed 1 2)
  negativeWitness <- attempt "stated-negative-witness" (witnessed (-1) (-1))
  -- [[x, y], [y, 1]]: the direction x + y does not expose, but x does, with this kernel
  let
    row = sparseFromRows 2 1 [[0], [1]]
    none = MkSparseMatrix 2 0 IntMap.empty
    stepped name step setAside hash = do
      (problem, certificate) <- written (folder </> toPath name)
        (problemOf 2 0 [] [("P", 2, [MkEntry 1 1 1], [(0, [MkEntry 0 0 1]), (1, [MkEntry 0 1 1])])])
        unfinished { steps = [step], keptSubspace = [row], setAside = [setAside] }
      p <- loadProblem problem
      c <- either fail pure =<< readCertificateFile p certificate
      writeCertificateFile certificate (maybe c (\h -> c { problemHash = h }) hash)
      program ["replay", pathString problem, pathString certificate]
    falseStep = Expose [(0, 1), (1, 1)] [Just (MkKernel [0] row)]
  rightStep <- stepped "stated-step" (Expose [(0, 1)] [Just (MkKernel [0] row)]) none Nothing
  wrongStep <- stepped "stated-false-step" falseStep none Nothing
  corrected <- stepped "corrected-step" falseStep none (Just (ByteString.replicate 64 'a'))
  wrongPivot <- stepped "stated-false-pivot" (Expose [(0, 1)] [Just (MkKernel [1] row)]) none
    Nothing
  wrongSetAside <- stepped "stated-false-set-aside" (Expose [(0, 1)] [Just (MkKernel [0] row)])
    (sparseFromRows 2 1 [[1], [0]]) Nothing
  pure $ conjoin
    [ counterexample "steps, of its own problem and of another" $
        (rightStep, wrongStep, wrongPivot, wrongSetAside, corrected)
          === (ExitSuccess, ExitFailure 1, ExitFailure 1, ExitFailure 1, ExitSuccess)
    , counterexample "a witness" $
        rightWitness === (accepted, (nothingStated, Minimal (MkWitness 1 [[[1]]])))
    , counterexample "a wrong witness" $ conjoin
        [ fst attempted === refused .&&. not (isMinimal (snd (snd attempted)))
        | attempted <- [wrongWitness, negativeWitness] ]
    , counterexample "a bound" (rightBound === (accepted, (bound 0, Unresolved "by hand")))
    , counterexample "a wrong bound" $
        wrongBound === (refused, (nothingStated, Unresolved "by hand"))
    , counterexample "a wrong kernelhash" (fst wrongKernel === refused) ]

-- | On its own problem a certificate may take another quotient step than @reduce@: @replay@ keeps
-- it as it is, and @certify@ goes on from it. The support must be in the basis that the steps give.
quotientTests :: OsPath -> IO Property
quotientTests folder = do
  let
    solution = folder </> toPath "solution-of-quotients"
    attempt problem name = do
      let
        given = [pathString (fixture problem), pathString (fixture name)]
        replayed = folder </> toPath ("replayed-" <> name)
        certified = folder </> toPath ("certified-" <> name)
      codes <- (,) <$> program (["replay"] <> given <> [pathString replayed])
        <*> program
          (["certify"] <> given <> [pathString certified, "--solution", pathString solution])
      kept <- traverse (readFrom (fixture problem)) ([fixture name, replayed] :: [OsPath])
      exists <- doesFileExist certified
      holds <- if not exists then pure False else isRight <$>
        (checkCertificate <$> readProblem (fixture problem) <*> readFrom (fixture problem)
          certified)
      pure (codes, [ (c.steps, c.keptSubspace, c.setAside) | c <- kept ], holds)
    readProblem file = loadProblem file
    readFrom problem file = do
      p <- readProblem problem
      either fail pure =<< readCertificateFile p file
    allEqual xs = and (zipWith (==) xs (drop 1 xs))
  createDirectoryIfMissing True solution
  File.writeFile' (solution </> toPath "x.txt") "2 1\n1\n-0.5\n"
  (first, firstFiles, firstHolds) <- attempt "equal-rows.qsdp" "equal-rows-first.qcert"
  -- the row that is left without entries admits no point in the interior: undecided, but the
  -- certificate is right
  (one, oneFiles, oneHolds) <- attempt "two-empty-rows.qsdp" "one-of-two-empty-rows.qcert"
  (basis, _, _) <- attempt "equal-rows.qsdp" "c40-equal-rows.qcert"
  (setAsideBasis, _, _) <- attempt "empty-row.qsdp" "c33-empty-row.qcert"
  pure $ conjoin
    [ counterexample "the other row deleted" $
        first === (ExitSuccess, ExitSuccess) .&&. allEqual firstFiles .&&. firstHolds
    , counterexample "one of two vectors" $
        one === (ExitSuccess, ExitFailure 4) .&&. allEqual oneFiles .&&. oneHolds
    , counterexample "the support in another basis" (basis === (ExitFailure 1, ExitFailure 2))
    , counterexample "the set-aside part in another basis" $
        setAsideBasis === (ExitFailure 1, ExitFailure 2) ]

-- | A point on the rows that are left is one of the whole problem only if no quotient step follows
-- an exposing step. The first block is [[x, 1], [1, 0]], which is positive semidefinite for no x,
-- or [[x, 0], [0, 0]]; the second one is [1].
certifyTests :: OsPath -> IO Property
certifyTests folder = do
  let
    solution = folder </> toPath "solution"
    withoutObjective p = p { sense = Feasibility }
    problem offDiagonal = withoutObjective $ problemOf 1 0 []
      [ ("P", 2, [ MkEntry 0 1 1 | offDiagonal ], [(0, [MkEntry 0 0 1])])
      , ("Q", 1, [MkEntry 0 0 1], []) ]
    column entries = sparseFromRows 2 1 (map pure entries)
    expose size kernel = Expose (IntMap.singleton 0 1)
      [ Just (MkKernel [0] (sparseFromRows size (size - 1) kernel))
      , Just (MkKernel [] (identityMatrix 1)) ]
    quotient size vector row =
      Quotient [Just (MkCommonKernel (sparseFromRows size 1 vector) [row]), Nothing]
    attempt name offDiagonal steps setAside statements = do
      (problemFile, certificateFile) <- written (folder </> toPath name) (problem offDiagonal) $
        statements unfinished
          { steps = steps, keptSubspace = [MkSparseMatrix 2 0 IntMap.empty, identityMatrix 1]
          , setAside = [setAside, MkSparseMatrix 1 0 IntMap.empty] }
      let out = folder </> toPath (name <> "-allowed.qcert")
      programWithOutput
        ["certify", pathString problemFile, pathString certificateFile, pathString out
        , "--solution", pathString solution]
  createDirectoryIfMissing True solution
  File.writeFile' (solution </> toPath "x.txt") "1 1\n-0.5\n"
  never <- attempt "never" True [expose 2 [[0], [1]], quotient 1 [[1]] 0] (column [0, 1]) id
  let onSteps name = attempt name False [quotient 2 [[0], [1]] 1, expose 1 [[]]] (column [0, 1])
  always <- onSteps "always" id
  -- the witness is that no exposing direction is left: 1 on the row that is left
  let witnessed y c = c { end = Minimal (MkWitness 1 [[], [[y]]]) }
  minimal <- onSteps "minimal" (witnessed 1)
  falseOnes <- sequence
    [ onSteps "false-facehash" (\c -> c { faceHash = Just (ByteString.replicate 64 'a') })
    , onSteps "false-kernelhash" (\c -> c { setAsideHash = Just (ByteString.replicate 64 'b') })
    , onSteps "false-witness" (witnessed (-1))
    , onSteps "false-set-aside"
        (\c -> c { setAside = [column [1, 0], MkSparseMatrix 1 0 IntMap.empty] })
    , attempt "false-step" False [expose 2 [[1], [0]], quotient 1 [[1]] 0] (column [0, 1]) id ]
  -- [[1, 0], [0, 0]] for every x: a witness, but the second row can go
  (gapFile, gapCertificate) <- written (folder </> toPath "kernel-left")
    (withoutObjective (problemOf 1 0 [] [("P", 2, [MkEntry 0 0 1], [])]))
    unfinished { keptSubspace = [identityMatrix 2], setAside = [MkSparseMatrix 2 0 IntMap.empty]
               , end = Minimal (MkWitness 1 [[[1, 0], [0, 1]]]) }
  kernelLeft <- programWithOutput
    ["certify", pathString gapFile, pathString gapCertificate
    , pathString (folder </> toPath "kernel-left-allowed.qcert"), "--solution", pathString solution]
  someWritten <- traverse (\name -> doesFileExist (folder </> toPath (name <> "-allowed.qcert")))
    (["false-facehash", "false-kernelhash", "false-witness", "false-set-aside", "false-step"
     , "kernel-left"] :: [String])
  let verdict (code, output) = (code, [ takeWhile (/= ' ') rest
                                      | Just rest <- map (stripPrefix "certify: ") output
                                      , not ("kept " `isPrefixOf` rest) ])
  pure $ conjoin
    [ counterexample "no x" (verdict never === (ExitSuccess, ["feasible_on_kept_subspace"]))
    , counterexample "x = 1" (verdict always === (ExitSuccess, ["feasible"]))
    , counterexample "a right witness" (verdict minimal === (ExitSuccess, ["feasible"]))
    , counterexample "false statements" $
        map verdict (kernelLeft : falseOnes) === replicate 6 (ExitFailure 2, [])
    , counterexample "a false certificate written" (or someWritten === False) ]

-- | Minimize x with x >= 0. No step is taken, so nothing is known about the end, and the program
-- must not report success.
notFinishedTest :: OsPath -> IO Property
notFinishedTest folder = do
  let problemFile = folder </> toPath "not-finished.qsdp"
      out = folder </> toPath "not-finished.qcert"
      reduced arguments = program $
        ["reduce", pathString problemFile, pathString out, "--max-steps", "0"] <> arguments
  _ <- writeToyProblem problemFile (problemOf 1 0 [(0, 1)] [("P", 1, [], [(0, [MkEntry 0 0 1])])])
  code <- reduced []
  resumedCode <- reduced ["--resume"]
  problem <- loadProblem problemFile
  c <- either fail pure =<< readCertificateFile problem out
  pure ((code, resumedCode, c.end)
    === (ExitFailure 4, ExitFailure 4, Unresolved "step limit reached"))

-- | "reduce --start" takes only independent columns.
startTest :: OsPath -> IO Property
startTest folder = do
  (problemFile, certificateFile) <- written (folder </> toPath "start")
    (problemOf 1 0 [] [("P", 2, [], [(0, [MkEntry 0 0 1])])])
    unfinished { keptSubspace = [sparseFromRows 2 2 [[1, 2], [1, 2]]]
               , setAside = [MkSparseMatrix 2 0 IntMap.empty] }
  code <- program ["reduce", pathString problemFile
                  , pathString (folder </> toPath "from-start.qcert"), "--start"
                  , pathString certificateFile, "--max-steps", "0"]
  pure (code === ExitFailure 2)

-- | A process does not touch the work folder of another one. This process keeps the folder, and
-- the program is started as a second one: within one process the Haskell runtime would refuse to
-- open the lock twice, whatever the lock does.
lockedFolderTest :: OsPath -> IO Property
lockedFolderTest folder = do
  let problemFile = folder </> toPath "locked.qsdp"
      out = folder </> toPath "locked.qcert"
      work = folder </> toPath "work"
      reduced = programWithOutput
        [ "reduce", pathString problemFile, pathString out, "--work", pathString work
        , "--max-steps", "0" ]
  _ <- writeToyProblem problemFile (problemOf 1 0 [(0, 1)] [("P", 1, [], [(0, [MkEntry 0 0 1])])])
  (whileLocked, output) <- withLockedFolder (const (pure ())) work reduced
  writtenWhileLocked <- doesFileExist out
  (afterwards, _) <- reduced
  pure $ conjoin
    [ counterexample (unlines output) $ (whileLocked, writtenWhileLocked) === (ExitFailure 2, False)
    , counterexample "names the folder and its user" $
        any (\line -> "is in use by another reduction: pid " `isInfixOf` line) output
    , counterexample "when it is free" (afterwards === ExitFailure 4) ]

-- | The direction x, a step for "minimize 0, x >= 0", has c.d = -1 for "minimize -x + y, x >= 0 and
-- y >= 0", so that the dual of this problem has no solution. The other problem's direction y is not
-- tried any more. No solver is needed: they are not there.
stepsOfTests :: OsPath -> IO Property
stepsOfTests folder = do
  let
    nothingLeft = MkSparseMatrix 1 0 IntMap.empty
    block name k = (name, 1, [], [(k, [MkEntry 0 0 1])])
    -- the certificate of a problem with one row, which the direction of this variable removes
    removing k = unfinished
      { steps = [Expose (IntMap.singleton k 1) [Just (MkKernel [0] nothingLeft)]]
      , keptSubspace = [nothingLeft], setAside = [nothingLeft] }
    source name problem certificate = do
      (its, certificateFile) <- written (folder </> toPath name) problem certificate
      pure (pathString certificateFile <> ":" <> pathString its)
    target = problemOf 2 0 [(0, -1), (1, 1)] [block "P" 0, block "Q" 1]
    problemFile = folder </> toPath "target.qsdp"
    reduced name arguments = do
      let out = folder </> toPath name
      code <- program (["reduce", pathString problemFile, pathString out] <> arguments)
      p <- loadProblem problemFile
      c <- either fail pure =<< readCertificateFile p out
      finished <- program ["status", pathString out, pathString problemFile]
      replayed <- program ["replay", pathString problemFile, pathString out]
      pure (code, map directionOf c.steps, c.end, finished, replayed)
    directionOf = \case { Expose direction _ -> direction; Quotient _ -> IntMap.empty }
  _ <- writeToyProblem problemFile target
  x <- source "source-x" (problemOf 1 0 [] [block "P" 0]) (removing 0)
  y <- source "source-y" (problemOf 2 0 [] [block "Q" 1]) (removing 1)
  -- y is new, so a direction that does not expose would be lifted
  alone <- reduced "reduced.qcert" ["--steps-of", x]
  noStep <- reduced "reduced-0.qcert" ["--steps-of", x, "--max-steps", "0"]
  before <- reduced "reduced-before.qcert" ["--steps-of", x <> "," <> y]
  -- minimize -y with -x + 2 y >= 0: the direction x does not expose, and x + y does, with c.d = -1
  checkpoints <- newIORef (0 :: Int)
  let
    toLift = problemOf 2 0 [(1, -1)] [("P", 1, [], [(0, [MkEntry 0 0 (-1)]), (1, [MkEntry 0 0 2])])]
    lifter _ _ _ = pure (Right (MkCompletedDirection (IntMap.fromList [(0, 1), (1, 1)]) 1))
    twice = [ MkOtherReduction name 0 (problemOf 1 0 [] [block "P" 0]) (removing 0).steps
            | name <- ["first", "again"] ]
  messages <- newIORef ([] :: [String])
  lifted <- takeStepsOfOthers (Just lifter) (\message -> modifyIORef messages (message :))
    (\_ -> modifyIORef checkpoints (+ 1)) toLift [identityMatrix 1] twice
  aboutSecond <- any ("again" `isInfixOf`) <$> readIORef messages
  checkpointsWritten <- readIORef checkpoints
  let expected = (ExitSuccess, [IntMap.singleton 0 1], DualInfeasible, ExitSuccess, ExitSuccess)
  pure $ conjoin $
    counterexample "lifted"
      ((lifted.end, length lifted.steps, aboutSecond, checkpointsWritten)
        === (DualInfeasible, 1, False, 0))
    : [ counterexample name (result === expected)
      | (name, result) <-
          [("alone", alone), ("--max-steps 0", noStep), ("before another", before)] ]

-- | The index of a variable is not taken modulo 2^64. An objective that the symmetry of the problem
-- changes is written without the split.
objectiveTests :: OsPath -> IO Property
objectiveTests folder = do
  (problemFile, certificateFile) <- written (folder </> toPath "objective")
    (problemOf 1 0 [] [("P", 1, [], [(0, [MkEntry 0 0 1])])])
    unfinished { keptSubspace = [identityMatrix 1], setAside = [MkSparseMatrix 1 0 IntMap.empty] }
  let
    objective = folder </> toPath "objective.txt"
    attempt index = do
      File.writeFile' objective ("objective|x|0|" <> index <> ":1\n")
      program ["solver-file", pathString problemFile, pathString certificateFile
              , pathString (folder </> toPath "objective.dat-s"), "--objective"
              , pathString objective <> ":x"]
  good <- attempt "0"
  tooLarge <- attempt "18446744073709551616"
  noVariable <- attempt "1"
  -- x and y in [-1, 2]. The symmetry exchanges them, and leaves x + y as it is, but not x
  let
    bounds = [MkEntry 0 0 1, MkEntry 1 1 1, MkEntry 2 2 2, MkEntry 3 3 2]
    square = problemOf 2 0 []
      [ ("P", 4, bounds
        , [(0, [MkEntry 0 0 1, MkEntry 2 2 (-1)]), (1, [MkEntry 1 1 1, MkEntry 3 3 (-1)])]) ]
  (squareFile, wholeSquare) <- written (folder </> toPath "square") square
    { symmetryLines = [(0, "1 0 3 2")] }
    unfinished { keptSubspace = [identityMatrix 4], setAside = [MkSparseMatrix 4 0 IntMap.empty] }
  File.writeFile' objective "objective|x|0|0:1\nobjective|sum|0|0:1 1:1\n"
  let
    proposed name symmetry = do
      let file = folder </> toPath (name <> symmetry <> ".dat-s")
      (code, output) <- programWithOutput
        [ "solver-file", pathString squareFile, pathString wholeSquare, pathString file
        , "--objective", pathString objective <> ":" <> name, "--symmetry", symmetry ]
      (,,) code (any ("objective: it does not have the symmetries" `isPrefixOf`) output)
        <$> File.readFile' file
  (xCode, xSaid, xSplit) <- proposed "x" "on"
  (_, xOffSaid, xWhole) <- proposed "x" "off"
  (sumCode, sumSaid, sumSplit) <- proposed "sum" "on"
  (_, _, sumWhole) <- proposed "sum" "off"
  -- the target of the symmetry is missing: a message and an exit code, not an exception
  (malformedFile, malformedWhole) <- written (folder </> toPath "malformed") square
    { symmetryLines = [(0, "|1 0 3 2")] }
    unfinished { keptSubspace = [identityMatrix 4], setAside = [MkSparseMatrix 4 0 IntMap.empty] }
  malformed <- program ["solver-file", pathString malformedFile, pathString malformedWhole
                       , pathString (folder </> toPath "malformed.dat-s")]
  pure $ conjoin
    [ counterexample "a malformed symmetry" (malformed === ExitFailure 1)
    , (good, tooLarge, noVariable) === (ExitSuccess, ExitFailure 2, ExitFailure 2)
    , counterexample "x is not invariant" $
        (xCode, xSaid, xOffSaid) === (ExitSuccess, True, False) .&&. xSplit === xWhole
    , counterexample "x + y is invariant" $
        (sumCode, sumSaid) === (ExitSuccess, False) .&&. sumSplit =/= sumWhole ]

-- | A certificate from the whole space without steps, to be filled in.
unfinished :: Certificate
unfinished = MkCertificate
  { problemHash = "", problemName = "test", variableNames = [], provenance = [], start = Whole
  , steps = []
  , keptSubspace = [], setAside = [], faceHash = Nothing, setAsideHash = Nothing
  , outcome = noOutcome, end = Unresolved "by hand" }

-- | Write the problem and its certificate to files with this name.
written :: OsPath -> Problem -> Certificate -> IO (OsPath, OsPath)
written name problem c = do
  let file ending = name <> toPath ending
  _ <- writeToyProblem (file ".qsdp") problem
  again <- loadProblem (file ".qsdp")
  writeCertificateFile (file ".qcert")
    c { problemHash = again.hash, variableNames = again.variableNames }
  pure (file ".qsdp", file ".qcert")

loadProblem :: OsPath -> IO Problem
loadProblem file = either fail (pure . (.problem)) =<< readProblemFile file

isMinimal :: End -> Bool
isMinimal = \case { Minimal _ -> True; _ -> False }

replaceLine :: ByteString -> ByteString -> ByteString -> ByteString
replaceLine old new = ByteString.unlines . map (\line -> if line == old then new else line)
  . ByteString.lines
