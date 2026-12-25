{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE OverloadedLists     #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | The folder's lock, and what is done with a certificate that is already there.
module CheckpointTests (checkpointTests) where

import Control.Exception (try)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Vector (Vector)
import NewProblemTests (ProblemValues (..), buildProblem)
import System.Directory.OsPath (doesFileExist)
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))
import TestTools (checks, withTemporaryFolder)
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck hiding (again)

import ExactFR.Canonical (spanHash)
import ExactFR.Checkpoint
import ExactFR.Format.Certificate (writeCertificateFile)
import ExactFR.Path (toPath)
import ExactFR.Reduce (ReduceResult (..))
import ExactFR.Sparse (diagonalMatrix, sparseFromRows, identityMatrix)
import ExactFR.Types hiding (Certificate (..))
import ExactFR.Types qualified as Types (Certificate (..))

checkpointTests :: TestTree
checkpointTests = checks "the folder's lock, and a certificate that is already there" $
  withTemporaryFolder "exact-fr-checkpoint" $ \root -> do
    locks <- lockTest (root </> toPath "locked")
    earlier <- mapM (earlierTest problem root) cases
    checked <- mapM (earlierTest oneStep root) trueAndFalse
    noDual <- mapM (earlierTest withoutDual root) infeasibleOrNot
    kernelLeft <- mapM (earlierTest rowWithoutEntries root) commonKernelOrNot
    absent <- readEarlier problem Whole (root </> toPath "absent")
    pure $ conjoin $
      [locks, describe absent === "none", notMinimal] <> earlier <> checked <> noDual <> kernelLeft

-- | Only one use at a time; free again afterwards.
lockTest :: OsPath -> IO Property
lockTest path = do
  nested <- lock (lock (pure ()))
  again <- lock (pure ())
  pure $ conjoin
    [ counterexample "second use" $ case nested of
        Right (Left inUse) -> conjoin
          [ inUse.folder === path
          , counterexample inUse.user ("pid " `isInfixOf` inUse.user) ]
        _ -> property False
    , counterexample "after the first use" (again === Right ()) ]
  where
    lock :: IO a -> IO (Either FolderInUse a)
    lock = try . withLockedFolder (const (pure ())) path

-- | A certificate that is there already, and what becomes of it.
data Case = MkCase
  { name     :: String
  , write    :: OsPath -> IO ()
    -- | As 'describe' puts it.
  , expected :: String
    -- | The end of the name that the file gets when it is set aside.
  , suffix   :: Maybe String
  }

unfinishedCase, finishedCase, refuted :: String -> (OsPath -> IO ()) -> Case
unfinishedCase name write = MkCase name write "interrupted" Nothing
finishedCase name write = MkCase name write "finished" Nothing
refuted name write = MkCase name write "refuted" (Just ".other")

cases :: [Case]
cases =
  [ unfinishedCase "interrupted" (certificate problem Whole tool unfinished)
  , finishedCase "finished" (certificate problem Whole tool finished)
  , other "other-problem" "other problem" (certificate otherProblem Whole tool unfinished)
  , other "other-start" "other start" $
      certificate problem (FromSubspace scaled) tool unfinished { keptSubspace = scaled }
  , other "replayed" "not from reduce" $
      certificate problem Whole (tool <> [("replayed-by", "x")]) unfinished
  , other "other-tool" "not from reduce" $
      certificate problem Whole [("tool", "exact-fr replay")] unfinished
  , MkCase "garbage" (`File.writeFile'` "no certificate\n") "unreadable" (Just ".unreadable") ]
  where
    other name expected write = MkCase name write expected (Just ".other")
    unfinished = MkReduceResult
      { steps = [], keptSubspace = [identityMatrix 1], setAside = [MkSparseMatrix 1 0 IntMap.empty]
      , end = Unfinished }
    finished = unfinished { end = Minimal (MkWitness 1 [[[1]]]) }
    scaled = [diagonalMatrix [2]]

-- | Certificates of 'oneStep' as the reduction writes them, and the same with one thing changed
-- that only the exact checks can see.
trueAndFalse :: [Case]
trueAndFalse =
  [ finishedCase "proved" (written finished)
  , unfinishedCase "one step" (written unfinished)
  , unfinishedCase "reason in several fields" (written unfinished { end = Unresolved "a|b\nc" }) ]
  <>
  [ refuted name (written result)
  | (name, result) <-
      [ ("support", finished { keptSubspace = [column [1, 0]] })
      , ("support, unfinished", unfinished { keptSubspace = [column [1, 0]] })
      , ("kernel", finished
          { steps = [exposing [(0, 1)] (column [1, 1])], keptSubspace = [column [1, 1]] })
      , ("indefinite direction", finished { steps = [exposing [(0, -1)] (column [0, 1])] })
      , ("missing step", unfinished
          { steps = [], keptSubspace = [identityMatrix 2]
          , end = Minimal (MkWitness 1 [[[1, 0], [0, 1]]]) })
      , ("set-aside part", finished { setAside = [column [1, 0]] })
      , ("witness, equality", finished { end = Minimal (MkWitness 1 [[[2]]]) })
      , ("witness, sign", finished { end = Minimal (MkWitness (-1) [[[-1]]]) })
      , ("no dual solution", unfinished { end = DualInfeasible })
      ] ]
  <>
  [ refuted "face hash" $
      certificateWith (\c -> c { Types.faceHash = c.setAsideHash }) oneStep Whole tool finished ]
  where
    written = certificate oneStep Whole tool
    unfinished = MkReduceResult
      { steps = [exposing [(0, 1)] (column [0, 1])], keptSubspace = [column [0, 1]]
      , setAside = [MkSparseMatrix 2 0 IntMap.empty], end = Unfinished }
    finished = unfinished { end = Minimal (MkWitness 1 [[[1]]]) }
    exposing direction kernel = Expose direction [Just (MkKernel [0] kernel)]
    column entries = sparseFromRows (length entries) 1 (map pure entries)

-- | Certificates of 'withoutDual', whose only step shows that the dual has no solution.
infeasibleOrNot :: [Case]
infeasibleOrNot =
  [ finishedCase "infeasible" (written infeasible)
  , refuted "infeasible without its step" $
      written infeasible { steps = [], keptSubspace = [identityMatrix 1] }
  , refuted "infeasible, called unresolved" (written infeasible { end = Unfinished }) ]
  where
    written = certificate withoutDual Whole tool
    infeasible = MkReduceResult
      { steps = [Expose [(0, 1)] [Just (MkKernel [0] nothingLeft)]], keptSubspace = [nothingLeft]
      , setAside = [nothingLeft], end = DualInfeasible }
    nothingLeft = MkSparseMatrix 1 0 IntMap.empty

-- | Certificates of 'rowWithoutEntries', without the quotient step that removes its second row. The
-- identity matrix is a witness all the same.
commonKernelOrNot :: [Case]
commonKernelOrNot =
  [ unfinishedCase "common kernel, unfinished" (written id)
  , refuted "common kernel, called minimal" (written calledMinimal)
  , refuted "common kernel, called minimal without a kernelhash" $
      written ((\c -> c { Types.setAsideHash = Nothing }) . calledMinimal) ]
  where
    written change = certificateWith change rowWithoutEntries Whole tool nothingDone
    calledMinimal c = c
      { Types.end = nothingDoneButMinimal.end
      , Types.setAsideHash = either (error . show) Just (spanHash rowWithoutEntries c.setAside) }

-- | The end 'Minimal' is not written with a common kernel left.
notMinimal :: Property
notMinimal = counterexample "a common kernel is left" $
  property (isLeft (assembleCertificate rowWithoutEntries "test" tool Whole nothingDoneButMinimal))

nothingDone, nothingDoneButMinimal :: ReduceResult
nothingDone = MkReduceResult
  { steps = [], keptSubspace = [identityMatrix 2], setAside = [MkSparseMatrix 2 0 IntMap.empty]
  , end = Unfinished }
nothingDoneButMinimal = nothingDone { end = Minimal (MkWitness 1 [[[1, 0], [0, 1]]]) }

tool :: [(ByteString, ByteString)]
tool = [("tool", "exact-fr reduce (test)")]

certificate :: Problem -> Start -> [(ByteString, ByteString)] -> ReduceResult -> OsPath -> IO ()
certificate = certificateWith id

certificateWith
  :: (Types.Certificate -> Types.Certificate)
  -> Problem -> Start -> [(ByteString, ByteString)] -> ReduceResult -> OsPath -> IO ()
certificateWith change for start provenance result file =
  either (ioError . userError) (writeCertificateFile file . change)
    (assembleCertificate for "test" provenance start result)

earlierTest :: Problem -> OsPath -> Case -> IO Property
earlierTest for root case_ = do
  let file = root </> toPath case_.name
  case_.write file
  earlier <- readEarlier for Whole file
  moved <- case (earlier, case_.suffix) of
    (NotOurs reason, Just suffix) -> do
      let kept = file <> toPath suffix
          expectedNames = [kept, kept <> toPath ".2", kept <> toPath ".3"] :: [OsPath]
      text <- File.readFile' file
      let versions = [text, "second", "third"] :: [ByteString]
      names <- mapM (\version -> File.writeFile' file version *> setAside file reason) versions
      gone <- not <$> doesFileExist file
      texts <- mapM File.readFile' names
      pure (names == expectedNames && texts == versions && gone)
    (NotOurs _, Nothing) -> pure False
    (_, suffix) -> pure (suffix == Nothing)
  pure (counterexample case_.name (describe earlier === case_.expected .&&. moved))

describe :: EarlierRun -> String
describe = \case
  NoEarlierRun                -> "none"
  Interrupted _            -> "interrupted"
  Finished _               -> "finished"
  NotOurs (Unreadable _)   -> "unreadable"
  NotOurs (OtherProblem _) -> "other problem"
  NotOurs OtherStart       -> "other start"
  NotOurs NotFromReduce    -> "not from reduce"
  NotOurs (Refuted _)      -> "refuted"

-- | Minimize x or 2 x with x >= 0.
problem, otherProblem :: Problem
problem = lowerBound 1
otherProblem = lowerBound 2

-- | Minimize -x with x >= 0: the dual asks for Y = -1.
withoutDual :: Problem
withoutDual = lowerBound (-1)

lowerBound :: Rational -> Problem
lowerBound c = problemOf ["x"] [(0, c)] [("P", ["1"], [], [(0, [MkEntry 0 0 1])])]

-- | No objective, and the constant matrix [[1, 0], [0, 0]].
rowWithoutEntries :: Problem
rowWithoutEntries = problemOf ["x"] [] [("P", ["1", "2"], [MkEntry 0 0 1], [])]

-- | Minimize y with x >= 0 and y >= 0, as one block. The dual asks for Y_11 = 0 and Y_22 = 1:
-- the direction x removes the first row, and then Y_22 = 1 is a witness.
oneStep :: Problem
oneStep = problemOf ["x", "y"] [(1, 1)]
  [("P", ["1", "2"], [], [(0, [MkEntry 0 0 1]), (1, [MkEntry 1 1 1])])]

problemOf
  :: Vector Text -> IntMap Rational -> [(Text, Vector Text, [Entry], IntMap [Entry])] -> Problem
problemOf variables objective rows = either (error . show) id $ buildProblem MkProblemValues
  { names = variables, constant = 0, coefficients = objective, blocks = rows }
