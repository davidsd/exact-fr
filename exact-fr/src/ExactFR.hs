{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | Exact facial reduction of a semidefinite program with rational data.
--
-- The program is
--
-- > minimize  c_0 + sum_k c_k x_k
-- > such that  F_0 + sum_k x_k F_k is positive semidefinite,
--
-- where the F's are symmetric and block diagonal. Its dual is
--
-- > maximize  c_0 - <F_0, Y>
-- > such that  <F_k, Y> = c_k for every k, and Y is positive semidefinite.
--
-- When these equations force some null vectors on every allowed Y, the dual has no positive
-- definite solution and interior-point solvers have trouble. Facial reduction finds those null
-- vectors and removes them. It finds a matrix W for every block, and the smaller program with the
-- matrices W^T F_k W, such that
--
-- * every solution Z of the smaller program's dual gives a solution Y = W Z W^T of the original
--   dual, with the same value;
-- * the two duals have the same optimal value;
-- * no null vector is forced on Z: as far as the equations are concerned, Z can be positive
--   definite.
--
-- Usually every allowed Y is of the form W Z W^T. It is not if some vectors were set aside
-- because all the matrices vanish on them: the equations say nothing about Y there (see the
-- field @setAsideSubspace@ of 'Reduction').
--
-- Numerical solvers only suggest the steps. Every step is checked in exact arithmetic before
-- it is taken, and is recorded in a certificate that the separate program @exact-fr-check@ can
-- verify.
module ExactFR
  ( -- * The program to reduce
    Problem
  , Block
  , Entry (..)
  , mkBlock
  , mkProblem
  , ProblemError (..)
  , BlockError (..)
  , MatrixIndex (..)
  , variableNames
  , objectiveConstant
  , objectiveCoefficients
  , problemBlocks
  , blockName
  , rowLabels
  , constantMatrix
  , variableMatrices
    -- * The solvers that suggest steps
  , Solvers (..)
  , Command (..)
  , command
    -- * Reduction
  , reduce
  , FolderInUse (..)
  , ReductionFailure (..)
  , ReductionResult (..)
  , Reduction (..)
  , SparseMatrix (..)
    -- * Checking with exact-fr-check
  , Certificate
  , writeProblem
  , writeCertificate
  ) where

import Data.ByteString.Char8 qualified as ByteString
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (getCurrentTime)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import GHC.Stack (HasCallStack)
import System.Directory.OsPath (makeAbsolute)
import System.OsPath (OsPath, (</>))

import ExactFR.Checkpoint
import ExactFR.DirectionMatrix (IndependentVariables (..), independentVariables, negatedObjective
                               , primes)
import ExactFR.Failure (ReductionFailure (..))
import ExactFR.Format.Certificate (writeCertificateFile)
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Path (toPath)
import ExactFR.Problem
import ExactFR.Reduce
import ExactFR.Restrict (RestrictedBlock (..), RestrictedProblem (..), restrict)
import ExactFR.Sdpb qualified as Sdpb
import ExactFR.Spawn (Command (..), command, commandString)
import ExactFR.Types hiding (End (..))
import ExactFR.Types qualified as Types
import ExactFR.Verify (wholeSpace)

-- | How to start the two solvers.
data Solvers = MkSolvers
  { -- | HiGHS, for linear programs.
    highs :: Command
    -- | SDPB, for semidefinite programs. It must read the format of SDPA (the option @-s@ with
    -- a @.dat-s@ file).
  , sdpb  :: Command
  }
  deriving stock (Eq, Show)

data ReductionResult
  = -- | Proved: no further step can remove anything.
    Reduced Reduction
  | -- | Proved: no positive semidefinite Y satisfies the dual's equations, so the program has no
    -- dual bound.
    DualInfeasible Certificate
  | -- | Not finished, and why. The certificate holds the steps taken so far.
    Unresolved Text Certificate

-- | A finished reduction. Variables and blocks are counted from 0, in the order of the
-- original problem.
data Reduction = MkReduction
  { -- | The problem for Z: the variables that are not eliminated, in the same order and with
    -- their names, and the blocks W^T F W that have rows left, with their names. Its dual has
    -- the same optimal value as the dual of the original problem. The programs for x can
    -- differ: the smaller matrices demand less of x, so the minimum over x can be lower than
    -- the original one.
    reducedProblem      :: Problem
    -- | W for each original block, with one column for each row of the reduced block (none if
    -- nothing is left of the block). A solution Z of the reduced dual gives the solution
    -- Y = W Z W^T of the original one, with the same value.
  , keptSubspace        :: Vector SparseMatrix
    -- | R for each original block: columns that were set aside because every matrix, F_0
    -- included, vanishes on them, W^T F_k R = 0 and R^T F_k R = 0. Usually there are none.
    -- Every solution Y of the original dual is [W, R] Z' [W, R]^T with a positive semidefinite
    -- Z'. The part of Z' that belongs to W solves the reduced dual, and the rest of Z' appears
    -- neither in the equations nor in the value.
  , setAsideSubspace    :: Vector SparseMatrix
    -- | The variables k whose matrix W^T F_k W and coefficient c_k are a linear combination of
    -- those of the variables that are left, with the coefficients of this combination (nonzero
    -- ones only; empty if the matrix and c_k are zero). Their equations in the reduced dual
    -- follow from the others, and setting x_k = 0 loses nothing.
  , eliminatedVariables :: IntMap (IntMap Rational)
  , certificate         :: Certificate
  }

-- | Reduce a problem as far as possible.
--
-- The folder is created if necessary, and must not be shared between problems. It keeps the
-- solvers' files and the certificate, @certificate.qcert@, which is written after every step.
-- If an earlier call for the same problem was interrupted, the reduction continues after its
-- last step; if it had finished, its result is read back. In both cases the exact checks of the
-- earlier steps, and of the end, are made again first. A certificate that fails them, or that
-- belongs to something else, is renamed to @certificate.qcert.other@, and one that cannot be
-- read to @certificate.qcert.unreadable@ (with @.2@ and so on at the end, if there is such a file
-- already); the reduction then starts afresh. A solve that failed for numerical reasons is not
-- repeated in the same folder.
--
-- Throws 'FolderInUse' if another call is using the folder; 'ReductionFailure' if HiGHS or SDPB
-- does not work, or an exact computation cannot be done; and an 'IOError' if a file cannot be read
-- or written. When a solve gives no step, the next precision is tried, and after the last one the
-- result is 'Unresolved'. But if SDPB gave no solution at any precision and never named a numerical
-- reason, it does not work ('SdpbFailed').
--
-- An asynchronous exception (from @timeout@ or @cancel@, say) stops the running solver with all
-- processes that it started, frees the folder and ends the call. A single call into the C library
-- cannot be interrupted, and can take minutes on a large problem. If the calling thread is in it,
-- the exception waits for its end. Blocks computed in parallel are computed by other threads, and
-- these finish their present block after this function has ended. If this process is killed by a
-- signal that it does not handle, the solver goes on and the folder stays in use until it ends.
--
-- The exact computations use the C library FLINT, which cannot return after a failure. If the C or
-- C++ code runs out of memory or fails in another way, the whole process ends at once, with a
-- message on the standard error output and the exit code 70, and no Haskell handler runs. The
-- certificate in the folder is then that of the last step. To survive this, run @reduce@ in a
-- process of its own.
reduce
  :: Solvers
  -> (Text -> IO ()) -- ^ is called with each line of the log
  -> OsPath          -- ^ the folder
  -> Problem
  -> IO ReductionResult
reduce solvers logLine givenFolder problem = do
  folder <- makeAbsolute givenFolder
  let file = folder </> toPath "certificate.qcert"
  withLockedFolder say folder $ do
    earlier <- readEarlier problem Whole file
    case earlier of
      Finished finished -> do
        say "the reduction had finished: its result is read back and checked again"
        pure (certificateResult problem finished)
      Interrupted certificate -> do
        say ("continuing after step " <> show (length certificate.steps))
        reduceIn folder file (Just certificate)
      NotOurs foreignCertificate -> do
        renamed <- setAside file foreignCertificate
        say (foreignMessage file renamed foreignCertificate)
        reduceIn folder file Nothing
      NoEarlierRun -> reduceIn folder file Nothing
  where
    say = logLine . Text.pack

    reduceIn folder file interrupted = do
      started <- getCurrentTime
      let
        assemble result = do
          written <- getCurrentTime
          let provenance =
                [ ("tool", "exact-fr reduce (library)")
                , ("solver", ByteString.pack (commandString solvers.sdpb))
                , ("started", ByteString.pack (show started))
                , ("written", ByteString.pack (show written)) ]
                <> maybe [] (pure . resumedProvenance) interrupted
          pure (orBug (assembleCertificate problem "problem" provenance Whole result))
        settings = MkReduceSettings
          { solver        = Sdpb.sdpb solvers.sdpb
          , precisions    = defaultPrecisions
          , highs         = solvers.highs
          , workFolder    = folder
          , primes        = primes
          , maxSteps      = Nothing
          , logLine       = say
          , saveProgress  = \result -> writeCertificateFile file =<< assemble result
          , prediction    = Nothing
          , retryFailed   = False
          , quotientSteps = True
          }
        start = case interrupted of
          Nothing -> beforeFirstStep (wholeSpace problem)
          Just certificate -> continued certificate
      certificate <- assemble =<< reduceFrom settings problem start
      writeCertificateFile file certificate
      pure (certificateResult problem certificate)

-- | The result that a certificate stands for, once its reduction has stopped.
certificateResult :: HasCallStack => Problem -> Certificate -> ReductionResult
certificateResult problem certificate = case certificate.end of
  Types.Minimal _      -> Reduced (orBug (reductionFrom problem certificate))
  Types.DualInfeasible -> DualInfeasible certificate
  Types.Unresolved why -> Unresolved why certificate
  Types.Unfinished     -> error "a reduction ended without being finished"
  Types.NotReduced     -> error "a reduction ended without a statement about its end"

-- | The reduced problem on the subspace that the certificate keeps.
reductionFrom :: Problem -> Certificate -> Either String Reduction
reductionFrom problem certificate = do
  restricted <- orMessage (restrict problem certificate.keptSubspace)
  independent <- independentVariables primes restricted (negatedObjective problem)
  let
    left = independent.variables
    newNumber = IntMap.fromList (zip left [0 ..])
    renumbered :: IntMap a -> IntMap a
    renumbered = IntMap.mapKeysMonotonic (newNumber IntMap.!) . (`IntMap.intersection` newNumber)
    reducedBlock block restrictedBlock = mkBlock
      (blockName block)
      (Vector.generate restrictedBlock.size (Text.pack . show . (+ 1)))
      restrictedBlock.constantMatrix
      (renumbered restrictedBlock.variableMatrices)
  blocks <- orMessage $ traverse (uncurry reducedBlock) $
    Vector.filter ((> 0) . (.size) . snd) (Vector.zip problem.blocks restricted.blocks)
  reduced <- orMessage $ mkProblem
    (Vector.fromList (map (variableNames problem Vector.!) left))
    (objectiveConstant problem)
    (renumbered (objectiveCoefficients problem))
    blocks
  pure MkReduction
    { reducedProblem      = reduced
    , keptSubspace        = certificate.keptSubspace
    , setAsideSubspace    = certificate.setAside
    , eliminatedVariables = IntMap.fromList
        [ (k, IntMap.findWithDefault IntMap.empty k independent.combinations)
        | k <- [0 .. numVariables problem - 1], IntMap.notMember k newNumber ]
    , certificate         = certificate
    }

-- | Write a certificate for exact-fr-check, which needs the problem too ('writeProblem'). The
-- checker verifies the steps, the subspaces that are kept and set aside, and the end. It does not
-- see the reduced problem and the eliminated variables, which are computed from them.
writeCertificate :: OsPath -> Certificate -> IO ()
writeCertificate = writeCertificateFile

-- | A result that only a mistake in this package can prevent.
orBug :: HasCallStack => Either String a -> a
orBug = either (error . ("ExactFR: " <>)) id
