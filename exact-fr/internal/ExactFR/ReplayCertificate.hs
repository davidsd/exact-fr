{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | A certificate on a problem, which can be another one than its own: how far its steps can be
-- taken there, and what can be claimed of the result.
module ExactFR.ReplayCertificate
  ( CertificateReplay (..)
  , OwnProblem (..)
  , ReplayedStep (..)
  , replayCertificate
  , HereCertificate (..)
  , WitnessHere (..)
  , problemProvenance
  ) where

import Control.Monad (unless, zipWithM)
import Data.ByteString (ByteString)
import Data.Maybe (isNothing)
import Data.Vector qualified as Vector

import ExactFR.Canonical (faceHash, sameSpan, spanHash)
import ExactFR.DirectionMatrix (hasCommonNullVector)
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Replay
import ExactFR.Restrict (restrict)
import ExactFR.Types
import ExactFR.Verify (checkCertificate, independentColumns, startSubspace)
import ExactFR.Witness (carryWitness)

data CertificateReplay = MkCertificateReplay
  { ownProblem       :: OwnProblem
    -- | The steps that could be taken.
  , steps            :: [ReplayedStep]
    -- | Why the next step could not be taken, if there is one.
  , stopped          :: Maybe Rejection
  , keptSubspace     :: Subspace
    -- | Whether the kept subspace is the stated one.
  , keptAsStated     :: Bool
  , faceHash         :: ByteString
    -- | Also if the certificate states none.
  , faceHashAsStated :: Bool
    -- | Whether the last step has c.d < 0.
  , noDualSolution   :: Bool
    -- | Whether the certificate is true of its own problem, or all its steps give the same
    -- subspaces on another one.
  , accepted         :: Bool
    -- | The certificate of these steps for this problem. Computed only if needed.
  , certificate      :: ~(Either String HereCertificate)
  }

data OwnProblem
  = -- | The certificate is of another problem.
    OfOtherProblem
  | TrueOfOwnProblem
  | -- | What is false.
    FalseOfOwnProblem String

data ReplayedStep = MkReplayedStep
  { report   :: StepReport
    -- | Whether the subspace after the step is the one that the certificate gives.
  , asStated :: Bool
  }

data HereCertificate = MkHereCertificate
  { certificate          :: Certificate
  , witness              :: WitnessHere
    -- | Whether a common null vector is left, although there is a witness, which does not exclude
    -- it.
  , commonNullVectorLeft :: Bool
  }

data WitnessHere
  = -- | None is stated, or the kept subspace is another one.
    NoWitness
  | HoldsHere
  | -- | It was changed to satisfy the equations of this problem.
    MovedOntoEquations
  | -- | It does not hold here, and could not be changed so that it does.
    WitnessFails String

-- | On its own problem a certificate is tested as it is. On another one, or if it is false, its
-- directions are used, and the kernels are computed again.
replayCertificate :: ProblemFile -> Certificate -> Either String CertificateReplay
replayCertificate file stated = do
  independent <- case stated.start of
    Whole -> pure True
    FromSubspace subspace -> independentColumns subspace
  unless independent $ Left "the supplied start has dependent columns"
  let
    problem = file.problem
    start = startSubspace problem stated
    own | problem.hash /= stated.problemHash = Nothing
        | otherwise = Just (checkCertificate problem stated)
    (ownProblem, replayed) = case own of
      Just (Right result) -> (TrueOfOwnProblem, result)
      Just (Left why) -> (FalseOfOwnProblem why, replay problem start stated.steps)
      Nothing -> (OfOtherProblem, replay problem start stated.steps)
    isTrue = case ownProblem of { TrueOfOwnProblem -> True; _ -> False }
    sameSubspace a b
      | isTrue = Right True
      | otherwise = orMessage (and <$> zipWithM sameSpan (Vector.toList a) (Vector.toList b))
  sameAfterStep <- zipWithM sameSubspace (map (.keptAfter) replayed.reports)
    (subspacesAfter start stated.steps)
  keptAsStated <- sameSubspace replayed.taken.keptSubspace stated.keptSubspace
  face <- orMessage (faceHash problem replayed.taken.keptSubspace replayed.taken.setAside)
  let faceHashAsStated = maybe True (== face) stated.faceHash
  pure MkCertificateReplay
    { ownProblem = ownProblem
    , steps = zipWith MkReplayedStep replayed.reports sameAfterStep
    , stopped = replayed.stopped
    , keptSubspace = replayed.taken.keptSubspace
    , keptAsStated = keptAsStated
    , faceHash = face
    , faceHashAsStated = faceHashAsStated
    , noDualSolution = noDualSolution replayed
    , accepted = case ownProblem of
        TrueOfOwnProblem -> True
        FalseOfOwnProblem _ -> False
        OfOtherProblem -> and sameAfterStep && isNothing replayed.stopped
          && keptAsStated && faceHashAsStated
    , certificate = certificateHere file stated ownProblem replayed face
    }

-- | A certificate of the steps that were taken, about this problem. The witness and the outcome are
-- about one basis of the kept subspace: they are only kept if it is the same, entry by entry, and
-- the outcome only on the certificate's own problem.
certificateHere
  :: ProblemFile -> Certificate -> OwnProblem -> ReplayResult -> ByteString
  -> Either String HereCertificate
certificateHere file stated ownProblem replayed face = do
  let sameBasis = replayed.taken.keptSubspace == stated.keptSubspace
        && replayed.taken.setAside == stated.setAside
        && isNothing replayed.stopped
      (exact, witness) = case (stated.end, ownProblem) of
        (Minimal given, TrueOfOwnProblem) -> (Just given, HoldsHere)
        (Minimal given, OfOtherProblem) | sameBasis ->
          case carryWitness problem stated.keptSubspace given of
          Right carried
            | carried == given -> (Just given, HoldsHere)
            | otherwise -> (Just carried, MovedOntoEquations)
          Left why -> (Nothing, WitnessFails why)
        _ -> (Nothing, NoWitness)
  nullVectorLeft <- if isNothing exact then Right False
    else hasCommonNullVector =<< orMessage (restrict problem replayed.taken.keptSubspace)
  let proved = if nullVectorLeft then Nothing else exact
  setAsideHash <- traverse (const (orMessage (spanHash problem replayed.taken.setAside))) proved
  let provenance = problemProvenance file
      end = case (proved, ownProblem) of
        (Just found, _) -> Minimal found
        _ | nullVectorLeft -> Unresolved "replayed; a common null vector is left on this problem"
          | noDualSolution replayed -> DualInfeasible
        (_, TrueOfOwnProblem) -> stated.end
        _ | not sameBasis -> Unresolved "replayed; witness and outcome not carried to another basis"
        _ -> case stated.end of
          DualInfeasible -> Unresolved
            "replayed; c.d = 0 in the last step on this problem, so the dual can have a solution"
          Minimal _ -> Unresolved "replayed; minimality not proved on this problem"
          other -> other
  pure MkHereCertificate
    { certificate = MkCertificate
        { problemHash = problem.hash
        , problemName = stated.problemName
        , variableNames = problem.variableNames
        , provenance = filter ((`notElem` map fst provenance) . fst) stated.provenance
            ++ provenance ++ [("replayed-by", "exact-fr replay")]
        , start = stated.start
        , steps = replayed.taken.steps
        , keptSubspace = replayed.taken.keptSubspace
        , setAside = replayed.taken.setAside
        , faceHash = Just face
        , setAsideHash = setAsideHash
        , outcome = case ownProblem of { TrueOfOwnProblem -> stated.outcome; _ -> noOutcome }
        , end = end }
    , witness = witness
    , commonNullVectorLeft = nullVectorLeft }
  where problem = file.problem

-- | What the problem's file says beside the problem, as provenance for a certificate, so that it
-- says by itself where it was made.
problemProvenance :: ProblemFile -> [(ByteString, ByteString)]
problemProvenance file = [ ("problem-" <> key, value) | (key, value) <- file.metadata ]
