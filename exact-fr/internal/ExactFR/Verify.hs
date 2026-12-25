{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot   #-}

-- | Whether a certificate is true of its own problem: the claims of docs/formats.md, tested
-- exactly.
module ExactFR.Verify
  ( checkCertificate
  , commonKernelLeft
  , startSubspace
  , wholeSpace
  , independentColumns
  ) where

import Control.Monad (forM_, unless, when)
import Data.Bifunctor (first)
import Data.Maybe (isJust)
import Data.Vector qualified as Vector

import ExactFR.Canonical (canonicalBasis, faceHash, spanHash)
import ExactFR.DirectionMatrix (hasCommonNullVector)
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Outcome (checkOutcome)
import ExactFR.Replay (ReduceResult (..), ReplayResult (..), noDualSolution, replayStated)
import ExactFR.Restrict (restrict)
import ExactFR.Sparse (identityMatrix)
import ExactFR.Types
import ExactFR.Witness (checkWitness)

-- | Test everything that the certificate says about its problem. The steps are tested as they are
-- stated, and the two subspaces must be the ones that these steps give, entry by entry. 'Left' says
-- what is false; otherwise the result is that of the stated steps.
checkCertificate :: Problem -> Certificate -> Either String ReplayResult
checkCertificate problem certificate = do
  unless (certificate.problemHash == problem.hash) $ Left "it is about another problem"
  independent <- case certificate.start of
    Whole                 -> pure True
    FromSubspace subspace -> independentColumns subspace
  unless independent $ Left "the supplied start has dependent columns"
  replayed <- replayStated problem (startSubspace problem certificate) certificate.steps
  unless (replayed.taken.keptSubspace == certificate.keptSubspace) $
    Left "the kept subspace is not, entry by entry, the one that its steps give"
  unless (replayed.taken.setAside == certificate.setAside) $
    Left "the subspace that is set aside is not, entry by entry, the one that its steps give"
  unless (noDualSolution replayed == (certificate.end == DualInfeasible)) $
    Left "c.d < 0 must hold in the last step if the end is DualInfeasible, and in no step otherwise"
  forM_ certificate.faceHash $ \stated -> do
    face <- orMessage (faceHash problem certificate.keptSubspace certificate.setAside)
    unless (stated == face) $ Left "the facehash is not that of its subspaces"
  restricted <- orMessage (restrict problem certificate.keptSubspace)
  forM_ certificate.setAsideHash $ \stated -> do
    setAside <- orMessage (spanHash problem certificate.setAside)
    unless (stated == setAside) $
      Left "the kernelhash is not that of the subspace that is set aside"
    left <- hasCommonNullVector restricted
    when left $ Left "a kernelhash is stated, but a common null vector is left"
  case certificate.end of
    Minimal witness -> first ("the witness fails: " <>) (checkWitness problem restricted witness)
    _ -> pure ()
  checkOutcome problem restricted certificate.outcome
  pure replayed

-- | Whether a quotient step can still remove something after the steps of a certificate that
-- 'checkCertificate' accepts. A witness does not exclude it.
commonKernelLeft :: Problem -> Certificate -> Either String Bool
commonKernelLeft problem certificate
  | isJust certificate.setAsideHash = Right False -- it may only be stated if none is left
  | otherwise = hasCommonNullVector =<< orMessage (restrict problem certificate.keptSubspace)

-- | The subspace before the first step.
startSubspace :: Problem -> Certificate -> Subspace
startSubspace problem certificate = case certificate.start of
  Whole                 -> wholeSpace problem
  FromSubspace subspace -> subspace

wholeSpace :: Problem -> Subspace
wholeSpace problem = Vector.map (identityMatrix . (.size)) problem.blocks

-- | Whether the columns are linearly independent in every block. A comparison of spans alone does
-- not see repeated columns, and the sizes of the kernels would not be those of the span.
independentColumns :: Subspace -> Either String Bool
independentColumns subspace = and <$> mapM independent (Vector.toList subspace)
  where
    independent basis = do
      canonical <- orMessage (canonicalBasis basis)
      pure (length canonical == basis.numColumns)
