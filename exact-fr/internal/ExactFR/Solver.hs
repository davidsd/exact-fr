{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | The interface to the solver of the auxiliary semidefinite programs. They are written in the
-- format of "ExactFR.Sdpa", and x, X and Y have their meaning there:
--
-- > minimize  c.x  such that  X = sum_i x_i F_i - F_0  is positive semidefinite,
-- > maximize  <F_0, Y>  such that  <F_i, Y> = c_i  and  Y  is positive semidefinite.
--
-- Nothing that a solver returns is trusted.
module ExactFR.Solver
  ( Solver (..)
  , SolveRequest (..)
  , SolveResult (..)
  , Solution (..)
  ) where

import System.OsPath (OsPath)

import ExactFR.Failure (ReductionFailure)
import ExactFR.Types (Precision)

newtype Solver = MkSolver { solve :: SolveRequest -> IO SolveResult }

data SolveRequest = MkSolveRequest
  { problemFile :: OsPath
    -- | For the files that the solver writes.
  , workFolder  :: OsPath
  , precision   :: Precision
  }

data SolveResult
  = Solved Solution
  | -- | The solver failed for a numerical reason, so that it would fail again on the same problem.
    FailedNumerically String
  | -- | It failed otherwise: it is not installed properly, say, ran out of memory, or was stopped.
    -- This says nothing about the problem. If all solves of a step end so, the computation ends
    -- with this exception.
    FailedOtherwise ReductionFailure

data Solution = MkSolution
  { -- | How the solver describes its end.
    status          :: String
  , primalFeasible  :: Bool
  , dualFeasible    :: Bool
  , x               :: [Rational]
    -- | The blocks of Y, by rows.
  , y               :: [[[Rational]]]
  , primalObjective :: Rational
  , dualObjective   :: Rational
    -- | The solver's name and command line, for the provenance.
  , solver          :: String
  }
