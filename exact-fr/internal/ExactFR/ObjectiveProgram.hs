{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | The semidefinite program that minimizes or maximizes a linear objective over the x for which
-- W^T (F_0 + sum_k x_k F_k) W is positive semidefinite. It is written for a solver, and its
-- solution is not certified: the optimum is a number in floating point, for an exact subspace.
module ExactFR.ObjectiveProgram
  ( Objective (..)
  , Extremum (..)
  , ObjectiveProgramSettings (..)
  , writeObjectiveProgram
  ) where

import Control.Monad (unless, when)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import System.File.OsPath qualified as File
import System.OsPath (OsPath)

import ExactFR.DirectionMatrix (IndependentVariables (..), independentVariables, primes)
import ExactFR.Failure (failWith, orFail)
import ExactFR.FeasibilityProgram
import ExactFR.LinearAlgebra (orMessage)
import ExactFR.Restrict (restrict)
import ExactFR.Sdpa (sdpaText, showDecimal)
import ExactFR.Symmetry (identityBasis, keepsObjective, symmetryBasis)
import ExactFR.Types

-- | c_0 + sum_k c_k x_k.
data Objective = MkObjective
  { constant     :: Rational
  , coefficients :: IntMap Rational
  }

data Extremum = Minimum | Maximum
  deriving stock (Eq, Show)

data ObjectiveProgramSettings = MkObjectiveProgramSettings
  { extremum    :: Extremum
    -- | Whether to use the symmetries that the problem states. They are used only if the objective
    -- has them too.
  , useSymmetry :: Bool
    -- | At which the program will be solved.
  , precision   :: Precision
    -- | The file to write.
  , output      :: OsPath
  , logLine     :: String -> IO ()
  }

-- | Write the program. The result is a number to add to the solver's optimum: the minimum is this
-- number plus the optimum, and the maximum is this number minus the optimum.
--
-- Fails if the objective is not a function of the matrix W^T M(x) W. Then it is not bounded: it
-- changes along some x for which the matrix does not.
writeObjectiveProgram :: ObjectiveProgramSettings -> Problem -> Subspace -> Objective -> IO Rational
writeObjectiveProgram settings problem subspace objective = do
  restricted <- orFail (orMessage (restrict problem subspace))
  withoutObjective <- orFail (independentVariables primes restricted IntMap.empty)
  -- With the objective, each other variable's c_k is the same combination of the c's as its matrix
  -- is of the matrices. So the independent variables alone give the whole objective.
  withObjective <- orFail (independentVariables primes restricted objective.coefficients)
  let independent = withObjective.variables
  when (length independent /= length withoutObjective.variables) $ failWith $
    "the objective is not bounded: it changes along an x that does not change the matrices on the "
    ++ "kept subspace"
  basis <- if settings.useSymmetry
    then orFail (symmetryBasis problem subspace restricted independent)
    else pure (identityBasis restricted independent [])
  let isSymmetric = keepsObjective independent objective.coefficients basis
  unless isSymmetric $
    settings.logLine
      "objective: it does not have the symmetries of the problem, so they are not used"
  let program = feasibilityProgram (if isSymmetric then basis
        else identityBasis restricted independent []) restricted
      sign = case settings.extremum of { Minimum -> 1; Maximum -> -1 }
      along x = sum (IntMap.intersectionWith (*) objective.coefficients x)
      costs = [ sign * variable.scale * along variable.combination | variable <- program.variables ]
      digits = decimalDigits settings.precision
  when (all (== 0) costs) $ settings.logLine "objective: constant on the kept subspace"
  File.writeFile settings.output $ sdpaText digits
    (map (length . (.rows)) program.components)
    (map (showDecimal digits) costs)
    (IntMap.map (Map.map negate) program.constantMatrix : program.variableMatrices)
  pure (objective.constant + along program.shift)
