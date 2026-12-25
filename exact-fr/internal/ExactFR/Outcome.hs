{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}

-- | The exact tests of a bound, of a proof that there is no x, and of points x.
module ExactFR.Outcome
  ( checkOutcome
  , acceptBound
  , checkPoint
  , pointGivesOneOfWholeProblem
  ) where

import Control.Monad (forM, forM_, unless, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import Data.Vector (Vector)
import Data.Vector qualified as Vector

import ExactFR.Format.Rational (showRational)
import ExactFR.LinearAlgebra (fromRows, orMessage, positiveDefinite)
import ExactFR.Restrict
import ExactFR.Sparse (identityMatrix, symmetricToRows)
import ExactFR.Types
import ExactFR.Witness (checkDual, toBlocks)

-- | What a certificate says beside its steps and its end, tested on the problem and its restriction
-- to the kept subspace. 'Left': the first statement that fails.
checkOutcome :: Problem -> RestrictedProblem -> Outcome -> Either String ()
checkOutcome problem restricted outcome = do
  forM_ outcome.bound $ \stated -> claim "bound" $ do
    exact <- acceptBound problem restricted stated.dual
    sameValue stated.value exact.value
  forM_ outcome.infeasible $ \dual -> claim "proof that there is no x" $ do
    checkDual restricted IntMap.empty dual
    unless (dualValue 0 restricted dual > 0) $ Left "<F_0, Y> is not negative"
  forM_ outcome.pointOnKept $ claim "point on the kept subspace" . checkPointOn restricted
  forM_ outcome.point $ \point -> claim "point" $ do
    whole <- orMessage (restrict problem (Vector.map (identityMatrix . (.size)) problem.blocks))
    checkPointOn whole point
  where
    claim what = first (("the " ++ what ++ " fails: ") ++)
    checkPointOn blocks point = do
      x <- fmap IntMap.fromList $ forM point.coordinates $ \(name, value) ->
        case Map.lookup name problem.variableIndex of
          Just k -> Right (k, value)
          Nothing -> Left ("there is no variable " ++ Char8.unpack name)
      checkPoint blocks x
      sameValue point.value $
        problem.objectiveConstant + sum (IntMap.intersectionWith (*) problem.objective x)
    sameValue stated exact = unless (stated == exact) $
      Left ("the value is " ++ shown exact ++ ", not " ++ shown stated)
    shown = Char8.unpack . (showRational :: Rational -> ByteString)

-- | The bound from a solution Y of the dual on the kept subspace, after an exact test. For a
-- problem without an objective, Y is a proof that there is no x if the value -<F_0, Y> is positive,
-- and otherwise proves nothing.
acceptBound :: Problem -> RestrictedProblem -> Vector [[Rational]] -> Either String Bound
acceptBound problem restricted dual = do
  checkDual restricted problem.objective dual
  let value = dualValue problem.objectiveConstant restricted dual
  when (problem.sense == Feasibility && value <= 0) $ Left "the value is not positive"
  pure MkBound { value = value, dual = dual }

-- | c_0 - <W^T F_0 W, Y>, for this c_0.
dualValue :: Rational -> RestrictedProblem -> Vector [[Rational]] -> Rational
dualValue constant restricted ys = constant - sum
  [ pairing block.constantMatrix y
  | (block, y) <- zip (Vector.toList restricted.blocks) (Vector.toList (toBlocks ys)) ]

-- | Whether F_0 + sum_k x_k F_k, restricted, is positive definite in every block.
checkPoint :: RestrictedProblem -> IntMap Rational -> Either String ()
checkPoint restricted x = forM_ (zip [0 :: Int ..] (Vector.toList restricted.blocks)) $
  \(b, block) ->
  unless (block.size == 0) $ do
    let total = Map.unionsWith (+) $
          byPlace 1 block.constantMatrix
          : IntMap.elems (IntMap.intersectionWith byPlace (IntMap.filter (/= 0) x)
            block.variableMatrices)
        entries = [ MkEntry row column value | ((row, column), value) <- Map.toList total ]
    definite <- orMessage $
      positiveDefinite (fromRows block.size block.size (symmetricToRows block.size entries))
    unless definite $ Left ("block " ++ show b ++ " is not positive definite")
  where
    byPlace factor entries =
      Map.fromList [ ((entry.row, entry.column), factor * entry.value) | entry <- entries ]

-- | Whether a point whose matrix M is positive definite on what these steps keep gives a point of
-- the whole problem. An exposing step with the matrix Z and its kernel K gives back what it
-- removed: if K^T M K is positive definite, then so is M + t Z for large t. So does a quotient step
-- before all exposing steps, since M(x) vanishes on what it set aside, for every x. After an
-- exposing step only W^T M(x) W vanishes there, and [[x, 1], [1, 0]], for example, is positive
-- semidefinite for no x, although the direction x and then a quotient step remove both rows.
pointGivesOneOfWholeProblem :: [Step] -> Bool
pointGivesOneOfWholeProblem steps = not (any isQuotient (dropWhile isQuotient steps))
  where isQuotient = \case { Quotient _ -> True; Expose _ _ -> False }
