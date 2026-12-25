{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}

-- | The witness that no further exposing step exists: positive definite Y_b and y0 > 0 with
-- sum_b <W^T F_{k,b} W, Y_b> = y0 c_k for every k. (For an exposing direction d with the matrices
-- Z_b, sum_b <Z_b, Y_b> = y0 c.d <= 0, so all Z_b are 0 and c.d = 0.)
--
-- It is proposed by the solver, or by a solution or witness that is there already, then moved
-- exactly onto the equations, and tested.
module ExactFR.Witness
  ( identityWitness
  , witnessFrom
  , carryWitness
  , checkWitness
  , checkDual
  , ontoEquations
  , Blocks
  , toBlocks
  , entryOf
  , roundedMatrix
  ) where

import Control.Monad (unless, when)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Vector.Storable qualified as Storable

import ExactFR.DirectionMatrix
import ExactFR.ExposingProgram (ExposingProgram (..), ProgramBlock (..))
import ExactFR.LinearAlgebra
import ExactFR.Parallel (filterInParallel, mapInParallel)
import ExactFR.Restrict
import ExactFR.Rounding (roundTo)
import ExactFR.Solver (Solution (..))
import ExactFR.Sparse (identityRows)
import ExactFR.Types

-- | The identity in every block.
identityWitness :: DirectionMatrix -> Witness
identityWitness matrix = MkWitness { y0 = 1, matrices = Vector.map identityRows matrix.blockSizes }

-- | The witness from the solution of the auxiliary program in the space of all directions: Y + s 1,
-- for the optimal value s of the dual.
witnessFrom
  :: Problem -> RestrictedProblem -> DirectionMatrix -> ExposingProgram -> Solution
  -> Either String Witness
witnessFrom problem restricted matrix program solution =
  projectWitness problem restricted matrix MkWitness
    { y0 = case [ rows | (ObjectiveBlock, rows) <- dualBlocks ] of
        [[value]] : _ -> value + s
        _ -> 1
    , matrices = Vector.imap
        (\b size -> maybe (identityRows size) plusMargin (IntMap.lookup b ofBlock))
          matrix.blockSizes
    }
  where
    s = solution.dualObjective
    dualBlocks = zip (map fst (Vector.toList program.blocks)) solution.y
    ofBlock = IntMap.fromList [ (b, rows) | (DirectionBlock b, rows) <- dualBlocks ]
    plusMargin rows =
      [ [ if i == j then value + s else value | (j, value) <- zip [0 :: Int ..] row ]
      | (i, row) <- zip [0 ..] rows ]

-- | A witness for this problem from one for the same subspace that may be of another problem. It is
-- kept if it holds here, and is otherwise only a proposal.
carryWitness :: Problem -> Subspace -> Witness -> Either String Witness
carryWitness problem subspace witness = do
  restricted <- orMessage (restrict problem subspace)
  case checkWitness problem restricted witness of
    Right () -> Right witness
    Left _ -> do
      let objective = negatedObjective problem
      independent <- independentVariables primes restricted objective
      projectWitness problem restricted (directionMatrix restricted objective independent) witness

-- | Move a proposal onto the equations: the entries are rounded, and as many of them as there are
-- equations are then solved for. The first of several precisions is taken for which the result is a
-- witness.
projectWitness
  :: Problem -> RestrictedProblem -> DirectionMatrix -> Witness -> Either String Witness
projectWitness problem restricted matrix proposal = do
  pivots <- if numEquations == 0 then Right [] else do
    found <- orMessage $ pivotsModPSinglesFirst matrix.prime (length unknowns) numEquations
      (Storable.fromList [ fromIntegral unknown | (unknown, _, _) <- entries ])
      (Storable.fromList [ fromIntegral equation | (_, equation, _) <- entries ])
      (Storable.fromList [ value | (_, _, value) <- entries ])
    let rank = length found.rows
    unless (rank == numEquations) $
      Left ("the equations have rank " ++ show rank ++ " < " ++ show numEquations
        ++ " modulo a prime")
    pure found.rows
  go pivots [32, 64, 128, 256]
  where
    -- the unknowns are the entries of Y that occur in the equations, and y0
    numEquations = numDirections matrix
    proposed = toBlocks proposal.matrices
    entryPlaces = [ (b, place) | (b, forms) <- zip [0 ..] (Vector.toList matrix.entries)
                  , place <- Map.keys forms ]
    unknowns =
      [ IntMap.map (if row == column then id else (2 *)) form
      | forms <- Vector.toList matrix.entries, ((row, column), form) <- Map.toAscList forms ]
      ++ [ form | Just form <- [matrix.objective] ]
    entries = residueEntries matrix.prime unknowns

    go _ [] = Left "no rounding gave a positive definite witness"
    go pivots (bits : more) = do
      witness <- roundedWitness pivots bits
      case checkWitness problem restricted witness of
        Right () -> Right witness
        Left why | null more -> Left why
                 | otherwise -> go pivots more

    roundedWitness pivots bits = do
      let y0 = roundTo bits proposal.y0
          values = [ entryOf proposed b place | (b, place) <- entryPlaces ]
          rounded = Vector.fromList (map (roundTo bits) values ++ [ y0 | isJust matrix.objective ])
      solved <- ontoEquations numEquations (Vector.fromList unknowns) pivots rounded
      let ofPlace = Map.fromList
            [ (place, value) | (i, place) <- zip [0 ..] entryPlaces
            , Just value <- [IntMap.lookup i solved] ]
          ys = Vector.imap (\b size -> roundedMatrix bits proposed ofPlace b size) matrix.blockSizes
          objectiveNumber = length entryPlaces
      pure MkWitness
        { y0 = if isJust matrix.objective then IntMap.findWithDefault y0 objectiveNumber solved
          else 1
        , matrices = ys }

-- | The blocks of a symmetric matrix, by rows, for access to single entries.
type Blocks = Vector (Vector (Vector Rational))

toBlocks :: Vector [[Rational]] -> Blocks
toBlocks = Vector.map (Vector.fromList . map Vector.fromList)

-- | The entry of a block at this row and column.
entryOf :: Blocks -> Int -> (Int, Int) -> Rational
entryOf ys b (row, column) = ys Vector.! b Vector.! row Vector.! column

-- | The symmetric matrix of this block and size with the solved entries, by block and place with
-- row <= column, and otherwise those of the proposal's upper triangle, rounded.
roundedMatrix
  :: Int -> Blocks -> Map (Int, (Int, Int)) Rational -> Int -> Int -> [[Rational]]
roundedMatrix bits proposal solved b size =
  [ [ Map.findWithDefault (roundTo bits (entryOf proposal b place)) (b, place) solved
    | j <- [0 .. size - 1], let place = (min i j, max i j) ]
  | i <- [0 .. size - 1] ]

-- | Change some unknowns such that all equations hold. The equations are sum_u x_u a_u = 0, given
-- by their number, the columns a_u (equation -> coefficient), the numbers of the unknowns that may
-- change, whose columns must be a basis, and the values of all unknowns. The result has the new
-- values of those that changed.
--
-- An unknown that occurs in one equation only is solved for by itself, after the others, so a
-- linear system is left only for the others.
ontoEquations
  :: Int -> Vector (IntMap Rational) -> [Int] -> Vector Rational -> Either String (IntMap Rational)
ontoEquations numEquations columns pivots values = do
  solution <- if size == 0
    then Right (Just [])
    else fmap (concat . toRows) <$> orMessage (solve system rightHandSide)
  xs <- maybe (Left "the equations for the chosen entries are singular") Right solution
  let sides = IntMap.unionWith (+) fromOthers (negatedSum (zip coupled xs))
  pure $ IntMap.fromList $
    zip coupled xs ++ [ (u, (sides IntMap.! equation) / a)
                      | (equation, (u, a)) <- IntMap.toList alone ]
  where
    column = (columns Vector.!)
    -- equation -> the unknown that is solved for by it alone, and its coefficient
    alone = IntMap.fromList [ (equation, (u, a))
                            | u <- pivots, [(equation, a)] <- [IntMap.toList (column u)] ]
    coupled = [ u | u <- pivots, IntMap.size (column u) /= 1 ]
    size = length coupled
    equations = filter (`IntMap.notMember` alone) [0 .. numEquations - 1]
    pivotSet = IntSet.fromList pivots
    -- minus the sum of x_u a_u, with an entry for every equation
    negatedSum unknowns = IntMap.fromListWith (+) $
      [ (equation, 0) | equation <- [0 .. numEquations - 1] ]
      ++ [ (equation, negate (a * x)) | (u, x) <- unknowns, (equation, a) <- IntMap.toList
        (column u) ]
    fromOthers = negatedSum
      [ (u, x) | (u, x) <- zip [0 ..] (Vector.toList values), IntSet.notMember u pivotSet ]
    system = fromRows size size
      [ [ IntMap.findWithDefault 0 equation (column u) | u <- coupled ] | equation <- equations ]
    rightHandSide = fromRows size 1 [ [fromOthers IntMap.! equation] | equation <- equations ]

-- | The exact test of a witness for the problem that was restricted.
checkWitness :: Problem -> RestrictedProblem -> Witness -> Either String ()
checkWitness problem restricted witness = do
  if hasObjective problem
    then when (witness.y0 <= 0) $ Left "y0 <= 0"
    else when (witness.y0 /= 1) $ Left "y0 /= 1 without an objective"
  checkDual restricted (IntMap.map (witness.y0 *) problem.objective) witness.matrices

-- | Whether every Y_b is symmetric and positive definite, and sum_b <W^T F_{k,b} W, Y_b> = r_k for
-- every k, for these numbers r_k (0 where none is given).
checkDual :: RestrictedProblem -> IntMap Rational -> Vector [[Rational]] -> Either String ()
checkDual restricted rightHandSides ys = do
  let sizes = map (.size) (Vector.toList restricted.blocks)
  unless (map length (Vector.toList ys) == sizes) $ Left "Y does not fit the blocks"
  sequence_ (mapInParallel positive (zip [0 :: Int ..] (Vector.toList ys)))
  case filterInParallel 32 (not . holds) (IntSet.toList variables) of
    [] -> Right ()
    wrong@(k : _) -> Left $
      "the equation of variable " ++ show k ++ " fails (" ++ show (length wrong) ++ " in all)"
  where
    positive (b, y)
      | null y = Right ()
      | any ((/= size) . length) y || y /= symmetricImage =
        Left ("Y is not symmetric in block " ++ show b)
      | otherwise = orMessage (positiveDefinite (fromRows size size y)) >>= \definite ->
          unless definite $ Left ("Y is not positive definite in block " ++ show b)
      where
        size = length y
        symmetricImage = foldr (zipWith (:)) (replicate size []) y
    variables = IntSet.unions $
      IntMap.keysSet rightHandSides : map (IntMap.keysSet . (.variableMatrices))
        (Vector.toList restricted.blocks)
    yVectors = toBlocks ys
    holds k = IntMap.findWithDefault 0 k rightHandSides == sum
      [ pairing entries y
      | (block, y) <- zip (Vector.toList restricted.blocks) (Vector.toList yVectors)
      , Just entries <- [IntMap.lookup k block.variableMatrices] ]
