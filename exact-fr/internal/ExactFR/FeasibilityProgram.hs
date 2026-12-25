{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | The semidefinite program that asks whether there is an x for which M(x) = W^T (F_0 + sum_k x_k
-- F_k) W is positive semidefinite:
--
-- > minimize  s  over x and s,  such that  M(x) + s 1  is positive semidefinite.
--
-- If s < 0, there is such an x, and M(x) is positive definite. If s > 0, there is none, and the
-- solution of the dual proves it: Y with <F_k, Y> = 0 for every k and <F_0, Y> < 0.
--
-- This proof has to be made exact, and for that Y must stay away from the boundary of the cone. So
-- the solver gets the program for Y' = Y - r 1, with a small number r, the reserve. That changes
-- the costs: they are -r tr F_k for x_k, and 1 - r n for s, where n is the number of rows.
--
-- The program is written in the basis of "ExactFR.Symmetry", with a block for each set of rows that
-- only have entries among themselves. Blocks that are exact copies of others are left out.
module ExactFR.FeasibilityProgram
  ( FeasibilityProgram (..)
  , Component (..)
  , ProgramVariable (..)
  , feasibilityProgram
  , feasibilityProgramText
  , variablesFrom
  , traceOfSolution
  , proposedDual
  ) where

import Control.Monad (forM, when)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Vector (Vector)
import Data.Vector qualified as Vector

import ExactFR.ExposingProgram (scaleToOne)
import ExactFR.LinearAlgebra
import ExactFR.Restrict
import ExactFR.Sdpa (SdpaMatrix, sdpaIdentity, sdpaText, showDecimal)
import ExactFR.Sparse
import ExactFR.Symmetry (SymmetryBasis (..), TransformedBlock (..))

data FeasibilityProgram = MkFeasibilityProgram
  { -- | The blocks of the program.
    components       :: [Component]
  , variables        :: [ProgramVariable]
    -- | x is this plus the sum of the solver's variables times their combinations and scales.
  , shift            :: IntMap Rational
  , constantMatrix   :: SdpaMatrix
    -- | One for each variable, scaled.
  , variableMatrices :: [SdpaMatrix]
    -- | Block of the problem -> the earlier block of which it is an exact copy.
  , copies           :: IntMap Int
  }

-- | Rows of one block of the problem, in the basis of the symmetries.
data Component = MkComponent
  { block :: Int
  , rows  :: [Int]
  }
  deriving stock (Eq, Show)

data ProgramVariable = MkProgramVariable
  { -- | Of the problem's variables.
    combination :: IntMap Rational
    -- | A power of 2, for a matrix whose Frobenius norm is about 1.
  , scale       :: Rational
  }

feasibilityProgram :: SymmetryBasis -> RestrictedProblem -> FeasibilityProgram
feasibilityProgram basis restricted = MkFeasibilityProgram
  { components = components
  , variables = zipWith MkProgramVariable basis.variables scales
  , shift = basis.shift
  , constantMatrix = gathered [ (b, block.constantMatrix) | (b, block) <- written ]
  , variableMatrices = zipWith (\scale -> IntMap.map (Map.map (scale *))) scales unscaled
  , copies = copies
  }
  where
    sizes = map (.size) (Vector.toList restricted.blocks)
    present = [ (b, size, block) | (b, size, block)
              <- zip3 [0 ..] sizes (Vector.toList basis.blocks), size > 0 ]
    copies = copiesAmong
      [ (b, (size, block.constantMatrix, block.variableMatrices)) | (b, size, block) <- present ]
    written = [ (b, block) | (b, _, block) <- present, IntMap.notMember b copies ]
    components =
      [ MkComponent { block = b, rows = rows }
      | (b, size, block) <- present, IntMap.notMember b copies
      , rows <- connected size (concatMap Map.keys
        (block.constantMatrix : IntMap.elems block.variableMatrices)) ]

    -- where a row of the problem's block is in the program: the block and the row
    places = Map.fromList
      [ ((component.block, row), (c, i))
      | (c, component) <- zip [0 ..] components, (i, row) <- zip [0 ..] component.rows ]
    gathered byBlock = IntMap.fromListWith Map.union
      [ (c, Map.singleton (min i i', max i i') value)
      | (b, entries) <- byBlock, ((row, column), value) <- Map.toList entries, value /= 0
      , let (c, i) = places Map.! (b, row), let (_, i') = places Map.! (b, column) ]
    unscaled =
      [ gathered [ (b, entries) | (b, block) <- written
                 , Just entries <- [IntMap.lookup j block.variableMatrices] ]
      | (j, _) <- zip [0 ..] basis.variables ]
    scales = map scaleToOne unscaled

-- | For each number whose value has occurred before, the number of the first occurrence.
copiesAmong :: Ord a => [(Int, a)] -> IntMap Int
copiesAmong = go Map.empty
  where
    go _ [] = IntMap.empty
    go seen ((b, value) : rest) = case Map.lookup value seen of
      Just earlier -> IntMap.insert b earlier (go seen rest)
      Nothing -> go (Map.insert value b seen) rest

-- | The connected sets of so many rows, for matrices with entries at these places. The sets and the
-- rows in them are in increasing order.
connected :: Int -> [(Int, Int)] -> [[Int]]
connected size places = IntMap.elems $ IntMap.fromListWith (flip (++))
  [ (firstOf joined row, [row]) | row <- [0 .. size - 1] ]
  where
    -- each row points to a smaller one of its set, and the first one to itself
    joined = foldl' join (IntMap.fromList [ (row, row) | row <- [0 .. size - 1] ]) places
    firstOf pointers row =
      let next = pointers IntMap.! row in if next == row then row else firstOf pointers next
    join pointers (row, column) =
      let a = firstOf pointers row
          b = firstOf pointers column
      in if a == b then pointers else IntMap.insert (max a b) (min a b) pointers

numRows :: FeasibilityProgram -> Int
numRows program = sum (map (length . (.rows)) program.components)

traceOf :: SdpaMatrix -> Rational
traceOf matrix = sum [ value | block <- IntMap.elems matrix, ((i, j), value) <- Map.toList block
                     , i == j ]

-- | The program as SDPA's text, with this many decimal digits and this reserve. The variables are
-- those of the program and then s.
feasibilityProgramText :: Int -> Rational -> FeasibilityProgram -> LazyByteString.ByteString
feasibilityProgramText digits reserve program = sdpaText digits sizes
  (map (showDecimal digits) (costs ++ [1 - reserve * fromIntegral (numRows program)]))
  (IntMap.map (Map.map negate) program.constantMatrix : program.variableMatrices
    ++ [sdpaIdentity sizes])
  where
    sizes = map (length . (.rows)) program.components
    costs = [ negate reserve * traceOf matrix | matrix <- program.variableMatrices ]

-- | The x of the problem from the solver's variables, without s.
variablesFrom :: FeasibilityProgram -> [Rational] -> IntMap Rational
variablesFrom program values = IntMap.filter (/= 0) $ IntMap.unionsWith (+) $
  program.shift
  : [ IntMap.map (* (variable.scale * value)) variable.combination
    | (variable, value) <- zip program.variables values ]

-- | tr (M(x) + s 1) over the blocks of the program, for the solver's variables and s. (Times the
-- reserve, this is what the reserve costs.)
traceOfSolution :: FeasibilityProgram -> [Rational] -> Rational -> Rational
traceOfSolution program values s =
  traceOf program.constantMatrix + sum (zipWith (*) (map traceOf program.variableMatrices) values)
  + s * fromIntegral (numRows program)

-- | The Y of the restricted problem from the blocks of the solver's Y': the reserve is added,
-- copies share the block of which they are copies, and T Y T^T undoes the change of the basis.
proposedDual
  :: RestrictedProblem -> SymmetryBasis -> FeasibilityProgram -> Rational -> [[[Rational]]]
  -> Either String (Vector [[Rational]])
proposedDual restricted basis program reserve solverBlocks = do
  when (map length solverBlocks /= map (length . (.rows)) program.components) $
    Left "the solver's Y has other blocks than the program"
  Vector.fromList <$> forM (zip3 [0 ..] (Vector.toList restricted.blocks)
    (Vector.toList basis.blocks)) dualOfBlock
  where
    -- block of the problem -> its entries
    entriesOf :: IntMap (Map (Int, Int) Rational)
    entriesOf = IntMap.fromListWith Map.union
      [ (component.block, Map.fromList
          [ ((row, column), if row == column then value + reserve else value)
          | (row, values) <- zip component.rows matrix
          , (column, value) <- zip component.rows values ])
      | (component, matrix) <- zip program.components solverBlocks ]
    numCopies = IntMap.fromListWith (+) [ (original, 1) | original <- IntMap.elems program.copies ]

    dualOfBlock (b, block, transformedBlock)
      | size == 0 = Right []
      | otherwise = case transformedBlock.transformation of
          Nothing -> Right inBasis
          Just t -> do
            half <- orMessage (multiply (fromRows size size t) (fromRows size size inBasis))
            toRows <$> orMessage (multiply half (fromRows size size (transposeRows size t)))
      where
        size = block.size
        original = IntMap.findWithDefault b b program.copies
        entries = IntMap.findWithDefault Map.empty original entriesOf
        share = fromInteger (1 + IntMap.findWithDefault 0 original numCopies)
        inBasis =
          [ [ Map.findWithDefault 0 (i, j) entries / share | j <- [0 .. size - 1] ]
          | i <- [0 .. size - 1] ]
