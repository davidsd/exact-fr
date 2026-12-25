{-# LANGUAGE OverloadedLists     #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | Small problems that show each way in which a reduction can end.
module Toy
  ( twoSteps
  , noDualSolution
  , commonKernel
  , problemOf
  , writeToyProblem
  ) where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector (Vector)
import Data.Vector qualified as Vector

import System.OsPath (OsPath)

import ExactFR

-- | Eight variables and three blocks. In block A the matrices are T^T M T with a unimodular T,
-- and below E_ij is the symmetric matrix with 1 at (i, j) and (j, i).
--
-- * <F_0, Y> = 0 removes the first row of A and the only row of C; only then does
--   <F_1, Y> = 0, with F_1 = E_11 + E_02, remove the second row of A. This leaves one row of A
--   and block B.
-- * On these rows F_3 = 2 F_2 and F_6 = F_2 + F_5, and so are the coefficients of the
--   objective.
-- * F_4 = E_01 vanishes on these rows, and x_7 does not appear anywhere.
twoSteps :: Problem
twoSteps = problemOf 8 3 [(2, 1), (3, 2), (5, 1), (6, 2)]
  [ ("A", 3, inA [MkEntry 2 2 1], IntMap.map inA
      [ (0, [MkEntry 0 0 1]), (1, [MkEntry 0 2 1, MkEntry 1 1 1]), (2, [MkEntry 2 2 1])
      , (3, [MkEntry 0 1 1, MkEntry 2 2 2]), (4, [MkEntry 0 1 1])
      , (6, [MkEntry 0 1 1, MkEntry 2 2 1]) ])
  , ("B", 2, [MkEntry 0 1 0.5],
      [ (2, [MkEntry 0 0 1]), (3, [MkEntry 0 0 2]), (5, [MkEntry 1 1 1])
      , (6, [MkEntry 0 0 1, MkEntry 1 1 1]) ])
  , ("C", 1, [], [(0, [MkEntry 0 0 1])]) ]
  where
    inA entries =
      [ MkEntry i j value | i <- [0 .. 2], j <- [i .. 2]
      , let value = sum
              [ v * (t a i * t b j + if a == b then 0 else t b i * t a j)
              | MkEntry a b v <- entries ] ]
    -- T: ones on the diagonal and next to it above
    t :: Int -> Int -> Rational
    t i j = if j == i || j == i + 1 then 1 else 0

-- | Minimize -x with x >= 0: the dual asks for Y = -1.
noDualSolution :: Problem
noDualSolution = problemOf 1 0 [(0, -1)] [("P", 1, [], [(0, [MkEntry 0 0 1])])]

-- | Minimize x with x >= 1, in a block whose second row has no entries at all: the vector (0, 1)
-- is a common null vector of all matrices and is set aside.
commonKernel :: Problem
commonKernel = problemOf 1 0 [(0, 1)] [("P", 2, [MkEntry 0 0 (-1)], [(0, [MkEntry 0 0 1])])]

-- | The number of variables, the constant and the coefficients of the objective, and per block
-- its name, its size, F_0 and the F_k.
problemOf :: Int -> Rational -> IntMap Rational -> [(Text, Int, [Entry], IntMap [Entry])] -> Problem
problemOf variables constant coefficients blocks = either (error . show) id $ do
  built <- traverse (\(name, size, f0, fs) -> mkBlock name (numbered name size) f0 fs) blocks
  mkProblem (numbered "x" variables) constant coefficients (Vector.fromList built)
  where
    numbered :: Text -> Int -> Vector Text
    numbered stem n = Vector.generate n (\i -> stem <> Text.pack (show i))

writeToyProblem :: OsPath -> Problem -> IO ()
writeToyProblem = writeProblem
