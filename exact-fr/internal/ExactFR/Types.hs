{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | The data of exact-fr: problems, steps and certificates, as docs/formats.md describes them.
--
-- The program is
--
-- > minimize  c_0 + sum_k c_k x_k  such that  F_0 + sum_k x_k F_k is positive semidefinite,
--
-- with symmetric matrices in blocks. Its dual asks for a positive semidefinite Y with <F_k, Y> =
-- c_k for every k. Variables, blocks, rows and columns are counted from 0.
--
-- Names and labels are the bytes of the file, so that the hashes see them unchanged.
module ExactFR.Types
  ( -- * Problems
    Problem (..)
  , numVariables
  , numBlocks
  , hasObjective
  , Sense (..)
  , Block (..)
  , SymmetricMatrix
  , Entry (..)
  , ProblemFile (..)
    -- * Subspaces
  , SparseMatrix (..)
  , Subspace
  , dimensions
  , totalDimension
    -- * Steps
  , Direction
  , Step (..)
  , Kernel (..)
  , CommonKernel (..)
    -- * Certificates
  , Certificate (..)
  , Start (..)
  , End (..)
  , showEnd
  , Witness (..)
  , Outcome (..)
  , noOutcome
  , Bound (..)
  , Point (..)
    -- * Precisions
  , Precision (..)
  , decimalDigits
  ) where

import Data.ByteString (ByteString)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector (Vector)
import Data.Vector qualified as Vector

data Problem = MkProblem
  { -- | The SHA-256 of the bytes of its file, by which a certificate names the problem.
    hash              :: ByteString
  , sense             :: Sense
  , variableNames     :: Vector ByteString
    -- | The number of each name.
  , variableIndex     :: Map ByteString Int
    -- | c_k, where it is not zero.
  , objective         :: IntMap Rational
    -- | c_0.
  , objectiveConstant :: Rational
  , blocks            :: Vector Block
    -- | The symmetries that the file claims: the number of a block and the rest of the line. They
    -- are parsed and tested where they are used ("ExactFR.Symmetry").
  , symmetryLines     :: [(Int, ByteString)]
  }
  deriving stock (Eq, Show)

numVariables :: Problem -> Int
numVariables problem = Vector.length problem.variableNames

numBlocks :: Problem -> Int
numBlocks problem = Vector.length problem.blocks

-- | Whether some c_k is not zero.
hasObjective :: Problem -> Bool
hasObjective problem = not (IntMap.null problem.objective)

data Sense
  = -- | Only a solution is asked for: there is no objective.
    Feasibility
  | Minimize
  deriving stock (Eq, Show)

data Block = MkBlock
  { name             :: ByteString
    -- | One for each row.
  , labels           :: Vector ByteString
  , size             :: Int
    -- | F_0.
  , constantMatrix   :: SymmetricMatrix
    -- | F_k, for each variable k that appears in the block.
  , variableMatrices :: IntMap SymmetricMatrix
  }
  deriving stock (Eq, Show)

-- | The nonzero entries with row <= column, in increasing order. (Not a 'Map', to save memory: a
-- problem can have millions of entries.)
type SymmetricMatrix = Vector Entry

-- | An entry of a matrix.
data Entry = MkEntry
  { row    :: Int
  , column :: Int
  , value  :: Rational
  }
  deriving stock (Eq, Ord, Show)

-- | A problem with what else its file says.
data ProblemFile = MkProblemFile
  { -- | The lines with other keys than those of the format: the key and the rest of the line.
    metadata :: [(ByteString, ByteString)]
  , problem  :: Problem
  }
  deriving stock (Eq, Show)

-- | A sparse matrix: row -> column -> nonzero value, counted from 0. A row of zeros is left out.
data SparseMatrix = MkSparseMatrix
  { numRows    :: Int
  , numColumns :: Int
  , entries    :: IntMap (IntMap Rational)
  }
  deriving stock (Eq, Show)

-- | A subspace for each block, by a basis: the columns of the block's matrix. The kept subspace is
-- called W in the comments, and the one that was set aside R.
type Subspace = Vector SparseMatrix

-- | The dimension in each block.
dimensions :: Subspace -> [Int]
dimensions = map (.numColumns) . Vector.toList

totalDimension :: Subspace -> Int
totalDimension = sum . dimensions

-- | A combination of the variables: k -> d_k, where it is not zero. Its matrix is
-- D(d) = sum_k d_k F_k.
type Direction = IntMap Rational

data Step
  = -- | W^T D(d) W is positive semidefinite and c.d <= 0, and W goes on to W K, where the columns
    -- of K are a basis of the kernel of W^T D(d) W. The kernel is 'Nothing' for a block in which
    -- nothing was left before the step.
    Expose Direction (Vector (Maybe Kernel))
  | -- | Common null vectors of all matrices are set aside, in the blocks that have some.
    Quotient (Vector (Maybe CommonKernel))
  deriving stock (Eq, Show)

-- | The kernel of a positive semidefinite matrix.
data Kernel = MkKernel
  { -- | Rows, increasing, on which the matrix is positive definite.
    pivotRows :: [Int]
    -- | The columns are a basis: the identity on the other rows, in increasing order.
  , basis     :: SparseMatrix
  }
  deriving stock (Eq, Show)

-- | The vectors on which all matrices W^T F_k W of a block vanish.
data CommonKernel = MkCommonKernel
  { -- | The columns are a basis. It has one row for each column of W, and is the identity on the
    -- rows of the deleted ones, in increasing order.
    basis          :: SparseMatrix
    -- | The columns of W that the step deletes, increasing: the others span a complement of the
    -- common kernel.
  , deletedColumns :: [Int]
  }
  deriving stock (Eq, Show)

data Certificate = MkCertificate
  { problemHash   :: ByteString
  , problemName   :: ByteString
    -- | The names of the problem's variables, by whose numbers the directions are stated.
  , variableNames :: Vector ByteString
    -- | Notes on how the certificate was made. They prove nothing.
  , provenance    :: [(ByteString, ByteString)]
  , start         :: Start
  , steps         :: [Step]
  , keptSubspace  :: Subspace
  , setAside      :: Subspace
    -- | The hash of the sum of the two subspaces.
  , faceHash      :: Maybe ByteString
    -- | The hash of the subspace that was set aside. It is stated only if no common null vector is
    -- left.
  , setAsideHash  :: Maybe ByteString
  , outcome       :: Outcome
  , end           :: End
  }
  deriving stock (Eq, Show)

-- | The subspace before the first step.
data Start = Whole | FromSubspace Subspace
  deriving stock (Eq, Show)

data End
  = -- | No further step can remove anything.
    Minimal Witness
  | -- | The last step has c.d < 0, so no Y satisfies the equations of the dual.
    DualInfeasible
  | -- | The reduction stopped before its end, and why.
    Unresolved Text
  | -- | The reduction is under way, or was interrupted.
    Unfinished
  | -- | No reduction was made.
    NotReduced
  deriving stock (Eq, Show)

-- | The end in words, without the witness.
showEnd :: End -> String
showEnd = \case
  Minimal _ -> "Minimal"
  DualInfeasible -> "DualInfeasible"
  Unresolved why -> "Unresolved: " ++ Text.unpack why
  Unfinished -> "not finished"
  NotReduced -> "NotReduced"

-- | Positive definite Y_b and y0 > 0 with sum_b <W^T F_{k,b} W, Y_b> = y0 c_k for every k. They
-- exclude a further exposing step. Without an objective, y0 = 1.
data Witness = MkWitness
  { y0       :: Rational
  , matrices :: Vector [[Rational]]
  }
  deriving stock (Eq, Show)

-- | What a certificate says beside its steps and its end.
data Outcome = MkOutcome
  { -- | A bound on the objective, or a proof that there is no x if there is no objective.
    bound       :: Maybe Bound
    -- | A proof that there is no x, whatever the objective: Y on the kept subspace.
  , infeasible  :: Maybe (Vector [[Rational]])
    -- | An x whose matrix is positive definite on the kept subspace.
  , pointOnKept :: Maybe Point
    -- | An x whose matrix is positive definite.
  , point       :: Maybe Point
  }
  deriving stock (Eq, Show)

noOutcome :: Outcome
noOutcome = MkOutcome { bound = Nothing, infeasible = Nothing, pointOnKept = Nothing
                      , point = Nothing }

-- | A solution of the dual on the kept subspace, and its value.
data Bound = MkBound
  { value :: Rational
  , dual  :: Vector [[Rational]]
  }
  deriving stock (Eq, Show)

-- | An x, by the names of the variables where it is not zero, and the value of the objective.
data Point = MkPoint
  { value       :: Rational
  , coordinates :: [(ByteString, Rational)]
  }
  deriving stock (Eq, Show)

-- | How precisely a solver computes, and how small the duality gap must be.
data Precision = MkPrecision
  { bits      :: Int
    -- | n for a gap of 10^-n.
  , gapDigits :: Int
  }
  deriving stock (Eq, Show)

-- | How many decimal digits to write for a solver that computes with so many bits: log10 2 of them,
-- and ten more.
decimalDigits :: Precision -> Int
decimalDigits precision = precision.bits * 30103 `div` 100000 + 10
