{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | The ways to turn the solver's numbers into rational directions. Nothing here is trusted: every
-- direction is only a candidate until 'ExactFR.Replay.tryExposingStep' has accepted it.
--
-- The solver's direction d has a matrix D(d) with some eigenvalues near zero. To round d alone
-- would make these a little negative. So the kernel of D(d) is guessed first, as an exact subspace,
-- in one of three ways. The directions whose matrices vanish on it form an exact subspace L of U,
-- and d is then rounded within L.
module ExactFR.CandidateDirections
  ( SolvedProgram (..)
  , Candidate (..)
  , roundedDirection
  , coordinateCandidates
  , coordinateReport
  , blockCandidates
  , blockReport
  , spectrumCandidates
  ) where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (intercalate, sortBy, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..), comparing)
import Data.Ratio (denominator, numerator)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Vector.Storable qualified as Storable

import ExactFR.DirectionMatrix
import ExactFR.ExposingProgram (ExposingProgram (..), ProgramBlock (..), scaledForm)
import ExactFR.Float (rightSingular, symmetricEigen)
import ExactFR.LinearAlgebra
import ExactFR.Propagate (DirectionSpace (..))
import ExactFR.Rounding (rationalRowEchelon, roundTo)
import ExactFR.Sparse (identityRows)
import ExactFR.Types

-- | An auxiliary program and the solver's result.
data SolvedProgram = MkSolvedProgram
  { matrix       :: DirectionMatrix
    -- | U.
  , space        :: DirectionSpace
  , program      :: ExposingProgram
    -- | The coefficients of the scaled basis of U.
  , coefficients :: Vector Rational
  }

data Candidate = MkCandidate
  { direction   :: Direction
    -- | How it was found, for the log.
  , description :: String
  }

-- | The components of the direction with these coefficients.
components :: SolvedProgram -> Vector Rational -> IntMap Rational
components solved coefficients = IntMap.filter (/= 0) $ IntMap.fromList
  [ (c, sum
      [ value * (solved.program.scales Vector.! j) * a
      | (j, value) <- IntMap.toList row, let a = coefficients Vector.! j, a /= 0 ])
  | (c, row) <- zip [0 ..] (Vector.toList solved.space.basisRows) ]

candidate :: SolvedProgram -> Vector Rational -> String -> Candidate
candidate solved coefficients description = MkCandidate
  { direction = IntMap.fromList
      [ (solved.matrix.variables Vector.! c, d)
      | (c, d) <- IntMap.toList (components solved coefficients) ]
  , description = description }

-- | The solver's coefficients rounded to multiples of 2^-bits.
roundedDirection :: SolvedProgram -> Int -> Candidate
roundedDirection solved bits =
  candidate solved (Vector.map (roundTo bits) solved.coefficients) ("direct rounding in U to 2^-"
    ++ show bits)

-- ------------------------------------------------------------ the subspace L

-- | A subspace L of U.
data Solutions = MkSolutions
  { -- | For each coefficient of U's scaled basis, its values on the basis vectors of L.
    basisRows        :: [[Rational]]
    -- | The coefficients that are coordinates of L: on them the basis is the identity.
  , freeCoefficients :: [Int]
  }

-- | The directions of U for which these forms in the coefficients vanish. (If a prime loses an
-- equation, L is too large, which the exact test of a candidate finds out.) 'Left': why there is no
-- useful L.
solutionsOf :: SolvedProgram -> [LinearForm] -> Either String Solutions
solutionsOf solved equations
  | null equations = Left "no equations"
  | otherwise = do
      let allEquations = Vector.fromList equations
          dimension = solved.space.dimension
          prime = solved.matrix.prime
      pivots <- orMessage $
        pivotsModP prime (length equations) dimension (residueEntries prime equations)
      let rank = length pivots.rows
      if rank >= dimension
        then Left ("L = 0 (" ++ show (length equations) ++ " equations of rank " ++ show rank
          ++ " mod p)")
        else nullSpaceOf dimension
          [ [ IntMap.findWithDefault 0 j (allEquations Vector.! i) | j <- [0 .. dimension - 1] ]
          | i <- pivots.rows ]

-- | The null space of independent rows of this length.
nullSpaceOf :: Int -> [[Rational]] -> Either String Solutions
nullSpaceOf dimension rows = do
  let rank = length rows
      equations = fromRows rank dimension rows
  basis <- orMessage (nullSpace equations)
  (_, pivots) <- orMessage (reducedRowEchelon equations)
  if basis.numColumns == dimension - rank
    then Right MkSolutions
      { basisRows = toRows basis
      , freeCoefficients = filter (`IntSet.notMember` IntSet.fromList pivots) [0 .. dimension - 1] }
    else Left ("the null space has dimension " ++ show basis.numColumns ++ ", not "
      ++ show (dimension - rank))

-- | The direction in L with these values of the free coefficients.
inSolutions :: SolvedProgram -> Solutions -> [Rational] -> String -> Candidate
inSolutions solved solutions values =
  candidate solved (Vector.fromList [ sum (zipWith (*) row values) | row <- solutions.basisRows ])

-- | The solver's direction moved into L, with rounded coordinates and with exact ones.
nearestIn :: SolvedProgram -> Solutions -> String -> [Candidate]
nearestIn solved solutions description =
  [ inSolutions solved solutions (map (roundTo bits) free)
      (description ++ ", coefficients rounded to 2^-" ++ show bits)
  | bits <- [24, 48] ]
  ++ [inSolutions solved solutions free (description ++ ", exact coefficients")]
  where free = map (solved.coefficients Vector.!) solutions.freeCoefficients

showDimension :: Solutions -> String
showDimension solutions = "dim L " ++ show (length solutions.freeCoefficients)

-- ------------------------------------------------------------ kernels spanned by rows

-- | The kernel of D(d) as a set of rows: those whose diagonal entries are negligible. The diagonal
-- is exact, so this works also when the eigenvalues spread over more orders of magnitude than
-- double precision resolves.
coordinateCandidates :: SolvedProgram -> [Candidate]
coordinateCandidates solved = concat
  [ nearestIn solved solutions $
      "coordinate kernel at diagonal gap 1e" ++ showDecades cut.decades ++ ", kept "
      ++ show (map length cut.kept) ++ ", " ++ showDimension solutions
  | cut <- diagonalCuts solved, Right solutions <- [solutionsVanishingOn solved cut.kept] ]

-- | What 'coordinateCandidates' saw, for the log.
coordinateReport :: SolvedProgram -> String
coordinateReport solved = case diagonalCuts solved of
  [] -> "no diagonal gap of 2 decades"
  cuts -> intercalate "; "
    [ "gap 1e" ++ showDecades cut.decades ++ " kept " ++ show (map length cut.kept) ++ ": "
      ++ either id showDimension (solutionsVanishingOn solved cut.kept)
    | cut <- cuts ]

showDecades :: Double -> String
showDecades decades = show (round decades :: Int)

-- | The directions for which these rows of each block vanish.
solutionsVanishingOn :: SolvedProgram -> [[Int]] -> Either String Solutions
solutionsVanishingOn solved kept = solutionsOf solved
  [ equation
  | (b, rows, size) <- zip3 [0 ..] kept (Vector.toList solved.matrix.blockSizes)
  , row <- rows, column <- [0 .. size - 1]
  , let equation = scaled (entryAt solved.matrix b row column)
  , not (IntMap.null equation) ]
  where scaled = scaledForm solved.space solved.program

-- | A gap between the diagonal entries of D(d).
data Cut = MkCut
  { decades :: Double
    -- | For each block, the rows with entries below the gap.
  , kept    :: [[Int]]
  }

-- | At the three largest gaps of at least two decades. The entries are compared with the largest
-- one of all blocks: in a block that is kept whole they are only rounding errors, and must not be
-- taken for more. A row whose entry is zero is always kept.
diagonalCuts :: SolvedProgram -> [Cut]
diagonalCuts solved =
  [ MkCut { decades = decades, kept = map (map fst . filter ((< threshold) . snd)) logarithms }
  | (decades, threshold) <- take 3 (sortBy (comparing (Down . fst)) gaps) ]
  where
    direction = components solved solved.coefficients
    diagonal =
      [ [ sum (IntMap.intersectionWith (*) (entryAt solved.matrix b i i) direction)
        | i <- [0 .. size - 1] ]
      | (b, size) <- zip [0 ..] (Vector.toList solved.matrix.blockSizes) ]
    largest = maximum (0 : concat diagonal)
    logarithms =
      [ [ (i, if largest > 0 then log10 (value / largest) else -1 / 0)
        | (i, value) <- zip [0 ..] values ]
      | values <- diagonal ]
    sorted = sortBy (comparing Down) [ l | l <- map snd (concat logarithms), l > -1000 ]
    gaps = [ (a - b, (a + b) / 2) | (a, b) <- zip sorted (drop 1 sorted), a - b >= 2 ]

-- | log10 of a rational, without overflow; -1e9 if it is not positive.
log10 :: Rational -> Double
log10 q
  | q <= 0 = -1e9
  | otherwise = (log mantissa + fromIntegral exponent2 * log 2) / log 10
  where
    exponent2 = floorLog2 (numerator q) - floorLog2 (denominator q)
    mantissa = fromRational (q / 2 ^^ exponent2) :: Double
    floorLog2 :: Integer -> Int
    floorLog2 n = length (takeWhile (>= 2) (iterate (`div` 2) n))

-- ------------------------------------------------------------ the spectrum

-- | The eigenvalues and eigenvectors of D(d) in one block of the program, in double precision.
data Spectrum = MkSpectrum
  { programBlock :: Int
  , kind         :: ProgramBlock
  , size         :: Int
    -- | Increasing.
  , eigenvalues  :: [Double]
  , eigenvectors :: [Storable.Vector Double]
  }

-- | In all blocks but the one that stands for vanishing blocks.
spectra :: SolvedProgram -> [Spectrum]
spectra solved =
  [ MkSpectrum
      { programBlock = b, kind = kind, size = size
      , eigenvalues = Storable.toList values, eigenvectors = vectors }
  | (b, (kind, size)) <- zip [0 ..] (Vector.toList solved.program.blocks), kind /= ZeroBlock
  , let (values, vectors) = symmetricEigen size (numericalMatrix b size) ]
  where
    coefficients = map fromRational (Vector.toList solved.coefficients) :: [Double]
    numericalMatrix b size = Storable.accum (+) (Storable.replicate (size * size) 0) $ concat
      [ (i * size + k, a * value) : [ (k * size + i, a * value) | i /= k ]
      | (a, m) <- zip coefficients (Vector.toList (numericalMatrices solved)), a /= 0
      , (i, k, value) <- IntMap.findWithDefault [] b m ]

-- | For each scaled basis vector of U, the entries of its matrix in each block of the program.
numericalMatrices :: SolvedProgram -> Vector (IntMap [(Int, Int, Double)])
numericalMatrices solved = Vector.map (IntMap.map inDouble) solved.program.matrices
  where inDouble entries = [ (i, k, fromRational value) | ((i, k), value) <- Map.toList entries ]

-- ------------------------------------------------------------ kernels block by block

-- | The kernel of D(d) in each block, from the block's spectrum: it is cut at a gap of at least two
-- decades. The eigenvectors above the gap span the range. If its reduced echelon basis has entries
-- that are near rationals with small denominators, the kernel is the exact complement of the range.
-- A block without a gap, or whose range is not recognized, is kept whole.
--
-- This finds kernels that are not spanned by rows, and works also if the gap of each block is clear
-- but the scales of the blocks overlap.
blockCandidates :: SolvedProgram -> [Candidate]
blockCandidates solved = concat
  [ nearestIn solved solutions ("block kernels (" ++ description ++ "), "
    ++ showDimension solutions)
  | (description, kernels) <- blockKernels solved
  , Right solutions <- [solutionsWithKernels solved kernels] ]

-- | What 'blockCandidates' saw, for the log.
blockReport :: SolvedProgram -> String
blockReport solved = case blockKernels solved of
  [] -> "no block with a gap of 2 decades"
  found -> intercalate "; "
    [ description ++ ": " ++ either id showDimension (solutionsWithKernels solved kernels)
    | (description, kernels) <- found ]

-- | For some blocks of the problem, vectors that span a subspace, by their components that are not
-- zero.
type BlockKernels = IntMap [[(Int, Rational)]]

-- | The directions with D(d) v = 0 for these vectors.
solutionsWithKernels :: SolvedProgram -> BlockKernels -> Either String Solutions
solutionsWithKernels solved kernels = solutionsOf solved
  [ equation
  | (b, vectors) <- IntMap.toList kernels
  , vector <- vectors, row <- [0 .. solved.matrix.blockSizes Vector.! b - 1]
  , let form = IntMap.unionsWith (+)
          [ IntMap.map (* v) (entryAt solved.matrix b row column) | (column, v) <- vector ]
        equation = scaled form
  , not (IntMap.null equation) ]
  where scaled = scaledForm solved.space solved.program

-- | Guesses of all kernels, with a description, for two rules to choose the gap and two bounds on
-- the denominators.
blockKernels :: SolvedProgram -> [(String, BlockKernels)]
blockKernels solved =
  [ ( rule ++ ", denominators <= " ++ show maxDenominator ++ ", ranks " ++ show ranks
        ++ (if null unrecognized then ""
            else ", range not recognized in " ++ show (length unrecognized)
              ++ " block(s), kept whole")
    , IntMap.fromList [ (b, either (const (wholeBlock n)) id kernel)
                      | ((b, n, _, _), kernel) <- zip blocks kernels ] )
  | (rule, rankOf) <- [("largest gap per block", largestGap), ("first gap per block", firstGap)]
  , maxDenominator <- [64, 4096]
  , let ranks = [ rankOf (gapsOf values) | (_, _, values, _) <- blocks ]
        kernels = [ complement maxDenominator n (take rank vectors)
                  | ((_, n, _, vectors), rank) <- zip blocks ranks ]
        unrecognized = [ () | Left () <- kernels ]
  , or [ rank > 0 | (rank, Right _) <- zip ranks kernels ] ]
  where
    -- the block of the problem, its size, and the eigenvalues with their vectors, decreasing
    blocks =
      [ (b, spectrum.size, reverse spectrum.eigenvalues, reverse spectrum.eigenvectors)
      | spectrum <- spectra solved, DirectionBlock b <- [spectrum.kind] ]
    largest = maximum (0 : concat [ take 1 values | (_, _, values, _) <- blocks ])

    -- the size of each gap and the rank above it, among eigenvalues that are not negligible
    gapsOf values =
      [ (logBase 10 ratio, rank)
      | (rank, (a, b)) <- zip [1 ..] (zip values (drop 1 values ++ [0]))
      , let ratio = a / max b (largest * 1e-15), a > largest * 1e-12, ratio >= 100 ]
    largestGap, firstGap :: [(Double, Int)] -> Int
    largestGap gaps = if null gaps then 0 else snd (maximum gaps)
    firstGap gaps = if null gaps then 0 else minimum (map snd gaps)

    wholeBlock n = [ [(i, 1)] | i <- [0 .. n - 1] ]

    -- the complement of the span of these vectors with n components, or Left if it is not
    -- recognized
    complement maxDenominator n range
      | null range = Right (wholeBlock n)
      | length range >= n = Right []
      | otherwise = case rationalRowEchelon maxDenominator (map Storable.toList range) of
          Nothing -> Left ()
          Just (rows, pivots) -> Right
            [ (free, 1) : [ (pivot, negate x) | (row, pivot) <- zip rows pivots
                          , let x = row !! free, x /= 0 ]
            | free <- [0 .. n - 1], free `notElem` pivots ]

-- ------------------------------------------------------------ one gap for all blocks

-- | The kernel of D(d) in all blocks together, cut at one of the largest gaps of the whole
-- spectrum. It stays numerical. L is the null space of the linear map from the coefficients to D(d)
-- K, whose equations are recognized as rationals with small denominators.
spectrumCandidates :: SolvedProgram -> [Candidate]
spectrumCandidates solved =
  [ inSolutions solved solutions (map (roundTo bits . toRational . (coefficients Storable.!))
    solutions.freeCoefficients)
      (description ++ ", coefficients rounded to 2^-" ++ show bits)
  | (above, below, ratio) <- gaps
  , (solutions, description) <- solutionsAt (sqrt (above * max below 1e-300)) ratio
  , bits <- [12, 24, 40] ]
  where
    dimension = solved.program.dimension
    coefficients :: Storable.Vector Double
    coefficients = Storable.fromList (map fromRational (Vector.toList solved.coefficients))
    allSpectra = spectra solved
    sizes = sortBy (comparing Down) (concatMap (map abs . (.eigenvalues)) allSpectra)
    largest = maximum (0 : take 1 sizes)
    gaps = take 4 $ sortOn (\(_, _, ratio) -> Down ratio)
      [ (a, b, ratio)
      | (a, b) <- zip sizes (drop 1 sizes)
      , let ratio = a / max b 1e-300, a > largest * 1e-13, ratio > 30 ]

    solutionsAt threshold ratio =
      [ (solutions, "kernel at eigenvalue gap x1e"
        ++ show (floor (logBase 10 (max ratio 1e-300)) :: Int)
          ++ ", " ++ showDimension solutions ++ " (codim " ++ show codimension
          ++ " in U, denominators <= " ++ show maxDenominator ++ ")")
      | not (null mapRows), codimension <- codimensions, codimension < dimension
      , (solutions, maxDenominator) <- recognized codimension ]
      where
        -- the components of D(u_j) v, for each v of the numerical kernel, as functions of j
        mapRows = concat
          [ [ [ image Storable.! i | image <- images ] | i <- [0 .. spectrum.size - 1] ]
          | spectrum <- allSpectra
          , (value, vector) <- zip spectrum.eigenvalues spectrum.eigenvectors, abs value < threshold
          , let images =
                  [ timesVector spectrum m vector
                  | m <- Vector.toList (numericalMatrices solved) ] ]
        (singular, rightVectors) =
          rightSingular (length mapRows) dimension (Storable.fromList (concat mapRows))
        singularValues = Storable.toList singular
        top = maximum (0 : take 1 singularValues)
        -- the number of equations, from the gaps between the singular values
        codimensions = [ 0 | top < 1e-9 ] ++ take 2
          [ rank
          | (gap, rank) <- sortBy (comparing (Down . fst))
              [ (a / max b 1e-300, rank)
              | (rank, (a, b)) <- zip [1 ..] (zip singularValues (drop 1 singularValues))
              , b < 1e-3 * top ]
          , gap > 30 ]
        recognized :: Int -> [(Solutions, Integer)]
        recognized 0 = [(MkSolutions (identityRows dimension) [0 .. dimension - 1], 0)]
        recognized codimension = maybe [] pure $ listToMaybe
          [ (solutions, maxDenominator)
          | maxDenominator <- [16, 1000, 1000000]
          , Just (equations, _) <-
              [rationalRowEchelon maxDenominator
                (map Storable.toList (take codimension rightVectors))]
          , Right solutions <- [nullSpaceOf dimension equations] ]

    timesVector spectrum m vector = Storable.accum (+) (Storable.replicate spectrum.size 0) $ concat
      [ (i, value * (vector Storable.! k)) : [ (k, value * (vector Storable.! i)) | i /= k ]
      | (i, k, value) <- IntMap.findWithDefault [] spectrum.programBlock m ]
