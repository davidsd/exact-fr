{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MagicHash             #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}
{-# LANGUAGE UnboxedSums           #-}
{-# LANGUAGE UnboxedTuples         #-}

-- | The matrix of a direction, W^T D(d) W, as a linear function of d, and what is computed first
-- from the restricted matrices W^T F_k W: their common null vectors, and a largest set of
-- independent ones.
--
-- Both computations are guided by ranks modulo a prime and finished with rationals: what holds
-- modulo the prime only is found out by an exact test, and the next prime is tried.
module ExactFR.DirectionMatrix
  ( -- * Independent variables
    IndependentVariables (..)
  , independentVariables
  , negatedObjective
    -- * The matrix
  , DirectionMatrix (..)
  , LinearForm
  , numDirections
  , directionMatrix
  , entryAt
  , substitute
    -- * Common null vectors
  , commonKernels
  , hasCommonNullVector
  , vanishesOn
    -- * Primes
  , defaultPrime
  , primes
  , residue
  , residueEntries
  , isNonzeroAfterSubstitution
  ) where

import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Ratio (denominator, numerator, (%))
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Vector.Storable qualified as Storable
import Data.Vector.Unboxed qualified as Unboxed
import Data.Vector.Unboxed.Mutable qualified as Mutable
import GHC.Exts (quotRemWord2#, timesWord2#, word64ToWord#, wordToWord64#)
import GHC.Num.Integer (integerRecipMod#)
import GHC.Word (Word64 (..))

import ExactFR.LinearAlgebra
import ExactFR.Parallel (filterInParallel, mapInParallel)
import ExactFR.Restrict (RestrictedBlock (..), RestrictedProblem (..), blockMatrices)
import ExactFR.Sparse (fromDense, transposeRows)
import ExactFR.Types

-- ------------------------------------------------------------ primes

-- | The largest prime below 2^62.
defaultPrime :: Word64
defaultPrime = 4611686018427387847

-- | The primes to try: the default one, and the next two below it.
primes :: [Word64]
primes = [defaultPrime, 4611686018427387817, 4611686018427387787]

-- | A rational modulo the prime. 'Nothing' if the prime divides the denominator.
residue :: Word64 -> Rational -> Maybe Word64
residue prime q
  | denominator q == 1 = Just top
  | otherwise = case integerRecipMod# (denominator q) (fromIntegral prime) of
      (# inverse | #) -> Just (multiplyModulo prime top (fromIntegral inverse))
      (# | _ #) -> Nothing
  where top = fromInteger (numerator q `mod` toInteger prime)

-- | The matrix with these rows modulo the prime, by its nonzero entries. An entry whose denominator
-- the prime divides is left out.
residueEntries :: Word64 -> [IntMap Rational] -> [(Int, Int, Word64)]
residueEntries prime rows =
  [ (row, column, r)
  | (row, values) <- zip [0 ..] rows, (column, q) <- IntMap.toList values
  , Just r <- [residue prime q], r /= 0 ]

-- | For x = B y, from the rows of B: whether a form in x is nonzero at y = (1, g, g^2, ...) modulo
-- the prime, for an arbitrary number g. Then it is not zero as a form in y. 'False' proves nothing:
-- this y can be a zero of the form, or the prime can divide a denominator. Both have a probability
-- of about 1/prime. For many forms, apply the function to the rows once.
isNonzeroAfterSubstitution :: Word64 -> Vector (IntMap Rational) -> LinearForm -> Bool
isNonzeroAfterSubstitution prime rowsOfB = case traverse (`valueAt` y) rowsOfB of
  Nothing -> const False
  Just x  -> \form -> maybe False (/= 0) (form `valueAt` x)
  where
    y = Vector.iterateN numColumns (multiplyModulo prime 3141592653589793238) 1
    numColumns = maximum $
      0 : [ j + 1 | Just (j, _) <- map IntMap.lookupMax (Vector.toList rowsOfB) ]
    valueAt form point = foldl' (addModulo prime) 0 <$> traverse
      (\(c, q) -> multiplyModulo prime (point Vector.! c) <$> residue prime q) (IntMap.toList form)

-- | a + b modulo the prime, for a and b below it. The primes are less than 2^62.
addModulo :: Word64 -> Word64 -> Word64 -> Word64
addModulo prime a b = if a + b >= prime then a + b - prime else a + b

-- | a b modulo the prime, for a and b below it.
multiplyModulo :: Word64 -> Word64 -> Word64 -> Word64
multiplyModulo (W64# prime) (W64# a) (W64# b) =
  case timesWord2# (word64ToWord# a) (word64ToWord# b) of
    (# high, low #) -> case quotRemWord2# high low (word64ToWord# prime) of
      (# _, r #) -> W64# (wordToWord64# r)

-- | Entries of many matrices modulo a prime: for each entry the number of its matrix, its row, its
-- column and its value. (Arrays, since a block of 800 rows has millions of entries.)
data Residues = MkResidues
  { matrices :: Unboxed.Vector Int
  , rows     :: Unboxed.Vector Int
  , columns  :: Unboxed.Vector Int
  , values   :: Unboxed.Vector Word64
  }

-- | 'Nothing' if the prime divides a denominator.
residues :: Word64 -> [(Int, [Entry])] -> Maybe Residues
residues prime numbered = runST $ do
  let count = sum (map (length . snd) numbered)
  matrices <- Mutable.new count
  rows <- Mutable.new count
  columns <- Mutable.new count
  values <- Mutable.new count
  let
    write !_ [] = pure True
    write i ((matrix, entry) : rest) = case residue prime entry.value of
      Nothing -> pure False
      Just value -> do
        Mutable.write matrices i matrix
        Mutable.write rows i entry.row
        Mutable.write columns i entry.column
        Mutable.write values i value
        write (i + 1) rest
  complete <- write 0 [ (matrix, entry) | (matrix, entries) <- numbered, entry <- entries ]
  if complete
    then Just <$> (MkResidues <$> Unboxed.unsafeFreeze matrices <*> Unboxed.unsafeFreeze rows
                   <*> Unboxed.unsafeFreeze columns <*> Unboxed.unsafeFreeze values)
    else pure Nothing

-- ------------------------------------------------------------ independent variables

-- | A largest set of variables whose restricted matrices, each with -c_k as one more entry, are
-- linearly independent. Every direction then has the same matrix D(d) and the same c.d as exactly
-- one direction in these variables alone.
data IndependentVariables = MkIndependentVariables
  { -- | Increasing.
    variables     :: [Int]
    -- | The prime with which they were found.
  , prime         :: Word64
    -- | How many variables were dependent modulo a prime tried before, but not over the rationals.
  , numCorrected  :: Int
    -- | Each other variable's matrix and -c_k as a combination of those of the independent
    -- variables. A variable for which both are zero is not listed.
  , combinations  :: ~(IntMap Direction)
  }

-- | -c_k for each variable k.
negatedObjective :: Problem -> IntMap Rational
negatedObjective problem = IntMap.map negate problem.objective

-- | From the primes to try and the -c_k (none without an objective). 'Left' if no prime was usable.
independentVariables
  :: [Word64] -> RestrictedProblem -> IntMap Rational -> Either String IndependentVariables
independentVariables primesToTry restricted objective = go primesToTry 0
  where
    -- Every variable's entries as one column: the objective is row 0, and the entries of the blocks
    -- follow.
    blocks = Vector.toList restricted.blocks
    offsets = scanl (\offset block -> offset + block.size * block.size) 1 blocks
    numRows = last offsets
    allColumns = IntMap.filter (not . null) $ IntMap.unionsWith (++) $
      IntMap.map (\c -> [ (0, c) | c /= 0 ]) objective
      : [ IntMap.map (map (\entry -> (offset + entry.row * block.size + entry.column, entry.value)))
            block.variableMatrices
        | (offset, block) <- zip offsets blocks ]
    candidates = Vector.fromList (IntMap.keys allColumns)

    -- the same entries, with the width of a row and the number of the first one, to be read in
    -- parallel
    sources = [ (k, [ MkEntry 0 0 c | c /= 0 ]) | (k, c) <- IntMap.toList objective ]
              : map (IntMap.toList . (.variableMatrices)) blocks
    places = (0, 1) : zip offsets (map (.size) blocks)

    go [] _ = Left "independent variables: no prime left"
    go (prime : rest) numCorrected = case sequence (mapInParallel (residues prime) sources) of
      Nothing -> go rest numCorrected
      Just parts -> do
        pivots <- orMessage (pivotsOf prime parts)
        let independent = map (candidates Vector.!) pivots.columns
            independentSet = IntSet.fromList independent
            dependent = filter (`IntSet.notMember` independentSet) (Vector.toList candidates)
            found combinations = MkIndependentVariables
              { variables = independent, prime = prime, numCorrected = numCorrected
              , combinations = combinations }
        if null dependent then Right (found IntMap.empty) else do
          combinations <- solveCombinations independent dependent pivots.rows
          let wrong = filterInParallel 8 (not . isExact) combinations
          if null wrong
            then Right (found (IntMap.fromList (map (fmap (IntMap.filter (/= 0))) combinations)))
            else go rest (numCorrected + length wrong)

    pivotsOf prime parts = pivotsModPSinglesFirst prime numRows (Vector.length candidates)
      (Storable.concat (zipWith rowNumbers places parts))
      (Storable.concat [ converted (fromIntegral . (position Unboxed.!)) part.matrices
                       | part <- parts ])
      (Storable.concat [ Storable.convert part.values | part <- parts ])
    rowNumbers (offset, width) part = Storable.convert $
      Unboxed.zipWith (\row column -> fromIntegral (offset + row * width + column))
        part.rows part.columns
    converted f = Storable.convert . Unboxed.map f
    -- the place of a variable among the candidates
    position = Unboxed.replicate (maximum (0 : map (+ 1) (Vector.toList candidates))) (-1 :: Int)
      Unboxed.// zip (Vector.toList candidates) [0 ..]

    -- The dependent variables as combinations of the independent ones, from the rows that raised
    -- the rank: there the matrix of the independent ones is invertible modulo the prime, hence over
    -- the rationals. A chosen row in which only one variable occurs says that its coefficient is
    -- zero in every combination, so the linear system is only for the other rows and variables.
    solveCombinations independent dependent chosenRows = do
      let chosen = IntSet.fromList chosenRows
          byRow = IntMap.fromListWith (++)
            [ (row, [k])
            | (k, column) <- IntMap.toList allColumns, (row, _) <- column
            , IntSet.member row chosen ]
          alone = IntSet.fromList [ k | [k] <- IntMap.elems byRow ]
          rowsLeft = IntMap.fromList (zip [ row | (row, _ : _ : _) <- IntMap.toList byRow ] [0 ..])
          unknowns = filter (`IntSet.notMember` alone) independent
          size = length unknowns
          columnOf k = IntMap.fromList
            [ (i, value) | (row, value) <- allColumns IntMap.! k
            , Just i <- [IntMap.lookup row rowsLeft] ]
          dense column = [ IntMap.findWithDefault 0 i column | i <- [0 .. size - 1] ]
          fromColumns ks = fromRows size (length ks)
            (transposeRows size (map (dense . columnOf) ks))
      solution <- if size == 0
        then Right (Just (fromRows 0 (length dependent) []))
        else orMessage (solve (fromColumns unknowns) (fromColumns dependent))
      case solution of
        Nothing -> Left
          "independent variables: a matrix is singular that is invertible modulo a prime"
        Just x -> Right
          [ (k, IntMap.fromList (zip unknowns coefficients))
          | (k, coefficients) <- zip dependent (transposeRows (length dependent) (toRows x)) ]

    -- whether the combination agrees in every row, and not only in the chosen ones
    isExact (k, combination) = combined == IntMap.fromList (allColumns IntMap.! k)
      where
        combined = IntMap.filter (/= 0) $ IntMap.unionsWith (+)
          [ IntMap.map (* c) (IntMap.fromList (allColumns IntMap.! j))
          | (j, c) <- IntMap.toList combination, c /= 0 ]

-- ------------------------------------------------------------ the matrix

-- | A linear function of a vector: the number of a component -> its coefficient, where not zero.
type LinearForm = IntMap Rational

-- | The entries of W^T D(d) W and the number -c.d as linear forms in the components of d along the
-- independent variables.
data DirectionMatrix = MkDirectionMatrix
  { blockSizes :: Vector Int
    -- | The variable of each component of d.
  , variables  :: Vector Int
    -- | For each block, the entries with row <= column that are not identically zero.
  , entries    :: Vector (Map (Int, Int) LinearForm)
    -- | -c.d, if there is an objective. It is treated as one more block of size 1.
  , objective  :: Maybe LinearForm
    -- | A prime with which the independent variables were found.
  , prime      :: Word64
  }

-- | The number of components of d.
numDirections :: DirectionMatrix -> Int
numDirections matrix = Vector.length matrix.variables

-- | From the restricted matrices, the -c_k, and the independent variables of the two.
directionMatrix :: RestrictedProblem -> IntMap Rational -> IndependentVariables -> DirectionMatrix
directionMatrix restricted objective independent = MkDirectionMatrix
  { blockSizes = Vector.map (.size) restricted.blocks
  , variables = Vector.fromList independent.variables
  , entries = Vector.fromList (mapInParallel blockForms (Vector.toList restricted.blocks))
  , objective = if IntMap.null objective then Nothing else Just (inComponents objective)
  , prime = independent.prime
  }
  where
    component = IntMap.fromList (zip independent.variables [0 ..])
    -- the values of the independent variables, by the numbers of the components
    inComponents :: IntMap a -> IntMap a
    inComponents byVariable = IntMap.fromList
      [ (c, value) | (k, value) <- IntMap.toList byVariable, Just c <- [IntMap.lookup k component] ]
    blockForms block = Map.fromListWith IntMap.union
      [ ((entry.row, entry.column), IntMap.singleton c entry.value)
      | (c, matrix) <- IntMap.toList (inComponents block.variableMatrices), entry <- matrix ]

-- | The entry of a block at this row and column, in any order.
entryAt :: DirectionMatrix -> Int -> Int -> Int -> LinearForm
entryAt matrix b row column =
  Map.findWithDefault IntMap.empty (min row column, max row column) (matrix.entries Vector.! b)

-- | The linear form in y, for x = B y: from the rows of B and the form in x.
--
-- The numbers in the basis of a null space can have hundreds of digits, and in one column mostly
-- the same denominator. So the sums are over integers, for one denominator per column, and each
-- number of the result is brought to lowest terms once. Applied to the rows alone, the function
-- finds the denominators once for all forms.
substitute :: Vector (IntMap Rational) -> LinearForm -> LinearForm
substitute rowsOfB = \form ->
  let formDenominator = foldl' lcm 1 (IntMap.map denominator form)
      sums = IntMap.unionsWith (+)
        [ IntMap.map (* numeratorOver formDenominator coefficient) (integerRows Vector.! c)
        | (c, coefficient) <- IntMap.toList form ]
  in IntMap.mapWithKey (\j n -> n % (formDenominator * denominators IntMap.! j))
       (IntMap.filter (/= 0) sums)
  where
    denominators = IntMap.unionsWith lcm (map (IntMap.map denominator) (Vector.toList rowsOfB))
    integerRows =
      Vector.map (IntMap.mapWithKey (\j -> numeratorOver (denominators IntMap.! j))) rowsOfB

-- | The numerator of a number for this denominator, a multiple of its own.
numeratorOver :: Integer -> Rational -> Integer
numeratorOver common x = numerator x * (common `quot` denominator x)

-- ------------------------------------------------------------ common null vectors

-- | For each block, the vectors v with W^T F_k W v = 0 for every k and for F_0, if there are some.
--
-- On such a v the matrix F_0 + sum_k x_k F_k vanishes for every x, and the equations of the dual
-- say nothing about the row and column of Y along v. The reduction sets v aside and goes on in a
-- complement. This does not mean that Y vanishes along v.
--
-- Both answers are proved: the basis is one of the whole common kernel, and 'Nothing' means that
-- the stacked matrices have full rank modulo a prime, hence over the rationals. 'Left' if no prime
-- decided.
commonKernels :: [Word64] -> RestrictedProblem -> Either String (Vector (Maybe CommonKernel))
commonKernels primesToTry restricted =
  Vector.fromList <$> sequence (mapInParallel (go primesToTry) (Vector.toList restricted.blocks))
  where
    go _ block | block.size == 0 = Right Nothing
    go [] _ = Left "common null vectors: no prime left"
    go (prime : rest) block = testCommonKernel prime block >>= \case
      PrimeUndecided -> go rest block
      NoCommonKernel -> Right Nothing
      HasCommonKernel kernel -> Right (Just kernel)

-- | Whether some block has a common null vector. Exact.
hasCommonNullVector :: RestrictedProblem -> Either String Bool
hasCommonNullVector restricted = Vector.any isJust <$> commonKernels primes restricted

-- | Whether F R = 0, for the symmetric matrix F with these entries.
vanishesOn :: SparseMatrix -> [Entry] -> Bool
vanishesOn r entries = all (all (== 0)) (IntMap.fromListWith (IntMap.unionWith (+))
  (concatMap products entries))
  where
    products entry =
      timesRow entry.row entry.value entry.column
      ++ (if entry.row == entry.column then [] else timesRow entry.column entry.value entry.row)
    timesRow i value j = [ (i, IntMap.map (value *) row) | Just row <- [IntMap.lookup j r.entries] ]

data CommonKernelTest
  = -- | The prime divides a denominator, or the rank modulo it is too small.
    PrimeUndecided
  | NoCommonKernel
  | HasCommonKernel CommonKernel

testCommonKernel :: Word64 -> RestrictedBlock -> Either String CommonKernelTest
testCommonKernel prime block = case rankOfStack prime block of
  Nothing -> Right PrimeUndecided
  Just rank
    | rank == size -> Right NoCommonKernel
    | otherwise -> do
        rows <- independentRows rank (8 * size)
        if length rows == size then Right NoCommonKernel else do
          let sample = fromRows (length rows) size
                [ [ IntMap.findWithDefault 0 column row | column <- [0 .. size - 1] ]
                | row <- rows ]
          (_, pivots) <- orMessage (reducedRowEchelon sample)
          nullVectors <- orMessage (nullSpace sample)
          let dimension = size - length rows
              basis = fromDense size dimension nullVectors
              pivotSet = IntSet.fromList pivots
              deletedColumns = filter (`IntSet.notMember` pivotSet) [0 .. size - 1]
          Right $ if length deletedColumns == dimension && all (vanishesOn basis) matrices
            then HasCommonKernel MkCommonKernel { basis = basis, deletedColumns = deletedColumns }
            else PrimeUndecided
  where
    size = block.size
    matrices = blockMatrices block

    -- Independent rows of the stacked matrices. They are looked for in a sample (whole matrices at
    -- equal distances) that grows until its rank is that of the stack: the null space of the sample
    -- is then the common kernel.
    independentRows rank wantedRows = do
      let distance = max 1 (length matrices * max 1 (numStackRows `div` length matrices)
            `div` wantedRows)
          sample = [ matrix | (i, matrix) <- zip [0 ..] matrices, i `mod` distance == 0 ]
          rows = Vector.fromList (concatMap (IntMap.elems . fullRows) sample)
          entries = residueEntries prime (Vector.toList rows)
      pivots <- if null entries
        then Right []
        else (.rows) <$> orMessage (pivotsModP prime (Vector.length rows) size entries)
      if length pivots >= rank || distance == 1
        then Right (map (rows Vector.!) pivots)
        else independentRows rank (4 * wantedRows)
    -- about the number of rows of the stack that are not zero
    numStackRows = 1 + sum (map length matrices) `div` size
    fullRows entries = IntMap.fromListWith IntMap.union $ concat
      [ (entry.row, IntMap.singleton entry.column entry.value)
        : [ (entry.column, IntMap.singleton entry.row entry.value) | entry.row /= entry.column ]
      | entry <- entries ]

-- | The rank modulo the prime of a block's stacked matrices, from random combinations of them: each
-- new combination raises the rank of those before it, with probability 1 - 1/p, until they have the
-- common kernel itself. It is a lower bound of the true rank, so full rank is a proof. 'Nothing' if
-- the prime divides a denominator or is not one below 2^63.
rankOfStack :: Word64 -> RestrictedBlock -> Maybe Int
rankOfStack prime block =
  residues prime ((-1, block.constantMatrix) : IntMap.toList block.variableMatrices)
    >>= go 0 [] Nothing
  where
    size = block.size
    -- the rank with one combination more, until it is full or stays the same
    go :: Int -> [(Int, Int, Word64)] -> Maybe Int -> Residues -> Maybe Int
    go count rows rankBefore parts
      | count > size = rankBefore
      | otherwise = case pivotColumnsModP prime ((count + 1) * size) size rows' of
          Left _ -> Nothing
          Right pivots
            | rank == size || Just rank == rankBefore -> Just rank
            | otherwise -> go (count + 1) rows' (Just rank) parts
            where rank = length pivots
      where
        combination = randomCombination prime size count parts
        rows' = rows ++
          [ (count * size + i, j, value)
          | i <- [0 .. size - 1], j <- [0 .. size - 1]
          , let value = combination Unboxed.! (i * size + j), value /= 0 ]

-- | The sum of the matrices, each times a number that is made from its own and this one.
randomCombination :: Word64 -> Int -> Int -> Residues -> Unboxed.Vector Word64
randomCombination prime size seed parts = runST $ do
  total <- Mutable.replicate (size * size) 0
  Unboxed.forM_ (Unboxed.enumFromN 0 (Unboxed.length parts.values)) $ \o -> do
    let row = parts.rows Unboxed.! o
        column = parts.columns Unboxed.! o
        factor = scrambled ((parts.matrices Unboxed.! o + 1) * 1000003 + seed) `mod` prime
        value = multiplyModulo prime factor (parts.values Unboxed.! o)
    add total (row * size + column) value
    if row == column then pure () else add total (column * size + row) value
  Unboxed.unsafeFreeze total
  where
    add :: Mutable.MVector s Word64 -> Int -> Word64 -> ST s ()
    add total i value = do
      before <- Mutable.read total i
      -- the prime is below 2^63, so the sum does not overflow
      let after = before + value
      Mutable.write total i (if after >= prime then after - prime else after)

-- | A number that looks random, from another one (the function SplitMix64).
scrambled :: Int -> Word64
scrambled n = third `xor` (third `shiftR` 31)
  where
    first = (fromIntegral n + 1) * 0x9E3779B97F4A7C15
    second = (first `xor` (first `shiftR` 30)) * 0xBF58476D1CE4E5B9
    third = (second `xor` (second `shiftR` 27)) * 0x94D049BB133111EB
