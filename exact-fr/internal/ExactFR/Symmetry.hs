{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | Symmetries that a problem file states, used to give the solver smaller blocks.
--
-- A line @sym@ (docs/formats.md) states a signed permutation P of rows, from a block b to a block
-- b'. It is a symmetry if there is an affine map g of the variables with P M_b(x) P^T = M_b'(g x)
-- for every x, the same g for all lines, with P = 1 for the blocks without a line. The file does
-- not state g.
--
-- * If b' = b, the rows are split into even and odd combinations, and the block falls into two.
-- * If b' is another block, it is written as the image of b. It is then an exact copy, which the
--   solver does not need.
-- * If g is not the identity, only the points with g x = x are left to the solver. This loses
--   nothing, since (x + g x)/2 is as good as x, unless an objective is not symmetric
--   ('keepsObjective').
--
-- All this takes place on the kept subspace. Where P does not map it to itself, the symmetry is not
-- used. If P does so for every line, but there is no g, the statement is false: that is an error.
--
-- Nothing depends on the statement being true: every solution is carried back exactly to the
-- original basis and tested there.
module ExactFR.Symmetry
  ( BlockSymmetry (..)
  , parseSymmetryLines
  , SymmetryBasis (..)
  , TransformedBlock (..)
  , MatrixEntries
  , symmetryBasis
  , identityBasis
  , keepsObjective
  ) where

import Control.Monad (forM, unless, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Vector (Vector)
import Data.Vector qualified as Vector

import ExactFR.DirectionMatrix (defaultPrime, residueEntries)
import ExactFR.Format.Rational (parseInt)
import ExactFR.LinearAlgebra
import ExactFR.Restrict
import ExactFR.Sparse
import ExactFR.Types

-- | The matrix P with P e_i = s_i e_(p_i), from one block to another or to itself.
data BlockSymmetry = MkBlockSymmetry
  { from        :: Int
  , to          :: Int
    -- | p_i for each row i.
  , permutation :: [Int]
    -- | s_i, which is 1 or -1.
  , signs       :: [Rational]
  }
  deriving stock (Eq, Show)

-- | The lines @sym@ of the problem, tested to be signed permutations between blocks of equal sizes.
-- A symmetry of one block must be its own inverse, a pair of blocks is stated once, from the first
-- one, and no block may occur twice.
parseSymmetryLines :: Problem -> Either String [BlockSymmetry]
parseSymmetryLines problem = do
  symmetries <- traverse (uncurry (parseSymmetryLine problem)) problem.symmetryLines
  let uses = Map.fromListWith (+)
        [ (b, 1 :: Int)
        | symmetry <- symmetries
        , b <- symmetry.from : [ symmetry.to | symmetry.to /= symmetry.from ] ]
  for_ (Map.lookupMin (Map.filter (> 1) uses)) $ \(b, _) ->
    Left ("sym lines: block " ++ show b ++ " appears in two of them")
  pure symmetries

parseSymmetryLine :: Problem -> Int -> ByteString -> Either String BlockSymmetry
parseSymmetryLine problem from text = first (("sym line of block " ++ show from ++ ": ") ++) $ do
  (to, permutation, givenSigns) <- case Char8.split '|' text of
    [rows] -> (from, , Nothing) <$> integers rows
    [target, rows] -> (, , Nothing) <$> blockNumber target <*> integers rows
    [target, rows, given] -> (, , ) <$> blockNumber target <*> integers rows
      <*> (Just <$> integers given)
    _ -> Left "expected 1 to 3 fields"
  unless (0 <= to && to < numBlocks problem) $ Left "the target block is out of range"
  let size = sizeOf from
      signs = maybe (replicate size 1) (map fromIntegral) givenSigns
  unless (sizeOf to == size && length permutation == size) $ Left "the sizes differ"
  unless (sort permutation == [0 .. size - 1]) $ Left "not a permutation"
  unless (length signs == size && all (`elem` [1, -1]) signs) $
    Left "the signs must be 1 or -1, one for each row"
  let images = Vector.fromList (zip permutation signs)
      isInvolution = and
        [ back == row && sign * signBack == 1
        | (row, (image, sign)) <- zip [0 ..] (Vector.toList images)
        , let (back, signBack) = images Vector.! image ]
  when (to == from && not isInvolution) $ Left "not its own inverse"
  when (to < from) $ Left "state a pair of blocks once, from the one with the smaller number"
  pure MkBlockSymmetry { from = from, to = to, permutation = permutation, signs = signs }
  where
    sizeOf b = (problem.blocks Vector.! b).size
    integers = traverse parseInt . Char8.words
    blockNumber field = integers field >>= \case
      [b] -> Right b
      _ -> Left "the target must be the number of one block"

-- ------------------------------------------------------------ the basis

-- | The nonzero entries with row <= column of a symmetric matrix.
type MatrixEntries = Map (Int, Int) Rational

-- | How the restricted problem is written for the solver.
data SymmetryBasis = MkSymmetryBasis
  { blocks            :: Vector TransformedBlock
    -- | Each variable of the solver as a combination of the problem's variables.
  , variables         :: [IntMap Rational]
    -- | x is this plus the sum of the solver's variables times their combinations.
  , shift             :: IntMap Rational
    -- | The columns of the linear part of g in the independent variables, if g is not the identity.
  , objectiveSymmetry :: Maybe [[Rational]]
    -- | What was done, for the log and the provenance.
  , notes             :: [String]
  }

-- | The matrices T^T F T of a restricted block.
data TransformedBlock = MkTransformedBlock
  { -- | T by rows, if it is not the identity.
    transformation   :: Maybe [[Rational]]
    -- | With the 'shift' in it.
  , constantMatrix   :: MatrixEntries
    -- | By the numbers of the solver's variables.
  , variableMatrices :: IntMap MatrixEntries
  }

-- | F_0, or F_k.
matrixOf :: RestrictedBlock -> Maybe Int -> MatrixEntries
matrixOf block which = Map.fromList
  [ ((entry.row, entry.column), entry.value) | entry <- entries ]
  where
    entries = case which of
      Nothing -> block.constantMatrix
      Just k -> IntMap.findWithDefault [] k block.variableMatrices

-- | The problem as it is, with the independent variables, and these notes.
identityBasis :: RestrictedProblem -> [Int] -> [String] -> SymmetryBasis
identityBasis restricted independent notes = MkSymmetryBasis
  { blocks = Vector.map unchanged restricted.blocks
  , variables = [ IntMap.singleton k 1 | k <- independent ]
  , shift = IntMap.empty
  , objectiveSymmetry = Nothing
  , notes = notes
  }
  where
    unchanged block = MkTransformedBlock
      { transformation = Nothing
      , constantMatrix = matrixOf block Nothing
      , variableMatrices = IntMap.fromList
          [ (i, matrixOf block (Just k))
          | (i, k) <- zip [0 ..] independent, IntMap.member k block.variableMatrices ] }

-- | Whether the objective is unchanged by g: c.g(x) = c.x for every x, for an objective c in the
-- independent variables alone. Then the minimum over the points with g x = x is the minimum. For
-- g(x) = S x + t it is enough that c S = c, since then c.t = c.S t = -c.t.
keepsObjective :: [Int] -> IntMap Rational -> SymmetryBasis -> Bool
keepsObjective independent objective basis =
  maybe True (and . zipWith isUnchanged coefficients) basis.objectiveSymmetry
  where
    coefficients = [ IntMap.findWithDefault 0 k objective | k <- independent ]
    isUnchanged coefficient column = sum (zipWith (*) coefficients column) == coefficient

-- | How a symmetry acts on the kept subspace: P W_b = W_b' A, with A by rows.
data Action = MkAction
  { symmetry :: BlockSymmetry
  , matrix   :: [[Rational]]
  }

-- | The basis that uses the symmetries which the problem states, for the problem restricted to this
-- subspace and its independent variables.
symmetryBasis :: Problem -> Subspace -> RestrictedProblem -> [Int] -> Either String SymmetryBasis
symmetryBasis problem subspace restricted independent
  | null problem.symmetryLines = Right (identityBasis restricted independent
    ["the problem states no symmetry"])
  | otherwise = first ("symmetry: " ++) $ do
      stated <- parseSymmetryLines problem
      tried <- forM (filter somethingLeft stated) $ \symmetry ->
        (symmetry, ) <$> actionOf subspace symmetry
      let actions = [ MkAction symmetry a | (symmetry, Just a) <- tried ]
          unused = [ symmetry | (symmetry, Nothing) <- tried ]
          notesOfUnused =
            [ describeBlocks symmetry
              ++ ": the kept subspace is not symmetric, so this symmetry is not used"
            | symmetry <- unused ]
          notesOfActions = [ describeBlocks action.symmetry ++ ": " ++ use action.symmetry
                           | action <- actions ]
      fixesVariables <- and <$> traverse (keepsMatrices restricted independent) actions
      if fixesVariables
        then do
          blocks <- transformed restricted actions IntMap.empty unchangedVariables
          pure MkSymmetryBasis
            { blocks = blocks, variables = unchangedVariables, shift = IntMap.empty
            , objectiveSymmetry = Nothing
            , notes = notesOfUnused ++ notesOfActions
              ++ ["every variable is unchanged, tested exactly"] }
        else if not (null unused)
          then Right $ identityBasis restricted independent $ notesOfUnused
            ++ ["the variables change, and one symmetry is not used: so none is used"]
          else do
            (linear, constant) <- mapOfVariables restricted independent actions
            (variables, shift) <- fixedPoints independent linear constant
            blocks <- transformed restricted actions shift variables
            pure MkSymmetryBasis
              { blocks = blocks, variables = variables, shift = shift
              , objectiveSymmetry = Just linear
              , notes = notesOfActions
                  ++ [ "the " ++ show (length independent)
                    ++ " independent variables change by an affine map, "
                       ++ "tested exactly; the solver's variables are the "
                         ++ show (length variables)
                       ++ " that are left unchanged" ] }
  where
    somethingLeft symmetry = any (\b -> (subspace Vector.! b).numColumns > 0) [symmetry.from
      , symmetry.to]
    unchangedVariables = [ IntMap.singleton k 1 | k <- independent ]
    describeBlocks symmetry
      | symmetry.to == symmetry.from = "block " ++ nameOf symmetry.from
      | otherwise = "blocks " ++ nameOf symmetry.from ++ " and " ++ nameOf symmetry.to
    nameOf b = show b ++ " (" ++ Char8.unpack (problem.blocks Vector.! b).name ++ ")"
    use symmetry
      | symmetry.to == symmetry.from = "split into even and odd combinations"
      | otherwise = "the second is written as the image of the first"

-- | The matrix A with P W_b = W_b' A, by rows. 'Nothing' if P does not map W_b into W_b'.
actionOf :: Subspace -> BlockSymmetry -> Either String (Maybe [[Rational]])
actionOf subspace symmetry
  | target.numColumns /= image.numColumns = Right Nothing
  | size == 0 = Right (Just [])
  | otherwise = do
      (_, independentRows) <- orMessage (reducedRowEchelon (toDense (transposeSparse target)))
      let chosen m = let rows = sparseToRows m in fromRows size size (map (rows !!) independentRows)
      solution <- orMessage (solve (chosen target) (chosen image)) >>= \case
        Nothing -> Left "the columns of the kept subspace are dependent"
        Just a -> Right a
      let a = fromDense size size solution
      if multiplySparse target a /= image then Right Nothing else do
        when (symmetry.to == symmetry.from && multiplySparse a a /= identityMatrix size) $
          Left ("block " ++ show symmetry.from
            ++ ": applied twice to the kept subspace, it is not the identity")
        Right (Just (toRows solution))
  where
    source = subspace Vector.! symmetry.from
    target = subspace Vector.! symmetry.to
    size = target.numColumns
    permutation = Vector.fromList (zip symmetry.permutation symmetry.signs)
    -- P W_b
    image = MkSparseMatrix source.numRows source.numColumns $ IntMap.fromList
      [ (newRow, IntMap.map (* sign) row)
      | (i, row) <- IntMap.toList source.entries, let (newRow, sign) = permutation Vector.! i ]

-- | A^T F A, for a square matrix A by rows.
congruent :: [[Rational]] -> MatrixEntries -> Either String MatrixEntries
congruent a entries
  | size == 0 = Right Map.empty
  | otherwise = orMessage (congruences (sparseFromRows size size a) [given]) >>= \case
      [result] -> Right (Map.fromList [ ((entry.row, entry.column), entry.value)
                                      | entry <- result, entry.value /= 0 ])
      _ -> Left "congruences: wrong number of matrices"
  where
    size = length a
    given = [ MkEntry row column value | ((row, column), value) <- Map.toList entries ]

-- | Whether the action takes every matrix of the second block to that of the first one, so that g
-- is the identity as far as these blocks tell.
keepsMatrices :: RestrictedProblem -> [Int] -> Action -> Either String Bool
keepsMatrices restricted independent action =
  and <$> traverse isKept (Nothing : map Just independent)
  where
    blockAt b = restricted.blocks Vector.! b
    isKept which = do
      image <- congruent action.matrix (matrixOf (blockAt action.symmetry.to) which)
      pure (image == matrixOf (blockAt action.symmetry.from) which)

-- | The map g(x) = S x + t of the independent variables: the columns of S, and t. Its equations are
-- sum_j S_jk H_j = F_k and sum_j t_j H_j = F_0 - H_0, where H_j are the images of the matrices
-- under the actions. They are solved at as many entries as there are variables, and then tested at
-- all.
mapOfVariables
  :: RestrictedProblem -> [Int] -> [Action] -> Either String ([[Rational]], [Rational])
mapOfVariables restricted independent actions = do
  images <- traverse (imageOf . Just) independent
  imageOfConstant <- imageOf Nothing
  let
    wanted = map (originalOf . Just) independent
      ++ [Map.unionWith (+) (originalOf Nothing) (Map.map negate imageOfConstant)]
    places = Vector.fromList (Map.keys (Map.unions (images ++ take size wanted)))
    placeNumber = Map.fromList (zip (Vector.toList places) [0 ..])
    entriesOfImages = residueEntries defaultPrime
      [ IntMap.fromList [ (placeNumber Map.! place, value) | (place, value) <- Map.toList image ]
      | image <- images ]
  pivots <- orMessage $ pivotsModP defaultPrime (Vector.length places) size
    [ (place, image, value) | (image, place, value) <- entriesOfImages ]
  unless (length pivots.rows == size) $
    Left "the images of independent matrices are dependent modulo a prime"
  let atPivots matrices =
        [ [ Map.findWithDefault 0 (places Vector.! place) matrix | matrix <- matrices ]
        | place <- pivots.rows ]
  solution <- orMessage $
    solve (fromRows size size (atPivots images)) (fromRows size (size + 1) (atPivots wanted))
  columns <- case solution of
    Nothing -> Left "a matrix is singular that is invertible modulo a prime"
    Just x -> Right (transposeRows (size + 1) (toRows x))
  let combined coefficients = Map.filter (/= 0) $ Map.unionsWith (+)
        [ Map.map (* c) image | (c, image) <- zip coefficients images, c /= 0 ]
  unless (map combined columns == map (Map.filter (/= 0)) wanted) $
    Left ("the problem does not have the symmetries that it states: no affine map of the "
      ++ "variables fits")
  pure (take size columns, concat (drop size columns))
  where
    size = length independent
    blocks = zip [0 ..] (Vector.toList restricted.blocks)
    originalOf which = Map.fromList
      [ ((b, place), value)
      | (b, block) <- blocks, (place, value) <- Map.toList (matrixOf block which) ]
    actionsByBlock = IntMap.fromList $ concat
      [ [ (action.symmetry.to, action), (action.symmetry.from, action) ] | action <- actions ]
    -- all blocks of the image of a matrix
    imageOf which = do
      images <- forM blocks $ \(b, block) -> (b, ) <$> case IntMap.lookup b actionsByBlock of
        Nothing -> Right (matrixOf block which)
        Just action
          | action.symmetry.from == b -> congruent action.matrix (matrixAt action.symmetry.to which)
          | otherwise -> do
              back <- inverse action.matrix
              congruent back (matrixAt action.symmetry.from which)
      pure (Map.fromList [ ((b, place), value)
                         | (b, image) <- images, (place, value) <- Map.toList image, value /= 0 ])
    matrixAt b = matrixOf (restricted.blocks Vector.! b)

inverse :: [[Rational]] -> Either String [[Rational]]
inverse a = orMessage (solve (fromRows size size a) (fromRows size size (identityRows size)))
  >>= \case
  Nothing -> Left "a map between two blocks is singular"
  Just x -> Right (toRows x)
  where size = length a

-- | The points with g x = x, for g(x) = S x + t: a basis of the kernel of S - 1, and the point t/2.
-- For this g must be its own inverse, S^2 = 1 and S t = -t.
fixedPoints :: [Int] -> [[Rational]] -> [Rational] ->
  Either String ([IntMap Rational], IntMap Rational)
fixedPoints independent linearColumns constant = do
  square <- orMessage (multiply linear linear)
  unless (toRows square == identityRows size) $
    Left "the map of the variables is not its own inverse"
  image <- orMessage (multiply linear (fromRows size 1 (map pure constant)))
  unless (concat (toRows image) == map negate constant) $
    Left "the map of the variables is not its own inverse (its constant part)"
  kernel <- orMessage $ nullSpace $ fromRows size size
    (zipWith (zipWith (-)) rows (identityRows size))
  let basis = transposeRows kernel.numColumns (toRows kernel)
  pure (map byVariable basis, byVariable (map (/ 2) constant))
  where
    size = length independent
    rows = transposeRows size linearColumns
    linear = fromRows size size rows
    byVariable values = IntMap.fromList [ (k, value) | (k, value) <- zip independent values
                                        , value /= 0 ]

-- | The blocks in the new basis, for this shift and these variables of the solver. In a block with
-- a symmetry of its own, T consists of independent columns of (1 + A)/2, the even combinations, and
-- of (1 - A)/2, the odd ones. The second block of a pair has T = A.
transformed
  :: RestrictedProblem -> [Action] -> IntMap Rational -> [IntMap Rational]
  -> Either String (Vector TransformedBlock)
transformed restricted actions shift variables = do
  transformations <- IntMap.fromList <$> traverse transformationOf
    [ action | action <- actions, not (null action.matrix) ]
  forM (Vector.indexed restricted.blocks) $ \(b, block) -> do
    let transformation = IntMap.lookup b transformations
        inBasis = maybe Right congruent transformation
        combined combination = Map.filter (/= 0) $ Map.unionsWith (+)
          [ Map.map (* factor) (matrixOf block (Just k))
          | (k, factor) <- IntMap.toList combination ]
    constantMatrix <- inBasis $ Map.filter (/= 0) $
      Map.unionWith (+) (matrixOf block Nothing) (combined shift)
    variableMatrices <- traverse (inBasis . combined) variables
    pure MkTransformedBlock
      { transformation = transformation, constantMatrix = constantMatrix
      , variableMatrices = IntMap.fromList (zip [0 ..] variableMatrices) }
  where
    transformationOf action
      | action.symmetry.to /= action.symmetry.from = Right (action.symmetry.to, action.matrix)
      | otherwise = do
          let size = length action.matrix
              half sign = [ [ (one + sign * x) / 2 | (one, x) <- zip ones row ]
                          | (ones, row) <- zip (identityRows size) action.matrix ]
          even' <- independentColumns size (half 1)
          odd' <- independentColumns size (half (-1))
          let rows = zipWith (++) even' odd'
          unless (all ((== size) . length) rows) $
            Left "the even and odd combinations do not span the block"
          Right (action.symmetry.from, rows)
    independentColumns size rows = do
      (_, pivots) <- orMessage (reducedRowEchelon (fromRows size size rows))
      Right [ map (row !!) pivots | row <- rows ]
