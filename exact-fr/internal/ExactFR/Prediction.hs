{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | A prediction of the subspace that is kept in the end, and how it cuts down the search for a
-- step.
--
-- If the prediction N is contained in what is kept in the end, then every exposing direction d
-- vanishes on it: D(d) W v = 0 for every v with W v in N + R, where R is what was set aside. These
-- exact linear equations can cut the space of directions down from thousands of dimensions to a few
-- hundred. The auxiliary program is then written only on the rows of W^T D(d) W on which such v are
-- not the identity: the others follow from them.
--
-- A prediction only guides the search. Every direction has to pass the exact test on the whole kept
-- subspace. If the prediction is wrong, no direction is found, and the reduction goes on without
-- it.
module ExactFR.Prediction
  ( Prediction (..)
  , readPrediction
  , PredictedPart (..)
  , predictedPart
  , labelsOutside
  , OutsidePrediction (..)
  , restrictToPrediction
  , sparseNullSpace
  ) where

import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Word (Word64)
import System.OsPath (OsPath)

import ExactFR.DirectionMatrix
import ExactFR.Format.Certificate (parseCertificate)
import ExactFR.Format.Problem (readPossiblyCompressed)
import ExactFR.Format.Rational (FormatVersion (..), parseNatural, parseRational)
import ExactFR.LinearAlgebra
import ExactFR.Path (pathString)
import ExactFR.Propagate (DirectionSpace (..), Propagation (..), propagate)
import ExactFR.Sparse
import ExactFR.Spawn (Command)
import ExactFR.Types

data Prediction = MkPrediction
  { -- | Where it comes from, for the log.
    source   :: String
  , subspace :: Subspace
  }

-- | Read a prediction file (docs/formats.md). It can also be a certificate of any problem with
-- blocks of the same sizes. The prediction is then what the certificate keeps, with what it sets
-- aside.
readPrediction :: Problem -> OsPath -> IO (Either String Prediction)
readPrediction problem file = do
  text <- readPossiblyCompressed file
  pure $ do
    prediction <- case Char8.lines text of
      firstLine : fileLines
        -- the second one is an older name of the same format
        | firstLine `elem` ["format|exact-fr-prediction|1", "format|exact-fr-target|1"] ->
            parsePrediction fileLines
      _ -> do
        certificate <- parseCertificate problem text
        pure MkPrediction
          { source = "the kept subspace of " ++ pathString file
          , subspace = Vector.zipWith concatColumns certificate.keptSubspace certificate.setAside }
    let sizes = map (.numRows) (Vector.toList prediction.subspace)
    unless (sizes == map (.size) (Vector.toList problem.blocks)) $
      Left ("the prediction has blocks of sizes " ++ show sizes ++ ", and the problem others")
    pure prediction

-- | The lines after the first one: @source|TEXT@, and for each block, in order, either
-- @rows|b|SIZE|i1 i2 ...@ or @span|b|SIZE|DIMENSION@ with a matrix whose columns span the subspace.
parsePrediction :: [ByteString] -> Either String Prediction
parsePrediction = go "" []
  where
    go source blocks [] =
      Right MkPrediction { source = source, subspace = Vector.fromList (reverse blocks) }
    go source blocks (line : rest) = case Char8.split '|' line of
      "source" : text -> go (Char8.unpack (Char8.intercalate "|" text)) blocks rest
      ["rows", b, size, rows] -> do
        numRows <- sizeOfNext b size
        kept <- mapM parseNatural (Char8.words rows)
        when (or (zipWith (>=) kept (drop 1 kept)) || any (>= numRows) kept) $
          Left ("prediction, block " ++ Char8.unpack b
            ++ ": the rows are not increasing or out of range")
        go source (unitColumns numRows kept : blocks) rest
      ["span", b, size, dimension] -> do
        numRows <- sizeOfNext b size
        numColumns <- parseNatural dimension
        let (matrixLines, others) = splitAt (if numColumns == 0 then 0 else numRows) rest
        rows <- mapM (mapM (parseRational Version1) . Char8.split ' ') matrixLines
        when (numColumns > 0 && map length rows /= replicate numRows numColumns) $
          Left ("prediction, block " ++ Char8.unpack b ++ ": expected " ++ show numRows
            ++ " rows of "
                ++ show numColumns ++ " values")
        go source (sparseFromRows numRows numColumns rows : blocks) others
      _ -> Left ("prediction: cannot read the line " ++ take 80 (Char8.unpack line))
      where
        sizeOfNext b size = do
          number <- parseNatural b
          unless (number == length blocks) $ Left ("prediction: block " ++ show number
            ++ " is out of order")
          parseNatural size

-- | The unit vectors of these rows, as columns.
unitColumns :: Int -> [Int] -> SparseMatrix
unitColumns numRows rows = MkSparseMatrix numRows (length rows) $
  IntMap.fromList [ (row, IntMap.singleton column 1) | (column, row) <- zip [0 ..] rows ]

-- | The part of the kept subspace that is predicted to stay.
data PredictedPart = MkPredictedPart
  { -- | A basis in the coordinates of the kept subspace: v with W v in N + R.
    basis   :: Subspace
    -- | In each block, the rows on which this basis is not the identity. They are predicted to go.
  , outside :: Vector [Int]
  }

-- | From the prediction, the kept subspace W and what was set aside, R.
predictedPart :: Prediction -> Subspace -> Subspace -> Either String PredictedPart
predictedPart prediction kept setAside = do
  parts <- mapM partOfBlock
    (zip3 (Vector.toList kept) (Vector.toList setAside) (Vector.toList prediction.subspace))
  let (bases, outside) = unzip parts
  pure MkPredictedPart { basis = Vector.fromList bases, outside = Vector.fromList outside }
  where
    partOfBlock (w, r, n)
      | size == 0 = Right (noColumns 0, [])
      -- the common case, without linear algebra: W and N are sets of rows, and nothing was set
      -- aside
      | r.numColumns == 0, Just rowsOfW <- unitRows w, Just rowsOfN <- unitRows n =
          let predicted = IntSet.fromList (IntMap.elems rowsOfN)
              (inside, outside) = partition (\j -> IntSet.member (rowsOfW IntMap.! j) predicted)
                [0 .. size - 1]
          in Right (unitColumns size inside, outside)
      | otherwise = do
          -- the part for W of the null space of [W, N, R], and then its reduced basis
          relations <- orMessage (nullSpace (toDense (concatColumns (concatColumns w n) r)))
          let numVectors = relations.numColumns
              vectors = transposeRows numVectors (take size (toRows relations))
          (echelon, pivots) <- orMessage (reducedRowEchelon (fromRows numVectors size vectors))
          let dimension = length pivots
              pivotSet = IntSet.fromList pivots
          Right ( sparseFromRows size dimension
            (transposeRows size (take dimension (toRows echelon)))
                , filter (`IntSet.notMember` pivotSet) [0 .. size - 1] )
      where size = w.numColumns

-- | Column -> row, if the columns are multiples of different unit vectors.
unitRows :: SparseMatrix -> Maybe (IntMap Int)
unitRows matrix
  | all ((== 1) . IntMap.size) (IntMap.elems matrix.entries)
  , IntMap.size rows == matrix.numColumns, IntMap.size matrix.entries == matrix.numColumns =
    Just rows
  | otherwise = Nothing
  where rows = IntMap.fromList [ (j, i) | (i, row) <- IntMap.toList matrix.entries
                               , j <- IntMap.keys row ]

-- | The rows outside the prediction for the log: for each block that has some, its name and the
-- labels of the problem's rows, or "combination j" for a basis vector that is not a row.
labelsOutside :: Problem -> Subspace -> PredictedPart -> [(String, [String])]
labelsOutside problem kept part =
  [ (Char8.unpack block.name, map (labelOf block w) outside)
  | (block, w, outside) <-
      zip3 (Vector.toList problem.blocks) (Vector.toList kept) (Vector.toList part.outside)
  , not (null outside) ]
  where
    labelOf block w j = case [ i | (i, row) <- IntMap.toList w.entries, IntMap.member j row ] of
      [i] -> Char8.unpack (block.labels Vector.! i)
      _ -> "combination " ++ show j

-- | The search for a direction that vanishes on the prediction.
data OutsidePrediction = MkOutsidePrediction
  { -- | On the rows outside the prediction.
    matrix          :: DirectionMatrix
  , space           :: DirectionSpace
    -- | The dimension of the space of these directions before the propagation.
  , dimensionBefore :: Int
  }

-- | 'Left': no exposing direction vanishes on the prediction, or another reason to give it up.
restrictToPrediction
  :: Command -> OsPath -> DirectionMatrix -> PredictedPart -> IO (Either String OutsidePrediction)
restrictToPrediction highs folder matrix part =
  case sparseNullSpace matrix.prime (numDirections matrix) equations of
    Left why -> pure (Left why)
    Right vanishing
      | vanishing.dimension == 0 -> pure (Left "no direction vanishes on the predicted subspace")
      | otherwise -> do
          -- the propagation takes place within the space of these directions
          let inSpace = Map.filter (not . IntMap.null) . Map.map (substitute vanishing.basisRows)
              within = outsideMatrix
                { variables = Vector.enumFromN 0 vanishing.dimension
                , entries = Vector.map inSpace outsideMatrix.entries
                , objective = fmap (substitute vanishing.basisRows) outsideMatrix.objective }
          propagated <- propagate highs folder within
          pure (propagated >>= outsidePrediction vanishing . (.space))
  where
    outsidePrediction vanishing space
      | space.dimension == 0 =
          Left "no exposing direction vanishes on the predicted subspace (exact propagation)"
      | otherwise = Right MkOutsidePrediction
          { matrix = outsideMatrix
          , space = MkDirectionSpace
              { dimension = space.dimension
              , basisRows = Vector.map (substitute space.basisRows) vanishing.basisRows }
          , dimensionBefore = vanishing.dimension }
    outsideMatrix = matrix
      { blockSizes = Vector.map length part.outside
      , entries = Vector.zipWith onRows part.outside matrix.entries }
    onRows rows forms = Map.fromDistinctAscList
      [ ((row, column), form)
      | ((i, j), form) <- Map.toAscList forms
      , Just row <- [IntMap.lookup i newRow], Just column <- [IntMap.lookup j newRow] ]
      where newRow = IntMap.fromList (zip rows [0 ..])

    -- every row of W^T D(d) W times every vector of the basis
    equations =
      [ form
      | (b, basis) <- zip [0 ..] (Vector.toList part.basis)
      , vector <- IntMap.elems (transposeSparse basis).entries
      , row <- [0 .. matrix.blockSizes Vector.! b - 1]
      , let form = IntMap.filter (/= 0) $ IntMap.unionsWith (+)
              [ IntMap.map (* v) (entryAt matrix b row column)
              | (column, v) <- IntMap.toList vector ]
      , not (IntMap.null form) ]

-- | The space of the vectors with so many components on which these forms vanish.
--
-- A component that is the only one in its form is zero. These are eliminated first, as long as
-- there are some, and then repeated forms. Of the rest a largest independent set modulo the prime
-- is solved exactly. (At worst this loses a form, and the space is too large.)
sparseNullSpace :: Word64 -> Int -> [LinearForm] -> Either String DirectionSpace
sparseNullSpace prime numComponents forms = do
  (dimension, rows) <- if null left then Right (0, []) else do
    pivots <- orMessage $
      pivotsModP prime (length left) numUsed (residueEntries prime
        (map (IntMap.mapKeys (position IntMap.!)) left))
    let leftForms = Vector.fromList left
    basis <- orMessage $ nullSpace $ fromRows (length pivots.rows) numUsed
      [ [ IntMap.findWithDefault 0 c (leftForms Vector.! i) | c <- used ] | i <- pivots.rows ]
    Right (basis.numColumns, toRows basis)
  let ofUsed = IntMap.fromList
        [ (c, IntMap.fromDistinctAscList [ (j, value) | (j, value) <- zip [0 ..] row, value /= 0 ])
        | (c, row) <- zip used rows ]
      ofFree = IntMap.fromList [ (c, IntMap.singleton j 1) | (j, c) <- zip [dimension ..] free ]
      basisRows = IntMap.union ofUsed ofFree
  Right MkDirectionSpace
    { dimension = dimension + length free
    , basisRows = Vector.generate numComponents (\c -> IntMap.findWithDefault IntMap.empty c
      basisRows) }
  where
    (zeros, others) = withoutZeros IntSet.empty forms
    -- each once, up to a factor
    left = Set.toList $ Set.fromList
      [ IntMap.map (/ leading) form | form <- others, Just (_, leading) <- [IntMap.lookupMin form] ]
    used = IntSet.toAscList (IntSet.unions (map IntMap.keysSet left))
    numUsed = length used
    position = IntMap.fromList (zip used [0 ..])
    free = [ c | c <- [0 .. numComponents - 1], IntSet.notMember c zeros
           , IntMap.notMember c position ]

    withoutZeros known rest
      | IntSet.null new = (known, rest)
      | otherwise = withoutZeros (IntSet.union known new)
          (filter (not . IntMap.null) (map (`IntMap.withoutKeys` new) rest))
      where new = IntSet.fromList [ c | form <- rest, [c] <- [IntMap.keys form] ]
