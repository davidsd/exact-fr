{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | The claims of a certificate, and how each is checked. This is the section "The claims, and how
-- to check them" of docs/formats.md, one function for each claim, and the numbers in the messages
-- are the ones there. Everything is computed again in exact rational numbers from the problem and
-- the steps. Nothing that the certificate states is trusted.
module ExactFRCheck.Check
  ( Verdict (..)
  , Claim (..)
  , ClaimName (..)
  , ClaimResult (..)
  , checkFiles
  , checkBytes
  , failedClaims
  , exitCode
  , printedName
  , renderVerdict
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Control.Monad (foldM, forM, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Writer.CPS (WriterT, runWriterT, tell)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import System.File.OsPath qualified as OsPath
import System.OsPath (OsPath)

import ExactFRCheck.Certificate
import ExactFRCheck.Matrix
import ExactFRCheck.Number
import ExactFRCheck.Problem

-- ------------------------------------------------------------ verdicts

data Verdict
    -- | A file cannot be read, breaks its format, or does not fit the other one.
  = Refused Text
    -- | All claims, and what they prove together if they hold.
  | Checked [Claim] Text
  deriving stock (Eq, Show)

data Claim = MkClaim
  { name   :: ClaimName
  , result :: ClaimResult
    -- | What was computed.
  , detail :: Text
  }
  deriving stock (Eq, Show)

data ClaimResult = Holds | Fails Text | NotClaimed
  deriving stock (Eq, Show)

data ClaimName
  = ProblemHash
  | Steps
  | FaceHash
  | SetAsideHash
  | Witness
  | Bound
  | NoAllowedPoint
  | PointOnKeptSubspace
  | AllowedPoint
  | NoDualSolution
    -- | Not a claim of its own: the end follows from other claims.
  | EndOfReduction
  deriving stock (Eq, Show)

-- | As in docs/formats.md.
printedName :: ClaimName -> Text
printedName = \case
  ProblemHash -> "problem"
  Steps -> "A"
  FaceHash -> "facehash"
  SetAsideHash -> "kernelhash"
  Witness -> "B"
  Bound -> "C"
  NoAllowedPoint -> "N"
  PointOnKeptSubspace -> "D"
  AllowedPoint -> "E"
  NoDualSolution -> "I"
  EndOfReduction -> "end"

failedClaims :: Verdict -> [ClaimName]
failedClaims = \case
  Refused _ -> []
  Checked claims _ -> [ claim.name | claim <- claims, Fails _ <- [claim.result] ]

-- | 0: every claim made holds. 1: one fails. 2: refused.
exitCode :: Verdict -> Int
exitCode = \case
  Refused _ -> 2
  verdict -> if null (failedClaims verdict) then 0 else 1

renderVerdict :: Verdict -> Text
renderVerdict verdict = Text.unlines (map oneLine ("exact-fr-check|1" : body))
  where
    body = case verdict of
      Refused reason ->
        [ "refused|" <> reason
        , "verdict|refused: the files cannot be checked by this version" ]
      Checked claims proved
        | null (failedClaims verdict) -> map claimLine claims
            <> ["proved|" <> proved, "verdict|accepted: every claim made holds"]
        | otherwise -> map claimLine claims
            <> ["proved|nothing: a claim fails", "verdict|rejected: a claim fails"]
    claimLine claim = Text.intercalate "|" $
      [printedName claim.name] <> resultFields claim.result
        <> [ claim.detail | not (Text.null claim.detail) ]
    resultFields = \case
      Holds -> ["holds"]
      Fails reason -> ["fails", reason]
      NotClaimed -> ["not claimed"]
    oneLine = Text.replace "\n" " "

-- ------------------------------------------------------------ checks

-- | A check can refuse the files ('refuse'), which ends everything, or note that the claim fails
-- ('fails') and go on: after a wrong step the later claims are still looked at.
type Check = WriterT [Text] (Either Text)

refuse :: Text -> Check a
refuse = lift . Left

fails :: Text -> Check ()
fails reason = tell [reason]

-- | Notes the reason if the condition is false.
require :: Bool -> Text -> Check ()
require condition = unless condition . fails

-- | The claim, from a check that gives the detail to print.
claimFrom :: ClaimName -> Check Text -> Either Text Claim
claimFrom name check = do
  (detail, reasons) <- runWriterT check
  pure (MkClaim name (resultOf reasons) detail)

resultOf :: [Text] -> ClaimResult
resultOf reasons
  | null reasons = Holds
  | otherwise = Fails (Text.intercalate "; " reasons)

-- | The claim about a part of the certificate, if the part is there.
claimAbout :: ClaimName -> Maybe a -> (a -> Check Text) -> Either Text Claim
claimAbout name part check = maybe (Right (MkClaim name NotClaimed "")) (claimFrom name . check)
  part

-- | Checks the files of a problem and of its certificate. 'Nothing': the certificate is read from
-- the standard input.
checkFiles :: OsPath -> Maybe OsPath -> IO Verdict
checkFiles problemPath certificatePath = do
  files <- try $ do
    problem <- OsPath.readFile' problemPath
    certificate <- maybe Char8.getContents OsPath.readFile' certificatePath
    pure (problem, certificate)
  pure $ case files of
    Left failure -> Refused (showText (failure :: IOException))
    Right (problem, certificate) -> checkBytes problem certificate

-- | Checks the contents of the two files, the problem first.
checkBytes :: ByteString -> ByteString -> Verdict
checkBytes problemText certificateText = either Refused id $ do
  problem <- readProblem problemText
  certificate <- readCertificate certificateText
  checkCertificate problem certificate

checkCertificate :: Problem -> Certificate -> Either Text Verdict
checkCertificate problem certificate = do
  when (isJust problem.parameter && isNothing certificate.parameter) $
    Left "the problem has a parameter: the certificate needs scope|point"
  when (isNothing problem.parameter && isJust certificate.parameter) $
    Left "scope|point for a problem without a param line"
  (reduction, reasons) <- runWriterT (checkSteps problem certificate)
  let kept = MkKept problem certificate.parameter reduction.support
      stepsClaim = MkClaim Steps (resultOf reasons) (describeReduction certificate reduction)
  claims <- sequence
    [ claimFrom ProblemHash (checkProblemHash problem certificate)
    , pure stepsClaim
    , pure (checkFaceHash problem certificate reduction)
    , pure (checkSetAsideHash kept certificate reduction)
    , claimAbout Witness certificate.witness (checkWitness kept reduction)
    , claimAbout Bound certificate.bound (checkBound kept)
    , claimAbout NoAllowedPoint certificate.infeasible (checkInfeasible kept)
    , claimAbout PointOnKeptSubspace certificate.pointOnKeptSubspace $ \point ->
        (<> suppliedRowsNote certificate) <$> checkPoint kept OnKeptSubspace point
    , claimAbout AllowedPoint certificate.point (checkPoint kept OnAllRows)
    , checkNoDualSolution certificate reduction
    , pure (MkClaim EndOfReduction NotClaimed (describeEnd certificate))
    ]
  pure (Checked claims (provedIfAllHold certificate))

checkProblemHash :: Problem -> Certificate -> Check Text
checkProblemHash problem certificate = do
  require (certificate.problemHash == problem.hash) $
    "the certificate names " <> certificate.problemHash
  pure problem.hash

-- ------------------------------------------------------------ what is printed about the whole

-- | With supplied rows, nothing shows that the other rows can be removed. So the claims about the
-- steps, a point on the kept subspace and the end are only about the supplied ones.
suppliedRowsNote :: Certificate -> Text
suppliedRowsNote certificate = case certificate.start of
  StartSupport _ -> "; on the supplied rows only (start|support), not on the whole problem"
  StartWhole -> ""

describeReduction :: Certificate -> Reduction -> Text
describeReduction certificate reduction =
  "chain of " <> showText (length certificate.steps) <> " steps; final support dimensions "
    <> dimensions reduction.support <> "; set aside " <> dimensions reduction.setAside
    <> suppliedRowsNote certificate
  where dimensions = Text.unwords . map (showText . (.numColumns))

describeEnd :: Certificate -> Text
describeEnd certificate = case certificate.end of
  Minimal -> "Minimal (proved if A and B hold)" <> suppliedRowsNote certificate
  DualInfeasible -> "DualInfeasible (proved if A and I hold)" <> suppliedRowsNote certificate
  NotReduced -> "NotReduced"
  Unresolved reason -> "Unresolved: " <> reason

provedIfAllHold :: Certificate -> Text
provedIfAllHold certificate = (<> suppliedRowsNote certificate) $ case certificate.end of
  Minimal ->
    "minimal: the rows that were removed are not needed, and no further exposing step exists"
      -- the hash of R can only be stated if no common null vector is left, and that is checked
      <> (if isNothing certificate.setAsideHash
            then "; common null vectors may be left, which a quotient step would set aside" else "")
  DualInfeasible -> "infeasible: no Y >= 0 satisfies the equations of the dual"
  _ -> "not finished: the rows that were removed are not needed; "
    <> "whether more can be removed is open"

-- ------------------------------------------------------------ A, the steps

-- | W and R, one matrix per block, after some steps.
data Reduction = MkReduction
  { -- | W: its columns span what is kept.
    support            :: [Matrix]
    -- | R: the common kernels that were set aside.
  , setAside           :: [Matrix]
    -- | The number of the first step with c.d < 0, which removes the objective.
  , removedObjectiveAt :: Maybe Int
  }

-- | A, the steps: W and R are computed from the start and the steps, and compared with the stated
-- ones.
--
-- What it proves: every solution Y of the dual has its range in the span of W and R, and the duals
-- of the problems before and after have the same optimal value.
checkSteps :: Problem -> Certificate -> Check Reduction
checkSteps problem certificate = do
  support <- case certificate.start of
    StartWhole -> pure [ identity block.size | block <- problem.blocks ]
    StartSupport supplied -> do
      matrices <- onePerBlock problem "start|support: one W0 matrix" supplied
      when (or (zipWith (\w block -> w.numRows /= block.size) matrices problem.blocks)) $
        refuse "start|support: W0 must have one row for each row of its block"
      pure matrices
  sequence_
    [ require (rank w == w.numColumns) $
        "start|support: the columns of W0 of block " <> showText b <> " are not independent"
    | StartSupport _ <- [certificate.start], (b, w) <- numbered support ]
  let start = MkReduction support [ noColumns block.size | block <- problem.blocks ] Nothing
      stepNumbers = zip [1 ..] certificate.steps
  end <- foldM (checkStep problem certificate) start stepNumbers
  statedSupport <- onePerBlock problem "support: one matrix" certificate.support
  statedSetAside <- onePerBlock problem "setaside: one matrix" certificate.setAside
  requireEqual "support" "W" statedSupport end.support
  requireEqual "setaside" "R" statedSetAside end.setAside
  case (certificate.end, end.removedObjectiveAt) of
    (Unresolved _, Just n) -> fails $ "end|Unresolved, but step " <> showText n
      <> " removes the objective: the steps prove DualInfeasible"
    (Minimal, Just n) -> fails $ "end|Minimal, but step " <> showText n <> " removes the objective"
    _ -> pure ()
  pure end
  where
    requireEqual key letter stated computed = sequence_
      [ require (s == m) $
          key <> " of block " <> showText b <> " differs from the computed " <> letter
      | (b, (s, m)) <- numbered (zip stated computed) ]

checkStep :: Problem -> Certificate -> Reduction -> (Int, Step) -> Check Reduction
checkStep problem certificate reduction (n, step) = case step of
  Expose exposing -> checkExposingStep problem certificate reduction n exposing
  Quotient quotient -> checkQuotientStep problem certificate reduction n quotient

-- | An exposing step, with D(d) = sum_k d_k F_k and Z = W^T D(d) W, turns W into W K.
checkExposingStep :: Problem -> Certificate -> Reduction -> Int -> ExposingStep -> Check Reduction
checkExposingStep problem certificate reduction n step = do
  direction <- numberedVariables problem ("step " <> showText n) step.direction
  mapM_ (requireBlock problem n . fst) step.kernels
  let change = sum [ coefficientOf problem k * x | (k, x) <- IntMap.toList direction ]
  require (change <= 0) $ stepName n <> "c.d = " <> showNumber change <> " > 0 (1)"
  require (change >= 0 || n == length certificate.steps) $
    stepName n <> "removes the objective but is not the last step (1)"
  let expected = [ b | (b, w) <- numbered reduction.support, w.numColumns > 0 ]
      given = map fst step.kernels
  if given /= expected
    then do
      fails $ stepName n <> "kernel lines for the blocks " <> showText given
        <> ", expected one for each block with columns left, in order: " <> showText expected
      pure reduction
    else do
      let kernels = IntMap.fromList step.kernels
      results <- forM (zip3 [0 ..] problem.blocks reduction.support) $ \(b, block, w) ->
        case IntMap.lookup b kernels of
          Nothing -> pure (w, False)
          Just kernel -> checkKernel (blockName n b) (exposedMatrix direction block) w kernel
      require (any snd results || change < 0) $ stepName n <> "removes nothing (6)"
      let removedNow = if change < 0 then Just n else Nothing
      pure MkReduction
        { support = map fst results
        , setAside = reduction.setAside
        , removedObjectiveAt = reduction.removedObjectiveAt <|> removedNow }
  where
    exposedMatrix direction = combination certificate.parameter direction . (.variableMatrices)

-- | One block of an exposing step, given D(d) and W: the new W, and whether it lost a column.
checkKernel :: Text -> [Entry] -> Matrix -> Kernel -> Check (Matrix, Bool)
checkKernel place exposed w = \case
  KernelSame -> do
    require (isZero z) $ place <> "kernel|same, but Z is not zero (2)"
    pure (w, False)
  KernelMatrix pivots k
    | k.numRows /= size || any (>= size) pivots || k.numColumns /= size - length pivots -> do
        fails $ place <> "a kernel of shape " <> showText (k.numRows, k.numColumns) <> " with "
          <> showText (length pivots) <> " pivot rows does not fit " <> showText size
          <> " columns of W (3)"
        pure (w, False)
    | otherwise -> do
        let others = [ i | i <- [0 .. size - 1], i `notElem` pivots ]
        require (selectRows others k == identity (length others)) $
          place <> "the rows of K outside the pivot rows are not the identity matrix (3)"
        require (isZero (multiply z k)) $ place <> "Z K is not zero (4)"
        require (positiveDefinite (selectRows pivots (selectColumns pivots z))) $
          place <> "Z is not positive definite on the pivot rows (5)"
        pure (multiply w k, not (null pivots))
  where
    size = w.numColumns
    z = multiply (transpose w) (multiplySymmetric exposed w)

-- | sum_k x_k F_k at this value of the parameter, with one entry for each place. (The matrices can
-- have many more entries together than there are places, and each entry costs a row in a product.)
combination :: Maybe Rational -> IntMap Rational -> IntMap [Polynomial] -> [Entry]
combination parameter x matrices =
  [ MkEntry i j value | ((i, j), value) <- Map.toList sums, value /= 0 ]
  where
    sums = Map.fromListWith (+) (concat (IntMap.intersectionWith scaled x matrices))
    scaled 0 _ = []
    scaled factor matrix =
      [ ((entry.row, entry.column), factor * entry.value) | entry <- valuesAt parameter matrix ]

-- | A quotient step moves common kernel vectors of all matrices from W to R.
checkQuotientStep :: Problem -> Certificate -> Reduction -> Int -> QuotientStep -> Check Reduction
checkQuotientStep problem certificate reduction n step = do
  sequence_ [ requireBlock problem n kernel.block | kernel <- step.commonKernels ]
  case step.validity of
    OnlyAt t -> require (certificate.parameter == Just t) $
      stepName n <> "quotient|point must name the point of the scope"
    EveryParameter -> pure ()
  let kernels = IntMap.fromList [ (kernel.block, kernel) | kernel <- step.commonKernels ]
      blocks = zip3 problem.blocks reduction.support reduction.setAside
  results <- forM (numbered blocks) $ \(b, (block, w, r)) -> case IntMap.lookup b kernels of
    Nothing -> pure (w, r)
    Just kernel -> checkCommonKernel (blockName n b) (matricesToTest block) w r kernel
  pure MkReduction
    { support = map fst results
    , setAside = map snd results
    , removedObjectiveAt = reduction.removedObjectiveAt }
  where
    matricesToTest block = case step.validity of
      EveryParameter ->
        [ (which, coefficientsOfPower power matrix)
        | power <- powers problem block, (which, matrix) <- namedMatrices block ]
      OnlyAt _ ->
        [ (which, valuesAt certificate.parameter matrix) | (which, matrix) <- namedMatrices block ]

-- | One block of a quotient step, given its matrices, W and R: the new W and R.
checkCommonKernel
  :: Text -> [(WhichMatrix, [Entry])] -> Matrix -> Matrix -> CommonKernel -> Check (Matrix, Matrix)
checkCommonKernel place matrices w r kernel
  | kernel.vectors.numRows /= w.numColumns || any (>= w.numColumns) kernel.deleted = do
      fails $ place <> "common kernel vectors of shape "
        <> showText (kernel.vectors.numRows, kernel.vectors.numColumns) <> " do not fit "
        <> showText w.numColumns <> " columns of W"
      pure (w, r)
  | otherwise = do
      require (selectRows kernel.deleted kernel.vectors == identity (length kernel.deleted)) $
        place <> "the rows Q of the common kernel vectors are not the identity matrix (1)"
      let vectors = multiply w kernel.vectors
          notInKernel (_, entries) =
            not (null entries || isZero (multiply (transpose w)
              (multiplySymmetric entries vectors)))
      case find notInKernel matrices of
        Nothing -> pure ()
        Just (which, _) -> fails $
          place <> "a common kernel vector is not in the kernel of " <> showWhichMatrix which
            <> " (2)"
      pure (dropColumns kernel.deleted w, joinColumns r vectors)

stepName :: Int -> Text
stepName n = "step " <> showText n <> ": "

blockName :: Int -> Int -> Text
blockName n b = "step " <> showText n <> " block " <> showText b <> ": "

requireBlock :: Problem -> Int -> Int -> Check ()
requireBlock problem n b = when (b >= length problem.blocks) $
  refuse (stepName n <> "block index out of range")

-- | The matrices, if there is one for each block, in order.
onePerBlock :: Problem -> Text -> BlockMatrices -> Check [Matrix]
onePerBlock problem what matrices = do
  unless (map fst matrices == [0 .. length problem.blocks - 1]) $
    refuse (what <> " for each block, in the order of the blocks")
  pure (map snd matrices)

-- | The numbers of the variables in place of their names.
numberedVariables :: Problem -> Text -> [(ByteString, Rational)] -> Check (IntMap Rational)
numberedVariables problem place named = fmap IntMap.fromList $ forM named $ \(name, x) ->
  case Map.lookup name problem.variableIndex of
    Nothing -> refuse (place <> ": unknown variable " <> showText name)
    Just k -> pure (k, x)

numbered :: [a] -> [(Int, a)]
numbered = zip [0 ..]

-- ------------------------------------------------------------ the hashes

checkFaceHash :: Problem -> Certificate -> Reduction -> Claim
checkFaceHash problem certificate reduction = case certificate.faceHash of
  Nothing -> MkClaim FaceHash NotClaimed computed
  Just stated -> MkClaim FaceHash (resultOf (hashDiffers stated computed)) computed
  where
    computed = sha256Hex . canonicalText problem $
      zipWith joinColumns reduction.support reduction.setAside

-- | The hash of the span of R may only be stated if no common kernel is left in W.
checkSetAsideHash :: Kept -> Certificate -> Reduction -> Claim
checkSetAsideHash kept certificate reduction = case certificate.setAsideHash of
  Nothing -> MkClaim SetAsideHash NotClaimed computed
  Just stated -> MkClaim SetAsideHash (resultOf (take 1 (hashDiffers stated computed <> left)))
    computed
  where
    computed = sha256Hex (canonicalText kept.problem reduction.setAside)
    left =
      [ "the span of R is not the whole common kernel: vectors are left in the final W, "
          <> Text.intercalate ", " [ showText k <> " in block " <> showText b
                                   | (b, k) <- dimensions ]
          <> "; write kernelhash|none"
      | not (null dimensions) ]
    dimensions = [ (b, k) | (b, k) <- numbered (commonKernelDimensions kept), k > 0 ]

hashDiffers :: Text -> Text -> [Text]
hashDiffers stated computed =
  [ "stated " <> stated <> ", computed " <> computed | stated /= computed ]

-- | For each block, the dimension of the space of vectors in the span of W that W^T F_k W sends to
-- 0 for every k and for F_0.
commonKernelDimensions :: Kept -> [Int]
commonKernelDimensions kept = zipWith dimension kept.problem.blocks kept.support
  where
    dimension block w = (foldl' (intersectKernel w) (identity w.numColumns)
      (matricesOf block)).numColumns
    matricesOf block = [ valuesAt kept.parameter matrix | (_, matrix) <- namedMatrices block ]
    intersectKernel w basis entries
      | basis.numColumns == 0 = basis
      | otherwise = multiply basis . nullSpace $
          multiply (transpose w) (multiplySymmetric entries (multiply w basis))

-- | The text whose hash identifies a subspace for each block, given by the columns of a matrix.
canonicalText :: Problem -> [Matrix] -> ByteString
canonicalText problem subspaces =
  Char8.concat (concat (zipWith3 blockLines [0 :: Int ..] problem.blocks subspaces))
  where
    blockLines b block subspace =
      line ["block", decimal b, block.name, decimal block.size, decimal basis.numRows]
        : [ line ["label", decimal i, label] | (i, label) <- numbered block.labels ]
        <> [ encodeUtf8 (Text.unwords (map showNumber row)) <> "\n"
           | basis.numRows > 0, row <- (transpose basis).rows ]
      where basis = canonicalBasis subspace
    line fields = Char8.intercalate "|" fields <> "\n"
    decimal = Char8.pack . show

-- | The basis in reduced row echelon form, as rows, of the span of the columns.
canonicalBasis :: Matrix -> Matrix
canonicalBasis subspace = fromRows (length basis) subspace.numRows basis
  where (basis, _) = echelonForm (transpose subspace)

-- ------------------------------------------------------------ the claims about matrices Y

-- | The problem, the value of its parameter, and the W that the steps leave.
data Kept = MkKept
  { problem   :: Problem
  , parameter :: Maybe Rational
  , support   :: [Matrix]
  }

-- | The numbers <F_k, W Y W^T>, summed over the blocks.
data Pairings = MkPairings
  { withConstant  :: Rational
  , withVariables :: IntMap Rational
  }

-- | <F_k, W Y W^T> for the variable k.
withVariable :: Pairings -> Int -> Rational
withVariable pairings k = IntMap.findWithDefault 0 k pairings.withVariables

-- | What the claims B, C and N have in common: every Y_b has the size of the support, is symmetric
-- and is positive definite. If not, there are no pairings.
--
-- Symmetry comes first. The test of positive definiteness reads one triangle, but <F, Y> sees both,
-- so an unsymmetric Y could pass otherwise.
checkDefinite :: Kept -> Text -> BlockMatrices -> Check (Maybe Pairings)
checkDefinite kept what stated = do
  matrices <- onePerBlock kept.problem (what <> ": one matrix Y") stated
  case concat (zipWith wrong (numbered matrices) kept.support) of
    reason : _ -> Nothing <$ fails reason
    [] -> pure (Just (pairingsWith kept matrices))
  where
    wrong (b, y) w = take 1 $
      [ "Y of block " <> showText b <> " has size " <> showText y.numRows
          <> ", the support has dimension " <> showText w.numColumns
      | y.numRows /= w.numColumns ]
      <> [ "Y of block " <> showText b <> " is not symmetric" | not (isSymmetric y) ]
      <> [ "Y of block " <> showText b <> " is not positive definite" | not (positiveDefinite y) ]

pairingsWith :: Kept -> [Matrix] -> Pairings
pairingsWith kept matrices = MkPairings
  { withConstant = sum [ pairWith y block.constantMatrix | (block, y) <- liftedByBlock ]
  , withVariables = IntMap.unionsWith (+)
      [ IntMap.map (pairWith y) block.variableMatrices | (block, y) <- liftedByBlock ] }
  where
    pairWith y matrix = pairing (valuesAt kept.parameter matrix) y
    liftedByBlock =
      [ (block, byPlace (multiply w (multiply y (transpose w))))
      | (block, w, y) <- zip3 kept.problem.blocks kept.support matrices, w.numColumns > 0 ]

byPlace :: Matrix -> Map (Int, Int) Rational
byPlace matrix = Map.fromList
  [ ((i, j), x) | (i, row) <- numbered matrix.rows, (j, x) <- numbered row, x /= 0 ]

-- | Requires <F_k, W Y W^T> = right k for every variable, and names the first one where it is not
-- so.
requirePairings :: Kept -> Pairings -> (Int -> Rational) -> Check ()
requirePairings kept pairings right =
  case find (\k -> withVariable pairings k /= right k) variables of
    Nothing -> pure ()
    Just k -> fails $ "<F_k, W Y W^T> = " <> showNumber (withVariable pairings k) <> ", not "
      <> showNumber (right k) <> ", for variable " <> showText k
  where variables = [0 .. length kept.problem.variableNames - 1]

-- | B, the witness: sum_b <F_k, W Y W^T> = y0 c_k for every k, with y0 > 0, and y0 = 1 if all c_k
-- are 0.
--
-- What it proves: no further exposing step exists, because <Z, Y> = y0 c.d <= 0 with Z >= 0 and Y >
-- 0 leaves only Z = 0.
checkWitness :: Kept -> Reduction -> DualMatrices -> Check Text
checkWitness kept reduction witness = do
  pairings <- checkDefinite kept "witness" witness.matrices
  case reduction.removedObjectiveAt of
    Just n -> fails ("step " <> showText n <> " removed the objective: no witness can exist")
    Nothing -> pure ()
  if hasObjective kept.problem
    then require (y0 > 0) ("y0 = " <> showNumber y0 <> " must be > 0")
    else require (y0 == 1) ("y0 = " <> showNumber y0 <> " must be 1, since all c_k are 0")
  whenDefinite pairings $ \found -> do
    requirePairings kept found (\k -> y0 * coefficientOf kept.problem k)
    pure ("y0 = " <> showNumber y0)
  where y0 = witness.value

-- | C, a bound: <F_k, W Y W^T> = c_k for every k, and the value is c_0 - <F_0, W Y W^T>.
--
-- What it proves: the minimum is at least the value. For a feasibility problem the value must be
-- positive, and there is no x with M(x) >= 0.
checkBound :: Kept -> DualMatrices -> Check Text
checkBound kept bound = do
  pairings <- checkDefinite kept "bound" bound.matrices
  whenDefinite pairings $ \found -> do
    let value = kept.problem.objectiveConstant - found.withConstant
    requirePairings kept found (coefficientOf kept.problem)
    requireValue bound.value value
    case kept.problem.sense of
      Minimize -> pure ("lower bound " <> showNumber value)
      Feasibility -> do
        require (value > 0) $
          "feasibility problem: the value " <> showNumber value
            <> " is not > 0, so it excludes nothing"
        pure ("no x exists, since the bound " <> showNumber value <> " is positive")

-- | N, no x: <F_k, W Y W^T> = 0 for every k, and <F_0, W Y W^T> < 0.
--
-- What it proves: there is no x with M(x) >= 0, whatever the c_k.
checkInfeasible :: Kept -> BlockMatrices -> Check Text
checkInfeasible kept matrices = do
  pairings <- checkDefinite kept "infeasible" matrices
  whenDefinite pairings $ \found -> do
    let constant = "<F_0, W Y W^T> = " <> showNumber found.withConstant
    requirePairings kept found (const 0)
    require (found.withConstant < 0) (constant <> " is not < 0")
    pure constant

whenDefinite :: Maybe Pairings -> (Pairings -> Check Text) -> Check Text
whenDefinite pairings check = maybe (pure "") check pairings

requireValue :: Rational -> Rational -> Check ()
requireValue stated computed = require (stated == computed) $
  "stated value " <> showNumber stated <> ", computed " <> showNumber computed

-- ------------------------------------------------------------ D and E, points; I, the end

data TestedRows = OnKeptSubspace | OnAllRows

-- | D, a point on the kept subspace: W^T M(x) W is positive definite. What it proves: the problem
-- restricted to W has a solution in its interior. This x need not satisfy M(x) >= 0.
--
-- E, a point: M(x) is positive definite. What it proves: x is allowed, and the minimum is at most
-- the value.
--
-- For both the value is c_0 + c.x.
checkPoint :: Kept -> TestedRows -> Point -> Check Text
checkPoint kept rows point = do
  x <- numberedVariables kept.problem "point" point.coordinates
  let value = kept.problem.objectiveConstant
        + sum [ coefficientOf kept.problem k * component | (k, component) <- IntMap.toList x ]
      matrixEntries block = valuesAt kept.parameter block.constantMatrix
        <> combination kept.parameter x block.variableMatrices
      isDefinite block w = positiveDefinite $ case rows of
        OnKeptSubspace -> multiply (transpose w) (multiplySymmetric (matrixEntries block) w)
        OnAllRows -> denseSymmetric block.size (matrixEntries block)
      definite = zipWith isDefinite kept.problem.blocks kept.support
      tested = case rows of { OnKeptSubspace -> "W^T M(x) W"; OnAllRows -> "M(x)" }
  case [ b | (b, False) <- numbered definite ] of
    [] -> pure ()
    b : _ -> fails (tested <> " is not positive definite on block " <> showText b)
  requireValue point.value value
  pure ("value " <> showNumber value)

-- | I, no solution of the dual: the last step has c.d < 0.
--
-- What it proves: no Y >= 0 satisfies <F_k, Y> = c_k for all k.
checkNoDualSolution :: Certificate -> Reduction -> Either Text Claim
checkNoDualSolution certificate reduction = case certificate.end of
  DualInfeasible -> claimFrom NoDualSolution $ case reduction.removedObjectiveAt of
    Just n | n == length certificate.steps ->
      pure ("step " <> showText n <> " removes the objective" <> suppliedRowsNote certificate)
    _ -> "" <$ fails "no step has c.d < 0, or it is not the last step"
  _ -> pure (MkClaim NoDualSolution NotClaimed "")
