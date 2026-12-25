{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StrictData            #-}

-- | For a problem without an objective: a proof that there is no x, or a point x, on the kept
-- subspace.
--
-- The solver solves the program of "ExactFR.FeasibilityProgram". From its solution either Y is made
-- exact ('projectDual'), or x is rounded, and the result is tested exactly. If neither works, the
-- next precision is tried. If the solver did not work at any precision, that is an error.
--
-- The reserve in the program can make it unbounded when x can go to infinity, and then there is no
-- usable x. So if the first solution gives neither, and no sign of a proof, the program is solved
-- again without the reserve, only for a point.
module ExactFR.Certify
  ( CertifySettings (..)
  , CertifyResult (..)
  , certify
  , pointFromSolution
  , writeFeasibilityProgram
  , projectDual
  ) where

import Control.Exception (displayException, throwIO)
import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Ratio (denominator, numerator, (%))
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import System.Directory.OsPath (createDirectoryIfMissing)
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))

import ExactFR.DirectionMatrix
import ExactFR.Failure (ReductionFailure, failWith, orFail)
import ExactFR.FeasibilityProgram
import ExactFR.LinearAlgebra
import ExactFR.Outcome (acceptBound, checkPoint)
import ExactFR.Path (pathString, toPath)
import ExactFR.Restrict
import ExactFR.Rounding (roundTo)
import ExactFR.Sdpb (readMatrixFile)
import ExactFR.Solver
import ExactFR.Symmetry (SymmetryBasis (..), identityBasis, symmetryBasis)
import ExactFR.Time (timed)
import ExactFR.Types
import ExactFR.Witness (ontoEquations, roundedMatrix, toBlocks, entryOf)

data CertifySettings = MkCertifySettings
  { solver        :: Solver
    -- | To try in turn.
  , precisions    :: [Precision]
    -- | The reserve is this times the solver's tolerance.
  , reserveFactor :: Integer
    -- | For the solver's files.
  , workFolder    :: OsPath
    -- | Whether to use the symmetries that the problem states.
  , useSymmetry   :: Bool
  , logLine       :: String -> IO ()
  }

data CertifyResult = MkCertifyResult
  { outcome         :: Outcome
    -- | What was found, or why nothing.
  , note            :: String
    -- | The solver's s.
  , margin          :: Maybe Double
  , provenanceLines :: [(ByteString, ByteString)]
  }

-- | The program for the solver, and what it was made from.
data Preparation = MkPreparation
  { restricted  :: RestrictedProblem
  , independent :: IndependentVariables
  , basis       :: SymmetryBasis
  , program     :: FeasibilityProgram
  }

prepare :: (String -> IO ()) -> Bool -> Problem -> Subspace -> IO Preparation
prepare logLine useSymmetry problem subspace = do
  when (problem.sense /= Feasibility || hasObjective problem) $
    failWith "certify is for problems without an objective"
  restricted <- orFail (orMessage (restrict problem subspace))
  independent <- orFail (independentVariables primes restricted IntMap.empty)
  logLine $ "certify: kept rows " ++ show (dimensions subspace) ++ ", independent variables "
    ++ show (length independent.variables)
  basis <- if useSymmetry
    then orFail (symmetryBasis problem subspace restricted independent.variables)
    else pure (identityBasis restricted independent.variables ["symmetries are not used"])
  mapM_ (logLine . ("  symmetry: " ++)) basis.notes
  let program = feasibilityProgram basis restricted
      sizes = map (length . (.rows)) program.components
  logLine $ "  the solver's program: " ++ show (length program.variables) ++ " variables and s, "
    ++ show (length sizes) ++ " blocks of sizes " ++ showSizes sizes
  pure MkPreparation { restricted = restricted, independent = independent, basis = basis
                     , program = program }
  where
    showSizes sizes = unwords
      [ show size ++ (if count > 1 then "x" ++ show count else "")
      | (size, count) <- Map.toDescList (Map.fromListWith (+) [ (n, 1 :: Int) | n <- sizes ]) ]

reserveAt :: Integer -> Precision -> Rational
reserveAt reserveFactor precision = reserveFactor % (10 ^ precision.gapDigits)

undecided :: String -> CertifyResult
undecided why = MkCertifyResult
  { outcome = noOutcome, note = "undecided: " ++ why, margin = Nothing, provenanceLines = [] }

-- | Find a proof or a point.
certify :: CertifySettings -> Problem -> Subspace -> IO CertifyResult
certify settings problem subspace
  | totalDimension subspace == 0 = pure (undecided "nothing is left")
  | otherwise = do
      preparation <- prepare settings.logLine settings.useSymmetry problem subspace
      -- the reasons at the precisions before, the last one first
      let go reasons [] = case sequence reasons of
            Just (failure : _) -> throwIO failure
            _ -> pure
              (undecided "no precision gave a proof or a point that passed the exact test")
          go reasons (precision : rest) =
            certifyAt settings problem preparation precision
              >>= either (\why -> go (why : reasons) rest) pure
      go [] settings.precisions

-- | At one precision. 'Left': nothing was found, and the solver's failure if it worked in no solve.
certifyAt
  :: CertifySettings -> Problem -> Preparation -> Precision
  -> IO (Either (Maybe ReductionFailure) CertifyResult)
certifyAt settings problem preparation precision = do
  solved <- solveWith folder reserve
  let looksInfeasible = either (const False) ((> 0) . (.dualObjective)) solved
      infeasible = do
        solution <- first (const "no solution") solved
        unless looksInfeasible $ Left "the dual objective is not positive"
        proposal <- proposedDual preparation.restricted preparation.basis preparation.program
          reserve solution.y
        projectDual problem preparation.restricted preparation.independent proposal
  case (infeasible, pointOf solved) of
    (Right (bound, how), _) -> do
      say ("proof that there is no x: " ++ how)
      pure $ found solved noOutcome { bound = Just bound } ("no x exists: " ++ how) []
    (_, Right (point, how)) -> do
      say ("point: " ++ how)
      pure $ found solved noOutcome { pointOnKept = Just point } ("a point on the kept subspace: "
        ++ how) []
    (Left noProof, Left noPoint)
      | looksInfeasible -> nothingFound Nothing noProof noPoint
      | otherwise -> do
          again <- solveWith (folder </> toPath "without-reserve") 0
          case pointOf again of
            Right (point, how) -> do
              say ("point, without the reserve: " ++ how)
              pure $ found again noOutcome { pointOnKept = Just point }
                ("a point on the kept subspace: " ++ how ++ " (solved without the reserve)")
                [("certify-point-solve", "without the reserve")]
            Left noPointAgain -> nothingFound (failureIn solved >> failureIn again) noProof
              (noPoint ++ "; without the reserve: " ++ noPointAgain)
  where
    say what = settings.logLine ("  " ++ show precision.bits ++ " bits: " ++ what)
    folder = settings.workFolder </> toPath ("precision" ++ show precision.bits)
    reserve = reserveAt settings.reserveFactor precision

    -- 'Left' with the solver's failure if it did not work
    solveWith :: OsPath -> Rational -> IO (Either (Maybe ReductionFailure) Solution)
    solveWith solveFolder givenReserve = do
      let file = solveFolder </> toPath "certify.dat-s"
      createDirectoryIfMissing True solveFolder
      File.writeFile file (feasibilityProgramText (decimalDigits precision) givenReserve
        preparation.program)
      (result, time) <- timed $ settings.solver.solve
        MkSolveRequest { problemFile = file, workFolder = solveFolder, precision = precision }
      let kind = if givenReserve == 0 then "without the reserve, " else ""
      case result of
        Solved solution -> do
          say $ kind ++ solution.status ++ ", s = " ++ maybe "?" show (marginOf solution)
            ++ ", dual objective " ++ showDouble solution.dualObjective
              ++ costOf givenReserve solution
            ++ " [solve " ++ time ++ "]"
          pure (Right solution)
        FailedNumerically why -> do
          say (kind ++ "the solver found no solution: " ++ why)
          pure (Left Nothing)
        FailedOtherwise failure -> do
          say (kind ++ displayException failure)
          pure (Left (Just failure))
    failureIn = either id (const Nothing)
    costOf givenReserve solution = case unsnoc solution.x of
      Just (values, s) | givenReserve /= 0 ->
        ", cost of the reserve " ++ showDouble (givenReserve * traceOfSolution preparation.program
          values s)
      _ -> ""

    pointOf solved = first (const "no solution") solved
      >>= roundedPoint problem preparation . (.x)
    found solved outcome note lines' = Right MkCertifyResult
      { outcome = outcome
      , note = note
      , margin = either (const Nothing) marginOf solved
      , provenanceLines =
          [ ("certify-solver", Char8.pack (either (const "") (.solver) solved))
          , ("certify-precision", Char8.pack (show precision.bits ++ " bits, gap 1e-"
            ++ show precision.gapDigits))
          , ("certify-reserve", Char8.pack (showDouble reserve)) ]
          ++ symmetryLines preparation ++ lines' }
    nothingFound failure noProof noPoint = do
      say ("no proof that there is no x (" ++ noProof ++ "), and no point (" ++ noPoint ++ ")")
      pure (Left failure)

symmetryLines :: Preparation -> [(ByteString, ByteString)]
symmetryLines preparation = [ ("certify-symmetry", Char8.pack note)
                            | note <- preparation.basis.notes ]

showDouble :: Rational -> String
showDouble q = show (fromRational q :: Double)

-- | The solver's s, its last variable.
marginOf :: Solution -> Maybe Double
marginOf solution = fromRational . snd <$> unsnoc solution.x

-- | The point from the solver's variables, rounded, with how it was made. The first of several
-- precisions is taken for which it passes the exact test.
roundedPoint :: Problem -> Preparation -> [Rational] -> Either String (Point, String)
roundedPoint problem preparation solverVariables = case unsnoc solverVariables of
  Just (values, s)
    | length values /= length program.variables -> Left $
        "the solution has " ++ show (length solverVariables) ++ " variables, and the program "
        ++ show (length program.variables + 1)
    | s >= 0 -> Left ("s = " ++ showDouble s ++ " is not negative")
    | otherwise -> firstRight "no rounding gave a positive definite matrix"
        [ (pointAt x, "x rounded to 2^-" ++ show bits ++ ", positive definite in every block")
            <$ checkPoint preparation.restricted x
        | bits <- [16, 24, 32, 48, 64, 96, 128, 192, 256]
        , let x = IntMap.map (roundTo bits) (variablesFrom program values) ]
  Nothing -> Left "the solution has no variables"
  where
    program = preparation.program
    pointAt :: IntMap Rational -> Point
    pointAt x = MkPoint
      { value = 0
      , coordinates = [ (problem.variableNames Vector.! k, value) | (k, value) <- IntMap.toList x
                      , value /= 0 ] }

-- | The point from the file @x.txt@ of a solve that was made elsewhere, of the file that
-- 'writeFeasibilityProgram' writes for the same subspace.
pointFromSolution :: (String -> IO ()) -> Bool -> OsPath -> Problem -> Subspace -> IO CertifyResult
pointFromSolution logLine useSymmetry folder problem subspace = do
  preparation <- prepare logLine useSymmetry problem subspace
  solverVariables <- concat <$> readMatrixFile (folder </> toPath "x.txt")
  let provenanceLines = ("certify-solution", Char8.pack (pathString folder))
        : symmetryLines preparation
  case roundedPoint problem preparation solverVariables of
    Left why -> do
      logLine ("  no point from the solution in " ++ pathString folder ++ ": " ++ why)
      pure (undecided why) { provenanceLines = provenanceLines }
    Right (point, how) -> do
      logLine ("  point from the solution in " ++ pathString folder ++ ": " ++ how)
      pure MkCertifyResult
        { outcome = noOutcome { pointOnKept = Just point }
        , note = "a point on the kept subspace: " ++ how ++ ", from a solve made before"
        , margin = fromRational . snd <$> unsnoc solverVariables
        , provenanceLines = provenanceLines }

-- | Write the program that 'certify' would solve first at this precision, with this factor for the
-- reserve, without solving it.
writeFeasibilityProgram
  :: (String -> IO ()) -> Bool -> Integer -> Precision -> OsPath -> Problem -> Subspace -> IO ()
writeFeasibilityProgram logLine useSymmetry reserveFactor precision file problem subspace = do
  preparation <- prepare logLine useSymmetry problem subspace
  File.writeFile file $
    feasibilityProgramText (decimalDigits precision) (reserveAt reserveFactor precision)
      preparation.program
  logLine $ "  written: " ++ pathString file ++ " (" ++ show precision.bits ++ " bits, gap 1e-"
    ++ show precision.gapDigits ++ "; not solved)"

firstRight :: String -> [Either String a] -> Either String a
firstRight none results = maybe (Left none) Right (listToMaybe [ x | Right x <- results ])

-- | Move a proposal for Y exactly onto the equations sum_b <W^T F_{k,b} W, Y_b> = 0, for a proof
-- that there is no x: its entries are rounded, and as many as there are equations are then solved
-- for. The first of several precisions is taken for which the result passes the exact test. Also
-- how it was made.
projectDual
  :: Problem -> RestrictedProblem -> IndependentVariables -> Vector [[Rational]]
  -> Either String (Bound, String)
projectDual problem restricted independent proposal = do
  pivots <- if numEquations == 0 then Right [] else orMessage $
    pivotColumnsModP independent.prime numEquations (Vector.length unknowns)
      [ (equation, unknown, value)
      | (unknown, equation, value) <- residueEntries independent.prime (Vector.toList unknowns) ]
  when (length pivots /= numEquations) $
    Left ("the equations have rank " ++ show (length pivots) ++ " < " ++ show numEquations
      ++ " modulo a prime")
  firstRight "no rounding gave a positive definite Y"
    [ first (("rounded to 2^-" ++ show bits ++ ": ") ++) (projectedAt pivots bits)
    | bits <- [24, 32, 48, 64, 96, 128, 160] ]
  where
    numEquations = length independent.variables
    equationOf = IntMap.fromList (zip independent.variables [0 ..])
    -- the entries of Y that occur in the equations: the place, and equation -> coefficient
    byPlace = Map.fromListWith IntMap.union
      [ ((b, (entry.row, entry.column)), IntMap.singleton equation
        (multiplicity entry * entry.value))
      | (b, block) <- zip [0 ..] (Vector.toList restricted.blocks)
      , (k, entries) <- IntMap.toList block.variableMatrices
      , Just equation <- [IntMap.lookup k equationOf], entry <- entries ]
    multiplicity entry = if entry.row == entry.column then 1 else 2
    unknowns = Vector.fromList (Map.elems byPlace)
    proposed = toBlocks proposal

    projectedAt pivots bits = do
      solved <- ontoEquations numEquations unknowns pivots $ Vector.fromList
        [ roundTo bits (entryOf proposed b place) | (b, place) <- Map.keys byPlace ]
      let ofPlace = Map.fromList
            [ (place, value) | (i, place) <- zip [0 ..] (Map.keys byPlace)
            , Just value <- [IntMap.lookup i solved] ]
          dual = Vector.imap (\b block -> roundedMatrix bits proposed ofPlace b block.size)
            restricted.blocks
          largest = maximum (0 : map numBits (IntMap.elems solved))
      bound <- acceptBound problem restricted dual
      pure ( bound
           , "Y rounded to 2^-" ++ show bits ++ " and moved onto the " ++ show numEquations
             ++ " equations (entries of up to " ++ show largest
               ++ " bits), positive definite, value "
             ++ showDouble bound.value )
    numBits q = bitLength (abs (numerator q)) + bitLength (denominator q)
    bitLength n = length (takeWhile (> 0) (iterate (`div` 2) n))
