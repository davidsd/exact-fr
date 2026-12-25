{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | The command line of exact-fr.
module Options
  ( Subcommand (..)
  , ReplayOptions (..)
  , ReplayOutput (..)
  , StatusOptions (..)
  , ProveMinimalOptions (..)
  , FaceHashOptions (..)
  , ConvertProblemOptions (..)
  , SolverErrorOptions (..)
  , ReduceOptions (..)
  , StepSources (..)
  , StepSource (..)
  , CertifyOptions (..)
  , SolverFileOptions (..)
  , NamedObjective (..)
  , parseOptions
  , readOptions
  , showPrecision
  ) where

import Data.Bits (countTrailingZeros, shiftR)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isDigit)
import Data.List (intercalate)
import Data.Word (Word64)
import Launch (SdpbLaunch (..))
import Options.Applicative
import System.OsPath (OsPath)

import ExactFR.ObjectiveProgram (Extremum (..))
import ExactFR.Path (toPath)
import ExactFR.Reduce (defaultPrecisions)
import ExactFR.Types (Precision (..))

data Subcommand
  = Reduce ReduceOptions
  | Certify CertifyOptions
  | Replay ReplayOptions
  | Status StatusOptions
  | ProveMinimal ProveMinimalOptions
  | SolverFile SolverFileOptions
  | FaceHash FaceHashOptions
  | ConvertProblem ConvertProblemOptions
  | SolverError SolverErrorOptions
  | SharedMemoryLimit
  deriving stock (Eq, Show)

data StatusOptions = MkStatusOptions
  { certificate :: OsPath
    -- | The certificate must be of this problem, if it is given.
  , problem     :: Maybe OsPath
  }
  deriving stock (Eq, Show)

data ProveMinimalOptions = MkProveMinimalOptions
  { problem     :: OsPath
  , certificate :: OsPath
  , output      :: OsPath
    -- | The folder with the solver's dual solution.
  , dual        :: OsPath
  }
  deriving stock (Eq, Show)

data FaceHashOptions = MkFaceHashOptions
  { problem     :: OsPath
  , certificate :: OsPath
  }
  deriving stock (Eq, Show)

data ConvertProblemOptions = MkConvertProblemOptions
  { input  :: OsPath
  , output :: OsPath
  }
  deriving stock (Eq, Show)

data SolverErrorOptions = MkSolverErrorOptions
  { -- | SDPB's output.
    logFile          :: OsPath
    -- | The output of earlier runs, at the beginning of the file.
  , numBytesToIgnore :: Int
  }
  deriving stock (Eq, Show)

data ReplayOptions = MkReplayOptions
  { problem     :: OsPath
  , certificate :: OsPath
  , output      :: Maybe ReplayOutput
  }
  deriving stock (Eq, Show)

data ReplayOutput = MkReplayOutput
  { -- | The certificate to write.
    file   :: OsPath
    -- | The certificate that proves the start of the given one.
  , parent :: Maybe OsPath
  }
  deriving stock (Eq, Show)

data ReduceOptions = MkReduceOptions
  { problem     :: OsPath
  , output      :: OsPath
  , start       :: Maybe OsPath
  , work        :: Maybe OsPath
  , maxSteps    :: Maybe Int
  , precisions  :: [Precision]
  , prime       :: Maybe Word64
  , sdpb        :: SdpbLaunch
  , prediction  :: Maybe OsPath
  , stepsOf     :: Maybe StepSources
  , resume      :: Bool
  , retryFailed :: Bool
  }
  deriving stock (Eq, Show)

-- | Certificates of other problems, as given (for the provenance) and as understood.
data StepSources = MkStepSources
  { given   :: String
  , sources :: [StepSource]
  }
  deriving stock (Eq, Show)

-- | A certificate of another problem, whose steps are tried.
data StepSource = MkStepSource
  { certificate :: OsPath
  , problem     :: OsPath
    -- | Is added to the indices in the names of its variables.
  , offset      :: Int
  }
  deriving stock (Eq, Show)

data CertifyOptions = MkCertifyOptions
  { problem       :: OsPath
  , certificate   :: OsPath
  , output        :: OsPath
  , work          :: Maybe OsPath
  , sdpb          :: SdpbLaunch
  , precisions    :: [Precision]
  , reserveFactor :: Integer
  , symmetry      :: Bool
  , solution      :: Maybe OsPath
  }
  deriving stock (Eq, Show)

data SolverFileOptions = MkSolverFileOptions
  { problem       :: OsPath
  , certificate   :: OsPath
  , output        :: OsPath
  , precision     :: Precision
  , reserveFactor :: Integer
  , symmetry      :: Bool
  , objective     :: Maybe NamedObjective
  , extremum      :: Extremum
  }
  deriving stock (Eq, Show)

-- | An objective by its name in a file.
data NamedObjective = MkNamedObjective
  { file :: OsPath
  , name :: ByteString
  }
  deriving stock (Eq, Show)

-- | Read the arguments of this process. Wrong usage ends it with exit code 2.
readOptions :: IO Subcommand
readOptions = customExecParser preferences program

parseOptions :: [String] -> ParserResult Subcommand
parseOptions = execParserPure preferences program

preferences :: ParserPrefs
preferences = prefs (showHelpOnEmpty <> columns 100)

program :: ParserInfo Subcommand
program = described "Exact facial reduction of semidefinite programs with rational data" $
  commandGroupOf "Commands"
    [ ( "reduce"
      , "Reduce PROBLEM, from the whole space or from the subspace that another certificate keeps. "
        <> "The steps, the end and its proof are written to OUT, which is also updated after every "
        <> "step. Exit code 0: the reduction is finished, 4: its end is Unresolved"
      , Reduce <$> reduceOptions )
    , ( "certify"
      , "On the subspace that CERT keeps, for a problem without an objective: prove that there is "
        <> "no x, or find one. OUT is CERT with this claim. Exit code 0: a claim is proved, 4: "
        <> "undecided"
      , Certify <$> certifyOptions )
    , ( "replay"
      , "Take the steps of CERT on PROBLEM, which can be another problem than its own, and compare "
        <> "the subspaces. OUT is a certificate for PROBLEM. Exit code 0: accepted, 1: refused"
      , Replay <$> replayOptions )
    , ( "status"
      , "Does CERT say that its reduction is finished? Exit code 0: Minimal or DualInfeasible; 1: "
        <> "not finished, cut off, or of another problem; 2: no such file. exact-fr-check says "
        <> "whether it is true"
      , Status <$> (MkStatusOptions <$> certificateFile <*> optional problemFile) )
    ]
  <|> commandGroupOf "Commands for special uses"
    [ ( "prove-minimal"
      , "Prove that no further step exists after those of CERT, from the dual solution of a "
        <> "finished solve on the kept subspace. The solution is moved exactly onto the equations "
        <> "and tested. OUT is CERT with the end Minimal and this proof"
      , ProveMinimal <$> proveMinimalOptions )
    , ( "solver-file"
      , "Write a program on the subspace that CERT keeps for SDPB, without solving it: the one "
        <> "that certify would solve at one precision, or that of an objective"
      , SolverFile <$> solverFileOptions )
    , ( "face-hash"
      , "Print the hash of the face that CERT keeps"
      , FaceHash <$> (MkFaceHashOptions <$> problemFile <*> certificateFile) )
    , ( "convert-problem"
      , "Read a problem file of version 0 or 1 and write it in version 1. Prints the SHA-256 of "
        <> "the new file"
      , ConvertProblem <$>
          (MkConvertProblemOptions <$> problemFile
            <*> pathArgument "OUT.qsdp" "the file to write") )
    , ( "solver-error"
      , "Print SDPB's own error in the last run that LOG holds, on one line. A second line says "
        <> "kind|lost-positivity (a matrix was not positive definite), kind|checkpoint-refused "
        <> "(damaged files, or of another number of processes) or kind|other (memory, disk, a "
        <> "crash)"
      , SolverError <$> solverErrorOptions )
    , ( "shared-memory-limit"
      , "Print the value of SDPB's --maxSharedMemory that reduce and certify use: a tenth of the "
        <> "machine's memory, or of the memory limit of this process's cgroup"
      , pure SharedMemoryLimit )
    ]
  where
    commandGroupOf title commands = hsubparser $
      commandGroup (title <> ":") <> metavar "COMMAND" <> foldMap subcommand commands
    subcommand (name, what, options) = command name (described what options)

described :: String -> Parser a -> ParserInfo a
described what options =
  info (options <**> helper) (fullDesc <> progDesc what <> failureCode 2)

replayOptions :: Parser ReplayOptions
replayOptions = MkReplayOptions
  <$> problemFile
  <*> certificateFile
  <*> optional (MkReplayOutput <$> outputCertificate <*> optional parent)
  where
    parent = pathOption "parent" "PARENT.qcert" $
      "for a certificate with a supplied start: one that starts from the whole space and ends at "
      <> "this start; it is replayed too"

reduceOptions :: Parser ReduceOptions
reduceOptions = MkReduceOptions
  <$> problemFile
  <*> outputCertificate
  <*> optional (pathOption "start" "CERT.qcert"
        "start from the subspace that this certificate keeps (default: the whole space)")
  <*> workOption
  <*> optional (option (number "a number of steps")
        (long "max-steps" <> metavar "N" <> help "stop after so many steps (default: no limit)"))
  <*> precisionsOption
  <*> optional (option (eitherReader primeNumber)
        (long "prime" <> metavar "P"
          <> help "try this prime first in the computations modulo a prime"))
  <*> sdpbLaunch
  <*> optional (pathOption "prediction" "FILE" $
        "look first for steps toward this predicted end: a certificate, whose kept subspace is the "
        <> "prediction, or a prediction file. A wrong prediction only costs time")
  <*> optional (option (eitherReader stepSources)
        (long "steps-of" <> metavar "CERT:PROBLEM[:OFFSET],..." <> help (
          "first try the steps of these certificates of other problems. Their variables are found "
          <> "here by name, after OFFSET is added to the indices in the names. A step that fails "
          <> "here is completed with the variables that the other problems lack")))
  <*> flagOption "resume" (
        "continue the unfinished reduction in OUT after its last step, and keep a finished one, if "
        <> "the exact checks confirm it. Another file is renamed to OUT.other")
  <*> flagOption "retry-failed" "with --resume, solve again at a precision that failed before"
  where stepSources text = MkStepSources text <$> traverse stepSource (splitOn ',' text)

certifyOptions :: Parser CertifyOptions
certifyOptions = MkCertifyOptions
  <$> problemFile
  <*> certificateFile
  <*> outputCertificate
  <*> workOption
  <*> sdpbLaunch
  <*> precisionsOption
  <*> reserveOption
  <*> symmetryOption
  <*> optional (pathOption "solution" "DIR" $
        "solve nothing: take the point from DIR/x.txt, a solution of the program that solver-file "
        <> "writes for CERT")

proveMinimalOptions :: Parser ProveMinimalOptions
proveMinimalOptions = MkProveMinimalOptions
  <$> problemFile
  <*> certificateFile
  <*> outputCertificate
  <*> pathOption "dual" "DIR" "the folder with Y_matrix_0.txt, Y_matrix_1.txt, ..."

solverErrorOptions :: Parser SolverErrorOptions
solverErrorOptions = MkSolverErrorOptions
  <$> pathArgument "LOG" "SDPB's output"
  <*> argument (number "a number of bytes")
        (metavar "BYTES" <> value 0 <> help "skip so many bytes, the output of earlier runs")

solverFileOptions :: Parser SolverFileOptions
solverFileOptions = MkSolverFileOptions
  <$> problemFile
  <*> certificateFile
  <*> pathArgument "OUT.dat-s" "the file to write"
  <*> option (eitherReader precision)
        (long "precision" <> metavar "BITS:DIGITS" <> value defaultPrecision
          <> help ("the number of bits, and the n of a duality gap of 10^-n (default: "
                    <> showPrecision defaultPrecision <> ")"))
  <*> reserveOption
  <*> symmetryOption
  <*> optional (option (eitherReader fileAndName)
        (long "objective" <> metavar "FILE:NAME"
          <> help ("write the program of this objective: the line objective|NAME|c0|k:c k:c ... "
                    <> "of FILE")))
  <*> option minMax
        (long "sense" <> metavar "min|max" <> value Minimum
          <> help "minimize or maximize the objective (default: min)")
  where
    defaultPrecision = MkPrecision { bits = 128, gapDigits = 15 }
    minMax = eitherReader $ \case
      "min" -> Right Minimum
      "max" -> Right Maximum
      text -> Left ("expected min or max, got " <> show text)
    fileAndName text = case break (== ':') (reverse text) of
      (name, _ : file) | not (null name), not (null file) -> Right MkNamedObjective
        { file = toPath (reverse file), name = Char8.pack (reverse name) }
      _ -> Left ("expected FILE:NAME, got " <> show text)

problemFile, certificateFile, outputCertificate :: Parser OsPath
problemFile = pathArgument "PROBLEM.qsdp" "the problem"
certificateFile = pathArgument "CERT.qcert" "a certificate of the problem"
outputCertificate = pathArgument "OUT.qcert" "the certificate to write"

workOption :: Parser (Maybe OsPath)
workOption = optional $ pathOption "work" "DIR"
  "the folder for the solvers' files; one process at a time (default: OUT.work)"

sdpbLaunch :: Parser SdpbLaunch
sdpbLaunch = MkSdpbLaunch
  <$> optional (pathOption "sdpb" "DIR" "the folder that holds sdpb (default: sdpb on the PATH)")
  <*> optional (pathOption "sdpb-environment" "FILE"
        "a file that bash sources before it starts SDPB, for example to set LD_LIBRARY_PATH")
  <*> option (number "a number of processes")
        (long "cores" <> metavar "N" <> value 1 <> showDefault
          <> help "the number of MPI processes of SDPB")

precisionsOption :: Parser [Precision]
precisionsOption = option (eitherReader (traverse precision . splitOn ',')) $
  long "precisions" <> metavar "BITS:DIGITS,..." <> value defaultPrecisions
  <> help ("the precisions to try in turn: the number of bits, and the n of a duality gap of 10^-n "
            <> "(default: " <> intercalate "," (map showPrecision defaultPrecisions) <> ")")

reserveOption :: Parser Integer
reserveOption = option (number "a whole number") $
  long "reserve-factor" <> metavar "F" <> value 1000 <> showDefault
  <> help "keep the solver's Y at least F times the duality gap away from the boundary of the cone"

symmetryOption :: Parser Bool
symmetryOption = option onOff $
  long "symmetry" <> metavar "on|off" <> value True
  <> help ("use the symmetries that the problem states to split the blocks for the solver "
            <> "(default: on)")

pathArgument :: String -> String -> Parser OsPath
pathArgument name what = toPath <$> strArgument (metavar name <> help what)

pathOption :: String -> String -> String -> Parser OsPath
pathOption name placeholder what =
  toPath <$> strOption (long name <> metavar placeholder <> help what)

-- | An option without a value. Scripts may give it more than once.
flagOption :: String -> String -> Parser Bool
flagOption name what = not . null <$> many (flag' () (long name <> help what))

onOff :: ReadM Bool
onOff = eitherReader $ \case
  "on" -> Right True
  "off" -> Right False
  text -> Left ("expected on or off, got " <> show text)

-- | A nonnegative whole number in decimal digits.
number :: Integral a => String -> ReadM a
number what = eitherReader (wholeNumber what)

wholeNumber :: Integral a => String -> String -> Either String a
wholeNumber what text
  | not (null text), all isDigit text, toInteger converted == wanted = Right converted
  | otherwise = Left ("expected " <> what <> ", got " <> show text)
  where
    wanted = read text
    converted = fromInteger wanted

-- | An odd prime below 2^63, as the computations modulo a prime need.
primeNumber :: String -> Either String Word64
primeNumber text = do
  p <- wholeNumber "an odd prime below 2^63" text
  if p > 2 && p < 2 ^ (63 :: Int) && isPrime p
    then Right p
    else Left ("expected an odd prime below 2^63, got " <> show text)

-- | The test of Miller and Rabin with the first twelve primes as bases, which makes no mistake
-- below 2^64.
isPrime :: Word64 -> Bool
isPrime p
  | p `elem` bases                    = True
  | p < 2 || any (divides p) bases    = False
  | otherwise                         = all passes bases
  where
    bases = [2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37]
    divides n q = n `mod` q == 0
    -- p - 1 = 2^twos * odd
    twos = countTrailingZeros (p - 1)
    odd' = (p - 1) `shiftR` twos
    passes base =
      let next x = x * x `mod` toInteger p
          squares = take twos (iterate next (power (toInteger base) odd'))
      in take 1 squares == [1] || toInteger p - 1 `elem` squares
    -- base^n modulo p
    power :: Integer -> Word64 -> Integer
    power _ 0 = 1
    power base n =
      let half = power (base * base `mod` toInteger p) (n `div` 2)
      in if n `mod` 2 == 0 then half else base * half `mod` toInteger p

-- | BITS:DIGITS.
precision :: String -> Either String Precision
precision text = case splitOn ':' text of
  [bits, gapDigits] ->
    MkPrecision <$> wholeNumber "a number of bits" bits
      <*> wholeNumber "a number of digits" gapDigits
  _ -> Left ("expected BITS:DIGITS, got " <> show text)

showPrecision :: Precision -> String
showPrecision given = show given.bits <> ":" <> show given.gapDigits

-- | CERT:PROBLEM[:OFFSET].
stepSource :: String -> Either String StepSource
stepSource text = case splitOn ':' text of
  [certificate, problem] -> Right (MkStepSource (toPath certificate) (toPath problem) 0)
  [certificate, problem, offset] ->
    MkStepSource (toPath certificate) (toPath problem) <$> wholeNumber "a whole number" offset
  _ -> Left ("expected CERT:PROBLEM[:OFFSET], got " <> show text)

splitOn :: Char -> String -> [String]
splitOn separator text = case break (== separator) text of
  (piece, _ : rest) -> piece : splitOn separator rest
  (piece, [])       -> [piece]
