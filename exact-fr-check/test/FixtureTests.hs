{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

-- | The certificates of test-fixtures/certificates at the top of the repository. Each must hold, fail on
-- exactly the claims that the file MANIFEST names, or be refused.
module FixtureTests (readFixtureTests) where

import Data.ByteString qualified as ByteString
import Data.List (find, sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.IO.Utf8 qualified as Utf8
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.OsPath (encodeFS)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

import ExactFRCheck.Check
import ExactFRCheck.SelfTest (selfTest)

-- | A line of the file MANIFEST.
data Fixture = MkFixture
  { name            :: Text
  , problemFile     :: Text
  , certificateFile :: Text
  , expectedCode    :: Text
    -- | The printed names of the claims that must fail.
  , mustFail        :: [Text]
  , about           :: Text
  }

parseFixture :: Text -> Either Text Fixture
parseFixture line = case Text.splitOn "|" line of
  name : problem : certificate : code : failing : about ->
    Right (MkFixture name problem certificate code (Text.words failing)
      (Text.intercalate "|" about))
  _ -> Left line

readFixtureTests :: IO TestTree
readFixtureTests = do
  folder <- findFolder ["../test-fixtures/certificates", "test-fixtures/certificates"]
  manifest <- Text.lines <$> Utf8.readFile (folder </> "MANIFEST")
  pure $ testGroup "fixtures"
    [ testCase "the built-in test" (either (assertFailure . Text.unpack) pure selfTest)
    , testCase "the manifest names fixtures" (assertBool "it is empty" (not (null manifest)))
    , testGroup "certificates" (map (fixtureTest folder) manifest)
    , testCase "no such problem" (refusesFiles (folder </> "absent")
      (folder </> "toy-excluded.qcert"))
    , testCase "no such certificate"
        (refusesFiles (folder </> "toy-excluded.qsdp") (folder </> "absent"))
    ]
  where
    findFolder = \case
      folder : others -> do
        found <- doesFileExist (folder </> "MANIFEST")
        if found then pure folder else findFolder others
      [] -> error "test-fixtures/certificates/MANIFEST not found"

refusesFiles :: FilePath -> FilePath -> Assertion
refusesFiles problem certificate = do
  problemPath <- encodeFS problem
  certificatePath <- encodeFS certificate
  verdict <- checkFiles problemPath (Just certificatePath)
  exitCode verdict @?= 2

fixtureTest :: FilePath -> Text -> TestTree
fixtureTest folder line = case parseFixture line of
  Left text -> testCase "a line of the manifest" (assertFailure ("malformed: " <> Text.unpack text))
  Right fixture -> testCase (Text.unpack (fixture.name <> ": " <> fixture.about)) $ do
    let readFixture file = ByteString.readFile (folder </> Text.unpack file)
    problem <- readFixture fixture.problemFile
    certificate <- readFixture fixture.certificateFile
    let verdict = checkBytes problem certificate
    (Text.pack (show (exitCode verdict)), sort (map printedName (failedClaims verdict)))
      @?= (fixture.expectedCode, sort fixture.mustFail)
    case verdict of
      Refused _ -> pure ()
      Checked _ _ -> checksPrintedLines (Text.lines (decodeUtf8Lenient certificate)) verdict

-- | The lines of the steps, of a point on the support and of the end are each printed once, and say
-- so when what they claim holds on supplied rows only. The line @proved@ goes by the end of the
-- certificate, and proves nothing if a claim fails. It says that common null vectors may be left if
-- the certificate does not claim that there are none.
checksPrintedLines :: [Text] -> Verdict -> Assertion
checksPrintedLines certificate verdict = do
  mapM_ noted
    [ ("A", True)
    , ("D", states "point|support")
    , ("end", states "end|Minimal" || states "end|DualInfeasible")
    , ("proved", accepted)
    ]
  assertBool ("no line begins with " <> Text.unpack proved) (any (proved `Text.isPrefixOf`) printed)
  any ("common null vectors may be left" `Text.isInfixOf`) printed
    @?= (accepted && states "end|Minimal" && "kernelhash|none" `elem` certificate)
  where
    accepted = exitCode verdict == 0
    printed = Text.lines (renderVerdict verdict)
    states start = any (start `Text.isPrefixOf`) certificate
    suppliedRows = "start|support" `elem` certificate
    noted (key, dependsOnRows) = case filter ((key <> "|") `Text.isPrefixOf`) printed of
      [line] -> ("on the supplied rows only" `Text.isInfixOf` line) @?= (suppliedRows
        && dependsOnRows)
      lines_ -> assertFailure (show (length lines_) <> " lines " <> Text.unpack key)
    proved
      | not accepted = "proved|nothing"
      | otherwise = maybe "proved|not finished:" snd (find (states . fst) finished)
    finished =
      [ ( "end|Minimal"
        , "proved|minimal: the rows that were removed are not needed, and no further exposing step exists" )
      , ("end|DualInfeasible", "proved|infeasible: no Y >= 0 satisfies the equations of the dual") ]
