{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE StrictData          #-}

-- | The test of itself that the checker makes at every start: a certificate that is built in must
-- pass, and three corrupted copies must fail, each on its own claim. The certificate and its
-- problem are test-fixtures/certificates/toy-excluded.
module ExactFRCheck.SelfTest (selfTest) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)

import ExactFRCheck.Check
import ExactFRCheck.Number (showText)
import ExactFRCheck.Problem (sha256Hex)

problemText :: ByteString
problemText = Char8.unlines
  [ "format|exact-fr-problem|1", "name|self-test (toy-excluded)", "sense|feasibility", "nfree|3"
  , "free|0|a", "free|1|b", "free|2|u"
  , "block|0|A|2", "label|0|0|r0", "label|0|1|r1", "block|1|B|1", "label|1|0|s0", "block|2|C|1"
  , "label|2|0|s0"
  , "F|0|0|0|0|1", "F|0|0|1|1|1", "F|1|0|0|-1|-1", "F|1|0|0|2|1", "F|2|0|0|2|-1" ]

-- | With this hash of the problem.
certificateText :: ByteString -> ByteString
certificateText problemHash = Char8.unlines
  [ "format|exact-fr-certificate|1", "problem|" <> problemHash <> "|self-test.qsdp", "scope|none"
  , "start|whole"
  , "step|1|expose", "d|a|1", "kernel|0|2|1|0", "0", "1", "kernel|1|same", "kernel|2|same"
  , "step|2|quotient|all", "common|0|1|1|0", "1"
  , "support|0|2|0", "support|1|1|1", "1", "support|2|1|1", "1"
  , "setaside|0|2|1", "0", "1", "setaside|1|1|0", "setaside|2|1|0"
  , "facehash|3cdf2d777ab426feb41111066fbe6924d9b5878f28556651309489e68dad2800"
  , "kernelhash|67182b69b28fb25eddb7ae7f2bd0c04d1f117d9aeebafd5e072563ba1cd28c37"
  , "witness|1", "Y|0|0", "Y|1|1", "1", "Y|2|1", "1"
  , "bound|1", "Y|0|0", "Y|1|1", "1", "Y|2|1", "1"
  , "end|Minimal" ]

-- | Replaces the first place where these lines stand.
replaceLines :: [ByteString] -> [ByteString] -> ByteString -> ByteString
replaceLines old new = Char8.unlines . go . Char8.lines
  where
    go allLines@(line : below)
      | take (length old) allLines == old = new <> drop (length old) allLines
      | otherwise = line : go below
    go [] = []

data Case = MkCase
  { name        :: Text
  , certificate :: ByteString
    -- | The claims that must fail. Others that rest on them can fail too.
  , mustFail    :: [ClaimName]
  }

selfTest :: Either Text ()
selfTest = for_ cases $ \case_ -> do
  let verdict = checkBytes problemText case_.certificate
      code = if null case_.mustFail then 0 else 1
  if exitCode verdict == code && all (`elem` failedClaims verdict) case_.mustFail
    then Right ()
    else Left $ case_.name <> ": expected the failures " <> showText case_.mustFail <> ", got "
      <> renderVerdict verdict
  where
    right = certificateText (encodeUtf8 (sha256Hex problemText))
    cases =
      [ MkCase "the built-in certificate" right []
      , MkCase "an entry of Y changed"
          (replaceLines ["bound|1", "Y|0|0", "Y|1|1", "1"] ["bound|1", "Y|0|0", "Y|1|1", "2"] right)
          [Bound]
      , MkCase "a kernel vector changed"
          (replaceLines ["kernel|0|2|1|0", "0", "1"] ["kernel|0|2|1|0", "1", "1"] right)
          [Steps]
      , MkCase "the wrong hash of the problem" (certificateText (Char8.replicate 64 '0'))
        [ProblemHash]
      ]
