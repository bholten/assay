{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
A source's report on the wire: `assay-report/v1`.

What one source says about one subject, for one probe.

    { "report": "assay-report/v1",
      "probe": "tensile",
      "subject": "coil-A",
      "claim": "satisfied",
      "observations": { "breaking.kn": 34 },
      "summary": "pulled to break" }

`claim` is one of `satisfied`, `violated`, `not_applicable`,
`inconclusive`. `observations` and `summary` may be omitted. An
observation is a number, a string or true/false.

There is no account of how the source's procedure ran. A source whose
procedure broke reports `inconclusive` and may say why in `summary`,
which nothing reads.

Everything the report says about itself is a claim, `probe` and
`subject` included. Which probe and subject it really belongs to, and
who really wrote it, is the collector's testimony
(`Assay.Data.V1.Receipt`). A report that does not decode is not
examined further: nothing is salvaged from it.
-}
module Assay.Data.V1.Report
  ( version
  , Report(..)
  , Claim(..)
  , decode
  ) where

import Control.Monad (unless)
import Data.Aeson ((.:), (.:?), (.!=))
import qualified Data.Aeson as J
import qualified Data.Aeson.Types as J
import Data.ByteString (ByteString)
import Data.Map (Map)
import Data.Text (Text)

import Assay.Data.Json

version :: Text
version = "assay-report/v1"

data Report = Report
  { probe        :: Text
  , subject      :: Text
  , claim        :: Claim
  , observations :: Map Text Scalar
  , summary      :: Maybe Text
  }
  deriving (Eq, Show)

data Claim
  = Satisfied
  | Violated
  | NotApplicable
  | Inconclusive
  deriving (Eq, Show)

decode :: ByteString -> Either Text Report
decode = decodeWith parseReport

parseReport :: J.Value -> J.Parser Report
parseReport = J.withObject "report" $ \o -> do
  onlyFields ["report", "probe", "subject", "claim", "observations", "summary"] o
  stated <- o .: "report"
  unless (stated == version) $
    fail ("unknown report version " ++ show (stated :: Text) ++ " (expected " ++ show version ++ ")")
  probe        <- o .: "probe"
  subject      <- o .: "subject"
  claim        <- o .: "claim" >>= parseClaim
  observations <- o .:? "observations" .!= mempty >>= traverse parseScalar
  summary      <- o .:? "summary"
  pure Report
    { probe = probe, subject = subject, claim = claim
    , observations = observations, summary = summary }

parseClaim :: Text -> J.Parser Claim
parseClaim "satisfied"      = pure Satisfied
parseClaim "violated"       = pure Violated
parseClaim "not_applicable" = pure NotApplicable
parseClaim "inconclusive"   = pure Inconclusive
parseClaim other            =
  fail ("claim: " ++ show other ++ " is not one of satisfied, violated, not_applicable, inconclusive")
