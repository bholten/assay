{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The collector's receipt on the wire: `assay-receipt/v1`.

One per collection, written by whoever gathered the reports. It is
the collector's testimony: which subject the reports belong to, which
bytes it received, and who answered.

    { "receipt": "assay-receipt/v1",
      "collector": "clerk:equipment-board",
      "subject": "coil-D",
      "reports": [ { "sha256": "9f2c...", "probe": "tensile",
                     "source": "lab:pull-frame",
                     "basis": "collector_assertion" } ],
      "notes": { "handling": "no report by the deadline" } }

`sha256` is the digest of a report's bytes exactly as received. A
report whose bytes are not listed is not covered by this receipt.
`probe` is the probe the report is for. This binding, and not what
the report says, decides where the report counts.
`source` is who answered; omit it if the collector cannot say. A
source always comes with its `basis`: on what grounds the collector
names it. `collector_assertion` is the collector's own word, and is
the only basis Assay can act on today. `notes` are remarks on probes
the collector has no report for.

A receipt must not be written by a report's own source: a source that
vouches for itself establishes nothing.
-}
module Assay.Data.V1.Receipt
  ( version
  , Receipt(..)
  , Entry(..)
  , Source(..)
  , collectorAssertion
  , decode
  , encode
  ) where

import Control.Monad (unless)
import Data.Aeson ((.:), (.:?), (.!=))
import qualified Data.Aeson as J
import qualified Data.Aeson.Encoding as E
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.Types as J
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as Lazy
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)

import Assay.Data.Json

version :: Text
version = "assay-receipt/v1"

data Receipt = Receipt
  { collector :: Text
  , subject   :: Text
  , reports   :: [Entry]
  , notes     :: Map Text Text
  }
  deriving (Eq, Show)

data Entry = Entry
  { sha256 :: Text
  , probe  :: Text
  , source :: Maybe Source
  }
  deriving (Eq, Show)

-- Who answered, and on what basis the collector says so. The basis is
-- kept as written: what Assay makes of it is decided at assessment.
data Source = Source
  { name  :: Text
  , basis :: Text
  }
  deriving (Eq, Show)

collectorAssertion :: Text
collectorAssertion = "collector_assertion"

decode :: ByteString -> Either Text Receipt
decode = decodeWith parseReceipt

parseReceipt :: J.Value -> J.Parser Receipt
parseReceipt = J.withObject "receipt" $ \o -> do
  onlyFields ["receipt", "collector", "subject", "reports", "notes"] o
  stated <- o .: "receipt"
  unless (stated == version) $
    fail ("unknown receipt version " ++ show (stated :: Text) ++ " (expected " ++ show version ++ ")")
  collector <- o .: "collector"
  subject   <- o .: "subject"
  reports   <- o .: "reports" >>= traverse parseEntry
  notes     <- o .:? "notes" .!= mempty
  pure Receipt { collector = collector, subject = subject, reports = reports, notes = notes }

parseEntry :: J.Value -> J.Parser Entry
parseEntry = J.withObject "receipt entry" $ \o -> do
  onlyFields ["sha256", "probe", "source", "basis"] o
  sha256 <- o .: "sha256"
  probe  <- o .: "probe"
  name   <- o .:? "source"
  basis  <- o .:? "basis"
  source <- case (name, basis) of
    (Nothing, Nothing) -> pure Nothing
    (Just who, Just on) -> pure (Just Source { name = who, basis = on })
    (Just _, Nothing)   -> fail "a source needs a basis"
    (Nothing, Just _)   -> fail "a basis needs a source"
  pure Entry { sha256 = sha256, probe = probe, source = source }

-- Compact JSON with fields in the order of the example above, and a
-- final newline. `notes` is left out when there are none.
encode :: Receipt -> Lazy.ByteString
encode receipt = E.encodingToLazyByteString document <> "\n"
  where
    document = E.pairs $ mconcat $
      [ E.pair "receipt" (E.text version)
      , E.pair "collector" (E.text receipt.collector)
      , E.pair "subject" (E.text receipt.subject)
      , E.pair "reports" (E.list entry receipt.reports)
      ]
      ++ [ E.pair "notes" (E.pairs (mconcat [ E.pair (Key.fromText probe) (E.text note)
                                            | (probe, note) <- Map.toAscList receipt.notes ]))
         | not (Map.null receipt.notes) ]

    entry :: Entry -> E.Encoding
    entry listed = E.pairs $ mconcat $
      E.pair "sha256" (E.text listed.sha256)
        : E.pair "probe" (E.text listed.probe)
        : concat [ [ E.pair "source" (E.text source.name), E.pair "basis" (E.text source.basis) ]
                 | Just source <- [listed.source] ]
