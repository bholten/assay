{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
A collector's tool: write a receipt for reports already gathered.

This is not part of the assessment, and nothing in `Assay.Core`
imports it. It exists so that a collector can state its testimony in
the form the assessment reads.

It is deliberately incapable of producing evidence:

  * It never looks inside a report. A report is bytes to be hashed.
    Nothing a report says about itself (its probe, its subject, who
    wrote it) reaches the receipt.
  * Everything else comes from whoever invokes it: the collector's
    name, the subject, which probe each report is for, who answered
    for it, and any remark on a probe with no report. Nothing is
    inferred and nothing is defaulted. A report listed with no source
    says only that these bytes were received for that probe. A source
    is always written with the one basis this tool can honestly give:
    the collector says so.
  * It runs nothing and fetches nothing.

So a receipt made here is exactly as trustworthy as the party that
ran this. It must be run by whoever gathered the reports, and not by
a report's own source: a source that vouches for itself establishes
nothing. What a receipt claims is checked where it is used, at
assessment: the bytes against the digests, what each report says of
itself against the receipt, and each stated source against what the
standard expects.
-}
module Assay.Collector.Receipt
  ( Gathered(..)
  , create
  ) where

import Data.ByteString (ByteString)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text

import Assay.Core.Digest
import qualified Assay.Data.V1.Receipt as Wire

-- One report as gathered: the probe the collector gathered it for,
-- its bytes, and who answered, if the collector can say.
data Gathered = Gathered
  { probe  :: Text
  , bytes  :: ByteString
  , source :: Maybe Text
  }
  deriving (Eq, Show)

{-
The receipt for a collection. Entries are in digest order, so the
same collection gives the same receipt however it was listed.

Refused when the collector, the subject or a probe is not named, when
a source is given but empty, or when the same bytes are listed for
two probes or under two sources. Listing the same bytes twice in the
same way is harmless and yields one entry.
-}
create :: Text -> Text -> [(Text, Text)] -> [Gathered] -> Either Text Wire.Receipt
create collector subject notes gathered = do
  named "the collector" collector
  named "the subject" subject
  mapM_ (named "a note's probe" . fst) notes
  mapM_ (named "a report's probe") [ report.probe | report <- gathered ]
  mapM_ (maybe (Right ()) (named "a source")) [ report.source | report <- gathered ]
  entries <- Map.traverseWithKey agreed listed

  if Map.size noted /= length notes
    then Left "two notes are given for the same probe"
    else Right Wire.Receipt
           { collector = collector
           , subject   = subject
           , reports   = [ Wire.Entry { sha256 = digestHex digest, probe = probe, source = fmap asserted source }
                         | (digest, (probe, source)) <- Map.toAscList entries ]
           , notes     = noted
           }

  where
    noted = Map.fromList notes

    asserted :: Text -> Wire.Source
    asserted who = Wire.Source { name = who, basis = Wire.collectorAssertion }

    -- Everything said about the same bytes.
    listed :: Map.Map Digest [(Text, Maybe Text)]
    listed = Map.fromListWith (++)
      [ (digestOf report.bytes, [(report.probe, report.source)]) | report <- gathered ]

    agreed :: Digest -> [(Text, Maybe Text)] -> Either Text (Text, Maybe Text)
    agreed digest said =
      case said of
        first : rest | all (== first) rest -> Right first
        _ -> Left ("the same report (sha256 " <> digestHex digest <> ") is listed for different probes or sources")

    named :: Text -> Text -> Either Text ()
    named what value
      | Text.null (Text.strip value) = Left (what <> " must be named")
      | otherwise                    = Right ()
