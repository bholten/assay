{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- Translates the wire records into the core's types. Total, except
-- that a receipt can name something that is not a digest.
module Assay.Interpreter where

import qualified Data.Map as Map
import Data.Text (Text)

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Evidence
import Assay.Core.Plan
import qualified Assay.Data.Json as Wire
import qualified Assay.Data.V1.Receipt as Receipt
import qualified Assay.Data.V1.Report as Report
import qualified Assay.Data.V1.Standard as Standard

-- The standard, as the three lists `admit` takes.
interpretStandard :: Standard.Standard -> ([Probe], [Rule], [Axis])
interpretStandard standard =
  ( map interpretProbe standard.probes
  , map interpretRule standard.rules
  , map interpretAxis standard.axes
  )

interpretProbe :: Standard.Probe -> Probe
interpretProbe probe =
  Probe
    { id          = probe.id
    , requirement = case probe.requirement of
        Standard.NotRequired       -> NotRequired
        Standard.MayBeInapplicable -> RequiredMayBeInapplicable
        Standard.MustApply         -> RequiredMustApply
    , source      = case probe.source of
        Standard.Any    -> AnySource
        Standard.Is who -> SourceIs (SourceRef who)
    }

interpretRule :: Standard.Rule -> Rule
interpretRule rule =
  Rule
    { id        = rule.id
    , probe     = rule.probe
    , role      = case rule.role of
        Standard.Terminal -> Terminal
        Standard.Advisory -> Advisory
    , condition = case rule.when of
        Standard.Claim Standard.Satisfied -> ClaimIs ClaimSatisfied
        Standard.Claim Standard.Violated  -> ClaimIs ClaimViolated
        Standard.Observation name op expected ->
          ObservationIs name (interpretOp op) (interpretScalar expected)
    }

interpretOp :: Standard.Op -> Comparison
interpretOp Standard.Less           = LessThan
interpretOp Standard.LessOrEqual    = LessOrEqual
interpretOp Standard.Greater        = GreaterThan
interpretOp Standard.GreaterOrEqual = GreaterOrEqual
interpretOp Standard.Equal          = EqualTo
interpretOp Standard.Unequal        = NotEqualTo

interpretScalar :: Wire.Scalar -> Observation
interpretScalar (Wire.Numeric n) = Numeric n
interpretScalar (Wire.Textual t) = Textual t
interpretScalar (Wire.Boolean b) = Boolean b

interpretAxis :: Standard.Axis -> Axis
interpretAxis axis =
  Axis
    { id          = axis.id
    , probe       = axis.probe
    , observation = axis.observation
    , direction   = case axis.direction of
        Standard.Maximize -> Maximize
        Standard.Minimize -> Minimize
    , unit        = axis.unit
    }

-- What was read from a report's bytes. `summary` is dropped: nothing
-- reads it, and the bytes themselves are what is kept.
interpretReport :: Either Text Report.Report -> Content
interpretReport (Left why)     = Unreadable why
interpretReport (Right report) =
  Readable
    Stated { probe = report.probe, subject = SubjectId report.subject }
    ProbeReport
      { claim = case report.claim of
          Report.Satisfied     -> Satisfied
          Report.Violated      -> Violated
          Report.NotApplicable -> NotApplicable
          Report.Inconclusive  -> Inconclusive
      , observations = Map.map interpretScalar report.observations
      }

-- Refused if an entry is not a SHA-256 digest, or if the same digest
-- is listed twice. A basis other than the collector's assertion is
-- carried through as one that cannot be verified.
interpretReceipt :: Receipt.Receipt -> Either Text Receipt
interpretReceipt receipt = do
  entries <- traverse entry receipt.reports
  let vouched = Map.fromList entries
  if Map.size vouched /= length entries
    then Left "the same report is listed twice"
    else Right Receipt
           { collector = CollectorRef receipt.collector
           , subject   = SubjectId receipt.subject
           , vouched   = vouched
           , notes     = receipt.notes
           }
  where
    entry :: Receipt.Entry -> Either Text (Digest, Binding)
    entry listed =
      case digestFromHex listed.sha256 of
        Nothing     -> Left ("not a SHA-256 digest: " <> listed.sha256)
        Just digest -> Right (digest, Binding { probe = listed.probe, source = fmap established listed.source })

    established :: Receipt.Source -> Established
    established source =
      Established
        { source = SourceRef source.name
        , basis  = if source.basis == Receipt.collectorAssertion
                     then CollectorAssertion
                     else UnverifiedBasis source.basis
        }
