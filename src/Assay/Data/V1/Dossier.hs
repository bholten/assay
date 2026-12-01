{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The dossier on the wire: `assay-dossier/v1`.

Assay's one output. It records an outcome and how it was reached, and
it is a pure function of the documents handed in: there is no clock,
host or path in it, so the same documents give the same bytes, and
anyone holding them can recompute the dossier and compare.

An assessment that was made:

    { "dossier": "assay-dossier/v1",
      "algebra": "assay-algebra/v1",
      "outcome": "assessed",
      "standard": { "sha256": "..." },
      "receipt": { "sha256": "..." },
      "subject": "coil-D",
      "collector": "clerk:equipment-board",
      "classification": "eligible",
      "eligibility": "substantive",
      "probes": [ ... ], "rules": [ ... ], "axes": [ ... ],
      "requirements": [ ... ],
      "inventory": { "refused": [ ... ], "extraneous": [ ... ], "unreceived": [ ... ] } }

`classification` is `reject`, `escalate` or `eligible`. `eligibility`
is present only with `eligible`, and is `substantive` or `vacuous`.

One that was not:

    { "dossier": "assay-dossier/v1",
      "algebra": "assay-algebra/v1",
      "outcome": "not_assessed",
      "subject": "coil-D",
      "standard": { "sha256": "..." },
      "receipt": { "sha256": "..." },
      "obstacles": [ { "obstacle": "standard_refused", "problems": [ ... ] } ] }

Documents are named by the digest of their bytes and are not copied
in. Nothing here restates anything else in it: which axes were
measured, for instance, is read off `axes`.

Reading one back (`decode`) is for selection, and takes from a
dossier only what selection reads: whether an assessment was made,
the standard, the procedure, the subject, the classification and the
axes. Those are read strictly, and the dossier must have exactly the
fields a dossier has. The other sections are checked for presence and
kind and are otherwise not interpreted: they are there for a reader,
and a dossier can always be recomputed from its documents and
compared.
-}
module Assay.Data.V1.Dossier
  ( version
  , encode
  , Carried(..)
  , decode
  , axisAbsence
  ) where

import Control.Monad (unless, when)
import Data.Aeson ((.:), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.Encoding as J
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.Types as A
import qualified Data.ByteString as Strict
import Data.ByteString.Lazy (ByteString)
import Data.List (nub)
import Data.Scientific (Scientific)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Text (Text)

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Evidence
import Assay.Core.Plan
import Assay.Core.Selection (Candidate(..), Reading(..), Standing(..))
import Assay.Data.Json (decodeWith, onlyFields)
import Assay.Dossier

version :: Text
version = "assay-dossier/v1"

-- Compact JSON with fields in a fixed order, and a final newline.
encode :: Outcome -> ByteString
encode outcome = J.encodingToLazyByteString (encodeOutcome outcome) <> "\n"

-- Building blocks: an object with its fields in the order given.
object :: [(Text, J.Encoding)] -> J.Encoding
object fields = J.pairs (mconcat [ J.pair (Key.fromText name) value | (name, value) <- fields ])

tagged :: Text -> Text -> [(Text, J.Encoding)] -> J.Encoding
tagged field tag rest = object ((field, J.text tag) : rest)

sha256 :: Digest -> J.Encoding
sha256 = J.text . digestHex

document :: Digest -> J.Encoding
document digest = object [("sha256", sha256 digest)]

nonEmpty :: (a -> J.Encoding) -> NonEmpty a -> J.Encoding
nonEmpty encodeOne = J.list encodeOne . NE.toList

encodeOutcome :: Outcome -> J.Encoding
encodeOutcome (NotAssessed unassessed) =
  object
    [ ("dossier", J.text version)
    , ("algebra", J.text unassessed.algebra)
    , ("outcome", J.text "not_assessed")
    , ("subject", encodeSubject unassessed.subject)
    , ("standard", document unassessed.standard)
    , ("receipt", document unassessed.receipt)
    , ("obstacles", nonEmpty encodeObstacle unassessed.obstacles)
    ]
encodeOutcome (Assessed dossier) =
  object $
    [ ("dossier", J.text version)
    , ("algebra", J.text dossier.algebra)
    , ("outcome", J.text "assessed")
    , ("standard", document dossier.standard)
    , ("receipt", document dossier.receipt)
    , ("subject", encodeSubject dossier.subject)
    , ("collector", encodeCollector dossier.collector)
    ]
    ++ encodeClassification dossier.assessment.classification ++
    [ ("probes", J.list (encodeProbe dossier.evidence) (Map.toAscList dossier.assessment.probeFindings))
    , ("rules", J.list encodeRule dossier.assessment.ruleFindings)
    , ("axes", J.list encodeAxis dossier.assessment.axisFindings)
    , ("requirements", J.list encodeRequirement dossier.assessment.requirementFindings)
    , ("inventory", encodeInventory dossier.evidence)
    ]

encodeSubject :: SubjectId -> J.Encoding
encodeSubject (SubjectId subject) = J.text subject

encodeCollector :: CollectorRef -> J.Encoding
encodeCollector (CollectorRef collector) = J.text collector

encodeSource :: SourceRef -> J.Encoding
encodeSource (SourceRef source) = J.text source

encodeClassification :: Classification -> [(Text, J.Encoding)]
encodeClassification Reject                   = [("classification", J.text "reject")]
encodeClassification Escalate                 = [("classification", J.text "escalate")]
encodeClassification (Eligible Substantively) = [("classification", J.text "eligible"), ("eligibility", J.text "substantive")]
encodeClassification (Eligible Vacuously)     = [("classification", J.text "eligible"), ("eligibility", J.text "vacuous")]

-- One entry per declared probe: what evidence there was for it, and
-- what that evidence established. Observations appear only for an
-- applicable finding, because nothing else may be read.
encodeProbe :: Reconciled -> (Text, ProbeFinding) -> J.Encoding
encodeProbe evidence (probe, finding) =
  object $
    [ ("id", J.text probe)
    , ("evidence", encodeSlot) ]
    ++ encodeFinding

  where
    encodeSlot =
      case Map.lookup probe evidence.slots of
        Just (NoEvidence problem) -> encodeEvidenceProblem problem
        Just (Admitted _)         ->
          tagged "status" "admitted" $
            [ ("sha256", sha256 digest) | Just digest <- [Map.lookup probe evidence.admitted] ]
            ++ concat [ [ ("source", encodeSource answered.source), ("basis", encodeBasis answered.basis) ]
                      | Just answered <- [Map.lookup probe evidence.answered] ]
        Nothing                   -> encodeEvidenceProblem (Missing Nothing)

    encodeFinding =
      case finding of
        NoAdmittedReport _        -> [("finding", J.text "no_admitted_report")]
        InconclusiveFinding       -> [("finding", J.text "inconclusive")]
        Inapplicable              -> [("finding", J.text "inapplicable")]
        Applicable claim observed ->
          [ ("finding", J.text "applicable")
          , ("claim", J.text (case claim of
                                ClaimSatisfied -> "satisfied"
                                ClaimViolated  -> "violated"))
          , ("observations", object [ (name, encodeObservation value) | (name, value) <- Map.toAscList observed ])
          ]

encodeBasis :: SourceBasis -> J.Encoding
encodeBasis CollectorAssertion     = J.text "collector_assertion"
encodeBasis (UnverifiedBasis name) = J.text name

encodeObservation :: Observation -> J.Encoding
encodeObservation (Numeric n) = J.scientific n
encodeObservation (Textual t) = J.text t
encodeObservation (Boolean b) = J.bool b

encodeEvidenceProblem :: EvidenceProblem -> J.Encoding
encodeEvidenceProblem (Missing note)        = tagged "status" "missing" [ ("note", J.text text) | Just text <- [note] ]
encodeEvidenceProblem (Rejected refusals)   = tagged "status" "rejected" [("refusals", nonEmpty encodeRefusal refusals)]
encodeEvidenceProblem (Conflicting digests) = tagged "status" "conflicting" [("reports", nonEmpty sha256 digests)]

encodeRefusal :: Refusal -> J.Encoding
encodeRefusal refusal =
  object
    [ ("sha256", sha256 refusal.digest)
    , ("problems", nonEmpty encodeReportProblem refusal.problems)
    ]

encodeReportProblem :: ReportProblem -> J.Encoding
encodeReportProblem (ProbeMismatch receipt report) =
  tagged "problem" "probe_mismatch" [("receipt", J.text receipt), ("report", J.text report)]
encodeReportProblem (SubjectMismatch receipt report) =
  tagged "problem" "subject_mismatch" [("receipt", encodeSubject receipt), ("report", encodeSubject report)]
encodeReportProblem (SourceNotEstablished expected) =
  tagged "problem" "source_not_established" [("expected", encodeSource expected)]
encodeReportProblem (SourceMismatch expected established) =
  tagged "problem" "source_mismatch" [("expected", encodeSource expected), ("established", encodeSource established)]
encodeReportProblem (SourceBasisUnverified expected basis) =
  tagged "problem" "source_basis_unverified" [("expected", encodeSource expected), ("basis", J.text basis)]
encodeReportProblem (InvalidReport detail) =
  tagged "problem" "invalid_report" [("detail", J.text detail)]

encodeRule :: RuleFinding -> J.Encoding
encodeRule finding =
  object $
    [ ("id", J.text finding.findingRule)
    , ("probe", J.text finding.findingProbe)
    , ("role", J.text (case finding.findingRole of
                         Terminal -> "terminal"
                         Advisory -> "advisory"))
    ]
    ++ case finding.findingOutcome of
         Fired                -> [("outcome", J.text "fired")]
         NotFired             -> [("outcome", J.text "not_fired")]
         Vacuous              -> [("outcome", J.text "vacuous")]
         NotEvaluated problem -> ("outcome", J.text "not_evaluated") : ruleProblem "reason" problem

-- A rule's problem, as fields of whatever it is reported on. Why the
-- probe has no admitted report is on the probe's own entry, and is
-- not repeated.
ruleProblem :: Text -> RuleProblem -> [(Text, J.Encoding)]
ruleProblem field (ProbeUnadmitted _)            = [(field, J.text "no_admitted_report")]
ruleProblem field ProbeInconclusive              = [(field, J.text "inconclusive")]
ruleProblem field (ObservationMissing name)      = [(field, J.text "observation_missing"), ("observation", J.text name)]
ruleProblem field (ObservationIncomparable name) = [(field, J.text "observation_incomparable"), ("observation", J.text name)]
ruleProblem field (MissingProbeFinding probe)    = [(field, J.text "probe_finding_missing"), ("probe", J.text probe)]

-- `result` is `measured`, `inapplicable` or `incomplete`. The last
-- two are different things: an inapplicable axis does not apply to
-- this subject, an incomplete one was not established.
encodeAxis :: AxisFinding -> J.Encoding
encodeAxis finding =
  object $
    [ ("id", J.text finding.axis.id)
    , ("probe", J.text finding.axis.probe)
    , ("observation", J.text finding.axis.observation)
    , ("direction", J.text (case finding.axis.direction of
                              Maximize -> "maximize"
                              Minimize -> "minimize"))
    , ("unit", J.text finding.axis.unit)
    ]
    ++ case finding.result of
         Measured value              -> [("result", J.text "measured"), ("value", J.scientific value)]
         Unmeasured AxisInapplicable -> [("result", J.text "inapplicable")]
         Unmeasured absence          -> [("result", J.text "incomplete"), ("reason", J.text (axisAbsence absence))]

-- Why an axis has no value, as written. The axis entry already
-- names the observation and the probe.
axisAbsence :: AxisAbsence -> Text
axisAbsence (AxisUnadmitted _)          = "no_admitted_report"
axisAbsence AxisInconclusive            = "inconclusive"
axisAbsence AxisInapplicable            = "inapplicable"
axisAbsence (AxisObservationMissing _)  = "observation_missing"
axisAbsence (AxisObservationInvalid _)  = "observation_not_a_number"
axisAbsence (AxisProbeFindingMissing _) = "probe_finding_missing"

-- One entry per required probe.
encodeRequirement :: (Text, RequirementFinding) -> J.Encoding
encodeRequirement (probe, finding) =
  object $
    ("probe", J.text probe)
      : case finding of
          Discharged ByFinding         -> [("status", J.text "discharged"), ("by", J.text "finding")]
          Discharged ByInapplicability -> [("status", J.text "discharged"), ("by", J.text "inapplicability")]
          Undischarged failures        -> [("status", J.text "undischarged"), ("reasons", nonEmpty encodeRequirementFailure failures)]

encodeRequirementFailure :: RequirementFailure -> J.Encoding
encodeRequirementFailure (RequiredUnadmitted _)        = tagged "reason" "no_admitted_report" []
encodeRequirementFailure RequiredInconclusive          = tagged "reason" "inconclusive" []
encodeRequirementFailure RequiredNotApplicable         = tagged "reason" "not_applicable" []
encodeRequirementFailure (IncompleteRule rule problem) =
  tagged "reason" "incomplete_rule" (("rule", J.text rule) : ruleProblem "problem" problem)
encodeRequirementFailure (IncompleteAxis axis absence) =
  tagged "reason" "incomplete_axis" [("axis", J.text axis), ("problem", J.text (axisAbsence absence))]

-- Everything handed in that did not fill a slot, and everything the
-- receipt lists that was not handed in.
encodeInventory :: Reconciled -> J.Encoding
encodeInventory evidence =
  object
    [ ("refused", J.list encodeRefused evidence.refusals)
    , ("extraneous", J.list encodeExtraneous evidence.extraneous)
    , ("unreceived", J.list encodeUnreceived evidence.unreceived)
    ]

  where
    encodeUnreceived :: (Text, Digest) -> J.Encoding
    encodeUnreceived (probe, digest) = object [("probe", J.text probe), ("sha256", sha256 digest)]

    encodeRefused :: (Text, Refusal) -> J.Encoding
    encodeRefused (probe, refusal) =
      object
        [ ("probe", J.text probe)
        , ("sha256", sha256 refusal.digest)
        , ("problems", nonEmpty encodeReportProblem refusal.problems)
        ]

encodeExtraneous :: Extraneous -> J.Encoding
encodeExtraneous aside =
  object $
    ("sha256", sha256 aside.digest)
      : case aside.reason of
          Unvouched             -> [("reason", J.text "unvouched")]
          UndeclaredProbe probe -> [("reason", J.text "undeclared_probe"), ("probe", J.text probe)]

encodeObstacle :: Obstacle -> J.Encoding
encodeObstacle (StandardUnreadable detail) = tagged "obstacle" "standard_unreadable" [("detail", J.text detail)]
encodeObstacle (ReceiptUnreadable detail)  = tagged "obstacle" "receipt_unreadable" [("detail", J.text detail)]
encodeObstacle (ReceiptForAnotherSubject asked stated) =
  tagged "obstacle" "receipt_for_another_subject" [("asked_for", encodeSubject asked), ("receipt", encodeSubject stated)]
encodeObstacle (StandardRefused problems)  = tagged "obstacle" "standard_refused" [("problems", nonEmpty encodePlanProblem problems)]

encodePlanProblem :: PlanProblem -> J.Encoding
encodePlanProblem NoProbes                                   = tagged "problem" "no_probes" []
encodePlanProblem (DuplicateProbe probe)                     = tagged "problem" "duplicate_probe" [("probe", J.text probe)]
encodePlanProblem (DuplicateRule rule)                       = tagged "problem" "duplicate_rule" [("rule", J.text rule)]
encodePlanProblem (DuplicateAxis axis)                       = tagged "problem" "duplicate_axis" [("axis", J.text axis)]
encodePlanProblem (RuleProbeUndeclared rule probe)           = tagged "problem" "rule_probe_undeclared" [("rule", J.text rule), ("probe", J.text probe)]
encodePlanProblem (AxisProbeUndeclared axis probe)           = tagged "problem" "axis_probe_undeclared" [("axis", J.text axis), ("probe", J.text probe)]
encodePlanProblem (TerminalRuleOnUnrequiredProbe rule probe) = tagged "problem" "terminal_rule_on_unrequired_probe" [("rule", J.text rule), ("probe", J.text probe)]
encodePlanProblem (OrderingNeedsNumber rule)                 = tagged "problem" "ordering_needs_number" [("rule", J.text rule)]

-- Reading a dossier back ---------------------------------------------

-- What a dossier carries, as far as selection is concerned.
data Carried
  = CarriesAssessment Candidate
  | CarriesNoAssessment
  deriving (Eq, Show)

decode :: Strict.ByteString -> Either Text Carried
decode = decodeWith parseDossier

parseDossier :: A.Value -> A.Parser Carried
parseDossier = A.withObject "dossier" $ \o -> do
  stated <- o .: "dossier"
  unless (stated == version) $
    fail ("unknown dossier version " ++ show (stated :: Text) ++ " (expected " ++ show version ++ ")")
  outcome <- o .: "outcome"

  case (outcome :: Text) of
    "not_assessed" -> do
      onlyFields ["dossier", "algebra", "outcome", "subject", "standard", "receipt", "obstacles"] o
      _ <- o .: "algebra" :: A.Parser Text
      _ <- o .: "subject" :: A.Parser Text
      _ <- o .: "standard" >>= parseDocument
      _ <- o .: "receipt" >>= parseDocument
      _ <- o .: "obstacles" :: A.Parser [A.Value]
      pure CarriesNoAssessment

    "assessed" -> do
      onlyFields
        [ "dossier", "algebra", "outcome", "standard", "receipt", "subject", "collector"
        , "classification", "eligibility", "probes", "rules", "axes", "requirements", "inventory" ] o
      algebra        <- o .: "algebra"
      standard       <- o .: "standard" >>= parseDocument
      _              <- o .: "receipt" >>= parseDocument
      subject        <- o .: "subject"
      _              <- o .: "collector" :: A.Parser Text
      classification <- parseClassification o
      readings       <- o .: "axes" >>= traverse parseReading
      _              <- o .: "probes" :: A.Parser [A.Value]
      _              <- o .: "rules" :: A.Parser [A.Value]
      _              <- o .: "requirements" :: A.Parser [A.Value]
      _              <- o .: "inventory" :: A.Parser A.Object

      let names = [ reading.axis.id | reading <- readings ]

      unless (nub names == names) (fail "an axis appears twice")

      pure $ CarriesAssessment Candidate
        { subject = SubjectId subject, standard = standard, algebra = algebra
        , classification = classification, readings = readings }

    other -> fail ("outcome: " ++ show other ++ " is not one of assessed, not_assessed")

parseDocument :: A.Value -> A.Parser Digest
parseDocument = A.withObject "document" $ \o -> do
  onlyFields ["sha256"] o
  hex <- o .: "sha256"
  maybe (fail ("not a SHA-256 digest: " ++ show hex)) pure (digestFromHex hex)

-- `eligibility` is present exactly when the classification is
-- `eligible`.
parseClassification :: A.Object -> A.Parser Classification
parseClassification o = do
  classification <- o .: "classification"
  eligibility    <- o .:? "eligibility"

  case (classification :: Text, eligibility :: Maybe Text) of
    ("reject", Nothing)              -> pure Reject
    ("escalate", Nothing)            -> pure Escalate
    ("eligible", Just "substantive") -> pure (Eligible Substantively)
    ("eligible", Just "vacuous")     -> pure (Eligible Vacuously)
    _                                -> fail "classification and eligibility do not go together"

-- A value is present exactly when the axis was measured, and a reason
-- exactly when it is incomplete.
parseReading :: A.Value -> A.Parser Reading
parseReading = A.withObject "axis" $ \o -> do
  onlyFields ["id", "probe", "observation", "direction", "unit", "result", "value", "reason"] o

  name        <- o .: "id"
  probe       <- o .: "probe"
  observation <- o .: "observation"
  direction   <- o .: "direction" >>= \written -> case (written :: Text) of
    "maximize" -> pure Maximize
    "minimize" -> pure Minimize
    other      -> fail ("direction: " ++ show other ++ " is not one of maximize, minimize")
  unit        <- o .: "unit"
  result      <- o .: "result"
  value       <- o .:? "value"
  reason      <- o .:? "reason"

  standing    <- case (result :: Text, value :: Maybe Scientific, reason :: Maybe Text) of
    ("measured", Just measured, Nothing) -> pure (Valued measured)
    ("inapplicable", Nothing, Nothing)   -> pure DoesNotApply
    ("incomplete", Nothing, Just why)    -> pure (NotEstablished why)
    _ -> fail "an axis has a value exactly when measured, and a reason exactly when incomplete"

  when (name == ("" :: Text)) (fail "an axis must be named")

  pure Reading
    { axis = Axis { id = name, probe = probe, observation = observation, direction = direction, unit = unit }
    , standing = standing }
