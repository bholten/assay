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

Reading one back (`decode`) is strict throughout: the dossier must
have exactly the fields a dossier has, every section is read into
the core's own types, and the sections must go together (a rule
cannot give "no admitted report" as its reason beside a probe entry
that shows one). What comes back is a `Record`. Selection reads the
`candidate` in it and nothing else; a reader further down the line
may read the rest. Reading back authenticates nothing: a dossier can
always be recomputed from its documents and compared.
-}
module Assay.Data.V1.Dossier
  ( version
  , encode
  , Carried(..)
  , decode
  , axisAbsence
    -- * Entries, for a document that quotes a dossier
  , encodeClassification
  , encodeProbeEntry
  , encodeRule
  , encodeRequirement
  ) where

import Control.Monad (unless, when)
import Data.Aeson ((.:), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.Encoding as J
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as A
import qualified Data.ByteString as Strict
import Data.ByteString.Lazy (ByteString)
import Data.List (nub)
import Data.Scientific (Scientific)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Evidence
import Assay.Core.Plan
import Assay.Core.Record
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
  encodeProbeEntry probe (Map.lookup probe evidence.admitted) (Map.lookup probe evidence.answered) finding

-- The same entry from its parts: the report admitted for the probe
-- and who answered for it, where there is one, and the finding. A
-- finding of no admitted report carries its own reason.
encodeProbeEntry :: Text -> Maybe Digest -> Maybe Established -> ProbeFinding -> J.Encoding
encodeProbeEntry probe admitted answered finding =
  object $
    [ ("id", J.text probe)
    , ("evidence", encodeSlot) ]
    ++ encodeFinding

  where
    encodeSlot =
      case finding of
        NoAdmittedReport problem -> encodeEvidenceProblem problem
        _                        ->
          tagged "status" "admitted" $
            [ ("sha256", sha256 digest) | Just digest <- [admitted] ]
            ++ concat [ [ ("source", encodeSource established.source), ("basis", encodeBasis established.basis) ]
                      | Just established <- [answered] ]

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

-- What a dossier carries.
data Carried
  = CarriesAssessment Record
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
      receipt        <- o .: "receipt" >>= parseDocument
      subject        <- o .: "subject"
      collector      <- o .: "collector"
      classification <- parseClassification o
      probes         <- o .: "probes" >>= traverse parseProbe

      let findings = Map.fromList [ (probe.id, probe.finding) | probe <- probes ]

      unless (Map.size findings == length probes) (fail "a probe appears twice")

      rules          <- o .: "rules" >>= traverse (parseRule findings)
      axes           <- o .: "axes" >>= traverse (parseAxis findings)
      requirements   <- o .: "requirements" >>= traverse (parseRequirement findings (map snd axes))
      inventory      <- o .: "inventory" >>= parseInventory

      let names = [ reading.axis.id | (reading, _) <- axes ]

      unless (nub names == names) (fail "an axis appears twice")
      unless (nub (map (.findingRule) rules) == map (.findingRule) rules) (fail "a rule appears twice")
      unless (nub (map fst requirements) == map fst requirements) (fail "a requirement appears twice")

      pure $ CarriesAssessment Record
        { candidate  = Candidate
            { subject = SubjectId subject, standard = standard, algebra = algebra
            , classification = classification, readings = map fst axes }
        , receipt    = receipt
        , collector  = CollectorRef collector
        , assessment = Assessment
            { probeFindings       = findings
            , ruleFindings        = rules
            , axisFindings        = map snd axes
            , requirementFindings = requirements
            , classification      = classification }
        , admitted   = Map.fromList [ (probe.id, digest) | probe <- probes, Just digest <- [probe.admitted] ]
        , answered   = Map.fromList [ (probe.id, who) | probe <- probes, Just who <- [probe.answered] ]
        , refusals   = inventory.refused
        , extraneous = inventory.extraneous
        , unreceived = inventory.unreceived
        }

    other -> fail ("outcome: " ++ show other ++ " is not one of assessed, not_assessed")

parseDocument :: A.Value -> A.Parser Digest
parseDocument = A.withObject "document" $ \o -> do
  onlyFields ["sha256"] o
  o .: "sha256" >>= parseDigest

parseDigest :: Text -> A.Parser Digest
parseDigest hex = maybe (fail ("not a SHA-256 digest: " ++ show hex)) pure (digestFromHex hex)

-- At least one, as the writer guarantees.
parseSome :: String -> (A.Value -> A.Parser a) -> [A.Value] -> A.Parser (NonEmpty a)
parseSome what parseOne values =
  maybe (fail (what ++ " must not be empty")) (traverse parseOne) (NE.nonEmpty values)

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

-- One probe's entry: the report admitted for it, if one was, and
-- what was established.
data ProbeEntry = ProbeEntry
  { id       :: Text
  , admitted :: Maybe Digest
  , answered :: Maybe Established
  , finding  :: ProbeFinding
  }

-- The evidence and the finding must go together: there is no finding
-- but `no_admitted_report` without an admitted report, and a claim
-- and observations exactly when the finding is applicable.
parseProbe :: A.Value -> A.Parser ProbeEntry
parseProbe = A.withObject "probe" $ \o -> do
  onlyFields ["id", "evidence", "finding", "claim", "observations"] o

  name     <- o .: "id"
  evidence <- o .: "evidence" >>= parseEvidence
  stated   <- o .: "finding"
  claim    <- o .:? "claim"
  observed <- o .:? "observations"

  finding  <- case (stated :: Text, evidence, claim :: Maybe Text, observed :: Maybe A.Object) of
    ("no_admitted_report", Left problem, Nothing, Nothing) -> pure (NoAdmittedReport problem)
    ("inconclusive", Right _, Nothing, Nothing)            -> pure InconclusiveFinding
    ("inapplicable", Right _, Nothing, Nothing)            -> pure Inapplicable
    ("applicable", Right _, Just said, Just values)        -> Applicable <$> parseClaim said <*> parseObservations values
    _ -> fail "a probe's finding does not go with its evidence"

  pure ProbeEntry
    { id       = name
    , admitted = either (const Nothing) fst evidence
    , answered = either (const Nothing) snd evidence
    , finding  = finding }

  where
    parseClaim :: Text -> A.Parser DeterminateClaim
    parseClaim "satisfied" = pure ClaimSatisfied
    parseClaim "violated"  = pure ClaimViolated
    parseClaim other       = fail ("claim: " ++ show other ++ " is not one of satisfied, violated")

    parseObservations :: A.Object -> A.Parser (Map.Map Text Observation)
    parseObservations values =
      Map.fromList <$> traverse (\(key, value) -> (,) (Key.toText key) <$> parseObservation value) (KeyMap.toList values)

    parseObservation :: A.Value -> A.Parser Observation
    parseObservation (A.Number n) = pure (Numeric n)
    parseObservation (A.String t) = pure (Textual t)
    parseObservation (A.Bool b)   = pure (Boolean b)
    parseObservation _            = fail "an observation is a number, a string, or true/false"

-- Either why there is no admitted report, or the report admitted and
-- who answered for it.
parseEvidence :: A.Value -> A.Parser (Either EvidenceProblem (Maybe Digest, Maybe Established))
parseEvidence = A.withObject "evidence" $ \o -> do
  status <- o .: "status"

  case (status :: Text) of
    "admitted" -> do
      onlyFields ["status", "sha256", "source", "basis"] o
      digest <- o .:? "sha256" >>= traverse parseDigest
      source <- o .:? "source"
      basis  <- o .:? "basis"
      who    <- case (source, basis :: Maybe Text) of
        (Nothing, Nothing)            -> pure Nothing
        (Just answering, Just resting) ->
          pure (Just Established
            { source = SourceRef answering
            , basis  = if resting == "collector_assertion" then CollectorAssertion else UnverifiedBasis resting })
        _ -> fail "a source is named together with its basis"
      pure (Right (digest, who))

    "missing" -> do
      onlyFields ["status", "note"] o
      Left . Missing <$> o .:? "note"

    "rejected" -> do
      onlyFields ["status", "refusals"] o
      Left . Rejected <$> (o .: "refusals" >>= parseSome "refusals" parseRefusal)

    "conflicting" -> do
      onlyFields ["status", "reports"] o
      Left . Conflicting <$> (o .: "reports" >>= parseSome "reports" (A.withText "digest" parseDigest))

    other -> fail ("status: " ++ show other ++ " is not one of admitted, missing, rejected, conflicting")

parseRefusal :: A.Value -> A.Parser Refusal
parseRefusal = A.withObject "refusal" $ \o -> do
  onlyFields ["sha256", "problems"] o
  digest   <- o .: "sha256" >>= parseDigest
  problems <- o .: "problems" >>= parseSome "problems" parseReportProblem
  pure Refusal { digest = digest, problems = problems }

parseReportProblem :: A.Value -> A.Parser ReportProblem
parseReportProblem = A.withObject "problem" $ \o -> do
  problem <- o .: "problem"

  case (problem :: Text) of
    "probe_mismatch" -> do
      onlyFields ["problem", "receipt", "report"] o
      ProbeMismatch <$> o .: "receipt" <*> o .: "report"
    "subject_mismatch" -> do
      onlyFields ["problem", "receipt", "report"] o
      SubjectMismatch <$> (SubjectId <$> o .: "receipt") <*> (SubjectId <$> o .: "report")
    "source_not_established" -> do
      onlyFields ["problem", "expected"] o
      SourceNotEstablished . SourceRef <$> o .: "expected"
    "source_mismatch" -> do
      onlyFields ["problem", "expected", "established"] o
      SourceMismatch <$> (SourceRef <$> o .: "expected") <*> (SourceRef <$> o .: "established")
    "source_basis_unverified" -> do
      onlyFields ["problem", "expected", "basis"] o
      SourceBasisUnverified <$> (SourceRef <$> o .: "expected") <*> o .: "basis"
    "invalid_report" -> do
      onlyFields ["problem", "detail"] o
      InvalidReport <$> o .: "detail"
    other -> fail ("unknown report problem: " ++ show other)

-- Why a probe has no admitted report is written once, on the probe's
-- own entry. A rule, an axis or a requirement that gives that as its
-- reason is read against that entry, and refused if the probe has an
-- admitted report after all.
unadmitted :: Map.Map Text ProbeFinding -> Text -> A.Parser EvidenceProblem
unadmitted findings probe =
  case Map.lookup probe findings of
    Just (NoAdmittedReport problem) -> pure problem
    Just _  -> fail ("probe " ++ show probe ++ " has an admitted report, and something says it has none")
    Nothing -> fail ("no entry for probe " ++ show probe)

-- A rule's problem, written under `field` with its detail beside it.
parseRuleProblem :: Map.Map Text ProbeFinding -> Text -> Text -> A.Object -> A.Parser RuleProblem
parseRuleProblem findings probe field o = do
  reason <- o .: Key.fromText field

  case (reason :: Text) of
    "no_admitted_report"       -> absent "observation" >> (ProbeUnadmitted <$> unadmitted findings probe)
    "inconclusive"             -> absent "observation" >> pure ProbeInconclusive
    "observation_missing"      -> ObservationMissing <$> o .: "observation"
    "observation_incomparable" -> ObservationIncomparable <$> o .: "observation"
    "probe_finding_missing"    -> absent "observation" >> pure (MissingProbeFinding probe)
    other -> fail ("unknown reason for a rule: " ++ show other)

  where
    absent :: Text -> A.Parser ()
    absent name = when (KeyMap.member (Key.fromText name) o) (fail (Text.unpack name ++ " does not go with this reason"))

-- A reason is present exactly when the rule was not evaluated.
parseRule :: Map.Map Text ProbeFinding -> A.Value -> A.Parser RuleFinding
parseRule findings = A.withObject "rule" $ \o -> do
  onlyFields ["id", "probe", "role", "outcome", "reason", "observation"] o

  name    <- o .: "id"
  probe   <- o .: "probe"
  role    <- o .: "role" >>= \written -> case (written :: Text) of
    "terminal" -> pure Terminal
    "advisory" -> pure Advisory
    other      -> fail ("role: " ++ show other ++ " is not one of terminal, advisory")
  stated  <- o .: "outcome"

  let settled result = do
        when (KeyMap.member "reason" o || KeyMap.member "observation" o)
          (fail "a rule has a reason exactly when it was not evaluated")
        pure result

  outcome <- case (stated :: Text) of
    "fired"         -> settled Fired
    "not_fired"     -> settled NotFired
    "vacuous"       -> settled Vacuous
    "not_evaluated" -> NotEvaluated <$> parseRuleProblem findings probe "reason" o
    other -> fail ("outcome: " ++ show other ++ " is not one of fired, not_fired, vacuous, not_evaluated")

  pure RuleFinding { findingRule = name, findingProbe = probe, findingRole = role, findingOutcome = outcome }

-- Why an axis has no value, from the name `axisAbsence` writes.
parseAbsence :: Map.Map Text ProbeFinding -> Axis -> Text -> A.Parser AxisAbsence
parseAbsence findings axis reason =
  case reason of
    "no_admitted_report"       -> AxisUnadmitted <$> unadmitted findings axis.probe
    "inconclusive"             -> pure AxisInconclusive
    "observation_missing"      -> pure (AxisObservationMissing axis.observation)
    "observation_not_a_number" -> pure (AxisObservationInvalid axis.observation)
    "probe_finding_missing"    -> pure (AxisProbeFindingMissing axis.probe)
    other -> fail ("unknown reason for an axis: " ++ show other)

-- A value is present exactly when the axis was measured, and a reason
-- exactly when it is incomplete. Both what selection reads and what
-- the assessment found.
parseAxis :: Map.Map Text ProbeFinding -> A.Value -> A.Parser (Reading, AxisFinding)
parseAxis findings = A.withObject "axis" $ \o -> do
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

  when (name == ("" :: Text)) (fail "an axis must be named")

  let axis = Axis { id = name, probe = probe, observation = observation, direction = direction, unit = unit }

  (standing, found) <- case (result :: Text, value :: Maybe Scientific, reason :: Maybe Text) of
    ("measured", Just measured, Nothing) -> pure (Valued measured, Measured measured)
    ("inapplicable", Nothing, Nothing)   -> pure (DoesNotApply, Unmeasured AxisInapplicable)
    ("incomplete", Nothing, Just why)    -> (,) (NotEstablished why) . Unmeasured <$> parseAbsence findings axis why
    _ -> fail "an axis has a value exactly when measured, and a reason exactly when incomplete"

  pure (Reading { axis = axis, standing = standing }, AxisFinding { axis = axis, result = found })

-- One entry per required probe.
parseRequirement :: Map.Map Text ProbeFinding -> [AxisFinding] -> A.Value -> A.Parser (Text, RequirementFinding)
parseRequirement findings axes = A.withObject "requirement" $ \o -> do
  onlyFields ["probe", "status", "by", "reasons"] o

  probe   <- o .: "probe"
  status  <- o .: "status"
  by      <- o .:? "by"
  reasons <- o .:? "reasons"

  finding <- case (status :: Text, by :: Maybe Text, reasons :: Maybe [A.Value]) of
    ("discharged", Just "finding", Nothing)         -> pure (Discharged ByFinding)
    ("discharged", Just "inapplicability", Nothing) -> pure (Discharged ByInapplicability)
    ("undischarged", Nothing, Just given)           -> Undischarged <$> parseSome "reasons" (parseFailure probe) given
    _ -> fail "a requirement is discharged by something, or undischarged for reasons"

  pure (probe, finding)

  where
    parseFailure :: Text -> A.Value -> A.Parser RequirementFailure
    parseFailure probe = A.withObject "reason" $ \o -> do
      reason <- o .: "reason"

      case (reason :: Text) of
        "no_admitted_report" -> onlyFields ["reason"] o >> (RequiredUnadmitted <$> unadmitted findings probe)
        "inconclusive"       -> onlyFields ["reason"] o >> pure RequiredInconclusive
        "not_applicable"     -> onlyFields ["reason"] o >> pure RequiredNotApplicable
        "incomplete_rule"    -> do
          onlyFields ["reason", "rule", "problem", "observation", "probe"] o
          IncompleteRule <$> o .: "rule" <*> parseRuleProblem findings probe "problem" o
        "incomplete_axis"    -> do
          onlyFields ["reason", "axis", "problem"] o
          name <- o .: "axis"
          why  <- o .: "problem"
          case [ found.axis | found <- axes, found.axis.id == name ] of
            [axis] -> IncompleteAxis name <$> parseAbsence findings axis why
            _      -> fail ("a requirement names an axis the dossier does not list: " ++ show name)
        other -> fail ("unknown reason for a requirement: " ++ show other)

data Inventory = Inventory
  { refused    :: [(Text, Refusal)]
  , extraneous :: [Extraneous]
  , unreceived :: [(Text, Digest)]
  }

parseInventory :: A.Value -> A.Parser Inventory
parseInventory = A.withObject "inventory" $ \o -> do
  onlyFields ["refused", "extraneous", "unreceived"] o
  refused    <- o .: "refused" >>= traverse parseRefused
  extraneous <- o .: "extraneous" >>= traverse parseExtraneous
  unreceived <- o .: "unreceived" >>= traverse parseUnreceived
  pure Inventory { refused = refused, extraneous = extraneous, unreceived = unreceived }

  where
    parseRefused :: A.Value -> A.Parser (Text, Refusal)
    parseRefused = A.withObject "refused report" $ \o -> do
      onlyFields ["probe", "sha256", "problems"] o
      probe    <- o .: "probe"
      digest   <- o .: "sha256" >>= parseDigest
      problems <- o .: "problems" >>= parseSome "problems" parseReportProblem
      pure (probe, Refusal { digest = digest, problems = problems })

    parseExtraneous :: A.Value -> A.Parser Extraneous
    parseExtraneous = A.withObject "extraneous report" $ \o -> do
      onlyFields ["sha256", "reason", "probe"] o
      digest <- o .: "sha256" >>= parseDigest
      stated <- o .: "reason"
      probe  <- o .:? "probe"
      reason <- case (stated :: Text, probe) of
        ("unvouched", Nothing)          -> pure Unvouched
        ("undeclared_probe", Just name) -> pure (UndeclaredProbe name)
        _ -> fail "a report is extraneous because it is unvouched, or bound to an undeclared probe"
      pure Extraneous { digest = digest, reason = reason }

    parseUnreceived :: A.Value -> A.Parser (Text, Digest)
    parseUnreceived = A.withObject "unreceived report" $ \o -> do
      onlyFields ["probe", "sha256"] o
      (,) <$> o .: "probe" <*> (o .: "sha256" >>= parseDigest)
