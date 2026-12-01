{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NoFieldSelectors #-}

-- Core Algebra
module Assay.Core.Algebra where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Map (Map)
import qualified Data.Map as Map

import Assay.Core.Digest
import Assay.Core.Plan

-- What is being assessed. Opaque: compared for equality and never
-- interpreted.
newtype SubjectId = SubjectId Text deriving (Eq, Ord, Show)

-- Epistemology:

{-
The `Claim`

-}
data Claim
  = Satisfied
  | Violated
  | NotApplicable
  | Inconclusive
  deriving (Eq, Show)

{-
What one probe's evidence establishes. Exactly one of four, and only
`Applicable` carries a claim and observations that a rule or an axis
may read.

`NoAdmittedReport` is a fact about the evidence set: nothing was
admitted for this probe, so we do not know whether anything ran. The
other three are what an admitted report says.
-}
data ProbeFinding
  = NoAdmittedReport EvidenceProblem
  | InconclusiveFinding
  | Inapplicable
  | Applicable DeterminateClaim Observations
  deriving (Eq, Show)

type Observations = Map Text Observation

{-
The report a source writes.

There is no account of how the source's procedure ran. Assay does not
run probes, so a procedure that timed out or was cancelled leaves no
report at all, and a source whose procedure broke says `Inconclusive`.
-}
data ProbeReport = ProbeReport
  { claim        :: Claim
  , observations :: Observations
  }
  deriving (Eq, Show)

{-
Admitted evidence.

A submitted report is not yet evidence. Reconciliation
(Assay.Core.Evidence) turns a collection of submissions into one slot
per declared probe, and the slot is what the assessment
reads. Reconciliation decides what is admissible; it never applies a
rule.
-}
data ReportProblem
  = ProbeMismatch Text Text             -- the probe the receipt binds the report to; the probe the report states
  | SubjectMismatch SubjectId SubjectId -- the receipt's subject; the subject the report states
  | SourceNotEstablished SourceRef      -- the standard expects this source; the collector vouched for none
  | SourceMismatch SourceRef SourceRef  -- expected; established
  | SourceBasisUnverified SourceRef Text -- expected; the basis the receipt gives, which Assay cannot verify
  | InvalidReport Text
  deriving (Eq, Ord, Show)

data Refusal = Refusal
  { digest   :: Digest
  , problems :: NonEmpty ReportProblem
  }
  deriving (Eq, Ord, Show)

data EvidenceProblem
  = Missing (Maybe Text)        -- nothing submitted; the collector's note, if any, is read by nothing
  | Rejected (NonEmpty Refusal) -- every report submitted for this probe was refused
  | Conflicting (NonEmpty Digest) -- more than one distinct admissible report; none is preferred
  deriving (Eq, Show)

data EvidenceSlot
  = NoEvidence EvidenceProblem
  | Admitted ProbeReport
  deriving (Eq, Show)

-- Functions
promoteEvidence :: EvidenceSlot -> ProbeFinding
promoteEvidence (NoEvidence problem) = NoAdmittedReport problem
promoteEvidence (Admitted report)    =
    case report.claim of
        Satisfied     -> Applicable ClaimSatisfied report.observations
        Violated      -> Applicable ClaimViolated report.observations
        NotApplicable -> Inapplicable
        Inconclusive  -> InconclusiveFinding

-- Promote all the evidence
promoteProbes :: [Probe] -> Map Text EvidenceSlot -> Map Text ProbeFinding
promoteProbes probes slots =
  Map.fromList [ (probe.id, finding probe) | probe <- probes ]
  where
    finding probe =
      case Map.lookup probe.id slots of
        Nothing   -> NoAdmittedReport (Missing Nothing)
        Just slot -> promoteEvidence slot

-- Rule/Claim Evaluation
data RuleProblem
  = ProbeUnadmitted EvidenceProblem
  | ProbeInconclusive
  | ObservationMissing Text
  | ObservationIncomparable Text
  | MissingProbeFinding Text
  deriving (Eq, Show)

data RuleOutcome
  = Fired
  | NotFired
  | Vacuous
  | NotEvaluated RuleProblem
  deriving (Eq, Show)

evaluateClaim :: DeterminateClaim -> ProbeFinding -> RuleOutcome
evaluateClaim expected finding =
  case finding of
    NoAdmittedReport p  -> NotEvaluated (ProbeUnadmitted p)
    InconclusiveFinding -> NotEvaluated ProbeInconclusive
    Inapplicable        -> Vacuous
    Applicable actual _ ->
        if actual == expected
            then Fired
            else NotFired

data RuleFinding = RuleFinding
  { findingRule    :: Text
  , findingProbe   :: Text
  , findingRole    :: RuleRole
  , findingOutcome :: RuleOutcome
  }
  deriving (Eq, Show)

evaluateRule :: Rule -> ProbeFinding -> RuleFinding
evaluateRule rule finding =
  RuleFinding
    { findingRule    = rule.id
    , findingRole    = rule.role
    , findingProbe   = rule.probe
    , findingOutcome =
        case finding of
          NoAdmittedReport problem ->
            NotEvaluated (ProbeUnadmitted problem)

          InconclusiveFinding ->
            NotEvaluated ProbeInconclusive

          Inapplicable ->
            Vacuous

          Applicable claim observations ->
            evaluateCondition rule.condition claim observations
    }

evaluateCondition  :: Condition -> DeterminateClaim -> Observations -> RuleOutcome
evaluateCondition (ClaimIs expected) actual _ =
  if actual == expected
    then Fired
    else NotFired
evaluateCondition (ObservationIs name op expected) _ observations =
  case Map.lookup name observations of
    Nothing     -> NotEvaluated (ObservationMissing name)
    Just actual ->
      case compareObservation op actual expected of
        Nothing    -> NotEvaluated (ObservationIncomparable name) -- condition could not be evaluated
        Just True  -> Fired -- condition established
        Just False -> NotFired -- condition disproved

compareObservation :: Comparison -> Observation -> Observation -> Maybe Bool
compareObservation op (Numeric a) (Numeric b) =
  Just $ case op of
    LessThan       -> a <  b
    LessOrEqual    -> a <= b
    GreaterThan    -> a >  b
    GreaterOrEqual -> a >= b
    EqualTo        -> a == b
    NotEqualTo     -> a /= b
compareObservation EqualTo (Textual a) (Textual b)    = Just (a == b)
compareObservation NotEqualTo (Textual a) (Textual b) = Just (a /= b)
compareObservation EqualTo (Boolean a) (Boolean b)    = Just (a == b)
compareObservation NotEqualTo (Boolean a) (Boolean b) = Just (a /= b)
compareObservation _ _ _                              = Nothing

evaluateRules :: [Rule] -> Map Text ProbeFinding -> [RuleFinding]
evaluateRules rules findings =
  [ case Map.lookup rule.probe findings of
      Just finding ->
        evaluateRule rule finding

      Nothing ->
        RuleFinding
          { findingRule    = rule.id
          , findingRole    = rule.role
          , findingProbe   = rule.probe
          , findingOutcome = NotEvaluated (MissingProbeFinding rule.probe)
          }
  | rule <- rules
  ]

-- Requirements
data RequirementFailure
  = RequiredUnadmitted EvidenceProblem
  | RequiredInconclusive
  | RequiredNotApplicable
  | IncompleteRule Text RuleProblem
  | IncompleteAxis Text AxisAbsence
  deriving (Eq, Show)

-- How a requirement was discharged. Only `ByFinding` rests on something the
-- source established about the subject.
data Discharge
  = ByFinding
  | ByInapplicability
  deriving (Eq, Show)

data RequirementFinding
  = Discharged Discharge
  | Undischarged (NonEmpty RequirementFailure)
  deriving (Eq, Show)

-- TODO: These? I'm not a huge fan of keeping type aliases in my head
type ProbeFindings = Map Text ProbeFinding
type RuleFindings  = [RuleFinding]
type AxisFindings  = [AxisFinding]
type RulesByProbe  = Map Text [RuleFinding]
type AxesByProbe   = Map Text [AxisFinding]

completeRequired :: ProbeFinding -> RuleFindings -> AxisFindings -> RequirementFinding
completeRequired finding rules axes =
  case finding of
    NoAdmittedReport problem -> Undischarged (RequiredUnadmitted problem :| [])
    InconclusiveFinding      -> Undischarged (RequiredInconclusive :| [])
    Inapplicable             -> Undischarged (RequiredNotApplicable :| [])
    Applicable _ _ ->
      case NE.nonEmpty (ruleFailures ++ axisFailures) of
        Nothing       -> Discharged ByFinding
        Just failures -> Undischarged failures

  where
    ruleFailures =
      [ IncompleteRule rule.findingRule problem | rule <- rules
                                                , NotEvaluated problem <- [rule.findingOutcome] ]
    axisFailures =
      [ IncompleteAxis axis.axis.id reason | axis <- axes
                                           , Unmeasured reason <- [axis.result] ]

checkRequirement
  :: Probe
  -> ProbeFinding
  -> RuleFindings
  -> AxisFindings
  -> Maybe RequirementFinding
checkRequirement probe finding rules axes =
  case probe.requirement of
    NotRequired               -> Nothing
    RequiredMustApply         -> Just (completeRequired finding rules axes)
    RequiredMayBeInapplicable ->
      Just $ case finding of
          Inapplicable -> Discharged ByInapplicability
          _            -> completeRequired finding rules axes

rulesByProbe :: [RuleFinding] -> Map Text [RuleFinding]
rulesByProbe findings =
  Map.fromListWith (flip (++)) [ (finding.findingProbe, [finding]) | finding <- findings ]

axesByProbe :: [AxisFinding] -> Map Text [AxisFinding]
axesByProbe findings =
  Map.fromListWith (flip (++)) [ (finding.axis.probe, [finding]) | finding <- findings ]

checkRequirements
  :: [Probe]
  -> ProbeFindings
  -> RuleFindings
  -> AxisFindings
  -> Either Text [(Text, RequirementFinding)]
checkRequirements probes findings rules axes =
  fmap catMaybes (traverse check probes)

  where
    indexedRules = rulesByProbe rules
    indexedAxes  = axesByProbe axes

    check probe
      | probe.requirement == NotRequired = Right Nothing
      | otherwise =
          case Map.lookup pid findings of
            Nothing ->
              Left ("Missing promoted finding for probe: " <> pid)

            Just finding ->
              let
                relevantRules = Map.findWithDefault [] pid indexedRules
                relevantAxes  = Map.findWithDefault [] pid indexedAxes
                result        = checkRequirement probe finding relevantRules relevantAxes
              in
                Right (fmap (\r -> (pid, r)) result)
      where
        pid = probe.id

-- Axis
-- Why an axis has no value. `AxisInapplicable` is the only cause that says the
-- axis does not apply to this subject; every other cause is a measurement that
-- is incomplete. An axis may sit on a probe that is not required, so an
-- incomplete axis can occur under `Eligible`.
data AxisAbsence
  = AxisUnadmitted EvidenceProblem
  | AxisInconclusive
  | AxisInapplicable
  | AxisObservationMissing Text
  | AxisObservationInvalid Text
  | AxisProbeFindingMissing Text
  deriving (Eq, Show)

data AxisResult
  = Measured Scientific
  | Unmeasured AxisAbsence
  deriving (Eq, Show)

data AxisFinding = AxisFinding
  { axis   :: Axis
  , result :: AxisResult
  }
  deriving (Eq, Show)

resolveAxis :: Axis -> Maybe ProbeFinding -> AxisFinding
resolveAxis axis finding =
  AxisFinding axis $
    case finding of
      Nothing                         -> Unmeasured $ AxisProbeFindingMissing axis.probe
      Just (NoAdmittedReport problem) -> Unmeasured $ AxisUnadmitted problem
      Just InconclusiveFinding        -> Unmeasured AxisInconclusive
      Just Inapplicable               -> Unmeasured AxisInapplicable
      Just (Applicable _ observations) ->
        case Map.lookup axis.observation observations of
          Nothing              -> Unmeasured $ AxisObservationMissing axis.observation
          Just (Numeric value) -> Measured value
          Just _               -> Unmeasured $ AxisObservationInvalid axis.observation

resolveAxes :: [Axis] -> Map Text ProbeFinding -> [AxisFinding]
resolveAxes axes findings =
  [ resolveAxis axis (Map.lookup axis.probe findings) | axis <- axes ]

-- Sorted ids of the axes that were measured. (The Rust prototype
-- calls this the applicability signature, which it is only under
-- `Eligible` and only while every axis sits on a required probe.)
measuredAxes :: [AxisFinding] -> [Text]
measuredAxes findings =
  sort [ finding.axis.id | finding <- findings , Measured _ <- [finding.result]]

-- Classification

-- `Vacuously`: no requirement was discharged by an applicable
-- finding. The plan required nothing, or everything it required
-- reported not applicable.
data Basis
  = Substantively
  | Vacuously
  deriving (Eq, Show)

data Classification
  = Reject
  | Escalate
  | Eligible Basis
  deriving (Eq, Show)

classify :: [RuleFinding] -> [RequirementFinding] -> Classification
classify rules requirements
  | any terminalFired rules                     = Reject
  | any isUndischarged requirements             = Escalate
  | any (== Discharged ByFinding) requirements  = Eligible Substantively
  | otherwise                                   = Eligible Vacuously

  where
    isUndischarged (Discharged _)    = False
    isUndischarged (Undischarged _)  = True
    terminalFired rule =
      rule.findingRole == Terminal && rule.findingOutcome == Fired

-- TODO  Data model correct? What do we want to report?
-- Should we use opaque types? Or is this a bit pedantic?
type ProbeId = Text
type AxisId  = Text

-- Everything the steps established. Nothing here restates anything
-- else: derived views such as `measuredAxes` are computed from it,
-- never stored.
data Assessment = Assessment
  { probeFindings        :: Map ProbeId ProbeFinding
  , ruleFindings         :: [RuleFinding]
  , axisFindings         :: [AxisFinding]
  , requirementFindings  :: [(ProbeId, RequirementFinding)]
  , classification       :: Classification
  }
  deriving (Eq, Show)

-- One subject, one admitted plan, one evidence slot per declared
-- probe.  Total: a declared probe with no slot has no admitted
-- report.
assess :: AdmittedPlan -> Map Text EvidenceSlot -> Assessment
assess plan slots =
  Assessment
    { probeFindings       = findings
    , ruleFindings        = ruled
    , axisFindings        = resolved
    , requirementFindings = requirements
    , classification      = classify ruled (map snd requirements)
    }

  where
    findings     = promoteProbes plan.probes slots
    ruled        = evaluateRules plan.rules findings
    resolved     = resolveAxes plan.axes findings
    indexedRules = rulesByProbe ruled
    indexedAxes  = axesByProbe resolved

    requirements =
      [ (probe.id, requirement)
      | probe <- plan.probes
      , Just requirement <-
          [ checkRequirement
              probe
              (Map.findWithDefault (NoAdmittedReport (Missing Nothing)) probe.id findings)
              (Map.findWithDefault [] probe.id indexedRules)
              (Map.findWithDefault [] probe.id indexedAxes)
          ]
      ]
