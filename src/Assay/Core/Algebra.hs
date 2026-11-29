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
import qualified Data.Set as Set

-- Identity. Opaque: compared for equality and never interpreted.
newtype Digest    = Digest Text    deriving (Eq, Ord, Show)
newtype SubjectId = SubjectId Text deriving (Eq, Ord, Show)
newtype SourceRef = SourceRef Text deriving (Eq, Ord, Show)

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

data DeterminateClaim
  = ClaimSatisfied
  | ClaimViolated
  deriving (Eq, Show)

{-
What one probe's evidence establishes. Exactly one of five, and only
`Applicable` carries a claim and observations that a rule or an axis
may read.

The first two differ in kind. `NoAdmittedReport` is a fact about the
evidence set: nothing was admitted for this probe, so we do not know
whether anything ran. `SourceFailed` is a fact stated by an admitted
report: the source says its own procedure did not complete.
-}
data ProbeFinding
  = NoAdmittedReport EvidenceProblem
  | SourceFailed Failure
  | InconclusiveFinding
  | Inapplicable
  | Applicable DeterminateClaim Observations
  deriving (Eq, Show)

data Failure
  = TimedOut
  | Errored
  | WasCanceled
  deriving (Eq, Show)

-- A number is the decimal value it denotes: 76 and 76.0 are equal,
-- and nothing passes through binary floating point.
data Observation
  = Numeric Scientific
  | Textual Text
  | Boolean Bool
  deriving (Eq, Show)

type Observations = Map Text Observation

-- The report a source writes:
data Execution
  = Completed
  | Timeout
  | ExecutionError
  | Canceled
  deriving (Eq, Show)

data ProbeReport = ProbeReport
  { execution    :: Execution
  , claim        :: Claim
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
  = SubjectMismatch SubjectId SubjectId -- established by the collector; stated by the report
  | SourceNotEstablished SourceRef      -- the standard expects this source; the collector vouched for none
  | SourceMismatch SourceRef SourceRef  -- expected; established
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
    case report.execution of
        Timeout        -> SourceFailed TimedOut
        ExecutionError -> SourceFailed Errored
        Canceled       -> SourceFailed WasCanceled
        Completed      ->
            case report.claim of
                Satisfied     -> Applicable ClaimSatisfied report.observations
                Violated      -> Applicable ClaimViolated report.observations
                NotApplicable -> Inapplicable
                Inconclusive  -> InconclusiveFinding

-- Promote all the evidence
data Requirement
  = NotRequired
  | RequiredMayBeInapplicable
  | RequiredMustApply
  deriving (Eq, Show)

-- Who may answer for a probe's claim. `AnySource` leaves that to
-- whoever collected the evidence, which is an explicit trust choice
-- by the author.  Read by reconciliation only; no step of the
-- assessment consults it.
data SourcePolicy
  = AnySource
  | SourceIs SourceRef
  deriving (Eq, Show)

data Probe = Probe
  { id          :: Text
  , requirement :: Requirement
  , source      :: SourcePolicy
  }
  deriving (Eq, Show)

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
  | ProbeFailed Failure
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
    SourceFailed f      -> NotEvaluated (ProbeFailed f)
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

          SourceFailed failure ->
            NotEvaluated (ProbeFailed failure)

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
  | RequiredFailed Failure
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
    SourceFailed failure     -> Undischarged (RequiredFailed failure :| [])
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

-- Rule
data RuleRole
  = Terminal
  | Advisory
  deriving (Eq, Show)

data Comparison
  = LessThan
  | LessOrEqual
  | GreaterThan
  | GreaterOrEqual
  | EqualTo
  | NotEqualTo
  deriving (Eq, Show)

data Condition
  = ClaimIs DeterminateClaim
  | ObservationIs Text Comparison Observation
  deriving (Eq, Show)

data Rule = Rule
  { id        :: Text
  , probe     :: Text
  , role      :: RuleRole
  , condition :: Condition
  }
  deriving (Eq, Show)

-- Axis
data Direction
  = Maximize
  | Minimize
  deriving (Eq, Show)

data Axis = Axis
  { id          :: Text
  , probe       :: Text
  , observation :: Text
  , direction   :: Direction
  , unit        :: Text
  }
  deriving (Eq, Show)

-- Why an axis has no value. `AxisInapplicable` is the only cause that says the
-- axis does not apply to this subject; every other cause is a measurement that
-- is incomplete. An axis may sit on a probe that is not required, so an
-- incomplete axis can occur under `Eligible`.
data AxisAbsence
  = AxisUnadmitted EvidenceProblem
  | AxisFailed Failure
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
      Just (SourceFailed failure)     -> Unmeasured $ AxisFailed failure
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

{-
Actual constructor

Use `admit`. The constructor is still exported; sealing it waits on the
question below.

Every rule needs a probe, every axis needs a probe, but probes can be orphaned?

E.g. required probe with no axis or rule; like a "review approved" probe?

Or should we tighten up the internal data models more?

maybe instead of probe, rule, and axis, something like this:

data ProbeSpec = ProbeSpec
  { probeId     :: ProbeId
  , requirement :: Requirement
  , rules       :: [RuleSpec]
  , axes        :: [AxisSpec]
  }

data RuleSpec = RuleSpec
  { ruleId        :: RuleId
  , ruleRole      :: RuleRole
  , ruleCondition :: Condition
  }

data AxisSpec = AxisSpec
  { axisId          :: AxisId
  , axisObservation :: ObservationId
  , axisDirection   :: Direction
  , axisUnit        :: Text
  }

-}
data AdmittedPlan
  = AdmittedPlan
  { probes :: [Probe]
  , rules  :: [Rule]
  , axes   :: [Axis]
  }
  deriving (Eq, Show)

data PlanProblem
  = NoProbes
  | DuplicateProbe Text
  | DuplicateRule Text
  | DuplicateAxis Text
  | RuleProbeUndeclared Text Text           -- rule; probe
  | AxisProbeUndeclared Text Text           -- axis; probe
  | TerminalRuleOnUnrequiredProbe Text Text -- rule; probe
  | OrderingNeedsNumber Text                -- rule
  deriving (Eq, Show)

{-
Admission. The assessment relies on these refusals and does not re-check them.

Admitted on purpose, where the Rust prototype differs or one might
expect a refusal: an axis on a probe that is not required, and a plan
with no required probe at all (it is then `Eligible Vacuously`).
-}
admit :: [Probe] -> [Rule] -> [Axis] -> Either (NonEmpty PlanProblem) AdmittedPlan
admit probes rules axes =
  case NE.nonEmpty found of
    Nothing       -> Right AdmittedPlan { probes = probes, rules = rules, axes = axes }
    Just refusals -> Left refusals

  where
    declared = Set.fromList [ probe.id | probe <- probes ]
    required = Set.fromList [ probe.id | probe <- probes, probe.requirement /= NotRequired ]

    found = concat
      [ [ NoProbes | null probes ]
      , map DuplicateProbe (duplicates [ probe.id | probe <- probes ])
      , map DuplicateRule  (duplicates [ rule.id  | rule  <- rules ])
      , map DuplicateAxis  (duplicates [ axis.id  | axis  <- axes ])
      , [ RuleProbeUndeclared rule.id rule.probe
        | rule <- rules, not (rule.probe `Set.member` declared) ]
      , [ AxisProbeUndeclared axis.id axis.probe
        | axis <- axes, not (axis.probe `Set.member` declared) ]
        -- A source whose answer can reject must not go unconsulted while the
        -- subject is found eligible.
      , [ TerminalRuleOnUnrequiredProbe rule.id rule.probe
        | rule <- rules
        , rule.role == Terminal
        , rule.probe `Set.member` declared
        , not (rule.probe `Set.member` required) ]
      , [ OrderingNeedsNumber rule.id
        | rule <- rules
        , ObservationIs _ op expected <- [rule.condition]
        , isOrdering op
        , not (isNumeric expected) ]
      ]

    isOrdering op = op `notElem` [EqualTo, NotEqualTo]

    isNumeric (Numeric _) = True
    isNumeric _           = False

duplicates :: [Text] -> [Text]
duplicates xs =
  [ x | (x, n) <- Map.toList (Map.fromListWith (+) [ (x, 1 :: Int) | x <- xs ]), n > 1 ]
