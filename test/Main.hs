{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

module Main (main) where

import qualified Data.Aeson as J
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LazyBytes
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Scientific (Scientific)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)

import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck
  ( Gen, Property, arbitrary, choose, conjoin, counterexample, elements, forAll
  , frequency, ioProperty, listOf, listOf1, oneof, shuffle, sublistOf, suchThat, suchThatMap
  , testProperty, vectorOf, (===) )

import Assay.Collector.Receipt (Gathered(..))
import qualified Assay.Collector.Receipt as Collector
import Assay.Command
import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Evidence
import Assay.Core.Explanation
import Assay.Core.Plan
import Assay.Core.Record (Record(..))
import Assay.Core.Selection
import Assay.Data.Json (admissibleLiteral, strictValue)
import qualified Assay.Data.V1.Explanation as WireExplanation
import qualified Assay.Data.V1.Receipt as WireReceipt
import qualified Assay.Data.V1.Report as WireReport
import qualified Assay.Data.V1.Standard as WireStandard
import qualified Assay.Data.V1.Selection as WireSelection
import qualified Assay.Data.V1.Dossier as WireDossier
import Assay.Dossier
import Assay.Interpreter
import Assay.Selection
import qualified Assaybot.Command as Bot
import qualified Assaybot.Core.Continuation as B
import qualified Assaybot.Data.V1.Policy as WireContinuation
import qualified Assaybot.Data.V1.Signal as WireSignal
import qualified Assaybot.GitHub as GitHub
import qualified Assaybot.Signal as B
import qualified Warden.Case as W
import qualified Warden.Command as Warden
import qualified Warden.Core.Case as W
import qualified Warden.Core.Decision as W
import qualified Warden.Core.Policy as W
import qualified Warden.Data.V1.Brief as WireBrief
import qualified Warden.Data.V1.Decision as WireDecision
import qualified Warden.Data.V1.Policy as WirePolicy
import qualified Warden.Decide as W
import ByHand
import Schema (violations)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "Assay"
  [ byHand
  , golden
  , numbers
  , admission
  , decisions
  , reconciliation
  , wire
  , documents
  , wireDossier
  , commandLine
  , collectorTool
  , readingDossiers
  , selection
  , explanations
  , selectionProperties
  , assessmentProperties
  , reconciliationProperties
  , wardenCore
  , wardenPolicies
  , wardenByHand
  , wardenAnswers
  , wardenDocuments
  , wardenProperties
  , botCore
  , botPolicies
  , botComments
  , botByHand
  , botDocuments
  , botProperties
  , expectedDocuments
  , schemas
  ]

-- Helpers ---------------------------------------------------------------------

admittedPlan :: [Probe] -> [Rule] -> [Axis] -> IO AdmittedPlan
admittedPlan probes rules axes =
  either (\problems -> assertFailure ("plan refused: " ++ show problems)) pure
         (admit probes rules axes)

declare :: Text -> Requirement -> Probe
declare name requirement = Probe { id = name, requirement = requirement, source = AnySource }

reporting :: Claim -> [(Text, Observation)] -> EvidenceSlot
reporting claim observations =
  Admitted ProbeReport { claim = claim, observations = Map.fromList observations }

nothingSubmitted :: EvidenceSlot
nothingSubmitted = NoEvidence (Missing Nothing)

-- The digest of a report whose bytes are its name.
named :: Text -> Digest
named = digestOf . encodeUtf8

brief :: RuleOutcome -> String
brief Fired            = "fired"
brief NotFired         = "not_fired"
brief Vacuous          = "vacuous"
brief (NotEvaluated _) = "not_evaluated"

outcomeOf :: Text -> Assessment -> Maybe RuleOutcome
outcomeOf rule assessment =
  lookup rule [ (finding.findingRule, finding.findingOutcome) | finding <- assessment.ruleFindings ]

axisOf :: Text -> Assessment -> Maybe AxisResult
axisOf name assessment =
  lookup name [ (finding.axis.id, finding.result) | finding <- assessment.axisFindings ]

undischarged :: Assessment -> [(Text, [RequirementFailure])]
undischarged assessment =
  [ (probe, NE.toList failures) | (probe, Undischarged failures) <- assessment.requirementFindings ]

fired :: Assessment -> [Text]
fired assessment =
  [ finding.findingRule | finding <- assessment.ruleFindings, finding.findingOutcome == Fired ]

sci :: String -> Scientific
sci = read

-- The worked example ------------------------------------------------------------

byHand :: TestTree
byHand = testGroup "By hand (by-hand.md sections 5 to 10)"
  [ testGroup "The seven coils" (map coilCase expectations)

  , testCase "Coil D, had the board marked sheath-slip must-apply, escalates" $ do
      plan <- admittedPlan
                [ if probe.id == "sheath-slip"
                    then Probe { id = probe.id, requirement = RequiredMustApply, source = probe.source }
                    else probe
                | probe <- probesExample ]
                rulesExample axesExample
      let assessment = assess plan coilD
      assessment.classification @?= Escalate
      undischarged assessment @?= [("sheath-slip", [RequiredNotApplicable])]

  , testCase "Coil B, had the pull frame's slip been the missing one, escalates" $ do
      plan <- admittedPlan probesExample rulesExample axesExample
      let note       = "no report by the deadline"
          assessment = assess plan (Map.insert "tensile" (noSlip note) coilB)
      assessment.classification @?= Escalate
      undischarged assessment @?= [("tensile", [RequiredUnadmitted (Missing (Just note))])]
  ]

-- Coil; classification; rule outcomes in the order of table P2; measured axes;
-- probes whose requirement is undischarged.
expectations :: [(String, Classification, [String], [Text], [Text])]
expectations =
  [ ("A", Eligible Substantively, ["not_fired", "not_fired", "not_fired", "fired", "not_fired"],         ["mass", "strength"], [])
  , ("B", Eligible Substantively, ["not_fired", "not_fired", "not_fired", "not_fired", "not_fired"],     ["mass", "strength"], [])
  , ("C", Eligible Substantively, ["not_fired", "not_fired", "not_fired", "fired", "fired"],             ["mass", "strength"], [])
  , ("D", Eligible Substantively, ["not_fired", "not_fired", "vacuous", "fired", "not_evaluated"],       ["mass", "strength"], [])
  , ("E", Reject,                 ["fired", "not_evaluated", "not_evaluated", "not_fired", "not_evaluated"], ["mass"],         ["sheath-slip", "tensile"])
  , ("F", Reject,                 ["not_fired", "fired", "not_fired", "not_fired", "not_fired"],         ["mass", "strength"], [])
  , ("G", Escalate,               ["not_fired", "not_evaluated", "not_fired", "not_fired", "not_fired"], ["mass"],             ["tensile"])
  ]

coilCase :: (String, Classification, [String], [Text], [Text]) -> TestTree
coilCase (name, classification, outcomes, measured, open) =
  testCase ("Coil " ++ name) $ do
    plan  <- admittedPlan probesExample rulesExample axesExample
    slots <- maybe (assertFailure "no such coil") pure (lookup name coils)
    let assessment = assess plan slots
    assessment.classification @?= classification
    map (brief . (.findingOutcome)) assessment.ruleFindings @?= outcomes
    measuredAxes assessment.axisFindings @?= measured
    map fst (undischarged assessment) @?= open

-- Cases ported from the Rust prototype's algebra_golden.rs -----------------------
--
-- Rust cases about a record Assay "synthesized" for a process that timed
-- out or crashed have no counterpart: Assay does not run probes, so those
-- are the absence of an admitted report. A record synthesized because
-- evidence failed validation is a `Rejected` slot. A source can no longer
-- report that its own procedure failed, so that case is gone too.

basePlan :: IO AdmittedPlan
basePlan = admittedPlan
  [ declare "validity" RequiredMustApply
  , declare "scoring"  RequiredMayBeInapplicable
  , declare "notes"    NotRequired
  ]
  [ Rule { id = "no-violation", probe = "validity", role = Terminal
         , condition = ClaimIs ClaimViolated }
  , Rule { id = "score-floor", probe = "scoring", role = Advisory
         , condition = ObservationIs "score.total" LessThan (Numeric 0.5) }
  , Rule { id = "too-many-notes", probe = "notes", role = Advisory
         , condition = ObservationIs "notes.count" GreaterThan (Numeric 10) }
  ]
  [ Axis { id = "score", probe = "scoring", observation = "score.total"
         , direction = Maximize, unit = "ratio" } ]

-- One required probe, one terminal rule comparing `score.total`.
thresholdPlan :: Comparison -> Observation -> IO AdmittedPlan
thresholdPlan op expected = admittedPlan
  [ declare "scoring" RequiredMustApply ]
  [ Rule { id = "score-floor", probe = "scoring", role = Terminal
         , condition = ObservationIs "score.total" op expected } ]
  []

goodValidity, goodScoring :: EvidenceSlot
goodValidity = reporting Satisfied []
goodScoring  = reporting Satisfied [("score.total", Numeric 0.9)]

assessing :: IO AdmittedPlan -> [(Text, EvidenceSlot)] -> IO Assessment
assessing plan slots = do
  admittedOne <- plan
  pure (assess admittedOne (Map.fromList slots))

golden :: TestTree
golden = testGroup "Golden cases"
  [ testCase "All good is eligible" $ do
      a <- assessing basePlan [("validity", goodValidity), ("scoring", goodScoring)]
      a.classification @?= Eligible Substantively
      measuredAxes a.axisFindings @?= ["score"]
      axisOf "score" a @?= Just (Measured 0.9)
      undischarged a @?= []

  , testCase "A terminal violation rejects" $ do
      a <- assessing basePlan [("validity", reporting Violated []), ("scoring", goodScoring)]
      a.classification @?= Reject

  , testCase "Reject outranks an undischarged requirement, which is still recorded" $ do
      a <- assessing basePlan [("validity", reporting Violated [])]
      a.classification @?= Reject
      undischarged a @?= [("scoring", [RequiredUnadmitted (Missing Nothing)])]

  , testCase "A required probe with no admitted report escalates" $ do
      missing <- assessing basePlan [("scoring", goodScoring)]
      noted   <- assessing basePlan [("validity", noSlip "job timed out"), ("scoring", goodScoring)]
      missing.classification @?= Escalate
      noted.classification   @?= Escalate
      undischarged missing @?= [("validity", [RequiredUnadmitted (Missing Nothing)])]
      undischarged noted   @?= [("validity", [RequiredUnadmitted (Missing (Just "job timed out"))])]

  , testCase "A required probe whose only report was refused escalates, with the refusal" $ do
      let refusal = Refusal { digest = named "r1", problems = InvalidReport "bad attachment" :| [] }
          slot    = NoEvidence (Rejected (refusal :| []))
      a <- assessing basePlan [("validity", slot), ("scoring", goodScoring)]
      a.classification @?= Escalate
      undischarged a @?= [("validity", [RequiredUnadmitted (Rejected (refusal :| []))])]

  , testCase "A required inconclusive probe escalates" $ do
      a <- assessing basePlan [("validity", reporting Inconclusive []), ("scoring", goodScoring)]
      a.classification @?= Escalate
      undischarged a @?= [("validity", [RequiredInconclusive])]

  , testCase "Must-apply and not applicable escalates" $ do
      a <- assessing basePlan [("validity", reporting NotApplicable []), ("scoring", goodScoring)]
      a.classification @?= Escalate
      undischarged a @?= [("validity", [RequiredNotApplicable])]

  , testCase "A permitted not-applicable discharges, leaving its rule vacuous and its axis unmeasured" $ do
      a <- assessing basePlan [("validity", goodValidity), ("scoring", reporting NotApplicable [])]
      a.classification @?= Eligible Substantively
      outcomeOf "score-floor" a @?= Just Vacuous
      axisOf "score" a @?= Just (Unmeasured AxisInapplicable)
      measuredAxes a.axisFindings @?= []

  , testCase "A rule reading a missing observation leaves the requirement undischarged" $ do
      a <- assessing (thresholdPlan LessThan (Numeric 0.5))
             [("scoring", reporting Satisfied [("other", Numeric 1.0)])]
      a.classification @?= Escalate
      outcomeOf "score-floor" a @?= Just (NotEvaluated (ObservationMissing "score.total"))
      undischarged a @?=
        [("scoring", [IncompleteRule "score-floor" (ObservationMissing "score.total")])]

  , testCase "An advisory rule's observation counts on a required probe" $ do
      a <- assessing basePlan
             [("validity", goodValidity), ("scoring", reporting Satisfied [("score.total", Textual "high")])]
      a.classification @?= Escalate
      undischarged a @?=
        [ ( "scoring"
          , [ IncompleteRule "score-floor" (ObservationIncomparable "score.total")
            , IncompleteAxis "score" (AxisObservationInvalid "score.total") ] ) ]

  , testCase "A probe that is not required blocks nothing, whatever it reports" $ do
      let variants =
            [ nothingSubmitted
            , noSlip "job timed out"
            , NoEvidence (Conflicting (named "a" :| [named "b"]))
            , reporting Inconclusive [("notes.count", Numeric 99)]
            , reporting NotApplicable []
            , reporting Satisfied []
            , reporting Satisfied [("notes.count", Textual "many")]
            , reporting Satisfied [("notes.count", Numeric 3)]
            ]
      results <- mapM (\notes -> assessing basePlan
                                   [("validity", goodValidity), ("scoring", goodScoring), ("notes", notes)])
                      variants
      map (.classification) results @?= map (const (Eligible Substantively)) variants
      concatMap undischarged results @?= []

  , testCase "An advisory rule fires without rejecting" $ do
      a <- assessing basePlan
             [ ("validity", goodValidity)
             , ("scoring", reporting Satisfied [("score.total", Numeric 0.2)])
             , ("notes", reporting Satisfied [("notes.count", Numeric 11)]) ]
      a.classification @?= Eligible Substantively
      fired a @?= ["score-floor", "too-many-notes"]

  , testCase "An observation past its threshold fires a terminal rule" $ do
      a <- assessing (thresholdPlan LessThan (Numeric 0.5))
             [("scoring", reporting Satisfied [("score.total", Numeric 0.3)])]
      a.classification @?= Reject

  , testCase "An inconclusive probe's observations are read by nothing" $ do
      a <- assessing (thresholdPlan LessThan (Numeric 0.5))
             [("scoring", reporting Inconclusive [("score.total", Numeric 0.3)])]
      outcomeOf "score-floor" a @?= Just (NotEvaluated ProbeInconclusive)
      a.classification @?= Escalate
      undischarged a @?= [("scoring", [RequiredInconclusive])]

  , testCase "An incomparable value is never read as false" $ do
      a <- assessing (thresholdPlan LessThan (Numeric 0.5))
             [("scoring", reporting Satisfied [("score.total", Textual "0.3")])]
      outcomeOf "score-floor" a @?= Just (NotEvaluated (ObservationIncomparable "score.total"))
      a.classification @?= Escalate

  , testCase "Words compare for equality" $ do
      a <- assessing (thresholdPlan EqualTo (Textual "red"))
             [("scoring", reporting Satisfied [("score.total", Textual "red")])]
      a.classification @?= Reject

  , testCase "An applicable required probe that omits its axis value escalates" $ do
      let omissions = [ [], [("score.total", Textual "fast")], [("score.total", Boolean True)] ]
      results <- mapM (\observations -> assessing basePlan
                         [("validity", goodValidity), ("scoring", reporting Satisfied observations)])
                      omissions
      map (.classification) results @?= [Escalate, Escalate, Escalate]
      map (measuredAxes . (.axisFindings)) results @?= [[], [], []]
      map (axisOf "score") results @?=
        [ Just (Unmeasured (AxisObservationMissing "score.total"))
        , Just (Unmeasured (AxisObservationInvalid "score.total"))
        , Just (Unmeasured (AxisObservationInvalid "score.total")) ]

  , testCase "An axis is unmeasured when its probe established nothing" $ do
      missing      <- assessing basePlan [("validity", goodValidity)]
      inconclusive <- assessing basePlan
                        [("validity", goodValidity), ("scoring", reporting Inconclusive [("score.total", Numeric 0.9)])]
      missing.classification      @?= Escalate
      inconclusive.classification @?= Escalate
      axisOf "score" missing      @?= Just (Unmeasured (AxisUnadmitted (Missing Nothing)))
      axisOf "score" inconclusive @?= Just (Unmeasured AxisInconclusive)
  ]

numbers :: TestTree
numbers = testGroup "Numbers are exact decimals"
  [ testCase "Numbers binary64 cannot tell apart are told apart" $ do
      let rows =
            [ ("9007199254740993", GreaterThan, "9007199254740992", Fired)
            , ("9007199254740992", LessThan,    "9007199254740993", Fired)
            , ("0.1000000000000000055", GreaterThan, "0.1", Fired)
            , ("0.1000000000000000055", EqualTo,     "0.1", NotFired)
            , ("1e400",  GreaterThan, "1e399",  Fired)
            , ("-1e400", LessThan,    "-1e399", Fired)
            , ("123456789012345678901234567890", GreaterThan, "123456789012345678901234567889", Fired)
            ]
      outcomes <- mapM (\(observed, op, threshold, _) -> do
                          a <- assessing (thresholdPlan op (Numeric (sci threshold)))
                                 [("scoring", reporting Satisfied [("score.total", Numeric (sci observed))])]
                          pure (outcomeOf "score-floor" a))
                       rows
      outcomes @?= [ Just expected | (_, _, _, expected) <- rows ]

  , testCase "A number is its value, not its spelling" $ do
      let pairs = [ ("1", "1.0"), ("1e0", "1"), ("10e-1", "1.000"), ("-0", "0"), ("0.0", "-0e5"), ("1500", "1.5e3") ]
          outcome op (observed, threshold) = do
            a <- assessing (thresholdPlan op (Numeric (sci threshold)))
                   [("scoring", reporting Satisfied [("score.total", Numeric (sci observed))])]
            pure (outcomeOf "score-floor" a)
      equal   <- mapM (outcome EqualTo) pairs
      unequal <- mapM (outcome NotEqualTo) pairs
      equal   @?= map (const (Just Fired)) pairs
      unequal @?= map (const (Just NotFired)) pairs

  , testCase "The axis value is the number the source wrote" $ do
      let value = sci "0.1000000000000000055"
      a <- assessing basePlan
             [("validity", goodValidity), ("scoring", reporting Satisfied [("score.total", Numeric value)])]
      a.classification @?= Eligible Substantively
      axisOf "score" a @?= Just (Measured value)
  ]

-- Admission -----------------------------------------------------------------------

admission :: TestTree
admission = testGroup "Plan admission"
  [ testCase "The by-hand standard is admitted" $
      isRight (admit probesExample rulesExample axesExample) @?= True

  , testCase "A terminal rule on a probe that is not required is refused" $
      admit [ declare "notes" NotRequired ]
            [ Rule { id = "veto", probe = "notes", role = Terminal, condition = ClaimIs ClaimViolated } ]
            []
        @?= Left (TerminalRuleOnUnrequiredProbe "veto" "notes" :| [])

  , testCase "An ordering comparison needs a number" $
      admit [ declare "p" RequiredMustApply ]
            [ Rule { id = "r", probe = "p", role = Advisory
                   , condition = ObservationIs "o" LessThan (Textual "a") } ]
            []
        @?= Left (OrderingNeedsNumber "r" :| [])

  , testCase "Equality may compare words and yes/no" $
      fmap (const ()) (admit [ declare "p" RequiredMustApply ]
            [ Rule { id = "r1", probe = "p", role = Advisory, condition = ObservationIs "o" EqualTo (Textual "a") }
            , Rule { id = "r2", probe = "p", role = Advisory, condition = ObservationIs "o" NotEqualTo (Boolean True) } ]
            [])
        @?= Right ()

  , testCase "Every problem is reported, not only the first" $
      admit [ declare "p" RequiredMustApply, declare "p" NotRequired ]
            [ Rule { id = "r", probe = "q", role = Advisory, condition = ClaimIs ClaimSatisfied }
            , Rule { id = "r", probe = "p", role = Advisory, condition = ClaimIs ClaimSatisfied } ]
            [ Axis { id = "a", probe = "z", observation = "o", direction = Maximize, unit = "u" } ]
        @?= Left (DuplicateProbe "p" :| [ DuplicateRule "r", RuleProbeUndeclared "r" "q", AxisProbeUndeclared "a" "z" ])

  , testCase "A plan with no probes is refused" $
      admit [] [] [] @?= Left (NoProbes :| [])

  , testCase "An axis on a probe that is not required is admitted (unlike the Rust prototype)" $
      fmap (const ()) (admit [ declare "complexity" NotRequired ] []
            [ Axis { id = "complexity", probe = "complexity", observation = "cyclomatic"
                   , direction = Minimize, unit = "paths" } ])
        @?= Right ()
  ]

-- Decisions that depart from the Rust prototype (docs/parity.md) -------------------

decisions :: TestTree
decisions = testGroup "Decisions"
  [ testCase "A plan that requires nothing finds everything vacuously eligible" $ do
      nothing  <- assessing (admittedPlan [ declare "notes" NotRequired ] [] []) []
      violated <- assessing (admittedPlan [ declare "notes" NotRequired ] [] [])
                    [("notes", reporting Violated [])]
      nothing.classification  @?= Eligible Vacuously
      violated.classification @?= Eligible Vacuously

  , testCase "Eligibility resting only on inapplicability is vacuous" $ do
      a <- assessing (admittedPlan [ declare "sheath" RequiredMayBeInapplicable ] [] [])
             [("sheath", reporting NotApplicable [])]
      a.classification @?= Eligible Vacuously
      a.requirementFindings @?= [("sheath", Discharged ByInapplicability)]

  , testCase "One applicable required finding makes eligibility substantive" $ do
      a <- assessing (admittedPlan
                        [ declare "sheath" RequiredMayBeInapplicable, declare "tests" RequiredMustApply ] [] [])
             [("sheath", reporting NotApplicable []), ("tests", reporting Satisfied [])]
      a.classification @?= Eligible Substantively

  , testCase "An axis on a probe that is not required: incomplete is not inapplicable, and neither blocks" $ do
      let plan = admittedPlan
                   [ declare "tests" RequiredMustApply, declare "complexity" NotRequired ]
                   []
                   [ Axis { id = "complexity", probe = "complexity", observation = "cyclomatic"
                          , direction = Minimize, unit = "paths" } ]
          passing = ("tests", reporting Satisfied [])
      incomplete   <- assessing plan [passing]
      omitted      <- assessing plan [passing, ("complexity", reporting Satisfied [])]
      inapplicable <- assessing plan [passing, ("complexity", reporting NotApplicable [])]
      measured     <- assessing plan [passing, ("complexity", reporting Satisfied [("cyclomatic", Numeric 12)])]
      map (.classification) [incomplete, omitted, inapplicable, measured]
        @?= replicate 4 (Eligible Substantively)
      map (axisOf "complexity") [incomplete, omitted, inapplicable, measured] @?=
        [ Just (Unmeasured (AxisUnadmitted (Missing Nothing)))
        , Just (Unmeasured (AxisObservationMissing "cyclomatic"))
        , Just (Unmeasured AxisInapplicable)
        , Just (Measured 12) ]
  ]

-- Evidence admission and reconciliation -------------------------------------------

abc, def :: SubjectId
abc = SubjectId "abc123"
def = SubjectId "def456"

securityWorkflow, codingAgent :: SourceRef
securityWorkflow = SourceRef "security-workflow"
codingAgent      = SourceRef "coding-agent"

-- A contribution assessed in CI: tests anyone may report, a security review
-- that must come from the security workflow, and a best-effort measurement.
ciAdmission :: Either (NonEmpty PlanProblem) AdmittedPlan
ciAdmission = admit
  [ declare "unit-tests" RequiredMustApply
  , Probe { id = "security-review", requirement = RequiredMustApply, source = SourceIs securityWorkflow }
  , declare "complexity" NotRequired
  ]
  [ Rule { id = "tests-fail", probe = "unit-tests", role = Terminal, condition = ClaimIs ClaimViolated }
  , Rule { id = "insecure", probe = "security-review", role = Terminal, condition = ClaimIs ClaimViolated }
  ]
  [ Axis { id = "complexity", probe = "complexity", observation = "cyclomatic"
         , direction = Minimize, unit = "paths" } ]

ciPlan :: IO AdmittedPlan
ciPlan = either (\problems -> assertFailure ("plan refused: " ++ show problems)) pure ciAdmission

claiming :: Claim -> ProbeReport
claiming claim = ProbeReport { claim = claim, observations = Map.empty }

-- A submission whose bytes are its name, so its digest is `named name`.
submit :: Text -> Content -> Submission
submit name content = receive (const content) (encodeUtf8 name)

-- A readable report that says it is for the given probe and subject.
reportStating :: SubjectId -> Text -> Text -> Claim -> Submission
reportStating subject name probeId claim =
  submit name (Readable Stated { probe = probeId, subject = subject } (claiming claim))

reportFor :: Text -> Text -> Claim -> Submission
reportFor = reportStating abc

-- The collector says this source answered, and that is the whole basis.
asserted :: SourceRef -> Established
asserted source = Established { source = source, basis = CollectorAssertion }

-- What the collector says of one report: its name (standing for its bytes),
-- the probe it is for, and who answered.
type Entry = (Text, Text, Maybe SourceRef)

-- The collector's receipt for subject `abc`.
receiptFor :: [Entry] -> Receipt
receiptFor entries =
  Receipt
    { collector = CollectorRef "ci"
    , subject   = abc
    , vouched   = Map.fromList
        [ (named name, Binding { probe = probe, source = fmap asserted source }) | (name, probe, source) <- entries ]
    , notes     = Map.empty
    }

testsPass, securityPass :: Submission
testsPass    = reportFor "tests-1" "unit-tests" Satisfied
securityPass = reportFor "security-1" "security-review" Satisfied

-- Binds `testsPass` and `securityPass`, the latter from the right source.
usual :: [Entry]
usual = [("tests-1", "unit-tests", Nothing), ("security-1", "security-review", Just securityWorkflow)]

reconciling :: [Entry] -> [Submission] -> IO Reconciled
reconciling entries submissions = do
  plan <- ciPlan
  pure (reconcile plan (receiptFor entries) submissions)

assessingSubmissions :: [Entry] -> [Submission] -> IO Assessment
assessingSubmissions entries submissions = do
  plan <- ciPlan
  pure (snd (assessSubmissions plan (receiptFor entries) submissions))

slotOf :: Text -> Reconciled -> Maybe EvidenceSlot
slotOf probe reconciled = Map.lookup probe reconciled.slots

conflictBetween :: [Text] -> EvidenceSlot
conflictBetween names = NoEvidence (Conflicting (NE.fromList (sort (map named names))))

rejectedFor :: Text -> ReportProblem -> EvidenceSlot
rejectedFor name problem =
  NoEvidence (Rejected (Refusal { digest = named name, problems = problem :| [] } :| []))

reconciliation :: TestTree
reconciliation = testGroup "Evidence reconciliation"
  [ testCase "One admissible report per probe is admitted, and the assessment follows" $ do
      r <- reconciling usual [testsPass, securityPass]
      slotOf "unit-tests" r @?= Just (Admitted (claiming Satisfied))
      r.admitted @?= Map.fromList [("security-review", named "security-1"), ("unit-tests", named "tests-1")]
      slotOf "complexity" r @?= Just nothingSubmitted
      a <- assessingSubmissions usual [testsPass, securityPass]
      a.classification @?= Eligible Substantively

  , testCase "Copies of one report collapse" $ do
      once  <- reconciling usual [testsPass, securityPass]
      twice <- reconciling usual [testsPass, securityPass, testsPass]
      twice @?= once

  , testCase "Two differing reports for one probe: neither is chosen" $ do
      r <- reconciling (("tests-2", "unit-tests", Nothing) : usual)
             [testsPass, reportFor "tests-2" "unit-tests" Violated, securityPass]
      slotOf "unit-tests" r @?= Just (conflictBetween ["tests-1", "tests-2"])
      Map.member "unit-tests" r.admitted @?= False

  , testCase "A conflict is not a violation: it escalates, and no rule fires on it" $ do
      a <- assessingSubmissions (("tests-2", "unit-tests", Nothing) : usual)
             [testsPass, reportFor "tests-2" "unit-tests" Violated, securityPass]
      a.classification @?= Escalate
      fired a @?= []
      map fst (undischarged a) @?= ["unit-tests"]

  , testCase "Two distinct reports that agree still conflict" $ do
      r <- reconciling (("tests-2", "unit-tests", Nothing) : usual)
             [testsPass, reportFor "tests-2" "unit-tests" Satisfied, securityPass]
      slotOf "unit-tests" r @?= Just (conflictBetween ["tests-1", "tests-2"])

  , testCase "A conflict on a required probe rejects only if an unrelated terminal rule fired" $ do
      a <- assessingSubmissions (("tests-2", "unit-tests", Nothing) : usual)
             [ testsPass, reportFor "tests-2" "unit-tests" Violated
             , reportFor "security-1" "security-review" Violated ]
      a.classification @?= Reject
      fired a @?= ["insecure"]
      map fst (undischarged a) @?= ["unit-tests"]

  , testCase "A report the receipt does not bind is assigned to no probe, whatever it says" $ do
      r <- reconciling [("security-1", "security-review", Just securityWorkflow)] [testsPass, securityPass]
      slotOf "unit-tests" r @?= Just nothingSubmitted
      r.extraneous @?= [Extraneous { digest = named "tests-1", reason = Unvouched }]
      r.refusals @?= []

  , testCase "The receipt, not the report, decides which probe a report is for" $ do
      -- Bound to unit-tests by the collector, but it says it is a security review.
      let misfiled = reportFor "tests-1" "security-review" Satisfied
      r <- reconciling usual [misfiled, securityPass]
      slotOf "unit-tests" r @?= Just (rejectedFor "tests-1" (ProbeMismatch "unit-tests" "security-review"))
      -- It does not compete with the real security review.
      slotOf "security-review" r @?= Just (Admitted (claiming Satisfied))

  , testCase "A report that cannot be read is refused under the probe the receipt binds it to" $ do
      let garbled = submit "tests-1" (Unreadable "not JSON")
      r <- reconciling usual [garbled, securityPass]
      slotOf "unit-tests" r @?= Just (rejectedFor "tests-1" (InvalidReport "not JSON"))
      r.extraneous @?= []
      a <- assessingSubmissions usual [garbled, securityPass]
      a.classification @?= Escalate
      map fst (undischarged a) @?= ["unit-tests"]

  , testCase "A report that states another subject is refused, with the binding failure" $ do
      r <- reconciling usual [reportStating def "tests-1" "unit-tests" Satisfied, securityPass]
      slotOf "unit-tests" r @?= Just (rejectedFor "tests-1" (SubjectMismatch abc def))
      map fst r.refusals @?= ["unit-tests"]

  , testCase "A refused report beside a valid one does not displace it" $ do
      let stale   = reportStating def "tests-old" "unit-tests" Violated
          entries = ("tests-old", "unit-tests", Nothing) : usual
      r <- reconciling entries [stale, testsPass, securityPass]
      slotOf "unit-tests" r @?= Just (Admitted (claiming Satisfied))
      map fst r.refusals @?= ["unit-tests"]
      a <- assessingSubmissions entries [stale, testsPass, securityPass]
      a.classification @?= Eligible Substantively

  , testCase "A report bound to an undeclared probe is recorded and changes nothing" $ do
      let scan    = reportFor "scan-1" "security-scan" Violated
          entries = ("scan-1", "security-scan", Nothing) : usual
      without <- reconciling entries [testsPass, securityPass]
      with    <- reconciling entries [testsPass, securityPass, scan]
      with.slots @?= without.slots
      with.extraneous @?= [Extraneous { digest = named "scan-1", reason = UndeclaredProbe "security-scan" }]

  , testCase "The standard's expected source is enforced against what the collector established" $ do
      unvouched  <- reconciling [("tests-1", "unit-tests", Nothing), ("security-1", "security-review", Nothing)] [testsPass, securityPass]
      selfReport <- reconciling [("tests-1", "unit-tests", Nothing), ("security-1", "security-review", Just codingAgent)] [testsPass, securityPass]
      proper     <- reconciling usual [testsPass, securityPass]
      slotOf "security-review" unvouched  @?= Just (rejectedFor "security-1" (SourceNotEstablished securityWorkflow))
      slotOf "security-review" selfReport @?= Just (rejectedFor "security-1" (SourceMismatch securityWorkflow codingAgent))
      slotOf "security-review" proper     @?= Just (Admitted (claiming Satisfied))

  , testCase "A source resting on a basis that cannot be verified here is not established" $ do
      plan <- ciPlan
      let signed probe source =
            Binding { probe = probe, source = Just Established { source = source, basis = UnverifiedBasis "signature" } }
          receipt = Receipt
            { collector = CollectorRef "ci", subject = abc
            , vouched = Map.fromList [ (named "tests-1", signed "unit-tests" codingAgent)
                                     , (named "security-1", signed "security-review" securityWorkflow) ]
            , notes = Map.empty }
          r = reconcile plan receipt [testsPass, securityPass]
      -- The standard expects a particular source for the security review.
      slotOf "security-review" r @?= Just (rejectedFor "security-1" (SourceBasisUnverified securityWorkflow "signature"))
      -- It accepts any source for the tests, so the report is admitted,
      -- but who answered is not recorded as established.
      slotOf "unit-tests" r @?= Just (Admitted (claiming Satisfied))
      r.answered @?= Map.empty

  , testCase "Who answered is recorded for an admitted report, with the basis" $ do
      r <- reconciling usual [testsPass, securityPass]
      r.answered @?= Map.fromList [("security-review", asserted securityWorkflow)]

  , testCase "An agent's self-report cannot stand in for the expected source" $ do
      a <- assessingSubmissions [("tests-1", "unit-tests", Nothing), ("security-1", "security-review", Just codingAgent)] [testsPass, securityPass]
      a.classification @?= Escalate
      map fst (undischarged a) @?= ["security-review"]

  , testCase "The collector's note is carried onto a missing slot" $ do
      plan <- ciPlan
      let receipt = Receipt
            { collector = CollectorRef "ci", subject = abc
            , vouched = Map.fromList [(named "security-1", Binding { probe = "security-review", source = Just (asserted securityWorkflow) })]
            , notes = Map.fromList [("unit-tests", "job cancelled")] }
          r = reconcile plan receipt [securityPass]
      slotOf "unit-tests" r @?= Just (NoEvidence (Missing (Just "job cancelled")))

  , testCase "A report the receipt lists but that was never handed over is recorded, with its probe" $ do
      r <- reconciling (("ghost", "complexity", Nothing) : usual) [testsPass, securityPass]
      r.unreceived @?= [("complexity", named "ghost")]
      slotOf "complexity" r @?= Just nothingSubmitted
  ]

-- The wire records -------------------------------------------------------------------

minimalStandard :: ByteString
minimalStandard =
  "{\"standard\":\"assay-standard/v1\",\"probes\":[{\"id\":\"p\",\"requirement\":\"must_apply\",\"source\":\"any\"}]}"

-- `minimalStandard` with its one probe replaced.
standardWithProbe :: ByteString -> ByteString
standardWithProbe probe = "{\"standard\":\"assay-standard/v1\",\"probes\":[" <> probe <> "]}"

-- `minimalStandard` with one rule on its probe.
standardWithRule :: ByteString -> ByteString
standardWithRule rule =
  "{\"standard\":\"assay-standard/v1\",\"probes\":[{\"id\":\"p\",\"requirement\":\"must_apply\",\"source\":\"any\"}],\"rules\":[" <> rule <> "]}"

reportBytes :: ByteString -> ByteString
reportBytes rest = "{\"report\":\"assay-report/v1\",\"probe\":\"p\",\"subject\":\"s\"" <> rest <> "}"

wire :: TestTree
wire = testGroup "Wire records"
  [ testCase "The standard on disk is the worked example's standard" $ do
      bytes <- BS.readFile "fixtures/by-hand/standard.json"
      let fromDisk = do
            standard <- either (const Nothing) Just (WireStandard.decode bytes)
            let (probes, rules, axes) = interpretStandard standard
            either (const Nothing) Just (admit probes rules axes)
      fromDisk @?= either (const Nothing) Just (admit probesExample rulesExample axesExample)

  , testCase "A minimal standard decodes" $
      isRight (WireStandard.decode minimalStandard) @?= True

  , testCase "A standard is refused for anything it should not contain or lacks" $ do
      let refused =
            [ ("unknown top-level field", "{\"standard\":\"assay-standard/v1\",\"probes\":[],\"extra\":1}")
            , ("unknown version", "{\"standard\":\"assay-standard/v9\",\"probes\":[]}")
            , ("no version", "{\"probes\":[]}")
            , ("repeated key", "{\"standard\":\"assay-standard/v1\",\"probes\":[],\"probes\":[]}")
            , ("content after the document", minimalStandard <> " {}")
            , ("unknown probe field", standardWithProbe "{\"id\":\"p\",\"requirement\":\"must_apply\",\"source\":\"any\",\"command\":[\"x\"]}")
            , ("no source", standardWithProbe "{\"id\":\"p\",\"requirement\":\"must_apply\"}")
            , ("no requirement", standardWithProbe "{\"id\":\"p\",\"source\":\"any\"}")
            , ("unknown requirement", standardWithProbe "{\"id\":\"p\",\"requirement\":\"optional\",\"source\":\"any\"}")
            , ("source that is neither form", standardWithProbe "{\"id\":\"p\",\"requirement\":\"must_apply\",\"source\":\"lab\"}")
            , ("id outside the alphabet", standardWithProbe "{\"id\":\"Probe One\",\"requirement\":\"must_apply\",\"source\":\"any\"}")
            , ("claim condition that is not a determinate claim", standardWithRule "{\"id\":\"r\",\"probe\":\"p\",\"role\":\"terminal\",\"when\":{\"claim\":\"inconclusive\"}}")
            , ("condition of both shapes", standardWithRule "{\"id\":\"r\",\"probe\":\"p\",\"role\":\"terminal\",\"when\":{\"claim\":\"violated\",\"observation\":\"o\",\"op\":\"lt\",\"value\":1}}")
            , ("condition missing its value", standardWithRule "{\"id\":\"r\",\"probe\":\"p\",\"role\":\"terminal\",\"when\":{\"observation\":\"o\",\"op\":\"lt\"}}")
            , ("inadmissible number", standardWithRule "{\"id\":\"r\",\"probe\":\"p\",\"role\":\"terminal\",\"when\":{\"observation\":\"o\",\"op\":\"lt\",\"value\":1e7000}}")
            ]
      [ name | (name, bytes) <- refused, isRight (WireStandard.decode bytes) ] @?= ([] :: [String])

  , testCase "The bound on numbers refuses and never rounds" $ do
      let thirtyFour = "1234567890123456789012345678901234"
          admissible = [ thirtyFour, thirtyFour ++ "000000", "0.00000000000000000000000000000000000000001"
                       , "9e6144", "1e-6143", "0e99999999999999999999", "-0", "76.0" ]
          refused    = [ thirtyFour ++ "5", "1e6145", "9e-6144", "1e7000"
                       , "1e99999999999999999999", "1e18446744073709551616" ]
      filter (isLeft . admissibleLiteral) admissible @?= []
      filter (isRight . admissibleLiteral) refused   @?= []

  , testCase "An exponent too large for a machine integer is refused, not misread" $
      -- aeson alone reads this as 1: the exponent wraps around to zero.
      isLeft (strictValue "{\"x\":1e18446744073709551616}") @?= True

  , testCase "A document larger than one mebibyte is refused" $ do
      let padded size = "{}" <> BS.replicate (size - 2) 0x20
      isRight (strictValue (padded (1024 * 1024)))     @?= True
      isLeft  (strictValue (padded (1024 * 1024 + 1))) @?= True

  , testCase "Only number literals are judged as numbers" $ do
      isRight (strictValue "{\"a\":true,\"b\":false,\"c\":null}") @?= True
      isRight (strictValue "{\"a\":\"1e99999999999 and \\\"1e99999999999\\\"\"}") @?= True

  , testCase "A report decodes to what it says" $ do
      let valid = WireReport.decode (reportBytes ",\"claim\":\"satisfied\",\"observations\":{\"breaking.kn\":34,\"grade\":\"A\",\"sheathed\":true}")
      interpretReport valid @?=
        Readable Stated { probe = "p", subject = SubjectId "s" }
                 ProbeReport { claim = Satisfied
                             , observations = Map.fromList
                                 [ ("breaking.kn", Numeric 34), ("grade", Textual "A"), ("sheathed", Boolean True) ] }

  , testCase "A report either decodes whole or is unreadable: nothing is salvaged from it" $ do
      let unreadable =
            [ "not json"
            , reportBytes ""                                               -- no claim
            , reportBytes ",\"claim\":\"passed\""                          -- unknown claim
            , reportBytes ",\"claim\":\"satisfied\",\"execution\":\"completed\"" -- the Rust prototype's report
            , reportBytes ",\"claim\":\"satisfied\",\"observations\":{\"o\":[1]}"
            , reportBytes ",\"claim\":\"satisfied\",\"claim\":\"violated\"" -- repeated key
            , reportBytes ",\"claim\":\"satisfied\",\"observations\":{\"o\":1e7000}"
            , "{\"report\":\"assay-report/v9\",\"probe\":\"p\",\"subject\":\"s\",\"claim\":\"satisfied\"}"
            , "{\"report\":\"assay-report/v1\",\"claim\":\"satisfied\"}"   -- names no probe or subject
            ]
          isUnreadable bytes = case interpretReport (WireReport.decode bytes) of
            Unreadable _ -> True
            Readable _ _ -> False
      map isUnreadable unreadable @?= map (const True) unreadable

  , testCase "A receipt must list digests, each once, each bound to a probe" $ do
      let digestA = digestHex (named "a")
          receipt entries = encodeUtf8 $
            "{\"receipt\":\"assay-receipt/v1\",\"collector\":\"ci\",\"subject\":\"s\",\"reports\":[" <> entries <> "]}"
          listing sha = "{\"sha256\":\"" <> sha <> "\",\"probe\":\"p\"}"
          interpreted bytes = WireReceipt.decode bytes >>= interpretReceipt
      fmap (.vouched) (interpreted (receipt (listing digestA)))
        @?= Right (Map.fromList [(named "a", Binding { probe = "p", source = Nothing })])
      isLeft (interpreted (receipt (listing "abc123"))) @?= True
      isLeft (interpreted (receipt (listing digestA <> "," <> listing digestA))) @?= True
      isLeft (interpreted (receipt ("{\"sha256\":\"" <> digestA <> "\"}"))) @?= True
      isLeft (interpreted "{\"receipt\":\"assay-receipt/v1\",\"collector\":\"ci\",\"reports\":[]}") @?= True

  , testCase "A source always comes with its basis, and an unknown basis is not taken on trust" $ do
      let digestA = digestHex (named "a")
          receipt fields = encodeUtf8 $
            "{\"receipt\":\"assay-receipt/v1\",\"collector\":\"ci\",\"subject\":\"s\",\"reports\":[{\"sha256\":\"" <> digestA <> "\",\"probe\":\"p\"" <> fields <> "}]}"
          sourceOf fields = fmap (fmap (.source) . Map.elems . (.vouched)) (WireReceipt.decode (receipt fields) >>= interpretReceipt)
      sourceOf ",\"source\":\"lab\",\"basis\":\"collector_assertion\""
        @?= Right [Just (asserted (SourceRef "lab"))]
      sourceOf ",\"source\":\"lab\",\"basis\":\"signature\""
        @?= Right [Just Established { source = SourceRef "lab", basis = UnverifiedBasis "signature" }]
      isLeft (sourceOf ",\"source\":\"lab\"") @?= True
      isLeft (sourceOf ",\"basis\":\"collector_assertion\"") @?= True
  ]

-- From documents to an outcome --------------------------------------------------------

-- The reports each coil's folder holds (fixtures/by-hand/coil-X/).
onDisk :: [(String, [String])]
onDisk =
  [ ("A", everyBench), ("B", everyBench), ("C", everyBench)
  , ("D", ["weighing", "inspection", "sheath-slip", "tensile"])
  , ("E", ["weighing", "inspection"])
  , ("F", everyBench), ("G", everyBench) ]
  where
    everyBench = ["weighing", "inspection", "handling", "sheath-slip", "tensile"]

standardFile :: FilePath
standardFile = "fixtures/by-hand/standard.json"

receiptFile :: String -> FilePath
receiptFile coil = "fixtures/by-hand/coil-" ++ coil ++ "/receipt.json"

coilFile :: String -> String -> FilePath
coilFile coil bench = "fixtures/by-hand/coil-" ++ coil ++ "/reports/" ++ bench ++ ".json"

coilDocuments :: String -> [String] -> IO Documents
coilDocuments coil benches = do
  standard <- BS.readFile standardFile
  receipt  <- BS.readFile (receiptFile coil)
  reports  <- mapM (BS.readFile . coilFile coil) benches
  pure Documents { subject = SubjectId (Text.pack ("coil-" ++ coil)), standard = standard, receipt = receipt, reports = reports }

-- Every report in the coil's folder.
wholeCoil :: String -> IO Documents
wholeCoil coil = maybe (assertFailure "no such coil") (coilDocuments coil) (lookup coil onDisk)

assessed :: Outcome -> IO Dossier
assessed (Assessed dossier)       = pure dossier
assessed (NotAssessed unassessed) = assertFailure ("not assessed: " ++ show unassessed.obstacles)

obstaclesOf :: Outcome -> [Obstacle]
obstaclesOf (Assessed _)             = []
obstaclesOf (NotAssessed unassessed) = NE.toList unassessed.obstacles

replaceText :: Text -> Text -> ByteString -> ByteString
replaceText old new = encodeUtf8 . Text.replace old new . decodeUtf8

documentCase :: (String, [String]) -> TestTree
documentCase (coil, benches) =
  testCase ("Coil " ++ coil ++ ", from files, is the assessment made by hand") $ do
    plan    <- admittedPlan probesExample rulesExample axesExample
    slots   <- maybe (assertFailure "no such coil") pure (lookup coil coils)
    docs    <- coilDocuments coil benches
    dossier <- assessed (assessDocuments docs)
    dossier.assessment @?= assess plan slots
    dossier.standard   @?= digestOf docs.standard
    dossier.receipt    @?= digestOf docs.receipt
    dossier.subject    @?= SubjectId (Text.pack ("coil-" ++ coil))
    dossier.collector  @?= CollectorRef "clerk:equipment-board"
    dossier.evidence.refusals   @?= []
    dossier.evidence.extraneous @?= []
    dossier.evidence.unreceived @?= []

documents :: TestTree
documents = testGroup "From documents to an outcome"
  [ testGroup "The worked example on disk" (map documentCase onDisk)

  , testCase "A report altered after the receipt was written is no longer covered" $ do
      docs <- coilDocuments "A" ["weighing", "inspection", "handling", "sheath-slip"]
      original <- BS.readFile (coilFile "A" "tensile")
      let altered = replaceText "34" "35" original
      dossier <- assessed (assessDocuments Documents
                   { subject = docs.subject, standard = docs.standard, receipt = docs.receipt, reports = altered : docs.reports })
      dossier.assessment.classification @?= Escalate
      dossier.evidence.extraneous @?= [Extraneous { digest = digestOf altered, reason = Unvouched }]
      dossier.evidence.unreceived @?= [("tensile", digestOf original)]

  , testCase "Reports handed in under a receipt for another subject are all refused" $ do
      docs <- coilDocuments "A" ["weighing", "inspection", "handling", "sheath-slip", "tensile"]
      dossier <- assessed (assessDocuments Documents
                   { subject = SubjectId "coil-B", standard = docs.standard
                   , receipt  = replaceText "\"subject\": \"coil-A\"" "\"subject\": \"coil-B\"" docs.receipt
                   , reports  = docs.reports })
      dossier.subject @?= SubjectId "coil-B"
      dossier.assessment.classification @?= Escalate
      length dossier.evidence.refusals @?= 5
      Map.elems dossier.evidence.admitted @?= []

  , testCase "A receipt for another subject than the one asked for gives no assessment" $ do
      docs <- wholeCoil "A"
      let asked = SubjectId "coil-B"
      obstaclesOf (assessDocuments Documents
        { subject = asked, standard = docs.standard, receipt = docs.receipt, reports = docs.reports })
        @?= [ReceiptForAnotherSubject asked (SubjectId "coil-A")]

  , testCase "A standard that fails admission gives no assessment, and says why" $ do
      docs <- coilDocuments "A" []
      let refused = "{\"standard\":\"assay-standard/v1\",\"probes\":[{\"id\":\"notes\",\"requirement\":\"not_required\",\"source\":\"any\"}],\"rules\":[{\"id\":\"veto\",\"probe\":\"notes\",\"role\":\"terminal\",\"when\":{\"claim\":\"violated\"}}]}"
      obstaclesOf (assessDocuments Documents { subject = docs.subject, standard = refused, receipt = docs.receipt, reports = [] })
        @?= [StandardRefused (TerminalRuleOnUnrequiredProbe "veto" "notes" :| [])]

  , testCase "Without usable testimony there is no assessment, and that is not an escalation" $ do
      docs <- coilDocuments "A" ["weighing"]
      let outcome = assessDocuments Documents
                      { subject = docs.subject, standard = docs.standard, receipt = "{}", reports = docs.reports }
          notAssessed = case obstaclesOf outcome of
            [ReceiptUnreadable _] -> True
            _                     -> False
      notAssessed @?= True

  , testCase "Every obstacle is reported" $ do
      let outcome = assessDocuments Documents { subject = SubjectId "s", standard = "nonsense", receipt = "nonsense", reports = [] }
          both = case obstaclesOf outcome of
            [StandardUnreadable _, ReceiptUnreadable _] -> True
            _                                           -> False
      both @?= True
  ]

-- The dossier on the wire ---------------------------------------------------------------

-- The dossier as written, read back strictly (so it is valid JSON with no
-- repeated key).
written :: Outcome -> IO J.Value
written outcome =
  either (assertFailure . Text.unpack) pure
         (strictValue (LazyBytes.toStrict (WireDossier.encode outcome)))

-- A field of an object; null if absent.
(.>) :: J.Value -> Text -> J.Value
J.Object object .> name = maybe J.Null id (KeyMap.lookup (Key.fromText name) object)
_ .> _                  = J.Null

-- The entry of a list whose `field` is `name`; null if there is none.
entry :: Text -> Text -> J.Value -> J.Value
entry field name (J.Array items) =
  case [ item | item <- toList items, item .> field == J.String name ] of
    item : _ -> item
    []       -> J.Null
entry _ _ _ = J.Null

keysOf :: J.Value -> [Text]
keysOf (J.Object object) = map Key.toText (KeyMap.keys object)
keysOf _                 = []

-- The worked example's standard with a third axis, on the sheath-slip probe
-- (by-hand.md section 12).
revisedStandard :: ByteString -> ByteString
revisedStandard =
  replaceText "\"axes\": ["
    "\"axes\": [ { \"id\": \"slip\", \"probe\": \"sheath-slip\", \"observation\": \"slip.mm\", \"direction\": \"minimize\", \"unit\": \"mm\" },"

emptyReceipt :: ByteString
emptyReceipt = "{\"receipt\":\"assay-receipt/v1\",\"collector\":\"ci\",\"subject\":\"s\",\"reports\":[]}"

wireDossier :: TestTree
wireDossier = testGroup "The dossier on the wire"
  [ testCase "An assessed dossier has exactly these fields, in this order" $ do
      docs <- wholeCoil "D"
      let outcome = assessDocuments docs
      dossier <- written outcome
      sort (keysOf dossier) @?= sort
        [ "dossier", "algebra", "outcome", "standard", "receipt", "subject", "collector"
        , "classification", "eligibility", "probes", "rules", "axes", "requirements", "inventory" ]
      BS.isPrefixOf "{\"dossier\":\"assay-dossier/v1\",\"algebra\":\"assay-algebra/v1\",\"outcome\":\"assessed\",\"standard\":{\"sha256\":\""
                    (LazyBytes.toStrict (WireDossier.encode outcome)) @?= True

  , testCase "Coil D: what was established, and what was not" $ do
      dossier <- written . assessDocuments =<< wholeCoil "D"
      dossier .> "subject"        @?= J.String "coil-D"
      dossier .> "collector"      @?= J.String "clerk:equipment-board"
      dossier .> "classification" @?= J.String "eligible"
      dossier .> "eligibility"    @?= J.String "substantive"
      let handling = entry "id" "handling" (dossier .> "probes")
          sheath   = entry "id" "sheath-slip" (dossier .> "probes")
          tensile  = entry "id" "tensile" (dossier .> "probes")
      handling .> "evidence" .> "status" @?= J.String "missing"
      handling .> "evidence" .> "note"   @?= J.String "no report by the deadline"
      handling .> "finding"              @?= J.String "no_admitted_report"
      sheath .> "finding"                @?= J.String "inapplicable"
      sheath .> "observations"           @?= J.Null
      tensile .> "evidence" .> "status"  @?= J.String "admitted"
      tensile .> "evidence" .> "source"  @?= J.String "lab:pull-frame"
      tensile .> "evidence" .> "basis"   @?= J.String "collector_assertion"
      tensile .> "claim"                 @?= J.String "satisfied"
      tensile .> "observations" .> "breaking.kn" @?= J.Number 33
      entry "id" "sheath-creep" (dossier .> "rules") .> "outcome" @?= J.String "vacuous"
      entry "id" "stiff" (dossier .> "rules") .> "outcome"        @?= J.String "not_evaluated"
      entry "id" "stiff" (dossier .> "rules") .> "reason"         @?= J.String "no_admitted_report"
      entry "probe" "sheath-slip" (dossier .> "requirements") .> "by" @?= J.String "inapplicability"
      entry "probe" "tensile" (dossier .> "requirements") .> "by"     @?= J.String "finding"
      entry "probe" "handling" (dossier .> "requirements")            @?= J.Null
      entry "id" "strength" (dossier .> "axes") .> "value"            @?= J.Number 33

  , testCase "Coil G: an escalation names what is still open" $ do
      dossier <- written . assessDocuments =<< wholeCoil "G"
      dossier .> "classification" @?= J.String "escalate"
      dossier .> "eligibility"    @?= J.Null
      let tensile     = entry "id" "tensile" (dossier .> "probes")
          requirement = entry "probe" "tensile" (dossier .> "requirements")
          strength    = entry "id" "strength" (dossier .> "axes")
      tensile .> "finding"      @?= J.String "inconclusive"
      tensile .> "observations" @?= J.Null
      requirement .> "status"   @?= J.String "undischarged"
      fmap (.> "reason") (toListOf (requirement .> "reasons")) @?= [J.String "inconclusive"]
      strength .> "result"      @?= J.String "incomplete"
      strength .> "reason"      @?= J.String "inconclusive"
      strength .> "value"       @?= J.Null

  , testCase "An inapplicable axis and an incomplete one are written differently" $ do
      docsD <- wholeCoil "D"
      docsE <- wholeCoil "E"
      let withRevision :: Documents -> Documents
          withRevision docs = Documents { subject = docs.subject, standard = revisedStandard docs.standard, receipt = docs.receipt, reports = docs.reports }
      dossierD <- written (assessDocuments (withRevision docsD))
      dossierE <- written (assessDocuments (withRevision docsE))
      entry "id" "slip" (dossierD .> "axes") .> "result" @?= J.String "inapplicable"
      entry "id" "slip" (dossierD .> "axes") .> "reason" @?= J.Null
      entry "id" "slip" (dossierE .> "axes") .> "result" @?= J.String "incomplete"
      entry "id" "slip" (dossierE .> "axes") .> "reason" @?= J.String "no_admitted_report"

  , testCase "Vacuous eligibility is written as such" $ do
      let outcome = assessDocuments Documents
            { subject = SubjectId "s", standard = "{\"standard\":\"assay-standard/v1\",\"probes\":[{\"id\":\"notes\",\"requirement\":\"not_required\",\"source\":\"any\"}]}"
            , receipt = emptyReceipt, reports = [] }
      dossier <- written outcome
      dossier .> "classification" @?= J.String "eligible"
      dossier .> "eligibility"    @?= J.String "vacuous"
      summary outcome @?= "s: eligible (vacuously: nothing required was established)"

  , testCase "What was refused, set aside or never arrived is in the inventory" $ do
      docs <- coilDocuments "A" ["weighing", "inspection", "handling", "sheath-slip"]
      original <- BS.readFile (coilFile "A" "tensile")
      let altered = replaceText "34" "35" original
          stray   = "not a report at all"
      dossier <- written (assessDocuments Documents
                   { subject = docs.subject, standard = docs.standard, receipt = docs.receipt, reports = altered : stray : docs.reports })
      let inventory = dossier .> "inventory"
      entry "sha256" (digestHex (digestOf altered)) (inventory .> "extraneous") .> "reason" @?= J.String "unvouched"
      entry "sha256" (digestHex (digestOf stray)) (inventory .> "extraneous") .> "reason"   @?= J.String "unvouched"
      entry "probe" "tensile" (inventory .> "unreceived") .> "sha256" @?= J.String (digestHex (digestOf original))
      length (toListOf (inventory .> "unreceived")) @?= 1
      entry "id" "tensile" (dossier .> "probes") .> "evidence" .> "status" @?= J.String "missing"

  , testCase "No assessment: the dossier gives the obstacles and no classification" $ do
      docs <- wholeCoil "A"
      let refused = "{\"standard\":\"assay-standard/v1\",\"probes\":[{\"id\":\"notes\",\"requirement\":\"not_required\",\"source\":\"any\"}],\"rules\":[{\"id\":\"veto\",\"probe\":\"notes\",\"role\":\"terminal\",\"when\":{\"claim\":\"violated\"}}]}"
          outcome = assessDocuments Documents { subject = docs.subject, standard = refused, receipt = docs.receipt, reports = docs.reports }
      dossier <- written outcome
      sort (keysOf dossier) @?= sort ["dossier", "algebra", "outcome", "subject", "standard", "receipt", "obstacles"]
      dossier .> "outcome" @?= J.String "not_assessed"
      dossier .> "subject" @?= J.String "coil-A"
      dossier .> "standard" .> "sha256" @?= J.String (digestHex (digestOf refused))
      let obstacle = entry "obstacle" "standard_refused" (dossier .> "obstacles")
          problem  = entry "problem" "terminal_rule_on_unrequired_probe" (obstacle .> "problems")
      problem .> "rule"  @?= J.String "veto"
      problem .> "probe" @?= J.String "notes"

  , testCase "A receipt for another subject is named as the obstacle" $ do
      docs <- wholeCoil "A"
      dossier <- written (assessDocuments Documents
        { subject = SubjectId "coil-B", standard = docs.standard, receipt = docs.receipt, reports = docs.reports })
      dossier .> "subject"        @?= J.String "coil-B"
      dossier .> "classification" @?= J.Null
      let obstacle = entry "obstacle" "receipt_for_another_subject" (dossier .> "obstacles")
      obstacle .> "asked_for" @?= J.String "coil-B"
      obstacle .> "receipt"   @?= J.String "coil-A"

  , testCase "The same documents give the same bytes, in whatever order the reports come" $ do
      docs <- wholeCoil "G"
      let reversed = Documents { subject = docs.subject, standard = docs.standard, receipt = docs.receipt, reports = reverse docs.reports }
      WireDossier.encode (assessDocuments reversed) @?= WireDossier.encode (assessDocuments docs)
  ]
  where
    toListOf :: J.Value -> [J.Value]
    toListOf (J.Array items) = toList items
    toListOf _               = []

-- The command line ------------------------------------------------------------------------

commandLine :: TestTree
commandLine = testGroup "The command line"
  [ testCase "assess takes a subject, a standard, a receipt, and reports" $
      parseArguments ["assess", "--subject", "abc123", "--standard", "s.json", "--receipt", "r.json", "a.json", "b.json"]
        @?= Right (Assess AssessOptions
              { subject = "abc123", standard = "s.json", receipt = "r.json", output = Nothing, reports = ["a.json", "b.json"] })

  , testCase "Options and reports may come in any order, and -- ends the options" $
      parseArguments ["assess", "a.json", "-o", "out.json", "--receipt", "r.json", "--standard", "s.json", "--subject", "abc123", "--", "-odd.json"]
        @?= Right (Assess AssessOptions
              { subject = "abc123", standard = "s.json", receipt = "r.json", output = Just "out.json", reports = ["a.json", "-odd.json"] })

  , testCase "A wrong invocation is refused" $ do
      let wrong =
            [ []
            , ["assess"]
            , ["assess", "--subject", "abc123", "--standard", "s.json"]
            , ["assess", "--subject", "abc123", "--receipt", "r.json"]
            , ["assess", "--standard", "s.json", "--receipt", "r.json"]
            , ["assess", "--subject", "", "--standard", "s.json", "--receipt", "r.json"]
            , ["assess", "--subject", "abc123", "--subject", "def456", "--standard", "s.json", "--receipt", "r.json"]
            , ["assess", "--subject", "abc123", "--standard", "s.json", "--receipt"]
            , ["assess", "--subject", "abc123", "--standard", "s.json", "--standard", "t.json", "--receipt", "r.json"]
            , ["assess", "--subject", "abc123", "--standard", "s.json", "--receipt", "r.json", "--fresh"]
            , ["evaluate", "capsule"]
            , ["example", "extra"]
            ]
      filter (isRight . parseArguments) wrong @?= []

  , testCase "example and help" $ do
      -- parseArguments ["example"] @?= Right Example
      map parseArguments [["help"], ["--help"], ["-h"]] @?= replicate 3 (Right Help)

  , testCase "version names each program and every kind of document it reads or writes" $ do
      map parseArguments [["version"], ["--version"]] @?= replicate 2 (Right Version)
      map Warden.parseArguments [["version"], ["--version"]] @?= replicate 2 (Right Warden.Version)
      map (take 1 . words) [versionText, Warden.versionText] @?= [["assay"], ["warden"]]
      -- The same package, so the same version.
      map (take 1 . drop 1 . words) [versionText] @?= map (take 1 . drop 1 . words) [Warden.versionText]
      filter (not . (`Text.isInfixOf` Text.pack versionText))
        [ algebraVersion, WireStandard.version, WireReport.version, WireReceipt.version
        , WireDossier.version, WireSelection.version, WireExplanation.version ]
        @?= []
      filter (not . (`Text.isInfixOf` Text.pack Warden.versionText))
        [ WirePolicy.version, WireDossier.version, WireDecision.version, WireBrief.version ]
        @?= []
      take 1 (words Bot.versionText) @?= ["assaybot"]
      take 1 (drop 1 (words Bot.versionText)) @?= take 1 (drop 1 (words versionText))
      filter (not . (`Text.isInfixOf` Text.pack Bot.versionText))
        [ WireContinuation.version, WirePolicy.version, WireDossier.version, WireSignal.version ]
        @?= []

  , testCase "assaybot signal takes what warden decide takes, a continuation policy, and the comments" $ do
      let asked = ["signal", "--continuation", "c.json", "--policy", "p.json", "--subject", "abc123"]
          options = Bot.Options
            { continuation = "c.json", policy = "p.json", subject = "abc123", against = Nothing
            , comments = Nothing, output = Nothing, dossiers = ["a.json"] }
      Bot.parseArguments (asked ++ ["a.json"]) @?= Right (Bot.GiveSignal options)
      Bot.parseArguments (["signal", "a.json", "-o", "out.json", "--comments", "k.json", "--against", "def456"] ++ drop 1 asked ++ ["--", "-odd.json"])
        @?= Right (Bot.GiveSignal Bot.Options
              { continuation = "c.json", policy = "p.json", subject = "abc123", against = Just "def456"
              , comments = Just "k.json", output = Just "out.json", dossiers = ["a.json", "-odd.json"] })
      map Bot.parseArguments [["version"], ["--version"], ["help"], ["-h"]]
        @?= [Right Bot.Version, Right Bot.Version, Right Bot.Help, Right Bot.Help]
      let wrong =
            [ []
            , ["signal"]
            , asked
            , ["signal", "--policy", "p.json", "--subject", "abc123", "a.json"]
            , ["signal", "--continuation", "c.json", "--subject", "abc123", "a.json"]
            , ["signal", "--continuation", "c.json", "--policy", "p.json", "a.json"]
            , asked ++ ["--subject", "def456", "a.json"]
            , asked ++ ["--against", "abc123", "a.json"]
            , asked ++ ["a.json", "--comments"]
            , asked ++ ["a.json", "--approve"]
            , ["signal", "--continuation", "c.json", "--policy", "p.json", "--subject", "", "a.json"]
            , ["decide", "--policy", "p.json", "--subject", "abc123", "a.json"]
            ]
      filter (isRight . Bot.parseArguments) wrong @?= []

  , testCase "Documents are read as they are on disk" $ do
      let options = AssessOptions
            { subject = "coil-E", standard = standardFile, receipt = receiptFile "E", output = Nothing
            , reports = [coilFile "E" "weighing", coilFile "E" "inspection"] }
      docs     <- either assertFailure pure =<< readDocuments options
      expected <- wholeCoil "E"
      docs.subject  @?= SubjectId "coil-E"
      docs.standard @?= expected.standard
      docs.receipt  @?= expected.receipt
      docs.reports  @?= expected.reports
      summary (assessDocuments docs) @?= "coil-E: reject"

  , testCase "A file that cannot be read stops the run before any assessment" $ do
      let options = AssessOptions
            { subject = "coil-E", standard = standardFile, receipt = receiptFile "E", output = Nothing
            , reports = [coilFile "E" "weighing", "fixtures/by-hand/no-such-report.json"] }
      result <- readDocuments options
      either (const True) (const False) result @?= True
  ]

-- The collector's receipt tool ------------------------------------------------------------

-- Who answers for each bench of the worked example (table P1).
benchSource :: String -> Maybe Text
benchSource bench = lookup bench
  [ ("inspection", "inspector:stores"), ("weighing", "bench:balance"), ("sheath-slip", "bench:slip-rig")
  , ("tensile", "lab:pull-frame"), ("handling", "panel:riggers") ]

-- A coil's reports as its collector gathered them, bench by bench.
gatheredCoil :: String -> [String] -> IO [Gathered]
gatheredCoil coil = mapM $ \bench -> do
  bytes <- BS.readFile (coilFile coil bench)
  pure Gathered { probe = Text.pack bench, bytes = bytes, source = benchSource bench }

genGathered :: Gen Gathered
genGathered = do
  name   <- elements ["a", "b", "c", "d", "e"]
  probe  <- elements ["p", "q"]
  source <- elements [Nothing, Just "lab", Just "bench"]
  -- The probe and source are decided by the bytes, so no report is listed
  -- in two ways.
  pure Gathered { probe = probe, bytes = encodeUtf8 (name <> probe <> maybe "" id source), source = source }

collectorTool :: TestTree
collectorTool = testGroup "The collector's receipt tool"
  [ testCase "A receipt made for coil D says what the one on disk says" $ do
      gathered      <- gatheredCoil "D" ["weighing", "inspection", "sheath-slip", "tensile"]
      onDiskReceipt <- BS.readFile (receiptFile "D")
      let created = Collector.create "clerk:equipment-board" "coil-D"
                      [("handling", "no report by the deadline")] gathered
      (created >>= interpretReceipt) @?= (WireReceipt.decode onDiskReceipt >>= interpretReceipt)

  , testCase "Assessing with a receipt made here gives the dossier the fixture receipt gives" $ do
      docs     <- wholeCoil "A"
      gathered <- gatheredCoil "A" ["weighing", "inspection", "handling", "sheath-slip", "tensile"]
      receipt  <- either (assertFailure . Text.unpack) pure
                    (Collector.create "clerk:equipment-board" "coil-A" [] gathered)
      made  <- assessed (assessDocuments Documents
                 { subject = docs.subject, standard = docs.standard
                 , receipt = LazyBytes.toStrict (WireReceipt.encode receipt), reports = docs.reports })
      given <- assessed (assessDocuments docs)
      made.assessment @?= given.assessment
      made.evidence   @?= given.evidence
      made.assessment.classification @?= Eligible Substantively

  , testCase "A report that will not decode, bound by the collector, is refused under its probe" $ do
      docs     <- coilDocuments "A" ["weighing", "inspection", "handling", "sheath-slip"]
      gathered <- gatheredCoil "A" ["weighing", "inspection", "handling", "sheath-slip"]
      let garbled = "{\"report\":\"assay-report/v1\",\"probe\":\"handling\",\"subject\":\"coil-A\",\"claim\":\"satisf"
          bound   = Gathered { probe = "tensile", bytes = garbled, source = Just "lab:pull-frame" }
      receipt <- either (assertFailure . Text.unpack) pure
                   (Collector.create "clerk:equipment-board" "coil-A" [] (bound : gathered))
      dossier <- assessed (assessDocuments Documents
                   { subject = docs.subject, standard = docs.standard
                   , receipt = LazyBytes.toStrict (WireReceipt.encode receipt), reports = garbled : docs.reports })
      dossier.assessment.classification @?= Escalate
      map fst dossier.evidence.refusals @?= ["tensile"]
      dossier.evidence.extraneous @?= []
      -- Nothing was salvaged from what the fragment says: handling is untouched.
      Map.lookup "handling" dossier.evidence.slots @?= Map.lookup "handling" coilA

  , testCase "A report is bytes to be hashed: what it says does not matter, or whether it is a report" $ do
      let bytes = "claims to be for another probe and subject, from the best laboratory in the world"
      fmap (.reports) (Collector.create "ci" "abc123" [] [Gathered { probe = "tensile", bytes = bytes, source = Nothing }])
        @?= Right [WireReceipt.Entry { sha256 = digestHex (digestOf bytes), probe = "tensile", source = Nothing }]
      fmap (.reports) (Collector.create "ci" "abc123" [] [Gathered { probe = "tensile", bytes = bytes, source = Just "lab" }])
        @?= Right [WireReceipt.Entry { sha256 = digestHex (digestOf bytes), probe = "tensile"
                                     , source = Just WireReceipt.Source { name = "lab", basis = "collector_assertion" } }]

  , testCase "Nothing is defaulted, and nothing ambiguous is written" $ do
      let gathering probe source = Gathered { probe = probe, bytes = "x", source = source }
          one = [gathering "p" (Just "lab")]
          refused =
            [ Collector.create "" "s" [] one
            , Collector.create "ci" " " [] one
            , Collector.create "ci" "s" [] [gathering "" (Just "lab")]
            , Collector.create "ci" "s" [] [gathering "p" (Just "")]
            , Collector.create "ci" "s" [] [gathering "p" (Just "lab"), gathering "p" (Just "bench")]
            , Collector.create "ci" "s" [] [gathering "p" (Just "lab"), gathering "p" Nothing]
            , Collector.create "ci" "s" [] [gathering "p" (Just "lab"), gathering "q" (Just "lab")]
            , Collector.create "ci" "s" [("tensile", "late"), ("tensile", "lost")] one
            , Collector.create "ci" "s" [("", "late")] one
            ]
      map isLeft refused @?= map (const True) refused
      fmap (length . (.reports)) (Collector.create "ci" "s" [] (one ++ one)) @?= Right 1

  , testProperty "A receipt reads back as it was written" $
      forAll (listOf genGathered) $ \gathered ->
        case Collector.create "ci" "abc123" [("tensile", "late")] gathered of
          Left problem  -> counterexample (Text.unpack problem) False
          Right receipt -> WireReceipt.decode (LazyBytes.toStrict (WireReceipt.encode receipt)) === Right receipt

  , testProperty "The same collection gives the same receipt, however it is listed" $
      forAll (listOf genGathered) $ \gathered ->
        forAll (shuffle gathered) $ \shuffled ->
          Collector.create "ci" "abc123" [] shuffled === Collector.create "ci" "abc123" [] gathered

  , testCase "receipt create takes everything from whoever runs it" $
      parseArguments
        [ "receipt", "create", "--collector", "ci", "--subject", "abc123"
        , "--from", "security-workflow", "security-review=security.json", "unit-tests=out/tests=1.json"
        , "--note", "complexity=job skipped: no=sources", "-o", "receipt.json" ]
        @?= Right (ReceiptCreate ReceiptOptions
              { collector = "ci", subject = "abc123"
              , gathered = [ ("security-review", "security.json", Just "security-workflow")
                           , ("unit-tests", "out/tests=1.json", Nothing) ]
              , notes = [("complexity", "job skipped: no=sources")]
              , output = Just "receipt.json" })

  , testCase "A wrong receipt invocation is refused" $ do
      let wrong =
            [ ["receipt"]
            , ["receipt", "sign"]
            , ["receipt", "create"]
            , ["receipt", "create", "--collector", "ci", "p=a.json"]
            , ["receipt", "create", "--subject", "s", "p=a.json"]
            , ["receipt", "create", "--collector", "ci", "--subject", "s", "a.json"]
            , ["receipt", "create", "--collector", "ci", "--subject", "s", "=a.json"]
            , ["receipt", "create", "--collector", "ci", "--subject", "s", "p="]
            , ["receipt", "create", "--collector", "ci", "--subject", "s", "--from", "lab"]
            , ["receipt", "create", "--collector", "ci", "--subject", "s", "--from", "lab", "a.json"]
            , ["receipt", "create", "--collector", "ci", "--subject", "s", "--from", "lab", "--note"]
            , ["receipt", "create", "--collector", "ci", "--subject", "s", "--note", "no remark"]
            , ["receipt", "create", "--collector", "ci", "--subject", "s", "--note", "=remark"]
            , ["receipt", "create", "--collector", "ci", "--collector", "ci2", "--subject", "s"]
            , ["receipt", "create", "--collector", "ci", "--subject", "s", "--standard", "s.json"]
            ]
      filter (isRight . parseArguments) wrong @?= []
  ]

-- Reading a dossier back -------------------------------------------------------------------

-- A dossier's bytes.
dossierBytes :: Outcome -> ByteString
dossierBytes = LazyBytes.toStrict . WireDossier.encode

coilDossier :: String -> IO ByteString
coilDossier coil = dossierBytes . assessDocuments <$> wholeCoil coil

readingDossiers :: TestTree
readingDossiers = testGroup "Reading a dossier back"
  [ testProperty "What is read back from a written dossier is what the assessment established" $
      forAll genCase $ \(plan, slots) ->
        let dossier = Dossier
              { algebra = algebraVersion, standard = named "standard", receipt = named "receipt"
              , subject = abc, collector = CollectorRef "ci"
              , evidence = Reconciled
                  { slots = Map.fromList [ (probe.id, Map.findWithDefault nothingSubmitted probe.id slots) | probe <- plan.probes ]
                  , admitted = Map.empty, answered = Map.empty, refusals = [], extraneous = [], unreceived = [] }
              , assessment = assess plan slots }
        in case WireDossier.decode (dossierBytes (Assessed dossier)) of
             Right (WireDossier.CarriesAssessment record) -> conjoin
               [ record.candidate  === candidateOf dossier
               , record.assessment === dossier.assessment
               , record.receipt    === dossier.receipt
               , record.collector  === dossier.collector ]
             other -> counterexample (show other) False

  , testCase "The worked example on disk reads back whole: assessment, reports and who answered" $
      mapM_ (\(coil, _) -> do
        dossier <- assessed . assessDocuments =<< wholeCoil coil
        case WireDossier.decode (dossierBytes (Assessed dossier)) of
          Right (WireDossier.CarriesAssessment record) -> do
            record.assessment @?= dossier.assessment
            record.admitted   @?= dossier.evidence.admitted
            record.answered   @?= dossier.evidence.answered
            record.refusals   @?= dossier.evidence.refusals
            record.extraneous @?= dossier.evidence.extraneous
            record.unreceived @?= dossier.evidence.unreceived
          other -> assertFailure (show other)) onDisk

  , testCase "A dossier recording that no assessment was made carries none" $ do
      docs <- wholeCoil "A"
      let outcome = assessDocuments Documents
            { subject = SubjectId "coil-B", standard = docs.standard, receipt = docs.receipt, reports = docs.reports }
      WireDossier.decode (dossierBytes outcome) @?= Right WireDossier.CarriesNoAssessment

  , testCase "A dossier is read strictly in everything selection relies on" $ do
      eligible <- coilDossier "A"
      let altered =
            [ replaceText "assay-dossier/v1" "assay-dossier/v2" eligible
            , replaceText "\"outcome\":\"assessed\"" "\"outcome\":\"approved\"" eligible
            , replaceText "\"classification\":\"eligible\"" "\"classification\":\"accept\"" eligible
            , replaceText ",\"eligibility\":\"substantive\"" "" eligible
            , replaceText "\"classification\":\"eligible\"" "\"classification\":\"reject\"" eligible
            , replaceText "\"result\":\"measured\",\"value\":34" "\"result\":\"measured\"" eligible
            , replaceText "\"result\":\"measured\",\"value\":34" "\"result\":\"inapplicable\",\"value\":34" eligible
            , replaceText "\"direction\":\"maximize\"" "\"direction\":\"up\"" eligible
            , replaceText "\"subject\":\"coil-A\"," "" eligible
            , replaceText "\"subject\":\"coil-A\"," "\"subject\":\"coil-A\",\"score\":9," eligible
            , replaceText "\"id\":\"mass\"" "\"id\":\"strength\"" eligible
            , replaceText "\"rules\":[" "\"rules\":{},\"x\":[" eligible
            -- And in everything a later reader relies on.
            , replaceText "\"outcome\":\"fired\"" "\"outcome\":\"tripped\"" eligible
            , replaceText "\"outcome\":\"fired\"" "\"outcome\":\"fired\",\"reason\":\"inconclusive\"" eligible
            , replaceText "\"role\":\"advisory\"" "\"role\":\"optional\"" eligible
            , replaceText "\"by\":\"finding\"" "\"by\":\"decree\"" eligible
            , replaceText "\"finding\":\"applicable\",\"claim\":\"satisfied\"" "\"finding\":\"applicable\"" eligible
            , replaceText "\"finding\":\"applicable\"" "\"finding\":\"no_admitted_report\"" eligible
            , replaceText "\"status\":\"admitted\"" "\"status\":\"accepted\"" eligible
            , replaceText ",\"basis\":\"collector_assertion\"" "" eligible
            , replaceText "\"refused\":[]" "\"refused\":[{}]" eligible
            ]
      isRight (WireDossier.decode eligible) @?= True
      filter (isRight . WireDossier.decode) altered @?= []
      -- Every alteration really did change the bytes.
      filter (== eligible) altered @?= []
  ]

-- Selection --------------------------------------------------------------------------------

-- The notes on a coil's receipt on disk.
coilNotes :: String -> IO [(Text, Text)]
coilNotes coil = do
  bytes <- BS.readFile (receiptFile coil)
  either (assertFailure . Text.unpack) (pure . Map.toList . (.notes)) (WireReceipt.decode bytes)

-- A coil assessed again with its standard and reports altered, under a
-- receipt made for the altered reports. The whole pipeline, from bytes.
variantDossier :: (ByteString -> ByteString) -> (String -> ByteString -> ByteString) -> String -> IO ByteString
variantDossier reviseStandard reviseReport coil = do
  benches  <- maybe (assertFailure "no such coil") pure (lookup coil onDisk)
  standard <- reviseStandard <$> BS.readFile standardFile
  reports  <- mapM (\bench -> reviseReport bench <$> BS.readFile (coilFile coil bench)) benches
  notes    <- coilNotes coil
  let subject  = Text.pack ("coil-" ++ coil)
      gathered = [ Gathered { probe = Text.pack bench, bytes = bytes, source = benchSource bench }
                 | (bench, bytes) <- zip benches reports ]
  receipt <- either (assertFailure . Text.unpack) pure
               (Collector.create "clerk:equipment-board" subject notes gathered)
  pure $ dossierBytes $ assessDocuments Documents
    { subject = SubjectId subject, standard = standard
    , receipt = LazyBytes.toStrict (WireReceipt.encode receipt), reports = reports }

-- Coil G with the pull frame's test repeated and a strength established.
retestG :: Text -> IO ByteString
retestG breaking = variantDossier (\standard -> standard) revise "G"
  where
    revise "tensile" = replaceText "inconclusive" "satisfied" . replaceText "19" breaking
    revise _         = \report -> report

-- Any coil under the standard with a third axis (by-hand.md section 12).
revised :: String -> IO ByteString
revised = variantDossier revisedStandard (\_ report -> report)

-- Any coil under a standard with an axis on the handling panel, which is
-- not required.
withGradeAxis :: String -> IO ByteString
withGradeAxis = variantDossier
  (replaceText "\"axes\": ["
     "\"axes\": [ { \"id\": \"grade\", \"probe\": \"handling\", \"observation\": \"handling.grade\", \"direction\": \"maximize\", \"unit\": \"grade\" },")
  (\_ report -> report)

theGroup :: Selection -> IO Group
theGroup made =
  case made.groups of
    [one] -> pure one
    other -> assertFailure ("expected one group, found " ++ show (length other))

coilsOf :: [Member] -> [Text]
coilsOf members = [ subject | member <- members, SubjectId subject <- [member.subject] ]

subjectNames :: [SubjectId] -> [Text]
subjectNames subjects = [ subject | SubjectId subject <- subjects ]

-- Each partition: the axes that apply, the front, and who dominates whom.
shapeOf :: Group -> [([Text], [Text], [(Text, [Text])])]
shapeOf found =
  [ (partition.axes, subjectNames partition.front, [ (subject, subjectNames (NE.toList by)) | (SubjectId subject, by) <- partition.dominated ])
  | partition <- found.partitions ]

selection :: TestTree
selection = testGroup "Selection (by-hand.md sections 11 and 12)"
  [ testCase "The seven coils: a trade-off between A and B, and G still open" $ do
      made  <- selectDossiers <$> mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]
      found <- theGroup made
      made.unusable         @?= []
      found.divided         @?= []
      coilsOf found.eligible   @?= ["coil-A", "coil-B", "coil-C", "coil-D"]
      coilsOf found.rejected   @?= ["coil-E", "coil-F"]
      coilsOf found.unresolved @?= ["coil-G"]
      -- A dominates C only because 76 and 76.0 are the same number.
      shapeOf found @?=
        [ (["mass", "strength"], ["coil-A", "coil-B"], [("coil-C", ["coil-A"]), ("coil-D", ["coil-A"])]) ]
      found.structure      @?= ParetoTradeoff
      found.recommendation @?= AdjudicateEvidence
      found.causes         @?= [UnresolvedEvidence]
      made.recommendation  @?= AdjudicateEvidence
      map (.id) found.axes @?= ["mass", "strength"]

  , testCase "G retested: three readings, three different fronts" $ do
      others <- mapM coilDossier ["A", "B", "C", "D", "E", "F"]
      at29 <- theGroup . selectDossiers . (: others) =<< retestG "29"
      at26 <- theGroup . selectDossiers . (: others) =<< retestG "26"
      at22 <- theGroup . selectDossiers . (: others) =<< retestG "22"
      -- Stronger and lighter than B.
      shapeOf at29 @?=
        [ (["mass", "strength"], ["coil-A", "coil-G"], [("coil-B", ["coil-G"]), ("coil-C", ["coil-A"]), ("coil-D", ["coil-A"])]) ]
      -- Weaker than B but lighter.
      shapeOf at26 @?=
        [ (["mass", "strength"], ["coil-A", "coil-B", "coil-G"], [("coil-C", ["coil-A"]), ("coil-D", ["coil-A"])]) ]
      -- Too weak: rejected.
      coilsOf at22.rejected @?= ["coil-E", "coil-F", "coil-G"]
      shapeOf at22 @?=
        [ (["mass", "strength"], ["coil-A", "coil-B"], [("coil-C", ["coil-A"]), ("coil-D", ["coil-A"])]) ]
      map (.recommendation) [at29, at26, at22] @?= replicate 3 AdjudicatePreference
      map (.causes) [at29, at26, at22]         @?= [[], [], []]

  , testCase "Both of G's dossiers: the later one is not preferred" $ do
      seven  <- mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]
      retest <- retestG "29"
      found  <- theGroup (selectDossiers (retest : seven))
      map (\subject -> (subject.subject, NE.length subject.dossiers)) found.divided
        @?= [(SubjectId "coil-G", 2)]
      -- G is in no bucket.
      coilsOf (found.eligible ++ found.rejected ++ found.unresolved)
        @?= ["coil-A", "coil-B", "coil-C", "coil-D", "coil-E", "coil-F"]
      found.recommendation @?= AdjudicateInstability
      found.structure      @?= ParetoTradeoff
      found.causes         @?= [ReplicateInstability]

  , testCase "Without B and G, nothing else dominates A" $ do
      found <- theGroup . selectDossiers =<< mapM coilDossier ["A", "C", "D", "E", "F"]
      shapeOf found @?= [ (["mass", "strength"], ["coil-A"], [("coil-C", ["coil-A"]), ("coil-D", ["coil-A"])]) ]
      found.structure      @?= UniqueNondominatedCandidate
      found.recommendation @?= OneNondominated

  , testCase "The revised standard: an axis that does not apply to D splits the cohort" $ do
      withoutG <- theGroup . selectDossiers =<< mapM revised ["A", "B", "C", "D", "E", "F"]
      withG    <- theGroup . selectDossiers =<< mapM revised ["A", "B", "C", "D", "E", "F", "G"]
      shapeOf withoutG @?=
        [ (["mass", "slip", "strength"], ["coil-A", "coil-B"], [("coil-C", ["coil-A"])])
        , (["mass", "strength"], ["coil-D"], []) ]
      withoutG.structure      @?= SplitByApplicability
      withoutG.recommendation @?= AdjudicateApplicability
      withoutG.causes         @?= [ApplicabilityPartitioned]
      -- With G unresolved, evidence comes first and the split is a second cause.
      withG.recommendation    @?= AdjudicateEvidence
      withG.causes            @?= [UnresolvedEvidence, ApplicabilityPartitioned]
      withG.structure         @?= SplitByApplicability

  , testCase "Dossiers under two standards are described apart and never compared" $ do
      first  <- mapM coilDossier ["A", "B"]
      second <- mapM revised ["A", "B"]
      let made = selectDossiers (first ++ second)
      length made.groups  @?= 2
      made.recommendation @?= Heterogeneous
      made.causes         @?= [MixedQuestions]
      -- A appears in both, and that is not a replicate: the questions differ.
      concatMap (.divided) made.groups @?= []
      map (NE.length . (.dossiers)) (concatMap (.eligible) made.groups) @?= [1, 1, 1, 1]
      map (.recommendation) made.groups   @?= [AdjudicatePreference, AdjudicatePreference]
      -- The same holds when the two standards declare the same axes and
      -- differ only in a threshold.
      stricter <- mapM (variantDossier (replaceText "\"value\": 24" "\"value\": 25") (\_ report -> report)) ["A", "B"]
      let mixed = selectDossiers (first ++ stricter)
      length mixed.groups  @?= 2
      mixed.recommendation @?= Heterogeneous
      map (map (.id) . (.axes)) mixed.groups @?= [["mass", "strength"], ["mass", "strength"]]

  , testCase "Two rejections of one subject agree, however far the evidence went" $ do
      seven <- mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]
      -- Coil E again, with the pull frame consulted this time. Still rejected.
      strength <- replaceText "coil-A" "coil-E" <$> BS.readFile (coilFile "A" "tensile")
      docs     <- wholeCoil "E"
      gathered <- gatheredCoil "E" ["weighing", "inspection"]
      receipt  <- either (assertFailure . Text.unpack) pure
                    (Collector.create "clerk:equipment-board" "coil-E" []
                       (Gathered { probe = "tensile", bytes = strength, source = benchSource "tensile" } : gathered))
      let again = dossierBytes $ assessDocuments Documents
            { subject = docs.subject, standard = docs.standard
            , receipt = LazyBytes.toStrict (WireReceipt.encode receipt), reports = strength : docs.reports }
      once  <- theGroup (selectDossiers seven)
      twice <- theGroup (selectDossiers (again : seven))
      twice.divided            @?= []
      coilsOf twice.rejected   @?= ["coil-E", "coil-F"]
      -- Both dossiers stay on record: they are different records that
      -- selection cannot tell apart.
      map (NE.length . (.dossiers)) twice.rejected @?= [2, 1]
      map (NE.length . (.dossiers)) once.rejected  @?= [1, 1]
      twice.recommendation     @?= once.recommendation
      twice.structure          @?= once.structure
      twice.partitions         @?= once.partitions

  , testCase "One contribution: the selection says what one dossier supports" $ do
      eligible   <- theGroup . selectDossiers . (: []) =<< coilDossier "A"
      rejected   <- theGroup . selectDossiers . (: []) =<< coilDossier "E"
      unresolved <- theGroup . selectDossiers . (: []) =<< coilDossier "G"
      map (.structure) [eligible, rejected, unresolved]
        @?= [SingleViableCandidate, NoViableCandidate, NoCurrentlyViableCandidate]
      map (.recommendation) [eligible, rejected, unresolved]
        @?= [OneViable, NoneViable, AdjudicateEvidence]

  , testCase "An eligible candidate with an axis not established cannot be placed yet" $ do
      -- D is eligible, but the handling panel never reported, so its grade
      -- is not established. That is missing evidence, not a different question.
      cohort <- theGroup . selectDossiers =<< mapM withGradeAxis ["A", "B", "D"]
      coilsOf cohort.eligible @?= ["coil-A", "coil-B", "coil-D"]
      map (\candidate -> (candidate.subject, NE.toList candidate.missing)) cohort.unplaced
        @?= [(SubjectId "coil-D", [("grade", "no_admitted_report")])]
      shapeOf cohort @?= [ (["grade", "mass", "strength"], ["coil-A", "coil-B"], []) ]
      cohort.recommendation @?= AdjudicateEvidence
      cohort.causes         @?= [IncompleteMeasurement]
      -- Alone, there is nothing to compare it with, and nothing is owed.
      alone <- theGroup . selectDossiers . (: []) =<< withGradeAxis "D"
      alone.unplaced       @?= []
      alone.recommendation @?= OneViable

  , testCase "A dossier that cannot be used is set aside, and the request is incomplete" $ do
      seven   <- mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]
      docs    <- wholeCoil "A"
      let garbage     = "not a dossier"
          notAssessed = dossierBytes $ assessDocuments Documents
            { subject = SubjectId "coil-Z", standard = docs.standard, receipt = docs.receipt, reports = docs.reports }
          made = selectDossiers (garbage : notAssessed : seven)
      map fst made.unusable @?= sort [digestOf garbage, digestOf notAssessed]
      lookup (digestOf notAssessed) made.unusable @?= Just DossierNotAssessed
      made.recommendation @?= AdjudicateInputs
      made.causes         @?= [InputsIncomplete, UnresolvedEvidence]
      -- The usable ones are still described.
      found <- theGroup made
      found.structure @?= ParetoTradeoff

  , testCase "Copies and order change nothing, down to the bytes" $ do
      seven <- mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]
      let made = selectDossiers seven
      selectDossiers (reverse seven ++ take 3 seven) @?= made
      WireSelection.encode (selectDossiers (reverse seven)) @?= WireSelection.encode made

  , testCase "With no dossiers there is nothing to select from, which is not a finding" $ do
      (selectDossiers []).recommendation @?= NothingToSelectFrom
      (selectDossiers []).groups         @?= []

  , testCase "The selection on the wire" $ do
      seven   <- mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]
      dossier <- coilDossier "C"
      let bytes = LazyBytes.toStrict (WireSelection.encode (selectDossiers seven))
      written' <- either (assertFailure . Text.unpack) pure (strictValue bytes)
      written' .> "selection"      @?= J.String "assay-selection/v1"
      written' .> "recommendation" @?= J.String "adjudicate_evidence"
      written' .> "causes"         @?= J.toJSON ["unresolved_evidence" :: Text]
      written' .> "unusable"       @?= J.toJSON ([] :: [Text])
      let found     = entry "structure" "pareto_tradeoff" (written' .> "groups")
          partition = entry "structure" "pareto_tradeoff" (found .> "partitions")
          memberC   = entry "subject" "coil-C" (found .> "eligible")
      partition .> "front" @?= J.toJSON ["coil-A", "coil-B" :: Text]
      entry "subject" "coil-C" (partition .> "dominated") .> "by" @?= J.toJSON ["coil-A" :: Text]
      memberC .> "dossiers"    @?= J.toJSON [digestHex (digestOf dossier)]
      memberC .> "eligibility" @?= J.String "substantive"
      entry "subject" "coil-G" (found .> "unresolved") .> "eligibility" @?= J.Null

  , testCase "select takes dossiers, and needs at least one" $ do
      parseArguments ["select", "a.json", "-o", "selection.json", "b.json"]
        @?= Right (Select SelectOptions { output = Just "selection.json", dossiers = ["a.json", "b.json"] })
      filter (isRight . parseArguments)
        [ ["select"], ["select", "-o", "out.json"], ["select", "--subject", "s", "a.json"], ["select", "-o"] ]
        @?= []
      seven <- mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]
      selectionSummary (selectDossiers seven) @?= "selection: adjudicate_evidence (unresolved_evidence)"
  ]

-- Explaining a selection ---------------------------------------------------------------------

-- The one partition of the one group.
thePartition :: Explanation -> IO PartitionExplanation
thePartition explained =
  case concatMap (.partitions) explained.groups of
    [one] -> pure one
    other -> assertFailure ("expected one partition, found " ++ show (length other))

-- Why each front member is not dominated: its rivals, with where it is
-- ahead of each and where it is behind.
rivalsIn :: PartitionExplanation -> [(Text, [(Text, [Text], [Text])])]
rivalsIn explained =
  [ (member, [ (rival, NE.toList other.ahead, NE.toList other.behind) | other <- onFront.rivals, SubjectId rival <- [other.subject] ])
  | onFront <- explained.front, SubjectId member <- [onFront.subject] ]

-- Why each dominated member is dominated: by whom, on which axes
-- strictly, and on which the two are equal.
dominatorsIn :: PartitionExplanation -> [(Text, [(Text, [Text], [Text])])]
dominatorsIn explained =
  [ (member, [ (dominator, NE.toList other.better, other.equal) | other <- NE.toList lost.by, SubjectId dominator <- [other.subject] ])
  | lost <- explained.dominated, SubjectId member <- [lost.subject] ]

explanations :: TestTree
explanations = testGroup "Explaining a selection"
  [ testCase "The seven coils: why A and B are on the front, and why C and D are not" $ do
      seven     <- mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]
      let explained = explainDossiers seven
      partition <- thePartition explained
      explained.selection @?= selectDossiers seven
      -- A is stronger than B and heavier. Nothing else is better than A anywhere.
      -- B is lighter than everything, and weaker than everything.
      rivalsIn partition @?=
        [ ("coil-A", [("coil-B", ["strength"], ["mass"])])
        , ("coil-B", [ ("coil-A", ["mass"], ["strength"]), ("coil-C", ["mass"], ["strength"]), ("coil-D", ["mass"], ["strength"]) ]) ]
      -- C loses on strength alone: its mass, 76.0, equals A's 76.
      dominatorsIn partition @?=
        [ ("coil-C", [("coil-A", ["strength"], ["mass"])])
        , ("coil-D", [("coil-A", ["mass", "strength"], [])]) ]
      partition.indistinguishable @?= []
      -- Each axis does work: without mass A alone is on the front, without
      -- strength B alone.
      map (\effect -> (effect.axis, subjectNames effect.frontWithout, effect.decisive)) partition.effects
        @?= [("mass", ["coil-A"], True), ("strength", ["coil-B"], True)]
      lookup (SubjectId "coil-C") partition.values @?= Just (Map.fromList [("mass", 76), ("strength", 31)])

  , testCase "G retested at 29: B is dominated on both axes" $ do
      others    <- mapM coilDossier ["A", "B", "C", "D", "E", "F"]
      retest    <- retestG "29"
      partition <- thePartition (explainDossiers (retest : others))
      lookup "coil-B" (dominatorsIn partition) @?= Just [("coil-G", ["mass", "strength"], [])]

  , testCase "Two candidates the standard cannot tell apart are said to be so" $ do
      -- Coil C with A's breaking load. Their masses, 76.0 and 76, are equal.
      others    <- mapM coilDossier ["A", "B", "D"]
      twin      <- variantDossier (\standard -> standard)
                     (\bench -> if bench == "tensile" then replaceText "31" "34" else \report -> report) "C"
      let explained = explainDossiers (twin : others)
      partition <- thePartition explained
      map (subjectNames . NE.toList) partition.indistinguishable @?= [["coil-A", "coil-C"]]
      -- Neither dominates the other, so both are on the front, and neither
      -- is the other's rival: neither is better anywhere.
      subjectNames partition.partition.front @?= ["coil-A", "coil-B", "coil-C"]
      map (map (\(rival, _, _) -> rival) . snd) (rivalsIn partition) @?= [["coil-B"], ["coil-A", "coil-C", "coil-D"], ["coil-B"]]
      -- They are still two subjects, each with its own dossier.
      found <- theGroup explained.selection
      coilsOf found.eligible @?= ["coil-A", "coil-B", "coil-C", "coil-D"]

  , testCase "An axis that does no work for this cohort is shown as such" $ do
      -- Without B, nothing is lighter than A, so mass separates nobody.
      partition <- thePartition . explainDossiers =<< mapM coilDossier ["A", "C", "D"]
      map (\effect -> (effect.axis, subjectNames effect.frontWithout, effect.decisive)) partition.effects
        @?= [("mass", ["coil-A"], False), ("strength", ["coil-A", "coil-C"], True)]

  , testCase "The explanation on the wire" $ do
      seven    <- mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]
      let bytes = LazyBytes.toStrict (WireExplanation.encode (explainDossiers seven))
      written' <- either (assertFailure . Text.unpack) pure (strictValue bytes)
      written' .> "explanation"    @?= J.String "assay-explanation/v1"
      written' .> "recommendation" @?= J.String "adjudicate_evidence"
      let partition = entry "structure" "pareto_tradeoff" (entry "structure" "pareto_tradeoff" (written' .> "groups") .> "partitions")
          lostC     = entry "subject" "coil-C" (partition .> "dominated")
          toA       = entry "subject" "coil-A" (lostC .> "by")
      toA .> "better_on" @?= J.toJSON ["strength" :: Text]
      toA .> "equal_on"  @?= J.toJSON ["mass" :: Text]
      entry "subject" "coil-B" (partition .> "members") .> "values" .> "strength" @?= J.Number 27
      entry "axis" "mass" (partition .> "axes_effect") .> "decisive" @?= J.Bool True
      WireExplanation.encode (explainDossiers (reverse seven)) @?= WireExplanation.encode (explainDossiers seven)
      parseArguments ["explain", "a.json"] @?= Right (Explain SelectOptions { output = Nothing, dossiers = ["a.json"] })
      isLeft (parseArguments ["explain"]) @?= True

  , testProperty "An explanation is of the selection, and says nothing else about who stands where" $
      forAll (listOf genInput) $ \inputs ->
        let explained = explain inputs
        in conjoin
             [ explained.selection === select inputs
             , map (.group) explained.groups === (select inputs).groups
             , conjoin [ map (.partition) grouped.partitions === grouped.group.partitions | grouped <- explained.groups ]
             , conjoin [ conjoin [ map (.subject) partition.front === partition.partition.front
                                 , map (\lost -> (lost.subject, NE.map (.subject) lost.by)) partition.dominated
                                     === partition.partition.dominated
                                 , map fst partition.values === partition.partition.members ]
                       | grouped <- explained.groups, partition <- grouped.partitions ] ]

  , testProperty "Every reason given is true of the values" $
      forAll (listOf genInput) $ \inputs ->
        conjoin
          [ conjoin $
              -- A dominator is strictly better where it says, equal where it
              -- says, and those are all the axes.
              [ counterexample (show (lost.subject, other))
                  (all (\name -> sideOf name other.subject lost.subject == GT) (NE.toList other.better)
                   && all (\name -> sideOf name other.subject lost.subject == EQ) other.equal
                   && Set.fromList (NE.toList other.better ++ other.equal) == Set.fromList partition.partition.axes)
              | lost <- partition.dominated, other <- NE.toList lost.by ]
              ++
              -- A rival is better where the member is behind and worse where
              -- it is ahead, and the two do not overlap.
              [ counterexample (show (member.subject, rival))
                  (all (\name -> sideOf name member.subject rival.subject == GT) (NE.toList rival.ahead)
                   && all (\name -> sideOf name member.subject rival.subject == LT) (NE.toList rival.behind))
              | member <- partition.front, rival <- member.rivals ]
          | grouped <- (explain inputs).groups
          , partition <- grouped.partitions
          , let standing subject = maybe Map.empty id (lookup subject partition.values)
                -- In the generated candidates larger is better on x and smaller on y.
                sideOf :: Text -> SubjectId -> SubjectId -> Ordering
                sideOf name one other =
                  let x = Map.lookup name (standing one)
                      y = Map.lookup name (standing other)
                  in if name == "x" then compare x y else compare y x ]

  , testProperty "Removing an axis that is not decisive leaves the front as it was" $
      forAll (listOf genInput) $ \inputs ->
        conjoin
          [ effect.decisive === (effect.frontWithout /= partition.partition.front)
          | grouped <- (explain inputs).groups, partition <- grouped.partitions, effect <- partition.effects ]
  ]

-- Properties of selection ---------------------------------------------------------------------

-- Two axes: larger is better on `x`, smaller on `y`.
genCandidate :: Gen Candidate
genCandidate = do
  subject        <- elements ["s0", "s1", "s2", "s3", "s4"]
  classification <- elements [Reject, Escalate, Eligible Substantively, Eligible Substantively, Eligible Vacuously]
  x              <- genStanding
  y              <- genStanding
  pure Candidate
    { subject = SubjectId subject, standard = named "standard", algebra = "a"
    , classification = classification
    , readings =
        [ Reading { axis = Axis { id = "x", probe = "p", observation = "o", direction = Maximize, unit = "u" }, standing = x }
        , Reading { axis = Axis { id = "y", probe = "q", observation = "o", direction = Minimize, unit = "u" }, standing = y } ]
    }
  where
    genStanding = frequency
      [ (6, Valued . fromIntegral <$> choose (0, 2 :: Int)), (1, pure DoesNotApply), (1, pure (NotEstablished "inconclusive")) ]

-- A dossier's digest stands for its content, so it is derived from it.
genInput :: Gen Input
genInput = do
  candidate <- genCandidate
  variant   <- choose (0, 1 :: Int)
  pure (Usable (named (Text.pack (show (variant, candidate)))) candidate)

subjectsIn :: Group -> [SubjectId]
subjectsIn found =
  [ member.subject | member <- found.eligible ++ found.rejected ++ found.unresolved ]

selectionProperties :: TestTree
selectionProperties = testGroup "Properties of selection"
  [ testProperty "The order the dossiers are handed in does not matter" $
      forAll (listOf genInput) $ \inputs ->
        forAll (shuffle inputs) $ \shuffled ->
          select shuffled === select inputs

  , testProperty "Handing in a copy changes nothing" $
      forAll (listOf genInput) $ \inputs ->
        forAll (sublistOf inputs) $ \copies ->
          select (inputs ++ copies) === select inputs

  , testProperty "No dossier is dropped: each is on record under its subject" $
      forAll (listOf genInput) $ \inputs ->
        let made     = select inputs
            handedIn = Set.fromList [ digest | Usable digest _ <- inputs ]
            recorded = concat
              [ NE.toList member.dossiers | found <- made.groups, member <- found.eligible ++ found.rejected ++ found.unresolved ]
              ++ concat [ NE.toList subject.dossiers | found <- made.groups, subject <- found.divided ]
        in sort recorded === Set.toAscList handedIn

  , testProperty "Every subject is in exactly one bucket, or is divided" $
      forAll (listOf genInput) $ \inputs ->
        let made      = select inputs
            handedIn  = Set.fromList [ candidate.subject | Usable _ candidate <- inputs ]
            placed    = concatMap subjectsIn made.groups
            differing = [ subject.subject | found <- made.groups, subject <- found.divided ]
        in conjoin [ sort (placed ++ differing) === Set.toAscList handedIn ]

  , testProperty "A partition's front and its dominated members are its members, once each" $
      forAll (listOf genInput) $ \inputs ->
        conjoin
          [ conjoin [ sort (partition.front ++ map fst partition.dominated) === sort partition.members
                    , counterexample "empty front" (not (null partition.front))
                    , counterexample "a dominated member has no dominator on the front"
                        (and [ any (`elem` partition.front) (NE.toList by) | (_, by) <- partition.dominated ]) ]
          | found <- (select inputs).groups, partition <- found.partitions ]

  , testProperty "Every eligible candidate is placed in one partition or is unplaced, never both" $
      forAll (listOf genInput) $ \inputs ->
        conjoin
          [ sort (concatMap (.members) found.partitions ++ map (.subject) found.unplaced)
              === sort (map (.subject) found.eligible)
          | found <- (select inputs).groups ]

  , testProperty "A rejection blocks nothing" $
      -- A rejection of a new subject, or a second one of a subject already
      -- rejected. (Into an empty cohort it would be the first thing
      -- established, so the cohort is not empty.)
      forAll (listOf1 genInput) $ \inputs ->
        let others       = [ candidate | Usable _ candidate <- inputs ]
            notRejected  = [ other.subject | other <- others, other.classification /= Reject ]
            onlyRejected = [ other.subject | other <- others, other.subject `notElem` notRejected ]
        in forAll (elements (SubjectId "new" : onlyRejected)) $ \subject ->
             forAll genCandidate $ \like ->
               let rejected = Usable (named "another rejection")
                                Candidate { subject = subject, standard = like.standard, algebra = like.algebra
                                          , classification = Reject, readings = like.readings }
                   view :: Selection -> [(Structure, Recommendation, [Partition], [Unplaced])]
                   view made = [ (found.structure, found.recommendation, found.partitions, found.unplaced) | found <- made.groups ]
               in view (select (rejected : inputs)) === view (select inputs)

  , testProperty "Dominance is a strict partial order" $
      forAll genVectors $ \(better, a, b, c) ->
        conjoin
          [ counterexample "irreflexive" (not (dominates better a a))
          , counterexample "asymmetric" (not (dominates better a b && dominates better b a))
          , counterexample "transitive" (not (dominates better a b && dominates better b c) || dominates better a c) ]
  ]
  where
    genVectors = do
      size   <- choose (0, 3 :: Int)
      better <- vectorOf size arbitrary
      let vector = vectorOf size (fromIntegral <$> choose (0, 2 :: Int))
      a <- vector
      b <- vector
      c <- vector
      pure (better, a, b, c)

-- Properties of the assessment -----------------------------------------------------

genNumber :: Gen Scientific
genNumber = oneof [ fromIntegral <$> choose (0, 3 :: Int), elements [0.5, 1.5, 2.25] ]

genObservation :: Gen Observation
genObservation = oneof
  [ Numeric <$> genNumber, Textual <$> elements ["a", "b"], Boolean <$> arbitrary ]

genCondition :: Gen Condition
genCondition = oneof
  [ ClaimIs <$> elements [ClaimSatisfied, ClaimViolated]
  , ObservationIs <$> key
      <*> elements [LessThan, LessOrEqual, GreaterThan, GreaterOrEqual, EqualTo, NotEqualTo]
      <*> (Numeric <$> genNumber)
  , ObservationIs <$> key
      <*> elements [EqualTo, NotEqualTo]
      <*> oneof [ Textual <$> elements ["a", "b"], Boolean <$> arbitrary ]
  ]
  where
    key = elements ["o", "q"]

-- One probe with up to two rules and up to one axis. Terminal rules only on
-- required probes; axes on any probe.
genProbe :: Int -> Gen (Probe, [Rule], [Axis])
genProbe index = do
  let name = Text.pack ("p" ++ show index)
  requirement <- elements [NotRequired, RequiredMayBeInapplicable, RequiredMustApply]
  ruleCount   <- choose (0, 2 :: Int)
  rules       <- mapM (genRule name requirement) [0 .. ruleCount - 1]
  hasAxis     <- arbitrary
  direction   <- elements [Maximize, Minimize]
  observed    <- elements ["o", "q"]
  let axes = [ Axis { id = name <> "-axis", probe = name, observation = observed
                    , direction = direction, unit = "u" }
             | hasAxis ]
  pure (declare name requirement, rules, axes)

genRule :: Text -> Requirement -> Int -> Gen Rule
genRule name requirement index = do
  role      <- if requirement == NotRequired then pure Advisory else elements [Terminal, Advisory]
  condition <- genCondition
  pure Rule { id = name <> "-r" <> Text.pack (show index), probe = name, role = role, condition = condition }

genPlan :: Gen AdmittedPlan
genPlan = parts `suchThatMap` \(probes, rules, axes) -> either (const Nothing) Just (admit probes rules axes)
  where
    parts = do
      count <- choose (1, 4 :: Int)
      specs <- mapM genProbe [0 .. count - 1]
      pure ( [ probe | (probe, _, _) <- specs ]
           , concat [ rules | (_, rules, _) <- specs ]
           , concat [ axes | (_, _, axes) <- specs ] )

genSlot :: Gen EvidenceSlot
genSlot = frequency
  [ (1, pure nothingSubmitted)
  , (1, pure (NoEvidence (Rejected (Refusal { digest = named "x", problems = InvalidReport "bad" :| [] } :| []))))
  , (1, pure (NoEvidence (Conflicting (named "x" :| [named "y"]))))
  , (9, Admitted <$> genReport)
  ]

genReport :: Gen ProbeReport
genReport = do
  claim        <- frequency [ (3, pure Satisfied), (3, pure Violated), (1, pure NotApplicable), (1, pure Inconclusive) ]
  keys         <- sublistOf ["o", "q", "cyclomatic"]
  observations <- mapM (\key -> do { value <- genObservation; pure (key, value) }) keys
  pure ProbeReport { claim = claim, observations = Map.fromList observations }

genCase :: Gen (AdmittedPlan, Map Text EvidenceSlot)
genCase = do
  plan    <- genPlan
  present <- sublistOf plan.probes
  slots   <- mapM (\probe -> do { slot <- genSlot; pure (probe.id, slot) }) present
  pure (plan, Map.fromList slots)

findingOf :: Assessment -> Text -> ProbeFinding
findingOf assessment probe =
  Map.findWithDefault (NoAdmittedReport (Missing Nothing)) probe assessment.probeFindings

isApplicable :: ProbeFinding -> Bool
isApplicable (Applicable _ _) = True
isApplicable _                = False

isEligible :: Classification -> Bool
isEligible (Eligible _) = True
isEligible _            = False

assessmentProperties :: TestTree
assessmentProperties = testGroup "Properties of the assessment"
  [ testProperty "P1/P2: only an applicable probe fires or clears a rule; inapplicability is vacuous" $
      forAll genCase $ \(plan, slots) ->
        let assessment = assess plan slots
            sound :: RuleFinding -> Bool
            sound finding =
              case (findingOf assessment finding.findingProbe, finding.findingOutcome) of
                (Applicable _ _, Fired)                                    -> True
                (Applicable _ _, NotFired)                                 -> True
                (Applicable _ _, NotEvaluated (ObservationMissing _))      -> True
                (Applicable _ _, NotEvaluated (ObservationIncomparable _)) -> True
                (Inapplicable, Vacuous)                                    -> True
                (NoAdmittedReport p, NotEvaluated (ProbeUnadmitted q))     -> p == q
                (InconclusiveFinding, NotEvaluated ProbeInconclusive)      -> True
                _                                                          -> False
        in conjoin [ counterexample (show finding) (sound finding) | finding <- assessment.ruleFindings ]

  , testProperty "Reject exactly when a terminal rule fired" $
      forAll genCase $ \(plan, slots) ->
        let assessment = assess plan slots
            terminalFired = or [ finding.findingRole == Terminal && finding.findingOutcome == Fired
                               | finding <- assessment.ruleFindings ]
        in (assessment.classification == Reject) === terminalFired

  , testProperty "Silence is never assent: eligible means every required probe was established" $
      forAll genCase $ \(plan, slots) ->
        let assessment = assess plan slots
            established :: Probe -> Bool
            established probe =
              case (probe.requirement, findingOf assessment probe.id) of
                (NotRequired, _)                          -> True
                (_, Applicable _ _)                       -> True
                (RequiredMayBeInapplicable, Inapplicable) -> True
                _                                         -> False
            terminalsSettled =
              and [ finding.findingOutcome `elem` [NotFired, Vacuous]
                  | finding <- assessment.ruleFindings, finding.findingRole == Terminal ]
        in counterexample (show assessment) $
             not (isEligible assessment.classification)
               || (all established plan.probes && terminalsSettled)

  , testProperty "Eligibility is vacuous exactly when no required probe was applicable" $
      forAll genCase $ \(plan, slots) ->
        let assessment = assess plan slots
            substantive = or [ isApplicable (findingOf assessment probe.id)
                             | probe <- plan.probes, probe.requirement /= NotRequired ]
        in counterexample (show assessment) $
             case assessment.classification of
               Eligible Substantively -> substantive
               Eligible Vacuously     -> not substantive
               _                      -> True

  , testProperty "A probe that is not required never moves the classification" $
      forAll genCase $ \(plan, slots) ->
        forAll genSlot $ \replacement ->
          let original = (assess plan slots).classification
              replaced, removed :: Probe -> Classification
              replaced probe = (assess plan (Map.insert probe.id replacement slots)).classification
              removed probe  = (assess plan (Map.delete probe.id slots)).classification
          in conjoin [ conjoin [ replaced probe === original, removed probe === original ]
                     | probe <- plan.probes, probe.requirement == NotRequired ]

  , testProperty "An axis is measured exactly when an applicable probe wrote a number for it" $
      forAll genCase $ \(plan, slots) ->
        let assessment = assess plan slots
            expected :: Axis -> Maybe Scientific
            expected axis =
              case findingOf assessment axis.probe of
                Applicable _ observations ->
                  case Map.lookup axis.observation observations of
                    Just (Numeric value) -> Just value
                    _                    -> Nothing
                _ -> Nothing
            actual :: AxisFinding -> Maybe Scientific
            actual finding =
              case finding.result of
                Measured value -> Just value
                Unmeasured _   -> Nothing
        in conjoin [ actual finding === expected finding.axis | finding <- assessment.axisFindings ]
  ]

-- Properties of reconciliation ------------------------------------------------------

-- A report as the collector might hand it over. The name stands for the
-- bytes and is derived from the content, so equal names mean equal content,
-- while `variant` lets two distinct reports say the same thing. `bound` is
-- what the receipt says of it, or `Nothing` when the receipt does not list it.
data Item = Item
  { name    :: Text
  , content :: Content
  , bound   :: Maybe (Text, Maybe SourceRef)
  }
  deriving (Show)

genItem :: Gen Item
genItem = do
  let probes = ["unit-tests", "security-review", "complexity", "undeclared"]
  statedProbe <- elements probes
  statedAs    <- frequency [ (5, pure abc), (1, pure def) ]
  variant     <- choose (0, 2 :: Int)
  content     <- frequency
    [ (7, Readable Stated { probe = statedProbe, subject = statedAs } <$> genReport)
    , (1, pure (Unreadable "not JSON"))
    ]
  -- Usually the collector binds a report to the probe it says it is for.
  boundProbe  <- frequency [ (6, pure statedProbe), (1, elements probes) ]
  source      <- elements [Nothing, Just securityWorkflow, Just codingAgent]
  bound       <- frequency [ (1, pure Nothing), (5, pure (Just (boundProbe, source))) ]
  pure Item { name = Text.pack (show (variant, content)), content = content, bound = bound }

-- Items that can be evidence for no declared probe, whatever else is submitted.
genExtraneous :: Gen Item
genExtraneous = genItem `suchThat` \item ->
  case item.bound of
    Nothing         -> True
    Just (probe, _) -> probe == "undeclared"

submitted :: [Item] -> [Submission]
submitted items = [ submit item.name item.content | item <- items ]

-- The receipt for these items. Where two items share a name, the earlier
-- one decides.
receiptOf :: [Item] -> Receipt
receiptOf items =
  Receipt
    { collector = CollectorRef "ci"
    , subject   = abc
    , vouched   = Map.fromList (reverse
        [ (named item.name, Binding { probe = probe, source = fmap asserted source })
        | item <- items, Just (probe, source) <- [item.bound] ])
    , notes     = Map.empty
    }

withCiPlan :: (AdmittedPlan -> Property) -> Property
withCiPlan check = either (\problems -> counterexample (show problems) False) check ciAdmission

accountedDigests :: Reconciled -> Set.Set Digest
accountedDigests r = Set.fromList $ concat
  [ Map.elems r.admitted
  , concat [ NE.toList digests | NoEvidence (Conflicting digests) <- Map.elems r.slots ]
  , [ refusal.digest | (_, refusal) <- r.refusals ]
  , [ aside.digest | aside <- r.extraneous ]
  ]

reconciliationProperties :: TestTree
reconciliationProperties = testGroup "Properties of reconciliation"
  [ testProperty "The order of submission does not matter" $
      forAll (listOf genItem) $ \items ->
        forAll (shuffle (submitted items)) $ \shuffled ->
          withCiPlan $ \plan ->
            reconcile plan (receiptOf items) shuffled === reconcile plan (receiptOf items) (submitted items)

  , testProperty "Submitting a copy changes nothing" $
      forAll (listOf genItem) $ \items ->
        forAll (sublistOf (submitted items)) $ \copies ->
          withCiPlan $ \plan ->
            reconcile plan (receiptOf items) (submitted items ++ copies)
              === reconcile plan (receiptOf items) (submitted items)

  , testProperty "Every submission is accounted for" $
      forAll (listOf genItem) $ \items ->
        withCiPlan $ \plan ->
          let reconciled = reconcile plan (receiptOf items) (submitted items)
              handedOver = Set.fromList [ submission.digest | submission <- submitted items ]
          in counterexample (show reconciled) (handedOver `Set.isSubsetOf` accountedDigests reconciled)

  , testProperty "A report counts only for the probe the receipt binds it to" $
      forAll (listOf genItem) $ \items ->
        withCiPlan $ \plan ->
          let receipt    = receiptOf items
              reconciled = reconcile plan receipt (submitted items)
              boundTo digest = fmap (.probe) (Map.lookup digest receipt.vouched)
              admittedRight = and [ boundTo digest == Just probe | (probe, digest) <- Map.toList reconciled.admitted ]
              refusedRight  = and [ boundTo refusal.digest == Just probe | (probe, refusal) <- reconciled.refusals ]
          in counterexample (show reconciled) (admittedRight && refusedRight)

  , testProperty "A conflict is never resolved by submitting more" $
      forAll (listOf genItem) $ \items ->
        forAll (listOf genItem) $ \more ->
          withCiPlan $ \plan ->
            let receipt = receiptOf (items ++ more)
                before  = (reconcile plan receipt (submitted items)).slots
                after   = (reconcile plan receipt (submitted (items ++ more))).slots
                stillConflicting probe =
                  case Map.lookup probe after of
                    Just (NoEvidence (Conflicting _)) -> True
                    _                                 -> False
            in conjoin [ counterexample (show probe) (stillConflicting probe)
                       | (probe, NoEvidence (Conflicting _)) <- Map.toList before ]

  , testProperty "Extraneous submissions cannot alter any finding" $
      forAll (listOf genItem) $ \items ->
        forAll (listOf genExtraneous) $ \extra ->
          withCiPlan $ \plan ->
            let receipt                  = receiptOf (items ++ extra)
                (before, assessedBefore) = assessSubmissions plan receipt (submitted items)
                (after, assessedAfter)   = assessSubmissions plan receipt (submitted (items ++ extra))
            in conjoin [ after.slots === before.slots
                       , after.admitted === before.admitted
                       , after.refusals === before.refusals
                       , assessedAfter === assessedBefore ]

  , testProperty "Reports the receipt does not bind establish nothing" $
      forAll (listOf genItem) $ \items ->
        withCiPlan $ \plan ->
          let reconciled = reconcile plan (receiptOf []) (submitted items)
          in conjoin [ Map.elems reconciled.slots === map (const nothingSubmitted) plan.probes
                     , reconciled.refusals === []
                     , reconciled.admitted === Map.empty ]

  , testProperty "Eligible only if every required probe has an admitted report" $
      forAll (listOf genItem) $ \extra ->
        withCiPlan $ \plan ->
          let good    = [ Item { name = "tests-1", content = Readable Stated { probe = "unit-tests", subject = abc } (claiming Satisfied), bound = Just ("unit-tests", Nothing) }
                        , Item { name = "security-1", content = Readable Stated { probe = "security-review", subject = abc } (claiming Satisfied), bound = Just ("security-review", Just securityWorkflow) } ]
              (reconciled, assessment) =
                assessSubmissions plan (receiptOf (good ++ extra)) (submitted (good ++ extra))
              isAdmitted :: Probe -> Bool
              isAdmitted probe =
                case Map.lookup probe.id reconciled.slots of
                  Just (Admitted _) -> True
                  _                 -> False
          in counterexample (show reconciled) $
               not (isEligible assessment.classification)
                 || all isAdmitted [ probe | probe <- plan.probes, probe.requirement /= NotRequired ]
  ]

-- The Warden ------------------------------------------------------------------------------

-- A case in which everything is in order, to vary.
plainCase :: W.Case
plainCase = W.Case
  { standards   = [named "S-1"]
  , standing    = W.Established W.Eligible
  , eligibility = W.Established W.Substantive
  , cohort      = W.Established W.OnlyCandidate
  , reference   = W.Established W.NotCompared
  , comparedOn  = []
  , notCompared = Just W.NoReference
  , flags       = Map.empty
  , inputs      = W.Established W.Complete
  }

standingAs :: W.Standing -> W.Case
standingAs W.Eligible = plainCase
standingAs other      = plainCase { W.standing = W.Established other, W.eligibility = W.DoesNotArise, W.cohort = W.DoesNotArise }

flagged :: Text -> W.Flag -> W.Case -> W.Case
flagged name outcome found = found { W.flags = Map.insert name (W.Established outcome) found.flags }

wardenRow :: Text -> W.Outcome -> [W.Condition] -> W.Row
wardenRow name outcome conditions = W.Row { id = name, outcome = outcome, conditions = conditions, note = Nothing }

policyOf :: [W.Row] -> IO W.AdmittedPolicy
policyOf rows =
  either (\problems -> assertFailure ("policy refused: " ++ show problems)) pure
         (W.admit "accept" [named "S-1"] rows)

rulingUnder :: [W.Row] -> W.Case -> IO W.Ruling
rulingUnder rows found = (\policy -> (W.decide policy found).ruling) <$> policyOf rows

rowStates :: W.Decision -> [(Text, W.State)]
rowStates decision = [ (one.row.id, one.state) | one <- decision.rows ]

wardenCore :: TestTree
wardenCore = testGroup "The Warden: a policy applied to a case"
  [ testCase "A failure outweighs an unknown within a row" $ do
      -- Refer when eligible and the flag fired; permit a rejected subject.
      let rows = [ wardenRow "A" (W.Refer "maintainer") [W.StandingIn (W.Eligible :| []), W.FlagIn "security-review" (W.FlagFired :| [])]
                 , wardenRow "B" W.Permit [W.StandingIn (W.Rejected :| [])] ]
      policy <- policyOf rows
      -- Eligible, and nothing is known about the flag: row A is open.
      let open = W.decide policy plainCase
      rowStates open @?= [("A", W.Open), ("B", W.DoesNotApply)]
      open.ruling    @?= W.Undetermined (W.NotSettled ("A" :| []))
      -- Rejected: the flag could not have made row A apply.
      let rejected = W.decide policy (standingAs W.Rejected)
      rowStates rejected @?= [("A", W.DoesNotApply), ("B", W.Applies)]
      rejected.ruling    @?= W.Permitted

  , testCase "An open row stops only a ruling it could change" $ do
      let rows = [ wardenRow "A" (W.Refer "maintainer") [W.StandingIn (W.Unresolved :| [])]
                 , wardenRow "B" W.Permit [W.FlagIn "documentation-reviewed" (W.FlagFired :| [])] ]
      -- Row B is open, and whatever it comes to the referral stands.
      ruling <- rulingUnder rows (standingAs W.Unresolved)
      ruling @?= W.Referred ("maintainer" :| []) []

  , testCase "The order is forbid, then refer, then permit, wherever the rows are written" $ do
      let permit = wardenRow "p" W.Permit [W.StandingIn (W.Eligible :| [])]
          refer  = wardenRow "r" (W.Refer "someone") [W.InputsIn (W.Complete :| [])]
          forbid = wardenRow "f" W.Forbid [W.CohortIn (W.OnlyCandidate :| [])]
      one   <- rulingUnder [permit] plainCase
      two   <- rulingUnder [permit, refer] plainCase
      three <- rulingUnder [permit, refer, forbid] plainCase
      (one, two, three) @?= (W.Permitted, W.Referred ("someone" :| []) [], W.Forbidden)

  , testCase "Each kind of row: one that applies, else one that is open, else the next kind" $ do
      let unknown outcome name = wardenRow name outcome [W.FlagIn "nobody-recorded" (W.FlagFired :| [])]
          sure outcome name    = wardenRow name outcome [W.StandingIn (W.Eligible :| [])]
          never outcome name   = wardenRow name outcome [W.StandingIn (W.Rejected :| [])]
          stopped              = W.Undetermined . W.NotSettled . (:| [])
      rulings <- mapM (`rulingUnder` plainCase)
        [ [unknown W.Forbid "f", sure W.Forbid "g"]                    -- a forbid row applies
        , [unknown W.Forbid "f", sure (W.Refer "x") "r"]               -- an open forbid row stops a referral
        , [unknown W.Forbid "f", sure W.Permit "p"]                    -- and a permit
        , [unknown (W.Refer "x") "r", sure W.Permit "p"]               -- an open refer row stops a permit
        , [never W.Forbid "f", unknown W.Permit "q", sure W.Permit "p"] -- an open permit row stops nothing already granted
        , [never W.Forbid "f", unknown W.Permit "q"]                   -- but with nothing granted, it is what is missing
        , [never W.Forbid "f", never (W.Refer "x") "r", never W.Permit "p"]
        ]
      rulings @?=
        [ W.Forbidden, stopped "f", stopped "f", stopped "r", W.Permitted, stopped "q", W.Undetermined W.NoRowApplies ]

  , testCase "A referral keeps confirmed recipients apart from possible ones" $ do
      let rows = [ wardenRow "1" (W.Refer "the board") [W.StandingIn (W.Eligible :| [])]
                 , wardenRow "2" (W.Refer "the head rigger") [W.FlagIn "nobody-recorded" (W.FlagFired :| [])]
                 , wardenRow "3" (W.Refer "the board") [W.InputsIn (W.Complete :| [])]
                 , wardenRow "4" (W.Refer "nobody") [W.StandingIn (W.Rejected :| [])] ]
      ruling <- rulingUnder rows plainCase
      -- The board is named once though two rows name it.
      ruling @?= W.Referred ("the board" :| []) [("2", "the head rigger")]

  , testCase "A recorded incompleteness is an answer, and satisfies a condition only by name" $ do
      let catching answers = [ wardenRow "r" (W.Refer "the head rigger") [W.FlagIn "stiff" answers]
                             , wardenRow "p" W.Permit [W.StandingIn (W.Eligible :| [])] ]
          ungraded = flagged "stiff" W.FlagNotEvaluated plainCase
      careless <- rulingUnder (catching (W.FlagFired :| [])) ungraded
      careful  <- rulingUnder (catching (W.FlagFired :| [W.FlagNotEvaluated])) ungraded
      -- The row fails, it is not open: not evaluated is what the dossier says.
      careless @?= W.Permitted
      careful  @?= W.Referred ("the head rigger" :| []) []

  , testCase "A question that does not arise fails a condition, and leaves no row open" $ do
      policy <- policyOf [ wardenRow "p" W.Permit [W.EligibilityIn (W.Substantive :| [W.Vacuous])]
                         , wardenRow "c" W.Forbid [W.CohortIn (W.Dominated :| [])] ]
      let decision = W.decide policy (standingAs W.Rejected)
      rowStates decision @?= [("p", W.DoesNotApply), ("c", W.DoesNotApply)]
      decision.ruling    @?= W.Undetermined W.NoRowApplies

  , testCase "A subject assessed under a standard the policy does not list is out of scope, and no row is examined" $ do
      policy <- policyOf [ wardenRow "p" W.Permit [W.StandingIn (W.Eligible :| [])] ]
      let elsewhere = W.decide policy plainCase { W.standards = [named "S-1", named "S-2"] }
      elsewhere.ruling @?= W.OutOfScope
      elsewhere.rows   @?= []

  , testCase "A brief holds the rows that made the ruling, and the questions they asked" $ do
      policy <- policyOf
        [ wardenRow "1" (W.Refer "the board") [W.CohortIn (W.OnlyCandidate :| [])]
        , wardenRow "2" (W.Refer "the head rigger") [W.FlagIn "nobody-recorded" (W.FlagFired :| [])]
        , wardenRow "3" W.Permit [W.FlagIn "another" (W.FlagFired :| [])]
        , wardenRow "4" W.Permit [W.StandingIn (W.Eligible :| []), W.InputsIn (W.Complete :| [])] ]
      let chosen = W.brief (W.decide policy plainCase)
      -- Row 3 is open, and could not have changed a referral: it is left out.
      [ one.row.id | one <- chosen.rows ] @?= ["1", "2", "4"]
      chosen.questions @?= [W.AskStanding, W.AskCohort, W.AskFlag "nobody-recorded", W.AskInputs]
  ]

minimalPolicy :: ByteString
minimalPolicy =
  "{\"policy\":\"warden-policy/v1\",\"act\":\"accept\",\"standards\":[{\"sha256\":\""
    <> encodeUtf8 (digestHex (named "S-1")) <> "\"}],\"rows\":["
    <> "{\"id\":\"r\",\"outcome\":\"refer\",\"to\":\"maintainer\",\"when\":{\"flags\":{\"thin\":[\"fired\",\"not_evaluated\"]},\"standing\":[\"eligible\"]}}"
    <> "]}"

wardenPolicies :: TestTree
wardenPolicies = testGroup "The Warden: policies"
  [ testCase "A policy is read into rows, with its conditions in a fixed order" $
      WirePolicy.decode minimalPolicy @?= Right WirePolicy.Written
        { act = "accept", standards = [named "S-1"]
        , rows = [ W.Row { id = "r", outcome = W.Refer "maintainer", note = Nothing
                         , conditions = [ W.StandingIn (W.Eligible :| [])
                                        , W.FlagIn "thin" (W.FlagFired :| [W.FlagNotEvaluated]) ] } ] }

  , testCase "The worked example's policy is admitted" $ do
      onPaper <- either (assertFailure . Text.unpack) pure . WirePolicy.decode =<< BS.readFile policyFile
      standard <- BS.readFile standardFile
      onPaper.standards @?= [digestOf standard]
      map (.id) onPaper.rows @?= ["1", "2", "3", "4", "5", "6"]
      isRight (W.admit onPaper.act onPaper.standards onPaper.rows) @?= True

  , testCase "A policy is read strictly" $ do
      let altered =
            [ replaceText "warden-policy/v1" "warden-policy/v2" minimalPolicy
            , replaceText "\"act\":\"accept\"," "" minimalPolicy
            , replaceText "\"act\":\"accept\"," "\"act\":\"accept\",\"default\":\"permit\"," minimalPolicy
            , replaceText "\"outcome\":\"refer\"" "\"outcome\":\"accept\"" minimalPolicy
            , replaceText "\"outcome\":\"refer\"" "\"outcome\":\"permit\"" minimalPolicy    -- a permit is to nobody
            , replaceText ",\"to\":\"maintainer\"" "" minimalPolicy                        -- a referral is to somebody
            , replaceText "[\"eligible\"]" "[\"accepted\"]" minimalPolicy                  -- not an answer to that question
            , replaceText "[\"eligible\"]" "[\"fired\"]" minimalPolicy                     -- an answer to another question
            , replaceText "[\"eligible\"]" "[]" minimalPolicy                              -- satisfied by nothing
            , replaceText "[\"eligible\"]" "\"eligible\"" minimalPolicy
            , replaceText "\"standing\":" "\"not_standing\":" minimalPolicy                -- there is no "not"
            , replaceText "\"standing\":" "\"otherwise\":" minimalPolicy                   -- and no "otherwise"
            , replaceText "\"when\":{" "\"when\":{\"standing\":[\"rejected\"]," minimalPolicy -- a repeated key
            , replaceText "\"sha256\":\"" "\"sha256\":\"zz" minimalPolicy
            ]
      isRight (WirePolicy.decode minimalPolicy) @?= True
      filter (isRight . WirePolicy.decode) altered @?= []
      filter (== minimalPolicy) altered @?= []

  , testCase "Admission refuses a policy that could not mean what it says" $ do
      let asks  = [W.StandingIn (W.Eligible :| [])]
          one   = wardenRow "one" W.Permit asks
          refusedWith rows standards = either NE.toList (const []) (W.admit "accept" standards rows)
      refusedWith [one] []                                   @?= [W.NoStandards]
      refusedWith [] [named "S-1"]                           @?= [W.NoRows]
      refusedWith [one, wardenRow "one" W.Forbid asks] [named "S-1"] @?= [W.DuplicateRow "one"]
      -- A row that asks nothing would rule the same way whatever the case.
      refusedWith [wardenRow "any" W.Permit []] [named "S-1"] @?= [W.UnconditionalRow "any"]
      refusedWith [wardenRow "twice" W.Permit (asks ++ [W.StandingIn (W.Rejected :| [])])] [named "S-1"]
        @?= [W.RepeatedQuestion "twice" W.AskStanding]
      refusedWith [wardenRow "nobody" (W.Refer "") asks] [named "S-1"] @?= [W.UnnamedParty "nobody"]
      refusedWith [wardenRow "" W.Permit asks] [named "S-1"]  @?= [W.UnnamedRow]
  ]

-- By hand: the seven coils under the board's standing orders ------------------------------

policyFile :: FilePath
policyFile = "fixtures/by-hand/policy.json"

sevenCoils :: IO [ByteString]
sevenCoils = mapM coilDossier ["A", "B", "C", "D", "E", "F", "G"]

-- P-1, revised, asked about one coil.
deciding :: (ByteString -> ByteString) -> String -> Maybe String -> [ByteString] -> IO W.Decided
deciding revise coil reference dossiers = do
  policy <- revise <$> BS.readFile policyFile
  let result = W.decideDocuments W.Documents
        { subject = Text.pack ("coil-" ++ coil), reference = fmap (Text.pack . ("coil-" ++)) reference
        , policy = policy, dossiers = dossiers }
  case result of
    W.Made made    -> pure made
    W.NotMade none -> assertFailure ("no decision: " ++ show none.obstacles)

underP1 :: String -> [ByteString] -> IO W.Decided
underP1 coil = deciding (\policy -> policy) coil Nothing

applying :: W.Decided -> [Text]
applying made = [ one.row.id | one <- made.decision.rows, one.state == W.Applies ]

openRows :: W.Decided -> [Text]
openRows made = [ one.row.id | one <- made.decision.rows, one.state == W.Open ]

-- P-1 with one more row.
withRow :: Text -> ByteString -> ByteString
withRow row = replaceText "\n  ] }" (",\n    " <> row <> "\n  ] }")

-- P-1 without its permit.
withoutRow6 :: ByteString -> ByteString
withoutRow6 policy = encodeUtf8 (fst (Text.breakOn ",\n    { \"id\": \"6\"" (decodeUtf8 policy)) <> "\n  ] }\n")

row7, row8, row9 :: Text
row7 = "{ \"id\": \"7\", \"outcome\": \"forbid\", \"when\": { \"flags\": { \"frayed\": [\"fired\"] } } }"
row8 = "{ \"id\": \"8\", \"outcome\": \"permit\", \"when\": { \"flags\": { \"frayed\": [\"not_fired\"] } } }"
row9 = "{ \"id\": \"9\", \"outcome\": \"refer\", \"to\": \"the stores officer\", \"when\": { \"standing\": [\"eligible\"], \"flags\": { \"frayed\": [\"fired\"] } } }"

stoppedBy :: Text -> W.Ruling
stoppedBy row = W.Undetermined (W.NotSettled (row :| []))

wardenByHand :: TestTree
wardenByHand = testGroup "The Warden: by hand (warden.md, the seven coils)"
  [ testCase "The seven coils under P-1" $ do
      seven <- sevenCoils
      made  <- mapM (`underP1` seven) ["A", "B", "C", "D", "E", "F", "G"]
      map applying made @?= [["4", "5"], ["4"], ["3", "5"], ["3", "5"], ["1"], ["1"], ["2"]]
      map (\one -> one.decision.ruling) made @?=
        [ W.Referred ("the board" :| ["the head rigger"]) []
        , W.Referred ("the board" :| []) []
        , W.Forbidden, W.Forbidden
        , W.Forbidden, W.Forbidden
        , W.Referred ("the stores officer" :| []) [] ]
      map openRows made @?= replicate 7 []

  , testCase "Turning the handle" $ do
      aloneB    <- underP1 "B" =<< mapM coilDossier ["B"]
      aloneA    <- underP1 "A" =<< mapM coilDossier ["A"]
      elsewhere <- underP1 "A" =<< mapM revised ["A"]
      struck    <- deciding withoutRow6 "B" Nothing =<< mapM coilDossier ["B"]
      both      <- underP1 "G" =<< ((:) <$> retestG "29" <*> sevenCoils)
      -- B is the only candidate and no flag fired.
      (applying aloneB, aloneB.decision.ruling) @?= (["6"], W.Permitted)
      -- Refer beats permit.
      (applying aloneA, aloneA.decision.ruling) @?= (["5", "6"], W.Referred ("the head rigger" :| []) [])
      -- P-1 does not list the revised standard.
      elsewhere.decision.ruling @?= W.OutOfScope
      elsewhere.decision.rows   @?= []
      -- Silence is never assent.
      struck.decision.ruling @?= W.Undetermined W.NoRowApplies
      -- Divided is an answer, and no row asks for it.
      both.found.standing  @?= W.Established W.Divided
      both.decision.ruling @?= W.Undetermined W.NoRowApplies

  , testCase "What is not established: a flag the standard does not have" $ do
      seven  <- sevenCoils
      aloneB <- mapM coilDossier ["B"]
      a7 <- deciding (withRow row7) "A" Nothing seven
      c7 <- deciding (withRow row7) "C" Nothing seven
      g8 <- deciding (withRow row8) "G" Nothing seven
      b8 <- deciding (withRow row8) "B" Nothing aloneB
      b8struck <- deciding (withRow row8 . withoutRow6) "B" Nothing aloneB
      b9 <- deciding (withRow row9) "B" Nothing aloneB
      g9 <- deciding (withRow row9) "G" Nothing seven
      Map.lookup "frayed" a7.found.flags @?= Nothing
      W.flagOf "frayed" a7.found @?= W.NotEstablished W.NoSuchRule
      -- Row 7 could forbid, so the referral does not stand.
      (applying a7, openRows a7, a7.decision.ruling) @?= (["4", "5"], ["7"], stoppedBy "7")
      -- Nothing row 7 could come to changes a forbidding.
      (applying c7, openRows c7, c7.decision.ruling) @?= (["3", "5"], ["7"], W.Forbidden)
      -- An open permit row cannot outrank a referral, or a permit already given.
      (openRows g8, g8.decision.ruling) @?= (["8"], W.Referred ("the stores officer" :| []) [])
      (openRows b8, b8.decision.ruling) @?= (["8"], W.Permitted)
      b8struck.decision.ruling @?= stoppedBy "8"
      -- Row 9 could refer, so the permit does not stand.
      (applying b9, b9.decision.ruling) @?= (["6"], stoppedBy "9")
      -- G is not eligible: the flag could not have made row 9 apply.
      (openRows g9, g9.decision.ruling) @?= ([], W.Referred ("the stores officer" :| []) [])

  , testCase "An answer that looks like an unknown: coil D's handling was never graded" $ do
      aloneD   <- mapM coilDossier ["D"]
      careless <- deciding (replaceText "\"heavy\": [\"fired\"]" "\"stiff\": [\"fired\"]") "D" Nothing aloneD
      careful  <- deciding (replaceText "\"heavy\": [\"fired\"]" "\"stiff\": [\"fired\", \"not_evaluated\"]") "D" Nothing aloneD
      W.flagOf "stiff" careless.found @?= W.Established W.FlagNotEvaluated
      (applying careless, openRows careless, careless.decision.ruling) @?= (["6"], [], W.Permitted)
      (applying careful, careful.decision.ruling) @?= (["5", "6"], W.Referred ("the head rigger" :| []) [])
  ]

-- Coil G retested and reweighed until it matches B on both axes.
matchingB :: IO ByteString
matchingB = variantDossier (\standard -> standard) revise "G"
  where
    revise "tensile"  = replaceText "inconclusive" "satisfied" . replaceText "19" "27"
    revise "weighing" = replaceText "55" "58"
    revise _          = \report -> report

-- Any coil under the standard with no axes at all.
withoutAxes :: String -> IO ByteString
withoutAxes = variantDossier
  (\standard -> encodeUtf8 (fst (Text.breakOn "\"axes\": [" (decodeUtf8 standard)) <> "\"axes\": [] }\n"))
  (\_ report -> report)

-- How a coil stands, whatever the policy rules.
standingOf :: String -> Maybe String -> [ByteString] -> IO W.Case
standingOf coil reference dossiers = (.found) <$> deciding (\policy -> policy) coil reference dossiers

wardenAnswers :: TestTree
wardenAnswers = testGroup "The Warden: what a policy may ask, read off Assay's results"
  [ testCase "Standing and eligibility are Assay's" $ do
      seven  <- sevenCoils
      cases  <- mapM (\coil -> standingOf coil Nothing seven) ["A", "D", "E", "G"]
      map (.standing) cases @?= map W.Established [W.Eligible, W.Eligible, W.Rejected, W.Unresolved]
      map (.eligibility) cases @?= [W.Established W.Substantive, W.Established W.Substantive, W.DoesNotArise, W.DoesNotArise]
      -- An axis on the panel, which D has no report from: D cannot be placed.
      graded <- mapM withGradeAxis ["A", "B", "D"]
      ungraded <- standingOf "D" Nothing graded
      (ungraded.standing, ungraded.eligibility, ungraded.cohort)
        @?= (W.Established W.Unplaced, W.Established W.Substantive, W.DoesNotArise)

  , testCase "In the cohort: on the front, dominated, alone" $ do
      seven  <- sevenCoils
      places <- mapM (\coil -> (.cohort) <$> standingOf coil Nothing seven) ["A", "B", "C", "D", "E", "G"]
      places @?= [ W.Established W.OnFrontWithOthers, W.Established W.OnFrontWithOthers
                 , W.Established W.Dominated, W.Established W.Dominated
                 , W.DoesNotArise, W.DoesNotArise ]
      withoutB <- mapM coilDossier ["A", "C", "D", "E", "F"]
      alone    <- standingOf "A" Nothing withoutB
      alone.cohort @?= W.Established W.AloneOnFront

  , testCase "Three ways of not being ranked, kept apart" $ do
      -- No competitor at all: the others are rejected or unresolved.
      only    <- standingOf "B" Nothing =<< mapM coilDossier ["B", "E", "F", "G"]
      -- Competitors, and none in its partition: the slip axis does not apply to D.
      split   <- mapM revised ["A", "B", "C", "D"]
      apart   <- standingOf "D" Nothing split
      beside  <- standingOf "A" Nothing split
      -- Competitors on the same footing, and nothing to measure them by.
      bare    <- mapM withoutAxes ["A", "B", "C"]
      nothing <- standingOf "A" Nothing bare
      map (.cohort) [only, apart, beside, nothing]
        @?= map W.Established [W.OnlyCandidate, W.SetApart, W.OnFrontWithOthers, W.Unranked]

  , testCase "Against the reference: ahead, behind, mixed, level" $ do
      seven <- sevenCoils
      level <- (: seven) <$> matchingB
      -- Nothing changes with the cohort: the two are taken alone.
      answers <- sequence
        [ standingOf "A" (Just "C") seven, standingOf "C" (Just "A") seven
        , standingOf "A" (Just "B") seven, standingOf "A" (Just "C") =<< mapM coilDossier ["A", "C"] ]
      map (.reference) answers @?= map W.Established [W.Ahead, W.Behind, W.Mixed, W.Ahead]
      map (.comparedOn) answers @?= replicate 4 ["mass", "strength"]
      map (.notCompared) answers @?= replicate 4 Nothing
      -- G, retested, matches B on both axes. They are level, not the same.
      alike <- standingOf "G" (Just "B") =<< ((: []) <$> matchingB) <> mapM coilDossier ["B"]
      (alike.reference, alike.comparedOn) @?= (W.Established W.Level, ["mass", "strength"])
      length level @?= 8

  , testCase "Where each stands against the other is read off the explanation" $ do
      seven <- sevenCoils
      sides <- mapM (\(coil, other) -> do
                 made <- deciding (\policy -> policy) coil (Just other) seven
                 pure (fmap (\two -> (two.ahead, two.behind, two.equal)) made.materials.pair))
               [("A", "C"), ("C", "A"), ("A", "B"), ("B", "A")]
      sides @?=
        [ Just (["strength"], [], ["mass"])   -- 76 and 76.0 are the same number
        , Just ([], ["strength"], ["mass"])
        , Just (["strength"], ["mass"], [])
        , Just (["mass"], ["strength"], []) ]

  , testCase "Level on no axes is not level, and every reason for no comparison is kept" $ do
      seven  <- sevenCoils
      bare   <- mapM withoutAxes ["A", "B"]
      split  <- mapM revised ["A", "D"]
      graded <- mapM withGradeAxis ["A", "D"]
      mixed  <- (++) <$> mapM coilDossier ["A"] <*> mapM revised ["B"]
      reasons <- mapM (\(coil, reference, dossiers) -> standingOf coil reference dossiers)
        [ ("A", Nothing, seven)          -- none was named
        , ("A", Just "Z", seven)         -- no dossier is about it
        , ("A", Just "E", seven)         -- the reference was rejected
        , ("G", Just "A", seven)         -- the subject is unresolved
        , ("A", Just "B", mixed)         -- assessed under different standards
        , ("A", Just "D", graded)        -- an axis is not established for D
        , ("A", Just "D", split)         -- an axis applies to one and not the other
        , ("A", Just "B", bare)          -- nothing to compare them on
        ]
      map (.reference) reasons @?= replicate 8 (W.Established W.NotCompared)
      map (.notCompared) reasons @?= map Just
        [ W.NoReference, W.ReferenceAbsent, W.NotEligible, W.NotEligible
        , W.DifferentQuestions, W.NotPlaced, W.DifferentAxesApply, W.NoAxisApplies ]
      map (.comparedOn) reasons @?= replicate 8 []

  , testCase "A flag is read from every dossier about the subject, and none is preferred" $ do
      seven    <- sevenCoils
      a        <- standingOf "A" Nothing seven
      d        <- standingOf "D" Nothing seven
      a.flags @?= Map.fromList [("heavy", W.Established W.FlagFired), ("stiff", W.Established W.FlagNotFired)]
      d.flags @?= Map.fromList [("heavy", W.Established W.FlagFired), ("stiff", W.Established W.FlagNotEvaluated)]
      -- A terminal rule is not a flag.
      W.flagOf "too-weak" a @?= W.NotEstablished W.NoSuchRule
      -- A weighed again, lighter: both dossiers are eligible, they differ, and so does `heavy`.
      lighter  <- variantDossier (\standard -> standard) (\bench -> if bench == "weighing" then replaceText "76" "70" else \report -> report) "A"
      twice    <- standingOf "A" Nothing (lighter : seven)
      twice.standing @?= W.Established W.Divided
      W.flagOf "heavy" twice @?= W.NotEstablished W.DossiersDiffer
      W.flagOf "stiff" twice @?= W.Established W.FlagNotFired

  , testCase "A subject assessed under two standards has no single answer to anything" $ do
      first  <- mapM coilDossier ["A", "B"]
      second <- mapM revised ["A"]
      standard <- BS.readFile standardFile
      twice  <- standingOf "A" (Just "B") (first ++ second)
      length twice.standards @?= 2
      (digestOf standard `elem` twice.standards) @?= True
      twice.standing    @?= W.NotEstablished W.SeveralQuestions
      twice.eligibility @?= W.NotEstablished W.SeveralQuestions
      twice.cohort      @?= W.NotEstablished W.SeveralQuestions
      twice.reference   @?= W.NotEstablished W.SeveralQuestions
      W.flagOf "heavy" twice @?= W.NotEstablished W.SeveralQuestions
      twice.inputs      @?= W.Established W.Complete

  , testCase "A dossier that cannot be used makes the inputs incomplete, and nothing else" $ do
      seven <- sevenCoils
      spoiled <- standingOf "A" Nothing ("not a dossier" : seven)
      whole   <- standingOf "A" Nothing seven
      spoiled.inputs @?= W.Established W.Incomplete
      spoiled { W.inputs = whole.inputs } @?= whole
  ]

wardenDocuments :: TestTree
wardenDocuments = testGroup "The Warden: from documents to a decision"
  [ testCase "A decision is a pure function of its documents: order and copies change no byte" $ do
      seven  <- sevenCoils
      policy <- BS.readFile policyFile
      let asking dossiers = W.Documents { subject = "coil-A", reference = Just "coil-B", policy = policy, dossiers = dossiers }
          decision = WireDecision.encode . W.decideDocuments . asking
          briefing = WireBrief.encode . W.decideDocuments . asking
      decision (reverse seven)        @?= decision seven
      decision (seven ++ take 3 seven) @?= decision seven
      briefing (reverse seven)        @?= briefing seven

  , testCase "No decision is not an undetermined one" $ do
      seven  <- sevenCoils
      policy <- BS.readFile policyFile
      let obstaclesTo subject reference policyBytes dossiers =
            case W.decideDocuments W.Documents { subject = subject, reference = reference, policy = policyBytes, dossiers = dossiers } of
              W.Made _       -> []
              W.NotMade none -> NE.toList none.obstacles
      obstaclesTo "coil-A" Nothing policy seven @?= []
      obstaclesTo "coil-Z" Nothing policy seven @?= [W.NoDossierAboutSubject]
      obstaclesTo "coil-A" Nothing policy ["not a dossier"] @?= [W.NoDossierAboutSubject]
      obstaclesTo "coil-A" (Just "coil-A") policy seven @?= [W.ReferenceIsSubject]
      obstaclesTo "coil-A" Nothing (policy <> "x") seven @?= [W.PolicyUnreadable "content after the end of the document"]
      obstaclesTo "coil-A" Nothing (replaceText "\"when\": { \"standing\": [\"rejected\"] }" "\"when\": {}" policy) seven
        @?= [W.PolicyRefused (W.UnconditionalRow "1" :| [])]
      -- Every obstacle is reported, not only the first.
      length (obstaclesTo "coil-Z" Nothing "{}" seven) @?= 2

  , testCase "The decision on the wire: a ruling, the case once, and one record per row" $ do
      seven  <- sevenCoils
      policy <- BS.readFile policyFile
      let bytes = WireDecision.encode (W.decideDocuments W.Documents
                    { subject = "coil-A", reference = Just "coil-B", policy = policy, dossiers = seven })
      value <- either (assertFailure . Text.unpack) pure (strictValue (LazyBytes.toStrict bytes))
      sort (keysOf value) @?= sort
        [ "decision", "outcome", "policy", "act", "subject", "reference", "dossiers"
        , "ruling", "to", "possibly", "case", "rows" ]
      (value .> "ruling", value .> "to")
        @?= (J.String "referred", J.toJSON ["the board" :: Text, "the head rigger"])
      value .> "case" .> "against_reference"
        @?= J.object [ ("answer", J.String "mixed"), ("axes", J.toJSON ["mass" :: Text, "strength"]) ]
      -- Only the flags the policy asks about are written.
      value .> "case" .> "flags" @?= J.object [ ("heavy", J.object [("answer", J.String "fired")]) ]
      -- One record per row, in the policy's order.
      [ row .> "id" | J.Array rows <- [value .> "rows"], row <- toList rows ]
        @?= map J.String ["1", "2", "3", "4", "5", "6"]

  , testCase "The brief for G: who was asked, and the requirement, the report and its source" $ do
      seven  <- sevenCoils
      policy <- BS.readFile policyFile
      let bytes = WireBrief.encode (W.decideDocuments W.Documents
                    { subject = "coil-G", reference = Nothing, policy = policy, dossiers = seven })
          text  = decodeUtf8 (LazyBytes.toStrict bytes)
          has needle = Text.isInfixOf needle text
      value <- either (assertFailure . Text.unpack) pure (strictValue (LazyBytes.toStrict bytes))
      sort (keysOf value) @?= sort
        [ "brief", "outcome", "policy", "act", "subject", "dossiers"
        , "ruling", "to", "possibly", "case", "rows", "look_at" ]
      filter (not . has)
        [ "\"to\":[\"the stores officer\"]"
        , "\"look_at\":[{\"question\":\"standing\",\"answer\":\"unresolved\""
        , "\"owed\":[{\"probe\":\"tensile\",\"status\":\"undischarged\",\"reasons\":[{\"reason\":\"inconclusive\"}]}]"
        , "\"source\":\"lab:pull-frame\""
        , "\"finding\":\"inconclusive\"" ]
        @?= []
      -- The brief for A shows the author's note beside the row, and the rival.
      let forA = decodeUtf8 (LazyBytes.toStrict (WireBrief.encode (W.decideDocuments W.Documents
                   { subject = "coil-A", reference = Nothing, policy = policy, dossiers = seven })))
      filter (not . (`Text.isInfixOf` forA))
        [ "\"note\":\"Is the extra weight acceptable on the long pitches?\""
        , "\"rivals\":[{\"subject\":\"coil-B\",\"ahead_on\":[\"strength\"],\"behind_on\":[\"mass\"]}]"
        , "{\"question\":\"flag\",\"flag\":\"heavy\",\"answer\":\"fired\""
        , "\"observations\":{\"mass.g_per_m\":76}" ]
        @?= []

  , testCase "Every question has its exhibit, quoted as the dossier or the explanation writes it" $ do
      seven    <- sevenCoils
      standard <- BS.readFile standardFile
      let -- P-1 written against another standard instead.
          against other = replaceText (digestHex (digestOf standard)) (digestHex (digestOf other))
          briefFor revise coil reference dossiers = do
            made <- deciding revise coil reference dossiers
            pure (decodeUtf8 (LazyBytes.toStrict (WireBrief.encode (W.Made made))))
          lacking text = filter (not . (`Text.isInfixOf` text))
          comparing = withRow "{ \"id\": \"c\", \"outcome\": \"refer\", \"to\": \"the board\", \"when\": { \"against_reference\": [\"mixed\", \"behind\", \"not_compared\"] } }"
          counting  = withRow "{ \"id\": \"i\", \"outcome\": \"refer\", \"to\": \"the clerk\", \"when\": { \"inputs\": [\"incomplete\"] } }"
          placing   = withRow "{ \"id\": \"s\", \"outcome\": \"refer\", \"to\": \"the board\", \"when\": { \"standing\": [\"unplaced\"], \"cohort\": [\"set_apart\"] } }"
                    . withRow "{ \"id\": \"a\", \"outcome\": \"refer\", \"to\": \"the board\", \"when\": { \"cohort\": [\"set_apart\"] } }"
      -- Dominated: what dominates it, and where.
      dominated <- briefFor (\policy -> policy) "C" Nothing seven
      lacking dominated
        [ "{\"question\":\"cohort\",\"answer\":\"dominated\",\"axes\":[\"mass\",\"strength\"]"
        , "\"dominated_by\":[{\"subject\":\"coil-A\",\"better_on\":[\"strength\"],\"equal_on\":[\"mass\"]}]" ] @?= []
      -- Rejected: the terminal rule that fired, and its probe's entry.
      rejected <- briefFor (\policy -> policy) "F" Nothing seven
      lacking rejected
        [ "\"classification\":\"reject\",\"fired\":[{\"id\":\"too-weak\",\"probe\":\"tensile\",\"role\":\"terminal\",\"outcome\":\"fired\"}]"
        , "\"probes\":[{\"id\":\"tensile\",\"evidence\":{\"status\":\"admitted\"" ] @?= []
      -- Eligibility: every requirement, and how it was discharged.
      alone <- briefFor (\policy -> policy) "D" Nothing =<< mapM coilDossier ["D"]
      lacking alone
        [ "{\"question\":\"eligibility\",\"answer\":\"substantive\""
        , "{\"probe\":\"sheath-slip\",\"status\":\"discharged\",\"by\":\"inapplicability\"}"
        , "{\"question\":\"cohort\",\"answer\":\"only_candidate\"" ] @?= []
      -- The reference: both sets of values, and where each is ahead.
      mixed <- briefFor comparing "A" (Just "B") seven
      lacking mixed
        [ "{\"question\":\"against_reference\",\"answer\":\"mixed\",\"reference\":\"coil-B\",\"axes\":[\"mass\",\"strength\"]"
        , "\"ahead_on\":[\"strength\"],\"behind_on\":[\"mass\"],\"equal_on\":[]" ] @?= []
      absent <- briefFor comparing "A" (Just "Z") seven
      lacking absent [ "\"answer\":\"not_compared\",\"reference\":\"coil-Z\",\"reason\":\"reference_absent\"}" ] @?= []
      -- The inputs: what could not be used.
      spoiled <- briefFor counting "A" Nothing ("not a dossier" : seven)
      lacking spoiled [ "{\"question\":\"inputs\",\"answer\":\"incomplete\",\"unusable\":[{\"sha256\":\"", "\"reason\":\"unreadable\"" ] @?= []
      -- Set apart: the others, which are not in its partition.
      revisedBytes <- pure (revisedStandard standard)
      apart <- briefFor (placing . against revisedBytes) "D" Nothing =<< mapM revised ["A", "B", "C", "D"]
      lacking apart [ "{\"question\":\"cohort\",\"answer\":\"set_apart\",\"axes\":[\"mass\",\"strength\"]", "\"set_apart_from\":[\"coil-A\",\"coil-B\",\"coil-C\"]" ] @?= []
      -- Out of scope: nothing was asked, and the standards are what to look at.
      elsewhere <- briefFor (\policy -> policy) "A" Nothing =<< mapM revised ["A"]
      lacking elsewhere
        [ "\"ruling\":\"out_of_scope\",\"case\":{\"standards\":[{\"sha256\":\"" <> digestHex (digestOf revisedBytes) <> "\"}]},\"rows\":[]"
        , "\"look_at\":[{\"question\":\"standard\",\"policy_lists\":[{\"sha256\":\"" <> digestHex (digestOf standard) <> "\"}]}]" ] @?= []
      -- A flag nobody recorded: the brief says so, and shows the row it left open.
      unknown <- briefFor (withRow row7) "A" Nothing seven
      lacking unknown
        [ "\"ruling\":\"undetermined\",\"cause\":\"not_established\",\"open\":[\"7\"]"
        , "{\"question\":\"flag\",\"flag\":\"frayed\",\"not_established\":\"no_such_rule\"" ] @?= []

  , testCase "One line for whoever is watching, and a document either way" $ do
      seven  <- sevenCoils
      policy <- BS.readFile policyFile
      let asking subject revise = W.decideDocuments W.Documents
            { subject = subject, reference = Nothing, policy = revise policy, dossiers = seven }
      map Warden.summary
        [ asking "coil-A" (\written' -> written'), asking "coil-C" (\written' -> written')
        , asking "coil-A" (withRow row7), asking "coil-B" (withRow row9 . withoutRow6 . withRow row8)
        , asking "coil-Z" (\written' -> written') ]
        @?= [ "coil-A: referred to the board, the head rigger"
            , "coil-C: forbidden"
            , "coil-A: undetermined (not established; open: 7)"
            -- Row 4 applies, and row 9 is open: a possible recipient, kept apart.
            , "coil-B: referred to the board (and possibly the stores officer)"
            , "no decision (1 obstacle(s); see the document)" ]
      let none    = asking "coil-Z" (replaceText "\"when\": { \"standing\": [\"rejected\"] }" "\"when\": {}")
          written' = decodeUtf8 (LazyBytes.toStrict (WireDecision.encode none))
      filter (not . (`Text.isInfixOf` written'))
        [ "\"outcome\":\"not_decided\""
        , "{\"obstacle\":\"policy_refused\",\"problems\":[{\"problem\":\"unconditional_row\",\"row\":\"1\"}]}"
        , "{\"obstacle\":\"no_dossier_about_subject\"}" ] @?= []
      Text.isPrefixOf "{\"brief\":\"warden-brief/v1\",\"outcome\":\"not_decided\"" (decodeUtf8 (LazyBytes.toStrict (WireBrief.encode none))) @?= True

  , testCase "The Warden's command line" $ do
      let given = ["--policy", "p.json", "--subject", "coil-A", "a.json", "--against", "coil-B", "b.json"]
          asked = Warden.Options { policy = "p.json", subject = "coil-A", against = Just "coil-B", output = Nothing, dossiers = ["a.json", "b.json"] }
      Warden.parseArguments ("decide" : given) @?= Right (Warden.Decide asked)
      Warden.parseArguments ("brief" : given ++ ["-o", "out.json"]) @?= Right (Warden.WriteBrief asked { Warden.output = Just "out.json" })
      Warden.parseArguments ["help"] @?= Right Warden.Help
      filter (isRight . Warden.parseArguments)
        [ [], ["gate"], ["decide"]
        , ["decide", "--subject", "s", "a.json"]                                      -- no policy
        , ["decide", "--policy", "p.json", "a.json"]                                  -- no subject
        , ["decide", "--policy", "p.json", "--subject", "s"]                          -- no dossier
        , ["decide", "--policy", "p.json", "--subject", "s", "--against", "s", "a.json"]
        , ["decide", "--policy", "p.json", "--subject", "s", "--fail-on", "forbidden", "a.json"]
        ]
        @?= []
  ]

-- Properties ------------------------------------------------------------------------------

genFinding :: (Bounded a, Enum a) => Gen (W.Finding a)
genFinding = frequency
  [ (6, W.Established <$> elements [minBound .. maxBound])
  , (1, pure W.DoesNotArise)
  , (2, W.NotEstablished <$> elements [minBound .. maxBound]) ]

flagNames :: [Text]
flagNames = ["f", "g"]

genWardenCase :: Gen W.Case
genWardenCase = do
  standing    <- genFinding
  eligibility <- genFinding
  cohort      <- genFinding
  reference   <- genFinding
  recorded    <- sublistOf flagNames
  flags       <- mapM (\name -> (,) name <$> genFinding) recorded
  inputs      <- genFinding
  pure plainCase
    { W.standing = standing, W.eligibility = eligibility, W.cohort = cohort, W.reference = reference
    , W.flags = Map.fromList flags, W.inputs = inputs }

-- The same case with every unknown settled one way or another.
genSettled :: W.Case -> Gen W.Case
genSettled found = do
  standing    <- settle found.standing
  eligibility <- settle found.eligibility
  cohort      <- settle found.cohort
  reference   <- settle found.reference
  flags       <- mapM (\name -> (,) name <$> settle (W.flagOf name found)) flagNames
  inputs      <- settle found.inputs
  pure found
    { W.standing = standing, W.eligibility = eligibility, W.cohort = cohort, W.reference = reference
    , W.flags = Map.fromList flags, W.inputs = inputs }
  where
    settle :: (Bounded a, Enum a) => W.Finding a -> Gen (W.Finding a)
    settle (W.NotEstablished _) = oneof [ W.Established <$> elements [minBound .. maxBound], pure W.DoesNotArise ]
    settle settled              = pure settled

genAnswers :: (Bounded a, Enum a) => Gen (NonEmpty a)
genAnswers = (\answers -> NE.fromList answers) <$> (sublistOf [minBound .. maxBound] `suchThat` (not . null))

genWardenRow :: Gen W.Outcome -> Text -> Gen W.Row
genWardenRow genOutcome name = do
  outcome    <- genOutcome
  conditions <- (sublistOf =<< sequence
    [ W.StandingIn <$> genAnswers, W.EligibilityIn <$> genAnswers, W.CohortIn <$> genAnswers
    , W.ReferenceIn <$> genAnswers, W.FlagIn "f" <$> genAnswers, W.FlagIn "g" <$> genAnswers
    , W.InputsIn <$> genAnswers ]) `suchThat` (not . null)
  pure (wardenRow name outcome conditions)

genAnyOutcome :: Gen W.Outcome
genAnyOutcome = elements [W.Permit, W.Permit, W.Forbid, W.Refer "x", W.Refer "y"]

genRows :: Gen [W.Row]
genRows = do
  count <- choose (1, 5 :: Int)
  mapM (\index -> genWardenRow genAnyOutcome (Text.pack ("row" ++ show index))) [1 .. count]

admitting :: [W.Row] -> (W.AdmittedPolicy -> Property) -> Property
admitting rows check =
  either (\problems -> counterexample (show problems) False) check (W.admit "accept" [named "S-1"] rows)

kindOf :: W.Ruling -> String
kindOf W.OutOfScope       = "out of scope"
kindOf W.Forbidden        = "forbidden"
kindOf (W.Referred _ _)   = "referred"
kindOf W.Permitted        = "permitted"
kindOf (W.Undetermined _) = "undetermined"

wardenProperties :: TestTree
wardenProperties = testGroup "The Warden: properties of a decision"
  [ testProperty "A ruling does not rest on anything unknown: settle every unknown, and it stands" $
      forAll genRows $ \rows -> forAll genWardenCase $ \found -> forAll (genSettled found) $ \settled ->
        admitting rows $ \policy ->
          let before = (W.decide policy found).ruling
              after  = (W.decide policy settled).ruling
          in case before of
               W.Undetermined _            -> counterexample "nothing was ruled" True
               W.Referred confirmed _      -> case after of
                 W.Referred still _ -> counterexample (show (before, after)) (all (`elem` NE.toList still) (NE.toList confirmed))
                 _                  -> counterexample (show (before, after)) False
               _                           -> after === before

  , testProperty "Undetermined for want of an answer names open rows, and settling them all leaves none" $
      forAll genRows $ \rows -> forAll genWardenCase $ \found -> forAll (genSettled found) $ \settled ->
        admitting rows $ \policy ->
          let decision = W.decide policy found
              states   = rowStates decision
          in conjoin
               [ case decision.ruling of
                   W.Undetermined (W.NotSettled open) -> conjoin [ lookup row states === Just W.Open | row <- NE.toList open ]
                   _                                  -> counterexample "" True
               , filter ((== W.Open) . snd) (rowStates (W.decide policy settled)) === []
               ]

  , testProperty "Silence is never assent: nothing is permitted unless a permit row applies" $
      forAll genRows $ \rows -> forAll genWardenCase $ \found ->
        admitting rows $ \policy ->
          let decision = W.decide policy found
              permits  = [ one.row.id | one <- decision.rows, one.row.outcome == W.Permit, one.state == W.Applies ]
          in (decision.ruling == W.Permitted) === (not (null permits)
               && null [ () | one <- decision.rows, one.row.outcome /= W.Permit, one.state /= W.DoesNotApply ])

  , testProperty "Adding a forbid or a refer row never permits more" $
      forAll genRows $ \rows -> forAll genWardenCase $ \found ->
        forAll (genWardenRow (elements [W.Forbid, W.Refer "z"]) "added") $ \added ->
          admitting rows $ \policy -> admitting (rows ++ [added]) $ \stricter ->
            let before = (W.decide policy found).ruling
                after  = (W.decide stricter found).ruling
            in counterexample (show (before, after)) (after /= W.Permitted || before == W.Permitted)

  , testProperty "A row applies only when every condition holds, and a failure outweighs an unknown" $
      forAll genRows $ \rows -> forAll genWardenCase $ \found ->
        admitting rows $ \policy -> conjoin
          [ one.state === (if W.Fails `elem` verdicts then W.DoesNotApply
                           else if W.Unsettled `elem` verdicts then W.Open
                           else W.Applies)
          | one <- (W.decide policy found).rows
          , let verdicts = map (W.holds found) one.row.conditions ]

  , testProperty "The order the rows are written in changes no ruling" $
      forAll genRows $ \rows -> forAll (shuffle rows) $ \shuffled -> forAll genWardenCase $ \found ->
        admitting rows $ \policy -> admitting shuffled $ \reordered ->
          kindOf (W.decide reordered found).ruling === kindOf (W.decide policy found).ruling
  ]

-- The bot ---------------------------------------------------------------------------------

continuationFile :: FilePath
continuationFile = "fixtures/by-hand/continuation.json"

-- C-1, the storekeeper's card by the door, as values.
doorRulings :: B.Rulings
doorRulings = holdingReferralsFor []

-- C-1, with a referral also held for the parties given.
holdingReferralsFor :: [Text] -> B.Rulings
holdingReferralsFor parties = B.Rulings
  { permitted = B.ThenGoOn, forbidden = B.ThenStop, referred = B.ThenHold parties
  , outOfScope = B.ThenHold ["the board"], undetermined = B.ThenHold ["the board"] }

doorParties :: Map Text [Text]
doorParties = Map.fromList
  [ ("the board", ["ines", "tomas"]), ("the head rigger", ["rosa"]), ("the stores officer", ["sam"]) ]

continuationOf :: B.Rulings -> Map Text [Text] -> IO B.AdmittedContinuation
continuationOf rulings parties =
  either (\problems -> assertFailure ("continuation policy refused: " ++ show problems)) pure (B.admit rulings parties)

thisDecision, anotherDecision :: Digest
thisDecision    = named "this decision"
anotherDecision = named "another decision"

approving :: Text -> B.Approval
approving who = B.Approval { by = who, decision = thisDecision }

-- C-1 applied to a ruling, with these approvals.
atTheDoor :: B.Ruling -> [B.Approval] -> IO B.Signal
atTheDoor ruling approvals = do
  card <- continuationOf doorRulings doorParties
  pure (B.signal card thisDecision ruling approvals)

toBoardAndRigger :: B.Ruling
toBoardAndRigger = B.Referred ("the board" :| ["the head rigger"]) []

-- Each party a hold is for, with who approved.
answeredIn :: B.Signal -> [(Text, [Text])]
answeredIn given = [ (one.party, one.approvedBy) | one <- given.held ]

namedHow :: B.Signal -> [(Text, [B.Origin])]
namedHow given = [ (one.party, one.origins) | one <- given.held ]

botCore :: TestTree
botCore = testGroup "The bot: a continuation policy applied to a ruling"
  [ testCase "Each ruling is looked up on the card" $ do
      card <- continuationOf doorRulings doorParties
      map (\ruling -> (B.signal card thisDecision ruling []).says)
          [B.Permitted, B.Forbidden, toBoardAndRigger, B.OutOfScope, B.Undetermined]
        @?= [B.GoOn, B.Stop, B.Hold, B.Hold, B.Hold]

  , testCase "Go on and stop are final: no approval changes either" $ do
      permitted <- atTheDoor B.Permitted [approving "ines", approving "rosa"]
      forbidden <- atTheDoor B.Forbidden [approving "ines", approving "rosa"]
      (permitted.continuation, permitted.held) @?= (B.GoOn, [])
      (forbidden.continuation, forbidden.held) @?= (B.Stop, [])
      map snd forbidden.weighed @?= [B.NothingHeld, B.NothingHeld]

  , testCase "A hold is for every party the decision refers to, and is released when each has answered" $ do
      nobody <- atTheDoor toBoardAndRigger []
      first  <- atTheDoor toBoardAndRigger [approving "ines"]
      both   <- atTheDoor toBoardAndRigger [approving "ines", approving "rosa"]
      [nobody.continuation, first.continuation, both.continuation] @?= [B.Hold, B.Hold, B.GoOn]
      map B.awaited [nobody, first, both] @?= [["the board", "the head rigger"], ["the head rigger"], []]
      -- A hold that was released still says it was a hold.
      both.says @?= B.Hold
      answeredIn both @?= [("the board", ["ines"]), ("the head rigger", ["rosa"])]

  , testCase "Anyone listed for a party answers for it, and the same person twice is once" $ do
      given <- atTheDoor toBoardAndRigger [approving "tomas", approving "rosa", approving "tomas", approving "ines"]
      given.continuation @?= B.GoOn
      answeredIn given @?= [("the board", ["tomas", "ines"]), ("the head rigger", ["rosa"])]

  , testCase "A party possibly referred to is waited on as well, and is kept apart" $ do
      given <- atTheDoor (B.Referred ("the stores officer" :| []) ["the head rigger"]) [approving "sam"]
      namedHow given @?= [("the stores officer", [B.Confirmed]), ("the head rigger", [B.Possible])]
      (given.continuation, B.awaited given) @?= (B.Hold, ["the head rigger"])

  , testCase "The card's own parties are added to the decision's, and a party named twice is held for once" $ do
      card <- continuationOf (holdingReferralsFor ["the board", "the stores officer"]) doorParties
      let given = B.signal card thisDecision toBoardAndRigger [approving "ines", approving "rosa"]
      namedHow given @?=
        [ ("the board", [B.Confirmed, B.Named]), ("the head rigger", [B.Confirmed]), ("the stores officer", [B.Named]) ]
      (given.continuation, B.awaited given) @?= (B.Hold, ["the stores officer"])

  , testCase "A ruling that names nobody is held for the parties the card names" $ do
      given <- atTheDoor B.OutOfScope [approving "rosa", approving "tomas"]
      namedHow given @?= [("the board", [B.Named])]
      given.continuation @?= B.GoOn
      map snd given.weighed @?= [B.AnswersForNoParty, B.CountedFor ("the board" :| [])]

  , testCase "Someone who answers for two parties answers for both with one approval" $ do
      card <- continuationOf doorRulings (Map.insert "the head rigger" ["rosa", "ines"] doorParties)
      let given = B.signal card thisDecision toBoardAndRigger [approving "ines"]
      given.continuation @?= B.GoOn
      map snd given.weighed @?= [B.CountedFor ("the board" :| ["the head rigger"])]

  , testCase "An approval of another decision counts for nothing" $ do
      given <- atTheDoor toBoardAndRigger [B.Approval { by = "ines", decision = anotherDecision }, approving "rosa"]
      map snd given.weighed @?= [B.AnotherDecision, B.CountedFor ("the head rigger" :| [])]
      (given.continuation, B.awaited given) @?= (B.Hold, ["the board"])
      -- And is said to be so where nothing is held, too.
      settled <- atTheDoor B.Permitted [B.Approval { by = "ines", decision = anotherDecision }]
      map snd settled.weighed @?= [B.AnotherDecision]

  , testCase "A party nobody is listed for cannot be answered for" $ do
      given <- atTheDoor (B.Referred ("the rope-maker" :| []) []) [approving "ines", approving "the rope-maker"]
      [ (one.party, one.answerers) | one <- given.held ] @?= [("the rope-maker", [])]
      given.continuation @?= B.Hold
      map snd given.weighed @?= [B.AnswersForNoParty, B.AnswersForNoParty]

  , testCase "People's names are compared without regard to case, and parties' names exactly" $ do
      given <- atTheDoor toBoardAndRigger [approving "INES", approving "Rosa"]
      given.continuation @?= B.GoOn
      other <- atTheDoor (B.Referred ("The Board" :| []) []) [approving "ines"]
      (other.continuation, [ one.answerers | one <- other.held ]) @?= (B.Hold, [[]])
  ]

minimalContinuation :: ByteString
minimalContinuation =
  "{\"continuation_policy\":\"assaybot-continuation-policy/v1\",\"rulings\":{\"permitted\":{\"then\":\"go_on\"},\"forbidden\":{\"then\":\"stop\"},\"referred\":{\"then\":\"hold\"},\"out_of_scope\":{\"then\":\"stop\"},\"undetermined\":{\"then\":\"hold\",\"for\":[\"p\"]}},\"parties\":{\"p\":[\"a\"]}}"

botPolicies :: TestTree
botPolicies = testGroup "The bot: continuation policies"
  [ testCase "The worked example's continuation policy is C-1, and is admitted" $ do
      card <- either (assertFailure . Text.unpack) pure . WireContinuation.decode =<< BS.readFile continuationFile
      card @?= WireContinuation.Written { rulings = doorRulings, parties = doorParties }
      isRight (B.admit card.rulings card.parties) @?= True

  , testCase "A continuation policy is read strictly, and no ruling has a default" $ do
      isRight (WireContinuation.decode minimalContinuation) @?= True
      let broken =
            [ replaceText "\"parties\":" "\"note\":\"\",\"parties\":" minimalContinuation
            , replaceText "assaybot-continuation-policy/v1" "assaybot-continuation-policy/v2" minimalContinuation
            , replaceText "\"permitted\":{\"then\":\"go_on\"}," "" minimalContinuation
            , replaceText "\"forbidden\":" "\"not_decided\":{\"then\":\"stop\"},\"forbidden\":" minimalContinuation
            , replaceText "{\"then\":\"go_on\"}" "{\"then\":\"go_on\",\"for\":[\"p\"]}" minimalContinuation
            , replaceText "{\"then\":\"go_on\"}" "{\"then\":\"proceed\"}" minimalContinuation
            , replaceText "{\"then\":\"go_on\"}" "\"go_on\"" minimalContinuation
            , replaceText "\"for\":[\"p\"]" "\"for\":\"p\"" minimalContinuation
            , replaceText "{\"p\":[\"a\"]}" "{\"p\":\"a\"}" minimalContinuation
            , replaceText "{\"p\":[\"a\"]}" "{\"p\":[\"a\"],\"p\":[\"b\"]}" minimalContinuation
            , minimalContinuation <> "x"
            ]
      filter (isRight . WireContinuation.decode) broken @?= []

  , testCase "A hold is for someone: admission refuses one that nobody could release" $ do
      let refusing rulings parties = either NE.toList (const []) (B.admit rulings parties)
          holding undetermined = B.Rulings
            { permitted = B.ThenGoOn, forbidden = B.ThenStop, referred = B.ThenHold []
            , outOfScope = B.ThenStop, undetermined = undetermined }
      refusing doorRulings doorParties @?= []
      -- A referral names its own parties; nothing else does.
      refusing (holding (B.ThenHold [])) doorParties @?= [B.HoldForNobody B.WhenUndetermined]
      refusing (holding (B.ThenHold ["the rope-maker"])) doorParties @?= [B.NobodyAnswersFor "the rope-maker"]
      refusing (holding (B.ThenHold ["the board"])) (Map.insert "the rope-maker" [] doorParties)
        @?= [B.NobodyAnswersFor "the rope-maker"]
      refusing (holding (B.ThenHold [""])) doorParties @?= [B.UnnamedParty]
      refusing (holding B.ThenStop) (Map.insert "" ["ines"] doorParties) @?= [B.UnnamedParty]
      refusing (holding B.ThenStop) (Map.insert "the board" ["ines", ""] doorParties) @?= [B.UnnamedAnswerer "the board"]
      -- Every problem is reported, not only the first.
      length (refusing (holding (B.ThenHold [])) (Map.fromList [("", []), ("q", [""])])) @?= 4
  ]

-- Comments, as GitHub lists them ------------------------------------------------------

-- A comment: its number, its author if GitHub names one, what it
-- says, and whether it was edited.
githubComment :: Integer -> Maybe Text -> Text -> Bool -> J.Value
githubComment number author body edited =
  J.object
    [ ("id", J.toJSON number)
    , ("user", maybe J.Null (\login -> J.object [("login", J.String login)]) author)
    , ("body", J.String body)
    , ("created_at", J.String "2026-03-02T09:14:00Z")
    , ("updated_at", J.String (if edited then "2026-03-02T10:02:00Z" else "2026-03-02T09:14:00Z"))
    , ("html_url", J.String "https://example.invalid/a-field-this-does-not-read")
    ]

approveLine :: Digest -> Text
approveLine digest = "/assaybot approve " <> digestHex digest

-- An approval of a decision, in a comment of its own, not edited.
approvalBy :: Integer -> Text -> Digest -> J.Value
approvalBy number author digest = githubComment number (Just author) (approveLine digest) False

commentList :: [J.Value] -> ByteString
commentList = LazyBytes.toStrict . J.encode

saying :: Text -> [GitHub.Said]
saying body = GitHub.said GitHub.Comment { id = 1, author = Just "ines", body = body, edited = False }

botComments :: TestTree
botComments = testGroup "The bot: approvals as they are given on GitHub"
  [ testCase "A line whose first word is the command word is addressed to the bot, and no other is" $ do
      let hex = digestHex thisDecision
      saying ("/assaybot approve " <> hex) @?= [GitHub.Approve thisDecision]
      saying ("  /assaybot   approve\t" <> hex <> "  ") @?= [GitHub.Approve thisDecision]
      saying ("Looks right to me.\r\n\r\n/assaybot approve " <> hex <> "\r\n") @?= [GitHub.Approve thisDecision]
      saying ("/assaybot approve " <> Text.toUpper hex) @?= [GitHub.Approve thisDecision]
      -- Quoting a command, or mentioning one, gives none.
      saying ("> /assaybot approve " <> hex) @?= []
      saying ("I would say /assaybot approve " <> hex) @?= []
      saying ("`/assaybot approve " <> hex <> "`") @?= []
      saying ("/assaybotapprove " <> hex) @?= []
      saying "Nothing to do with it." @?= []
      -- Each line is read.
      saying ("/assaybot approve " <> hex <> "\n/assaybot approve " <> digestHex anotherDecision)
        @?= [GitHub.Approve thisDecision, GitHub.Approve anotherDecision]

  , testCase "A decision is named by its whole digest, and by nothing shorter" $ do
      let hex = digestHex thisDecision
      saying "/assaybot approve" @?= [GitHub.NotUnderstood]
      saying ("/assaybot approve " <> Text.take 12 hex) @?= [GitHub.NotUnderstood]
      saying ("/assaybot approve " <> hex <> " please") @?= [GitHub.NotUnderstood]
      saying ("/assaybot approved " <> hex) @?= [GitHub.NotUnderstood]
      saying ("/assaybot reject " <> hex) @?= [GitHub.NotUnderstood]
      saying "/assaybot" @?= [GitHub.NotUnderstood]

  , testCase "Comments are read as GitHub lists them, and fields not used are passed over" $ do
      let bytes = commentList
            [ githubComment 7 (Just "ines") "one" False
            , githubComment 8 Nothing "two" False
            , githubComment 9 (Just "rosa") "three" True ]
      GitHub.decode bytes @?= Right
        [ GitHub.Comment { id = 7, author = Just "ines", body = "one", edited = False }
        , GitHub.Comment { id = 8, author = Nothing, body = "two", edited = False }
        , GitHub.Comment { id = 9, author = Just "rosa", body = "three", edited = True } ]
      -- A comment with no text says nothing.
      fmap (map (\comment -> comment.body))
           (GitHub.decode "[{\"id\":1,\"user\":{\"login\":\"ines\"},\"created_at\":\"t\",\"updated_at\":\"t\"}]")
        @?= Right [""]
      GitHub.decode "[]" @?= Right []

  , testCase "Each comment is read once, in the order of its number, whatever order the list is in" $ do
      let one = githubComment 7 (Just "ines") "one" False
          two = githubComment 8 (Just "rosa") "two" False
      GitHub.decode (commentList [two, one, two]) @?= GitHub.decode (commentList [one, two])
      -- Two entries with one number that differ: nothing chooses between them.
      isLeft (GitHub.decode (commentList [one, githubComment 7 (Just "ines") "another" False])) @?= True

  , testCase "A list that does not say what is needed is refused" $ do
      let unreadable =
            [ "{}"
            , "[{\"user\":{\"login\":\"ines\"},\"body\":\"\",\"created_at\":\"t\",\"updated_at\":\"t\"}]"
            -- Without both times there is no telling whether it was edited.
            , "[{\"id\":1,\"user\":{\"login\":\"ines\"},\"body\":\"\",\"created_at\":\"t\"}]"
            , "[{\"id\":1,\"user\":{\"login\":\"ines\"},\"body\":\"\",\"updated_at\":\"t\"}]"
            , "[{\"id\":\"1\",\"user\":{\"login\":\"ines\"},\"body\":\"\",\"created_at\":\"t\",\"updated_at\":\"t\"}]"
            , "[{\"id\":1,\"user\":\"ines\",\"body\":\"\",\"created_at\":\"t\",\"updated_at\":\"t\"}]"
            , "[] []"
            ]
      filter (isRight . GitHub.decode) unreadable @?= []
  ]

-- By hand: the seven coils at the door ------------------------------------------------

{-
A coil at the door: P-1 and C-1, each revised, the question, and the
comments. The comments are written once the decision's digest is
known, as they are in life: nobody can approve a decision before it
is made.
-}
atDoor :: (ByteString -> ByteString) -> (ByteString -> ByteString) -> String -> Maybe String -> [ByteString]
       -> (Digest -> [J.Value]) -> IO B.Result
atDoor revisePolicy reviseContinuation coil reference dossiers commenting = do
  policy <- revisePolicy <$> BS.readFile policyFile
  card   <- reviseContinuation <$> BS.readFile continuationFile
  let asking comments = B.signalDocuments B.Documents
        { continuation = card, comments = comments
        , subject = Text.pack ("coil-" ++ coil), reference = fmap (Text.pack . ("coil-" ++)) reference
        , policy = policy, dossiers = dossiers }
  pure (asking (Just (commentList (commenting (decisionNamed (asking Nothing))))))

decisionNamed :: B.Result -> Digest
decisionNamed (B.Given given)   = given.decision
decisionNamed (B.NotGiven none) = none.decision

signalled :: B.Result -> IO B.Signalled
signalled (B.Given given)   = pure given
signalled (B.NotGiven none) = assertFailure ("no signal: " ++ show none.obstacles)

-- Under P-1 and C-1 as they stand.
doorCase :: String -> Maybe String -> [ByteString] -> (Digest -> [J.Value]) -> IO B.Signalled
doorCase coil reference dossiers commenting =
  signalled =<< atDoor (\policy -> policy) (\card -> card) coil reference dossiers commenting

-- What each command came to, by the number of its comment.
cameTo :: B.Signalled -> [(Integer, B.Came)]
cameTo given = [ (one.comment, one.came) | one <- given.commands ]

setAside :: B.SetAside -> B.Came
setAside = B.SetAside

-- A policy that lists another standard than the one the coils were
-- assessed under.
underAnotherStandard :: ByteString -> ByteString
underAnotherStandard =
  replaceText "cc7ccc18bd4ce9494c2a328421217cdd882afe968e292a3d49bda5b5d783bab1"
              "0000000000000000000000000000000000000000000000000000000000000000"

rowRopeMaker :: Text
rowRopeMaker = "{ \"id\": \"7\", \"outcome\": \"refer\", \"to\": \"the rope-maker\", \"when\": { \"flags\": { \"frayed\": [\"fired\"] } } }"

botByHand :: TestTree
botByHand = testGroup "The bot: by hand (assaybot.md, the seven coils at the door)"
  [ testCase "B alone is permitted, and goes on with nobody asked" $ do
      b     <- coilDossier "B"
      given <- doorCase "B" Nothing [b] (const [])
      (given.made.decision.ruling, given.found.continuation, given.found.held) @?= (W.Permitted, B.GoOn, [])

  , testCase "C is forbidden, and stops whoever approves" $ do
      seven <- sevenCoils
      given <- doorCase "C" Nothing seven (\decision -> [approvalBy 1 "rosa" decision, approvalBy 2 "ines" decision])
      (given.made.decision.ruling, given.found.continuation) @?= (W.Forbidden, B.Stop)
      cameTo given @?= [(1, setAside B.NothingToRelease), (2, setAside B.NothingToRelease)]

  , testCase "A is referred to the board and the head rigger, and holds until both have answered" $ do
      seven <- sevenCoils
      let asked = doorCase "A" (Just "B") seven
      nobody <- asked (const [])
      first  <- asked (\decision -> [approvalBy 1 "ines" decision])
      both   <- asked (\decision -> [approvalBy 1 "ines" decision, approvalBy 2 "rosa" decision])
      map (\given -> (given.found.continuation, B.awaited given.found)) [nobody, first, both]
        @?= [ (B.Hold, ["the board", "the head rigger"]), (B.Hold, ["the head rigger"]), (B.GoOn, []) ]
      cameTo both @?= [ (1, B.Counted ("the board" :| [])), (2, B.Counted ("the head rigger" :| [])) ]

  , testCase "An approval is of one decision: A beside B alone is another, and the approval does not follow" $ do
      seven <- sevenCoils
      among <- doorCase "A" (Just "B") seven (const [])
      alone <- doorCase "A" (Just "B") (take 2 seven)
                 (const [approvalBy 1 "ines" among.decision, approvalBy 2 "rosa" among.decision])
      (among.made.decision.ruling == alone.made.decision.ruling, among.decision == alone.decision) @?= (True, False)
      cameTo alone @?= [(1, setAside B.ForAnotherDecision), (2, setAside B.ForAnotherDecision)]
      alone.found.continuation @?= B.Hold

  , testCase "What does not count is set aside, each for its reason, and changes nothing" $ do
      seven <- sevenCoils
      given <- doorCase "A" (Just "B") seven $ \decision ->
        [ approvalBy 1 "ines" decision
        , approvalBy 2 "sam" decision
        , githubComment 3 (Just "rosa") (approveLine decision) True
        , githubComment 4 (Just "rosa") ("> " <> approveLine decision <> "\n\n/assaybot approved") False
        , githubComment 5 Nothing (approveLine decision) False
        ]
      cameTo given @?=
        [ (1, B.Counted ("the board" :| [])), (2, setAside B.ForNoParty), (3, setAside B.Edited)
        , (4, setAside B.NotACommand), (5, setAside B.Unattributed) ]
      (given.found.continuation, B.awaited given.found) @?= (B.Hold, ["the head rigger"])
      -- An edited comment is set aside whatever it says.
      [ one.approves | one <- given.commands ] @?= [Just given.decision, Just given.decision, Just given.decision, Nothing, Just given.decision]

  , testCase "G is referred to the stores officer, who answers for it" $ do
      seven <- sevenCoils
      given <- doorCase "G" Nothing seven (\decision -> [approvalBy 1 "sam" decision])
      (given.found.says, given.found.continuation) @?= (B.Hold, B.GoOn)

  , testCase "G, possibly also for the rope-maker, holds: C-1 lists nobody for the rope-maker" $ do
      seven <- sevenCoils
      given <- signalled =<< atDoor (withRow rowRopeMaker) (\card -> card) "G" Nothing seven
                 (\decision -> [approvalBy 1 "sam" decision])
      [ (one.party, one.origins, one.answerers, one.approvedBy) | one <- given.found.held ] @?=
        [ ("the stores officer", [B.Confirmed], ["sam"], ["sam"]), ("the rope-maker", [B.Possible], [], []) ]
      given.found.continuation @?= B.Hold

  , testCase "A under another standard is out of scope, and is held for the board" $ do
      seven  <- sevenCoils
      let asked = fmap (\given -> (given.made.decision.ruling, given.found.continuation)) . (signalled =<<)
                    . atDoor underAnotherStandard (\card -> card) "A" Nothing seven
      nobody <- asked (const [])
      rigger <- asked (\decision -> [approvalBy 1 "rosa" decision])
      board  <- asked (\decision -> [approvalBy 1 "tomas" decision])
      [nobody, rigger, board] @?= [(W.OutOfScope, B.Hold), (W.OutOfScope, B.Hold), (W.OutOfScope, B.GoOn)]

  , testCase "B alone, with P-1's permit struck, is undetermined, and is held for the board" $ do
      b     <- coilDossier "B"
      given <- signalled =<< atDoor withoutRow6 (\card -> card) "B" Nothing [b] (const [])
      (given.made.decision.ruling, given.found.continuation, B.awaited given.found)
        @?= (W.Undetermined W.NoRowApplies, B.Hold, ["the board"])

  , testCase "A card that says go on for a referral lets A go on, and one that says stop stops it" $ do
      seven <- sevenCoils
      let saysOfReferral word = replaceText "\"referred\":     { \"then\": \"hold\" }" ("\"referred\":     { \"then\": \"" <> word <> "\" }")
          asked word = fmap (\given -> given.found.continuation) . (signalled =<<)
                         $ atDoor (\policy -> policy) (saysOfReferral word) "A" (Just "B") seven
                             (\decision -> [approvalBy 1 "ines" decision, approvalBy 2 "rosa" decision])
      waved   <- asked "go_on"
      stopped <- asked "stop"
      (waved, stopped) @?= (B.GoOn, B.Stop)
  ]

botDocuments :: TestTree
botDocuments = testGroup "The bot: from documents to a signal"
  [ testCase "A signal is a pure function of its documents: order and copies change no byte" $ do
      seven  <- sevenCoils
      policy <- BS.readFile policyFile
      card   <- BS.readFile continuationFile
      let asking dossiers = WireSignal.encode (B.signalDocuments B.Documents
            { continuation = card, comments = Nothing, subject = "coil-A", reference = Just "coil-B"
            , policy = policy, dossiers = dossiers })
      asking (reverse seven)         @?= asking seven
      asking (seven ++ take 3 seven) @?= asking seven
      -- The comments are one document, named by its bytes; what is
      -- read from it does not depend on their order.
      let reading handed = fmap (\given -> (given.found, given.commands)) . signalled =<<
            atDoor (\same -> same) (\same -> same) "A" (Just "B") seven handed
          comments decision = [approvalBy 1 "ines" decision, approvalBy 2 "sam" decision, approvalBy 3 "rosa" decision]
      forwards  <- reading comments
      backwards <- reading (reverse . comments)
      twice     <- reading (\decision -> comments decision ++ comments decision)
      (backwards, twice) @?= (forwards, forwards)

  , testCase "The decision named is the one `warden decide` writes, byte for byte" $ do
      seven  <- sevenCoils
      policy <- BS.readFile policyFile
      given  <- doorCase "A" (Just "B") seven (const [])
      let decided = W.decideDocuments W.Documents
            { subject = "coil-A", reference = Just "coil-B", policy = policy, dossiers = seven }
      given.decision @?= digestOf (LazyBytes.toStrict (WireDecision.encode decided))
      kept <- BS.readFile (expectedFile "rulings/referred/decision.json")
      given.decision @?= digestOf kept

  , testCase "No signal is not a hold" $ do
      seven  <- sevenCoils
      policy <- BS.readFile policyFile
      card   <- BS.readFile continuationFile
      let obstaclesTo coil cardBytes comments =
            case B.signalDocuments B.Documents
                   { continuation = cardBytes, comments = comments, subject = coil, reference = Nothing
                   , policy = policy, dossiers = seven } of
              B.Given _       -> []
              B.NotGiven none -> NE.toList none.obstacles
      obstaclesTo "coil-A" card Nothing @?= []
      obstaclesTo "coil-Z" card Nothing @?= [B.NoDecision]
      obstaclesTo "coil-A" (card <> "x") Nothing @?= [B.ContinuationUnreadable "content after the end of the document"]
      obstaclesTo "coil-A" (replaceText "\"undetermined\": { \"then\": \"hold\", \"for\": [\"the board\"] }"
                                        "\"undetermined\": { \"then\": \"hold\" }" card) Nothing
        @?= [B.ContinuationRefused (B.HoldForNobody B.WhenUndetermined :| [])]
      [ () | B.CommentsUnreadable _ <- obstaclesTo "coil-A" card (Just "{}") ] @?= [()]
      -- Every obstacle is reported, not only the first.
      length (obstaclesTo "coil-Z" "{}" (Just "{}")) @?= 3

  , testCase "No comments, and a list of none, come to the same signal but for the document named" $ do
      seven  <- sevenCoils
      policy <- BS.readFile policyFile
      card   <- BS.readFile continuationFile
      let asking comments = B.signalDocuments B.Documents
            { continuation = card, comments = comments, subject = "coil-A", reference = Just "coil-B"
            , policy = policy, dossiers = seven }
      without <- signalled (asking Nothing)
      empty   <- signalled (asking (Just "[]"))
      (without.found, without.commands) @?= (empty.found, empty.commands)
      (without.comments, empty.comments) @?= (Nothing, Just (digestOf "[]"))

  , testCase "One line for whoever is watching, and a document either way" $ do
      seven <- sevenCoils
      b     <- coilDossier "B"
      let asked coil reference dossiers = atDoor (\policy -> policy) (\card -> card) coil reference dossiers
      lines' <- mapM (fmap Bot.summary)
        [ asked "B" Nothing [b] (const [])
        , asked "C" Nothing seven (const [])
        , asked "A" (Just "B") seven (\decision -> [approvalBy 1 "ines" decision])
        , asked "A" (Just "B") seven (\decision -> [approvalBy 1 "ines" decision, approvalBy 2 "rosa" decision])
        , asked "Z" Nothing seven (const []) ]
      lines' @?=
        [ "coil-B: go_on (permitted)"
        , "coil-C: stop (forbidden)"
        , "coil-A: hold (referred; waiting for the head rigger)"
        , "coil-A: go_on (referred; every party approved)"
        , "no signal (1 obstacle(s); see the document)" ]
      -- A card that is refused, with everything that is wrong with it,
      -- and comments that cannot be read.
      policy <- BS.readFile policyFile
      let refused = "{\"continuation_policy\":\"assaybot-continuation-policy/v1\",\"rulings\":{\"permitted\":{\"then\":\"go_on\"},\"forbidden\":{\"then\":\"stop\"},\"referred\":{\"then\":\"hold\",\"for\":[\"the rope-maker\"]},\"out_of_scope\":{\"then\":\"hold\"},\"undetermined\":{\"then\":\"stop\"}},\"parties\":{\"\":[\"ines\"],\"the board\":[\"\"]}}"
          none card comments = decodeUtf8 (LazyBytes.toStrict (WireSignal.encode (B.signalDocuments B.Documents
            { continuation = card, comments = comments, subject = "coil-Z", reference = Just "coil-B"
            , policy = policy, dossiers = seven })))
      filter (not . (`Text.isInfixOf` none refused (Just "{}")))
        [ "\"outcome\":\"not_signalled\""
        , "\"subject\":\"coil-Z\",\"reference\":\"coil-B\""
        , "{\"problem\":\"hold_for_nobody\",\"ruling\":\"out_of_scope\"}"
        , "{\"problem\":\"unnamed_party\"}"
        , "{\"problem\":\"nobody_answers_for\",\"party\":\"the rope-maker\"}"
        , "{\"problem\":\"unnamed_answerer\",\"party\":\"the board\"}"
        , "{\"obstacle\":\"comments_unreadable\",\"detail\":"
        , "{\"obstacle\":\"no_decision\"}" ] @?= []
      Text.isInfixOf "{\"obstacle\":\"continuation_policy_unreadable\",\"detail\":" (none "[]" Nothing) @?= True

  , testCase "Documents are read as they are on disk, and a file that cannot be read stops the run" $ do
      let options comments = Bot.Options
            { continuation = continuationFile, policy = policyFile, subject = "coil-A", against = Just "coil-B"
            , comments = comments, output = Nothing
            , dossiers = [expectedFile "dossiers/coil-A.json", expectedFile "dossiers/coil-B.json"] }
          kept = expectedFile "signals/hold/comments.json"
      docs  <- either assertFailure pure =<< Bot.readDocuments (options (Just kept))
      card  <- BS.readFile continuationFile
      a     <- coilDossier "A"
      handed <- BS.readFile kept
      (docs.continuation, docs.comments, docs.subject, docs.reference) @?= (card, Just handed, "coil-A", Just "coil-B")
      take 1 docs.dossiers @?= [a]
      plain <- either assertFailure pure =<< Bot.readDocuments (options Nothing)
      plain.comments @?= Nothing
      missing <- Bot.readDocuments (options (Just "fixtures/by-hand/no-such-comments.json"))
      either (const True) (const False) missing @?= True

  , testCase "The signal on the wire: what was ruled, what follows, and who is waited on" $ do
      seven <- sevenCoils
      let bytes = fmap (LazyBytes.toStrict . WireSignal.encode)
                    . atDoor (\policy -> policy) (\card -> card) "A" (Just "B") seven
      held  <- bytes (\decision -> [approvalBy 1 "ines" decision])
      value <- either (assertFailure . Text.unpack) pure (strictValue held)
      sort (keysOf value) @?= sort
        [ "signal", "outcome", "continuation_policy", "policy", "subject", "reference", "dossiers"
        , "comments", "decision", "ruling", "then", "continuation", "held_for", "commands" ]
      (value .> "ruling", value .> "then", value .> "continuation")
        @?= (J.String "referred", J.String "hold", J.String "hold")
      [ (party .> "party", party .> "approved_by") | J.Array parties <- [value .> "held_for"], party <- toList parties ]
        @?= [ (J.String "the board", J.toJSON ["ines" :: Text]), (J.String "the head rigger", J.toJSON ([] :: [Text])) ]
      -- Where nothing is held, nobody is listed.
      b       <- coilDossier "B"
      settled <- LazyBytes.toStrict . WireSignal.encode <$> atDoor (\policy -> policy) (\card -> card) "B" Nothing [b] (const [])
      plain   <- either (assertFailure . Text.unpack) pure (strictValue settled)
      ("held_for" `elem` keysOf plain, "reference" `elem` keysOf plain) @?= (False, False)
  ]

-- Properties of a signal ----------------------------------------------------------------

botPartyNames, botPeople :: [Text]
botPartyNames = ["p", "q", "r"]
botPeople     = ["a", "b", "c", "d"]

-- Who answers for whom. A party may be left out: then nobody does.
genAnswerers :: Gen (Map Text [Text])
genAnswerers = do
  listed <- sublistOf botPartyNames
  Map.fromList <$> mapM (\party -> (,) party <$> (sublistOf botPeople `suchThat` (not . null))) listed

genThen :: [Text] -> Bool -> Gen B.Then
genThen listed referral = frequency
  ([ (1, pure B.ThenGoOn), (1, pure B.ThenStop) ]
   ++ [ (3, B.ThenHold <$> (sublistOf listed `suchThat` (\for -> referral || not (null for)))) | referral || not (null listed) ])

genCard :: Gen B.AdmittedContinuation
genCard = (do
  parties      <- genAnswerers
  let listed = Map.keys parties
  permitted    <- genThen listed False
  forbidden    <- genThen listed False
  referred     <- genThen listed True
  outOfScope   <- genThen listed False
  undetermined <- genThen listed False
  pure (B.admit B.Rulings { permitted = permitted, forbidden = forbidden, referred = referred
                          , outOfScope = outOfScope, undetermined = undetermined } parties))
  `suchThatMap` either (const Nothing) Just

genBotRuling :: Gen B.Ruling
genBotRuling = frequency
  [ (1, pure B.Permitted), (1, pure B.Forbidden), (1, pure B.OutOfScope), (1, pure B.Undetermined)
  , (4, do confirmed <- sublistOf botPartyNames `suchThat` (not . null)
           possible  <- sublistOf botPartyNames
           pure (B.Referred (NE.fromList confirmed) possible)) ]

genApprovals :: Gen [B.Approval]
genApprovals = listOf $ do
  who   <- elements botPeople
  about <- frequency [(4, pure thisDecision), (1, pure anotherDecision)]
  pure B.Approval { by = who, decision = about }

-- Who has answered for each party, whatever order they answered in.
answeredSet :: B.Signal -> [(Text, Set.Set Text)]
answeredSet given = [ (one.party, Set.fromList one.approvedBy) | one <- given.held ]

botProperties :: TestTree
botProperties = testGroup "The bot: properties of a signal"
  [ testProperty "Silence is never assent: with no approval, what follows is what the card says" $
      forAll genCard $ \card -> forAll genBotRuling $ \ruling ->
        let given = B.signal card thisDecision ruling []
        in given.continuation === given.says

  , testProperty "Go on and stop are final, whoever approves" $
      forAll genCard $ \card -> forAll genBotRuling $ \ruling -> forAll genApprovals $ \approvals ->
        let given = B.signal card thisDecision ruling approvals
        in given.says == B.Hold || (given.continuation == given.says && null given.held)

  , testProperty "A hold goes on exactly when every party it is for has an approval of this decision from someone listed for it" $
      forAll genCard $ \card -> forAll genBotRuling $ \ruling -> forAll genApprovals $ \approvals ->
        let given    = B.signal card thisDecision ruling approvals
            answered party =
              not (null [ () | approval <- approvals, approval.decision == thisDecision
                             , approval.by `elem` Map.findWithDefault [] party card.parties ])
        in given.says /= B.Hold
             || (not (null given.held)
                 && (given.continuation == B.GoOn) == all (\one -> answered one.party) given.held)

  , testProperty "A hold is for every party the decision names, and every party the card names for that ruling" $
      forAll genCard $ \card -> forAll genBotRuling $ \ruling ->
        let given = B.signal card thisDecision ruling []
            named' = case B.thenFor card ruling of
              B.ThenHold for -> for
              _              -> []
            referredTo = case ruling of
              B.Referred confirmed possible -> NE.toList confirmed ++ possible
              _                             -> []
        in given.says /= B.Hold
             || Set.fromList (map (\one -> one.party) given.held) == Set.fromList (referredTo ++ named')

  , testProperty "Approvals of another decision change nothing" $
      forAll genCard $ \card -> forAll genBotRuling $ \ruling -> forAll genApprovals $ \approvals ->
        let given = B.signal card thisDecision ruling approvals
            about = B.signal card thisDecision ruling [ approval | approval <- approvals, approval.decision == thisDecision ]
        in (given.continuation, given.held) === (about.continuation, about.held)

  , testProperty "More approvals never hold what fewer released" $
      forAll genCard $ \card -> forAll genBotRuling $ \ruling -> forAll genApprovals $ \fewer -> forAll genApprovals $ \more ->
        let before = B.signal card thisDecision ruling fewer
            after  = B.signal card thisDecision ruling (fewer ++ more)
        in before.continuation /= B.GoOn || after.continuation == B.GoOn

  , testProperty "The order approvals come in changes neither what follows nor who answered for whom" $
      forAll genCard $ \card -> forAll genBotRuling $ \ruling -> forAll genApprovals $ \approvals ->
        forAll (shuffle approvals) $ \shuffled ->
          let given = B.signal card thisDecision ruling approvals
              other = B.signal card thisDecision ruling shuffled
          in (given.continuation, answeredSet given) === (other.continuation, answeredSet other)

  , testProperty "Every approval handed in is weighed, in the order it came" $
      forAll genCard $ \card -> forAll genBotRuling $ \ruling -> forAll genApprovals $ \approvals ->
        map fst (B.signal card thisDecision ruling approvals).weighed === approvals
  ]

-- What the programs write from the worked example ---------------------

expectedFile :: FilePath -> FilePath
expectedFile file = "fixtures/by-hand/expected/" ++ file

-- Coil A's documents, asked about a coil they are not about.
dossierNotAssessed :: IO ByteString
dossierNotAssessed = do
  docs <- wholeCoil "A"
  pure (dossierBytes (assessDocuments Documents
    { subject = SubjectId "coil-Z", standard = docs.standard, receipt = docs.receipt, reports = docs.reports }))

-- The rulings kept under `expected/rulings`: the coil asked about, the
-- reference, whether the directory has a policy of its own (P-1 with
-- one change) and the dossiers handed in. This is the list in
-- `fixtures/by-hand/expected/regenerate`, which writes the files.
rulingCases :: [(String, String, Maybe String, Bool, [String])]
rulingCases =
  [ ("permitted",                    "B", Nothing,  False, ["B"])
  , ("forbidden",                    "C", Nothing,  False, seven)
  , ("referred",                     "A", Just "B", False, seven)
  , ("referred-against-reference",   "A", Just "B", True,  seven)
  , ("referred-possibly",            "G", Nothing,  True,  seven)
  , ("referred-inputs-incomplete",   "B", Nothing,  True,  ["B", "not assessed"])
  , ("out-of-scope",                 "A", Nothing,  True,  seven)
  , ("undetermined-no-row-applies",  "B", Nothing,  True,  ["B"])
  , ("undetermined-not-established", "A", Nothing,  True,  seven)
  , ("not-decided",                  "Z", Nothing,  False, seven)
  , ("not-decided-policy-refused",   "A", Nothing,  True,  seven)
  ]
  where
    seven = ["A", "B", "C", "D", "E", "F", "G"]

rulingPolicy :: String -> Bool -> FilePath
rulingPolicy name own = if own then expectedFile ("rulings/" ++ name ++ "/policy.json") else policyFile

rulingDocuments :: (String, String, Maybe String, Bool, [String]) -> IO W.Documents
rulingDocuments (name, coil, reference, own, handed) = do
  policy   <- BS.readFile (rulingPolicy name own)
  dossiers <- mapM (\one -> if one == "not assessed" then dossierNotAssessed else coilDossier one) handed
  pure W.Documents
    { subject = Text.pack ("coil-" ++ coil), reference = fmap (Text.pack . ("coil-" ++)) reference
    , policy = policy, dossiers = dossiers }

rulingResult :: (String, String, Maybe String, Bool, [String]) -> IO W.Result
rulingResult one = W.decideDocuments <$> rulingDocuments one

{-
The signals kept under `expected/signals`: the ruling whose question
is asked again, whether the directory has a continuation policy of
its own (C-1 with one change), and whether comments were handed in.
This is the list in `fixtures/by-hand/expected/regenerate`, which
writes the files.
-}
signalCases :: [(String, String, Bool, Bool)]
signalCases =
  [ ("go-on",                        "permitted",         False, False)
  , ("stop",                         "forbidden",         False, True)
  , ("hold",                         "referred",          False, True)
  , ("released",                     "referred",          False, True)
  , ("hold-possibly",                "referred-possibly", False, True)
  , ("hold-named",                   "out-of-scope",      False, False)
  , ("not-signalled",                "not-decided",       False, False)
  , ("not-signalled-policy-refused", "referred",          True,  False)
  ]

signalContinuation :: String -> Bool -> FilePath
signalContinuation name own =
  if own then expectedFile ("signals/" ++ name ++ "/continuation.json") else continuationFile

signalResult :: (String, String, Bool, Bool) -> IO B.Result
signalResult (name, ruled, own, commented) = do
  asked    <- case [ one | one@(ruling, _, _, _, _) <- rulingCases, ruling == ruled ] of
    one : _ -> rulingDocuments one
    []      -> assertFailure ("no ruling is kept under the name " ++ ruled)
  card     <- BS.readFile (signalContinuation name own)
  comments <- if commented then Just <$> BS.readFile (expectedFile ("signals/" ++ name ++ "/comments.json")) else pure Nothing
  pure (B.signalDocuments B.Documents
    { continuation = card, comments = comments, subject = asked.subject, reference = asked.reference
    , policy = asked.policy, dossiers = asked.dossiers })

-- A kept file holds exactly what is written now.
keeps :: FilePath -> LazyBytes.ByteString -> IO ()
keeps file bytes = do
  kept <- BS.readFile (expectedFile file)
  if kept == LazyBytes.toStrict bytes
    then pure ()
    else assertFailure (expectedFile file ++ " is not what is written now. If the change is meant, run "
                        ++ expectedFile "regenerate" ++ " and read the diff.")

expectedDocuments :: TestTree
expectedDocuments = testGroup "The documents kept under fixtures/by-hand/expected"
  [ testCase "A dossier for each coil, and one that was not assessed" $ do
      mapM_ (\(coil, _) -> keeps ("dossiers/coil-" ++ coil ++ ".json") . LazyBytes.fromStrict =<< coilDossier coil) onDisk
      keeps "dossiers/not-assessed.json" . LazyBytes.fromStrict =<< dossierNotAssessed

  , testCase "The selection over the seven coils, and its explanation" $ do
      seven <- sevenCoils
      keeps "selection.json" (WireSelection.encode (selectDossiers seven))
      keeps "explanation.json" (WireExplanation.encode (explainDossiers seven))

  , testGroup "A decision and a brief for every kind of ruling"
      [ testCase name $ do
          result <- rulingResult one
          keeps ("rulings/" ++ name ++ "/decision.json") (WireDecision.encode result)
          keeps ("rulings/" ++ name ++ "/brief.json") (WireBrief.encode result)
      | one@(name, _, _, _, _) <- rulingCases ]

  , testCase "Between them the rulings kept are every kind there is" $ do
      results <- mapM rulingResult rulingCases
      let kinds = [ case result of
                      W.NotMade _ -> "not decided"
                      W.Made made -> kindOf made.decision.ruling ++ possibly made.decision.ruling
                  | result <- results ]
          possibly (W.Referred _ (_ : _)) = ", possibly others"
          possibly _                      = ""
      Set.fromList kinds @?= Set.fromList
        [ "permitted", "forbidden", "referred", "referred, possibly others", "out of scope"
        , "undetermined", "not decided" ]
      -- Both causes of an undetermined ruling.
      [ cause | W.Made made <- results, W.Undetermined cause <- [made.decision.ruling] ]
        @?= [W.NoRowApplies, W.NotSettled ("7" :| [])]

  , testGroup "A signal for every kind there is"
      [ testCase name $ keeps ("signals/" ++ name ++ "/signal.json") . WireSignal.encode =<< signalResult one
      | one@(name, _, _, _) <- signalCases ]

  , testCase "Each comment kept approves the decision kept for its ruling" $
      sequence_
        [ do template <- BS.readFile ("fixtures/by-hand/comments/" ++ name ++ ".json")
             decision <- BS.readFile (expectedFile ("rulings/" ++ ruled ++ "/decision.json"))
             keeps ("signals/" ++ name ++ "/comments.json")
                   (LazyBytes.fromStrict (replaceText "@decision@" (digestHex (digestOf decision)) template))
        | (name, ruled, _, True) <- signalCases ]

  , testCase "Between them the signals kept are every kind there is, and every reason a command is set aside" $ do
      results <- mapM signalResult signalCases
      let kinds = [ case result of
                      B.NotGiven _  -> "not signalled"
                      B.Given given -> case (given.found.says, given.found.continuation) of
                        (B.Hold, B.GoOn) -> "released"
                        (_, B.GoOn)      -> "go on"
                        (_, B.Stop)      -> "stop"
                        (_, B.Hold)      -> "hold"
                  | result <- results ] :: [String]
      Set.fromList kinds @?= Set.fromList ["go on", "stop", "hold", "released", "not signalled"]
      Set.fromList [ show why | B.Given given <- results, one <- given.commands, B.SetAside why <- [one.came] ]
        @?= Set.fromList (map show [minBound .. maxBound :: B.SetAside])
      -- Every way a party comes to be held for.
      Set.fromList [ origin | B.Given given <- results, one <- given.found.held, origin <- one.origins ]
        @?= Set.fromList [minBound .. maxBound]
  ]

-- The schemas ---------------------------------------------------------------------

schemaFile :: String -> FilePath
schemaFile name = "schemas/" ++ name ++ ".schema.json"

readJson :: FilePath -> IO J.Value
readJson file = do
  bytes <- BS.readFile file
  either (\problem -> assertFailure (file ++ ": " ++ Text.unpack problem)) pure (strictValue bytes)

-- The complaints a schema has about a document, if it has any.
complaints :: J.Value -> ByteString -> [String]
complaints schema bytes =
  case strictValue bytes of
    Left problem -> ["not JSON: " ++ Text.unpack problem]
    Right value  -> violations schema value

conforms :: String -> J.Value -> ByteString -> IO ()
conforms what schema bytes =
  case complaints schema bytes of
    []    -> pure ()
    found -> assertFailure (unlines ((what ++ " does not conform:") : take 12 found))

conformsTo :: J.Value -> LazyBytes.ByteString -> Property
conformsTo schema bytes =
  let found = complaints schema (LazyBytes.toStrict bytes)
  in counterexample (unlines (take 12 found)) (null found)

-- A document the decoder reads, changed three ways it must not read.
-- The schema has to agree on all four.
agreesOnRefusals :: String -> Text -> Text -> (ByteString -> Bool) -> FilePath -> TestTree
agreesOnRefusals name versionField requiredField readable file =
  testCase ("The schema and the decoder refuse the same broken documents: " ++ name) $ do
    schema   <- readJson (schemaFile name)
    original <- readJson file
    let changed how = case original of
          J.Object fields -> LazyBytes.toStrict (J.encode (J.Object (how fields)))
          _               -> ""
        verdict bytes = (readable bytes, null (complaints schema bytes))
    verdict (changed (\fields -> fields)) @?= (True, True)
    verdict (changed (KeyMap.insert "unheard_of" J.Null)) @?= (False, False)
    verdict (changed (KeyMap.insert (Key.fromText versionField) (J.String "some-other/v9"))) @?= (False, False)
    verdict (changed (KeyMap.delete (Key.fromText requiredField))) @?= (False, False)

-- A dossier written for an assessment, with the evidence given.
dossierFor :: Reconciled -> Assessment -> LazyBytes.ByteString
dossierFor evidence assessment =
  WireDossier.encode (Assessed Dossier
    { algebra = algebraVersion, standard = named "standard", receipt = named "receipt"
    , subject = abc, collector = CollectorRef "ci"
    , evidence = evidence, assessment = assessment })

schemas :: TestTree
schemas = testGroup "The schemas describe what is read and written"
  [ testCase "Each schema is named for the version its module reads or writes" $ do
      titles <- mapM (\(name, _) -> (.> "title") <$> readJson (schemaFile name)) versions
      titles @?= [ J.String version | (_, version) <- versions ]

  , testCase "The standards, reports, receipts and policies in this repository conform" $ do
      standard <- readJson (schemaFile "assay-standard.v1")
      report   <- readJson (schemaFile "assay-report.v1")
      receipt  <- readJson (schemaFile "assay-receipt.v1")
      policy   <- readJson (schemaFile "warden-policy.v1")
      mapM_ (\file -> conforms file standard =<< BS.readFile file) [standardFile, ".assay/standard.json"]
      mapM_ (\file -> conforms file report =<< BS.readFile file)
            [ coilFile coil bench | (coil, benches) <- onDisk, bench <- benches ]
      mapM_ (\file -> conforms file receipt =<< BS.readFile file) [ receiptFile coil | (coil, _) <- onDisk ]
      mapM_ (\file -> conforms file policy =<< BS.readFile file)
            (policyFile : ".assay/policy.json" : [ rulingPolicy name True | (name, _, _, True, _) <- rulingCases ])

  , agreesOnRefusals "assay-standard.v1" "standard" "probes" (isRight . WireStandard.decode) standardFile
  , agreesOnRefusals "assay-report.v1" "report" "claim" (isRight . WireReport.decode) (coilFile "A" "tensile")
  , agreesOnRefusals "assay-receipt.v1" "receipt" "collector" (isRight . WireReceipt.decode) (receiptFile "A")
  , agreesOnRefusals "warden-policy.v1" "policy" "act" (isRight . WirePolicy.decode) policyFile
  , agreesOnRefusals "assaybot-continuation-policy.v1" "continuation_policy" "parties" (isRight . WireContinuation.decode) continuationFile

  , testCase "The continuation policies in this repository conform, and the signals kept" $ do
      card    <- readJson (schemaFile "assaybot-continuation-policy.v1")
      signal' <- readJson (schemaFile "assaybot-signal.v1")
      mapM_ (\file -> conforms file card =<< BS.readFile file)
            (continuationFile : ".assay/continuation.json" : [ signalContinuation name True | (name, _, True, _) <- signalCases ])
      mapM_ (\(name, _, _, _) -> do
               let file = expectedFile ("signals/" ++ name ++ "/signal.json")
               conforms file signal' =<< BS.readFile file)
            signalCases

  , testCase "Every ruling kept, under every continuation policy kept, with every set of comments kept: the signal conforms" $ do
      signal'  <- readJson (schemaFile "assaybot-signal.v1")
      cards    <- mapM BS.readFile (continuationFile : [ signalContinuation name True | (name, _, True, _) <- signalCases ])
      comments <- mapM (\(name, _, _, _) -> BS.readFile (expectedFile ("signals/" ++ name ++ "/comments.json")))
                       [ one | one@(_, _, _, True) <- signalCases ]
      asked    <- mapM rulingDocuments rulingCases
      sequence_
        [ conforms ("ruling " ++ show ruling ++ ", card " ++ show number ++ ", comments " ++ show which) signal'
            (LazyBytes.toStrict (WireSignal.encode (B.signalDocuments B.Documents
              { continuation = card, comments = handed, subject = one.subject, reference = one.reference
              , policy = one.policy, dossiers = one.dossiers })))
        | (ruling, one) <- zip [0 :: Int ..] asked
        , (number, card) <- zip [0 :: Int ..] (cards ++ ["{}"])
        , (which, handed) <- zip [0 :: Int ..] (Nothing : Just "{}" : map Just comments) ]

  , testCase "The documents kept under expected conform" $ do
      dossier     <- readJson (schemaFile "assay-dossier.v1")
      selection'  <- readJson (schemaFile "assay-selection.v1")
      explanation <- readJson (schemaFile "assay-explanation.v1")
      decision    <- readJson (schemaFile "warden-decision.v1")
      brief'      <- readJson (schemaFile "warden-brief.v1")
      let kept schema file = conforms (expectedFile file) schema =<< BS.readFile (expectedFile file)
      mapM_ (kept dossier) ("dossiers/not-assessed.json" : [ "dossiers/coil-" ++ coil ++ ".json" | (coil, _) <- onDisk ])
      kept selection' "selection.json"
      kept explanation "explanation.json"
      mapM_ (\(name, _, _, _, _) -> do
               kept decision ("rulings/" ++ name ++ "/decision.json")
               kept brief' ("rulings/" ++ name ++ "/brief.json"))
            rulingCases

  , testCase "Every coil, under every policy kept, with and without a reference: the decision and the brief conform" $ do
      decision <- readJson (schemaFile "warden-decision.v1")
      brief'   <- readJson (schemaFile "warden-brief.v1")
      seven    <- sevenCoils
      policies <- mapM BS.readFile (policyFile : [ rulingPolicy name True | (name, _, _, True, _) <- rulingCases ])
      sequence_
        [ do conforms (what ++ ", decision") decision (LazyBytes.toStrict (WireDecision.encode result))
             conforms (what ++ ", brief") brief' (LazyBytes.toStrict (WireBrief.encode result))
        | (number, policy) <- zip [0 :: Int ..] policies
        , subject <- ["A", "B", "C", "D", "E", "F", "G", "Z"]
        , reference <- [Nothing, Just "B", Just "G"]
        , cohort <- [seven, take 2 seven]
        , let what   = "policy " ++ show number ++ ", coil " ++ subject ++ " against " ++ show reference
              result = W.decideDocuments W.Documents
                { subject = Text.pack ("coil-" ++ subject), reference = fmap (Text.pack . ("coil-" ++)) reference
                , policy = policy, dossiers = cohort } ]

  , testProperty "Any assessment, written as a dossier, conforms" $
      ioProperty $ do
        schema <- readJson (schemaFile "assay-dossier.v1")
        pure $ forAll genCase $ \(plan, slots) ->
          conformsTo schema (dossierFor
            Reconciled
              { slots = Map.fromList [ (probe.id, Map.findWithDefault nothingSubmitted probe.id slots) | probe <- plan.probes ]
              , admitted = Map.empty, answered = Map.empty, refusals = [], extraneous = [], unreceived = [] }
            (assess plan slots))

  , testProperty "Any reconciliation, written as a dossier, conforms: refusals, conflicts and what was set aside" $
      ioProperty $ do
        schema <- readJson (schemaFile "assay-dossier.v1")
        pure $ forAll (listOf genItem) $ \items ->
          withCiPlan $ \plan ->
            let (reconciled, assessment) = assessSubmissions plan (receiptOf items) (submitted items)
            in conformsTo schema (dossierFor reconciled assessment)

  , testProperty "Any selection, and its explanation, conform" $
      ioProperty $ do
        selection'  <- readJson (schemaFile "assay-selection.v1")
        explanation <- readJson (schemaFile "assay-explanation.v1")
        pure $ forAll (listOf genInput) $ \inputs -> conjoin
          [ conformsTo selection' (WireSelection.encode (select inputs))
          , conformsTo explanation (WireExplanation.encode (explain inputs)) ]
  ]
  where
    versions :: [(String, Text)]
    versions =
      [ ("assay-standard.v1", WireStandard.version), ("assay-report.v1", WireReport.version)
      , ("assay-receipt.v1", WireReceipt.version), ("assay-dossier.v1", WireDossier.version)
      , ("assay-selection.v1", WireSelection.version), ("assay-explanation.v1", WireExplanation.version)
      , ("warden-policy.v1", WirePolicy.version), ("warden-decision.v1", WireDecision.version)
      , ("warden-brief.v1", WireBrief.version)
      , ("assaybot-continuation-policy.v1", WireContinuation.version), ("assaybot-signal.v1", WireSignal.version) ]
