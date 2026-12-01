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
  , frequency, listOf, listOf1, oneof, shuffle, sublistOf, suchThat, suchThatMap
  , testProperty, vectorOf, (===) )

import Assay.Collector.Receipt (Gathered(..))
import qualified Assay.Collector.Receipt as Collector
import Assay.Command
import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Evidence
import Assay.Core.Explanation
import Assay.Core.Plan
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
import ByHand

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
  [ testProperty "What selection reads from a written dossier is what the assessment established" $
      forAll genCase $ \(plan, slots) ->
        let dossier = Dossier
              { algebra = algebraVersion, standard = named "standard", receipt = named "receipt"
              , subject = abc, collector = CollectorRef "ci"
              , evidence = Reconciled
                  { slots = Map.fromList [ (probe.id, Map.findWithDefault nothingSubmitted probe.id slots) | probe <- plan.probes ]
                  , admitted = Map.empty, answered = Map.empty, refusals = [], extraneous = [], unreceived = [] }
              , assessment = assess plan slots }
        in WireDossier.decode (dossierBytes (Assessed dossier)) === Right (WireDossier.CarriesAssessment (candidateOf dossier))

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
