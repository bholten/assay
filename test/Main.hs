{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

module Main (main) where

import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Scientific (Scientific)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck
  ( Gen, Property, arbitrary, choose, conjoin, counterexample, elements, forAll
  , frequency, listOf, oneof, shuffle, sublistOf, suchThat, suchThatMap
  , testProperty, (===) )

import Assay.Core.Algebra
import Assay.Core.Evidence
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

reported :: Execution -> Claim -> [(Text, Observation)] -> EvidenceSlot
reported execution claim observations =
  Admitted ProbeReport
    { execution = execution, claim = claim, observations = Map.fromList observations }

completed :: Claim -> [(Text, Observation)] -> EvidenceSlot
completed = reported Completed

nothingSubmitted :: EvidenceSlot
nothingSubmitted = NoEvidence (Missing Nothing)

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
-- Two kinds of Rust record have no counterpart here, because Assay no longer
-- runs probes: a record Assay "synthesized" for a timeout or crash is now
-- simply the absence of an admitted report, and a record synthesized because
-- evidence failed validation is a `Rejected` slot.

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
goodValidity = completed Satisfied []
goodScoring  = completed Satisfied [("score.total", Numeric 0.9)]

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
      a <- assessing basePlan [("validity", completed Violated []), ("scoring", goodScoring)]
      a.classification @?= Reject

  , testCase "Reject outranks an undischarged requirement, which is still recorded" $ do
      a <- assessing basePlan [("validity", completed Violated [])]
      a.classification @?= Reject
      undischarged a @?= [("scoring", [RequiredUnadmitted (Missing Nothing)])]

  , testCase "A required probe with no admitted report escalates" $ do
      missing <- assessing basePlan [("scoring", goodScoring)]
      noted   <- assessing basePlan [("validity", noSlip "job timed out"), ("scoring", goodScoring)]
      missing.classification @?= Escalate
      noted.classification   @?= Escalate
      undischarged missing @?= [("validity", [RequiredUnadmitted (Missing Nothing)])]
      undischarged noted   @?= [("validity", [RequiredUnadmitted (Missing (Just "job timed out"))])]

  , testCase "A source reporting its own failure establishes nothing" $ do
      a <- assessing basePlan
             [("validity", reported ExecutionError Satisfied []), ("scoring", goodScoring)]
      a.classification @?= Escalate
      outcomeOf "no-violation" a @?= Just (NotEvaluated (ProbeFailed Errored))
      undischarged a @?= [("validity", [RequiredFailed Errored])]

  , testCase "A required probe whose only report was refused escalates, with the refusal" $ do
      let refusal = Refusal { digest = Digest "r1", problems = InvalidReport "bad attachment" :| [] }
          slot    = NoEvidence (Rejected (refusal :| []))
      a <- assessing basePlan [("validity", slot), ("scoring", goodScoring)]
      a.classification @?= Escalate
      undischarged a @?= [("validity", [RequiredUnadmitted (Rejected (refusal :| []))])]

  , testCase "A required inconclusive probe escalates" $ do
      a <- assessing basePlan [("validity", completed Inconclusive []), ("scoring", goodScoring)]
      a.classification @?= Escalate
      undischarged a @?= [("validity", [RequiredInconclusive])]

  , testCase "Must-apply and not applicable escalates" $ do
      a <- assessing basePlan [("validity", completed NotApplicable []), ("scoring", goodScoring)]
      a.classification @?= Escalate
      undischarged a @?= [("validity", [RequiredNotApplicable])]

  , testCase "A permitted not-applicable discharges, leaving its rule vacuous and its axis unmeasured" $ do
      a <- assessing basePlan [("validity", goodValidity), ("scoring", completed NotApplicable [])]
      a.classification @?= Eligible Substantively
      outcomeOf "score-floor" a @?= Just Vacuous
      axisOf "score" a @?= Just (Unmeasured AxisInapplicable)
      measuredAxes a.axisFindings @?= []

  , testCase "A rule reading a missing observation leaves the requirement undischarged" $ do
      a <- assessing (thresholdPlan LessThan (Numeric 0.5))
             [("scoring", completed Satisfied [("other", Numeric 1.0)])]
      a.classification @?= Escalate
      outcomeOf "score-floor" a @?= Just (NotEvaluated (ObservationMissing "score.total"))
      undischarged a @?=
        [("scoring", [IncompleteRule "score-floor" (ObservationMissing "score.total")])]

  , testCase "An advisory rule's observation counts on a required probe" $ do
      a <- assessing basePlan
             [("validity", goodValidity), ("scoring", completed Satisfied [("score.total", Textual "high")])]
      a.classification @?= Escalate
      undischarged a @?=
        [ ( "scoring"
          , [ IncompleteRule "score-floor" (ObservationIncomparable "score.total")
            , IncompleteAxis "score" (AxisObservationInvalid "score.total") ] ) ]

  , testCase "A probe that is not required blocks nothing, whatever it reports" $ do
      let variants =
            [ nothingSubmitted
            , noSlip "job timed out"
            , NoEvidence (Conflicting (Digest "a" :| [Digest "b"]))
            , reported Timeout Inconclusive []
            , completed Inconclusive [("notes.count", Numeric 99)]
            , completed NotApplicable []
            , completed Satisfied []
            , completed Satisfied [("notes.count", Textual "many")]
            , completed Satisfied [("notes.count", Numeric 3)]
            ]
      results <- mapM (\notes -> assessing basePlan
                                   [("validity", goodValidity), ("scoring", goodScoring), ("notes", notes)])
                      variants
      map (.classification) results @?= map (const (Eligible Substantively)) variants
      concatMap undischarged results @?= []

  , testCase "An advisory rule fires without rejecting" $ do
      a <- assessing basePlan
             [ ("validity", goodValidity)
             , ("scoring", completed Satisfied [("score.total", Numeric 0.2)])
             , ("notes", completed Satisfied [("notes.count", Numeric 11)]) ]
      a.classification @?= Eligible Substantively
      fired a @?= ["score-floor", "too-many-notes"]

  , testCase "An observation past its threshold fires a terminal rule" $ do
      a <- assessing (thresholdPlan LessThan (Numeric 0.5))
             [("scoring", completed Satisfied [("score.total", Numeric 0.3)])]
      a.classification @?= Reject

  , testCase "An inconclusive probe's observations are read by nothing" $ do
      a <- assessing (thresholdPlan LessThan (Numeric 0.5))
             [("scoring", completed Inconclusive [("score.total", Numeric 0.3)])]
      outcomeOf "score-floor" a @?= Just (NotEvaluated ProbeInconclusive)
      a.classification @?= Escalate
      undischarged a @?= [("scoring", [RequiredInconclusive])]

  , testCase "An incomparable value is never read as false" $ do
      a <- assessing (thresholdPlan LessThan (Numeric 0.5))
             [("scoring", completed Satisfied [("score.total", Textual "0.3")])]
      outcomeOf "score-floor" a @?= Just (NotEvaluated (ObservationIncomparable "score.total"))
      a.classification @?= Escalate

  , testCase "Words compare for equality" $ do
      a <- assessing (thresholdPlan EqualTo (Textual "red"))
             [("scoring", completed Satisfied [("score.total", Textual "red")])]
      a.classification @?= Reject

  , testCase "An applicable required probe that omits its axis value escalates" $ do
      let omissions = [ [], [("score.total", Textual "fast")], [("score.total", Boolean True)] ]
      results <- mapM (\observations -> assessing basePlan
                         [("validity", goodValidity), ("scoring", completed Satisfied observations)])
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
                        [("validity", goodValidity), ("scoring", completed Inconclusive [("score.total", Numeric 0.9)])]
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
                                 [("scoring", completed Satisfied [("score.total", Numeric (sci observed))])]
                          pure (outcomeOf "score-floor" a))
                       rows
      outcomes @?= [ Just expected | (_, _, _, expected) <- rows ]

  , testCase "A number is its value, not its spelling" $ do
      let pairs = [ ("1", "1.0"), ("1e0", "1"), ("10e-1", "1.000"), ("-0", "0"), ("0.0", "-0e5"), ("1500", "1.5e3") ]
          outcome op (observed, threshold) = do
            a <- assessing (thresholdPlan op (Numeric (sci threshold)))
                   [("scoring", completed Satisfied [("score.total", Numeric (sci observed))])]
            pure (outcomeOf "score-floor" a)
      equal   <- mapM (outcome EqualTo) pairs
      unequal <- mapM (outcome NotEqualTo) pairs
      equal   @?= map (const (Just Fired)) pairs
      unequal @?= map (const (Just NotFired)) pairs

  , testCase "The axis value is the number the source wrote" $ do
      let value = sci "0.1000000000000000055"
      a <- assessing basePlan
             [("validity", goodValidity), ("scoring", completed Satisfied [("score.total", Numeric value)])]
      a.classification @?= Eligible Substantively
      axisOf "score" a @?= Just (Measured value)
  ]

-- Admission -----------------------------------------------------------------------

admission :: TestTree
admission = testGroup "Plan admission"
  [ testCase "The by-hand standard is admitted" $
      either (const False) (const True) (admit probesExample rulesExample axesExample) @?= True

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
      reported' <- assessing (admittedPlan [ declare "notes" NotRequired ] [] [])
                     [("notes", completed Violated [])]
      nothing.classification   @?= Eligible Vacuously
      reported'.classification @?= Eligible Vacuously

  , testCase "Eligibility resting only on inapplicability is vacuous" $ do
      a <- assessing (admittedPlan [ declare "sheath" RequiredMayBeInapplicable ] [] [])
             [("sheath", completed NotApplicable [])]
      a.classification @?= Eligible Vacuously
      a.requirementFindings @?= [("sheath", Discharged ByInapplicability)]

  , testCase "One applicable required finding makes eligibility substantive" $ do
      a <- assessing (admittedPlan
                        [ declare "sheath" RequiredMayBeInapplicable, declare "tests" RequiredMustApply ] [] [])
             [("sheath", completed NotApplicable []), ("tests", completed Satisfied [])]
      a.classification @?= Eligible Substantively

  , testCase "An axis on a probe that is not required: incomplete is not inapplicable, and neither blocks" $ do
      let plan = admittedPlan
                   [ declare "tests" RequiredMustApply, declare "complexity" NotRequired ]
                   []
                   [ Axis { id = "complexity", probe = "complexity", observation = "cyclomatic"
                          , direction = Minimize, unit = "paths" } ]
          tests' = ("tests", completed Satisfied [])
      incomplete   <- assessing plan [tests']
      omitted      <- assessing plan [tests', ("complexity", completed Satisfied [])]
      inapplicable <- assessing plan [tests', ("complexity", completed NotApplicable [])]
      measured     <- assessing plan [tests', ("complexity", completed Satisfied [("cyclomatic", Numeric 12)])]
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
claiming claim = ProbeReport { execution = Completed, claim = claim, observations = Map.empty }

-- A report for `probeId`, vouched for by the collector as examining `abc`,
-- with no source established.
submission :: Text -> Text -> Claim -> Submission
submission name probeId claim =
  Submission
    { digest   = Digest name
    , envelope = Envelope { collector = CollectorRef "ci", subject = abc, source = Nothing }
    , content  = Valid Stated { probe = probeId, subject = abc } (claiming claim)
    }

from :: SourceRef -> Submission -> Submission
from established s =
  Submission
    { digest   = s.digest
    , envelope = Envelope { collector = s.envelope.collector, subject = s.envelope.subject, source = Just established }
    , content  = s.content
    }

-- The collector says the report examined a different subject.
examining :: SubjectId -> Submission -> Submission
examining subject s =
  Submission
    { digest   = s.digest
    , envelope = Envelope { collector = s.envelope.collector, subject = subject, source = s.envelope.source }
    , content  = s.content
    }

-- The report itself says it examined a different subject.
stating :: SubjectId -> Submission -> Submission
stating subject s =
  Submission
    { digest   = s.digest
    , envelope = s.envelope
    , content  = case s.content of
        Unreadable why      -> Unreadable why
        Invalid stated why  -> Invalid Stated { probe = stated.probe, subject = subject } why
        Valid stated report -> Valid Stated { probe = stated.probe, subject = subject } report
    }

testsPass, securityPass :: Submission
testsPass    = submission "tests-1" "unit-tests" Satisfied
securityPass = from securityWorkflow (submission "security-1" "security-review" Satisfied)

reconciling :: [Submission] -> IO Reconciled
reconciling submissions = do
  plan <- ciPlan
  pure (reconcile plan abc Map.empty submissions)

assessingSubmissions :: [Submission] -> IO Assessment
assessingSubmissions submissions = do
  plan <- ciPlan
  pure (snd (assessSubmissions plan abc Map.empty submissions))

slotOf :: Text -> Reconciled -> Maybe EvidenceSlot
slotOf probe reconciled = Map.lookup probe reconciled.slots

reconciliation :: TestTree
reconciliation = testGroup "Evidence reconciliation"
  [ testCase "One admissible report per probe is admitted, and the assessment follows" $ do
      r <- reconciling [testsPass, securityPass]
      slotOf "unit-tests" r @?= Just (Admitted (claiming Satisfied))
      r.admitted @?= Map.fromList [("security-review", Digest "security-1"), ("unit-tests", Digest "tests-1")]
      slotOf "complexity" r @?= Just nothingSubmitted
      a <- assessingSubmissions [testsPass, securityPass]
      a.classification @?= Eligible Substantively

  , testCase "Copies of one report collapse" $ do
      once  <- reconciling [testsPass, securityPass]
      twice <- reconciling [testsPass, securityPass, testsPass]
      twice @?= once

  , testCase "Two differing reports for one probe: neither is chosen" $ do
      let retry = submission "tests-2" "unit-tests" Violated
      r <- reconciling [testsPass, retry, securityPass]
      slotOf "unit-tests" r @?= Just (NoEvidence (Conflicting (Digest "tests-1" :| [Digest "tests-2"])))
      Map.member "unit-tests" r.admitted @?= False

  , testCase "A conflict is not a violation: it escalates, and no rule fires on it" $ do
      a <- assessingSubmissions [testsPass, submission "tests-2" "unit-tests" Violated, securityPass]
      a.classification @?= Escalate
      fired a @?= []
      map fst (undischarged a) @?= ["unit-tests"]

  , testCase "Two distinct reports that agree still conflict" $ do
      r <- reconciling [testsPass, submission "tests-2" "unit-tests" Satisfied, securityPass]
      slotOf "unit-tests" r @?= Just (NoEvidence (Conflicting (Digest "tests-1" :| [Digest "tests-2"])))

  , testCase "A conflict on a required probe rejects only if an unrelated terminal rule fired" $ do
      a <- assessingSubmissions
             [ testsPass, submission "tests-2" "unit-tests" Violated
             , from securityWorkflow (submission "security-1" "security-review" Violated) ]
      a.classification @?= Reject
      fired a @?= ["insecure"]
      map fst (undischarged a) @?= ["unit-tests"]

  , testCase "A report the collector binds to another subject is extraneous" $ do
      r <- reconciling [examining def testsPass, securityPass]
      slotOf "unit-tests" r @?= Just nothingSubmitted
      r.extraneous @?= [Extraneous { digest = Digest "tests-1", reason = OtherSubject def }]
      r.refusals @?= []

  , testCase "A report that states another subject is refused, with the binding failure" $ do
      r <- reconciling [stating def testsPass, securityPass]
      let refusal = Refusal { digest = Digest "tests-1", problems = SubjectMismatch abc def :| [] }
      slotOf "unit-tests" r @?= Just (NoEvidence (Rejected (refusal :| [])))
      r.refusals @?= [("unit-tests", refusal)]

  , testCase "A refused report beside a valid one does not displace it" $ do
      let stale = stating def (submission "tests-old" "unit-tests" Violated)
      r <- reconciling [stale, testsPass, securityPass]
      slotOf "unit-tests" r @?= Just (Admitted (claiming Satisfied))
      map fst r.refusals @?= ["unit-tests"]
      a <- assessingSubmissions [stale, testsPass, securityPass]
      a.classification @?= Eligible Substantively

  , testCase "A report for an undeclared probe is recorded and changes nothing" $ do
      let scan = submission "scan-1" "security-scan" Violated
      without <- reconciling [testsPass, securityPass]
      with    <- reconciling [testsPass, securityPass, scan]
      with.slots @?= without.slots
      with.extraneous @?= [Extraneous { digest = Digest "scan-1", reason = UndeclaredProbe "security-scan" }]

  , testCase "The standard's expected source is enforced against what the collector established" $ do
      let review = submission "security-1" "security-review" Satisfied
      unvouched <- reconciling [testsPass, review]
      selfReport <- reconciling [testsPass, from codingAgent review]
      proper <- reconciling [testsPass, from securityWorkflow review]
      slotOf "security-review" unvouched @?=
        Just (NoEvidence (Rejected (Refusal { digest = Digest "security-1", problems = SourceNotEstablished securityWorkflow :| [] } :| [])))
      slotOf "security-review" selfReport @?=
        Just (NoEvidence (Rejected (Refusal { digest = Digest "security-1", problems = SourceMismatch securityWorkflow codingAgent :| [] } :| [])))
      slotOf "security-review" proper @?= Just (Admitted (claiming Satisfied))

  , testCase "An agent's self-report cannot stand in for the expected source" $ do
      a <- assessingSubmissions
             [testsPass, from codingAgent (submission "security-1" "security-review" Satisfied)]
      a.classification @?= Escalate
      map fst (undischarged a) @?= ["security-review"]

  , testCase "An unreadable submission is extraneous; an invalid report is refused for its probe" $ do
      let envelope   = Envelope { collector = CollectorRef "ci", subject = abc, source = Nothing }
          unreadable = Submission { digest = Digest "junk", envelope = envelope, content = Unreadable "not JSON" }
          invalid    = Submission { digest = Digest "tests-bad", envelope = envelope
                                  , content = Invalid Stated { probe = "unit-tests", subject = abc } "unknown claim" }
      r <- reconciling [unreadable, invalid, securityPass]
      r.extraneous @?= [Extraneous { digest = Digest "junk", reason = Unattributable "not JSON" }]
      slotOf "unit-tests" r @?=
        Just (NoEvidence (Rejected (Refusal { digest = Digest "tests-bad", problems = InvalidReport "unknown claim" :| [] } :| [])))

  , testCase "The collector's note is carried onto a missing slot" $ do
      plan <- ciPlan
      let r = reconcile plan abc (Map.fromList [("unit-tests", "job cancelled")]) [securityPass]
      slotOf "unit-tests" r @?= Just (NoEvidence (Missing (Just "job cancelled")))
  ]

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
  , (1, pure (NoEvidence (Rejected (Refusal { digest = Digest "x", problems = InvalidReport "bad" :| [] } :| []))))
  , (1, pure (NoEvidence (Conflicting (Digest "x" :| [Digest "y"]))))
  , (9, Admitted <$> genReport)
  ]

genReport :: Gen ProbeReport
genReport = do
  execution    <- frequency [ (9, pure Completed), (1, elements [Timeout, ExecutionError, Canceled]) ]
  claim        <- frequency [ (3, pure Satisfied), (3, pure Violated), (1, pure NotApplicable), (1, pure Inconclusive) ]
  keys         <- sublistOf ["o", "q", "cyclomatic"]
  observations <- mapM (\key -> do { value <- genObservation; pure (key, value) }) keys
  pure ProbeReport { execution = execution, claim = claim, observations = Map.fromList observations }

genCase :: Gen (AdmittedPlan, Map Text EvidenceSlot)
genCase = do
  plan     <- genPlan
  examined' <- sublistOf plan.probes
  slots    <- mapM (\probe -> do { slot <- genSlot; pure (probe.id, slot) }) examined'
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
                (SourceFailed f, NotEvaluated (ProbeFailed g))             -> f == g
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

-- The digest is derived from the content, so equal digests mean equal content,
-- while `variant` lets two distinct reports say the same thing.
genSubmission :: Gen Submission
genSubmission = do
  probeId     <- elements ["unit-tests", "security-review", "complexity", "undeclared"]
  established <- frequency [ (5, pure abc), (1, pure def) ]
  statedAs    <- frequency [ (5, pure abc), (1, pure def) ]
  vouched     <- elements [Nothing, Just securityWorkflow, Just codingAgent]
  variant     <- choose (0, 2 :: Int)
  let stated = Stated { probe = probeId, subject = statedAs }
  content     <- frequency
    [ (6, Valid stated <$> genReport)
    , (1, pure (Invalid stated "not a valid report"))
    , (1, pure (Unreadable "not JSON"))
    ]
  pure Submission
    { digest   = Digest (Text.pack (show (variant, content)))
    , envelope = Envelope { collector = CollectorRef "ci", subject = established, source = vouched }
    , content  = content
    }

-- Submissions that can be evidence for no declared probe of `abc`.
genExtraneous :: Gen Submission
genExtraneous = genSubmission `suchThat` \s ->
  s.envelope.subject /= abc ||
    case s.content of
      Unreadable _   -> True
      Invalid stated _ -> stated.probe == "undeclared"
      Valid stated _   -> stated.probe == "undeclared"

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
      forAll (listOf genSubmission) $ \submissions ->
        forAll (shuffle submissions) $ \shuffled ->
          withCiPlan $ \plan ->
            reconcile plan abc Map.empty shuffled === reconcile plan abc Map.empty submissions

  , testProperty "Submitting a copy changes nothing" $
      forAll (listOf genSubmission) $ \submissions ->
        forAll (sublistOf submissions) $ \copies ->
          withCiPlan $ \plan ->
            reconcile plan abc Map.empty (submissions ++ copies) === reconcile plan abc Map.empty submissions

  , testProperty "Every submission is accounted for" $
      forAll (listOf genSubmission) $ \submissions ->
        withCiPlan $ \plan ->
          let reconciled = reconcile plan abc Map.empty submissions
              submitted  = Set.fromList [ s.digest | s <- submissions ]
          in counterexample (show reconciled) (submitted `Set.isSubsetOf` accountedDigests reconciled)

  , testProperty "A conflict is never resolved by submitting more" $
      forAll (listOf genSubmission) $ \submissions ->
        forAll (listOf genSubmission) $ \more ->
          withCiPlan $ \plan ->
            let before = (reconcile plan abc Map.empty submissions).slots
                after  = (reconcile plan abc Map.empty (submissions ++ more)).slots
                stillConflicting probe =
                  case Map.lookup probe after of
                    Just (NoEvidence (Conflicting _)) -> True
                    _                                 -> False
            in conjoin [ counterexample (show probe) (stillConflicting probe)
                       | (probe, NoEvidence (Conflicting _)) <- Map.toList before ]

  , testProperty "Extraneous submissions cannot alter any finding" $
      forAll (listOf genSubmission) $ \submissions ->
        forAll (listOf genExtraneous) $ \extra ->
          withCiPlan $ \plan ->
            let (before, assessedBefore) = assessSubmissions plan abc Map.empty submissions
                (after, assessedAfter)   = assessSubmissions plan abc Map.empty (submissions ++ extra)
            in conjoin [ after.slots === before.slots
                       , after.admitted === before.admitted
                       , after.refusals === before.refusals
                       , assessedAfter === assessedBefore ]

  , testProperty "Reports for another subject establish nothing for this one" $
      forAll (listOf genSubmission) $ \submissions ->
        withCiPlan $ \plan ->
          let reconciled = reconcile plan (SubjectId "another") Map.empty submissions
          in conjoin [ Map.elems reconciled.slots === map (const nothingSubmitted) plan.probes
                     , reconciled.refusals === [] ]

  , testProperty "Eligible only if every required probe has an admitted report" $
      forAll (listOf genSubmission) $ \extra ->
        withCiPlan $ \plan ->
          let (reconciled, assessment) = assessSubmissions plan abc Map.empty (testsPass : securityPass : extra)
              isAdmitted :: Probe -> Bool
              isAdmitted probe =
                case Map.lookup probe.id reconciled.slots of
                  Just (Admitted _) -> True
                  _                 -> False
          in counterexample (show reconciled) $
               not (isEligible assessment.classification)
                 || all isAdmitted [ probe | probe <- plan.probes, probe.requirement /= NotRequired ]
  ]
