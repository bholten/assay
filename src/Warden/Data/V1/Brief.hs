{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The brief on the wire: `warden-brief/v1`.

A brief is to a decision what an explanation is to a selection: the
same decision, with what to look at written out. It asserts nothing
the decision, the dossiers and Assay's explanation do not. It says
where to look. It does not say what to conclude, and it ranks
nothing.

    { "brief": "warden-brief/v1",
      "outcome": "decided",
      "policy": { "sha256": "..." }, "act": "...", "subject": "coil-G",
      "dossiers": [ ... ],
      "ruling": "referred", "to": ["the stores officer"], "possibly": [],
      "case": { ... },
      "rows": [ { "id": "2", "outcome": "refer", "to": "the stores officer",
                  "state": "applies", "asked": [ ... ] } ],
      "look_at": [
        { "question": "standing", "answer": "unresolved",
          "dossiers": [
            { "sha256": "...", "classification": "escalate",
              "fired": [],
              "owed": [ { "probe": "tensile", "status": "undischarged",
                          "reasons": [ { "reason": "inconclusive" } ] } ],
              "probes": [ { "id": "tensile",
                            "evidence": { "status": "admitted", "sha256": "...",
                                          "source": "lab:pull-frame",
                                          "basis": "collector_assertion" },
                            "finding": "inconclusive" } ] } ] } ] }

`rows` holds the rows that made the ruling what it is: every row that
applies, every open row that stopped the ruling, and every open refer
row beside a referral that stands. Each carries its `note`, which is
the policy author's and nobody else's.

`look_at` has one exhibit for each question those rows asked. The
exhibit for a question is fixed:

    standing           per dossier about the subject: its classification, the
                       terminal rules that fired, the requirements still owed,
                       and the entries of the probes those name; the axes not
                       established, for a subject that could not be placed
    eligibility        per dossier: every requirement and how it was discharged
    cohort             the subject's partition: its axes, each member's values,
                       and the subject's rivals or what dominates it
    against_reference  the two, taken alone: the axes, both sets of values, and
                       where the subject is ahead, behind and equal; or why
                       they were not compared
    flag               per dossier: the rule's entry and its probe's entry,
                       which shows what was observed and names the report
    inputs             the dossiers that could not be used

Everything quoted from a dossier or an explanation is written as that
document writes it.
-}
module Warden.Data.V1.Brief
  ( version
  , encode
  ) where

import qualified Data.Aeson.Encoding as J
import Data.ByteString.Lazy (ByteString)
import Data.List (nub, sort)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Text (Text)

import qualified Assay.Core.Algebra as A
import Assay.Core.Digest
import qualified Assay.Core.Explanation as E
import qualified Assay.Core.Plan as P
import Assay.Core.Record (Record(..))
import Assay.Core.Selection (Partition(..))
import qualified Assay.Data.V1.Dossier as Dossier
import qualified Assay.Data.V1.Explanation as Explanation
import qualified Assay.Data.V1.Selection as Selection
import Warden.Case
import Warden.Core.Case
import Warden.Core.Decision
import Warden.Core.Policy
import Warden.Data.V1.Decision
  ( document, encodeCase, examinedFields, findingFields, heading, object, questionFields, rulingFields, undecided )
import Warden.Data.V1.Words
import Warden.Decide

version :: Text
version = "warden-brief/v1"

-- Compact JSON with fields in a fixed order, and a final newline.
encode :: Result -> ByteString
encode result = J.encodingToLazyByteString written <> "\n"
  where
    written = case result of
      NotMade none -> object (("brief", J.text version) : undecided none)
      Made made    ->
        let chosen = brief made.decision
        in object $
             [ ("brief", J.text version), ("outcome", J.text "decided") ]
             ++ heading made
             ++ rulingFields made.decision.ruling
             ++ [ ("case", encodeCase made)
                , ("rows", J.list encodeRow chosen.rows)
                , ("look_at", J.list (\one -> one) (map (exhibit made) chosen.questions ++ scope made))
                ]

    -- A subject that is out of scope was asked nothing, and what
    -- there is to look at is the standards themselves.
    scope :: Decided -> [J.Encoding]
    scope made =
      [ object [ ("question", J.text "standard"), ("policy_lists", J.list document made.listed) ]
      | OutOfScope <- [made.decision.ruling] ]

encodeRow :: Examined -> J.Encoding
encodeRow one = object (examinedFields one ++ [ ("note", J.text note) | Just note <- [one.row.note] ])

-- The dossiers about the subject, each with the entries given.
perDossier :: Decided -> (Record -> [(Text, J.Encoding)]) -> (Text, J.Encoding)
perDossier made entries =
  ( "dossiers"
  , J.list (\(digest, record) -> object (("sha256", J.text (digestHex digest)) : entries record)) made.materials.mine )

-- The entry of one probe, as the dossier writes it.
probeEntry :: Record -> Text -> [J.Encoding]
probeEntry record probe =
  [ Dossier.encodeProbeEntry probe (Map.lookup probe record.admitted) (Map.lookup probe record.answered) finding
  | Just finding <- [Map.lookup probe record.assessment.probeFindings] ]

exhibit :: Decided -> Question -> J.Encoding
exhibit made question =
  object $ questionFields question ++ case question of
    AskStanding ->
      findingFields standingName found.standing
      ++ [ perDossier made standing ]
      ++ [ ("axes_not_established", J.list (\(axis, reason) -> object [("axis", J.text axis), ("reason", J.text reason)]) materials.missing)
         | not (null materials.missing) ]

    AskEligibility ->
      findingFields eligibilityName found.eligibility
      ++ [ perDossier made (\record -> [("requirements", J.list Dossier.encodeRequirement record.assessment.requirementFindings)]) ]

    AskCohort ->
      findingFields placeName found.cohort
      ++ concat [ partition part | Just part <- [materials.partition] ]
      ++ [ ("set_apart_from", J.list subjectOf materials.others) | not (null materials.others) ]

    AskReference ->
      findingFields againstName found.reference
      ++ [ ("reference", J.text name) | Just name <- [made.reference] ]
      ++ [ ("reason", J.text (reasonName reason)) | Just reason <- [found.notCompared] ]
      ++ concat
           [ [ ("axes", J.list J.text two.explained.partition.axes)
             , ("members", J.list Explanation.encodeValues two.explained.values)
             , ("ahead_on", J.list J.text two.ahead)
             , ("behind_on", J.list J.text two.behind)
             , ("equal_on", J.list J.text two.equal) ]
           | Just two <- [materials.pair] ]

    AskFlag name ->
      findingFields flagName (flagOf name found)
      ++ [ perDossier made (flag name) ]

    AskInputs ->
      findingFields inputsName found.inputs
      ++ [ ("unusable", J.list Selection.encodeUnusable materials.unusable) ]

  where
    found     = made.found
    materials = made.materials
    me        = A.SubjectId made.subject

    subjectOf :: A.SubjectId -> J.Encoding
    subjectOf (A.SubjectId name) = J.text name

    -- Why the dossier classifies the subject as it does.
    standing :: Record -> [(Text, J.Encoding)]
    standing record =
      Dossier.encodeClassification record.assessment.classification
      ++ [ ("fired", J.list Dossier.encodeRule fired)
         , ("owed", J.list Dossier.encodeRequirement owed)
         , ("probes", J.list (\entry -> entry) (concatMap (probeEntry record) probes))
         ]

      where
        fired  = [ rule | rule <- record.assessment.ruleFindings
                        , rule.findingRole == P.Terminal, rule.findingOutcome == A.Fired ]
        owed   = [ entry | entry@(_, A.Undischarged _) <- record.assessment.requirementFindings ]
        probes = sort (nub ([ rule.findingProbe | rule <- fired ] ++ map fst owed))

    -- The subject's partition, and how it stands in it.
    partition :: E.PartitionExplanation -> [(Text, J.Encoding)]
    partition part =
      [ ("axes", J.list J.text part.partition.axes)
      , ("members", J.list Explanation.encodeValues part.values) ]
      ++ concat [ [("rivals", J.list Explanation.encodeRival entry.rivals)] | entry <- part.front, entry.subject == me ]
      ++ concat [ [("dominated_by", J.list Explanation.encodeDominator (NE.toList entry.by))] | entry <- part.dominated, entry.subject == me ]
      ++ [ ("indistinguishable_from", J.list subjectOf [ other | other <- NE.toList alike, other /= me ])
         | alike <- part.indistinguishable, me `elem` alike ]

    -- The advisory rule of that name, and its probe.
    flag :: Text -> Record -> [(Text, J.Encoding)]
    flag name record =
      concat
        [ [ ("rule", Dossier.encodeRule rule)
          , ("probes", J.list (\entry -> entry) (probeEntry record rule.findingProbe)) ]
        | rule <- record.assessment.ruleFindings, rule.findingRole == P.Advisory, rule.findingRule == name ]
