{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The selection on the wire: `assay-selection/v1`. (The Rust prototype
used v1 for a different shape.)

Like a dossier, it is a pure function of what it was handed: the same
dossiers give the same bytes, in whatever order they came.

    { "selection": "assay-selection/v1",
      "algebra": "assay-algebra/v1",
      "recommendation": "adjudicate_evidence",
      "causes": ["unresolved_evidence"],
      "unusable": [],
      "groups": [
        { "standard": { "sha256": "..." }, "algebra": "assay-algebra/v1",
          "axes": [ { "id": "mass", "probe": "weighing", "observation": "mass.g_per_m",
                      "direction": "minimize", "unit": "g/m" } ],
          "structure": "pareto_tradeoff",
          "recommendation": "adjudicate_evidence",
          "causes": ["unresolved_evidence"],
          "eligible":   [ { "subject": "coil-A", "dossiers": ["..."], "eligibility": "substantive" } ],
          "rejected":   [ { "subject": "coil-E", "dossiers": ["..."] } ],
          "unresolved": [ { "subject": "coil-G", "dossiers": ["..."] } ],
          "divided": [], "unplaced": [],
          "partitions": [
            { "axes": ["mass", "strength"], "members": ["coil-A", "coil-B"],
              "front": ["coil-A", "coil-B"], "dominated": [],
              "structure": "pareto_tradeoff" } ] } ] }

A candidate is named by its subject and by the digest of every
dossier that speaks for it. Several mean the dossiers agree in all
that selection reads; they remain different records. `divided` lists
the subjects whose dossiers differ. Values are not copied in: they
are in the dossiers.

`recommendation` is one of `no_viable_candidate`,
`single_viable_candidate`, `unique_nondominated_candidate`,
`adjudicate_preference`, `adjudicate_applicability`,
`adjudicate_evidence`, `adjudicate_instability`, `adjudicate_inputs`,
`heterogeneous`, `nothing_to_select_from`. None of them is "accept".
-}
module Assay.Data.V1.Selection
  ( version
  , encode
  , recommendationName
  , causeName
  , structureName
  , encodeUnusable
  ) where

import qualified Data.Aeson.Encoding as J
import qualified Data.Aeson.Key as Key
import Data.ByteString.Lazy (ByteString)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Plan
import Assay.Core.Selection
import Assay.Dossier (algebraVersion)

version :: Text
version = "assay-selection/v1"

-- Compact JSON with fields in a fixed order, and a final newline.
encode :: Selection -> ByteString
encode selection = J.encodingToLazyByteString document <> "\n"
  where
    document = object
      [ ("selection", J.text version)
      , ("algebra", J.text algebraVersion)
      , ("recommendation", J.text (recommendationName selection.recommendation))
      , ("causes", J.list (J.text . causeName) selection.causes)
      , ("unusable", J.list encodeUnusable selection.unusable)
      , ("groups", J.list encodeGroup selection.groups)
      ]

object :: [(Text, J.Encoding)] -> J.Encoding
object fields = J.pairs (mconcat [ J.pair (Key.fromText name) value | (name, value) <- fields ])

sha256 :: Digest -> J.Encoding
sha256 = J.text . digestHex

subjectOf :: SubjectId -> J.Encoding
subjectOf (SubjectId subject) = J.text subject

encodeUnusable :: (Digest, Unusable) -> J.Encoding
encodeUnusable (digest, why) =
  object $
    ("sha256", sha256 digest)
      : case why of
          DossierUnreadable detail -> [("reason", J.text "unreadable"), ("detail", J.text detail)]
          DossierNotAssessed       -> [("reason", J.text "not_assessed")]

encodeGroup :: Group -> J.Encoding
encodeGroup group =
  object
    [ ("standard", object [("sha256", sha256 group.standard)])
    , ("algebra", J.text group.algebra)
    , ("axes", J.list encodeAxis group.axes)
    , ("structure", J.text (structureName group.structure))
    , ("recommendation", J.text (recommendationName group.recommendation))
    , ("causes", J.list (J.text . causeName) group.causes)
    , ("eligible", J.list encodeMember group.eligible)
    , ("rejected", J.list encodeMember group.rejected)
    , ("unresolved", J.list encodeMember group.unresolved)
    , ("divided", J.list encodeDivided group.divided)
    , ("unplaced", J.list encodeUnplaced group.unplaced)
    , ("partitions", J.list encodePartition group.partitions)
    ]

encodeAxis :: Axis -> J.Encoding
encodeAxis axis =
  object
    [ ("id", J.text axis.id)
    , ("probe", J.text axis.probe)
    , ("observation", J.text axis.observation)
    , ("direction", J.text (case axis.direction of
                              Maximize -> "maximize"
                              Minimize -> "minimize"))
    , ("unit", J.text axis.unit)
    ]

encodeMember :: Member -> J.Encoding
encodeMember member =
  object $
    [ ("subject", subjectOf member.subject)
    , ("dossiers", J.list sha256 (NE.toList member.dossiers)) ]
    ++ case member.classification of
         Eligible Substantively -> [("eligibility", J.text "substantive")]
         Eligible Vacuously     -> [("eligibility", J.text "vacuous")]
         _                      -> []

encodeDivided :: Divided -> J.Encoding
encodeDivided subject =
  object
    [ ("subject", subjectOf subject.subject)
    , ("dossiers", J.list sha256 (NE.toList subject.dossiers))
    ]

encodeUnplaced :: Unplaced -> J.Encoding
encodeUnplaced candidate =
  object
    [ ("subject", subjectOf candidate.subject)
    , ("missing", J.list (\(axis, reason) -> object [("axis", J.text axis), ("reason", J.text reason)])
                         (NE.toList candidate.missing))
    ]

encodePartition :: Partition -> J.Encoding
encodePartition partition =
  object
    [ ("axes", J.list J.text partition.axes)
    , ("members", J.list subjectOf partition.members)
    , ("front", J.list subjectOf partition.front)
    , ("dominated", J.list (\(subject, by) -> object [("subject", subjectOf subject), ("by", J.list subjectOf (NE.toList by))])
                           partition.dominated)
    , ("structure", J.text (structureName partition.structure))
    ]

structureName :: Structure -> Text
structureName NoViableCandidate           = "no_viable_candidate"
structureName NoCurrentlyViableCandidate  = "no_currently_viable_candidate"
structureName SingleViableCandidate       = "single_viable_candidate"
structureName UnrankedViableSet           = "unranked_viable_set"
structureName UniqueNondominatedCandidate = "unique_nondominated_candidate"
structureName MeasuredEquivalence         = "measured_equivalence"
structureName ParetoTradeoff              = "pareto_tradeoff"
structureName SplitByApplicability        = "split_by_applicability"

recommendationName :: Recommendation -> Text
recommendationName NoneViable              = "no_viable_candidate"
recommendationName OneViable               = "single_viable_candidate"
recommendationName OneNondominated         = "unique_nondominated_candidate"
recommendationName AdjudicatePreference    = "adjudicate_preference"
recommendationName AdjudicateApplicability = "adjudicate_applicability"
recommendationName AdjudicateEvidence      = "adjudicate_evidence"
recommendationName AdjudicateInstability   = "adjudicate_instability"
recommendationName AdjudicateInputs        = "adjudicate_inputs"
recommendationName Heterogeneous           = "heterogeneous"
recommendationName NothingToSelectFrom     = "nothing_to_select_from"

causeName :: Cause -> Text
causeName InputsIncomplete         = "inputs_incomplete"
causeName MixedQuestions           = "mixed_questions"
causeName ReplicateInstability     = "replicate_instability"
causeName UnresolvedEvidence       = "unresolved_evidence"
causeName IncompleteMeasurement    = "incomplete_measurement"
causeName ApplicabilityPartitioned = "applicability_partitioned"
