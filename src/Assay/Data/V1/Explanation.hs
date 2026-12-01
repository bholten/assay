{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The explanation of a selection on the wire: `assay-explanation/v1`.

It restates the selection's recommendation so it can be read on its
own, and then gives, for each partition of each group, the values and
the reasons. It says nothing the selection does not; it is the place
where the values are written out.

    { "explanation": "assay-explanation/v1",
      "algebra": "assay-algebra/v1",
      "recommendation": "adjudicate_preference",
      "causes": [],
      "groups": [
        { "standard": { "sha256": "..." },
          "structure": "pareto_tradeoff",
          "recommendation": "adjudicate_preference",
          "partitions": [
            { "axes": ["mass", "strength"],
              "structure": "pareto_tradeoff",
              "members": [ { "subject": "coil-A", "values": { "mass": 76, "strength": 34 } } ],
              "front": [ { "subject": "coil-A",
                           "rivals": [ { "subject": "coil-B",
                                         "ahead_on": ["strength"], "behind_on": ["mass"] } ] } ],
              "dominated": [ { "subject": "coil-C",
                               "by": [ { "subject": "coil-A",
                                         "better_on": ["strength"], "equal_on": ["mass"] } ] } ],
              "indistinguishable": [],
              "axes_effect": [ { "axis": "mass", "front_without": ["coil-A"], "decisive": true } ] } ] } ] }

A `rival` of a front member is any candidate that is better than it
on some axis (`behind_on`); `ahead_on` is where the front member is
better, which is why the rival does not dominate it.
`indistinguishable` lists sets of candidates with the same value on
every axis: this standard cannot tell them apart, which says nothing
about whether they are the same. `front_without` is what the front
would be if that axis were not compared.
-}
module Assay.Data.V1.Explanation
  ( version
  , encode
    -- * Entries, for a document that quotes an explanation
  , encodeValues
  , encodeRival
  , encodeDominator
  ) where

import qualified Data.Aeson.Encoding as J
import qualified Data.Aeson.Key as Key
import Data.ByteString.Lazy (ByteString)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Scientific (Scientific)
import Data.Text (Text)

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Explanation
import Assay.Core.Selection
import Assay.Data.V1.Selection (causeName, recommendationName, structureName)
import Assay.Dossier (algebraVersion)

version :: Text
version = "assay-explanation/v1"

-- Compact JSON with fields in a fixed order, and a final newline.
encode :: Explanation -> ByteString
encode explanation = J.encodingToLazyByteString document <> "\n"
  where
    document = object
      [ ("explanation", J.text version)
      , ("algebra", J.text algebraVersion)
      , ("recommendation", J.text (recommendationName explanation.selection.recommendation))
      , ("causes", J.list (J.text . causeName) explanation.selection.causes)
      , ("groups", J.list encodeGroup explanation.groups)
      ]

object :: [(Text, J.Encoding)] -> J.Encoding
object fields = J.pairs (mconcat [ J.pair (Key.fromText name) value | (name, value) <- fields ])

subjectOf :: SubjectId -> J.Encoding
subjectOf (SubjectId subject) = J.text subject

subjects :: [SubjectId] -> J.Encoding
subjects = J.list subjectOf

encodeGroup :: GroupExplanation -> J.Encoding
encodeGroup explained =
  object
    [ ("standard", object [("sha256", J.text (digestHex explained.group.standard))])
    , ("structure", J.text (structureName explained.group.structure))
    , ("recommendation", J.text (recommendationName explained.group.recommendation))
    , ("partitions", J.list encodePartition explained.partitions)
    ]

encodePartition :: PartitionExplanation -> J.Encoding
encodePartition explained =
  object
    [ ("axes", J.list J.text explained.partition.axes)
    , ("structure", J.text (structureName explained.partition.structure))
    , ("members", J.list encodeValues explained.values)
    , ("front", J.list encodeOnFront explained.front)
    , ("dominated", J.list encodeDominated explained.dominated)
    , ("indistinguishable", J.list (subjects . NE.toList) explained.indistinguishable)
    , ("axes_effect", J.list encodeEffect explained.effects)
    ]

-- A member of a partition, with its value on each axis that applies.
encodeValues :: (SubjectId, Map.Map Text Scientific) -> J.Encoding
encodeValues (subject, standing) =
  object
    [ ("subject", subjectOf subject)
    , ("values", object [ (name, J.scientific value) | (name, value) <- Map.toAscList standing ])
    ]

encodeOnFront :: OnFront -> J.Encoding
encodeOnFront member =
  object
    [ ("subject", subjectOf member.subject)
    , ("rivals", J.list encodeRival member.rivals)
    ]

encodeRival :: Rival -> J.Encoding
encodeRival rival =
  object
    [ ("subject", subjectOf rival.subject)
    , ("ahead_on", J.list J.text (NE.toList rival.ahead))
    , ("behind_on", J.list J.text (NE.toList rival.behind))
    ]

encodeDominated :: Dominated -> J.Encoding
encodeDominated member =
  object
    [ ("subject", subjectOf member.subject)
    , ("by", J.list encodeDominator (NE.toList member.by))
    ]

encodeDominator :: Dominator -> J.Encoding
encodeDominator other =
  object
    [ ("subject", subjectOf other.subject)
    , ("better_on", J.list J.text (NE.toList other.better))
    , ("equal_on", J.list J.text other.equal)
    ]

encodeEffect :: AxisEffect -> J.Encoding
encodeEffect effect =
  object
    [ ("axis", J.text effect.axis)
    , ("front_without", subjects effect.frontWithout)
    , ("decisive", J.bool effect.decisive)
    ]
