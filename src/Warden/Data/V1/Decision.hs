{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The decision on the wire: `warden-decision/v1`.

The Warden's output. It records a ruling and how it was reached, and
it is a pure function of the documents handed in: the same policy,
dossiers and question give the same bytes, and anyone holding them
can recompute the decision and compare.

A decision that was made:

    { "decision": "warden-decision/v1",
      "outcome": "decided",
      "policy": { "sha256": "..." },
      "act": "buy this rope for the wall",
      "subject": "coil-A",
      "reference": "coil-B",
      "dossiers": [ { "sha256": "..." } ],
      "ruling": "referred",
      "to": ["the board", "the head rigger"],
      "possibly": [],
      "case": {
        "standards": [ { "sha256": "..." } ],
        "standing": { "answer": "eligible" },
        "eligibility": { "answer": "substantive" },
        "cohort": { "answer": "on_front_with_others" },
        "against_reference": { "answer": "mixed", "axes": ["mass", "strength"] },
        "flags": { "heavy": { "answer": "fired" } },
        "inputs": { "answer": "complete" } },
      "rows": [
        { "id": "5", "outcome": "refer", "to": "the head rigger", "state": "applies",
          "asked": [ { "question": "flag", "flag": "heavy",
                       "one_of": ["fired"], "result": "holds" } ] } ] }

`ruling` is `permitted`, `forbidden`, `referred`, `out_of_scope` or
`undetermined`. With `referred` come `to`, the parties of the refer
rows that apply, and `possibly`, the open refer rows with theirs: the
first are confirmed, the second depend on an answer that is not
established, and the two are never merged. With `undetermined` comes
`cause`: `no_row_applies`, or `not_established` with `open`, the rows
that stopped the ruling. "Accept" is never a ruling. It can be the
name of the act.

`case` is how the subject stands, once: each question a policy may
ask, with its answer (`answer`), or that it does not arise
(`"arises": false`), or that no answer is established
(`not_established`, with why). `flags` holds the flags this policy
asks about. A comparison shows the axes it was made on, and one that
was not made shows its `reason`. For a subject that is out of scope
only the standards are given, and no row is examined.

`rows` has one entry per row of the policy, in the policy's order:
what was asked, what each condition came to (`holds`, `fails`,
`not_established`), and whether the row `applies`, `does_not_apply`
or is `open`.

Documents are named by the digest of their bytes and are not copied
in.

One that was not made:

    { "decision": "warden-decision/v1",
      "outcome": "not_decided",
      "policy": { "sha256": "..." },
      "subject": "coil-A",
      "dossiers": [ { "sha256": "..." } ],
      "obstacles": [ { "obstacle": "no_dossier_about_subject" } ] }
-}
module Warden.Data.V1.Decision
  ( version
  , encode
  , rulingName
    -- * Pieces, shared with the brief
  , object
  , document
  , heading
  , undecided
  , rulingFields
  , encodeCase
  , findingFields
  , examinedFields
  , questionFields
  ) where

import qualified Data.Aeson.Encoding as J
import qualified Data.Aeson.Key as Key
import Data.ByteString.Lazy (ByteString)
import Data.List (nub, sort)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)

import Assay.Core.Digest
import Warden.Core.Case
import Warden.Core.Decision
import Warden.Core.Policy
import Warden.Data.V1.Words
import Warden.Decide

version :: Text
version = "warden-decision/v1"

-- Compact JSON with fields in a fixed order, and a final newline.
encode :: Result -> ByteString
encode result = J.encodingToLazyByteString written <> "\n"
  where
    written = case result of
      NotMade none -> object (("decision", J.text version) : undecided none)
      Made made    ->
        object $
          [ ("decision", J.text version), ("outcome", J.text "decided") ]
          ++ heading made
          ++ rulingFields made.decision.ruling
          ++ [ ("case", encodeCase made)
             , ("rows", J.list (object . examinedFields) made.decision.rows)
             ]

object :: [(Text, J.Encoding)] -> J.Encoding
object fields = J.pairs (mconcat [ J.pair (Key.fromText name) value | (name, value) <- fields ])

document :: Digest -> J.Encoding
document digest = object [("sha256", J.text (digestHex digest))]

-- Which policy, which act, and the question.
heading :: Decided -> [(Text, J.Encoding)]
heading made =
  [ ("policy", document made.policy)
  , ("act", J.text made.act)
  , ("subject", J.text made.subject) ]
  ++ [ ("reference", J.text name) | Just name <- [made.reference] ]
  ++ [ ("dossiers", J.list document made.dossiers) ]

undecided :: Undecided -> [(Text, J.Encoding)]
undecided none =
  [ ("outcome", J.text "not_decided")
  , ("policy", document none.policy)
  , ("subject", J.text none.subject) ]
  ++ [ ("reference", J.text name) | Just name <- [none.reference] ]
  ++ [ ("dossiers", J.list document none.dossiers)
     , ("obstacles", J.list encodeObstacle (NE.toList none.obstacles)) ]

encodeObstacle :: Obstacle -> J.Encoding
encodeObstacle obstacle =
  object $ case obstacle of
    PolicyUnreadable detail -> [("obstacle", J.text "policy_unreadable"), ("detail", J.text detail)]
    PolicyRefused problems  -> [("obstacle", J.text "policy_refused"), ("problems", J.list encodeProblem (NE.toList problems))]
    ReferenceIsSubject      -> [("obstacle", J.text "reference_is_subject")]
    NoDossierAboutSubject   -> [("obstacle", J.text "no_dossier_about_subject")]

encodeProblem :: PolicyProblem -> J.Encoding
encodeProblem problem =
  object $ case problem of
    NoStandards                   -> [("problem", J.text "no_standards")]
    NoRows                        -> [("problem", J.text "no_rows")]
    UnnamedRow                    -> [("problem", J.text "unnamed_row")]
    DuplicateRow row              -> [("problem", J.text "duplicate_row"), ("row", J.text row)]
    UnconditionalRow row          -> [("problem", J.text "unconditional_row"), ("row", J.text row)]
    RepeatedQuestion row question -> ("problem", J.text "repeated_question") : ("row", J.text row) : questionFields question
    UnnamedParty row              -> [("problem", J.text "unnamed_party"), ("row", J.text row)]

rulingName :: Ruling -> Text
rulingName OutOfScope       = "out_of_scope"
rulingName Forbidden        = "forbidden"
rulingName (Referred _ _)   = "referred"
rulingName Permitted        = "permitted"
rulingName (Undetermined _) = "undetermined"

rulingFields :: Ruling -> [(Text, J.Encoding)]
rulingFields ruling =
  ("ruling", J.text (rulingName ruling))
    : case ruling of
        Referred confirmed possible ->
          [ ("to", J.list J.text (NE.toList confirmed))
          , ("possibly", J.list (\(row, party) -> object [("row", J.text row), ("to", J.text party)]) possible) ]
        Undetermined (NotSettled open) ->
          [ ("cause", J.text "not_established"), ("open", J.list J.text (NE.toList open)) ]
        Undetermined NoRowApplies ->
          [ ("cause", J.text "no_row_applies") ]
        _ -> []

findingFields :: (a -> Text) -> Finding a -> [(Text, J.Encoding)]
findingFields name (Established answer) = [("answer", J.text (name answer))]
findingFields _    DoesNotArise         = [("arises", J.bool False)]
findingFields _    (NotEstablished why) = [("not_established", J.text (unknownName why))]

-- How the subject stands. Only the flags the policy asks about are
-- written: the others are in the dossiers.
encodeCase :: Decided -> J.Encoding
encodeCase made =
  object $
    ("standards", J.list document found.standards)
      : case made.decision.ruling of
          OutOfScope -> []
          _          ->
            [ ("standing", object (findingFields standingName found.standing))
            , ("eligibility", object (findingFields eligibilityName found.eligibility))
            , ("cohort", object (findingFields placeName found.cohort))
            , ("against_reference", object $
                findingFields againstName found.reference
                ++ [ ("axes", J.list J.text found.comparedOn) | not (null found.comparedOn) ]
                ++ [ ("reason", J.text (reasonName reason)) | Just reason <- [found.notCompared] ])
            , ("flags", object [ (name, object (findingFields flagName (flagOf name found))) | name <- asked ])
            , ("inputs", object (findingFields inputsName found.inputs))
            ]

  where
    found = made.found

    asked :: [Text]
    asked = sort (nub [ name | one <- made.decision.rows, FlagIn name _ <- one.row.conditions ])

questionFields :: Question -> [(Text, J.Encoding)]
questionFields AskStanding    = [("question", J.text "standing")]
questionFields AskEligibility = [("question", J.text "eligibility")]
questionFields AskCohort      = [("question", J.text "cohort")]
questionFields AskReference   = [("question", J.text "against_reference")]
questionFields (AskFlag name) = [("question", J.text "flag"), ("flag", J.text name)]
questionFields AskInputs      = [("question", J.text "inputs")]

examinedFields :: Examined -> [(Text, J.Encoding)]
examinedFields one =
  [ ("id", J.text one.row.id) ]
  ++ (case one.row.outcome of
        Permit      -> [("outcome", J.text "permit")]
        Forbid      -> [("outcome", J.text "forbid")]
        Refer party -> [("outcome", J.text "refer"), ("to", J.text party)])
  ++ [ ("state", J.text (case one.state of
                           Applies      -> "applies"
                           DoesNotApply -> "does_not_apply"
                           Open         -> "open"))
     , ("asked", J.list encodeAsked one.conditions)
     ]

  where
    encodeAsked :: (Condition, Verdict) -> J.Encoding
    encodeAsked (condition, verdict) =
      object $
        questionFields (questionOf condition)
        ++ [ ("one_of", J.list J.text (wanted condition))
           , ("result", J.text (case verdict of
                                  Holds     -> "holds"
                                  Fails     -> "fails"
                                  Unsettled -> "not_established"))
           ]

    wanted :: Condition -> [Text]
    wanted (StandingIn answers)    = map standingName (NE.toList answers)
    wanted (EligibilityIn answers) = map eligibilityName (NE.toList answers)
    wanted (CohortIn answers)      = map placeName (NE.toList answers)
    wanted (ReferenceIn answers)   = map againstName (NE.toList answers)
    wanted (FlagIn _ answers)      = map flagName (NE.toList answers)
    wanted (InputsIn answers)      = map inputsName (NE.toList answers)
