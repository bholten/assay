{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The signal on the wire: `assaybot-signal/v1`.

The bot's output. It says whether what was ruled on may go on, and
how that was reached, and it is a pure function of the documents
handed in: the same continuation policy, comments, policy, dossiers
and question give the same bytes.

A signal that was given:

    { "signal": "assaybot-signal/v1",
      "outcome": "signalled",
      "continuation_policy": { "sha256": "..." },
      "policy": { "sha256": "..." },
      "subject": "coil-A",
      "reference": "coil-B",
      "dossiers": [ { "sha256": "..." } ],
      "comments": { "sha256": "..." },
      "decision": { "sha256": "..." },
      "ruling": "referred",
      "then": "hold",
      "continuation": "hold",
      "held_for": [
        { "party": "the board", "why": ["referred"],
          "answerers": ["ines", "tomas"], "approved_by": ["ines"] },
        { "party": "the head rigger", "why": ["referred"],
          "answerers": ["rosa"], "approved_by": [] } ],
      "commands": [
        { "comment": 101, "by": "ines", "approves": { "sha256": "..." },
          "counted_for": ["the board"] },
        { "comment": 102, "by": "sam", "approves": { "sha256": "..." },
          "set_aside": "for_no_party" } ] }

`decision` is the digest of the decision as `warden decide` writes it
from the same policy, dossiers and question. It is what an approval
has to name. `ruling` is that decision's.

`then` is what the continuation policy says of the ruling: `go_on`,
`stop` or `hold`. `continuation` is what that comes to once the
approvals are read. The two differ only when a hold was released:
`then` is `hold` and `continuation` is `go_on`.

`held_for` is there exactly when `then` is `hold`, with one entry
per party the hold is for. `why` says how the party came to be
named: `referred` (the decision refers the subject to it),
`possibly_referred` (a refer row naming it is open) or `named` (the
continuation policy names it for this ruling). `answerers` are those
the continuation policy lists for the party, and `approved_by` those
of them who approved this decision. A party with nobody in
`approved_by` is still waited on.

`commands` has one entry per line addressed to the bot, in the order
of the comments. `by` is left out when GitHub names no author, and
`approves` when the line was not understood. Each either has
`counted_for`, the parties its author answered for, or `set_aside`:

    edited                the comment was changed after it was written
    not_a_command         addressed to the bot, and not a command it has
    unattributed          GitHub names nobody as its author
    for_another_decision  it approves a decision that is not this one
    nothing_to_release    the continuation policy says go on, or stop
    for_no_party          its author answers for no party the hold is for

Documents are named by the digest of their bytes and are not copied
in. `comments` is left out when none were handed in.

One that was not given:

    { "signal": "assaybot-signal/v1",
      "outcome": "not_signalled",
      "continuation_policy": { "sha256": "..." },
      "policy": { "sha256": "..." },
      "subject": "coil-Z",
      "dossiers": [ { "sha256": "..." } ],
      "decision": { "sha256": "..." },
      "obstacles": [ { "obstacle": "no_decision" } ] }

An obstacle is `continuation_policy_unreadable` or
`comments_unreadable` (each with `detail`),
`continuation_policy_refused` (with `problems`), or `no_decision`:
the Warden made none, and its own document says why. Not signalled
is not a hold, and nothing should go on because of it.
-}
module Assaybot.Data.V1.Signal
  ( version
  , encode
  , setAsideName
  ) where

import qualified Data.Aeson.Encoding as J
import Data.ByteString.Lazy (ByteString)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)

import Assaybot.Core.Continuation
import Assaybot.Data.V1.Words
import Assaybot.Signal
import Warden.Core.Decision (Decision(..))
import Warden.Data.V1.Decision (document, object, rulingName)
import Warden.Decide (Decided(..))

version :: Text
version = "assaybot-signal/v1"

-- Compact JSON with fields in a fixed order, and a final newline.
encode :: Result -> ByteString
encode result = J.encodingToLazyByteString written <> "\n"
  where
    written = object $ case result of
      NotGiven none ->
        [ ("signal", J.text version), ("outcome", J.text "not_signalled")
        , ("continuation_policy", document none.continuation)
        , ("policy", document none.policy)
        , ("subject", J.text none.subject) ]
        ++ [ ("reference", J.text name) | Just name <- [none.reference] ]
        ++ [ ("dossiers", J.list document none.dossiers) ]
        ++ [ ("comments", document digest) | Just digest <- [none.comments] ]
        ++ [ ("decision", document none.decision)
           , ("obstacles", J.list encodeObstacle (NE.toList none.obstacles)) ]

      Given given ->
        [ ("signal", J.text version), ("outcome", J.text "signalled")
        , ("continuation_policy", document given.continuation)
        , ("policy", document given.made.policy)
        , ("subject", J.text given.made.subject) ]
        ++ [ ("reference", J.text name) | Just name <- [given.made.reference] ]
        ++ [ ("dossiers", J.list document given.made.dossiers) ]
        ++ [ ("comments", document digest) | Just digest <- [given.comments] ]
        ++ [ ("decision", document given.decision)
           , ("ruling", J.text (rulingName given.made.decision.ruling))
           , ("then", J.text (continuationName given.found.says))
           , ("continuation", J.text (continuationName given.found.continuation)) ]
        ++ [ ("held_for", J.list encodeHeld given.found.held) | given.found.says == Hold ]
        ++ [ ("commands", J.list encodeCommand given.commands) ]

encodeHeld :: Held -> J.Encoding
encodeHeld one =
  object
    [ ("party", J.text one.party)
    , ("why", J.list (J.text . originName) one.origins)
    , ("answerers", J.list J.text one.answerers)
    , ("approved_by", J.list J.text one.approvedBy)
    ]

encodeCommand :: Command -> J.Encoding
encodeCommand one =
  object $
    [ ("comment", J.integer one.comment) ]
    ++ [ ("by", J.text author) | Just author <- [one.by] ]
    ++ [ ("approves", document digest) | Just digest <- [one.approves] ]
    ++ case one.came of
         Counted parties -> [ ("counted_for", J.list J.text (NE.toList parties)) ]
         SetAside why    -> [ ("set_aside", J.text (setAsideName why)) ]

setAsideName :: SetAside -> Text
setAsideName Edited             = "edited"
setAsideName NotACommand        = "not_a_command"
setAsideName Unattributed       = "unattributed"
setAsideName ForAnotherDecision = "for_another_decision"
setAsideName NothingToRelease   = "nothing_to_release"
setAsideName ForNoParty         = "for_no_party"

encodeObstacle :: Obstacle -> J.Encoding
encodeObstacle obstacle =
  object $ case obstacle of
    ContinuationUnreadable detail -> [("obstacle", J.text "continuation_policy_unreadable"), ("detail", J.text detail)]
    ContinuationRefused problems  -> [("obstacle", J.text "continuation_policy_refused"), ("problems", J.list encodeProblem (NE.toList problems))]
    CommentsUnreadable detail     -> [("obstacle", J.text "comments_unreadable"), ("detail", J.text detail)]
    NoDecision                    -> [("obstacle", J.text "no_decision")]

encodeProblem :: ContinuationProblem -> J.Encoding
encodeProblem problem =
  object $ case problem of
    HoldForNobody kind     -> [("problem", J.text "hold_for_nobody"), ("ruling", J.text (kindName kind))]
    UnnamedParty           -> [("problem", J.text "unnamed_party")]
    NobodyAnswersFor party -> [("problem", J.text "nobody_answers_for"), ("party", J.text party)]
    UnnamedAnswerer party  -> [("problem", J.text "unnamed_answerer"), ("party", J.text party)]
