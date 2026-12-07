{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}

{-
The continuation policy, and what follows from it.

A ruling is a statement on paper and binds nobody. Whatever acts on
one needs a further premise that somebody wrote down and answers for:
which rulings let the work go on, which stop it, and which hold it
for someone. That is the continuation policy. It says one of the
three for each of the five rulings, and none is assumed.

As a person would do it, with the policy as a card by the door, the
decision in hand, and the slips people have signed beside it:

  1. Find the ruling on the card. It says go on, stop, or hold.
  2. Go on and stop are final. No slip changes either.
  3. A hold is for parties: every party the decision refers the
     subject to, confirmed or possible, and every party the card
     names for that ruling.
  4. A slip counts when it names this decision and no other, and its
     signer is listed on the card as answering for a party the hold
     is for. It then counts for every such party.
  5. When every party has a slip that counts, the hold is released
     and the work goes on. Until then it holds.

So silence is never assent: a hold that nobody answers stays a hold,
and a party with nobody listed to answer for it can never be
answered for. An approval is bound to one decision by its digest, so
anything that changes the decision leaves the approval behind.

This module sees a ruling's kind and its parties, a digest, and names.
It knows nothing of the Warden's policy or of Assay, and nothing of
where an approval was written down.
-}
module Assaybot.Core.Continuation
  ( -- * What was ruled
    Ruling(..)
  , Kind(..)
  , kindOf
    -- * The continuation policy
  , Continuation(..)
  , Then(..)
  , Rulings(..)
  , AdmittedContinuation
  , ContinuationProblem(..)
  , admit
  , thenFor
    -- * Approvals
  , Approval(..)
  , Weighed(..)
    -- * The signal
  , Origin(..)
  , Held(..)
  , Signal(..)
  , signal
  , awaited
  ) where

import Data.List (nub)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Records (HasField(..))

import Assay.Core.Digest

{-
What the Warden ruled, as far as a continuation needs it. A referral
keeps its two lists as the decision does: the parties of the refer
rows that apply, and the parties of the refer rows that are open.
-}
data Ruling
  = Permitted
  | Forbidden
  | Referred (NonEmpty Text) [Text]
  | OutOfScope
  | Undetermined
  deriving (Eq, Show)

-- The five rulings, as the words a continuation policy is keyed by.
data Kind
  = WhenPermitted
  | WhenForbidden
  | WhenReferred
  | WhenOutOfScope
  | WhenUndetermined
  deriving (Eq, Ord, Show, Bounded, Enum)

kindOf :: Ruling -> Kind
kindOf Permitted      = WhenPermitted
kindOf Forbidden      = WhenForbidden
kindOf (Referred _ _) = WhenReferred
kindOf OutOfScope     = WhenOutOfScope
kindOf Undetermined   = WhenUndetermined

-- What a pipeline is told.
data Continuation
  = GoOn
  | Stop
  | Hold
  deriving (Eq, Ord, Show, Bounded, Enum)

{-
What the policy says of one kind of ruling. A hold may name parties
of its own. On a referral they are added to the parties the decision
names; on any other ruling they are the only ones there are.
-}
data Then
  = ThenGoOn
  | ThenStop
  | ThenHold [Text]
  deriving (Eq, Show)

-- One entry per ruling. There is no "otherwise".
data Rulings = Rulings
  { permitted    :: Then
  , forbidden    :: Then
  , referred     :: Then
  , outOfScope   :: Then
  , undetermined :: Then
  }
  deriving (Eq, Show)

{-
A continuation policy that passed admission. Not a record, so it
cannot be altered by record update; `policy.rulings` and
`policy.parties` read it. `parties` says who may answer for each
party, by the names the forge gives people.
-}
data AdmittedContinuation = AdmittedContinuation Rulings (Map Text [Text])
  deriving (Eq, Show)

instance HasField "rulings" AdmittedContinuation Rulings where
  getField (AdmittedContinuation rulings _) = rulings

instance HasField "parties" AdmittedContinuation (Map Text [Text]) where
  getField (AdmittedContinuation _ parties) = parties

data ContinuationProblem
  = HoldForNobody Kind       -- not a referral, and no party is named: nobody could release it
  | UnnamedParty             -- a party whose name is empty
  | NobodyAnswersFor Text    -- a party named here that nobody is listed for
  | UnnamedAnswerer Text     -- an empty name among those who answer for this party
  deriving (Eq, Show)

{-
A hold is for someone. A hold on a referral always is, since the
decision names at least one party. A hold on anything else has to
name its own, and every party named here needs somebody listed to
answer for it: otherwise the hold could never be released, and the
policy should have said stop.

A party the Warden's policy refers to, and this policy does not list,
is not a problem that can be seen here. It shows when a decision
names it: the hold is for a party nobody answers for.
-}
admit :: Rulings -> Map Text [Text] -> Either (NonEmpty ContinuationProblem) AdmittedContinuation
admit rulings parties =
  case NE.nonEmpty problems of
    Just found -> Left found
    Nothing    -> Right (AdmittedContinuation rulings parties)

  where
    entries :: [(Kind, Then)]
    entries = [ (kind, entryFor rulings kind) | kind <- [minBound .. maxBound] ]

    named :: [Text]
    named = nub (concat [ for | (_, ThenHold for) <- entries ])

    problems = concat
      [ [ HoldForNobody kind | (kind, ThenHold []) <- entries, kind /= WhenReferred ]
      , [ UnnamedParty | any Text.null (named ++ Map.keys parties) ]
      , [ NobodyAnswersFor party | party <- named, not (Text.null party), party `Map.notMember` parties ]
      , [ NobodyAnswersFor party | (party, []) <- Map.toAscList parties ]
      , [ UnnamedAnswerer party | (party, answerers) <- Map.toAscList parties, any Text.null answerers ]
      ]

entryFor :: Rulings -> Kind -> Then
entryFor rulings kind =
  case kind of
    WhenPermitted    -> rulings.permitted
    WhenForbidden    -> rulings.forbidden
    WhenReferred     -> rulings.referred
    WhenOutOfScope   -> rulings.outOfScope
    WhenUndetermined -> rulings.undetermined

-- What the policy says of a ruling, before any approval is read.
thenFor :: AdmittedContinuation -> Ruling -> Then
thenFor policy ruling = entryFor policy.rulings (kindOf ruling)

{-
Somebody's word that a decision may be acted on: who gave it, and
which decision, by the digest of its bytes. It is a claim. Whether it
counts is settled by `signal`, and that it was really given by that
person is settled before it gets here.
-}
data Approval = Approval
  { by       :: Text
  , decision :: Digest
  }
  deriving (Eq, Show)

-- What one approval came to.
data Weighed
  = CountedFor (NonEmpty Text)   -- the parties its giver answered for
  | AnotherDecision              -- it names a decision that is not this one
  | NothingHeld                  -- the policy says go on, or stop: there is nothing to release
  | AnswersForNoParty            -- its giver answers for no party the hold is for
  deriving (Eq, Show)

-- Why a hold is for a party. A party may be named more than one way.
data Origin
  = Confirmed   -- the decision refers the subject to it
  | Possible    -- the decision may: a refer row naming it is open
  | Named       -- the continuation policy names it for this ruling
  deriving (Eq, Ord, Show, Bounded, Enum)

-- One party a hold is for.
data Held = Held
  { party      :: Text
  , origins    :: [Origin]   -- at least one, in the order above
  , answerers  :: [Text]     -- who may answer for it; nobody, if the policy does not list it
  , approvedBy :: [Text]     -- those of them who approved this decision, once each
  }
  deriving (Eq, Show)

{-
`says` is the policy's entry for the ruling, and `continuation` is
what it comes to once the approvals are read: the same, except that a
hold every party has answered is released and goes on. `held` is
empty unless the policy says hold. `weighed` has one entry per
approval handed in, in the order they were handed in.
-}
data Signal = Signal
  { says         :: Continuation
  , continuation :: Continuation
  , held         :: [Held]
  , weighed      :: [(Approval, Weighed)]
  }
  deriving (Eq, Show)

-- The parties a hold is still waiting on.
awaited :: Signal -> [Text]
awaited found = [ one.party | one <- found.held, null one.approvedBy ]

{-
`about` is the decision the ruling was read from. An approval that
names any other decision is about something else.
-}
signal :: AdmittedContinuation -> Digest -> Ruling -> [Approval] -> Signal
signal policy about ruling approvals =
  case thenFor policy ruling of
    ThenGoOn -> settled GoOn
    ThenStop -> settled Stop
    ThenHold named ->
      let parties = map partyHeld (heldFor named)
      in Signal
           { says         = Hold
           , continuation = if any (\one -> null one.approvedBy) parties then Hold else GoOn
           , held         = parties
           , weighed      = [ (approval, weigh (map (\one -> one.party) parties) approval) | approval <- approvals ]
           }

  where
    settled :: Continuation -> Signal
    settled said =
      Signal { says = said, continuation = said, held = []
             , weighed = [ (approval, if concerns approval then NothingHeld else AnotherDecision) | approval <- approvals ] }

    concerns :: Approval -> Bool
    concerns approval = approval.decision == about

    -- Every party the hold is for, once, with every way it came to
    -- be named: the decision's own first, then the policy's.
    heldFor :: [Text] -> [(Text, [Origin])]
    heldFor named =
      [ (party, [ origin | (origin, parties) <- sources, party `elem` parties ])
      | party <- nub (concatMap snd sources) ]
      where
        sources = [ (Confirmed, confirmed), (Possible, possible), (Named, named) ]

        (confirmed, possible) = case ruling of
          Referred sure unsure -> (NE.toList sure, unsure)
          _                    -> ([], [])

    answerersFor :: Text -> [Text]
    answerersFor party = Map.findWithDefault [] party policy.parties

    answers :: Text -> Text -> Bool
    answers who party = any (sameName who) (answerersFor party)

    partyHeld :: (Text, [Origin]) -> Held
    partyHeld (party, origins) =
      Held { party = party, origins = origins, answerers = answerersFor party
           , approvedBy = nubNames [ approval.by | approval <- approvals, concerns approval, answers approval.by party ] }

    weigh :: [Text] -> Approval -> Weighed
    weigh parties approval
      | not (concerns approval) = AnotherDecision
      | otherwise =
          case [ party | party <- parties, answers approval.by party ] of
            first : rest -> CountedFor (first :| rest)
            []           -> AnswersForNoParty

-- A forge's names for people do not distinguish case.
sameName :: Text -> Text -> Bool
sameName one other = Text.toCaseFold one == Text.toCaseFold other

nubNames :: [Text] -> [Text]
nubNames = foldr (\name kept -> name : filter (not . sameName name) kept) []
