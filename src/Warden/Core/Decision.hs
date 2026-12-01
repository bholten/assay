{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}

{-
The decision: a policy applied to a case.

As a person would do it, with the policy as a form and the case
beside it:

  0. If the subject was assessed under a standard the policy does not
     list, the policy has nothing to say: out of scope.
  1. Take each row. A condition holds, fails, or is not established.
     The row applies when every condition holds; it does not apply
     when any fails, whatever else is unknown; otherwise it is open.
  2. Go down the three kinds of row, strictest first: forbid, refer,
     permit. At each kind:
       * if a row of that kind applies, that is the ruling;
       * if none applies and one is open, the ruling is undetermined,
         because that row could change it;
       * otherwise go on to the next kind.
  3. If nothing was found, the ruling is undetermined: no row
     applies. Silence is never assent.

So an open row stops only a ruling it could change. A ruling that is
given would be the same however the open rows came out.

Each row is read alone: nothing here reasons about how two open rows
relate. That can leave a case undetermined that a cleverer reading
would settle. It cannot give a ruling that an answer would overturn.

This module sees a policy and a case, and nothing of Assay's.
-}
module Warden.Core.Decision
  ( Verdict(..)
  , State(..)
  , Examined(..)
  , Cause(..)
  , Ruling(..)
  , Decision(..)
  , decide
  , holds
    -- * What a person should look at
  , Brief(..)
  , brief
  ) where

import Data.List (nub)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)

import Warden.Core.Case
import Warden.Core.Policy

-- What one condition came to.
data Verdict
  = Holds
  | Fails
  | Unsettled   -- the answer is not established
  deriving (Eq, Show)

data State
  = Applies
  | DoesNotApply
  | Open
  deriving (Eq, Show)

-- One row, as examined: each condition with what it came to.
data Examined = Examined
  { row        :: Row
  , conditions :: [(Condition, Verdict)]
  , state      :: State
  }
  deriving (Eq, Show)

-- Why nothing was ruled. `NotSettled` names the open rows that
-- stopped the ruling.
data Cause
  = NotSettled (NonEmpty Text)
  | NoRowApplies
  deriving (Eq, Show)

{-
`Referred` keeps two lists and never merges them. The first is the
parties of the refer rows that apply: they are confirmed. The second
is the open refer rows, each with its party: someone who may also be
owed a look, depending on an answer that is not established.
-}
data Ruling
  = OutOfScope
  | Forbidden
  | Referred (NonEmpty Text) [(Text, Text)]
  | Permitted
  | Undetermined Cause
  deriving (Eq, Show)

-- One record per row, in the policy's order. No row is examined for
-- a subject that is out of scope.
data Decision = Decision
  { ruling :: Ruling
  , rows   :: [Examined]
  }
  deriving (Eq, Show)

holds :: Case -> Condition -> Verdict
holds found condition =
  case condition of
    StandingIn wanted    -> among wanted found.standing
    EligibilityIn wanted -> among wanted found.eligibility
    CohortIn wanted      -> among wanted found.cohort
    ReferenceIn wanted   -> among wanted found.reference
    FlagIn name wanted   -> among wanted (flagOf name found)
    InputsIn wanted      -> among wanted found.inputs

  where
    -- A question that does not arise has no answer, so no condition
    -- on it holds. Nothing is missing.
    among :: Eq a => NonEmpty a -> Finding a -> Verdict
    among wanted (Established answer)
      | answer `elem` wanted         = Holds
      | otherwise                    = Fails
    among _      DoesNotArise        = Fails
    among _      (NotEstablished _)  = Unsettled

-- In a conjunction a failure outweighs an unknown.
examine :: Case -> Row -> Examined
examine found row =
  Examined { row = row, conditions = verdicts, state = state }

  where
    verdicts = [ (condition, holds found condition) | condition <- row.conditions ]

    state
      | any ((== Fails) . snd) verdicts     = DoesNotApply
      | any ((== Unsettled) . snd) verdicts = Open
      | otherwise                           = Applies

decide :: AdmittedPolicy -> Case -> Decision
decide policy found
  | any (`notElem` policy.standards) found.standards = Decision { ruling = OutOfScope, rows = [] }
  | otherwise                                        = Decision { ruling = ruling, rows = examined }

  where
    examined = map (examine found) policy.rows

    forbids = [ one | one <- examined, Forbid <- [one.row.outcome] ]
    refers  = [ (one, party) | one <- examined, Refer party <- [one.row.outcome] ]
    permits = [ one | one <- examined, Permit <- [one.row.outcome] ]

    ruling =
      step forbids (const Forbidden) $
        step (map fst refers) (const referred) $
          step permits (const Permitted) $
            Undetermined NoRowApplies

    -- One kind of row.
    step :: [Examined] -> (NonEmpty Examined -> Ruling) -> Ruling -> Ruling
    step kind found' next =
      case (NE.nonEmpty (inState Applies kind), NE.nonEmpty (inState Open kind)) of
        (Just applying, _)     -> found' applying
        (Nothing, Just open)   -> Undetermined (NotSettled (NE.map (\one -> one.row.id) open))
        (Nothing, Nothing)     -> next

    inState :: State -> [Examined] -> [Examined]
    inState wanted kind = [ one | one <- kind, one.state == wanted ]

    referred =
      case nub [ party | (one, party) <- refers, one.state == Applies ] of
        first : rest -> Referred (first :| rest) [ (one.row.id, party) | (one, party) <- refers, one.state == Open ]
        []           -> Undetermined NoRowApplies  -- not reached: `step` found a refer row that applies

{-
What a person should look at: the rows that made the ruling what it
is, and the questions those rows asked. It is built from the decision
and adds nothing to it. The exhibit for each question is fixed, and
is written out where the dossiers are at hand.

The rows are every row that applies, every open row that stopped the
ruling, and every open refer row beside a referral that stands. An
open row that could not have changed the ruling is left out.
-}
data Brief = Brief
  { rows      :: [Examined]
  , questions :: [Question]   -- each once, in a fixed order
  }
  deriving (Eq, Show)

brief :: Decision -> Brief
brief decision =
  Brief { rows = material, questions = nub (concatMap asked [AskStanding, AskEligibility, AskCohort, AskReference]
                                             ++ flags ++ asked AskInputs) }

  where
    material = [ one | one <- decision.rows, one.state == Applies || one.row.id `elem` stopping ]

    stopping :: [Text]
    stopping =
      case decision.ruling of
        Undetermined (NotSettled open) -> NE.toList open
        Referred _ possible            -> map fst possible
        _                              -> []

    raised :: [Question]
    raised = [ questionOf condition | one <- material, (condition, _) <- one.conditions ]

    asked :: Question -> [Question]
    asked question = [ question | question `elem` raised ]

    flags :: [Question]
    flags = nub [ AskFlag name | AskFlag name <- raised ]
