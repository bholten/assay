{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}

{-
The case: how one subject stands, in the only terms a policy may ask
about.

Each question has a closed set of answers. A policy can ask nothing
else, and the part of the Warden that applies a policy sees nothing
else: it does not see a dossier, a selection or an explanation. The
answers are worked out elsewhere (`Warden.Case`), from Assay's own
results.

A question comes to one of three things, and the last two are
different:

  * an answer is established;
  * the question does not arise (a rejected subject has no place in
    the cohort);
  * no answer is established: the documents handed in do not give
    one.

The documents record incompleteness in many places, and each such
record is an answer: `Unresolved`, `Divided`, `Unplaced`,
`NotCompared`, `FlagNotEvaluated`, `Incomplete`. Assay established
each of them. "Not established" is narrower: there is no
authoritative answer at all (`Unknown`).
-}
module Warden.Core.Case
  ( -- * Questions and their answers
    Standing(..)
  , Eligibility(..)
  , Place(..)
  , Against(..)
  , Flag(..)
  , Inputs(..)
    -- * What a question came to
  , Finding(..)
  , Unknown(..)
  , Reason(..)
    -- * The case
  , Case(..)
  , flagOf
  ) where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)

import Assay.Core.Digest

-- `Divided`: the subject's dossiers differ, and none is preferred.
-- `Unplaced`: it is eligible, there are others to compare it with,
-- and one of its axes is not established.
data Standing
  = Eligible
  | Rejected
  | Unresolved
  | Divided
  | Unplaced
  deriving (Eq, Ord, Show, Enum, Bounded)

-- Assay's own distinction, read and never worked out here.
-- `Substantive`: at least one required probe was discharged by a
-- finding that applies to the subject. `Vacuous`: none was.
data Eligibility
  = Substantive
  | Vacuous
  deriving (Eq, Ord, Show, Enum, Bounded)

{-
Where an eligible, placed subject stands among the others. The first
three are three different ways of not being ranked, and they are kept
apart: having no axes is not having no competitors.

  * `OnlyCandidate`: no other eligible subject at all.
  * `SetApart`: there are others, and none shares its axes or is
    placed beside it.
  * `Unranked`: there are others beside it, and no axis applies.
  * `AloneOnFront`: it dominates every other.
  * `OnFrontWithOthers`: nothing dominates it, and it is not alone.
  * `Dominated`.
-}
data Place
  = OnlyCandidate
  | SetApart
  | Unranked
  | AloneOnFront
  | OnFrontWithOthers
  | Dominated
  deriving (Eq, Ord, Show, Enum, Bounded)

-- How the subject stands against the reference. `Level` needs at
-- least one axis to be level on.
data Against
  = Ahead
  | Level
  | Mixed
  | Behind
  | NotCompared
  deriving (Eq, Ord, Show, Enum, Bounded)

-- The outcome of an advisory rule, as the dossier records it.
-- `FlagNotEvaluated` is an answer: the dossier says the rule was not
-- evaluated.
data Flag
  = FlagFired
  | FlagNotFired
  | FlagVacuous
  | FlagNotEvaluated
  deriving (Eq, Ord, Show, Enum, Bounded)

-- Whether every dossier handed in could be used.
data Inputs
  = Complete
  | Incomplete
  deriving (Eq, Ord, Show, Enum, Bounded)

-- Why there is no one answer.
data Unknown
  = DossiersDiffer     -- the subject's dossiers do not record the same thing
  | NoSuchRule         -- no dossier about the subject lists an advisory rule of that name
  | SeveralQuestions   -- the subject's dossiers fall in more than one group, and nothing is compared across groups
  deriving (Eq, Ord, Show, Enum, Bounded)

data Finding a
  = Established a
  | DoesNotArise
  | NotEstablished Unknown
  deriving (Eq, Show)

-- Why the subject and the reference were not compared. Kept for
-- whoever reads the decision; a policy cannot ask about it.
data Reason
  = NoReference          -- none was named
  | ReferenceAbsent      -- no dossier handed in is about it
  | NotEligible          -- one of the two is rejected, unresolved or divided
  | DifferentQuestions   -- they are in different groups
  | NotPlaced            -- an axis is not established for one of them
  | DifferentAxesApply   -- they are in different partitions
  | NoAxisApplies        -- nothing to compare them on
  deriving (Eq, Ord, Show, Enum, Bounded)

data Case = Case
  { standards   :: [Digest]              -- every standard a dossier about the subject was assessed under
  , standing    :: Finding Standing
  , eligibility :: Finding Eligibility
  , cohort      :: Finding Place
  , reference   :: Finding Against
  , comparedOn  :: [Text]                -- the axes, when the two were compared
  , notCompared :: Maybe Reason          -- present exactly when the answer is `NotCompared`
  , flags       :: Map Text (Finding Flag)
  , inputs      :: Finding Inputs
  }
  deriving (Eq, Show)

-- A flag nobody recorded has no established answer. It is never
-- taken for one that did not fire.
flagOf :: Text -> Case -> Finding Flag
flagOf name found = Map.findWithDefault (NotEstablished NoSuchRule) name found.flags
