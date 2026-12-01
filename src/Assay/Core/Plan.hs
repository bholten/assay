{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The standard: which evidence is required, and which inferences are
authorized from it.

A plan is three flat lists (probes, rules, axes) joined by probe id.
`admit` is the only way to obtain an `AdmittedPlan`: its constructor
is not exported, so every plan the assessment or reconciliation sees
has passed admission.
-}
module Assay.Core.Plan
  ( -- * Vocabulary the standard shares with reports
    SourceRef(..)
  , DeterminateClaim(..)
  , Observation(..)
    -- * Probes
  , Requirement(..)
  , SourcePolicy(..)
  , Probe(..)
    -- * Rules
  , RuleRole(..)
  , Comparison(..)
  , Condition(..)
  , Rule(..)
    -- * Axes
  , Direction(..)
  , Axis(..)
    -- * Admission
  , AdmittedPlan
  , PlanProblem(..)
  , admit
  ) where

import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Scientific (Scientific)
import qualified Data.Set as Set
import Data.Text (Text)
import GHC.Records (HasField(..))

-- Who answers for a claim. Opaque: compared for equality and never
-- interpreted.
newtype SourceRef = SourceRef Text deriving (Eq, Ord, Show)

data DeterminateClaim
  = ClaimSatisfied
  | ClaimViolated
  deriving (Eq, Show)

-- A number is the decimal value it denotes: 76 and 76.0 are equal,
-- and nothing passes through binary floating point.
data Observation
  = Numeric Scientific
  | Textual Text
  | Boolean Bool
  deriving (Eq, Show)

-- Probes
data Requirement
  = NotRequired
  | RequiredMayBeInapplicable
  | RequiredMustApply
  deriving (Eq, Show)

-- Who may answer for a probe's claim. `AnySource` leaves that to
-- whoever collected the evidence, which is an explicit trust choice
-- by the author.  Read by reconciliation only; no step of the
-- assessment consults it.
data SourcePolicy
  = AnySource
  | SourceIs SourceRef
  deriving (Eq, Show)

data Probe = Probe
  { id          :: Text
  , requirement :: Requirement
  , source      :: SourcePolicy
  }
  deriving (Eq, Show)

-- Rule
data RuleRole
  = Terminal
  | Advisory
  deriving (Eq, Show)

data Comparison
  = LessThan
  | LessOrEqual
  | GreaterThan
  | GreaterOrEqual
  | EqualTo
  | NotEqualTo
  deriving (Eq, Show)

data Condition
  = ClaimIs DeterminateClaim
  | ObservationIs Text Comparison Observation
  deriving (Eq, Show)

data Rule = Rule
  { id        :: Text
  , probe     :: Text
  , role      :: RuleRole
  , condition :: Condition
  }
  deriving (Eq, Show)

-- Axis
data Direction
  = Maximize
  | Minimize
  deriving (Eq, Show)

data Axis = Axis
  { id          :: Text
  , probe       :: Text
  , observation :: Text
  , direction   :: Direction
  , unit        :: Text
  }
  deriving (Eq, Show)

{-
A plan that passed admission. Deliberately not a record: a record's
fields, once exported, would let `plan { rules = ... }` build an
unadmitted plan without the constructor. The three instances below
give read-only `plan.probes`, `plan.rules` and `plan.axes` instead.
-}
data AdmittedPlan = AdmittedPlan [Probe] [Rule] [Axis]
  deriving (Eq, Show)

instance HasField "probes" AdmittedPlan [Probe] where
  getField (AdmittedPlan probes _ _) = probes

instance HasField "rules" AdmittedPlan [Rule] where
  getField (AdmittedPlan _ rules _) = rules

instance HasField "axes" AdmittedPlan [Axis] where
  getField (AdmittedPlan _ _ axes) = axes

data PlanProblem
  = NoProbes
  | DuplicateProbe Text
  | DuplicateRule Text
  | DuplicateAxis Text
  | RuleProbeUndeclared Text Text           -- rule; probe
  | AxisProbeUndeclared Text Text           -- axis; probe
  | TerminalRuleOnUnrequiredProbe Text Text -- rule; probe
  | OrderingNeedsNumber Text                -- rule
  deriving (Eq, Show)

{-
Admission. The assessment relies on these refusals and does not
re-check them. Every problem is reported, not only the first.

Admitted on purpose, where the Rust prototype differs or one might
expect a refusal: an axis on a probe that is not required, and a plan
with no required probe at all (it is then `Eligible Vacuously`).
-}
admit :: [Probe] -> [Rule] -> [Axis] -> Either (NonEmpty PlanProblem) AdmittedPlan
admit probes rules axes =
  case NE.nonEmpty found of
    Nothing       -> Right (AdmittedPlan probes rules axes)
    Just refusals -> Left refusals

  where
    declared = Set.fromList [ probe.id | probe <- probes ]
    required = Set.fromList [ probe.id | probe <- probes, probe.requirement /= NotRequired ]

    found = concat
      [ [ NoProbes | null probes ]
      , map DuplicateProbe (duplicates [ probe.id | probe <- probes ])
      , map DuplicateRule  (duplicates [ rule.id  | rule  <- rules ])
      , map DuplicateAxis  (duplicates [ axis.id  | axis  <- axes ])
      , [ RuleProbeUndeclared rule.id rule.probe
        | rule <- rules, not (rule.probe `Set.member` declared) ]
      , [ AxisProbeUndeclared axis.id axis.probe
        | axis <- axes, not (axis.probe `Set.member` declared) ]
        -- A source whose answer can reject must not go unconsulted
        -- while the subject is found eligible.
      , [ TerminalRuleOnUnrequiredProbe rule.id rule.probe
        | rule <- rules
        , rule.role == Terminal
        , rule.probe `Set.member` declared
        , not (rule.probe `Set.member` required) ]
      , [ OrderingNeedsNumber rule.id
        | rule <- rules
        , ObservationIs _ op expected <- [rule.condition]
        , isOrdering op
        , not (isNumeric expected) ]
      ]

    isOrdering op = op `notElem` [EqualTo, NotEqualTo]

    isNumeric (Numeric _) = True
    isNumeric _           = False

duplicates :: [Text] -> [Text]
duplicates xs =
  [ x | (x, n) <- Map.toList (Map.fromListWith (+) [ (x, 1 :: Int) | x <- xs ]), n > 1 ]
