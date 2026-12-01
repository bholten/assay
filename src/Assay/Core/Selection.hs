{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
Selection: what a cohort of assessments looks like, and where a
choice is still owed.

It takes dossiers and nothing else. It describes structure and never
ranks: it does not score, does not weigh one axis against another,
and fills in no value that was not measured. Its strongest statement
is that one candidate is not dominated by any other.

The steps, as a person would take them:

  1. Take in the dossiers. One that cannot be read, or carries no
     assessment, is set aside.
  2. Group them by the question they answer: the same standard, the
     same procedure, the same declared axes. Nothing is compared
     across groups.
  3. Look for a subject that appears twice. If its dossiers agree in
     everything read here, the subject counts once, and every one of
     its dossiers is kept on record: they are different dossiers that
     this standard cannot tell apart. If they differ, the subject is
     set aside: neither is chosen.
  4. Sort by classification: eligible, rejected, unresolved.
  5. Place each eligible candidate by the axes that apply to it. One
     with an axis that is not established cannot be placed.
  6. Within each partition, find the candidates nothing dominates.
  7. Name the structure.
  8. Say what is still owed, if anything.
-}
module Assay.Core.Selection
  ( -- * What selection reads from a dossier
    Standing(..)
  , Reading(..)
  , Candidate(..)
  , Unusable(..)
  , Input(..)
    -- * What it finds
  , Selection(..)
  , Group(..)
  , Member(..)
  , Divided(..)
  , Unplaced(..)
  , Partition(..)
  , Structure(..)
  , Recommendation(..)
  , Cause(..)
  , select
    -- * Dominance
  , dominates
  , valuesOf
  ) where

import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Scientific (Scientific)
import Data.Text (Text)

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Plan

{-
How one candidate stands on one axis. Three things, and the last two
are different: an axis that does not apply puts the candidate in a
different sub-question; an axis that was not established is evidence
still missing. The text is the dossier's reason, read by nothing.
-}
data Standing
  = Valued Scientific
  | DoesNotApply
  | NotEstablished Text
  deriving (Eq, Show)

data Reading = Reading
  { axis     :: Axis
  , standing :: Standing
  }
  deriving (Eq, Show)

-- What selection reads from one dossier, and all it reads.
data Candidate = Candidate
  { subject        :: SubjectId
  , standard       :: Digest
  , algebra        :: Text
  , classification :: Classification
  , readings       :: [Reading]
  }
  deriving (Eq, Show)

data Unusable
  = DossierUnreadable Text
  | DossierNotAssessed     -- it records that no assessment was made
  deriving (Eq, Show)

-- A dossier as handed in, named by the digest of its bytes.
data Input
  = Usable Digest Candidate
  | Unusable Digest Unusable
  deriving (Eq, Show)

data Selection = Selection
  { unusable       :: [(Digest, Unusable)]
  , groups         :: [Group]
  , recommendation :: Recommendation
  , causes         :: [Cause]
  }
  deriving (Eq, Show)

-- Candidates that answer the same question. `standard`, `algebra` and
-- `axes` are what they have in common.
data Group = Group
  { standard       :: Digest
  , algebra        :: Text
  , axes           :: [Axis]
  , divided        :: [Divided]
  , eligible       :: [Member]
  , rejected       :: [Member]
  , unresolved     :: [Member]
  , unplaced       :: [Unplaced]
  , partitions     :: [Partition]
  , structure      :: Structure
  , recommendation :: Recommendation
  , causes         :: [Cause]
  }
  deriving (Eq, Show)

{-
A subject that stands, with every dossier that speaks for it. More
than one means the dossiers agree in everything selection reads. They
are still different records, and agreeing here says nothing about
whether the evidence behind them is the same.
-}
data Member = Member
  { subject        :: SubjectId
  , dossiers       :: NonEmpty Digest
  , classification :: Classification
  }
  deriving (Eq, Show)

-- A subject whose dossiers differ. It is in no bucket.
data Divided = Divided
  { subject  :: SubjectId
  , dossiers :: NonEmpty Digest
  }
  deriving (Eq, Show)

-- An eligible candidate that cannot be compared with the others yet:
-- the axes named are not established, with the dossier's reason.
data Unplaced = Unplaced
  { subject :: SubjectId
  , missing :: NonEmpty (Text, Text)
  }
  deriving (Eq, Show)

-- Eligible candidates to which the same axes apply.
data Partition = Partition
  { axes      :: [Text]
  , members   :: [SubjectId]
  , front     :: [SubjectId]
  , dominated :: [(SubjectId, NonEmpty SubjectId)]  -- a candidate, and everything that dominates it
  , structure :: Structure
  }
  deriving (Eq, Show)

data Structure
  = NoViableCandidate
  | NoCurrentlyViableCandidate
  | SingleViableCandidate
  | UnrankedViableSet
  | UniqueNondominatedCandidate
  | MeasuredEquivalence
  | ParetoTradeoff
  | SplitByApplicability
  deriving (Eq, Show)

{-
What is owed. The first three say the structure is settled as far as
these dossiers go. The `Adjudicate` ones name a question the dossiers
cannot answer. None of them says "accept".
-}
data Recommendation
  = NoneViable
  | OneViable
  | OneNondominated
  | AdjudicatePreference
  | AdjudicateApplicability
  | AdjudicateEvidence
  | AdjudicateInstability
  | AdjudicateInputs
  | Heterogeneous
  | NothingToSelectFrom
  deriving (Eq, Show)

data Cause
  = InputsIncomplete
  | MixedQuestions
  | ReplicateInstability
  | UnresolvedEvidence
  | IncompleteMeasurement
  | ApplicabilityPartitioned
  deriving (Eq, Show)

-- An axis as a value that can be ordered, for grouping.
type AxisKey = (Text, Text, Text, Bool, Text)

axisKey :: Axis -> AxisKey
axisKey axis = (axis.id, axis.probe, axis.observation, axis.direction == Maximize, axis.unit)

-- Copies of a dossier (the same bytes) count once. The result does
-- not depend on the order the dossiers were handed in.
select :: [Input] -> Selection
select inputs =
  Selection
    { unusable       = Map.toAscList unusable
    , groups         = groups
    , recommendation = recommendation
    , causes         = causes
    }

  where
    unusable   = Map.fromList [ (digest, why) | Unusable digest why <- inputs ]
    candidates = Map.fromList [ (digest, candidate) | Usable digest candidate <- inputs ]

    grouped :: Map (Digest, Text, [AxisKey]) [(Digest, Candidate)]
    grouped = Map.fromListWith (flip (++))
      [ ((candidate.standard, candidate.algebra, questionOf candidate), [(digest, candidate)])
      | (digest, candidate) <- Map.toAscList candidates ]

    groups = map (uncurry group) (Map.toAscList grouped)

    recommendation
      | not (Map.null unusable) = AdjudicateInputs
      | otherwise =
          case groups of
            []    -> NothingToSelectFrom
            [one] -> one.recommendation
            _     -> Heterogeneous

    causes = concat
      [ [ InputsIncomplete | not (Map.null unusable) ]
      , [ MixedQuestions | length groups > 1 ]
      , concat [ one.causes | [one] <- [groups] ]
      ]

-- The axes a candidate's dossier declares, in a fixed order.
questionOf :: Candidate -> [AxisKey]
questionOf candidate = Map.elems (Map.fromList [ (reading.axis.id, axisKey reading.axis) | reading <- candidate.readings ])

-- All candidates here share a standard, a procedure and their axes.
group :: (Digest, Text, [AxisKey]) -> [(Digest, Candidate)] -> Group
group (standard, algebra, question) candidates =
  Group
    { standard       = standard
    , algebra        = algebra
    , axes           = declared
    , divided        = divided
    , eligible       = [ member | (member, _) <- eligible ]
    , rejected       = [ member | (member, _) <- standing, member.classification == Reject ]
    , unresolved     = unresolved
    , unplaced       = unplaced
    , partitions     = partitions
    , structure      = structure
    , recommendation = recommendation
    , causes         = causes
    }

  where
    declared :: [Axis]
    declared =
      [ Axis { id = name, probe = probe, observation = observation
             , direction = if larger then Maximize else Minimize, unit = unit }
      | (name, probe, observation, larger, unit) <- question ]

    directions :: Map Text Direction
    directions = Map.fromList [ (axis.id, axis.direction) | axis <- declared ]

    -- Step 3. Every dossier for each subject, in digest order.
    bySubject :: Map SubjectId (NonEmpty (Digest, Candidate))
    bySubject = Map.fromListWith (flip (<>)) [ (candidate.subject, (digest, candidate) :| []) | (digest, candidate) <- candidates ]

    agree :: NonEmpty (Digest, Candidate) -> Bool
    agree ((_, first) :| rest) = all (\(_, other) -> sameResult first other) rest

    divided =
      [ Divided { subject = subject, dossiers = NE.map fst entries }
      | (subject, entries) <- Map.toAscList bySubject, not (agree entries) ]

    conflicted = not (null divided)

    -- Each subject that stands, once, with all its dossiers. They
    -- agree, so any one of them serves for what follows.
    standing :: [(Member, Candidate)]
    standing =
      [ (Member { subject = subject, dossiers = NE.map fst entries, classification = candidate.classification }, candidate)
      | (subject, entries@((_, candidate) :| _)) <- Map.toAscList bySubject
      , agree entries ]

    -- Step 4.
    eligible   = [ entry | entry@(member, _) <- standing, isEligible member.classification ]
    unresolved = [ member | (member, _) <- standing, member.classification == Escalate ]

    isEligible (Eligible _) = True
    isEligible _            = False

    -- Step 5. With one eligible candidate there is nothing to compare
    -- it with, so nothing about its axes is owed.
    comparing = length eligible > 1

    unplaced =
      [ Unplaced { subject = member.subject, missing = missing }
      | comparing
      , (member, candidate) <- eligible
      , Just missing <- [NE.nonEmpty (notEstablished candidate)] ]

    placed =
      [ entry | entry@(_, candidate) <- eligible, not comparing || null (notEstablished candidate) ]

    partitions =
      [ partition directions applying members
      | (applying, members) <- Map.toAscList (Map.fromListWith (flip (++))
          [ (Map.keys (valuesOf candidate), [(member.subject, valuesOf candidate)]) | (member, candidate) <- placed ]) ]

    -- Step 7.
    structure
      | null eligible = if conflicted || not (null unresolved) then NoCurrentlyViableCandidate else NoViableCandidate
      | not comparing = SingleViableCandidate
      | otherwise =
          case partitions of
            []    -> UnrankedViableSet
            [one] | length one.members > 1 -> one.structure
                  | otherwise              -> UnrankedViableSet
            _     -> SplitByApplicability

    -- Step 8. The first question that is still open.
    recommendation
      | conflicted                                   = AdjudicateInstability
      | not (null unresolved) || not (null unplaced) = AdjudicateEvidence
      | otherwise =
          case structure of
            NoViableCandidate           -> NoneViable
            NoCurrentlyViableCandidate  -> AdjudicateEvidence
            SingleViableCandidate       -> OneViable
            UniqueNondominatedCandidate -> OneNondominated
            UnrankedViableSet           -> AdjudicatePreference
            MeasuredEquivalence         -> AdjudicatePreference
            ParetoTradeoff              -> AdjudicatePreference
            SplitByApplicability        -> AdjudicateApplicability

    causes = concat
      [ [ ReplicateInstability | conflicted ]
      , [ UnresolvedEvidence | not (null unresolved) ]
      , [ IncompleteMeasurement | not (null unplaced) ]
      , [ ApplicabilityPartitioned | length partitions > 1 ]
      ]

-- The axes on which a candidate has a value.
valuesOf :: Candidate -> Map Text Scientific
valuesOf candidate = Map.fromList [ (reading.axis.id, value) | reading <- candidate.readings, Valued value <- [reading.standing] ]

notEstablished :: Candidate -> [(Text, Text)]
notEstablished candidate =
  sortOn fst [ (reading.axis.id, reason) | reading <- candidate.readings, NotEstablished reason <- [reading.standing] ]

{-
Two dossiers for one subject agree when selection would treat them
alike. Two rejections agree, and so do two escalations, however far
the evidence went in each: neither is compared with anything. Two
eligible results agree only if they stand the same way on every axis.
-}
sameResult :: Candidate -> Candidate -> Bool
sameResult a b =
  case (a.classification, b.classification) of
    (Reject, Reject)             -> True
    (Escalate, Escalate)         -> True
    (Eligible how, Eligible too) -> how == too && standings a == standings b
    _                            -> False

  where
    standings :: Candidate -> Map Text (Maybe (Maybe Scientific))
    standings candidate = Map.fromList
      [ (reading.axis.id, case reading.standing of
                            Valued value     -> Just (Just value)
                            DoesNotApply     -> Just Nothing
                            NotEstablished _ -> Nothing)
      | reading <- candidate.readings ]

-- Step 6, for the candidates to which exactly these axes apply.
partition :: Map Text Direction -> [Text] -> [(SubjectId, Map Text Scientific)] -> Partition
partition directions applying members =
  Partition
    { axes      = applying
    , members   = map fst members
    , front     = front
    , dominated = dominated
    , structure = structure
    }

  where
    better :: [Bool]
    better = [ Map.lookup axis directions == Just Maximize | axis <- applying ]

    vector :: Map Text Scientific -> [Scientific]
    vector values = [ value | axis <- applying, Just value <- [Map.lookup axis values] ]

    dominatorsOf :: (SubjectId, Map Text Scientific) -> [SubjectId]
    dominatorsOf (subject, values) =
      [ other | (other, others) <- members, other /= subject, dominates better (vector others) (vector values) ]

    front     = [ subject | member@(subject, _) <- members, null (dominatorsOf member) ]
    dominated = [ (subject, by) | member@(subject, _) <- members, Just by <- [NE.nonEmpty (dominatorsOf member)] ]

    frontValues = [ vector values | (subject, values) <- members, subject `elem` front ]

    structure =
      case (members, applying, frontValues) of
        ([_], _, _)             -> SingleViableCandidate
        (_, [], _)              -> UnrankedViableSet
        (_, _, [_])             -> UniqueNondominatedCandidate
        (_, _, first : rest)
          | all (== first) rest -> MeasuredEquivalence
        _                       -> ParetoTradeoff

{-
`dominates better xs ys`: xs is no worse than ys on every axis and
strictly better on at least one. `better` says, axis by axis, whether
larger is better. No candidate dominates itself, and with no axes
nothing dominates anything.
-}
dominates :: [Bool] -> [Scientific] -> [Scientific] -> Bool
dominates better xs ys = notElem LT verdicts && elem GT verdicts
  where
    verdicts = zipWith3 (\larger x y -> if larger then compare x y else compare y x) better xs ys
