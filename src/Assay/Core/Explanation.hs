{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
Why a selection came out as it did.

An explanation asserts nothing the selection does not. It is built
from the selection itself, so it cannot disagree with it about who is
in a partition, who is on its front, or who dominates whom. What it
adds is the reasons, and the values the reasons rest on, which the
selection leaves in the dossiers.

For each partition it answers:

  * Why is a candidate on the front? For every other candidate that
    is better somewhere: where this one is ahead, which is why that
    one does not dominate it.
  * Why is a candidate dominated? For each candidate that dominates
    it: the axes on which that one is strictly better, and the axes
    on which the two are equal.
  * Which candidates cannot be told apart under this standard?
  * Which axes do any work? For each axis: what the front would be
    without it.
-}
module Assay.Core.Explanation
  ( Explanation(..)
  , GroupExplanation(..)
  , PartitionExplanation(..)
  , OnFront(..)
  , Rival(..)
  , Dominated(..)
  , Dominator(..)
  , AxisEffect(..)
  , explain
  ) where

import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Scientific (Scientific)
import Data.Text (Text)

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Plan
import Assay.Core.Selection

data Explanation = Explanation
  { selection :: Selection
  , groups    :: [GroupExplanation]
  }
  deriving (Eq, Show)

data GroupExplanation = GroupExplanation
  { group      :: Group
  , partitions :: [PartitionExplanation]
  }
  deriving (Eq, Show)

data PartitionExplanation = PartitionExplanation
  { partition         :: Partition
  , values            :: [(SubjectId, Map Text Scientific)]
  , front             :: [OnFront]
  , dominated         :: [Dominated]
  , indistinguishable :: [NonEmpty SubjectId]
  , effects           :: [AxisEffect]
  }
  deriving (Eq, Show)

-- A candidate nothing dominates, and every candidate that is better
-- than it somewhere.
data OnFront = OnFront
  { subject :: SubjectId
  , rivals  :: [Rival]
  }
  deriving (Eq, Show)

-- `behind`: where the rival is better. `ahead`: where the candidate
-- is better, which is why the rival does not dominate it.
data Rival = Rival
  { subject :: SubjectId
  , ahead   :: NonEmpty Text
  , behind  :: NonEmpty Text
  }
  deriving (Eq, Show)

data Dominated = Dominated
  { subject :: SubjectId
  , by      :: NonEmpty Dominator
  }
  deriving (Eq, Show)

-- On `better` the dominator is strictly better. On `equal` the two
-- are the same. There is no axis on which it is worse.
data Dominator = Dominator
  { subject :: SubjectId
  , better  :: NonEmpty Text
  , equal   :: [Text]
  }
  deriving (Eq, Show)

-- What the front would be if this axis were not compared. An axis is
-- decisive when that differs from the front as it is.
data AxisEffect = AxisEffect
  { axis         :: Text
  , frontWithout :: [SubjectId]
  , decisive     :: Bool
  }
  deriving (Eq, Show)

explain :: [Input] -> Explanation
explain inputs =
  Explanation
    { selection = made
    , groups    = map explainGroup made.groups
    }

  where
    made = select inputs

    candidates :: Map Digest Candidate
    candidates = Map.fromList [ (digest, candidate) | Usable digest candidate <- inputs ]

    explainGroup :: Group -> GroupExplanation
    explainGroup found =
      GroupExplanation
        { group      = found
        , partitions = map (explainPartition larger standings) found.partitions
        }

      where
        larger :: Map Text Bool
        larger = Map.fromList [ (declared.id, declared.direction == Maximize) | declared <- found.axes ]

        -- A member's dossiers agree, so the first speaks for all.
        standings :: Map SubjectId (Map Text Scientific)
        standings = Map.fromList
          [ (member.subject, valuesOf candidate)
          | member <- found.eligible
          , Just candidate <- [Map.lookup (NE.head member.dossiers) candidates] ]

explainPartition :: Map Text Bool -> Map SubjectId (Map Text Scientific) -> Partition -> PartitionExplanation
explainPartition larger standings found =
  PartitionExplanation
    { partition         = found
    , values            = members
    , front             = [ OnFront { subject = subject, rivals = rivalsOf subject } | subject <- found.front ]
    , dominated         = [ Dominated { subject = subject, by = by }
                          | (subject, dominators) <- found.dominated
                          , Just by <- [NE.nonEmpty
                              [ Dominator { subject = other, better = better, equal = axesWhere EQ other subject }
                              | other <- NE.toList dominators
                              , Just better <- [NE.nonEmpty (axesWhere GT other subject)] ]] ]
    , indistinguishable = [ subjects
                          | subjects@(_ :| _ : _) <- Map.elems (Map.fromListWith (flip (<>))
                              [ (Map.toAscList standing, subject :| []) | (subject, standing) <- members ]) ]
    , effects           = map effect found.axes
    }

  where
    members :: [(SubjectId, Map Text Scientific)]
    members = [ (subject, Map.findWithDefault Map.empty subject standings) | subject <- found.members ]

    -- How the first stands against the second on one axis: GT is better.
    against :: SubjectId -> SubjectId -> Text -> Ordering
    against one other name =
      case (valueOf one, valueOf other) of
        (Just x, Just y)
          | Map.lookup name larger == Just True -> compare x y
          | otherwise                           -> compare y x
        _ -> EQ

      where
        valueOf subject = Map.lookup subject standings >>= Map.lookup name

    axesWhere :: Ordering -> SubjectId -> SubjectId -> [Text]
    axesWhere verdict one other = [ name | name <- found.axes, against one other name == verdict ]

    rivalsOf :: SubjectId -> [Rival]
    rivalsOf subject =
      [ Rival { subject = other, ahead = ahead, behind = behind }
      | other <- found.members, other /= subject
      , Just behind <- [NE.nonEmpty (axesWhere LT subject other)]
      , Just ahead  <- [NE.nonEmpty (axesWhere GT subject other)] ]

    effect :: Text -> AxisEffect
    effect name =
      AxisEffect { axis = name, frontWithout = without, decisive = without /= found.front }

      where
        remaining = filter (/= name) found.axes
        better    = [ Map.lookup other larger == Just True | other <- remaining ]
        vector standing = [ value | other <- remaining, Just value <- [Map.lookup other standing] ]
        without =
          [ subject
          | (subject, standing) <- members
          , not (or [ dominates better (vector rival) (vector standing) | (other, rival) <- members, other /= subject ]) ]
