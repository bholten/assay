{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}

{-
From dossiers to a case.

This is the one place where the Warden meets Assay. It is handed
dossiers, on the terms selection takes them, and works out how one
subject stands (`Warden.Core.Case`). The rules it keeps:

  * Everything about the cohort comes from Assay's `explain`, and
    from nowhere else: groups, who is eligible, partitions, fronts,
    who dominates whom, which candidates cannot be told apart.
    Nothing here compares two numbers.
  * How the subject stands against a reference is Assay's
    explanation of those two, taken alone. Whether one candidate
    dominates another does not depend on who else is in the cohort.
  * The outcome of each advisory rule (a flag) is read from the
    subject's own dossiers. No classification is worked out here.
  * No dossier is preferred to another. If the subject's dossiers do
    not record the same outcome for a flag, the flag has no
    established answer.

It also keeps the materials a brief is written from: the parts of
the dossiers and the explanations that the answers were read off.
-}
module Warden.Case
  ( Materials(..)
  , Compared(..)
  , caseOf
  ) where

import Data.ByteString (ByteString)
import Data.List (nub, sort, (\\))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Text (Text)

import qualified Assay.Core.Algebra as A
import Assay.Core.Digest
import qualified Assay.Core.Explanation as E
import qualified Assay.Core.Plan as P
import Assay.Core.Record (Record(..))
import qualified Assay.Core.Selection as S
import Assay.Selection (inputOf, readDossier)
import Warden.Core.Case

-- What the answers were read off, for whoever writes the brief.
data Materials = Materials
  { mine      :: [(Digest, Record)]              -- the dossiers about the subject, in digest order
  , unusable  :: [(Digest, S.Unusable)]          -- dossiers handed in that could not be used
  , missing   :: [(Text, Text)]                  -- when unplaced: each axis not established, and why
  , partition :: Maybe E.PartitionExplanation    -- the subject's partition, in the whole cohort
  , others    :: [A.SubjectId]                   -- eligible subjects of its group that are not in that partition
  , pair      :: Maybe Compared                  -- the subject and the reference, taken alone
  }
  deriving (Eq, Show)

-- The two as Assay explains them, and where each stands: the axes on
-- which the subject is ahead, those on which it is behind, and those
-- on which the two are equal. Read off the explanation's own lists.
data Compared = Compared
  { explained :: E.PartitionExplanation
  , ahead     :: [Text]
  , behind    :: [Text]
  , equal     :: [Text]
  }
  deriving (Eq, Show)

-- Nothing when no usable dossier handed in is about the subject:
-- there is then no case to rule on.
caseOf :: Text -> Maybe Text -> [ByteString] -> Maybe (Case, Materials)
caseOf subject reference bytes
  | null mine = Nothing
  | otherwise = Just (found, materials)

  where
    -- Copies of a dossier count once, and the order they were handed
    -- in changes nothing.
    handed :: [(Digest, Either S.Unusable Record)]
    handed = Map.toAscList (Map.fromList (map readDossier bytes))

    usable :: [(Digest, Record)]
    usable = [ (digest, record) | (digest, Right record) <- handed ]

    about :: Text -> [(Digest, Record)]
    about name = [ entry | entry@(_, record) <- usable, record.candidate.subject == A.SubjectId name ]

    mine = about subject
    me   = A.SubjectId subject

    whole :: E.Explanation
    whole = E.explain (map inputOf handed)

    -- The groups the subject appears in. More than one means its
    -- dossiers answer different questions.
    groups :: [E.GroupExplanation]
    groups = [ explained | explained <- whole.groups, me `elem` subjectsIn explained.group ]

    inputs :: Finding Inputs
    inputs = Established (if null whole.selection.unusable then Complete else Incomplete)

    -- Every advisory rule a dossier about the subject lists.
    advisory :: [Text]
    advisory = sort (nub [ rule.findingRule | (_, record) <- mine, rule <- record.assessment.ruleFindings, isAdvisory rule ])

    (found, materials) =
      case groups of
        [one] -> inGroup one
        _     -> severalQuestions

    base :: Materials
    base = Materials
      { mine = mine, unusable = whole.selection.unusable
      , missing = [], partition = Nothing, others = [], pair = Nothing }

    severalQuestions :: (Case, Materials)
    severalQuestions =
      ( Case
          { standards   = standardsOf mine
          , standing    = NotEstablished SeveralQuestions
          , eligibility = NotEstablished SeveralQuestions
          , cohort      = NotEstablished SeveralQuestions
          , reference   = NotEstablished SeveralQuestions
          , comparedOn  = []
          , notCompared = Nothing
          , flags       = Map.fromList [ (name, NotEstablished SeveralQuestions) | name <- advisory ]
          , inputs      = inputs
          }
      , base )

    inGroup :: E.GroupExplanation -> (Case, Materials)
    inGroup explained =
      ( Case
          { standards   = standardsOf mine
          , standing    = Established standing
          , eligibility = eligibility
          , cohort      = maybe DoesNotArise Established place
          , reference   = Established against
          , comparedOn  = comparedOn
          , notCompared = notCompared
          , flags       = Map.fromList [ (name, flag name) | name <- advisory ]
          , inputs      = inputs
          }
      , base { missing = missing, partition = mineIn, others = others, pair = pair } )

      where
        group = explained.group

        unplaced = [ entry | entry <- group.unplaced, entry.subject == me ]
        missing  = concat [ NE.toList entry.missing | entry <- unplaced ]

        standing
          | me `elem` map (\entry -> entry.subject) group.divided = Divided
          | me `elem` subjectsOf group.rejected                   = Rejected
          | me `elem` subjectsOf group.unresolved                 = Unresolved
          | not (null unplaced)                                   = Unplaced
          | otherwise                                             = Eligible

        -- Arises for a subject Assay classified eligible, placed or
        -- not. Dossiers that agree, agree on this.
        eligibility =
          case [ member.classification | member <- group.eligible, member.subject == me ] of
            [A.Eligible A.Substantively] -> Established Substantive
            [A.Eligible A.Vacuously]     -> Established Vacuous
            _                            -> DoesNotArise

        -- The partition that holds the subject, when it is eligible
        -- and placed.
        mineIn = case [ part | standing == Eligible, part <- explained.partitions, me `elem` part.partition.members ] of
          [part] -> Just part
          _      -> Nothing

        others = case mineIn of
          Just part -> [ other | other <- subjectsOf group.eligible, other `notElem` part.partition.members ]
          Nothing   -> []

        -- Read from the top; the first line that fits is the answer.
        place = fmap placeIn mineIn

        placeIn :: E.PartitionExplanation -> Place
        placeIn part
          | length group.eligible == 1                 = OnlyCandidate
          | part.partition.members == [me]             = SetApart
          | null part.partition.axes                   = Unranked
          | me `elem` map fst part.partition.dominated = Dominated
          | part.partition.front == [me]               = AloneOnFront
          | otherwise                                  = OnFrontWithOthers

        (against, comparedOn, notCompared, pair) = compared

    -- One flag, across every dossier about the subject.
    flag :: Text -> Finding Flag
    flag name =
      case nub [ outcomeIn record | (_, record) <- mine ] of
        [Just outcome] -> Established outcome
        _              -> NotEstablished DossiersDiffer

      where
        outcomeIn :: Record -> Maybe Flag
        outcomeIn record =
          case [ rule.findingOutcome | rule <- record.assessment.ruleFindings, isAdvisory rule, rule.findingRule == name ] of
            [A.Fired]          -> Just FlagFired
            [A.NotFired]       -> Just FlagNotFired
            [A.Vacuous]        -> Just FlagVacuous
            [A.NotEvaluated _] -> Just FlagNotEvaluated
            _                  -> Nothing

    -- The subject against the reference: Assay's explanation of the
    -- two, taken alone.
    compared :: (Against, [Text], Maybe Reason, Maybe Compared)
    compared =
      case reference of
        Nothing -> without NoReference
        Just name
          | null (about name) -> without ReferenceAbsent
          | otherwise ->
              let two = E.explain [ S.Usable digest record.candidate | (digest, record) <- about subject ++ about name ]
              in case two.groups of
                   [one] -> beside (A.SubjectId name) one
                   _     -> without DifferentQuestions

      where
        without reason = (NotCompared, [], Just reason, Nothing)

        beside :: A.SubjectId -> E.GroupExplanation -> (Against, [Text], Maybe Reason, Maybe Compared)
        beside other explained
          | any (`notElem` subjectsOf explained.group.eligible) [me, other] = without NotEligible
          | not (null explained.group.unplaced)                             = without NotPlaced
          | otherwise =
              case [ part | part <- explained.partitions, me `elem` part.partition.members ] of
                [part]
                  | other `notElem` part.partition.members -> without DifferentAxesApply
                  | null part.partition.axes               -> without NoAxisApplies
                  | otherwise ->
                      let how = answer other part
                      in (how, part.partition.axes, Nothing, Just (sides other part how))
                _ -> without DifferentAxesApply

        -- With two candidates and at least one axis there are four
        -- cases, and the explanation says which: one dominates the
        -- other, or they cannot be told apart, or each is ahead
        -- somewhere.
        answer :: A.SubjectId -> E.PartitionExplanation -> Against
        answer other part
          | dominatedBy me other                = Behind
          | dominatedBy other me                = Ahead
          | any together part.indistinguishable = Level
          | otherwise                           = Mixed

          where
            together alike = me `elem` alike && other `elem` alike

            dominatedBy one by =
              or [ by `elem` NE.toList dominators | (candidate, dominators) <- part.partition.dominated, candidate == one ]

        sides :: A.SubjectId -> E.PartitionExplanation -> Against -> Compared
        sides other part how =
          Compared { explained = part, ahead = better, behind = worse, equal = same }

          where
            axes = part.partition.axes

            (better, worse, same) =
              case how of
                Behind -> firstOf
                  [ ([], NE.toList dominator.better, dominator.equal)
                  | entry <- part.dominated, entry.subject == me
                  , dominator <- NE.toList entry.by, dominator.subject == other ]
                Ahead -> firstOf
                  [ (NE.toList dominator.better, [], dominator.equal)
                  | entry <- part.dominated, entry.subject == other
                  , dominator <- NE.toList entry.by, dominator.subject == me ]
                Mixed -> firstOf
                  [ (NE.toList rival.ahead, NE.toList rival.behind, axes \\ (NE.toList rival.ahead ++ NE.toList rival.behind))
                  | entry <- part.front, entry.subject == me
                  , rival <- entry.rivals, rival.subject == other ]
                Level       -> ([], [], axes)
                NotCompared -> ([], [], [])

            firstOf (first : _) = first
            firstOf []          = ([], [], [])

isAdvisory :: A.RuleFinding -> Bool
isAdvisory rule = rule.findingRole == P.Advisory

standardsOf :: [(Digest, Record)] -> [Digest]
standardsOf records = sort (nub [ record.candidate.standard | (_, record) <- records ])

subjectsOf :: [S.Member] -> [A.SubjectId]
subjectsOf members = [ member.subject | member <- members ]

-- Every subject a group describes, whatever became of it.
subjectsIn :: S.Group -> [A.SubjectId]
subjectsIn group =
  [ entry.subject | entry <- group.divided ]
    ++ subjectsOf (group.eligible ++ group.rejected ++ group.unresolved)
