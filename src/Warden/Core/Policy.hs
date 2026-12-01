{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The policy: what may be done, given how things stand.

A policy is a short table. It names the act it rules on, lists the
standards it was written against, and has one row per line: an
outcome (permit, forbid, or refer to a named party) and the
conditions that must all hold.

A condition is always "the answer is one of these". There is no
"not" and no "otherwise", so nothing unknown satisfies a condition by
default.

`admit` is the only way to obtain an `AdmittedPolicy`.
-}
module Warden.Core.Policy
  ( -- * Rows
    Question(..)
  , Condition(..)
  , questionOf
  , Outcome(..)
  , Row(..)
    -- * Admission
  , AdmittedPolicy
  , PolicyProblem(..)
  , admit
  ) where

import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Records (HasField(..))

import Assay.Core.Digest
import Warden.Core.Case

data Question
  = AskStanding
  | AskEligibility
  | AskCohort
  | AskReference
  | AskFlag Text
  | AskInputs
  deriving (Eq, Ord, Show)

-- One question, and the answers that satisfy the row.
data Condition
  = StandingIn (NonEmpty Standing)
  | EligibilityIn (NonEmpty Eligibility)
  | CohortIn (NonEmpty Place)
  | ReferenceIn (NonEmpty Against)
  | FlagIn Text (NonEmpty Flag)
  | InputsIn (NonEmpty Inputs)
  deriving (Eq, Show)

questionOf :: Condition -> Question
questionOf (StandingIn _)    = AskStanding
questionOf (EligibilityIn _) = AskEligibility
questionOf (CohortIn _)      = AskCohort
questionOf (ReferenceIn _)   = AskReference
questionOf (FlagIn name _)   = AskFlag name
questionOf (InputsIn _)      = AskInputs

-- The party of a referral is a name in the author's words, a person
-- or a role. It is never interpreted: who that is, and how they are
-- reached, is settled outside.
data Outcome
  = Permit
  | Forbid
  | Refer Text
  deriving (Eq, Show)

-- `note` is the author's, for whoever reads the brief. Nothing reads
-- it here.
data Row = Row
  { id         :: Text
  , outcome    :: Outcome
  , conditions :: [Condition]
  , note       :: Maybe Text
  }
  deriving (Eq, Show)

{-
A policy that passed admission. Not a record, so it cannot be altered
by record update; `policy.act`, `policy.standards` and `policy.rows`
read it.
-}
data AdmittedPolicy = AdmittedPolicy Text [Digest] [Row]
  deriving (Eq, Show)

instance HasField "act" AdmittedPolicy Text where
  getField (AdmittedPolicy act _ _) = act

instance HasField "standards" AdmittedPolicy [Digest] where
  getField (AdmittedPolicy _ standards _) = standards

instance HasField "rows" AdmittedPolicy [Row] where
  getField (AdmittedPolicy _ _ rows) = rows

data PolicyProblem
  = NoStandards                 -- every subject would be out of scope
  | NoRows                      -- nothing could ever be ruled
  | UnnamedRow
  | DuplicateRow Text
  | UnconditionalRow Text       -- a row that asks nothing
  | RepeatedQuestion Text Question
  | UnnamedParty Text           -- a referral to nobody
  deriving (Eq, Show)

{-
A row with no conditions is refused. A policy that rules the same way
whatever the case should say so in so many words, and v1 has no words
for it.
-}
admit :: Text -> [Digest] -> [Row] -> Either (NonEmpty PolicyProblem) AdmittedPolicy
admit act standards rows =
  case NE.nonEmpty problems of
    Just found -> Left found
    Nothing    -> Right (AdmittedPolicy act standards rows)

  where
    problems = concat
      [ [ NoStandards | null standards ]
      , [ NoRows | null rows ]
      , [ UnnamedRow | any (\row -> Text.null row.id) rows ]
      , [ DuplicateRow name | (name, count) <- Map.toAscList (counted [ row.id | row <- rows ]), count > 1 ]
      , concatMap rowProblems rows
      ]

    rowProblems :: Row -> [PolicyProblem]
    rowProblems row = concat
      [ [ UnconditionalRow row.id | null row.conditions ]
      , [ RepeatedQuestion row.id question
        | (question, count) <- Map.toAscList (counted (map questionOf row.conditions)), count > 1 ]
      , [ UnnamedParty row.id | Refer party <- [row.outcome], Text.null party ]
      ]

    counted :: Ord a => [a] -> Map.Map a Int
    counted names = Map.fromListWith (+) [ (name, 1 :: Int) | name <- names ]
