{-# LANGUAGE OverloadedStrings #-}

{-
The Warden's words, as they are written in a policy, a decision and a
brief. One table each way, so that what a policy may say and what a
decision can answer are the same words.
-}
module Warden.Data.V1.Words
  ( standingName
  , eligibilityName
  , placeName
  , againstName
  , flagName
  , inputsName
  , unknownName
  , reasonName
  , named
  ) where

import Data.Text (Text)

import Warden.Core.Case

standingName :: Standing -> Text
standingName Eligible   = "eligible"
standingName Rejected   = "rejected"
standingName Unresolved = "unresolved"
standingName Divided    = "divided"
standingName Unplaced   = "unplaced"

eligibilityName :: Eligibility -> Text
eligibilityName Substantive = "substantive"
eligibilityName Vacuous     = "vacuous"

placeName :: Place -> Text
placeName OnlyCandidate     = "only_candidate"
placeName SetApart          = "set_apart"
placeName Unranked          = "unranked"
placeName AloneOnFront      = "alone_on_front"
placeName OnFrontWithOthers = "on_front_with_others"
placeName Dominated         = "dominated"

againstName :: Against -> Text
againstName Ahead       = "ahead"
againstName Level       = "level"
againstName Mixed       = "mixed"
againstName Behind      = "behind"
againstName NotCompared = "not_compared"

flagName :: Flag -> Text
flagName FlagFired        = "fired"
flagName FlagNotFired     = "not_fired"
flagName FlagVacuous      = "vacuous"
flagName FlagNotEvaluated = "not_evaluated"

inputsName :: Inputs -> Text
inputsName Complete   = "complete"
inputsName Incomplete = "incomplete"

unknownName :: Unknown -> Text
unknownName DossiersDiffer   = "dossiers_differ"
unknownName NoSuchRule       = "no_such_rule"
unknownName SeveralQuestions = "several_questions"

reasonName :: Reason -> Text
reasonName NoReference        = "no_reference"
reasonName ReferenceAbsent    = "reference_absent"
reasonName NotEligible        = "not_eligible"
reasonName DifferentQuestions = "different_questions"
reasonName NotPlaced          = "not_placed"
reasonName DifferentAxesApply = "different_axes_apply"
reasonName NoAxisApplies      = "no_axis_applies"

-- The answer a word names, if it names one.
named :: (Bounded a, Enum a) => (a -> Text) -> Text -> Maybe a
named name word = lookup word [ (name answer, answer) | answer <- [minBound .. maxBound] ]
