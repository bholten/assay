{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The policy on the wire: `warden-policy/v1`.

    { "policy": "warden-policy/v1",
      "act": "buy this rope for the wall",
      "standards": [ { "sha256": "..." } ],
      "rows": [
        { "id": "rejected", "outcome": "forbid",
          "when": { "standing": ["rejected"] } },
        { "id": "heavy", "outcome": "refer", "to": "the head rigger",
          "when": { "flags": { "heavy": ["fired", "not_evaluated"] } },
          "note": "Is the extra weight acceptable on the long pitches?" },
        { "id": "clear", "outcome": "permit",
          "when": { "standing": ["eligible"], "eligibility": ["substantive"],
                    "cohort": ["only_candidate", "alone_on_front"] } } ] }

`outcome` is `permit`, `forbid` or `refer`, and `to` is present
exactly with `refer`. `when` asks questions, each with the answers
that satisfy the row:

    standing            eligible, rejected, unresolved, divided, unplaced
    eligibility         substantive, vacuous
    cohort              only_candidate, set_apart, unranked, alone_on_front,
                        on_front_with_others, dominated
    against_reference   ahead, level, mixed, behind, not_compared
    flags               per advisory rule of the standard:
                        fired, not_fired, vacuous, not_evaluated
    inputs              complete, incomplete

Read strictly, like every document here: unknown fields, unknown
words, an empty list of answers and repeated keys are refused, and
nothing is defaulted. `decode` reads; admission
(`Warden.Core.Policy.admit`) is a separate step.
-}
module Warden.Data.V1.Policy
  ( version
  , Written(..)
  , decode
  ) where

import Control.Monad (unless)
import Data.Aeson ((.:), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as A
import Data.ByteString (ByteString)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text

import Assay.Core.Digest
import Assay.Data.Json (decodeWith, onlyFields)
import Warden.Core.Policy
import Warden.Data.V1.Words

version :: Text
version = "warden-policy/v1"

-- A policy as written, not yet admitted.
data Written = Written
  { act       :: Text
  , standards :: [Digest]
  , rows      :: [Row]
  }
  deriving (Eq, Show)

decode :: ByteString -> Either Text Written
decode = decodeWith parsePolicy

parsePolicy :: A.Value -> A.Parser Written
parsePolicy = A.withObject "policy" $ \o -> do
  onlyFields ["policy", "act", "standards", "rows"] o
  stated <- o .: "policy"
  unless (stated == version) $
    fail ("unknown policy version " ++ show (stated :: Text) ++ " (expected " ++ show version ++ ")")
  act       <- o .: "act"
  standards <- o .: "standards" >>= traverse parseDocument
  rows      <- o .: "rows" >>= traverse parseRow
  pure Written { act = act, standards = standards, rows = rows }

parseDocument :: A.Value -> A.Parser Digest
parseDocument = A.withObject "document" $ \o -> do
  onlyFields ["sha256"] o
  hex <- o .: "sha256"
  maybe (fail ("not a SHA-256 digest: " ++ show hex)) pure (digestFromHex hex)

parseRow :: A.Value -> A.Parser Row
parseRow = A.withObject "row" $ \o -> do
  onlyFields ["id", "outcome", "to", "when", "note"] o
  name       <- o .: "id"
  stated     <- o .: "outcome"
  party      <- o .:? "to"
  outcome    <- case (stated :: Text, party) of
    ("permit", Nothing) -> pure Permit
    ("forbid", Nothing) -> pure Forbid
    ("refer", Just who) -> pure (Refer who)
    ("refer", Nothing)  -> fail "a referral names who it is to"
    (_, Just _)         -> fail "only a referral is to someone"
    (other, Nothing)    -> fail ("outcome: " ++ show other ++ " is not one of permit, forbid, refer")
  conditions <- o .: "when" >>= parseWhen
  note       <- o .:? "note"
  pure Row { id = name, outcome = outcome, conditions = conditions, note = note }

-- The conditions, in a fixed order whatever order they were written
-- in.
parseWhen :: A.Value -> A.Parser [Condition]
parseWhen = A.withObject "when" $ \o -> do
  onlyFields ["standing", "eligibility", "cohort", "against_reference", "flags", "inputs"] o
  standing    <- asked o "standing" StandingIn standingName
  eligibility <- asked o "eligibility" EligibilityIn eligibilityName
  cohort      <- asked o "cohort" CohortIn placeName
  reference   <- asked o "against_reference" ReferenceIn againstName
  flags       <- o .:? "flags" >>= maybe (pure []) parseFlags
  inputs      <- asked o "inputs" InputsIn inputsName
  pure (catMaybes [standing, eligibility, cohort, reference] ++ flags ++ catMaybes [inputs])

  where
    asked :: (Bounded a, Enum a) => A.Object -> Text -> (NonEmpty a -> Condition) -> (a -> Text) -> A.Parser (Maybe Condition)
    asked o question build name = do
      written <- o .:? Key.fromText question
      traverse (fmap build . answers question name) written

    parseFlags :: A.Value -> A.Parser [Condition]
    parseFlags = A.withObject "flags" $ \o ->
      traverse (\(key, written) -> do
                  words' <- A.parseJSON written
                  FlagIn (Key.toText key) <$> answers ("flag " <> Key.toText key) flagName words')
               (sortOn fst (KeyMap.toList o))

-- At least one answer, each a word the question has.
answers :: (Bounded a, Enum a) => Text -> (a -> Text) -> [Text] -> A.Parser (NonEmpty a)
answers question name written =
  case NE.nonEmpty written of
    Nothing    -> fail (Text.unpack question ++ ": a condition lists at least one answer")
    Just words' -> traverse answer words'

  where
    answer word =
      maybe (fail (Text.unpack question ++ ": " ++ show word ++ " is not an answer to this question")) pure (named name word)
