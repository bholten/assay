{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The standard on the wire: `assay-standard/v1`.

What evidence is required, and which inferences are authorized from
it. It says who may answer for each probe. It does not say how a
claim is obtained: that is the collector's business.

    { "standard": "assay-standard/v1",
      "probes": [ { "id": "tensile",
                    "requirement": "must_apply",
                    "source": { "is": "lab:pull-frame" } } ],
      "rules":  [ { "id": "too-weak", "probe": "tensile", "role": "terminal",
                    "when": { "observation": "breaking.kn", "op": "lt", "value": 24 } } ],
      "axes":   [ { "id": "strength", "probe": "tensile", "observation": "breaking.kn",
                    "direction": "maximize", "unit": "kN" } ] }

`requirement` is one of `not_required`, `may_be_inapplicable`,
`must_apply`. `source` is `{"is": <who>}` or the word `"any"`, which
leaves the question to the collector; it is never defaulted. `when`
is `{"claim": "satisfied" | "violated"}` or an observation compared
with a number, a string or true/false.

This module checks shape only. Whether the standard may be used is
decided by admission (`Assay.Core.Plan.admit`).
-}
module Assay.Data.V1.Standard
  ( version
  , Standard(..)
  , Probe(..)
  , Requirement(..)
  , Source(..)
  , Rule(..)
  , Role(..)
  , When(..)
  , ClaimName(..)
  , Op(..)
  , Axis(..)
  , Direction(..)
  , decode
  ) where

import Control.Monad (unless, when)
import Data.Aeson ((.:), (.:?), (.!=))
import qualified Data.Aeson as J
import qualified Data.Aeson.Types as J
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as Text

import Assay.Data.Json

version :: Text
version = "assay-standard/v1"

data Standard = Standard
  { probes :: [Probe]
  , rules  :: [Rule]
  , axes   :: [Axis]
  }
  deriving (Eq, Show)

data Probe = Probe
  { id          :: Text
  , requirement :: Requirement
  , source      :: Source
  }
  deriving (Eq, Show)

data Requirement
  = NotRequired
  | MayBeInapplicable
  | MustApply
  deriving (Eq, Show)

data Source
  = Any
  | Is Text
  deriving (Eq, Show)

data Rule = Rule
  { id    :: Text
  , probe :: Text
  , role  :: Role
  , when  :: When
  }
  deriving (Eq, Show)

data Role
  = Terminal
  | Advisory
  deriving (Eq, Show)

data When
  = Claim ClaimName
  | Observation Text Op Scalar
  deriving (Eq, Show)

data ClaimName
  = Satisfied
  | Violated
  deriving (Eq, Show)

data Op
  = Less
  | LessOrEqual
  | Greater
  | GreaterOrEqual
  | Equal
  | Unequal
  deriving (Eq, Show)

data Axis = Axis
  { id          :: Text
  , probe       :: Text
  , observation :: Text
  , direction   :: Direction
  , unit        :: Text
  }
  deriving (Eq, Show)

data Direction
  = Maximize
  | Minimize
  deriving (Eq, Show)

decode :: ByteString -> Either Text Standard
decode = decodeWith parseStandard

parseStandard :: J.Value -> J.Parser Standard
parseStandard = J.withObject "standard" $ \o -> do
  onlyFields ["standard", "probes", "rules", "axes"] o
  stated <- o .: "standard"
  unless (stated == version) $
    fail ("unknown standard version " ++ show (stated :: Text) ++ " (expected " ++ show version ++ ")")
  probes <- o .: "probes" >>= traverse parseProbe
  rules  <- o .:? "rules" .!= [] >>= traverse parseRule
  axes   <- o .:? "axes" .!= [] >>= traverse parseAxis

  pure Standard { probes = probes, rules = rules, axes = axes }

parseProbe :: J.Value -> J.Parser Probe
parseProbe = J.withObject "probe" $ \o -> do
  onlyFields ["id", "requirement", "source"] o
  name        <- o .: "id" >>= identifier
  requirement <- o .: "requirement" >>= oneOf "requirement"
                   [ ("not_required", NotRequired)
                   , ("may_be_inapplicable", MayBeInapplicable)
                   , ("must_apply", MustApply) ]
  source      <- o .: "source" >>= parseSource

  pure Probe { id = name, requirement = requirement, source = source }

parseSource :: J.Value -> J.Parser Source
parseSource (J.String "any") = pure Any
parseSource (J.Object o) = do
  onlyFields ["is"] o
  who <- o .: "is"
  when (Text.null (Text.strip who)) (fail "source: `is` must name someone")
  pure (Is who)
parseSource _ = fail "source: expected {\"is\": <who>} or \"any\""

parseRule :: J.Value -> J.Parser Rule
parseRule = J.withObject "rule" $ \o -> do
  onlyFields ["id", "probe", "role", "when"] o
  name      <- o .: "id" >>= identifier
  probe     <- o .: "probe" >>= identifier
  role      <- o .: "role" >>= oneOf "role" [ ("terminal", Terminal), ("advisory", Advisory) ]
  condition <- o .: "when" >>= parseWhen
  pure Rule { id = name, probe = probe, role = role, when = condition }

-- Exactly {claim} or exactly {observation, op, value}.
parseWhen :: J.Value -> J.Parser When
parseWhen = J.withObject "when" $ \o -> do
  onlyFields ["claim", "observation", "op", "value"] o
  claim       <- o .:? "claim"
  observation <- o .:? "observation"
  op          <- o .:? "op"
  value       <- o .:? "value"

  case (claim, observation, op, value) of
    (Just name, Nothing, Nothing, Nothing) ->
      Claim <$> oneOf "claim" [ ("satisfied", Satisfied), ("violated", Violated) ] name

    (Nothing, Just name, Just operator, Just expected) ->
      Observation name
        <$> oneOf "op" [ ("lt", Less), ("le", LessOrEqual), ("gt", Greater)
                       , ("ge", GreaterOrEqual), ("eq", Equal), ("ne", Unequal) ] operator
        <*> parseScalar expected

    _ -> fail "when: expected {claim} or {observation, op, value}"

parseAxis :: J.Value -> J.Parser Axis
parseAxis = J.withObject "axis" $ \o -> do
  onlyFields ["id", "probe", "observation", "direction", "unit"] o
  name        <- o .: "id" >>= identifier
  probe       <- o .: "probe" >>= identifier
  observation <- o .: "observation"
  direction   <- o .: "direction" >>= oneOf "direction" [ ("maximize", Maximize), ("minimize", Minimize) ]
  unit        <- o .: "unit"
  pure Axis { id = name, probe = probe, observation = observation, direction = direction, unit = unit }

-- Probe, rule and axis ids, and every reference to one: [a-z0-9-_.]+
identifier :: Text -> J.Parser Text
identifier raw
  | not (Text.null raw) && Text.all allowed raw = pure raw
  | otherwise = fail ("id " ++ show raw ++ " must match [a-z0-9-_.]+")
  where
    allowed c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c `elem` ("-_." :: String)

oneOf :: String -> [(Text, a)] -> Text -> J.Parser a
oneOf what choices raw =
  case lookup raw choices of
    Just value -> pure value
    Nothing    -> fail (what ++ ": " ++ show raw ++ " is not one of "
                        ++ Text.unpack (Text.intercalate ", " (map fst choices)))
