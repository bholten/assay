{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The continuation policy on the wire: `assaybot-continuation-policy/v1`.

    { "continuation_policy": "assaybot-continuation-policy/v1",
      "rulings": {
        "permitted":    { "then": "go_on" },
        "forbidden":    { "then": "stop" },
        "referred":     { "then": "hold" },
        "out_of_scope": { "then": "hold", "for": ["the board"] },
        "undetermined": { "then": "hold", "for": ["the board"] } },
      "parties": {
        "the board":          ["ines", "tomas"],
        "the head rigger":    ["rosa"],
        "the stores officer": ["sam"] } }

`rulings` has an entry for each of the Warden's five rulings, and all
five are written: none has a default. `then` is `go_on`, `stop` or
`hold`. `for` goes only with `hold`, and names the parties the hold
is for. On `referred` they are added to the parties the decision
itself names, and `for` may be left out; on any other ruling a hold
needs them.

`parties` says who may answer for each party: the names GitHub gives
people, compared without regard to case. A party's name is the one
the Warden's policy refers to (`"to"` in a refer row), or one this
document names in a `for`.

Read strictly, like every document here: unknown fields, unknown
words and repeated keys are refused, and nothing is defaulted.
`decode` reads; admission (`Assaybot.Core.Continuation.admit`) is a
separate step.
-}
module Assaybot.Data.V1.Policy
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
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Assay.Data.Json (decodeWith, onlyFields)
import Assaybot.Core.Continuation
import Assaybot.Data.V1.Words

version :: Text
version = "assaybot-continuation-policy/v1"

-- A continuation policy as written, not yet admitted.
data Written = Written
  { rulings :: Rulings
  , parties :: Map Text [Text]
  }
  deriving (Eq, Show)

decode :: ByteString -> Either Text Written
decode = decodeWith parsePolicy

parsePolicy :: A.Value -> A.Parser Written
parsePolicy = A.withObject "continuation policy" $ \o -> do
  onlyFields ["continuation_policy", "rulings", "parties"] o
  stated <- o .: "continuation_policy"
  unless (stated == version) $
    fail ("unknown continuation policy version " ++ show (stated :: Text) ++ " (expected " ++ show version ++ ")")
  rulings <- o .: "rulings" >>= parseRulings
  parties <- o .: "parties" >>= parseParties
  pure Written { rulings = rulings, parties = parties }

parseRulings :: A.Value -> A.Parser Rulings
parseRulings = A.withObject "rulings" $ \o -> do
  onlyFields (map kindName [minBound .. maxBound]) o
  let entry kind = o .: Key.fromText (kindName kind) >>= parseThen
  permitted    <- entry WhenPermitted
  forbidden    <- entry WhenForbidden
  referred     <- entry WhenReferred
  outOfScope   <- entry WhenOutOfScope
  undetermined <- entry WhenUndetermined
  pure Rulings
    { permitted = permitted, forbidden = forbidden, referred = referred
    , outOfScope = outOfScope, undetermined = undetermined }

parseThen :: A.Value -> A.Parser Then
parseThen = A.withObject "what follows" $ \o -> do
  onlyFields ["then", "for"] o
  stated  <- o .: "then"
  parties <- o .:? "for"
  case (named continuationName stated, parties) of
    (Just GoOn, Nothing) -> pure ThenGoOn
    (Just Stop, Nothing) -> pure ThenStop
    (Just Hold, held)    -> pure (ThenHold (fromMaybe [] held))
    (Just _, Just _)     -> fail "only a hold is for someone"
    (Nothing, _)         -> fail ("then: " ++ show (stated :: Text) ++ " is not one of go_on, stop, hold")

parseParties :: A.Value -> A.Parser (Map Text [Text])
parseParties = A.withObject "parties" $ \o ->
  Map.fromList <$> traverse (\(key, written) -> (,) (Key.toText key) <$> A.parseJSON written) (KeyMap.toList o)
