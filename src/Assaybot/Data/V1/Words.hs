{-# LANGUAGE OverloadedStrings #-}

{-
The bot's words, as they are written in a continuation policy and in
a signal. One table each way, so that what a policy may say and what
a signal can answer are the same words.
-}
module Assaybot.Data.V1.Words
  ( kindName
  , continuationName
  , originName
  , named
  ) where

import Data.Text (Text)

import Assaybot.Core.Continuation

-- The Warden's own words for its rulings.
kindName :: Kind -> Text
kindName WhenPermitted    = "permitted"
kindName WhenForbidden    = "forbidden"
kindName WhenReferred     = "referred"
kindName WhenOutOfScope   = "out_of_scope"
kindName WhenUndetermined = "undetermined"

continuationName :: Continuation -> Text
continuationName GoOn = "go_on"
continuationName Stop = "stop"
continuationName Hold = "hold"

originName :: Origin -> Text
originName Confirmed = "referred"
originName Possible  = "possibly_referred"
originName Named     = "named"

-- The value a word names, if it names one.
named :: (Bounded a, Enum a) => (a -> Text) -> Text -> Maybe a
named name word = lookup word [ (name value, value) | value <- [minBound .. maxBound] ]
