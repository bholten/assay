{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
Approvals as they are given on GitHub: in the comments on a pull
request.

A person approves a decision by writing, on a line of its own,

    /assaybot approve <the SHA-256 of the decision>

The digest is written out whole. It is what binds the approval to
one decision: a new commit, another reference, a changed policy or a
report that reads differently all give another decision, and the
approval does not follow.

What is read is GitHub's own list of a pull request's comments
(`GET /repos/{owner}/{repo}/issues/{number}/comments`), as one JSON
array. That format is GitHub's and not this project's, so fields
this does not use are passed over, where every document of this
project's own is read strictly. Whoever fetches the list may cut it
down to what is read here, and should when a pull request has many
comments, since no document over one mebibyte is read:

    id                        which comment
    user.login                who wrote it
    body                      what it says
    created_at, updated_at    whether it was edited

Who wrote a comment is GitHub's word, passed on by whoever fetched
the list. Nothing here can check it.

An edited comment approves nothing. Its text can be changed by its
author and by anyone who may write to the repository, the list does
not say by whom, and so the text is not known to be its author's. To
approve after an edit, write a new comment. To withdraw an approval,
delete the comment: a comment that is not in the list approves
nothing.

A line that quotes a command (`> /assaybot ...`) is not a command.

This is the one module that knows what GitHub is. Another forge
would have another module in its place.
-}
module Assaybot.GitHub
  ( Comment(..)
  , Said(..)
  , commandWord
  , decode
  , said
  ) where

import Control.Monad (unless)
import Data.Aeson ((.:), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List (nub, sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text

import Assay.Core.Digest
import Assay.Data.Json (decodeWith)

-- A comment, as far as it is read. `author` is absent when GitHub
-- names nobody (an account that is gone).
data Comment = Comment
  { id     :: Integer
  , author :: Maybe Text
  , body   :: Text
  , edited :: Bool
  }
  deriving (Eq, Show)

-- What one line addressed to the bot says.
data Said
  = Approve Digest
  | NotUnderstood   -- addressed to the bot, and not a command it has
  deriving (Eq, Show)

commandWord :: Text
commandWord = "/assaybot"

{-
The comments, each once, in the order GitHub numbers them, whatever
order they were handed over in. A list fetched in pages may hold a
comment twice; exact copies collapse. Two entries with one id that
differ are refused: nothing chooses between them.
-}
decode :: ByteString -> Either Text [Comment]
decode bytes = do
  comments <- decodeWith (A.withArray "comments" (traverse parseComment . toList)) bytes
  let once = sortOn (\comment -> comment.id) (nub comments)
      ids  = map (\comment -> comment.id) once
  unless (ids == nub ids) (Left "one comment is listed twice, and the two differ")
  pure once

parseComment :: A.Value -> A.Parser Comment
parseComment = A.withObject "comment" $ \o -> do
  number  <- o .: "id"
  user    <- o .:? "user"
  author  <- maybe (pure Nothing) (A.withObject "user" (.:? "login")) user
  body    <- o .:? "body"
  created <- o .: "created_at"
  updated <- o .: "updated_at"
  pure Comment
    { id = number, author = author, body = fromMaybe "" body
    , edited = (created :: Text) /= updated }

{-
Every line of a comment that is addressed to the bot, in order. A
line is addressed to it when its first word is the command word
exactly. So a quoted line, or a command inside a sentence, says
nothing.
-}
said :: Comment -> [Said]
said comment =
  [ command | line <- Text.lines comment.body, Just command <- [addressed (Text.words line)] ]

  where
    addressed :: [Text] -> Maybe Said
    addressed (word : rest) | word == commandWord = Just (understood rest)
    addressed _                                   = Nothing

    understood :: [Text] -> Said
    understood ["approve", hex] = maybe NotUnderstood Approve (digestFromHex hex)
    understood _                = NotUnderstood
