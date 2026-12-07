{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}

{-
From documents to a signal.

`signalDocuments` is the whole of the bot as one pure function over
bytes: a continuation policy, the comments, and everything the
Warden was given (its policy, the dossiers, and the question).
Reading the files is the caller's job, and so is acting on the
signal: nothing here reaches GitHub, or anything else.

The decision is made again here, by the Warden's own function, and
never read from a file. So a signal cannot rest on a decision that
was edited or has gone stale, and the digest an approval must name
is the digest of the bytes `warden decide` writes from the same
documents. This is the one module where the bot meets the Warden.

Either a signal was made, whatever it says, or none was, and the
result says why. No signal is not a hold. A hold means the
continuation policy was applied and is waiting on someone; no signal
means there was no policy to apply, or no decision to apply it to.
Whatever reads this should let nothing go on without a signal that
says so.

A signal is a pure function of the documents: there is no clock in
it, and the order the dossiers or the comments were handed in
changes nothing.
-}
module Assaybot.Signal
  ( Documents(..)
  , SetAside(..)
  , Came(..)
  , Command(..)
  , Signalled(..)
  , Obstacle(..)
  , Unsignalled(..)
  , Result(..)
  , signalDocuments
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LazyBytes
import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Text (Text)

import Assay.Core.Digest
import Assaybot.Core.Continuation
import qualified Assaybot.Data.V1.Policy as Policy
import Assaybot.GitHub (Comment(..), Said(..))
import qualified Assaybot.GitHub as GitHub
import qualified Warden.Core.Decision as Warden
import qualified Warden.Data.V1.Decision as Decision
import qualified Warden.Decide as Warden

-- `comments` is absent when none were handed in, which is not the
-- same as an empty list of them and comes to the same signal.
data Documents = Documents
  { continuation :: ByteString
  , comments     :: Maybe ByteString
  , subject      :: Text
  , reference    :: Maybe Text
  , policy       :: ByteString
  , dossiers     :: [ByteString]
  }

-- Why a command counted for nothing.
data SetAside
  = Edited              -- the comment was changed after it was written
  | NotACommand         -- addressed to the bot, and not a command it has
  | Unattributed        -- GitHub names nobody as its author
  | ForAnotherDecision  -- it approves a decision that is not this one
  | NothingToRelease    -- the continuation policy says go on, or stop
  | ForNoParty          -- its author answers for no party the hold is for
  deriving (Eq, Show, Bounded, Enum)

data Came
  = Counted (NonEmpty Text)   -- the parties its author answered for
  | SetAside SetAside
  deriving (Eq, Show)

-- One line addressed to the bot, and what it came to.
data Command = Command
  { comment  :: Integer
  , by       :: Maybe Text
  , approves :: Maybe Digest   -- absent when the line was not understood
  , came     :: Came
  }
  deriving (Eq, Show)

data Signalled = Signalled
  { continuation :: Digest          -- the continuation policy's bytes
  , comments     :: Maybe Digest    -- the comments' bytes, if any were handed in
  , decision     :: Digest          -- the decision, as `warden decide` writes it
  , made         :: Warden.Decided
  , found        :: Signal
  , commands     :: [Command]       -- in the order of the comments, and of the lines in each
  }
  deriving (Eq, Show)

data Obstacle
  = ContinuationUnreadable Text
  | ContinuationRefused (NonEmpty ContinuationProblem)
  | CommentsUnreadable Text
  | NoDecision   -- the Warden made none; its own document says why
  deriving (Eq, Show)

data Unsignalled = Unsignalled
  { continuation :: Digest
  , comments     :: Maybe Digest
  , decision     :: Digest
  , policy       :: Digest
  , subject      :: Text
  , reference    :: Maybe Text
  , dossiers     :: [Digest]
  , obstacles    :: NonEmpty Obstacle
  }
  deriving (Eq, Show)

data Result
  = Given Signalled
  | NotGiven Unsignalled
  deriving (Eq, Show)

signalDocuments :: Documents -> Result
signalDocuments documents =
  case (admitted, read', decided) of
    (Right continuation, Right comments, Warden.Made made) ->
      let (found, commands) = reading continuation comments made
      in Given Signalled
           { continuation = digestOf documents.continuation
           , comments     = fmap digestOf documents.comments
           , decision     = about
           , made         = made
           , found        = found
           , commands     = commands
           }

    _ ->
      NotGiven Unsignalled
        { continuation = digestOf documents.continuation
        , comments     = fmap digestOf documents.comments
        , decision     = about
        , policy       = asked.policy
        , subject      = documents.subject
        , reference    = documents.reference
        , dossiers     = asked.dossiers
        , obstacles    = case obstacles of
            first : rest -> first :| rest
            []           -> NoDecision :| []  -- not reached: one of the three was wanting
        }

  where
    decided = Warden.decideDocuments Warden.Documents
      { subject = documents.subject, reference = documents.reference
      , policy = documents.policy, dossiers = documents.dossiers }

    -- The decision's identity: the digest of the bytes the Warden
    -- writes for it, made or not.
    about = digestOf (LazyBytes.toStrict (Decision.encode decided))

    asked :: Asked
    asked = case decided of
      Warden.Made made    -> Asked { policy = made.policy, dossiers = made.dossiers }
      Warden.NotMade none -> Asked { policy = none.policy, dossiers = none.dossiers }

    admitted :: Either Obstacle AdmittedContinuation
    admitted =
      case Policy.decode documents.continuation of
        Left problem  -> Left (ContinuationUnreadable problem)
        Right written -> either (Left . ContinuationRefused) Right (admit written.rulings written.parties)

    read' :: Either Obstacle [Comment]
    read' = either (Left . CommentsUnreadable) Right (maybe (Right []) GitHub.decode documents.comments)

    obstacles = concat
      [ either (: []) (const []) admitted
      , either (: []) (const []) read'
      , [ NoDecision | Warden.NotMade _ <- [decided] ]
      ]

    -- Every line addressed to the bot, in the order of the comments.
    -- Those that are established approvals are weighed by the
    -- continuation policy, and the rest are set aside before it.
    reading :: AdmittedContinuation -> [Comment] -> Warden.Decided -> (Signal, [Command])
    reading continuation comments made = (found, snd (mapAccumL command (map snd found.weighed) addressed))
      where
        addressed = [ (comment, line) | comment <- comments, line <- GitHub.said comment ]

        found = signal continuation about (rulingOf made.decision.ruling)
                  [ approval | (comment, line) <- addressed, Just approval <- [established comment line] ]

-- The policy and the dossiers the Warden was asked under, by digest.
data Asked = Asked
  { policy   :: Digest
  , dossiers :: [Digest]
  }

{-
An approval is established when its comment was not edited, GitHub
names its author, and the line reads as an approval. Only those are
weighed. Every other line is set aside here, before the continuation
policy is consulted.
-}
established :: Comment -> Said -> Maybe Approval
established comment line =
  case (comment.edited, line, comment.author) of
    (False, Approve digest, Just author) -> Just Approval { by = author, decision = digest }
    _                                    -> Nothing

{-
One line, and what it came to. The first list is what the
continuation policy made of the established approvals not yet
matched to their lines, in order; a line that is one takes the first.
-}
command :: [Weighed] -> (Comment, Said) -> ([Weighed], Command)
command weighed (comment, line) =
  case (established comment line, weighed) of
    (Just _, first : rest) -> (rest, record (cameTo first))
    (Just _, [])           -> (weighed, record (SetAside ForNoParty))  -- not reached: one was weighed for each
    (Nothing, _)           -> (weighed, record (SetAside why))

  where
    record :: Came -> Command
    record came =
      Command { comment = comment.id, by = comment.author
              , approves = case line of
                  Approve digest -> Just digest
                  NotUnderstood  -> Nothing
              , came = came }

    why :: SetAside
    why
      | comment.edited        = Edited
      | line == NotUnderstood = NotACommand
      | otherwise             = Unattributed

    cameTo :: Weighed -> Came
    cameTo (CountedFor parties) = Counted parties
    cameTo AnotherDecision      = SetAside ForAnotherDecision
    cameTo NothingHeld          = SetAside NothingToRelease
    cameTo AnswersForNoParty    = SetAside ForNoParty

-- The Warden's ruling, as far as a continuation needs it.
rulingOf :: Warden.Ruling -> Ruling
rulingOf ruling =
  case ruling of
    Warden.Permitted                   -> Permitted
    Warden.Forbidden                   -> Forbidden
    Warden.Referred confirmed possible -> Referred confirmed (map snd possible)
    Warden.OutOfScope                  -> OutOfScope
    Warden.Undetermined _              -> Undetermined
