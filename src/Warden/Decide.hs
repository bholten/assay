{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}

{-
From documents to a decision.

`decideDocuments` is the whole of the Warden as one pure function
over bytes: a policy, the dossiers, and the question (which subject,
against which reference). Reading the files is the caller's job.

Either a decision was made, whatever its ruling, or none was, and the
result says why. The second is not `Undetermined`. `Undetermined`
means the policy was applied to the case and settled nothing. No
decision means there was no policy to apply, or no case to apply it
to.

A decision is to a policy what a dossier is to a standard. It is a
pure function of the documents: there is no clock in it, and the
order the dossiers were handed in changes nothing. It names the
policy and every dossier by the digest of its bytes, and it binds
nobody: nothing here checks that the policy handed in is the one that
is supposed to govern.
-}
module Warden.Decide
  ( Documents(..)
  , Decided(..)
  , Obstacle(..)
  , Undecided(..)
  , Result(..)
  , decideDocuments
  ) where

import Data.ByteString (ByteString)
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Text (Text)

import Assay.Core.Digest
import Warden.Case
import Warden.Core.Case
import Warden.Core.Decision
import Warden.Core.Policy
import qualified Warden.Data.V1.Policy as Policy

-- The question is part of what is asked, never read off a document:
-- the subject is named by whoever asks, and so is the reference.
data Documents = Documents
  { subject   :: Text
  , reference :: Maybe Text
  , policy    :: ByteString
  , dossiers  :: [ByteString]
  }

data Decided = Decided
  { policy    :: Digest       -- the policy's bytes
  , act       :: Text         -- what the policy rules on, in its author's words
  , listed    :: [Digest]     -- the standards the policy was written against
  , subject   :: Text
  , reference :: Maybe Text
  , dossiers  :: [Digest]     -- every dossier handed in, once each
  , found     :: Case
  , decision  :: Decision
  , materials :: Materials    -- what the answers were read off, for the brief
  }
  deriving (Eq, Show)

data Obstacle
  = PolicyUnreadable Text
  | PolicyRefused (NonEmpty PolicyProblem)
  | ReferenceIsSubject      -- nothing is compared with itself
  | NoDossierAboutSubject   -- no usable dossier handed in is about the subject
  deriving (Eq, Show)

data Undecided = Undecided
  { policy    :: Digest
  , subject   :: Text
  , reference :: Maybe Text
  , dossiers  :: [Digest]
  , obstacles :: NonEmpty Obstacle
  }
  deriving (Eq, Show)

data Result
  = Made Decided
  | NotMade Undecided
  deriving (Eq, Show)

decideDocuments :: Documents -> Result
decideDocuments documents =
  case (admitted, compared, standing) of
    (Right policy, Nothing, Just (found, materials)) ->
      Made Decided
        { policy    = digestOf documents.policy
        , act       = policy.act
        , listed    = sort (nub policy.standards)
        , subject   = documents.subject
        , reference = documents.reference
        , dossiers  = handed
        , found     = found
        , decision  = decide policy found
        , materials = materials
        }

    _ ->
      NotMade Undecided
        { policy    = digestOf documents.policy
        , subject   = documents.subject
        , reference = documents.reference
        , dossiers  = handed
        , obstacles = case obstacles of
            first : rest -> first :| rest
            []           -> NoDossierAboutSubject :| []  -- not reached: one of the three was wanting
        }

  where
    handed = sort (nub (map digestOf documents.dossiers))

    admitted :: Either Obstacle AdmittedPolicy
    admitted =
      case Policy.decode documents.policy of
        Left problem  -> Left (PolicyUnreadable problem)
        Right written -> either (Left . PolicyRefused) Right (admit written.act written.standards written.rows)

    compared :: Maybe Obstacle
    compared
      | documents.reference == Just documents.subject = Just ReferenceIsSubject
      | otherwise                                     = Nothing

    standing = caseOf documents.subject documents.reference documents.dossiers

    obstacles = concat
      [ either (: []) (const []) admitted
      , maybe [] (: []) compared
      , [ NoDossierAboutSubject | Nothing <- [standing] ]
      ]
