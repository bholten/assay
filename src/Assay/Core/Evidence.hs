{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
Evidence admission and reconciliation.

Assay does not collect evidence. A collector (a CI workflow, a script,
a person) hands it the reports it gathered for one subject, with a
receipt saying what it vouches for. This module turns that into one
evidence slot per declared probe, which is what the assessment reads,
and accounts for everything that did not become evidence.

Three kinds of information meet here:

  * the standard (an `AdmittedPlan`): what is required, and who may
    answer for it;
  * the submitted reports: what each source said;
  * the collector's receipt: which reports it received for which
    subject, and from whom.

It is pure. Reading files and decoding JSON happen at the boundary.

Reconciliation decides what is admissible. It never applies a rule:
two conflicting reports are not a violation, and neither is preferred.
-}
module Assay.Core.Evidence
  ( -- * The collector's testimony
    CollectorRef(..)
  , SourceBasis(..)
  , Established(..)
  , Binding(..)
  , Receipt(..)
    -- * Reports as received
  , Stated(..)
  , Content(..)
  , Submission
  , receive
    -- * Reconciliation
  , ExtraneousReason(..)
  , Extraneous(..)
  , Reconciled(..)
  , reconcile
  , assessSubmissions
  ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import GHC.Records (HasField(..))

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Plan

newtype CollectorRef = CollectorRef Text deriving (Eq, Ord, Show)

{-
One receipt per collection, written by whoever gathered the reports.
It is testimony, so it must not be written by a report's own source:
a source that vouches for itself establishes nothing.

Nothing here is read from a report. `vouched` binds the testimony to
bytes: a report is covered only if its digest is listed, and the entry
says which probe the report is for, and who answered and on what
basis, if the collector can say. `notes` are remarks on probes the
collector has no report for; they are read by nothing.
-}
data Receipt = Receipt
  { collector :: CollectorRef
  , subject   :: SubjectId
  , vouched   :: Map Digest Binding
  , notes     :: Map Text Text
  }
  deriving (Eq, Show)

{-
What the collector says about one report. This, and not anything in
the report, decides which probe the report is evidence for. A report
that cannot be read is still bound, so it is refused under its probe
and not lost; a report the collector did not bind is assigned to no
probe, whatever it says about itself.
-}
data Binding = Binding
  { probe  :: Text
  , source :: Maybe Established
  }
  deriving (Eq, Show)

{-
On what basis a source is said to have answered.

Today there is one: the collector says so, and the assessment rests on
the collector's word. A stronger basis (a signature, an attestation
from the system that ran the source) needs something that verifies
it. Until that exists, a receipt naming any other basis names one
that cannot be verified here, and a source resting on it is not
established.
-}
data SourceBasis
  = CollectorAssertion
  | UnverifiedBasis Text
  deriving (Eq, Show)

-- Who answered for a report, and on what basis.
data Established = Established
  { source :: SourceRef
  , basis  :: SourceBasis
  }
  deriving (Eq, Show)

-- What a report says about itself. Both are claims, and are only
-- checked against the receipt: neither decides anything.
data Stated = Stated
  { probe   :: Text
  , subject :: SubjectId
  }
  deriving (Eq, Show)

-- A report that is not valid is not examined further: nothing it
-- says is salvaged.
data Content
  = Unreadable Text
  | Readable Stated ProbeReport
  deriving (Eq, Show)

{-
A report as received: the digest of its bytes, and what was read from
them. Built only by `receive`, so the digest is always that of the
bytes that were decoded. Not a record, so it cannot be altered by
record update; `submission.digest` and `submission.content` read it.
-}
data Submission = Submission Digest Content
  deriving (Eq, Show)

instance HasField "digest" Submission Digest where
  getField (Submission digest _) = digest

instance HasField "content" Submission Content where
  getField (Submission _ content) = content

-- The decoder is the caller's: the core knows no wire format.
receive :: (ByteString -> Content) -> ByteString -> Submission
receive decode bytes = Submission (digestOf bytes) (decode bytes)

data ExtraneousReason
  = Unvouched               -- the receipt does not list these bytes
  | UndeclaredProbe Text    -- the receipt binds them to a probe the standard does not declare
  deriving (Eq, Ord, Show)

-- A submission that is no evidence for any declared probe. Recorded,
-- and without effect on the assessment.
data Extraneous = Extraneous
  { digest :: Digest
  , reason :: ExtraneousReason
  }
  deriving (Eq, Ord, Show)

data Reconciled = Reconciled
  { slots      :: Map Text EvidenceSlot  -- exactly one per declared probe
  , admitted   :: Map Text Digest        -- which report filled each `Admitted` slot
  , answered   :: Map Text Established   -- who answered for it, where that is established
  , refusals   :: [(Text, Refusal)]      -- every refused report, by probe, including those beside an admitted one
  , extraneous :: [Extraneous]
  , unreceived :: [(Text, Digest)]       -- listed in the receipt for a probe, but no such report was submitted
  }
  deriving (Eq, Show)

data Routed
  = Aside Extraneous
  | Refused Text Refusal
  | Admissible Text Digest ProbeReport

{-
The receipt decides which probe a report is for. Then, per declared
probe:
  * no admissible report and none refused  -> Missing
  * no admissible report, some refused     -> Rejected
  * exactly one distinct admissible report -> Admitted (copies collapse)
  * more than one distinct admissible      -> Conflicting

A refused report never displaces or blocks an admissible one.
-}
reconcile :: AdmittedPlan -> Receipt -> [Submission] -> Reconciled
reconcile plan receipt submissions =
  Reconciled
    { slots      = Map.fromList [ (probe.id, slot probe.id) | probe <- plan.probes ]
    , admitted   = Map.fromList [ (probe.id, d) | probe <- plan.probes, [(d, _)] <- [admissibleFor probe.id] ]
    , answered   = Map.fromList
        [ (probe.id, established)
        | probe <- plan.probes
        , [(d, _)] <- [admissibleFor probe.id]
        , Just Binding { source = Just established } <- [Map.lookup d receipt.vouched]
        , established.basis == CollectorAssertion ]
    , refusals   = Set.toAscList (Set.fromList [ (pid, refusal) | Refused pid refusal <- routed ])
    , extraneous = Set.toAscList (Set.fromList [ aside | Aside aside <- routed ])
    , unreceived = Set.toAscList (Set.fromList
        [ (binding.probe, d) | (d, binding) <- Map.toAscList receipt.vouched, not (d `Set.member` received) ])
    }

  where
    routed = map (route plan receipt) submissions

    received :: Set.Set Digest
    received = Set.fromList [ submission.digest | submission <- submissions ]

    admissible :: Map Text (Map Digest ProbeReport)
    admissible =
      Map.fromListWith Map.union [ (pid, Map.singleton d report) | Admissible pid d report <- routed ]

    admissibleFor :: Text -> [(Digest, ProbeReport)]
    admissibleFor pid = Map.toAscList (Map.findWithDefault Map.empty pid admissible)

    refusalsFor :: Text -> [Refusal]
    refusalsFor pid = Set.toAscList (Set.fromList [ refusal | Refused p refusal <- routed, p == pid ])

    slot :: Text -> EvidenceSlot
    slot pid =
      case admissibleFor pid of
        [(_, report)] -> Admitted report
        (d, _) : more -> NoEvidence (Conflicting (d :| map fst more))
        []            ->
          case NE.nonEmpty (refusalsFor pid) of
            Nothing      -> NoEvidence (Missing (Map.lookup pid receipt.notes))
            Just refused -> NoEvidence (Rejected refused)

route :: AdmittedPlan -> Receipt -> Submission -> Routed
route plan receipt submission =
  case Map.lookup submission.digest receipt.vouched of
    Nothing      -> aside Unvouched
    Just binding ->
      case Map.lookup binding.probe declared of
        Nothing    -> aside (UndeclaredProbe binding.probe)
        Just probe ->
          case submission.content of
            Unreadable why ->
              refuse probe.id (InvalidReport why :| sourceProblems binding.source probe)
            Readable stated report ->
              case NE.nonEmpty (statedProblems probe stated ++ sourceProblems binding.source probe) of
                Nothing       -> Admissible probe.id submission.digest report
                Just problems -> refuse probe.id problems

  where
    declared :: Map Text Probe
    declared = Map.fromList [ (probe.id, probe) | probe <- plan.probes ]

    aside :: ExtraneousReason -> Routed
    aside reason = Aside Extraneous { digest = submission.digest, reason = reason }

    refuse :: Text -> NonEmpty ReportProblem -> Routed
    refuse pid problems = Refused pid Refusal { digest = submission.digest, problems = problems }

    -- What the report says about itself must agree with the receipt.
    statedProblems :: Probe -> Stated -> [ReportProblem]
    statedProblems probe stated =
      [ ProbeMismatch probe.id stated.probe | stated.probe /= probe.id ]
      ++ [ SubjectMismatch receipt.subject stated.subject | stated.subject /= receipt.subject ]

    -- A source counts only on a basis that can be verified here.
    sourceProblems :: Maybe Established -> Probe -> [ReportProblem]
    sourceProblems established probe =
      case probe.source of
        AnySource         -> []
        SourceIs expected ->
          case established of
            Nothing -> [SourceNotEstablished expected]
            Just stated ->
              case stated.basis of
                UnverifiedBasis name -> [SourceBasisUnverified expected name]
                CollectorAssertion
                  | stated.source == expected -> []
                  | otherwise                 -> [SourceMismatch expected stated.source]

-- Reconcile, then assess what was admitted.
assessSubmissions :: AdmittedPlan -> Receipt -> [Submission] -> (Reconciled, Assessment)
assessSubmissions plan receipt submissions =
  (reconciled, assess plan reconciled.slots)
  where
    reconciled = reconcile plan receipt submissions
