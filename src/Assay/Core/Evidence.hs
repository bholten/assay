{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NoFieldSelectors #-}

{-
Evidence admission and reconciliation.

Assay does not collect evidence. A collector (a CI workflow, a script,
a person) hands it a set of submissions for one subject. This module
turns that set into one evidence slot per declared probe, which is
what the assessment reads, and accounts for every submission that did
not become evidence.

It is pure. Parsing, hashing and establishing who sent what happen at the
boundary, before `reconcile` is called.

Reconciliation decides what is admissible. It never applies a rule: two
conflicting reports are not a violation, and neither is preferred.
-}
module Assay.Core.Evidence where

import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)

import Assay.Core.Algebra

newtype CollectorRef = CollectorRef Text deriving (Eq, Ord, Show)

-- What the collector vouches for. Nothing here is read from the report: a
-- report can say anything about itself.
data Envelope = Envelope
  { collector :: CollectorRef     -- who is vouching
  , subject   :: SubjectId        -- the subject this report examined
  , source    :: Maybe SourceRef  -- who answered, if the collector can say
  }
  deriving (Eq, Ord, Show)

-- What the report says about itself. Its probe decides which slot it is
-- submitted for. Its subject is only a check against the envelope.
data Stated = Stated
  { probe   :: Text
  , subject :: SubjectId
  }
  deriving (Eq, Show)

data Content
  = Unreadable Text            -- nothing could be read, so it names no probe
  | Invalid Stated Text        -- names its probe, but is not a valid report
  | Valid Stated ProbeReport
  deriving (Eq, Show)

-- `digest` is of the bytes as received. Equal digests mean the same report:
-- callers must not pair one digest with two different contents.
data Submission = Submission
  { digest   :: Digest
  , envelope :: Envelope
  , content  :: Content
  }
  deriving (Eq, Show)

data ExtraneousReason
  = OtherSubject SubjectId  -- the collector says it examined a different subject
  | Unattributable Text     -- unreadable
  | UndeclaredProbe Text    -- the standard declares no such probe
  deriving (Eq, Ord, Show)

-- A submission that is no evidence for any declared probe. Recorded, and
-- without effect on the assessment.
data Extraneous = Extraneous
  { digest :: Digest
  , reason :: ExtraneousReason
  }
  deriving (Eq, Ord, Show)

data Reconciled = Reconciled
  { slots      :: Map Text EvidenceSlot  -- exactly one per declared probe
  , admitted   :: Map Text Digest        -- which report filled each `Admitted` slot
  , refusals   :: [(Text, Refusal)]      -- every refused report, by probe, including those beside an admitted one
  , extraneous :: [Extraneous]
  }
  deriving (Eq, Show)

data Routed
  = Aside Extraneous
  | Refused Text Refusal
  | Admissible Text Digest ProbeReport

{-
`notes` are the collector's remarks on probes it has no report for ("no reply
by the deadline"). A note is carried onto a `Missing` slot and read by nothing.

Per declared probe:
  * no admissible report and none refused -> Missing
  * no admissible report, some refused    -> Rejected
  * exactly one distinct admissible report -> Admitted (copies collapse)
  * more than one distinct admissible      -> Conflicting

A refused report never displaces or blocks an admissible one.
-}
reconcile :: AdmittedPlan -> SubjectId -> Map Text Text -> [Submission] -> Reconciled
reconcile plan subject notes submissions =
  Reconciled
    { slots      = Map.fromList [ (probe.id, slot probe.id) | probe <- plan.probes ]
    , admitted   = Map.fromList [ (probe.id, d) | probe <- plan.probes, [(d, _)] <- [admissibleFor probe.id] ]
    , refusals   = Set.toAscList (Set.fromList [ (pid, refusal) | Refused pid refusal <- routed ])
    , extraneous = Set.toAscList (Set.fromList [ aside | Aside aside <- routed ])
    }

  where
    routed = map (route plan subject) submissions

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
            Nothing      -> NoEvidence (Missing (Map.lookup pid notes))
            Just refused -> NoEvidence (Rejected refused)

route :: AdmittedPlan -> SubjectId -> Submission -> Routed
route plan subject submission
  | submission.envelope.subject /= subject = aside (OtherSubject submission.envelope.subject)
  | otherwise =
      case submission.content of
        Unreadable why      -> aside (Unattributable why)
        Invalid stated why  -> addressed stated (Left why)
        Valid stated report -> addressed stated (Right report)

  where
    declared :: Map Text Probe
    declared = Map.fromList [ (probe.id, probe) | probe <- plan.probes ]

    aside :: ExtraneousReason -> Routed
    aside reason = Aside Extraneous { digest = submission.digest, reason = reason }

    refuse :: Text -> NonEmpty ReportProblem -> Routed
    refuse pid problems = Refused pid Refusal { digest = submission.digest, problems = problems }

    addressed :: Stated -> Either Text ProbeReport -> Routed
    addressed stated body =
      case Map.lookup stated.probe declared of
        Nothing    -> aside (UndeclaredProbe stated.probe)
        Just probe ->
          let binding = subjectProblems stated ++ sourceProblems probe
          in case body of
               Left why     -> refuse probe.id (InvalidReport why :| binding)
               Right report ->
                 case NE.nonEmpty binding of
                   Nothing       -> Admissible probe.id submission.digest report
                   Just problems -> refuse probe.id problems

    subjectProblems :: Stated -> [ReportProblem]
    subjectProblems stated =
      [ SubjectMismatch submission.envelope.subject stated.subject
      | stated.subject /= submission.envelope.subject ]

    sourceProblems :: Probe -> [ReportProblem]
    sourceProblems probe =
      case probe.source of
        AnySource         -> []
        SourceIs expected ->
          case submission.envelope.source of
            Nothing -> [SourceNotEstablished expected]
            Just established
              | established == expected -> []
              | otherwise               -> [SourceMismatch expected established]

-- Reconcile, then assess what was admitted.
assessSubmissions
  :: AdmittedPlan -> SubjectId -> Map Text Text -> [Submission] -> (Reconciled, Assessment)
assessSubmissions plan subject notes submissions =
  (reconciled, assess plan reconciled.slots)
  where
    reconciled = reconcile plan subject notes submissions
