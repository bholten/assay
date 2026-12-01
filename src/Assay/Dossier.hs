{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
From documents to an outcome.

`assessDocuments` is the whole of Assay as one pure function over
bytes: a standard, a collector's receipt, and the reports. Reading
the files is the caller's job.

Either an assessment was made, and the dossier says under which
standard, about which subject, on whose testimony, from which
reports; or no assessment was made, and the outcome says why. The
second is not `Escalate`. `Escalate` means a required question about
this subject is still open. `NotAssessed` means the standard or the
collector's testimony could not be used at all, or the testimony is
about some other subject, so nothing is said about this one.
-}
module Assay.Dossier
  ( Documents(..)
  , Dossier(..)
  , Obstacle(..)
  , Unassessed(..)
  , Outcome(..)
  , algebraVersion
  , assessDocuments
  ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Text (Text)

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Evidence
import Assay.Core.Plan
import qualified Assay.Data.V1.Receipt as Receipt
import qualified Assay.Data.V1.Report as Report
import qualified Assay.Data.V1.Standard as Standard
import Assay.Interpreter

-- The procedure that was applied.
algebraVersion :: Text
algebraVersion = "assay-algebra/v1"

-- The three kinds of document, as bytes exactly as received, and the
-- subject that whoever asked for the assessment says it is about.
data Documents = Documents
  { subject  :: SubjectId
  , standard :: ByteString
  , receipt  :: ByteString
  , reports  :: [ByteString]
  }

data Dossier = Dossier
  { algebra    :: Text
  , standard   :: Digest        -- the standard's bytes
  , receipt    :: Digest        -- the receipt's bytes
  , subject    :: SubjectId     -- as asked for, and as the collector states it
  , collector  :: CollectorRef  -- whose testimony this rests on
  , evidence   :: Reconciled    -- what was received, and what became of each report
  , assessment :: Assessment
  }
  deriving (Eq, Show)

data Obstacle
  = StandardUnreadable Text
  | StandardRefused (NonEmpty PlanProblem)
  | ReceiptUnreadable Text
  | ReceiptForAnotherSubject SubjectId SubjectId  -- asked for; the receipt's
  deriving (Eq, Show)

-- What was handed in, and why it could not be used.
data Unassessed = Unassessed
  { algebra   :: Text
  , subject   :: SubjectId  -- as asked for
  , standard  :: Digest
  , receipt   :: Digest
  , obstacles :: NonEmpty Obstacle
  }
  deriving (Eq, Show)

data Outcome
  = Assessed Dossier
  | NotAssessed Unassessed
  deriving (Eq, Show)

assessDocuments :: Documents -> Outcome
assessDocuments documents =
  case (admittedStandard, usableReceipt) of
    (Right plan, Right receipt) ->
      let (evidence, assessment) = assessSubmissions plan receipt submissions
      in Assessed Dossier
           { algebra    = algebraVersion
           , standard   = digestOf documents.standard
           , receipt    = digestOf documents.receipt
           , subject    = receipt.subject
           , collector  = receipt.collector
           , evidence   = evidence
           , assessment = assessment
           }
    (Left problem, Right _)       -> notAssessed (problem :| [])
    (Right _, Left problem)       -> notAssessed (problem :| [])
    (Left problem, Left another)  -> notAssessed (problem :| [another])

  where
    notAssessed :: NonEmpty Obstacle -> Outcome
    notAssessed obstacles =
      NotAssessed Unassessed
        { algebra   = algebraVersion
        , subject   = documents.subject
        , standard  = digestOf documents.standard
        , receipt   = digestOf documents.receipt
        , obstacles = obstacles
        }

    admittedStandard :: Either Obstacle AdmittedPlan
    admittedStandard = do
      standard <- either (Left . StandardUnreadable) Right (Standard.decode documents.standard)
      let (probes, rules, axes) = interpretStandard standard
      either (Left . StandardRefused) Right (admit probes rules axes)

    -- The receipt must be readable, and must be the collector's
    -- testimony about the subject that was asked for.
    usableReceipt :: Either Obstacle Receipt
    usableReceipt = do
      receipt <- either (Left . ReceiptUnreadable) Right
                   (Receipt.decode documents.receipt >>= interpretReceipt)

      if receipt.subject == documents.subject
        then Right receipt
        else Left (ReceiptForAnotherSubject documents.subject receipt.subject)

    submissions :: [Submission]
    submissions = map (receive (interpretReport . Report.decode)) documents.reports
