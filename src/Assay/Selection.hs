{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
From dossiers to a selection.

`selectDossiers` is selection as one pure function over bytes. Each
dossier is named by the digest of its bytes and is otherwise taken as
handed in: nothing authenticates it. What is certified is only that
this selection follows from these dossiers. Anyone who holds the
documents behind a dossier can recompute it and compare.
-}
module Assay.Selection
  ( selectDossiers
  , explainDossiers
  , candidateOf
  ) where

import Data.ByteString (ByteString)

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Explanation
import Assay.Core.Selection
import qualified Assay.Data.V1.Dossier as Wire
import Assay.Dossier

selectDossiers :: [ByteString] -> Selection
selectDossiers = select . map input

-- The selection over the same dossiers, with its reasons.
explainDossiers :: [ByteString] -> Explanation
explainDossiers = explain . map input

input :: ByteString -> Input
input bytes =
  case Wire.decode bytes of
    Left problem                           -> Unusable (digestOf bytes) (DossierUnreadable problem)
    Right Wire.CarriesNoAssessment         -> Unusable (digestOf bytes) DossierNotAssessed
    Right (Wire.CarriesAssessment carried) -> Usable (digestOf bytes) carried

-- What selection will read from a dossier once it is written. Reading
-- the written dossier back gives exactly this.
candidateOf :: Dossier -> Candidate
candidateOf dossier =
  Candidate
    { subject        = dossier.subject
    , standard       = dossier.standard
    , algebra        = dossier.algebra
    , classification = dossier.assessment.classification
    , readings       = map reading dossier.assessment.axisFindings
    }

  where
    reading :: AxisFinding -> Reading
    reading finding =
      Reading
        { axis     = finding.axis
        , standing = case finding.result of
            Measured value              -> Valued value
            Unmeasured AxisInapplicable -> DoesNotApply
            Unmeasured absence          -> NotEstablished (Wire.axisAbsence absence)
        }
