{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

{-
What a dossier records, as read back from its bytes.

Selection reads little of a dossier (`candidate`). Whatever comes
after selection may need the rest: which rules fired, what is still
owed, which report was admitted for a probe. This is all of it, in
the core's own types, so a reader of a dossier holds the same
`Assessment` the assessment produced.

One thing is not here: the evidence slots. A dossier shows
observations only for an applicable finding, so what an inconclusive
or inapplicable report observed cannot be read back, and is not meant
to be.

A record is taken as handed in. Holding one says the bytes were a
well-formed dossier, and nothing about whether the documents behind
it would give the same one. Recomputing and comparing is how that is
checked.
-}
module Assay.Core.Record
  ( Record(..)
  ) where

import Data.Map (Map)
import Data.Text (Text)

import Assay.Core.Algebra
import Assay.Core.Digest
import Assay.Core.Evidence
import Assay.Core.Selection (Candidate)

data Record = Record
  { candidate  :: Candidate              -- what selection reads: subject, standard, procedure, classification, axes
  , receipt    :: Digest
  , collector  :: CollectorRef
  , assessment :: Assessment
  , admitted   :: Map Text Digest        -- the report admitted for a probe
  , answered   :: Map Text Established   -- who answered for it, where the dossier says
  , refusals   :: [(Text, Refusal)]
  , extraneous :: [Extraneous]
  , unreceived :: [(Text, Digest)]
  }
  deriving (Eq, Show)
