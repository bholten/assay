{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE InstanceSigs #-}

module Assay.Interpreter where

import Assay.Core.Algebra
import qualified Assay.Data.V1.Probe as PV1

a2r :: PV1.Applicabilty -> Requirement
a2r PV1.NotRequired               = NotRequired
a2r PV1.RequiredMayBeInapplicable = RequiredMayBeInapplicable
a2r PV1.RequiredMustApply         = RequiredMustApply

pv2p :: PV1.Probe -> Probe
pv2p p = Probe { id = p.id, requirement = a2r p.applicability, source = SourceIs (SourceRef p.source) }