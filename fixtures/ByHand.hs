{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

{-
The worked example from `~/dev/assay/docs/by-hand.md`: one standard, five
sources, seven coils of rope. Shared by the executable and the test suite.

The slips are transcribed from that document's sections 5 to 9 (the same
values as `examples/by-hand/coils/*.json` in the Rust tree).
-}
module ByHand where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Scientific (Scientific)
import Data.Text (Text)

import Assay.Core.Algebra
import Assay.Core.Plan

-- Form P, table P1: the sources.
probesExample :: [Probe]
probesExample =
  [ Probe { id = "inspection",  requirement = RequiredMustApply,         source = SourceIs (SourceRef "inspector:stores") }
  , Probe { id = "weighing",    requirement = RequiredMustApply,         source = SourceIs (SourceRef "bench:balance") }
  , Probe { id = "sheath-slip", requirement = RequiredMayBeInapplicable, source = SourceIs (SourceRef "bench:slip-rig") }
  , Probe { id = "tensile",     requirement = RequiredMustApply,         source = SourceIs (SourceRef "lab:pull-frame") }
  , Probe { id = "handling",    requirement = NotRequired,               source = SourceIs (SourceRef "panel:riggers") }
  ]

-- Form P, table P2: the rules.
rulesExample :: [Rule]
rulesExample =
  [ Rule { id = "visible-damage", probe = "inspection", role = Terminal
         , condition = ClaimIs ClaimViolated }
  , Rule { id = "too-weak", probe = "tensile", role = Terminal
         , condition = ObservationIs "breaking.kn" LessThan (Numeric 24) }
  , Rule { id = "sheath-creep", probe = "sheath-slip", role = Terminal
         , condition = ObservationIs "slip.mm" GreaterThan (Numeric 20) }
  , Rule { id = "heavy", probe = "weighing", role = Advisory
         , condition = ObservationIs "mass.g_per_m" GreaterThan (Numeric 75) }
  , Rule { id = "stiff", probe = "handling", role = Advisory
         , condition = ObservationIs "handling.grade" LessThan (Numeric 3) }
  ]

-- Form P, table P3: the axes.
axesExample :: [Axis]
axesExample =
  [ Axis { id = "strength", probe = "tensile", observation = "breaking.kn"
         , direction = Maximize, unit = "kN" }
  , Axis { id = "mass", probe = "weighing", observation = "mass.g_per_m"
         , direction = Minimize, unit = "g/m" }
  ]

-- A slip that was handed in.
slip :: Claim -> [(Text, Scientific)] -> EvidenceSlot
slip claim observations =
  Admitted ProbeReport
    { claim        = claim
    , observations = Map.fromList [ (name, Numeric value) | (name, value) <- observations ]
    }

-- No slip, with the clerk's note saying why.
noSlip :: Text -> EvidenceSlot
noSlip note = NoEvidence (Missing (Just note))

-- A coil every bench examined and found something to say about:
-- mass (g/m), handling grade, sheath slip (mm), breaking load (kN).
examined :: Scientific -> Scientific -> Scientific -> Scientific -> Map Text EvidenceSlot
examined mass grade slipMm breaking = Map.fromList
  [ ("weighing",    slip Satisfied [("mass.g_per_m", mass)])
  , ("inspection",  slip Satisfied [])
  , ("handling",    slip Satisfied [("handling.grade", grade)])
  , ("sheath-slip", slip Satisfied [("slip.mm", slipMm)])
  , ("tensile",     slip Satisfied [("breaking.kn", breaking)])
  ]

coilA, coilB, coilC, coilD, coilE, coilF, coilG :: Map Text EvidenceSlot

coilA = examined 76 4 4 34

coilB = examined 58 4 6 27

-- The balance wrote "76.0" here and "76" for coil A. They are the same number.
coilC = examined 76.0 2 9 31

-- A laid rope with no sheath, and a handling slip that never came back.
coilD = Map.fromList
  [ ("weighing",    slip Satisfied [("mass.g_per_m", 80)])
  , ("inspection",  slip Satisfied [])
  , ("handling",    noSlip "no report by the deadline")
  , ("sheath-slip", slip NotApplicable [])
  , ("tensile",     slip Satisfied [("breaking.kn", 33)])
  ]

-- Rejected at the second bench; three benches were never consulted.
coilE = Map.fromList
  [ ("weighing",    slip Satisfied [("mass.g_per_m", 61)])
  , ("inspection",  slip Violated [])
  , ("handling",    noSlip "not examined: determination already reached")
  , ("sheath-slip", noSlip "not examined: determination already reached")
  , ("tensile",     noSlip "not examined: determination already reached")
  ]

coilF = examined 49 5 3 21.5

-- The pull frame ran, wrote down 19 kN, and disowned the reading.
coilG = Map.insert "tensile" (slip Inconclusive [("breaking.kn", 19)]) (examined 55 4 5 19)

coils :: [(String, Map Text EvidenceSlot)]
coils =
  [ ("A", coilA), ("B", coilB), ("C", coilC), ("D", coilD)
  , ("E", coilE), ("F", coilF), ("G", coilG) ]
