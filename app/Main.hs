{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

module Main (main) where

import qualified Data.Map as Map
import Data.Map (Map)
import Data.Text (Text)
import qualified Data.Text as Text

import Assay.Core.Algebra
import ByHand

-- For the prototype...
-- The worked example: admit the standard, then assess each coil and print
-- what every step established.
main :: IO ()
main =
  case admit probesExample rulesExample axesExample of
    Left problems -> putStrLn ("The standard was refused: " ++ show problems)
    Right plan    -> mapM_ (uncurry (printCoil plan)) coils

printCoil :: AdmittedPlan -> String -> Map Text EvidenceSlot -> IO ()
printCoil plan name slots = do
  let assessment = assess plan slots

  putStrLn "------"
  putStrLn ("Coil " ++ name ++ ": " ++ show assessment.classification)

  putStrLn "  Step 1, probe findings:"
  mapM_ (line . showPair) (Map.toList assessment.probeFindings)

  putStrLn "  Step 2, rules:"
  mapM_ line
    [ Text.unpack rule.findingRule ++ " (" ++ show rule.findingRole ++ "): " ++ show rule.findingOutcome
    | rule <- assessment.ruleFindings ]

  putStrLn "  Step 3, axes:"
  mapM_ line
    [ Text.unpack finding.axis.id ++ ": " ++ show finding.result
    | finding <- assessment.axisFindings ]
  line ("measured: " ++ show (measuredAxes assessment.axisFindings))

  putStrLn "  Step 4, requirements:"
  mapM_ (line . showPair) assessment.requirementFindings

  where
    line text = putStrLn ("    " ++ text)

    showPair :: Show a => (Text, a) -> String
    showPair (key, value) = Text.unpack key ++ ": " ++ show value
