{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

module Main (main) where

import qualified Data.ByteString.Lazy as LazyBytes
import qualified Data.Text as Text
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hPutStr, hPutStrLn, stderr)

import qualified Assay.Collector.Receipt as Collector
import Assay.Command
import qualified Assay.Data.V1.Explanation as Explanation
import qualified Assay.Data.V1.Receipt as Receipt
import qualified Assay.Data.V1.Selection as Selection
import qualified Assay.Data.V1.Dossier as Dossier
import Assay.Dossier (Outcome(..), assessDocuments)
import Assay.Core.Explanation (Explanation(..))
import Assay.Selection (explainDossiers, selectDossiers)

main :: IO ()
main = do
  arguments <- getArgs

  case parseArguments arguments of
    Left problem -> do
      hPutStrLn stderr ("assay: " ++ problem)
      hPutStr stderr usage
      exitWith (ExitFailure 2)

    Right Help                    -> putStr usage
    Right Version                 -> putStr versionText
    Right (Assess options)        -> assessFiles options
    Right (Select options)        -> selectFiles options
    Right (Explain options)       -> explainFiles options
    Right (ReceiptCreate options) -> createReceipt options

-- Read the documents, assess, write the dossier. See `Assay.Command`
-- for what the exit status means.
assessFiles :: AssessOptions -> IO ()
assessFiles options = do
  documents <- readDocuments options

  case documents of
    Left problem -> do
      hPutStrLn stderr ("assay: " ++ problem)
      exitWith (ExitFailure 2)

    Right given -> do
      let outcome = assessDocuments given
          dossier = Dossier.encode outcome
      maybe (LazyBytes.putStr dossier) (`LazyBytes.writeFile` dossier) options.output
      hPutStrLn stderr ("assay: " ++ summary outcome)

      case outcome of
        Assessed _    -> pure ()
        NotAssessed _ -> exitWith (ExitFailure 1)

-- Read the dossiers, describe the cohort, write the selection. A
-- selection is always made, so this fails only if a file cannot be
-- read.
selectFiles :: SelectOptions -> IO ()
selectFiles options = do
  dossiers <- readDossiers options
  case dossiers of
    Left problem -> do
      hPutStrLn stderr ("assay: " ++ problem)
      exitWith (ExitFailure 2)

    Right given -> do
      let selection = selectDossiers given
          bytes     = Selection.encode selection
      maybe (LazyBytes.putStr bytes) (`LazyBytes.writeFile` bytes) options.output
      hPutStrLn stderr ("assay: " ++ selectionSummary selection)

-- The same selection, with its reasons.
explainFiles :: SelectOptions -> IO ()
explainFiles options = do
  dossiers <- readDossiers options

  case dossiers of
    Left problem -> do
      hPutStrLn stderr ("assay: " ++ problem)
      exitWith (ExitFailure 2)

    Right given -> do
      let explanation = explainDossiers given
          bytes       = Explanation.encode explanation
      maybe (LazyBytes.putStr bytes) (`LazyBytes.writeFile` bytes) options.output
      hPutStrLn stderr ("assay: " ++ selectionSummary explanation.selection)

-- A collector's convenience, apart from the assessment: hash the
-- reports it gathered and write down what it says about them.
createReceipt :: ReceiptOptions -> IO ()
createReceipt options = do
  gathered <- readGathered options

  let created = do
        reports <- gathered
        either (Left . Text.unpack) Right $
          Collector.create (Text.pack options.collector) (Text.pack options.subject)
            [ (Text.pack probe, Text.pack remark) | (probe, remark) <- options.notes ]
            reports

  case created of
    Left problem -> do
      hPutStrLn stderr ("assay: " ++ problem)
      exitWith (ExitFailure 2)

    Right receipt -> do
      let bytes = Receipt.encode receipt
      maybe (LazyBytes.putStr bytes) (`LazyBytes.writeFile` bytes) options.output
