{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The command line, apart from `main` itself.

This is the only module that touches the file system, and it does no
more than read the documents it is pointed at. Everything after that
is `Assay.Dossier.assessDocuments`.

Exit status, for the program that uses this:

    0   an assessment was made, whatever its classification
    1   no assessment was made; the dossier written says why
    2   Assay was invoked wrongly, or a file could not be read

Assay computes and certifies; it does not act. So a rejected subject
is not a failed run, and a caller that wants to gate on the
classification reads it from the dossier.
-}
module Assay.Command
  ( Invocation(..)
  , AssessOptions(..)
  , ReceiptOptions(..)
  , SelectOptions(..)
  , parseArguments
  , usage
  , versionText
  , readDocuments
  , readGathered
  , readDossiers
  , summary
  , selectionSummary
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import qualified Data.Text as Text
import Data.Version (showVersion)

import Assay.Collector.Receipt (Gathered(..))
import Assay.Core.Algebra
import Assay.Core.Selection (Selection(..))
import qualified Assay.Data.V1.Dossier as Dossier
import qualified Assay.Data.V1.Explanation as Explanation
import qualified Assay.Data.V1.Receipt as Receipt
import qualified Assay.Data.V1.Report as Report
import Assay.Data.V1.Selection (causeName, recommendationName)
import qualified Assay.Data.V1.Selection as Selection
import qualified Assay.Data.V1.Standard as Standard
import Assay.Dossier
import qualified Paths_assay as Package

data Invocation
  = Assess AssessOptions
  | Select SelectOptions
  | Explain SelectOptions
  | ReceiptCreate ReceiptOptions
  | Version
  | Help
  deriving (Eq, Show)

data SelectOptions = SelectOptions
  { output   :: Maybe FilePath  -- standard output when absent
  , dossiers :: [FilePath]
  }
  deriving (Eq, Show)

-- What a collector tells `receipt create`. Each report comes with the
-- probe it was gathered for, and the source the collector established
-- for it, if any.
data ReceiptOptions = ReceiptOptions
  { collector :: String
  , subject   :: String
  , gathered  :: [(String, FilePath, Maybe String)]  -- probe, file, source
  , notes     :: [(String, String)]   -- probe, remark
  , output    :: Maybe FilePath
  }
  deriving (Eq, Show)

data AssessOptions = AssessOptions
  { subject  :: String          -- what the invoker says is being assessed
  , standard :: FilePath
  , receipt  :: FilePath
  , output   :: Maybe FilePath  -- standard output when absent
  , reports  :: [FilePath]
  }
  deriving (Eq, Show)

usage :: String
usage = unlines
  [ "Usage:"
  , "  assay assess --subject WHAT --standard FILE --receipt FILE"
  , "                  [--output FILE] [REPORT...]"
  , "  assay select [--output FILE] DOSSIER..."
  , "  assay explain [--output FILE] DOSSIER..."
  , "  assay receipt create --collector WHO --subject WHAT [--output FILE]"
  , "                          [--from SOURCE PROBE=REPORT | PROBE=REPORT]..."
  , "                          [--note PROBE=REMARK]..."
  , "  assay version"
  , "  assay help"
  , ""
  , "assess   Assess one subject. Reads a standard, the collector's receipt and"
  , "         the reports, and writes a dossier (JSON) to standard output, or to"
  , "         --output. A one-line summary goes to standard error. --subject is"
  , "         what you are asking about: a receipt for anything else is not used."
  , "select   Describe a cohort. Reads dossiers and nothing else, and writes a"
  , "         selection (JSON): which candidates no other dominates, and what"
  , "         is still owed before a choice can be made. It never ranks."
  , "explain  The same selection, with its reasons and the values behind them:"
  , "         why each candidate on a front is not dominated, what dominates"
  , "         each of the others and on which axes, which candidates cannot be"
  , "         told apart, and which axes do any work."
  , "receipt create"
  , "         For whoever gathered the reports, never for a report's own source."
  , "         Writes a receipt listing each REPORT file by the SHA-256 of its"
  , "         bytes, bound to the PROBE you say it is for. --from SOURCE states"
  , "         who answered for the one report that follows. --note records why"
  , "         a probe has no report. Reports are not opened: nothing a report"
  , "         says about itself reaches the receipt."
  , "version  Which assay this is, and the documents it reads and writes."
  , ""
  , "Exit status:"
  , "  0  an assessment or a selection was made, whatever it says"
  , "  1  no assessment was made; the dossier says why"
  , "  2  wrong usage, or a file could not be read"
  ]

-- Which program this is: the package's version, the procedure by
-- which it assesses, and every kind of document it reads or writes.
-- Whoever runs it can record this beside what it wrote. The documents
-- carry their own versions, so this adds nothing to a dossier.
versionText :: String
versionText = unlines
  [ "assay " ++ showVersion Package.version
  , "algebra  " ++ Text.unpack algebraVersion
  , "reads    " ++ listed [Standard.version, Report.version, Receipt.version, Dossier.version]
  , "writes   " ++ listed [Dossier.version, Selection.version, Explanation.version, Receipt.version]
  ]
  where
    listed = Text.unpack . Text.intercalate ", "

parseArguments :: [String] -> Either String Invocation
parseArguments arguments =
  case arguments of
    []               -> Left "no command given"
    ["version"]      -> Right Version
    ["--version"]    -> Right Version
    ["help"]         -> Right Help
    ["--help"]       -> Right Help
    ["-h"]           -> Right Help
    "assess" : rest  -> Assess <$> assessOptions rest
    "select" : rest  -> Select <$> selectOptions "select" rest
    "explain" : rest -> Explain <$> selectOptions "explain" rest
    "receipt" : "create" : rest -> ReceiptCreate <$> receiptOptions rest
    "receipt" : _    -> Left "receipt has one subcommand: create"
    command : _      -> Left ("unknown command: " ++ command)

assessOptions :: [String] -> Either String AssessOptions
assessOptions = go Nothing Nothing Nothing Nothing []
  where
    go subject standard receipt output reports arguments =
      case arguments of
        [] -> do
          what         <- maybe (Left "assess needs --subject WHAT") Right subject
          standardPath <- maybe (Left "assess needs --standard FILE") Right standard
          receiptPath  <- maybe (Left "assess needs --receipt FILE") Right receipt
          if null what
            then Left "--subject must name something"
            else Right AssessOptions
                   { subject = what, standard = standardPath, receipt = receiptPath
                   , output = output, reports = reverse reports }

        "--" : paths -> go subject standard receipt output (reverse paths ++ reports) []

        "--subject"  : what : rest -> once "--subject" subject   >> go (Just what) standard receipt output reports rest
        "--standard" : path : rest -> once "--standard" standard >> go subject (Just path) receipt output reports rest
        "--receipt"  : path : rest -> once "--receipt" receipt   >> go subject standard (Just path) output reports rest
        "--output"   : path : rest -> once "--output" output     >> go subject standard receipt (Just path) reports rest
        "-o"         : path : rest -> once "--output" output     >> go subject standard receipt (Just path) reports rest

        [option]
          | option `elem` ["--subject", "--standard", "--receipt", "--output", "-o"] ->
              Left (option ++ " needs a value")

        option : _
          | "-" `isPrefixOf` option -> Left ("unknown option: " ++ option)

        path : rest -> go subject standard receipt output (path : reports) rest

    once :: String -> Maybe a -> Either String ()
    once _ Nothing       = Right ()
    once option (Just _) = Left (option ++ " given twice")

selectOptions :: String -> [String] -> Either String SelectOptions
selectOptions command = go Nothing []
  where
    go output dossiers arguments =
      case arguments of
        []
          | null dossiers -> Left (command ++ " needs at least one dossier")
          | otherwise     -> Right SelectOptions { output = output, dossiers = reverse dossiers }

        "--" : paths -> go output (reverse paths ++ dossiers) []

        "--output" : path : rest -> once output >> go (Just path) dossiers rest
        "-o"       : path : rest -> once output >> go (Just path) dossiers rest

        [option]
          | option `elem` ["--output", "-o"] -> Left (option ++ " needs a file")

        option : _
          | "-" `isPrefixOf` option -> Left ("unknown option: " ++ option)

        path : rest -> go output (path : dossiers) rest

    once :: Maybe a -> Either String ()
    once Nothing  = Right ()
    once (Just _) = Left "--output given twice"

receiptOptions :: [String] -> Either String ReceiptOptions
receiptOptions = go Nothing Nothing Nothing [] []
  where
    go collector subject output gathered notes arguments =
      case arguments of
        [] -> do
          who  <- maybe (Left "receipt create needs --collector WHO") Right collector
          what <- maybe (Left "receipt create needs --subject WHAT") Right subject
          Right ReceiptOptions
            { collector = who, subject = what, output = output
            , gathered = reverse gathered, notes = reverse notes }

        "--" : entries -> do
          bound <- mapM (binding Nothing) entries
          go collector subject output (reverse bound ++ gathered) notes []

        "--collector" : who : rest  -> once "--collector" collector >> go (Just who) subject output gathered notes rest
        "--subject"   : what : rest -> once "--subject" subject     >> go collector (Just what) output gathered notes rest
        "--output"    : path : rest -> once "--output" output       >> go collector subject (Just path) gathered notes rest
        "-o"          : path : rest -> once "--output" output       >> go collector subject (Just path) gathered notes rest

        "--from" : source : entry : rest
          | not ("-" `isPrefixOf` entry) -> do
              bound <- binding (Just source) entry
              go collector subject output (bound : gathered) notes rest
        "--from" : _ -> Left "--from needs a source and one PROBE=REPORT"

        "--note" : note : rest ->
          case break (== '=') note of
            (probe, '=' : remark) | not (null probe) -> go collector subject output gathered ((probe, remark) : notes) rest
            _ -> Left "--note needs PROBE=REMARK"

        [option]
          | option `elem` ["--collector", "--subject", "--output", "-o", "--note"] ->
              Left (option ++ " needs a value")

        option : _
          | "-" `isPrefixOf` option -> Left ("unknown option: " ++ option)

        entry : rest -> do
          bound <- binding Nothing entry
          go collector subject output (bound : gathered) notes rest

    -- PROBE=REPORT: the probe is whatever precedes the first `=`.
    binding :: Maybe String -> String -> Either String (String, FilePath, Maybe String)
    binding source entry =
      case break (== '=') entry of
        (probe, '=' : path) | not (null probe) && not (null path) -> Right (probe, path, source)
        _ -> Left ("a report is given as PROBE=REPORT, not " ++ entry)

    once :: String -> Maybe a -> Either String ()
    once _ Nothing       = Right ()
    once option (Just _) = Left (option ++ " given twice")

readBytes :: FilePath -> IO (Either String BS.ByteString)
readBytes path = do
  result <- try (BS.readFile path)
  pure $ case result of
    Right bytes  -> Right bytes
    Left problem -> Left ("cannot read " ++ path ++ ": " ++ show (problem :: IOException))

-- The bytes of every dossier, exactly as they are on disk.
readDossiers :: SelectOptions -> IO (Either String [BS.ByteString])
readDossiers options = sequence <$> mapM readBytes options.dossiers

-- The bytes of each gathered report, with the source stated for it.
-- The reports are not opened beyond that.
readGathered :: ReceiptOptions -> IO (Either String [Gathered])
readGathered options = do
  reports <- mapM one options.gathered
  pure (sequence reports)

  where
    one :: (String, FilePath, Maybe String) -> IO (Either String Gathered)
    one (probe, path, source) = do
      bytes <- readBytes path
      pure (fmap (\content -> Gathered { probe = Text.pack probe, bytes = content, source = fmap Text.pack source }) bytes)

-- The bytes of every document, exactly as they are on disk.
readDocuments :: AssessOptions -> IO (Either String Documents)
readDocuments options = do
  standard <- readBytes options.standard
  receipt  <- readBytes options.receipt
  reports  <- mapM readBytes options.reports
  pure $ do
    standardBytes <- standard
    receiptBytes  <- receipt
    reportBytes   <- sequence reports
    Right Documents
      { subject = SubjectId (Text.pack options.subject)
      , standard = standardBytes, receipt = receiptBytes, reports = reportBytes }

-- One line for a person watching the run.
summary :: Outcome -> String
summary (NotAssessed unassessed) =
  "not assessed (" ++ show (length unassessed.obstacles) ++ " obstacle(s); see the dossier)"
summary (Assessed dossier) =
  subject ++ ": " ++ classification
  where
    subject = case dossier.subject of
      SubjectId text -> Text.unpack text
    classification = case dossier.assessment.classification of
      Reject                 -> "reject"
      Escalate               -> "escalate"
      Eligible Substantively -> "eligible"
      Eligible Vacuously     -> "eligible (vacuously: nothing required was established)"

selectionSummary :: Selection -> String
selectionSummary selection =
  "selection: " ++ Text.unpack (recommendationName selection.recommendation) ++ because
  where
    because = case selection.causes of
      []     -> ""
      causes -> " (" ++ Text.unpack (Text.intercalate ", " (map causeName causes)) ++ ")"
