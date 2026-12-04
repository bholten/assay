{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The Warden's command line, apart from `main` itself.

This is the only module of the Warden that touches the file system,
and it does no more than read the documents it is pointed at.
Everything after that is `Warden.Decide.decideDocuments`.

Exit status, for the program that uses this:

    0   a decision was made, whatever its ruling
    1   no decision was made; the document written says why
    2   the Warden was invoked wrongly, or a file could not be read

The status is about the Warden, not the subject. A forbidden subject
is not a failed run, and the Warden changes nothing in the world:
whatever acts on a ruling reads it from the decision.
-}
module Warden.Command
  ( Invocation(..)
  , Options(..)
  , parseArguments
  , usage
  , versionText
  , readDocuments
  , summary
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as Text
import Data.Version (showVersion)

import qualified Assay.Data.V1.Dossier as Dossier
import qualified Paths_assay as Package
import Warden.Core.Decision
import qualified Warden.Data.V1.Brief as Brief
import Warden.Data.V1.Decision (rulingName)
import qualified Warden.Data.V1.Decision as Decision
import qualified Warden.Data.V1.Policy as Policy
import Warden.Decide

data Invocation
  = Decide Options
  | WriteBrief Options
  | Version
  | Help
  deriving (Eq, Show)

data Options = Options
  { policy   :: FilePath
  , subject  :: String          -- what the invoker is asking about
  , against  :: Maybe String    -- the reference, if there is one
  , output   :: Maybe FilePath  -- standard output when absent
  , dossiers :: [FilePath]
  }
  deriving (Eq, Show)

usage :: String
usage = unlines
  [ "Usage:"
  , "  warden decide --policy FILE --subject WHAT [--against WHAT]"
  , "                [--output FILE] DOSSIER..."
  , "  warden brief  --policy FILE --subject WHAT [--against WHAT]"
  , "                [--output FILE] DOSSIER..."
  , "  warden version"
  , "  warden help"
  , ""
  , "decide  Rule on one subject. Reads a policy and the dossiers Assay wrote,"
  , "        and writes a decision (JSON) to standard output, or to --output:"
  , "        permitted, forbidden, referred to someone, out of scope, or"
  , "        undetermined. A one-line summary goes to standard error."
  , "        --subject is what you are asking about. --against names a"
  , "        reference to compare it with. The other dossiers are the cohort."
  , "brief   The same decision, with what to look at written out: the rows that"
  , "        made the ruling what it is, and for each question they asked, the"
  , "        parts of the dossiers and of Assay's explanation it was read off."
  , "version Which warden this is, and the documents it reads and writes."
  , ""
  , "Exit status:"
  , "  0  a decision was made, whatever its ruling"
  , "  1  no decision was made; the document says why"
  , "  2  wrong usage, or a file could not be read"
  ]

-- Which program this is, and every kind of document it reads or
-- writes. It is built with Assay, in one package, so the two share a
-- version.
versionText :: String
versionText = unlines
  [ "warden " ++ showVersion Package.version
  , "reads    " ++ listed [Policy.version, Dossier.version]
  , "writes   " ++ listed [Decision.version, Brief.version]
  ]
  where
    listed = Text.unpack . Text.intercalate ", "

parseArguments :: [String] -> Either String Invocation
parseArguments arguments =
  case arguments of
    []              -> Left "no command given"
    ["version"]     -> Right Version
    ["--version"]   -> Right Version
    ["help"]        -> Right Help
    ["--help"]      -> Right Help
    ["-h"]          -> Right Help
    "decide" : rest -> Decide <$> options "decide" rest
    "brief" : rest  -> WriteBrief <$> options "brief" rest
    command : _     -> Left ("unknown command: " ++ command)

options :: String -> [String] -> Either String Options
options command = go Nothing Nothing Nothing Nothing []
  where
    go policy subject against output dossiers arguments =
      case arguments of
        [] -> do
          policyPath <- maybe (Left (command ++ " needs --policy FILE")) Right policy
          what       <- maybe (Left (command ++ " needs --subject WHAT")) Right subject
          if null what
            then Left "--subject must name something"
            else if against == Just what
              then Left "--against must name something other than the subject"
              else if null dossiers
                then Left (command ++ " needs at least one dossier")
                else Right Options
                       { policy = policyPath, subject = what, against = against
                       , output = output, dossiers = reverse dossiers }

        "--" : paths -> go policy subject against output (reverse paths ++ dossiers) []

        "--policy"  : path : rest -> once "--policy" policy   >> go (Just path) subject against output dossiers rest
        "--subject" : what : rest -> once "--subject" subject >> go policy (Just what) against output dossiers rest
        "--against" : what : rest -> once "--against" against >> go policy subject (Just what) output dossiers rest
        "--output"  : path : rest -> once "--output" output   >> go policy subject against (Just path) dossiers rest
        "-o"        : path : rest -> once "--output" output   >> go policy subject against (Just path) dossiers rest

        [option]
          | option `elem` ["--policy", "--subject", "--against", "--output", "-o"] ->
              Left (option ++ " needs a value")

        option : _
          | "-" `isPrefixOf` option -> Left ("unknown option: " ++ option)

        path : rest -> go policy subject against output (path : dossiers) rest

    once :: String -> Maybe a -> Either String ()
    once _ Nothing       = Right ()
    once option (Just _) = Left (option ++ " given twice")

readBytes :: FilePath -> IO (Either String BS.ByteString)
readBytes path = do
  result <- try (BS.readFile path)
  pure $ case result of
    Right bytes  -> Right bytes
    Left problem -> Left ("cannot read " ++ path ++ ": " ++ show (problem :: IOException))

-- The bytes of every document, exactly as they are on disk.
readDocuments :: Options -> IO (Either String Documents)
readDocuments given = do
  policy   <- readBytes given.policy
  dossiers <- mapM readBytes given.dossiers
  pure $ do
    policyBytes  <- policy
    dossierBytes <- sequence dossiers
    Right Documents
      { subject = Text.pack given.subject, reference = fmap Text.pack given.against
      , policy = policyBytes, dossiers = dossierBytes }

-- One line for a person watching the run.
summary :: Result -> String
summary (NotMade none) =
  "no decision (" ++ show (NE.length none.obstacles) ++ " obstacle(s); see the document)"
summary (Made made) =
  Text.unpack made.subject ++ ": " ++ Text.unpack (rulingName made.decision.ruling) ++ detail
  where
    detail = case made.decision.ruling of
      Referred confirmed possible ->
        " to " ++ Text.unpack (Text.intercalate ", " (NE.toList confirmed))
        ++ (if null possible then "" else " (and possibly " ++ Text.unpack (Text.intercalate ", " (map snd possible)) ++ ")")
      Undetermined (NotSettled open) ->
        " (not established; open: " ++ Text.unpack (Text.intercalate ", " (NE.toList open)) ++ ")"
      Undetermined NoRowApplies -> " (no row applies)"
      _ -> ""
