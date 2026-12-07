{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{-
The bot's command line, apart from `main` itself.

This is the only module of the bot that touches the file system, and
it does no more than read the documents it is pointed at. Everything
after that is `Assaybot.Signal.signalDocuments`.

Exit status, for the program that uses this:

    0   a signal was given, whatever it says
    1   no signal was given; the document written says why
    2   the bot was invoked wrongly, or a file could not be read

The status is about the bot, not the subject. A stop is not a failed
run, and the bot changes nothing in the world: it reaches no forge
and sets no status. Whatever acts on a signal reads `continuation`
from the document, and should take a run that gave no signal as
leave for nothing.
-}
module Assaybot.Command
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
import Assaybot.Core.Continuation
import qualified Assaybot.Data.V1.Policy as Continuation
import qualified Assaybot.Data.V1.Signal as Signal
import Assaybot.Data.V1.Words (continuationName)
import Assaybot.Signal
import qualified Paths_assay as Package
import Warden.Core.Decision (Decision(..))
import Warden.Data.V1.Decision (rulingName)
import qualified Warden.Data.V1.Policy as Policy
import Warden.Decide (Decided(..))

data Invocation
  = GiveSignal Options
  | Version
  | Help
  deriving (Eq, Show)

data Options = Options
  { continuation :: FilePath
  , policy       :: FilePath
  , subject      :: String          -- what the invoker is asking about
  , against      :: Maybe String    -- the reference, if there is one
  , comments     :: Maybe FilePath  -- no approvals when absent
  , output       :: Maybe FilePath  -- standard output when absent
  , dossiers     :: [FilePath]
  }
  deriving (Eq, Show)

usage :: String
usage = unlines
  [ "Usage:"
  , "  assaybot signal --continuation FILE --policy FILE --subject WHAT"
  , "                  [--against WHAT] [--comments FILE] [--output FILE] DOSSIER..."
  , "  assaybot version"
  , "  assaybot help"
  , ""
  , "signal  Say whether what the Warden ruled on may go on. Takes what"
  , "        `warden decide` takes, and makes that decision again. Reads a"
  , "        continuation policy (--continuation), which says of each ruling"
  , "        whether to go on, stop, or hold for someone, and the comments on"
  , "        the pull request (--comments, GitHub's JSON list), where a hold is"
  , "        answered by a line of its own:"
  , "            /assaybot approve <the SHA-256 of the decision>"
  , "        Writes a signal (JSON) to standard output, or to --output: go_on,"
  , "        stop or hold, who a hold is for, and what each command came to."
  , "        A one-line summary goes to standard error."
  , "version Which assaybot this is, and the documents it reads and writes."
  , ""
  , "Exit status:"
  , "  0  a signal was given, whatever it says"
  , "  1  no signal was given; the document says why"
  , "  2  wrong usage, or a file could not be read"
  ]

-- Which program this is, and every kind of document it reads or
-- writes. It is built with Assay and the Warden, in one package, so
-- the three share a version. The comments are GitHub's format, and
-- have no version of this project's.
versionText :: String
versionText = unlines
  [ "assaybot " ++ showVersion Package.version
  , "reads    " ++ listed [Continuation.version, Policy.version, Dossier.version]
  , "writes   " ++ listed [Signal.version]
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
    "signal" : rest -> GiveSignal <$> options rest
    command : _     -> Left ("unknown command: " ++ command)

-- The options are gathered as written, each at most once, and the
-- rest are dossiers.
options :: [String] -> Either String Options
options = go [] []
  where
    go :: [(String, String)] -> [FilePath] -> [String] -> Either String Options
    go given dossiers arguments =
      case arguments of
        [] -> finish given (reverse dossiers)

        "--" : paths -> finish given (reverse dossiers ++ paths)

        option : value : rest
          | option `elem` valued ->
              if canonical option `elem` map fst given
                then Left (canonical option ++ " given twice")
                else go ((canonical option, value) : given) dossiers rest

        [option]
          | option `elem` valued -> Left (canonical option ++ " needs a value")

        option : _
          | "-" `isPrefixOf` option -> Left ("unknown option: " ++ option)

        path : rest -> go given (path : dossiers) rest

    valued :: [String]
    valued = ["--continuation", "--policy", "--subject", "--against", "--comments", "--output", "-o"]

    canonical :: String -> String
    canonical "-o"   = "--output"
    canonical option = option

    finish :: [(String, String)] -> [FilePath] -> Either String Options
    finish given dossiers = do
      continuationPath <- needed "--continuation" "FILE"
      policyPath       <- needed "--policy" "FILE"
      what             <- needed "--subject" "WHAT"
      if null what
        then Left "--subject must name something"
        else if value "--against" == Just what
          then Left "--against must name something other than the subject"
          else if null dossiers
            then Left "signal needs at least one dossier"
            else Right Options
                   { continuation = continuationPath, policy = policyPath, subject = what
                   , against = value "--against", comments = value "--comments"
                   , output = value "--output", dossiers = dossiers }
      where
        value :: String -> Maybe String
        value option = lookup option given

        needed :: String -> String -> Either String String
        needed option what =
          maybe (Left ("signal needs " ++ option ++ " " ++ what)) Right (value option)

readBytes :: FilePath -> IO (Either String BS.ByteString)
readBytes path = do
  result <- try (BS.readFile path)
  pure $ case result of
    Right bytes  -> Right bytes
    Left problem -> Left ("cannot read " ++ path ++ ": " ++ show (problem :: IOException))

-- The bytes of every document, exactly as they are on disk.
readDocuments :: Options -> IO (Either String Documents)
readDocuments given = do
  continuation <- readBytes given.continuation
  policy       <- readBytes given.policy
  comments     <- traverse readBytes given.comments
  dossiers     <- mapM readBytes given.dossiers
  pure $ do
    continuationBytes <- continuation
    policyBytes       <- policy
    commentBytes      <- sequence comments
    dossierBytes      <- sequence dossiers
    Right Documents
      { continuation = continuationBytes, comments = commentBytes
      , subject = Text.pack given.subject, reference = fmap Text.pack given.against
      , policy = policyBytes, dossiers = dossierBytes }

-- One line for a person watching the run.
summary :: Result -> String
summary (NotGiven none) =
  "no signal (" ++ show (NE.length none.obstacles) ++ " obstacle(s); see the document)"
summary (Given given) =
  Text.unpack given.made.subject ++ ": " ++ Text.unpack (continuationName given.found.continuation)
  ++ " (" ++ Text.unpack (rulingName given.made.decision.ruling) ++ detail ++ ")"
  where
    waiting = Text.unpack (Text.intercalate ", " (awaited given.found))

    detail = case (given.found.says, given.found.continuation) of
      (Hold, Hold) -> "; waiting for " ++ waiting
      (Hold, _)    -> "; every party approved"
      _            -> ""
