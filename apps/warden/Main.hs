{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Main (main) where

import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as LazyBytes
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hPutStr, hPutStrLn, stderr)

import Warden.Command
import qualified Warden.Data.V1.Brief as Brief
import qualified Warden.Data.V1.Decision as Decision
import Warden.Decide (Result(..), decideDocuments)

main :: IO ()
main = do
  arguments <- getArgs

  case parseArguments arguments of
    Left problem -> do
      hPutStrLn stderr ("warden: " ++ problem)
      hPutStr stderr usage
      exitWith (ExitFailure 2)

    Right Help                 -> putStr usage
    Right Version              -> putStr versionText
    Right (Decide options)     -> run Decision.encode options
    Right (WriteBrief options) -> run Brief.encode options

-- Read the documents, decide, write the document asked for. See
-- `Warden.Command` for what the exit status means.
run :: (Result -> ByteString) -> Options -> IO ()
run encode options = do
  documents <- readDocuments options

  case documents of
    Left problem -> do
      hPutStrLn stderr ("warden: " ++ problem)
      exitWith (ExitFailure 2)

    Right given -> do
      let result = decideDocuments given
          bytes  = encode result
      maybe (LazyBytes.putStr bytes) (`LazyBytes.writeFile` bytes) options.output
      hPutStrLn stderr ("warden: " ++ summary result)

      case result of
        Made _    -> pure ()
        NotMade _ -> exitWith (ExitFailure 1)
