{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Main (main) where

import qualified Data.ByteString.Lazy as LazyBytes
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hPutStr, hPutStrLn, stderr)

import Assaybot.Command
import qualified Assaybot.Data.V1.Signal as Signal
import Assaybot.Signal (Result(..), signalDocuments)

main :: IO ()
main = do
  arguments <- getArgs

  case parseArguments arguments of
    Left problem -> do
      hPutStrLn stderr ("assaybot: " ++ problem)
      hPutStr stderr usage
      exitWith (ExitFailure 2)

    Right Help                 -> putStr usage
    Right Version              -> putStr versionText
    Right (GiveSignal options) -> run options

-- Read the documents, give the signal, write it. See
-- `Assaybot.Command` for what the exit status means.
run :: Options -> IO ()
run options = do
  documents <- readDocuments options

  case documents of
    Left problem -> do
      hPutStrLn stderr ("assaybot: " ++ problem)
      exitWith (ExitFailure 2)

    Right given -> do
      let result = signalDocuments given
          bytes  = Signal.encode result
      maybe (LazyBytes.putStr bytes) (`LazyBytes.writeFile` bytes) options.output
      hPutStrLn stderr ("assaybot: " ++ summary result)

      case result of
        Given _    -> pure ()
        NotGiven _ -> exitWith (ExitFailure 1)
