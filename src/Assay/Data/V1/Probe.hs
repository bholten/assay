{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE InstanceSigs #-}

module Assay.Data.V1.Probe where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Aeson (ToJSON, FromJSON)

import GHC.Generics (Generic)
import Data.Aeson.Types

data Probe 
    = Probe 
    { id :: Text 
    , source :: Text 
    , acquisition :: Acquisition 
    , expectedCostSeconds :: Int 
    , applicability :: Applicabilty 
    , requiredForEligibility :: Bool 
    }
    deriving (Eq, Show, Generic)

snakeOpts :: Options
snakeOpts = defaultOptions { fieldLabelModifier = camelTo2 '_' }

-- TODO
instance ToJSON Probe where 
    toJSON :: Probe -> Value
    toJSON = genericToJSON snakeOpts
    
    toEncoding :: Probe -> Encoding
    toEncoding = genericToEncoding snakeOpts

instance FromJSON Probe where 
    parseJSON :: Value -> Parser Probe
    parseJSON = genericParseJSON snakeOpts

data Applicabilty 
    = NotRequired
    | RequiredMayBeInapplicable
    | RequiredMustApply
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Acquisition 
    = LocalProcess 
    { filepath :: FilePath
    , args :: [Text]
    , timeoutSeconds :: Float 
    }
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

