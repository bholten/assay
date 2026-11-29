{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE InstanceSigs #-}

module Assay.Data.V1.Axis where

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

data Direction 
    = Maximize
    | Minimize
    deriving (Eq, Show)

data Axis 
    = Axis 
    { id :: Text 
    , probe :: Text 
    , observation :: Text 
    , direction :: Direction
    , unit :: Text 
    }
    deriving (Eq, Show)

