{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE InstanceSigs #-}

module Assay.Data.V1.Rule where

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

data Role 
    = Terminal
    | Advisory 
    deriving (Eq, Show)

data DeterminateClaim
  = ClaimSatisfied
  | ClaimViolated
  deriving (Eq, Show)

data Observation
  = Numeric Float
  | Textual Text
  | Boolean Bool
  deriving (Eq, Show)

data Comparison
  = LessThan
  | LessOrEqual
  | GreaterThan
  | GreaterOrEqual
  | EqualTo
  | NotEqualTo
  deriving (Eq, Show)

data Condition
  = ClaimIs DeterminateClaim
  | ObservationIs Text Comparison Observation
  deriving (Eq, Show)

data Rule 
    = Rule 
    { id :: Text 
    , role :: Role 
    , probe :: Text 
    , condition :: Condition
    } 
    deriving (Eq, Show)