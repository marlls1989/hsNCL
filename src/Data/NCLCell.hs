{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

module Data.NCLCell (
  NCLCell(..),
  NCLCellsMap,
  emptyNCLCell
  ) where

import Data.Logic.Expression

import GHC.Generics
import Data.Yaml
import qualified Data.Map as Map
import qualified Data.Set as Set

type NCLCellsMap = Map.Map String NCLCell

data NCLCell = NCLCell {
  aliases :: Set.Set String,
  onExpr :: Maybe BoolExpr,
  offExpr :: Maybe BoolExpr } deriving (Generic)

emptyNCLCell = NCLCell {
  aliases = Set.empty,
  onExpr = Nothing,
  offExpr = Nothing}

instance ToJSON NCLCell
instance FromJSON NCLCell
