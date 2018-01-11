{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

module Data.NCLCell (
  NCLCell(..),
  NCLLibrary(..),
  NCLCellsMap,
  emptyNCLCell,
  emptyNCLLibrary
  ) where

import Data.Logic.Expression

import GHC.Generics
import Data.Yaml
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

type NCLCellsMap = Map String NCLCell

data NCLLibrary = NCLLibrary {
  name :: String,
  cells :: NCLCellsMap } deriving (Generic)

data NCLCell = NCLCell {
  aliases :: Set String,
  inPins :: Set String,
  outPin :: String,
  onExpr :: BoolExpr,
  offExpr :: BoolExpr } deriving (Generic)

emptyNCLCell = NCLCell {
  aliases = Set.empty,
  inPins = Set.empty,
  outPin = "",
  onExpr = T,
  offExpr = Not T }

emptyNCLLibrary = NCLLibrary {
  name = "",
  cells = Map.empty }

instance ToJSON NCLCell
instance FromJSON NCLCell

instance ToJSON NCLLibrary
instance FromJSON NCLLibrary
