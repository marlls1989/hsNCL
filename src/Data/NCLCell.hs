{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

module Data.NCLCell (
  NCLCell(..),
  NCLLibrary(..),
  CharTemplate(..),
  CellAlias(..),
  NCLCellsMap,
  emptyNCLCell,
  emptyNCLLibrary
  ) where

import Data.Logic.Expression
import Data.Logic.Cover
import qualified Language.Verilog as Verilog

import GHC.Generics
import Data.Yaml
import Data.Tuple
import qualified Data.List as List
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

type NCLCellsMap = Map String NCLCell

data CharTemplate = CharTemplate {
  slew :: [Float],
  load :: [Float] } deriving (Generic)

data CellAlias = CellAlias {
  charTemplate :: Maybe String,
  pexModel :: Maybe String} deriving (Generic)

data NCLLibrary = NCLLibrary {
  name :: String,
  authors :: [String],
  charTemplates :: Map String CharTemplate,
  cells :: NCLCellsMap } deriving (Generic)

data NCLCell = NCLCell {
  aliases :: Map String CellAlias,
  inPins :: Set String,
  outPins :: Map String BoolExpr} deriving (Generic)

emptyNCLCell = NCLCell {
  aliases = Map.empty,
  inPins = Set.empty,
  outPins = Map.empty}

emptyNCLLibrary = NCLLibrary {
  name = "",
  authors = [],
  cells = Map.empty,
  charTemplates = Map.empty}

undefCover :: BoolExpr -> VarSet -> Cover
undefCover exp vars = toCover $ complement (onExpr .|. offExpr) where
  onExpr, offExpr :: BoolExpr
  onExpr = fromCover $ onCover exp vars
  offExpr = fromCover $ offCover exp vars

truthTable :: BoolExpr -> VarSet -> [(VarMap Bool, Maybe Bool)]
truthTable exp vars = List.sort $ concat
  [ [(x, Just True)  | x <- Set.toList . getMinterms . minimizeCover $ onCover    exp vars]
  , [(x, Just False) | x <- Set.toList . getMinterms . minimizeCover $ offCover   exp vars]
  , [(x, Nothing)    | x <- Set.toList . getMinterms . minimizeCover $ undefCover exp vars]]

outPinUDP :: String -> String -> Set String -> BoolExpr -> Verilog.Module
outPinUDP name outPin inPins function = Verilog.Primitive name (outPin : inPins')
  [ Verilog.Output Nothing [outPin]
  , Verilog.Input  Nothing inPins'
  , Verilog.Reg    Nothing [(outPin, Nothing)]
  , Verilog.Table  $ tableLine <$> truthTable function inPins]
  where
    inPins' = Set.elems inPins
    tableLine :: (VarMap Bool, Maybe Bool) -> Verilog.TableLine
    tableLine (stimuli, result) =
      Verilog.TableLine ((showIn . (\x -> Map.lookup x stimuli)) <$> inPins') (Just '?') (showOut result)
    showOut x = case x of
      Nothing -> '-'
      Just True -> '1'
      Just False -> '0'
    showIn x = case x of
      Nothing -> '?'
      Just True -> '1'
      Just False -> '0'


cellAliasModule :: String -> Set String -> Set String -> [String] -> Verilog.Module
cellAliasModule name outPins inPins udps = Verilog.Cell name (outPins' ++ inPins') ([
        Verilog.Output Nothing outPins',
        Verilog.Input  Nothing inPins'] ++ specifyBlock : udpInstances udps) where
  inPins' = Set.elems inPins
  outPins' = Set.elems outPins
  udpInstances [] = []
  udpInstances (x:xs) = Verilog.Instance x [] ("u_" ++ x) [ (n, Just $ Verilog.Ident n) | n <- outPins' ++ inPins'] : udpInstances xs
  specifyBlock = Verilog.Specify [(Verilog.PathDelay x y 0.1 0.1) | (x,y) <- Set.toList $ Set.cartesianProduct inPins outPins]

instance Verilog.ToVerilogModule (String, NCLCell) where
  toVerilogModuleList
    (name,
      NCLCell{aliases=aliases,
              inPins=inPins,
              outPins=outPins}) = (outPinsUDPs $ Map.keys outPins) ++ (cellAliasModules $ Map.keys aliases)
    where
      outPins' = Map.keysSet outPins

      outPinsUDPs :: [String] -> [Verilog.Module]
      outPinsUDPs [] = []
      outPinsUDPs (x:xs) =
        outPinUDP (name ++ '_':x) x (Set.union (Set.delete x outPins') inPins) (outPins Map.! x)
        : outPinsUDPs xs

      cellAliasModules :: [String] -> [Verilog.Module]
      cellAliasModules [] = []
      cellAliasModules (x:xs) =
        cellAliasModule x outPins' inPins [name ++ '_':p | p <- Map.keys outPins]
        : cellAliasModules xs

instance ToJSON CellAlias
instance FromJSON CellAlias

instance ToJSON NCLCell
instance FromJSON NCLCell

instance ToJSON CharTemplate
instance FromJSON CharTemplate

instance ToJSON NCLLibrary
instance FromJSON NCLLibrary
