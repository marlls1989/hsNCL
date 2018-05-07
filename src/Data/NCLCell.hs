{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE CPP #-}

module Data.NCLCell (
  NCLCell(..),
  NCLLibrary(..),
  CharTemplate(..),
  CellAlias(..),
  NCLCellsMap,
  OutPin(..),
  emptyNCLCell,
  emptyNCLLibrary,
  cellValidCover
  ) where

import Data.Logic
import qualified Language.Verilog as Verilog

import GHC.Generics
import Control.Applicative
import Data.Yaml
import Data.Tuple
import Data.List
import qualified Data.List as List
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

type NCLCellsMap = Map String NCLCell

#if MIN_VERSION_containers(0,5,11)
cartesianProduct = Set.cartesianProduct
#else
cartesianProduct :: (Ord a, Ord b) => Set a -> Set b -> Set (a, b)
cartesianProduct xs ys = Set.fromList $ liftA2 (,) (Set.toList xs) (Set.toList ys)
#endif

data CharTemplate = CharTemplate
                    { slew :: [Float]
                    , load :: [Float] } deriving (Generic)

data CellAlias = CellAlias
  { charTemplate :: Maybe String
  , pexModel :: Maybe String
  , schModel :: Maybe String } deriving (Generic)

data NCLLibrary = NCLLibrary {
  name :: String,
  authors :: [String],
  charTemplates :: Maybe (Map String CharTemplate),
  cells :: NCLCellsMap } deriving (Generic)

data NCLCell = NCLCell
  { aliases :: Map String CellAlias
  , stateTable :: Maybe (Map String BoolExpr)
  , inPins :: Set String
  , outPins :: Map String OutPin} deriving (Generic)

data OutPin = OutPin
  { function :: BoolExpr
  , vfunction :: Maybe BoolExpr
  , vclk :: Maybe BoolExpr} deriving (Generic)

-- TODO: Need rewrite
cellValidCover :: NCLCell -> Cover
cellValidCover cell = toCover . simplify . foldr (.&.) T . fmap pinValidCover . Map.toList $ outPins cell
  where
    pinValidCover (name, pin) = let
      expr = function pin
      onExpr = (toBoolExpr . onCover expr $ inPins cell) .&. defineVar name
      offExpr = (toBoolExpr . offCover expr $ inPins cell) .&. complement (defineVar name)
      undefExpr = toBoolExpr . undefCover expr $ inPins cell
      in onExpr .|. offExpr .|. undefExpr


emptyNCLCell = NCLCell
  { aliases = Map.empty
  , inPins = Set.empty
  , outPins = Map.empty
  , stateTable = Nothing }

emptyNCLLibrary = NCLLibrary {
  name = "",
  authors = [],
  cells = Map.empty,
  charTemplates = Nothing}

truthTable :: BoolExpr -> VarSet -> Map Minterm TriStateLogic
truthTable exp vars = Map.fromList $ concat
  [ [(x, Just True)  | x <- Set.toList . getMinterms $ minOnCover    exp vars]
  , [(x, Just False) | x <- Set.toList . getMinterms $ minOffCover   exp vars]
  , [(x, Nothing)    | x <- Set.toList . getMinterms $ minUndefCover exp vars]]

outPinUDP :: String -> String -> Set String -> BoolExpr -> Verilog.Module
outPinUDP name outPin inPins function = Verilog.Primitive name (outPin : inPins')
  [ Verilog.Output Nothing [outPin]
  , Verilog.Input  Nothing inPins'
  , Verilog.Reg    Nothing [(outPin, Nothing)]
  , Verilog.Table  . fmap tableLine . Map.toList $ truthTable function inPins]
  where
    inPins' = Set.elems inPins
    tableLine :: (VarMap Bool, Maybe Bool) -> Verilog.TableLine
    tableLine (stimuli, result) =
      Verilog.TableLine ((showIn . (`Map.lookup` stimuli)) <$> inPins') (Just '?') (showOut result)
    showOut x = case x of
      Nothing -> '-'
      Just True -> '1'
      Just False -> '0'
    showIn x = case x of
      Nothing -> '?'
      Just True -> '1'
      Just False -> '0'


cellAliasModule :: String -> Set String -> Set String -> [(String, String)] -> Verilog.Module
cellAliasModule name outPins inPins udps = Verilog.Cell name (outPins' ++ inPins') ([
        Verilog.Output Nothing outPins',
        Verilog.Input  Nothing inPins'] ++ specifyBlock : udpInstances udps) where
  inPins' = Set.elems inPins
  outPins' = Set.elems outPins
  udpInstances :: [(String, String)] -> [Verilog.ModuleItem]
  udpInstances [] = []
  udpInstances (x:xs) = Verilog.Instance (fst x) [] ("u_" ++ fst x) [ (Nothing, Just $ Verilog.Ident n) | n <- snd x : inPins'] : udpInstances xs
  specifyBlock = Verilog.Specify [Verilog.PathDelay x y 0.1 0.1 | (x,y) <- Set.toList $ cartesianProduct inPins outPins]

instance Verilog.ToVerilogModule (String, NCLCell) where
  toVerilogModuleList
    (name,
      NCLCell{aliases=aliases,
              inPins=inPins,
              outPins=outPins}) = outPinsUDPs (Map.keys outPins) ++ cellAliasModules (Map.keys aliases)
    where
      outPins' = Map.keysSet outPins

      outPinsUDPs :: [String] -> [Verilog.Module]
      outPinsUDPs [] = []
      outPinsUDPs (x:xs) =
        outPinUDP (name ++ '_':x) x inPins (function (outPins Map.! x))
        : outPinsUDPs xs

      cellAliasModules :: [String] -> [Verilog.Module]
      cellAliasModules [] = []
      cellAliasModules (x:xs) =
        cellAliasModule x outPins' inPins [(name ++ '_':p, p) | p <- Map.keys outPins]
        : cellAliasModules xs

stripNulls xs = filter (\(_,v) -> v /= Null) xs

instance FromJSON CellAlias
instance ToJSON CellAlias where
  toJSON x = object $ stripNulls
             [ "charTemplate" .= charTemplate x
             , "pexModel" .= pexModel x
             , "schModel" .= schModel x ]

instance FromJSON NCLCell
instance ToJSON NCLCell


instance ToJSON CharTemplate
instance FromJSON CharTemplate

instance FromJSON NCLLibrary
instance ToJSON NCLLibrary where
  toJSON x = object $ stripNulls
             [ "name" .= name x
             , "authors" .= authors x
             , "charTemplates" .= charTemplates x
             , "cells" .= cells x]

instance FromJSON OutPin
instance ToJSON OutPin where
  toJSON x = object $ stripNulls
             [ "function" .= function x
             , "vfunction" .= vfunction x]

