{-# LANGUAGE CPP               #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

module Circuit.NCLCell
  ( NCLCell(..)
  , NCLLibrary(..)
  , CharTemplate(..)
  , CellAlias(..)
  , NCLCellsMap
  , OutPin(..)
  , emptyNCLCell
  , emptyNCLLibrary
  , cellValidCover
  , isPinNCL
  , isPinNCLP
  , isPinNegativeMonotone
  , isPinPositiveMonotone
  , isPinSequential )
where

import           Data.Logic
import qualified Language.Verilog    as Verilog

import           Control.Applicative
import           Data.List
import qualified Data.List           as List
import           Data.Map            (Map)
import qualified Data.Map            as Map
import           Data.Monoid
import           Data.Set            (Set)
import qualified Data.Set            as Set
import           Data.Text           (Text)
import qualified Data.Text           as Text
import           Data.Tuple
import           Data.Yaml
import           GHC.Generics

type NCLCellsMap = Map String NCLCell

#if MIN_VERSION_containers(0,5,11)
cartesianProduct = Set.cartesianProduct
#else
cartesianProduct :: (Ord a, Ord b) => Set a -> Set b -> Set (a, b)
cartesianProduct xs ys = Set.fromList $ liftA2 (,) (Set.toList xs) (Set.toList ys)
#endif

data CharTemplate = CharTemplate
                    { slew :: [Float]
                    , load :: [Float] } deriving (Generic, Eq, Ord)

data CellAlias = CellAlias
  { charTemplate :: Maybe String
  , pexModel     :: Maybe String
  , schModel     :: Maybe String } deriving (Generic, Eq, Ord)

data NCLLibrary = NCLLibrary {
  name          :: String,
  authors       :: [String],
  charTemplates :: Maybe (Map String CharTemplate),
  cells         :: NCLCellsMap } deriving (Generic, Eq, Ord)

data NCLCell = NCLCell
  { aliases    :: Map String CellAlias
  , stateTable :: Maybe (Map String BoolExpr)
  , inPins     :: Set String
  , outPins    :: Map String OutPin} deriving (Generic, Eq, Ord)

data OutPin = OutPin
  { function  :: BoolExpr
  , vfunction :: Maybe BoolExpr
  , vclk      :: Maybe BoolExpr} deriving (Generic, Eq, Ord)

cellValidCover :: NCLCell -> Cover
cellValidCover cell = toCover . simplify . foldr (.&.) T . fmap pinValidCover . Map.toList $ outPins cell
  where
    pinValidCover (name, pin) = let
      expr = function pin
      onExpr = (toBoolExpr . onCover expr . Set.map Text.pack $ inPins cell) .&. (defineVar $ Text.pack name)
      offExpr = (toBoolExpr . offCover expr . Set.map Text.pack $ inPins cell) .&. (complement . defineVar $ Text.pack name)
      undefExpr = toBoolExpr . undefCover expr . Set.map Text.pack $ inPins cell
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
  , Verilog.Table  . fmap tableLine . Map.toList . truthTable function $ Set.map Text.pack inPins]
  where
    inPins' = Set.elems inPins
    tableLine :: (VarMap Bool, Maybe Bool) -> Verilog.TableLine
    tableLine (stimuli, result) =
      Verilog.TableLine ((showIn . (`Map.lookup` stimuli) . Text.pack) <$> inPins') (Just '?') (showOut result)
    showOut x = case x of
      Nothing    -> '-'
      Just True  -> '1'
      Just False -> '0'
    showIn x = case x of
      Nothing    -> '?'
      Just True  -> '1'
      Just False -> '0'

isPinNCLP, isPinNCL :: OutPin -> Maybe Bool
isPinNCLP OutPin{vfunction = (Just vfunction), function = function}
  | isNegativeMonotone vfunction = return $ minOnCover vfunction inputs  == minOnCover function inputs
  | isPositiveMonotone vfunction = return $ minOnCover vfunction inputs ==
                                   minimizeCover (onCover function inputs <> undefCover function inputs)
  | otherwise = Nothing
  where
    inputs = variables vfunction
isPinNCLP _ = Nothing

isPinNCL OutPin{vfunction = (Just vfunction), function = function}
  | isPositiveMonotone vfunction = return $ minOnCover vfunction inputs  == minOnCover function inputs
  | isNegativeMonotone vfunction = return $ minOnCover vfunction inputs ==
                                   minimizeCover (onCover function inputs <> undefCover function inputs)
  | otherwise = Nothing
  where
    inputs = variables vfunction
isPinNCL _ = Nothing

isPinNegativeMonotone, isPinPositiveMonotone :: OutPin -> Bool
isPinNegativeMonotone OutPin{vfunction = (Just vfunction)} = isNegativeMonotone vfunction
isPinNegativeMonotone OutPin{vfunction = Nothing, function = function} = isNegativeMonotone function
isPinPositiveMonotone OutPin{vfunction = (Just vfunction)} = isPositiveMonotone vfunction
isPinPositiveMonotone OutPin{vfunction = Nothing, function = function} = isPositiveMonotone function

isPinSequential :: OutPin -> Bool
isPinSequential = isJust . vclk

cellAliasModule :: String -> Set String -> Set String -> [(String, String)] -> Verilog.Module
cellAliasModule name outPins inPins udps = Verilog.Cell name (outPins' ++ inPins') ([
        Verilog.Output Nothing outPins',
        Verilog.Input  Nothing inPins'] ++ specifyBlock : udpInstances udps) where
  inPins' = Set.elems inPins
  outPins' = Set.elems outPins
  udpInstances :: [(String, String)] -> [Verilog.ModuleItem]
  udpInstances = map
    (\x -> Verilog.Instance (fst x) [] ("u_" ++ fst x)
           [ (Nothing, Just $ Verilog.Ident n) | n <- snd x : inPins'])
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
      outPinsUDPs = map
        (\x -> outPinUDP (name ++ '_':x) x inPins (function (outPins Map.! x)))

      cellAliasModules :: [String] -> [Verilog.Module]
      cellAliasModules = map
        (\x -> cellAliasModule x outPins' inPins [(name ++ '_':p, p) | p <- Map.keys outPins])

stripNulls = filter (\(_,v) -> v /= Null)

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


