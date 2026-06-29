{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

module Circuit.NCLCell
  ( NCLCell (..),
    NCLLibrary (..),
    CharTemplate (..),
    CellAlias (..),
    NCLCellsMap,
    OutPin (..),
    Latch (..),
    emptyNCLCell,
    emptyNCLLibrary,
    cellValidCover,
    isPinNCL,
    isPinNCLP,
    isPinNegativeMonotone,
    isPinPositiveMonotone,
    cellAsyncPins,
  )
where

import Control.Applicative
import Data.List
import qualified Data.List as List
import Data.Logic
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Monoid
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Tuple
import Data.Yaml
import GHC.Generics
import qualified Language.Verilog as Verilog

type NCLCellsMap = Map String NCLCell

#if MIN_VERSION_containers(0,5,11)
cartesianProduct = Set.cartesianProduct
#else
cartesianProduct :: (Ord a, Ord b) => Set a -> Set b -> Set (a, b)
cartesianProduct xs ys = Set.fromList $ liftA2 (,) (Set.toList xs) (Set.toList ys)
#endif

data CharTemplate = CharTemplate
  { slew :: [Float],
    load :: [Float]
  }
  deriving (Generic, Eq, Ord)

data CellAlias = CellAlias
  { charTemplate :: Maybe String,
    pexModel :: Maybe String,
    schModel :: Maybe String
  }
  deriving (Generic, Eq, Ord)

data NCLLibrary = NCLLibrary
  { name :: String,
    authors :: [String],
    charTemplates :: Maybe (Map String CharTemplate),
    cells :: NCLCellsMap
  }
  deriving (Generic, Eq, Ord)

data NCLCell = NCLCell
  { aliases :: Map String CellAlias,
    stateTable :: Maybe (Map String BoolExpr),
    inPins :: Set String,
    vclkPins :: Maybe (Set String),
    outPins :: Map String OutPin,
    latches :: Maybe (Map String Latch)
  }
  deriving (Generic, Eq, Ord)

data OutPin = OutPin
  { function :: BoolExpr,
    vfunction :: Maybe BoolExpr
  }
  deriving (Generic, Eq, Ord)

data Latch = Latch
  { vclk :: Maybe BoolExpr,
    lfunction :: Maybe BoolExpr,
    reset :: Maybe BoolExpr,
    preset :: Maybe BoolExpr,
    setClearConflict1 :: Maybe Char,
    setClearConflict2 :: Maybe Char
  }
  deriving (Generic, Eq, Ord)

cellAsyncPins :: NCLCell -> VarSet
cellAsyncPins cell@NCLCell {latches = latches}
  | isNothing latches = Set.empty
  | isJust latches = Set.fromList . concatMap (\(_, l) -> (pins reset l) ++ (pins preset l)) . Map.toList $ fromJust latches
  where
    pins f l
      | isNothing (f l) = []
      | isJust (f l) = Set.elems . variables $ fromJust (f l)

cellValidCover :: NCLCell -> Cover
cellValidCover cell = toCover . simplify . foldr (.&.) T . fmap pinValidCover . Map.toList $ outPins cell
  where
    pinValidCover (name, pin) =
      let expr = function pin
          onExpr = (toBoolExpr . onCover expr $ inPins cell) .&. defineVar name
          offExpr = (toBoolExpr . offCover expr $ inPins cell) .&. complement (defineVar name)
          undefExpr = toBoolExpr . undefCover expr $ inPins cell
       in onExpr .|. offExpr .|. undefExpr

emptyNCLCell =
  NCLCell
    { aliases = Map.empty,
      inPins = Set.empty,
      outPins = Map.empty,
      vclkPins = Nothing,
      latches = Nothing,
      stateTable = Nothing
    }

emptyNCLLibrary =
  NCLLibrary
    { name = "",
      authors = [],
      cells = Map.empty,
      charTemplates = Nothing
    }

truthTable :: BoolExpr -> VarSet -> Map Minterm TriStateLogic
truthTable exp vars =
  Map.fromList $
    concat
      [ [(x, Just True) | x <- Set.toList . getMinterms $ minOnCover exp vars],
        [(x, Just False) | x <- Set.toList . getMinterms $ minOffCover exp vars],
        [(x, Nothing) | x <- Set.toList . getMinterms $ minUndefCover exp vars]
      ]

outPinUDP :: String -> String -> Set String -> BoolExpr -> Verilog.Module
outPinUDP name outPin inPins function =
  moduleType name (outPin : inPins') $
    [Verilog.Output Nothing [outPin]]
      ++ (if Set.null inPins then [] else [Verilog.Input Nothing inPins'])
      ++ body
  where
    isTautology' = fromMaybe False $ isTautology function
    isContradiction' = fromMaybe False $ isContradiction function
    body
      | isTautology' = [Verilog.Assign (Verilog.LHS outPin) (Verilog.ConstBool True)]
      | isContradiction' = [Verilog.Assign (Verilog.LHS outPin) (Verilog.ConstBool False)]
      | otherwise =
          [ Verilog.Reg Nothing [(outPin, Nothing)],
            Verilog.Table . fmap tableLine . Map.toList $ truthTable function inPins
          ]
    moduleType
      | isTautology' || isContradiction' = Verilog.Module
      | otherwise = Verilog.Primitive
    inPins' = Set.elems inPins
    tableLine :: (VarMap Bool, Maybe Bool) -> Verilog.TableLine
    tableLine (stimuli, result) =
      Verilog.TableLine (showIn . (`Map.lookup` stimuli) <$> inPins') (Just '?') (showOut result)
    showOut x = case x of
      Nothing -> '-'
      Just True -> '1'
      Just False -> '0'
    showIn x = case x of
      Nothing -> '?'
      Just True -> '1'
      Just False -> '0'

isPinNCLP, isPinNCL :: OutPin -> Maybe Bool
isPinNCLP OutPin {vfunction = (Just vfunction), function = function}
  | isNegativeMonotone vfunction = return $ minOnCover vfunction inputs == minOnCover function inputs
  | isPositiveMonotone vfunction =
      return $
        minOnCover vfunction inputs
          == minimizeCover (onCover function inputs <> undefCover function inputs)
  | otherwise = Nothing
  where
    inputs = variables vfunction
isPinNCLP _ = Nothing
isPinNCL OutPin {vfunction = (Just vfunction), function = function}
  | isPositiveMonotone vfunction = return $ minOnCover vfunction inputs == minOnCover function inputs
  | isNegativeMonotone vfunction =
      return $
        minOnCover vfunction inputs
          == minimizeCover (onCover function inputs <> undefCover function inputs)
  | otherwise = Nothing
  where
    inputs = variables vfunction
isPinNCL _ = Nothing

isPinNegativeMonotone, isPinPositiveMonotone :: OutPin -> Bool
isPinNegativeMonotone OutPin {vfunction = (Just vfunction)} = isNegativeMonotone vfunction
isPinNegativeMonotone OutPin {vfunction = Nothing, function = function} = isNegativeMonotone function
isPinPositiveMonotone OutPin {vfunction = (Just vfunction)} = isPositiveMonotone vfunction
isPinPositiveMonotone OutPin {vfunction = Nothing, function = function} = isPositiveMonotone function

cellAliasModule :: String -> Set String -> Set String -> Set String -> [(String, String)] -> Verilog.Module
cellAliasModule name outPins inPins vclkPins udps =
  Verilog.Cell
    name
    (outPins' ++ allInPins')
    ( [Verilog.Output Nothing outPins']
        ++ (if Set.null allInPins then [] else [Verilog.Input Nothing allInPins'])
        ++ specifyBlock
        : udpInstances udps
    )
  where
    allInPins = Set.union inPins vclkPins
    allPins = Set.union inPins outPins
    otherPins x = Set.elems $ Set.delete x allPins
    allInPins' = Set.elems allInPins
    outPins' = Set.elems outPins
    udpInstances :: [(String, String)] -> [Verilog.ModuleItem]
    udpInstances =
      map
        ( \(x, y) ->
            Verilog.Instance
              x
              []
              ("u_" ++ x)
              [(Nothing, Just $ Verilog.Ident n) | n <- y : (otherPins y)]
        )
    specifyBlock = Verilog.Specify [Verilog.PathDelay x y 0.1 0.1 | (x, y) <- Set.toList $ cartesianProduct allInPins outPins]

instance Verilog.ToVerilogModule (String, NCLCell) where
  toVerilogModuleList
    ( name,
      NCLCell
        { aliases = aliases,
          inPins = inPins,
          outPins = outPins,
          vclkPins = vclkPins
        }
      ) = outPinsUDPs (Map.keys outPins) ++ cellAliasModules (Map.keys aliases)
      where
        outPins' = Map.keysSet outPins
        vclkPins' = fromMaybe Set.empty vclkPins
        pins' = Set.union inPins outPins'

        outPinsUDPs :: [String] -> [Verilog.Module]
        outPinsUDPs =
          map
            (\x -> outPinUDP (name ++ '_' : x) x (Set.delete x pins') (function (outPins Map.! x)))

        cellAliasModules :: [String] -> [Verilog.Module]
        cellAliasModules =
          map
            (\x -> cellAliasModule x outPins' inPins vclkPins' [(name ++ '_' : p, p) | p <- Map.keys outPins])

stripNulls = filter (\(_, v) -> v /= Null)

instance FromJSON CellAlias

instance ToJSON CellAlias where
  toJSON x =
    object $
      stripNulls
        [ "charTemplate" .= charTemplate x,
          "pexModel" .= pexModel x,
          "schModel" .= schModel x
        ]

instance FromJSON NCLCell

instance ToJSON NCLCell

instance ToJSON CharTemplate

instance FromJSON CharTemplate

instance FromJSON Latch

instance ToJSON Latch where
  toJSON x =
    object $
      stripNulls
        [ "vclk" .= vclk x,
          "lfunction" .= lfunction x,
          "reset" .= reset x,
          "preset" .= preset x,
          "setClearConflict1" .= setClearConflict1 x,
          "setClearConflict2" .= setClearConflict2 x
        ]

instance FromJSON NCLLibrary

instance ToJSON NCLLibrary where
  toJSON x =
    object $
      stripNulls
        [ "name" .= name x,
          "authors" .= authors x,
          "charTemplates" .= charTemplates x,
          "cells" .= cells x
        ]

instance FromJSON OutPin

instance ToJSON OutPin where
  toJSON x =
    object $
      stripNulls
        [ "function" .= function x,
          "vfunction" .= vfunction x
        ]
