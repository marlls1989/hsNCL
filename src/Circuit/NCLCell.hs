{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

{-| The central data model for an NCL standard-cell library, its on-disk YAML
format, and the lowering of cells to behavioural Verilog.

An 'NCLLibrary' is a named collection of 'NCLCell's. Each 'NCLCell' describes one
/behaviour/ — its input pins, output pins, optional clock-validity pins and
latches — together with a set of 'aliases': the physical cell names (drive
strengths, layout variants) that share that behaviour. Each 'OutPin' carries two
functions: 'function', the data\/logic function, and the optional 'vfunction', the
/validity/ (completion) function that signals when the output has settled — the
distinguishing feature of NCL.

All the record types have @aeson@\/@yaml@ 'FromJSON'\/'ToJSON' instances, so __YAML
is the on-disk library format__. The 'ToJSON' side uses @stripNulls@ to omit
optional fields that are unset, keeping the serialised library terse.

On top of the data model this module provides:

  * 'cellValidCover' — the cover of input states for which the cell's outputs are
    all valid (defined), formed by ANDing each pin's on\/off\/undefined regions.
  * 'isPinNCL' \/ 'isPinNCLP' — classify a pin as belonging to a plain NCL or an
    NCL+ (NCLP) cell by comparing its validity function against its data function,
    keyed on the validity function's monotonicity.
  * a @'Verilog.ToVerilogModule' (String, NCLCell)@ instance that lowers each
    output pin to a Verilog UDP primitive (a truth table built from the three
    tri-state covers) and wraps the aliases as cell modules with a @specify@
    timing block. -}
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

-- | The cells of a library, keyed by behaviour name.
type NCLCellsMap = Map String NCLCell

#if MIN_VERSION_containers(0,5,11)
cartesianProduct = Set.cartesianProduct
#else
cartesianProduct :: (Ord a, Ord b) => Set a -> Set b -> Set (a, b)
cartesianProduct xs ys = Set.fromList $ liftA2 (,) (Set.toList xs) (Set.toList ys)
#endif

-- | A Liberate characterisation template: the slew (input transition) and load
--   (output capacitance) index axes shared by a group of cells.
data CharTemplate = CharTemplate
  { slew :: [Float], -- ^ input-slew index axis
    load :: [Float]  -- ^ output-load index axis
  }
  deriving (Generic, Eq, Ord)

-- | A physical cell variant sharing a behaviour. Names the characterisation
--   template and the (optional) extracted-parasitics and schematic models used to
--   characterise this particular layout.
data CellAlias = CellAlias
  { charTemplate :: Maybe String, -- ^ name of the 'CharTemplate' to characterise with
    pexModel :: Maybe String,     -- ^ parasitic-extracted (PEX) model name
    schModel :: Maybe String      -- ^ schematic model name
  }
  deriving (Generic, Eq, Ord)

-- | A complete cell library: a name, author list, the shared characterisation
--   templates, and the map of cell behaviours.
data NCLLibrary = NCLLibrary
  { name :: String,                              -- ^ library name (used to name emitted files)
    authors :: [String],
    charTemplates :: Maybe (Map String CharTemplate),
    cells :: NCLCellsMap
  }
  deriving (Generic, Eq, Ord)

-- | One cell /behaviour/. The 'aliases' are the physical cells that realise it.
data NCLCell = NCLCell
  { aliases :: Map String CellAlias,        -- ^ physical cell names sharing this behaviour
    stateTable :: Maybe (Map String BoolExpr), -- ^ optional sequential state table
    inPins :: Set String,                   -- ^ combinational input pins
    vclkPins :: Maybe (Set String),         -- ^ validity/clock pins (treated as clocks)
    outPins :: Map String OutPin,           -- ^ output pins, by name
    latches :: Maybe (Map String Latch)     -- ^ latch storage elements, by name
  }
  deriving (Generic, Eq, Ord)

-- | An output pin. 'function' is the data\/logic function; 'vfunction' is the
--   optional validity\/completion function indicating when the output has settled.
data OutPin = OutPin
  { function :: BoolExpr,        -- ^ data/logic function of the pin
    vfunction :: Maybe BoolExpr  -- ^ validity (completion) function, if distinct
  }
  deriving (Generic, Eq, Ord)

-- | A latch storage element. The set\/reset behaviour and the resolution of a
--   simultaneous set+clear conflict are all captured here.
data Latch = Latch
  { vclk :: Maybe BoolExpr,           -- ^ validity/enable (clock) expression
    lfunction :: Maybe BoolExpr,      -- ^ data-in expression latched while enabled
    reset :: Maybe BoolExpr,          -- ^ asynchronous clear condition
    preset :: Maybe BoolExpr,         -- ^ asynchronous preset condition
    setClearConflict1 :: Maybe Char,  -- ^ Liberty clear_preset_var1 (output on set+clear conflict)
    setClearConflict2 :: Maybe Char   -- ^ Liberty clear_preset_var2 (complementary output on conflict)
  }
  deriving (Generic, Eq, Ord)

-- | The asynchronous pins of a cell: the input variables that appear in any
--   latch's 'reset' or 'preset' condition (empty when the cell has no latches).
--   Arc generation marks transitions on these pins as @-type async@.
cellAsyncPins :: NCLCell -> VarSet
cellAsyncPins cell@NCLCell {latches = latches}
  | isNothing latches = Set.empty
  | isJust latches = Set.fromList . concatMap (\(_, l) -> (pins reset l) ++ (pins preset l)) . Map.toList $ fromJust latches
  where
    pins f l
      | isNothing (f l) = []
      | isJust (f l) = Set.elems . variables $ fromJust (f l)

-- | The cell's /validity cover/: the set of input states for which every output
--   pin is in a determined region. For each pin it forms
--   @(onCover & pin) | (offCover & !pin) | undefCover@ — relating the pin value to
--   the input region — and ANDs these across all output pins. Used to drive static
--   (hidden) arc and leakage generation.
cellValidCover :: NCLCell -> Cover
cellValidCover cell = toCover . simplify . foldr (.&.) T . fmap pinValidCover . Map.toList $ outPins cell
  where
    pinValidCover (name, pin) =
      let expr = function pin
          onExpr = (toBoolExpr . onCover expr $ inPins cell) .&. defineVar name
          offExpr = (toBoolExpr . offCover expr $ inPins cell) .&. complement (defineVar name)
          undefExpr = toBoolExpr . undefCover expr $ inPins cell
       in onExpr .|. offExpr .|. undefExpr

-- | A cell with no pins, aliases, latches or state — a starting point for
--   programmatic construction.
emptyNCLCell =
  NCLCell
    { aliases = Map.empty,
      inPins = Set.empty,
      outPins = Map.empty,
      vclkPins = Nothing,
      latches = Nothing,
      stateTable = Nothing
    }

-- | An empty, unnamed library — a starting point for programmatic construction.
emptyNCLLibrary =
  NCLLibrary
    { name = "",
      authors = [],
      cells = Map.empty,
      charTemplates = Nothing
    }

-- | The three-valued truth table of an expression over a variable set: maps each
--   input minterm to @Just True@\/@Just False@\/@Nothing@ by taking the minimised
--   on, off and undefined covers. Feeds the Verilog UDP table.
truthTable :: BoolExpr -> VarSet -> Map Minterm TriStateLogic
truthTable exp vars =
  Map.fromList $
    concat
      [ [(x, Just True) | x <- Set.toList . getMinterms $ minOnCover exp vars],
        [(x, Just False) | x <- Set.toList . getMinterms $ minOffCover exp vars],
        [(x, Nothing) | x <- Set.toList . getMinterms $ minUndefCover exp vars]
      ]

-- | Lower a single output pin to a Verilog module. A constant pin (tautology or
--   contradiction) becomes a plain module with a continuous assign; otherwise it
--   becomes a UDP @primitive@ whose @table@ is the pin's three-valued 'truthTable'
--   (@1@\/@0@\/@-@ outputs, @?@ for don't-care inputs).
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

-- | Classify a pin as NCL+ ('isPinNCLP') or plain NCL ('isPinNCL'). Both compare
--   the pin's validity function against its data function, but key on the
--   /monotonicity/ of the validity function — the two predicates use mirror-image
--   rules:
--
--     * 'isPinNCLP': if the validity fn is negative-monotone, the cell is NCL+
--       exactly when its minimal on-cover equals the data fn's on-cover; if the
--       validity fn is positive-monotone, when it equals the data fn's on-set
--       /unioned with its undefined set/.
--     * 'isPinNCL' is the same test with positive\/negative monotonicity swapped.
--
--   Returns @Nothing@ when the pin has no validity function or it is binate (so
--   the classification is undefined). The @testlib@ suite asserts these are total
--   (never crash) on real cells.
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

-- | Monotonicity of a pin: tests the validity function 'vfunction' if present,
--   otherwise the data 'function'.
isPinNegativeMonotone, isPinPositiveMonotone :: OutPin -> Bool
isPinNegativeMonotone OutPin {vfunction = (Just vfunction)} = isNegativeMonotone vfunction
isPinNegativeMonotone OutPin {vfunction = Nothing, function = function} = isNegativeMonotone function
isPinPositiveMonotone OutPin {vfunction = (Just vfunction)} = isPositiveMonotone vfunction
isPinPositiveMonotone OutPin {vfunction = Nothing, function = function} = isPositiveMonotone function

-- | Build the Verilog wrapper module for one physical alias: a @celldefine@ that
--   instantiates the per-output-pin UDPs, declares the alias's ports, and carries
--   a @specify@ block with a path delay from every input (incl. vclk) to every
--   output.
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

-- | Lower a named cell to its Verilog module list: one UDP 'outPinUDP' per output
--   pin (named @\<cell\>_\<pin\>@) followed by one 'cellAliasModule' per physical
--   alias that wires those UDPs up. This is the path exercised by the Verilog
--   golden test in @test\/Spec.hs@.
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

-- | Drop @null@-valued object members, so optional unset fields are omitted from
--   the emitted YAML\/JSON rather than serialised as @null@.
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
