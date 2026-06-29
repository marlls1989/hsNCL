{-# LANGUAGE FlexibleContexts #-}
{-| @genLiberateTemplate@ — emit a complete Cadence Liberate characterisation flow
from a YAML cell library.

Usage: @genLiberateTemplate lib.yaml@. Reads the library, then writes four files
named after the library:

  * @\<name\>.template.lib@   — Liberty template (cells, pins, functions, latches)
  * @\<name\>_cells.tcl@      — Liberate @define_template@\/@define_cell@ definitions
  * @\<name\>_arcs.tcl@       — Liberate @define_arc@ transition\/static\/leakage arcs
  * @\<name\>.template.v@     — behavioural Verilog (UDP primitives + alias modules)

NOTE: the transition-arc generation helpers below
(@genVector@, @genTransitionArcs@, @genRiseTransition@, @genFallTransition@, the
@genPrevector@\/@genOffPrevector@\/@genOnPrevector@ family) are __duplicated__ in
@app\/genGEXTArcs.hs@, which emits the same arcs in a different output format. The two
copies have diverged slightly in formatting; a change to the arc logic must usually
be made in __both__ files. Do not deduplicate without consolidating both consumers. -}
import System.IO
import System.Environment

import Data.List

import Circuit.NCLCell
import Data.Logic

import Language.Liberty (Liberty)
import qualified Language.Liberty as Liberty

import Language.Verilog

import Data.Yaml
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map

main = do
  [inF] <- getArgs
  yaml <- decodeFileEither inF
  case yaml of
    Left err ->
      errorWithoutStackTrace $ prettyPrintParseException err
    Right lib -> do
      writeFile (name lib ++ ".template.lib") $ genLibertyTemplate lib
      writeFile (name lib ++ "_cells.tcl") $ genCellsTemplate lib
      writeFile (name lib ++ "_arcs.tcl") $ genArcsTemplate lib
      writeFile (name lib ++ ".template.v") $ generateLibVerilog lib


header :: String -> [String] -> String
header name authors =
  "///////////////////////////////////////////////////////////////////////////////\n\
  \//    ___     ____   ____   ______        _____\n\
  \//   / _ \\   /  __\\ /  __\\ /  ___/_ __   /  _  \\\n\
  \//  / /_\\ \\  \\  \\  /  /   /  /_  / '_ \\ /  / / /\n\
  \// /   _   \\__\\  \\|  /___/  /__ / / / //  /_/ /\n\
  \// \\__/ \\__/\\____/|_____/_____//_/ /_//______/\n\
  \///////////////////////////////////////////////////////////////////////////////\n\
  \///////////////////////////////////////////////////////////////////////////////\n\
  \// Asynchronous Standard Cells Enabling n-Designs\n\
  \// Library name: " ++ name ++"\n\
  \// Behavioral module definitions generated using genLiberateTemplate\n\
  \// Authors:\n" ++ unlines (("// " ++) <$> authors) ++
  "///////////////////////////////////////////////////////////////////////////////\n\
  \///////////////////////////////////////////////////////////////////////////////\n\
  \\n`timescale 1ns/10ps\n\n"

generateLibVerilog :: NCLLibrary -> String
generateLibVerilog NCLLibrary {cells=cells,authors=authors,name=name} = header name authors ++
  unlines (show <$> concat (toVerilogModuleList <$> Map.toList cells))

genLibertyTemplate :: NCLLibrary -> String
genLibertyTemplate lib = show . Liberty.Group "library" [Liberty.StrVal $ name lib] .
                         concatMap genLibertyCell . Map.toList $ cells lib

genLibertyCell :: (String, NCLCell) -> [Liberty]
genLibertyCell (_, cell) = map (\name -> Liberty.Group "cell" [Liberty.StrVal name] $
                                         (genLibertyOutPin (inPins cell) <$> Map.toList (outPins cell)) ++
                                         (genLibertyInPin <$> Set.elems (inPins cell)) ++
                                         (if isJust (vclkPins cell) then
                                             genLibertyVClkPin <$> Set.elems (fromJust $ vclkPins cell) else []) ++
                                         (if isJust (latches cell) then
                                             genLibertyLatch <$> Map.toList (fromJust $ latches cell) else [])
                               ) . Map.keys $ aliases cell

genLibertyOutPin :: VarSet -> (String, OutPin) -> Liberty
genLibertyOutPin inpins (name, pin) = let
  expr
    | isJust (vfunction pin) = fromJust $ vfunction pin
    | otherwise = toBoolExpr $ minOnCover (function pin) inpins
  in
    Liberty.Group "pin" [Liberty.StrVal name]
    [Liberty.Atrib "direction" $ Liberty.StrVal "output",
      Liberty.Atrib "function" . Liberty.StrVal $ "\""++
      (show expr) ++"\""]

genLibertyInPin :: String -> Liberty
genLibertyInPin name = Liberty.Group "pin" [Liberty.StrVal name]
                       [Liberty.Atrib "direction" $ Liberty.StrVal "input"]

genLibertyVClkPin :: String -> Liberty
genLibertyVClkPin name = Liberty.Group "pin" [Liberty.StrVal name]
                         [Liberty.Atrib "direction" $ Liberty.StrVal "input",
                           Liberty.Atrib "clock" $ Liberty.StrVal "true"]

emcompass :: a -> [a] -> [a]
emcompass a x = a : x ++ [a]

genLibertyLatch :: (String, Latch) -> Liberty
genLibertyLatch (name, val) = Liberty.Group "latch" [Liberty.StrVal name, Liberty.StrVal (name ++ "N")] $
                              (if isJust (vclk val) then [Liberty.Atrib "enable" . Liberty.StrVal . emcompass '"' . show . toBoolExpr . minimizeCover . fromJust $ vclk val] else []) ++
                              (if isJust (lfunction val) then [Liberty.Atrib "data_in" . Liberty.StrVal . emcompass '"' . show . toBoolExpr . minimizeCover . fromJust $ lfunction val] else []) ++
                              (if isJust (reset val) then [Liberty.Atrib "clear" . Liberty.StrVal . emcompass '"' . show . toBoolExpr . minimizeCover . fromJust $ reset val] else []) ++
                              (if isJust (preset val) then [Liberty.Atrib "preset" . Liberty.StrVal . emcompass '"' . show . toBoolExpr . minimizeCover . fromJust $ preset val] else []) ++
                              (if isJust (setClearConflict1 val) then [Liberty.Atrib "clear_preset_var1" . Liberty.StrVal . return . fromJust $ setClearConflict1 val] else []) ++
                              (if isJust (setClearConflict2 val) then [Liberty.Atrib "clear_preset_var2" . Liberty.StrVal . return . fromJust $ setClearConflict2 val] else [])

genCellsTemplate :: NCLLibrary -> String
genCellsTemplate NCLLibrary{cells=cells, charTemplates=charTemplates}
  | isJust charTemplates =
    unlines $ (genCharTemplate <$> Map.toList (fromJust charTemplates)) ++
    concatMap genCellDefinition (Map.elems cells)
  | otherwise = ""

genArcsTemplate :: NCLLibrary -> String
genArcsTemplate = unlines . concatMap genCellArcs . Map.elems . cells

genCharTemplate :: (String, CharTemplate) -> String
genCharTemplate (name, CharTemplate{slew=slew, load=load}) =
  "define_template -type delay \\\n" ++
  "\t-index_1 {" ++ unwords (show <$> slew) ++ "} \\\n" ++
  "\t-index_2 {" ++ unwords (show <$> load) ++ "} \\\n" ++
  "\tdelay_template_" ++ name
  ++ "\n\n" ++
  "define_template -type power \\\n" ++
  "\t-index_1 {" ++ unwords (show <$> slew) ++ "} \\\n" ++
  "\t-index_2 {" ++ unwords (show <$> load) ++ "} \\\n" ++
  "\tpower_template_" ++ name ++
  "\n\n" ++
  "define_template -type constraint \\\n" ++
  "\t-index_1 {" ++ unwords (show <$> slew) ++ "} \\\n" ++
  "\t-index_2 {" ++ unwords (show <$> slew) ++ "} \\\n" ++
  "\tconstraint_template_" ++ name ++ "\n"

genCellArcs :: NCLCell -> [String]
genCellArcs cell = genTransitionArcs cell ++
                   genStaticArcs cell ++
                   genLeakage cell

genCellDefinition :: NCLCell -> [String]
genCellDefinition cell@NCLCell{aliases=aliases, inPins=inPins, outPins=outPins, latches=latches} =
  genCellAlias inPins outPins latches <$> Map.toList aliases

genCellAlias :: Set String -> Map String OutPin -> Maybe (Map String Latch) -> (String, CellAlias)
             -> String
genCellAlias inPins outPins latches (name, CellAlias{charTemplate=(Just charTemplate)}) = let
  apins = case latches of
    Just m -> intersect (Set.elems inPins) . sort . nub . concatMap (\(_, l) -> (maybe [] (Set.elems . variables) $ preset l) ++
                                                                                (maybe [] (Set.elems . variables) $ reset l)) $ Map.toList m
    Nothing -> []
  pins = unwords $ Set.elems inPins ++ Map.keys outPins
  inPins' = Set.elems inPins \\ apins
  outPins' = unwords $ Map.keys outPins
  in "define_cell \\\n" ++
      (if null inPins' then [] else "\t-input {" ++ unwords inPins' ++ "} \\\n") ++
      "\t-output {" ++ outPins' ++ "} \\\n" ++
--    "\t-user_arcs_only \\\n" ++
      (case apins of
        [] -> ""
        xs -> "\t-async {" ++ (unwords xs) ++ "} \\\n") ++
      "\t-pinlist {" ++ pins ++ "} \\\n" ++
      "\t-delay delay_template_" ++ charTemplate ++ " \\\n" ++
      "\t-power power_template_" ++ charTemplate ++ " \\\n" ++
      "\t-constrain constraint_template_" ++ charTemplate ++ " \\\n" ++
      "\t" ++ name ++ "\n"

genVector :: [String] -> [String] -> Minterm -> String
genVector vars related minterm =  unwords $ showArcVar <$> vars where
  showArcVar v = case Map.lookup v minterm of
    Nothing -> "X"
    Just True -> if v `elem` related then "R" else "1"
    Just False -> if v `elem` related then "F" else "0"

genLeakage :: NCLCell -> [String]
genLeakage cell =
  ["define_leakage \\\n" ++
   "\t-when \"" ++ staticWhen m ++ "\" \\\n" ++
   "\t{ " ++ intercalate " \\\n\t  " cellsNames ++ " }\n"
  | m <- cover]
  where
    cellsNames = Map.keys $ aliases cell
    cover = Set.elems . getMinterms . maximizeCover $ cellValidCover cell
    staticWhen m = let
      vars = Map.keysSet m
      in show $ toBoolExpr m

genTransitionArcs :: NCLCell -> [String]
genTransitionArcs c = concatMap (genTransitionArcs' c) outPins' where
  outPins' = Map.keys $ outPins c

genTransitionArcs' :: NCLCell -> String -> [String]
genTransitionArcs' c outPin = concatMap (genRiseTransition c rise outPin) inPins' ++
                              concatMap (genFallTransition c fall outPin) inPins'
  where
    inPins' = Set.elems $ inPins c
    expr = function $ outPins c Map.! outPin
    onCover' = maximizeCover . onCover expr $ inPins c
    offCover' = maximizeCover . offCover expr $ inPins c
    undefCover' = maximizeCover . undefCover expr $ inPins c
    rise = filter (\(a, _, _) -> Map.size a == 1) $
           coverDistances (mergeCovers undefCover' offCover') onCover'
    fall = filter (\(a, _, _) -> Map.size a == 1) $
           coverDistances (mergeCovers undefCover' onCover') offCover'

genPrevector :: [String] -> [Minterm] -> String
genPrevector vars = unwords . map prevector where
  prevector :: Minterm -> String
  prevector m = let
    show' b = if m Map.! b then '1' else '0'
    in map show' vars

genOffPrevector :: NCLCell -> BoolExpr -> Minterm -> String
genOffPrevector cell expr target = genPrevector inPins' path where
  inPins' = Set.elems $ inPins cell
  offCover' = offCover expr $ inPins cell
  undefCover' = undefCover expr $ inPins cell
  path = coverTransitionsPath offCover' undefCover' target

genOnPrevector :: NCLCell -> BoolExpr -> Minterm -> String
genOnPrevector cell expr target = genPrevector inPins' path where
  inPins' = Set.elems $ inPins cell
  onCover' = onCover expr $ inPins cell
  undefCover' = undefCover expr $ inPins cell
  path = coverTransitionsPath onCover' undefCover' target

genStaticPrevector :: NCLCell -> Minterm -> String
genStaticPrevector cell target = genPrevector (Set.elems inPins') path where
  inPins' = inPins cell
  outPins' = outPins cell
  path = let
    (defCover, undefCover) = Set.partition (\x -> any (`Map.member` x) (Map.keys outPins')) .
                             getMinterms . minimizeCover $ cellValidCover cell
    in coverTransitionsPath defCover undefCover target

genRiseTransition :: NCLCell -> [(Minterm, Minterm, Minterm)] -> String -> String -> [String]
genRiseTransition cell trans outPin inPin =
  ["define_arc \\\n" ++
   (if inPin `Set.member` asyncPins then
       "\t-type async \\\n"
     else "\t-type combinational \\\n") ++
   "\t-prevector_pinlist {" ++ unwords inPins' ++ "} \\\n" ++
   "\t-prevector {" ++ genOffPrevector cell expr n ++ "} \\\n" ++
   "\t-pinlist {" ++ unwords pins ++ "} \\\n" ++
   "\t-vector {" ++ genVector' m ++ "} \\\n" ++
   (if isConditional m then "\t-when \"" ++ when' n ++ "\" \\\n" else "") ++
   "\t-related_pin " ++ inPin ++ " \\\n" ++
   "\t-pin " ++ outPin ++ " \\\n" ++
   "\t{ " ++ intercalate " \\\n\t  " cellsNames ++ " }\n"
  | (n ,m) <- trans']
  where
    asyncPins = cellAsyncPins cell
    expr = function $ outPins' Map.! outPin
    inPins' = Set.elems $ inPins cell
    outPins' = outPins cell
    cellsNames = Map.keys $ aliases cell
    pins = inPins' ++ Map.keys outPins'
    genVector' m = genVector pins [inPin, outPin] $ Map.insert outPin True m
    trans' = [(n, m) | (_, n, m) <- filter (\(a, _, _) -> Map.member inPin a) trans]
    isConditional m = let
      minterm = Map.delete inPin $ Map.delete outPin m
      in not . fromMaybe False . isTautology $ toBoolExpr minterm
    when' m = let
      minterm = Map.delete inPin $ Map.delete outPin m
      in show $ toBoolExpr minterm

genFallTransition :: NCLCell -> [(Minterm, Minterm, Minterm)] -> String -> String -> [String]
genFallTransition cell trans outPin inPin =
  ["define_arc \\\n" ++
   "\t-prevector_pinlist {" ++ unwords inPins' ++ "} \\\n" ++
   "\t-prevector {" ++ genOnPrevector cell expr n ++ "} \\\n" ++
   (if inPin `Set.member` asyncPins then
       "\t-type async \\\n"
     else "\t-type combinational \\\n") ++
   "\t-pinlist {" ++ unwords pins ++ "} \\\n" ++
   "\t-vector {" ++ genVector' m ++ "} \\\n" ++
   (if isConditional m then "\t-when \"" ++ when' n ++ "\" \\\n" else "") ++
   "\t-related_pin " ++ inPin ++ " \\\n" ++
   "\t-pin " ++ outPin ++ " \\\n" ++
   "\t{ " ++ intercalate " \\\n\t  " cellsNames ++ " }\n"
  | (n ,m) <- trans']
  where
    asyncPins = cellAsyncPins cell
    expr = function $ outPins cell Map.! outPin
    inPins' = Set.elems $ inPins cell
    outPins' = Map.keys $ outPins cell
    cellsNames = Map.keys $ aliases cell
    pins = inPins' ++ outPins'
    genVector' m = genVector pins [inPin, outPin] $ Map.insert outPin False m
    trans' = [(n, m) | (_, n, m) <- filter (\(a, _, _) -> Map.member inPin a) trans]
    isConditional m = let
      minterm = Map.delete inPin $ Map.delete outPin m
      in not . fromMaybe False . isTautology $ toBoolExpr minterm
    when' m = let
      minterm = Map.delete inPin $ Map.delete outPin m
      in show $ toBoolExpr minterm

genStaticArcs :: NCLCell -> [String]
genStaticArcs cell = concatMap (genStaticArc cell trans) $ inPins cell where
  trans = let
    totalCover = maximizeCover $ cellValidCover cell
    outPins' = Map.keys $ outPins cell
    in filter (\(a, _, _) -> Map.size a == 1 && not (any (`Map.member` a) outPins')) $
       coverDistances totalCover totalCover


genStaticArc :: NCLCell -> [(Minterm, Minterm, Minterm)] -> String -> [String]
genStaticArc cell trans inPin =
    ["define_arc -type hidden \\\n" ++
     "\t-prevector_pinlist {" ++ unwords inPins' ++ "} \\\n" ++
     "\t-prevector {" ++ genStaticPrevector cell n ++ "} \\\n" ++
     "\t-pinlist {" ++ unwords pins ++ "} \\\n" ++
     "\t-vector {" ++ genVector' m ++ "} \\\n" ++
     "\t-when \"" ++ hiddenWhen m ++ "\" \\\n" ++
     "\t-pin " ++ inPin ++ " \\\n" ++
     "\t{ " ++ intercalate " \\\n\t  " cellName ++ " }\n"
    | (n,m) <- trans']
  where
    inPins' = Set.elems $ inPins cell
    pins = Set.elems (inPins cell) ++ Map.keys (outPins cell)
    genVector' = genVector pins [inPin]
    cellName = Map.keys $ aliases cell

    trans' = (\(_, n, m) -> (n,m)) <$> filter (\(a, _, _) -> Map.member inPin a) trans

    hiddenWhen m = let
      minterm = Map.delete inPin m
      in show $ toBoolExpr minterm
