{-# LANGUAGE FlexibleContexts #-}
{-| @genGEXTSArcs@ (source @genGEXTArcs.hs@) — emit transition-arc stimulus in the
GEXT\/Sizer (@*.Sizer:STIMULUS@ \/ @PREVECTOR@) format.

Usage: @genGEXTSArcs lib.yaml out.txt@. Reads the YAML library and writes the Sizer
stimulus file, with one @*.Sizer:STIMULUS … PREVECTOR[…]@ block per rise\/fall
transition arc per output pin per cell.

NOTE: the arc-generation helpers here
(@genVector@, @genTransitionArcs@, @genRiseTransition@, @genFallTransition@, the
@genPrevector@\/@genOffPrevector@\/@genOnPrevector@ family) are __duplicated__ from
@app\/genLiberateTemplate.hs@ — that tool emits the same arcs as Liberate
@define_arc@ commands instead. The two copies have diverged slightly (output format,
prevector encoding); a change to the arc logic must usually be made in __both__
files. Do not deduplicate without consolidating both consumers. -}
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
  [inF,output] <- getArgs
  yaml <- decodeFileEither inF
  case yaml of
    Left err ->
      errorWithoutStackTrace $ prettyPrintParseException err
    Right lib -> do
      writeFile output $ genArcsTemplate lib


genArcsTemplate :: NCLLibrary -> String
genArcsTemplate = unlines . concatMap genCellArcs . Map.elems . cells


genCellArcs :: NCLCell -> [String]
genCellArcs cell = ("*.Sizer:IN " ++ show (length $ inPins cell)  ++
                    "\n*.Sizer:OUT " ++ show (length outPins') ++
                    "\n*.Sizer:PIN " ++ unwords inPins' ++ concat outPins' ++ " VDD=vdd VSS=gnd") 
                    : genTransitionArcs cell where
  outPins' = map fOut (Map.keys $ outPins cell)
  inPins' = map fIn (Set.elems $ inPins cell)

fIn a = a ++ "=in"
fOut a = " " ++ a ++ "=out" 

genVector :: [String] -> [String] -> Minterm -> String
genVector vars related minterm =  unwords $ showArcVar <$> vars where
  showArcVar v = case Map.lookup v minterm of
    Nothing -> "X"
    Just True -> if v `elem` related then "R" else "1"
    Just False -> if v `elem` related then "F" else "0"

genTransitionArcs :: NCLCell -> [String]
genTransitionArcs c =  concatMap (genTransitionArcs' c) outPins' where
  outPins' = Map.keys $ outPins c
  inPins' = Set.elems $ inPins c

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
genPrevector vars minterms = intercalate "," $ zipWith prevector delayed minterms where
  delayed =  Nothing : map Just minterms
  prevector :: Maybe Minterm -> Minterm -> String
  prevector Nothing curr = let
    show' b = if curr Map.! b then '1' else '0'
    in "{" ++ intersperse ' ' (map show' vars) ++ "}"
  prevector (Just prev) curr = let
    show' b = case (prev Map.! b, curr Map.! b) of
      (True, True) -> '1'
      (False, False) -> '0'
      (False, True) -> 'R'
      (True, False) -> 'F'
    in "{" ++ intersperse ' ' (map show' vars) ++ "}"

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

genRiseTransition :: NCLCell -> [(Minterm, Minterm, Minterm)] -> String -> String -> [String]
genRiseTransition cell trans outPin inPin =
  ["\n" ++
   "*.Sizer:STIMULUS " ++ genVector' m ++ " PREVECTOR[" ++ genOffPrevector cell expr n ++ "] \n" ++
   "*.CELLS:" ++ intercalate "," cellsNames ++ "\n.ENDS"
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
  ["\n" ++
   "*.Sizer:STIMULUS " ++ genVector' m ++ " PREVECTOR[" ++ genOnPrevector cell expr n ++  "] \n" ++
   "*.CELLS:" ++ intercalate "," cellsNames ++ "\n.ENDS"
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

