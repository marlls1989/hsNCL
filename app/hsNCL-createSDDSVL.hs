import System.IO
import System.Environment
import Text.Regex.TDFA
import Data.Yaml
import Data.NCLCell

import qualified Data.List as List
import qualified Language.Verilog as VLog

import Data.Map (Map)
import qualified Data.Map as Map

import Data.Set (Set)
import qualified Data.Set as Set

generateMapping :: (Maybe String) -> [String] -> [String] -> String -> [VLog.Module]
generateMapping (Just baseVLName) inPins outPins aname =
  [VLog.Module (cellPrefix ++ baseVLName ++ cellSuffix) (inPins++outPins)
   [VLog.Output Nothing outPins,
    VLog.Input Nothing inPins,
    VLog.Instance aname [] "u0" [(n, Just $ VLog.Ident n) | n <- outPins ++ inPins]
   ]] where
  cellPrefix, cellSuffix :: String
  cellPrefix = (aname =~ "S[TY]_")
  cellSuffix = (aname =~ "X[0-9]+") ++ if (aname =~ "NCLP") then "_NCLP" else "_NCL"
generateMapping _ _ _ _ = []


generateCellMapping :: Map String String -> Map String String -> (String, NCLCell) -> [VLog.Module]
generateCellMapping  nclMap nclpMap (name, (NCLCell{aliases=aliases,inPins=inPins,outPins=outPins})) =
  concatMap (generateMapping baseVLName inPins' outPins') $ Set.elems aliases where
  inPins' = Set.elems inPins
  outPins' = Map.keys outPins
  baseVLName = case nclMap Map.!? name of
    res@(Just _) -> res
    Nothing -> nclpMap Map.!? name

createMappingVerilog :: NCLLibrary -> String -> String
createMappingVerilog (NCLLibrary {cells=cells}) mapping =
  unlines $ show <$> (concat $ generateCellMapping nclMap nclpMap <$> Map.toList cells) where
  nclMap = Map.fromList [(n, o) | [n, _, o] <- words <$> (lines $ mapping)]
  nclpMap = Map.fromList [(n, o) | [_, n, o] <- words <$> (lines $ mapping)]
  
main = do
  args <- getArgs
  yaml <- decodeFileEither $ args!!0
  case yaml of
    Left yaml_err ->
      errorWithoutStackTrace $ prettyPrintParseException yaml_err
    Right yaml_res -> do
      cells_map <- readFile $ args!!1
      putStr $ createMappingVerilog yaml_res cells_map
