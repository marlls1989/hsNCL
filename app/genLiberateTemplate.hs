import System.IO
import System.Environment

import Data.List
import Data.NCLCell
import Data.Logic.Expression
import Data.Logic.Cover

import Data.Yaml
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map

main = do
  [inF] <- getArgs
  yaml <- decodeFileEither inF
  case yaml of
    Left err -> do
      errorWithoutStackTrace $ prettyPrintParseException err
    Right result -> do
      putStr $ genTemplate result

genTemplate :: NCLLibrary -> String
genTemplate NCLLibrary{cells=cells, charTemplates=charTemplates} =
  (unlines $ genCharTemplate <$> Map.toList charTemplates) ++
  (unlines $ genCell <$> Map.elems cells)

genCharTemplate :: (String, CharTemplate) -> String
genCharTemplate (name, CharTemplate{slew=slew, load=load}) =
  "define_template -type delay \\\n" ++
  "\t-index_1 = {" ++ (intercalate " " $ show <$> slew) ++ "}\\\n" ++
  "\t-index_2 = {" ++ (intercalate " " $ show <$> load) ++ "}\\\n" ++
  "\tdelay_template_" ++ name
  ++ "\n\n" ++
  "define_template -type power \\\n" ++
  "\t-index_1 = {" ++ (unwords $ show <$> slew) ++ "}\\\n" ++
  "\t-index_2 = {" ++ (unwords $ show <$> load) ++ "}\\\n" ++
  "\tpower_template_" ++ name ++ "\n"

genCell :: NCLCell -> String
genCell NCLCell{aliases=aliases, inPins=inPins, outPins=outPins} =
  intercalate "\n" $ genCellAlias inPins outPins <$> Map.toList aliases

genCellAlias :: Set String -> Map String BoolExpr -> (String, CellAlias)
             -> String
genCellAlias inPins outPins (name, CellAlias{charTemplate=(Just charTemplate)}) =
  intercalate "\n" $
  ["define_cell -type mega \\\n" ++
   "\t-when " ++ (show . simplify $ foldr (.|.) (Not T) outPins) ++ " \\\n" ++
   "\t-input {" ++ (unwords $ Set.elems inPins) ++ "} \\\n" ++
   "\t-output {" ++ (unwords $ Map.keys outPins) ++ "} \\\n" ++
   "\t-pinlist {" ++ (unwords $ (Set.elems inPins ++ Map.keys outPins)) ++ "} \\\n" ++
   "\t-delay delay_template_" ++ charTemplate ++ "} \\\n" ++
   "\t-power power_template_" ++ charTemplate ++ "} \\\n" ++
   "\t" ++ name ++ "\n"] ++
  genCellArcs inPins outPins name


genCellArcs :: Set String -> Map String BoolExpr -> String -> [String]
genCellArcs inPins outPins cellname = genCellArc <$> arcs where
  arcs = Set.elems . Set.cartesianProduct inPins $ Map.keysSet outPins
  genCellArc (inPin, outPin) = let
    pins = unwords $ Set.elems inPins ++ [outPin]
    oncover' = Set.elems . Set.filter (Map.member inPin) . getMinterms .
               minimizeCover $ onCover (outPins Map.! outPin) inPins
    offcover' = Set.elems . Set.filter (Map.member inPin) . getMinterms .
                minimizeCover $ offCover (outPins Map.! outPin) inPins
    showArcVar m v = case Map.lookup v m of
      Nothing -> "X"
      Just True -> if v == inPin then "R" else "1"
      Just False -> if v == inPin then "F" else "0"
    risingArcs = (\m -> (unwords $ showArcVar m <$> Set.elems inPins) ++ " R") <$> oncover'
    fallingArcs = (\m -> (unwords $ showArcVar m <$> Set.elems inPins) ++ " F") <$> offcover'
    in intercalate "\n"
       ["define_arc \\\n" ++
        "\t-pinlist {" ++ pins ++ "} \\\n" ++
        "\t-vector {" ++ vector ++ "} \\\n" ++
        "\t-related_pin " ++ inPin ++ " \\\n" ++
        "\t-pin " ++ outPin ++ " \\\n" ++
        "\t" ++ cellname ++ "\n"
       | vector <- risingArcs ++ fallingArcs]
