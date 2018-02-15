import System.IO
import System.Environment

import Data.List
import Data.NCLCell
import Data.Logic.Expression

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
  "\t-index_1 = {" ++ (intercalate " " $ show <$> slew) ++ "}\\\n" ++
  "\t-index_2 = {" ++ (intercalate " " $ show <$> load) ++ "}\\\n" ++
  "\tpower_template_" ++ name ++ "\n"

genCell :: NCLCell -> String
genCell NCLCell{aliases=aliases, inPins=inPins, outPins=outPins} =
  unlines $ genCellAlias inPins outPins <$> Map.toList aliases

genCellAlias :: Set String -> Map String BoolExpr -> (String, CellAlias)
             -> String
genCellAlias inPins outPins (name, CellAlias{charTemplate=(Just charTemplate)}) =
  "define_cell -type mega \\\n" ++
  "\t-input {" ++ (unwords $ Set.elems inPins) ++ "} \\\n" ++
  "\t-output {" ++ (unwords $ Map.keys outPins) ++ "} \\\n"
