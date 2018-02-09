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

writeTableLine :: (Map String BoolExpr) -> (VarMap Bool) -> String
writeTableLine outPins input =
  (intercalate " " $ printB <$> Map.elems input) ++ " @ " ++
  (intercalate " " $ printM <$> (`evalLE` input) <$> Map.elems outPins)
  where
    printM Nothing = "-"
    printM (Just True) = "1"
    printM (Just False) = "0"
    printB True = "1"
    printB False = "0"

genCellTT :: (String, NCLCell) -> String
genCellTT (_,
           NCLCell{aliases=aliases,
                   inPins=inPins,
                   outPins=outPins}) =
  intercalate "\n" $ genCellTT' <$> Set.elems aliases
  where
  genCellTT' name =
    "* CELL = " ++ name ++ "\n" ++
    "* ASYNC_PINS = {" ++ inPins' ++ " " ++ outPins' ++ "}\n" ++
    "* MODE = ENUM_ALL\n" ++
    "* WRITE_WHEN = 1\n" ++
    "* TABLE = " ++ inPins' ++ " @ " ++ outPins' ++ "\n"
    ++ (intercalate "\n" $ writeTableLine outPins <$> stimuli inPins)
    ++ "\n" ++
    "* CELL_END\n"
  inPins' = intercalate " " $ Set.elems inPins
  outPins' = intercalate " " $ Map.keys outPins

generateLiberateTrueTable :: NCLLibrary -> String
generateLiberateTrueTable (NCLLibrary {cells=cells}) =
  (intercalate "\n" $ genCellTT <$> Map.toList cells) ++
  "* TABLE_END\n"

main = do
  [inF] <- getArgs
  yaml <- decodeFileEither inF
  case yaml of
    Left err -> do
      errorWithoutStackTrace $ prettyPrintParseException err
    Right result -> do
      putStr $ generateLiberateTrueTable result
