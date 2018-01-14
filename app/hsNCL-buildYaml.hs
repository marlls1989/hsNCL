import System.IO
import System.Environment
import Data.List
import Data.Bits
import Data.Logic.Expression
import Data.NCLCell
import Data.Yaml
import Data.Maybe
import Data.Either
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString as B

import Data.Map (Map)
import qualified Data.Map as Map

import Data.Set (Set)
import qualified Data.Set as Set


defineCellsExpr :: [(String, String, Maybe BoolExpr)] -> NCLCellsMap -> NCLCellsMap
defineCellsExpr es map = foldr defineCellExpr' map es

defineCellExpr' :: (String, String, Maybe BoolExpr) -> NCLCellsMap -> NCLCellsMap
defineCellExpr' (k, pin, Just func) map = Map.adjust adjust' k map where
    adjust' cell@(NCLCell{outPins=outPins}) = cell{outPins=Map.insert pin func outPins}
defineCellExpr' _ map = map

parse :: String -> Maybe BoolExpr
parse s = case parseBoolExpr s of
  Right x -> Just x
  Left _ -> Nothing

reencodeLibrary :: NCLLibrary -> String -> NCLLibrary
reencodeLibrary lib@(NCLLibrary  {cells=cells}) functions = lib {cells=defineCellsExpr (parseline <$> lines functions) cells} where
  parseline :: String -> (String, String, Maybe BoolExpr)
  parseline line = (\[n, p, e] -> (n, p, parse e)) $ words line


main = do
  [yamlF, funcF] <- getArgs
  yaml <- decodeFileEither yamlF
  case yaml of
    Left err -> do
      errorWithoutStackTrace $ prettyPrintParseException err
    Right result -> do
      funcs <- readFile funcF
      B.putStr $ encode $ reencodeLibrary result funcs
