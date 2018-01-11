import System.IO
import System.Environment
import Text.Regex.TDFA
import Data.List
import Data.Bits
import Data.Logic.Expression
import Data.NCLCell
import Data.Yaml
import Data.Maybe
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString as B

import Data.Map (Map)
import qualified Data.Map as Map

import Data.Set (Set)
import qualified Data.Set as Set


groupCells :: [String] -> [(String, NCLCell)]
groupCells = fmap $ \x -> (x =~ regexp, emptyNCLCell{aliases = Set.singleton x}) where
  regexp :: String
  regexp = "[IRS]{0,}NCLP{0,1}[WOAI1-9]{2,}[1-9]{1,}OF[1-9]{1,}"

defineCellsExpr :: [(String, Maybe BoolExpr, Maybe BoolExpr)] -> NCLCellsMap -> NCLCellsMap
defineCellsExpr es map = foldr defineCellExpr' map es

defineCellExpr' :: (String, Maybe BoolExpr, Maybe BoolExpr) -> NCLCellsMap -> NCLCellsMap
defineCellExpr' (k,on,off) map = Map.adjust adjust' k map where
  adjust' cell@(NCLCell{}) = case k =~ "[SR]{0,1}INCL[A-Z0-9]{I,}" of
    False -> cell {onExpr = on, offExpr = off}
    True ->  cell {onExpr = off, offExpr = on}

fixNCLPExpr :: Maybe BoolExpr -> Maybe BoolExpr
fixNCLPExpr Nothing = Nothing
fixNCLPExpr (Just e) = evalLE e map' where
  map' = Map.fromList [(x, var' x) | x <- Set.elems $ variables e]
  var' = complement . defineVar

createCellMap :: [(String, NCLCell)] -> NCLCellsMap
createCellMap = Map.fromListWith combineMap where
  combineMap c@(NCLCell {aliases = a}) (NCLCell {aliases = b}) =
    c {aliases = Set.union a b}

defaultOffExpr :: Maybe BoolExpr -> Maybe BoolExpr
defaultOffExpr (Just e) = Just $ foldl (.&.) T $ complement . defineVar <$>
             (Set.elems $ variables $ e)
defaultOffExpr _ = Nothing

parse :: String -> Maybe BoolExpr
parse s = case parseBoolExpr s of
  Right x -> Just x
  Left _ -> Nothing

createYAMLFile :: String -> String -> String -> B.ByteString
createYAMLFile cellList nclExps nclpExps = encode $ defineCellsExpr exps'
                                           $ createCellMap cells' where
  cells' = groupCells $ lines cellList
  exps' = nclExps' ++ nclpExps'
  nclExps' = [(a, parse e, defaultOffExpr $ parse e) |
               [a,e] <- words <$> lines nclExps]
  nclpExps' = [(a, fixNCLPExpr $ parse e,
                 fixNCLPExpr $ defaultOffExpr $ parse e) |
                [a,e] <- words <$> lines nclpExps]

reencodeYAMLFile :: FilePath -> Maybe NCLCellsMap -> IO ()
reencodeYAMLFile _ Nothing = fail "Invalid input"
reencodeYAMLFile dpath (Just c) = encodeFile dpath cellLib' where
  cellLib' = emptyNCLLibrary { name = "ascend-st65n",
                               cells = cells' }
  cells' = Map.map (\c@(NCLCell {onExpr=(Just ei), offExpr=(Just eo)}) -> c {inPins = Just $ variables $ ei .|. eo, outPins=Just $ Set.singleton "Q"}) c

main = do
  [cellListF, outFile] <- getArgs
  input <- decodeFile cellListF
  reencodeYAMLFile outFile input
