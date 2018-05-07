import System.IO
import System.Environment

import Data.NCLCell
import Data.Logic

import Data.Yaml

import Data.List
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map

defineTclMap :: String -> Map String String -> String
defineTclMap name map = "array set " ++ name ++ " { " ++ intercalate "\\\n    "
  ([] : ((\(k, v) -> "{" ++ k ++ "} " ++ "{" ++ v ++ "} ") <$> Map.toList map)) ++ "}"

defineTclList :: String -> [String] -> String
defineTclList name list = "set " ++ name ++ " { " ++
  intercalate "\\\n    " ([] : map (\x -> "{" ++ x ++ "} ") list) ++ "}"

genNegCellList :: [NCLCell] -> String
genNegCellList cells = genCellList "negativeMonotoneCells" negCells
  where negCells = filter
          (\cell -> all (\x -> isNegativeMonotone $ onCover (function x) (inPins cell))
            $ outPins cell) cells

genCellList :: String -> [NCLCell] -> String
genCellList name = defineTclList name . concatMap (Map.keys . aliases)

genSDDSTables :: NCLLibrary -> NCLLibrary -> String
genSDDSTables ncl nclp = unlines
  [ genNegCellList $ concatMap (Map.elems . cells) [ncl, nclp]
  , genCellList "nclCells" . Map.elems $ cells ncl
  , genCellList "nclpCells" . Map.elems $ cells nclp]

main = do
  [inNCL, inNCLP] <- getArgs
  Right ncl  <- decodeFileEither inNCL
  Right nclp <- decodeFileEither inNCLP
  putStr $ genSDDSTables ncl nclp

