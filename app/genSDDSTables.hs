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
defineTclMap name map = "array set " ++ name ++ " { \\\n" ++
  concatMap (\(k, v) -> "\t{" ++ k ++ "} " ++ "{" ++ v ++ "} \\\n") (Map.toList map) ++ "}"

tclList :: [String] -> String
tclList list = "{ \\\n" ++
  concatMap (\x -> "\t{" ++ x ++ "} \\\n") list ++ "}"

genNegCellsList :: Set NCLCell -> String
genNegCellsList cells = "set negativeMonotoneCells " ++
                        (tclList . concatMap (Map.keys . aliases) $ Set.elems negCells)
  where negCells = Set.filter
          (\cell -> all (\x -> isNegativeMonotone $ onCover (function x) (inPins cell))
            $ outPins cell) cells

genSDDSTables :: NCLLibrary -> NCLLibrary -> String
genSDDSTables ncl nclp = unlines
  [genNegCellsList . Set.fromList $ concatMap (Map.elems . cells) [ncl, nclp]]

main = do
  [inNCL, inNCLP] <- getArgs
  Right ncl  <- decodeFileEither inNCL
  Right nclp <- decodeFileEither inNCLP
  putStr $ genSDDSTables ncl nclp

