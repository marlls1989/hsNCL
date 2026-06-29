{-| @genSDDSTables@ — emit Tcl cell\/pin classification lists for the SDDS-NCL
synthesis back-end.

Usage: @genSDDSTables ncl.yaml nclp.yaml@. Takes the NCL library and the NCL+ (NCLP)
library and prints three Tcl variables to stdout:

  * @negativeMonotonePins@ — @cell\/pin@ entries whose on-cover is negative-monotone
  * @nclCells@   — the physical cell (alias) names of the NCL library
  * @nclpCells@  — the physical cell (alias) names of the NCL+ library

These are consumed by the sibling Pulsar flow at
@restricted-pulsar\/scripts\/fixnetlist.tcl@ (its @is_ncl@\/@is_nclp@ checks) so the
@fix_xnetlist@\/@opt_sdds@ steps can correct NCL vs NCL+ gate usage. "SDDS" here is
the SDDS-NCL async template, not static timing. -}
import System.IO
import System.Environment

import Circuit.NCLCell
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

genNegPinList :: [NCLCell] -> String
genNegPinList cells = defineTclList "negativeMonotonePins" negPins
  where negPins = concatMap (\(cell, (pn, _)) -> map (\x -> x ++ "/" ++ pn) . Map.keys $ aliases cell) . filter
                   (\(cell, (_, x)) -> isNegativeMonotone $ onCover (function x) (inPins cell))
                   $ concat [[ (cell, pin) | pin <- Map.toList $ outPins cell ] | cell <- cells ]

genCellList :: String -> [NCLCell] -> String
genCellList name = defineTclList name . concatMap (Map.keys . aliases)

genSDDSTables :: NCLLibrary -> NCLLibrary -> String
genSDDSTables ncl nclp = unlines
  [ genNegPinList $ concatMap (Map.elems . cells) [ncl, nclp]
  , genCellList "nclCells" . Map.elems $ cells ncl
  , genCellList "nclpCells" . Map.elems $ cells nclp ]

main = do
  [inNCL, inNCLP] <- getArgs
  Right ncl  <- decodeFileEither inNCL
  Right nclp <- decodeFileEither inNCLP
  putStr $ genSDDSTables ncl nclp

