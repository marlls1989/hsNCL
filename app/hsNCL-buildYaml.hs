{-# LANGUAGE OverloadedStrings #-}
import System.IO
import Text.Regex.TDFA
import qualified Data.Set as Set
import Data.List
import Data.Logic.Expression
import Data.NCLCell
import Data.Yaml
import qualified Data.Map as Map
import qualified Data.ByteString.Char8 as C

groupCells :: [String] -> [(String, NCLCell)]
groupCells = fmap $ \x -> (x =~ regexp, emptyNCLCell{aliases = Set.singleton x}) where
  regexp :: String
  regexp = "[IRS]{0,}NCLP{0,1}[WOAI1-9]{2,}[1-9]{1,}OF[1-9]{1,}"

createCellMap :: [(String, NCLCell)] -> NCLCellsMap
createCellMap = Map.fromListWith combineMap where
  combineMap c@(NCLCell {aliases = a}) (NCLCell {aliases = b}) =
    c {aliases = Set.union a b}

main = interact (C.unpack . encode . createCellMap . groupCells . lines)
