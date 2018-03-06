module Data.Logic.Cover
  ( Minterm
  , Cover(..)
  , ToCover(..)
  , Minterms
  , Variables
  , minimizeCover
  , brutalMinimizeCover) where

import Data.Maybe
import Data.Bits
import Data.Ord
import Data.List
import Data.Function
import Control.Monad
import Control.Monad.State

import Data.Set (Set)
import qualified Data.Set as Set

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

type Minterm = Map String Bool
type Minterms = Set Minterm
type Variables = Set String

data Cover = Cover { getVariables :: Variables
                   , getMinterms  :: Minterms } deriving (Eq, Ord, Show)

class ToCover a where
  toCover   :: a -> Cover
  fromCover :: Cover -> a

minimizeCover :: Cover -> Cover
minimizeCover c = Cover variables minterms where
  variables = Set.foldr (\x y -> Set.union y $ Map.keysSet x) Set.empty minterms
  minterms = brutalMinimize $ getMinterms c

brutalMinimizeCover :: Cover -> Cover
brutalMinimizeCover c = Cover variables minterms where
  variables = Set.foldr (\x y -> Set.union y $ Map.keysSet x) Set.empty minterms
  minterms = brutalMinimize $ getMinterms c

brutalMinimize :: Minterms -> Minterms
brutalMinimize = (`evalState` Set.empty) . brutalMinimize' where
  brutalMinimize' :: Minterms -> State Minterms Minterms
  brutalMinimize' input = do
    prev <- get
    if input == prev
      then return input
      else do
        put input
        brutalMinimize' (reduceMinterms $ mergeMinterms input)

mergeMinterms :: Minterms -> Minterms
mergeMinterms = Set.fromList . concatMap merge' . groupBy ((==) `on` Map.keysSet) . Set.toList where
  merge' [] = []
  merge' (x:xs) = let
    diffs = Map.differenceWith (\a b -> if a == b then Nothing else Just a) x <$> xs
    reduced = (x Map.\\) <$> filter (\a -> Map.size a == 1) diffs
    in x : reduced ++ merge' xs

reduceMinterms :: Minterms -> Minterms
reduceMinterms = let
  sortMinterms = sortBy (comparing (negate . Map.size)) . Set.toList
  reduceMinterms' x ys = if any (`Map.isSubmapOf` x) ys then ys else x:ys
  in Set.fromList . foldr reduceMinterms' [] . sortMinterms
