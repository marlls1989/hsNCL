module Data.Logic.Cover.Minimization
  ( minimizeCover
  , minimiseCover
  , brutalMinimizeCover) where

import Data.Logic.Cover.Core

import Data.Set (Set)
import qualified Data.Set as Set

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Data.List
import Data.Ord
import Data.Function

import Control.Monad
import Control.Monad.State

minimizeCover, minimiseCover :: Cover -> Cover
minimizeCover c = Cover variables minterms where
  variables = Set.foldr (\x y -> Set.union y $ Map.keysSet x) Set.empty minterms
  minterms = brutalMinimize $ getMinterms c
minimiseCover = minimizeCover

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
