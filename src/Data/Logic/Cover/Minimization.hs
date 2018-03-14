module Data.Logic.Cover.Minimization
  ( minimizeCover
  , minimiseCover
  , brutalMinimizeCover
  , maximizeCover
  , maximiseCover) where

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

-- Need to implement Espresso version
minimizeCover, minimiseCover :: (ToCover cover) => cover -> cover
minimizeCover = fromCover . brutalMinimizeCover . toCover
minimiseCover = minimizeCover
{-# INLINE minimizeCover #-}
{-# INLINE minimiseCover #-}

brutalMinimizeCover :: Cover -> Cover
brutalMinimizeCover c = Cover (getVariables c) minterms where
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
        brutalMinimize' . reduceMinterms $ mergeMinterms input

mergeMinterms :: Minterms -> Minterms
mergeMinterms = Set.fromList . concatMap merge' . groupBy (Set.isSubsetOf `on` Map.keysSet) .
                sortOn (negate . Set.size . Map.keysSet) . sortOn Map.keysSet . Set.toList where
  merge' [] = []
  merge' (x:xs) = let
    diffs = Map.differenceWith (\a b -> if a == b then Nothing else Just a) x <$> xs
    reduced = (x Map.\\) <$> filter (\a -> Map.size a == 1) diffs
    in x : reduced ++ merge' xs

reduceMinterms :: Minterms -> Minterms
reduceMinterms = let
  sortMinterms = sortOn (negate . Map.size) . Set.toList
  reduceMinterms' :: Minterm -> [Minterm] -> [Minterm]
  reduceMinterms' x ys = if any (`Map.isSubmapOf` x) ys then ys else x:ys
  in Set.fromList . foldr reduceMinterms' [] . sortMinterms

maximizeCover, maximiseCover :: (ToCover cover) => cover -> cover
maximizeCover = fromCover . maximizeCover' . toCover
maximiseCover = maximizeCover
{-# INLINE maximizeCover #-}
{-# INLINE maximiseCover #-}

maximizeCover' c@Cover{getVariables=variables} = Cover variables expansions where
  minterms' = Set.elems $ getMinterms c
  variables' = Set.elems variables
  expansions = Set.fromList $ foldr expansions' minterms' variables'
  expansions' v = concatMap $ expansion v
  expansion v m = case m Map.!? v of
    Nothing -> [Map.insert v True m,
                Map.insert v False m]
    Just _ ->  [m]
