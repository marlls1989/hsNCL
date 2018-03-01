module Data.Logic.Cover
  ( Minterm
  , Cover(..)
  , ToCover(..)
  , minimizeCover) where

import Data.Maybe
import Data.Bits
import Data.Ord
import Data.List
import Control.Monad

import Data.Set (Set)
import qualified Data.Set as Set

import Data.Map (Map)
import qualified Data.Map as Map

type Minterm = Map String Bool

data Cover = Cover { getVariables :: Set String
                   , getMinterms     :: Set Minterm } deriving (Eq, Ord)

class ToCover a where
  toCover   :: a -> Cover
  fromCover :: Cover -> a

minimizeCover :: Cover -> Cover
minimizeCover = reduceMinterms

reduceMinterms :: Cover -> Cover
reduceMinterms c = Cover (getVariables c) minterms where
  minterms = let
    reduceMinterms' x ys = if any (`Map.isSubmapOf` x) ys then ys else x:ys
    in Set.fromList . foldr reduceMinterms' [] . sortBy (comparing Map.size) . Set.toList $ getMinterms c
