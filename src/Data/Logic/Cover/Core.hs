{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
module Data.Logic.Cover.Core
  ( module Data.Logic.Expression.Core
  , Cover(..)
  , ToCover(..)
  , Unateness(..)
  , isCoveredBy
  , mergeCovers
  ) where


import Data.Logic.Expression.Core

import Data.Set (Set)
import qualified Data.Set as Set

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

data Unateness = NonUnate
               | NonDependent
               | NegUnate
               | PosUnate
               deriving (Eq, Ord, Show)

data Cover = Cover { getVariables :: VarSet
                   , getMinterms  :: Minterms } deriving (Eq, Ord)

class ToCover a where
  toCover   :: a -> Cover
  fromCover :: Cover -> a

instance ToCover Minterm where
  toCover m = Cover (Map.keysSet m) $ Set.singleton m
  fromCover (Cover v m)
    | Set.size m == 1 = head $ Set.elems m
    | otherwise = error "fromCover does not work with Covers containing multiple Minterms"

instance ToCover Minterms where
  toCover m = Cover vars m where
    vars = foldMap Map.keysSet m
  fromCover = getMinterms

instance ToCover [Minterm] where
  toCover m = Cover vars mins where
    vars = foldMap Map.keysSet m
    mins = Set.fromList m
  fromCover = Set.elems . getMinterms

instance ToCover Cover where
  toCover = id
  fromCover = id

instance Semigroup Cover where
  (<>) = mappend

instance Monoid Cover where
  mappend a b = Cover (Set.unions $ getVariables <$> [a, b]) $ Set.unions $ getMinterms <$> [a, b]
  mempty = Cover Set.empty Set.empty

isCoveredBy :: (ToCover a, ToCover b) => a -> b -> Bool
isCoveredBy a b = any (\x-> any (x `Map.isSubmapOf`) minterms) cover where
  minterms = getMinterms $ toCover a
  cover = getMinterms $ toCover b

mergeCovers :: (ToCover a, ToCover b) => a -> b -> Cover
mergeCovers a = fromCover . mappend (toCover a) . toCover
