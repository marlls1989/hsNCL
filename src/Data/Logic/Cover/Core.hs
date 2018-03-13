{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
module Data.Logic.Cover.Core
  ( module Data.Logic.Expression.Core
  , Cover(..)
  , ToCover(..)
  , isCoveredBy
  ) where


import Data.Logic.Expression.Core

import Data.Set (Set)
import qualified Data.Set as Set

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

data Cover = Cover { getVariables :: VarSet
                   , getMinterms  :: Minterms } deriving (Eq, Ord, Show)

class ToCover a where
  toCover   :: a -> Cover
  fromCover :: Cover -> a

instance ToCover Minterm where
  toCover m = Cover (Map.keysSet m) $ Set.singleton m
  fromCover = error "(fromCover :: Cover -> Minterm) not implemented"

instance ToCover Minterms where
  toCover m = Cover vars m where
    vars = foldMap Map.keysSet m
  fromCover = getMinterms

instance ToCover Cover where
  toCover = id
  fromCover = id

instance Monoid Cover where
  mappend a b = Cover (Set.unions $ getVariables <$> [a, b]) $ Set.unions $ getMinterms <$> [a, b]
  mempty = Cover Set.empty Set.empty

isCoveredBy :: Minterm -> Cover -> Bool
isCoveredBy min = any (`Map.isSubmapOf` min) . getMinterms
