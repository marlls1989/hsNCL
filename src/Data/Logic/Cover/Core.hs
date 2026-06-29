{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-| The 'Cover' type — a set of cubes ('Minterm's) over a known variable set — and
its conversion class.

A 'Cover' is the set-of-products representation a Boolean function is reduced to for
minimisation, monotonicity analysis, and arc generation. It pairs the minterms with
their 'VarSet' so the variable list is carried, not recomputed. The 'ToCover' class
lets 'Minterm', 'Minterms', @['Minterm']@ and 'Cover' itself interconvert, and the
'Monoid' instance unions covers (set union of cubes). -}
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

-- | How a function depends on a single variable: not at all ('NonDependent'),
--   always positive ('PosUnate'), always negated ('NegUnate'), or both
--   ('NonUnate'\/binate). See 'Data.Logic.Cover.Minimization.unatenessIn'.
data Unateness = NonUnate
               | NonDependent
               | NegUnate
               | PosUnate
               deriving (Eq, Ord, Show)

-- | A sum-of-products cover: a set of cubes 'getMinterms' over the variable set
--   'getVariables'.
data Cover = Cover { getVariables :: VarSet    -- ^ variables the cover ranges over
                   , getMinterms  :: Minterms } -- ^ the cubes (partial assignments)
                   deriving (Eq, Ord)

-- | Conversion to and from 'Cover'. Instances exist for 'Minterm', 'Minterms',
--   @['Minterm']@ and 'Cover'.
class ToCover a where
  toCover   :: a -> Cover   -- ^ build a 'Cover' from the value
  fromCover :: Cover -> a   -- ^ read the value back out of a 'Cover'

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

-- | Does @b@ cover @a@? True when every cube of @a@ is a superset (submap) of some
--   cube of @b@ — i.e. @b@ accepts everything @a@ does.
isCoveredBy :: (ToCover a, ToCover b) => a -> b -> Bool
isCoveredBy a b = any (\x-> any (x `Map.isSubmapOf`) minterms) cover where
  minterms = getMinterms $ toCover a
  cover = getMinterms $ toCover b

-- | Union two covers (combining both their cubes and their variable sets).
mergeCovers :: (ToCover a, ToCover b) => a -> b -> Cover
mergeCovers a = fromCover . mappend (toCover a) . toCover
