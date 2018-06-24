{-# LANGUAGE CPP #-}
module Data.Logic.Cover.Minimization
  ( minimizeCover
  , minimiseCover
  , brutalMinimizeCover
  , maximizeCover
  , maximiseCover
  , expandCover
  , coverDistances
  , coverTransitionsPath
  , unatenessIn
  , isPositiveMonotone
  , isNegativeMonotone
  , isUnate) where

import Data.Logic.Cover.Core

import Data.Set (Set)
import qualified Data.Set as Set

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Data.List
import Data.Ord
import Data.Function

import Control.Monad
import Control.Applicative
import Control.Monad.State

#if MIN_VERSION_containers(0,5,11)
cartesianProduct = Set.cartesianProduct
#else
cartesianProduct :: (Ord a, Ord b) => Set a -> Set b -> Set (a, b)
cartesianProduct xs ys = Set.fromList $ liftA2 (,) (Set.toList xs) (Set.toList ys)
#endif

-- Need to implement Espresso version
minimizeCover, minimiseCover :: (ToCover cover) => cover -> cover
minimizeCover = brutalMinimizeCover
minimiseCover = minimizeCover
{-# INLINE minimizeCover #-}
{-# INLINE minimiseCover #-}

brutalMinimizeCover :: (ToCover cover) => cover -> cover
brutalMinimizeCover = fromCover . brutalMinimizeCover' . toCover
  where
    brutalMinimizeCover' c =
      let minterms = brutalMinimize $ getMinterms c
          variables = Set.foldr (\x y -> Set.union y $ Map.keysSet x)
                      Set.empty minterms
      in Cover variables minterms

{-# INLINE[1] brutalMinimizeCover #-}
{-# RULES
"bruMinCov/bruMinCov" forall c . brutalMinimizeCover (brutalMinimizeCover c) = brutalMinimizeCover c
#-}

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
mergeMinterms = Set.fromList . concatMap merge' .
                groupBy (Set.isSubsetOf `on` Map.keysSet) .
                sortOn (negate . Map.size) .
                sortOn Map.keysSet .
                Set.elems where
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

{-# INLINE[1] maximizeCover #-}
{-# INLINE maximiseCover #-}
maximizeCover, maximiseCover :: (ToCover cover) => cover -> cover
maximiseCover = maximizeCover
maximizeCover = fromCover . maximizeCover' . toCover
  where
    maximizeCover' c@Cover{getVariables=variables} = expandCover' (getMinterms c) variables

expandCover :: (ToCover cover) => cover -> VarSet -> Cover
expandCover cover = expandCover' (getMinterms $ toCover cover)

{-# INLINE[1] expandCover #-}
{-# RULES
"maximize/maximize" forall c . maximizeCover (maximizeCover c) = maximizeCover c
"expandCov/expandCov" forall (c :: Cover) v . expandCover (expandCover c v) v = expandCover c v
"expandMin/expandMin" forall (c :: Minterms) v . expandCover (expandCover c v) v = expandCover c v
"expandMinL/expandMinL" forall (c :: [Minterm]) v . expandCover (expandCover c v) v = expandCover c v
#-}

expandCover' :: Minterms -> VarSet -> Cover
expandCover' minterms = toCover . Set.fromList . foldr expansions' minterms' where
  minterms' = Set.elems minterms
  expansions' v = concatMap (expansion v)
  expansion v m = case m Map.!? v of
    Nothing -> [Map.insert v True m,
                Map.insert v False m]
    Just _ ->  [m]

-- | Computes all distances between a pair of Covers,
--   returning each pair of minterms with their difference
coverDistances :: (ToCover src, ToCover dst) => src -> dst -> [(Minterm, Minterm, Minterm)]
coverDistances srcCover dstCover =
  sortOn (\(a, _, _) -> Map.size a) [(dvars s d, s, d) | (s, d) <- pairs]
  where
    pairs = Set.elems $ cartesianProduct src dst
    src = getMinterms $ toCover srcCover
    dst = getMinterms $ toCover dstCover
    dvars = Map.differenceWith (\a b -> if a == b then Nothing else Just a)

coverTransitionsPath :: (ToCover src, ToCover path, ToCover dst) => src -> path -> dst -> [Minterm]
coverTransitionsPath src path dst = coverTransitionsPath' src' path' [dst'] where
  -- list variables to expand Covers
  variables = getVariables . mergeCovers src $ mergeCovers path dst

  -- trim the path to only contain minterms between src' and dst'
  path' = let
    path'' = Set.delete dst' . getMinterms $ expandCover (mergeCovers src' path) variables
    in Set.fromList [a | (_, a, _) <- filter (\(a, _, _) -> a `Map.isSubmapOf` dist) $
                                      coverDistances path'' dst']

  -- find the closest minterms in src and dst
  (dist, src', dst') = head $ coverDistances
                       (expandCover src variables)
                       (expandCover dst variables)

-- iterate over path set to include nearest minterm to dst path
-- until dst includes the src' minterm
coverTransitionsPath' :: Minterm -> Minterms -> [Minterm] -> [Minterm]
coverTransitionsPath' src path dst
  | src `isCoveredBy` dst = dst
  | null path = error "No path between covers found"
  | otherwise = coverTransitionsPath' src path' dst'
  where
    dst' = new:dst
    path' = Set.fromList [a | (_, _, a) <- filter (\(a, _, _) -> a `Map.isProperSubmapOf` dist) $ coverDistances src path]
    (_, new, _) = head $ coverDistances path dst
    (dist, _, _) = head $ coverDistances src new

unatenessIn :: (ToCover cover) => cover -> VarName -> Unateness
unatenessIn cover var
  | null minterms = NonDependent
  | posUnate && not negUnate = PosUnate
  | negUnate && not posUnate = NegUnate
  | otherwise = NonUnate
  where
    minterms = Set.filter (Map.member var) . getMinterms . minimiseCover $ toCover cover
    posUnate = all (Map.! var) minterms
    negUnate = all (\x -> not (x Map.! var)) minterms

isPositiveMonotone, isNegativeMonotone, isUnate :: (ToCover cover) => cover -> Bool
isPositiveMonotone = all (== PosUnate) . (\x -> Set.map (x `unatenessIn`) $ getVariables x) .
                     minimiseCover . toCover
isNegativeMonotone = all (== NegUnate) . (\x -> Set.map (x `unatenessIn`) $ getVariables x) .
                     minimiseCover . toCover
isUnate = notElem NonUnate . (\x -> Set.map (x `unatenessIn`) $ getVariables x) .
          minimiseCover . toCover
