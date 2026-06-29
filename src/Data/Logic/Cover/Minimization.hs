{-# LANGUAGE CPP #-}
{-| Cover minimisation, maximisation, and the cover-distance machinery.

This is the algorithmic workhorse of the library. It provides three families of
operation over 'Cover's (sets of 'Minterm' cubes):

  * __Minimisation__ ('minimizeCover' \/ 'minimiseCover', alias
    'brutalMinimizeCover'): a brute-force Quine–McCluskey adjacency merge that
    repeatedly merges minterms differing in a single variable and drops the cubes
    thereby subsumed, until a fixpoint is reached. It is /not/ a full Espresso
    minimiser — see the @-- Need to implement Espresso@ note below.

  * __Maximisation / expansion__ ('maximizeCover' \/ 'maximiseCover',
    'expandCover'): the inverse direction — any variable absent from a cube is
    split into both polarities, expanding cubes into their full canonical
    (one-variable-per-literal) minterm form.

  * __Transition paths__ ('coverDistances', 'coverTransitionsPath'): build a
    single-variable-at-a-time walk from a source cover to a destination cover
    through an intermediate cover (usually the undefined cover). This is the
    backbone of NCL arc-stimulus (prevector) generation in the executables.

British and American spellings are exported as aliases throughout
(@minimise@\/@minimize@, @maximise@\/@maximize@); they are the same function.
'GHC.RULES' pragmas assert the idempotence of the minimise\/maximise\/expand
operations so the optimiser can collapse repeated applications. -}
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
-- | Minimise a cover to a (locally) smaller equivalent one. Currently an alias
--   for the brute-force 'brutalMinimizeCover'; the comment above marks the
--   intent to replace it with a proper Espresso implementation.
--   @minimiseCover@ is the British-spelling alias.
minimizeCover, minimiseCover :: (ToCover cover) => cover -> cover
minimizeCover = brutalMinimizeCover
minimiseCover = minimizeCover
{-# INLINE minimizeCover #-}
{-# INLINE minimiseCover #-}

-- | Brute-force Quine–McCluskey cover minimisation. Converts to a 'Cover', runs
--   the 'brutalMinimize' fixpoint over its minterms, then rebuilds the variable
--   set from the surviving cubes. Idempotent (asserted by the @bruMinCov@ RULE).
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

-- | The minimisation fixpoint, run in a @'State' 'Minterms'@ that remembers the
--   previous iteration. Each step applies 'mergeMinterms' (combine adjacent
--   cubes) followed by 'reduceMinterms' (drop subsumed cubes); iteration stops
--   once a step leaves the minterm set unchanged.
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

-- | One Quine–McCluskey merge pass: group cubes by containment of their key
--   sets, and for any pair differing in exactly one variable emit the merged
--   cube with that variable dropped (the adjacency rule @x*a + x*!a = x@). The
--   original cubes are retained; 'reduceMinterms' later removes the subsumed
--   ones.
mergeMinterms :: Minterms -> Minterms
mergeMinterms = Set.fromList . concatMap merge' .
                groupBy (Set.isSubsetOf `on` Map.keysSet) .
                sortOn (negate . Map.size) . Set.elems where
  merge' [] = []
  merge' (x:xs) = let
    diffs = Map.differenceWith (\a b -> if a == b then Nothing else Just a) x <$> xs
    reduced = (x Map.\\) <$> filter (\a -> Map.size a == 1) diffs
    in x : reduced ++ merge' xs

-- | Remove redundant cubes: working from the largest cubes down, drop any cube
--   that is a superset (submap) of a cube already kept, since the smaller, more
--   general cube already covers it.
reduceMinterms :: Minterms -> Minterms
reduceMinterms = let
  sortMinterms = sortOn (negate . Map.size) . Set.toList
  reduceMinterms' :: Minterm -> [Minterm] -> [Minterm]
  reduceMinterms' x ys = if any (`Map.isSubmapOf` x) ys then ys else x:ys
  in Set.fromList . foldr reduceMinterms' [] . sortMinterms

{-# INLINE[1] maximizeCover #-}
{-# INLINE maximiseCover #-}
-- | Maximise (fully expand) a cover: split every cube over the cover's own
--   variable set into canonical minterms, so each surviving cube assigns every
--   variable. The inverse direction to 'minimizeCover'. @maximiseCover@ is the
--   British-spelling alias. Idempotent (asserted by the @maximize@ RULE).
maximizeCover, maximiseCover :: (ToCover cover) => cover -> cover
maximiseCover = maximizeCover
maximizeCover = fromCover . maximizeCover' . toCover
  where
    maximizeCover' c@Cover{getVariables=variables} = expandCover' (getMinterms c) variables

-- | Expand a cover over an /explicit/ variable set: any variable in the set that
--   is absent from a cube is split into both its True and False forms. Unlike
--   'maximizeCover' (which uses the cover's intrinsic variables) this lets the
--   caller widen a cover to a larger context. Idempotent for a fixed @VarSet@.
expandCover :: (ToCover cover) => cover -> VarSet -> Cover
expandCover cover = expandCover' (getMinterms $ toCover cover)

{-# INLINE[1] expandCover #-}
{-# RULES
"maximize/maximize" forall c . maximizeCover (maximizeCover c) = maximizeCover c
"expandCov/expandCov" forall (c :: Cover) v . expandCover (expandCover c v) v = expandCover c v
"expandMin/expandMin" forall (c :: Minterms) v . expandCover (expandCover c v) v = expandCover c v
"expandMinL/expandMinL" forall (c :: [Minterm]) v . expandCover (expandCover c v) v = expandCover c v
#-}

-- | Worker for 'expandCover'\/'maximizeCover': for each variable in the set, map
--   every cube to one or two cubes (both polarities of the variable if it is
--   currently unassigned, otherwise the cube unchanged).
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
--
--   For every (source minterm, destination minterm) pair it returns a triple
--   @(diff, src, dst)@ where @diff@ holds exactly the variables on which the two
--   minterms disagree (so @Map.size diff@ is their Hamming distance). The list is
--   sorted by ascending distance, so @head@ gives a nearest-neighbour pair — the
--   basis of the greedy walk in 'coverTransitionsPath''.
coverDistances :: (ToCover src, ToCover dst) => src -> dst -> [(Minterm, Minterm, Minterm)]
coverDistances srcCover dstCover =
  sortOn (\(a, _, _) -> Map.size a) [(dvars s d, s, d) | (s, d) <- pairs]
  where
    pairs = Set.elems $ cartesianProduct src dst
    src = getMinterms $ toCover srcCover
    dst = getMinterms $ toCover dstCover
    dvars = Map.differenceWith (\a b -> if a == b then Nothing else Just a)

-- | Build a transition path (a sequence of minterms) from a source cover to a
--   destination cover, routed through an intermediate @path@ cover — in NCL arc
--   generation the intermediate is usually the /undefined/ cover, so the walk
--   models a signal returning to NULL between two DATA states.
--
--   It expands all three covers to a common variable set, picks the closest
--   source\/destination minterm pair via 'coverDistances', trims the
--   intermediate cover to the minterms lying between them, and then iterates with
--   'coverTransitionsPath'' to stitch together a single-step-at-a-time path.
--   Throws @"No path between covers found"@ if no such path exists. This is the
--   prevector backbone shared by @genLiberateTemplate@ and @genGEXTArcs@.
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
--
-- | Greedy nearest-neighbour worker for 'coverTransitionsPath'. Accumulates the
--   path in @dst@ (the head being the frontier). Each step takes the path minterm
--   nearest the current frontier, prepends it, and shrinks the remaining @path@ to
--   the minterms strictly closer to the source. Returns once the source is
--   covered by the accumulated path; errors if @path@ is exhausted first.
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

-- | Classify how a (minimised) cover depends on a single variable:
--   'NonDependent' if the variable never appears, 'PosUnate' if it always appears
--   positive, 'NegUnate' if always negated, otherwise 'NonUnate'.
unatenessIn :: (ToCover cover) => cover -> String -> Unateness
unatenessIn cover var
  | null minterms = NonDependent
  | posUnate && not negUnate = PosUnate
  | negUnate && not posUnate = NegUnate
  | otherwise = NonUnate
  where
    minterms = Set.filter (Map.member var) . getMinterms . minimiseCover $ toCover cover
    posUnate = all (Map.! var) minterms
    negUnate = all (\x -> not (x Map.! var)) minterms

-- | Monotonicity\/unateness predicates over all variables of a cover (each first
--   minimised). 'isPositiveMonotone': every variable is positive-unate;
--   'isNegativeMonotone': every variable is negative-unate; 'isUnate': no variable
--   is binate. These drive the NCL vs NCL+ pin classification in "Circuit.NCLCell".
isPositiveMonotone, isNegativeMonotone, isUnate :: (ToCover cover) => cover -> Bool
isPositiveMonotone = all (== PosUnate) . (\x -> Set.map (x `unatenessIn`) $ getVariables x) .
                     minimiseCover . toCover
isNegativeMonotone = all (== NegUnate) . (\x -> Set.map (x `unatenessIn`) $ getVariables x) .
                     minimiseCover . toCover
isUnate = notElem NonUnate . (\x -> Set.map (x `unatenessIn`) $ getVariables x) .
          minimiseCover . toCover
