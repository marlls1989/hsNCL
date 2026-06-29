{-# LANGUAGE CPP #-}

{-| The logic-expression abstraction shared by every representation, plus the core
type synonyms used throughout the toolset.

The 'LogicExpression' class abstracts over /any/ Boolean representation (concretely
@BoolExpr@ from "Data.Logic.Expression.BoolExpr" and @Cover@ from
"Data.Logic.Cover.Core") that can be evaluated, queried for its variables, and
simplified. The
'NNFExpression'\/'DNFExpression'\/'CNFExpression' subclasses add the normal-form
rewrites. The module also offers stimulus enumeration ('stimuli', 'values') and the
equivalence\/tautology\/contradiction tests built on it.

The type synonyms — 'VarMap', 'VarSet', 'Minterm', 'Minterms' — are the common
currency of the whole library: a 'Minterm' is one assignment of input pins, and a
'Minterms' set is a cover's body. -}
module Data.Logic.Expression.Core
  ( module Data.Logic.TriState,
    areEquivalent,
    isTautology,
    isContradiction,
    stimuli,
    values,
    powerSet,
    LogicExpression (..),
    NNFExpression (..),
    DNFExpression (..),
    CNFExpression (..),
    VarMap,
    VarSet,
    Minterm,
    Minterms,
  )
where

import Data.Logic.TriState
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- | A map from variable (pin) name to some payload @ot@.
type VarMap ot = Map String ot

-- | A set of variable (pin) names.
type VarSet = Set String

-- | One assignment of variables to Boolean values — a single cube\/row. A partial
--   map: variables absent from the map are unconstrained (don't-care) in the cube.
type Minterm = VarMap Bool

-- | A set of 'Minterm's — the body of a 'Data.Logic.Cover.Core.Cover'.
type Minterms = Set Minterm

-- | A representation of a Boolean function. The 'Bits' superclass supplies the
--   @.&.@\/@.|.@\/@complement@ algebra; this class adds evaluation and metadata.
class (Bits expr) => LogicExpression expr where
  -- | Evaluate the expression under a (possibly partial) tri-state assignment,
  --   yielding @Nothing@ where the result is undefined.
  evalLE :: (Bits b) => expr -> VarMap b -> Maybe b
  -- | The set of variable names the expression depends on.
  variables :: expr -> VarSet
  -- | Construct the expression that is exactly the named variable.
  defineVar :: String -> expr
  -- | Simplify\/minimise the expression. Defaults to identity; @BoolExpr@
  --   overrides it with cover minimisation.
  simplify :: expr -> expr
  simplify = id

-- | Logic Expression Negative Normal Form normalisation function
class (LogicExpression expr) => NNFExpression expr where
  toNNF :: expr -> expr

-- | Logic Expression Distributive Normal Form normalisation function
class (LogicExpression expr) => DNFExpression expr where
  toDNF :: expr -> expr

-- | Logic Expression Commutative Normal Form normalisation function
class (LogicExpression expr) => CNFExpression expr where
  toCNF :: expr -> expr

-- | Returns a [VarMap Bool] with all possible combinations Boolean combinations of a VarSet
-- | eg. stimuli $ Set.fromList ["a", "b"] = [ Map.fromList [("a", False), ("b", False)]
-- |                                         , Map.fromList [("a", True),  ("b", False)]
-- |                                         , Map.fromList [("a", False), ("b", True)]
-- |                                         , Map.fromList [("a", True),  ("b", True)] ]
stimuli :: VarSet -> [VarMap Bool]
stimuli vars = [Map.fromList [(y, Set.member y x) | y <- vs] | x <- stimuli']
  where
    vs = Set.elems vars
    stimuli' = Set.toList $ powerSet vars

#if MIN_VERSION_containers(0,5,11)
powerSet = Set.powerSet
#else
powerSet :: (Ord a) => Set a -> Set (Set a)
powerSet s
  | Set.null s = Set.singleton Set.empty
  | otherwise = let
      (x, xs) = Set.deleteFindMin s
      pxs     = powerSet xs
    in Set.map (Set.insert x) pxs `Set.union` pxs
#endif

-- | True when all expressions in the list agree on every assignment (pairwise
--   equivalence via @<-->@ over the enumerated stimuli).
areEquivalent :: (LogicExpression expr) => [expr] -> Bool
areEquivalent [] = True
areEquivalent xs = and $ fromMaybe False . snd <$> concatMap values' exprs
  where
    values' exp = values exp $ variables exp
    exprs = liftA2 (<-->) xs xs

-- | The expression's value at every assignment over the given variables: pairs of
--   (assignment, tri-state result).
values :: (LogicExpression expr) => expr -> VarSet -> [(VarMap Bool, Maybe Bool)]
values exp vars = eval' <$> vals
  where
    vals = stimuli vars
    eval' x = (x, evalLE exp x)

-- | @Just True@ if the expression is true on every assignment, @Just False@ if not;
--   @Nothing@ if any assignment is undefined (tri-state: a tautology must be
--   defined everywhere).
isTautology :: (LogicExpression expr) => expr -> Maybe Bool
isTautology exp = foldr (liftA2 (&&)) (Just True) $ snd <$> values exp (variables exp)

-- | @Just True@ if the expression is false on every assignment; the tri-state dual
--   of 'isTautology'.
isContradiction :: (LogicExpression expr) => expr -> Maybe Bool
isContradiction exp = fmap not $ foldr (liftA2 (||)) (Just False) $ snd <$> values exp (variables exp)
