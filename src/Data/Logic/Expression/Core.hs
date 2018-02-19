module Data.Logic.Expression.Core
  (onSet,
   offSet,
   undefSet,
   areEquivalent,
   isTautology,
   isContradiction,
   stimuli,
   values,
   LogicExpression (..),
   NNFExpression (..),
   DNFExpression (..),
   CNFExpression (..),
   VarMap,
   VarSet) where

import Data.Logic.TriState
import Control.Monad.State
import Data.List
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

type VarMap ot = Map String ot
type VarSet = Set String

class (Bits expr) => LogicExpression expr where
  evalLE :: (Bits b) => expr -> VarMap b -> Maybe b
  variables :: expr -> VarSet
  defineVar :: String -> expr
  simplify :: expr -> expr
  simplify = id

-- | Logic Expression Negative Normal Form normalisation function
class (LogicExpression expr) => NNFExpression expr where
  toNNF :: expr -> expr

-- | Logic Expression Distributive Normal Form normalisation function
class (LogicExpression expr) => DNFExpression expr where
  toDNF :: expr-> expr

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
    stimuli' = Set.toList $ Set.powerSet vars


onSet :: (LogicExpression expr) => expr -> VarSet -> [VarMap Bool]
onSet exp vars = fst <$> (filter ((==) (Just True) . snd) $ values exp vars)

offSet :: (LogicExpression expr) => expr -> VarSet -> [VarMap Bool]
offSet exp vars = fst <$> (filter ((==) (Just False) . snd) $ values exp vars)

undefSet :: (LogicExpression expr) => expr -> VarSet -> [VarMap Bool]
undefSet exp vars = fst <$> (filter ((==) (Nothing) . snd) $ values exp vars)

areEquivalent :: (LogicExpression expr) => [expr] -> Bool
areEquivalent [] = True
areEquivalent xs = and $ fromMaybe False . snd <$> concatMap values' exprs where
  values' exp = values exp $ variables exp
  exprs = liftM2 (<-->) xs xs

values :: (LogicExpression expr) => expr -> VarSet -> [(VarMap Bool, Maybe Bool)]
values exp vars = eval' <$> vals where
  vals = stimuli vars
  eval' x = (x, evalLE exp x)

isTautology :: (LogicExpression expr) => expr -> Maybe Bool
isTautology exp = foldr (liftM2 (&&)) (Just True) $ snd <$> (values exp $ variables exp)

isContradiction :: (LogicExpression expr) => expr -> Maybe Bool
isContradiction exp = liftM not $ foldr (liftM2 (||)) (Just False) $ snd <$> (values exp $ variables exp)
