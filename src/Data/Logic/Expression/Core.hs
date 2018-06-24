{-# LANGUAGE CPP #-}
module Data.Logic.Expression.Core
  (module Data.Logic.TriState
  , areEquivalent
  , isTautology
  , isContradiction
  , stimuli
  , values
  , LogicExpression (..)
  , NNFExpression (..)
  , DNFExpression (..)
  , CNFExpression (..)
  , VarMap
  , VarSet
  , VarName
  , Minterm
  , Minterms) where

import           Control.Monad.State
import           Data.List
import           Data.Logic.TriState
import           Data.Map.Strict     (Map)
import qualified Data.Map.Strict     as Map
import           Data.Set            (Set)
import qualified Data.Set            as Set
import           Data.Text           (Text)
import qualified Data.Text           as Text

type VarName = Text

type VarMap ot = Map VarName ot
type VarSet = Set VarName

type Minterm = VarMap Bool
type Minterms = Set Minterm

class (Bits expr) => LogicExpression expr where
  evalLE :: (Bits b) => expr -> VarMap b -> Maybe b
  variables :: expr -> VarSet
  defineVar :: VarName -> expr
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
isTautology exp = foldr (liftM2 (&&)) (Just True) $ snd <$> values exp (variables exp)

isContradiction :: (LogicExpression expr) => expr -> Maybe Bool
isContradiction exp = fmap not $ foldr (liftM2 (||)) (Just False) $ snd <$> values exp (variables exp)
