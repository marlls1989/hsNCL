{-# LANGUAGE MultiParamTypeClasses #-}

module Data.Logic.Expression.Core
  (onSet,
   offSet,
   undefSet,
   areEquivalent,
   isTautology,
   isContradiction,
   stimuli,
   values,
   varValInSet,
   minimizeSet,
   LogicExpression (..),
   NNFExpression (..),
   DNFExpression (..),
   CNFExpression (..),
   VarSet) where

import Prelude hiding (not, (&&), (||), all, and, or)
import Data.Algebra.Boolean
import Data.Logic.TriState
import Data.Maybe
import Data.List hiding (and, or)
import Control.Monad.State
import qualified Data.Set as Set

type VarSet vt = (Set.Set vt, Set.Set vt)

class (Boolean (expr vt), Ord vt) => LogicExpression expr vt where
  evalSet :: expr vt -> VarSet vt -> TriStateLogic
  evalSet e = eval e . varValInSet

  eval :: (Boolean b) => expr vt -> (vt -> b) -> b
  variables :: expr vt -> Set.Set vt
  simplify :: expr vt -> expr vt

class (LogicExpression expr vt) => NNFExpression expr vt where
  toNNF :: expr vt -> expr vt

class (LogicExpression expr vt) => DNFExpression expr vt where
  toDNF :: expr vt -> expr vt

class (LogicExpression expr vt) => CNFExpression expr vt where
  toCNF :: expr vt -> expr vt

varValInSet :: (Ord vt) => VarSet vt -> vt -> Maybe Bool
varValInSet (t, f) var
  | Set.member var t = Just True
  | Set.member var f = Just False
  | otherwise        = Nothing


stimuli :: (Ord vt) => Set.Set vt -> [VarSet vt]
stimuli vars = [(x, complement x) | x <- (stimuli' vars [Set.empty])]
  where
    complement term = Set.difference vars term
    stimuli' x xs
      | Set.null x = xs
      | otherwise = stimuli' (Set.drop 1 x) $ ((Set.insert $ Set.elemAt 0 x) <$> xs) ++ xs


onSet :: (LogicExpression expr vt) => expr vt -> Set.Set vt -> [VarSet vt]
onSet exp vars = minimizeSet $ fst <$> (filter ((==) (Just True) . snd) $ values exp vars)

offSet :: (LogicExpression expr vt) => expr vt -> Set.Set vt -> [VarSet vt]
offSet exp vars = minimizeSet $ fst <$> (filter ((==) (Just False) . snd) $ values exp vars)

undefSet :: (LogicExpression expr vt) => expr vt -> Set.Set vt-> [VarSet vt]
undefSet exp vars = minimizeSet $ fst <$> (filter ((==) (Nothing) . snd) $ values exp vars)

areEquivalent :: (LogicExpression expr vt) => [expr vt] -> Bool
areEquivalent [] = true
areEquivalent (x:xs)
  | not $ null xs = fromMaybe False . and $ snd <$> concatMap values' exprs
  | otherwise = true where
      values' exp = values exp $ variables exp
      exprs = (<--> x) <$> xs

values :: (LogicExpression expr vt) => expr vt -> Set.Set vt -> [(VarSet vt, TriStateLogic)]
values exp vars = eval' <$> vals where
  vals = stimuli vars
  eval' x = (x, evalSet exp x)

isTautology :: (LogicExpression expr vt) => expr vt -> Bool
isTautology exp = fromMaybe False . and $ snd <$> (values exp $ variables exp)

isContradiction :: (LogicExpression expr vt) => expr vt -> Bool
isContradiction exp = fromMaybe False . not . or $ snd <$> (values exp $ variables exp)

minimizeSet :: (Ord vt) => [VarSet vt] -> [VarSet vt]
minimizeSet set = Set.elems $ evalState (minimize' set) Set.empty where
  minimize' :: (Ord vt) => [VarSet vt] -> State (Set.Set (VarSet vt)) (Set.Set (VarSet vt))
  minimize' vars = do
    s <- get
    a <- return $ min' (sort vars) Set.empty
    if s == a
      then return a
      else do
        put a
        minimize' $ Set.elems a
  
  sort = sortOn (\(a, b) -> negate (Set.size a + Set.size b))
  (a, a') \\ (b, b') = (a Set.\\ b, a' Set.\\ b')
  union (a, b) (a', b') = (Set.union a a', Set.union b b')
  a <\\> b = union (a \\ b) (b \\ a)
  pred x = ((Set.size $ fst x) <= 1) && ((Set.size $ snd x) <= 1)
  nSet x xs = foldl (\\) x (filter pred ((<\\> x) <$> xs))
  min' [] res = Set.filter (\x -> x /= (Set.empty, Set.empty)) res
  min' (x:xs) res = min' xs $ Set.union res $ Set.singleton (nSet x xs)

