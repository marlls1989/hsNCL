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
   true,
   false,
   evalSet,
   (-->),
   (<-->),
   (\/),
   (<\/>),
   (<>),
   LogicExpression (..),
   NNFExpression (..),
   DNFExpression (..),
   CNFExpression (..),
   VarSet) where

import Prelude
import Data.Logic.TriState
import Data.Maybe
import Data.List
import Data.Bits
import Control.Monad.State
import Control.Monad.Extra
import qualified Data.Set as Set

type VarSet vt = (Set.Set vt, Set.Set vt)

(<-->), (-->) :: (Bits a) => a -> a -> a
a <--> b = complement $ a `xor` b
a  --> b = complement $ a .|. b

(\/), (<\/>), (<>) :: (Ord vt) => VarSet vt -> VarSet vt -> VarSet vt
(a, a') \/ (b, b') = (a Set.\\ b, a' Set.\\ b')
(a, b) <> (a', b') = (Set.union a a', Set.union b b')
a <\/> b = (a \/ b) <> (b \/ a)

true, false :: (Bits a) => a
false = zeroBits
true = complement $ zeroBits

evalSet :: (LogicExpression expr, Ord vt) => expr -> VarSet vt -> TriStateLogic
evalSet e = eval e . varValInSet


class (Bits expr) => LogicExpression expr where
  eval :: (Bits b) => expr -> (vt -> b) -> b
  variables :: (Ord vt) => expr -> [vt]
  simplify :: expr -> expr
  simplify = id

class (LogicExpression expr) => NNFExpression expr where
  toNNF :: expr -> expr 

class (LogicExpression expr) => DNFExpression expr where
  toDNF :: expr-> expr

class (LogicExpression expr) => CNFExpression expr where
  toCNF :: expr -> expr

varValInSet :: (Ord vt) => VarSet vt -> vt -> TriStateLogic
varValInSet (t, f) var
  | Set.member var t = true
  | Set.member var f = false
  | otherwise        = Nothing


stimuli :: (Ord vt) => [vt] -> [VarSet vt]
stimuli v = [(x, complement x) | x <- (stimuli' vars [Set.empty])]
  where
    vars = Set.fromList v
    complement term = Set.difference vars term
    stimuli' x xs
      | Set.null x = xs
      | otherwise = stimuli' (Set.drop 1 x) $ ((Set.insert $ Set.elemAt 0 x) <$> xs) ++ xs


onSet :: (LogicExpression expr, Ord vt) => expr -> [vt] -> [VarSet vt]
onSet exp vars = fst <$> (filter ((==) (Just True) . snd) $ values exp vars)

offSet :: (LogicExpression expr, Ord vt) => expr -> [vt] -> [VarSet vt]
offSet exp vars = fst <$> (filter ((==) (Just False) . snd) $ values exp vars)

undefSet :: (LogicExpression expr, Ord vt) => expr -> [vt] -> [VarSet vt]
undefSet exp vars = fst <$> (filter ((==) (Nothing) . snd) $ values exp vars)

areEquivalent :: (LogicExpression expr) => [expr] -> Bool
areEquivalent [] = true
areEquivalent (x:xs)
  | not $ null xs = fromMaybe False . andM $ snd <$> concatMap values' exprs
  | otherwise = true where
      values' exp = values exp $ variables exp
      exprs = (<--> x) <$> xs

values :: (LogicExpression expr, Ord vt) => expr -> [vt] -> [(VarSet vt, TriStateLogic)]
values exp vars = eval' <$> vals where
  vals = stimuli vars
  eval' x = (x, evalSet exp x)

isTautology :: (LogicExpression expr) => expr -> Bool
isTautology exp = fromMaybe False . andM $ snd <$> (values exp $ variables exp)

isContradiction :: (LogicExpression expr) => expr -> Bool
isContradiction exp = fromMaybe False . notM . orM $ snd <$> (values exp $ variables exp)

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
  pred x = ((Set.size $ fst x) <= 1) && ((Set.size $ snd x) <= 1)
  nSet x xs = foldl (\/) x (filter pred ((<\/> x) <$> xs))
  min' [] res = Set.filter (\x -> x /= (Set.empty, Set.empty)) res
  min' (x:xs) res = min' xs $ Set.union res $ Set.singleton (nSet x xs)

