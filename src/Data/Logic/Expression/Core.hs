module Data.Logic.Expression.Core
  (onSet,
   offSet,
   undefSet,
   areEquivalent,
   isTautology,
   isContradiction,
   stimuli,
   values,
   minimizeSet,
   LogicExpression (..),
   NNFExpression (..),
   DNFExpression (..),
   CNFExpression (..),
   VarMap,
   VarSet) where

import Data.Logic.TriState
import Control.Monad.State
import Data.List
import qualified Data.Set as Set
import qualified Data.Map.Strict as Map

type VarMap ot = Map.Map String ot
type VarSet = Set.Set String

class (Bits expr) => LogicExpression expr where
  evalLE :: (Bits b) => expr -> VarMap b -> Maybe b
  variables :: expr -> VarSet
  defineVar :: String -> expr
  simplify :: expr -> expr
  simplify = id

class (LogicExpression expr) => NNFExpression expr where
  toNNF :: expr -> expr

class (LogicExpression expr) => DNFExpression expr where
  toDNF :: expr-> expr

class (LogicExpression expr) => CNFExpression expr where
  toCNF :: expr -> expr

stimuli :: VarSet -> [VarMap Bool]
stimuli vars = [Map.fromList [(y, Set.member y x) | y <- vs] | x <- (stimuli' vars [Set.empty])]
  where
    vs = Set.elems vars
    stimuli' x xs
      | Set.null x = xs
      | otherwise = stimuli' (Set.drop 1 x) $ ((Set.insert $ Set.elemAt 0 x) <$> xs) ++ xs


onSet :: (LogicExpression expr) => expr -> VarSet -> [VarMap Bool]
onSet exp vars = fst <$> (filter ((==) (Just True) . snd) $ values exp vars)

offSet :: (LogicExpression expr) => expr -> VarSet -> [VarMap Bool]
offSet exp vars = fst <$> (filter ((==) (Just False) . snd) $ values exp vars)

undefSet :: (LogicExpression expr) => expr -> VarSet -> [VarMap Bool]
undefSet exp vars = fst <$> (filter ((==) (Nothing) . snd) $ values exp vars)

areEquivalent :: (LogicExpression expr) => [expr] -> Bool
areEquivalent [] = True
areEquivalent (x:xs)
  | not $ null xs = fromMaybe False $ andB $ snd <$> concatMap values' exprs
  | otherwise = True where
      values' :: LogicExpression e => e -> [(VarMap Bool, Maybe Bool)]
      values' exp = values exp $ variables exp
      exprs = (<--> x) <$> xs

values :: (LogicExpression expr) => expr -> VarSet -> [(VarMap Bool, Maybe Bool)]
values exp vars = eval' <$> vals where
  vals = stimuli vars
  eval' x = (x, evalLE exp x)

isTautology :: (LogicExpression expr) => expr -> Bool
isTautology exp = fromMaybe False . andB $ snd <$> (values exp $ variables exp)

isContradiction :: (LogicExpression expr) => expr -> Bool
isContradiction exp = fromMaybe False . anyB complement $ snd <$> (values exp $ variables exp)

minimizeSet :: [VarMap Bool] -> [VarMap Bool]
minimizeSet set = setToMap <$> (Set.elems $ evalState (minimize' $ mapToSet set) Set.empty) where
  mapToSet :: [VarMap Bool] -> [(Set.Set String, Set.Set String)]
  mapToSet m = (\(x,y) -> (Map.keysSet x, Map.keysSet y)) . Map.partition id <$> m
  setToMap (x,y) = Map.fromSet (\k -> Set.member k x) $ Set.union x y
  minimize' :: [(Set.Set String, Set.Set String)] -> State (Set.Set (Set.Set String, Set.Set String)) (Set.Set (Set.Set String, Set.Set String))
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
