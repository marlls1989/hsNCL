{-# LANGUAGE MultiParamTypeClasses #-}

module Data.Logic.Expression.Core
  (onSet,
   offSet,
   areEquivalent,
   isTautology,
   isContradiction,
   LogicExpression (..),
   NNFExpression (..),
   DNFExpression (..),
   CNFExpression (..)) where

import Prelude hiding (not, (&&), (||), all, and, or)
import Data.Algebra.Boolean
import qualified Data.Set as S

type VarSet vt = (S.Set vt)

class (Boolean (expr vt), Ord vt) => LogicExpression expr vt where
  evalSet :: expr vt -> VarSet vt -> Bool
  evalSet e = eval e . flip S.member

  eval :: (Boolean b) => expr vt -> (vt -> b) -> b
  variables :: expr vt -> VarSet vt
  simplify :: expr vt -> expr vt

class (LogicExpression expr vt) => NNFExpression expr vt where
  toNNF :: expr vt -> expr vt

class (NNFExpression expr vt) => DNFExpression expr vt where
  toDNF :: expr vt -> expr vt

class (LogicExpression expr vt) => CNFExpression expr vt where
  toCNF :: expr vt -> expr vt


stimuli :: (Ord vt) => VarSet vt -> [VarSet vt]
stimuli vars = stimuli' vars [S.empty]
  where
    stimuli' x xs
      | S.null x = xs
      | otherwise = stimuli' (S.drop 1 x) $ ((S.insert $ S.elemAt 0 x) <$> xs) ++ xs
    

onSet :: (LogicExpression expr vt, Ord vt) => expr vt -> [VarSet vt]
onSet exp = filter (evalSet exp) inputs where
  inputs = stimuli $ variables exp

offSet :: (LogicExpression expr vt, Ord vt) => expr vt -> [VarSet vt]
offSet exp = filter (not . evalSet exp) inputs where
  inputs = stimuli $ variables exp

areEquivalent :: (LogicExpression expr vt) => [expr vt] -> Bool
areEquivalent es = and $ (snd <$> values exp) where
  exp = foldl (<-->) true es 


values :: (LogicExpression expr vt) => expr vt -> [(VarSet vt, Bool)]
values exp = eval' <$> vals where
  vals = stimuli $ variables exp
  eval' x = (x, evalSet exp x)

isTautology :: (LogicExpression expr vt) => expr vt -> Bool
isTautology exp = and $ snd <$> values exp

isContradiction :: (LogicExpression expr vt) => expr vt -> Bool
isContradiction e = not . or $ snd <$> values e
