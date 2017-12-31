{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
module Data.Logic.Expression.BoolExpr
  (BoolExpr(..)) where

import Prelude hiding (not, (&&), (||))
import Data.Algebra.Boolean
import Data.Logic.Expression.Core
import qualified Data.Set as S

data BoolExpr vt = Var vt
                 | T
                 | Not (BoolExpr vt)
                 | And (BoolExpr vt) (BoolExpr vt)
                 | Or  (BoolExpr vt) (BoolExpr vt)
                 | Xor (BoolExpr vt) (BoolExpr vt) deriving (Eq, Ord, Show)

instance Functor BoolExpr where
  fmap f (Var a) = Var $ f a
  fmap f (Not a) = Not $ f <$> a
  fmap f (And a b) = And (f <$> a) (f <$> b)
  fmap f (Or a b) = Or (f <$> a) (f <$> b)
  fmap f (Xor a b) = Xor (f <$> a) (f <$> b)
  fmap _ T = T

instance Boolean (BoolExpr vt) where
  true = T
  false = not $ true

  not (Not a) = a
  not a       = Not a
  
  (Not T) && b       = Not T
  b       && (Not T) = Not T
  T       && b       = b
  a       && T       = a
  a       && b           = And a b

  T       || b       = T
  a       || T       = T
  (Not T) || b       = b
  a       || (Not T) = a
  a       || b       = Or a b

  T       `xor` b       = Not b
  a       `xor` T       = Not a
  (Not T) `xor` b       = b
  a       `xor` (Not T) = a
  a       `xor` b       = Xor a b
  
  a <--> b = not $ a `xor` b
  a  --> b = not a || b


instance (Ord vt) => LogicExpression BoolExpr vt where
  eval e lookup' = eval' e where
    eval' (T) = true
    eval' (Var v) =  lookup' v
    eval' (Not a) = (not . eval') a
    eval' (And a b) = (eval' a) && (eval' b)
    eval' (Or a b) = (eval' a) || (eval' b)
    eval' (Xor a b) = (eval' a) `xor` (eval' b)

  variables expr = variables' expr S.empty
    where
      variables' (T)   xs = xs
      variables' (Var x)   xs = S.insert x xs
      variables' (Not a)   xs = variables' a xs
      variables' (And a b) xs = S.union (variables' a S.empty) (variables' b xs)
      variables' (Or  a b) xs = S.union (variables' a S.empty) (variables' b xs)
      variables' (Xor a b) xs = S.union (variables' a S.empty) (variables' b xs)

  simplify e
    | isTautology e = true
    | isContradiction e = false
    | otherwise = simplify' e
    where
      simplify' (Not (Not e)) = simplify e
      simplify' (Or e1 e2)
        | isTautology $ e1 --> e2  = simplify e2
        | isTautology $ e2 --> e1  = simplify e1
        | otherwise = simplify e1 || simplify e2
      simplify' (And e1 e2)
        | isTautology $ e1 --> e2  = simplify e1
        | isTautology $ e2 --> e1  = simplify e2
        | otherwise = simplify e1 && simplify e2
      simplify' e = e
    
  
instance (Ord vt) => NNFExpression BoolExpr vt where
  toNNF = toNNF' . simplify where
    toNNF' e@T         = e
    toNNF' e@(Not T)   = e
    toNNF' e@(Var _)       = e
    toNNF' e@(Not (Var _)) = e
    toNNF' (Not (Not e))   = toNNF e

    toNNF' (And e1 e2)       = toNNF e1 && toNNF e2
    toNNF' (Not (And e1 e2)) = toNNF $ not e1 || not e2

    toNNF' (Or e1 e2)       = toNNF e1 || toNNF e2
    toNNF' (Not (Or e1 e2)) = toNNF $ not e1 && not e2

    toNNF' (Xor e1 e2)       = toNNF $ (e1 && not e2) || (not e1 && e2)
    toNNF' (Not (Xor e1 e2)) = toNNF $ (e1 && e2) || (not e1 && not e2)

instance (Ord vt) => DNFExpression BoolExpr vt where
  toDNF = simplify . toDNF' . toNNF where
    toDNF' (And e1 e2) = toDNF' e1 `dist` toDNF' e2
    toDNF' (Or e1 e2) = toDNF' e1 || toDNF' e2
    toDNF' e = e

    dist (Or e11 e12) e2 = (e11 `dist` e2) || (e12 `dist` e2)
    dist e1 (Or e21 e22) = (e1 `dist` e21) || (e1 `dist` e22)
    dist e1 e2 = e1 && e2
