{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
module Data.Logic.Expression.BoolExpr
  (BoolExpr'(..),
   BoolExpr) where

import Prelude
import Data.Bits
import Data.Logic.Expression.Core
import qualified Data.Set as Set

data BoolExpr' vt = Var vt
                 | T
                 | Not (BoolExpr' vt)
                 | And (BoolExpr' vt) (BoolExpr' vt)
                 | Or  (BoolExpr' vt) (BoolExpr' vt)
                 | Xor (BoolExpr' vt) (BoolExpr' vt) deriving (Eq, Ord)

type BoolExpr = BoolExpr' String

instance Functor BoolExpr' where
  fmap f (Var a) = Var $ f a
  fmap f (Not a) = Not $ f <$> a
  fmap f (And a b) = And (f <$> a) (f <$> b)
  fmap f (Or a b) = Or (f <$> a) (f <$> b)
  fmap f (Xor a b) = Xor (f <$> a) (f <$> b)
  fmap _ T = T

instance (Ord vt) => Bits (BoolExpr' vt) where
  complement (Not a) = a
  complement a       = Not a
  
  (Not T) .&. b       = Not T
  b       .&. (Not T) = Not T
  T       .&. b       = b
  a       .&. T       = a
  a       .&. b           = And a b

  T       .|. b       = T
  a       .|. T       = T
  (Not T) .|. b       = b
  a       .|. (Not T) = a
  a       .|. b       = Or a b

  T       `xor` b       = Not b
  a       `xor` T       = Not a
  (Not T) `xor` b       = b
  a       `xor` (Not T) = a
  a       `xor` b       = Xor a b

  shift x _ = x
  rotate x _ = x

  bit _ = T

  bitSize _ = 1
  bitSizeMaybe _ = Nothing
  isSigned _ = False
  popCount a = length $ onSet a $ variables a
--  testBit i = evalSet $ stimuli' (variables a) i where
--    stimuli' [] i res =
--    stimuli' x:xs i res = 

instance (Ord vt) => LogicExpression BoolExpr' vt where
  eval e lookup' = eval' e where
    eval' (T) = complement $ zeroBits
    eval' (Var v) =  lookup' v
    eval' (Not a) = (complement . eval') a
    eval' (And a b) = (eval' a) .&. (eval' b)
    eval' (Or a b) = (eval' a) .|. (eval' b)
    eval' (Xor a b) = (eval' a) `xor` (eval' b)

  variables expr = variables' expr Set.empty
    where
      variables' (T)   xs = xs
      variables' (Var x)   xs = Set.insert x xs
      variables' (Not a)   xs = variables' a xs
      variables' (And a b) xs = Set.union (variables' a Set.empty) (variables' b xs)
      variables' (Or  a b) xs = Set.union (variables' a Set.empty) (variables' b xs)
      variables' (Xor a b) xs = Set.union (variables' a Set.empty) (variables' b xs)

  simplify e
    | isTautology e = complement $ zeroBits
    | isContradiction e = zeroBits
    | otherwise = simplify' e
    where
      simplify' (Not (Not e)) = simplify e
      simplify' (Or e1 e2)
        | isTautology $ e1 --> e2  = simplify e2
        | isTautology $ e2 --> e1  = simplify e1
        | otherwise = simplify e1 .|. simplify e2
      simplify' (And e1 e2)
        | isTautology $ e1 --> e2  = simplify e1
        | isTautology $ e2 --> e1  = simplify e2
        | otherwise = simplify e1 .&. simplify e2
      simplify' e = e
    
  
instance (Ord vt) => NNFExpression BoolExpr' vt where
  toNNF = simplify . toNNF' . simplify where
    toNNF' e@T         = e
    toNNF' e@(Not T)   = e
    toNNF' e@(Var _)       = e
    toNNF' e@(Not (Var _)) = e
    toNNF' (Not (Not e))   = toNNF' e

    toNNF' (And e1 e2)       = toNNF' e1 .&. toNNF' e2
    toNNF' (Not (And e1 e2)) = toNNF' $ complement e1 .|. complement e2

    toNNF' (Or e1 e2)       = toNNF' e1 .|. toNNF' e2
    toNNF' (Not (Or e1 e2)) = toNNF' $ complement e1 .&. complement e2

    toNNF' (Xor e1 e2)       = toNNF' $ (e1 .&. complement e2) .|. (complement e1 .&. e2)
    toNNF' (Not (Xor e1 e2)) = toNNF' $ (e1 .&. e2) .|. (complement e1 .&. complement e2)

instance (Ord vt) => DNFExpression BoolExpr' vt where
  toDNF = simplify . toDNF' . toNNF where
    toDNF' (And e1 e2) = toDNF' e1 `dist` toDNF' e2
    toDNF' (Or e1 e2) = toDNF' e1 .|. toDNF' e2
    toDNF' e = e

    dist (Or e11 e12) e2 = (e11 `dist` e2) .|. (e12 `dist` e2)
    dist e1 (Or e21 e22) = (e1 `dist` e21) .|. (e1 `dist` e22)
    dist e1 e2 = e1 .&. e2

instance (Ord vt) => CNFExpression BoolExpr' vt where
  toCNF = simplify . toCNF' . toNNF where
    toCNF' (Or e1 e2) = toCNF' e1 `dist` toCNF' e2
    toCNF' (And e1 e2) = toCNF' e1 .&. toCNF' e2
    toCNF' e = e

    dist (And e11 e12) e2 = (e11 `dist` e2) .&. (e12 `dist` e2)
    dist e1 (And e21 e22) = (e1 `dist` e21) .&. (e1 `dist` e22)
    dist e1 e2 = e1 .|. e2


instance Show BoolExpr where
  show = show' where
    show' e@(T) = show0 e
    show' e@(Var _) = show0 e
    show' e@(Not _) = show1 e
    show' e@(And _ _) = show2 e
    show' e@(Or _ _) = show3 e
    show' e@(Xor _ _) = show4 e
    
    show0 (T) = "1"
    show0 (Var a) = a
    show0 e = "(" ++ show' e ++ ")"
    
    show1 (Not T) = "0"
    show1 (Not a) = '~' : show1 a
    show1 e = show0 e
    
    show2 (And a b) = show2 a ++ "&" ++ show2 b
    show2 e = show1 e
    
    show3 (Or a b) = show3 a ++ "|" ++ show3 b
    show3 e = show2 e
    
    show4 (Xor a b) = show4 a ++ "^" ++ show4 b
    show4 e = show3 e

