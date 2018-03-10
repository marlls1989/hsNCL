{-# LANGUAGE FlexibleInstances #-}
module Data.Logic.Cover.Expression
  ( onCover
  , offCover
  , undefCover
  , minOnCover
  , minOffCover
  , minUndefCover
  ) where

import Data.Logic.Cover.Core
import Data.Logic.Cover.Minimization
import Data.Logic.Expression.BoolExpr

import Data.Set (Set)
import qualified Data.Set as Set

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

onCover, minOnCover :: (LogicExpression expr, ToCover expr) => expr -> VarSet -> Cover
onCover exp vars = Cover vars' minterms where
  vars' = foldr (Set.union . Map.keysSet) Set.empty minterms
  minterms = Set.filter ((`Set.isSubsetOf` vars) . Map.keysSet) . getMinterms $ toCover exp
minOnCover expr = minimiseCover . onCover expr
{-# INLINE minOnCover #-}

offCover, minOffCover :: (LogicExpression expr, ToCover expr) => expr -> VarSet -> Cover
offCover exp = onCover $ complement exp
minOffCover expr = minimiseCover . offCover expr
{-# INLINE minOffCover #-}

undefCover, minUndefCover :: (LogicExpression expr, ToCover expr) => expr -> VarSet -> Cover
undefCover exp vars = toCover $ nor onExpr offExpr  where
  nor a b = complement $ a .|. b
  onExpr = toBoolExpr (onCover exp vars)
  offExpr = toBoolExpr (offCover exp vars)
minUndefCover expr = minimizeCover . undefCover expr
{-# INLINE minUndefCover #-}

