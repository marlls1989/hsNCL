{-# LANGUAGE FlexibleInstances #-}
module Data.Logic.Cover.Expression
  ( onCover
  , offCover
  , undefCover
  , minOnCover
  , minOffCover
  , minUndefCover
  ) where

import           Data.Logic.Cover.Core
import           Data.Logic.Cover.Minimization
import           Data.Logic.Expression.BoolExpr

import           Data.Set                       (Set)
import qualified Data.Set                       as Set

import           Data.Map.Strict                (Map)
import qualified Data.Map.Strict                as Map

onCover, minOnCover :: (LogicExpression expr, ToCover expr) => expr -> VarSet -> Cover
onCover exp vars = Cover vars . Set.fromList . map fst $
  filter (\(_, x) -> x == Just True) [(x, evalLE exp x) | x <- stimuli vars]
minOnCover expr = minimiseCover . onCover expr
{-# INLINE minOnCover #-}

offCover, minOffCover :: (LogicExpression expr, ToCover expr) => expr -> VarSet -> Cover
offCover exp vars = Cover vars . Set.fromList . map fst $
  filter (\(_, x) -> x == Just False) [(x, evalLE exp x) | x <- stimuli vars]
minOffCover expr = minimiseCover . offCover expr
{-# INLINE minOffCover #-}

undefCover, minUndefCover :: (LogicExpression expr, ToCover expr) => expr -> VarSet -> Cover
undefCover exp vars = Cover vars . Set.fromList . map fst $
  filter (\(_, x) -> x == Nothing) [(x, evalLE exp x) | x <- stimuli vars]
minUndefCover expr = minimizeCover . undefCover expr
{-# INLINE minUndefCover #-}

instance Show Cover where
  show = show . toBoolExpr
