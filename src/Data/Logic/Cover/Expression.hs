{-# LANGUAGE FlexibleInstances #-}
{-| Extract the three tri-state regions of an expression as 'Cover's.

Over a given 'VarSet', an expression partitions the input space into its ON, OFF and
UNDEFINED sets. 'onCover'\/'offCover'\/'undefCover' enumerate the assignments where
the expression evaluates to @Just True@, @Just False@ and @Nothing@ respectively;
the @min*@ variants return the minimised cover. This three-way split is what makes
the model genuinely three-valued. -}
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

-- | The ON set: assignments over @vars@ where the expression is @Just True@.
--   'minOnCover' returns the minimised form.
onCover, minOnCover :: (LogicExpression expr, ToCover expr) => expr -> VarSet -> Cover
onCover exp vars = Cover vars . Set.fromList . map fst $
  filter (\(_, x) -> x == Just True) [(x, evalLE exp x) | x <- stimuli vars]
minOnCover expr = minimiseCover . onCover expr
{-# INLINE minOnCover #-}

-- | The OFF set: assignments over @vars@ where the expression is @Just False@.
--   'minOffCover' returns the minimised form.
offCover, minOffCover :: (LogicExpression expr, ToCover expr) => expr -> VarSet -> Cover
offCover exp vars = Cover vars . Set.fromList . map fst $
  filter (\(_, x) -> x == Just False) [(x, evalLE exp x) | x <- stimuli vars]
minOffCover expr = minimiseCover . offCover expr
{-# INLINE minOffCover #-}

-- | The UNDEFINED\/don't-care set: assignments over @vars@ where the expression is
--   @Nothing@. 'minUndefCover' returns the minimised form.
undefCover, minUndefCover :: (LogicExpression expr, ToCover expr) => expr -> VarSet -> Cover
undefCover exp vars = Cover vars . Set.fromList . map fst $
  filter (\(_, x) -> x == Nothing) [(x, evalLE exp x) | x <- stimuli vars]
minUndefCover expr = minimizeCover . undefCover expr
{-# INLINE minUndefCover #-}

-- | Show a cover via its sum-of-products 'BoolExpr' rendering.
instance Show Cover where
  show = show . toBoolExpr
