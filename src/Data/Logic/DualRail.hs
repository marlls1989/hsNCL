{-# LANGUAGE OverloadedLists   #-}
{-# LANGUAGE OverloadedStrings #-}
module Data.Logic.DualRail
  ( drExpand
  ) where


import           Data.Logic.Cover
import           Data.Logic.Expression.BoolExpr
import           Data.Set                       (Set)
import qualified Data.Set                       as Set
import           Data.Text                      (Text)
import qualified Data.Text                      as Text
import           Formatting

drExpand :: BoolExpr -> BoolExpr
drExpand = e . toDNF where
  e (Not (Var v)) = Var $ sformat (stext % "_f") v
  e (Var v)       = Var $ sformat (stext % "_t") v
  e (And exps)    = And $ Set.map e exps
  e (Or exps)     = Or $ Set.map e exps
  e (Not exp)     = Not $ e exp
  e x             = x
