module Data.Logic.DualRail
  ( drExpand
  ) where


import           Data.Logic.Cover
import           Data.Logic.Expression.BoolExpr
import           Data.Set                       (Set)
import qualified Data.Set                       as Set

drExpand :: (ToCover c, ToBoolExpr c) => c -> BoolExpr
drExpand = e . toBoolExpr . maximiseCover where
  e (Not (Var v))   = Var $ v ++ "_f"
  e (Var v)         = Var $ v ++ "_t"
  e (And vars exps) = And vars $ Set.map e exps
  e (Or vars exps)  = Or vars $ Set.map e exps
  e (Not exp)       = Not $ e exp
  e x               = x
