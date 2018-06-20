module Data.Logic.DualRail
  ( falseExpr
  , trueExpr
  ) where


import           Data.Logic.Cover
import           Data.Logic.Expression.BoolExpr
import           Data.Set                       (Set)
import qualified Data.Set                       as Set

falseExpr, trueExpr :: BoolExpr -> BoolExpr
trueExpr = trueExpr' . simplify where
  trueExpr' (Not (Var v))   = Var $ v ++ "_f"
  trueExpr' (Var v)         = Var $ v ++ "_t"
  trueExpr' (And vars exps) = And vars $ Set.map trueExpr exps
  trueExpr' (Or vars exps)  = Or vars $ Set.map trueExpr exps
  trueExpr' e               = e

falseExpr = trueExpr . complement
