{-| Dual-rail (NCL) encoding of a Boolean function.

In NCL each single-rail signal @a@ is carried on two wires: a /true/ rail @a_t@ and a
/false/ rail @a_f@, exactly one of which is asserted in a valid DATA state.
'drExpand' rewrites an ordinary function into this encoding by first maximising the
cover (so every literal is explicit) and then renaming each positive literal @a@ to
@a_t@ and each negated literal @!a@ to @a_f@. -}
module Data.Logic.DualRail
  ( drExpand
  ) where


import           Data.Logic.Cover
import           Data.Logic.Expression.BoolExpr
import           Data.Set                       (Set)
import qualified Data.Set                       as Set

-- | Dual-rail expand a function: maximise its cover, then suffix every literal
--   with @_t@ (positive) or @_f@ (negated) per the NCL true\/false-rail convention.
drExpand :: (ToCover c, ToBoolExpr c) => c -> BoolExpr
drExpand = e . toBoolExpr . maximiseCover where
  e (Not (Var v))   = Var $ v ++ "_f"
  e (Var v)         = Var $ v ++ "_t"
  e (And vars exps) = And vars $ Set.map e exps
  e (Or vars exps)  = Or vars $ Set.map e exps
  e (Not exp)       = Not $ e exp
  e x               = x
