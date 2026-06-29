{-| A small demonstration of building circuits as 'BoolExpr's: a ripple-carry
adder. Used by the @genAdder@ executable and the adder golden test. -}
module Circuit.Adder
  (
    carryBit
  , sumBit
  , sumBoolExpr
  , carryBoolExpr
  ) where

import           Data.Logic

-- | One full-adder bit: 'carryBit' is the carry-out and 'sumBit' the sum, each
--   given the operand pair @(a, b)@ and the carry-in @c@.
carryBit, sumBit :: (BoolExpr, BoolExpr) -> BoolExpr -> BoolExpr
carryBit (a, b) c = toDNF (a .&. b .|. a .&. c .|. b .&. c)
sumBit   (a, b) c = toDNF (xor a $ xor b c)

-- | The carry-out of a ripple of operand pairs (least-significant pair last),
--   folding 'carryBit' from carry-in 0.
carryBoolExpr :: [(BoolExpr, BoolExpr)] -> BoolExpr
carryBoolExpr = foldr carryBit (Not T)

-- | The per-bit sum expressions of a ripple-carry adder over the operand pairs.
sumBoolExpr :: [(BoolExpr, BoolExpr)] -> [BoolExpr]
sumBoolExpr []     = []
sumBoolExpr (x:xs) = sumBit x (carryBoolExpr xs) : sumBoolExpr xs
