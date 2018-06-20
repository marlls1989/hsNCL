module Circuit.Adder
  (
    carryBit
  , sumBit
  , sumBoolExpr
  , carryBoolExpr
  ) where

import           Data.Logic

carryBit, sumBit :: (BoolExpr, BoolExpr) -> BoolExpr -> BoolExpr
carryBit (a, b) c = toDNF (a .&. b .|. a .&. c .|. b .&. c)
sumBit   (a, b) c = toDNF (xor a $ xor b c)

carryBoolExpr :: [(BoolExpr, BoolExpr)] -> BoolExpr
carryBoolExpr = foldr carryBit (Not T)

sumBoolExpr :: [(BoolExpr, BoolExpr)] -> [BoolExpr]
sumBoolExpr []     = []
sumBoolExpr (x:xs) = sumBit x (carryBoolExpr xs) : sumBoolExpr xs
