{-# LANGUAGE CPP               #-}
{-# LANGUAGE FlexibleInstances #-}
module Data.Logic.Expression.BoolExpr
  ( BoolExpr (..)
  , ToBoolExpr (..)
  ) where

import qualified Data.List                     as List
import           Data.Logic.Cover.Core
import           Data.Logic.Cover.Minimization
import           Data.Logic.Expression.Core
import           Data.Logic.TriState
import           Data.Map.Strict               (Map)
import qualified Data.Map.Strict               as Map
import           Data.Set                      (Set)
import qualified Data.Set                      as Set
import           Data.Yaml
import qualified Language.Verilog              as Verilog

import           Control.Applicative

#if MIN_VERSION_containers(0,5,11)
cartesianProduct = Set.cartesianProduct
#else
cartesianProduct :: (Ord a, Ord b) => Set a -> Set b -> Set (a, b)
cartesianProduct xs ys = Set.fromList $ liftA2 (,) (Set.toList xs) (Set.toList ys)
#endif

isNegation (Not _) = True
isNegation _       = False

-- CheckAbsurd is only used internally on And/Or compositions to keep DNF cover equivalent
checkAbsurd s = let
  (n, p) = Set.partition isNegation s
  in any (\(Not x) -> Set.member x p) n


fixBoolExpr e@(And v s)
  | Set.size s == 1 = fixBoolExpr $ Set.elemAt 0 s
  | otherwise = foldr (.&.) T $ Set.map fixBoolExpr s
fixBoolExpr e@(Or v s)
  | Set.size s == 1 = fixBoolExpr $ Set.elemAt 0 s
  | otherwise = foldr (.|.) (Not T) $ Set.map fixBoolExpr s
fixBoolExpr (Not (Not e)) = fixBoolExpr e
fixBoolExpr (Not e) = Not $ fixBoolExpr e
fixBoolExpr e = e

data BoolExpr = Var String
              | T
              | Not BoolExpr
              | And VarSet (Set BoolExpr)
              | Or  VarSet (Set BoolExpr) deriving (Eq, Ord)

class ToBoolExpr a where
  toBoolExpr :: a -> BoolExpr
  fromBoolExpr :: BoolExpr -> a

instance Bits BoolExpr where
  complement (Not a) = a
  complement a       = Not a
  (Not T) .&. b  = Not T
  a .&. (Not T)  = Not T
  T .&. b        = b
  a .&. T        = a

  And va a .&. And vb b
    | checkAbsurd s = Not T
    | otherwise = And (Set.union va vb) s where
        s = Set.union a b

  And va a .&. b@(Not e)
    | Set.member e a = Not T
    | otherwise      = And (Set.union va $ variables b) (Set.insert b a)
  And va a  .&. b        = And (Set.union va $ variables b) (Set.insert b a)

  a@(Not e) .&. And vb b
    | Set.member e b = Not T
    | otherwise = And (Set.union vb $ variables a) (Set.insert a b)

  a .&. And vb b = And (Set.union vb $ variables a) (Set.insert a b)

  a@(Not e) .&. b
    | a == b = Not T
    | otherwise = And (Set.unions $ variables <$> [a, b]) (Set.fromList [a, b])

  a .&. b@(Not e)
    | a == e = Not T
    | otherwise = And (Set.unions $ variables <$> [a, b]) (Set.fromList [a, b])

  a .&. b = And (Set.unions $ variables <$> [a, b]) (Set.fromList [a, b])

  (Not T) .|. b = b
  a .|. (Not T) = a
  T .|. b = T
  a .|. T = T

  Or va a .|. Or vb b
    | checkAbsurd s = T
    | otherwise = Or (Set.union va vb) s where
        s = Set.union a b

  Or va a .|. b@(Not e)
    | Set.member e a = T
    | otherwise = Or (Set.union va $ variables b) (Set.insert b a)
  Or va a .|. b = Or (Set.union va $ variables b) (Set.insert b a)

  a@(Not e) .|. Or vb b
    | Set.member e b = T
    | otherwise = Or (Set.union vb $ variables a) (Set.insert a b)

  a .|. Or vb b = Or (Set.union vb $ variables a) (Set.insert a b)
  a .|. b = Or (Set.unions $ variables <$> [a, b]) (Set.fromList [a, b])

  T `xor` b = Not b
  a `xor` T = Not a
  (Not T) `xor` b = b
  a `xor` (Not T) = a
  a `xor` b       = (a .&. complement b) .|. (complement a .&. b)

  shift x _ = x
  rotate x _ = x

  bit _ = T
  zeroBits = Not T

  bitSize _ = 1
  bitSizeMaybe _ = Just 1
  isSigned _ = False
  popCount a = error "Not implemented"
  testBit e i = error "Not implemented"

instance LogicExpression BoolExpr where
  evalLE e map = eval' e where
    eval' T          = trueB
    eval' (Var v)    = map Map.!? v
    eval' (Not a)    = complement $ eval' a
    eval' (And _ xs) = foldr (\x y-> y .&. eval' x) trueB xs
    eval' (Or _ xs)  = foldr (\x y -> y .|. eval' x) falseB xs

  defineVar = Var

  variables (Var s)   = Set.singleton s
  variables (Not e)   = variables e
  variables (And v _) = v
  variables (Or v _)  = v
  variables T         = Set.empty
  simplify = minimizeCover

instance ToCover BoolExpr where
  toCover e = Cover (variables e) $ cubes e where
    cubes e = case toDNF e of
      T -> Set.singleton Map.empty
      Not T -> Set.empty
      Var v -> Set.singleton $ Map.singleton v True
      Not (Var v) -> Set.singleton $ Map.singleton v False
      Or _ s -> Set.unions $ cubes <$> Set.toList s
      And _ s -> Set.singleton . Map.unions $ minterms' <$> Set.toList s where
        minterms' (Var v)       = Map.singleton v True
        minterms' (Not (Var v)) = Map.singleton v False
  fromCover = foldr (.|.) (Not T) . Set.map and' . getMinterms where
    and' = foldr (.&.) T . Map.mapWithKey and''
    and'' key val = if val then Var key else Not (Var key)

instance ToBoolExpr Cover where
  fromBoolExpr = toCover
  toBoolExpr = fromCover

instance ToBoolExpr Minterm where
  fromBoolExpr = fromCover . toCover
  toBoolExpr = toBoolExpr . toCover

instance ToBoolExpr Minterms where
  fromBoolExpr = fromCover . toCover
  toBoolExpr = toBoolExpr . toCover

instance NNFExpression BoolExpr where
  toNNF = fixBoolExpr . toNNF' where
    toNNF' (Not (Not e))    = toNNF' e
    toNNF' (And vb e)       = And vb $ Set.map toNNF' e
    toNNF' (Not (And vb e)) = toNNF' $ foldr (.|.) (Not T) $ Set.map complement e
    toNNF' (Or vb e)        = Or vb $ Set.map toNNF' e
    toNNF' (Not (Or _ e))  = toNNF' $ foldr (.&.) T $ Set.map complement e
    toNNF' e = e

instance DNFExpression BoolExpr where
  toDNF = fixBoolExpr . toDNF' . toNNF where
    toDNF' (Or _ es) = foldr (.|.) (Not T) $ Set.map toDNF' es
    toDNF' (And _ es) = foldr (.|.) (Not T) . foldr dist (Set.singleton T) $ Set.map (orSet . toDNF') es
    toDNF' e = e
    orSet (Or _ es) = es
    orSet e         = Set.singleton e
    dist x y = Set.map (uncurry (.&.)) $ cartesianProduct x y

instance CNFExpression BoolExpr where
  toCNF = fixBoolExpr . toCNF' . toNNF where
    toCNF' (And _ es) = foldr (.&.) T $ Set.map toCNF' es
    toCNF' (Or _ es) = foldr (.&.) T . foldr dist (Set.singleton (Not T)) $ Set.map (andSet . toCNF') es
    toCNF' e = e
    andSet (And _ es) = es
    andSet e          = Set.singleton e
    dist x y = Set.map (uncurry (.|.)) $ cartesianProduct x y

instance Verilog.ToVerilogExpression BoolExpr where
  toVerilogExpression = show' where
    show' e@T         = show0 e
    show' e@(Var _)   = show0 e
    show' e@(Not _)   = show1 e
    show' e@(And _ _) = show2 e
    show' e@(Or _ _)  = show3 e

    show0 T       = Verilog.ConstBool True
    show0 (Var a) = Verilog.Ident a
    show0 e       = show' e

    show1 (Not T) = Verilog.ConstBool False
    show1 (Not a) = Verilog.UniOp Verilog.Not $ show1 a
    show1 e       = show0 e

    show2 (And _ es) = let
      and' a b = case b of
        (Verilog.ConstBool True) -> a
        e                        -> Verilog.BinOp Verilog.And e a
      in foldr and' (Verilog.ConstBool True) $ show2 <$> Set.elems es
    show2 e = show1 e

    show3 (Or _ es) = let
      or' a b = case b of
        (Verilog.ConstBool False) -> a
        e                         -> Verilog.BinOp Verilog.Or e a
      in foldr or' (Verilog.ConstBool False) $ show3 <$> Set.elems es
    show3 e = show2 e

instance ToBoolExpr Verilog.Expr where
  fromBoolExpr = Verilog.toVerilogExpression
  toBoolExpr (Verilog.Number n)
    | n == 0 = Not T
    | otherwise = T
  toBoolExpr (Verilog.ConstBool a) =
    if a then T else Not T

  toBoolExpr e@(Verilog.BinOp op a b) =
    let
      a' = toBoolExpr a
      b' = toBoolExpr b
    in case op of
      Verilog.And -> a' .&. b'
      Verilog.BWAnd -> a' .&. b'
      Verilog.Or -> a' .|. b'
      Verilog.BWOr -> a' .|. b'
      Verilog.BWXor -> a' `xor` b'
      _ -> error $ "Unsuported Verilog expression in BoolExpr: " ++ show e
  toBoolExpr e@(Verilog.UniOp op a) =
    let a' = toBoolExpr a
    in case op of
      Verilog.Not -> complement a'
      Verilog.BWNot -> complement a'
      _ -> error $ "Unsuported Verilog expression in BoolExpr: " ++ show e
  toBoolExpr e = error $ "Unsuported Verilog expression in BoolExpr: " ++ show e

instance Show BoolExpr where
  show = show' where
    show' e@T         = show0 e
    show' e@(Var _)   = show0 e
    show' e@(Not _)   = show1 e
    show' e@(And _ _) = show2 e
    show' e@(Or _ _)  = show3 e

    show0 T       = "1"
    show0 (Var a) = a
    show0 e       = "(" ++ show' e ++ ")"

    show1 (Not T) = "0"
    show1 (Not a) = '!' : show1 a
    show1 e       = show0 e

    show2 (And _ es) = List.intercalate "*" $ Set.toList $ Set.map show2 es
    show2 e          = show1 e

    show3 (Or _ es) = List.intercalate "+" $ Set.toList $ Set.map show3 es
    show3 e         = show2 e

instance ToJSON BoolExpr where
  toJSON = toJSON . show
  toEncoding = toEncoding . show

instance ToBoolExpr BoolExpr where
  toBoolExpr = id
  fromBoolExpr = id

instance Semigroup  BoolExpr where
  (<>) = mappend

instance Monoid BoolExpr where
  mempty = Not T
  mappend = (.|.)

