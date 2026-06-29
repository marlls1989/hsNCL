{-# LANGUAGE CPP               #-}
{-# LANGUAGE FlexibleInstances #-}
{-| The symbolic Boolean-expression type and its self-simplifying algebra.

'BoolExpr' is the human-facing logic representation: it is what the YAML cell
library stores (as strings, parsed by "Data.Logic.Expression.Parser") and what is
printed back out. An expression is a 'Var', the constant 'T', a 'Not', or an 'And'
\/ 'Or' over a /set/ of operands. Crucially, 'And' and 'Or' carry their 'VarSet'
alongside the operand set so the variable list never has to be recomputed.

The heart of the module is the @'Bits' 'BoolExpr'@ instance: its @.&.@, @.|.@,
@complement@ and @xor@ are __smart constructors__ that flatten nested And\/Or sets,
thread the variable sets, and short-circuit absurdities (e.g. @x & !x@ collapses to
@0@ via 'checkAbsurd'). __The pattern-match ordering of these clauses is
load-bearing__ — earlier clauses catch the constant and single-negation cases that
later, more general clauses assume away; reordering them changes behaviour.

The module also provides NNF\/DNF\/CNF rewriting ('toNNF', 'toDNF', 'toCNF'), the
bridge to and from 'Cover' ('ToCover'), a bidirectional conversion to the @verilog@
package's expression type, a 'Show' instance in the @a*b+!c@ surface syntax, and a
'ToJSON' instance that serialises via that 'Show' form. -}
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
-- | Detect a complementary pair (some @x@ and its @Not x@) within an operand set —
--   i.e. @x & !x@ in an 'And' (contradiction) or @x | !x@ in an 'Or' (tautology).
--   The smart constructors use this to collapse such sets to a constant.
checkAbsurd s = let
  (n, p) = Set.partition isNegation s
  in any (\(Not x) -> Set.member x p) n


-- | Canonicalise an expression after structural rewrites: unwrap singleton
--   And\/Or sets, fold double negations, and rebuild And\/Or via the smart
--   constructors so variable sets and flattening are restored. Used to finish
--   'toNNF'\/'toDNF'\/'toCNF'.
fixBoolExpr e@(And v s)
  | Set.size s == 1 = fixBoolExpr $ Set.elemAt 0 s
  | otherwise = foldr (.&.) T $ Set.map fixBoolExpr s
fixBoolExpr e@(Or v s)
  | Set.size s == 1 = fixBoolExpr $ Set.elemAt 0 s
  | otherwise = foldr (.|.) (Not T) $ Set.map fixBoolExpr s
fixBoolExpr (Not (Not e)) = fixBoolExpr e
fixBoolExpr (Not e) = Not $ fixBoolExpr e
fixBoolExpr e = e

-- | A symbolic Boolean expression. 'And' and 'Or' carry their precomputed
--   'VarSet' next to the operand set. The constant @True@ is 'T'; the constant
--   @False@ is represented as @Not T@ (and @zeroBits@\/@mempty@).
data BoolExpr = Var String                  -- ^ a named variable (input pin)
              | T                           -- ^ the constant true (false is @Not T@)
              | Not BoolExpr                -- ^ negation
              | And VarSet (Set BoolExpr)   -- ^ conjunction of an operand set (with its variables)
              | Or  VarSet (Set BoolExpr)   -- ^ disjunction of an operand set (with its variables)
              deriving (Eq, Ord)

-- | Bidirectional conversion between 'BoolExpr' and another representation
--   (covers, minterms, Verilog expressions).
class ToBoolExpr a where
  toBoolExpr :: a -> BoolExpr   -- ^ build a 'BoolExpr' from the value
  fromBoolExpr :: BoolExpr -> a -- ^ interpret a 'BoolExpr' as the value

-- | Smart-constructor 'Bits' instance: @.&.@\/@.|.@\/@complement@\/@xor@ build and
--   simultaneously normalise expressions (flatten nested And\/Or, merge variable
--   sets, collapse @x & !x@ → 0 and @x | !x@ → 1). @zeroBits@ is @Not T@ (false),
--   @bit@ is @T@ (true). __Clause order is significant__ — the constant and
--   negation cases must precede the general cases. @shift@\/@rotate@ are identities
--   and @popCount@\/@testBit@ are unimplemented (not meaningful for symbols).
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

-- | Evaluation and structural queries. 'evalLE' folds the expression over a
--   tri-state variable assignment (unbound variables yield 'Nothing', i.e.
--   undefined); 'variables' reads the cached 'VarSet'; 'simplify' is cover
--   minimisation.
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

-- | Bridge to the cover representation. 'toCover' converts an expression to DNF
--   and reads off one cube per Or-term (the cover's minterms); 'fromCover' ORs the
--   cubes back into a sum-of-products 'BoolExpr'.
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

-- | Negation normal form: push negations down to the literals (De Morgan), so
--   only 'Var's appear under a 'Not'.
instance NNFExpression BoolExpr where
  toNNF = fixBoolExpr . toNNF' where
    toNNF' (Not (Not e))    = toNNF' e
    toNNF' (And vb e)       = And vb $ Set.map toNNF' e
    toNNF' (Not (And vb e)) = toNNF' $ foldr (.|.) (Not T) $ Set.map complement e
    toNNF' (Or vb e)        = Or vb $ Set.map toNNF' e
    toNNF' (Not (Or _ e))  = toNNF' $ foldr (.&.) T $ Set.map complement e
    toNNF' e = e

-- | Disjunctive normal form (sum of products): after 'toNNF', distribute And over
--   Or by taking the cartesian product of the operands' clause sets.
instance DNFExpression BoolExpr where
  toDNF = fixBoolExpr . toDNF' . toNNF where
    toDNF' (Or _ es) = foldr (.|.) (Not T) $ Set.map toDNF' es
    toDNF' (And _ es) = foldr (.|.) (Not T) . foldr dist (Set.singleton T) $ Set.map (orSet . toDNF') es
    toDNF' e = e
    orSet (Or _ es) = es
    orSet e         = Set.singleton e
    dist x y = Set.map (uncurry (.&.)) $ cartesianProduct x y

-- | Conjunctive normal form (product of sums): the dual of 'toDNF', distributing
--   Or over And.
instance CNFExpression BoolExpr where
  toCNF = fixBoolExpr . toCNF' . toNNF where
    toCNF' (And _ es) = foldr (.&.) T $ Set.map toCNF' es
    toCNF' (Or _ es) = foldr (.&.) T . foldr dist (Set.singleton (Not T)) $ Set.map (andSet . toCNF') es
    toCNF' e = e
    andSet (And _ es) = es
    andSet e          = Set.singleton e
    dist x y = Set.map (uncurry (.|.)) $ cartesianProduct x y

-- | Convert a 'BoolExpr' to the @verilog@ package's 'Verilog.Expr' AST
--   (constants, identifiers, unary @Not@, binary @And@\/@Or@). The layered
--   @show0..show3@ helpers track operator precedence.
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

-- | The reverse direction: parse a @verilog@ 'Verilog.Expr' into a 'BoolExpr'.
--   Numbers\/constant booleans become 'T'\/@Not T@; And\/Or\/Xor\/Not (and their
--   bitwise variants) map to the corresponding 'Bits' operators. Other Verilog
--   constructs raise an "Unsuported Verilog expression" error.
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

-- | Render in the surface syntax used by the YAML library and the parser: @*@ for
--   And, @+@ for Or, @!@ for Not, @1@\/@0@ for the constants (e.g. @a*b+!c@).
--   Round-trips with 'Data.Logic.Expression.Parser.parseBoolExpr'.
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

-- | Serialise to JSON\/YAML as the 'Show' string (the matching 'FromJSON' is in
--   "Data.Logic.Expression.Parser").
instance ToJSON BoolExpr where
  toJSON = toJSON . show
  toEncoding = toEncoding . show

-- | Trivial self-conversion.
instance ToBoolExpr BoolExpr where
  toBoolExpr = id
  fromBoolExpr = id

instance Semigroup  BoolExpr where
  (<>) = mappend

-- | The disjunctive monoid: 'mempty' is false (@Not T@) and @mappend@ is @.|.@,
--   so @mconcat@ ORs a list of expressions.
instance Monoid BoolExpr where
  mempty = Not T
  mappend = (.|.)

