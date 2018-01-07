module Data.Logic.Expression.BoolExpr
  (BoolExpr(..),
  parseBoolExpr) where

import Data.Logic.TriState
import Data.Logic.Expression.Core
import qualified Data.Set as Set
import qualified Data.Map as Map

import Text.Parsec
import Text.Parsec.String
import Text.Parsec.Expr
import Text.Parsec.Token
import Text.Parsec.Language


data BoolExpr = Var String
              | T
              | Not (BoolExpr)
              | And (BoolExpr) (BoolExpr)
              | Or  (BoolExpr) (BoolExpr)
              | Xor (BoolExpr) (BoolExpr) deriving (Eq, Ord)

instance Bits BoolExpr where
  complement (Not a) = a
  complement a       = Not a

  (Not T) .&. b       = Not T
  b       .&. (Not T) = Not T
  T       .&. b       = b
  a       .&. T       = a
  a       .&. b       = And a b

  T       .|. b       = T
  a       .|. T       = T
  (Not T) .|. b       = b
  a       .|. (Not T) = a
  a       .|. b       = Or a b

  T       `xor` b       = Not b
  a       `xor` T       = Not a
  (Not T) `xor` b       = b
  a       `xor` (Not T) = a
  a       `xor` b       = Xor a b

  shift x _ = x
  rotate x _ = x

  bit _ = T
  zeroBits = Not T

  bitSize _ = 1
  bitSizeMaybe _ = Nothing
  isSigned _ = False
  popCount a = length $ onSet a $ variables a
  testBit e i = fromMaybe False $ evalLE e $! stimuli' (Set.elems $ variables e) i Map.empty where
    stimuli' :: [String] -> Int -> VarMap Bool -> VarMap Bool
    stimuli' [] i res = res
    stimuli' (x:xs) i res = stimuli' xs (shiftR 1 i) (Map.insert x (testBit i 0) res)

instance LogicExpression BoolExpr where
  evalLE e map = eval' e where
    eval' (T) = trueB
    eval' (Var v) = map Map.!? v
    eval' (Not a) = complement $ eval' a
    eval' (And a b) = (eval' a) .&. (eval' b)
    eval' (Or a b) = (eval' a) .|. (eval' b)
    eval' (Xor a b) = xor (eval' a) (eval' b)

  defineVar id = Var id
  variables expr = variables' expr Set.empty
    where
      variables' (T)       xs = xs
      variables' (Var x)   xs = Set.insert x xs
      variables' (Not a)   xs = variables' a xs
      variables' (And a b) xs = Set.union (variables' a Set.empty) (variables' b xs)
      variables' (Or  a b) xs = Set.union (variables' a Set.empty) (variables' b xs)
      variables' (Xor a b) xs = Set.union (variables' a Set.empty) (variables' b xs)

  simplify e
    | isTautology e = trueB
    | isContradiction e = falseB
    | otherwise = simplify' e
    where
      simplify' (Not (Not e)) = simplify e
      simplify' (Or e1 e2)
        | isTautology $ e1 --> e2  = simplify e2
        | isTautology $ e2 --> e1  = simplify e1
        | otherwise = simplify e1 .|. simplify e2
      simplify' (And e1 e2)
        | isTautology $ e1 --> e2  = simplify e1
        | isTautology $ e2 --> e1  = simplify e2
        | otherwise = simplify e1 .&. simplify e2
      simplify' e = e


instance NNFExpression BoolExpr where
  toNNF = simplify . toNNF' . simplify where
    toNNF' e@T         = e
    toNNF' e@(Not T)   = e
    toNNF' e@(Var _)       = e
    toNNF' e@(Not (Var _)) = e
    toNNF' (Not (Not e))   = toNNF' e

    toNNF' (And e1 e2)       = toNNF' e1 .&. toNNF' e2
    toNNF' (Not (And e1 e2)) = toNNF' $ complement e1 .|. complement e2

    toNNF' (Or e1 e2)       = toNNF' e1 .|. toNNF' e2
    toNNF' (Not (Or e1 e2)) = toNNF' $ complement e1 .&. complement e2

    toNNF' (Xor e1 e2)       = toNNF' $ (e1 .&. complement e2) .|. (complement e1 .&. e2)
    toNNF' (Not (Xor e1 e2)) = toNNF' $ (e1 .&. e2) .|. (complement e1 .&. complement e2)

instance DNFExpression BoolExpr where
  toDNF = simplify . toDNF' . toNNF where
    toDNF' (And e1 e2) = toDNF' e1 `dist` toDNF' e2
    toDNF' (Or e1 e2) = toDNF' e1 .|. toDNF' e2
    toDNF' e = e

    dist (Or e11 e12) e2 = (e11 `dist` e2) .|. (e12 `dist` e2)
    dist e1 (Or e21 e22) = (e1 `dist` e21) .|. (e1 `dist` e22)
    dist e1 e2 = e1 .&. e2

instance CNFExpression BoolExpr where
  toCNF = simplify . toCNF' . toNNF where
    toCNF' (Or e1 e2) = toCNF' e1 `dist` toCNF' e2
    toCNF' (And e1 e2) = toCNF' e1 .&. toCNF' e2
    toCNF' e = e

    dist (And e11 e12) e2 = (e11 `dist` e2) .&. (e12 `dist` e2)
    dist e1 (And e21 e22) = (e1 `dist` e21) .&. (e1 `dist` e22)
    dist e1 e2 = e1 .|. e2


instance Show BoolExpr where
  show = show' where
    show' e@(T) = show0 e
    show' e@(Var _) = show0 e
    show' e@(Not _) = show1 e
    show' e@(And _ _) = show2 e
    show' e@(Or _ _) = show3 e
    show' e@(Xor _ _) = show4 e

    show0 (T) = "1"
    show0 (Var a) = a
    show0 e = "(" ++ show' e ++ ")"

    show1 (Not T) = "0"
    show1 (Not a) = '~' : show1 a
    show1 e = show0 e

    show2 (And a b) = show2 a ++ "&" ++ show2 b
    show2 e = show1 e

    show3 (Or a b) = show3 a ++ "|" ++ show3 b
    show3 e = show2 e

    show4 (Xor a b) = show4 a ++ "^" ++ show4 b
    show4 e = show3 e

TokenParser { parens = m_parens,
              identifier = m_identifier,
              reservedOp = m_reservedOp,
              reserved = m_reserved,
              semiSep1 = m_semiSep1,
              whiteSpace = m_whiteSpace } =
  makeTokenParser vlog_expr_def

vlog_expr_def =
  emptyDef { commentStart = "/*",
             commentEnd = "*/",
             commentLine = "//",
             nestedComments = True,
             identStart = letter,
             identLetter = alphaNum,
             opStart = oneOf "~!&|^",
             opLetter = oneOf "~!&|^",
             reservedOpNames = ["~", "!", "&", "&&", "|", "||", "^"] }

notOp s = do
  m_reservedOp s
  return complement

andOp s= do
  m_reservedOp s
  return (.&.)

orOp s = do
  m_reservedOp s
  return (.|.)

xorOp s = do
  m_reservedOp s
  return xor

const_term = do
  a <- oneOf "01"
  return (if a == '1' then T
           else Not T) <?> "constant"

opTable = [[Prefix (notOp "!"),
            Prefix (notOp "~")],
           [Infix (andOp "&") AssocLeft,
            Infix (andOp "&&") AssocLeft],
           [Infix (orOp "|") AssocLeft,
            Infix (orOp "||") AssocLeft],
           [Infix (xorOp "^") AssocLeft]]

term = (m_parens parser_top)
       <|> (Var <$> m_identifier)
       <|> const_term

parser_top :: Parser BoolExpr
parser_top = buildExpressionParser opTable term

parseBoolExpr = parse parser_top ""
