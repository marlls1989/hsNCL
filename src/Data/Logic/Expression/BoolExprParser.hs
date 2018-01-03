module Data.Logic.Expression.BoolExprParser
  (parseBoolExpr) where

import Prelude hiding (not, (&&), (||))
import Data.Logic.Expression.BoolExpr
import Data.Algebra.Boolean
import Text.Parsec
import Text.Parsec.String
import Text.Parsec.Expr
import Text.Parsec.Token
import Text.Parsec.Language


TokenParser { parens = m_parens,
              identifier = m_identifier,
              reservedOp = m_reservedOp,
              reserved = m_reserved,
              semiSep1 = m_semiSep1,
              whiteSpace = m_whiteSpace } =
  makeTokenParser vlog_expr_def

vlog_expr_def :: LanguageDef st
vlog_expr_def =
  emptyDef { commentStart = "/*",
             commentEnd = "*/",
             commentLine = "//",
             nestedComments = True,
             identStart = letter,
             identLetter = alphaNum,
             opStart = oneOf "~&|^!",
             opLetter = oneOf "~&|^!",
             reservedOpNames =
               ["~", "!", "&", "&&", "|", "||", "^"] }
notOp = do
  m_reservedOp "~" <|> m_reservedOp "!"
  return not

andOp = do
  m_reservedOp "&" <|> m_reservedOp "&&"
  return (&&)

orOp = do
  m_reservedOp "|" <|> m_reservedOp "||"
  return (||)

xorOp = do
  m_reservedOp "^"
  return xor

opTable = [[Prefix notOp ],
           [Infix andOp AssocLeft],
           [Infix orOp AssocLeft],
           [Infix xorOp AssocLeft]]

term = m_parens parser
       <|> Var <$> m_identifier
       <|> const_term

const_term = do { a <- oneOf ['0', '1'];
                  return (if a == '1' then T
                          else Not T); } <?> "constant"

parser :: Parser BoolExpr
parser = buildExpressionParser opTable term

parseBoolExpr = parse parser ""
