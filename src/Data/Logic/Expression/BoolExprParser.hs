module Data.Logic.Expression.BoolExprParser
  (parseBoolExpr) where

import Data.Logic.Expression.BoolExpr
import Data.Logic.Expression.Core
import Data.Bits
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
  return complement

andOp = do
  m_reservedOp "&" <|> m_reservedOp "&&"
  return (.&.)

orOp = do
  m_reservedOp "|" <|> m_reservedOp "||"
  return (.|.)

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
                  return (if a == '1' then complement $ zeroBits
                          else zeroBits); } <?> "constant"

parser :: (LogicExpression e vt) => Parser (e vt)
parser = buildExpressionParser opTable term

parseBoolExpr = parse parser ""
