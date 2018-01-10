{
{-# LANGUAGE OverloadedStrings #-}
module Data.Logic.Expression.Parser (parseBoolExpr) where

import Data.Logic.Expression.Core
import Data.Logic.Expression.BoolExpr
import Data.Logic.Expression.Lex
import qualified Data.Text as T
import Data.Yaml
}

%name parse
%tokentype { Token }
%monad { Alex }
%lexer { lexwrap } { TEOF }
%error { happyError }

%token
  var   { TId $$ }
  cons	{ TBin $$ }
  "~"	{ TPreNot }
  "'"	{ TPosNot }
  "|"	{ TOr }
  "&"	{ TAnd }
  "^"	{ TXor }
  "("	{ TParL }
  ")"	{ TParR }

%left "~"
%right "'"
%left "^"
%left "|"
%left "&"

%%

Exp : "(" Exp ")"	{ $2 }
    | var		{ Var $1 }
    | cons		{ if $1 == 1 then T else Not T }
    | Exp "'"		{ Not $1 }
    | "~" Exp		{ Not $2 }
    | Exp "|" Exp	{ Or $1 $3 }
    | Exp "&" Exp	{ And $1 $3 }
    | Exp "^" Exp	{ Xor $1 $3 }

{
lexwrap :: (Token -> Alex a) -> Alex a
lexwrap = (alexMonadScan >>=)

happyError :: Token -> Alex a
happyError t = alexError $ "Parser error at token " ++ (show t)

parseBoolExpr :: String -> Either String BoolExpr
parseBoolExpr s = runAlex s parse

instance FromJSON BoolExpr where
  parseJSON = withText "BoolExpr" parseJSON' where
    parseJSON' t = case parseBoolExpr $ T.unpack t of
      Right a -> pure a
      Left b -> fail b
}
