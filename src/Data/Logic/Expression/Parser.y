{
{-# LANGUAGE OverloadedStrings #-}
{-| Happy parser for the Boolean-expression surface syntax. 'parseBoolExpr' turns a
string such as @"a*b+!c"@ into a 'BoolExpr' (building it through the smart-constructor
'Bits' operators, so the result is already normalised); also provides the 'FromJSON'
'BoolExpr' instance used to read expressions out of the YAML library. Generated
module: edit @Parser.y@, not @Parse.hs@. -}
module Data.Logic.Expression.Parser (parseBoolExpr) where

import Data.Bits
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
  "~"	{ TNot }
  "|"	{ TOr }
  "&"	{ TAnd }
  "^"	{ TXor }
  "("	{ TParL }
  ")"	{ TParR }


%left "^"
%left "|"
%left "&"
%left "~"

%%

Exp :: { BoolExpr }
Exp : "(" Exp ")"	{ $2 }
    | var		{ Var $1 }
    | cons		{ if $1 == 0 then Not T else T }
    | "~" Exp		{ complement $2 }
    | Exp "|" Exp	{ $1 .|. $3 }
    | Exp "&" Exp	{ $1 .&. $3 }
    | Exp "^" Exp	{ xor $1 $3 }

{
lexwrap :: (Token -> Alex a) -> Alex a
lexwrap = (alexMonadScan >>=)

happyError :: Token -> Alex a
happyError t = alexError $ "Parser error at token " ++ (show t)

-- | Parse a Boolean-expression string, returning @Left@ on a lex\/parse error.
parseBoolExpr :: String -> Either String BoolExpr
parseBoolExpr s = runAlex s parse

-- | Read a 'BoolExpr' from a JSON\/YAML string via 'parseBoolExpr'.
instance FromJSON BoolExpr where
  parseJSON = withText "BoolExpr" parseJSON' where
    parseJSON' t = case parseBoolExpr $ T.unpack t of
      Right a -> pure a
      Left b -> fail b
}
