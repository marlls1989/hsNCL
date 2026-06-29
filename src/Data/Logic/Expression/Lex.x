{
{-| Alex lexer for the Boolean-expression surface syntax (the @a*b+!c@ form stored
in the YAML library). Produces the 'Token' stream consumed by
"Data.Logic.Expression.Parser". Generated module: edit @Lex.x@, not @Lex.hs@. -}
  module Data.Logic.Expression.Lex
    (Alex(..),
     runAlex,
     alexError,
     alexMonadScan,
     Token(..)) where


}

%wrapper "monad"

@binDigit = [0-1]

@indent  = [a-zA-Z_] [a-zA-Z0-9_\$]*

-- Token rules: whitespace is skipped; |/+ and &/* are accepted spellings of
-- Or/And; ! and ~ both mean Not; identifiers are pin names; 0/1 are constants.
tokens :-

  $white+	;
  "("		{ retToken (\_ -> TParL) }
  ")"		{ retToken (\_ -> TParR) }
  "|"{1,2}|"+"	{ retToken (\_ -> TOr) }
  "&"{1,2}|"*"	{ retToken (\_ -> TAnd) }
  "^"		{ retToken (\_ -> TXor) }
  [\!\~]	{ retToken (\_ -> TNot) }
  @indent	{ retToken (\s -> TId s) }
  @binDigit	{ retToken (\s -> TBin $ read s) }

{
-- | A lexical token of the Boolean-expression syntax.
data Token = TOr
           | TAnd
           | TXor
           | TNot
           | TId String
           | TBin Int
           | TParL
           | TParR
           | TEOF
           deriving (Eq, Ord, Show)

alexEOF :: Alex Token
alexEOF = return TEOF

retToken :: (String -> Token) -> AlexAction Token
retToken f = (\(_,_,_,s) i -> return $ f (take i s))
}
