{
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

tokens :-

  $white+	;
  "("		{ retToken (\_ -> TParL) }
  ")"		{ retToken (\_ -> TParR) }
  "|"{1,2}|"+"	{ retToken (\_ -> TOr) }
  "&"{1,2}|"*"	{ retToken (\_ -> TAnd) }
  "^"		{ retToken (\_ -> TXor) }
  [\!\~]	{ retToken (\_ -> TPreNot) }
  "'"		{ retToken (\_ -> TPosNot) }
  @indent	{ retToken (\s -> TId s) }
  @binDigit	{ retToken (\s -> TBin $ read s) }

{
data Token = TOr
           | TAnd
           | TXor
           | TPreNot
           | TPosNot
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
