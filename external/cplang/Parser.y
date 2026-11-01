{
module Parser (parseProgram) where

import Lexer
import Syntax
}

-- Directives ---------------------------------------------------------------

-- The generated function, and the start symbol. ANTLR's `prog` rule.
-- You can have several %name lines to get several entry points.
%name parseProg Prog

-- The type of tokens Happy receives.
%tokentype { Token }

-- Run the parser inside the lexer's monad...
%monad { Alex } { >>= } { return }
-- ...and pull tokens from the lexer on demand, instead of lexing the whole
-- file into a list first. `lexer` is defined at the bottom; the second
-- argument is the pattern that means "end of input" (ANTLR's EOF).
%lexer { lexer } { Token _ TEOF }

-- Called on a syntax error, with the offending token.
%error { parseError }

-- Terminals ----------------------------------------------------------------
-- Left: the name you use in rules (any identifier or quoted string).
-- Right: a Haskell *pattern* over Token that recognises it.
-- `$$` marks the part of the token that becomes its semantic value, so in a
-- rule, `id` has type String and `int` has type Integer. Tokens without $$
-- have the whole Token as their value.
--
-- Note there's no `tokenVocab` here: the lexer and parser share the
-- TokenClass *type*, and the compiler checks that they agree.

%token
  if      { Token _ TIf }
  then    { Token _ TThen }
  else    { Token _ TElse }
  fi      { Token _ TFi }
  for     { Token _ TFor }
  do      { Token _ TDo }
  bool    { Token _ (TBool $$) }
  type    { Token _ (TType $$) }
  id      { Token _ (TId $$) }
  int     { Token _ (TInt $$) }
  float   { Token _ (TFloat $$) }
  ';'     { Token _ TSemi }
  ','     { Token _ TComma }
  '='     { Token _ TAssign }
  '('     { Token _ TLParen }
  ')'     { Token _ TRParen }
  '{'     { Token _ TLBrace }
  '}'     { Token _ TRBrace }
  '+'     { Token _ TPlus }
  '-'     { Token _ TMinus }
  '*'     { Token _ TMult }
  '/'     { Token _ TDiv }
  '=='    { Token _ TEqual }
  '<'     { Token _ TLt }
  '<='    { Token _ TLe }

-- Precedence -----------------------------------------------------------------
-- In ANTLR, precedence came from the *order* of the alternatives in `expr`:
-- earlier alternative = binds tighter. Happy doesn't do that. It builds an
-- LALR(1) table, the ambiguous grammar produces shift/reduce conflicts, and
-- these declarations say how to resolve them.
--
-- Lines further DOWN bind TIGHTER. %left / %right / %nonassoc give the
-- associativity within a line.
--
-- Matching the ANTLR grammar:
--   * `for ... do expr` and `id = expr` come after all the binary operators
--     in ANTLR, so their trailing expr swallows as much as possible:
--     `x = a + b < c` is `x = ((a + b) < c)`. Giving `do` and `=` the lowest
--     precedence does the same here.
--   * the comparison operators are left-associative in ANTLR (all binary
--     alternatives are by default), so `a < b < c` is `(a < b) < c`.
--   * unary minus comes before `*` in ANTLR, so it binds tightest:
--     `-x + y` is `(-x) + y`.
-- NEG isn't a real token: it's a name we attach to the unary-minus rule
-- with %prec below, since '-' already has the (lower) precedence of
-- subtraction.

%right do '='
%left '<' '<=' '=='
%left '+' '-'
%left '*' '/'
%left NEG

%%

-- Grammar --------------------------------------------------------------------
-- Each alternative has a semantic action in braces; $1, $2, ... are the
-- values of the symbols on the right-hand side, counted from 1, *including*
-- the tokens. (No labels like ANTLR's `cond=expr`: you name things by
-- position. Grouping in ANTLR also had no names, so this is roughly the
-- same tradeoff, just enforced everywhere.)
--
-- There's no `*`, `+` or `?` in Happy (newer versions have parameterised
-- rules that can fake them, but the idiom below is what you'll see in
-- every Happy grammar). Repetition is spelled out with left recursion,
-- which is the efficient direction for an LR parser: it keeps the stack
-- shallow. The price is that the list comes out backwards, hence the
-- `reverse`s.

-- prog : ((definition | expr) SEMI)* EOF
-- EOF is implicit: the %lexer directive tells Happy what EOF looks like.
Prog :: { [Stmt] }
Prog : Stmts                           { reverse $1 }

-- stmt*  (reversed)
Stmts :: { [Stmt] }
Stmts : {- empty -}                    { [] }
      | Stmts Stmt                     { $2 : $1 }

Stmt :: { Stmt }
Stmt : Def ';'                         { SDef $1 }
     | Expr ';'                        { SExpr $1 }

Param :: { (Type, Name) }
Param : type id                        { ($1, $2) }

-- (| param (COMMA param)*)
Params :: { [(Type, Name)] }
Params : {- empty -}                   { [] }
       | Params1                       { reverse $1 }

Params1 :: { [(Type, Name)] }
Params1 : Param                        { [$1] }
        | Params1 ',' Param            { $3 : $1 }

Def :: { Def }
Def : type id                          { VarDef $1 $2 Nothing }
    | type id '=' Expr                 { VarDef $1 $2 (Just $4) }
    | type id '(' Params ')' Blk       { ProcDef $1 $2 $4 $6 }

Blk :: { [Stmt] }
Blk : '{' Stmts '}'                    { reverse $2 }

Expr :: { Expr }
Expr : if Expr then Expr else Expr fi  { If $2 $4 $6 }
     | id '(' Args ')'                 { App $1 $3 }
     | '-' Expr %prec NEG              { Neg $2 }
     | Expr '*' Expr                   { BinOp Mul $1 $3 }
     | Expr '/' Expr                   { BinOp Div $1 $3 }
     | Expr '+' Expr                   { BinOp Add $1 $3 }
     | Expr '-' Expr                   { BinOp Sub $1 $3 }
     | Expr '<' Expr                   { BinOp Lt  $1 $3 }
     | Expr '<=' Expr                  { BinOp Le  $1 $3 }
     | Expr '==' Expr                  { BinOp Eq  $1 $3 }
     | for Expr ',' Expr ',' Expr do Expr
                                       { For $2 $4 $6 $8 }
     | id '=' Expr                     { Assign $1 $3 }
     | id                              { Var $1 }
     | int                             { IntLit $1 }
     | float                           { FloatLit $1 }
     | bool                            { BoolLit $1 }
     | '(' Expr ')'                    { $2 }
     | Blk                             { Block $1 }

-- (| expr (COMMA expr)*)
Args :: { [Expr] }
Args : {- empty -}                     { [] }
     | Args1                           { reverse $1 }

Args1 :: { [Expr] }
Args1 : Expr                           { [$1] }
      | Args1 ',' Expr                 { $3 : $1 }

{
-- Glue between Alex and Happy. Happy calls this in continuation-passing
-- style: "get me a token, then continue with k".
lexer :: (Token -> Alex a) -> Alex a
lexer k = alexMonadScan >>= k

parseError :: Token -> Alex a
parseError (Token (AlexPn _ line col) cls) = alexError $
  "line " ++ show line ++ ", column " ++ show col ++ ": " ++
  case cls of
    TError msg -> "lexical error: " ++ msg
    TEOF       -> "syntax error at end of input"
    _          -> "syntax error at " ++ show cls

parseProgram :: String -> Either String [Stmt]
parseProgram src = runAlex src parseProg
}
