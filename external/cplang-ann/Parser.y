{
module Parser (parseProgram) where

import Lexer
import Syntax
}

%name parseProg Prog
%tokentype { Token }
%monad { Alex } { >>= } { return }
%lexer { lexer } { Token _ TEOF }
%error { parseError }

-- Difference from the unannotated version: tokens that carry a payload no
-- longer use $$. With $$ we'd get just the String/Integer and lose the
-- token's location. Instead their value is the whole Token, and the small
-- helpers at the bottom (name, typ, ...) split it into Located pieces.
-- Plain punctuation was already the whole Token, so `tokLoc $2` gives
-- us where e.g. an operator was written.

%token
  if      { Token _ TIf }
  then    { Token _ TThen }
  else    { Token _ TElse }
  fi      { Token _ TFi }
  for     { Token _ TFor }
  do      { Token _ TDo }
  bool    { Token _ (TBool _) }
  type    { Token _ (TType _) }
  id      { Token _ (TId _) }
  int     { Token _ (TInt _) }
  float   { Token _ (TFloat _) }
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

%right do '='
%left '<' '<=' '=='
%left '+' '-'
%left '*' '/'
%left NEG

%%

Prog :: { Program Loc }
Prog : Stmts                           { reverse $1 }

Stmts :: { [Stmt Loc] }
Stmts : {- empty -}                    { [] }
      | Stmts Stmt                     { $2 : $1 }

Stmt :: { Stmt Loc }
Stmt : Def ';'                         { SDef $1 }
     | Expr ';'                        { SExpr $1 }

Param :: { Param }
Param : type id                        { (typ $1, name $2) }

Params :: { [Param] }
Params : {- empty -}                   { [] }
       | Params1                       { reverse $1 }

Params1 :: { [Param] }
Params1 : Param                        { [$1] }
        | Params1 ',' Param            { $3 : $1 }

Def :: { Def Loc }
Def : type id                          { VarDef (typ $1) (name $2) Nothing }
    | type id '=' Expr                 { VarDef (typ $1) (name $2) (Just $4) }
    | type id '(' Params ')' Blk       { ProcDef (typ $1) (name $2) $4 (snd $6) }

-- Returns the location of '{' along with the statements, so a block used
-- as an expression has somewhere to point.
Blk :: { (Loc, [Stmt Loc]) }
Blk : '{' Stmts '}'                    { (tokLoc $1, reverse $2) }

-- Which location does each node get?
--
-- Rule of thumb: the token an error message about *this node* should point
-- at. For constructs introduced by a keyword or operator, that's the
-- keyword/operator ("operands of + have different types" points at the +).
-- Names get their own Located, separately from the node, because errors
-- about names ("undefined variable x") point at the name. That's why
-- Assign is anchored on '=' while its variable carries its own location.
--
-- An alternative is to store a full span (start and end) per node. That's
-- nicer for IDE-ish tooling but more bookkeeping than COOL needs.

Expr :: { Expr Loc }
Expr : if Expr then Expr else Expr fi  { If (tokLoc $1) $2 $4 $6 }
     | id '(' Args ')'                 { let f = name $1 in App (locOf f) f $3 }
     | '-' Expr %prec NEG              { Neg (tokLoc $1) $2 }
     | Expr '*' Expr                   { BinOp (tokLoc $2) Mul $1 $3 }
     | Expr '/' Expr                   { BinOp (tokLoc $2) Div $1 $3 }
     | Expr '+' Expr                   { BinOp (tokLoc $2) Add $1 $3 }
     | Expr '-' Expr                   { BinOp (tokLoc $2) Sub $1 $3 }
     | Expr '<' Expr                   { BinOp (tokLoc $2) Lt  $1 $3 }
     | Expr '<=' Expr                  { BinOp (tokLoc $2) Le  $1 $3 }
     | Expr '==' Expr                  { BinOp (tokLoc $2) Eq  $1 $3 }
     | for Expr ',' Expr ',' Expr do Expr
                                       { For (tokLoc $1) $2 $4 $6 $8 }
     | id '=' Expr                     { Assign (tokLoc $2) (name $1) $3 }
     | id                              { let L l x = name $1 in Var l x }
     | int                             { intLit $1 }
     | float                           { floatLit $1 }
     | bool                            { boolLit $1 }
     | '(' Expr ')'                    { $2 }   -- the inner node keeps its own Loc
     | Blk                             { uncurry Block $1 }

Args :: { [Expr Loc] }
Args : {- empty -}                     { [] }
     | Args1                           { reverse $1 }

Args1 :: { [Expr Loc] }
Args1 : Expr                           { [$1] }
      | Args1 ',' Expr                 { $3 : $1 }

{
lexer :: (Token -> Alex a) -> Alex a
lexer k = alexMonadScan >>= k

parseError :: Token -> Alex a
parseError (Token loc cls) = alexError $
  show loc ++ ": " ++
  case cls of
    TError msg -> "lexical error: " ++ msg
    TEOF       -> "syntax error at end of input"
    _          -> "syntax error at " ++ show cls

-- Token -> Located helpers. The %token patterns guarantee which
-- constructor each one receives, so the missing cases can't happen.
name :: Token -> Located Name
name (Token l (TId x)) = L l x
name t                 = error ("name: " ++ show t)

typ :: Token -> Located Type
typ (Token l (TType t)) = L l t
typ t                   = error ("typ: " ++ show t)

intLit, floatLit, boolLit :: Token -> Expr Loc
intLit   (Token l (TInt n))   = IntLit l n
intLit   t                    = error ("intLit: " ++ show t)
floatLit (Token l (TFloat d)) = FloatLit l d
floatLit t                    = error ("floatLit: " ++ show t)
boolLit  (Token l (TBool b))  = BoolLit l b
boolLit  t                    = error ("boolLit: " ++ show t)

parseProgram :: FilePath -> String -> Either String (Program Loc)
parseProgram file src = runAlexFile file src parseProg
}
