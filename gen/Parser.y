{
module Parser where

import Lexer
import Syntax
import Data.List.NonEmpty ( NonEmpty(..), (<|) )
import Data.List.NonEmpty qualified as NE
import Control.Comonad.Cofree ( Cofree(..) )
}

%name parseProg Prog
%tokentype { Token }
%error { parseError }
%monad { Alex } { >>= } { return }
%lexer { lexer } { Token _ TEOF }

%token
  class    { Token _ TClass }
  inherits { Token _ TInherits }
  if       { Token _ TIf }
  then     { Token _ TThen }
  else     { Token _ TElse }
  fi       { Token _ TFi }
  while    { Token _ TWhile }
  loop     { Token _ TLoop }
  pool     { Token _ TPool }
  case     { Token _ TCase }
  of       { Token _ TOf }
  esac     { Token _ TEsac }
  let      { Token _ TLet }
  in       { Token _ TIn }
  new      { Token _ TNew }
  not      { Token _ TNot }
  isvoid   { Token _ TIsVoid }
  bool     { Token _ (TBool _) }
  int      { Token _ (TInt _) }
  id       { Token _ (TId _) }
  type     { Token _ (TTy _) }
  string   { Token _ (TStr _) }
  '@'      { Token _ TAt }
  '.'      { Token _ TDot }
  ';'      { Token _ TSemi }
  ','      { Token _ TComma }
  ':'      { Token _ TColon }
  '{'      { Token _ TLBrace }
  '}'      { Token _ TRBrace }
  '('      { Token _ TLParen }
  ')'      { Token _ TRParen }
  '+'      { Token _ TPlus }
  '-'      { Token _ TMinus }
  '*'      { Token _ TStar }
  '/'      { Token _ TSlash }
  '~'      { Token _ TTilde }
  '='      { Token _ TEq }
  '<'      { Token _ TLt }
  '<='     { Token _ TLeq }
  '<-'     { Token _ TLArr }
  '=>'     { Token _ TRArr }

%right in
%right '<-'
%right not
%nonassoc '<' '<=' '='
%left '+' '-'
%left '*' '/'
%right isvoid
%right '~'
%left '@'
%left '.'

%%

Prog :: { Prog 'Parsed () }
  : Classes                                    { Prog (NE.reverse $1) }

Classes :: { NonEmpty (Class 'Parsed ()) }
  : Class                                      { $1 :| [] }
  | Classes Class                              { $2 <| $1 }

Class :: { Class 'Parsed () }
  : class type '{' Features '}'                { Cl (typ $2) Nothing (reverse $4) }
  | class type inherits type '{' Features '}'  { Cl (typ $2) (Just (typ $4)) (reverse $6) }

Features :: { [Feature 'Parsed ()] }
  : {- empty -}                                { [] }
  | Features Feature ';'                       { $2 : $1 }

Feature :: { Feature 'Parsed () }
  : id '(' {- Params -} ')' ':' type '{' '}'   { FMethod (name $1) [] (typ $5) placeholderExpr }
  | id ':' type                                { FAttr (name $1) (typ $3) Nothing }

{
parseError :: Token -> a
parseError _ = error "parse error"

lexer :: (Token -> Alex a) -> Alex a
lexer = (alexMonadScan >>=)

placeholderExpr :: Expr 'Parsed ()
placeholderExpr = IntLit (Loc "" 0 0) 0

name :: Token -> LId
name (Token loc (TId n)) = L loc n
name t                   = error $ "name: " ++ show t

typ :: Token -> LTy
typ (Token loc (TTy t)) = L loc t
typ t                   = error $ "typ: " ++ show t
}
