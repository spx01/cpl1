{
{-# LANGUAGE RecordWildCards #-}
module Parser where

import Lexer
import Syntax
import Data.List.NonEmpty ( NonEmpty(..), (<|) )
import Data.List.NonEmpty qualified as NE
import Control.Comonad.Cofree ( Cofree(..) )
import Data.Foldable ( toList )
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

SepBy(p, sep)
  : {- empty -}                                          { [] }
  | SepBy1_(p, sep)                                      { reverse (toList $1) }

SepBy1_(p, sep)
  : p                                                    { $1 :| [] }
  | SepBy1_(p, sep) sep p                                { $3 <| $1 }

SepBy1(p, sep)
  : SepBy1_(p, sep)                                      { NE.reverse $1 }

Prog :: { Prog 'Parsed () }
  : Classes                                              { Prog (NE.reverse $1) }

Classes :: { NonEmpty (Class 'Parsed ()) }
  : Class ';'                                            { $1 :| [] }
  | Classes Class ';'                                    { $2 <| $1 }

Class :: { Class 'Parsed () }
  : class type '{' Features '}'                          { Cl (typ $2) Nothing (reverse $4) }
  | class type inherits type '{' Features '}'            { Cl (typ $2) (Just (typ $4)) (reverse $6) }

Features :: { [Feature 'Parsed ()] }
  : {- empty -}                                          { [] }
  | Features Feature ';'                                 { $2 : $1 }

Feature :: { Feature 'Parsed () }
  : id '(' SepBy(Param, ',') ')' ':' type '{' Expr '}'   { FMethod (name $1) $3 (typ $6) $8 }
  | id ':' type                                          { FAttr (name $1) (typ $3) Nothing }
  | id ':' type '<-' Expr                                { FAttr (name $1) (typ $3) (Just $5) }

Param :: { Param }
  : id ':' type                                          { Param (name $1) (typ $3) }

Bind :: { Bind (Expr 'Parsed ()) }
  : id ':' type                                          { Bind (name $1) (typ $3) Nothing }
  | id ':' type '<-' Expr                                { Bind (name $1) (typ $3) (Just $5) }

Branches :: { NonEmpty (Branch (Expr 'Parsed ())) }
  : Branch ';'                                           { $1 :| [] }
  | Branches Branch ';'                                  { $2 <| $1 }

Branch :: { Branch (Expr 'Parsed ()) }
  : id ':' type '=>' Expr                                { Branch (name $1) (typ $3) $5 }

Exprs :: { NonEmpty (Expr 'Parsed ()) }
  : Expr ';'                                             { $1 :| [] }
  | Exprs Expr ';'                                       { $2 <| $1 }

Expr :: { Expr 'Parsed () }
  : int                                                  { intLit $1 }
  | string                                               { strLit $1 }
  | bool                                                 { boolLit $1 }
  | id                                                   { let L l x = name $1 in Var l x }
  | id '<-' Expr                                         { (Assign `inLoc` $2) (name $1) $3 }
  | Expr '.' id '(' SepBy(Expr, ',') ')'                 { (Dispatch `inLoc` $2) $1 Nothing (name $3) $5 }
  | Expr '@' type '.' id '(' SepBy(Expr, ',') ')'        { (Dispatch `inLoc` $4) $1 (Just (typ $3)) (name $5) $7 }
  | id '(' SepBy(Expr, ',') ')'                          { (SelfDispatch `inLoc` $2) (name $1) $3 }
  | if Expr then Expr else Expr fi                       { (If `inLoc` $1) $2 $4 $6 }
  | while Expr loop Expr pool                            { (While `inLoc` $1) $2 $4 }
  | '{' Exprs '}'                                        { (Block `inLoc` $1) (NE.reverse $2) }
  | let SepBy1(Bind, ',') in Expr                        { (LetMany `inLoc` $1) $2 $4 }
  | case Expr of Branches esac                           { (Case `inLoc` $1) $2 (NE.reverse $4) }
  | new type                                             { (New `inLoc` $1) (typ $2) }
  | isvoid Expr                                          { (IsVoid `inLoc` $1) $2 }
  | not Expr                                             { (Not `inLoc` $1) $2 }
  | '~' Expr                                             { (Neg `inLoc` $1) $2 }
  | Expr '+'  Expr                                       { (Arith2 `inLoc` $2) OpAdd $1 $3 }
  | Expr '-'  Expr                                       { (Arith2 `inLoc` $2) OpSub $1 $3 }
  | Expr '*'  Expr                                       { (Arith2 `inLoc` $2) OpMul $1 $3 }
  | Expr '/'  Expr                                       { (Arith2 `inLoc` $2) OpDiv $1 $3 }
  | Expr '=' Expr                                        { (Eq `inLoc` $2) $1 $3 }
  | Expr '<'  Expr                                       { (Cmp `inLoc` $2) OpLt $1 $3 }
  | Expr '<=' Expr                                       { (Cmp `inLoc` $2) OpLe $1 $3 }
  | '(' Expr ')'                                         { $2 }


{
parseError :: Token -> Alex a
parseError (Token loc cls) = alexError $
  errLoc loc $
    case cls of
      TError e -> errTok e
      TEOF     -> errEOF
      _        -> errGeneric cls

errEOF :: String
errEOF = "Syntax error: Unexpected EOF"

errGeneric :: TokenClass -> String
errGeneric cls = "Syntax error: Unexpected token " ++ show cls

errLoc :: Loc -> String -> String
errLoc Loc{..} msg = concat
  ["\"", locFile, "\", line ", show locLine, ":", show locCol, ", ", msg, "\n"]

errTok :: Error -> String
errTok e = "Lexical error: " ++ aux e
  where
    aux (InvalidChar c) = "Invalid character: " ++ [c]
    aux BCTerminator    = "Unmatched *)"
    aux BCEOF           = "EOF in comment"
    aux StrEOF          = "EOF in string constant"
    aux StrUnescNL      = "Unterminated string constant"
    aux StrLenExc       = "String constant too long"
    aux StrNul          = "String contains null character"

lexer :: (Token -> Alex a) -> Alex a
lexer = (alexMonadScan >>=)

name :: Token -> LId
name (Token loc (TId n)) = L loc n
name t                   = error $ "name: " ++ show t

typ :: Token -> LTy
typ (Token loc (TTy t)) = L loc t
typ t                   = error $ "typ: " ++ show t

intLit, strLit, boolLit :: Token -> Expr p ()
intLit (Token l (TInt n))   = IntLit l n
intLit t                    = error $ "intLit: " ++ show t
strLit (Token l (TStr s))   = StrLit l s
strLit t                    = error $ "strLit: " ++ show t
boolLit (Token l (TBool b)) = BoolLit l b
boolLit t                   = error $ "boolLit: " ++ show t

inLoc :: (Loc -> a) -> Token -> a
inLoc f t = f (tokLoc t)
}
