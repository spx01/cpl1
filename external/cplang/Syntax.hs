-- | The AST.
--
-- This is the big conceptual difference from ANTLR: ANTLR hands you a
-- *parse tree* (IfContext, IdContext, ...) and you walk it with a visitor to
-- build whatever you actually want. Happy has no parse tree at all. Each
-- grammar rule just computes a Haskell value, and that value is usually your
-- AST directly. The "# if", "# app", ... labels from the ANTLR grammar
-- become constructors here.
module Syntax where

type Type = String   -- "Int" | "Float" | "Bool"
type Name = String

data Def
  = VarDef  Type Name (Maybe Expr)            -- # var
  | ProcDef Type Name [(Type, Name)] [Stmt]   -- # proc
  deriving Show

data Stmt
  = SDef  Def
  | SExpr Expr
  deriving Show

data BinOp = Mul | Div | Add | Sub | Lt | Le | Eq
  deriving (Show, Eq)

data Expr
  = If     Expr Expr Expr            -- # if
  | App    Name [Expr]               -- # app
  | Neg    Expr                      -- # neg
  | BinOp  BinOp Expr Expr           -- # muldiv / # addsub / # cmp
  | For    Expr Expr Expr Expr       -- # for
  | Assign Name Expr                 -- # assign
  | Var    Name                      -- # id
  | IntLit   Integer                 -- # lit
  | FloatLit Double
  | BoolLit  Bool
  | Block  [Stmt]                    -- # eblk
  -- no constructor for # par: parentheses only matter for parsing,
  -- so they vanish from the AST.
  deriving Show

------------------------------------------------------------------------
-- A tiny s-expression printer, so the output resembles ANTLR's -tree view.

class Pretty a where
  pp :: a -> String

instance Pretty Stmt where
  pp (SDef d)  = pp d
  pp (SExpr e) = pp e

instance Pretty Def where
  pp (VarDef t x Nothing)  = sexp ["var", t, x]
  pp (VarDef t x (Just e)) = sexp ["var", t, x, pp e]
  pp (ProcDef t f ps body) =
    sexp ["proc", t, f, sexp [ t' ++ " " ++ x | (t', x) <- ps ], sexp (map pp body)]

instance Pretty Expr where
  pp (If c t e)     = sexp ["if", pp c, pp t, pp e]
  pp (App f as)     = sexp ("app" : f : map pp as)
  pp (Neg e)        = sexp ["neg", pp e]
  pp (BinOp o a b)  = sexp [opName o, pp a, pp b]
  pp (For i c s b)  = sexp ["for", pp i, pp c, pp s, pp b]
  pp (Assign x e)   = sexp ["=", x, pp e]
  pp (Var x)        = x
  pp (IntLit n)     = show n
  pp (FloatLit d)   = show d
  pp (BoolLit b)    = if b then "true" else "false"
  pp (Block ss)     = sexp ("block" : map pp ss)

opName :: BinOp -> String
opName o = case o of
  Mul -> "*"; Div -> "/"; Add -> "+"; Sub -> "-"
  Lt  -> "<"; Le  -> "<="; Eq -> "=="

sexp :: [String] -> String
sexp xs = "(" ++ unwords xs ++ ")"
