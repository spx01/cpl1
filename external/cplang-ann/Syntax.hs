{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The AST, annotated.
--
-- Design in one sentence: expressions are a base functor `ExprF` tied into a
-- tree with `Cofree`, so every expression node carries an annotation of a
-- type we choose (`Expr Loc` after parsing, `Expr (Loc, Ty)` after type
-- checking), while the non-expression syntax (statements, definitions,
-- parameters) is ordinary data with explicit `Located` fields.
--
-- The ANTLR guidance ("keep the Token in each node, and the
-- ParserRuleContext for the file name") translates to: keep a `Loc` (file,
-- line, column) on every node, and on every *name* that might appear in an
-- error message.
module Syntax
  ( -- * Locations
    Loc(..), Located(..)
    -- * Syntax
  , Type, Name, BinOp(..)
  , ExprF(..), StmtF(..), DefF(..), Param
  , Expr, Stmt, Def, Program
    -- * Smart patterns
  , pattern If, pattern App, pattern Neg, pattern BinOp, pattern For
  , pattern Assign, pattern Var, pattern IntLit, pattern FloatLit
  , pattern BoolLit, pattern Block
    -- * Cofree re-exports
  , Cofree(..), extract
    -- * Folding and printing
  , foldExpr, ppProgram, opName
  ) where

import Control.Comonad (extract)
import Control.Comonad.Cofree (Cofree(..))
import Data.List (intercalate)

------------------------------------------------------------------------
-- Locations

-- | Where something is. The file name is what ANTLR's ParserRuleContext was
-- being kept around for. Storing it in every Loc looks wasteful, but all
-- the Locs from one file share a single String in memory.
data Loc = Loc
  { locFile :: FilePath
  , locLine :: !Int
  , locCol  :: !Int
  } deriving (Eq, Ord)

-- | The conventional compiler-error format, which editors can jump to.
instance Show Loc where
  show (Loc f l c) = f ++ ":" ++ show l ++ ":" ++ show c

-- | A thing plus where it was written. Used for names and type names, since
-- those are what semantic errors point at ("undefined type Foo", "x is
-- already defined") and they aren't expression nodes themselves.
data Located a = L { locOf :: Loc, unLoc :: a }
  deriving (Functor, Foldable, Traversable)

instance Show a => Show (Located a) where
  show (L _ x) = show x

------------------------------------------------------------------------
-- Syntax

type Type = String
type Name = String

data BinOp = Mul | Div | Add | Sub | Lt | Le | Eq
  deriving (Show, Eq)

-- | One layer of expression. `r` is where the sub-expressions go.
data ExprF r
  = IfF     r r r
  | AppF    (Located Name) [r]
  | NegF    r
  | BinOpF  BinOp r r
  | ForF    r r r r
  | AssignF (Located Name) r
  | VarF    Name
  | IntLitF   Integer
  | FloatLitF Double
  | BoolLitF  Bool
  | BlockF  [StmtF r]          -- blocks hold statements, which hold `r`s
  deriving (Functor, Foldable, Traversable)

-- | Statements and definitions are parameterised by the expression type
-- too, so `fmap` / `traverse` on ExprF reach through them into nested
-- expressions. They're not recursive *on their own*: all recursion goes
-- through expressions. That's what lets a single Cofree cover the whole
-- tree. (COOL is similar: `let` bindings and `case` branches are
-- containers of expressions, just like BlockF here.)
data StmtF r
  = SDef  (DefF r)
  | SExpr r
  deriving (Functor, Foldable, Traversable)

type Param = (Located Type, Located Name)

data DefF r
  = VarDef  (Located Type) (Located Name) (Maybe r)
  | ProcDef (Located Type) (Located Name) [Param] [StmtF r]
  deriving (Functor, Foldable, Traversable)

-- | Cofree f a = a :< f (Cofree f a)
-- i.e. "an `a` at the root, plus one layer of `f` whose holes are more of
-- the same". Every node has an annotation; the leaves are just nodes whose
-- layer has no holes (VarF, IntLitF, ...).
type Expr a    = Cofree ExprF a
type Stmt a    = StmtF (Expr a)
type Def a     = DefF (Expr a)
type Program a = [Stmt a]

------------------------------------------------------------------------
-- Pattern synonyms
--
-- Without these, every pattern match in every later pass looks like
-- `(loc :< BinOpF op l r)`. With them it's `BinOp loc op l r`, and the code
-- reads as if Expr were an ordinary ADT whose first field is an annotation.
-- They're bidirectional, so the parser uses them to *build* nodes too.

pattern If :: a -> Expr a -> Expr a -> Expr a -> Expr a
pattern If a c t e = a :< IfF c t e

pattern App :: a -> Located Name -> [Expr a] -> Expr a
pattern App a f xs = a :< AppF f xs

pattern Neg :: a -> Expr a -> Expr a
pattern Neg a e = a :< NegF e

pattern BinOp :: a -> BinOp -> Expr a -> Expr a -> Expr a
pattern BinOp a op l r = a :< BinOpF op l r

pattern For :: a -> Expr a -> Expr a -> Expr a -> Expr a -> Expr a
pattern For a i c s b = a :< ForF i c s b

pattern Assign :: a -> Located Name -> Expr a -> Expr a
pattern Assign a x e = a :< AssignF x e

pattern Var :: a -> Name -> Expr a
pattern Var a x = a :< VarF x

pattern IntLit :: a -> Integer -> Expr a
pattern IntLit a n = a :< IntLitF n

pattern FloatLit :: a -> Double -> Expr a
pattern FloatLit a d = a :< FloatLitF d

pattern BoolLit :: a -> Bool -> Expr a
pattern BoolLit a b = a :< BoolLitF b

pattern Block :: a -> [Stmt a] -> Expr a
pattern Block a ss = a :< BlockF ss

-- Tells GHC's exhaustiveness checker that these cover every Expr.
{-# COMPLETE If, App, Neg, BinOp, For, Assign, Var, IntLit, FloatLit, BoolLit, Block #-}

------------------------------------------------------------------------
-- Folding

-- | The catamorphism for Cofree: the algebra sees the annotation and a layer
-- whose children have already been folded. That's the whole of what
-- recursion-schemes would give us here, so we don't need the dependency.
foldExpr :: (a -> ExprF b -> b) -> Expr a -> b
foldExpr alg (a :< layer) = alg a (fmap (foldExpr alg) layer)

------------------------------------------------------------------------
-- Printing
--
-- The printer is a fold, and it's polymorphic in the annotation: you pass
-- in how to show one. The same code prints `Expr Loc` after parsing and
-- `Expr (Loc, Ty)` after checking.

ppProgram :: (a -> String) -> Program a -> String
ppProgram showAnn = intercalate "\n" . map (ppStmt (ppExpr showAnn))

ppExpr :: (a -> String) -> Expr a -> String
ppExpr showAnn = foldExpr alg
  where
    node a xs = "(" ++ unwords ((head xs ++ "@" ++ showAnn a) : tail xs) ++ ")"
    alg a layer = case layer of
      IfF c t e       -> node a ["if", c, t, e]
      AppF f xs       -> node a ("app" : unLoc f : xs)
      NegF e          -> node a ["neg", e]
      BinOpF o l r    -> node a [opName o, l, r]
      ForF i c s b    -> node a ["for", i, c, s, b]
      AssignF x e     -> node a ["=", unLoc x, e]
      VarF x          -> x ++ "@" ++ showAnn a
      IntLitF n       -> show n ++ "@" ++ showAnn a
      FloatLitF d     -> show d ++ "@" ++ showAnn a
      BoolLitF b      -> (if b then "true" else "false") ++ "@" ++ showAnn a
      BlockF ss       -> node a ("block" : map (ppStmt id) ss)

-- Statements are printed given a printer for their expressions. For nested
-- statements (inside a block) the expressions are already strings.
ppStmt :: (r -> String) -> StmtF r -> String
ppStmt p (SExpr e) = p e
ppStmt p (SDef d)  = case d of
  VarDef t x me      -> "(var " ++ located t ++ " " ++ located x ++ maybe "" ((" " ++) . p) me ++ ")"
  ProcDef t f ps body ->
    "(proc " ++ located t ++ " " ++ located f
      ++ " (" ++ unwords [ located pt ++ " " ++ located px | (pt, px) <- ps ] ++ ")"
      ++ " (" ++ unwords (map (ppStmt p) body) ++ "))"
  where
    located (L l x) = x ++ "@" ++ show (locLine l) ++ ":" ++ show (locCol l)

opName :: BinOp -> String
opName o = case o of
  Mul -> "*"; Div -> "/"; Add -> "+"; Sub -> "-"
  Lt  -> "<"; Le  -> "<="; Eq -> "=="
