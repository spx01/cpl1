{-# LANGUAGE PatternSynonyms #-}

-- | A small type checker, mostly to show what the annotations buy you.
--
--   checkProgram :: Program Loc -> (Program (Loc, Ty), [Error])
--
-- Same tree shape in and out. Only the annotation type changes: from "where
-- is this node" to "where is this node, and what type does it have". That's
-- the tema 1 -> tema 2 story in one line.
--
-- CPLang has no official typing rules, so these are invented, but in the
-- spirit of COOL's: Int widens to Float, the condition of if/for must be a
-- Bool, a block's value is its last statement's, and procedures may recurse.
-- Blocks open a new scope; shadowing an outer name is fine, redefining one
-- in the same scope is an error.
module Check (Ty(..), Error, checkProgram) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, unless, when, zipWithM_)
import Control.Monad.Writer (Writer, runWriter, tell)
import Data.List (sortOn)
import qualified Data.Map as M

import Syntax

data Ty = TyInt | TyFloat | TyBool | TyErr
  deriving Eq

instance Show Ty where
  show TyInt   = "Int"
  show TyFloat = "Float"
  show TyBool  = "Bool"
  show TyErr   = "<error>"

-- TyErr is the "already reported" type: anything involving it is quietly
-- accepted, so one mistake doesn't cause a cascade of follow-up errors.

type Error = (Loc, String)

------------------------------------------------------------------------
-- Environments

-- What a name refers to, and *where it was defined*. The definition site is
-- what lets us say "previous definition at file:line:col".
data Binding = BVar Ty Loc | BProc [Ty] Ty Loc

bindLoc :: Binding -> Loc
bindLoc (BVar _ l)    = l
bindLoc (BProc _ _ l) = l

-- | Innermost scope first.
newtype Env = Env [M.Map Name Binding]

lookupName :: Name -> Env -> Maybe Binding
lookupName x (Env scopes) = foldr (\s rest -> M.lookup x s <|> rest) Nothing scopes

pushScope :: Env -> Env
pushScope (Env ss) = Env (M.empty : ss)

-- | Add a name to the innermost scope, complaining if it's already there.
define :: Located Name -> Binding -> Env -> Check Env
define (L l x) b env@(Env (s : ss)) = case M.lookup x s of
  Just old -> do
    err l (x ++ " is already defined in this scope (previous definition at "
             ++ show (bindLoc old) ++ ")")
    return env
  Nothing -> return (Env (M.insert x b s : ss))
define _ _ (Env []) = error "define: no scope"

------------------------------------------------------------------------
-- The checking monad: just a log of errors.

type Check = Writer [Error]

err :: Loc -> String -> Check ()
err l msg = tell [(l, msg)]

------------------------------------------------------------------------
-- Types

toTy :: Located Type -> Ty
toTy (L _ t) = case t of
  "Int"   -> TyInt
  "Float" -> TyFloat
  _       -> TyBool       -- the lexer only produces these three

numeric :: Ty -> Bool
numeric t = t == TyInt || t == TyFloat

-- | Can a value of the first type go where the second is expected?
fits :: Ty -> Ty -> Bool
fits TyErr _       = True
fits _     TyErr   = True
fits TyInt TyFloat = True
fits a     b       = a == b

-- | Least common type of two branches, if there is one.
joinTy :: Ty -> Ty -> Maybe Ty
joinTy a b
  | a == TyErr || b == TyErr     = Just TyErr
  | a == b                       = Just a
  | numeric a && numeric b       = Just TyFloat
  | otherwise                    = Nothing

-- | The type annotation of a checked node. `extract` is from Comonad: it
-- reads the annotation at the root of a Cofree.
tyOf :: Expr (Loc, Ty) -> Ty
tyOf = snd . extract

-- | Complain unless a checked sub-expression has (a subtype of) the expected
-- type. The error points at the sub-expression's own location, which we
-- get for free from its annotation, so nobody has to pass locations around.
expect :: Ty -> String -> Expr (Loc, Ty) -> Check ()
expect want what e =
  unless (tyOf e `fits` want) $
    err (fst (extract e))
        (what ++ " should be " ++ show want ++ ", but has type " ++ show (tyOf e))

------------------------------------------------------------------------
-- Expressions

checkExpr :: Env -> Expr Loc -> Check (Expr (Loc, Ty))
checkExpr env expr = case expr of
  IntLit   l n -> return (IntLit   (l, TyInt)   n)
  FloatLit l d -> return (FloatLit (l, TyFloat) d)
  BoolLit  l b -> return (BoolLit  (l, TyBool)  b)

  Var l x -> do
    t <- case lookupName x env of
      Just (BVar t _)  -> return t
      Just BProc{}     -> TyErr <$ err l (x ++ " is a procedure, not a variable")
      Nothing          -> TyErr <$ err l ("undefined variable " ++ x)
    return (Var (l, t) x)

  Neg l e -> do
    e' <- go e
    let t = tyOf e'
    t' <- if t == TyErr || numeric t
            then return t
            else TyErr <$ err l ("cannot negate a value of type " ++ show t)
    return (Neg (l, t') e')

  BinOp l op a b -> do
    a' <- go a
    b' <- go b
    t  <- binOpType l op (tyOf a') (tyOf b')
    return (BinOp (l, t) op a' b')

  If l c th el -> do
    c'  <- go c
    th' <- go th
    el' <- go el
    expect TyBool "the condition of if" c'
    t <- case joinTy (tyOf th') (tyOf el') of
      Just t  -> return t
      Nothing -> TyErr <$ err l ("the branches of if have different types, "
                                 ++ show (tyOf th') ++ " and " ++ show (tyOf el'))
    return (If (l, t) c' th' el')

  For l i c s body -> do
    i' <- go i
    c' <- go c
    s' <- go s
    body' <- go body
    expect TyBool "the condition of for" c'
    return (For (l, tyOf body') i' c' s' body')

  Assign l x@(L xl name) rhs -> do
    rhs' <- go rhs
    t <- case lookupName name env of
      Just (BVar t _) -> t <$ expect t ("the value assigned to " ++ name) rhs'
      Just BProc{}    -> TyErr <$ err xl ("cannot assign to procedure " ++ name)
      Nothing         -> TyErr <$ err xl ("undefined variable " ++ name)
    return (Assign (l, t) x rhs')

  App l f@(L fl name) args -> do
    args' <- mapM go args
    t <- case lookupName name env of
      Just (BProc params ret _) -> do
        when (length params /= length args) $
          err fl (name ++ " expects " ++ show (length params)
                  ++ " argument(s), but got " ++ show (length args))
        zipWithM_ (\(i, p) a -> expect p ("argument " ++ show i ++ " of " ++ name) a)
                  (zip [1 :: Int ..] params) args'
        return ret
      Just BVar{} -> TyErr <$ err fl (name ++ " is a variable, not a procedure")
      Nothing     -> TyErr <$ err fl ("undefined procedure " ++ name)
    return (App (l, t) f args')

  Block l ss -> do
    (_, ss', mt) <- checkStmts (pushScope env) ss
    t <- maybe (TyErr <$ err l "an empty block has no value") return mt
    return (Block (l, t) ss')
  where
    go = checkExpr env

binOpType :: Loc -> BinOp -> Ty -> Ty -> Check Ty
binOpType l op a b
  | a == TyErr || b == TyErr = return TyErr
  | op `elem` [Mul, Div, Add, Sub], numeric a && numeric b
      = return (maybe TyErr id (joinTy a b))
  | op `elem` [Lt, Le], numeric a && numeric b
      = return TyBool
  | op == Eq, Just _ <- joinTy a b
      = return TyBool
  | otherwise
      = TyErr <$ err l ("operands of " ++ opName op ++ " have incompatible types "
                        ++ show a ++ " and " ++ show b)

------------------------------------------------------------------------
-- Statements

-- | Check statements in order, threading the environment so later ones see
-- earlier definitions. Also returns the type of the last one: a block's
-- value.
checkStmts :: Env -> [Stmt Loc] -> Check (Env, [Stmt (Loc, Ty)], Maybe Ty)
checkStmts env []       = return (env, [], Nothing)
checkStmts env (s : ss) = do
  (env', s', t)    <- checkStmt env s
  (env'', ss', mt) <- checkStmts env' ss
  return (env'', s' : ss', mt <|> Just t)

checkStmt :: Env -> Stmt Loc -> Check (Env, Stmt (Loc, Ty), Ty)
checkStmt env (SExpr e) = do
  e' <- checkExpr env e
  return (env, SExpr e', tyOf e')

checkStmt env (SDef (VarDef lt x minit)) = do
  -- The initialiser is checked *before* x is in scope: `Int x = x;` is an
  -- error, not a self-reference.
  minit' <- traverse (checkExpr env) minit
  let t = toTy lt
  mapM_ (expect t ("the initialiser of " ++ unLoc x)) minit'
  env' <- define x (BVar t (locOf x)) env
  return (env', SDef (VarDef lt x minit'), t)

checkStmt env (SDef (ProcDef lt f params body)) = do
  let ret = toTy lt
  -- Define the procedure first so its body can call it recursively.
  env1 <- define f (BProc (map (toTy . fst) params) ret (locOf f)) env
  -- Parameters and the body's own definitions share one scope, so a local
  -- that reuses a parameter's name is reported as a redefinition.
  envBody <- foldM (\e (pt, px) -> define px (BVar (toTy pt) (locOf px)) e)
                   (pushScope env1) params
  (_, body', mt) <- checkStmts envBody body
  case mt of
    Nothing -> err (locOf f) ("procedure " ++ unLoc f ++ " has an empty body")
    Just t  -> unless (t `fits` ret) $
      err (locOf f) ("procedure " ++ unLoc f ++ " is declared to return "
                     ++ show ret ++ ", but its body has type " ++ show t)
  return (env1, SDef (ProcDef lt f params body'), ret)

------------------------------------------------------------------------

checkProgram :: Program Loc -> (Program (Loc, Ty), [Error])
checkProgram prog = (prog', sortOn fst errs)
  where
    ((_, prog', _), errs) = runWriter (checkStmts (Env [M.empty]) prog)
