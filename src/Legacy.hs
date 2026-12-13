{-# LANGUAGE TypeFamilies #-}
module Legacy where

import SyntaxIx
import Syntax qualified as S1
import Data.List.NonEmpty
import Data.Functor.Const
import Common
import IxRec
import ParserMonad qualified as P
import Parser qualified as P
import Lexer qualified as Lex
import Control.Comonad.Cofree qualified as CF
import Control.Arrow

defaultParams :: Lex.Params
defaultParams = Lex.defaultParams

runParser :: Lex.Params -> String -> (Maybe (Syntax SurfP (Const ()) ProgS), [ParseError])
runParser params inp = first (fmap syntax1'2) $ P.runP params inp P.parseProg

type family MapPhase (p :: S1.Phase) :: Phase where
  MapPhase S1.Parsed    = SurfP
  MapPhase S1.Desugared = CoreP

syntax1'2 ::
  ( Inv (S1.XLetMany p) ~ S1.Inv (S1.XLetMany p)
  , XLetMany (MapPhase p) ~ S1.XLetMany p
  , XSelfDispatch (MapPhase p) ~ S1.XSelfDispatch p)
  => S1.Prog p () -> Syntax (MapPhase p) (Const ()) ProgS
syntax1'2 (S1.Prog cs@(c :| _)) = w c :<< ProgF (cls <$> cs)
  where
    w :: (S1.HasLoc a) => a -> (Loc, Const () b)
    w = (, Const ()) . S1.getLoc
    cls c@(S1.Cl n p fs) = w c :<< ClassF (lty n) (lty <$> p) (feat <$> fs)
    lty t = w t :<< TyF (unLoc t)
    lid t = w t :<< IdF (unLoc t)
    lme t = w t :<< MeF (unLoc t)
    feat = \case { S1.FAttr' a -> fattr a; S1.FMethod' a -> fmeth a }
    fattr a = w a :<< FeatAttrF (attr a)
    fmeth m = w m :<< FeatMethF (meth m)
    attr a@(S1.Attr n t i) = w a :<< AttrF (lid n) (lty t) (expr <$> i)
    meth m@(S1.Method n ps r b) = w m :<< MethodF (lme n) (param <$> ps) (lty r) (expr b)
    param p@(S1.Param n t) = w p :<< ParamF (lid n) (lty t)
    bind (S1.Bind n t i) = w n :<< BindF (lid n) (lty t) (expr <$> i)
    branch (S1.Branch n t e) = w n :<< BranchF (lid n) (lty t) (expr e)
    arith = \case
      S1.OpAdd -> OpAdd
      S1.OpSub -> OpSub
      S1.OpMul -> OpMul
      S1.OpDiv -> OpDiv
    cmp = \case
      S1.OpLt -> OpLt
      S1.OpLe -> OpLe
    expr e = w e :<< case e of
      S1.IntLit _ a -> IntLitF a
      S1.StrLit _ a -> StrLitF a
      S1.BoolLit _ a -> BoolLitF a
      S1.Var _ a -> VarF (lid (l a))
      S1.Assign _ n e -> AssignF (lid n) (expr e)
      S1.New _ a -> NewF (lty a)
      S1.IsVoid _ a -> IsVoidF (expr a)
      S1.Not _ a -> NotF (expr a)
      S1.Neg _ a -> NegF (expr a)
      S1.Dispatch _ o t n as -> DispatchF (expr o) (lty <$> t) (lme n) (expr <$> as)
      S1.If _ i t e -> IfF (expr i) (expr t) (expr e)
      S1.While _ c b -> WhileF (expr c) (expr b)
      S1.Block _ b -> BlockF (expr <$> b)
      S1.Case _ e bs -> CaseF (expr e) (branch <$> bs)
      S1.Arith2 _ o l r -> Arith2F (arith o) (expr l) (expr r)
      S1.Cmp _ o l r -> CmpF (cmp o) (expr l) (expr r)
      S1.Eq _ l r -> EqF (expr l) (expr r)
      (_ CF.:< S1.Let1F x b e) -> Let1F x (bind b) (expr e)
      (_ CF.:< S1.LetManyF x bs e) -> LetManyF x (bind <$> bs) (expr e)
      (_ CF.:< S1.SelfDispatchF x n as) -> SelfDispatchF x (lme n) (expr <$> as)
      _ -> error "unreachable"
      where
        l = L (S1.getLoc e)
