{-# LANGUAGE PartialTypeSignatures, NoFieldSelectors, OverloadedLabels #-}
module Passes.Type where

import Passes.Features
import SyntaxIx
import Data.Functor.Product
import Data.Functor.Const
import IxRec
import Common
import Control.Monad.Writer.CPS
import Data.Monoid ( Endo(..) )
import Control.Arrow
import Data.Map.Strict ( Map )
import Data.Map qualified as M
import Optics.Core hiding ( (:<) )
import GHC.Generics ( Generic )
import Control.Monad
import Data.Maybe
import Data.Foldable

data MethSig = MethSig
  { params :: [(Maybe VName, Ty)]
  , ret    :: Ty
  } deriving stock Generic

data ClassInfo = ClassInfo
  { parent  :: Maybe CName
  , methods :: Map MName MethSig
  } deriving stock Generic

data Env = Env
  { self    :: CName
  , classes :: Map CName ClassInfo
  , vars    :: Map VName Ty
  } deriving stock Generic

data Ty = TC CName | TSelf | TErr
type Err = Located TypePassError
type ErrEnv = ([Err], Env)

type ScopeM = Writer (Endo [Err])

type ScopedSyntax a = AnnU (Loc, ErrEnv) (SyntaxF CoreP) a

bindVar :: VName -> Ty -> Env -> Env
bindVar v c = #vars % at v ?~ c

type HCoalg f r = forall s. r s -> (HBase f) r s

scopeCoalg :: HCoalg (ScopedSyntax FF) (Product (Const ErrEnv) (Syntax CoreP FF))
scopeCoalg (Pair (Const ectx) n') = annotate $ case n of
  Let1F () b e ->
    let (es, ctx') = addBind b ctx
    in ([], Let1F () (k' es b) (under ctx' e))
  MethodF mn ps r b ->
    ([], MethodF (k mn) (k <$> ps) (k r) (under (addParams ps ctx) b))
  ClassF{} ->
    ([], hmap (under (addCenv ann ctx)) n)
  BranchF{} ->
    let (es, ctx') = addBranch n' ctx
    in (es, hmap (under ctx') n)
  _ -> ([], hmap k n)
  where
    (loc, FF ann) :<< n = n'
    k  :: _ ~> _; k = k' []
    k' :: _ -> _ ~> _; k' es = Pair (Const (es, ctx))
    under :: _ -> _ ~> _; under c' = Pair (Const ([], c'))
    (es0, ctx) = ectx
    annotate (es, x) = Pair (Const (loc, (es0 ++ es, ctx))) (FF ann) :<: x

addCenv :: ClassEnv -> Env -> Env
addCenv ce =
  addInvalidAttrs (toList $ ceInvalidAttrs ce)
  >>> addValidAttrs (ceValidAttrs ce)
  >>> (#self .~ ceName ce)
  where
    addInvalidAttrs as = #vars %~ (<> M.fromList ((, TErr) <$> as))
    addValidAttrs as = #vars %~ (<> fmap fromTySym as)
    fromTySym SelfType = TSelf
    fromTySym (CTy t) = TC (Name t)

addParams :: [Syntax CoreP FF ParamS] -> Env -> Env
addParams ps e0 = foldl' go e0 ps
  where
    go :: Env -> Syntax CoreP FF ParamS -> Env
    go e (_ :< ParamF i t) = case ss of
      Just ns
        | CTy ts <- ty, Nothing <- cu -> bindVar ns (TC (Name ts)) e
        | otherwise                   -> bindVar ns TErr e
      _ -> e
      where
        FF ty :<\ _ = t
        _ :< IdF s = i
        ss = checkNotSelf s
        cu = checkCUndef ty e

addBind :: Syntax CoreP FF BindS -> Env -> ErrEnv
addBind (_ :< BindF (idLoc :\< IdF s) t _) e =
  runW $ do
    when (null ss) $ scopeErr (L idLoc TLetIllegalName)
    case cu of
      Just undefCls -> scopeErr (L tyLoc $ TLetTyUndef (Name s) undefCls)
      Nothing       -> pure ()
    pure $ case ss of
      Just ns
        | Just _   <- cu -> bindVar ns TErr e
        | SelfType <- ty -> bindVar ns TSelf e
        | CTy ts   <- ty -> bindVar ns (TC (Name ts)) e
      Nothing -> e
  where
    (tyLoc, FF ty) :<< _ = t
    ss = checkNotSelf s
    cu = checkCUndef ty e

addBranch :: Syntax CoreP FF BranchS -> Env -> ErrEnv
addBranch (_ :< BranchF (idLoc :\< IdF s) t _) e =
  runW $ do
    when (null ss) $ scopeErr (L idLoc TBranchIllegalName)
    case cu of
      Just undefCls -> scopeErr (L tyLoc $ TBranchTyUndef (Name s) undefCls)
      Nothing       -> pure ()
    case ty of { SelfType -> scopeErr (L tyLoc TBranchTyIllegal); _ -> pure () }
    pure $ case ss of
      Just ns
        | CTy ts   <- ty, Nothing <- cu -> bindVar ns (TC (Name ts)) e
        | otherwise                     -> bindVar ns TErr e
      Nothing -> e
  where
    (tyLoc, FF ty) :<< _ = t
    ss = checkNotSelf s
    cu = checkCUndef ty e

checkNotSelf :: String -> Maybe VName
checkNotSelf "self" = Nothing
checkNotSelf s = Just (Name s)

checkCUndef :: TySym -> Env -> Maybe CName
checkCUndef SelfType _ = Nothing
checkCUndef (CTy s) e = let n = Name s in
  n <$ guard (isNothing $ e ^. #classes % at n)

runW :: ScopeM a -> ([Err], a)
runW m = let (a, w) = second (`appEndo` []) (runWriter m) in (w, a)

scopeErr :: Err -> ScopeM ()
scopeErr e = tell (Endo (e :))
