{-# LANGUAGE TypeFamilies, RecordWildCards, QuantifiedConstraints, TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-partial-fields #-}
{-# LANGUAGE UndecidableInstances #-}
module SyntaxIx where

import Data.Kind
import Data.Void
import Data.List.NonEmpty
import IxRec
import Common
import TH.Rephase
import Data.Singletons.TH
import Data.Eq.Singletons
import Data.Bool.Singletons
import Data.Singletons.Decide ()

$(singletons [d| data Sort = ProgS | ClassS | BindS | FeatureS | ParamS | BranchS | ExprS | IdS | TyS | MeS | MethodS | AttrS deriving (Eq) |])

data Phase = SurfP | CoreP

data ArithOp2 = OpAdd | OpSub | OpMul | OpDiv
  deriving (Show, Eq)
data CmpOp    = OpLt | OpLe
  deriving (Show, Eq)

data SyntaxF (p :: Phase) (r :: Sort -> Type) (s :: Sort) where
  IdF :: String -> SyntaxF p r IdS
  TyF :: String -> SyntaxF p r TyS
  MeF :: String -> SyntaxF p r MeS

  ProgF :: NonEmpty (r ClassS) -> SyntaxF p r ProgS

  ClassF ::
    { clName     :: r TyS
    , clParent   :: Maybe (r TyS)
    , clFeatures :: [r FeatureS] }
    -> SyntaxF p r ClassS

  FeatAttrF :: r AttrS -> SyntaxF p r FeatureS
  FeatMethF :: r MethodS -> SyntaxF p r FeatureS

  AttrF ::
    { aName :: r IdS
    , aTy   :: r TyS
    , aInit :: Maybe (r ExprS)
    } -> SyntaxF p r AttrS
  MethodF ::
    { meName   :: r MeS
    , meParams :: [r ParamS]
    , meRet    :: r TyS
    , meBody   :: r ExprS
    } -> SyntaxF p r MethodS
  ParamF ::
    { paName :: r IdS
    , paTy   :: r TyS
    } -> SyntaxF p r ParamS

  BindF ::
    { biName :: r IdS
    , biTy   :: r TyS
    , biInit :: Maybe (r ExprS)
    } -> SyntaxF p r BindS

  BranchF ::
    { brName :: r IdS
    , brTy   :: r TyS
    , brBody :: r ExprS
    } -> SyntaxF p r BranchS

  IntLitF  :: Integer -> SyntaxF p r ExprS
  StrLitF  :: String  -> SyntaxF p r ExprS
  BoolLitF :: Bool    -> SyntaxF p r ExprS
  VarF     :: r IdS   -> SyntaxF p r ExprS

  AssignF :: r IdS -> r ExprS -> SyntaxF p r ExprS

  DispatchF ::
    { diObj  :: r ExprS
    , diAt   :: Maybe (r TyS)
    , diMeth :: r MeS
    , diArgs :: [r ExprS]
    } -> SyntaxF p r ExprS
  SelfDispatchF ::
    { disX    :: !(XSelfDispatch p)
    , disMeth :: r MeS
    , disArgs :: [r ExprS]
    } -> SyntaxF p r ExprS

  IfF :: r ExprS -> r ExprS -> r ExprS -> SyntaxF p r ExprS
  WhileF :: r ExprS -> r ExprS -> SyntaxF p r ExprS
  BlockF :: NonEmpty (r ExprS) -> SyntaxF p r ExprS

  LetManyF :: !(XLetMany p) -> NonEmpty (r BindS) -> r ExprS
    -> SyntaxF p r ExprS
  Let1F :: !(Inv (XLetMany p)) -> r BindS -> r ExprS
    -> SyntaxF p r ExprS

  CaseF :: r ExprS -> NonEmpty (r BranchS) -> SyntaxF p r ExprS

  NewF :: r TyS -> SyntaxF p r ExprS

  IsVoidF :: r ExprS -> SyntaxF p r ExprS
  NotF    :: r ExprS -> SyntaxF p r ExprS
  NegF    :: r ExprS -> SyntaxF p r ExprS

  Arith2F :: ArithOp2 -> r ExprS -> r ExprS -> SyntaxF p r ExprS
  CmpF    :: CmpOp    -> r ExprS -> r ExprS -> SyntaxF p r ExprS
  EqF     ::             r ExprS -> r ExprS -> SyntaxF p r ExprS

type family XSelfDispatch (p :: Phase) :: Type where
  XSelfDispatch SurfP = ()
  XSelfDispatch CoreP = Void

type family XLetMany p where
  XLetMany SurfP = ()
  XLetMany CoreP = Void

type family Inv a where
  Inv ()   = Void
  Inv Void = ()

type Syntax p a = AnnU Loc (SyntaxF p) a
type Syntax' p a = Ann (SyntaxF p) a

sortOf :: SyntaxF p r s -> SSort s
sortOf = \case
  IdF{} -> SIdS
  TyF{} -> STyS
  MeF{} -> SMeS
  ProgF{} -> SProgS
  ClassF{} -> SClassS
  FeatAttrF{} -> SFeatureS
  FeatMethF{} -> SFeatureS
  AttrF{} -> SAttrS
  MethodF{} -> SMethodS
  ParamF{} -> SParamS
  BindF{} -> SBindS
  BranchF{} -> SBranchS
  IntLitF{} -> SExprS
  StrLitF{} -> SExprS
  BoolLitF{} -> SExprS
  VarF{} -> SExprS
  AssignF{} -> SExprS
  DispatchF{} -> SExprS
  SelfDispatchF{} -> SExprS
  IfF{} -> SExprS
  WhileF{} -> SExprS
  BlockF{} -> SExprS
  LetManyF{} -> SExprS
  Let1F{} -> SExprS
  CaseF{} -> SExprS
  NewF{} -> SExprS
  IsVoidF{} -> SExprS
  NotF{} -> SExprS
  NegF{} -> SExprS
  Arith2F{} -> SExprS
  CmpF{} -> SExprS
  EqF{} -> SExprS

instance HTraversable (SyntaxF p) where
  htraverse _ (IdF a1) = pure (IdF a1)
  htraverse _ (TyF a1) = pure (TyF a1)
  htraverse _ (MeF a1) = pure (MeF a1)
  htraverse f (ProgF cs) = ProgF <$> traverse f cs
  htraverse f ClassF{..} = ClassF <$> f clName <*> traverse f clParent <*> traverse f clFeatures
  htraverse f (FeatAttrF a1) = FeatAttrF <$> f a1
  htraverse f (FeatMethF a1) = FeatMethF <$> f a1
  htraverse f AttrF{..} = AttrF <$> f aName <*> f aTy <*> traverse f aInit
  htraverse f MethodF{..} = MethodF <$> f meName <*> traverse f meParams <*> f meRet <*> f meBody
  htraverse f BindF{..} = BindF <$> f biName <*> f biTy <*> traverse f biInit
  htraverse f BranchF{..} = BranchF <$> f brName <*> f brTy <*> f brBody
  htraverse _ (IntLitF a1) = pure (IntLitF a1)
  htraverse _ (StrLitF a1) = pure (StrLitF a1)
  htraverse _ (BoolLitF a1) = pure (BoolLitF a1)
  htraverse f (VarF a1) = VarF <$> f a1
  htraverse f (AssignF a1 a2) = AssignF <$> f a1 <*> f a2
  htraverse f (DispatchF a1 a2 a3 a4) = DispatchF <$> f a1 <*> traverse f a2 <*> f a3 <*> traverse f a4
  htraverse f (SelfDispatchF a1 a2 a3) = SelfDispatchF a1 <$> f a2 <*> traverse f a3
  htraverse f (IfF a1 a2 a3) = IfF <$> f a1 <*> f a2 <*> f a3
  htraverse f (WhileF a1 a2) = WhileF <$> f a1 <*> f a2
  htraverse f (BlockF a1) = BlockF <$> traverse f a1
  htraverse f (LetManyF a1 a2 a3) = LetManyF a1 <$> traverse f a2 <*> f a3
  htraverse f (Let1F a1 a2 a3) = Let1F a1 <$> f a2 <*> f a3
  htraverse f (CaseF a1 a2) = CaseF <$> f a1 <*> traverse f a2
  htraverse f (NewF a1) = NewF <$> f a1
  htraverse f (IsVoidF a1) = IsVoidF <$> f a1
  htraverse f (NotF a1) = NotF <$> f a1
  htraverse f (NegF a1) = NegF <$> f a1
  htraverse f (Arith2F a1 a2 a3) = Arith2F a1 <$> f a2 <*> f a3
  htraverse f (CmpF a1 a2 a3) = CmpF a1 <$> f a2 <*> f a3
  htraverse f (EqF a1 a2) = EqF <$> f a1 <*> f a2
  htraverse f (ParamF a1 a2) = ParamF <$> f a1 <*> f a2

deriving instance
  (forall x. Show (r x), ShowPhase p) => Show (SyntaxF p r s)

type ShowPhase p = (Show (Inv (XLetMany p)), Show (XLetMany p), Show (XSelfDispatch p))

deriveRephase ''SyntaxF
