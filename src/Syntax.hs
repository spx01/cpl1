{-# LANGUAGE TypeFamilies, PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-missing-pattern-synonym-signatures #-}
module Syntax where

import Control.Comonad.Cofree ( Cofree(..) )
import Control.Comonad ( Comonad(extract) )
import Data.List.NonEmpty ( NonEmpty )
import Data.Kind ( Type )
import Data.Void ( Void )
import Data.Functor.Foldable

data Loc = Loc
  { locFile :: FilePath
  , locLine :: !Int
  , locCol  :: !Int
  } deriving (Eq)

instance Show Loc where
  show (Loc f l c) = f ++ ":" ++ show l ++ ":" ++ show c

data Located a = L { locOf :: Loc, unLoc :: a }
  deriving (Functor, Foldable, Traversable)

instance (Show a) => Show (Located a) where
  show (L _ x) = show x

type Id  = String
type LId = Located Id

type Ty  = String
type LTy = Located Ty

data Phase = Parsed | Desugared

data ArithOp2 = OpAdd | OpSub | OpMul | OpDiv
data CmpOp    = OpLt | OpLe

data ExprF p r
  -- constants
  = IntLitF  Integer
  | StrLitF  String
  | BoolLitF Bool

  -- identifiers
  | VarF Id

  -- assignment
  | AssignF LId r

  -- dispatch
  | DispatchF r (Maybe LTy)          LId [r]
  | SelfDispatchF !(XSelfDispatch p) LId [r]

  -- conditionals
  | IfF r r r

  -- loops
  | WhileF r r

  -- blocks
  | BlockF (NonEmpty r)

  -- let
  | LetManyF !(XLetMany p)       (NonEmpty (Bind r)) r
  | Let1F    !(Inv (XLetMany p)) (Bind r) r

  -- case
  | CaseF (NonEmpty (Branch r))

  -- new
  | NewF LTy

  -- unary
  | IsVoidF r
  | NotF    r
  | NegF    r

  -- binary
  | Arith2F ArithOp2 r r
  | CmpF    CmpOp    r r
  | EqF              r r
  deriving (Functor, Foldable, Traversable)

type XSelfDispatch :: Phase -> Type
type family XSelfDispatch p where
  XSelfDispatch 'Parsed    = ()
  XSelfDispatch 'Desugared = Void

type XLetMany :: Phase -> Type
type family XLetMany p where
  XLetMany 'Parsed    = ()
  XLetMany 'Desugared = Void

type family Inv a where
  Inv ()   = Void
  Inv Void = ()

data Bind r = Bind
  { biName :: LId
  , biTy   :: LTy
  , biInit :: Maybe r
  } deriving (Functor, Foldable, Traversable)

data Branch r = Branch
  { brName :: LId
  , brTy   :: LTy
  , brBody :: r
  } deriving (Functor, Foldable, Traversable)

data Class p a = Cl
  { clName     :: LTy
  , clParent   :: Maybe LTy
  , clFeatures :: [Feature p a]
  } deriving (Functor, Foldable, Traversable)

data Attr p a = Attr
  { aName :: LId
  , aTy   :: LTy
  , aInit :: Maybe (Expr p a)
  } deriving (Functor, Foldable, Traversable)

data Method p a = Method
  { meName   :: LId
  , meParams :: [Param]
  , meRet    :: LTy
  , meBody   :: Expr p a
  } deriving (Functor, Foldable, Traversable)

data Feature p a = FAttr (Attr p a) | FMethod (Method p a)
  deriving (Functor, Foldable, Traversable)

fAttr :: LId -> LTy -> Maybe (Expr p a) -> Feature p a
fAttr name ty init = FAttr (Attr name ty init)

fMethod :: LId -> [Param] -> LTy -> Expr p a -> Feature p a
fMethod name params ret body = FMethod (Method name params ret body)

data Param = Param
  { paName :: LId
  , paTy   :: LTy
  }

type Expr p a = Cofree (ExprF p) (Loc, a)

newtype Prog p a = Prog
  { prDefs :: NonEmpty (Class p a)
  } deriving (Functor, Foldable, Traversable)

class HasLoc a where
  getLoc :: a -> Loc

instance HasLoc (Expr p a) where
  getLoc = fst . extract

instance HasLoc (Class p a) where
  getLoc = locOf . clName

instance HasLoc (Attr p a) where
  getLoc = locOf . aName

instance HasLoc (Method p a) where
  getLoc = locOf . meName

instance HasLoc (Feature p a) where
  getLoc (FAttr a)   = getLoc a
  getLoc (FMethod m) = getLoc m

instance HasLoc Param where
  getLoc = locOf . paName

instance HasLoc (Located a) where
  getLoc = locOf

pattern IntLit l x = (l, ()) :< IntLitF x
pattern StrLit l x = (l, ()) :< StrLitF x
pattern BoolLit l x = (l, ()) :< BoolLitF x
pattern Var l x = (l, ()) :< VarF x
pattern New l x = (l, ()) :< NewF x
pattern IsVoid l x = (l, ()) :< IsVoidF x
pattern Not l x = (l, ()) :< NotF x
pattern Neg l x = (l, ()) :< NegF x
pattern Dispatch l rx cast name args = (l, ()) :< DispatchF rx cast name args
pattern SelfDispatch l name args = (l, ()) :< SelfDispatchF () name args
pattern Assign l name e = (l, ()) :< AssignF name e
pattern If l c t e = (l, ()) :< IfF c t e
pattern While l c b = (l, ()) :< WhileF c b
pattern Block l es = (l, ()) :< BlockF es
pattern LetMany l binds body = (l, ()) :< LetManyF () binds body
pattern Let1 l bind body = (l, ()) :< Let1F () bind body
pattern Case l branches = (l, ()) :< CaseF branches
pattern Arith2 l op e1 e2 = (l, ()) :< Arith2F op e1 e2
pattern Cmp l op e1 e2 = (l, ()) :< CmpF op e1 e2
pattern Eq l e1 e2 = (l, ()) :< EqF e1 e2
