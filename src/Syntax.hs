module Syntax where

import Control.Comonad.Cofree
import Control.Comonad

data Loc = Loc
  { locFile :: FilePath
  , locLine :: !Int
  , locCol  :: !Int
  }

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

data ArithOp

data ExprF r
  -- constants
  = IntLitF  Integer
  | StrLitF  String
  | BoolLitF Bool

  -- identifiers
  | VarF Id

  -- assignment
  | AssignF LId r

  -- TODO: dispatch
  -- TODO: conditionals
  -- TODO: loops

  -- blocks
  | BlockF [r]

  -- TODO: let
  -- TODO: case
  -- TODO: new
  -- TODO: isvoid
  -- TODO: arithmetic (unary, binary)
  -- TODO: comparison
  deriving (Functor, Foldable, Traversable)

data Class a = Cl
  { clName     :: LTy
  , clParent   :: Maybe LTy
  , clFeatures :: [Feature a]
  } deriving (Functor, Foldable, Traversable)

data Attr a = Attr
  { aName :: LId
  , aTy   :: LTy
  , aInit :: Maybe (Expr a)
  } deriving (Functor, Foldable, Traversable)

data Method a = Method
  { meName   :: LId
  , meParams :: [Param]
  , meRet    :: LTy
  , meBody   :: Expr a
  } deriving (Functor, Foldable, Traversable)

data Feature a = FAttr (Attr a) | FMethod (Method a)
  deriving (Functor, Foldable, Traversable)

data Param = Param
  { paName :: LId
  , paTy   :: LTy
  }

type Expr a = Cofree ExprF (Loc, a)

newtype Prog a = Prog
  { prDefs :: [Class a]
  } deriving (Functor, Foldable, Traversable)

class HasLoc a where
  getLoc :: a -> Loc

instance HasLoc (Expr a) where
  getLoc = fst . extract

instance HasLoc (Class a) where
  getLoc = locOf . clName

instance HasLoc (Attr a) where
  getLoc = locOf . aName

instance HasLoc (Method a) where
  getLoc = locOf . meName

instance HasLoc (Feature a) where
  getLoc (FAttr a)   = getLoc a
  getLoc (FMethod m) = getLoc m

instance HasLoc Param where
  getLoc = locOf . paName

instance HasLoc (Located a) where
  getLoc = locOf
