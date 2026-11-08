{-# LANGUAGE RecordWildCards #-}

module TreePrinter where

import Syntax
import Data.Tree ( Tree(..) )
import Data.Functor.Foldable
import Data.Foldable
import Data.Maybe ( maybeToList )
import Control.Comonad.Trans.Cofree (CofreeF(..))
import Data.Functor.Base
import Common

leaf :: String -> Tree String
leaf s = Node s []

leafL :: Located String -> Tree String
leafL = leaf . unLoc

progTree :: Prog p a -> Tree String
progTree (Prog cs) = Node "program" (classTree <$> toList cs)

classTree :: Class p a -> Tree String
classTree Cl{..} = Node "class" $
  leafL clName :
    maybeToList (leafL <$> clParent) ++ fmap featureTree clFeatures

featureTree :: Feature p a -> Tree String
featureTree (FAttr' a)    = attrTree a
featureTree (FMethod' me) = methodTree me

attrTree :: Attr p a -> Tree String
attrTree Attr{..} = Node "attribute" $
  [leafL aName, leafL aTy] ++ maybeToList (exprTree <$> aInit)

methodTree :: Method p a -> Tree String
methodTree Method{..} = Node "method" $
  leafL meName : fmap paramTree meParams ++ [leafL meRet, exprTree meBody]

paramTree :: Param -> Tree String
paramTree Param{..} = Node "formal" [leafL paName, leafL paTy]

bindTree :: Bind (Tree String) -> Tree String
bindTree Bind{..} = Node "local" $
  [leafL biName, leafL biTy] ++ maybeToList biInit

branchTree :: Branch (Tree String) -> Tree String
branchTree Branch{..} = Node "case branch"
  [leafL brName, leafL brTy, brBody]

arithSym :: ArithOp2 -> String
arithSym OpAdd = "+"
arithSym OpSub = "-"
arithSym OpMul = "*"
arithSym OpDiv = "/"

cmpSym :: CmpOp -> String
cmpSym OpLt = "<"
cmpSym OpLe = "<="

exprTree :: Expr p a -> Tree String
exprTree = cata go'
  where
    go' (_ :< x) = go x
    go (IntLitF i)               = leaf (show i)
    go (StrLitF s)               = leaf s
    go (BoolLitF b)              = leaf $ if b then "true" else "false"
    go (VarF i)                  = leaf i
    go (AssignF i e)             = Node "<-" [leafL i, e]
    go (DispatchF e1 mt me args) = Node "." $
      e1 : maybeToList (leafL <$> mt) ++ [leafL me] ++ args
    go (SelfDispatchF _ me args) = Node "implicit dispatch" $ leafL me : args
    go (IfF c t e)               = Node "if" [c, t, e]
    go (WhileF c b)              = Node "while" [c, b]
    go (BlockF b)                = Node "block" (toList b)
    go (LetManyF _ ls b)         = Node "let" $ fmap bindTree (toList ls) ++ [b]
    go (Let1F _ l b)             = Node "let1" [bindTree l, b]
    go (CaseF e bs)              = Node "case" $ e : (branchTree <$> toList bs)
    go (NewF ty)                 = Node "new" [leafL ty]
    go (IsVoidF e)               = Node "isvoid" [e]
    go (NotF e)                  = Node "not" [e]
    go (NegF e)                  = Node "~" [e]
    go (Arith2F op e1 e2)        = Node (arithSym op) [e1, e2]
    go (CmpF op e1 e2)           = Node (cmpSym op) [e1, e2]
    go (EqF e1 e2)               = Node "=" [e1, e2]

ppTree :: Tree String -> String
ppTree = concat . cata go
  where
    go (NodeF n c) = (n ++ "\n") : fmap ("  " ++) (concat c)

ppProg :: Prog p a -> String
ppProg = ppTree . progTree
