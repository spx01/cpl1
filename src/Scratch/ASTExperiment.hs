{-# LANGUAGE UnicodeSyntax, PatternSynonyms, TypeFamilies, PartialTypeSignatures, TypeAbstractions, ViewPatterns #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
{- HLINT ignore "Use newtype instead of data" -}
module Scratch.ASTExperiment where

import GHC.TypeLits ( Symbol )
import Data.Kind
import Data.Functor.Identity
import Data.Row.Variants qualified as V
import Data.Row.Internal
import Control.Applicative
import Data.Monoid

newtype TyId     = Tid String
newtype ObjId    = Oid String
newtype MethodId = Mid String

data Prog0     = Prog0 [Class0]
data Class0    = Class0 TyId [Feature0]
data Feature0  = Attr0 ObjId TyId | Method0 MethodId [Formal0] TyId Expr0
data Formal0   = Formal0 ObjId TyId
data Expr0
  = Let0 ObjId TyId Expr0 Expr0
  | Var0 ObjId

p0 :: Prog0
p0 =
  Prog0
  [
    Class0
      (Tid "Main")
      [
        Method0
          (Mid "main")
          []
          (Tid "Object")
          (Let0
            (Oid "x")
            (Tid "Int")
            (Var0 (Oid "x"))
            (Var0 (Oid "x")))
      ]
  ]

type KS = KnownSymbol

type Sort   = Symbol
type Family = Sort -> Type
type Con    = Family -> Type
type Sig    = Row (Row Con)

data Prog r   = Prog [r "class"]
data Class r  = Class TyId [r "feature"]
data Attr r   = Attr ObjId TyId
data Method r = Method MethodId [r "formal"] TyId (r "expr")
data Let r    = Let ObjId TyId (r "expr") (r "expr")
data Var r    = Var ObjId
data Formal r = Formal ObjId TyId

type SyntaxSig :: Sig
type SyntaxSig
  =  "prog"    .== ("prog"   .== Prog)
  .+ "class"   .== ("class"  .== Class)
  .+ "formal"  .== ("formal" .== Formal)
  .+ "feature" .== ("attr"   .== Attr .+ "method" .== Method)
  .+ "expr"    .== ("let"    .== Let  .+ "var"    .== Var)

data Node (ρ :: Row Con) (r :: Family) where
  Node :: (Forall ρ HCons) => V.Var (ApSingle ρ r) -> Node ρ r

data Layer σ r s where
  Layer :: Node (σ .! s) r -> Layer σ r s

data Ann l a s = a s :<< l (Ann l a) s
type Fix l s = Ann l (Const ()) s

type Syntax = Ann (Layer SyntaxSig) (Const ())

class HCons (c :: Con) where
  htraverse :: (Applicative f) => (∀s. (KS s) => r s -> f (r' s)) -> c r -> f (c r')

instance HCons (Node ρ) where
  htraverse t (Node v) = Node <$> V.mapSingleA @HCons @ρ (htraverse t) v

hmap :: (HCons c) => (∀s. (KS s) => r s -> r' s) -> c r -> c r'
hmap f c = runIdentity $ htraverse (Identity . f) c

hmapN :: ∀ρ r r'. (∀s. (KS s) => r s -> r' s) -> Node ρ r -> Node ρ r'
hmapN f (Node x) = Node (V.mapSingle @HCons @ρ (hmap f) x)

instance HCons Prog where
  htraverse t (Prog cs) = Prog <$> traverse t cs
instance HCons Class where
  htraverse t (Class tid fs) = Class tid <$> traverse t fs
instance HCons Attr where
  htraverse _ (Attr oid tid) = pure (Attr oid tid)
instance HCons Method where
  htraverse t (Method mid fs tid b) = Method mid <$> traverse t fs <*> pure tid <*> t b
instance HCons Let where
  htraverse t (Let oid tid bind body) = Let oid tid <$> t bind <*> t body
instance HCons Var where
  htraverse _ (Var oid) = pure (Var oid)

type Inj :: Sig -> Symbol -> Con -> Family -> Constraint
type Inj σ s c r = (ApSingle (σ .! s) r .! LabelOf c (σ .! s) ~ c r, AllUniqueLabels (ApSingle (σ .! s) r), Forall (σ .! s) HCons, KS (LabelOf c (σ .! s)))

type family LabelOf (c :: Con) (ρ :: Row Con) :: Symbol where
  LabelOf c ('R xs) = Find c xs

type family Find (x :: k) (xs :: [LT k]) :: Symbol where
  Find x (l :-> x ': _) = l
  Find x (_ ': xs)      = Find x xs

prj :: ∀s σ c r. (Inj σ s c r) => Layer σ r s -> Maybe (c r)
prj (Layer (Node v)) = V.trial' v (Label @(LabelOf c (σ .! s)))

inj :: ∀s σ c r. (KS s, Inj σ s c r) => c r -> Layer σ r s
inj x = Layer (Node (V.IsJust (Label @(LabelOf c (σ .! s))) x))

pattern In :: ∀s σ c r. (Inj σ s c r, KS s) => c r -> Layer σ r s
pattern In x <- (prj -> Just x) where In x = inj x

pattern A :: ∀s σ c ann. (Inj σ s c (Ann (Layer σ) ann), KS s)
  => ann s -> c (Ann (Layer σ) ann) -> Ann (Layer σ) ann s
pattern A ann x = ann :<< In x

pattern A' :: ∀s σ c. (Inj σ s c (Ann (Layer σ) (Const ())), KS s)
  => c (Ann (Layer σ) (Const ())) -> Ann (Layer σ) (Const ()) s
pattern A' x = Const () :<< In x

{-# COMPLETE Fix #-}
pattern Fix :: l (Ann l (Const ())) s -> Ann l (Const ()) s
pattern Fix x = Const () :<< x

p :: Syntax "prog"
p =
  A' $ Prog
    [
      A' $ Class
        (Tid "Main")
        [
          A' $ Method
            (Mid "main")
            []
            (Tid "Object") $
            A' $ Let
              (Oid "x")
              (Tid "Int")
              (A' (Var (Oid "x")))
              (A' (Var (Oid "x")))
        ]
    ]

hcata :: (KS s) => (∀s. (KS s) => Layer σ r s -> r s) -> Fix (Layer σ) s -> r s
hcata alg (Fix (Layer n)) = alg (Layer (hcata alg `hmapN` n))

countNodes :: (KS s) => Fix (Layer σ) s -> Int
countNodes = getSum . getConst . hcata go
  where
    go (Layer n) = cast $ 1 + htraverse cast n
    cast :: Const a b -> Const a c
    cast = Const . getConst
{-
>>> countNodes p
6
-}
