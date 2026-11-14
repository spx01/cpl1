{-# LANGUAGE UnicodeSyntax, PatternSynonyms, TypeFamilies, PartialTypeSignatures, ViewPatterns #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
{- HLINT ignore "Use newtype instead of data" -}
module Scratch.ASTExperiment where

import GHC.TypeLits ( Symbol, symbolVal, TypeError, ErrorMessage(..) )
import Data.Kind
import Data.Functor.Identity
import Data.Row.Variants qualified as V
import Data.Row.Internal
import Control.Applicative
import Data.Monoid
import Data.Proxy

type KS = KnownSymbol

type Sort   = Symbol
type Family = Sort -> Type
type Con    = Family -> Type
type Sig    = Row (Row Con)

data Node (ρ :: Row Con) (r :: Family) where
  Node :: (Forall ρ HCons) => V.Var (ApSingle ρ r) -> Node ρ r

data Layer σ r s where
  Layer :: Node (σ .! s) r -> Layer σ r s

data Ann l a s = a s :<< l (Ann l a) s

class HCons (c :: Con) where
  htraverse :: (Applicative f) => (∀s. (KS s) => r s -> f (r' s)) -> c r -> f (c r')

instance HCons (Node ρ) where
  htraverse t (Node v) = Node <$> V.mapSingleA @HCons @ρ (htraverse t) v

hmap :: (HCons c) => (∀s. (KS s) => r s -> r' s) -> c r -> c r'
hmap f c = runIdentity $ htraverse (Identity . f) c

hmapN :: ∀ρ r r'. (∀s. (KS s) => r s -> r' s) -> Node ρ r -> Node ρ r'
hmapN f (Node x) = Node (V.mapSingle @HCons @ρ (hmap f) x)

type Inj :: Sig -> Symbol -> Con -> Family -> Constraint
type Inj σ s c r =
  ( ApSingle (σ .! s) r .! LabelOf c (σ .! s) ~ c r
  , AllUniqueLabels (ApSingle (σ .! s) r)
  , Forall (σ .! s) HCons
  , KS (LabelOf c (σ .! s))
  )

type family LabelOf (c :: Con) (ρ :: Row Con) :: Symbol where
  LabelOf c ('R xs) = Find c xs

type family Find (x :: Con) (xs :: [LT Con]) :: Symbol where
  Find x (l :-> x ': _) = l
  Find x (_ ': xs)      = Find x xs
  Find _ '[]            = TypeError (Text "Constructor not present")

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

hcataAnn :: (KS s)
  => (∀s'. (KS s') => ann s' -> Layer σ r s' -> r s')
  -> Ann (Layer σ) ann s -> r s
hcataAnn alg (ann :<< Layer n) = alg ann (Layer (hcataAnn alg `hmapN` n))

hcata :: (KS s)
  => (∀s'. (KS s') => Layer σ r s' -> r s') -> Ann (Layer σ) _ann s -> r s
hcata alg = hcataAnn (const alg)

phantom :: Const a b -> Const a c
phantom = Const . getConst

data Tid r    = Tid String
data Oid r    = Oid String
data Mid r    = Mid String
data Prog r   = Prog [r "class"]
data Class r  = Class (r "tid") [r "feature"]
data Attr r   = Attr (r "oid") (r "tid")
data Method r = Method (r "mid") [r "formal"] (r "tid") (r "expr")
data Let r    = Let (r "oid") (r "tid") (r "expr") (r "expr")
data Var r    = Var (r "oid")
data Formal r = Formal (r "oid") (r "tid")

type SyntaxSig
  =  "prog"    .== ("prog"   .== Prog)
  .+ "class"   .== ("class"  .== Class)
  .+ "formal"  .== ("formal" .== Formal)
  .+ "feature" .== ("attr"   .== Attr .+ "method" .== Method)
  .+ "expr"    .== ("let"    .== Let  .+ "var"    .== Var)
  .+ "tid"     .== ("tid"    .== Tid)
  .+ "oid"     .== ("oid'"   .== Oid)
  .+ "mid"     .== ("mid"    .== Mid)

type Syntax = Ann (Layer SyntaxSig) (Const ())

p :: Syntax "prog"
p =
  A' $ Prog
    [
      A' $ Class
        (A' $ Tid "Main")
        [
          A' $ Method
            (A' $ Mid "main")
            []
            (A' $ Tid "Object") $
            A' $ Let
              (A' $ Oid "x")
              (A' $ Tid "Int")
              (A' (Var (A' $ Oid "x")))
              (A' (Var (A' $ Oid "x")))
        ]
    ]

countNodes :: (KS s) => Ann (Layer σ) _ann s -> Int
countNodes = getSum . getConst . hcata go
  where
    go (Layer n) = phantom $ 1 + htraverse phantom n

nameNodes :: ∀σ s. (KS s) => Ann (Layer σ) _ann s -> [String]
nameNodes = getConst . hcata go
  where
    go :: ∀s'. (KS s') => Layer σ (Const [String]) s' -> Const [String] s'
    go (Layer n) = phantom $
      Const [symbolVal (Proxy @s')] <> htraverse phantom n

{-
>>> countNodes p
13
>>> nameNodes p
["prog","class","tid","feature","mid","tid","expr","oid","tid","expr","oid","expr","oid"]
-}

instance HCons Prog where
  htraverse t (Prog cs) = Prog <$> traverse t cs
instance HCons Class where
  htraverse t (Class tid fs) = Class <$> t tid <*> traverse t fs
instance HCons Attr where
  htraverse t (Attr oid tid) = Attr <$> t oid <*> t tid
instance HCons Method where
  htraverse t (Method mid fs tid b) = Method <$> t mid <*> traverse t fs <*> t tid <*> t b
instance HCons Formal where
  htraverse t (Formal oid tid) = Formal <$> t oid <*> t tid
instance HCons Let where
  htraverse t (Let oid tid bind body) = Let <$> t oid <*> t tid <*> t bind <*> t body
instance HCons Var where
  htraverse t (Var oid) = Var <$> t oid
instance HCons Tid where
  htraverse _ (Tid s) = pure (Tid s)
instance HCons Oid where
  htraverse _ (Oid s) = pure (Oid s)
instance HCons Mid where
  htraverse _ (Mid s) = pure (Mid s)
