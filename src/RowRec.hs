{-# LANGUAGE UnicodeSyntax, PatternSynonyms, ViewPatterns, RequiredTypeArguments, TypeFamilies, UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
module RowRec
  ( hmap, hmapN, pattern A, pattern A', hcataAnn, hcata, axiom, copyLabelsHas, copyLabelsLacks, diffHas, checkElem, layerMulti, elemSingleton, reembed, dispatch, dispatchUniform, hcataUniform, Sort, Family, Con, Sig, Node (..), Layer (..), Ann (..) )
  where

import GHC.TypeLits ( Symbol, TypeError, ErrorMessage(..) )
import Data.Type.Equality
import Data.Kind
import Data.Functor.Identity
import Data.Row.Variants qualified as V
import Data.Row.Switch
import Data.Row.Internal
import Data.Row.Records ( Rec, (.!) )
import Control.Applicative
import Data.Proxy
import Data.Row.Dictionaries
import Unsafe.Coerce qualified as UNSAFE
import Data.List.Singletons ( Elem, sElem )
import Data.Singletons ( SingI(..), sing )
import Data.Bool.Singletons ( SBool(..) )
import Data.Eq.Singletons ( SEq )
import Data.Singletons.Decide ( (%~), Decision(..) )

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
  htraverse :: (Applicative f)
    => (∀s. (KS s) => r s -> f (r' s)) -> c r -> f (c r')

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
  => (∀s'. (KS s') => Layer σ r s' -> r s') -> Ann (Layer σ) ann s -> r s
hcata alg = hcataAnn (const alg)

axiom :: ∀c. Dict c
axiom = UNSAFE.unsafeCoerce (Dict @())

copyLabelsHas :: ∀ρ xs s
  -> (Elem s xs ~ True, ρ .! s ~ a) :- (CopyLabels ρ xs .! s ~ a)
copyLabelsHas _ _ _ = Sub axiom

copyLabelsLacks :: ∀ρ xs s -> (Elem s xs ~ False) :- (CopyLabels ρ xs .\ s)
copyLabelsLacks _ _ _ = Sub axiom

diffHas :: ∀r1 r2 l -> (r2 .\ l) :- ((r1 .\\ r2) .! l ~ r1 .! l)
diffHas _ _ _ = Sub axiom

type family CopyLabels (r :: Row k) (xs :: [Symbol]) :: Row k where
  CopyLabels r '[]       = Empty
  CopyLabels r (x ': xs) = (x .== (r .! x)) .+ CopyLabels r xs

checkElem :: ∀s (xs :: [a]) ->
  (SEq a, SingI s, SingI xs) => SBool (Elem s xs)
checkElem s xs = sElem (sing @s) (sing @xs)

layerMulti :: ∀xs σ r s. (KS s, SingI xs)
  => Proxy xs -> Layer σ r s
  -> Either
    (Dict (Elem s xs ~ False), Layer (σ .\\ CopyLabels σ xs) r s)
    (Dict (Elem s xs ~ True), Layer (CopyLabels σ xs) r s)
layerMulti _ (Layer (Node n)) =
  case checkElem s xs of
    SFalse -> Left (Dict, Layer (Node n))
      \\ diffHas σ (CopyLabels σ xs) s
      \\ copyLabelsLacks σ xs s
    STrue -> Right (Dict, Layer (Node n))
      \\ copyLabelsHas σ xs s

elemSingleton :: ∀x h -> (Elem x '[h] ~ True) => x :~: h
elemSingleton _ _ = UNSAFE.unsafeCoerce Refl

reembed :: ∀r. ∀xs σ σ' s ->
  ( KS s, SingI xs
  , σ .\\ CopyLabels σ xs ~ σ' .\\ CopyLabels σ' xs
  , Elem s xs ~ False)
  => Layer (σ .\\ CopyLabels σ xs) r s -> Layer σ' r s
reembed xs _ σ' s (Layer (Node n)) =
  Layer (Node n)
    \\ diffHas σ' (CopyLabels σ' xs) s
    \\ copyLabelsLacks σ' xs s

type family Cases ρ r x where
  Cases (R cs) r x = R (CasesR cs r x)
type family CasesR (cs :: [LT Con]) (r :: Family) (x :: Type) :: [LT Type] where
  CasesR '[] _ _ = '[]
  CasesR (s :-> c ': rest) r x = s :-> (c r -> x) ': CasesR rest r x

type family DispatchRow σ r a where
  DispatchRow (R ρs) r a = R (DispatchRowR ρs r a)
type family DispatchRowR (ρs :: [LT (Row Con)]) (r :: Family) (a :: Family) :: [LT Type] where
  DispatchRowR '[] _ _ = '[]
  DispatchRowR (s :-> ρ ': rest) r a = s :-> Rec (Cases ρ r (a s)) ': DispatchRowR rest r a

type DispatchRec σ r a = Rec (DispatchRow σ r a)

class DispatchC (ss :: [LT (Row Con)]) σ r a where
  dispatchC :: ∀s. (KS s) => Proxy ss -> DispatchRec σ r a -> Layer σ r s -> a s

instance DispatchC '[] σ r a where
  dispatchC = error "unreachable"

instance
  ( DispatchC ss' σ r a, KS s
  , DispatchRow σ r a .! s ~ Rec (Cases (σ .! s) r (a s))
  , BiForall (Cases (σ .! s) r (a s)) (ApSingle (σ .! s) r) (AppliesTo (a s))
  ) => DispatchC (s :-> ρ ': ss') σ r a
  where
  dispatchC :: ∀s1. (DispatchC ss' σ r a, KS s1) =>
    Proxy (s :-> ρ : ss') -> DispatchRec σ r a -> Layer σ r s1 -> a s1
  dispatchC _ d l@(Layer (Node v)) =
    case sing @s1 %~ sing @s of
      Proved Refl -> switch v (d .! Label @s)
      Disproved _ -> dispatchC (Proxy @ss') d l

type family RowEls (ρ :: Row k) :: [LT k] where RowEls (R els) = els

dispatch :: ∀s σ r a. (KS s, DispatchC (RowEls σ) σ r a) => DispatchRec σ r a -> Layer σ r s -> a s
dispatch = dispatchC (Proxy @(RowEls σ))

type family DispatchUniformRow σ r b where
  DispatchUniformRow (R ρs) r b = R (DispatchUniformRowR ρs r b)

type family DispatchUniformRowR (ρs :: [LT (Row Con)]) (r :: Family) (b :: Type) :: [LT Type] where
  DispatchUniformRowR '[] _ _ = '[]
  DispatchUniformRowR (s :-> ρ ': rest) r b =
    s :-> Rec (Cases ρ r b) ': DispatchUniformRowR rest r b

type DispatchUniformRec σ r b = Rec (DispatchUniformRow σ r b)

class DispatchUniformC (ss :: [LT (Row Con)]) σ r b where
  dispatchUniformC :: ∀s. (KS s)
    => Proxy ss -> DispatchUniformRec σ r b -> Layer σ r s -> b

instance DispatchUniformC '[] σ r b where
  dispatchUniformC = error "unreachable"

instance
  ( DispatchUniformC ss' σ r b, KS s
  , DispatchUniformRow σ r b .! s ~ Rec (Cases (σ .! s) r b)
  , BiForall (Cases (σ .! s) r b) (ApSingle (σ .! s) r) (AppliesTo b)
  ) => DispatchUniformC (s :-> ρ ': ss') σ r b
  where
  dispatchUniformC :: ∀s1. (DispatchUniformC ss' σ r b, KS s1)
    => Proxy (s :-> ρ : ss') -> DispatchUniformRec σ r b -> Layer σ r s1 -> b
  dispatchUniformC _ d l@(Layer (Node v)) =
    case sing @s1 %~ sing @s of
      Proved Refl -> switch v (d .! Label @s)
      Disproved _ -> dispatchUniformC (Proxy @ss') d l

dispatchUniform :: ∀s σ r b. (KS s, DispatchUniformC (RowEls σ) σ r b)
  => DispatchUniformRec σ r b -> Layer σ r s -> b
dispatchUniform = dispatchUniformC (Proxy @(RowEls σ))

hcataUniform :: ∀s σ _ann b. (KS s, DispatchUniformC (RowEls σ) σ (Const b) b)
  => DispatchUniformRec σ (Const b) b -> Ann (Layer σ) _ann s -> b
hcataUniform d = getConst . hcata (Const . dispatchUniform d)
