{-# LANGUAGE PatternSynonyms, ViewPatterns, QuantifiedConstraints, TypeFamilies #-}
module IxRec where

import Data.Kind
import Data.Functor.Identity
import Data.Functor.Product
import Data.Functor.Const
import Data.Monoid ( Endo(..) )

type Ann :: ((k -> Type) -> k -> Type) -> (k -> Type) -> k -> Type
data Ann f a s = a s :< f (Ann f a) s

data AnnF f a r s = a s :<: f r s

type family PeelAnn x where
  PeelAnn (Ann f a s) = f (Ann f a) s

type family GetAnn x where
  GetAnn (Ann f a) = a

type family HBase x where
  HBase (Ann f a) = AnnF f a

type HCoalg f r = forall s. r s -> (HBase f) r s
type HCoalgM m f r = forall s. r s -> m ((HBase f) r s)
type HAlg f r = forall s. (HBase f) r s -> r s
type HAlgM m f r = forall s. (HBase f) r s -> m (r s)

type (~>) a b = forall ix. a ix -> b ix
type HKleisli m a b = forall ix. a ix -> m (b ix)

type AnnU u f a = Ann f (Product (Const u) a)

{-# COMPLETE (:<<) #-}
pattern (:<<) :: (u, a s) -> f (Ann f (Product (Const u) a)) s -> AnnU u f a s
pattern p :<< f <- (\(~(Pair (Const u) a :< f)) -> ((u, a), f) -> (p, f))
  where
    (u, a) :<< f = Pair (Const u) a :< f

{-# COMPLETE (:<\) #-}
pattern (:<\) :: a s -> f (Ann f (Product (Const u) a)) s -> AnnU u f a s
pattern a :<\ f <- Pair _ a :< f

{-# COMPLETE (:\<) #-}
pattern (:\<) :: u -> f (Ann f (Product (Const u) a)) s -> AnnU u f a s
pattern u :\< f <- Pair (Const u) _ :< f

class HTraversable f where
  htraverse :: (Applicative m)
    => (forall s. r s -> m (r' s)) -> f r s -> m (f r' s)

instance (HTraversable f) => HTraversable (AnnF f a) where
  htraverse f (a :<: x) = (a :<:) <$> htraverse f x

hmap :: (HTraversable f) => (r ~> r') -> f r ~> f r'
hmap f = runIdentity . htraverse (Identity . f)

hfoldr :: (HTraversable f) => (forall s. r s -> a -> a) -> a -> f r s -> a
hfoldr f a0 = (`appEndo` a0) . getConst . htraverse (Const . Endo . f)

hcata :: (HTraversable f) => (AnnF f a r ~> r) -> Ann f a ~> r
hcata alg (a :< f) = alg (a :<: hmap (hcata alg) f)

hcataM :: (HTraversable f, Monad m)
  => HKleisli m (AnnF f a r) r -> Ann f a s -> m (r s)
hcataM alg (a :< f) = htraverse (hcataM alg) f >>= alg . (a :<:)

hcata'M :: (HTraversable f, Monad m)
  => (forall s. u -> a s -> f r s -> m (r s)) -> AnnU u f a s -> m (r s)
hcata'M alg ((u, a) :<< f) = htraverse (hcata'M alg) f >>= alg u a

hcata' :: (HTraversable f)
  => (forall s. u -> a s -> f r s -> r s) -> AnnU u f a s -> r s
hcata' alg ((u, a) :<< f) = alg u a $ hmap (hcata' alg) f

newtype StripAnn f a s = StripAnn (Ann f a s)

instance (HTraversable f, forall r x. (forall y. Show (r y)) => Show (f r x))
  => Show (StripAnn f a s) where
    showsPrec d (StripAnn (_ :< node)) = showsPrec d (hmap StripAnn node)

deriving instance
  ( forall x. Show (a x)
  , forall r x. (forall y. Show (r y)) => Show (f r x)
  ) => Show (Ann f a s)

showStripped ::
  ( HTraversable f
  , forall r x. (forall y. Show (r y)) => Show (f r x))
  => Ann f a s -> String
showStripped = show . StripAnn

phantomU :: Product (Const a) (Const b) i1 -> Product (Const a) (Const b) i2
phantomU (Pair (Const a) (Const b)) = Pair (Const a) (Const b)

hana :: (HTraversable f)
  => (forall s. r s -> AnnF f a r s) -> r s -> Ann f a s
hana coalg r = case coalg r of a :<: x -> a :< hmap (hana coalg) x

hanaM :: (HTraversable f, Monad m)
  => (forall s. r s -> m (AnnF f a r s)) -> r s -> m (Ann f a s)
hanaM coalg r = coalg r >>=
  \case a :<: x -> (a :<) <$> htraverse (hanaM coalg) x

hhyloM :: (HTraversable f, Monad m)
  => (forall s. f r s -> m (r s))
  -> (forall s. r' s -> m (f r' s))
  -> r' s -> m (r s)
hhyloM alg coalg x = do
  fx  <- coalg x
  fx' <- htraverse (hhyloM alg coalg) fx
  alg fx'
