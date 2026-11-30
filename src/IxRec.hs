{-# LANGUAGE PatternSynonyms, ViewPatterns, QuantifiedConstraints, TypeFamilies #-}
module IxRec where

import Data.Kind
import Data.Functor.Identity
import Data.Functor.Product
import Data.Functor.Const

type Ann :: ((k -> Type) -> k -> Type) -> (k -> Type) -> k -> Type
data Ann f a s = a s :< f (Ann f a) s

type family HBase x where
  HBase (Ann f a s) = f (Ann f a) s

type AnnU u f a s = Ann f (Product (Const u) a) s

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

hmap :: (HTraversable f) => (forall s. r s -> r' s) -> f r s -> f r' s
hmap f c = runIdentity $ htraverse (Identity . f) c

hcataAnn :: (HTraversable f)
  => (forall s. a s -> f r s -> r s) -> Ann f a s -> r s
hcataAnn alg (a :< f) = alg a $ hmap (hcataAnn alg) f

hcataAnn' :: (HTraversable f)
  => (forall s. u -> a s -> f r s -> r s) -> AnnU u f a s -> r s
hcataAnn' alg ((u, a) :<< f) = alg u a $ hmap (hcataAnn' alg) f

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

reannM :: (HTraversable f, Monad m)
  => (forall s. f (Ann f b) s -> a s -> m (b s))
  -> Ann f a s -> m (Ann f b s)
reannM f (a :< n) = do
  n' <- htraverse (reannM f) n
  b  <- f n' a
  pure (b :< n')
