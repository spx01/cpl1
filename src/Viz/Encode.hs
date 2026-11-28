{-# LANGUAGE RankNTypes, PolyKinds, QuantifiedConstraints, ScopedTypeVariables,
             OverloadedStrings, LambdaCase, KindSignatures, TypeOperators,
             StandaloneKindSignatures, DataKinds, GADTs #-}
-- Author: Claude Opus 5.5
-- | Generic JSON encoding for 'Ann'-wrapped higher-order functors,
--   reusing each layer's *derived* Show instance (no Generics/TH needed).
module Viz.Encode
  ( Tree (..), encodeAnn, pvToTreeWith, showToTree )
  where

import qualified Data.Aeson as J
import qualified Data.Aeson.Key as K
import qualified Data.IntMap.Strict as IM
import Control.Monad.State.Strict
import Data.List (stripPrefix)
import Data.Scientific (Scientific)
import Text.Read (readMaybe)
import qualified Text.Show.Pretty as P
import IxRec

---------------------------------------------------------------------------
-- the trick: replace every child with a numbered hole, show the layer,
-- parse it back with pretty-show, and splice encoded children into the holes

-- | Order-preserving JSON-ish tree (aeson's Value sorts object keys).
data Tree
  = Obj [(String, Tree)] | Arr [Tree]
  | Str String | Num Scientific | Bool Bool | Null
  deriving Show

instance J.ToJSON Tree where
  toJSON = \case
    Obj kvs -> J.object [K.fromString k J..= v | (k, v) <- kvs]
    Arr xs -> J.toJSON xs; Str s -> J.toJSON s; Num n -> J.Number n
    Bool b -> J.Bool b; Null -> J.Null
  toEncoding = \case                                     -- keeps field order
    Obj kvs -> J.pairs (mconcat [K.fromString k J..= v | (k, v) <- kvs])
    Arr xs -> J.toEncoding xs; Str s -> J.toEncoding s; Num n -> J.toEncoding n
    Bool b -> J.toEncoding b; Null -> J.toEncoding J.Null

newtype Hole_ (s :: k) = Hole_ Int
  deriving Show

encodeAnn
  :: forall f a s.
     ( HTraversable f
     , forall r x. (forall y. Show (r y)) => Show (f r x) )
  => (forall x. a x -> Maybe Tree)   -- ^ render an annotation; Nothing = omit
  -> Ann f a s -> Tree
encodeAnn renderAnn = go
  where
    go :: forall t. Ann f a t -> Tree
    go (ann :< node) =
      let (layer, (_, kids)) = runState (htraverse holeFor node) (0, IM.empty)
          body = case P.reify layer of
            Just v  -> layerToTree kids v
            Nothing -> Obj [("@unparsed", Str (show layer))]
      in addAnn (renderAnn ann) body

    holeFor :: forall x. Ann f a x -> State (Int, IM.IntMap Tree) (Hole_ x)
    holeFor child = do
      (i, m) <- get
      put (i + 1, IM.insert i (go child) m)
      pure (Hole_ i)

addAnn :: Maybe Tree -> Tree -> Tree
addAnn Nothing  v                    = v
addAnn (Just a) (Obj ((t, n) : kvs)) = Obj ((t, n) : ("@ann", a) : kvs)
addAnn (Just a) v                    = Obj [("@ann", a), ("value", v)]

-- | Top level of a layer: the constructor itself. Unit fields (phase
--   extension slots like XSelfDispatch 'Parsed = ()) are dropped.
layerToTree :: IM.IntMap Tree -> P.Value -> Tree
layerToTree kids = \case
  P.Con c xs -> case filter (not . isUnit) xs of
    [x] -> Obj [("@tag", Str (tidy c)), ("value", sub x)]
    xs' -> Obj [("@tag", Str (tidy c)), ("args", Arr (map sub xs'))]
  P.Rec c fs -> Obj (("@tag", Str (tidy c)) : [(f, sub v) | (f, v) <- fs, not (isUnit v)])
  other      -> sub other
  where
    sub = pvToTreeWith $ \case
      P.Con "Hole_" [P.Integer n] -> readMaybe n >>= (`IM.lookup` kids)
      _                           -> Nothing
    tidy c = maybe c reverse (stripPrefix "F" (reverse c))   -- ClassF -> Class
    isUnit = \case P.Tuple [] -> True; P.Con "()" [] -> True; _ -> False

-- | pretty-show Value -> Tree, with a hook to intercept subterms.
pvToTreeWith :: (P.Value -> Maybe Tree) -> P.Value -> Tree
pvToTreeWith hook = go
  where
    go v | Just j <- hook v = j
    go v = case v of
      P.Con "Nothing" []                -> Null
      P.Con "Just" [x]                  -> go x
      P.Con "True" []                   -> Bool True
      P.Con "False" []                  -> Bool False
      P.Con c []                        -> Str c
      P.Con c xs                        -> Obj [("@tag", Str c), ("args", Arr (map go xs))]
      P.Rec c fs                        -> Obj (("@tag", Str c) : [(f, go x) | (f, x) <- fs])
      P.InfixCons x [(":|", P.List xs)] -> Arr (map go (x : xs))     -- NonEmpty as array
      P.InfixCons x ops                 -> Obj [("@infix", Arr (go x : concat [[Str o, go y] | (o, y) <- ops]))]
      P.Tuple xs                        -> Arr (map go xs)
      P.List xs                         -> Arr (map go xs)
      P.Neg x                           -> Obj [("@neg", go x)]
      P.Ratio a b                       -> Obj [("@ratio", Arr [go a, go b])]
      P.Integer s                       -> num s
      P.Float s                         -> num s
      P.Char s                          -> maybe (Str s) (\c -> Str [c]) (readMaybe s)
      P.String s                        -> maybe (Str s) Str (readMaybe s)  -- unescape
      _                                 -> Str (P.valToStr v)
    num s = maybe (Str s) Num (readMaybe s :: Maybe Scientific)

-- | Encode anything with a (derived) Show instance.
showToTree :: Show a => a -> Tree
showToTree x = maybe (Str (show x)) (pvToTreeWith (const Nothing)) (P.reify x)
