{-# LANGUAGE PartialTypeSignatures #-}
module Passes.Desugar where

import SyntaxIx
import Data.Functor.Const
import IxRec
import TH.Rephase
import Data.List.NonEmpty

desugar' :: forall a.
  (a ExprS -> a ExprS) -> (a ExprS -> Syntax' CoreP a ExprS)
  -> Syntax' SurfP a ProgS -> Syntax' CoreP a ProgS
desugar' itLetAnn self = hcata alg
  where
    alg :: HBase (Syntax' SurfP a) (Ann (SyntaxF CoreP) a) ~> Syntax' CoreP a
    alg (a :<: n) = case n of
      RephaseSame x                  -> a :< x
      SelfDispatchF () m as          -> a :< DispatchF (self a) Nothing m as
      LetManyF () (b :| []) e        -> a :< Let1F () b e
      LetManyF () (b :| (b1 : bs)) e -> a :< Let1F () b
        (alg (itLetAnn a :<: LetManyF () (b1 :| bs) e))

desugar :: Syntax SurfP (Const ()) ProgS -> Syntax CoreP (Const ()) ProgS
desugar = desugar' id $ \a -> a :< VarF (phantomU a :< IdF "self")
