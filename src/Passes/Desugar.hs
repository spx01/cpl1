module Passes.Desugar where

import SyntaxIx
import Data.Functor.Const
import IxRec
import TH.Rephase
import Data.List.NonEmpty

desugar' :: forall a.
  (a ExprS -> a ExprS) -> (a ExprS -> Ann (SyntaxF CoreP) a ExprS)
  -> Ann (SyntaxF SurfP) a ProgS -> Ann (SyntaxF CoreP) a ProgS
desugar' itLetAnn self = hcataAnn alg
  where
    alg :: forall s.
      a s -> SyntaxF SurfP (Ann (SyntaxF CoreP) a) s -> Ann (SyntaxF CoreP) a s
    alg a = \case
      RephaseSame x                  -> a :< x
      SelfDispatchF () m as          -> a :< DispatchF (self a) Nothing m as
      LetManyF () (b :| []) e        -> a :< Let1F () b e
      LetManyF () (b :| (b1 : bs)) e -> a :< Let1F () b
        (alg (itLetAnn a) $ LetManyF () (b1 :| bs) e)

desugar :: Syntax SurfP (Const ()) ProgS -> Syntax CoreP (Const ()) ProgS
desugar = desugar' id $ \a -> a :< VarF (phantomU a :< IdF "self")
