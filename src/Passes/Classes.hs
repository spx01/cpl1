{-# LANGUAGE TypeFamilies, RecordWildCards #-}
module Passes.Classes ( resolveClasses, GlobalScope(..) ) where

import Data.Map.Strict ( Map )
import Data.Map.Strict qualified as M
import SyntaxIx
import Data.Functor.Const
import Common
import Data.Set ( Set )
import Data.Set qualified as S
import Control.Monad.Writer.CPS
import Control.Monad.State.Strict
import Data.Functor
import Data.Foldable
import IxRec
import Control.Arrow
import Data.Bool.Singletons
import Data.Eq.Singletons
import Data.Functor.Product

type Err = Located ClassPassError
type M = WriterT [Err] (State Bool)

signalErr :: M ()
signalErr = put True

emitErr :: Loc -> ClassPassError -> M ()
emitErr l e = tell [L l e] >> signalErr

type F s = If (s == TyS) TySym (Const () s)

newtype FF s = FF (F s)

type ClassDec p = Syntax p FF ClassS

data Edge = Edge Loc String (Maybe (Loc, TySym))

newtype GlobalScope = GlobalScope (Map String String)

builtins :: [String]
builtins = ["Object", "Int", "String", "Bool", "IO"]

finals :: [String]
finals = ["Int", "String", "Bool"]

builtinParents :: Map String String
builtinParents = M.fromList [ (s, "Object") | s <- builtins, s /= "Object" ]

mkGlobalScope :: Map String String -> GlobalScope
mkGlobalScope = GlobalScope

discoverNames :: forall p. [ClassDec p] -> M (Set String, [Edge])
discoverNames = fmap (second reverse) . foldlM go (S.fromList builtins, mempty)
  where
    go :: (Set String, [Edge]) -> ClassDec p -> M (Set String, [Edge])
    go (names, es) (l :\< ClassF {..}) = do
      self <- case clName of
        (FF SelfType :<\ _) -> emitErr l CDecIllegalName $> Nothing
        (FF (CTy s)  :<\ _)
          | S.member s names -> emitErr l (CDecRedefined s) $> Nothing
          | otherwise        -> pure (Just s)
      case self of
        Just s -> do
          let
            edge = Edge l s (f <$> clParent)
            f ((pl, FF x) :<< _) = (pl, x)
          pure (S.insert s names, edge : es)
        Nothing -> pure (names, es)

resolveEdges :: Set String -> [Edge] -> M (Map String String)
resolveEdges defs = foldlM go builtinParents
  where
    go m (Edge _ c Nothing) = pure (M.insert c "Object" m)
    go m (Edge _ c (Just (l, t))) = case t of
      SelfType                     -> bad (CParentIllegal c "SELF_TYPE")
      CTy p | p `elem` finals      -> bad (CParentIllegal c p)
            | p `S.notMember` defs -> bad (CParentUndef c p)
            | otherwise            -> pure (M.insert c p m)
      where
        bad e = emitErr l e $> M.insert c "Object" m

resolveCycles :: Map String String -> [Edge] -> M ()
resolveCycles m = mapM_ go
  where
    go (Edge l c _) = case walkCycle c of
      [] -> pure ()
      cy -> emitErr l (CInheritCycle c cy)
    walkCycle c = aux (m M.!? c) []
      where
        aux Nothing _    = []
        aux (Just c') cy
          | c' == c      = cy
          | otherwise    = aux (m M.!? c') (c' : cy)

resolveClasses :: forall p.
  Syntax p (Const ()) ProgS -> ([Err], Maybe GlobalScope)
resolveClasses (_ :<< ProgF cs) = case ((`runState` False) . runWriterT) act of
  ((parents, errs), failed) -> (errs,) $
    if failed then Nothing else Just (mkGlobalScope parents)
  where
    alg :: Loc -> Const () s
      -> SyntaxF p (Ann (SyntaxF p) (Product (Const Loc) FF)) s
      -> AnnU Loc (SyntaxF p) FF s
    alg l c x = case sortOf x %== STyS of
      STrue  -> case x of TyF s -> (l, FF (parseTySym s)) :<< TyF s
      SFalse -> (l, FF c) :<< x
    cs' = toList (hcataAnn' alg <$> cs)
    act = do
      (names, es) <- discoverNames cs'
      parents     <- resolveEdges names es
      resolveCycles parents es
      pure parents
