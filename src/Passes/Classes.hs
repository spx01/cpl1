{-# LANGUAGE TypeFamilies, RecordWildCards, PartialTypeSignatures #-}
{-# LANGUAGE ViewPatterns #-}
module Passes.Classes
  ( resolveClasses
  , GlobalScope(..)
  , Hier', ClassDec'
  , F, FF(..)
  , classExists
  , reflatten ) where

import Data.Map.Strict ( Map )
import Data.Map.Strict qualified as M
import SyntaxIx
import Data.Functor.Const
import Common
import Data.Set ( Set )
import Data.Set qualified as S
import Control.Monad.Writer.CPS
import Data.Functor
import Data.Foldable
import IxRec
import Control.Arrow
import Data.Bool.Singletons
import Data.Eq.Singletons
import Data.Functor.Product
import Data.Tree
import Data.Monoid ( Endo(..) )
import Data.Functor.Compose

type Err = Located ClassPassError
type M = Writer (Endo [Err])

emitErr :: Loc -> ClassPassError -> M ()
emitErr l e = tell . Endo $ (L l e :)

type F s = If (s == TyS) TySym (If (s == ClassS) CName ())

newtype FF s = FF (F s)

type ClassDec' p a = Syntax p a ClassS
type ClassDec p    = ClassDec' p FF

data Edge = Edge Loc String (Maybe (Loc, TySym))

data GlobalScope p = GlobalScope
  { gsParents :: Map CName CName
  , gsHier    :: Hier p
  }

classExists :: CName -> GlobalScope p -> Bool
classExists n gs = unName n == "Object" || n `M.member` gsParents gs

type Hier' p a = [(PrimParent, Tree (ClassDec' p a))]
type Hier p    = Hier' p FF

builtins :: [String]
builtins = ["Object", "Int", "String", "Bool", "IO"]

finals :: [String]
finals = ["Int", "String", "Bool"]

builtinParents :: Map String String
builtinParents = M.fromList [ (s, "Object") | s <- builtins, s /= "Object" ]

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
    go (Edge l c _) = case toList (walkCycle c) of
      [] -> pure ()
      cy -> emitErr l (CInheritCycle c cy)
    walkCycle c = aux (m M.!? c) (S.singleton c)
      where
        aux Nothing _        = S.empty
        aux (Just c') cy
          | c == c'          = cy
          | c' `S.member` cy = S.empty
          | otherwise        = aux (m M.!? c') (c' `S.insert` cy)

resolveClasses :: forall p.
  Syntax p (Const ()) ProgS -> ([Err], Maybe (GlobalScope p))
resolveClasses (_ :<< ProgF cs) = case runWriter act of
  (parents, (`appEndo` []) -> errs) -> (errs,) $
    if not (null errs)
      then Nothing
      else Just $
        GlobalScope
          (M.mapKeysMonotonic Name . fmap Name $ parents)
          (mkHierUnsafe parents cs')
  where
    alg :: Loc -> Const () s
      -> SyntaxF p (Ann (SyntaxF p) (Product (Const Loc) FF)) s
      -> AnnU Loc (SyntaxF p) FF s
    alg l _ x = case sortOf x %== STyS of
      STrue  -> case x of TyF s -> (l, FF (parseTySym s)) :<< TyF s
      SFalse -> case sortOf x %== SClassS of
        STrue -> case x of
          ClassF{..} ->
            case clName of
              _ :<< TyF s ->
                (l, FF (Name s)) :<< ClassF clName clParent clFeatures
        SFalse -> (l, FF ()) :<< x
    cs' = toList (hcataAnn' alg <$> cs)
    act = do
      (names, es) <- discoverNames cs'
      parents     <- resolveEdges names es
      resolveCycles parents es
      pure parents

mkHierUnsafe :: forall p. Map String String -> [ClassDec p] -> Hier p
mkHierUnsafe parents decls =
  [ (prim, grow d) | d <- decls
                   , Just prim <- [primOf (parents M.! nameOf d)] ]
  where
    nameOf :: ClassDec p -> String
    nameOf (_ :<< ClassF{..}) =
      case clName of
        _ :<< TyF s -> s
    grow :: ClassDec p -> Tree (ClassDec p)
    grow = unfoldTree $
      \d -> (d, M.findWithDefault [] (nameOf d) kids)
    primOf = \case { "Object" -> Just PObject; "IO" -> Just PIO; _ -> Nothing }
    kids = M.fromListWith (flip (++))
      [ (parents M.! nameOf d, [d]) | d <- decls ]

alignTo :: (Foldable t1, Ord k, Traversable t2)
  => (a -> k) -> (b -> k) -> t1 a -> t2 b -> Maybe (t2 a)
alignTo ka kb ta = traverse \b -> M.lookup (kb b) ma
  where
    ma = M.fromList [ (ka a, a) | a <- toList ta ]

reflatten :: Hier' p a -> (b ProgS -> a ProgS) -> Syntax p b ProgS
  -> Maybe (Syntax p a ProgS)
reflatten ha fAnn (ann :<< ProgF cs) = (second fAnn ann :<<) . ProgF <$> cs'
  where
    ta :: Compose [] Tree _; ta = Compose (snd <$> ha)
    cs' = alignTo getName getName ta cs
    getName :: Syntax p a ClassS -> String
    getName (_ :< c) = let _ :< TyF s = clName c in s
