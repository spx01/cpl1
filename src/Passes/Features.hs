{-# LANGUAGE RecordWildCards #-}
module Passes.Features
  ( resolveFeatures, ClassEnv(..), F, FF(..) )
  where

import Passes.Classes hiding ( F, FF )
import Passes.Classes qualified as Prev
import Common
import Data.Eq.Singletons
import Data.Bool.Singletons
import SyntaxIx
import Data.Tree
import Control.Monad.Writer.CPS
import Data.Map.Strict ( Map )
import Data.Map.Strict qualified as M
import IxRec
import Data.Foldable
import Data.Functor
import Data.Set ( Set )
import Data.Set qualified as S

type Err = Located (CName, FeaturePassError)
type M = Writer [Err]

emitErr :: CName -> Loc -> FeaturePassError -> M ()
emitErr c l e = tell [L l (c, e)]

emitErrIn :: HBase (ClassDec' p a) -> Loc -> FeaturePassError -> M ()
emitErrIn x = let _ :<< TyF n = clName x in emitErr (Name n)

type F s =
  If (s == TyS) TySym
    (If (s == ClassS)
      ClassEnv
      ())

newtype FF s = FF (F s)

type ClassDec = ClassDec' CoreP FF

data ClassEnv = ClassEnv
  { ceValidAttrs   :: Map AName TySym
  , ceInvalidAttrs :: Set AName
  , ceMeths        :: Map MName (TySym, [CName])
  }

attrExists :: AName -> ClassEnv -> Bool
attrExists a env =
  a `M.member` ceValidAttrs env
  || a `S.member` ceInvalidAttrs env

addAttr :: AName -> Maybe TySym -> ClassEnv -> ClassEnv
addAttr a Nothing e   = e{ ceInvalidAttrs = a `S.insert` ceInvalidAttrs e }
addAttr a (Just ts) e = e{ ceValidAttrs = M.insert a ts (ceValidAttrs e) }

defaultEnv :: PrimParent -> ClassEnv
defaultEnv _ = ClassEnv mempty mempty mempty -- TODO

populateFeatures :: (CName -> Bool) -> Hier' CoreP Prev.FF -> M (Hier' CoreP FF)
populateFeatures isDef = mapM $ \(pp, hier@(Node r _)) -> do
  initEnv <- addLocalEnv isDef (defaultEnv pp) r
  (pp,) <$> unfoldTreeM (populateFeaturesCoalg isDef) (initEnv, hier)

attrName :: String -> Maybe AName
attrName = \case { "self" -> Nothing; x -> Just (Name x) }

addLocalEnv :: (CName -> Bool) -> ClassEnv -> ClassDec' CoreP Prev.FF
  -> M ClassEnv
addLocalEnv isDefined amb (_ :<< c) = foldlM go amb (clFeatures c)
  where
    go :: ClassEnv -> Syntax CoreP Prev.FF FeatureS -> M ClassEnv
    go acc (_ :<< AttrF{..}) = do
      let
        (nameLoc     :\< IdF s) = aName
        ((tyLoc, Prev.FF ts) :<< TyF tstr) = aTy
      case attrName s of
        Nothing -> bad nameLoc FAttrIllegalName $> acc
        Just n
          | attrExists n amb    -> bad nameLoc (FAttrRedefInh n) $> acc
          | attrExists n acc    -> bad nameLoc (FAttrRedef n) $> acc
          | not (isDefined' ts) -> do
            bad tyLoc (FAttrTyUndef n (Name tstr))
            pure (addAttr n Nothing acc)
          | otherwise           -> pure (addAttr n (Just ts) acc)
    go acc (_ :<< MethodF{..}) = do
      -- TODO
      pure acc
    isDefined' t = case t of
      SelfType -> True
      CTy n    -> isDefined (Name n)
    bad = emitErrIn c

transferAnn :: ClassEnv -> Syntax CoreP Prev.FF ClassS -> Syntax CoreP FF ClassS
transferAnn env = hcataAnn' go
  where
    go :: Loc -> Prev.FF s -> HBase (Syntax CoreP FF s) -> Syntax CoreP FF s
    go l (Prev.FF a) x = case sortOf x %== SClassS of
      SFalse -> (l, FF a) :<< x
      STrue  -> case sortOf x of
        SClassS -> (l, FF env) :<< x

type TreeCoalgM m b a = (b -> m (a, [b]))

populateFeaturesCoalg
  :: (CName -> Bool)
  -> TreeCoalgM M (ClassEnv, Tree (ClassDec' CoreP Prev.FF)) ClassDec
populateFeaturesCoalg isDef (re, Node r xs) =
  (transferAnn re r,) <$> traverse go xs
  where
    go n@(Node x _) = (, n) <$> addLocalEnv isDef re x

resolveFeatures :: (CName -> Bool) -> Hier' CoreP Prev.FF
  -> ([Err], Hier' CoreP FF)
resolveFeatures isDef h = case runWriter (populateFeatures isDef h) of
  (h', es) -> (es, h')
