{-# LANGUAGE PartialTypeSignatures, NoFieldSelectors, OverloadedLabels, DuplicateRecordFields #-}
{- HLINT ignore "Evaluate" -}
module Passes.Type where

import Passes.Features
import SyntaxIx
import Data.Functor.Product
import Data.Functor.Const
import IxRec
import Common
import Control.Monad.Writer.CPS
import Data.Monoid ( Endo(..) )
import Control.Arrow
import Data.Map.Strict ( Map )
import Data.Map.Strict qualified as M
import Optics.Core hiding ( (:<) )
import GHC.Generics ( Generic )
import Control.Monad
import Data.Maybe
import Data.Foldable
import Passes.Classes ( Hier' )
import Data.Functor.Foldable
import Data.Tree
import Data.Functor.Base

data MethSig = MethSig
  { params :: [(Maybe VName, Ty)]
  , ret    :: Ty
  } deriving stock Generic

newtype ClassInfo = ClassInfo
  { methods :: Map MName MethSig
  } deriving stock Generic

data Env = Env
  { self    :: CName
  , vars    :: Map VName Ty
  } deriving stock Generic

data Global = Global
  { parents :: Map CName CName
  , classes :: Map CName ClassInfo
  } deriving stock Generic

data Ty = TC CName | TSelf | TErr
type Err = Located TypePassError
type ErrEnv = ([Err], Env)

type ScopeM = Writer (Endo [Err])

type ScopedSyntax a = AnnU (Loc, ErrEnv) (SyntaxF CoreP) a

type HCoalg f r = forall s. r s -> (HBase f) r s

bindVar :: VName -> Ty -> Env -> Env
bindVar v c = #vars % at v ?~ c

hasClass :: CName -> Global -> Bool
hasClass c = has (#classes % ix c)

toTyTrusted :: TySym -> Ty
toTyTrusted SelfType = TSelf
toTyTrusted (CTy s)  = TC (Name s)

toTyAnyDefined :: (CName -> Bool) -> TySym -> Ty
toTyAnyDefined _ SelfType = TSelf
toTyAnyDefined isDef (CTy c)
  | isDef (Name c) = TC (Name c)
  | otherwise      = TErr

toTyAnyDefined' :: TySym -> Global -> Ty
toTyAnyDefined' ts g = toTyAnyDefined (`hasClass` g) ts

toTyDefinedNotSelf :: (CName -> Bool) -> TySym -> Ty
toTyDefinedNotSelf _ SelfType = TErr
toTyDefinedNotSelf isDef ts   = toTyAnyDefined isDef ts

toTyDefinedNotSelf' :: TySym -> Global -> Ty
toTyDefinedNotSelf' ts g = toTyDefinedNotSelf (`hasClass` g) ts

sigOf :: (CName -> Bool) -> Syntax CoreP FF MethodS -> MethSig
sigOf isDef m = MethSig
  { params = checkParam isDef <$> params
  , ret    = toTyAnyDefined isDef ret
  }
  where
    (_ :< MethodF _ params (FF ret :<\ _) _) = m

mkMapKeepFirst :: (Ord k) => [(k, a)] -> Map k a
mkMapKeepFirst = M.fromListWith \_ x -> x

insMapKeepFirst :: (Ord k) => k -> a -> Map k a -> Map k a
insMapKeepFirst = M.insertWith \_ x -> x

mkClassSigs :: (CName -> Bool) -> Syntax CoreP FF ClassS -> Map MName MethSig
mkClassSigs isDef c = mkMapKeepFirst meths
  where
    (_ :< ClassF _ _ feats) = c
    meths = (`mapMaybe` feats) \case
      { (_ :<< FeatMethF m) -> Just (nameAndSig m); _ -> Nothing }
    nameAndSig m@(_ :< MethodF (_ :< MeF mn) _ _ _) = (Name mn, sigOf isDef m)

fromPrimParentMethInfo :: MethInfo -> MethSig
fromPrimParentMethInfo mi = MethSig
  { params = zip (Just . Name <$> pNames) $ TC <$> miParamTys mi
  , ret    = toTyTrusted (miRet mi)
  }
  where
    -- NOTE: The only 2 PrimParent methods with params are out_string(x)
    -- and out_int(x).
    pNames = "x" : repeat (error "PrimParent param")

builtinInfos :: [(CName, ClassInfo)]
builtinInfos =
  [ mkPP ("Object", PObject)
  , mkPP ("IO",     PIO)

  , mkPC ("String", [ ("length", [],                           CTy "Int")
                    , ("concat", [("s", "String")],            CTy "String")
                    , ("substr", [("i", "Int"), ("l", "Int")], CTy "String") ])
  , mkPC ("Int",    [])
  , mkPC ("Bool",   [])
  ]
  where
    mkPP :: (String, PrimParent) -> (CName, ClassInfo)
    mkPP (name, prim) = (Name name,) $ ClassInfo
      { methods = fromPrimParentMethInfo <$> builtinMeths prim
      }

    mkPC :: (String, [(String, [(String, String)], TySym)])
      -> (CName, ClassInfo)
    mkPC (name, meths) = (Name name,) $ ClassInfo
      { methods = M.fromList (mkMeth <$> meths) <> objMeths
      }
      where
        objMeths = fromPrimParentMethInfo <$> builtinMeths PObject
        mkMeth (name, params, ret) = (Name name,) $ MethSig
          { params = (Just . Name *** TC . Name) <$> params
          , ret    = toTyTrusted ret
          }

emptyEnv :: Env
emptyEnv = Env
  { self = Name "Object"
  , vars = mempty
  }

objClass :: CName
objClass = Name "Object"

seedGlobal :: Map CName CName -> Hier' CoreP FF -> Global
seedGlobal parents h = Global
  { parents = parents
  , classes = M.fromList (infos ++ builtinInfos)
  }
  where
    isDef c = c == objClass || has (ix c) parents
    infos = concatMap
      (hylo alg coalg . first (fmap fromPrimParentMethInfo . builtinMeths)) h
    alg (NodeF x xs) = x : concat xs
    coalg (inh, Node x kids) = NodeF (ceName ce, ClassInfo ms) $ fmap (ms,) kids
      where
        ms = mkClassSigs isDef x <> inh
        (FF ce :<\ _) = x

scopeCoalg :: Global
  -> HCoalg (ScopedSyntax FF) (Product (Const ErrEnv) (Syntax CoreP FF))
scopeCoalg g (Pair (Const ectx) n') = annotate $ case n of
  Let1F () b e ->
    let (es, ctx') = addBind b g ctx
    in ([], ctx, Let1F () (k' es b) (under ctx' e))
  MethodF mn ps r b ->
    ([], ctx, MethodF (k mn) (k <$> ps) (k r) (under (addParams ps g ctx) b))
  ClassF{} ->
    let ctx' = addCenv ann ctx
    -- A class node gets its enriched context for itself as well.
    in ([], ctx', hmap (under ctx') n)
  BranchF{} ->
    -- NOTE: Unlike the let case, errors are not pushed to some child node.
    let (es, ctx') = addBranch n' g ctx
    in (es, ctx, hmap (under ctx') n)
  _ -> ([], ctx, hmap k n)
  where
    (loc, FF ann) :<< n = n'
    k  :: _ ~> _; k = k' []
    k' :: _ -> _ ~> _; k' es = Pair (Const (es, ctx))
    under :: _ -> _ ~> _; under c' = Pair (Const ([], c'))
    (es0, ctx) = ectx
    annotate (es, curCtx, x) =
      Pair (Const (loc, (es0 ++ es, curCtx))) (FF ann) :<: x

addCenv :: ClassEnv -> Env -> Env
addCenv ce =
  addInvalidAttrs (toList $ ceInvalidAttrs ce)
  >>> addValidAttrs (ceValidAttrs ce)
  >>> (#self .~ ceName ce)
  where
    addInvalidAttrs as = #vars %~ (M.fromList ((, TErr) <$> as) <>)
    addValidAttrs as = #vars %~ (fmap fromTySym as <>)
    fromTySym SelfType = TSelf
    fromTySym (CTy t) = TC (Name t)

checkParam :: (CName -> Bool) -> Syntax CoreP FF ParamS -> (Maybe VName, Ty)
checkParam isDef (_ :< ParamF i t) =
  (checkNotSelf s, toTyDefinedNotSelf isDef ty)
  where
    FF ty :<\ _ = t
    _ :< IdF s = i

addParams :: [Syntax CoreP FF ParamS] -> Global -> Env -> Env
addParams ps g = #vars %~ (foldl' go mempty ps <>)
  where
    go m param = case checkParam (`hasClass` g) param of
      (Nothing, _)  -> m
      (Just vn, ty) -> insMapKeepFirst vn ty m

addBind :: Syntax CoreP FF BindS -> Global -> Env -> ErrEnv
addBind (_ :< BindF (idLoc :\< IdF s) t _) g e =
  runW $ do
    when (null ss) $ scopeErr (L idLoc TLetIllegalName)
    case cu of
      Just undefCls -> scopeErr (L tyLoc $ TLetTyUndef (Name s) undefCls)
      Nothing       -> pure ()
    pure $ case ss of
      Just ns
        | Just _   <- cu -> bindVar ns TErr e
        | SelfType <- ty -> bindVar ns TSelf e
        | CTy ts   <- ty -> bindVar ns (TC (Name ts)) e
      Nothing -> e
  where
    (tyLoc, FF ty) :<< _ = t
    ss = checkNotSelf s
    cu = checkCUndef' ty g

addBranch :: Syntax CoreP FF BranchS -> Global -> Env -> ErrEnv
addBranch (_ :< BranchF (idLoc :\< IdF s) t _) g e =
  runW $ do
    when (null ss) $ scopeErr (L idLoc TBranchIllegalName)
    case cu of
      Just undefCls -> scopeErr (L tyLoc $ TBranchTyUndef (Name s) undefCls)
      Nothing       -> pure ()
    case ty of
      SelfType -> scopeErr (L tyLoc $ TBranchTyIllegal (Name s))
      _ -> pure ()
    pure $ case ss of
      Just ns
        | CTy ts <- ty, Nothing <- cu -> bindVar ns (TC (Name ts)) e
        | otherwise                   -> bindVar ns TErr e
      Nothing -> e
  where
    (tyLoc, FF ty) :<< _ = t
    ss = checkNotSelf s
    cu = checkCUndef' ty g

checkNotSelf :: String -> Maybe VName
checkNotSelf "self" = Nothing
checkNotSelf s = Just (Name s)

checkCUndef :: (CName -> Bool) -> TySym -> Maybe CName
checkCUndef _ SelfType = Nothing
checkCUndef isDef (CTy s)
  | isDef (Name s) = Nothing
  | otherwise      = Just (Name s)

checkCUndef' :: TySym -> Global -> Maybe CName
checkCUndef' ty e = (`checkCUndef` ty) \t -> has (#classes % ix t) e

runW :: ScopeM a -> ([Err], a)
runW m = let (a, w) = second (`appEndo` []) (runWriter m) in (w, a)

scopeErr :: Err -> ScopeM ()
scopeErr e = tell (Endo (e :))

annotateScopes :: Map CName CName -> Hier' CoreP FF
  -> ([Err], [Tree (ScopedSyntax FF ClassS)])
annotateScopes parents h = fl $ fmap (fl . fmap go . snd) h
  where
    fl :: (Foldable f, Functor f) => f ([a], b) -> ([a], f b)
    fl = concatMap fst &&& fmap snd

    g  = seedGlobal parents h
    go x = (errs, res)
      where
        res = hana (scopeCoalg g) $ Pair (Const ([], emptyEnv)) x
        errs = getConst $ hcataAnn' collect res
          where
            collect (_, (es, _)) _ x =
              Const $ es ++ hfoldr (\(Const es') acc -> es' ++ acc) [] x
