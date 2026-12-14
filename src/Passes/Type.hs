{-# LANGUAGE PartialTypeSignatures, NoFieldSelectors, OverloadedLabels, DuplicateRecordFields, PatternSynonyms #-}
{- HLINT ignore "Evaluate" -}
module Passes.Type where

import Passes.Features hiding ( FF, F )
import Passes.Features qualified as Prev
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
import Control.Monad.Trans.Reader ( ReaderT, runReaderT )
import Data.Eq.Singletons
import Data.Bool.Singletons
import Data.List ( unfoldr )
import Control.Monad.Reader.Class
import Data.Foldable1 qualified as F1

type FF' = Prev.FF

type F s =
  If (s == TyS) TySym
    (If (s == ClassS)
      ClassEnv
      (If (s == ExprS)
        Ty
        ()))

newtype FF s = FF (F s)

pattern FF' :: Prev.F s -> Prev.FF s
pattern FF' x = Prev.FF x
{-# COMPLETE FF' #-}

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

data Ty = TC CName | TSelf | TErr deriving (Eq)
type Err = Located TypePassError

type M = ReaderT Global (Writer (Endo [Err]))

type ScopedSyntax a = AnnU (Loc, Env) (SyntaxF CoreP) a

type ReadGlobal m = MonadReader Global m

bindVar :: VName -> Ty -> Env -> Env
bindVar v c = #vars % at v ?~ c

hasClass :: CName -> M Bool
hasClass c = asks $ has (#classes % ix c)

getHasClass :: (ReadGlobal m) => m (CName -> Bool)
getHasClass = ask >>= \g -> pure \c -> has (#classes % ix c) g

toTyTrusted :: TySym -> Ty
toTyTrusted SelfType = TSelf
toTyTrusted (CTy s)  = TC (Name s)

toTyAnyDefined :: (CName -> Bool) -> TySym -> Ty
toTyAnyDefined _ SelfType = TSelf
toTyAnyDefined isDef (CTy c)
  | isDef (Name c) = TC (Name c)
  | otherwise      = TErr

toTyAnyDefined' :: (ReadGlobal m) => TySym -> m Ty
toTyAnyDefined' ts =
  getHasClass >>= \hc -> pure $ toTyAnyDefined hc ts

toTyDefinedNotSelf :: (CName -> Bool) -> TySym -> Ty
toTyDefinedNotSelf _ SelfType = TErr
toTyDefinedNotSelf isDef ts   = toTyAnyDefined isDef ts

toTyDefinedNotSelf' :: (ReadGlobal m) => TySym -> m Ty
toTyDefinedNotSelf' ts =
  getHasClass >>= \hc -> pure $ toTyDefinedNotSelf hc ts

sigOf :: (CName -> Bool) -> Syntax CoreP FF' MethodS -> MethSig
sigOf isDef m = MethSig
  { params = checkParam isDef <$> params
  , ret    = toTyAnyDefined isDef ret
  }
  where
    (_ :< MethodF _ params (FF' ret :<\ _) _) = m

mkMapKeepFirst :: (Ord k) => [(k, a)] -> Map k a
mkMapKeepFirst = M.fromListWith \_ x -> x

insMapKeepFirst :: (Ord k) => k -> a -> Map k a -> Map k a
insMapKeepFirst = M.insertWith \_ x -> x

mkClassSigs :: (CName -> Bool) -> Syntax CoreP FF' ClassS -> Map MName MethSig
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

seedGlobal :: Map CName CName -> Hier' CoreP FF' -> Global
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
        (FF' ce :<\ _) = x

scopeCoalg :: HCoalgM M (ScopedSyntax FF') (Product (Const Env) (Syntax CoreP FF'))
scopeCoalg (Pair (Const ctx) n') = annotate <$> case n of
  Let1F () b e -> do
    ctx' <- addBind b ctx
    pure (ctx, Let1F () (under ctx b) (under ctx' e))
  MethodF mn ps r b -> do
    ctx' <- addParams ps ctx
    pure (ctx, MethodF (k mn) (k <$> ps) (k r) (under ctx' b))
  ClassF{} -> do
    let ctx' = addCenv ann ctx
    -- A class node gets its enriched context for itself as well.
    pure (ctx', hmap (under ctx') n)
  BranchF{} -> do
    ctx' <- addBranch n' ctx
    pure (ctx, hmap (under ctx') n)
  _ -> pure (ctx, hmap k n)
  where
    (loc, FF' ann) :<< n = n'
    k  :: _ ~> _; k = Pair (Const ctx)
    under :: _ -> _ ~> _; under c' = Pair (Const c')
    annotate (curCtx, x) =
      Pair (Const (loc, curCtx)) (FF' ann) :<: x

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

checkParam :: (CName -> Bool) -> Syntax CoreP FF' ParamS -> (Maybe VName, Ty)
checkParam isDef (_ :< ParamF i t) =
  (checkNotSelf s, toTyDefinedNotSelf isDef ty)
  where
    FF' ty :<\ _ = t
    _ :< IdF s = i

addParams :: (ReadGlobal m) => [Syntax CoreP FF' ParamS] -> Env -> m Env
addParams ps e = do
  hc <- getHasClass
  pure $ e & #vars %~ (foldl' (go hc) mempty ps <>)
  where
    go hc m param = case checkParam hc param of
      (Nothing, _)  -> m
      (Just vn, ty) -> insMapKeepFirst vn ty m

addBind :: Syntax CoreP FF' BindS -> Env -> M Env
addBind (_ :< BindF (idLoc :\< IdF s) t _) e = do
  cu <- checkCUndef' ty
  when (null ss) $ emitErr idLoc TLetIllegalName
  case cu of
    Just undefCls -> emitErr tyLoc $ TLetTyUndef (Name s) undefCls
    Nothing       -> pure ()
  pure $ case ss of
    Just ns
      | Just _   <- cu -> bindVar ns TErr e
      | SelfType <- ty -> bindVar ns TSelf e
      | CTy ts   <- ty -> bindVar ns (TC (Name ts)) e
    Nothing -> e
  where
    (tyLoc, FF' ty) :<< _ = t
    ss = checkNotSelf s

addBranch :: Syntax CoreP FF' BranchS -> Env -> M Env
addBranch (_ :< BranchF (idLoc :\< IdF s) t _) e = do
  cu <- checkCUndef' ty
  when (null ss) $ emitErr idLoc TBranchIllegalName
  case cu of
    Just undefCls -> emitErr tyLoc $ TBranchTyUndef (Name s) undefCls
    Nothing       -> pure ()
  case ty of
    SelfType -> emitErr tyLoc $ TBranchTyIllegal (Name s)
    _ -> pure ()
  pure $ case ss of
    Just ns
      | CTy ts <- ty, Nothing <- cu -> bindVar ns (TC (Name ts)) e
      | otherwise                   -> bindVar ns TErr e
    Nothing -> e
  where
    (tyLoc, FF' ty) :<< _ = t
    ss = checkNotSelf s

checkNotSelf :: String -> Maybe VName
checkNotSelf "self" = Nothing
checkNotSelf s = Just (Name s)

checkCUndef :: (CName -> Bool) -> TySym -> Maybe CName
checkCUndef _ SelfType = Nothing
checkCUndef isDef (CTy s)
  | isDef (Name s) = Nothing
  | otherwise      = Just (Name s)

checkCUndef' :: (ReadGlobal m) => TySym -> m (Maybe CName)
checkCUndef' t = checkC t <&> (^? #_CNo)

checkCDef :: (CName -> Bool) -> TySym -> Maybe (Maybe CName)
checkCDef isDef = tyNonErr . toTyAnyDefined isDef

checkCDef' :: (ReadGlobal m) => TySym -> m (Maybe (Maybe CName))
checkCDef' t = checkC t <&> (^? #_CYes)

data ClassPresent
  = CYes (Maybe CName)
  | CNo  CName
  deriving stock Generic

checkC :: (ReadGlobal m) => TySym -> m ClassPresent
checkC SelfType = pure (CYes Nothing)
checkC (CTy s) =
  asks (^? #classes % ix n) <&> maybe (CNo n) (const (CYes (Just n)))
  where
    n = Name s

runM :: Global -> M a -> ([Err], a)
runM g m = let (a, w) = second (`appEndo` []) (runWriter (runReaderT m g))
  in (w, a)

emitErr :: Loc -> TypePassError -> M ()
emitErr l e = tell (Endo (L l e :))

annotateScopes :: Map CName CName -> Hier' CoreP FF'
  -> ([Err], [Tree (ScopedSyntax FF' ClassS)])
annotateScopes parents h = traverse (traverse go . snd) h
  where
    g  = seedGlobal parents h
    go x = runM g $ hanaM scopeCoalg $ Pair (Const emptyEnv) x

typecheck :: Map CName CName -> Hier' CoreP FF'
  -> ([Err], [Tree (ScopedSyntax FF ClassS)])
typecheck parents h = traverse (traverse go . snd) h
  where
    g  = seedGlobal parents h
    go x = runM g . hhyloM typeAlg scopeCoalg $ Pair (Const emptyEnv) x

ancestors :: (ReadGlobal m) => CName -> m [CName]
ancestors c0 = reader \g ->
  unfoldr (fmap \c -> (c, g ^. #parents % at c)) (Just c0)

conforms :: _ => CName -> Ty -> Ty -> m Bool
conforms self = \cases
  TErr   _      -> pure True;
  _      TErr   -> pure True
  TSelf  TSelf  -> pure True
  (TC _) TSelf  -> pure False
  TSelf  (TC b) -> self `sub` b
  (TC a) (TC b) -> a `sub` b
  where
    a `sub` b = (b `elem`) <$> ancestors a

tyNonErr :: Ty -> Maybe (Maybe CName)
tyNonErr TErr   = Nothing
tyNonErr TSelf  = Just Nothing
tyNonErr (TC c) = Just (Just c)

notConforms :: (ReadGlobal m)
  => CName -> Ty -> Ty -> m (Maybe (Maybe CName))
notConforms self a b = conforms self a b <&> \ok -> guard (not ok) *> tyNonErr a

lub :: (ReadGlobal m) => CName -> Ty -> Ty -> m Ty
lub self = \cases
  TErr _        -> pure TErr
  _      TErr   -> pure TErr
  TSelf  TSelf  -> pure TSelf
  (TC a) TSelf  -> join a self
  TSelf  (TC b) -> join b self
  (TC a) (TC b) -> join a b
  where
    join a b = do
      ancA <- ancestors a
      ancB <- ancestors b
      pure $ TC . fromMaybe objClass $ find (`elem` ancA) ancB

objClass, intClass, stringClass, boolClass :: CName
(objClass, intClass, stringClass, boolClass) =
  ("Object", "Int", "String", "Bool") & each %~ Name

objTy, intTy, stringTy, boolTy :: Ty
(objTy, intTy, stringTy, boolTy) =
  (objClass, intClass, stringClass, boolClass) & each %~ TC

typeOf :: ScopedSyntax FF ExprS -> Ty
typeOf (FF ty :<\ _) = ty

typeOfBranch :: ScopedSyntax FF BranchS -> Ty
typeOfBranch (_ :< BranchF _ _ e) = typeOf e

varName :: ScopedSyntax FF IdS -> String
varName (_ :< IdF s) = s

methodName :: ScopedSyntax FF MeS -> MName
methodName (_ :< MeF s) = Name s

tySym :: ScopedSyntax FF TyS -> TySym
tySym (FF t :<\ _) = t

loc :: ScopedSyntax FF s -> Loc
loc = \case
  (_ :<< DispatchF e _ m _) -> min (loc m) (loc e)
  ((l, _) :\< _)            -> l

data PrimEqTy = PEInt | PEString | PEBool deriving (Eq)

checkPrimEqTy :: Ty -> Maybe PrimEqTy
checkPrimEqTy t
  | t == intTy    = Just PEInt
  | t == stringTy = Just PEString
  | t == boolTy   = Just PEBool
  | otherwise     = Nothing

fromPET :: PrimEqTy -> CName
fromPET = \case
  PEInt    -> intClass
  PEString -> stringClass
  PEBool   -> boolClass

typeAlg :: HAlgM M (ScopedSyntax FF') (ScopedSyntax FF)
typeAlg (a :<: n) = do
  ann' <- case sortOf n %== SExprS of
    -- Bind initializer.
    SFalse -> case sortOf n %== SBindS of
      STrue  -> FF ann <$ case n of
        BindF v t (Just i) -> checkInitializer TBindInitTy v t i
        _ -> pure ()

      -- Attr initializer.
      SFalse -> case sortOf n %== SAttrS of
        STrue  -> FF ann <$ case n of
          AttrF a t (Just i) -> checkInitializer TAttrInitTy a t i
          _ -> pure ()

        -- Method body.
        SFalse -> case sortOf n %== SMethodS of
          STrue -> FF ann <$ case n of
            MethodF mn _ ret body -> do
              tret <- toTyAnyDefined' (tySym ret)
              notCon (typeOf body) tret >>= \case
                Just neb
                  | Just ner <- tyNonErr tret ->
                    badAt body (TMethBodyTy neb ner (methodName mn))
                _ -> pure ()

          -- Purely copy anything else.
          SFalse -> pure $ FF ann

    -- Expr.
    STrue -> case n of
      IntLitF{}  -> pure . FF . TC $ intClass
      StrLitF{}  -> pure . FF . TC $ stringClass
      BoolLitF{} -> pure . FF . TC $ boolClass

      VarF v -> do
        FF <$> case checkNotSelf (varName v) of
          Nothing -> pure TSelf
          Just vn -> case env ^. #vars % at vn of
            Nothing -> TErr <$ badAt v (TUndefId vn)
            Just t  -> pure t

      NegF e -> FF intTy <$ checkOpnd AriNeg intClass e
      NotF e -> FF boolTy <$ checkOpnd BoolNot boolClass e

      Arith2F o l r -> FF intTy <$ do
        let op = convertAri o
        void $ checkOpnd op intClass l
        void $ checkOpnd op intClass r

      EqF l r -> FF boolTy <$ do
        let
          tl = typeOf l
          tr = typeOf r
        case (checkPrimEqTy tl, checkPrimEqTy tr) of
          (Just petl, Just petr)
            | petl /= petr -> do
              let
                cl = fromPET petl
                cr = fromPET petr
              badRoot $ TBadEq (Just cl) (Just cr)
            | otherwise -> pure ()
          (Just petl, _)
            | Just ner <- tyNonErr tr -> do
              let cl = fromPET petl
              badRoot $ TBadEq (Just cl) ner
          (_, Just petr)
            | Just nel <- tyNonErr tl -> do
              let cr = fromPET petr
              badRoot $ TBadEq nel (Just cr)
          _ -> pure ()

      CmpF o l r -> FF boolTy <$ do
        let op = convertRel o
        void $ checkOpnd op intClass l
        void $ checkOpnd op intClass r

      AssignF v e -> FF <$> case checkNotSelf (varName v) of
        Nothing -> TErr <$ badAt v TAssnSelf
        Just vn -> case env ^. #vars % at vn of
          Nothing -> TErr <$ badAt v (TUndefId vn)
          Just t -> typeOf e <$ case () of
            _ | Just net <- tyNonErr t ->
              notCon (typeOf e) t >>= \case
                Just x  -> badAt e (TAssnIncompat x net vn)
                Nothing -> pure ()
            _ -> pure ()

      NewF t -> FF <$> case tySym t of
        SelfType -> pure TSelf
        (CTy (Name -> cn))  -> hasClass cn >>= \case
          True  -> pure $ TC cn
          False -> TErr <$ badAt t (TNewTyUndef cn)

      IsVoidF{} -> pure (FF boolTy)

      WhileF c _ -> (FF objTy <$) $ notCon (typeOf c) boolTy >>= \case
        Just net -> badAt c (TWhileCondTy net)
        Nothing  -> pure ()

      IfF c t e -> (FF <$> lub' (typeOf t) (typeOf e) <*) $
        notCon (typeOf c) boolTy >>= \case
          Just net -> badAt c (TIfCondTy net)
          Nothing  -> pure ()

      CaseF _ bs   -> FF <$> F1.foldlM1 lub' (typeOfBranch <$> bs)
      BlockF es    -> pure . FF . typeOf $ F1.last es
      Let1F () _ e -> pure . FF . typeOf $ e

      DispatchF e mt m' args -> FF <$> do
        let
          m    = methodName m'
          mloc = loc m'
          t0   = typeOf e
          bad l = (TErr <$) . emitErr l
        mtyl <- traverse (traverseOf _1 checkC . (tySym &&& loc)) mt

        let
          checkCallWith t = do
            let key = fromMaybe self t
            asks (^? #classes % ix key) >>= \case
              Just (ClassInfo methMap) -> case methMap ^? ix m of
                Nothing -> bad mloc $ TMethUndef key m
                Just mi -> do
                  let
                    ret = case mi ^. #ret of
                      TSelf -> t0
                      r     -> r
                    params = mi ^. #params
                  ret <$ do
                    when (length params /= length args) $
                      emitErr mloc $ TMethNArgs key m
                    let args' = (loc &&& typeOf) <$> args
                    zipWithM_ (unifyArg key) params args'
              -- Class is undefined; TODO: Does this ever happen?
              Nothing -> pure TErr
              where
                unifyArg :: CName -> (Maybe VName, Ty) -> (Loc, Ty) -> M Bool
                unifyArg key (mpn, pt) (l, t) = notCon t pt >>= \case
                  Just nea
                    | Just (Just ptn) <- tyNonErr pt
                    , Just pn <- mpn
                      -> False <$ emitErr l (TMethArgTy nea ptn key m pn)
                  Just _ -> pure False
                  Nothing -> pure True

        case mtyl of
          -- Static dispatch type isn't defined.
          Just (CNo cn, tloc)         -> bad tloc $ TDispTyUndef cn
          -- Static dispatch type is SELF_TYPE.
          Just (CYes Nothing, tloc)   -> bad tloc TDispIllegal

          Just (CYes (Just cn), tloc) -> notCon t0 (TC cn) >>= \case
            -- Subject type is not a subtype of the static dispatch type.
            Just cn0s -> bad tloc $ TDispNotSub cn0s cn
            -- Check call, resolve from static dispatch type.
            Nothing   -> checkCallWith (Just cn)

          -- Check call, resolve from subject type.
          Nothing | Just t0' <- tyNonErr t0 -> checkCallWith t0'
          -- Subject type is TErr; in the absence of explicit static dispatch,
          -- there is nothing we can check.
          Nothing -> pure TErr
  pure ((u, ann') :<< n)
  where
    Pair (Const u@(rootLoc, env)) (FF' ann) = a
    self = env ^. #self
    notCon = notConforms @M self
    lub' = lub @M self
    badAt node = emitErr (loc node)
    badRoot = emitErr rootLoc

    checkOpnd :: Operator -> CName -> ScopedSyntax FF ExprS -> M Ty
    checkOpnd o expect e = notCon (typeOf e) (TC expect) >>= \case
      Nothing -> pure intTy
      Just x -> do
        badAt e (TOpTyMis o x expect)
        pure TErr

    convertAri = \case
      OpAdd -> AriAdd
      OpSub -> AriSub
      OpMul -> AriMul
      OpDiv -> AriDiv

    convertRel = \case
      OpLe -> RelLe
      OpLt -> RelLt

    checkInitializer
      :: (Maybe CName -> Maybe CName -> VName -> TypePassError)
      -> ScopedSyntax FF IdS -> ScopedSyntax FF TyS -> ScopedSyntax FF ExprS
      -> M ()
    checkInitializer mkErr v t' i = case checkNotSelf (varName v) of
      -- Self-named bindings are checked and skipped in the scoping coalg.
      Nothing -> pure ()
      Just vn -> toTyAnyDefined' (tySym t') >>= \t ->
        case () of
          _ | Just net <- tyNonErr t ->
            notCon (typeOf i) t >>= \case
              Just x  -> badAt i (mkErr x net vn)
              Nothing -> pure ()
          _ -> pure ()
