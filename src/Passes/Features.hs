{-# LANGUAGE RecordWildCards, ViewPatterns #-}
module Passes.Features
  ( resolveFeatures, ClassEnv(..), MethInfo(..), F, FF(..), builtinMeths )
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
import Control.Monad
import Control.Arrow
import Data.Monoid ( Endo(..) )

type Err = Located (CName, FeaturePassError)
type M = Writer (Endo [Err])

emitErr :: CName -> Loc -> FeaturePassError -> M ()
emitErr c l e = tell . Endo $ (L l (c, e) :)

type F s =
  If (s == TyS) TySym
    (If (s == ClassS)
      ClassEnv
      ())

newtype FF s = FF (F s)

type ClassDec = ClassDec' CoreP FF

data MethInfo = MethInfo
  { miRet      :: TySym
  , miParamTys :: [CName]
  , miOrigin   :: CName
  }

data ClassEnv = ClassEnv
  { ceValidAttrs   :: Map VName TySym
  , ceInvalidAttrs :: Set VName
  , ceMeths        :: Map MName MethInfo
  , ceInvalidMeths :: Set MName
  , ceName         :: CName
  }

invalidMethExists :: MName -> ClassEnv -> Bool
invalidMethExists m env = m `S.member` ceInvalidMeths env

attrExists :: VName -> ClassEnv -> Bool
attrExists a env =
  a `M.member` ceValidAttrs env
    || a `S.member` ceInvalidAttrs env

addAttr :: VName -> Maybe TySym -> ClassEnv -> ClassEnv
addAttr a Nothing e   = e{ ceInvalidAttrs = a `S.insert` ceInvalidAttrs e }
addAttr a (Just ts) e = e{ ceValidAttrs = M.insert a ts (ceValidAttrs e) }

builtinMeths :: PrimParent -> Map MName MethInfo
builtinMeths = (M.fromList .) $ \case
  PObject -> objMeths
  PIO     -> objMeths ++ ioMeths
  where
    objMeths =
      [ mkObj "abort"     [] $ CTy "Object"
      , mkObj "type_name" [] $ CTy "String"
      , mkObj "copy"      []   SelfType
      ]
    ioMeths =
      [ mkIO "out_string" ["String"] SelfType
      , mkIO "out_int"    ["Int"]    SelfType
      , mkIO "in_string"  []       $ CTy "String"
      , mkIO "in_int"     []       $ CTy "Int"
      ]
    mk o m ps ret = (Name m, MethInfo ret (Name <$> ps) (Name o))
    mkObj = mk "Object"
    mkIO = mk "IO"

defaultEnv :: PrimParent -> ClassEnv
defaultEnv pp = ClassEnv mempty mempty (builtinMeths pp) mempty name
  where
    name = Name $ case pp of { PObject -> "Object"; PIO -> "IO" }

populateFeatures :: (CName -> Bool) -> Hier' CoreP Prev.FF -> M (Hier' CoreP FF)
populateFeatures isDef = mapM $ \(pp, hier@(Node r _)) -> do
  initEnv <- addLocalEnv isDef (defaultEnv pp) r
  (pp,) <$> unfoldTreeM (populateFeaturesCoalg isDef) (initEnv, hier)

varName :: String -> Maybe VName
varName = \case { "self" -> Nothing; x -> Just (Name x) }

getMethInfo :: MName -> ClassEnv -> Maybe MethInfo
getMethInfo m env = ceMeths env M.!? m

mkOverload
  :: (CName -> Bool)
  -> CName
  -> Located MName
  -> [Syntax CoreP Prev.FF ParamS]
  -> Located TySym
  -> MethInfo
  -> M (Maybe MethInfo)
mkOverload isDef c (L locM m) ps (L locRet ret) cand = do
  let
    tys0 = miParamTys cand
    ret0 = miRet cand
  let
    w1 = (`appEndo` []) . execWriter $ do
      when (length ps /= length tys0) $ emitErr c locM (FOvrArityMis m)
  tell . Endo $ (w1 ++)
  (_, paramsOk) <- checkParams isDef c m ps (Just tys0)
  let
    w2 = (`appEndo` []) . execWriter $ do
      when (ret /= ret0) $ emitErr c locRet (FOvrRetMis m ret0 ret)
  tell . Endo $ (w2 ++)
  case paramsOk of
    Just _ | null (w1 ++ w2) -> pure . Just $ cand{ miOrigin = c }
    _ -> pure Nothing

checkParams
  :: (CName -> Bool) -> CName -> MName -> [Syntax CoreP Prev.FF ParamS]
  -> Maybe [CName] -> M (Set VName, Maybe [(VName, CName)])
checkParams isDef c m ps ovrs =
    fmap (second (fmap reverse)) $
      foldlM go (mempty, Just []) $
        zip ps (maybe (ps $> Nothing) ((++ repeat Nothing) . fmap Just) ovrs)
  where
    go :: (Set VName, Maybe [(VName, CName)])
      -> (Syntax CoreP Prev.FF ParamS, Maybe CName)
      -> M (Set VName, Maybe [(VName, CName)])
    go (paramDefs, acc) (param, mty0) = do
      let
        locP :\< ParamF (_ :<< IdF ns) ((locTy, Prev.FF ts) :<< _) = param
        contNewParam pName = do
          let paramDefs' = S.insert pName paramDefs
          case ts of
            SelfType -> do
              emitErr c locTy (FParamTyIllegal m pName)
              pure (paramDefs', Nothing)
            CTy t -> do
              let ty :: CName = Name t
              case () of
                _ | not (isDef ty) -> do
                    emitErr c locTy (FParamTyUndef m pName ty)
                    pure (paramDefs', Nothing)
                  | Just ty0 <- mty0, ty0 /= ty -> do
                    emitErr c locTy (FOvrParamMis m pName ty0 ty)
                    pure (paramDefs', Nothing)
                  | otherwise -> pure (paramDefs', ((pName, ty) :) <$> acc)
      case varName ns of
        Nothing -> emitErr c locP (FParamIllegalName m) $> (paramDefs, Nothing)
        Just pName
          | pName `S.member` paramDefs -> do
            emitErr c locP (FParamRedef m pName)
            pure (paramDefs, Nothing)
        Just pName -> contNewParam pName

addMethod :: MName -> MethInfo -> ClassEnv -> ClassEnv
addMethod name mi env =
  env{ ceMeths = M.insert name mi $ ceMeths env }

addInvalidMeth :: MName -> ClassEnv -> ClassEnv
addInvalidMeth m env = env{ ceInvalidMeths = S.insert m $ ceInvalidMeths env }

addLocalEnv :: (CName -> Bool) -> ClassEnv -> ClassDec' CoreP Prev.FF
  -> M ClassEnv
addLocalEnv isDef amb ((Prev.FF cName) :<\ c) = foldlM go amb (clFeatures c)
  where
    go :: ClassEnv -> Syntax CoreP Prev.FF FeatureS -> M ClassEnv
    go acc (_ :<< FeatAttrF (_ :<< AttrF{..})) = do
      let
        (nameLoc             :\< IdF s)    = aName
        ((tyLoc, Prev.FF ts) :<< TyF tstr) = aTy
      case varName s of
        Nothing -> bad nameLoc FAttrIllegalName $> acc
        Just n
          | attrExists n amb    -> bad nameLoc (FAttrRedefInh n) $> acc
          | attrExists n acc    -> bad nameLoc (FAttrRedef n) $> acc
          | not (isDefined' ts) -> do
            bad tyLoc (FAttrTyUndef n (Name tstr))
            pure (addAttr n Nothing acc)
          | otherwise           -> pure (addAttr n (Just ts) acc)
    go acc (_ :<< FeatMethF (_ :<< MethodF{..})) = do
      let
        (nameLoc :\< MeF (Name -> (m :: MName))) = meName
        ((locRet, Prev.FF ret) :<< _) = meRet
        accInvalid = pure $ addInvalidMeth m acc
        badRet = case ret of
          SelfType -> Nothing
          CTy r
            | isDef (Name r) -> Nothing
            | otherwise      -> Just (Name r :: CName)
      case getMethInfo m acc of
        _
          | invalidMethExists m acc -> bad nameLoc (FMethRedef m) $> acc
        Nothing -> do
          (_, params) <- checkParams isDef cName m meParams Nothing
          for_ badRet $ bad locRet . FMethRetUndef m
          case params of
            Just (fmap snd -> tys) | null badRet ->
              pure (addMethod m (MethInfo ret tys cName) acc)
            _ -> accInvalid
        Just mi
          | miOrigin mi == cName -> bad nameLoc (FMethRedef m) $> acc
          | otherwise ->
            mkOverload isDef cName (L nameLoc m) meParams (L locRet ret) mi >>=
              \case
                Just ovl -> pure (addMethod m ovl acc)
                Nothing  -> accInvalid
          -- Don't check/emit for badRet since the override fails anyways.
    isDefined' t = case t of
      SelfType -> True
      CTy n    -> isDef (Name n)
    bad = emitErr cName

transferAnn :: ClassEnv -> Syntax CoreP Prev.FF ClassS -> Syntax CoreP FF ClassS
transferAnn env = hcataAnn' go
  where
    go :: Loc -> Prev.FF s -> PeelAnn (Syntax CoreP FF s) -> Syntax CoreP FF s
    go l (Prev.FF a) x = case sortOf x %== SClassS of
      SFalse -> (l, FF a) :<< x
      STrue  -> case sortOf x of
        SClassS -> (l, FF env) :<< x

type TreeCoalgM m b a = b -> m (a, [b])

populateFeaturesCoalg
  :: (CName -> Bool)
  -> TreeCoalgM M (ClassEnv, Tree (ClassDec' CoreP Prev.FF)) ClassDec
populateFeaturesCoalg isDef (re, Node r@(Prev.FF name :<\ _) xs) =
  (transferAnn re{ ceName = name } r,) <$> traverse go xs
  where
    go n@(Node x _) =
      (, n) <$> addLocalEnv isDef re{ ceInvalidMeths = mempty } x

resolveFeatures :: (CName -> Bool) -> Hier' CoreP Prev.FF
  -> ([Err], Hier' CoreP FF)
resolveFeatures isDef h = case runWriter (populateFeatures isDef h) of
  (h', (`appEndo` []) -> es) -> (es, h')
