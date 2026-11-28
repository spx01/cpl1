{-# LANGUAGE TemplateHaskellQuotes, PatternSynonyms, ViewPatterns #-}
module TH.Rephase where

import Language.Haskell.TH
import Language.Haskell.TH.Datatype
import Data.List

class Rephase f where
  rephase :: f p r s -> Maybe (f q r s)

pattern RephaseSame :: forall f p q r s. (Rephase f) => f q r s -> f p r s
pattern RephaseSame f <- (rephase -> Just f)

head' :: [a] -> a
head' (x : _) = x; head' _ = error ""

deriveRephase :: Name -> Q [Dec]
deriveRephase ty = do
  di <- reifyDatatype ty
  let
    p            = tvName (head' (datatypeVars di))
    (same, diff) = partition
      (\c -> p `notElem` freeVariables (constructorFields c))
      (datatypeCons di)
  clauses <- mapM mkClause same
  let
    fb     = Clause [WildP] (NormalB (ConE 'Nothing)) []
    inst   = InstanceD Nothing [] (AppT (ConT ''Rephase) (ConT ty))
      [FunD 'rephase (clauses ++ [fb])]
    pragma = PragmaD
      (CompleteP ('RephaseSame : (constructorName <$> diff)) Nothing)
  pure [inst, pragma]
  where
    mkClause c = do
      xs <- mapM (const (newName "x")) (constructorFields c)
      let n = constructorName c
      pure $ Clause [ConP n [] (VarP <$> xs)]
        (NormalB (AppE (ConE 'Just) (foldl' AppE (ConE n) (VarE <$> xs)))) []
