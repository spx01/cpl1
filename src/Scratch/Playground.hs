{-# LANGUAGE TemplateHaskell, RecordWildCards, LambdaCase, DataKinds #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}
module Scratch.Playground where

import Data.FileEmbed ( embedStringFile )
import Legacy
import SyntaxIx
import Data.Functor.Const
import Common
import IxRec
import Viz.Encode qualified as V
import Viz.Vitrine qualified as Vi
import Data.Functor.Product
import Passes.Desugar
import ErrPrinter
import Passes.Classes
import Passes.Features qualified as PF
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Tree qualified as DT

p1 :: String
p1 = $(embedStringFile "./tests2/01-define-class.cl")

p2 :: String
p2 = $(embedStringFile "./tests2/02-define-attribute.cl")

p3 :: String
p3 = $(embedStringFile "./tests2/03-define-method.cl")

parse :: String -> Syntax SurfP (Const ()) ProgS
parse inp = case runParser defaultParams inp of
  (Just p, _) -> p
  (_, err) -> error $ unlines $ printParseErr <$> err

{-
>>> showStripped $ parse p1
"ProgF (ClassF {clName = TyF \"BB__\", clParent = Just (TyF \"A\"), clFeatures = []} :| [ClassF {clName = TyF \"Int\", clParent = Nothing, clFeatures = []},ClassF {clName = TyF \"C\", clParent = Just (TyF \"Int\"), clFeatures = []},ClassF {clName = TyF \"SELF_TYPE\", clParent = Nothing, clFeatures = []},ClassF {clName = TyF \"D\", clParent = Just (TyF \"SELF_TYPE\"), clFeatures = []},ClassF {clName = TyF \"D\", clParent = Nothing, clFeatures = []},ClassF {clName = TyF \"E\", clParent = Just (TyF \"F\"), clFeatures = []},ClassF {clName = TyF \"F\", clParent = Just (TyF \"G\"), clFeatures = []},ClassF {clName = TyF \"G\", clParent = Just (TyF \"E\"), clFeatures = []}])"

>>> putAst "p1" (parse p1)
>>> putAst "p1-desugar" (desugar (parse p1))
-}

putAst :: (ShowPhase p) => String -> Syntax p a s -> IO ()
putAst name = Vi.putWith Vi.defPost
  { Vi.pId = Just ("t1/ast/" ++ name), Vi.pLabel = Just name
  , Vi.pTypes = ["t1.cool.ast", "tree", "json"] } . encodeSyntax

encodeSyntax :: (ShowPhase p) => Syntax p a s -> V.Tree
encodeSyntax = V.encodeAnn (\(Pair (Const loc) _) -> Just (renderLoc loc))
  where
    renderLoc = V.showToTree

-- | Post the class hierarchy from 'resolveClasses' as a vitrine graph.
putHier :: String -> Hier' p a -> IO ()
putHier name = Vi.putWith Vi.defPost
  { Vi.pId = Just ("t1/hier/" ++ name), Vi.pLabel = Just name
  , Vi.pTypes = ["graph", "json"] } . hierGraph

hierGraph :: forall p a. Hier' p a -> V.Tree
hierGraph = hierGraphWith (const [])

-- | Post the Features pass output: the hierarchy, each class showing its env.
putEnvHier :: String -> Hier' p PF.FF -> IO ()
putEnvHier name = Vi.putWith Vi.defPost
  { Vi.pId = Just ("t1/env-hier/" ++ name), Vi.pLabel = Just name
  , Vi.pTypes = ["graph", "json"] } . hierGraphWith envRows

envRows :: ClassDec' p PF.FF -> [(String, V.Tree)]
envRows ((_, PF.FF PF.ClassEnv{..}) :<< _) =
     [ (unName a, V.Str (tySym t)) | (a, t) <- M.toList ceValidAttrs ]
  ++ [ (unName a, V.Str "<invalid>") | a <- S.toList ceInvalidAttrs ]
  ++ [ ( unName m ++ "()"
       , V.Str ("(" ++ commas (unName <$> miParamTys) ++ ") -> " ++ tySym miRet
                ++ " [" ++ unName miOrigin ++ "]") )
     | (m, PF.MethInfo{..}) <- M.toList ceMeths ]
  where
    commas = foldr1' (\x y -> x ++ ", " ++ y)
    foldr1' _ [] = ""
    foldr1' f xs = foldr1 f xs

tySym :: TySym -> String
tySym = \case SelfType -> "SELF_TYPE"; CTy s -> s

-- | Hierarchy as a vitrine graph; @rows@ adds extra fields to each class node.
hierGraphWith :: forall p a. (ClassDec' p a -> [(String, V.Tree)]) -> Hier' p a -> V.Tree
hierGraphWith rows h = V.Obj
  [ ("nodes", V.Arr ([ V.Obj [("id", V.Str n)] | n <- builtinNodes ]
                  ++ [ V.Obj (("id", V.Str (nameOf d)) : rows d) | d <- decls ]))
  , ("edges", V.Arr [ V.Obj [("from", V.Str x), ("to", V.Str y)] | (x, y) <- edges ])
  , ("direction", V.Str "DOWN") ]
  where
    edges = ("Object", "IO")
      : concat [ (prim pp, nameOf (DT.rootLabel t)) : treeEdges t | (pp, t) <- h ]
    treeEdges (DT.Node d ks) =
      concat [ (nameOf d, nameOf (DT.rootLabel k)) : treeEdges k | k <- ks ]
    decls = concatMap (DT.flatten . snd) h
    builtinNodes = ["Object", "IO"]
    prim = \case PObject -> "Object"; PIO -> "IO"
    nameOf :: ClassDec' p a -> String
    nameOf (_ :<< ClassF { clName = _ :<< TyF s }) = s

{-
>>> let Just x = (snd (resolveClasses (desugar (parse p3)))) in (putHier "p3" . gsHier) x
/Users/spx/cpl/t1/src/Scratch/Playground.hs:101:6: warning: [GHC-62161] [-Wincomplete-uni-patterns]
    Pattern match(es) are non-exhaustive
    In a pattern binding:
        Patterns of type ‘Maybe (GlobalScope CoreP)’ not matched: Nothing
-}

{-
>>> putFeatures "p2-features" p2
"<input>", line 6:5, Semantic error: Class A has attribute with illegal name self
"<input>", line 8:5, Semantic error: Class A redefines attribute x
"<input>", line 9:12, Semantic error: Class A has attribute y with undefined type C
"<input>", line 10:5, Semantic error: Class A redefines attribute x
"<input>", line 2:5, Semantic error: Class B redefines inherited attribute x

>>> putAst "p2-ast" (parse p2)

>>> putFeatures "p3-features" p3
"<input>", line 6:5, Semantic error: Class A redefines method f
"<input>", line 14:10, Semantic error: Method self of class B has formal parameter with illegal name self
"<input>", line 16:16, Semantic error: Method h of class B redefines formal parameter x
"<input>", line 18:11, Semantic error: Method i of class B has formal parameter x with illegal type SELF_TYPE
"<input>", line 20:11, Semantic error: Method j of class B has formal parameter x with undefined type Z
"<input>", line 28:5, Semantic error: Class D overrides method f with different number of formal parameters
"<input>", line 32:20, Semantic error: Class E overrides method f but changes type of formal parameter v from Int to Bool
"<input>", line 36:27, Semantic error: Class F overrides method f but changes return type from Int to Bool

>>> putAst "p3-ast" (parse p3)

-}

-- | Parse, desugar, resolve classes, then features; post the annotated hierarchy
--   (partial on feature errors) and print the feature errors.
putFeatures :: String -> String -> IO ()
putFeatures name src = case resolveClasses (desugar (parse src)) of
  (_, Just gs) -> do
    let (errs, h) = PF.resolveFeatures (`classExists` gs) (gsHier gs)
    putEnvHier name h
    mapM_ (putStrLn . printFeaturePassErr) errs
  (errs, Nothing) -> mapM_ (putStrLn . printClassPassErr) errs
