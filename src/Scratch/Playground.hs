{-# LANGUAGE TemplateHaskell, RecordWildCards #-}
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

p1 :: String
p1 = $(embedStringFile "./tests2/01-define-class.cl")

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
