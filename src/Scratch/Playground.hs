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

p1 :: String
p1 = $(embedStringFile "./tests/17-big.cl")

p2 :: String
p2 = $(embedStringFile "./tests/11-if.cl")

parse :: String -> Syntax SurfP (Const ()) ProgS
parse inp = case runParser defaultParams inp of
  (Just p, _) -> p
  (_, err) -> error $ unlines $ printParseErr <$> err

{-
>>> showStripped $ parse p2
"ProgF (ClassF {clName = TyF \"A\", clParent = Nothing, clFeatures = [MethodF {meName = MeF \"f\", meParams = [ParamF {paName = IdF \"x\", paTy = TyF \"Int\"}], meRet = TyF \"Int\", meBody = IfF (CmpF OpLe (VarF (IdF \"x\")) (IntLitF 5)) (VarF (IdF \"x\")) (Arith2F OpAdd (VarF (IdF \"x\")) (IntLitF 1))}]} :| [])"

>>> putAst "11-if" (parse p2)
>>> putAst "17-big" (parse p1)
>>> putAst "17-big-desugar" (desugar (parse p1))
-}

putAst :: (ShowPhase p) => String -> Syntax p a s -> IO ()
putAst name = Vi.putWith Vi.defPost
  { Vi.pId = Just ("t1/ast/" ++ name), Vi.pLabel = Just name
  , Vi.pTypes = ["t1.cool.ast", "tree", "json"] } . encodeSyntax

encodeSyntax :: (ShowPhase p) => Syntax p a s -> V.Tree
encodeSyntax = V.encodeAnn (\(Pair (Const loc) _) -> Just (renderLoc loc))
  where
    renderLoc = V.showToTree

printParseErr :: ParseError -> String
printParseErr = \case
  PELex l le -> errLoc l . ("Lexical error: " ++) $
    case le of
      InvalidChar c -> "Invalid character: " ++ [c]
      BCTerminator  -> "Unmatched *)"
      BCEOF         -> "EOF in comment"
      StrEOF        -> "EOF in string constant"
      StrUnescNL    -> "Unterminated string constant"
      StrLenExc     -> "String constant too long"
      StrNul        -> "String contains null character"
  PEParse l pe -> errLoc l . ("Syntax error: " ++) $
    case pe of
      UnexpectedEOF     -> "Unexpected EOF"
      UnexpectedToken t -> "Unexpected token " ++ show t
  where
    errLoc Loc{..} msg =
      concat ["\"", locFile, "\", line ", show locLine, ":", show locCol, ", ", msg]
