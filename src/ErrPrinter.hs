{-# LANGUAGE RecordWildCards #-}
module ErrPrinter
  ( errLoc, printParseErr, printClassPassErr, printFeaturePassErr, printTypePassErr )
  where

import Common
import Data.Char ( toUpper )

uw :: [String] -> String
uw = unwords

errLoc :: Loc -> String -> String
errLoc Loc{..} msg =
  concat ["\"", locFile, "\", line ", show locLine, ":", show locCol, ", ", msg]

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

printClassPassErr :: Located ClassPassError -> String
printClassPassErr (L l e) = errLoc l . ("Semantic error: " ++) $
  case e of
    CDecIllegalName    -> "Class has illegal name SELF_TYPE"
    CDecRedefined c    -> uw ["Class", c, "is redefined"]
    CParentIllegal c p -> uw ["Class", c, "has illegal parent", p]
    CParentUndef c p   -> uw ["Class", c, "has undefined parent", p]
    CInheritCycle c _  -> uw ["Inheritance cycle for class", c]

ns :: Name k -> String
ns = unName

capi :: String -> String
capi [] = []
capi (c : cs) = toUpper c : cs

printFeaturePassErr :: Located (CName, FeaturePassError) -> String
printFeaturePassErr (L l (c, e)) =
  errLoc l . ("Semantic error: " ++) . capi . uw $
  case e of
    FAttrRedef a        -> [cl c, "redefines attribute", ns a]
    FAttrRedefInh a     -> [cl c, "redefines inherited attribute", ns a]
    FAttrIllegalName    -> [cl c, "has attribute with illegal name self"]
    FAttrTyUndef a t    -> [cl c, "has attribute", ns a, "with undefined type", ns t]
    FOvrArityMis m      -> [cl c, "overrides", me m, "with different number of formal parameters"]
    FOvrRetMis m t0 t1  -> [cl c, "overrides", me m, "but changes return type from", tss t0, "to", tss t1]
    FParamIllegalName m -> [me m, "of", cl c, "has formal parameter with illegal name self"]
    FParamTyIllegal m p -> [me m, "of", cl c, "has", fp p, "with illegal type SELF_TYPE"]
    FOvrParamMis m p t0 t1 -> [cl c, "overrides", me m, "but changes type of", fp p, "from", ns t0, "to", ns t1]
    FMethRedef m           -> [cl c, "redefines", me m]
    FParamRedef m p        -> [me m, "of", cl c, "redefines", fp p]
    FParamTyUndef m p t    -> [me m, "of", cl c, "has", fp p, "with undefined type", ns t]
    FMethRetUndef m t      -> [me m, "of", cl c, "has undefined return type", ns t]
  where
    cl  c' = uw ["class",  ns c']
    me  m  = uw ["method", ns m]
    fp  p  = uw ["formal parameter", ns p]
    tss SelfType = "SELF_TYPE"
    tss (CTy s)  = s

printTypePassErr :: Located TypePassError -> String
printTypePassErr (L l e) = errLoc l . ("Semantic error: " ++) . uw $
  case e of
    TLetTyUndef v c         -> ["Let variable", ns v, "has undefined type", ns c]
    TLetIllegalName         -> ["Let variable has illegal name self"]
    TBranchTyUndef v c      -> ["Case variable", ns v, "has undefined type", ns c]
    TBranchIllegalName      -> ["Case variable has illegal name self"]
    TBranchTyIllegal v      -> ["Case variable", ns v, "has illegal type SELF_TYPE"]
    TUndefId v              -> ["Undefined identifier", ns v]
    TOpTyMis o t te         -> ["Operand of", ariOp o, "has type", tyOrSelf t, "instead of", ns te]
    TBadEq l r              -> ["Cannot compare", tyOrSelf l, "with", tyOrSelf r]
    TAssnSelf               -> ["Cannot assign to self"]
    TAssnIncompat t te v    -> ["Type", tyOrSelf t, "of assigned expression is incompatible with declared type", tyOrSelf te, "of identifier", ns v]
    TNewTyUndef t           -> ["new is used with undefined type", ns t]
    TWhileCondTy t          -> ["While condition has type", tyOrSelf t, "instead of Bool"]
    TIfCondTy t             -> ["If condition has type", tyOrSelf t, "instead of Bool"]
    TBindInitTy t te v      -> ["Type", tyOrSelf t, "of initialization expression of identifier", ns v, "is incompatible with declared type", tyOrSelf te]
    TAttrInitTy t te a      -> ["Type", tyOrSelf t, "of initialization expression of attribute", ns a, "is incompatible with declared type", tyOrSelf te]
    TMethBodyTy t te m      -> ["Type", tyOrSelf t, "of the body of", me m, "is incompatible with declared return type", tyOrSelf te]
    TMethNArgs c m          -> [me' m, "of", cl c, "is applied to wrong number of arguments"]
    TMethArgTy ca cp cs m p -> ["In call to", me m, "of", cl' cs, "actual type", tyOrSelf ca, "of", fp p, "is incompatible with declared type", ns cp]
    TMethUndef c m          -> ["Undefined", me m, "in", cl c]
    TDispIllegal            -> ["Type of static dispatch cannot be SELF_TYPE"]
    TDispTyUndef c          -> ["Type", ns c, "of static dispatch is undefined"]
    TDispNotSub cs cd       -> ["Type", ns cd, "of static dispatch is not a superclass of type", tyOrSelf cs]
  where
    me  m  = uw ["method", ns m]
    me'  m = uw ["Method", ns m]
    cl  c' = uw ["class",  ns c']
    cl' c' = uw ["class",  ns c' ++ ","]
    fp  p  = uw ["formal parameter", ns p]

    tyOrSelf :: Maybe CName -> String
    tyOrSelf Nothing = "SELF_TYPE"
    tyOrSelf (Just (Name s)) = s
    ariOp :: Operator -> String
    ariOp = \case
      AriAdd  -> "+"
      AriSub  -> "-"
      AriMul  -> "*"
      AriDiv  -> "/"
      AriNeg  -> "~"
      RelLt   -> "<"
      RelLe   -> "<="
      BoolNot -> "not"
