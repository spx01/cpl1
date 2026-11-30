{-# LANGUAGE RecordWildCards #-}
module ErrPrinter
  ( errLoc, printParseErr, printClassPassErr, printFeaturePassErr )
  where

import Common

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

printFeaturePassErr :: Located (CName, FeaturePassError) -> String
printFeaturePassErr (L l (Name c, e)) =
  errLoc l . ("Semantic error: " ++) . uw . (pref :) $
  case e of
    FAttrRedef a     -> ["redefines attribute", ns a]
    FAttrRedefInh a  -> ["redefines inherited attribute", ns a]
    FAttrIllegalName -> ["has attribute with illegal name self"]
    FAttrTyUndef a t -> ["has attribute", ns a, "with undefined type", ns t]
  where
    pref = uw ["Class", c]
