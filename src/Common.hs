{-# LANGUAGE PatternSynonyms #-}
module Common where

data Loc = Loc
  { locFile :: FilePath
  , locLine :: !Int
  , locCol  :: !Int
  } deriving (Eq, Ord)

instance Show Loc where
  show (Loc f l c) = f ++ ":" ++ show l ++ ":" ++ show c

data Located a = L { locOf :: Loc, unLoc :: a }
  deriving (Functor, Foldable, Traversable)

instance (Show a) => Show (Located a) where
  show (L _ x) = show x

data LexerError
  = InvalidChar Char
  | BCTerminator
  | BCEOF
  | StrEOF
  | StrLenExc
  | StrUnescNL
  | StrNul
  deriving (Show, Eq)

data ParserError
  = UnexpectedEOF
  | UnexpectedToken Token

newtype ParseError = PE (Located (Either LexerError ParserError))

{-# COMPLETE PELex, PEParse #-}

pattern PELex :: Loc -> LexerError -> ParseError
pattern PELex l le = PE (L l (Left le))

pattern PEParse :: Loc -> ParserError -> ParseError
pattern PEParse l pe = PE (L l (Right pe))

data Token = Token
  { tokLoc   :: Loc
  , tokClass :: TokenClass
  } deriving (Eq)

instance Show Token where
  show (Token l c) = "T(" ++ show c ++ ")@" ++ show l

data TokenClass
  = TInt Integer | TBool Bool | TStr String
  | TTy String | TId String
  | TClass | TInherits
  | TIf | TThen | TElse | TFi
  | TCase | TOf | TEsac
  | TWhile | TLoop | TPool
  | TLet | TIn
  | TIsVoid | TNew | TNot | TTilde
  | TSemi | TComma | TColon
  | TLBrace | TRBrace
  | TLParen | TRParen
  | TPlus | TMinus | TStar | TSlash
  | TEq | TLt | TLeq
  | TDot | TAt
  | TLArr | TRArr
  | TError LexerError | TEOF
  deriving (Show, Eq)

data ClassPassError
  = CDecIllegalName
  | CDecRedefined String
  | CParentIllegal String String
  | CParentUndef String String
  | CInheritCycle String [String]
  deriving (Show, Eq)

data FeaturePassError
  = FAttrRedef VName
  | FAttrRedefInh VName
  | FAttrIllegalName
  | FAttrTyUndef VName CName
  | FOvrArityMis MName
  | FOvrRetMis MName TySym TySym
  | FParamIllegalName MName
  | FParamTyIllegal MName VName
  | FOvrParamMis MName VName CName CName
  | FMethRedef MName
  | FParamRedef MName VName
  | FParamTyUndef MName VName CName
  | FMethRetUndef MName CName

data TypePassError
  = TLetTyUndef VName CName
  | TLetIllegalName
  | TBranchTyUndef VName CName
  | TBranchIllegalName
  | TBranchTyIllegal VName
  | TUndefId VName
  | TOpTyMis Operator (Maybe CName) CName
  | TAssnSelf
  | TAssnIncompat (Maybe CName) (Maybe CName) VName
  | TBadEq (Maybe CName) (Maybe CName)
  | TNewTyUndef CName
  | TWhileCondTy (Maybe CName)
  | TIfCondTy (Maybe CName)
  | TBindInitTy (Maybe CName) (Maybe CName) VName
  | TAttrInitTy (Maybe CName) (Maybe CName) VName
  | TMethBodyTy (Maybe CName) (Maybe CName) MName
  | TMethNArgs CName MName
  | TMethArgTy (Maybe CName) CName CName MName VName
  | TMethUndef CName MName
  | TDispIllegal
  | TDispTyUndef CName
  | TDispNotSub (Maybe CName) CName

data Operator
  = AriAdd
  | AriSub
  | AriMul
  | AriDiv
  | AriNeg
  | RelLt
  | RelLe
  | BoolNot

data TySym = SelfType | CTy String
  deriving (Eq, Ord)

newtype Name k = Name { unName :: String }
  deriving (Eq, Ord)

data NameSort = NClass | NVar | NMeth
type CName = Name NClass
type VName = Name NVar
type MName = Name NMeth

parseTySym :: String -> TySym
parseTySym "SELF_TYPE" = SelfType
parseTySym s = CTy s

data PrimParent
  = PObject
  | PIO
