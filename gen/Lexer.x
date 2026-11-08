{
{-# LANGUAGE RecordWildCards, ViewPatterns #-}
module Lexer
  ( Token(..)
  , TokenClass(..)
  , Alex(..)
  , AlexPosn(..)
  , alexError
  , runAlexParams
  , scanAll
  , Params(..)
  , defaultParams
  , AlexState(..)
  , runAlexParams'
  , lexToken
  ) where

import Control.Monad
import Data.Maybe ( fromJust )
import Common
}

%wrapper "monadUserState"

------------------------------------------------------------------------
-- Macros
------------------------------------------------------------------------

$digit  = 0-9
$upper  = [A-Z]
$lower  = [a-z]
$alpha  = [$upper $lower]
$ws     = [\ \n\f\r\t\v]
$alnum  = [$alpha $digit]
$idchar = [$alnum \_]

@class    = [cC][lL][aA][sS][sS]
@inherits = [iI][nN][hH][eE][rR][iI][tT][sS]
@if       = [iI][fF]
@then     = [tT][hH][eE][nN]
@else     = [eE][lL][sS][eE]
@fi       = [fF][iI]
@case     = [cC][aA][sS][eE]
@of       = [oO][fF]
@esac     = [eE][sS][aA][cC]
@while    = [wW][hH][iI][lL][eE]
@loop     = [lL][oO][oO][pP]
@pool     = [pP][oO][oO][lL]
@let      = [lL][eE][tT]
@in       = [iI][nN]
@isvoid   = [iI][sS][vV][oO][iI][dD]
@new      = [nN][eE][wW]
@not      = [nN][oO][tT]
@true     = t[rR][uU][eE]
@false    = f[aA][lL][sS][eE]

------------------------------------------------------------------------
-- Rules
------------------------------------------------------------------------

tokens :-

<0> $ws+               ;
<0> "--" .*            ;
<0> @class             { tok TClass }
<0> @inherits          { tok TInherits }
<0> @if                { tok TIf }
<0> @then              { tok TThen }
<0> @else              { tok TElse }
<0> @fi                { tok TFi }
<0> @while             { tok TWhile }
<0> @loop              { tok TLoop }
<0> @pool              { tok TPool }
<0> @case              { tok TCase }
<0> @of                { tok TOf }
<0> @esac              { tok TEsac }
<0> @let               { tok TLet }
<0> @in                { tok TIn }
<0> @new               { tok TNew }
<0> @not               { tok TNot }
<0> @isvoid            { tok TIsVoid }
<0> @true              { tok (TBool True) }
<0> @false             { tok (TBool False) }
<0> "@"                { tok TAt }
<0> "."                { tok TDot }
<0> ";"                { tok TSemi }
<0> ","                { tok TComma }
<0> ":"                { tok TColon }
<0> "{"                { tok TLBrace }
<0> "}"                { tok TRBrace }
<0> "("                { tok TLParen }
<0> ")"                { tok TRParen }
<0> "~"                { tok TTilde }
<0> "+"                { tok TPlus }
<0> "-"                { tok TMinus }
<0> "*"                { tok TStar }
<0> "/"                { tok TSlash }
<0> "="                { tok TEq }
<0> "<"                { tok TLt }
<0> "<="               { tok TLeq }
<0> "<-"               { tok TLArr }
<0> "=>"               { tok TRArr }
<0> $digit+            { tokWith (TInt . read) }
<0> $lower $idchar*    { tokWith TId }
<0> $upper $idchar*    { tokWith TTy }
<0> "*)"               { tok (TError BCTerminator) }
<0, comment> "(*"      { beginComment }
<comment>    "*)"      { endComment }
<comment>    [.\n]     ;
<0> \"                 { beginString }
<str> \"               { endString }
<str> \\[.\n]          { addToStringEsc }
<str> \n               { endStringErrRecover StrUnescNL }
<str> \0               { strErr StrNul }
<str> [^\"\0]          { addToString }
<0, str> .             { tokWith (TError . InvalidChar . head') }

{
------------------------------------------------------------------------
-- User State
------------------------------------------------------------------------

data AlexUserState = AlexUserState
  { fileName    :: FilePath
  , bcDepth     :: Int
  , bcStart     :: Maybe Loc
  , strStart    :: Maybe Loc
  , strBuf      :: Maybe String
  , maxStrLen   :: Int
  , pendingToks :: [Token]
  }

data Params = Params
  { pMaxStrLen :: Int
  , pFileName  :: FilePath
  }

defaultParams :: Params
defaultParams = Params 1024 "<input>"

infuseParams :: Params -> AlexUserState -> AlexUserState
infuseParams Params{..} s = s{ fileName = pFileName, maxStrLen = pMaxStrLen }

alexInitUserState :: AlexUserState
alexInitUserState = AlexUserState
  "<input>" 0 Nothing Nothing Nothing (pMaxStrLen defaultParams) []

modifyUserState :: (AlexUserState -> AlexUserState) -> Alex ()
modifyUserState f = alexGetUserState >>= alexSetUserState . f

decDepth :: Alex Int
decDepth = do
  modifyUserState (\st -> st
    { bcDepth = bcDepth st - 1
    , bcStart = if bcDepth st == 1 then Nothing else bcStart st
    })
  bcDepth <$> alexGetUserState

incDepth :: Loc -> Alex Int
incDepth l = do
  modifyUserState (\st -> st
    { bcDepth = bcDepth st + 1
    , bcStart = if bcDepth st == 0 then Just l else bcStart st
    })
  bcDepth <$> alexGetUserState

getMaxStrLen :: Alex Int
getMaxStrLen = maxStrLen <$> alexGetUserState

resetString :: Alex ()
resetString =
  modifyUserState (\st -> st{ strStart = Nothing, strBuf = Nothing })

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

type Error = LexerError

head' :: [a] -> a
head' (x : _) = x
head' _ = undefined

mkLoc :: AlexPosn -> Alex Loc
mkLoc (AlexPn _ l c) = do
  file <- fileName <$> alexGetUserState
  pure (Loc file l c)

tokWith :: (String -> TokenClass) -> AlexAction Token
tokWith f (pos, _, _, input) len = do
  loc <- mkLoc pos
  pure (Token loc (f (take len input)))

tok :: TokenClass -> AlexAction Token
tok = tokWith . const

strErr' :: Error -> Alex Token
strErr' e = do
  loc <- fromJust . strStart <$> alexGetUserState
  pure (Token loc (TError e))

strErr :: Error -> AlexAction Token
strErr = const . const . strErr'

bcErr' :: Error -> Alex Token
bcErr' e = do
  loc <- fromJust . bcStart <$> alexGetUserState
  pure (Token loc (TError e))

bcErr :: Error -> AlexAction Token
bcErr = const . const . bcErr'

beginComment :: AlexAction Token
beginComment i@(pos, _, _, _) l = do
  void $ mkLoc pos >>= incDepth
  begin comment i l

endComment :: AlexAction Token
endComment i l = do
  depth <- decDepth
  begin (if depth == 0 then 0 else comment) i l

beginString :: AlexAction Token
beginString i@(pos, _, _, _) l = do
  loc <- mkLoc pos
  modifyUserState
    (\st -> st{ strStart = Just loc, strBuf = Just mempty })
  begin str i l

endString' :: Alex Token
endString' = do
  st <- alexGetUserState
  let s = reverse (fromJust $ strBuf st)
  n <- getMaxStrLen
  let stok = Token (fromJust $ strStart st) $ TStr (take n s)
  if length s <= n
    then do
      resetString
      alexSetStartCode 0
      pure stok
    else do
      pushPending stok
      errTok <- strErr' StrLenExc
      resetString
      alexSetStartCode 0
      pure errTok

endString :: AlexAction Token
endString _ _ = endString'

endStringErrRecover :: Error -> AlexAction Token
endStringErrRecover e _ _ = do
  errTok <- strErr' e
  endString' >>= \t -> case t of
    Token _ (TError _) -> pushPendingFront t
    _                  -> pushPending t
  pure errTok

addToString' :: String -> Alex Token
addToString' s = do
  modifyUserState
    (\st -> st{ strBuf = fmap (reverse s ++) (strBuf st) })
  lexToken

addToString :: AlexAction Token
addToString (_, _, _, s) len = addToString' (take len s)

addToStringEsc :: AlexAction Token
addToStringEsc (_, _, _, s) len = addToString' s'
  where
    s' = case take len s of
      "\\b"      -> "\b"
      "\\t"      -> "\t"
      "\\n"      -> "\n"
      "\\f"      -> "\f"
      '\\' : [c] -> [c]
      _          -> undefined

alexEOF :: Alex Token
alexEOF = do
  (pos, _, _, _) <- alexGetInput
  loc <- mkLoc pos
  sc <- alexGetStartCode
  alexSetStartCode 0
  case sc of
    _
      | sc == comment -> bcErr'  BCEOF
      | sc == str     -> strErr' StrEOF
      | sc /= 0       -> undefined
    _ -> pure $ Token loc TEOF

pushPending :: Token -> Alex ()
pushPending t = modifyUserState $
  \st -> st{ pendingToks = pendingToks st ++ [t] }

pushPendingFront :: Token -> Alex ()
pushPendingFront t = modifyUserState $
  \st -> st{ pendingToks = t : pendingToks st }

prelex :: String -> String
prelex = filter (/= '\r')

lexToken :: Alex Token
lexToken = do
  st <- alexGetUserState
  case pendingToks st of
    []     -> alexMonadScan
    t : ts -> do
      modifyUserState $ \st -> st{ pendingToks = ts }
      pure t

runAlexParams :: Params -> String -> Alex a -> Either String a
runAlexParams p (prelex -> src) act = runAlex src $ do
  modifyUserState (infuseParams p)
  act

runAlexParams' :: Params -> String -> AlexState
runAlexParams' p (prelex -> src) =
  either (error . ("lexer init: " ++)) id $
    runAlexParams p src (Alex $ \s -> Right (s, s))

scanAll :: Params -> String -> [Token]
scanAll p (prelex -> input) =
  either (error . ("lexer panic: " ++)) id $
    runAlexParams p input loop
  where
    loop = do
      t <- lexToken
      case tokClass t of
        TEOF              -> pure [t]
        _                 -> (t :) <$> loop
}
