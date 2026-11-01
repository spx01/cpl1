{
-- Everything between the braces at the top is copied verbatim into the
-- generated Lexer.hs, before the generated code. Same for the block at the
-- bottom, after it. That's Alex's equivalent of ANTLR's @header / @members.
module Lexer
  ( Token(..)
  , TokenClass(..)
  , Alex
  , AlexPosn(..)
  , alexMonadScan
  , alexError
  , runAlexFile
  , scanAll
  ) where

import Syntax (Loc(..))
}

-- The wrapper decides what the generated scanner looks like.
--   "basic"            : String -> [Token]   (pure, no state, no start codes)
--   "posn"             : same, but actions get the source position
--   "monad"            : a state monad (Alex a) with positions + start codes
--   "monadUserState"   : like "monad", plus a field you control
-- We need nested comments and string accumulation, so we need user state.
-- You'll want this one for COOL too.
%wrapper "monadUserState"

------------------------------------------------------------------------
-- Macros. These play the role of ANTLR `fragment` rules.
--   $name  = a character set
--   @name  = a regular expression
-- Like fragments, they never produce tokens on their own.

$digit  = [0-9]
$letter = [a-zA-Z]
$idchar = [$letter $digit \_]

@digits   = $digit+
@fraction = (\. @digits?)?
@exponent = e [\+\-]? @digits
@float    = (@digits @fraction | \. @digits) @exponent?

------------------------------------------------------------------------
-- The rules. `tokens` is just a name; `:-` starts the rule section.
--
-- Disambiguation is *exactly* the same as in your ANTLR lexer:
--   1. the longest match wins (maximal munch), regardless of rule order;
--   2. among equally long matches, the earliest rule wins.
-- So "if" is a keyword (the keyword rule comes before the identifier rule),
-- but "iffy" is an identifier (longer match), and "123" is an INT even
-- though @float also matches it (same length, INT comes first).
--
-- <0>, <comment>, <str> are *start codes*: Alex's version of ANTLR lexical
-- modes. A rule prefixed with <c> is only active while the start code is c.
-- 0 is the default mode (DEFAULT_MODE). Rules with no prefix are active in
-- every start code, which is rarely what you want once you have modes, so
-- every rule below is explicitly tagged.
--
-- Each action has type  AlexInput -> Int -> Alex Token
-- (the input at the start of the match, and the length of the match).
-- `skip` is a predefined action that throws the lexeme away and keeps
-- scanning, i.e. ANTLR's `-> skip`.

tokens :-

<0> $white+                 ;            -- `;` alone is shorthand for skip
<0> "//" .*                 ;            -- `.` in Alex excludes '\n'

-- Keywords. Must come before the identifier rule.
<0> if                      { tok TIf }
<0> then                    { tok TThen }
<0> else                    { tok TElse }
<0> fi                      { tok TFi }
<0> for                     { tok TFor }
<0> do                      { tok TDo }
<0> true                    { tok (TBool True) }
<0> false                   { tok (TBool False) }
<0> Int | Float | Bool      { tokText TType }

<0> ($letter | \_) $idchar* { tokText TId }
<0> @digits                 { tokText (TInt . read) }
<0> @float                  { tokText (TFloat . readFloat) }

<0> ";"                     { tok TSemi }
<0> ","                     { tok TComma }
<0> "="                     { tok TAssign }
<0> "("                     { tok TLParen }
<0> ")"                     { tok TRParen }
<0> "{"                     { tok TLBrace }
<0> "}"                     { tok TRBrace }
<0> "+"                     { tok TPlus }
<0> "-"                     { tok TMinus }
<0> "*"                     { tok TMult }
<0> "/"                     { tok TDiv }
<0> "=="                    { tok TEqual }
<0> "<"                     { tok TLt }
<0> "<="                    { tok TLe }

-- Nested block comments.
--
-- Your ANTLR rule is recursive: BLOCK_COMMENT refers to BLOCK_COMMENT.
-- ANTLR lexers are secretly more powerful than regular languages, so that
-- works there. Alex compiles to a DFA, and a DFA can't count nesting depth.
-- The standard trick: a start code for "inside a comment" plus a depth
-- counter in the user state. "/*" increments, "*/" decrements, and we leave
-- the comment mode when the depth gets back to 0.
<0, comment> "/*"           { beginComment }
<comment>    "*/"           { endComment }
<comment>    [.\n]          ;            -- anything else inside a comment

-- Strings, using the *mode* version from the commented-out part of your
-- ANTLR lexer (STR_OPEN / IN_STR / STR / CHAR).
-- Instead of ANTLR's `more` (glue this lexeme onto the next one), we keep an
-- explicit buffer in the user state and append to it ourselves. That's more
-- typing, but it's what lets you do escape processing, which COOL needs.
<0>   \"                    { beginString }
<str> \"                    { endString }
<str> \\ \"                 { addToString "\"" }   -- \" inside a string
<str> [^\"]                 { addMatched }          -- ANTLR's ~'"'

-- Catch-all: any character nothing else matched becomes an error token
-- instead of aborting the whole lexer. It's last and only one character
-- long, so it can only fire when no other rule matches. COOL wants exactly
-- this behaviour (ERROR tokens that the parser then reports).
<0> .                       { tokText (\s -> TError ("unexpected character " ++ show s)) }

{
------------------------------------------------------------------------
-- Tokens

-- A token is a source position plus what kind of token it is.
-- Keeping the position separate means the parser can pattern-match on the
-- class alone, and we get line/column info for error messages for free.
data Token = Token
  { tokLoc   :: Loc
  , tokClass :: TokenClass
  } deriving Show

data TokenClass
  = TIf | TThen | TElse | TFi | TFor | TDo
  | TBool Bool
  | TType String
  | TId String
  | TInt Integer
  | TFloat Double
  | TString String
  | TSemi | TComma | TAssign
  | TLParen | TRParen | TLBrace | TRBrace
  | TPlus | TMinus | TMult | TDiv
  | TEqual | TLt | TLe
  | TError String
  | TEOF
  deriving (Show, Eq)

------------------------------------------------------------------------
-- User state (required by the monadUserState wrapper)

data AlexUserState = AlexUserState
  { commentDepth :: Int
  , stringBuf    :: String     -- built up in reverse
  , stringStart  :: Loc        -- where the current string literal started
  , fileName     :: FilePath   -- which file we're lexing, for every Loc
  }

alexInitUserState :: AlexUserState
alexInitUserState = AlexUserState 0 "" (Loc "<input>" 1 1) "<input>"

-- | runAlex, but with the file name recorded first.
runAlexFile :: FilePath -> String -> Alex a -> Either String a
runAlexFile file src act = runAlex src $ do
  modifyUserState (\st -> st { fileName = file })
  act

-- | Turn Alex's position into ours.
mkLoc :: AlexPosn -> Alex Loc
mkLoc (AlexPn _ line col) = do
  file <- fileName <$> alexGetUserState
  return (Loc file line col)

modifyUserState :: (AlexUserState -> AlexUserState) -> Alex ()
modifyUserState f = alexGetUserState >>= alexSetUserState . f

------------------------------------------------------------------------
-- Action helpers

-- A token that carries no text.
tok :: TokenClass -> AlexAction Token
tok c (pos, _, _, _) _len = do
  loc <- mkLoc pos
  return (Token loc c)

-- A token built from the matched text. The input tuple's last component is
-- the *rest* of the input from the start of the match, so we take `len`
-- characters of it.
tokText :: (String -> TokenClass) -> AlexAction Token
tokText f (pos, _, _, input) len = do
  loc <- mkLoc pos
  return (Token loc (f (take len input)))

-- Haskell's `read` rejects ".5" and "5." so pad with zeros first.
readFloat :: String -> Double
readFloat s = read (fixExp (fixDot s))
  where
    fixDot ('.' : rest) = '0' : '.' : rest
    fixDot str          = str
    -- "5." or "5.e3" -> "5.0" / "5.0e3"
    fixExp str = case break (== '.') str of
      (whole, '.' : frac) | null frac || head frac == 'e' -> whole ++ ".0" ++ frac
      _                                                   -> str

-- Comments ------------------------------------------------------------

beginComment :: AlexAction Token
beginComment _ _ = do
  modifyUserState (\st -> st { commentDepth = commentDepth st + 1 })
  alexSetStartCode comment
  alexMonadScan            -- produce no token; keep scanning

endComment :: AlexAction Token
endComment _ _ = do
  modifyUserState (\st -> st { commentDepth = commentDepth st - 1 })
  depth <- commentDepth <$> alexGetUserState
  if depth == 0 then alexSetStartCode 0 else return ()
  alexMonadScan

-- Strings -------------------------------------------------------------

beginString :: AlexAction Token
beginString (pos, _, _, _) _ = do
  loc <- mkLoc pos
  modifyUserState (\st -> st { stringBuf = "", stringStart = loc })
  alexSetStartCode str
  alexMonadScan

addToString :: String -> AlexAction Token
addToString s _ _ = do
  modifyUserState (\st -> st { stringBuf = reverse s ++ stringBuf st })
  alexMonadScan

addMatched :: AlexAction Token
addMatched inp@(_, _, _, input) len = addToString (take len input) inp len

endString :: AlexAction Token
endString _ _ = do
  st <- alexGetUserState
  alexSetStartCode 0
  -- Unlike the other actions, this one *returns* a token.
  return (Token (stringStart st) (TString (reverse (stringBuf st))))

-- EOF -----------------------------------------------------------------

-- Called when the input runs out. We look at which mode we're in to report
-- unterminated comments/strings, like your EOF branch in BLOCK_COMMENT.
-- After returning the error token we reset to mode 0, so the *next* call
-- returns a normal TEOF.
alexEOF :: Alex Token
alexEOF = do
  (pos, _, _, _) <- alexGetInput
  loc <- mkLoc pos
  sc <- alexGetStartCode
  alexSetStartCode 0
  return $ Token loc $
    if      sc == comment then TError "EOF in comment"
    else if sc == str     then TError "EOF in string"
    else                       TEOF

------------------------------------------------------------------------
-- Standalone driver: lex everything, like `grun CPLangLexer tokens -tokens`

scanAll :: FilePath -> String -> Either String [Token]
scanAll file input = runAlexFile file input loop
  where
    loop = do
      t <- alexMonadScan
      case tokClass t of
        TEOF -> return [t]
        _    -> (t :) <$> loop
}
