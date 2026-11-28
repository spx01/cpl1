{-# LANGUAGE RecordWildCards #-}
module Main where

import System.IO
import Parser qualified as P
import Lexer qualified as L
import TreePrinter ( ppProg )
import Checker qualified as C
import Common
import ParserMonad
import System.Environment ( getArgs )
import Text.Regex.TDFA
import System.FilePath ( takeFileName )

getFilePath :: IO FilePath
getFilePath = do
  [path] <- getArgs
  pure path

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

isSyntaxError :: String -> Bool
isSyntaxError = (=~ "Syntax error:")

runInput :: (String -> Bool) -> FilePath -> String -> String
runInput outPred f inp =
  case runP params inp P.parseProg of
    (Just prog, []) -> ppProg prog
    (_,         es) -> unlines $
      filter outPred (printParseErr <$> es) ++ ["Compilation halted"]
  where
    params = L.defaultParams{ L.pFileName = f }

runInputDebug :: (String -> Bool) -> FilePath -> String -> String
runInputDebug outPred f inp = out ++ "[debug] " ++ tokens
  where
    out    = runInput outPred f inp
    tokens = dumpToks f inp

dumpToks :: FilePath -> String -> String
dumpToks f inp = show (L.scanAll params inp) ++ "\n"
  where
    params = L.defaultParams{ L.pFileName = f }

part1 :: IO ()
part1 = do
  args <- getArgs
  case args of
    [] -> C.runChecker $ C.Params
      { pDir            = "tests"
      , pProg           = (pure .) . runInputDebug (const True)
      , pOut            = Just "out"
      , pRefOmitPattern = "(\\[debug\\]|syntax error)"
      }
    a : _ -> do
      inp <- openFile a ReadMode >>= hGetContents'
      putStr (runInput (not . isSyntaxError) (takeFileName a) inp)

main :: IO ()
main = part1
