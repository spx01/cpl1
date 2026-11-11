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

runInput :: FilePath -> String -> String
runInput f inp =
  case runP params inp P.parseProg of
    (Just prog, []) -> ppProg prog
    (_,         es) -> unlines $
      (printParseErr <$> es) ++ ["Compilation halted"]
  where
    params = L.defaultParams{ L.pFileName = f }

runInputDebug :: FilePath -> String -> String
runInputDebug f inp = out ++ "[debug] " ++ tokens
  where
    out    = runInput f inp
    tokens = dumpToks f inp

dumpToks :: FilePath -> String -> String
dumpToks f inp = show (L.scanAll params inp) ++ "\n"
  where
    params = L.defaultParams{ L.pFileName = f }

task1 :: IO ()
task1 = do
  f   <- getFilePath
  inp <- withFile f ReadMode hGetContents'
  putStr (runInput f inp)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> C.runChecker $ C.Params
      { pDir            = "tests"
      , pProg           = (pure .) . runInputDebug
      , pOut            = Just "out"
      , pRefOmitPattern = "(\\[debug\\]|syntax error)"
      }
    a : _ -> do
      inp <- openFile a ReadMode >>= hGetContents'
      putStr (runInput a inp)
