module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Check (checkProgram)
import Lexer (Token(..), scanAll)
import Parser (parseProgram)
import Syntax (Loc(..), ppProgram)

-- Usage:
--   cplang FILE            parse; print the AST with each node's line:col
--   cplang --tokens FILE   just lex
--   cplang --check FILE    parse and type check; print the AST with each
--                          node's type, then any errors
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--tokens", file] -> do
      src <- readFile file
      either die' (mapM_ printTok) (scanAll file src)
    ["--check", file] -> do
      prog <- parseFile file
      let (typed, errs) = checkProgram prog
      putStrLn (ppProgram (show . snd) typed)
      mapM_ (\(l, msg) -> hPutStrLn stderr (show l ++ ": error: " ++ msg)) errs
      if null errs then return () else exitFailure
    [file] -> do
      prog <- parseFile file
      putStrLn (ppProgram lineCol prog)
    _ -> die' "usage: cplang [--tokens | --check] FILE"
  where
    parseFile file = readFile file >>= either die' return . parseProgram file
    lineCol (Loc _ l c) = show l ++ ":" ++ show c
    printTok (Token loc cls) = putStrLn (show loc ++ "\t" ++ show cls)
    die' msg = hPutStrLn stderr msg >> exitFailure
