module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Lexer (Token(..), AlexPosn(..), scanAll)
import Parser (parseProgram)
import Syntax (pp)

-- Usage:
--   cplang FILE            parse and print the AST, one statement per line
--   cplang --tokens FILE   just run the lexer and print the tokens
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--tokens", file] -> readFile file >>= either die' (mapM_ printTok) . scanAll
    [file]             -> readFile file >>= either die' (mapM_ (putStrLn . pp)) . parseProgram
    _                  -> die' "usage: cplang [--tokens] FILE"
  where
    printTok (Token (AlexPn _ l c) cls) = putStrLn (show l ++ ":" ++ show c ++ "\t" ++ show cls)
    die' msg = hPutStrLn stderr msg >> exitFailure
