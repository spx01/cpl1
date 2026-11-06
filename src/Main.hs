module Main where

import System.Environment ( getArgs )
import System.IO
import Parser qualified as P
import Lexer qualified as L
import TreePrinter ( ppProg )
import Checker qualified as C

getFilePath :: IO FilePath
getFilePath = do
  [path] <- getArgs
  pure path

runInput :: FilePath -> String -> String
runInput f inp =
  case tokStream of
    Left  _ -> error "Panic: lexer"
    Right ts
      | errs@(_:_) <- [P.errLoc l (P.errTok e) | L.Token l (L.TError e) <- ts]
        -> wrapErr $ concat errs
    _ -> res
  where
    wrapErr   = (++ "Compilation halted\n")
    params    = L.defaultParams{ L.pFileName = f }
    tokStream = L.scanAll params inp
    parserRes = L.runAlexParams params inp P.parseProg
    res = case parserRes of
      Left err   -> wrapErr err
      Right prog -> ppProg prog

task1 :: IO ()
task1 = do
  f   <- getFilePath
  inp <- withFile f ReadMode hGetContents'
  putStr (runInput f inp)

main :: IO ()
main = C.runChecker (C.Params "tests" ((pure .) . runInput) (Just "out"))
