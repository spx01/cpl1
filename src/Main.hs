module Main where

import System.Environment ( getArgs )
import System.IO
import Parser qualified as P
import Lexer qualified as L
import TreePrinter ( ppProg )

getFilePath :: IO FilePath
getFilePath = do
  [path] <- getArgs
  pure path

task1 :: IO ()
task1 = do
  f   <- getFilePath
  inp <- withFile f ReadMode hGetContents'
  let params    = L.defaultParams{ L.pFileName = f }
  let tokStream = L.scanAll params inp
  let res       = L.runAlexParams params inp P.parseProg
  case res of
    Left  err  -> putStr err >> putStrLn "Compilation halted" >> print tokStream
    Right prog -> putStr (ppProg prog)

main :: IO ()
main = task1
