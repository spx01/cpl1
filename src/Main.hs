module Main where

import System.IO
import Parser qualified as P
import Lexer qualified as L
import TreePrinter ( ppProg )
import Checker qualified as C
import ParserMonad
import System.Environment ( getArgs )
import Text.Regex.TDFA
import System.FilePath ( takeFileName )
import Control.Monad.Except
import Legacy qualified
import Passes.Desugar qualified as Pass
import Passes.Classes qualified as Pass
import Passes.Features qualified as Pass
import Passes.Type qualified as Pass
import ErrPrinter

getFilePath :: IO FilePath
getFilePath = do
  [path] <- getArgs
  pure path

isSyntaxError :: String -> Bool
isSyntaxError = (=~ ("Syntax error:" :: String))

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

part2 :: IO ()
part2 = do
  args <- getArgs
  case args of
    [] -> C.runChecker $ C.Params
      { pDir            = "tests2"
      , pProg           = compiler
      , pOut            = Just "out2"
      , pRefOmitPattern = "$^"
      }
    a : _ -> do
      inp <- openFile a ReadMode >>= hGetContents'
      compiler (takeFileName a) inp >>= putStrLn
  where
    compiler filename inp = fmap (either halt id) $ runExceptT $ do
      parsed <- case runP lexParams inp P.parseProg of
        (Just ast1, []) -> pure ast1
        (_,         es) -> throwError $ unlines (printParseErr <$> es)

      let desugar = Pass.desugar (Legacy.syntax1'2 parsed)

      gs <- case Pass.resolveClasses desugar of
        ([], Just scope) -> pure scope
        (es, _)          -> throwError $ unlines (printClassPassErr <$> es)

      let
        (featErrs, featH) =
          case Pass.resolveFeatures (`Pass.classExists` gs) (Pass.gsHier gs) of
            ([], h) -> ([], h)
            (es, h) -> (printFeaturePassErr <$> es, h)
        (typeErrs, _) =
          case Pass.typecheck (Pass.gsParents gs) featH of
            (es, h) -> (printTypePassErr <$> es, h)

        allErrs = featErrs ++ typeErrs

      if null allErrs
        then pure ""
        else throwError $ unlines allErrs
      where
        lexParams = L.defaultParams{ L.pFileName = filename }
        halt = (++ "Compilation halted\n")

main :: IO ()
main = part2
