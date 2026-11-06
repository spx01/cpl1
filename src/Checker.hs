{-# LANGUAGE ViewPatterns, OverloadedStrings #-}
module Checker where

import System.Directory
import Control.Monad
import System.FilePath ( (</>), takeFileName, takeExtension, dropExtension )
import Data.Maybe ( mapMaybe )
import Data.List ( intersect, sort, dropWhileEnd )
import Data.Function
import Data.Char ( isSpace, toLower )
import Control.Arrow ( (>>>) )
import Text.Regex.TDFA
import Data.Text qualified as T
import Prettyprinter qualified as PP
import Prettyprinter ( pretty, punctuate, annotate, (<+>), vcat, fillSep, align )
import Prettyprinter.Render.Terminal qualified as PP
import Data.Text ( Text )
import Prettyprinter.Render.Terminal
import System.IO


type Doc = PP.Doc PP.AnsiStyle

data Params = Params
  { pDir            :: FilePath
  , pProg           :: FilePath -> String -> IO String
  , pOut            :: Maybe FilePath
  }

listFiles :: FilePath -> IO [FilePath]
listFiles dir = listDirectory dir >>= filterM (doesFileExist . (dir </>))

hasExtension :: String -> FilePath -> Bool
hasExtension ext (takeFileName -> f) = f /= ext && takeExtension f == ext

nameOf :: String -> FilePath -> Maybe String
nameOf ext (takeFileName -> f) =
  if hasExtension ext f then Just (dropExtension f) else Nothing

namesOf :: String -> [FilePath] -> [String]
namesOf = mapMaybe . nameOf

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace

whenM :: (Monad m) => m Bool -> m () -> m ()
whenM mb thing = do { b <- mb; when b thing }

maybeWriteOutput :: Params -> String -> String -> IO ()
maybeWriteOutput (Params{ pOut = Just outDir }) testName out =
  whenM (doesDirectoryExist outDir) $
    writeFile (outDir </> testName ++ ".out") out
maybeWriteOutput _ _ _ = pure ()

cmp :: String -> String -> Bool
cmp = (==) `on` norm
  where
    norm =
      filter (/= '\r')
      >>> trim
      >>> lines
      >>> fmap trim
      >>> filter (not . (=~ reg) . fmap toLower)
    -- TODO: extract this out of here
    reg = "(\\[debug\\]|syntax error)" :: String

padded :: [String] -> [Text]
padded names = T.pack . (\s -> s ++ replicate (n - length s) ' ') <$> names
  where
    n = maximum (fmap length names)

mkResultsTable :: [(String, Bool)] -> Doc
mkResultsTable rs = vcat $ zipWith3 go paddedNames (snd <$> rs) styles
  where
    paddedNames = (" " <>) <$> padded (fst <$> rs)
    styles      = cycle $
      [colorDull Black <> bgColor White, bgColorDull Black <> color White]
      `zip` [True, False]
    go n b (s, lightBg) = annotate s (pretty n <+> result)
      where
        c = if lightBg then colorDull else color
        result = if b
          then annotate (c Green) "PASS "
          else annotate (c Red)   "FAIL "

sourceFile :: Params -> String -> FilePath
sourceFile p testName = pDir p </> testName ++ ".cl"

refFile :: Params -> String -> FilePath
refFile p testName = pDir p </> testName ++ ".ref"

runTest :: Params -> String -> IO Bool
runTest p name = do
  input  <- readFile' sf
  output <- pProg p (name ++ ".cl") input
  maybeWriteOutput p name output
  ref    <- readFile' rf
  pure $ cmp output ref
  where
    sf = sourceFile p name
    rf = refFile p name

putDocLn :: Doc -> IO ()
putDocLn = (>> putStrLn "") . putDoc

runChecker :: Params -> IO ()
runChecker p = do
  files <- listFiles (pDir p)
  let tests = sort $ (intersect `on` (`namesOf` files)) ".cl" ".ref"
  putDocLn $ ("Tests:" <+>) $ align . fillSep $
      punctuate "," (annotate (color Yellow) . pretty <$> tests)
  results <- traverse (runTest p) tests
  let doc = mkResultsTable (tests `zip` results)
  putDocLn doc
