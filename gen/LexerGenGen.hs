import Data.Char

keywords :: [String]
keywords =
  [ "class", "inherits"
  , "if", "then", "else", "fi"
  , "case", "of", "esac"
  , "while", "loop", "pool"
  , "let", "in"
  , "isvoid", "new", "not"
  ]

lits :: [String]
lits = ["true", "false"]

data Regex = Cat [Regex] | Alt [Regex] | Sym Char

upperLower :: String -> Regex
upperLower = Cat . fmap toAlt
  where
    toAlt c = Alt [Sym (toLower c), Sym (toUpper c)]

upperLower' :: String -> Regex
upperLower' (c : cs) =
  case upperLower cs of
    Cat rs -> Cat (Sym c : rs)
    _ -> undefined
upperLower' _ = undefined

genRules :: [(String, Regex)] -> String
genRules rs = unlines $ go <$> rs
  where
    names = fst <$> rs
    padTo = maximum . fmap length $ names
    go (name, regex) = "@" ++ name ++ space ++ " = " ++ printRegex regex
      where
        space = replicate (padTo - length name) ' '

printRegex :: Regex -> String
printRegex (Cat rs) = concatMap printRegex rs
printRegex (Alt rs) = "[" ++ concatMap printRegex rs ++ "]"
printRegex (Sym c)  = [c]

main :: IO ()
main = do
  let keywordRules = zip keywords $ upperLower  <$> keywords
  let litRules     = zip lits     $ upperLower' <$> lits
  putStr (genRules (keywordRules ++ litRules))
