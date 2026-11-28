{-# LANGUAGE LambdaCase #-}
-- Author: Claude Opus 5.5
-- | EDN rendering of 'Tree', for Portal.
--
--   Why EDN instead of JSON: EDN carries metadata (so a value can name its
--   default Portal viewer) and keywords/symbols (so tags and field names
--   aren't just more strings).
--
--   Conventions:
--     "@tag" -> :cool/tag, value rendered as a symbol   ({:cool/tag Class ...})
--     "@ann" -> :cool/ann, "@label" -> :cool/label, other "@x" -> :cool/x
--     other keys -> plain keywords (:clName)
--     the outermost object with an "@tag" gets ^{:portal.viewer/default :cool/ast}
module Viz.Edn (toEdn, astViewer) where

import Data.Char (isAlphaNum, ord)
import Data.List (intersperse)
import Data.Scientific (floatingOrInteger)
import Numeric (showHex)

import Viz.Encode (Tree (..))

-- | The viewer name registered by cool_viewers.cljs.
astViewer :: String
astViewer = ":cool/ast"

toEdn :: Tree -> String
toEdn t = go' False t ""
  where
    -- inAst: already under a node carrying the viewer metadata; the
    -- custom viewer renders the whole subtree, so only the root needs it.
    go' :: Bool -> Tree -> ShowS
    go' inAst = \case
      Null   -> showString "nil"
      Bool b -> showString (if b then "true" else "false")
      Num n  -> showString $ case floatingOrInteger n :: Either Double Integer of
                  Right i -> show i
                  Left d  -> show d
      Str s  -> ednString s
      Arr xs -> brackets '[' ']' (map (go' inAst) xs)
      Obj kvs
        | Just (Str _) <- lookup "@tag" kvs ->
            (if inAst then id
               else showString "^{:portal.viewer/default " . showString astViewer . showString "} ")
              . brackets '{' '}' [ key k . showChar ' ' . val k v | (k, v) <- kvs ]
        | otherwise ->
            brackets '{' '}' [ key k . showChar ' ' . go' inAst v | (k, v) <- kvs ]
    val "@tag" (Str s) = symbol s
    val _ v            = go' True v

    brackets o c xs = showChar o . foldr (.) id (intersperse (showChar ' ') xs) . showChar c

    key ('@' : k) = showString ":cool/" . showString (sanitize k)
    key k         = showChar ':' . showString (sanitize k)

    symbol s | not (null s), all symChar s, not (isDigitStart s) = showString s
             | otherwise = ednString s          -- not a valid symbol: fall back to a string
      where isDigitStart (c : _) = c `elem` ['0' .. '9']
            isDigitStart []      = False

    symChar c = isAlphaNum c || c `elem` ("*+!-_'?<>=." :: String)
    sanitize  = map (\c -> if symChar c then c else '_')

ednString :: String -> ShowS
ednString s = showChar '"' . foldr ((.) . esc) id s . showChar '"'
  where
    esc '"'  = showString "\\\""
    esc '\\' = showString "\\\\"
    esc '\n' = showString "\\n"
    esc '\t' = showString "\\t"
    esc '\r' = showString "\\r"
    esc c | ord c < 0x20 = showString "\\u" . showString (pad (showHex (ord c) ""))
          | otherwise    = showChar c
    pad h = replicate (4 - length h) '0' ++ h
