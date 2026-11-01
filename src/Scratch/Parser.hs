module Scratch.Parser where

import Lexer qualified as L
import Parser qualified as P

prog1 :: String
prog1 = unlines
  [ "class Foo {"
  , "  x : Int;"
  , "  y : Int;"
  , "  bar() : Int { }"
  , "}"
  ]

{-
>>> L.scanAll L.defaultParams prog1
Right [T(TClass)@<input>:1:1,T(TTy "Foo")@<input>:1:7,T(TLBrace)@<input>:1:11,T(TId "x")@<input>:2:3,T(TColon)@<input>:2:5,T(TTy "Int")@<input>:2:7,T(TSemi)@<input>:2:10,T(TId "y")@<input>:3:3,T(TColon)@<input>:3:5,T(TTy "Int")@<input>:3:7,T(TSemi)@<input>:3:10,T(TId "bar")@<input>:4:3,T(TLParen)@<input>:4:6,T(TRParen)@<input>:4:7,T(TColon)@<input>:4:9,T(TTy "Int")@<input>:4:11,T(TLBrace)@<input>:4:15,T(TRBrace)@<input>:4:17,T(TRBrace)@<input>:5:1,T(TEOF)@<input>:6:1]

>>> L.runAlexParams L.defaultParams prog1 P.parseProg
No instance for `Show (Prog 'Parsed ())'
  arising from a use of `evalPrint'
In a stmt of an interactive GHCi command: evalPrint it_a1811
-}
