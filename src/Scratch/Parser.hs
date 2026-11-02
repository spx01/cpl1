{-# OPTIONS_GHC -Wno-unused-imports #-}

module Scratch.Parser where

import Lexer qualified as L
import Parser qualified as P
import TreePrinter (ppProg)

prog1 :: String
prog1 = unlines
  [ "class Foo {"
  , "  x : Int <- 67@Foo.bar();"
  , "  y : Int;"
  , "  bar(p : Int) : Int { 0 };"
  , "};"
  ]

{-
>>> L.scanAll L.defaultParams prog1
Right [T(TClass)@<input>:1:1,T(TTy "Foo")@<input>:1:7,T(TLBrace)@<input>:1:11,T(TId "x")@<input>:2:3,T(TColon)@<input>:2:5,T(TTy "Int")@<input>:2:7,T(TLArr)@<input>:2:11,T(TInt 67)@<input>:2:14,T(TAt)@<input>:2:16,T(TTy "Foo")@<input>:2:17,T(TDot)@<input>:2:20,T(TId "bar")@<input>:2:21,T(TLParen)@<input>:2:24,T(TRParen)@<input>:2:25,T(TSemi)@<input>:2:26,T(TId "y")@<input>:3:3,T(TColon)@<input>:3:5,T(TTy "Int")@<input>:3:7,T(TSemi)@<input>:3:10,T(TId "bar")@<input>:4:3,T(TLParen)@<input>:4:6,T(TId "p")@<input>:4:7,T(TColon)@<input>:4:9,T(TTy "Int")@<input>:4:11,T(TRParen)@<input>:4:14,T(TColon)@<input>:4:16,T(TTy "Int")@<input>:4:18,T(TLBrace)@<input>:4:22,T(TInt 0)@<input>:4:24,T(TRBrace)@<input>:4:26,T(TSemi)@<input>:4:27,T(TRBrace)@<input>:5:1,T(TSemi)@<input>:5:2,T(TEOF)@<input>:6:1]

>>> let Right x = fmap ppProg $ L.runAlexParams L.defaultParams prog1 P.parseProg in putStr x
/Users/spx/cpl/t1/src/Scratch/Parser.hs:21:6: warning: [GHC-62161] [-Wincomplete-uni-patterns]
    Pattern match(es) are non-exhaustive
    In a pattern binding:
        Patterns of type ‘Either String String’ not matched: Left _

program
  class
    Foo
    attribute
      x
      Int
      .
        67
        Foo
        bar
    attribute
      y
      Int
    method
      bar
      formal
        p
        Int
      Int
      0

-}
