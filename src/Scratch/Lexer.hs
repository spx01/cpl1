module Scratch.Lexer where

import Lexer qualified as L

p1 :: L.Params
p1 = L.defaultParams{ L.pFileName = "", L.pMaxStrLen = 5 }

{-
>>> L.scanAll p1 "let x = \"hello world! foo \n\""
Right [T(TLet)@:1:1,T(TId "x")@:1:5,T(TEq)@:1:7,T(TError StrUnescNL)@:1:27,T(TStr "hello")@:1:9,T(TError StrLenExc)@:2:2,T(TEOF)@:2:2]

>>> L.scanAll p1 "(**)(**)*)(*"
Right [T(TError BCTerminator)@:1:9,T(TError BCEOF)@:1:13,T(TEOF)@:1:13]

>>> L.scanAll p1 "x : Slop FOR ALL iN TRUE trUE ;;#"
Right [T(TId "x")@:1:1,T(TColon)@:1:3,T(TTy "Slop")@:1:5,T(TTy "FOR")@:1:10,T(TTy "ALL")@:1:14,T(TIn)@:1:18,T(TTy "TRUE")@:1:21,T(TBool True)@:1:26,T(TSemi)@:1:31,T(TSemi)@:1:32,T(TError (InvalidChar '#'))@:1:33,T(TEOF)@:1:34]
-}
