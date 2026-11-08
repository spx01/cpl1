alex: gen/hs/Lexer.hs

gen/hs/Lexer.hs: gen/Lexer.x
	alex -g gen/Lexer.x -o gen/hs/Lexer.hs

happy: gen/hs/Parser.hs

gen/hs/Parser.hs: gen/Parser.y
	happy -gac gen/Parser.y -o gen/hs/Parser.hs

gen: alex happy

build: gen
	stack build

run: gen
	stack run

pack:
	rm -f archive.zip
	zip -r archive.zip src/ gen/ .ghci package.yaml Setup.hs stack.yaml t1.cabal Makefile

.PHONY: alex happy gen build run pack
