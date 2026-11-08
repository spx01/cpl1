alex: gen/hs/Lexer.hs

gen/hs/Lexer.hs: gen/Lexer.x
	alex -g gen/Lexer.x -o gen/hs/Lexer.hs

happy: gen/hs/Parser.hs

gen/hs/Parser.hs: gen/Parser.y
	happy -gac gen/Parser.y -o gen/hs/Parser.hs

gen: alex happy

.PHONY: alex happy gen
