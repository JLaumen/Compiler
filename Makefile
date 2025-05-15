.PHONY: build
build:
	cabal build
	mkdir -p bin
	cp $(shell cabal list-bin exe:spl-compiler) bin/spl-compiler

.PHONY: repl
repl:
	cabal repl

.PHONY: clean
clean:
	rm -rf dist-newstyle
	rm -rf bin
	rm -f src/Lexer.hs
	rm -f src/Parser.hs
	rm -f src/Parser.info
	rm -f test/*.ll
	rm -f test/*/*.ll
	rm -f ./*.out

.PHONY: format
format:
	stylish-haskell -c .stylish-haskell.yaml -i -r src

.PHONY: haddock
haddock:
	cabal haddock --haddock-executables

.PHONY: parser
parser:
	happy src/Parser.y --ghc -i
