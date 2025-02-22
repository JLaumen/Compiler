.PHONY: build
build:
	cabal build

.PHONY: repl
repl:
	cabal repl

.PHONY: clean
clean:
	rm -rf dist-newstyle
	rm -f src/Lexer.hs
	rm -f src/Parser.hs
	rm -f src/Parser.info

.PHONY: format
format:
	stylish-haskell -c .stylish-haskell.yaml -i -r src

.PHONY: parser
parser:
	happy src/Parser.y --ghc -i
