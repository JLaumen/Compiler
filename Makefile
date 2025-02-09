.PHONY: build
build:
	cabal build

.PHONY: repl
repl:
	cabal repl

.PHONY: clean
clean:
	rm -rf dist-newstyle

.PHONY: format
format:
	stylish-haskell -c .stylish-haskell.yaml -i -r src
