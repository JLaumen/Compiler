.PHONY: build
build:
	cabal build

.PHONY: repl
repl:
	cabal repl

.PHONY: clean
clean:
	rm -rf dist-newstyle
