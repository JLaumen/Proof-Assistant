.PHONY: build test run repl format format-check lint check clean

SRC_DIRS := $(wildcard src app test)
HS_FILES := $(shell find $(SRC_DIRS) -name '*.hs')

build:
	cabal build all
	mkdir -p bin
	cp $(shell cabal list-bin exe:racc-proof-assistant) bin/racc-proof-assistant

test:
	cabal test all --test-show-details=direct

run: build
	./bin/racc-proof-assistant

repl:
	cabal repl lib:racc-proof-assistant

format:
	ormolu --mode inplace $(HS_FILES)
	cabal-gild racc-proof-assistant.cabal

format-check:
	ormolu --mode check $(HS_FILES)
	cabal-gild --mode check racc-proof-assistant.cabal

lint:
	hlint $(SRC_DIRS)

check: format-check lint
	cabal build all --enable-tests --ghc-options=-Werror
	cabal test all --test-show-details=direct

clean:
	rm -rf dist-newstyle bin
