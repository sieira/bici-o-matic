DUNE ?= opam exec --switch=bici-o-matic -- dune
export DUNE_BUILD_DIR := build

build:
	$(DUNE) build src/main.exe

run: build
	$(DUNE) exec ./src/main.exe

dist: build
	mkdir -p dist
	cp -f build/default/src/main.exe dist/bici-O-matic

lint:
	$(DUNE) build @check

test:
	$(DUNE) runtest

check: lint test dist
	@echo "lint, tests, and dist all passed"

clean:
	$(DUNE) clean

.PHONY: build run dist lint test check clean
