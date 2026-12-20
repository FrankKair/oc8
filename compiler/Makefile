DUNE ?= opam exec -- dune

build:
	$(DUNE) build

run:
	$(DUNE) exec ./c8c.exe -- "$(FILE)"

watch:
	$(DUNE) build --watch

test:
	$(DUNE) runtest

fmt:
	$(DUNE) fmt

clean:
	$(DUNE) clean

.PHONY: build run watch test fmt clean
