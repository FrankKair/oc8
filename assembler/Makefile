DUNE ?= opam exec -- dune
FILE ?= demo.asm
OUT ?= ../_build/demo.ch8

build:
	$(DUNE) build

run:
	$(DUNE) exec ./c8asm.exe -- "$(FILE)" "$(OUT)"

watch:
	$(DUNE) build --watch

test:
	$(DUNE) runtest

fmt:
	$(DUNE) fmt

clean:
	$(DUNE) clean

.PHONY: build run watch test fmt clean
