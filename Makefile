DUNE ?= opam exec -- dune

all: emulator assembler compiler

emulator:
	$(MAKE) -C emulator build

assembler:
	$(DUNE) build assembler/main.exe

compiler:
	$(DUNE) build compiler/main.exe compiler/c8c.exe

test:
	$(MAKE) -C emulator test
	$(DUNE) runtest

run: emulator
	@test -n "$(ROM)" || { echo "Usage: make run ROM=path/to/game.ch8" >&2; exit 2; }
	./build/oc8 "$(ROM)"

debug:
	@test -n "$(ROM)" || { echo "Usage: make debug ROM=path/to/program.ch8" >&2; exit 2; }
	$(MAKE) -C emulator build
	./build/oc8 --headless "$(ROM)"

clean:
	$(MAKE) -C emulator clean
	$(DUNE) clean

.PHONY: all emulator assembler compiler run debug test clean
