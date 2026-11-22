all: emulator assembler compiler

emulator:
	$(MAKE) -C emulator build

assembler:
	$(MAKE) -C assembler build

compiler:
	$(MAKE) -C compiler build

run: emulator
	@test -n "$(ROM)" || { echo "Usage: make run ROM=path/to/game.ch8" >&2; exit 2; }
	./build/oc8 "$(ROM)"

debug:
	@test -n "$(ROM)" || { echo "Usage: make debug ROM=path/to/program.ch8" >&2; exit 2; }
	$(MAKE) -C emulator build
	./build/oc8 --headless "$(ROM)"

test:
	$(MAKE) -C emulator test
	$(MAKE) -C assembler test
	$(MAKE) -C compiler test

compiled-rom:
	$(MAKE) -C compiler run FILE=test.c8s
	$(MAKE) -C assembler run FILE=../compiler/test.asm OUT=_build/test.ch8

clean:
	$(MAKE) -C emulator clean
	$(MAKE) -C assembler clean
	$(MAKE) -C compiler clean

.PHONY: all emulator assembler compiler run debug test compiled-rom clean
