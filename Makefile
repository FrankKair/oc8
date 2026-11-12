CC := cc
CFLAGS := -std=c23 -Wall -Wextra -Wpedantic -g -O0
CPPFLAGS := $(shell pkg-config --cflags raylib)
LDLIBS := $(shell pkg-config --libs raylib)
TEST_FLAGS := -UNDEBUG -fsanitize=undefined -fno-sanitize-recover=undefined

all: build/oc8

build/oc8: build/main.o build/chip8.o
	$(CC) $(CFLAGS) $^ $(LDLIBS) -o $@

build/main.o: emulator/main.c emulator/chip8.h
	@mkdir -p $(@D)
	$(CC) $(CPPFLAGS) $(CFLAGS) -c $< -o $@

build/chip8.o: emulator/chip8.c emulator/chip8.h
	@mkdir -p $(@D)
	$(CC) $(CFLAGS) -c $< -o $@

run: build/oc8
	./build/oc8 $(ROM)

build/tests/core: emulator/tests/core.c emulator/chip8.c emulator/chip8.h
	@mkdir -p $(@D)
	$(CC) $(CFLAGS) $(TEST_FLAGS) -Iemulator emulator/tests/core.c emulator/chip8.c -o $@

build/tests/roms: emulator/tests/roms.c emulator/chip8.c emulator/chip8.h
	@mkdir -p $(@D)
	$(CC) $(CFLAGS) $(TEST_FLAGS) -Iemulator emulator/tests/roms.c emulator/chip8.c -o $@

build/tests/frontend: emulator/tests/frontend.c emulator/main.c emulator/chip8.c emulator/chip8.h
	@mkdir -p $(@D)
	$(CC) $(CPPFLAGS) $(CFLAGS) $(TEST_FLAGS) -Iemulator emulator/tests/frontend.c emulator/chip8.c -o $@

test: build/tests/core build/tests/roms build/tests/frontend
	./build/tests/core
	./build/tests/roms
	./build/tests/frontend

clean:
	rm -rf build

.PHONY: all run test clean
