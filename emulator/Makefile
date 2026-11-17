CC := cc
CFLAGS := -std=c23 -Wall -Wextra -Wpedantic -g -O0
CPPFLAGS := $(shell pkg-config --cflags raylib)
LDLIBS := $(shell pkg-config --libs raylib)

# Keep the existing output location: build/ at the repository root.
BUILD_DIR := ../build

all: build

build: $(BUILD_DIR)/oc8

$(BUILD_DIR)/oc8: $(BUILD_DIR)/main.o $(BUILD_DIR)/chip8.o
	$(CC) $(CFLAGS) $^ $(LDLIBS) -o $@

$(BUILD_DIR)/main.o: main.c chip8.h
	@mkdir -p $(@D)
	$(CC) $(CPPFLAGS) $(CFLAGS) -c $< -o $@

$(BUILD_DIR)/chip8.o: chip8.c chip8.h
	@mkdir -p $(@D)
	$(CC) $(CFLAGS) -c $< -o $@

run: build
	@test -n "$(ROM)" || { echo "Usage: make run ROM=path/to/game.ch8" >&2; exit 2; }
	$(BUILD_DIR)/oc8 "$(ROM)"

$(BUILD_DIR)/tests/core: tests/core.c chip8.c chip8.h
	@mkdir -p $(@D)
	$(CC) $(CFLAGS) -UNDEBUG -I. tests/core.c chip8.c -o $@

test: $(BUILD_DIR)/tests/core
	$(BUILD_DIR)/tests/core

clean:
	rm -rf $(BUILD_DIR)

.PHONY: all build run test clean
