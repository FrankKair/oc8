CC := cc
CFLAGS := -std=c23 -Wall -Wextra -Wpedantic -g -O0
CPPFLAGS := $(shell pkg-config --cflags raylib)
LDLIBS := $(shell pkg-config --libs raylib)

# Keep the existing output location: build/ at the repository root.
BUILD_DIR := ../build
OBJECTS := $(addprefix $(BUILD_DIR)/, main.o chip8.o rom.o graphical_frontend.o headless.o)

all: build

build: $(BUILD_DIR)/c8e

$(BUILD_DIR)/c8e: $(OBJECTS)
	$(CC) $(CFLAGS) $^ $(LDLIBS) -o $@

$(BUILD_DIR)/main.o: rom.h graphical_frontend.h headless.h
$(BUILD_DIR)/rom.o: rom.h
$(BUILD_DIR)/headless.o: headless.h
$(BUILD_DIR)/graphical_frontend.o: graphical_frontend.h

$(BUILD_DIR)/%.o: %.c chip8.h
	@mkdir -p $(@D)
	$(CC) $(CPPFLAGS) $(CFLAGS) -c $< -o $@

run: build
	@test -n "$(ROM)" || { echo "Usage: make run ROM=path/to/game.ch8" >&2; exit 2; }
	$(BUILD_DIR)/c8e "$(ROM)"

$(BUILD_DIR)/tests/core: tests/core.c chip8.c chip8.h
	@mkdir -p $(@D)
	$(CC) $(CFLAGS) -UNDEBUG -I. tests/core.c chip8.c -o $@

test: $(BUILD_DIR)/tests/core
	$(BUILD_DIR)/tests/core

clean:
	rm -rf $(BUILD_DIR)

.PHONY: all build run test clean
