#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "chip8.h"
#include "graphical_frontend.h"
#include "headless.h"
#include "rom.h"

int main(int argc, char *argv[])
{
    bool headless = false;
    const char *rom_path;
    if (argc == 2 && strcmp(argv[1], "--headless") != 0) {
        rom_path = argv[1];
    } else if (argc == 3 && strcmp(argv[1], "--headless") == 0) {
        headless = true;
        rom_path = argv[2];
    } else {
        fprintf(stderr, "Usage: %s [--headless] <ROM>\n", argv[0]);
        return EXIT_FAILURE;
    }

    srand((unsigned)time(nullptr));

    Chip8 chip;
    chip8_init(&chip);
    if (!load_rom(&chip, rom_path)) return EXIT_FAILURE;

    return headless
        ? run_headless(&chip)
        : run_with_graphics(&chip);
}
