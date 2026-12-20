#include "rom.h"

#include <stdio.h>

bool load_rom(Chip8 *chip, const char *path)
{
    FILE *rom = fopen(path, "rb");
    if (rom == nullptr) {
        perror(path);
        return false;
    }

    bool loaded = false;
    size_t capacity = sizeof chip->memory - CHIP8_PROGRAM_START;
    size_t bytes_read = fread(&chip->memory[CHIP8_PROGRAM_START], 1, capacity, rom);

    // Check whether another byte exists beyond the available space.
    int extra = fgetc(rom);
    if (ferror(rom)) {
        fprintf(stderr, "Failed to read ROM: %s\n", path);
        goto cleanup;
    }

    if (extra != EOF) {
        fprintf(stderr, "ROM is too large: %s\n", path);
        goto cleanup;
    }

    if (bytes_read == 0) {
        fprintf(stderr, "ROM is empty: %s\n", path);
        goto cleanup;
    }

    loaded = true;

cleanup:
    if (fclose(rom) != 0) {
        perror("Failed to close ROM");
        return false;
    }

    if (loaded) {
        printf("Loaded %zu bytes\n", bytes_read);
    }

    return loaded;
}
