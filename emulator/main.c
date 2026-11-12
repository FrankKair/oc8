#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#include <raylib.h>

#include "chip8.h"

static bool load_rom(Chip8 *chip, const char *path)
{
    FILE *rom = fopen(path, "rb");
    if (rom == nullptr) {
        perror(path);
        return false;
    }
    bool loaded = false;
    size_t capacity = sizeof chip->memory - 0x200;
    size_t bytes_read = fread(&chip->memory[0x200], 1, capacity, rom);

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

// Render the virtual display using raylib; the CHIP-8 state is read-only.
static void draw_display(const Chip8 *chip, int scale)
{
    BeginDrawing();
    ClearBackground(BLACK);

    for (int y = 0; y < CHIP8_HEIGHT; y++) {
        for (int x = 0; x < CHIP8_WIDTH; x++) {
            if (chip->display[y][x] != 0) {
                DrawRectangle(
                    x * scale,
                    y * scale,
                    scale,
                    scale,
                    WHITE
                );
            }
        }
    }

    EndDrawing();
}

int main(int argc, char *argv[])
{
    if (argc != 2) {
        fprintf(stderr, "Usage: %s <ROM>\n", argv[0]);
        return EXIT_FAILURE;
    }

    // Seed the pseudo-random sequence once, rather than for each instruction.
    srand((unsigned)time(nullptr));

    Chip8 chip;
    chip8_init(&chip);
    if (!load_rom(&chip, argv[1])) {
        return EXIT_FAILURE;
    }

    // keymaps

    static const int keymap[16] = {
        [0x0] = KEY_X,
        [0x1] = KEY_ONE,
        [0x2] = KEY_TWO,
        [0x3] = KEY_THREE,
        [0x4] = KEY_Q,
        [0x5] = KEY_W,
        [0x6] = KEY_E,
        [0x7] = KEY_A,
        [0x8] = KEY_S,
        [0x9] = KEY_D,
        [0xA] = KEY_Z,
        [0xB] = KEY_C,
        [0xC] = KEY_FOUR,
        [0xD] = KEY_R,
        [0xE] = KEY_F,
        [0xF] = KEY_V,
    };

    constexpr int scale = 12;
    InitWindow(
        CHIP8_WIDTH * scale,
        CHIP8_HEIGHT * scale,
        "CHIP-8"
    );
    SetTargetFPS(60);

    int status = EXIT_FAILURE;

    // CPU slots and 60 Hz display/timer ticks advance in chronological order.
    constexpr double cpu_interval = 1.0 / 1200.0;
    constexpr double timer_interval = 1.0 / 60.0;
    double previous_time = GetTime();
    double emulation_time = 0.0;
    double next_cpu_time = cpu_interval;
    double next_timer_time = timer_interval;

    while (!WindowShouldClose()) {
        double current_time = GetTime();
        double elapsed = current_time - previous_time;
        previous_time = current_time;

        // Treat a long suspend/debugger stop as a pause, with bounded catch-up.
        if (elapsed > 0.25) {
            elapsed = 0.25;
        }
        emulation_time += elapsed;

        // Translate host keyboard state once per frame, before CPU execution.
        for (unsigned key = 0; key < 16; key++) {
            chip.keys[key] = IsKeyDown(keymap[key]);
        }

        while (next_cpu_time <= emulation_time || next_timer_time <= emulation_time) {
            if (next_timer_time <= next_cpu_time) {
                chip8_tick_timers(&chip);
                next_timer_time += timer_interval;
                continue;
            }

            // A blocked CPU loses these slots; it doesn't bank a burst for later.
            next_cpu_time += cpu_interval;
            if (chip.waiting_for_draw) {
                continue;
            }

            Chip8StepResult result = chip8_step(&chip);
            if (result != CHIP8_STEP_OK) {
                fprintf(stderr, "%s at PC 0x%03X\n",
                        result == CHIP8_STEP_INVALID_PC
                            ? "Program counter outside memory"
                            : "Instruction execution failed",
                        (unsigned)chip.pc);
                goto cleanup;
            }
        }

        draw_display(&chip, scale);
    }

    status = EXIT_SUCCESS;

cleanup:
    CloseWindow();
    return status;
}
