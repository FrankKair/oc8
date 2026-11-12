#include "chip8.h"

#include <assert.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void load_rom(Chip8 *chip, const char *path, unsigned mode)
{
    chip8_init(chip);
    FILE *rom = fopen(path, "rb");
    assert(rom != nullptr);
    size_t count = fread(&chip->memory[0x200], 1, sizeof chip->memory - 0x200, rom);
    assert(count > 0 && !ferror(rom));
    assert(fgetc(rom) == EOF && !ferror(rom));
    assert(fclose(rom) == 0);
    chip->memory[0x1FF] = (uint8_t)mode;
}

static void frame(Chip8 *chip)
{
    chip8_tick_timers(chip);
    for (unsigned step = 0; step < 20; step++) {
        if (chip->waiting_for_draw) {
            break;
        }
        assert((size_t)chip->pc + 1 < sizeof chip->memory);
        uint16_t instruction = (chip->memory[chip->pc] << 8) | chip->memory[chip->pc + 1];
        if (!chip8_execute(chip, instruction)) {
            fprintf(stderr, "Instruction %04X failed at PC %03X\n",
                    (unsigned)instruction, (unsigned)chip->pc);
            abort();
        }
        if (chip->key_wait != CHIP8_KEY_WAIT_NONE) {
            break;
        }
    }
}

static void frames(Chip8 *chip, unsigned count)
{
    for (unsigned n = 0; n < count; n++) {
        frame(chip);
    }
}

// Pin the complete screens whose checkmarks were inspected against the ROM
// sources. This also catches rendering regressions, not just execution errors.
static uint64_t screen_hash(const Chip8 *chip)
{
    uint64_t hash = UINT64_C(14695981039346656037);
    for (unsigned y = 0; y < 32; y++) {
        for (unsigned x = 0; x < 64; x++) {
            hash = (hash ^ chip->display[y][x]) * UINT64_C(1099511628211);
        }
    }
    return hash;
}

static void test_result_screens(void)
{
    const struct {
        const char *path;
        unsigned mode;
        uint64_t expected;
    } cases[] = {
        {"roms/timendus/3-corax+.ch8", 0, UINT64_C(0xa7a4ccca556b8296)},
        {"roms/timendus/4-flags.ch8", 0, UINT64_C(0xda67654c2066970e)},
        {"roms/timendus/5-quirks.ch8", 1, UINT64_C(0x4e839968c92e4dc9)},
    };
    for (size_t n = 0; n < sizeof cases / sizeof cases[0]; n++) {
        Chip8 chip;
        load_rom(&chip, cases[n].path, cases[n].mode);
        frames(&chip, 1200);
        uint64_t actual = screen_hash(&chip);
        printf("%s: screen %016" PRIx64 "\n", cases[n].path, actual);
        assert(actual == cases[n].expected);
    }
}

static void test_keypad(void)
{
    const unsigned coordinates[16][2] = {
        {24, 23}, {16, 2}, {24, 2}, {32, 2},
        {16, 9}, {24, 9}, {32, 9}, {16, 16},
        {24, 16}, {32, 16}, {16, 23}, {32, 23},
        {40, 2}, {40, 9}, {40, 16}, {40, 23},
    };
    Chip8 chip;
    for (unsigned mode = 1; mode <= 2; mode++) {
        load_rom(&chip, "roms/timendus/6-keypad.ch8", mode);
        frames(&chip, 600);
        uint8_t baseline[32][64];
        memcpy(baseline, chip.display, sizeof baseline);
        for (unsigned key = 0; key < 16; key++) {
            chip.keys[key] = true;
            frames(&chip, 300);
            for (unsigned y = 0; y < 32; y++) {
                for (unsigned x = 0; x < 64; x++) {
                    unsigned left = coordinates[key][0];
                    unsigned top = coordinates[key][1];
                    bool cursor = x >= left && x < left + 7 && y >= top && y < top + 6;
                    assert(chip.display[y][x] == (baseline[y][x] ^ cursor));
                }
            }
            chip.keys[key] = false;
            frames(&chip, 300);
            assert(memcmp(baseline, chip.display, sizeof baseline) == 0);
        }
    }

    load_rom(&chip, "roms/timendus/6-keypad.ch8", 3);
    for (unsigned n = 0; n < 1000 && chip.key_wait != CHIP8_KEY_WAIT_PRESS; n++) {
        frame(&chip);
    }
    assert(chip.key_wait == CHIP8_KEY_WAIT_PRESS);
    uint16_t first_wait = chip.pc;
    frames(&chip, 10);
    assert(chip.pc == first_wait && chip.delay_timer == 0);
    chip.keys[0xA] = true;
    frame(&chip);
    assert(chip.key_wait == CHIP8_KEY_WAIT_RELEASE);
    frames(&chip, 5);
    assert(chip.pc == first_wait);
    chip.keys[0xA] = false;
    frame(&chip);
    for (unsigned n = 0; n < 1000 && chip.key_wait != CHIP8_KEY_WAIT_PRESS; n++) {
        frame(&chip);
    }
    assert(chip.key_wait == CHIP8_KEY_WAIT_PRESS && chip.pc != first_wait);
    puts("Keypad ROM: all held/released indicators and FX0A with running timers passed");
}

static void test_beep(void)
{
    Chip8 chip;
    load_rom(&chip, "roms/timendus/7-beep.ch8", 0);
    const unsigned expected[] = {10, 10, 10, 30, 30, 30, 10, 10, 10};
    unsigned notes = 0;
    for (unsigned tick = 0; tick < 1000 && notes < 9; tick++) {
        chip8_tick_timers(&chip);
        for (unsigned step = 0; step < 20; step++) {
            if (chip.waiting_for_draw) {
                break;
            }
            assert((size_t)chip.pc + 1 < sizeof chip.memory);
            uint16_t instruction = (chip.memory[chip.pc] << 8) | chip.memory[chip.pc + 1];
            if ((instruction & 0xF0FF) == 0xF018 && notes < 9) {
                assert(chip.v[(instruction >> 8) & 0xF] == expected[notes++]);
            }
            assert(chip8_execute(&chip, instruction));
        }
    }
    assert(notes == 9);
    chip.keys[0xB] = true;
    frames(&chip, 30);
    assert(chip.sound_timer > 0);
    chip.keys[0xB] = false;
    frames(&chip, 30);
    assert(chip.sound_timer == 0);
    puts("Beep ROM: SOS durations and manual control passed");
}

static void test_games(void)
{
    const char *paths[] = {
        "roms/games/br8kout.ch8",
        "roms/games/mini-lights-out.ch8",
        "roms/games/flightrunner.ch8",
    };
    for (size_t n = 0; n < sizeof paths / sizeof paths[0]; n++) {
        Chip8 chip;
        load_rom(&chip, paths[n], 0);
        srand(12345);
        for (unsigned tick = 0; tick < 3600; tick++) {
            // Exercise mapped game controls and both press/release transitions.
            for (unsigned key = 0; key < 16; key++) {
                chip.keys[key] = key == (tick / 30) % 16 && tick % 30 < 10;
            }
            frame(&chip);
        }
        unsigned lit = 0;
        for (unsigned y = 0; y < 32; y++) {
            for (unsigned x = 0; x < 64; x++) {
                lit += chip.display[y][x] != 0;
            }
        }
        assert(lit > 0);
        printf("Game smoke test: %s ran for 60 simulated seconds\n", paths[n]);
    }
}

int main(void)
{
    test_result_screens();
    test_keypad();
    test_beep();
    test_games();
    return 0;
}
