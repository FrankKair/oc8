// Headless regression checks for instruction semantics and boundary cases.
#include "chip8.h"
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>



static void test_arithmetic(void)
{
    struct {
        uint16_t instruction;
        uint8_t a, b, result, flag;
    } cases[] = {
        {0x8120, 1, 42, 42, 0xA5},
        {0x8121, 0xA0, 0x0F, 0xAF, 0},
        {0x8122, 0xA5, 0x0F, 0x05, 0},
        {0x8123, 0xA5, 0xFF, 0x5A, 0},
        {0x8124, 10, 20, 30, 0},
        {0x8124, 250, 5, 255, 0},
        {0x8124, 250, 6, 0, 1},
        {0x8124, 255, 255, 254, 1},
        {0x8125, 10, 3, 7, 1},
        {0x8125, 3, 10, 249, 0},
        {0x8125, 10, 10, 0, 1},
        {0x8127, 3, 10, 7, 1},
        {0x8127, 10, 3, 249, 0},
        {0x8127, 10, 10, 0, 1},
        {0x8126, 200, 5, 2, 1},
        {0x8126, 200, 4, 2, 0},
        {0x8126, 200, 0, 0, 0},
        {0x812E, 200, 0x81, 2, 1},
        {0x812E, 200, 0x40, 0x80, 0},
        {0x812E, 200, 0xFF, 0xFE, 1},
    };

    for (size_t n = 0; n < sizeof cases / sizeof cases[0]; n++) {
        Chip8 chip;
        chip8_init(&chip);
        chip.v[1] = cases[n].a;
        chip.v[2] = cases[n].b;
        chip.v[0xF] = 0xA5;
        assert(chip8_execute(&chip, cases[n].instruction));
        assert(chip.pc == 0x202);
        assert(chip.v[1] == cases[n].result);
        assert(chip.v[2] == cases[n].b);
        assert(chip.v[0xF] == cases[n].flag);
    }

    Chip8 chip;
    chip8_init(&chip);
    chip.v[1] = 250;
    chip.v[0xF] = 10;
    assert(chip8_execute(&chip, 0x81F4));
    assert(chip.v[1] == 4 && chip.v[0xF] == 1);

    chip8_init(&chip);
    chip.v[0xF] = 250;
    chip.v[1] = 10;
    assert(chip8_execute(&chip, 0x8F14));
    assert(chip.v[0xF] == 1 && chip.v[1] == 10);

    chip8_init(&chip);
    chip.v[0xF] = 0x81;
    assert(chip8_execute(&chip, 0x8FFE));
    assert(chip.v[0xF] == 1);

    chip8_init(&chip);
    chip.v[1] = 5;
    assert(chip8_execute(&chip, 0x8115));
    assert(chip.v[1] == 0 && chip.v[0xF] == 1);

    chip8_init(&chip);
    chip.v[1] = 7;
    assert(!chip8_execute(&chip, 0x8128));
    assert(chip.pc == 0x200 && chip.v[1] == 7 && chip.v[0xF] == 0);

    puts("25 arithmetic, flag, aliasing, and decoding checks passed");
}


static void test_memory(void)
{
    Chip8 chip;
    chip8_init(&chip);
    assert(chip.memory[0x50] == 0xF0 && chip.memory[0x54] == 0xF0);
    assert(chip.memory[0x9B] == 0xF0 && chip.memory[0x9F] == 0x80);
    for (unsigned digit = 0; digit < 16; digit++) {
        chip8_init(&chip);
        chip.v[2] = (uint8_t)(0xA0 | digit);
        assert(chip8_execute(&chip, 0xF229));
        assert(chip.i == 0x50 + digit * 5 && chip.pc == 0x202);
    }

    chip8_init(&chip);
    chip.i = 0xFFF;
    chip.v[2] = 2;
    chip.v[0xF] = 0xAB;
    assert(chip8_execute(&chip, 0xF21E));
    assert(chip.i == 0x1001 && chip.v[0xF] == 0xAB && chip.pc == 0x202);
    assert(chip8_execute(&chip, 0xFF1E));
    assert(chip.i == 0x10AC && chip.v[0xF] == 0xAB);

    for (unsigned count = 1; count <= 16; count++) {
        for (unsigned edge = 0; edge < 2; edge++) {
            unsigned start = edge ? 4096 - count : 0x300;
            chip8_init(&chip);
            chip.i = (uint16_t)start;
            for (unsigned reg = 0; reg < 16; reg++) {
                chip.v[reg] = (uint8_t)(reg * 11);
            }
            assert(chip8_execute(&chip, (uint16_t)(0xF055 | ((count - 1) << 8))));
            assert(chip.i == start + count && chip.pc == 0x202);
            for (unsigned reg = 0; reg < count; reg++) {
                assert(chip.memory[start + reg] == reg * 11);
            }
            memset(chip.v, 0xCC, sizeof chip.v);
            chip.i = (uint16_t)start;
            assert(chip8_execute(&chip, (uint16_t)(0xF065 | ((count - 1) << 8))));
            assert(chip.i == start + count && chip.pc == 0x204);
            for (unsigned reg = 0; reg < 16; reg++) {
                assert(chip.v[reg] == (reg < count ? reg * 11 : 0xCC));
            }
        }
    }

    for (unsigned number = 0; number <= 255; number++) {
        chip8_init(&chip);
        chip.i = 4093;
        chip.v[2] = (uint8_t)number;
        assert(chip8_execute(&chip, 0xF233));
        unsigned hundreds = chip.memory[4093];
        unsigned tens = chip.memory[4094];
        unsigned units = chip.memory[4095];
        assert(hundreds < 10 && tens < 10 && units < 10);
        assert(hundreds * 100 + tens * 10 + units == number);
        assert(chip.i == 4093 && chip.pc == 0x202 && chip.v[2] == number);
    }

    uint16_t invalid[] = {0xF155, 0xF165, 0xF233, 0xF2FF};
    for (size_t n = 0; n < sizeof invalid / sizeof invalid[0]; n++) {
        chip8_init(&chip);
        chip.i = 4095;
        chip.v[1] = 0xAB;
        Chip8 before;
        memcpy(&before, &chip, sizeof chip);
        assert(!chip8_execute(&chip, invalid[n]));
        assert(memcmp(&before, &chip, sizeof chip) == 0);
    }

    puts("Memory transfers, bounds, all 256 decimal conversions, font lookup, and index arithmetic: passed");
}


static void test_stack(void)
{
    Chip8 chip;
    chip8_init(&chip);

    // Calls save the following instruction; nested returns are LIFO.
    assert(chip8_execute(&chip, 0x2300));
    assert(chip.pc == 0x300 && chip.sp == 1 && chip.stack[0] == 0x202);
    assert(chip8_execute(&chip, 0x2400));
    assert(chip.pc == 0x400 && chip.sp == 2 && chip.stack[1] == 0x302);
    assert(chip8_execute(&chip, 0x00EE));
    assert(chip.pc == 0x302 && chip.sp == 1);
    assert(chip8_execute(&chip, 0x00EE));
    assert(chip.pc == 0x202 && chip.sp == 0);

    // Returning with no saved address fails without changing state.
    assert(!chip8_execute(&chip, 0x00EE));
    assert(chip.pc == 0x202 && chip.sp == 0);

    // Every slot is usable; the seventeenth call fails before writing.
    chip8_init(&chip);
    for (unsigned n = 0; n < 16; n++) {
        assert(chip8_execute(&chip, 0x2200));
        assert(chip.pc == 0x200 && chip.sp == n + 1);
        assert(chip.stack[n] == 0x202);
    }
    assert(!chip8_execute(&chip, 0x2300));
    assert(chip.pc == 0x200 && chip.sp == 16);
    for (unsigned n = 0; n < 16; n++) {
        assert(chip.stack[n] == 0x202);
    }

    // The other 0-family operation still advances normally.
    chip8_init(&chip);
    chip.display[2][3] = 1;
    assert(chip8_execute(&chip, 0x00E0));
    assert(chip.display[2][3] == 0 && chip.pc == 0x202 && chip.sp == 0);
    assert(!chip8_execute(&chip, 0x0000));
    assert(chip.pc == 0x202);

    puts("Stack calls, returns, bounds, and 0-family decoding: passed");
}


static void test_keys(void)
{
    unsigned checks = 0;
    for (unsigned reg = 0; reg < 16; reg++) {
        for (unsigned key = 0; key < 16; key++) {
            for (unsigned held = 0; held < 2; held++) {
                for (unsigned released_test = 0; released_test < 2; released_test++) {
                    Chip8 chip;
                    chip8_init(&chip);
                    chip.v[reg] = (uint8_t)key;
                    for (unsigned k = 0; k < 16; k++) {
                        chip.keys[k] = !held;
                    }
                    chip.keys[key] = held;
                    uint8_t registers[16];
                    bool keys[16];
                    memcpy(registers, chip.v, sizeof registers);
                    memcpy(keys, chip.keys, sizeof keys);
                    uint16_t instruction = (uint16_t)(0xE000 | (reg << 8) |
                        (released_test ? 0xA1 : 0x9E));
                    bool skip = released_test ? !held : held;
                    assert(chip8_execute(&chip, instruction));
                    assert(chip.pc == (skip ? 0x204 : 0x202));
                    assert(memcmp(registers, chip.v, sizeof registers) == 0);
                    assert(memcmp(keys, chip.keys, sizeof keys) == 0);
                    checks++;
                }
            }
        }
    }

    uint16_t instructions[] = {0xE19E, 0xE1A1, 0xE100};
    uint8_t invalid_keys[] = {16, 255};
    for (size_t op = 0; op < 3; op++) {
        for (size_t k = 0; k < 2; k++) {
            Chip8 chip;
            chip8_init(&chip);
            chip.v[1] = invalid_keys[k];
            Chip8 before;
            memcpy(&before, &chip, sizeof chip);
            assert(!chip8_execute(&chip, instructions[op]));
            assert(memcmp(&before, &chip, sizeof chip) == 0);
        }
    }
    Chip8 chip;
    chip8_init(&chip);
    assert(!chip8_execute(&chip, 0xE100));
    assert(chip.pc == 0x200);
    printf("%u key/register/held-state cases and invalid-input checks passed\n", checks);
}


static void test_wait(void)
{
    for (unsigned reg = 0; reg < 16; reg++) {
        for (unsigned key = 0; key < 16; key++) {
            Chip8 chip;
            chip8_init(&chip);
            chip.v[reg] = 0xCC;
            chip.delay_timer = 2;
            uint16_t instruction = (uint16_t)(0xF00A | (reg << 8));
            assert(chip8_execute(&chip, instruction));
            assert(chip.key_wait == CHIP8_KEY_WAIT_PRESS && chip.pc == 0x200);
            assert(chip8_execute(&chip, instruction));
            assert(chip.v[reg] == 0xCC && chip.pc == 0x200);

            chip8_tick_timers(&chip);
            assert(chip.delay_timer == 1);
            chip.keys[key] = true;
            assert(chip8_execute(&chip, instruction));
            assert(chip.key_wait == CHIP8_KEY_WAIT_RELEASE && chip.wait_key == key);
            assert(chip.pc == 0x200 && chip.v[reg] == 0xCC);
            assert(chip8_execute(&chip, instruction));
            assert(chip.pc == 0x200 && chip.v[reg] == 0xCC);
            chip.keys[(key + 1) % 16] = true;
            assert(chip8_execute(&chip, instruction));
            assert(chip.pc == 0x200);
            chip.keys[key] = false;
            assert(chip8_execute(&chip, instruction));
            assert(chip.v[reg] == key && chip.pc == 0x202);
            assert(chip.key_wait == CHIP8_KEY_WAIT_NONE);
        }
    }

    Chip8 chip;
    chip8_init(&chip);
    chip.keys[0xA] = true;
    assert(chip8_execute(&chip, 0xF00A));
    assert(chip8_execute(&chip, 0xF00A));
    assert(chip.key_wait == CHIP8_KEY_WAIT_PRESS);
    chip.keys[0xA] = false;
    assert(chip8_execute(&chip, 0xF00A));
    assert(chip.key_wait == CHIP8_KEY_WAIT_PRESS);
    chip.keys[0xA] = true;
    assert(chip8_execute(&chip, 0xF00A));
    assert(chip.key_wait == CHIP8_KEY_WAIT_RELEASE);
    chip.keys[0xA] = false;
    assert(chip8_execute(&chip, 0xF00A));
    assert(chip.v[0] == 0xA && chip.pc == 0x202);

    // A second FX0A starts a new wait rather than reusing the old key.
    assert(chip8_execute(&chip, 0xF10A));
    assert(chip.pc == 0x202 && chip.key_wait == CHIP8_KEY_WAIT_PRESS);
    chip.keys[9] = true;
    chip.keys[2] = true;
    assert(chip8_execute(&chip, 0xF10A));
    assert(chip.wait_key == 2);
    chip8_init(&chip);
    assert(chip.key_wait == CHIP8_KEY_WAIT_NONE && !chip.keys[2]);

    puts("FX0A: all 256 register/key pairs, press/release, held-on-entry, repeated waits, and reset passed");
}


static void test_timers(void)
{
    for (unsigned reg = 0; reg < 16; reg++) {
        for (unsigned value = 0; value <= 255; value++) {
            Chip8 chip;
            chip8_init(&chip);
            assert(chip.delay_timer == 0 && chip.sound_timer == 0);
            chip.v[reg] = (uint8_t)value;
            assert(chip8_execute(&chip, (uint16_t)(0xF015 | (reg << 8))));
            assert(chip.delay_timer == value && chip.sound_timer == 0);
            assert(chip8_execute(&chip, (uint16_t)(0xF018 | (reg << 8))));
            assert(chip.sound_timer == value && chip.v[reg] == value);
            chip.v[reg] = 0xCC;
            assert(chip8_execute(&chip, (uint16_t)(0xF007 | (reg << 8))));
            assert(chip.v[reg] == value && chip.delay_timer == value);
            assert(chip.pc == 0x206);
            chip8_tick_timers(&chip);
            unsigned expected = value ? value - 1 : 0;
            assert(chip.delay_timer == expected && chip.sound_timer == expected);
            assert(chip.pc == 0x206 && chip.v[reg] == value);
        }
    }
    Chip8 chip;
    chip8_init(&chip);
    chip.delay_timer = 60;
    chip.sound_timer = 2;
    for (unsigned n = 0; n < 60; n++) {
        chip8_tick_timers(&chip);
        assert(chip.delay_timer == 59 - n);
        assert(chip.sound_timer == (n == 0 ? 1 : 0));
    }
    chip8_tick_timers(&chip);
    assert(chip.delay_timer == 0 && chip.sound_timer == 0);
    puts("Timer instructions: all registers and byte values, independent counters, and zero saturation passed");
}


static void test_random(void)
{
    Chip8 chip;
    for (unsigned offset = 0; offset < 256; offset++) {
        chip8_init(&chip);
        chip.v[0] = (uint8_t)offset;
        chip.v[2] = 99;
        chip.i = 0x300;
        assert(chip8_execute(&chip, 0xB200));
        assert(chip.pc == 0x200 + offset);
        assert(chip.v[0] == offset && chip.v[2] == 99 && chip.i == 0x300);
    }

    uint8_t masks[] = {0x00, 0xFF, 0x0F, 0xF0, 0xAA, 0x80};
    for (size_t m = 0; m < sizeof masks; m++) {
        uint8_t expected[64];
        srand(12345);
        for (size_t n = 0; n < sizeof expected; n++) {
            expected[n] = (uint8_t)rand() & masks[m];
        }
        srand(12345);
        chip8_init(&chip);
        chip.v[0xF] = 0xAB;
        for (size_t n = 0; n < sizeof expected; n++) {
            assert(chip8_execute(&chip, (uint16_t)(0xC300 | masks[m])));
            assert(chip.v[3] == expected[n]);
            assert((chip.v[3] & (uint8_t)~masks[m]) == 0);
            assert(chip.v[0xF] == 0xAB);
            assert(chip.pc == 0x200 + (n + 1) * 2);
        }
    }

    puts("All 256 jump offsets and 384 masked-random sequence checks passed");
}

static void test_drawing(void)
{
    Chip8 chip;
    chip8_init(&chip);
    chip.i = 0x300;
    chip.memory[0x300] = 0xF0;
    chip.memory[0x301] = 0x90;
    chip.v[1] = 63;
    chip.v[2] = 31;

    assert(chip8_execute(&chip, 0xD122));
    assert(chip.waiting_for_draw && chip.pc == 0x200);
    assert(chip.display[31][63] == 0);
    assert(chip8_execute(&chip, 0xD122));
    assert(chip.pc == 0x200);
    chip8_tick_timers(&chip);
    assert(chip.draw_ready && !chip.waiting_for_draw);
    assert(chip8_execute(&chip, 0xD122));
    assert(chip.pc == 0x202 && !chip.draw_ready);
    assert(chip.display[31][63] == 1 && chip.v[0xF] == 0);
    for (unsigned y = 0; y < 32; y++) {
        for (unsigned x = 0; x < 64; x++) {
            assert(chip.display[y][x] == (y == 31 && x == 63));
        }
    }
    assert(chip8_execute(&chip, 0xD122));
    assert(chip.pc == 0x202 && chip.waiting_for_draw);
    chip8_tick_timers(&chip);
    assert(chip8_execute(&chip, 0xD122));
    assert(chip.display[31][63] == 0 && chip.v[0xF] == 1);

    chip.i = 4095;
    assert(!chip8_execute(&chip, 0xD122));
    assert(chip.pc == 0x204 && !chip.waiting_for_draw);
    puts("Drawing: display wait, clipping, XOR collision, and memory bounds passed");
}

static void test_step(void)
{
    Chip8 chip;
    chip8_init(&chip);
    const uint8_t program[] = {0x65, 0x2A, 0x75, 0x01, 0x12, 0x00};
    memcpy(chip.memory + 0x200, program, sizeof program);
    assert(chip8_step(&chip) == CHIP8_STEP_OK);
    assert(chip.v[5] == 42 && chip.pc == 0x202);
    assert(chip8_step(&chip) == CHIP8_STEP_OK);
    assert(chip.v[5] == 43 && chip.pc == 0x204);
    assert(chip8_step(&chip) == CHIP8_STEP_OK && chip.pc == 0x200);

    chip.pc = 4094;
    chip.memory[4094] = 0x65;
    chip.memory[4095] = 0x07;
    assert(chip8_step(&chip) == CHIP8_STEP_OK);
    assert(chip.v[5] == 7 && chip.pc == 4096);
    const uint16_t invalid_pcs[] = {4095, 4096, UINT16_MAX};
    for (size_t n = 0; n < sizeof invalid_pcs / sizeof invalid_pcs[0]; n++) {
        chip.pc = invalid_pcs[n];
        assert(chip8_step(&chip) == CHIP8_STEP_INVALID_PC);
        assert(chip.pc == invalid_pcs[n]);
    }

    chip.pc = 0x200;
    chip.memory[0x200] = chip.memory[0x201] = 0xFF;
    assert(chip8_step(&chip) == CHIP8_STEP_EXECUTION_FAILED);
    assert(chip.pc == 0x200);

    chip.memory[0x200] = 0xF5;
    chip.memory[0x201] = 0x0A;
    assert(chip8_step(&chip) == CHIP8_STEP_OK && chip.pc == 0x200);
    assert(chip.key_wait != CHIP8_KEY_WAIT_NONE);
    puts("Step: fetching, instruction sequencing, jumps, memory bounds, errors, and waits passed");
}

int main(void)
{
    test_step();
    test_arithmetic();
    test_memory();
    test_stack();
    test_keys();
    test_wait();
    test_timers();
    test_random();
    test_drawing();
    return 0;
}
