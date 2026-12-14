#include "chip8.h"

#include <stdlib.h>
#include <string.h>

constexpr unsigned FONT_START = 0x50;
constexpr unsigned FONT_HEIGHT = 5;

// Sixteen hexadecimal glyphs, with one sprite byte per row.
static const uint8_t font[] = {
    0xF0, 0x90, 0x90, 0x90, 0xF0, // 0
    0x20, 0x60, 0x20, 0x20, 0x70, // 1
    0xF0, 0x10, 0xF0, 0x80, 0xF0, // 2
    0xF0, 0x10, 0xF0, 0x10, 0xF0, // 3
    0x90, 0x90, 0xF0, 0x10, 0x10, // 4
    0xF0, 0x80, 0xF0, 0x10, 0xF0, // 5
    0xF0, 0x80, 0xF0, 0x90, 0xF0, // 6
    0xF0, 0x10, 0x20, 0x40, 0x40, // 7
    0xF0, 0x90, 0xF0, 0x90, 0xF0, // 8
    0xF0, 0x90, 0xF0, 0x10, 0xF0, // 9
    0xF0, 0x90, 0xF0, 0x90, 0x90, // A
    0xE0, 0x90, 0xE0, 0x90, 0xE0, // B
    0xF0, 0x80, 0x80, 0x80, 0xF0, // C
    0xE0, 0x90, 0x90, 0x90, 0xE0, // D
    0xF0, 0x80, 0xF0, 0x80, 0xF0, // E
    0xF0, 0x80, 0xF0, 0x80, 0x80, // F
};

void chip8_init(Chip8 *chip)
{
    *chip = (Chip8){
        .pc = CHIP8_PROGRAM_START,
    };

    // Keep the font below 0x200, where loading a ROM cannot overwrite it.
    memcpy(&chip->memory[FONT_START], font, sizeof font);
}

Chip8StepResult chip8_step(Chip8 *chip)
{
    if ((size_t)chip->pc + 1 >= sizeof chip->memory) {
        return CHIP8_STEP_INVALID_PC;
    }

    uint16_t instruction = (chip->memory[chip->pc] << 8)
                         | chip->memory[chip->pc + 1];
    if (!chip8_execute(chip, instruction)) {
        return CHIP8_STEP_EXECUTION_FAILED;
    }

    return CHIP8_STEP_OK;
}

// Advance one 60 Hz timer tick. The frontend decides when a tick is due.
void chip8_tick_timers(Chip8 *chip)
{
    // The original interpreter waited for vertical blank before drawing.
    chip->draw_ready = chip->waiting_for_draw;
    chip->waiting_for_draw = false;

    // Stop at zero: decrementing an unsigned zero would wrap to 255.
    if (chip->delay_timer > 0) {
        chip->delay_timer -= 1;
    }

    if (chip->sound_timer > 0) {
        chip->sound_timer -= 1;
    }
}

/*
 * Test column 0..7 of a sprite row, starting at the highest bit.
 *
 * row:   10010000
 * col 3: 00010000
 * AND:   00010000 -> pixel is on
 */
static bool sprite_pixel_is_set(uint8_t row, unsigned col)
{
    return (row & (0x80u >> col)) != 0;
}

static bool draw_sprite(Chip8 *chip, unsigned x, unsigned y, unsigned height)
{
    if ((size_t)chip->i + height > sizeof chip->memory) {
        return false;
    }

    x %= CHIP8_WIDTH;
    y %= CHIP8_HEIGHT;
    chip->v[0xF] = 0;

    for (unsigned row = 0; row < height; row++) {
        if (y + row >= CHIP8_HEIGHT) {
            break;
        }

        uint8_t sprite = chip->memory[chip->i + row];

        for (unsigned col = 0; col < 8; col++) {
            if (x + col >= CHIP8_WIDTH) {
                break;
            }

            if (!sprite_pixel_is_set(sprite, col)) {
                continue;
            }

            uint8_t *pixel = &chip->display[y + row][x + col];

            if (*pixel == 1) {
                chip->v[0xF] = 1;
            }

            *pixel ^= 1;
        }
    }

    return true;
}

// Return true only when a fresh key press and its release have completed.
// Each call checks current input once; it never blocks the frontend.
static bool wait_for_key(Chip8 *chip, uint8_t destination)
{
    switch (chip->key_wait) {
    case CHIP8_KEY_WAIT_NONE:
        // Keys already held on entry must be released and pressed again.
        memcpy(chip->wait_previous_keys, chip->keys, sizeof chip->keys);
        chip->key_wait = CHIP8_KEY_WAIT_PRESS;
        return false;

    case CHIP8_KEY_WAIT_PRESS:
        for (unsigned key = 0; key < 16; key++) {
            if (chip->keys[key] && !chip->wait_previous_keys[key]) {
                chip->wait_key = (uint8_t)key;
                chip->key_wait = CHIP8_KEY_WAIT_RELEASE;
                break;
            }
        }
        memcpy(chip->wait_previous_keys, chip->keys, sizeof chip->keys);
        return false;

    case CHIP8_KEY_WAIT_RELEASE:
        if (chip->keys[chip->wait_key]) {
            return false;
        }

        chip->v[destination] = chip->wait_key;
        chip->key_wait = CHIP8_KEY_WAIT_NONE;
        return true;
    }

    return false;
}

bool chip8_execute(Chip8 *chip, uint16_t instruction)
{
    uint8_t x = (instruction >> 8) & 0xF;
    uint8_t y = (instruction >> 4) & 0xF;
    uint8_t n = instruction & 0xF;
    uint8_t nn = instruction & 0xFF;
    uint16_t nnn = instruction & 0xFFF;

    switch (instruction >> 12) {
    case 0x0:
        switch (instruction) {
        case 0x00E0: // Clear the display.
            memset(chip->display, 0, sizeof chip->display);
            break;

        case 0x00EE: // Return to the address saved by the most recent call.
            if (chip->sp == 0) {
                return false;
            }
            chip->sp -= 1;
            chip->pc = chip->stack[chip->sp];
            return true;

        default:
            return false;
        }
        break;

    case 0x1: // 1NNN: jump to address NNN
        chip->pc = nnn;
        return true;

    case 0x2: // 2NNN: save the return address and call subroutine at NNN
        if (chip->sp >= sizeof chip->stack / sizeof chip->stack[0]) {
            return false;
        }
        chip->stack[chip->sp] = chip->pc + 2;
        chip->sp += 1;
        chip->pc = nnn;
        return true;

    case 0x3: // 3XNN: skip the next instruction if VX equals NN
        if (chip->v[x] == nn) {
            chip->pc += 2;
        }
        break;

    case 0x4: // 4XNN: skip the next instruction if VX is not equal to NN
        if (chip->v[x] != nn) {
            chip->pc += 2;
        }
        break;

    case 0x5: // 5XY0: skip the next instruction if VX equals VY
        if (n != 0) {
            return false;
        }
        if (chip->v[x] == chip->v[y]) {
            chip->pc += 2;
        }
        break;

    case 0x6: // 6XNN: set VX to NN
        chip->v[x] = nn;
        break;

    case 0x7: // 7XNN: add NN to VX, wrapping to eight bits
        chip->v[x] = (uint8_t)(chip->v[x] + nn);
        break;

    case 0x8: {
        // Capture operands before writing either VX or VF.
        uint8_t vx = chip->v[x];
        uint8_t vy = chip->v[y];

        switch (n) {
        case 0x0: // 8XY0: copy VY into VX
            chip->v[x] = vy;
            break;

        // Original CHIP-8 clears VF for these logical operations.
        case 0x1: // 8XY1: bitwise OR
            chip->v[x] = vx | vy;
            chip->v[0xF] = 0;
            break;

        case 0x2: // 8XY2: bitwise AND
            chip->v[x] = vx & vy;
            chip->v[0xF] = 0;
            break;

        case 0x3: // 8XY3: bitwise XOR
            chip->v[x] = vx ^ vy;
            chip->v[0xF] = 0;
            break;

        case 0x4: { // 8XY4: add, reporting carry
            unsigned sum = (unsigned)vx + vy;

            chip->v[x] = (uint8_t)sum;
            chip->v[0xF] = sum > 0xFF;
            break;
        }

        case 0x5: // 8XY5: VX - VY, reporting no borrow
            chip->v[x] = (uint8_t)(vx - vy);
            chip->v[0xF] = vx >= vy;
            break;

        // Original CHIP-8 shifts VY and stores the result in VX.
        case 0x6: // 8XY6: shift VY right into VX
            chip->v[x] = (uint8_t)(vy >> 1);
            chip->v[0xF] = vy & 0x01;
            break;

        case 0x7: // 8XY7: VY - VX, reporting no borrow
            chip->v[x] = (uint8_t)(vy - vx);
            chip->v[0xF] = vy >= vx;
            break;

        case 0xE: // 8XYE: shift VY left into VX
            chip->v[x] = (uint8_t)(vy << 1);
            chip->v[0xF] = (vy >> 7) & 0x01;
            break;

        default:
            return false;
        }

        break;
    }

    case 0x9: // 9XY0: skip the next instruction if VX differs from VY
        if (n != 0) {
            return false;
        }
        if (chip->v[x] != chip->v[y]) {
            chip->pc += 2;
        }
        break;

    case 0xA: // ANNN: set I to address NNN
        chip->i = nnn;
        break;

    case 0xB: // BNNN: jump to address NNN + V0 (original CHIP-8)
        chip->pc = (uint16_t)(nnn + chip->v[0]);
        return true;

    case 0xC: // CXNN: AND a random byte with NN and store the result in VX
        chip->v[x] = (uint8_t)rand() & nn;
        break;

    case 0xD: { // DXYN: XOR N sprite rows at (VX, VY), reading from I
        uint8_t height = n;

        if ((size_t)chip->i + height > sizeof chip->memory) {
            return false;
        }

        if (!chip->draw_ready) {
            chip->waiting_for_draw = true;
            return true; // Pending: keep PC at this draw instruction.
        }
        chip->draw_ready = false;

        if (!draw_sprite(chip, chip->v[x], chip->v[y], height)) {
            return false;
        }
        break;
    }

    case 0xE: {
        // VX contains the key number; X itself is only a register index.
        uint8_t key = chip->v[x];

        if (key >= 16) {
            return false;
        }

        switch (nn) {
        case 0x9E: // EX9E: skip the next instruction if key VX is held
            if (chip->keys[key]) {
                chip->pc += 2;
            }
            break;

        case 0xA1: // EXA1: skip the next instruction if key VX is not held
            if (!chip->keys[key]) {
                chip->pc += 2;
            }
            break;

        default:
            return false;
        }

        break;
    }

    case 0xF: {
        switch (nn) {
        case 0x07: // FX07: copy the current delay timer into VX
            chip->v[x] = chip->delay_timer;
            break;

        case 0x0A: // FX0A: wait for a key, then store its number in VX
            if (!wait_for_key(chip, x)) {
                // Valid instruction, still pending: leave PC at this FX0A.
                return true;
            }
            break;

        case 0x15: // FX15: set the delay timer to VX
            chip->delay_timer = chip->v[x];
            break;

        case 0x18: // FX18: set the sound timer to VX
            chip->sound_timer = chip->v[x];
            break;

        case 0x1E: // FX1E: add VX to I, leaving VF unchanged
            chip->i = (uint16_t)(chip->i + chip->v[x]);
            break;

        case 0x55: { // FX55: store V0 through VX at memory starting at I
            size_t count = (size_t)x + 1;

            if ((size_t)chip->i + count > sizeof chip->memory) {
                return false;
            }

            for (unsigned reg = 0; reg <= x; reg++) {
                chip->memory[chip->i + reg] = chip->v[reg];
            }

            // Original CHIP-8 advances I past the transferred bytes.
            chip->i = (uint16_t)(chip->i + count);
            break;
        }

        case 0x65: { // FX65: load V0 through VX from memory starting at I
            size_t count = (size_t)x + 1;

            if ((size_t)chip->i + count > sizeof chip->memory) {
                return false;
            }

            for (unsigned reg = 0; reg <= x; reg++) {
                chip->v[reg] = chip->memory[chip->i + reg];
            }

            chip->i = (uint16_t)(chip->i + count);
            break;
        }

        case 0x33: { // FX33: store VX's hundreds, tens, and units at I..I+2
            if ((size_t)chip->i + 3 > sizeof chip->memory) {
                return false;
            }

            uint8_t number = chip->v[x];
            chip->memory[chip->i] = number / 100;
            chip->memory[chip->i + 1] = (number / 10) % 10;
            chip->memory[chip->i + 2] = number % 10;
            break;
        }

        case 0x29: // FX29: point I at the font sprite for VX's lowest hex digit
            chip->i = (uint16_t)(FONT_START + (chip->v[x] & 0x0F) * FONT_HEIGHT);
            break;

        default:
            return false;
        }

        break;
    }

    default:
        return false;
    }

    chip->pc += 2;
    return true;
}
