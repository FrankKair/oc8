#ifndef CHIP8_H
#define CHIP8_H

#include <stddef.h>
#include <stdint.h>

constexpr int CHIP8_WIDTH = 64;
constexpr int CHIP8_HEIGHT = 32;
constexpr uint16_t CHIP8_PROGRAM_START = 0x200;
constexpr int CHIP8_MEMORY_SIZE = 4096;

typedef enum {
    CHIP8_KEY_WAIT_NONE,
    CHIP8_KEY_WAIT_PRESS,
    CHIP8_KEY_WAIT_RELEASE,
} Chip8KeyWait;

typedef struct {
    uint8_t memory[CHIP8_MEMORY_SIZE];
    uint8_t v[16];
    uint16_t pc; // program counter: address to fetch next instruction
    uint16_t stack[16];
    uint8_t sp; // stack pointer
    uint16_t i; // address used by instructions that access data (ex. drawing)
    uint8_t delay_timer; // Counts down at 60 Hz; readable by the program.
    uint8_t sound_timer; // Counts down at 60 Hz; a nonzero value requests a tone.
    uint8_t display[CHIP8_HEIGHT][CHIP8_WIDTH]; // display's pixels
    bool keys[16]; // keys[k] is true while CHIP-8 key k is held
    Chip8KeyWait key_wait;
    uint8_t wait_key; // Key selected by FX0A, awaiting release.
    bool wait_previous_keys[16]; // Detect new presses after waiting starts.
    bool waiting_for_draw; // DXYN has requested the next 60 Hz display tick.
    bool draw_ready; // That tick arrived; the pending DXYN may finish.
} Chip8;

void chip8_init(Chip8 *chip);
void chip8_tick_timers(Chip8 *chip);
bool chip8_execute(Chip8 *chip, uint16_t instruction);

typedef enum {
    CHIP8_STEP_OK,
    CHIP8_STEP_INVALID_PC,
    CHIP8_STEP_EXECUTION_FAILED,
} Chip8StepResult;

// Fetch and execute at PC. OK also includes instructions waiting for an event.
Chip8StepResult chip8_step(Chip8 *chip);

#endif
