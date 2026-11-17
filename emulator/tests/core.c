#include "chip8.h"

#include <assert.h>
#include <stdio.h>

int main(void)
{
    Chip8 chip;
    chip8_init(&chip);
    assert(chip.pc == 0x200);

    // 6XNN: load a byte into a register. Ordinary instructions advance PC by two.
    assert(chip8_execute(&chip, 0x652A));
    assert(chip.v[5] == 42);
    assert(chip.pc == 0x202);

    // 7XNN: add an immediate value.
    assert(chip8_execute(&chip, 0x7501));
    assert(chip.v[5] == 43);

    // 8XY4: eight-bit addition wraps, with carry reported in VF.
    chip.v[1] = 250;
    chip.v[2] = 6;
    assert(chip8_execute(&chip, 0x8124));
    assert(chip.v[1] == 0);
    assert(chip.v[0xF] == 1);

    // 1NNN: jump directly to an address.
    assert(chip8_execute(&chip, 0x1300));
    assert(chip.pc == 0x300);

    // 2NNN / 00EE: save the next address, call, then return.
    assert(chip8_execute(&chip, 0x2400));
    assert(chip.pc == 0x400);
    assert(chip.sp == 1);
    assert(chip.stack[0] == 0x302);
    assert(chip8_execute(&chip, 0x00EE));
    assert(chip.pc == 0x302);
    assert(chip.sp == 0);

    // Timers count down and stay at zero.
    chip.delay_timer = 1;
    chip.sound_timer = 1;
    chip8_tick_timers(&chip);
    assert(chip.delay_timer == 0 && chip.sound_timer == 0);
    chip8_tick_timers(&chip);
    assert(chip.delay_timer == 0 && chip.sound_timer == 0);

    // step fetches its instruction from memory; it rejects incomplete fetches.
    chip.pc = 0x200;
    chip.memory[0x200] = 0x65;
    chip.memory[0x201] = 0x07;
    assert(chip8_step(&chip) == CHIP8_STEP_OK);
    assert(chip.v[5] == 7 && chip.pc == 0x202);
    chip.pc = 4095;
    assert(chip8_step(&chip) == CHIP8_STEP_INVALID_PC);

    puts("C assertions passed");
    return 0;
}
