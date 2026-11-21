#include "headless.h"

#include <stdio.h>
#include <stdlib.h>

int run_headless(Chip8 *chip)
{
    Chip8StepResult result = chip8_step(chip);
    if (result != CHIP8_STEP_OK) {
        fprintf(stderr, "%s at PC 0x%03X\n",
                result == CHIP8_STEP_INVALID_PC
                    ? "Program counter outside memory"
                    : "Instruction execution failed",
                (unsigned)chip->pc);
        return EXIT_FAILURE;
    }

    for (size_t i = 0; i < 16; ++i) {
        printf("V[%zu] = %u\n", i, (unsigned)chip->v[i]);
    }
    return EXIT_SUCCESS;
}
