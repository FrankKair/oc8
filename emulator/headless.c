#include "headless.h"

#include <stdio.h>
#include <stdlib.h>

int run_headless(Chip8 *chip)
{
    while (true) {
        // Wait for permission to execute the next instruction.
        char command[32];
        printf("Enter/s: step, q: quit > ");
        fflush(stdout);
        if (fgets(command, sizeof command, stdin) == nullptr ||
            command[0] == 'q') {
            break;
        }

        if (command[0] != '\n' && command[0] != 's') {
            printf("Use Enter or s to step, or q to quit.\n");
            continue;
        }

        // Remember the old PC so the trace can show what the step changed.
        uint16_t previous_pc = chip->pc;
        Chip8StepResult result = chip8_step(chip);
        if (result != CHIP8_STEP_OK) {
            fprintf(stderr, "%s at PC 0x%03X\n",
                    result == CHIP8_STEP_INVALID_PC
                        ? "Program counter outside memory"
                        : "Instruction execution failed",
                    (unsigned)chip->pc);
            return EXIT_FAILURE;
        }

        printf("PC 0x%03X -> 0x%03X | V0 = %u\n",
               (unsigned)previous_pc,
               (unsigned)chip->pc,
               (unsigned)chip->v[0]);
    }

    printf("Final PC: 0x%03X\n", (unsigned)chip->pc);
    for (size_t i = 0; i < 16; ++i) {
        printf("V[%zu] = %u\n", i, (unsigned)chip->v[i]);
    }
    return EXIT_SUCCESS;
}
