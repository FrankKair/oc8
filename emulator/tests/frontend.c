// Run the actual main loop with a deterministic clock and a fake raylib backend.
// No window, sleeps, or extra testing dependencies are needed.
#include "chip8.h"

#include <assert.h>
#include <stdio.h>
#include <string.h>
#include <raylib.h>

static Chip8StepResult observed_step(Chip8 *chip);
static void observed_tick(Chip8 *chip);

#define main emulator_main
#define chip8_step observed_step
#define chip8_tick_timers observed_tick
#include "../main.c"
#undef main
#undef chip8_step
#undef chip8_tick_timers

static unsigned frames_drawn, frame_limit, render_fps;
static unsigned instructions, ticks, draws, windows_closed;
static bool first_clock;
static unsigned input_script;
static Chip8 *active_chip;
static Chip8 result;

static Chip8StepResult observed_step(Chip8 *chip)
{
    active_chip = chip;
    instructions++;
    uint16_t old_pc = chip->pc;
    Chip8StepResult result = chip8_step(chip);
    if (old_pc < sizeof chip->memory &&
        (chip->memory[old_pc] >> 4) == 0xD && chip->pc != old_pc) {
        draws++;
    }
    return result;
}

static void observed_tick(Chip8 *chip)
{
    ticks++;
    chip8_tick_timers(chip);
}

void InitWindow(int width, int height, const char *title)
{
    assert(width == 768 && height == 384);
    (void)title;
}
void SetTargetFPS(int fps) { assert(fps == 60); }
bool WindowShouldClose(void) { return frames_drawn == frame_limit; }
double GetTime(void)
{
    if (first_clock) {
        first_clock = false;
        return 0.0;
    }
    return (frames_drawn + 1) / (double)render_fps;
}
bool IsKeyDown(int key)
{
    double now = (frames_drawn + 1) / (double)render_fps;
    if (input_script == 1) {
        return key == KEY_Z && now >= 0.4 && now < 0.6;
    }
    if (input_script == 2) {
        // Let the menu finish drawing before selecting the original platform.
        return key == KEY_ONE && now >= 2.0 && now < 2.2;
    }
    if (input_script == 3) {
        return (key == KEY_A && now >= 2.0 && now < 3.0) ||
               (key == KEY_D && now >= 4.0 && now < 5.0);
    }
    return false;
}
void BeginDrawing(void) {}
void ClearBackground(Color color) { (void)color; }
void DrawRectangle(int x, int y, int width, int height, Color color)
{
    assert(x >= 0 && x < 768 && y >= 0 && y < 384);
    assert(width == 12 && height == 12);
    (void)color;
}
void EndDrawing(void)
{
    frames_drawn++;
}
void CloseWindow(void)
{
    windows_closed++;
    if (active_chip) {
        memcpy(&result, active_chip, sizeof result);
    }
}

static void run(const char *path, unsigned fps, unsigned seconds, unsigned script)
{
    frames_drawn = instructions = ticks = draws = windows_closed = 0;
    frame_limit = fps * seconds;
    render_fps = fps;
    first_clock = true;
    active_chip = nullptr;
    input_script = script;
    char *args[] = {"oc8", (char *)path, nullptr};
    assert(emulator_main(2, args) == 0);
    assert(frames_drawn == frame_limit);
    assert(windows_closed == 1);
}

static void program(const uint8_t *bytes, size_t size)
{
    FILE *rom = fopen("build/tests/frontend.ch8", "wb");
    assert(rom);
    assert(fwrite(bytes, 1, size, rom) == size);
    assert(fclose(rom) == 0);
}

static uint64_t screen_hash(void)
{
    uint64_t hash = UINT64_C(14695981039346656037);
    for (unsigned y = 0; y < 32; y++) {
        for (unsigned x = 0; x < 64; x++) {
            hash = (hash ^ result.display[y][x]) * UINT64_C(1099511628211);
        }
    }
    return hash;
}

int main(void)
{
    Chip8 chip;
    chip8_init(&chip);
    uint8_t rom_bytes[3585] = {0x12, 0x00};
    program(rom_bytes, 0);
    assert(!load_rom(&chip, "build/tests/frontend.ch8"));
    program(rom_bytes, 3584);
    assert(load_rom(&chip, "build/tests/frontend.ch8"));
    assert(memcmp(chip.memory + 0x200, rom_bytes, 3584) == 0);
    program(rom_bytes, sizeof rom_bytes);
    assert(!load_rom(&chip, "build/tests/frontend.ch8"));

    // Execution failures must still close the window exactly once.
    const uint8_t failures[][2] = {{0xFF, 0xFF}, {0x1F, 0xFF}};
    for (size_t n = 0; n < sizeof failures / sizeof failures[0]; n++) {
        program(failures[n], sizeof failures[n]);
        frames_drawn = windows_closed = 0;
        frame_limit = render_fps = 60;
        first_clock = true;
        active_chip = nullptr;
        input_script = 0;
        char *args[] = {"oc8", "build/tests/frontend.ch8", nullptr};
        assert(emulator_main(2, args) == EXIT_FAILURE);
        assert(windows_closed == 1);
    }

    const unsigned rates[] = {30, 60, 144};
    const uint8_t counting[] = {0x70, 1, 0x12, 0x00};
    program(counting, sizeof counting);
    for (size_t n = 0; n < sizeof rates / sizeof rates[0]; n++) {
        run("build/tests/frontend.ch8", rates[n], 1, 0);
        assert(instructions >= 1199 && instructions <= 1200);
        assert(ticks >= 59 && ticks <= 60);
        assert(result.v[0] == (uint8_t)600);
    }
    // A half-second host stall is bounded to a quarter-second of catch-up.
    run("build/tests/frontend.ch8", 2, 1, 0);
    assert(instructions >= 599 && instructions <= 600);

    const uint8_t drawing[] = {0xA2, 0x0A, 0x60, 0, 0x61, 0, 0xD0, 0x11, 0x12, 0x06, 0xFF};
    program(drawing, sizeof drawing);
    for (size_t n = 0; n < sizeof rates / sizeof rates[0]; n++) {
        run("build/tests/frontend.ch8", rates[n], 1, 0);
        assert(draws >= 59 && draws <= 60);
    }

    const uint8_t waiting[] = {0x60, 10, 0xF0, 0x15, 0xF0, 0x18, 0xF0, 0x0A, 0x71, 1, 0x12, 0x0A};
    program(waiting, sizeof waiting);
    run("build/tests/frontend.ch8", 60, 1, 1);
    assert(result.v[0] == 0xA && result.v[1] == 1 && result.pc == 0x20A);
    assert(result.delay_timer == 0 && result.sound_timer == 0);

    run("roms/timendus/3-corax+.ch8", 60, 10, 0);
    assert(screen_hash() == UINT64_C(0xa7a4ccca556b8296));
    run("roms/timendus/4-flags.ch8", 60, 10, 0);
    assert(screen_hash() == UINT64_C(0xda67654c2066970e));
    for (size_t n = 0; n < sizeof rates / sizeof rates[0]; n++) {
        run("roms/timendus/5-quirks.ch8", rates[n], 10, 2);
        printf("Frontend quirks at %u FPS: %016llx, %u draws, %u ticks, PC %03X\n",
               rates[n], (unsigned long long)screen_hash(), draws, ticks, (unsigned)result.pc);
        if (screen_hash() != UINT64_C(0x4e839968c92e4dc9)) {
            FILE *debug = fopen("build/tests/quirks-failure.raw", "wb");
            assert(debug);
            assert(fwrite(result.display, 1, sizeof result.display, debug) == sizeof result.display);
            assert(fclose(debug) == 0);
        }
        assert(screen_hash() == UINT64_C(0x4e839968c92e4dc9));
    }

    run("roms/games/mini-lights-out.ch8", 60, 5, 0);
    uint64_t puzzle_before = screen_hash();
    run("roms/games/mini-lights-out.ch8", 60, 5, 2);
    assert(screen_hash() != puzzle_before);
    run("roms/games/br8kout.ch8", 60, 10, 3);
    run("roms/games/flightrunner.ch8", 60, 10, 3);
    puts("Frontend: CPU pacing and draw synchronization at 30/60/144 FPS, waits, cleanup, and ROM screens passed");
    return 0;
}
