# oc8

[![CI](https://github.com/FrankKair/oc8/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/FrankKair/oc8/actions/workflows/ci.yml)

A CHIP-8 toolchain with a compiler & assembler in OCaml, and an emulator in C23.

Write a program in CHIP-8 Script, inspect the generated assembly, or run the ROM.

## Quick start

On macOS, use a C23 compiler, and an active OCaml opam switch. 

```sh
brew install raylib pkgconf
opam install dune menhir
make all
make test
```

## Architecture

```text
 .c8s ──► compiler_core ──────┐
                              ▼
 .asm ──► assembly parser ──► Assembly.program ──► printer ──► .asm
                              │                            (c8c -S)
                              ▼
                           resolver
                              │
                              ▼
                           encoder
                              │
                              ▼
                            .ch8
                              │
                              ▼
                             c8e
                           ╱     ╲
                     raylib     terminal
```

```text
           Root Makefile
           /           \
          /             \
  emulator/Makefile     Dune
         │              ├── assembler
         │              ├── compiler
         │              ├── chip8_isa
         │              └── cli_common
         ▼
     C compiler
```

Both input languages produce the same in-memory assembly representation.
By default, `c8c` passes it directly to the assembler. Use `-S` to inspect the text.

| Component | Role |
|---|---|
| [compiler](compiler/) | `c8c` compiles CHIP-8 Script to a ROM or assembly text. |
| [assembler](assembler/) | `c8asm` assembles text. Both tools use its resolver and encoder. |
| [chip8_isa](chip8_isa/) | Defines the registers, instructions and assembly representation shared by the OCaml tools. |
| [cli_common](cli_common/) | Reads source files and writes assembly or ROMs for both commands. |
| [emulator](emulator/) | `c8e` executes ROMs with a graphical display or a terminal stepper. |

## CHIP-8 Script

```lua
-- test.c8s

let x = 0
let row = 0
let rows = array(8)

-- Pick eight heights and replay them in order
while row != 8 do
  rows[row] = random(28)
  row = row + 1
end

row = 0

function reset()
  x = 0
  row = (row + 1) & 7 -- Wrap from 7 back to 0
end

loop
  clear()
  draw_block(x, rows[row])
  wait_ticks(6)
  x = x + 4
  if x == 64 then
    reset()
  end
end
```

The language provides these [built-ins](compiler/compiler_core/builtin.ml).

| Built-in | Behaviour |
|---|---|
| `clear()` | Clear the display. |
| `draw_block(x, y)` | Toggle a 4 × 4 block of pixels at the given coordinates using XOR. |
| `key_down(k)` | Test whether CHIP-8 key `k` is held in an `if` or `while` condition. |
| `random(mask)` | Return a random byte bitwise ANDed with `mask`. |
| `set_delay(n)` | Set the delay timer and continue immediately. |
| `delay_active()` | Test whether the delay timer is above zero. |
| `wait_ticks(n)` | Set the delay timer and wait for it to reach zero. |

The graphical emulator ticks the timer 60 times per second.
