# Emulator

[oc8](../) · `c8e` loads the ROM at address `0x200`.

```text
                 .ch8
                   │
               ROM loader
                   │
              CHIP-8 memory
                   │
                   ▼
             chip8_step()
            fetch -> execute
               ▲       ▲
               │       │
         graphical    headless
           raylib     terminal
```

```text
CHIP-8 keypad       Keyboard
 1  2  3  C         1  2  3  4
 4  5  6  D         Q  W  E  R
 7  8  9  E         A  S  D  F
 A  0  B  F         Z  X  C  V
```

[Core](chip8.c) · [State](chip8.h) · [Graphics and input](graphical_frontend.c) · [Terminal stepper](headless.c)
