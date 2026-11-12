# ROMs

`examples/`: tiny programs created during development.

`games/`: from [chip8Archive](https://github.com/JohnEarnest/chip8Archive),
which distributes submissions under CC0. Attribution is retained in
[metadata.json](games/metadata.json).

- Br8kout, by SharpenedSpoon: A/D move the paddle.
- Flight Runner, by TodPunk: A/D steer.
- Mini Lights Out, by tobiasvl: the sixteen mapped keys toggle grid cells.

`timendus/`: from [Timendus's test suite](https://github.com/Timendus/chip8-test-suite).
The upstream [GPL-3.0 license](timendus/LICENSE) and source notices are retained;
Corax+ source also includes its MIT notice. `.8o` files are Octo source.
Select 1 for original CHIP-8 in the quirks test; use 1/2/3 in the keypad test.
The beep test shows a flashing icon, but our emulator runs silently.
