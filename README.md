# oc8

[![CI](https://github.com/FrankKair/oc8/actions/workflows/tests.yml/badge.svg?branch=main)](https://github.com/FrankKair/oc8/actions/workflows/ci.yml)

A CHIP-8 emulator in C23, with an OCaml assembler, and a compiler.

Notes & technical reference:
- https://github.com/mattmikolay/chip-8/wiki/CHIP%E2%80%908-Technical-Reference

```sh
brew install raylib pkgconf
make
make run ROM=roms/games/br8kout.ch8
make test
make clean
```

OCaml assembler & compiler require an active OCaml opam switch:

```sh
opam install dune menhir
```

--

```sh
# Build the emulator (graphical and headless modes)
make -C emulator build

# Build and run one instruction without opening a window
make debug ROM=assembler/_build/test.ch8

# Run with graphics
make run ROM=assembler/_build/test.ch8

# Or run the executable directly
./build/oc8 --headless assembler/_build/test.ch8
```
