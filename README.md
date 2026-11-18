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

The root Makefile builds/tests all components. Use `make -C emulator`,
`make -C assembler`, or `make -C compiler` to build one independently.

OCaml assembler (requires an active OCaml opam switch):

```sh
opam install dune menhir
make -C assembler
make -C assembler run
```

Compiler scaffold: `make -C compiler run`.
