# oc8

A CHIP-8 emulator in C23, with an OCaml assembler.

Notes & technical reference:
- https://github.com/mattmikolay/chip-8/wiki/CHIP%E2%80%908-Technical-Reference

```sh
brew install raylib pkgconf
make
make run ROM=roms/games/br8kout.ch8
make test
make clean
```

The root Makefile builds/tests both components. Use `make -C emulator`
or `make -C assembler` to build one component independently.

OCaml assembler (requires an active OCaml opam switch):

```sh
opam install dune menhir
make -C assembler
make -C assembler run
```
