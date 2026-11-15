# oc8

A CHIP-8 emulator in C23, with an OCaml assembler and compiler planned.

Notes & technical reference:
- https://github.com/mattmikolay/chip-8/wiki/CHIP%E2%80%908-Technical-Reference

- [x] C emulator
- [ ] OCaml assembler
- [ ] Compiler

```sh
brew install raylib pkgconf
make
make run ROM=roms/games/br8kout.ch8
make test
make clean
```

OCaml assembler (requires an active OCaml opam switch):

```sh
opam install dune menhir
make -C assembler
make -C assembler run
```
