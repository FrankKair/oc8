# chip8_isa

[oc8](../) · Shared OCaml types for the CHIP-8 instruction set architecture.

```text
compiler codegen ──┐
                   ▼
assembly parser ──► Assembly.program
                   │
                   ├── Define_label
                   ├── Bytes
                   └── Instruction
                         │
                 Assembly.address Instruction.t
                         │
                         │  Instruction.map_address resolve_address
                         ▼
                     int Instruction.t ──► encoder
```

[Registers](register.ml) · [Instructions](instruction.ml) · [Assembly](assembly.ml) · [Printer](assembly_printer.ml) · [CHIP-8 reference](https://github.com/mattmikolay/chip-8/wiki/CHIP%E2%80%908-Technical-Reference)
