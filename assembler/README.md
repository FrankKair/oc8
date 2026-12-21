# Assembler

[oc8](../) · `c8asm` reads assembly text. `c8c` enters the same pipeline after parsing.

```text
.asm ──► lexer ──► parser ────┐
                              ▼
c8c ──────────────────► Assembly.program
                              │
                              ▼
                         resolver
                         1. Collect label addresses
                         2. Resolve references
                              │
                              ▼
                         encoder ──► .ch8
```

[API](assembler_core/assembler.mli) · [Grammar](assembler_core/parser.mly) · [Resolver](assembler_core/resolver.ml) · [Encoder](assembler_core/encoder.ml) · [Example](demo.asm)
