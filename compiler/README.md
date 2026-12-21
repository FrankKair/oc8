# Compiler

[oc8](../) · `c8c` compiles CHIP-8 Script to a ROM or assembly text.

```text
.c8s ──► lexer ──► parser ──► script AST
                                  │
                           semantic checks
                                  │
                               codegen
                                  │
                                  ▼
                           Assembly.program
                            ╱            ╲
                     default              -S
                        │                  │
                   assembler            printer
                        │                  │
                        ▼                  ▼
                      .ch8                .asm
```

[API](compiler_core/compiler.mli) · [Grammar](compiler_core/parser.mly) · [Semantics](compiler_core/semantic.ml) · [Code generation](compiler_core/codegen.ml) · [Example](test.c8s)
