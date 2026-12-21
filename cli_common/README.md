# cli_common

[oc8](../) · Shared file I/O for the two OCaml commands.

```text
.c8s ──► Io.read_text ──► c8c ─────┬──► Io.write_lines ──► .asm
                                   │
                                   └──► Io.write_bytes ──► .ch8
                                              ▲
.asm ──► Io.read_text ──► c8asm ──────────────┘
```

[Interface](io.mli) · [Implementation](io.ml) · [c8c](../compiler/c8c.ml) · [c8asm](../assembler/c8asm.ml)
