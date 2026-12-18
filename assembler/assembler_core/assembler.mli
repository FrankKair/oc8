val assemble :
  Chip8_isa.Assembly.program -> (bytes, Chip8_isa.Diagnostic.t list) result

val parse :
  string -> (Chip8_isa.Assembly.program, Chip8_isa.Diagnostic.t list) result
