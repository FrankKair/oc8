val assemble : Chip8_isa.Assembly.program -> (bytes, string) result
val parse : string -> (Chip8_isa.Assembly.program, string) result
