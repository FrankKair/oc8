open Chip8_isa

type generated_program = {
  code : Assembly.program;
  procedures : Assembly.program;
  storage : Assembly.program;
}

val generate : Ast.statement list -> generated_program
val to_program : generated_program -> Assembly.program
