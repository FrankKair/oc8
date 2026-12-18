type item = Instruction of int Chip8_isa.Instruction.t | Bytes of int list

(* Raise Invalid_argument if an operand does not fit its instruction field. *)
val encode : int Chip8_isa.Instruction.t -> int

val encode_program : item list -> bytes
