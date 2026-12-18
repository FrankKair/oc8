type item = Instruction of int Chip8_isa.Instruction.t | Bytes of int list

(* Raise Invalid_argument if an operand does not fit its instruction field. *)
val encode : int Chip8_isa.Instruction.t -> int

(* Write the high byte followed by the low byte. *)
val write_instruction : out_channel -> int Chip8_isa.Instruction.t -> unit

(* Validate either an instruction or a group of raw bytes. *)
val validate_item : item -> unit
val write_item : out_channel -> item -> unit
