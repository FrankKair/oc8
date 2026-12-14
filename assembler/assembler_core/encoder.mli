type item = Instruction of Ast.resolved | Bytes of int list

(* Raise Invalid_argument if an operand does not fit its instruction field. *)
val encode : Ast.resolved -> int

(* Write the high byte followed by the low byte. *)
val write_instruction : out_channel -> Ast.resolved -> unit

(* Validate either an instruction or a group of raw bytes. *)
val validate_item : item -> unit
val write_item : out_channel -> item -> unit
