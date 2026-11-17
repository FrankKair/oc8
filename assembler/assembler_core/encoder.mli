type instruction =
  | Load of int * int
  | Add of int * int
  | Jump of int
  | JumpOffset of int
  | SkipIfEqual of int * int
  | SkipIfRegisterEqual of int * int
  | SkipIfNotEqual of int * int
  | SkipIfRegisterNotEqual of int * int
  | Call of int
  | Return
  | Cls
  | LoadIndex of int
  | AddIndex of int
  | LoadFont of int
  | StoreBcd of int
  | StoreRegisters of int
  | LoadRegisters of int
  | Random of int * int
  | LoadRegister of int * int
  | AddRegister of int * int
  | SkipIfKeyPressed of int
  | SkipIfKeyNotPressed of int
  | WaitStoreKey of int
  | ReadDelayTimer of int
  | SetDelayTimer of int
  | SetSoundTimer of int
  | And of int * int
  | Or of int * int
  | Xor of int * int
  | Sub of int * int
  | Subn of int * int
  | ShiftLeft of int * int
  | ShiftRight of int * int
  | Draw of int * int * int

type item = Instruction of instruction | Bytes of int list

(* Raise Invalid_argument if an operand does not fit its instruction field. *)
val encode : instruction -> int

(* Write the high byte followed by the low byte. *)
val write_instruction : out_channel -> instruction -> unit

(* Validate either an instruction or a group of raw bytes. *)
val validate_item : item -> unit

val write_item : out_channel -> item -> unit
