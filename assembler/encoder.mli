type instruction =
  | Load of int * int
  | Add of int * int
  | Jump of int
  | SkipIfEqual of int * int
  | SkipIfNotEqual of int * int
  | Call of int
  | Return
  | Cls
  | LoadIndex of int
  | Draw of int * int * int

(* Raise Invalid_argument if an operand does not fit its instruction field. *)
val encode : instruction -> int

(* Write the high byte followed by the low byte. *)
val write_instruction : out_channel -> instruction -> unit
