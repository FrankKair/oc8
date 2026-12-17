type t =
  | V0
  | V1
  | V2
  | V3
  | V4
  | V5
  | V6
  | V7
  | V8
  | V9
  | VA
  | VB
  | VC
  | VD
  | VE
  | VF

val of_int : int -> t option
val to_int : t -> int
val to_string : t -> string
