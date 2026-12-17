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

let of_int = function
  | 0 -> Some V0
  | 1 -> Some V1
  | 2 -> Some V2
  | 3 -> Some V3
  | 4 -> Some V4
  | 5 -> Some V5
  | 6 -> Some V6
  | 7 -> Some V7
  | 8 -> Some V8
  | 9 -> Some V9
  | 10 -> Some VA
  | 11 -> Some VB
  | 12 -> Some VC
  | 13 -> Some VD
  | 14 -> Some VE
  | 15 -> Some VF
  | _ -> None

let to_int = function
  | V0 -> 0
  | V1 -> 1
  | V2 -> 2
  | V3 -> 3
  | V4 -> 4
  | V5 -> 5
  | V6 -> 6
  | V7 -> 7
  | V8 -> 8
  | V9 -> 9
  | VA -> 10
  | VB -> 11
  | VC -> 12
  | VD -> 13
  | VE -> 14
  | VF -> 15

let to_string register =
  Printf.sprintf "V%X" (to_int register)
