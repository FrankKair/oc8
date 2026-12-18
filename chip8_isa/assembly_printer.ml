open Instruction

let register_name = Register.to_string

let address_to_string = function
  | Assembly.Literal value -> string_of_int value
  | Assembly.Label name -> name

let instruction_to_string instruction =
  let registers mnemonic x y =
    Printf.sprintf "%s %s, %s" mnemonic (register_name x) (register_name y)
  in
  let immediate mnemonic x value =
    Printf.sprintf "%s %s, %d" mnemonic (register_name x) value
  in
  match instruction with
  | Cls -> "CLS"
  | Draw (x, y, h) ->
      Printf.sprintf "DRW %s, %s, %d" (register_name x) (register_name y) h
  | Load (x, value) -> immediate "LD" x value
  | LoadRegister (x, y) -> registers "LD" x y
  | LoadIndex address -> "LD I, " ^ address_to_string address
  | LoadRegisters x -> "LD " ^ register_name x ^ ", [I]"
  | StoreRegisters x -> "LD [I], " ^ register_name x
  | ReadDelayTimer x -> "LD " ^ register_name x ^ ", DT"
  | SetDelayTimer x -> "LD DT, " ^ register_name x
  | AddIndex x -> "ADD I, " ^ register_name x
  | Add (x, value) -> immediate "ADD" x value
  | AddRegister (x, y) -> registers "ADD" x y
  | Sub (x, y) -> registers "SUB" x y
  | And (x, y) -> registers "AND" x y
  | Or (x, y) -> registers "OR" x y
  | Xor (x, y) -> registers "XOR" x y
  | ShiftLeft (x, y) -> registers "SHL" x y
  | ShiftRight (x, y) -> registers "SHR" x y
  | Subn (x, y) -> registers "SUBN" x y
  | Random (x, mask) -> immediate "RND" x mask
  | SkipIfEqual (x, value) -> immediate "SE" x value
  | SkipIfNotEqual (x, value) -> immediate "SNE" x value
  | SkipIfRegisterEqual (x, y) -> registers "SE" x y
  | SkipIfRegisterNotEqual (x, y) -> registers "SNE" x y
  | SkipIfKeyPressed x -> "SKP " ^ register_name x
  | Jump target -> "JP " ^ address_to_string target
  | Call target -> "CALL " ^ address_to_string target
  | JumpOffset target -> "JP V0, " ^ address_to_string target
  | LoadFont x -> "LD F, " ^ register_name x
  | StoreBcd x -> "LD B, " ^ register_name x
  | SkipIfKeyNotPressed x -> "SKNP " ^ register_name x
  | WaitStoreKey x -> "LD " ^ register_name x ^ ", K"
  | SetSoundTimer x -> "LD ST, " ^ register_name x
  | Return -> "RET"

let to_assembly program =
  let format = function
    | Assembly.Define_label name -> [ ""; name ^ ":" ]
    | Assembly.Instruction instruction ->
        [ "    " ^ instruction_to_string instruction ]
    | Assembly.Bytes bytes ->
        [ "    .byte " ^ String.concat ", " (List.map string_of_int bytes) ]
  in
  match List.concat_map format program with
  | "" :: rest -> rest
  | lines -> lines
