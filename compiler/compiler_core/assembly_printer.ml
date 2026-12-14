open Codegen

let bitwise_mnemonic = function
  | Ast.And -> "AND"
  | Ast.Or -> "OR"
  | Ast.Xor -> "XOR"
  | Ast.ShiftLeft -> "SHL"
  | Ast.ShiftRight -> "SHR"

let register_name = function
  | V0 -> "V0"
  | V1 -> "V1"
  | V2 -> "V2"
  | V3 -> "V3"
  | V4 -> "V4"
  | V5 -> "V5"
  | V6 -> "V6"
  | V7 -> "V7"
  | V8 -> "V8"
  | V9 -> "V9"
  | VA -> "VA"
  | VB -> "VB"
  | VC -> "VC"
  | VD -> "VD"
  | VE -> "VE"
  | VF -> "VF"

let instruction_to_string instruction =
  let registers mnemonic x y =
    Printf.sprintf "%s %s, %s" mnemonic (register_name x) (register_name y)
  in
  let immediate mnemonic x value =
    Printf.sprintf "%s %s, %d" mnemonic (register_name x) value
  in
  match instruction with
  | Clear -> "CLS"
  | DrawBlock (x, y, h) ->
      Printf.sprintf "DRW %s, %s, %d" (register_name x) (register_name y) h
  | LoadImmediate (x, value) -> immediate "LD" x value
  | LoadRegister (x, y) -> registers "LD" x y
  | LoadIndex label -> "LD I, " ^ label
  | LoadRegisters x -> "LD " ^ register_name x ^ ", [I]"
  | StoreRegisters x -> "LD [I], " ^ register_name x
  | ReadDelayTimer x -> "LD " ^ register_name x ^ ", DT"
  | SetDelayTimer x -> "LD DT, " ^ register_name x
  | AddIndex x -> "ADD I, " ^ register_name x
  | AddImmediate (x, value) -> immediate "ADD" x value
  | AddRegister (x, y) -> registers "ADD" x y
  | Subtract (x, y) -> registers "SUB" x y
  | Bitwise (operator, x, y) -> registers (bitwise_mnemonic operator) x y
  | Random (x, mask) -> immediate "RND" x mask
  | SkipEqual (x, value) -> immediate "SE" x value
  | SkipNotEqual (x, value) -> immediate "SNE" x value
  | SkipRegisterEqual (x, y) -> registers "SE" x y
  | SkipRegisterNotEqual (x, y) -> registers "SNE" x y
  | SkipKeyDown x -> "SKP " ^ register_name x
  | Jump target -> "JP " ^ target
  | Call target -> "CALL " ^ target
  | Return -> "RET"
  | Label name -> name ^ ":"
  | Storage (name, bytes) ->
      Printf.sprintf "%s:\n    .byte %s" name
        (String.concat ", " (List.map string_of_int bytes))

let to_assembly program =
  let format instruction =
    let text = instruction_to_string instruction in
    match instruction with
    | Label _ | Storage _ -> [ ""; text ]
    | _ -> [ "    " ^ text ]
  in
  let lines =
    List.concat_map format
      (program.code
      @ [ Label "stop"; Jump "stop" ]
      @ program.procedures @ program.storage)
  in
  match lines with "" :: rest -> rest | _ -> lines
