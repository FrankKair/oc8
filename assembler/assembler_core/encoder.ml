type item = Instruction of Ast.resolved | Bytes of int list

let check_range name maximum value =
  if value < 0 || value > maximum then
    invalid_arg
      (Printf.sprintf "%s must be between 0 and %d; got %d" name maximum value)

(* X and Y occupy bits 8..11 and 4..7 of the opcode. *)
let x_field register = Chip8_isa.Register.to_int register lsl 8
let y_field register = Chip8_isa.Register.to_int register lsl 4

let encode (instruction : Ast.resolved) =
  let open Ast in
  match instruction with
  | Load (register, value) ->
      check_range "immediate value" 0xFF value;
      0x6000 lor x_field register lor value
  | Add (register, value) ->
      check_range "immediate value" 0xFF value;
      0x7000 lor x_field register lor value
  | Jump address ->
      check_range "address" 0xFFF address;
      0x1000 lor address
  | JumpOffset address ->
      check_range "address" 0xFFF address;
      0xB000 lor address
  | SkipIfEqual (register, value) ->
      check_range "immediate value" 0xFF value;
      0x3000 lor x_field register lor value
  | SkipIfRegisterEqual (x, y) ->
      0x5000 lor x_field x lor y_field y
  | SkipIfNotEqual (register, value) ->
      check_range "immediate value" 0xFF value;
      0x4000 lor x_field register lor value
  | SkipIfRegisterNotEqual (x, y) ->
      0x9000 lor x_field x lor y_field y
  | Call address ->
      check_range "address" 0xFFF address;
      0x2000 lor address
  | Return ->
      0x00EE
  | Cls ->
      0x00E0
  | LoadIndex address ->
      check_range "address" 0xFFF address;
      0xA000 lor address
  | AddIndex register ->
      0xF01E lor x_field register
  | LoadFont register ->
      0xF029 lor x_field register
  | StoreBcd register ->
      0xF033 lor x_field register
  | StoreRegisters register ->
      0xF055 lor x_field register
  | LoadRegisters register ->
      0xF065 lor x_field register
  | Random (register, mask) ->
      check_range "random mask" 0xFF mask;
      0xC000 lor x_field register lor mask
  | LoadRegister (x, y) ->
      0x8000 lor x_field x lor y_field y
  | AddRegister (x, y) ->
      0x8004 lor x_field x lor y_field y
  | SkipIfKeyPressed register ->
      0xE000 lor x_field register lor 0x009E
  | SkipIfKeyNotPressed register ->
      0xE000 lor x_field register lor 0x00A1
  | WaitStoreKey register ->
      0xF000 lor x_field register lor 0x000A
  | ReadDelayTimer register ->
      0xF000 lor x_field register lor 0x0007
  | SetDelayTimer register ->
      0xF000 lor x_field register lor 0x0015
  | SetSoundTimer register ->
      0xF000 lor x_field register lor 0x0018
  | And (x, y) ->
      0x8000 lor x_field x lor y_field y lor 0x0002
  | Or (x, y) ->
      0x8000 lor x_field x lor y_field y lor 0x0001
  | Xor (x, y) ->
      0x8000 lor x_field x lor y_field y lor 0x0003
  | Sub (x, y) ->
      0x8000 lor x_field x lor y_field y lor 0x0005
  | Subn (x, y) ->
      0x8000 lor x_field x lor y_field y lor 0x0007
  | ShiftRight (x, y) ->
      0x8000 lor x_field x lor y_field y lor 0x0006
  | ShiftLeft (x, y) ->
      0x8000 lor x_field x lor y_field y lor 0x000E
  | Draw (x, y, height) ->
      check_range "sprite height" 0xF height;
      0xD000 lor x_field x lor y_field y lor height

let write_instruction output instruction =
  let opcode = encode instruction in
  (* CHIP-8 stores the high byte first, then the low byte. *)
  output_byte output (opcode lsr 8);
  output_byte output (opcode land 0xFF)

let validate_item = function
  | Instruction instruction -> ignore (encode instruction)
  | Bytes values -> List.iter (check_range "byte value" 0xFF) values

let write_item output = function
  | Instruction instruction -> write_instruction output instruction
  | Bytes values ->
      List.iter
        (fun value ->
          check_range "byte value" 0xFF value;
          output_byte output value)
        values
