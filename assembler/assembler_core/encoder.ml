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

(* A ROM contains both encoded instructions and raw data. *)
type item = Instruction of instruction | Bytes of int list

let check_range name maximum value =
  if value < 0 || value > maximum then
    invalid_arg
      (Printf.sprintf "%s must be between 0 and %d; got %d" name maximum value)

let encode instruction =
  match instruction with
  | Load (register, value) ->
      check_range "register" 0xF register;
      check_range "immediate value" 0xFF value;
      0x6000 lor (register lsl 8) lor value
  | Add (register, value) ->
      check_range "register" 0xF register;
      check_range "immediate value" 0xFF value;
      0x7000 lor (register lsl 8) lor value
  | Jump address ->
      check_range "address" 0xFFF address;
      0x1000 lor address
  | JumpOffset address ->
      check_range "address" 0xFFF address;
      0xB000 lor address
  | SkipIfEqual (register, value) ->
      check_range "register" 0xF register;
      check_range "immediate value" 0xFF value;
      0x3000 lor (register lsl 8) lor value
  | SkipIfRegisterEqual (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x5000 lor (x lsl 8) lor (y lsl 4)
  | SkipIfNotEqual (register, value) ->
      check_range "register" 0xF register;
      check_range "immediate value" 0xFF value;
      0x4000 lor (register lsl 8) lor value
  | SkipIfRegisterNotEqual (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x9000 lor (x lsl 8) lor (y lsl 4)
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
      check_range "register" 0xF register;
      0xF01E lor (register lsl 8)
  | LoadFont register ->
      check_range "register" 0xF register;
      0xF029 lor (register lsl 8)
  | StoreBcd register ->
      check_range "register" 0xF register;
      0xF033 lor (register lsl 8)
  | StoreRegisters register ->
      check_range "register" 0xF register;
      0xF055 lor (register lsl 8)
  | LoadRegisters register ->
      check_range "register" 0xF register;
      0xF065 lor (register lsl 8)
  | Random (register, mask) ->
      check_range "register" 0xF register;
      check_range "random mask" 0xFF mask;
      0xC000 lor (register lsl 8) lor mask
  | LoadRegister (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x8000 lor (x lsl 8) lor (y lsl 4)
  | AddRegister (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x8004 lor (x lsl 8) lor (y lsl 4)
  | SkipIfKeyPressed register ->
      check_range "register" 0xF register;
      0xE000 lor (register lsl 8) lor 0x009E
  | SkipIfKeyNotPressed register ->
      check_range "register" 0xF register;
      0xE000 lor (register lsl 8) lor 0x00A1
  | WaitStoreKey register ->
      check_range "register" 0xF register;
      0xF000 lor (register lsl 8) lor 0x000A
  | ReadDelayTimer register ->
      check_range "register" 0xF register;
      0xF000 lor (register lsl 8) lor 0x0007
  | SetDelayTimer register ->
      check_range "register" 0xF register;
      0xF000 lor (register lsl 8) lor 0x0015
  | SetSoundTimer register ->
      check_range "register" 0xF register;
      0xF000 lor (register lsl 8) lor 0x0018
  | And (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x8000 lor (x lsl 8) lor (y lsl 4) lor 0x0002
  | Or (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x8000 lor (x lsl 8) lor (y lsl 4) lor 0x0001
  | Xor (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x8000 lor (x lsl 8) lor (y lsl 4) lor 0x0003
  | Sub (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x8000 lor (x lsl 8) lor (y lsl 4) lor 0x0005
  | Subn (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x8000 lor (x lsl 8) lor (y lsl 4) lor 0x0007
  | ShiftRight (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x8000 lor (x lsl 8) lor (y lsl 4) lor 0x0006
  | ShiftLeft (x, y) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      0x8000 lor (x lsl 8) lor (y lsl 4) lor 0x000E
  | Draw (x, y, height) ->
      check_range "X register" 0xF x;
      check_range "Y register" 0xF y;
      check_range "sprite height" 0xF height;
      0xD000 lor (x lsl 8) lor (y lsl 4) lor height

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
