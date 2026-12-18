module Assembly = Chip8_isa.Assembly

exception Error of string

let resolve statements =
  let symbols = Hashtbl.create 16 in

  (* First pass: instructions occupy two bytes; data occupies its actual length. *)
  let rec collect_labels address = function
    | [] -> ()
    | Assembly.Define_label name :: rest ->
        if Hashtbl.mem symbols name then
          raise (Error ("Duplicate label: " ^ name));
        Hashtbl.add symbols name address;
        collect_labels address rest
    | Assembly.Instruction _ :: rest ->
        if address + 2 > 0x1000 then
          raise (Error "Program is too large for CHIP-8 memory");
        collect_labels (address + 2) rest
    | Assembly.Bytes values :: rest ->
        let size = List.length values in
        if address + size > 0x1000 then
          raise (Error "Program is too large for CHIP-8 memory");
        collect_labels (address + size) rest
  in
  collect_labels 0x200 statements;

  (* Second pass: replace names with addresses and discard label definitions. *)
  let resolve_address = function
    | Assembly.Literal address -> address
    | Assembly.Label name -> (
        match Hashtbl.find_opt symbols name with
        | Some address -> address
        | None -> raise (Error ("Undefined label: " ^ name)))
  in
  let resolve_instruction
      (instruction : Chip8_isa.Assembly.address Chip8_isa.Instruction.t) :
      int Chip8_isa.Instruction.t =
    let open Chip8_isa.Instruction in
    match instruction with
    | Load (register, value) -> Load (register, value)
    | Add (register, value) -> Add (register, value)
    | Jump address -> Jump (resolve_address address)
    | JumpOffset address -> JumpOffset (resolve_address address)
    | SkipIfEqual (register, value) -> SkipIfEqual (register, value)
    | SkipIfRegisterEqual (x, y) -> SkipIfRegisterEqual (x, y)
    | SkipIfNotEqual (register, value) -> SkipIfNotEqual (register, value)
    | SkipIfRegisterNotEqual (x, y) -> SkipIfRegisterNotEqual (x, y)
    | Call address -> Call (resolve_address address)
    | Return -> Return
    | Cls -> Cls
    | LoadIndex address -> LoadIndex (resolve_address address)
    | AddIndex register -> AddIndex register
    | LoadFont register -> LoadFont register
    | StoreBcd register -> StoreBcd register
    | StoreRegisters register -> StoreRegisters register
    | LoadRegisters register -> LoadRegisters register
    | Random (register, mask) -> Random (register, mask)
    | LoadRegister (x, y) -> LoadRegister (x, y)
    | AddRegister (x, y) -> AddRegister (x, y)
    | SkipIfKeyPressed register -> SkipIfKeyPressed register
    | SkipIfKeyNotPressed register -> SkipIfKeyNotPressed register
    | WaitStoreKey register -> WaitStoreKey register
    | ReadDelayTimer register -> ReadDelayTimer register
    | SetDelayTimer register -> SetDelayTimer register
    | SetSoundTimer register -> SetSoundTimer register
    | And (x, y) -> And (x, y)
    | Or (x, y) -> Or (x, y)
    | Xor (x, y) -> Xor (x, y)
    | Sub (x, y) -> Sub (x, y)
    | Subn (x, y) -> Subn (x, y)
    | ShiftLeft (x, y) -> ShiftLeft (x, y)
    | ShiftRight (x, y) -> ShiftRight (x, y)
    | Draw (x, y, height) -> Draw (x, y, height)
  in
  List.filter_map
    (function
      | Assembly.Define_label _ -> None
      | Assembly.Instruction instruction ->
          Some (Encoder.Instruction (resolve_instruction instruction))
      | Assembly.Bytes values -> Some (Encoder.Bytes values))
    statements
