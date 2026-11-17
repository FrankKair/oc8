exception Error of string

let resolve statements =
  let symbols = Hashtbl.create 16 in

  (* First pass: instructions occupy two bytes; data occupies its actual length. *)
  let rec collect_labels address = function
    | [] -> ()
    | Ast.Define_label name :: rest ->
        if Hashtbl.mem symbols name then
          raise (Error ("Duplicate label: " ^ name));
        Hashtbl.add symbols name address;
        collect_labels address rest
    | Ast.Instruction _ :: rest ->
        if address + 2 > 0x1000 then
          raise (Error "Program is too large for CHIP-8 memory");
        collect_labels (address + 2) rest
    | Ast.Directive (Ast.Bytes values) :: rest ->
        let size = List.length values in
        if address + size > 0x1000 then
          raise (Error "Program is too large for CHIP-8 memory");
        collect_labels (address + size) rest
  in
  collect_labels 0x200 statements;

  (* Second pass: replace names with addresses and discard label definitions. *)
  let resolve_address = function
    | Ast.Literal address -> address
    | Ast.Label name -> (
        match Hashtbl.find_opt symbols name with
        | Some address -> address
        | None -> raise (Error ("Undefined label: " ^ name)))
  in
  let resolve_instruction = function
    | Ast.Load (register, value) -> Encoder.Load (register, value)
    | Ast.Add (register, value) -> Encoder.Add (register, value)
    | Ast.Jump address -> Encoder.Jump (resolve_address address)
    | Ast.JumpOffset address -> Encoder.JumpOffset (resolve_address address)
    | Ast.SkipIfEqual (register, value) -> Encoder.SkipIfEqual (register, value)
    | Ast.SkipIfRegisterEqual (x, y) -> Encoder.SkipIfRegisterEqual (x, y)
    | Ast.SkipIfNotEqual (register, value) -> Encoder.SkipIfNotEqual (register, value)
    | Ast.SkipIfRegisterNotEqual (x, y) -> Encoder.SkipIfRegisterNotEqual (x, y)
    | Ast.Call address -> Encoder.Call (resolve_address address)
    | Ast.Return -> Encoder.Return
    | Ast.Cls -> Encoder.Cls
    | Ast.LoadIndex address -> Encoder.LoadIndex (resolve_address address)
    | Ast.AddIndex register -> Encoder.AddIndex register
    | Ast.LoadFont register -> Encoder.LoadFont register
    | Ast.StoreBcd register -> Encoder.StoreBcd register
    | Ast.StoreRegisters register -> Encoder.StoreRegisters register
    | Ast.LoadRegisters register -> Encoder.LoadRegisters register
    | Ast.Random (register, mask) -> Encoder.Random (register, mask)
    | Ast.LoadRegister (x, y) -> Encoder.LoadRegister (x, y)
    | Ast.AddRegister (x, y) -> Encoder.AddRegister (x, y)
    | Ast.SkipIfKeyPressed register -> Encoder.SkipIfKeyPressed register
    | Ast.SkipIfKeyNotPressed register -> Encoder.SkipIfKeyNotPressed register
    | Ast.WaitStoreKey register -> Encoder.WaitStoreKey register
    | Ast.ReadDelayTimer register -> Encoder.ReadDelayTimer register 
    | Ast.SetDelayTimer register -> Encoder.SetDelayTimer register 
    | Ast.SetSoundTimer register -> Encoder.SetSoundTimer register 
    | Ast.And (x, y) -> Encoder.And (x, y)
    | Ast.Or (x, y) -> Encoder.Or (x, y)
    | Ast.Xor (x, y) -> Encoder.Xor (x, y)
    | Ast.Sub (x, y) -> Encoder.Sub (x, y)
    | Ast.Subn (x, y) -> Encoder.Subn (x, y)
    | Ast.ShiftLeft (x, y) -> Encoder.ShiftLeft (x, y)
    | Ast.ShiftRight (x, y) -> Encoder.ShiftRight (x, y)
    | Ast.Draw (x, y, height) -> Encoder.Draw (x, y, height)
  in
  List.filter_map
    (function
      | Ast.Define_label _ -> None
      | Ast.Instruction instruction ->
          Some (Encoder.Instruction (resolve_instruction instruction))
      | Ast.Directive (Ast.Bytes values) -> Some (Encoder.Bytes values))
    statements
