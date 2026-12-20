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
  let resolve_instruction instruction =
    Chip8_isa.Instruction.map_address resolve_address instruction
  in
  List.filter_map
    (function
      | Assembly.Define_label _ -> None
      | Assembly.Instruction instruction ->
          Some (Encoder.Instruction (resolve_instruction instruction))
      | Assembly.Bytes values -> Some (Encoder.Bytes values))
    statements
