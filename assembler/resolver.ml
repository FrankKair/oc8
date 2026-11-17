exception Error of string

let resolve statements =
  let symbols = Hashtbl.create 16 in

  (* First pass: labels name the current address; instructions occupy two bytes. *)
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
    | Ast.SkipIfEqual (register, value) -> Encoder.SkipIfEqual (register, value)
    | Ast.SkipIfNotEqual (register, value) -> Encoder.SkipIfNotEqual (register, value)
    | Ast.Call address -> Encoder.Call (resolve_address address)
    | Ast.Return -> Encoder.Return
    | Ast.Cls -> Encoder.Cls
    | Ast.LoadIndex address -> Encoder.LoadIndex (resolve_address address)
    | Ast.Draw (x, y, height) -> Encoder.Draw (x, y, height)
  in
  List.filter_map
    (function
      | Ast.Define_label _ -> None
      | Ast.Instruction instruction -> Some (resolve_instruction instruction))
    statements
