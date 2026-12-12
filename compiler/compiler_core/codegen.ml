type instruction =
  | Clear
  | DrawBlock of string * string * string
  | Load of string * string
  | Add of string * string
  | Subtract of string * string
  | Bitwise of Ast.bitwise_operator * string * string
  | Random of string * int
  | SkipEqual of string * string
  | SkipNotEqual of string * string
  | SkipKeyDown of string
  | Jump of string
  | Call of string
  | Return
  | Label of string
  | Storage of string * string

type generated_program = {
  code : instruction list;
  procedures : instruction list;
  storage : instruction list;
}

type generation_state = {
  mutable next_label : int;
  mutable temporary_slot_count : int;
}

type generation_context = {
  state : generation_state;
  variable_label : string -> string;
}

let bitwise_mnemonic = function
  | Ast.And -> "AND"
  | Ast.Or -> "OR"
  | Ast.Xor -> "XOR"
  | Ast.ShiftLeft -> "SHL"
  | Ast.ShiftRight -> "SHR"

let instruction_to_string = function
  | Clear -> "CLS"
  | DrawBlock (x, y, h) -> Printf.sprintf "DRW %s, %s, %s" x y h
  | Load (register, value) -> Printf.sprintf "LD %s, %s" register value
  | Add (register, value) -> Printf.sprintf "ADD %s, %s" register value
  | Subtract (register, value) -> Printf.sprintf "SUB %s, %s" register value
  | Bitwise (operator, x, y) ->
      Printf.sprintf "%s %s, %s" (bitwise_mnemonic operator) x y
  | Random (register, mask) -> Printf.sprintf "RND %s, %d" register mask
  | SkipEqual (register, value) -> Printf.sprintf "SE %s, %s" register value
  | SkipKeyDown register -> Printf.sprintf "SKP %s" register
  | SkipNotEqual (register, value) -> Printf.sprintf "SNE %s, %s" register value
  | Jump target -> Printf.sprintf "JP %s" target
  | Call target -> Printf.sprintf "CALL %s" target
  | Return -> "RET"
  | Label name -> name ^ ":"
  | Storage (name, value) -> Printf.sprintf "%s:\n    .byte %s" name value

let fresh_label state prefix =
  let label = prefix ^ "_" ^ string_of_int state.next_label in
  state.next_label <- state.next_label + 1;
  label

let temporary_label depth = "temp_" ^ string_of_int depth
let procedure_label name = "fn_" ^ name
let global_label name = "var_" ^ name
let array_label name = "array_" ^ name
let parameter_label name index = "param_" ^ name ^ "_" ^ string_of_int index

let generate_array_address name index_register =
  [ Load ("I", array_label name); Add ("I", index_register) ]

let rec generate_expression context depth = function
  | Ast.Integer num -> [ Load ("V0", string_of_int num) ]
  | Ast.Variable name ->
      [ Load ("I", context.variable_label name); Load ("V0", "[I]") ]
  | Ast.Add (left, Ast.Integer num) ->
      generate_expression context depth left @ [ Add ("V0", string_of_int num) ]
  | Ast.Add (left, Ast.Variable name) ->
      generate_expression context depth left
      @ [ Load ("V1", "V0") ]
      @ generate_expression context depth (Ast.Variable name)
      @ [ Add ("V0", "V1") ]
  | Ast.Add (left, right) ->
      generate_saved_operands context depth left right @ [ Add ("V0", "V1") ]
  | Ast.Subtract (left, right) ->
      generate_saved_operands context depth left right
      @ [ Subtract ("V0", "V1") ]
  | Ast.Bitwise (((Ast.ShiftLeft | Ast.ShiftRight) as operator), value, count)
    ->
      generate_shift context depth operator value count
  | Ast.Bitwise (operator, left, Ast.Integer right) ->
      generate_expression context depth left
      @ [ Load ("V1", string_of_int right); Bitwise (operator, "V0", "V1") ]
  | Ast.Bitwise (operator, left, right) ->
      generate_saved_operands context depth left right
      @ [ Bitwise (operator, "V0", "V1") ]
  | Ast.Random (Ast.Integer mask) -> [ Random ("V0", mask) ]
  | Ast.Random mask ->
      generate_expression context depth mask
      @ [ Random ("V1", 255); Bitwise (Ast.And, "V0", "V1") ]
  | Ast.ArrayRead (name, index) ->
      generate_expression context depth index
      @ generate_array_address name "V0"
      @ [ Load ("V0", "[I]") ]

(* Leave the left result in V0 and the right result in V1. *)
and generate_saved_operands context depth left right =
  let state = context.state in
  state.temporary_slot_count <- max state.temporary_slot_count (depth + 1);
  let slot = temporary_label depth in
  generate_expression context depth left
  @ [ Load ("I", slot); Load ("[I]", "V0") ]
  @ generate_expression context (depth + 1) right
  @ [ Load ("V1", "V0"); Load ("I", slot); Load ("V0", "[I]") ]

and generate_shift context depth operator value count =
  let shift_once = Bitwise (operator, "V0", "V0") in
  match count with
  | Ast.Integer count ->
      let shifts =
        if count >= 8 then [ Load ("V0", "0") ]
        else List.init count (fun _ -> shift_once)
      in
      generate_expression context depth value @ shifts
  | _ ->
      let operands = generate_saved_operands context depth value count in
      let start_label = fresh_label context.state "shift_loop" in
      let end_label = fresh_label context.state "shift_end" in
      operands
      @ [
          Label start_label;
          SkipNotEqual ("V1", "0");
          Jump end_label;
          SkipNotEqual ("V0", "0");
          Jump end_label;
          shift_once;
          Add ("V1", "255");
          Jump start_label;
          Label end_label;
        ]

let generate_condition context = function
  | Ast.Equals (left, Ast.Integer value) ->
      generate_expression context 0 left
      @ [ SkipEqual ("V0", string_of_int value) ]
  | Ast.Equals (left, right) ->
      generate_saved_operands context 0 left right @ [ SkipEqual ("V0", "V1") ]
  | Ast.NotEquals (left, Ast.Integer value) ->
      generate_expression context 0 left
      @ [ SkipNotEqual ("V0", string_of_int value) ]
  | Ast.NotEquals (left, right) ->
      generate_saved_operands context 0 left right
      @ [ SkipNotEqual ("V0", "V1") ]
  | Ast.Predicate ("key_down", [ key ]) ->
      generate_expression context 0 key @ [ SkipKeyDown "V0" ]
  | Ast.Predicate ("delay_active", []) ->
      [ Load ("V0", "DT"); SkipNotEqual ("V0", "0") ]
  | Ast.Predicate (name, _) -> invalid_arg ("Invalid predicate: " ^ name)

let generate_call context name arguments =
  match (name, arguments) with
  | "clear", [] -> [ Clear ]
  | "draw_block", [ x; y ] ->
      generate_saved_operands context 0 x y
      @ [ Load ("I", "block_sprite"); DrawBlock ("V0", "V1", "4") ]
  | "set_delay", [ ticks ] ->
      generate_expression context 0 ticks @ [ Load ("DT", "V0") ]
  | "wait_ticks", [ ticks ] ->
      let loop = fresh_label context.state "wait_loop" in
      generate_expression context 0 ticks
      @ [
          Load ("DT", "V0");
          Label loop;
          Load ("V0", "DT");
          SkipEqual ("V0", "0");
          Jump loop;
        ]
  | ("clear" | "draw_block" | "wait_ticks" | "set_delay"), _ ->
      invalid_arg ("Invalid arguments for procedure: " ^ name)
  | name, arguments ->
      let stores =
        List.mapi
          (fun index argument ->
            generate_expression context 0 argument
            @ [ Load ("I", parameter_label name index); Load ("[I]", "V0") ])
          arguments
      in
      List.concat stores @ [ Call (procedure_label name) ]

let rec generate_statement context loop_exit = function
  | Ast.Break -> (
      match loop_exit with
      | Some label -> [ Jump label ]
      | None -> invalid_arg "break is only allowed inside a loop")
  | Ast.Call (name, arguments) -> generate_call context name arguments
  | Ast.Assign (name, expression) | Ast.Let (name, expression) ->
      let label = context.variable_label name in
      generate_expression context 0 expression
      @ [ Load ("I", label); Load ("[I]", "V0") ]
  | Ast.If (condition, then_body, else_body) -> (
      let end_label = fresh_label context.state "if_end" in
      let generate_body =
        List.concat_map (generate_statement context loop_exit)
      in
      let condition_code = generate_condition context condition in
      match else_body with
      | [] ->
          condition_code @ [ Jump end_label ] @ generate_body then_body
          @ [ Label end_label ]
      | _ ->
          let else_label = fresh_label context.state "if_end" in
          let then_code = generate_body then_body in
          let else_code = generate_body else_body in
          condition_code @ [ Jump else_label ] @ then_code
          @ [ Jump end_label; Label else_label ]
          @ else_code @ [ Label end_label ])
  | Ast.Loop body ->
      let loop_label = fresh_label context.state "loop_start" in
      let end_label = fresh_label context.state "loop_end" in
      [ Label loop_label ]
      @ List.concat_map (generate_statement context (Some end_label)) body
      @ [ Jump loop_label; Label end_label ]
  | Ast.While (condition, body) ->
      let start_label = fresh_label context.state "while_start" in
      let end_label = fresh_label context.state "while_end" in
      [ Label start_label ]
      @ generate_condition context condition
      @ [ Jump end_label ]
      @ List.concat_map (generate_statement context (Some end_label)) body
      @ [ Jump start_label; Label end_label ]
  | Ast.Function _ ->
      invalid_arg "Procedure definitions must be at the top level"
  | Ast.LetArray _ -> []
  | Ast.ArrayWrite (name, Ast.Integer index, expression) ->
      generate_expression context 0 expression
      @ [ Load ("V1", string_of_int index) ]
      @ generate_array_address name "V1"
      @ [ Load ("[I]", "V0") ]
  | Ast.ArrayWrite (name, index, Ast.Integer value) ->
      generate_expression context 0 index
      @ generate_array_address name "V0"
      @ [ Load ("V0", string_of_int value); Load ("[I]", "V0") ]
  | Ast.ArrayWrite (name, index, expression) ->
      generate_saved_operands context 0 index expression
      @ generate_array_address name "V0"
      @ [ Load ("V0", "V1"); Load ("[I]", "V0") ]

let generate_storage = function
  | Ast.Let (name, _) -> [ Storage (global_label name, "0") ]
  | Ast.Function (name, parameters, _) ->
      List.mapi
        (fun index _ -> Storage (parameter_label name index, "0"))
        parameters
  | Ast.LetArray (name, size) ->
      let bytes = List.init size (fun _ -> "0") in
      [ Storage (array_label name, String.concat ", " bytes) ]
  | Ast.Assign _ | Ast.Call _ | Ast.If _ | Ast.Loop _ | Ast.While _ | Ast.Break
  | Ast.ArrayWrite _ ->
      []

let generate program =
  let state = { next_label = 0; temporary_slot_count = 0 } in
  let global_context = { state; variable_label = global_label } in
  let code, procedures =
    List.partition_map
      (function
        | Ast.Function (name, parameters, body) ->
            let bindings =
              List.mapi
                (fun index parameter -> (parameter, parameter_label name index))
                parameters
            in
            let variable_label name =
              match List.assoc_opt name bindings with
              | Some label -> label
              | None -> global_label name
            in
            let context = { state; variable_label } in
            Either.Right
              ([ Label (procedure_label name) ]
              @ List.concat_map (generate_statement context None) body
              @ [ Return ])
        | statement ->
            Either.Left (generate_statement global_context None statement))
      program
  in
  let code = List.concat code in
  let procedures = List.concat procedures in
  let sprites =
    let draws_block =
      List.exists (function DrawBlock _ -> true | _ -> false)
    in
    if draws_block code || draws_block procedures then
      [ Storage ("block_sprite", "240, 240, 240, 240") ]
    else []
  in
  {
    code;
    procedures;
    storage =
      List.concat_map generate_storage program
      @ List.init state.temporary_slot_count (fun depth ->
          Storage (temporary_label depth, "0"))
      @ sprites;
  }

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
