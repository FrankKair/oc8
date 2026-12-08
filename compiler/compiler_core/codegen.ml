type instruction =
  | Clear
  | DrawBlock of string * string * string
  | Load of string * string
  | Add of string * string
  | Subtract of string * string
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

let instruction_to_string = function
  | Clear -> "CLS"
  | DrawBlock (x, y, h) -> Printf.sprintf "DRW %s, %s, %s" x y h
  | Load (register, value) -> Printf.sprintf "LD %s, %s" register value
  | Add (register, value) -> Printf.sprintf "ADD %s, %s" register value
  | Subtract (register, value) -> Printf.sprintf "SUB %s, %s" register value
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

let rec generate_expression state depth = function
  | Ast.Integer num -> [ Load ("V0", string_of_int num) ]
  | Ast.Variable name -> [ Load ("I", "var_" ^ name); Load ("V0", "[I]") ]
  | Ast.Add (left, Ast.Integer num) ->
      generate_expression state depth left @ [ Add ("V0", string_of_int num) ]
  | Ast.Add (left, Ast.Variable name) ->
      generate_expression state depth left
      @ [ Load ("V1", "V0") ]
      @ generate_expression state depth (Ast.Variable name)
      @ [ Add ("V0", "V1") ]
  | Ast.Add (left, right) ->
      generate_saved_operands state depth left right @ [ Add ("V0", "V1") ]
  | Ast.Subtract (left, right) ->
      generate_saved_operands state depth left right @ [ Subtract ("V0", "V1") ]

(* Leave the left result in V0 and the right result in V1. *)
and generate_saved_operands state depth left right =
  state.temporary_slot_count <- max state.temporary_slot_count (depth + 1);
  let slot = temporary_label depth in
  generate_expression state depth left
  @ [ Load ("I", slot); Load ("[I]", "V0") ]
  @ generate_expression state (depth + 1) right
  @ [ Load ("V1", "V0"); Load ("I", slot); Load ("V0", "[I]") ]

let generate_condition state = function
  | Ast.Equals (left, Ast.Integer value) ->
      generate_expression state 0 left
      @ [ SkipEqual ("V0", string_of_int value) ]
  | Ast.Equals (left, right) ->
      generate_saved_operands state 0 left right @ [ SkipEqual ("V0", "V1") ]
  | Ast.NotEquals (left, Ast.Integer value) ->
      generate_expression state 0 left
      @ [ SkipNotEqual ("V0", string_of_int value) ]
  | Ast.NotEquals (left, right) ->
      generate_saved_operands state 0 left right @ [ SkipNotEqual ("V0", "V1") ]
  | Ast.Predicate ("key_down", [ key ]) ->
      generate_expression state 0 key @ [ SkipKeyDown "V0" ]
  | Ast.Predicate (name, _) -> invalid_arg ("Invalid predicate: " ^ name)

let generate_call state name arguments =
  match (name, arguments) with
  | "clear", [] -> [ Clear ]
  | "draw_block", [ x; y ] ->
      generate_saved_operands state 0 x y
      @ [ Load ("I", "block_sprite"); DrawBlock ("V0", "V1", "4") ]
  | "wait_ticks", [ ticks ] ->
      let loop = fresh_label state "wait_loop" in
      generate_expression state 0 ticks
      @ [
          Load ("DT", "V0");
          Label loop;
          Load ("V0", "DT");
          SkipEqual ("V0", "0");
          Jump loop;
        ]
  | ("clear" | "draw_block" | "wait_ticks"), _ ->
      invalid_arg ("Invalid arguments for procedure: " ^ name)
  | name, [] -> [ Call (procedure_label name) ]
  | _ -> invalid_arg ("Invalid arguments for procedure: " ^ name)

let rec generate_statement state loop_exit = function
  | Ast.Break -> (
      match loop_exit with
      | Some label -> [ Jump label ]
      | None -> invalid_arg "break is only allowed inside a loop")
  | Ast.Call (name, arguments) -> generate_call state name arguments
  | Ast.Assign (name, expression) | Ast.Let (name, expression) ->
      let label = "var_" ^ name in
      generate_expression state 0 expression
      @ [ Load ("I", label); Load ("[I]", "V0") ]
  | Ast.If (condition, then_body, else_body) -> (
      let end_label = fresh_label state "if_end" in
      let generate_body =
        List.concat_map (generate_statement state loop_exit)
      in
      let condition_code = generate_condition state condition in
      match else_body with
      | [] ->
          condition_code @ [ Jump end_label ] @ generate_body then_body
          @ [ Label end_label ]
      | _ ->
          let else_label = fresh_label state "if_end" in
          let then_code = generate_body then_body in
          let else_code = generate_body else_body in
          condition_code @ [ Jump else_label ] @ then_code
          @ [ Jump end_label; Label else_label ]
          @ else_code @ [ Label end_label ])
  | Ast.Loop body ->
      let loop_label = fresh_label state "loop_start" in
      let end_label = fresh_label state "loop_end" in
      [ Label loop_label ]
      @ List.concat_map (generate_statement state (Some end_label)) body
      @ [ Jump loop_label; Label end_label ]
  | Ast.While (condition, body) ->
      let start_label = fresh_label state "while_start" in
      let end_label = fresh_label state "while_end" in
      [ Label start_label ]
      @ generate_condition state condition
      @ [ Jump end_label ]
      @ List.concat_map (generate_statement state (Some end_label)) body
      @ [ Jump start_label; Label end_label ]
  | Ast.Function _ ->
      invalid_arg "Procedure definitions must be at the top level"

let generate_storage = function
  | Ast.Let (name, _) -> Some (Storage ("var_" ^ name, "0"))
  | Ast.Assign _ | Ast.Call _ | Ast.If _ | Ast.Loop _ | Ast.While _ | Ast.Break
  | Ast.Function _ ->
      None

let generate program =
  let state = { next_label = 0; temporary_slot_count = 0 } in
  let code, procedures =
    List.partition_map
      (function
        | Ast.Function (name, body) ->
            Either.Right
              ([ Label (procedure_label name) ]
              @ List.concat_map (generate_statement state None) body
              @ [ Return ])
        | statement -> Either.Left (generate_statement state None statement))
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
      List.filter_map generate_storage program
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
