type instruction =
  | Clear
  | DrawBlock of string * string * string
  | Load of string * string
  | Add of string * string
  | Subtract of string * string
  | SkipEqual of string * string
  | SkipNotEqual of string * string
  | Jump of string
  | Label of string
  | Storage of string * string

type generated_program = { code : instruction list; storage : instruction list }

let instruction_to_string = function
  | Clear -> "CLS"
  | DrawBlock (x, y, h) -> Printf.sprintf "DRW %s, %s, %s" x y h
  | Load (register, value) -> Printf.sprintf "LD %s, %s" register value
  | Add (register, value) -> Printf.sprintf "ADD %s, %s" register value
  | Subtract (register, value) -> Printf.sprintf "SUB %s, %s" register value
  | SkipEqual (register, value) -> Printf.sprintf "SE %s, %s" register value
  | SkipNotEqual (register, value) -> Printf.sprintf "SNE %s, %s" register value
  | Jump target -> Printf.sprintf "JP %s" target
  | Label name -> name ^ ":"
  | Storage (name, value) -> Printf.sprintf "%s:\n    .byte %s" name value

let rec temporary_slots = function
  | Ast.Integer _ | Ast.Variable _ -> 0
  | Ast.Add (left, (Ast.Integer _ | Ast.Variable _)) -> temporary_slots left
  | Ast.Add (left, right) ->
      max (temporary_slots left) (1 + temporary_slots right)
  | Ast.Subtract (left, right) ->
      max (temporary_slots left) (1 + temporary_slots right)

let rec generate_expression depth = function
  | Ast.Integer num -> [ Load ("V0", string_of_int num) ]
  | Ast.Variable name -> [ Load ("I", "var_" ^ name); Load ("V0", "[I]") ]
  | Ast.Add (left, Ast.Integer num) ->
      generate_expression depth left @ [ Add ("V0", string_of_int num) ]
  | Ast.Add (left, Ast.Variable name) ->
      generate_expression depth left
      @ [ Load ("V1", "V0") ]
      @ generate_expression depth (Ast.Variable name)
      @ [ Add ("V0", "V1") ]
  | Ast.Add (left, right) ->
      generate_saved_operands depth left right @ [ Add ("V0", "V1") ]
  | Ast.Subtract (left, right) ->
      generate_saved_operands depth left right @ [ Subtract ("V0", "V1") ]

(* Leave the left result in V0 and the right result in V1. *)
and generate_saved_operands depth left right =
  let slot = "temp_" ^ string_of_int depth in
  generate_expression depth left
  @ [ Load ("I", slot); Load ("[I]", "V0") ]
  @ generate_expression (depth + 1) right
  @ [ Load ("V1", "V0"); Load ("I", slot); Load ("V0", "[I]") ]

let generate_condition = function
  | Ast.Equals (left, Ast.Integer value) ->
      generate_expression 0 left @ [ SkipEqual ("V0", string_of_int value) ]
  | Ast.Equals (left, right) ->
      generate_saved_operands 0 left right @ [ SkipEqual ("V0", "V1") ]
  | Ast.NotEquals (left, Ast.Integer value) ->
      generate_expression 0 left @ [ SkipNotEqual ("V0", string_of_int value) ]
  | Ast.NotEquals (left, right) ->
      generate_saved_operands 0 left right @ [ SkipNotEqual ("V0", "V1") ]

let rec generate_statement fresh_label = function
  | Ast.Call ("clear", []) -> [ Clear ]
  | Ast.Call ("draw_block", [ x; y ]) ->
      generate_saved_operands 0 x y
      @ [ Load ("I", "block_sprite"); DrawBlock ("V0", "V1", "4") ]
  | Ast.Call (name, _) -> invalid_arg ("Unknown procedure: " ^ name)
  | Ast.Assign (name, expression) | Ast.Let (name, expression) ->
      let label = "var_" ^ name in
      generate_expression 0 expression
      @ [ Load ("I", label); Load ("[I]", "V0") ]
  | Ast.If (condition, then_body, else_body) -> (
      let end_label = fresh_label "if_end" in
      let generate_body = List.concat_map (generate_statement fresh_label) in
      let condition_code = generate_condition condition in
      match else_body with
      | [] ->
          condition_code @ [ Jump end_label ] @ generate_body then_body
          @ [ Label end_label ]
      | _ ->
          let else_label = fresh_label "if_end" in
          let then_code = generate_body then_body in
          let else_code = generate_body else_body in
          condition_code @ [ Jump else_label ] @ then_code
          @ [ Jump end_label; Label else_label ]
          @ else_code @ [ Label end_label ])
  | Ast.While (condition, body) ->
      let start_label = fresh_label "while_start" in
      let end_label = fresh_label "while_end" in
      [ Label start_label ]
      @ generate_condition condition
      @ [ Jump end_label ]
      @ List.concat_map (generate_statement fresh_label) body
      @ [ Jump start_label; Label end_label ]

let generate_storage = function
  | Ast.Let (name, _) -> Some (Storage ("var_" ^ name, "0"))
  | Ast.Assign _ | Ast.Call _ | Ast.If _ | Ast.While _ -> None

let condition_slots (Ast.Equals (left, right) | Ast.NotEquals (left, right)) =
  match right with
  | Ast.Integer _ -> temporary_slots left
  | _ -> max (temporary_slots left) (1 + temporary_slots right)

let rec slot_count statements =
  List.fold_left
    (fun largest statement ->
      let needed =
        match statement with
        | Ast.Let (_, expression) | Ast.Assign (_, expression) ->
            temporary_slots expression
        | Ast.Call ("draw_block", [ x; y ]) ->
            max (temporary_slots x) (1 + temporary_slots y)
        | Ast.Call _ -> 0
        | Ast.If (condition, then_body, else_body) ->
            max
              (condition_slots condition)
              (max (slot_count then_body) (slot_count else_body))
        | Ast.While (condition, body) ->
            max (condition_slots condition) (slot_count body)
      in
      max largest needed)
    0 statements

let generate program =
  let next_label = ref 0 in
  let fresh_label prefix =
    let label = prefix ^ "_" ^ string_of_int !next_label in
    incr next_label;
    label
  in
  let code = List.concat_map (generate_statement fresh_label) program in
  let sprites =
    if List.exists (function DrawBlock _ -> true | _ -> false) code then
      [ Storage ("block_sprite", "240, 240, 240, 240") ]
    else []
  in
  {
    code;
    storage =
      List.filter_map generate_storage program
      @ List.init (slot_count program) (fun depth ->
          Storage ("temp_" ^ string_of_int depth, "0"))
      @ sprites;
  }

let to_assembly program =
  List.map instruction_to_string program.code
  @ [ "stop:"; "  JP stop" ]
  @ List.map instruction_to_string program.storage
