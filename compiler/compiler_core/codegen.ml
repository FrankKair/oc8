type instruction =
  | Load of string * string
  | Add of string * string
  | Storage of string * string

type generated_program = { code : instruction list; storage : instruction list }

let instruction_to_string = function
  | Load (register, value) -> Printf.sprintf "LD %s, %s" register value
  | Add (register, value) -> Printf.sprintf "ADD %s, %s" register value
  | Storage (name, value) -> Printf.sprintf "%s:\n    .byte %s" name value

let rec temporary_slots = function
  | Ast.Integer _ | Ast.Variable _ -> 0
  | Ast.Add (left, (Ast.Integer _ | Ast.Variable _)) -> temporary_slots left
  | Ast.Add (left, right) ->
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
      let slot = "temp_" ^ string_of_int depth in
      generate_expression depth left
      @ [ Load ("I", slot); Load ("[I]", "V0") ]
      @ generate_expression (depth + 1) right
      @ [ Load ("V1", "V0") ]
      @ [ Load ("I", slot); Load ("V0", "[I]") ]
      @ [ Add ("V0", "V1") ]

let generate_statement = function
  | Ast.Assign (name, expression) | Ast.Let (name, expression) ->
      let label = "var_" ^ name in
      generate_expression 0 expression
      @ [ Load ("I", label); Load ("[I]", "V0") ]

let generate_storage = function
  | Ast.Let (name, _) -> Some (Storage ("var_" ^ name, "0"))
  | Ast.Assign _ -> None

let generate program =
  let slot_count =
    List.fold_left
      (fun largest statement ->
        match statement with
        | Ast.Let (_, expression) | Ast.Assign (_, expression) ->
            max largest (temporary_slots expression))
      0 program
  in
  {
    code = List.concat_map generate_statement program;
    storage =
      List.filter_map generate_storage program
      @ List.init slot_count (fun depth ->
          Storage ("temp_" ^ string_of_int depth, "0"));
  }

let to_assembly program =
  List.map instruction_to_string program.code
  @ [ "stop:"; "  JP stop" ]
  @ List.map instruction_to_string program.storage
