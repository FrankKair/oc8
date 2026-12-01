type instruction =
  | Load of string * string
  | Add of string * string
  | Storage of string * string

type generated_program = { code : instruction list; storage : instruction list }

let instruction_to_string = function
  | Load (register, value) -> Printf.sprintf "LD %s, %s" register value
  | Add (register, value) -> Printf.sprintf "ADD %s, %s" register value
  | Storage (name, value) -> Printf.sprintf "%s:\n    .byte %s" name value

let rec generate_expression = function
  | Ast.Integer num -> [ Load ("V0", string_of_int num) ]
  | Ast.Variable name -> [ Load ("I", "var_" ^ name); Load ("V0", "[I]") ]
  | Ast.Add (left, Ast.Integer num) ->
      generate_expression left @ [ Add ("V0", string_of_int num) ]
  | Ast.Add (left, Ast.Variable name) ->
      generate_expression left
      @ [ Load ("V1", "V0") ]
      @ generate_expression (Ast.Variable name)
      @ [ Add ("V0", "V1") ]
  | Ast.Add _ -> failwith "Addition with this right operand not implemented"

let generate_statement = function
  | Ast.Assign (name, expression) | Ast.Let (name, expression) ->
      let label = "var_" ^ name in
      generate_expression expression @ [ Load ("I", label); Load ("[I]", "V0") ]

let generate_storage = function
  | Ast.Let (name, _) -> Some (Storage ("var_" ^ name, "0"))
  | Ast.Assign _ -> None

let generate (program : Ast.statement list) =
  {
    code = List.concat_map generate_statement program;
    storage = List.filter_map generate_storage program;
  }

let to_assembly (program : generated_program) =
  List.map instruction_to_string program.code
  @ [ "stop:"; "  JP stop" ]
  @ List.map instruction_to_string program.storage
