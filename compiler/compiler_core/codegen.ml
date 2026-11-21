type instruction = Load of string * string

let instruction_to_string = function
  | Load (register, value) -> Printf.sprintf "LD %s, %s" register value

let generate_expression = function
  | Ast.Integer num -> [ Load ("V0", string_of_int num) ]
  | Ast.Variable _ -> failwith "Variable codegen not implemented"
  | Ast.Add _ -> failwith "Addition codegen not implemented"

let generate_statement = function
  | Ast.Assign (_, _) -> failwith "Assign codegen not implemented"
  | Ast.Let (_, init) -> generate_expression init

let generate (program : Ast.statement list) =
  List.concat_map generate_statement program

let to_assembly (instructions : instruction list) =
  List.map instruction_to_string instructions @ [ "stop:"; "  JP stop" ]
