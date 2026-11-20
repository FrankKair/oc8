module Names = Set.Make (String)

exception Error of string

let required_declared names name =
  if not (Names.mem name names) then
    raise (Error ("Variable does not exist: " ^ name))

let rec check_expression names = function
  | Ast.Integer _ -> ()
  | Ast.Variable name -> required_declared names name
  | Ast.Add (left, right) ->
      check_expression names left;
      check_expression names right

let check program =
  let check_statement names = function
    | Ast.Let (name, init) ->
        if Names.mem name names then
          raise (Error ("Variable already exists: " ^ name));
        check_expression names init;
        Names.add name names
    | Ast.Assign (name, expression) ->
        required_declared names name;
        check_expression names expression;
        names
  in
  ignore (List.fold_left check_statement Names.empty program)
