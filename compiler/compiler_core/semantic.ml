module Names = Set.Make (String)

exception Error of string

let required_declared variables name =
  if not (Names.mem name variables) then
    raise (Error ("Variable does not exist: " ^ name))

let rec check_expression variables = function
  | Ast.Integer _ -> ()
  | Ast.Variable name -> required_declared variables name
  | Ast.Add (left, right) | Ast.Subtract (left, right) ->
      check_expression variables left;
      check_expression variables right

let check_condition variables = function
  | Ast.Equals (left, right) ->
      check_expression variables left;
      check_expression variables right
  | Ast.NotEquals (left, right) ->
      check_expression variables left;
      check_expression variables right
  | Ast.Predicate ("key_down", [ key ]) -> check_expression variables key
  | Ast.Predicate ("key_down", _) ->
      raise (Error "key_down expects one argument")
  | Ast.Predicate (name, _) -> raise (Error ("Unknown predicate: " ^ name))

let check_call ~procedures variables name arguments =
  match (name, arguments) with
  | "clear", [] -> ()
  | "clear", _ -> raise (Error "clear expects no arguments")
  | "draw_block", [ x; y ] ->
      check_expression variables x;
      check_expression variables y
  | "draw_block", _ -> raise (Error "draw_block expects two arguments")
  | "wait_ticks", [ ticks ] -> check_expression variables ticks
  | "wait_ticks", _ -> raise (Error "wait_ticks expects one argument")
  | name, [] when Names.mem name procedures -> ()
  | name, _ when Names.mem name procedures ->
      raise (Error (name ^ " expects no arguments"))
  | name, _ -> raise (Error ("Unknown procedure: " ^ name))

let rec check_statement ~procedures ~in_loop variables = function
  | Ast.Let (name, init) ->
      if Names.mem name variables then
        raise (Error ("Variable already exists: " ^ name));
      check_expression variables init;
      Names.add name variables
  | Ast.Assign (name, expression) ->
      required_declared variables name;
      check_expression variables expression;
      variables
  | Ast.Call (name, arguments) ->
      check_call ~procedures variables name arguments;
      variables
  | Ast.If (condition, then_body, else_body) ->
      check_condition variables condition;
      check_body ~procedures ~in_loop variables then_body;
      check_body ~procedures ~in_loop variables else_body;
      variables
  | Ast.While (condition, body) ->
      check_condition variables condition;
      check_body ~procedures ~in_loop:true variables body;
      variables
  | Ast.Loop body ->
      check_body ~procedures ~in_loop:true variables body;
      variables
  | Ast.Break ->
      if not in_loop then raise (Error "break is only allowed inside a loop");
      variables
  | Ast.Function _ ->
      raise (Error "Procedure definitions must be at the top level")

and check_body ~procedures ~in_loop variables body =
  List.iter
    (function
      | Ast.Let _ ->
          raise (Error "Declarations inside blocks are not supported")
      | statement ->
          ignore (check_statement ~procedures ~in_loop variables statement))
    body

let check program =
  let check_top_level (variables, procedures) = function
    | Ast.Function (name, body) ->
        if List.mem name [ "clear"; "draw_block"; "wait_ticks"; "key_down" ]
        then raise (Error ("Procedure name is reserved: " ^ name));
        if Names.mem name procedures then
          raise (Error ("Procedure already exists: " ^ name));
        check_body ~procedures ~in_loop:false variables body;
        (variables, Names.add name procedures)
    | statement ->
        ( check_statement ~procedures ~in_loop:false variables statement,
          procedures )
  in
  ignore (List.fold_left check_top_level (Names.empty, Names.empty) program)
