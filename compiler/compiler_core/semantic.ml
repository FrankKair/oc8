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
  | Ast.Subtract (left, right) ->
      check_expression names left;
      check_expression names right

let check_condition names = function
  | Ast.Equals (left, right) ->
      check_expression names left;
      check_expression names right
  | Ast.NotEquals (left, right) ->
      check_expression names left;
      check_expression names right
  | Ast.Predicate ("key_down", [ key ]) -> check_expression names key
  | Ast.Predicate ("key_down", _) ->
      raise (Error "key_down expects one argument")
  | Ast.Predicate (name, _) -> raise (Error ("Unknown predicate: " ^ name))

let rec check_statement names = function
  | Ast.Let (name, init) ->
      if Names.mem name names then
        raise (Error ("Variable already exists: " ^ name));
      check_expression names init;
      Names.add name names
  | Ast.Assign (name, expression) ->
      required_declared names name;
      check_expression names expression;
      names
  | Ast.Call ("clear", []) -> names
  | Ast.Call ("clear", _) -> raise (Error "clear expects no arguments")
  | Ast.Call ("draw_block", [ x; y ]) ->
      check_expression names x;
      check_expression names y;
      names
  | Ast.Call ("draw_block", _) ->
      raise (Error "draw_block expects two arguments")
  | Ast.Call ("wait_ticks", [ ticks ]) ->
      check_expression names ticks;
      names
  | Ast.Call ("wait_ticks", _) ->
      raise (Error "wait_ticks expects one argument")
  | Ast.Call (name, _) -> raise (Error ("Unknown procedure: " ^ name))
  | Ast.If (condition, then_body, else_body) ->
      check_condition names condition;
      check_body names then_body;
      check_body names else_body;
      names
  | Ast.While (condition, body) ->
      check_condition names condition;
      check_body names body;
      names
  | Ast.Loop body ->
      check_body names body;
      names

and check_body names body =
  List.iter
    (function
      | Ast.Let _ ->
          raise (Error "Declarations inside blocks are not supported")
      | statement -> ignore (check_statement names statement))
    body

let check program = ignore (List.fold_left check_statement Names.empty program)
