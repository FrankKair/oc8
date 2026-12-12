module Variables = Map.Make (String)
module Procedures = Map.Make (String)

type binding = Scalar | Array of int

exception Error of string

let find_binding variables name =
  match Variables.find_opt name variables with
  | Some binding -> binding
  | None -> raise (Error ("Variable does not exist: " ^ name))

let require_scalar variables name =
  match find_binding variables name with
  | Scalar -> ()
  | Array _ -> raise (Error ("Array requires an index: " ^ name))

let check_byte_literal description = function
  | Ast.Integer value when value < 0 || value > 255 ->
      raise (Error (description ^ " must be between 0 and 255"))
  | _ -> ()

let rec check_expression variables = function
  | Ast.Integer _ -> ()
  | Ast.Variable name -> require_scalar variables name
  | Ast.Random mask ->
      check_byte_literal "Random mask" mask;
      check_expression variables mask
  | Ast.Bitwise ((Ast.ShiftLeft | Ast.ShiftRight), value, count) ->
      check_byte_literal "Shift count" count;
      check_expression variables value;
      check_expression variables count
  | Ast.Add (left, right)
  | Ast.Subtract (left, right)
  | Ast.Bitwise (_, left, right) ->
      check_expression variables left;
      check_expression variables right
  | Ast.ArrayRead (name, index) -> check_array_index variables name index

and check_array_index variables name index =
  match find_binding variables name with
  | Scalar -> raise (Error ("Cannot index scalar variable: " ^ name))
  | Array size -> (
      match index with
      | Ast.Integer offset when offset < 0 || offset >= size ->
          raise
            (Error
               (Printf.sprintf "Index %d out of bounds for array %s of size %d"
                  offset name size))
      | _ -> check_expression variables index)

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
  | Ast.Predicate ("delay_active", []) -> ()
  | Ast.Predicate ("delay_active", _) ->
      raise (Error "delay_active expects no arguments")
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
  | "set_delay", [ ticks ] -> check_expression variables ticks
  | "set_delay", _ -> raise (Error "set_delay expects one argument")
  | name, arguments -> (
      match Procedures.find_opt name procedures with
      | None -> raise (Error ("Unknown procedure: " ^ name))
      | Some arity ->
          let actual = List.length arguments in
          if actual <> arity then
            raise
              (Error
                 (Printf.sprintf "%s expects %d argument(s), got %d" name arity
                    actual));
          List.iter (check_expression variables) arguments)

let rec check_statement ~procedures ~in_loop variables = function
  | Ast.Let (name, init) ->
      if Variables.mem name variables then
        raise (Error ("Variable already exists: " ^ name));
      check_expression variables init;
      Variables.add name Scalar variables
  | Ast.LetArray (name, size) ->
      if Variables.mem name variables then
        raise (Error ("Variable already exists: " ^ name));
      if size > 256 || size < 1 then
        raise
          (Error
             (Printf.sprintf "Array %s has size %d, expected 1 to 256" name size));
      Variables.add name (Array size) variables
  | Ast.Assign (name, expression) ->
      require_scalar variables name;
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
  | Ast.ArrayWrite (name, index, expr) ->
      check_array_index variables name index;
      check_expression variables expr;
      variables

and check_body ~procedures ~in_loop variables body =
  List.iter
    (function
      | Ast.Let _ | Ast.LetArray _ ->
          raise (Error "Declarations inside blocks are not supported")
      | statement ->
          ignore (check_statement ~procedures ~in_loop variables statement))
    body

let check program =
  let check_top_level (variables, procedures) = function
    | Ast.Function (name, parameters, body) ->
        if
          List.mem name
            [
              "clear";
              "draw_block";
              "wait_ticks";
              "key_down";
              "set_delay";
              "delay_active";
            ]
        then raise (Error ("Procedure name is reserved: " ^ name));
        if Procedures.mem name procedures then
          raise (Error ("Procedure already exists: " ^ name));
        let parameter_bindings =
          List.fold_left
            (fun seen parameter ->
              if Variables.mem parameter seen then
                raise (Error ("Duplicate parameter: " ^ parameter));
              Variables.add parameter Scalar seen)
            Variables.empty parameters
        in
        let body_variables =
          Variables.union
            (fun _ _ parameter -> Some parameter)
            variables parameter_bindings
        in
        check_body ~procedures ~in_loop:false body_variables body;
        (variables, Procedures.add name (List.length parameters) procedures)
    | statement ->
        ( check_statement ~procedures ~in_loop:false variables statement,
          procedures )
  in
  ignore
    (List.fold_left check_top_level (Variables.empty, Procedures.empty) program)
