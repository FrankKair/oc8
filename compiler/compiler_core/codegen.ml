open Chip8_isa
open Register
open Instruction

type generated_program = {
  code : Assembly.program;
  procedures : Assembly.program;
  storage : Assembly.program;
}

type generation_state = {
  mutable next_label : int;
  mutable temporary_slot_count : int;
}

type generation_context = {
  state : generation_state;
  variable_label : string -> string;
}

let fresh_label state prefix =
  let label = prefix ^ "_" ^ string_of_int state.next_label in
  state.next_label <- state.next_label + 1;
  label

let temporary_label depth = "temp_" ^ string_of_int depth
let procedure_label name = "fn_" ^ name
let global_label name = "var_" ^ name
let array_label name = "array_" ^ name
let parameter_label name index = "param_" ^ name ^ "_" ^ string_of_int index
let emit instruction = Assembly.Instruction instruction

let bitwise_instruction operator x y =
  match operator with
  | Ast.And -> And (x, y)
  | Ast.Or -> Or (x, y)
  | Ast.Xor -> Xor (x, y)
  | Ast.ShiftLeft -> ShiftLeft (x, y)
  | Ast.ShiftRight -> ShiftRight (x, y)

let storage name bytes = [ Assembly.Define_label name; Assembly.Bytes bytes ]

let generate_array_address name index_register =
  [
    emit (LoadIndex (Assembly.Label (array_label name)));
    emit (AddIndex index_register);
  ]

let rec generate_expression context depth = function
  | Ast.Integer num -> [ emit (Load (V0, num)) ]
  | Ast.Variable name ->
      [
        emit (LoadIndex (Assembly.Label (context.variable_label name)));
        emit (LoadRegisters V0);
      ]
  | Ast.Add (left, Ast.Integer num) ->
      generate_expression context depth left @ [ emit (Add (V0, num)) ]
  | Ast.Add (left, Ast.Variable name) ->
      generate_expression context depth left
      @ [ emit (LoadRegister (V1, V0)) ]
      @ generate_expression context depth (Ast.Variable name)
      @ [ emit (AddRegister (V0, V1)) ]
  | Ast.Add (left, right) ->
      generate_saved_operands context depth left right
      @ [ emit (AddRegister (V0, V1)) ]
  | Ast.Subtract (left, right) ->
      generate_saved_operands context depth left right @ [ emit (Sub (V0, V1)) ]
  | Ast.Bitwise (((Ast.ShiftLeft | Ast.ShiftRight) as operator), value, count)
    ->
      generate_shift context depth operator value count
  | Ast.Bitwise (operator, left, Ast.Integer right) ->
      generate_expression context depth left
      @ [ emit (Load (V1, right)); emit (bitwise_instruction operator V0 V1) ]
  | Ast.Bitwise (operator, left, right) ->
      generate_saved_operands context depth left right
      @ [ emit (bitwise_instruction operator V0 V1) ]
  | Ast.ValueCall (Builtin.Random, Ast.Integer mask) ->
      [ emit (Random (V0, mask)) ]
  | Ast.ValueCall (Builtin.Random, mask) ->
      generate_expression context depth mask
      @ [ emit (Random (V1, 255)); emit (And (V0, V1)) ]
  | Ast.ArrayRead (name, index) ->
      generate_expression context depth index
      @ generate_array_address name V0
      @ [ emit (LoadRegisters V0) ]

(* Leave the left result in V0 and the right result in V1. *)
and generate_saved_operands context depth left right =
  let state = context.state in
  state.temporary_slot_count <- max state.temporary_slot_count (depth + 1);
  let slot = temporary_label depth in
  generate_expression context depth left
  @ [ emit (LoadIndex (Assembly.Label slot)); emit (StoreRegisters V0) ]
  @ generate_expression context (depth + 1) right
  @ [
      emit (LoadRegister (V1, V0));
      emit (LoadIndex (Assembly.Label slot));
      emit (LoadRegisters V0);
    ]

and generate_shift context depth operator value count =
  let shift_once = emit (bitwise_instruction operator V0 V0) in
  match count with
  | Ast.Integer count ->
      let shifts =
        if count >= 8 then [ emit (Load (V0, 0)) ]
        else List.init count (fun _ -> shift_once)
      in
      generate_expression context depth value @ shifts
  | _ ->
      let operands = generate_saved_operands context depth value count in
      let start_label = fresh_label context.state "shift_loop" in
      let end_label = fresh_label context.state "shift_end" in
      operands
      @ [
          Assembly.Define_label start_label;
          emit (SkipIfNotEqual (V1, 0));
          emit (Jump (Assembly.Label end_label));
          emit (SkipIfNotEqual (V0, 0));
          emit (Jump (Assembly.Label end_label));
          shift_once;
          emit (Add (V1, 255));
          emit (Jump (Assembly.Label start_label));
          Assembly.Define_label end_label;
        ]

let generate_condition context = function
  | Ast.Equals (left, Ast.Integer value) ->
      generate_expression context 0 left @ [ emit (SkipIfEqual (V0, value)) ]
  | Ast.Equals (left, right) ->
      generate_saved_operands context 0 left right
      @ [ emit (SkipIfRegisterEqual (V0, V1)) ]
  | Ast.NotEquals (left, Ast.Integer value) ->
      generate_expression context 0 left @ [ emit (SkipIfNotEqual (V0, value)) ]
  | Ast.NotEquals (left, right) ->
      generate_saved_operands context 0 left right
      @ [ emit (SkipIfRegisterNotEqual (V0, V1)) ]
  | Ast.Predicate (name, arguments) -> (
      match (Builtin.find_predicate name, arguments) with
      | Some Builtin.KeyDown, [ key ] ->
          generate_expression context 0 key @ [ emit (SkipIfKeyPressed V0) ]
      | Some Builtin.DelayActive, [] ->
          [ emit (ReadDelayTimer V0); emit (SkipIfNotEqual (V0, 0)) ]
      | _ -> invalid_arg ("Invalid predicate: " ^ name))

let generate_call context name arguments =
  match (Builtin.find_procedure name, arguments) with
  | Some Builtin.Clear, [] -> [ emit Cls ]
  | Some Builtin.DrawBlock, [ x; y ] ->
      generate_saved_operands context 0 x y
      @ [
          emit (LoadIndex (Assembly.Label "block_sprite"));
          emit (Draw (V0, V1, 4));
        ]
  | Some Builtin.SetDelay, [ ticks ] ->
      generate_expression context 0 ticks @ [ emit (SetDelayTimer V0) ]
  | Some Builtin.WaitTicks, [ ticks ] ->
      let loop = fresh_label context.state "wait_loop" in
      generate_expression context 0 ticks
      @ [
          emit (SetDelayTimer V0);
          Assembly.Define_label loop;
          emit (ReadDelayTimer V0);
          emit (SkipIfEqual (V0, 0));
          emit (Jump (Assembly.Label loop));
        ]
  | Some _, _ -> invalid_arg ("Invalid arguments for procedure: " ^ name)
  | None, arguments ->
      let stores =
        List.mapi
          (fun index argument ->
            generate_expression context 0 argument
            @ [
                emit (LoadIndex (Assembly.Label (parameter_label name index)));
                emit (StoreRegisters V0);
              ])
          arguments
      in
      List.concat stores
      @ [ emit (Call (Assembly.Label (procedure_label name))) ]

let rec generate_statement context loop_exit = function
  | Ast.Break -> (
      match loop_exit with
      | Some label -> [ emit (Jump (Assembly.Label label)) ]
      | None -> invalid_arg "break is only allowed inside a loop")
  | Ast.Call (name, arguments) -> generate_call context name arguments
  | Ast.Assign (name, expression) | Ast.Let (name, expression) ->
      let label = context.variable_label name in
      generate_expression context 0 expression
      @ [ emit (LoadIndex (Assembly.Label label)); emit (StoreRegisters V0) ]
  | Ast.If (condition, then_body, else_body) -> (
      let end_label = fresh_label context.state "if_end" in
      let generate_body =
        List.concat_map (generate_statement context loop_exit)
      in
      let condition_code = generate_condition context condition in
      match else_body with
      | [] ->
          condition_code
          @ [ emit (Jump (Assembly.Label end_label)) ]
          @ generate_body then_body
          @ [ Assembly.Define_label end_label ]
      | _ ->
          let else_label = fresh_label context.state "if_end" in
          let then_code = generate_body then_body in
          let else_code = generate_body else_body in
          condition_code
          @ [ emit (Jump (Assembly.Label else_label)) ]
          @ then_code
          @ [
              emit (Jump (Assembly.Label end_label));
              Assembly.Define_label else_label;
            ]
          @ else_code
          @ [ Assembly.Define_label end_label ])
  | Ast.Loop body ->
      let loop_label = fresh_label context.state "loop_start" in
      let end_label = fresh_label context.state "loop_end" in
      [ Assembly.Define_label loop_label ]
      @ List.concat_map (generate_statement context (Some end_label)) body
      @ [
          emit (Jump (Assembly.Label loop_label));
          Assembly.Define_label end_label;
        ]
  | Ast.While (condition, body) ->
      let start_label = fresh_label context.state "while_start" in
      let end_label = fresh_label context.state "while_end" in
      [ Assembly.Define_label start_label ]
      @ generate_condition context condition
      @ [ emit (Jump (Assembly.Label end_label)) ]
      @ List.concat_map (generate_statement context (Some end_label)) body
      @ [
          emit (Jump (Assembly.Label start_label));
          Assembly.Define_label end_label;
        ]
  | Ast.Function _ ->
      invalid_arg "Procedure definitions must be at the top level"
  | Ast.LetArray _ -> []
  | Ast.ArrayWrite (name, Ast.Integer index, expression) ->
      generate_expression context 0 expression
      @ [ emit (Load (V1, index)) ]
      @ generate_array_address name V1
      @ [ emit (StoreRegisters V0) ]
  | Ast.ArrayWrite (name, index, Ast.Integer value) ->
      generate_expression context 0 index
      @ generate_array_address name V0
      @ [ emit (Load (V0, value)); emit (StoreRegisters V0) ]
  | Ast.ArrayWrite (name, index, expression) ->
      generate_saved_operands context 0 index expression
      @ generate_array_address name V0
      @ [ emit (LoadRegister (V0, V1)); emit (StoreRegisters V0) ]

let generate_storage = function
  | Ast.Let (name, _) -> storage (global_label name) [ 0 ]
  | Ast.Function (name, parameters, _) ->
      List.mapi
        (fun index _ -> storage (parameter_label name index) [ 0 ])
        parameters
      |> List.concat
  | Ast.LetArray (name, size) ->
      let bytes = List.init size (fun _ -> 0) in
      storage (array_label name) bytes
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
              ([ Assembly.Define_label (procedure_label name) ]
              @ List.concat_map (generate_statement context None) body
              @ [ emit Return ])
        | statement ->
            Either.Left (generate_statement global_context None statement))
      program
  in
  let code = List.concat code in
  let procedures = List.concat procedures in
  let sprites =
    let draws_block =
      List.exists (function
        | Assembly.Instruction (Draw _) -> true
        | _ -> false)
    in
    if draws_block code || draws_block procedures then
      storage "block_sprite" [ 240; 240; 240; 240 ]
    else []
  in
  {
    code;
    procedures;
    storage =
      List.concat_map generate_storage program
      @ (List.init state.temporary_slot_count (fun depth ->
             storage (temporary_label depth) [ 0 ])
        |> List.concat)
      @ sprites;
  }

let to_program program =
  program.code
  @ [ Assembly.Define_label "stop"; emit (Jump (Assembly.Label "stop")) ]
  @ program.procedures @ program.storage
