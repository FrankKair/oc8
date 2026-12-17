type register =
  | V0
  | V1
  | V2
  | V3
  | V4
  | V5
  | V6
  | V7
  | V8
  | V9
  | VA
  | VB
  | VC
  | VD
  | VE
  | VF

type instruction =
  | Clear
  | DrawBlock of register * register * int
  | LoadImmediate of register * int
  | LoadRegister of register * register
  | LoadIndex of string
  | LoadRegisters of register
  | StoreRegisters of register
  | ReadDelayTimer of register
  | SetDelayTimer of register
  | AddIndex of register
  | AddImmediate of register * int
  | AddRegister of register * register
  | Subtract of register * register
  | Bitwise of Ast.bitwise_operator * register * register
  | Random of register * int
  | SkipEqual of register * int
  | SkipNotEqual of register * int
  | SkipRegisterEqual of register * register
  | SkipRegisterNotEqual of register * register
  | SkipKeyDown of register
  | Jump of string
  | Call of string
  | Return
  | Label of string
  | Storage of string * int list

type generated_program = {
  code : instruction list;
  procedures : instruction list;
  storage : instruction list;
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

let generate_array_address name index_register =
  [ LoadIndex (array_label name); AddIndex index_register ]

let rec generate_expression context depth = function
  | Ast.Integer num -> [ LoadImmediate (V0, num) ]
  | Ast.Variable name ->
      [ LoadIndex (context.variable_label name); LoadRegisters V0 ]
  | Ast.Add (left, Ast.Integer num) ->
      generate_expression context depth left @ [ AddImmediate (V0, num) ]
  | Ast.Add (left, Ast.Variable name) ->
      generate_expression context depth left
      @ [ LoadRegister (V1, V0) ]
      @ generate_expression context depth (Ast.Variable name)
      @ [ AddRegister (V0, V1) ]
  | Ast.Add (left, right) ->
      generate_saved_operands context depth left right
      @ [ AddRegister (V0, V1) ]
  | Ast.Subtract (left, right) ->
      generate_saved_operands context depth left right @ [ Subtract (V0, V1) ]
  | Ast.Bitwise (((Ast.ShiftLeft | Ast.ShiftRight) as operator), value, count)
    ->
      generate_shift context depth operator value count
  | Ast.Bitwise (operator, left, Ast.Integer right) ->
      generate_expression context depth left
      @ [ LoadImmediate (V1, right); Bitwise (operator, V0, V1) ]
  | Ast.Bitwise (operator, left, right) ->
      generate_saved_operands context depth left right
      @ [ Bitwise (operator, V0, V1) ]
  | Ast.ValueCall (Builtin.Random, Ast.Integer mask) -> [ Random (V0, mask) ]
  | Ast.ValueCall (Builtin.Random, mask) ->
      generate_expression context depth mask
      @ [ Random (V1, 255); Bitwise (Ast.And, V0, V1) ]
  | Ast.ArrayRead (name, index) ->
      generate_expression context depth index
      @ generate_array_address name V0
      @ [ LoadRegisters V0 ]

(* Leave the left result in V0 and the right result in V1. *)
and generate_saved_operands context depth left right =
  let state = context.state in
  state.temporary_slot_count <- max state.temporary_slot_count (depth + 1);
  let slot = temporary_label depth in
  generate_expression context depth left
  @ [ LoadIndex slot; StoreRegisters V0 ]
  @ generate_expression context (depth + 1) right
  @ [ LoadRegister (V1, V0); LoadIndex slot; LoadRegisters V0 ]

and generate_shift context depth operator value count =
  let shift_once = Bitwise (operator, V0, V0) in
  match count with
  | Ast.Integer count ->
      let shifts =
        if count >= 8 then [ LoadImmediate (V0, 0) ]
        else List.init count (fun _ -> shift_once)
      in
      generate_expression context depth value @ shifts
  | _ ->
      let operands = generate_saved_operands context depth value count in
      let start_label = fresh_label context.state "shift_loop" in
      let end_label = fresh_label context.state "shift_end" in
      operands
      @ [
          Label start_label;
          SkipNotEqual (V1, 0);
          Jump end_label;
          SkipNotEqual (V0, 0);
          Jump end_label;
          shift_once;
          AddImmediate (V1, 255);
          Jump start_label;
          Label end_label;
        ]

let generate_condition context = function
  | Ast.Equals (left, Ast.Integer value) ->
      generate_expression context 0 left @ [ SkipEqual (V0, value) ]
  | Ast.Equals (left, right) ->
      generate_saved_operands context 0 left right
      @ [ SkipRegisterEqual (V0, V1) ]
  | Ast.NotEquals (left, Ast.Integer value) ->
      generate_expression context 0 left @ [ SkipNotEqual (V0, value) ]
  | Ast.NotEquals (left, right) ->
      generate_saved_operands context 0 left right
      @ [ SkipRegisterNotEqual (V0, V1) ]
  | Ast.Predicate (name, arguments) -> (
      match (Builtin.find_predicate name, arguments) with
      | Some Builtin.KeyDown, [ key ] ->
          generate_expression context 0 key @ [ SkipKeyDown V0 ]
      | Some Builtin.DelayActive, [] ->
          [ ReadDelayTimer V0; SkipNotEqual (V0, 0) ]
      | _ -> invalid_arg ("Invalid predicate: " ^ name))

let generate_call context name arguments =
  match (Builtin.find_procedure name, arguments) with
  | Some Builtin.Clear, [] -> [ Clear ]
  | Some Builtin.DrawBlock, [ x; y ] ->
      generate_saved_operands context 0 x y
      @ [ LoadIndex "block_sprite"; DrawBlock (V0, V1, 4) ]
  | Some Builtin.SetDelay, [ ticks ] ->
      generate_expression context 0 ticks @ [ SetDelayTimer V0 ]
  | Some Builtin.WaitTicks, [ ticks ] ->
      let loop = fresh_label context.state "wait_loop" in
      generate_expression context 0 ticks
      @ [
          SetDelayTimer V0;
          Label loop;
          ReadDelayTimer V0;
          SkipEqual (V0, 0);
          Jump loop;
        ]
  | Some _, _ -> invalid_arg ("Invalid arguments for procedure: " ^ name)
  | None, arguments ->
      let stores =
        List.mapi
          (fun index argument ->
            generate_expression context 0 argument
            @ [ LoadIndex (parameter_label name index); StoreRegisters V0 ])
          arguments
      in
      List.concat stores @ [ Call (procedure_label name) ]

let rec generate_statement context loop_exit = function
  | Ast.Break -> (
      match loop_exit with
      | Some label -> [ Jump label ]
      | None -> invalid_arg "break is only allowed inside a loop")
  | Ast.Call (name, arguments) -> generate_call context name arguments
  | Ast.Assign (name, expression) | Ast.Let (name, expression) ->
      let label = context.variable_label name in
      generate_expression context 0 expression
      @ [ LoadIndex label; StoreRegisters V0 ]
  | Ast.If (condition, then_body, else_body) -> (
      let end_label = fresh_label context.state "if_end" in
      let generate_body =
        List.concat_map (generate_statement context loop_exit)
      in
      let condition_code = generate_condition context condition in
      match else_body with
      | [] ->
          condition_code @ [ Jump end_label ] @ generate_body then_body
          @ [ Label end_label ]
      | _ ->
          let else_label = fresh_label context.state "if_end" in
          let then_code = generate_body then_body in
          let else_code = generate_body else_body in
          condition_code @ [ Jump else_label ] @ then_code
          @ [ Jump end_label; Label else_label ]
          @ else_code @ [ Label end_label ])
  | Ast.Loop body ->
      let loop_label = fresh_label context.state "loop_start" in
      let end_label = fresh_label context.state "loop_end" in
      [ Label loop_label ]
      @ List.concat_map (generate_statement context (Some end_label)) body
      @ [ Jump loop_label; Label end_label ]
  | Ast.While (condition, body) ->
      let start_label = fresh_label context.state "while_start" in
      let end_label = fresh_label context.state "while_end" in
      [ Label start_label ]
      @ generate_condition context condition
      @ [ Jump end_label ]
      @ List.concat_map (generate_statement context (Some end_label)) body
      @ [ Jump start_label; Label end_label ]
  | Ast.Function _ ->
      invalid_arg "Procedure definitions must be at the top level"
  | Ast.LetArray _ -> []
  | Ast.ArrayWrite (name, Ast.Integer index, expression) ->
      generate_expression context 0 expression
      @ [ LoadImmediate (V1, index) ]
      @ generate_array_address name V1
      @ [ StoreRegisters V0 ]
  | Ast.ArrayWrite (name, index, Ast.Integer value) ->
      generate_expression context 0 index
      @ generate_array_address name V0
      @ [ LoadImmediate (V0, value); StoreRegisters V0 ]
  | Ast.ArrayWrite (name, index, expression) ->
      generate_saved_operands context 0 index expression
      @ generate_array_address name V0
      @ [ LoadRegister (V0, V1); StoreRegisters V0 ]

let generate_storage = function
  | Ast.Let (name, _) -> [ Storage (global_label name, [ 0 ]) ]
  | Ast.Function (name, parameters, _) ->
      List.mapi
        (fun index _ -> Storage (parameter_label name index, [ 0 ]))
        parameters
  | Ast.LetArray (name, size) ->
      let bytes = List.init size (fun _ -> 0) in
      [ Storage (array_label name, bytes) ]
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
              ([ Label (procedure_label name) ]
              @ List.concat_map (generate_statement context None) body
              @ [ Return ])
        | statement ->
            Either.Left (generate_statement global_context None statement))
      program
  in
  let code = List.concat code in
  let procedures = List.concat procedures in
  let sprites =
    let draws_block =
      List.exists (function DrawBlock _ -> true | _ -> false)
    in
    if draws_block code || draws_block procedures then
      [ Storage ("block_sprite", [ 240; 240; 240; 240 ]) ]
    else []
  in
  {
    code;
    procedures;
    storage =
      List.concat_map generate_storage program
      @ List.init state.temporary_slot_count (fun depth ->
          Storage (temporary_label depth, [ 0 ]))
      @ sprites;
  }
