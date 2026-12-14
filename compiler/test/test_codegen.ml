open Compiler_core
open Compiler_test_support

let codegen_initializes_integer_storage () =
  assert (
    Codegen.generate [ Ast.Let ("score", Ast.Integer 10) ]
    = {
        code =
          [
            Codegen.LoadImmediate (V0, 10);
            Codegen.LoadIndex "var_score";
            Codegen.StoreRegisters V0;
          ];
        procedures = [];
        storage = [ Codegen.Storage ("var_score", [ 0 ]) ];
      })

let codegen_assignment_reuses_storage () =
  assert (
    Codegen.generate
      [
        Ast.Let ("score", Ast.Integer 10); Ast.Assign ("score", Ast.Integer 11);
      ]
    = {
        code =
          [
            Codegen.LoadImmediate (V0, 10);
            Codegen.LoadIndex "var_score";
            Codegen.StoreRegisters V0;
            Codegen.LoadImmediate (V0, 11);
            Codegen.LoadIndex "var_score";
            Codegen.StoreRegisters V0;
          ];
        procedures = [];
        storage = [ Codegen.Storage ("var_score", [ 0 ]) ];
      })

(* A different initializer leaves 99 in V0, so copying score must reload it. *)
let codegen_initializes_from_variable_storage () =
  assert (
    Codegen.generate
      [
        Ast.Let ("score", Ast.Integer 10);
        Ast.Let ("other", Ast.Integer 99);
        Ast.Let ("copy", Ast.Variable "score");
      ]
    = {
        code =
          [
            Codegen.LoadImmediate (V0, 10);
            Codegen.LoadIndex "var_score";
            Codegen.StoreRegisters V0;
            Codegen.LoadImmediate (V0, 99);
            Codegen.LoadIndex "var_other";
            Codegen.StoreRegisters V0;
            Codegen.LoadIndex "var_score";
            Codegen.LoadRegisters V0;
            Codegen.LoadIndex "var_copy";
            Codegen.StoreRegisters V0;
          ];
        procedures = [];
        storage =
          [
            Codegen.Storage ("var_score", [ 0 ]);
            Codegen.Storage ("var_other", [ 0 ]);
            Codegen.Storage ("var_copy", [ 0 ]);
          ];
      })

let codegen_adds_integer_to_variable () =
  assert (
    Codegen.generate
      [
        Ast.Let ("score", Ast.Integer 10);
        Ast.Assign ("score", Ast.Add (Ast.Variable "score", Ast.Integer 1));
      ]
    = {
        code =
          [
            Codegen.LoadImmediate (V0, 10);
            Codegen.LoadIndex "var_score";
            Codegen.StoreRegisters V0;
            Codegen.LoadIndex "var_score";
            Codegen.LoadRegisters V0;
            Codegen.AddImmediate (V0, 1);
            Codegen.LoadIndex "var_score";
            Codegen.StoreRegisters V0;
          ];
        procedures = [];
        storage = [ Codegen.Storage ("var_score", [ 0 ]) ];
      })

let codegen_adds_two_variables () =
  assert (
    Codegen.generate
      [
        Ast.Let ("score", Ast.Integer 10);
        Ast.Let ("bonus", Ast.Integer 5);
        Ast.Let ("total", Ast.Add (Ast.Variable "score", Ast.Variable "bonus"));
      ]
    = {
        code =
          [
            Codegen.LoadImmediate (V0, 10);
            Codegen.LoadIndex "var_score";
            Codegen.StoreRegisters V0;
            Codegen.LoadImmediate (V0, 5);
            Codegen.LoadIndex "var_bonus";
            Codegen.StoreRegisters V0;
            Codegen.LoadIndex "var_score";
            Codegen.LoadRegisters V0;
            Codegen.LoadRegister (V1, V0);
            Codegen.LoadIndex "var_bonus";
            Codegen.LoadRegisters V0;
            Codegen.AddRegister (V0, V1);
            Codegen.LoadIndex "var_total";
            Codegen.StoreRegisters V0;
          ];
        procedures = [];
        storage =
          [
            Codegen.Storage ("var_score", [ 0 ]);
            Codegen.Storage ("var_bonus", [ 0 ]);
            Codegen.Storage ("var_total", [ 0 ]);
          ];
      })

let codegen_preserves_left_operand () =
  assert (
    Codegen.generate
      [
        Ast.Let ("a", Ast.Integer 1);
        Ast.Let ("b", Ast.Integer 2);
        Ast.Let ("c", Ast.Integer 3);
        Ast.Let
          ( "total",
            Ast.Add
              (Ast.Variable "a", Ast.Add (Ast.Variable "b", Ast.Variable "c"))
          );
      ]
    = {
        code =
          [
            Codegen.LoadImmediate (V0, 1);
            Codegen.LoadIndex "var_a";
            Codegen.StoreRegisters V0;
            Codegen.LoadImmediate (V0, 2);
            Codegen.LoadIndex "var_b";
            Codegen.StoreRegisters V0;
            Codegen.LoadImmediate (V0, 3);
            Codegen.LoadIndex "var_c";
            Codegen.StoreRegisters V0;
            (* Read a and save it. *)
            Codegen.LoadIndex "var_a";
            Codegen.LoadRegisters V0;
            Codegen.LoadIndex "temp_0";
            Codegen.StoreRegisters V0;
            (* Calculate b + c using the variable-addition branch. *)
            Codegen.LoadIndex "var_b";
            Codegen.LoadRegisters V0;
            Codegen.LoadRegister (V1, V0);
            Codegen.LoadIndex "var_c";
            Codegen.LoadRegisters V0;
            Codegen.AddRegister (V0, V1);
            (* Save the 5 in V1, reload the 1 into V0, then add. *)
            Codegen.LoadRegister (V1, V0);
            Codegen.LoadIndex "temp_0";
            Codegen.LoadRegisters V0;
            Codegen.AddRegister (V0, V1);
            (* Store the 6 in total. *)
            Codegen.LoadIndex "var_total";
            Codegen.StoreRegisters V0;
          ];
        procedures = [];
        storage =
          [
            Codegen.Storage ("var_a", [ 0 ]);
            Codegen.Storage ("var_b", [ 0 ]);
            Codegen.Storage ("var_c", [ 0 ]);
            Codegen.Storage ("var_total", [ 0 ]);
            Codegen.Storage ("temp_0", [ 0 ]);
          ];
      })

let codegen_skips_if_body_on_unequal_literal () =
  let program = parse "if score == 10 then\nscore = 11\nend\n" in
  let generated = Codegen.generate program in
  assert (generated.storage = []);
  assert (
    generated.code
    = [
        Codegen.LoadIndex "var_score";
        Codegen.LoadRegisters V0;
        Codegen.SkipEqual (V0, 10);
        Codegen.Jump "if_end_0";
        Codegen.LoadImmediate (V0, 11);
        Codegen.LoadIndex "var_score";
        Codegen.StoreRegisters V0;
        Codegen.Label "if_end_0";
      ])

let codegen_compares_variables_and_branches () =
  let program =
    parse "if score == bonus then\nscore = 11\nelse\nscore = 9\nend\n"
  in
  let generated = Codegen.generate program in
  assert (generated.storage = [ Codegen.Storage ("temp_0", [ 0 ]) ]);
  assert (
    Assembly_printer.to_assembly generated
    = [
        "    LD I, var_score";
        "    LD V0, [I]";
        "    LD I, temp_0";
        "    LD [I], V0";
        "    LD I, var_bonus";
        "    LD V0, [I]";
        "    LD V1, V0";
        "    LD I, temp_0";
        "    LD V0, [I]";
        "    SE V0, V1";
        "    JP if_end_1";
        "    LD V0, 11";
        "    LD I, var_score";
        "    LD [I], V0";
        "    JP if_end_0";
        "";
        "if_end_1:";
        "    LD V0, 9";
        "    LD I, var_score";
        "    LD [I], V0";
        "";
        "if_end_0:";
        "";
        "stop:";
        "    JP stop";
        "";
        "temp_0:\n    .byte 0";
      ])

let codegen_rechecks_while_condition () =
  let program = parse "while score == 10 do\nscore = 11\nend\n" in
  Semantic.check (Ast.Let ("score", Ast.Integer 10) :: program);
  let generated = Codegen.generate program in
  assert (generated.storage = []);
  assert (
    generated.code
    = [
        Codegen.Label "while_start_0";
        Codegen.LoadIndex "var_score";
        Codegen.LoadRegisters V0;
        Codegen.SkipEqual (V0, 10);
        Codegen.Jump "while_end_1";
        Codegen.LoadImmediate (V0, 11);
        Codegen.LoadIndex "var_score";
        Codegen.StoreRegisters V0;
        Codegen.Jump "while_start_0";
        Codegen.Label "while_end_1";
      ])

let codegen_emits_sne_with_literal () =
  let program =
    parse "let score = 0\nwhile score != 3 do\nscore = score + 1\nend\n"
  in
  Semantic.check program;
  let generated = Codegen.generate program in
  assert (List.mem (Codegen.SkipNotEqual (V0, 3)) generated.code);
  assert (generated.storage = [ Codegen.Storage ("var_score", [ 0 ]) ])

let codegen_preserves_subtraction_operand_order () =
  let open Codegen in
  let generated = generate (parse "let result = 7 - 2") in
  assert (
    generated.code
    = [
        LoadImmediate (V0, 7);
        LoadIndex "temp_0";
        StoreRegisters V0;
        LoadImmediate (V0, 2);
        LoadRegister (V1, V0);
        LoadIndex "temp_0";
        LoadRegisters V0;
        Subtract (V0, V1);
        LoadIndex "var_result";
        StoreRegisters V0;
      ]);
  assert (
    generated.storage
    = [ Storage ("var_result", [ 0 ]); Storage ("temp_0", [ 0 ]) ])

let codegen_reserves_separate_slots_for_nested_subtraction () =
  let open Codegen in
  let generated = generate (parse "let result = 7 - (2 - 1)") in
  assert (
    generated.storage
    = [
        Storage ("var_result", [ 0 ]);
        Storage ("temp_0", [ 0 ]);
        Storage ("temp_1", [ 0 ]);
      ]);
  let temporary_addresses =
    List.filter_map
      (function
        | LoadIndex label when String.starts_with ~prefix:"temp_" label ->
            Some label
        | _ -> None)
      generated.code
  in
  assert (temporary_addresses = [ "temp_0"; "temp_1"; "temp_1"; "temp_0" ])

let codegen_emits_cls_for_clear () =
  let program = parse "clear()\n" in
  Semantic.check program;
  let generated = Codegen.generate program in
  assert (generated.storage = []);
  assert (
    Assembly_printer.to_assembly generated
    = [ "    CLS"; ""; "stop:"; "    JP stop" ])

let codegen_draws_block_with_expression_coordinates () =
  let program = parse "clear()\ndraw_block(24, 13 - 1)\n" in
  Semantic.check program;
  let generated = Codegen.generate program in
  assert (List.mem "    DRW V0, V1, 4" (Assembly_printer.to_assembly generated));
  assert (
    generated.storage
    = [
        Codegen.Storage ("temp_0", [ 0 ]);
        Codegen.Storage ("temp_1", [ 0 ]);
        Codegen.Storage ("block_sprite", [ 240; 240; 240; 240 ]);
      ])

let codegen_skips_jump_when_key_is_held () =
  let program = parse "if key_down(5) then\nclear()\nend\n" in
  Semantic.check program;
  let generated = Codegen.generate program in
  assert (
    Assembly_printer.to_assembly generated
    = [
        "    LD V0, 5";
        "    SKP V0";
        "    JP if_end_0";
        "    CLS";
        "";
        "if_end_0:";
        "";
        "stop:";
        "    JP stop";
      ])

let codegen_waits_until_delay_timer_is_zero () =
  let program = parse "wait_ticks(7 + 1)\n" in
  Semantic.check program;
  let generated = Codegen.generate program in
  assert (
    Assembly_printer.to_assembly generated
    = [
        "    LD V0, 7";
        "    ADD V0, 1";
        "    LD DT, V0";
        "";
        "wait_loop_0:";
        "    LD V0, DT";
        "    SE V0, 0";
        "    JP wait_loop_0";
        "";
        "stop:";
        "    JP stop";
      ])

let codegen_jumps_back_to_loop_start () =
  let program = parse "loop\nclear()\nend\n" in
  Semantic.check program;
  let generated = Codegen.generate program in
  assert (
    Assembly_printer.to_assembly generated
    = [
        "loop_start_0:";
        "    CLS";
        "    JP loop_start_0";
        "";
        "loop_end_1:";
        "";
        "stop:";
        "    JP stop";
      ])

let codegen_break_targets_innermost_loop () =
  let program =
    parse "loop\nwhile 1 == 1 do\nbreak\nend\nbreak\nend\nclear()\n"
  in
  Semantic.check program;
  let generated = Codegen.generate program in
  let jump_targets =
    List.filter_map
      (function Codegen.Jump label -> Some label | _ -> None)
      generated.code
  in
  assert (
    jump_targets
    = [
        "while_end_3";
        "while_end_3";
        "while_start_2";
        "loop_end_1";
        "loop_start_0";
      ])

let codegen_calls_procedures_after_main () =
  let program = parse "function wipe()\nclear()\nend\nwipe()\nwipe()\n" in
  Semantic.check program;
  assert (
    Assembly_printer.to_assembly (Codegen.generate program)
    = [
        "    CALL fn_wipe";
        "    CALL fn_wipe";
        "";
        "stop:";
        "    JP stop";
        "";
        "fn_wipe:";
        "    CLS";
        "    RET";
      ])

let codegen_stores_arguments_before_call () =
  let open Codegen in
  let program =
    parse "function show(x, y)\ndraw_block(x, y)\nend\nshow(2 + 3, 12)\n"
  in
  Semantic.check program;
  let generated = generate program in
  assert (
    generated.code
    = [
        LoadImmediate (V0, 2);
        AddImmediate (V0, 3);
        LoadIndex "param_show_0";
        StoreRegisters V0;
        LoadImmediate (V0, 12);
        LoadIndex "param_show_1";
        StoreRegisters V0;
        Call "fn_show";
      ]);
  assert (List.mem (LoadIndex "param_show_0") generated.procedures);
  assert (List.mem (LoadIndex "param_show_1") generated.procedures);
  assert (List.mem (Storage ("param_show_0", [ 0 ])) generated.storage);
  assert (List.mem (Storage ("param_show_1", [ 0 ])) generated.storage)

let codegen_copies_array_element () =
  let open Codegen in
  let program = parse "let body = array(3)\nbody[2] = body[1]\n" in
  Semantic.check program;
  let generated = generate program in
  assert (generated.storage = [ Storage ("array_body", [ 0; 0; 0 ]) ]);
  assert (
    generated.code
    = [
        LoadImmediate (V0, 1);
        LoadIndex "array_body";
        AddIndex V0;
        LoadRegisters V0;
        LoadImmediate (V1, 2);
        LoadIndex "array_body";
        AddIndex V1;
        StoreRegisters V0;
      ])

let codegen_preserves_dynamic_index_across_value_expression () =
  let open Codegen in
  let program =
    parse
      "let body = array(3)\n\
       function copy(head)\n\
       body[head] = body[head - 1]\n\
       end\n"
  in
  Semantic.check program;
  let generated = generate program in
  assert (
    generated.storage
    = [
        Storage ("array_body", [ 0; 0; 0 ]);
        Storage ("param_copy_0", [ 0 ]);
        Storage ("temp_0", [ 0 ]);
        Storage ("temp_1", [ 0 ]);
      ]);
  match List.rev generated.procedures with
  | Return
    :: StoreRegisters V0
    :: LoadRegister (V0, V1)
    :: AddIndex V0
    :: LoadIndex "array_body"
    :: LoadRegisters V0
    :: LoadIndex "temp_0"
    :: LoadRegister (V1, V0)
    :: _ ->
      ()
  | _ -> failwith "Expected to reload the saved index before storing the value"

let codegen_emits_random_and_bitwise_instructions () =
  let program =
    parse "let mask = 127\nlet cell = ((random(mask) & 15) << 2) | random(3)\n"
  in
  Semantic.check program;
  let assembly = Codegen.generate program |> Assembly_printer.to_assembly in
  assert (List.mem "    RND V0, 3" assembly);
  assert (List.mem "    RND V1, 255" assembly);
  assert (List.mem "    AND V0, V1" assembly);
  assert (List.mem "    OR V0, V1" assembly);
  assert (
    List.filter (( = ) "    SHL V0, V0") assembly
    = [ "    SHL V0, V0"; "    SHL V0, V0" ])

let codegen_polls_delay_without_restarting_it () =
  let program = parse "set_delay(8)\nwhile delay_active() do\nclear()\nend\n" in
  Semantic.check program;
  let open Codegen in
  assert (
    (generate program).code
    = [
        LoadImmediate (V0, 8);
        SetDelayTimer V0;
        Label "while_start_0";
        ReadDelayTimer V0;
        SkipNotEqual (V0, 0);
        Jump "while_end_1";
        Clear;
        Jump "while_start_0";
        Label "while_end_1";
      ])

let () =
  run
    [
      ( "codegen: polls delay without restarting it",
        codegen_polls_delay_without_restarting_it );
      ( "codegen: emits random and bitwise instructions",
        codegen_emits_random_and_bitwise_instructions );
      ( "codegen: preserves dynamic index across value expression",
        codegen_preserves_dynamic_index_across_value_expression );
      ("codegen: copies an array element", codegen_copies_array_element);
      ( "codegen: stores arguments before CALL",
        codegen_stores_arguments_before_call );
      ( "codegen: calls procedures after main",
        codegen_calls_procedures_after_main );
      ( "codegen: skips jump when key is held",
        codegen_skips_jump_when_key_is_held );
      ( "codegen: initializes integer storage",
        codegen_initializes_integer_storage );
      ("codegen: assignment reuses storage", codegen_assignment_reuses_storage);
      ( "codegen: initializes from variable storage",
        codegen_initializes_from_variable_storage );
      ("codegen: adds integer to variable", codegen_adds_integer_to_variable);
      ("codegen: adds two variables", codegen_adds_two_variables);
      ( "codegen: preserves left operand across nested addition",
        codegen_preserves_left_operand );
      ( "codegen: skips if body on unequal literal",
        codegen_skips_if_body_on_unequal_literal );
      ( "codegen: compares variables and branches",
        codegen_compares_variables_and_branches );
      ("codegen: rechecks while condition", codegen_rechecks_while_condition);
      ("codegen: jumps back to loop start", codegen_jumps_back_to_loop_start);
      ( "codegen: break targets innermost loop",
        codegen_break_targets_innermost_loop );
      ("codegen: emits SNE with a literal", codegen_emits_sne_with_literal);
      ( "codegen: preserves subtraction operand order",
        codegen_preserves_subtraction_operand_order );
      ( "codegen: reserves separate slots for nested subtraction",
        codegen_reserves_separate_slots_for_nested_subtraction );
      ("codegen: emits CLS for clear()", codegen_emits_cls_for_clear);
      ( "codegen: draws block with expression coordinates",
        codegen_draws_block_with_expression_coordinates );
      ( "codegen: waits until delay timer is zero",
        codegen_waits_until_delay_timer_is_zero );
    ]
