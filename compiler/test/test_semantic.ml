open Compiler_core
open Compiler_test_support

let expect_semantic_error program =
  let rejected =
    try
      Semantic.check program;
      false
    with Semantic.Error _ -> true
  in
  if not rejected then
    failwith "Expected Semantic.Error, but checking succeeded"

let semantic_checks_byte_literals () =
  Semantic.check (parse "let x = 0\nlet y = 255\nlet z = y + 1\n");
  expect_semantic_error [ Ast.Let ("x", Ast.Integer (-1)) ];
  expect_semantic_error (parse "let x = 256\n");
  expect_semantic_error (parse "let x = 1 + 256\n")

let semantic_rejects_duplicate_declarations () =
  expect_semantic_error
    [ Ast.Let ("score", Ast.Integer 0); Ast.Let ("score", Ast.Integer 1) ]

let semantic_accepts_declared_variable_uses () =
  Semantic.check
    [
      Ast.Let ("score", Ast.Integer 0);
      Ast.Assign ("score", Ast.Add (Ast.Variable "score", Ast.Integer 1));
      Ast.Let ("next_score", Ast.Add (Ast.Variable "score", Ast.Integer 2));
    ]

let semantic_rejects_undeclared_assignment_target () =
  expect_semantic_error [ Ast.Assign ("score", Ast.Integer 1) ]

let semantic_rejects_undeclared_initializer_variable () =
  expect_semantic_error [ Ast.Let ("score", Ast.Variable "missing") ]

let semantic_checks_both_addition_operands () =
  expect_semantic_error
    [ Ast.Let ("score", Ast.Add (Ast.Variable "missing", Ast.Integer 1)) ];
  expect_semantic_error
    [ Ast.Let ("score", Ast.Add (Ast.Integer 1, Ast.Variable "missing")) ]

let semantic_rejects_undeclared_assignment_operand () =
  expect_semantic_error
    [
      Ast.Let ("score", Ast.Integer 0);
      Ast.Assign ("score", Ast.Variable "missing");
    ]

let semantic_rejects_self_reference_in_initializer () =
  expect_semantic_error
    [ Ast.Let ("score", Ast.Add (Ast.Variable "score", Ast.Integer 1)) ]

let semantic_keeps_program_declarations_separate () =
  Semantic.check [ Ast.Let ("score", Ast.Integer 0) ];
  Semantic.check [ Ast.Let ("score", Ast.Integer 0) ];
  expect_semantic_error [ Ast.Assign ("score", Ast.Integer 1) ]

let semantic_checks_else_body () =
  let header = "let score = 10\nif score == 10 then\nscore = 11\nelse\n" in
  Semantic.check (parse (header ^ "score = 9\nend\n"));
  expect_semantic_error (parse (header ^ "missing = 9\nend\n"));
  expect_semantic_error (parse (header ^ "let local = 9\nend\n"))

let semantic_rejects_unknown_procedure () =
  expect_semantic_error (parse "unknown()\n")

let semantic_distinguishes_builtin_kinds () =
  expect_semantic_error (parse "function key_down()\nend\n");
  expect_semantic_error (parse "function set_delay()\nend\n");
  expect_semantic_error (parse "key_down(5)\n");
  expect_semantic_error (parse "if clear() then\nend\n");
  Semantic.check (parse "function random_cell()\nclear()\nend\nrandom_cell()\n")

let semantic_checks_draw_block_arguments () =
  expect_semantic_error (parse "draw_block(24)\n");
  expect_semantic_error (parse "draw_block(24, missing)\n")

let semantic_checks_key_down_argument () =
  expect_semantic_error (parse "if key_down() then\nend\n");
  expect_semantic_error (parse "if key_down(missing) then\nend\n")

let semantic_checks_wait_ticks_argument () =
  expect_semantic_error (parse "wait_ticks()\n");
  expect_semantic_error (parse "wait_ticks(missing)\n")

let semantic_checks_delay_arguments () =
  expect_semantic_error (parse "set_delay()\n");
  expect_semantic_error (parse "set_delay(missing)\n");
  expect_semantic_error (parse "while delay_active(1) do\nend\n")

let semantic_checks_break_context () =
  Semantic.check (parse "loop\nif 1 == 1 then\nbreak\nend\nend\n");
  expect_semantic_error (parse "break\n");
  expect_semantic_error (parse "if 1 == 1 then\nbreak\nend\n");
  expect_semantic_error (parse "loop\nbreak\nend\nbreak\n")

let semantic_checks_procedure_definitions () =
  let definition = "function update()\nclear()\nend\n" in
  Semantic.check (parse (definition ^ "update()\n"));
  expect_semantic_error (parse ("update()\n" ^ definition));
  expect_semantic_error (parse (definition ^ "update(1)\n"));
  expect_semantic_error (parse (definition ^ definition));
  expect_semantic_error (parse "function clear()\nend\n");
  expect_semantic_error (parse "function update()\nupdate()\nend\n");
  expect_semantic_error (parse ("loop\n" ^ definition ^ "end\n"));
  expect_semantic_error (parse (definition ^ "let value = update\n"))

let semantic_checks_procedure_parameters () =
  let definition = "function set_score(amount)\nscore = amount\nend\n" in
  let program = "let score = 0\n" ^ definition in
  Semantic.check (parse (program ^ "set_score(2 + 3)\n"));
  expect_semantic_error (parse (program ^ "set_score()\n"));
  expect_semantic_error (parse (program ^ "set_score(missing)\n"));
  expect_semantic_error (parse (program ^ "score = amount\n"));
  expect_semantic_error (parse "function duplicate(x, x)\nend\n")

let semantic_checks_array_sizes_and_indices () =
  let header = "let body = array(8)\n" in
  Semantic.check (parse (header ^ "body[7] = body[0]\n"));
  Semantic.check (parse "let body = array(256)\nbody[255] = 1\n");
  expect_semantic_error (parse "let body = array(0)\n");
  expect_semantic_error (parse "let body = array(257)\n");
  expect_semantic_error (parse (header ^ "let copy = body[8]\n"));
  expect_semantic_error (parse (header ^ "body[8] = 1\n"))

let semantic_checks_scalar_and_array_uses () =
  let header = "let body = array(8)\nlet score = 0\n" in
  expect_semantic_error (parse (header ^ "let copy = body\n"));
  expect_semantic_error (parse (header ^ "body = 1\n"));
  expect_semantic_error (parse (header ^ "let copy = score[0]\n"));
  expect_semantic_error (parse (header ^ "score[0] = 1\n"));
  Semantic.check
    (parse (header ^ "function update(body)\nbody = 1\nend\nupdate(0)\n"));
  expect_semantic_error
    (parse (header ^ "function update(body)\nbody[0] = 1\nend\n"))

let semantic_checks_dynamic_index_expressions () =
  let header = "let body = array(8)\nlet head = 2\n" in
  Semantic.check (parse (header ^ "body[head + 1] = body[head]\n"));
  expect_semantic_error (parse (header ^ "body[head + missing] = 1\n"));
  expect_semantic_error (parse (header ^ "let value = body[body]\n"))

let semantic_checks_random_masks_and_shift_counts () =
  Semantic.check
    (parse "let mask = 127\nlet cell = random(mask)\nlet x = cell << 2\n");
  expect_semantic_error (parse "let cell = random(256)\n");
  expect_semantic_error (parse "let cell = random(missing)\n");
  expect_semantic_error (parse "let x = 1 << 256\n");
  expect_semantic_error (parse "let x = 1 >> missing\n")

let () =
  run
    [
      ("semantic: checks byte literals", semantic_checks_byte_literals);
      ( "semantic: distinguishes built-in kinds",
        semantic_distinguishes_builtin_kinds );
      ( "semantic: checks random masks and shift counts",
        semantic_checks_random_masks_and_shift_counts );
      ("semantic: checks delay arguments", semantic_checks_delay_arguments);
      ( "semantic: checks dynamic index expressions",
        semantic_checks_dynamic_index_expressions );
      ( "semantic: checks array sizes and indices",
        semantic_checks_array_sizes_and_indices );
      ( "semantic: checks scalar and array uses",
        semantic_checks_scalar_and_array_uses );
      ( "semantic: checks procedure parameters",
        semantic_checks_procedure_parameters );
      ( "semantic: checks procedure definitions",
        semantic_checks_procedure_definitions );
      ("semantic: checks break context", semantic_checks_break_context);
      ( "semantic: checks wait_ticks argument",
        semantic_checks_wait_ticks_argument );
      ("semantic: checks key_down argument", semantic_checks_key_down_argument);
      ( "semantic: accepts declared variable uses",
        semantic_accepts_declared_variable_uses );
      ( "semantic: rejects duplicate declarations",
        semantic_rejects_duplicate_declarations );
      ( "semantic: rejects undeclared assignment target",
        semantic_rejects_undeclared_assignment_target );
      ( "semantic: rejects undeclared initializer variable",
        semantic_rejects_undeclared_initializer_variable );
      ( "semantic: checks both addition operands",
        semantic_checks_both_addition_operands );
      ( "semantic: rejects undeclared assignment operand",
        semantic_rejects_undeclared_assignment_operand );
      ( "semantic: rejects self-reference in initializer",
        semantic_rejects_self_reference_in_initializer );
      ( "semantic: keeps program declarations separate",
        semantic_keeps_program_declarations_separate );
      ("semantic: checks else body", semantic_checks_else_body);
      ("semantic: rejects unknown procedure", semantic_rejects_unknown_procedure);
      ( "semantic: checks draw_block arguments",
        semantic_checks_draw_block_arguments );
    ]
