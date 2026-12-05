open Compiler_core

let parse source = Parser.program Lexer.read (Lexing.from_string source)

let expect_semantic_error program =
  let rejected =
    try
      Semantic.check program;
      false
    with Semantic.Error _ -> true
  in
  if not rejected then
    failwith "Expected Semantic.Error, but checking succeeded"

let semantic_rejects_duplicate_declarations () =
  expect_semantic_error
    [ Ast.Let ("score", Ast.Integer 0); Ast.Let ("score", Ast.Integer 1) ]

let parser_builds_declarations_and_assignment () =
  let source =
    "let score = 0\nscore = score + 1\nlet next_score = score + 2\n"
  in
  let expected =
    [
      Ast.Let ("score", Ast.Integer 0);
      Ast.Assign ("score", Ast.Add (Ast.Variable "score", Ast.Integer 1));
      Ast.Let ("next_score", Ast.Add (Ast.Variable "score", Ast.Integer 2));
    ]
  in
  if parse source <> expected then
    failwith "Parsed AST did not match the expected declarations and assignment"

let parser_groups_parenthesized_addition () =
  let a = Ast.Variable "a" in
  let b = Ast.Variable "b" in
  let c = Ast.Variable "c" in
  assert (
    parse "let total = a + b + c"
    = [ Ast.Let ("total", Ast.Add (Ast.Add (a, b), c)) ]);
  assert (
    parse "let total = a + (b + c)"
    = [ Ast.Let ("total", Ast.Add (a, Ast.Add (b, c))) ])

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

let codegen_initializes_integer_storage () =
  assert (
    Codegen.generate [ Ast.Let ("score", Ast.Integer 10) ]
    = {
        code =
          [
            Codegen.Load ("V0", "10");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("[I]", "V0");
          ];
        storage = [ Codegen.Storage ("var_score", "0") ];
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
            Codegen.Load ("V0", "10");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("[I]", "V0");
            Codegen.Load ("V0", "11");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("[I]", "V0");
          ];
        storage = [ Codegen.Storage ("var_score", "0") ];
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
            Codegen.Load ("V0", "10");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("[I]", "V0");
            Codegen.Load ("V0", "99");
            Codegen.Load ("I", "var_other");
            Codegen.Load ("[I]", "V0");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("V0", "[I]");
            Codegen.Load ("I", "var_copy");
            Codegen.Load ("[I]", "V0");
          ];
        storage =
          [
            Codegen.Storage ("var_score", "0");
            Codegen.Storage ("var_other", "0");
            Codegen.Storage ("var_copy", "0");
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
            Codegen.Load ("V0", "10");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("[I]", "V0");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("V0", "[I]");
            Codegen.Add ("V0", "1");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("[I]", "V0");
          ];
        storage = [ Codegen.Storage ("var_score", "0") ];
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
            Codegen.Load ("V0", "10");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("[I]", "V0");
            Codegen.Load ("V0", "5");
            Codegen.Load ("I", "var_bonus");
            Codegen.Load ("[I]", "V0");
            Codegen.Load ("I", "var_score");
            Codegen.Load ("V0", "[I]");
            Codegen.Load ("V1", "V0");
            Codegen.Load ("I", "var_bonus");
            Codegen.Load ("V0", "[I]");
            Codegen.Add ("V0", "V1");
            Codegen.Load ("I", "var_total");
            Codegen.Load ("[I]", "V0");
          ];
        storage =
          [
            Codegen.Storage ("var_score", "0");
            Codegen.Storage ("var_bonus", "0");
            Codegen.Storage ("var_total", "0");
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
            Codegen.Load ("V0", "1");
            Codegen.Load ("I", "var_a");
            Codegen.Load ("[I]", "V0");
            Codegen.Load ("V0", "2");
            Codegen.Load ("I", "var_b");
            Codegen.Load ("[I]", "V0");
            Codegen.Load ("V0", "3");
            Codegen.Load ("I", "var_c");
            Codegen.Load ("[I]", "V0");
            (* Read a and save it. *)
            Codegen.Load ("I", "var_a");
            Codegen.Load ("V0", "[I]");
            Codegen.Load ("I", "temp_0");
            Codegen.Load ("[I]", "V0");
            (* Calculate b + c using the variable-addition branch. *)
            Codegen.Load ("I", "var_b");
            Codegen.Load ("V0", "[I]");
            Codegen.Load ("V1", "V0");
            Codegen.Load ("I", "var_c");
            Codegen.Load ("V0", "[I]");
            Codegen.Add ("V0", "V1");
            (* Save the 5 in V1, reload the 1 into V0, then add. *)
            Codegen.Load ("V1", "V0");
            Codegen.Load ("I", "temp_0");
            Codegen.Load ("V0", "[I]");
            Codegen.Add ("V0", "V1");
            (* Store the 6 in total. *)
            Codegen.Load ("I", "var_total");
            Codegen.Load ("[I]", "V0");
          ];
        storage =
          [
            Codegen.Storage ("var_a", "0");
            Codegen.Storage ("var_b", "0");
            Codegen.Storage ("var_c", "0");
            Codegen.Storage ("var_total", "0");
            Codegen.Storage ("temp_0", "0");
          ];
      })

let codegen_skips_if_body_on_unequal_literal () =
  let program = parse "if score == 10 then\nscore = 11\nend\n" in
  let generated = Codegen.generate program in
  assert (generated.storage = []);
  assert (
    generated.code
    = [
        Codegen.Load ("I", "var_score");
        Codegen.Load ("V0", "[I]");
        Codegen.SkipEqual ("V0", "10");
        Codegen.Jump "if_end_0";
        Codegen.Load ("V0", "11");
        Codegen.Load ("I", "var_score");
        Codegen.Load ("[I]", "V0");
        Codegen.Label "if_end_0";
      ])

let codegen_compares_variables_and_branches () =
  let program =
    parse "if score == bonus then\nscore = 11\nelse\nscore = 9\nend\n"
  in
  let generated = Codegen.generate program in
  assert (generated.storage = [ Codegen.Storage ("temp_0", "0") ]);
  assert (
    Codegen.to_assembly generated
    = [
        "LD I, var_score";
        "LD V0, [I]";
        "LD I, temp_0";
        "LD [I], V0";
        "LD I, var_bonus";
        "LD V0, [I]";
        "LD V1, V0";
        "LD I, temp_0";
        "LD V0, [I]";
        "SE V0, V1";
        "JP if_end_1";
        "LD V0, 11";
        "LD I, var_score";
        "LD [I], V0";
        "JP if_end_0";
        "if_end_1:";
        "LD V0, 9";
        "LD I, var_score";
        "LD [I], V0";
        "if_end_0:";
        "stop:";
        "  JP stop";
        "temp_0:\n    .byte 0";
      ])

let semantic_checks_else_body () =
  let header = "let score = 10\nif score == 10 then\nscore = 11\nelse\n" in
  Semantic.check (parse (header ^ "score = 9\nend\n"));
  expect_semantic_error (parse (header ^ "missing = 9\nend\n"));
  expect_semantic_error (parse (header ^ "let local = 9\nend\n"))

let codegen_rechecks_while_condition () =
  let program = parse "while score == 10 do\nscore = 11\nend\n" in
  Semantic.check (Ast.Let ("score", Ast.Integer 10) :: program);
  let generated = Codegen.generate program in
  assert (generated.storage = []);
  assert (
    generated.code
    = [
        Codegen.Label "while_start_0";
        Codegen.Load ("I", "var_score");
        Codegen.Load ("V0", "[I]");
        Codegen.SkipEqual ("V0", "10");
        Codegen.Jump "while_end_1";
        Codegen.Load ("V0", "11");
        Codegen.Load ("I", "var_score");
        Codegen.Load ("[I]", "V0");
        Codegen.Jump "while_start_0";
        Codegen.Label "while_end_1";
      ])

let codegen_emits_sne_with_literal () =
  let program =
    parse "let score = 0\nwhile score != 3 do\nscore = score + 1\nend\n"
  in
  Semantic.check program;
  let generated = Codegen.generate program in
  assert (List.mem (Codegen.SkipNotEqual ("V0", "3")) generated.code);
  assert (generated.storage = [ Codegen.Storage ("var_score", "0") ])

let run_test name test =
  try test () with error -> failwith (name ^ ": " ^ Printexc.to_string error)

let () =
  List.iter
    (fun (name, test) -> run_test name test)
    [
      ( "parser: builds declarations and assignment",
        parser_builds_declarations_and_assignment );
      ( "parser: groups parenthesized addition",
        parser_groups_parenthesized_addition );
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
      ("codegen: emits SNE with a literal", codegen_emits_sne_with_literal);
    ]
