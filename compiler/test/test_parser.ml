open Compiler_core
open Compiler_test_support

let parser_ignores_line_comments () =
  assert (parse "--" = []);
  assert (
    parse "-- setup\nlet x = 10 -- initial value\nx = x-1-- move left"
    = parse "let x = 10\nx = x-1")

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

let parser_groups_addition_and_subtraction_from_left () =
  let open Ast in
  assert (
    parse "let result = 8 - 3 + 1"
    = [ Let ("result", Add (Subtract (Integer 8, Integer 3), Integer 1)) ])

let parser_respects_bitwise_precedence () =
  let open Ast in
  assert (
    parse "let cell = random(127) & 15 | 1 ^ 4 >> 1 + 1"
    = [
        Let
          ( "cell",
            Bitwise
              ( Or,
                Bitwise
                  (And, ValueCall (Builtin.Random, Integer 127), Integer 15),
                Bitwise
                  ( Xor,
                    Integer 1,
                    Bitwise (ShiftRight, Integer 4, Add (Integer 1, Integer 1))
                  ) ) );
      ])

let () =
  run
    [
      ("parser: ignores line comments", parser_ignores_line_comments);
      ("parser: respects bitwise precedence", parser_respects_bitwise_precedence);
      ( "parser: builds declarations and assignment",
        parser_builds_declarations_and_assignment );
      ( "parser: groups parenthesized addition",
        parser_groups_parenthesized_addition );
      ( "parser: groups addition and subtraction from the left",
        parser_groups_addition_and_subtraction_from_left );
    ]
