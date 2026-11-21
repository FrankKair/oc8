open Compiler_core

let parse source = Parser.program Lexer.read (Lexing.from_string source)

let expect_invalid program =
  let rejected =
    try
      Semantic.check program;
      false
    with Semantic.Error _ -> true
  in
  if not rejected then
    failwith "Expected Semantic.Error, but checking succeeded"

let cannot_declare_twice () =
  expect_invalid
    [ Ast.Let ("score", Ast.Integer 0); Ast.Let ("score", Ast.Integer 1) ]

let correct_let_assign_parsing () =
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

let valid_declarations_and_assignment () =
  Semantic.check
    [
      Ast.Let ("score", Ast.Integer 0);
      Ast.Assign ("score", Ast.Add (Ast.Variable "score", Ast.Integer 1));
      Ast.Let ("next_score", Ast.Add (Ast.Variable "score", Ast.Integer 2));
    ]

let cannot_assign_undeclared_variable () =
  expect_invalid [ Ast.Assign ("score", Ast.Integer 1) ]

let cannot_read_undeclared_variable () =
  expect_invalid [ Ast.Let ("score", Ast.Variable "missing") ]

let checks_both_addition_operands () =
  expect_invalid
    [ Ast.Let ("score", Ast.Add (Ast.Variable "missing", Ast.Integer 1)) ];
  expect_invalid
    [ Ast.Let ("score", Ast.Add (Ast.Integer 1, Ast.Variable "missing")) ]

let checks_assignment_expression () =
  expect_invalid
    [
      Ast.Let ("score", Ast.Integer 0);
      Ast.Assign ("score", Ast.Variable "missing");
    ]

let cannot_reference_own_initializer () =
  expect_invalid
    [ Ast.Let ("score", Ast.Add (Ast.Variable "score", Ast.Integer 1)) ]

let declarations_do_not_leak_between_programs () =
  Semantic.check [ Ast.Let ("score", Ast.Integer 0) ];
  Semantic.check [ Ast.Let ("score", Ast.Integer 0) ];
  expect_invalid [ Ast.Assign ("score", Ast.Integer 1) ]

let codegen_load () =
  assert (
    Codegen.generate [ Ast.Let ("score", Ast.Integer 10) ]
    = [ Codegen.Load ("V0", "10") ])

let run_test name test =
  try test () with error -> failwith (name ^ ": " ^ Printexc.to_string error)

let () =
  List.iter
    (fun (name, test) -> run_test name test)
    [
      ("parsing declarations and assignment", correct_let_assign_parsing);
      ("valid declarations and assignment", valid_declarations_and_assignment);
      ("duplicate declaration", cannot_declare_twice);
      ("undeclared assignment target", cannot_assign_undeclared_variable);
      ("undeclared variable reference", cannot_read_undeclared_variable);
      ("both addition operands", checks_both_addition_operands);
      ("assignment expression", checks_assignment_expression);
      ("self-reference in initializer", cannot_reference_own_initializer);
      ("independent programs", declarations_do_not_leak_between_programs);
      ("codegen", codegen_load);
    ]
