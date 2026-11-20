open Compiler_core

let parse source = Parser.program Lexer.read (Lexing.from_string source)

let () =
  let source =
    "let score = 0\nscore = score + 1\nlet next_score = score + 2\n"
  in
  assert (
    parse source
    = [
        Ast.Let ("score", Ast.Integer 0);
        Ast.Assign ("score", Ast.Add (Ast.Variable "score", Ast.Integer 1));
        Ast.Let ("next_score", Ast.Add (Ast.Variable "score", Ast.Integer 2));
      ])
