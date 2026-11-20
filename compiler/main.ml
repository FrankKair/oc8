open Compiler_core

let () =
  let source =
    "let score = 0\nscore = score + 1\nlet next_score = score + 2\n"
  in
  let lexbuf = Lexing.from_string source in
  let program = Parser.program Lexer.read lexbuf in
  Semantic.check program;
  Printf.printf "Parsed %d statements\n" (List.length program);
  assert (
    program
    = [
        Ast.Let ("score", Ast.Integer 0);
        Ast.Assign ("score", Ast.Add (Ast.Variable "score", Ast.Integer 1));
        Ast.Let ("next_score", Ast.Add (Ast.Variable "score", Ast.Integer 2));
      ])
