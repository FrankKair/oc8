let () =
  let source = "let score = 0\nlet next_score = score\n" in
  let lexbuf = Lexing.from_string source in
  let program = Parser.program Lexer.read lexbuf in
  Printf.printf "Parsed %d declarations\n" (List.length program);
  assert (
    program
    = [
        Ast.Let ("score", Ast.Integer 0);
        Ast.Let ("next_score", Ast.Variable "score");
      ])
