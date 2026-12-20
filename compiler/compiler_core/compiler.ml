let parse source =
  let lexbuf = Lexing.from_string source in
  let error message =
    let pos = Lexing.lexeme_start_p lexbuf in
    let column = pos.pos_cnum - pos.pos_bol + 1 in
    Error (Printf.sprintf "Line %d, column %d: %s" pos.pos_lnum column message)
  in
  try Ok (Parser.program Lexer.read lexbuf) with
  | Lexer.Error message -> error message
  | Parser.Error -> error "Invalid syntax"

let compile source =
  let ( let* ) = Result.bind in
  let* program = parse source in
  try
    Semantic.check program;
    Ok (program |> Codegen.generate |> Codegen.to_program)
  with Semantic.Error message -> Error ("Semantic error: " ^ message)
