open Chip8_isa

let parse source =
  let lexbuf = Lexing.from_string source in
  try Ok (Parser.program Lexer.read lexbuf) with
  | Lexer.Error message ->
      Error
        [
          { Diagnostic.message; position = Some (Lexing.lexeme_start_p lexbuf) };
        ]
  | Parser.Error ->
      Error
        [
          {
            Diagnostic.message = "Invalid syntax";
            position = Some (Lexing.lexeme_start_p lexbuf);
          };
        ]

let compile source =
  let ( let* ) = Result.bind in
  let* program = parse source in
  try
    Semantic.check program;
    Ok (program |> Codegen.generate |> Codegen.to_program)
  with Semantic.Error message ->
    Error
      [ { Diagnostic.message = "Semantic error: " ^ message; position = None } ]
