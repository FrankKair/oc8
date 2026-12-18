open Chip8_isa

let assemble program =
  try Ok (program |> Resolver.resolve |> Encoder.encode_program) with
  | Resolver.Error message ->
      Error
        [
          {
            Diagnostic.message = "Label resolution error: " ^ message;
            position = None;
          };
        ]
  | Invalid_argument message ->
      Error
        [
          { Diagnostic.message = "Encoding error: " ^ message; position = None };
        ]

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
            Diagnostic.message = "Invalid instruction syntax";
            position = Some (Lexing.lexeme_start_p lexbuf);
          };
        ]
  | Invalid_argument message ->
      Error
        [
          { Diagnostic.message; position = Some (Lexing.lexeme_start_p lexbuf) };
        ]
