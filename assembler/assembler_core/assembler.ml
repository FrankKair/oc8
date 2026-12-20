let parse source =
  let lexbuf = Lexing.from_string source in
  let error message =
    let pos = Lexing.lexeme_start_p lexbuf in
    let column = pos.pos_cnum - pos.pos_bol + 1 in
    Error (Printf.sprintf "Line %d, column %d: %s" pos.pos_lnum column message)
  in
  try Ok (Parser.program Lexer.read lexbuf) with
  | Lexer.Error message | Invalid_argument message -> error message
  | Parser.Error -> error "Invalid instruction syntax"

let assemble program =
  try
    let rom = program |> Resolver.resolve |> Encoder.encode_program in
    if Bytes.length rom = 0 then Error "Empty ROM: no bytes emitted" else Ok rom
  with
  | Resolver.Error message -> Error ("Label resolution error: " ^ message)
  | Invalid_argument message -> Error ("Encoding error: " ^ message)
