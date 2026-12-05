open Assembler_core

exception Syntax_error of Lexing.position * string

let read_text_file filename =
  In_channel.with_open_text filename In_channel.input_all

let write_rom output_path program =
  (* Check instructions and data before opening the output file. *)
  List.iter Encoder.validate_item program;
  Out_channel.with_open_bin output_path (fun output ->
      List.iter (Encoder.write_item output) program)

let parse source =
  let lexbuf = Lexing.from_string source in
  try Parser.program Lexer.read lexbuf with
  | Lexer.Error message ->
      raise (Syntax_error (Lexing.lexeme_start_p lexbuf, message))
  | Parser.Error ->
      raise
        (Syntax_error
           (Lexing.lexeme_start_p lexbuf, "Invalid instruction syntax"))

let assemble input_path output_path =
  let statements = read_text_file input_path |> parse in
  let program = Resolver.resolve statements in
  write_rom output_path program;
  Printf.printf "Wrote %s\n" output_path

let () =
  if Array.length Sys.argv <> 3 then (
    Printf.eprintf "Usage: %s <input.asm> <output.ch8>\n" Sys.argv.(0);
    exit 1);
  let input_path = Sys.argv.(1) in
  let output_path = Sys.argv.(2) in
  try assemble input_path output_path with
  | Syntax_error (position, message) ->
      Printf.eprintf "%s:%d:%d: %s\n" input_path position.pos_lnum
        (position.pos_cnum - position.pos_bol + 1)
        message;
      exit 1
  | Resolver.Error message ->
      Printf.eprintf "Label resolution error: %s\n" message;
      exit 1
  | Invalid_argument message ->
      Printf.eprintf "Encoding error: %s\n" message;
      exit 1
  | Sys_error message ->
      Printf.eprintf "File error: %s\n" message;
      exit 1
