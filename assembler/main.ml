let read_text_file filename =
  In_channel.with_open_text filename In_channel.input_all

let write_rom output_path program =
  (* Check every instruction before opening the output file. *)
  List.iter (fun instruction -> ignore (Encoder.encode instruction)) program;
  Out_channel.with_open_bin output_path (fun output ->
      List.iter (Encoder.write_instruction output) program)

let assemble input_path output_path =
  let source = read_text_file input_path in
  let lexbuf = Lexing.from_string source in
  let report_syntax_error message =
    let position = Lexing.lexeme_start_p lexbuf in
    Printf.eprintf "%s:%d:%d: %s\n" input_path position.pos_lnum
      (position.pos_cnum - position.pos_bol + 1)
      message;
    exit 1
  in
  try
    let statements = Parser.program Lexer.read lexbuf in
    let program = Resolver.resolve statements in
    write_rom output_path program;
    Printf.printf "Wrote %s\n" output_path
  with
  | Lexer.Error message -> report_syntax_error message
  | Parser.Error -> report_syntax_error "Invalid instruction syntax"
  | Resolver.Error message ->
      Printf.eprintf "Label resolution error: %s\n" message;
      exit 1
  | Invalid_argument message ->
      Printf.eprintf "Encoding error: %s\n" message;
      exit 1

let () =
  if Array.length Sys.argv <> 3 then (
    Printf.eprintf "Usage: %s <input.asm> <output.ch8>\n" Sys.argv.(0);
    exit 1);
  try assemble Sys.argv.(1) Sys.argv.(2)
  with Sys_error message ->
    Printf.eprintf "File error: %s\n" message;
    exit 1
