open Compiler_core

let read_text_file filename =
  In_channel.with_open_text filename In_channel.input_all

let write_to_file lines =
  Out_channel.with_open_text "test.asm" (fun output ->
      List.iter (fun line -> Printf.fprintf output "%s\n" line) lines)

let compile input_path =
  let source = read_text_file input_path in
  let lexbuf = Lexing.from_string source in
  let program = Parser.program Lexer.read lexbuf in
  Semantic.check program;
  Codegen.generate program |> Codegen.to_assembly |> write_to_file

let () =
  if Array.length Sys.argv <> 2 then (
    Printf.eprintf "Usage: %s <input.c8s>\n" Sys.argv.(0);
    exit 1);
  try compile Sys.argv.(1)
  with Sys_error message ->
    Printf.eprintf "File error: %s\n" message;
    exit 1
