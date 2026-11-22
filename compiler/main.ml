open Compiler_core

let read_text_file filename =
  In_channel.with_open_text filename In_channel.input_all

let write_to_file input_path lines =
  let output_path = Filename.remove_extension input_path ^ ".asm" in
  Out_channel.with_open_text output_path (fun output ->
      List.iter (fun line -> Printf.fprintf output "%s\n" line) lines)

let compile input_path =
  let source = read_text_file input_path in
  let lexbuf = Lexing.from_string source in
  let program = Parser.program Lexer.read lexbuf in
  Semantic.check program;
  Codegen.generate program |> Codegen.to_assembly |> write_to_file input_path

let () =
  if Array.length Sys.argv <> 2 then (
    Printf.eprintf "Usage: %s <input.c8s>\n" Sys.argv.(0);
    exit 1);
  try compile Sys.argv.(1) with
  | Parser.Error ->
      Printf.eprintf "Parsing error\n";
      exit 1
  | Semantic.Error message ->
      Printf.eprintf "Semantic error: %s\n" message;
      exit 1
  | Sys_error message ->
      Printf.eprintf "File error: %s\n" message;
      exit 1
