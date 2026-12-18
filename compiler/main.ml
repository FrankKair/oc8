open Compiler_core

exception Syntax_error of Lexing.position * string

let read_text_file filename =
  In_channel.with_open_text filename In_channel.input_all

let write_to_file input_path lines =
  let output_path = Filename.remove_extension input_path ^ ".asm" in
  Out_channel.with_open_text output_path (fun output ->
      List.iter (fun line -> Printf.fprintf output "%s\n" line) lines)

let parse source =
  let lexbuf = Lexing.from_string source in
  try Parser.program Lexer.read lexbuf with
  | Lexer.Error message ->
      raise (Syntax_error (Lexing.lexeme_start_p lexbuf, message))
  | Parser.Error ->
      raise (Syntax_error (Lexing.lexeme_start_p lexbuf, "Invalid syntax"))

let compile input_path =
  let program = read_text_file input_path |> parse in
  Semantic.check program;
  Codegen.generate program |> Codegen.to_program
  |> Chip8_isa.Assembly_printer.to_assembly |> write_to_file input_path

let () =
  if Array.length Sys.argv <> 2 then (
    Printf.eprintf "Usage: %s <input.c8s>\n" Sys.argv.(0);
    exit 1);
  let input_path = Sys.argv.(1) in
  if not (Filename.check_suffix input_path ".c8s") then (
    Printf.eprintf "%s: Expected a .c8s input file\n" input_path;
    exit 1);
  try compile input_path with
  | Syntax_error (position, message) ->
      Printf.eprintf "%s:%d:%d: %s\n" input_path position.pos_lnum
        (position.pos_cnum - position.pos_bol + 1)
        message;
      exit 1
  | Semantic.Error message ->
      Printf.eprintf "Semantic error: %s\n" message;
      exit 1
  | Sys_error message ->
      Printf.eprintf "File error: %s\n" message;
      exit 1
