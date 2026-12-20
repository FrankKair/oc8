open Assembler_core
module Io = Cli_common.Io
module Report = Cli_common.Report

let assemble input_path output_path =
  let ( let* ) = Result.bind in
  if Io.same_file input_path output_path then
    let message = "Output file would overwrite input: " ^ input_path in
    Error [ { Chip8_isa.Diagnostic.message; position = None } ]
  else
    let* program = Io.read_text input_path |> Assembler.parse in
    let* rom = Assembler.assemble program in
    Io.write_bytes output_path rom;
    Ok ()

let () =
  if Array.length Sys.argv <> 3 then (
    Printf.eprintf "Usage: %s <input.asm> <output.ch8>\n" Sys.argv.(0);
    exit 1);
  let input_path = Sys.argv.(1) in
  let output_path = Sys.argv.(2) in
  try
    match assemble input_path output_path with
    | Ok () -> Printf.printf "Wrote %s\n" output_path
    | Error diagnostics ->
        Report.diagnostics ~filename:input_path diagnostics;
        exit 1
  with
  | Sys_error message ->
      Printf.eprintf "File error: %s\n" message;
      exit 1
  | Unix.Unix_error (code, _, path) ->
      Printf.eprintf "File error: %s: %s\n" path (Unix.error_message code);
      exit 1
