open Compiler_core

let read_text_file filename =
  In_channel.with_open_text filename In_channel.input_all

let write_to_file input_path lines =
  let output_path = Filename.remove_extension input_path ^ ".asm" in
  Out_channel.with_open_text output_path (fun output ->
      List.iter (fun line -> Printf.fprintf output "%s\n" line) lines)

let compile input_path =
  let ( let* ) = Result.bind in
  let* program = read_text_file input_path |> Compiler.compile in
  program |> Chip8_isa.Assembly_printer.to_assembly |> write_to_file input_path;
  Ok ()

let () =
  if Array.length Sys.argv <> 2 then (
    Printf.eprintf "Usage: %s <input.c8s>\n" Sys.argv.(0);
    exit 1);
  let input_path = Sys.argv.(1) in
  if not (Filename.check_suffix input_path ".c8s") then (
    Printf.eprintf "%s: Expected a .c8s input file\n" input_path;
    exit 1);
  try
    match compile input_path with
    | Ok () -> ()
    | Error diagnostics ->
        List.iter
          (fun diagnostic ->
            Printf.eprintf "%s\n"
              (Chip8_isa.Diagnostic.to_string ~filename:input_path diagnostic))
          diagnostics;
        exit 1
  with Sys_error message ->
    Printf.eprintf "File error: %s\n" message;
    exit 1
