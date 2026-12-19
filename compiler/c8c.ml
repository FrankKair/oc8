module Compiler = Compiler_core.Compiler
module Assembler = Assembler_core.Assembler

let read_file path = In_channel.with_open_text path In_channel.input_all

let write_rom path rom =
  let output_path = Filename.remove_extension path ^ ".ch8" in
  Out_channel.with_open_bin output_path (fun output ->
      Out_channel.output_bytes output rom)

let compile_rom source =
  let ( let* ) = Result.bind in
  let* assembly = Compiler.compile source in
  Assembler.assemble assembly

let () =
  if Array.length Sys.argv <> 2 then (
    Printf.eprintf "Usage: %s <input.c8s>\n" Sys.argv.(0);
    exit 1);
  let input_path = Sys.argv.(1) in
  if not (Filename.check_suffix input_path ".c8s") then (
    Printf.eprintf "%s: Expected a .c8s input file\n" input_path;
    exit 1);
  try
    let source = read_file input_path in
    match compile_rom source with
    | Ok bytes -> write_rom input_path bytes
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
