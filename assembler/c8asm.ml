open Assembler_core
module Io = Cli_common.Io

let assemble input_path output_path =
  let ( let* ) = Result.bind in
  let* source = Io.read_text input_path in
  let* program = Assembler.parse source in
  let* rom = Assembler.assemble program in
  Io.write_bytes output_path rom

let () =
  if Array.length Sys.argv <> 3 then (
    Printf.eprintf "Usage: %s <input.asm> <output.ch8>\n" Sys.argv.(0);
    exit 1);
  let input_path = Sys.argv.(1) in
  let output_path = Sys.argv.(2) in
  match assemble input_path output_path with
  | Ok () -> Printf.printf "Wrote %s\n" output_path
  | Error message ->
      prerr_endline message;
      exit 1
