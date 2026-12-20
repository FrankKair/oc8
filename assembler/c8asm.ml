open Assembler_core

let read_text_file filename =
  In_channel.with_open_text filename In_channel.input_all

let write_rom output_path bytes =
  Out_channel.with_open_bin output_path (fun output ->
      output_bytes output bytes)

let assemble input_path output_path =
  let ( let* ) = Result.bind in
  let* program = read_text_file input_path |> Assembler.parse in
  let* rom = Assembler.assemble program in
  write_rom output_path rom;
  Printf.printf "Wrote %s\n" output_path;
  Ok ()

let () =
  if Array.length Sys.argv <> 3 then (
    Printf.eprintf "Usage: %s <input.asm> <output.ch8>\n" Sys.argv.(0);
    exit 1);
  let input_path = Sys.argv.(1) in
  let output_path = Sys.argv.(2) in
  try
    match assemble input_path output_path with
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
