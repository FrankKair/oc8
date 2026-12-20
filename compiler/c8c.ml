module Compiler = Compiler_core.Compiler
module Assembler = Assembler_core.Assembler

type options = {
  input_path : string;
  output_path : string;
  emit_assembly : bool;
}

let parse_arguments () =
  let input_path = ref None in
  let emit_assembly = ref false in
  let output_path = ref None in
  let specs =
    [
      ("-S", Arg.Set emit_assembly, "Emit assembly");
      ( "-o",
        Arg.String (fun path -> output_path := Some path),
        "Specify output file" );
    ]
  in

  Arg.parse specs
    (fun path ->
      match !input_path with
      | None -> input_path := Some path
      | Some _ -> raise (Arg.Bad "Expected one input file"))
    "Usage: c8c [options] <input.c8s>";

  let input_path =
    match !input_path with
    | Some path -> path
    | None ->
        Printf.eprintf "Expected an input file\n";
        exit 1
  in

  if not (Filename.check_suffix input_path ".c8s") then (
    Printf.eprintf "%s: Expected a .c8s input file\n" input_path;
    exit 1);

  let extension = if !emit_assembly then ".asm" else ".ch8" in
  let output =
    Option.value !output_path
      ~default:(Filename.remove_extension input_path ^ extension)
  in
  { input_path; output_path = output; emit_assembly = !emit_assembly }

let read_file path = In_channel.with_open_text path In_channel.input_all

let same_file input_path output_path =
  let input = Unix.stat input_path in
  try
    let output = Unix.stat output_path in
    input.st_dev = output.st_dev && input.st_ino = output.st_ino
  with Unix.Unix_error (Unix.ENOENT, _, _) -> false

let write_rom path rom =
  Out_channel.with_open_bin path (fun output ->
      Out_channel.output_bytes output rom)

let write_assembly path lines =
  Out_channel.with_open_text path (fun output ->
      List.iter (fun line -> Printf.fprintf output "%s\n" line) lines)

let compile_file { input_path; output_path; emit_assembly } =
  let ( let* ) = Result.bind in
  let error message =
    Error [ { Chip8_isa.Diagnostic.message; position = None } ]
  in
  try
    let source = read_file input_path in
    if same_file input_path output_path then
      error ("Output file would overwrite input: " ^ input_path)
    else
      let* assembly = Compiler.compile source in
      if emit_assembly then (
        let lines = Chip8_isa.Assembly_printer.to_assembly assembly in
        write_assembly output_path lines;
        Ok ())
      else
        let* bytes = Assembler.assemble assembly in
        write_rom output_path bytes;
        Ok ()
  with
  | Sys_error message -> error ("File error: " ^ message)
  | Unix.Unix_error (code, _, path) ->
      error (Printf.sprintf "File error: %s: %s" path (Unix.error_message code))

let run options =
  let { input_path; output_path; _ } = options in
  match compile_file options with
  | Ok () -> Printf.printf "Written to %s\n" output_path
  | Error diagnostics ->
      List.iter
        (fun diagnostic ->
          Printf.eprintf "%s\n"
            (Chip8_isa.Diagnostic.to_string ~filename:input_path diagnostic))
        diagnostics;
      exit 1

let () = run (parse_arguments ())
