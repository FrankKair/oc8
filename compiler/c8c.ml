module Compiler = Compiler_core.Compiler
module Assembler = Assembler_core.Assembler

type action = Compile | EmitAssembly

type options = {
  input_path : string;
  output_path : string;
  action : action;
}

type output =
  | Assembly of string list
  | Rom of bytes

let parse_arguments () =
  let input_path = ref None in
  let action = ref Compile in
  let output_path = ref None in
  let specs =
    [
      ("-S", Arg.Unit (fun () -> action := EmitAssembly), "Emit assembly");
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

  let action = !action in
  let extension = match action with Compile -> ".ch8" | EmitAssembly -> ".asm" in
  let output =
    Option.value !output_path
      ~default:(Filename.remove_extension input_path ^ extension)
  in
  { input_path; output_path = output; action }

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

let write_output path = function
  | Assembly lines -> write_assembly path lines
  | Rom bytes -> write_rom path bytes

let compile_source ~action source =
  let ( let* ) = Result.bind in
  let* program = Compiler.compile source in
  match action with
  | EmitAssembly ->
      Ok (Assembly (Chip8_isa.Assembly_printer.to_assembly program))
  | Compile ->
      let* bytes = Assembler.assemble program in
      Ok (Rom bytes)

let compile_file { input_path; output_path; action } =
  let ( let* ) = Result.bind in
  let error message =
    Error [ { Chip8_isa.Diagnostic.message; position = None } ]
  in
  try
    if same_file input_path output_path then
      error ("Output file would overwrite input: " ^ input_path)
    else
      let source = read_file input_path in
      let* output = compile_source ~action source in
      write_output output_path output;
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
