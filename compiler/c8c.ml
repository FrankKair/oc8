module Io = Cli_common.Io
module Compiler = Compiler_core.Compiler
module Assembler = Assembler_core.Assembler

type action = Compile | EmitAssembly
type options = { input_path : string; output_path : string; action : action }
type output = Assembly of string list | Rom of bytes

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
  let extension =
    match action with Compile -> ".ch8" | EmitAssembly -> ".asm"
  in
  let output =
    Option.value !output_path
      ~default:(Filename.remove_extension input_path ^ extension)
  in
  { input_path; output_path = output; action }

let write_output path = function
  | Assembly lines -> Io.write_lines path lines
  | Rom bytes -> Io.write_bytes path bytes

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
    if Io.same_file input_path output_path then
      error ("Output file would overwrite input: " ^ input_path)
    else
      let source = Io.read_text input_path in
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
