let diagnostics ~filename errors =
  List.iter
    (fun diagnostic ->
      Printf.eprintf "%s\n"
        (Chip8_isa.Diagnostic.to_string ~filename diagnostic))
    errors
