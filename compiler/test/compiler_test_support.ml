open Compiler_core

let parse source = Parser.program Lexer.read (Lexing.from_string source)

let run tests =
  List.iter
    (fun (name, test) ->
      try test ()
      with error -> failwith (name ^ ": " ^ Printexc.to_string error))
    tests
