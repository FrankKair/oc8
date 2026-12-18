type t = {
  message : string;
  position : Lexing.position option;
}

let to_string ~filename diagnostic =
  match diagnostic.position with
  | Some position ->
      Printf.sprintf "%s:%d:%d: %s" filename position.pos_lnum
        (position.pos_cnum - position.pos_bol + 1)
        diagnostic.message
  | None -> diagnostic.message
