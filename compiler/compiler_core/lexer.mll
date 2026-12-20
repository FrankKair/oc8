{
open Parser

exception Error of string

let integer text =
  match int_of_string_opt text with
  | Some value -> INTEGER value
  | None -> raise (Error (Printf.sprintf "Integer is too large: %s" text))
}

let digit = ['0'-'9']
let identifier = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*

rule read = parse
  | [' ' '\t']+ { read lexbuf }
  | "--" [^ '\n']* { read lexbuf }
  | '\n' { Lexing.new_line lexbuf; NEWLINE }
  | "let" { LET }
  | '=' { EQUAL }
  | '+' { PLUS }
  | '-' { MINUS }
  | '&' { AMPERSAND }
  | '|' { PIPE }
  | '^' { CARET }
  | "<<" { SHIFT_LEFT }
  | ">>" { SHIFT_RIGHT }
  | '(' { LPAREN }
  | ')' { RPAREN }
  | '[' { LBRACKET }
  | ']' { RBRACKET }
  | ',' { COMMA }
  | "if" { IF }
  | "then" { THEN }
  | "else" { ELSE }
  | "end" { END }
  | "==" { EQUAL_EQUAL }
  | "!=" { NOT_EQUAL }
  | "loop" { LOOP }
  | "while" { WHILE }
  | "do" { DO }
  | "break" { BREAK }
  | "function" { FUNCTION }
  | "array" { ARRAY }
  | digit+ as text { integer text }
  | identifier as text {
      match Builtin.find_value_function text with
      | Some fn -> VALUE_FUNCTION fn
      | None -> IDENTIFIER text
    }
  | eof { EOF }
  | _ as character {
      raise (Error (Printf.sprintf "Unexpected character: %C" character))
    }
