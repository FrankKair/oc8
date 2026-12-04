{
open Parser

}

let digit = ['0'-'9']
let identifier = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*

rule read = parse
  | [' ' '\t']+ { read lexbuf }
  | '\n' { Lexing.new_line lexbuf; NEWLINE }
  | "let" { LET }
  | '=' { EQUAL }
  | '+' { PLUS }
  | '(' { LPAREN }
  | ')' { RPAREN }
  | "if" { IF }
  | "then" { THEN }
  | "else" { ELSE }
  | "end" { END }
  | "==" { EQUAL_EQUAL }
  | "while" { WHILE }
  | "do" { DO }
  | digit+ as text { INTEGER (int_of_string text) }
  | identifier as text { IDENTIFIER text }
  | eof { EOF }
