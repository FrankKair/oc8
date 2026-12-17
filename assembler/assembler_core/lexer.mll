{
open Parser

exception Error of string

let integer text =
  match int_of_string_opt text with
  | Some value -> INTEGER value
  | None -> raise (Error (Printf.sprintf "Integer is too large: %s" text))
}

let digit = ['0'-'9']
let hex_digit = ['0'-'9' 'a'-'f' 'A'-'F']
let identifier = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*

rule read = parse
  | [' ' '\t']+ { read lexbuf }
  | ';' [^ '\r' '\n']* { read lexbuf }
  | "\r\n" | '\n' | '\r' { Lexing.new_line lexbuf; NEWLINE }
  | "LD" { LD }
  | "ADD" { ADD }
  | "JP" { JP }
  | "SE" { SE }
  | "SNE" { SNE }
  | ":" { COLON }
  | "CALL" { CALL }
  | "RET" { RET }
  | "CLS" { CLS }
  | "I" { I }
  | "K" { K }
  | "DT" { DT }
  | "ST" { ST }
  | "F" { F }
  | "B" { B }
  | "RND" { RND }
  | "DRW" { DRW }
  | "SKP" { SKP }
  | "SKNP" { SKNP }
  | "AND" { AND }
  | "OR" { OR }
  | "XOR" { XOR }
  | "SUB" { SUB }
  | "SUBN" { SUBN }
  | "SHR" { SHR }
  | "SHL" { SHL }
  | "byte" { BYTE }
  | ['V' 'v'] (hex_digit as register) {
      let index = int_of_string ("0x" ^ String.make 1 register) in
      match Chip8_isa.Register.of_int index with
      | Some value -> REGISTER value
      | None -> raise (Error "Invalid register")
    }
  | "0x" hex_digit+ as text { integer text }
  | digit+ as text { integer text }
  | '.' { DOT }
  | ',' { COMMA }
  | '[' { LBRACKET }
  | ']' { RBRACKET }
  | identifier as text { IDENT text }
  | eof { EOF }
  | _ as character {
      raise (Error (Printf.sprintf "Unexpected character: %C" character))
    }
