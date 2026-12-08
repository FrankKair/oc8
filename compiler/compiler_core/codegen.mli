type instruction =
  | Clear
  | DrawBlock of string * string * string
  | Load of string * string
  | Add of string * string
  | Subtract of string * string
  | SkipEqual of string * string
  | SkipNotEqual of string * string
  | SkipKeyDown of string
  | Jump of string
  | Call of string
  | Return
  | Label of string
  | Storage of string * string

type generated_program = {
  code : instruction list;
  procedures : instruction list;
  storage : instruction list;
}

val generate : Ast.statement list -> generated_program
val to_assembly : generated_program -> string list
