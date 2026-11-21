type instruction = Load of string * string

val generate : Ast.statement list -> instruction list
val to_assembly : instruction list -> string list
