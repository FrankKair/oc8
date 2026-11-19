type expression =
  | Integer of int
  | Variable of string
  | Add of expression * expression

type statement =
  | Let of string * expression
  | Assign of string * expression
