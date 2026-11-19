type expression =
  | Integer of int
  | Variable of string

type statement =
  | Let of string * expression
