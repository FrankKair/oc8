type expression =
  | Integer of int
  | Variable of string
  | Add of expression * expression
  | Subtract of expression * expression
  | ArrayRead of string * int

type condition =
  | Equals of expression * expression
  | NotEquals of expression * expression
  | Predicate of string * expression list

type statement =
  | Let of string * expression
  | Assign of string * expression
  | Call of string * expression list
  | If of condition * statement list * statement list
  | Loop of statement list
  | While of condition * statement list
  | Break
  | Function of string * string list * statement list
  | LetArray of string * int
  | ArrayWrite of string * int * expression
