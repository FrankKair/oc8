type bitwise_operator = And | Or | Xor | ShiftLeft | ShiftRight

type expression =
  | Integer of int
  | Variable of string
  | Add of expression * expression
  | Subtract of expression * expression
  | Bitwise of bitwise_operator * expression * expression
  | ValueCall of Builtin.value_function * expression
  | ArrayRead of string * expression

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
  | ArrayWrite of string * expression * expression
