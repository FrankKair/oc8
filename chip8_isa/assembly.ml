type address = Literal of int | Label of string

type statement =
  | Define_label of string
  | Instruction of address Instruction.t
  | Bytes of int list

type program = statement list
