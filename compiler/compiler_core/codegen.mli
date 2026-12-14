type register =
  | V0
  | V1
  | V2
  | V3
  | V4
  | V5
  | V6
  | V7
  | V8
  | V9
  | VA
  | VB
  | VC
  | VD
  | VE
  | VF

type instruction =
  | Clear
  | DrawBlock of register * register * int
  | LoadImmediate of register * int
  | LoadRegister of register * register
  | LoadIndex of string
  | LoadRegisters of register
  | StoreRegisters of register
  | ReadDelayTimer of register
  | SetDelayTimer of register
  | AddIndex of register
  | AddImmediate of register * int
  | AddRegister of register * register
  | Subtract of register * register
  | Bitwise of Ast.bitwise_operator * register * register
  | Random of register * int
  | SkipEqual of register * int
  | SkipNotEqual of register * int
  | SkipRegisterEqual of register * register
  | SkipRegisterNotEqual of register * register
  | SkipKeyDown of register
  | Jump of string
  | Call of string
  | Return
  | Label of string
  | Storage of string * int list

type generated_program = {
  code : instruction list;
  procedures : instruction list;
  storage : instruction list;
}

val generate : Ast.statement list -> generated_program
