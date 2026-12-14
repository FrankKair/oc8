(* Source instructions may refer to addresses that are not known yet. *)
type address = Literal of int | Label of string

type 'address instruction =
  | Load of int * int
  | Add of int * int
  | Jump of 'address
  | JumpOffset of 'address
  | SkipIfEqual of int * int
  | SkipIfRegisterEqual of int * int
  | SkipIfNotEqual of int * int
  | SkipIfRegisterNotEqual of int * int
  | Call of 'address
  | Return
  | Cls
  | LoadIndex of 'address
  | AddIndex of int
  | LoadFont of int
  | StoreBcd of int
  | StoreRegisters of int
  | LoadRegisters of int
  | Random of int * int
  | LoadRegister of int * int
  | AddRegister of int * int
  | SkipIfKeyPressed of int
  | SkipIfKeyNotPressed of int
  | WaitStoreKey of int
  | ReadDelayTimer of int
  | SetDelayTimer of int
  | SetSoundTimer of int
  | And of int * int
  | Or of int * int
  | Xor of int * int
  | Sub of int * int
  | Subn of int * int
  | ShiftLeft of int * int
  | ShiftRight of int * int
  | Draw of int * int * int

type unresolved = address instruction
type resolved = int instruction
type directive = Bytes of int list

type statement =
  | Define_label of string
  | Instruction of unresolved
  | Directive of directive
