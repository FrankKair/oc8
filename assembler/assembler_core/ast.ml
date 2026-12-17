(* Source instructions may refer to addresses that are not known yet. *)
type address = Literal of int | Label of string

type register = Chip8_isa.Register.t

type 'address instruction =
  | Load of register * int
  | Add of register * int
  | Jump of 'address
  | JumpOffset of 'address
  | SkipIfEqual of register * int
  | SkipIfRegisterEqual of register * register
  | SkipIfNotEqual of register * int
  | SkipIfRegisterNotEqual of register * register
  | Call of 'address
  | Return
  | Cls
  | LoadIndex of 'address
  | AddIndex of register
  | LoadFont of register
  | StoreBcd of register
  | StoreRegisters of register
  | LoadRegisters of register
  | Random of register * int
  | LoadRegister of register * register
  | AddRegister of register * register
  | SkipIfKeyPressed of register
  | SkipIfKeyNotPressed of register
  | WaitStoreKey of register
  | ReadDelayTimer of register
  | SetDelayTimer of register
  | SetSoundTimer of register
  | And of register * register
  | Or of register * register
  | Xor of register * register
  | Sub of register * register
  | Subn of register * register
  | ShiftLeft of register * register
  | ShiftRight of register * register
  | Draw of register * register * int

type unresolved = address instruction
type resolved = int instruction
type directive = Bytes of int list

type statement =
  | Define_label of string
  | Instruction of unresolved
  | Directive of directive
