type 'address t =
  | Load of Register.t * int
  | Add of Register.t * int
  | Jump of 'address
  | JumpOffset of 'address
  | SkipIfEqual of Register.t * int
  | SkipIfRegisterEqual of Register.t * Register.t
  | SkipIfNotEqual of Register.t * int
  | SkipIfRegisterNotEqual of Register.t * Register.t
  | Call of 'address
  | Return
  | Cls
  | LoadIndex of 'address
  | AddIndex of Register.t
  | LoadFont of Register.t
  | StoreBcd of Register.t
  | StoreRegisters of Register.t
  | LoadRegisters of Register.t
  | Random of Register.t * int
  | LoadRegister of Register.t * Register.t
  | AddRegister of Register.t * Register.t
  | SkipIfKeyPressed of Register.t
  | SkipIfKeyNotPressed of Register.t
  | WaitStoreKey of Register.t
  | ReadDelayTimer of Register.t
  | SetDelayTimer of Register.t
  | SetSoundTimer of Register.t
  | And of Register.t * Register.t
  | Or of Register.t * Register.t
  | Xor of Register.t * Register.t
  | Sub of Register.t * Register.t
  | Subn of Register.t * Register.t
  | ShiftLeft of Register.t * Register.t
  | ShiftRight of Register.t * Register.t
  | Draw of Register.t * Register.t * int

(** [map_address f instruction] applies [f] only to address operands. Registers,
    immediate values and other operands are preserved. *)
let map_address f = function
  | Load (register, value) -> Load (register, value)
  | Add (register, value) -> Add (register, value)
  | Jump address -> Jump (f address)
  | JumpOffset address -> JumpOffset (f address)
  | SkipIfEqual (register, value) -> SkipIfEqual (register, value)
  | SkipIfRegisterEqual (x, y) -> SkipIfRegisterEqual (x, y)
  | SkipIfNotEqual (register, value) -> SkipIfNotEqual (register, value)
  | SkipIfRegisterNotEqual (x, y) -> SkipIfRegisterNotEqual (x, y)
  | Call address -> Call (f address)
  | Return -> Return
  | Cls -> Cls
  | LoadIndex address -> LoadIndex (f address)
  | AddIndex register -> AddIndex register
  | LoadFont register -> LoadFont register
  | StoreBcd register -> StoreBcd register
  | StoreRegisters register -> StoreRegisters register
  | LoadRegisters register -> LoadRegisters register
  | Random (register, mask) -> Random (register, mask)
  | LoadRegister (x, y) -> LoadRegister (x, y)
  | AddRegister (x, y) -> AddRegister (x, y)
  | SkipIfKeyPressed register -> SkipIfKeyPressed register
  | SkipIfKeyNotPressed register -> SkipIfKeyNotPressed register
  | WaitStoreKey register -> WaitStoreKey register
  | ReadDelayTimer register -> ReadDelayTimer register
  | SetDelayTimer register -> SetDelayTimer register
  | SetSoundTimer register -> SetSoundTimer register
  | And (x, y) -> And (x, y)
  | Or (x, y) -> Or (x, y)
  | Xor (x, y) -> Xor (x, y)
  | Sub (x, y) -> Sub (x, y)
  | Subn (x, y) -> Subn (x, y)
  | ShiftLeft (x, y) -> ShiftLeft (x, y)
  | ShiftRight (x, y) -> ShiftRight (x, y)
  | Draw (x, y, height) -> Draw (x, y, height)
