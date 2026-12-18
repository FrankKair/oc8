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
