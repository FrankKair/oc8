type procedure = Clear | DrawBlock | WaitTicks | SetDelay
type predicate = KeyDown | DelayActive
type value_function = Random

let find_procedure = function
  | "clear" -> Some Clear
  | "draw_block" -> Some DrawBlock
  | "wait_ticks" -> Some WaitTicks
  | "set_delay" -> Some SetDelay
  | _ -> None

let find_predicate = function
  | "key_down" -> Some KeyDown
  | "delay_active" -> Some DelayActive
  | _ -> None

let find_value_function = function "random" -> Some Random | _ -> None

let is_reserved name =
  Option.is_some (find_procedure name)
  || Option.is_some (find_predicate name)
  || Option.is_some (find_value_function name)

let procedure_arity = function
  | Clear -> 0
  | DrawBlock -> 2
  | WaitTicks | SetDelay -> 1

let predicate_arity = function KeyDown -> 1 | DelayActive -> 0
