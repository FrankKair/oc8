type procedure = Clear | DrawBlock | WaitTicks | SetDelay
type predicate = KeyDown | DelayActive
type value_function = Random

val find_procedure : string -> procedure option
val find_predicate : string -> predicate option
val find_value_function : string -> value_function option
val is_reserved : string -> bool
val procedure_arity : procedure -> int
val predicate_arity : predicate -> int
