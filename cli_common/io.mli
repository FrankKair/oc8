val read_text : string -> string
val write_bytes : string -> bytes -> unit
val write_lines : string -> string list -> unit

val same_file : string -> string -> bool
(** [same_file input output] checks whether the paths refer to the same file,
    following symbolic links and recognising hard links. A missing output
    returns [false]. A missing input or other stat failure raises
    [Unix.Unix_error]. *)
