let protect f =
  try Ok (f ()) with Sys_error message -> Error ("File error: " ^ message)

let read_text path =
  protect (fun () -> In_channel.with_open_text path In_channel.input_all)

let write_bytes path bytes =
  protect (fun () ->
      Out_channel.with_open_bin path (fun output ->
          Out_channel.output_bytes output bytes))

let write_lines path lines =
  protect (fun () ->
      Out_channel.with_open_text path (fun output ->
          List.iter (fun line -> Printf.fprintf output "%s\n" line) lines))
