let read_text path = In_channel.with_open_text path In_channel.input_all

let write_bytes path bytes =
  Out_channel.with_open_bin path (fun output ->
      Out_channel.output_bytes output bytes)

let write_lines path lines =
  Out_channel.with_open_text path (fun output ->
      List.iter (fun line -> Printf.fprintf output "%s\n" line) lines)

let same_file input_path output_path =
  let input = Unix.stat input_path in
  try
    let output = Unix.stat output_path in
    input.st_dev = output.st_dev && input.st_ino = output.st_ino
  with Unix.Unix_error (Unix.ENOENT, _, _) -> false
