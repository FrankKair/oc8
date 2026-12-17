open Chip8_isa

let () =
  for index = 0 to 15 do
    match Register.of_int index with
    | None -> failwith (Printf.sprintf "Missing register %d" index)
    | Some register ->
        assert (Register.to_int register = index);
        assert (Register.to_string register = Printf.sprintf "V%X" index)
  done;
  assert (Register.of_int (-1) = None);
  assert (Register.of_int 16 = None);
  assert (Register.of_int 15 = Some Register.VF)
