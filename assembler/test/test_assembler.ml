open Assembler_core

let expect_invalid instruction =
  let rejected =
    try
      ignore (Encoder.encode instruction);
      false
    with Invalid_argument _ -> true
  in
  assert rejected

let () =
  assert (Encoder.encode (Encoder.Or (0, 1)) = 0x8011);
  assert (Encoder.encode (Encoder.And (0, 1)) = 0x8012);
  assert (Encoder.encode (Encoder.Xor (0, 1)) = 0x8013);
  assert (Encoder.encode (Encoder.ShiftRight (1, 2)) = 0x8126);
  assert (Encoder.encode (Encoder.ShiftLeft (1, 2)) = 0x812E);
  assert (Encoder.encode (Encoder.Sub (1, 2)) = 0x8125);
  assert (Encoder.encode (Encoder.Subn (1, 2)) = 0x8127);
  assert (Encoder.encode (Encoder.Load (15, 255)) = 0x6FFF);
  assert (Encoder.encode (Encoder.LoadIndex 0xFFF) = 0xAFFF);
  assert (Encoder.encode (Encoder.WaitStoreKey 5) = 0xF50A);
  assert (Encoder.encode (Encoder.Draw (0, 1, 3)) = 0xD013);
  assert (Encoder.encode Encoder.Return = 0x00EE);
  expect_invalid (Encoder.Load (16, 0));
  expect_invalid (Encoder.Load (0, 256));
  expect_invalid (Encoder.Draw (0, 1, 16))
