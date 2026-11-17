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
  (* Register indices are 0..15: there is no V16. *)
  expect_invalid (Encoder.Load (16, 0));
  (* An immediate byte cannot exceed 255. *)
  expect_invalid (Encoder.Load (0, 256));
  (* Sprite height occupies four bits: valid values are 0..15. *)
  expect_invalid (Encoder.Draw (0, 1, 16));
  assert (Encoder.encode (Encoder.AddIndex 3) = 0xF31E);
  assert (Encoder.encode (Encoder.LoadFont 4) = 0xF429);
  assert (Encoder.encode (Encoder.StoreBcd 5) = 0xF533);
  assert (Encoder.encode (Encoder.StoreRegisters 6) = 0xF655);
  assert (Encoder.encode (Encoder.LoadRegisters 7) = 0xF765);
  assert (Encoder.encode (Encoder.Random (8, 0xAA)) = 0xC8AA);
  assert (Encoder.encode (Encoder.JumpOffset 0x300) = 0xB300);
  (* These forms also require a four-bit register index. *)
  expect_invalid (Encoder.AddIndex 16);
  expect_invalid (Encoder.LoadFont 16);
  expect_invalid (Encoder.StoreBcd 16);
  expect_invalid (Encoder.StoreRegisters 16);
  expect_invalid (Encoder.LoadRegisters 16);
  expect_invalid (Encoder.Random (16, 0));
  (* A random mask is one byte; a jump address is twelve bits. *)
  expect_invalid (Encoder.Random (0, 256));
  expect_invalid (Encoder.JumpOffset 0x1000)

let parse source = Parser.program Lexer.read (Lexing.from_string source)

let () =
  (* Check the lexer/parser/resolver connection, including a forward label. *)
  let source =
    "ADD I, V3\nLD F, V4\nLD B, V5\nLD [I], V6\nLD V7, [I]\n\
     RND V8, 0xAA\nJP V0, stop\nstop:\nJP stop"
  in
  assert (
    Resolver.resolve (parse source)
    = [
        Encoder.Instruction (Encoder.AddIndex 3);
        Encoder.Instruction (Encoder.LoadFont 4);
        Encoder.Instruction (Encoder.StoreBcd 5);
        Encoder.Instruction (Encoder.StoreRegisters 6);
        Encoder.Instruction (Encoder.LoadRegisters 7);
        Encoder.Instruction (Encoder.Random (8, 0xAA));
        Encoder.Instruction (Encoder.JumpOffset 0x20E);
        Encoder.Instruction (Encoder.Jump 0x20E);
      ]);
  (* BNNN always adds V0; accepting V1 here would silently change meaning. *)
  let rejected =
    try
      ignore (parse "JP V1, 0x300");
      false
    with Invalid_argument _ -> true
  in
  assert rejected
