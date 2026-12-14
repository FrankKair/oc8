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
  assert (Encoder.encode (Ast.Or (0, 1)) = 0x8011);
  assert (Encoder.encode (Ast.And (0, 1)) = 0x8012);
  assert (Encoder.encode (Ast.Xor (0, 1)) = 0x8013);
  assert (Encoder.encode (Ast.ShiftRight (1, 2)) = 0x8126);
  assert (Encoder.encode (Ast.ShiftLeft (1, 2)) = 0x812E);
  assert (Encoder.encode (Ast.Sub (1, 2)) = 0x8125);
  assert (Encoder.encode (Ast.Subn (1, 2)) = 0x8127);
  assert (Encoder.encode (Ast.Load (15, 255)) = 0x6FFF);
  assert (Encoder.encode (Ast.LoadIndex 0xFFF) = 0xAFFF);
  assert (Encoder.encode (Ast.WaitStoreKey 5) = 0xF50A);
  assert (Encoder.encode (Ast.Draw (0, 1, 3)) = 0xD013);
  assert (Encoder.encode Ast.Return = 0x00EE);
  (* Register indices are 0..15: there is no V16. *)
  expect_invalid (Ast.Load (16, 0));
  (* An immediate byte cannot exceed 255. *)
  expect_invalid (Ast.Load (0, 256));
  (* Sprite height occupies four bits: valid values are 0..15. *)
  expect_invalid (Ast.Draw (0, 1, 16));
  assert (Encoder.encode (Ast.AddIndex 3) = 0xF31E);
  assert (Encoder.encode (Ast.LoadFont 4) = 0xF429);
  assert (Encoder.encode (Ast.StoreBcd 5) = 0xF533);
  assert (Encoder.encode (Ast.StoreRegisters 6) = 0xF655);
  assert (Encoder.encode (Ast.LoadRegisters 7) = 0xF765);
  assert (Encoder.encode (Ast.Random (8, 0xAA)) = 0xC8AA);
  assert (Encoder.encode (Ast.JumpOffset 0x300) = 0xB300);
  (* These forms also require a four-bit register index. *)
  expect_invalid (Ast.AddIndex 16);
  expect_invalid (Ast.LoadFont 16);
  expect_invalid (Ast.StoreBcd 16);
  expect_invalid (Ast.StoreRegisters 16);
  expect_invalid (Ast.LoadRegisters 16);
  expect_invalid (Ast.Random (16, 0));
  (* A random mask is one byte; a jump address is twelve bits. *)
  expect_invalid (Ast.Random (0, 256));
  expect_invalid (Ast.JumpOffset 0x1000)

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
        Encoder.Instruction (Ast.AddIndex 3);
        Encoder.Instruction (Ast.LoadFont 4);
        Encoder.Instruction (Ast.StoreBcd 5);
        Encoder.Instruction (Ast.StoreRegisters 6);
        Encoder.Instruction (Ast.LoadRegisters 7);
        Encoder.Instruction (Ast.Random (8, 0xAA));
        Encoder.Instruction (Ast.JumpOffset 0x20E);
        Encoder.Instruction (Ast.Jump 0x20E);
      ]);
  (* BNNN always adds V0; accepting V1 here would silently change meaning. *)
  let rejected =
    try
      ignore (parse "JP V1, 0x300");
      false
    with Invalid_argument _ -> true
  in
  assert rejected

let () =
  let source =
    "LD I, data\nCALL update\nJP 0x200\ndata:\n.byte 1, 2, 3\nupdate:\nRET"
  in
  assert (
    Resolver.resolve (parse source)
    = [
        Encoder.Instruction (Ast.LoadIndex 0x206);
        Encoder.Instruction (Ast.Call 0x209);
        Encoder.Instruction (Ast.Jump 0x200);
        Encoder.Bytes [ 1; 2; 3 ];
        Encoder.Instruction Ast.Return;
      ])
