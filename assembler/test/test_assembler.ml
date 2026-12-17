open Chip8_isa.Register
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
  assert (Encoder.encode (Ast.Or (V0, V1)) = 0x8011);
  assert (Encoder.encode (Ast.And (V0, V1)) = 0x8012);
  assert (Encoder.encode (Ast.Xor (V0, V1)) = 0x8013);
  assert (Encoder.encode (Ast.ShiftRight (V1, V2)) = 0x8126);
  assert (Encoder.encode (Ast.ShiftLeft (V1, V2)) = 0x812E);
  assert (Encoder.encode (Ast.Sub (V1, V2)) = 0x8125);
  assert (Encoder.encode (Ast.Subn (V1, V2)) = 0x8127);
  assert (Encoder.encode (Ast.Load (VF, 255)) = 0x6FFF);
  assert (Encoder.encode (Ast.LoadIndex 0xFFF) = 0xAFFF);
  assert (Encoder.encode (Ast.WaitStoreKey V5) = 0xF50A);
  assert (Encoder.encode (Ast.Draw (V0, V1, 3)) = 0xD013);
  assert (Encoder.encode Ast.Return = 0x00EE);
  (* An immediate byte cannot exceed 255. *)
  expect_invalid (Ast.Load (V0, 256));
  (* Sprite height occupies four bits: valid values are 0..15. *)
  expect_invalid (Ast.Draw (V0, V1, 16));
  assert (Encoder.encode (Ast.AddIndex V3) = 0xF31E);
  assert (Encoder.encode (Ast.LoadFont V4) = 0xF429);
  assert (Encoder.encode (Ast.StoreBcd V5) = 0xF533);
  assert (Encoder.encode (Ast.StoreRegisters V6) = 0xF655);
  assert (Encoder.encode (Ast.LoadRegisters V7) = 0xF765);
  assert (Encoder.encode (Ast.Random (V8, 0xAA)) = 0xC8AA);
  assert (Encoder.encode (Ast.JumpOffset 0x300) = 0xB300);
  (* A random mask is one byte; a jump address is twelve bits. *)
  expect_invalid (Ast.Random (V0, 256));
  expect_invalid (Ast.JumpOffset 0x1000)

let parse source = Parser.program Lexer.read (Lexing.from_string source)

let () =
  assert (parse "LD vf, 42" = [ Ast.Instruction (Ast.Load (VF, 42)) ]);
  (* Check the lexer/parser/resolver connection, including a forward label. *)
  let source =
    "ADD I, V3\nLD F, V4\nLD B, V5\nLD [I], V6\nLD V7, [I]\n\
     RND V8, 0xAA\nJP V0, stop\nstop:\nJP stop"
  in
  assert (
    Resolver.resolve (parse source)
    = [
        Encoder.Instruction (Ast.AddIndex V3);
        Encoder.Instruction (Ast.LoadFont V4);
        Encoder.Instruction (Ast.StoreBcd V5);
        Encoder.Instruction (Ast.StoreRegisters V6);
        Encoder.Instruction (Ast.LoadRegisters V7);
        Encoder.Instruction (Ast.Random (V8, 0xAA));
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
