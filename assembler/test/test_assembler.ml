open Chip8_isa.Register
open Assembler_core
module Instruction = Chip8_isa.Instruction

let expect_invalid instruction =
  let rejected =
    try
      ignore (Encoder.encode instruction);
      false
    with Invalid_argument _ -> true
  in
  assert rejected

let () =
  assert (Encoder.encode (Instruction.Or (V0, V1)) = 0x8011);
  assert (Encoder.encode (Instruction.And (V0, V1)) = 0x8012);
  assert (Encoder.encode (Instruction.Xor (V0, V1)) = 0x8013);
  assert (Encoder.encode (Instruction.ShiftRight (V1, V2)) = 0x8126);
  assert (Encoder.encode (Instruction.ShiftLeft (V1, V2)) = 0x812E);
  assert (Encoder.encode (Instruction.Sub (V1, V2)) = 0x8125);
  assert (Encoder.encode (Instruction.Subn (V1, V2)) = 0x8127);
  assert (Encoder.encode (Instruction.Load (VF, 255)) = 0x6FFF);
  assert (Encoder.encode (Instruction.LoadIndex 0xFFF) = 0xAFFF);
  assert (Encoder.encode (Instruction.WaitStoreKey V5) = 0xF50A);
  assert (Encoder.encode (Instruction.Draw (V0, V1, 3)) = 0xD013);
  assert (Encoder.encode Instruction.Return = 0x00EE);
  (* An immediate byte cannot exceed 255. *)
  expect_invalid (Instruction.Load (V0, 256));
  (* Sprite height occupies four bits: valid values are 0..15. *)
  expect_invalid (Instruction.Draw (V0, V1, 16));
  assert (Encoder.encode (Instruction.AddIndex V3) = 0xF31E);
  assert (Encoder.encode (Instruction.LoadFont V4) = 0xF429);
  assert (Encoder.encode (Instruction.StoreBcd V5) = 0xF533);
  assert (Encoder.encode (Instruction.StoreRegisters V6) = 0xF655);
  assert (Encoder.encode (Instruction.LoadRegisters V7) = 0xF765);
  assert (Encoder.encode (Instruction.Random (V8, 0xAA)) = 0xC8AA);
  assert (Encoder.encode (Instruction.JumpOffset 0x300) = 0xB300);
  (* A random mask is one byte; a jump address is twelve bits. *)
  expect_invalid (Instruction.Random (V0, 256));
  expect_invalid (Instruction.JumpOffset 0x1000)

let parse source = Parser.program Lexer.read (Lexing.from_string source)

let () =
  List.iter
    (fun source ->
      assert (
        Assembler.assemble (parse source) = Error "Empty ROM: no bytes emitted"))
    [ ""; "; just a comment"; "start:\n" ];
  assert (Assembler.assemble (parse ".byte 0") = Ok (Bytes.of_string "\x00"))

let () =
  let open Instruction in
  assert (map_address int_of_string (Jump "0x208") = Jump 0x208);
  assert (map_address (fun _ -> assert false) (Load (V0, 42)) = Load (V0, 42))

let () =
  assert (Assembler.parse "LD V0, 42" = Ok (parse "LD V0, 42"));
  List.iter
    (fun source ->
      match Assembler.parse source with
      | Error message ->
          assert (String.starts_with ~prefix:"Line 2, column " message)
      | Ok _ -> failwith "Expected a parse error on line 2")
    [ "CLS\nLD @, 42"; "CLS\nLD V0 42"; "CLS\nJP V1, 0x200" ]

let () =
  assert (
    Assembler.assemble (parse "LD V0, 42") = Ok (Bytes.of_string "\x60\x2A"));
  assert (
    Assembler.assemble (parse "JP missing")
    = Error "Label resolution error: Undefined label: missing");
  assert (
    Assembler.assemble (parse "LD V0, 256")
    = Error "Encoding error: immediate value must be between 0 and 255; got 256")

let () =
  assert (
    parse "LD vf, 42"
    = [ Chip8_isa.Assembly.Instruction (Instruction.Load (VF, 42)) ]);
  (* Check the lexer/parser/resolver connection, including a forward label. *)
  let source =
    "ADD I, V3\n\
     LD F, V4\n\
     LD B, V5\n\
     LD [I], V6\n\
     LD V7, [I]\n\
     RND V8, 0xAA\n\
     JP V0, stop\n\
     stop:\n\
     JP stop"
  in
  assert (
    Resolver.resolve (parse source)
    = [
        Encoder.Instruction (Instruction.AddIndex V3);
        Encoder.Instruction (Instruction.LoadFont V4);
        Encoder.Instruction (Instruction.StoreBcd V5);
        Encoder.Instruction (Instruction.StoreRegisters V6);
        Encoder.Instruction (Instruction.LoadRegisters V7);
        Encoder.Instruction (Instruction.Random (V8, 0xAA));
        Encoder.Instruction (Instruction.JumpOffset 0x20E);
        Encoder.Instruction (Instruction.Jump 0x20E);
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
        Encoder.Instruction (Instruction.LoadIndex 0x206);
        Encoder.Instruction (Instruction.Call 0x209);
        Encoder.Instruction (Instruction.Jump 0x200);
        Encoder.Bytes [ 1; 2; 3 ];
        Encoder.Instruction Instruction.Return;
      ])

let () =
  let source =
    "start:\n\
     LD V0, 42\n\
     LD V1, VF\n\
     ADD V0, 1\n\
     ADD V0, V1\n\
     ADD I, V1\n\
     JP 0x200\n\
     JP V0, start\n\
     SE V0, 2\n\
     SE V0, V1\n\
     SNE V0, 2\n\
     SNE V0, V1\n\
     CALL start\n\
     RET\n\
     CLS\n\
     LD I, data\n\
     LD V0, K\n\
     LD V0, DT\n\
     LD DT, V0\n\
     LD ST, V0\n\
     LD F, V0\n\
     LD B, V0\n\
     LD [I], V1\n\
     LD V1, [I]\n\
     RND VF, 127\n\
     SKP V0\n\
     SKNP V0\n\
     AND V0, V1\n\
     OR V0, V1\n\
     XOR V0, V1\n\
     SUB V0, V1\n\
     SUBN V0, V1\n\
     SHR V0, V1\n\
     SHL V0, V1\n\
     DRW V0, V1, 4\n\
     data:\n\
     .byte 240, 144, 240"
  in
  let program = parse source in
  let printed =
    Chip8_isa.Assembly_printer.to_assembly program |> String.concat "\n"
  in
  assert (parse printed = program)
