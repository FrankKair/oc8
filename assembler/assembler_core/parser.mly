%{
module Isa_instruction = Chip8_isa.Instruction
module Assembly = Chip8_isa.Assembly
%}

%token LD ADD JP SE SNE CALL RET CLS
%token I K DT ST F B RND SKP SKNP DRW
%token OR AND XOR SUB SUBN SHR SHL
%token BYTE DOT COMMA COLON LBRACKET RBRACKET NEWLINE EOF
%token <int> INTEGER
%token <Chip8_isa.Register.t> REGISTER
%token <string> IDENT

%start <Chip8_isa.Assembly.program> program

%%

program:
  | EOF { [] }
  | NEWLINE rest=program { rest }
  | item=statement NEWLINE rest=program { item :: rest }
  | item=statement EOF { [item] }

statement:
  | name=IDENT COLON { Assembly.Define_label name }
  | item=instruction { Assembly.Instruction item }
  | item=directive { item }

instruction:
  | LD register=REGISTER COMMA value=INTEGER
      { Isa_instruction.Load (register, value) }
  | LD x=REGISTER COMMA y=REGISTER
      { Isa_instruction.LoadRegister (x, y) }
  | ADD register=REGISTER COMMA value=INTEGER
      { Isa_instruction.Add (register, value) }
  | ADD x=REGISTER COMMA y=REGISTER
      { Isa_instruction.AddRegister (x, y) }
  | ADD I COMMA register=REGISTER
      { Isa_instruction.AddIndex register }
  | JP target=address
      { Isa_instruction.Jump target }
  | JP register=REGISTER COMMA target=address
      {
        if register <> Chip8_isa.Register.V0 then
          invalid_arg "JP offset requires V0 for original CHIP-8";
        Isa_instruction.JumpOffset target
      }
  | SE register=REGISTER COMMA value=INTEGER
      { Isa_instruction.SkipIfEqual (register, value) }
  | SE x=REGISTER COMMA y=REGISTER
      { Isa_instruction.SkipIfRegisterEqual (x, y) }
  | SNE register=REGISTER COMMA value=INTEGER
      { Isa_instruction.SkipIfNotEqual (register, value) }
  | SNE x=REGISTER COMMA y=REGISTER
      { Isa_instruction.SkipIfRegisterNotEqual (x, y) }
  | CALL target=address
      { Isa_instruction.Call target }
  | RET
      { Isa_instruction.Return }
  | CLS
      { Isa_instruction.Cls }
  | LD I COMMA target=address
      { Isa_instruction.LoadIndex target }
  | LD register=REGISTER COMMA K
      { Isa_instruction.WaitStoreKey register }
  | LD register=REGISTER COMMA DT
      { Isa_instruction.ReadDelayTimer register }
  | LD DT COMMA register=REGISTER
      { Isa_instruction.SetDelayTimer register }
  | LD ST COMMA register=REGISTER
      { Isa_instruction.SetSoundTimer register }
  | LD F COMMA register=REGISTER
      { Isa_instruction.LoadFont register }
  | LD B COMMA register=REGISTER
      { Isa_instruction.StoreBcd register }
  | LD LBRACKET I RBRACKET COMMA register=REGISTER
      { Isa_instruction.StoreRegisters register }
  | LD register=REGISTER COMMA LBRACKET I RBRACKET
      { Isa_instruction.LoadRegisters register }
  | RND register=REGISTER COMMA mask=INTEGER
      { Isa_instruction.Random (register, mask) }
  | SKP register=REGISTER
      { Isa_instruction.SkipIfKeyPressed register }
  | SKNP register=REGISTER
      { Isa_instruction.SkipIfKeyNotPressed register }
  | AND x=REGISTER COMMA y=REGISTER
      { Isa_instruction.And (x, y) }
  | OR x=REGISTER COMMA y=REGISTER
      { Isa_instruction.Or (x, y) }
  | XOR x=REGISTER COMMA y=REGISTER
      { Isa_instruction.Xor (x, y) }
  | SUB x=REGISTER COMMA y=REGISTER
      { Isa_instruction.Sub (x, y) }
  | SUBN x=REGISTER COMMA y=REGISTER
      { Isa_instruction.Subn (x, y) }
  | SHR x=REGISTER COMMA y=REGISTER
      { Isa_instruction.ShiftRight (x, y) }
  | SHL x=REGISTER COMMA y=REGISTER
      { Isa_instruction.ShiftLeft (x, y) }
  | DRW x=REGISTER COMMA y=REGISTER COMMA height=INTEGER
      { Isa_instruction.Draw (x, y, height) }

address:
  | value=INTEGER { Assembly.Literal value }
  | name=IDENT { Assembly.Label name }

directive:
  | DOT BYTE values=separated_nonempty_list(COMMA, INTEGER)
      { Assembly.Bytes values }
