%token LD ADD JP SE SNE CALL RET CLS
%token I K DT ST F B RND SKP SKNP DRW
%token OR AND XOR SUB SUBN SHR SHL
%token BYTE DOT COMMA COLON LBRACKET RBRACKET NEWLINE EOF
%token <int> REGISTER INTEGER
%token <string> IDENT

%start <Ast.statement list> program

%%

program:
  | EOF { [] }
  | NEWLINE rest=program { rest }
  | item=statement NEWLINE rest=program { item :: rest }
  | item=statement EOF { [item] }

statement:
  | name=IDENT COLON { Ast.Define_label name }
  | item=instruction { Ast.Instruction item }
  | item=directive { Ast.Directive item }

instruction:
  | LD register=REGISTER COMMA value=INTEGER
      { Ast.Load (register, value) }
  | LD x=REGISTER COMMA y=REGISTER
      { Ast.LoadRegister (x, y) }
  | ADD register=REGISTER COMMA value=INTEGER
      { Ast.Add (register, value) }
  | ADD x=REGISTER COMMA y=REGISTER
      { Ast.AddRegister (x, y) }
  | ADD I COMMA register=REGISTER
      { Ast.AddIndex register }
  | JP address=INTEGER
      { Ast.Jump (Ast.Literal address) }
  | JP name=IDENT
      { Ast.Jump (Ast.Label name) }
  | JP register=REGISTER COMMA target=address
      {
        if register <> 0 then
          invalid_arg "JP offset requires V0 for original CHIP-8";
        Ast.JumpOffset target
      }
  | SE register=REGISTER COMMA value=INTEGER
      { Ast.SkipIfEqual (register, value) }
  | SE x=REGISTER COMMA y=REGISTER
      { Ast.SkipIfRegisterEqual (x, y) }
  | SNE register=REGISTER COMMA value=INTEGER
      { Ast.SkipIfNotEqual (register, value) }
  | SNE x=REGISTER COMMA y=REGISTER
      { Ast.SkipIfRegisterNotEqual (x, y) }
  | CALL address=INTEGER
      { Ast.Call (Ast.Literal address) }
  | CALL name=IDENT
      { Ast.Call (Ast.Label name) }
  | RET
      { Ast.Return }
  | CLS
      { Ast.Cls }
  | LD I COMMA address=INTEGER
      { Ast.LoadIndex (Ast.Literal address) }
  | LD I COMMA name=IDENT
      { Ast.LoadIndex (Ast.Label name) }
  | LD register=REGISTER COMMA K
      { Ast.WaitStoreKey register }
  | LD register=REGISTER COMMA DT
      { Ast.ReadDelayTimer register }
  | LD DT COMMA register=REGISTER
      { Ast.SetDelayTimer register }
  | LD ST COMMA register=REGISTER
      { Ast.SetSoundTimer register }
  | LD F COMMA register=REGISTER
      { Ast.LoadFont register }
  | LD B COMMA register=REGISTER
      { Ast.StoreBcd register }
  | LD LBRACKET I RBRACKET COMMA register=REGISTER
      { Ast.StoreRegisters register }
  | LD register=REGISTER COMMA LBRACKET I RBRACKET
      { Ast.LoadRegisters register }
  | RND register=REGISTER COMMA mask=INTEGER
      { Ast.Random (register, mask) }
  | SKP register=REGISTER
      { Ast.SkipIfKeyPressed register }
  | SKNP register=REGISTER
      { Ast.SkipIfKeyNotPressed register }
  | AND x=REGISTER COMMA y=REGISTER
      { Ast.And (x, y) }
  | OR x=REGISTER COMMA y=REGISTER
      { Ast.Or (x, y) }
  | XOR x=REGISTER COMMA y=REGISTER
      { Ast.Xor (x, y) }
  | SUB x=REGISTER COMMA y=REGISTER
      { Ast.Sub (x, y) }
  | SUBN x=REGISTER COMMA y=REGISTER
      { Ast.Subn (x, y) }
  | SHR x=REGISTER COMMA y=REGISTER
      { Ast.ShiftRight (x, y) }
  | SHL x=REGISTER COMMA y=REGISTER
      { Ast.ShiftLeft (x, y) }
  | DRW x=REGISTER COMMA y=REGISTER COMMA height=INTEGER
      { Ast.Draw (x, y, height) }

address:
  | value=INTEGER { Ast.Literal value }
  | name=IDENT { Ast.Label name }

directive:
  | DOT BYTE values=byte_values { Ast.Bytes values }

byte_values:
  | value=INTEGER { [value] }
  | value=INTEGER COMMA rest=byte_values { value :: rest }
