%token LET EQUAL PLUS MINUS LPAREN RPAREN LBRACKET RBRACKET COMMA
%token <string> IDENTIFIER
%token <int> INTEGER
%token NEWLINE EOF
%token IF THEN ELSE END EQUAL_EQUAL NOT_EQUAL
%token LOOP WHILE DO BREAK FUNCTION
%token ARRAY
%token <Builtin.value_function> VALUE_FUNCTION
%token AMPERSAND PIPE CARET SHIFT_LEFT SHIFT_RIGHT

%left PIPE
%left CARET
%left AMPERSAND
%left SHIFT_LEFT SHIFT_RIGHT
%left PLUS MINUS

%start <Ast.statement list> program

%%

program:
  | EOF { [] }
  | NEWLINE rest=program { rest }
  | item=statement NEWLINE rest=program { item :: rest }
  | item=statement EOF { [item] }

statement:
  | LET name=IDENTIFIER EQUAL e=expression
      { Ast.Let (name, e) }
  | name=IDENTIFIER EQUAL e=expression
      { Ast.Assign (name, e) }
  | name=IDENTIFIER LPAREN args=separated_list(COMMA, expression) RPAREN
      { Ast.Call (name, args) }
  | IF c=condition THEN NEWLINE body=block otherwise=else_block END
      { Ast.If (c, body, otherwise) }
  | WHILE c=condition DO NEWLINE body=block END
      { Ast.While (c, body) }
  | LOOP NEWLINE body=block END
      { Ast.Loop body }
  | BREAK { Ast.Break }
  | FUNCTION name=IDENTIFIER LPAREN params=separated_list(COMMA, IDENTIFIER)
      RPAREN NEWLINE body=block END
      { Ast.Function (name, params, body) }
  | LET name=IDENTIFIER EQUAL ARRAY LPAREN size=INTEGER RPAREN
      { Ast.LetArray (name, size) }
  | name=IDENTIFIER LBRACKET index=expression RBRACKET EQUAL e=expression
      { Ast.ArrayWrite (name, index, e) }

else_block:
  | { [] }
  | ELSE NEWLINE body=block { body }

block:
  | { [] }
  | NEWLINE rest=block { rest }
  | item=statement NEWLINE rest=block { item :: rest }

condition:
  | x=expression EQUAL_EQUAL y=expression
      { Ast.Equals (x, y) }
  | x=expression NOT_EQUAL y=expression
      { Ast.NotEquals (x, y) }
  | name=IDENTIFIER LPAREN args=separated_list(COMMA, expression) RPAREN
      { Ast.Predicate (name, args) }

expression:
  | i=INTEGER
      { Ast.Integer i }
  | v=IDENTIFIER
      { Ast.Variable v }
  | LPAREN e=expression RPAREN
      { e }
  | x=expression PLUS y=expression
      { Ast.Add (x, y) }
  | x=expression MINUS y=expression
      { Ast.Subtract (x, y) }
  | x=expression AMPERSAND y=expression
      { Ast.Bitwise (Ast.And, x, y) }
  | x=expression PIPE y=expression
      { Ast.Bitwise (Ast.Or, x, y) }
  | x=expression CARET y=expression
      { Ast.Bitwise (Ast.Xor, x, y) }
  | x=expression SHIFT_LEFT y=expression
      { Ast.Bitwise (Ast.ShiftLeft, x, y) }
  | x=expression SHIFT_RIGHT y=expression
      { Ast.Bitwise (Ast.ShiftRight, x, y) }
  | fn=VALUE_FUNCTION LPAREN arg=expression RPAREN
      { Ast.ValueCall (fn, arg) }
  | name=IDENTIFIER LBRACKET index=expression RBRACKET
      { Ast.ArrayRead (name, index) }
