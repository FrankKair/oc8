%token LET EQUAL PLUS MINUS LPAREN RPAREN
%token <string> IDENTIFIER
%token <int> INTEGER
%token NEWLINE EOF
%token IF THEN ELSE END EQUAL_EQUAL NOT_EQUAL
%token WHILE DO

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
  | name=IDENTIFIER LPAREN RPAREN
      { Ast.Call name }
  | IF c=condition THEN NEWLINE body=block otherwise=else_block END
      { Ast.If (c, body, otherwise) }
  | WHILE c=condition DO NEWLINE body=block END
      { Ast.While (c, body) }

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
