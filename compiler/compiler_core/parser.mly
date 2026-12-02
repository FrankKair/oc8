%token LET EQUAL PLUS LPAREN RPAREN
%token <string> IDENTIFIER
%token <int> INTEGER
%token NEWLINE EOF

%left PLUS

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

expression:
  | i=INTEGER
      { Ast.Integer i }
  | v=IDENTIFIER
      { Ast.Variable v }
  | LPAREN e=expression RPAREN
      { e }
  | x=expression PLUS y=expression
      { Ast.Add (x, y) }
