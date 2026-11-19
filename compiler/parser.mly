%token LET EQUAL
%token <string> IDENTIFIER
%token <int> INTEGER
%token NEWLINE EOF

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

expression:
  | i=INTEGER
      { Ast.Integer i }
  | v=IDENTIFIER
      { Ast.Variable v }
