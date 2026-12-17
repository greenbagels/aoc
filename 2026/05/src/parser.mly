%{
  open Ast
%}

%token <int> INT
%token LBRACKET
%token RBRACKET
%token ARROW
%token TIMES
%token DIV
%token BKSP
%token OCT
%token EOF

%start <Ast.expr> prog

%%

prog:
  | e = expr; EOF { e }
  ;

expr:
  | (* empty *) { [] }
  | e = expr; LBRACKET; r = rule; RBRACKET { r :: e }
  ;

rule:
  | i = INT { Append i }
  | TIMES; i = INT { Mult i }
  | DIV; i = INT { Div i }
  | i1 = INT; ARROW; i2 = INT { Replace (string_of_int i1, string_of_int i2) }
  | OCT { Oct }
  | BKSP { Bksp }
  ;
