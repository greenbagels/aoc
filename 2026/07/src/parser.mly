%{
open Ast
%}

%token <int> INT
%token <string> ID
%token ISAT
%token COMMA
%token ISBETWEEN
%token IS
%token FROM
%token AND
%token NEWLINE
%token EOF

%start <Ast.expr> prog

%%

prog:
  | e = expr; EOF {e}
  ;

expr:
  | (* empty *) { [] }
  | e = expr; v = value {v :: e}
  ;

value:
  | id = ID; ISAT; x = INT; COMMA; y = INT; NEWLINE { Abs (id, (x, y)) }
  | id1 = ID; IS; x = INT; COMMA; y = INT; FROM; id2 = ID; NEWLINE { Rel (id1, ((x, y), id2)) }
  | id1 = ID; ISBETWEEN; id2 = ID; AND; id3 = ID; NEWLINE { Mid (id1, (id2, id3)) }
  ;
