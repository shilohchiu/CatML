%{
open Lang
%}

%token <int> INT
%token <string> ID
%token TRUE
%token FALSE
%token TIMES
%token PLUS
%token LPAREN
%token RPAREN
%token LET
%token EQUALS
%token IN
%token IF
%token THEN
%token ELSE
%token EOF
%token COMMA
%token FUN
%token FIX
%token FIRST
%token SECOND
%token ARROW
%token DOT
%token APP


(* This token is only used to indicate precedence rules *)
%token APP

%nonassoc IN
%nonassoc ELSE
%nonassoc ARROW

%left APP
%left EQUALS
%left PLUS
%left TIMES
<<<<<<< HEAD
=======

%left FIRST SECOND

%left LET IF FUN FIX
%left ID INT TRUE FALSE LPAREN

%left APP

%left ARROW
>>>>>>> 7fee4eb7a15845c176f28425846017f7411b3a5e

%start <Lang.expr> prog

%%

prog:
  | e = expr; EOF { e }
  ;

expr:
  | i    = INT { Int i }
  | x    = ID  { Var x }
  | TRUE       { Bool true }
  | FALSE      { Bool false }
  | e1 = expr; EQUALS; e2 = expr { Equal (e1, e2) }
  | e1 = expr; TIMES;  e2 = expr { Mult(e1, e2) }
  | e1 = expr; PLUS;   e2 = expr { Plus(e1, e2) }
  | LET; x = ID; EQUALS; e1 = expr; IN; e2 = expr   { Let (x, e1, e2) }
  | IF; e1 = expr; THEN; e2 = expr; ELSE; e3 = expr { If (e1, e2, e3) }
  | LPAREN; e=expr; RPAREN {e}
  (* pair *)
  | LPAREN; e1=expr; COMMA; e2=expr; RPAREN {Pair(e1,e2)}
  (* fun *)
  | FUN; t = typ; x = ID; ARROW; e=expr {Fun(t, x,e)}
  (* application *)
  | e1 = expr; e2 = expr { App(e1, e2) } %prec APP 
  (* fix *)
  (* first *)
  | FIRST; e = expr { First(e) }
  (* second *)
  | SECOND; e = expr { Second(e) }
  (* fix *)
  | FIX; t=typ; f=ID; DOT; x=ID; ARROW; e=expr {Fix(t,f,x,e)}
  ;

typ:
  | INT_TYPE { INT }
  | BOOL_TYPE { BOOL }
  | typ1; TIMES; typ2; tau = typ { PAIR(typ1,typ2) }
  | typ; ARROW; typ; tau = typ { FUN(typ1,typ2) }
  | LPAREN; typ; RPAREN { typ }