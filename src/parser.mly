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
%token NOT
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
%token BOOL_TYPE
%token INT_TYPE
%token REF
%token DEREF
%token ASSIGNMENT
%token SEMICOLON

(* This token is only used to indicate precedence rules *)
%token APP

%nonassoc IN
%nonassoc ELSE
%left ARROW

%left LET IF FUN FIX
%right SEMICOLON

%left ASSIGNMENT
%left EQUALS
%left PLUS
%left TIMES

%left FIRST SECOND REF DEREF NOT
%nonassoc ID INT TRUE FALSE LPAREN
%left APP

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
  | LPAREN; RPAREN { Unit }
  | LPAREN; e=expr; RPAREN {e}
  (* pair *)
  | LPAREN; e1=expr; COMMA; e2=expr; RPAREN {Pair(e1, e2)}
  (* fun *)
  | FUN; t = catml_type; x = ID; ARROW; e=expr {Fun(t, x, e)}
  (* application *)
  | e1 = expr; e2 = expr { App(e1, e2) } %prec APP 
  (* fix *)
  (* first *)
  | FIRST; e = expr { First(e) }
  | NOT; e = expr { Not(e) }
  (* second *)
  | SECOND; e = expr { Second(e) }
  (* fix *)
  | FIX; t=catml_type; f=ID; DOT; x=ID; ARROW; e=expr {Fix(t,f,x,e)}
  (* Mutable refs *)
  | REF; e = expr { Ref(e) }
  | DEREF; e = expr { Deref(e) }
  | e1 = expr; ASSIGNMENT; e2 = expr { Assignment(e1, e2) }
  (* Syntax sugar of e1;e2 *)
  | e1 = expr; SEMICOLON; e2 = expr { Let("<ghost>", e1, e2) }
  ;

catml_type:
  | t = fun_type { t }

fun_type:
  | t1=pair_type; ARROW; t2=fun_type { FUN(t1,t2) }
  | t = pair_type { t }

pair_type:
  | t1=simp_type; TIMES; t2=pair_type { PAIR(t1,t2) }
  | t = simp_type { t }

simp_type:
  | INT_TYPE { INT }
  | BOOL_TYPE { BOOL }
  | REF; t=simp_type { REF (t)  }
  | LPAREN; RPAREN { UNIT }
  | LPAREN; t=catml_type; RPAREN { t }
