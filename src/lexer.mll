{
open Parser
}

let white = [' ' '\t' '\n']+
let digit = ['0'-'9']
let int = '-'? digit+
let letter = ['a'-'z' 'A'-'Z' '_']
let id = letter+

rule read =
  parse
  | white { read lexbuf }
  | "True" { TRUE }
  | "False" { FALSE }
  | "*" { TIMES }
  | "+" { PLUS }
  | "(" { LPAREN }
  | ")" { RPAREN }
  | "Ref" { REF }
  | "!" { DEREF}
  | ":=" { ASSIGNMENT }
  | ";" { SEMICOLON }
  | "Let" { LET }
  | "=" { EQUALS }
  | "In" { IN }
  | "If" { IF }
  | "Then" { THEN }
  | "Else" { ELSE }
  | "Fun" { FUN }
  | "->" { ARROW }
  | "Fix" { FIX }
  | "First" { FIRST }
  | "Second" { SECOND }
  | "Int" { INT_TYPE }
  | "Bool" { BOOL_TYPE }
  | "Not" { NOT }
  | "," { COMMA }
  | "." { DOT }
  | id { ID (Lexing.lexeme lexbuf) }
  | int { INT (int_of_string (Lexing.lexeme lexbuf)) }
  | eof { EOF }
