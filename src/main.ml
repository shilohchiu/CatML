open Lang

let parse (s : string) : expr =
  let lexbuf = Lexing.from_string s in
  let ast = Parser.prog Lexer.read lexbuf in
  ast

(* application parsing tests *)
let%test "APP_ASSOC" = parse "f 10 20 30 40" = App(App (App (App (Var "f", Int 10), Int 20), Int 30), Int 40)
let%test "APP_PREC1" = parse "Let f = (Fun Int y -> 1 + y) In (f 10) + (f 11)" = Let("f", Fun(INT, "y", Plus(Int(1), Var("y"))),Plus(App(Var "f",Int 10), App(Var "f", Int 11)))
let%test "APP_PREC2" = parse "Fix Int->Int m.x -> m (x+1)1" = Fix (FUN(INT,INT),"m","x",App(App(Var "m", Plus (Var "x", Int 1)),Int 1))
let%test "APP_PAREN_PREC" = parse "(Fix Int->Int m.x -> m (x+1))1" = App(Fix(FUN(INT,INT),"m","x",App(Var "m", Plus(Var "x", Int 1))), Int 1)
let%test "APP_PAREN_ASSOC" = parse "(f (f (f 2)))" = App(Var "f",App(Var "f",App(Var "f",Int 2)))
(* let parsing *)
let%test "LET_VAR" = parse "Let f = 2 In f + 2" = Let("f",Int 2,Plus(Var "f", Int 2))



let run_string (s: string) =
  let expr = parse s in
  match type_of_expr (empty_context, expr) with
  | None -> Printf.printf "Error! Type checking failed!"
  | Some _ -> execute expr empty_store

let string_of_file (file_name : string) : string = 
  In_channel.with_open_text file_name In_channel.input_all

let run (file_name : string) =
  run_string (string_of_file file_name)


(* evaluation tests *)
let%test "FACT" = return_string (parse (string_of_file "../examples/factorial.catml")) empty_store = "120"
let%test "PROL" = return_string (parse (string_of_file "../examples/proliferate.catml")) empty_store = "256"
let%test "FLIP" = return_string (parse (string_of_file "../examples/flip.catml")) empty_store = "False"
let%test "ADDI" = return_string (parse (string_of_file "../examples/addi.catml")) empty_store = "5"
let%test "EXAM" = return_string (parse (string_of_file "../examples/example.catml")) empty_store = "105"
let%test "UNRE" = return_string (parse (string_of_file "../examples/unreadable.catml")) empty_store = "False"
let%test "EVEN" = return_string (parse (string_of_file "../examples/even.catml")) empty_store = "False"
let%test "FIRST" = return_string (parse (string_of_file "../examples/first.catml")) empty_store = "Fun (x : Int) -> (x + 2)"
let%test "SECOND" = return_string (parse (string_of_file "../examples/second.catml")) empty_store = "Unit"
