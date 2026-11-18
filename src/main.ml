open Lang

let parse (s : string) : expr =
  let lexbuf = Lexing.from_string s in
  let ast = Parser.prog Lexer.read lexbuf in
  ast

let run_string (s: string) =
  let expr = parse s in
  match type_of_expr (empty_context, expr) with
  | None -> Printf.printf "Error! Type checking failed!"
  | Some _ -> execute expr empty_store

let string_of_file (file_name : string) : string = 
  In_channel.with_open_text file_name In_channel.input_all

let run (file_name : string) =
  run_string (string_of_file file_name)
