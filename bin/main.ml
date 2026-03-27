open Cobol_transpiler

let string_of_token = function
  | Lexer.Dot -> "Dot"
  | Lexer.Comma -> "Comma"
  | Lexer.LParen -> "LParen"
  | Lexer.RParen -> "RParen"
  | Lexer.Plus -> "Plus"
  | Lexer.Minus -> "Minus"
  | Lexer.Star -> "Star"
  | Lexer.Slash -> "Slash"
  | Lexer.Equal -> "Equal"
  | Lexer.Greater -> "Greater"
  | Lexer.Less -> "Less"
  | Lexer.GreaterEqual -> "GreaterEqual"
  | Lexer.LessEqual -> "LessEqual"
  | Lexer.NotEqual -> "NotEqual"
  | Lexer.Keyword s -> "Keyword(" ^ s ^ ")"
  | Lexer.Identifier s -> "Identifier(" ^ s ^ ")"
  | Lexer.Number s -> "Number(" ^ s ^ ")"
  | Lexer.String s -> "String(\"" ^ s ^ "\")"
  | Lexer.Comment s -> "Comment(" ^ s ^ ")"

let () =
  let input = if Array.length Sys.argv > 1 then Sys.argv.(1) else "test/example.cbl" in
  let tokens = Lexer.tokenize_file input in
  List.iter (fun tok -> print_endline (string_of_token tok)) tokens
