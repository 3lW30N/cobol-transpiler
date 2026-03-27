open Lexer

let ( let* ) result f = match result with Ok value -> f value | Error _ as err -> err

type stream = {
  tokens : token array;
  mutable pos : int;
}

let stream_of_tokens tokens = { tokens = Array.of_list tokens; pos = 0 }

let peek s =
  if s.pos < Array.length s.tokens then Some s.tokens.(s.pos) else None

let next s =
  let tok = peek s in
  (match tok with Some _ -> s.pos <- s.pos + 1 | None -> ());
  tok

let consume_dot s = match peek s with Some Dot -> ignore (next s) | _ -> ()

let is_keyword kw = function Keyword value when value = kw -> true | _ -> false

let is_end_keyword end_keywords = function
  | Keyword value -> List.mem value end_keywords
  | _ -> false

let statement_starters = [ "MOVE"; "DISPLAY"; "IF"; "STOP" ]

let is_statement_start = function
  | Keyword value -> List.mem value statement_starters
  | _ -> false

let token_to_expr = function
  | Identifier value -> Some (Ast.Identifier value)
  | Number value -> Some (Ast.Number value)
  | String value -> Some (Ast.String value)
  | Keyword value -> Some (Ast.KeywordLiteral value)
  | LParen -> Some (Ast.Symbol "(")
  | RParen -> Some (Ast.Symbol ")")
  | Dot -> Some (Ast.Symbol ".")
  | Comma -> Some (Ast.Symbol ",")
  | Plus -> Some (Ast.Symbol "+")
  | Minus -> Some (Ast.Symbol "-")
  | Star -> Some (Ast.Symbol "*")
  | Slash -> Some (Ast.Symbol "/")
  | Equal -> Some (Ast.Symbol "=")
  | Greater -> Some (Ast.Symbol ">")
  | Less -> Some (Ast.Symbol "<")
  | GreaterEqual -> Some (Ast.Symbol ">=")
  | LessEqual -> Some (Ast.Symbol "<=")
  | NotEqual -> Some (Ast.Symbol "<>")
  | Comment _ -> None

let parse_expr s =
  match next s with
  | None -> Error "Unexpected end of input while reading expression"
  | Some tok -> (
      match token_to_expr tok with
      | Some expr -> Ok expr
      | None -> Error "Invalid token for expression")

let parse_comparison_op s =
  match next s with
  | Some Equal -> Ok Ast.Eq
  | Some NotEqual -> Ok Ast.Neq
  | Some Greater -> Ok Ast.Gt
  | Some Less -> Ok Ast.Lt
  | Some GreaterEqual -> Ok Ast.Gte
  | Some LessEqual -> Ok Ast.Lte
  | _ -> Error "Expected comparison operator"

let expect_keyword expected s =
  match next s with
  | Some (Keyword kw) when kw = expected -> Ok ()
  | _ -> Error ("Expected keyword " ^ expected)

let rec parse_statements_until s end_keywords =
  let rec loop acc =
    match peek s with
    | None -> Ok (List.rev acc)
    | Some tok when is_end_keyword end_keywords tok -> Ok (List.rev acc)
    | Some Dot ->
        ignore (next s);
        loop acc
    | Some (Keyword "MOVE") ->
        let* stmt = parse_move s in
        loop (stmt :: acc)
    | Some (Keyword "DISPLAY") ->
        let* stmt = parse_display s end_keywords in
        loop (stmt :: acc)
    | Some (Keyword "IF") ->
        let* stmt = parse_if s in
        loop (stmt :: acc)
    | Some (Keyword "STOP") ->
        let* stmt = parse_stop_run s in
        loop (stmt :: acc)
    | Some _ ->
        ignore (next s);
        loop acc
  in
  loop []

and parse_move s =
  let* () = expect_keyword "MOVE" s in
  let* source = parse_expr s in
  let* () = expect_keyword "TO" s in
  let* target = parse_expr s in
  consume_dot s;
  Ok (Ast.Move (source, target))

and parse_display s end_keywords =
  let* () = expect_keyword "DISPLAY" s in
  let rec gather acc =
    match peek s with
    | None -> Ok (List.rev acc)
    | Some tok when is_end_keyword end_keywords tok || is_statement_start tok ->
        Ok (List.rev acc)
    | Some Dot ->
        ignore (next s);
        Ok (List.rev acc)
    | Some _ ->
        let* value = parse_expr s in
        gather (value :: acc)
  in
  let* values = gather [] in
  Ok (Ast.Display values)

and parse_if s =
  let* () = expect_keyword "IF" s in
  let* left = parse_expr s in
  let* op = parse_comparison_op s in
  let* right = parse_expr s in
  let condition : Ast.condition = { left; op; right } in
  let* then_branch = parse_statements_until s [ "ELSE"; "END-IF" ] in
  let* else_branch =
    match peek s with
    | Some (Keyword "ELSE") ->
        ignore (next s);
        parse_statements_until s [ "END-IF" ]
    | _ -> Ok []
  in
  let* () = expect_keyword "END-IF" s in
  consume_dot s;
  Ok (Ast.If (condition, then_branch, else_branch))

and parse_stop_run s =
  let* () = expect_keyword "STOP" s in
  let* () = expect_keyword "RUN" s in
  consume_dot s;
  Ok Ast.StopRun

let find_procedure_division s =
  let rec loop () =
    match peek s with
    | None -> false
    | Some (Keyword "PROCEDURE") ->
        ignore (next s);
        (match peek s with Some (Keyword "DIVISION") -> ignore (next s) | _ -> ());
        consume_dot s;
        true
    | Some _ ->
        ignore (next s);
        loop ()
  in
  loop ()

let parse_tokens tokens =
  let filtered = List.filter (function Comment _ -> false | _ -> true) tokens in
  let stream = stream_of_tokens filtered in
  if not (find_procedure_division stream) then Error "PROCEDURE DIVISION not found"
  else
    let* statements = parse_statements_until stream [] in
    Ok { Ast.statements = statements }

let parse_source source = parse_tokens (Lexer.tokenize source)

let parse_file path = parse_tokens (Lexer.tokenize_file path)



