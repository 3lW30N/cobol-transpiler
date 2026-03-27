type token =
  | Dot
  | Comma
  | LParen
  | RParen
  | Plus
  | Minus
  | Star
  | Slash
  | Equal
  | Greater
  | Less
  | GreaterEqual
  | LessEqual
  | NotEqual
  | Keyword of string
  | Identifier of string
  | Number of string
  | String of string
  | Comment of string

let keywords =
  [
    "ADD";
    "AFFICHER-RESUME";
    "AUTHOR";
    "BY";
    "COMPUTE";
    "CONFIGURATION";
    "DATA";
    "DELIMITED";
    "DISPLAY";
    "DIVIDE";
    "DIVISION";
    "ELSE";
    "END-EVALUATE";
    "END-IF";
    "END-PERFORM";
    "ENVIRONMENT";
    "EVALUATE";
    "FOR";
    "FROM";
    "IDENTIFICATION";
    "IF";
    "INTO";
    "INSPECT";
    "MOVE";
    "MULTIPLY";
    "OBJECT-COMPUTER";
    "OCCURS";
    "OTHER";
    "PERFORM";
    "PIC";
    "PROGRAM-ID";
    "PROCEDURE";
    "RUN";
    "SECTION";
    "SIZE";
    "SOURCE-COMPUTER";
    "SPACES";
    "STOP";
    "STRING";
    "SUBTRACT";
    "TALLYING";
    "THEN";
    "TIMES";
    "TO";
    "UNTIL";
    "VALUE";
    "WHEN";
    "WORKING-STORAGE";
  ]

let keyword_set =
  keywords |> List.to_seq |> Seq.map (fun kw -> (kw, ())) |> Hashtbl.of_seq

let is_keyword s = Hashtbl.mem keyword_set s

let uppercase s = String.uppercase_ascii s

let is_digit = function '0' .. '9' -> true | _ -> false

let is_alpha = function 'A' .. 'Z' | 'a' .. 'z' -> true | _ -> false

let is_word_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' -> true
  | _ -> false

let index_substring s sub start_idx =
  let n = String.length s and m = String.length sub in
  let rec aux i =
    if i + m > n then None
    else if String.sub s i m = sub then Some i
    else aux (i + 1)
  in
  aux start_idx

let split_code_and_inline_comment line =
  match index_substring line "*>" 0 with
  | None -> (line, None)
  | Some idx ->
      let code = String.sub line 0 idx in
      let comment = String.sub line (idx + 2) (String.length line - idx - 2) in
      (code, Some comment)

let trim = String.trim

let preprocess_line line =
  let line_len = String.length line in
  let max_len = min 72 line_len in
  let truncated = String.sub line 0 max_len in
  if String.length truncated <= 6 then (`Skip, None)
  else
    let area = String.sub truncated 6 (String.length truncated - 6) in
    let area = trim area in
    if area = "" then (`Skip, None)
    else if area.[0] = '*' then
      let comment =
        if String.length area >= 2 && area.[1] = '>' then String.sub area 2 (String.length area - 2)
        else String.sub area 1 (String.length area - 1)
      in
      (`Skip, Some (Comment (trim comment)))
    else
      let code, inline_comment = split_code_and_inline_comment area in
      let comment_token = Option.map (fun c -> Comment (trim c)) inline_comment in
      (`Code (trim code), comment_token)

let preprocess source =
  let lines = String.split_on_char '\n' source in
  let rec collect acc_code acc_tokens = function
    | [] -> (List.rev acc_code, List.rev acc_tokens)
    | line :: rest -> (
        match preprocess_line line with
        | `Skip, None -> collect acc_code acc_tokens rest
        | `Skip, Some tok -> collect acc_code (tok :: acc_tokens) rest
        | `Code "", tok_opt ->
            let acc_tokens =
              match tok_opt with None -> acc_tokens | Some tok -> tok :: acc_tokens
            in
            collect acc_code acc_tokens rest
        | `Code code, tok_opt ->
            let acc_tokens =
              match tok_opt with None -> acc_tokens | Some tok -> tok :: acc_tokens
            in
            collect (code :: acc_code) acc_tokens rest)
  in
  collect [] [] lines

let read_word s i =
  let j = ref i in
  while !j < String.length s && is_word_char s.[!j] do
    incr j
  done;
  (String.sub s i (!j - i), !j)

let read_number s i =
  let j = ref i in
  if !j < String.length s && (s.[!j] = '+' || s.[!j] = '-') then incr j;
  while !j < String.length s && is_digit s.[!j] do
    incr j
  done;
  if !j < String.length s && s.[!j] = '.' then begin
    incr j;
    while !j < String.length s && is_digit s.[!j] do
      incr j
    done
  end;
  (String.sub s i (!j - i), !j)

let read_string s i =
  let b = Buffer.create 16 in
  let j = ref (i + 1) in
  let rec loop () =
    if !j >= String.length s then failwith "Unterminated string literal";
    match s.[!j] with
    | '"' ->
        if !j + 1 < String.length s && s.[!j + 1] = '"' then (
          Buffer.add_char b '"';
          j := !j + 2;
          loop ())
        else !j + 1
    | c ->
        Buffer.add_char b c;
        incr j;
        loop ()
  in
  let next = loop () in
  (Buffer.contents b, next)

let tokenize source =
  let code_lines, comment_tokens = preprocess source in
  let code = String.concat "\n" code_lines in
  let rec aux i acc =
    if i >= String.length code then List.rev_append comment_tokens (List.rev acc)
    else
      match code.[i] with
      | ' ' | '\t' | '\r' | '\n' -> aux (i + 1) acc
      | '(' -> aux (i + 1) (LParen :: acc)
      | ')' -> aux (i + 1) (RParen :: acc)
      | ',' -> aux (i + 1) (Comma :: acc)
      | '.' -> aux (i + 1) (Dot :: acc)
      | '*' -> aux (i + 1) (Star :: acc)
      | '/' -> aux (i + 1) (Slash :: acc)
      | '=' -> aux (i + 1) (Equal :: acc)
      | '>' ->
          if i + 1 < String.length code && code.[i + 1] = '=' then aux (i + 2) (GreaterEqual :: acc)
          else aux (i + 1) (Greater :: acc)
      | '<' ->
          if i + 1 < String.length code && code.[i + 1] = '=' then aux (i + 2) (LessEqual :: acc)
          else if i + 1 < String.length code && code.[i + 1] = '>' then aux (i + 2) (NotEqual :: acc)
          else aux (i + 1) (Less :: acc)
      | '+' ->
          if i + 1 < String.length code && is_digit code.[i + 1] then
            let num, j = read_number code i in
            aux j (Number num :: acc)
          else aux (i + 1) (Plus :: acc)
      | '-' ->
          if i + 1 < String.length code && is_digit code.[i + 1] then
            let num, j = read_number code i in
            aux j (Number num :: acc)
          else aux (i + 1) (Minus :: acc)
      | '"' ->
          let lit, j = read_string code i in
          aux j (String lit :: acc)
      | c when is_digit c ->
          let num, j = read_number code i in
          aux j (Number num :: acc)
      | c when is_alpha c ->
          let word, j = read_word code i in
          let canonical = uppercase word in
          let token = if is_keyword canonical then Keyword canonical else Identifier canonical in
          aux j (token :: acc)
      | _ -> aux (i + 1) acc
  in
  aux 0 []

let tokenize_file path =
  let ic = open_in path in
  Fun.protect
    (fun () ->
      let len = in_channel_length ic in
      let source = really_input_string ic len in
      tokenize source)
    ~finally:(fun () -> close_in_noerr ic)
