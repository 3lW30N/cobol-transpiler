open Cobol_transpiler

let fail msg =
  prerr_endline msg;
  exit 1

let assert_true cond msg = if not cond then fail msg

let contains_token tokens expected = List.exists (( = ) expected) tokens

let resolve_example_path () =
  let candidates =
    [
      "example.cbl";
      "test/example.cbl";
      "../test/example.cbl";
      "../../test/example.cbl";
      "../../../test/example.cbl";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some path -> path
  | None -> fail "Unable to locate test/example.cbl"

let test_keywords_and_identifiers () =
  let source =
	"000100 IDENTIFICATION DIVISION.\n"
	^ "000200 PROGRAM-ID. BASICS.\n"
	^ "000300 MOVE 42 TO WS-AGE.\n"
  in
  let tokens = Lexer.tokenize source in
  assert_true (contains_token tokens (Lexer.Keyword "IDENTIFICATION"))
	"IDENTIFICATION should be a keyword";
  assert_true (contains_token tokens (Lexer.Keyword "DIVISION"))
	"DIVISION should be a keyword";
  assert_true (contains_token tokens (Lexer.Keyword "PROGRAM-ID"))
	"PROGRAM-ID should be a keyword";
  assert_true (contains_token tokens (Lexer.Identifier "BASICS"))
	"BASICS should be parsed as an identifier";
  assert_true (contains_token tokens (Lexer.Number "42"))
	"42 should be parsed as a number";
  assert_true (contains_token tokens (Lexer.Identifier "WS-AGE"))
	"WS-AGE should be parsed as an identifier"

let test_comments_and_inline_comments () =
  let source =
	"000100 *> standalone comment\n"
	^ "000200 MOVE 1 TO FLAG *> inline note\n"
  in
  let tokens = Lexer.tokenize source in
  assert_true (contains_token tokens (Lexer.Comment "standalone comment"))
	"Standalone *> comment should be captured";
  assert_true (contains_token tokens (Lexer.Comment "inline note"))
	"Inline *> comment should be captured";
  assert_true (contains_token tokens (Lexer.Keyword "MOVE")) "MOVE should be tokenized";
  assert_true (contains_token tokens (Lexer.Keyword "TO")) "TO should be tokenized";
  assert_true (contains_token tokens (Lexer.Identifier "FLAG")) "FLAG should be tokenized"

let test_example_file () =
  let tokens = Lexer.tokenize_file (resolve_example_path ()) in
  assert_true (contains_token tokens (Lexer.Keyword "PROCEDURE"))
	"PROCEDURE keyword should appear in example.cbl";
  assert_true (contains_token tokens (Lexer.Keyword "DISPLAY"))
	"DISPLAY keyword should appear in example.cbl";
  assert_true (contains_token tokens (Lexer.Keyword "STOP"))
	"STOP keyword should appear in example.cbl";
  assert_true (contains_token tokens (Lexer.Keyword "RUN"))
	"RUN keyword should appear in example.cbl";
  assert_true (contains_token tokens (Lexer.Identifier "WS-PRENOM"))
	"WS-PRENOM identifier should appear in example.cbl";
  assert_true (contains_token tokens (Lexer.String "Alice"))
	"String literal Alice should be parsed"

let parse_or_fail source =
  match Parser.parse_source source with
  | Ok program -> program
  | Error msg -> fail ("Parser error: " ^ msg)

let parse_file_or_fail path =
  match Parser.parse_file path with
  | Ok program -> program
  | Error msg -> fail ("Parser error: " ^ msg)

let has_statement predicate statements = List.exists predicate statements

let contains_substring text part =
  let n = String.length text and m = String.length part in
  let rec loop i =
    if i + m > n then false
    else if String.sub text i m = part then true
    else loop (i + 1)
  in
  if m = 0 then true else loop 0

let test_parser_if_else () =
  let source =
  "000100 PROCEDURE DIVISION.\n"
  ^ "000200 IF WS-AGE > 18\n"
  ^ "000300     DISPLAY \"Majeur\"\n"
  ^ "000400 ELSE\n"
  ^ "000500     DISPLAY \"Mineur\"\n"
  ^ "000600 END-IF\n"
  ^ "000700 STOP RUN.\n"
  in
  let program = parse_or_fail source in
  assert_true
  (has_statement
     (function
     | Ast.If (_, then_branch, else_branch) -> then_branch <> [] && else_branch <> []
     | _ -> false)
     program.Ast.statements)
  "IF/ELSE should be parsed as a structured Ast.If";
  assert_true
  (has_statement (function Ast.StopRun -> true | _ -> false) program.Ast.statements)
  "STOP RUN should be parsed"

let test_parser_on_example_file () =
  let program = parse_file_or_fail (resolve_example_path ()) in
  assert_true (List.length program.Ast.statements > 0)
  "Parser should produce at least one statement for example.cbl";
  assert_true
  (has_statement (function Ast.Move _ -> true | _ -> false) program.Ast.statements)
  "Parser should detect MOVE statements";
  assert_true
  (has_statement (function Ast.Display _ -> true | _ -> false) program.Ast.statements)
  "Parser should detect DISPLAY statements";
  assert_true
  (has_statement (function Ast.StopRun -> true | _ -> false) program.Ast.statements)
  "Parser should detect STOP RUN"

let test_pprint_basic () =
  let source =
    "000100 PROCEDURE DIVISION.\n"
    ^ "000200 MOVE 42 TO WS-AGE.\n"
    ^ "000300 DISPLAY \"Age\" WS-AGE.\n"
    ^ "000400 STOP RUN.\n"
  in
  let program = parse_or_fail source in
  let rendered = Pprint.string_of_program program in
  assert_true (contains_substring rendered "Set WS-AGE to 42.")
    "Pprint should render MOVE as 'Set <dst> to <src>.'";
  assert_true (contains_substring rendered "Print \"Age\" WS-AGE.")
    "Pprint should render DISPLAY as 'Print ...'";
  assert_true (contains_substring rendered "Stop.")
    "Pprint should render STOP RUN as 'Stop.'"

let test_pprint_on_example_file () =
  let program = parse_file_or_fail (resolve_example_path ()) in
  let rendered = Pprint.string_of_program program in
  assert_true (contains_substring rendered "Set WS-PRENOM to \"Alice\".")
    "Pprint output should include a translated MOVE from example.cbl";
  assert_true (contains_substring rendered "If WS-AGE > 18 then")
    "Pprint output should include translated IF from example.cbl";
  assert_true (contains_substring rendered "Stop.")
    "Pprint output should include translated STOP RUN from example.cbl"

let () =
  test_keywords_and_identifiers ();
  test_comments_and_inline_comments ();
  test_example_file ();
  test_parser_if_else ();
  test_parser_on_example_file ();
  test_pprint_basic ();
  test_pprint_on_example_file ();
  print_endline "All lexer/parser/pprint tests passed."



