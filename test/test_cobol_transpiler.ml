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

let () =
  test_keywords_and_identifiers ();
  test_comments_and_inline_comments ();
  test_example_file ();
  print_endline "All lexer tests passed."


