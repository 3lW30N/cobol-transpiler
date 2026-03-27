open Cobol_transpiler

let () =
  let input = if Array.length Sys.argv > 1 then Sys.argv.(1) else "test/example.cbl" in
  match Parser.parse_file input with
  | Ok program -> print_endline (Pprint.string_of_program program)
  | Error msg ->
      prerr_endline ("Parse error: " ^ msg);
      exit 1
