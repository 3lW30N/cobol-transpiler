open Ast

let indent level = String.make (level * 2) ' '

let string_of_expr = function
  | Identifier s -> s
  | Number s -> s
  | String s -> "\"" ^ s ^ "\""
  | KeywordLiteral s -> String.lowercase_ascii s
  | Symbol s -> s

let string_of_comparison_op = function
  | Eq -> "="
  | Neq -> "<>"
  | Gt -> ">"
  | Lt -> "<"
  | Gte -> ">="
  | Lte -> "<="

let string_of_condition cond =
  string_of_expr cond.left ^ " " ^ string_of_comparison_op cond.op ^ " "
  ^ string_of_expr cond.right

let rec string_of_statement ?(level = 0) stmt =
  let p = indent level in
  match stmt with
  | Move (src, dst) -> p ^ "Set " ^ string_of_expr dst ^ " to " ^ string_of_expr src ^ "."
  | Display values ->
      p ^ "Print " ^ String.concat " " (List.map string_of_expr values) ^ "."
  | If (cond, then_branch, else_branch) ->
      let then_lines = List.map (string_of_statement ~level:(level + 1)) then_branch in
      let then_block =
        if then_lines = [] then [ indent (level + 1) ^ "(no operation)." ] else then_lines
      in
      let else_lines = List.map (string_of_statement ~level:(level + 1)) else_branch in
      let if_header = p ^ "If " ^ string_of_condition cond ^ " then" in
      let else_block =
        if else_lines = [] then []
        else (p ^ "Else") :: else_lines
      in
      String.concat "\n" (if_header :: then_block @ else_block @ [ p ^ "End if." ])
  | StopRun -> p ^ "Stop."

let string_of_program program =
  String.concat "\n" (List.map (string_of_statement ~level:0) program.statements)

