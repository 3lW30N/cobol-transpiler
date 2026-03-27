type expr =
  | Identifier of string
  | Number of string
  | String of string
  | KeywordLiteral of string
  | Symbol of string

 type comparison_op = Eq | Neq | Gt | Lt | Gte | Lte

 type condition = {
  left : expr;
  op : comparison_op;
  right : expr;
 }

 type statement =
  | Move of expr * expr
  | Display of expr list
  | If of condition * statement list * statement list
  | StopRun

 type program = { statements : statement list }

let string_of_comparison_op = function
  | Eq -> "="
  | Neq -> "<>"
  | Gt -> ">"
  | Lt -> "<"
  | Gte -> ">="
  | Lte -> "<="

let string_of_expr = function
  | Identifier s -> s
  | Number s -> s
  | String s -> "\"" ^ s ^ "\""
  | KeywordLiteral s -> s
  | Symbol s -> s

let string_of_condition cond =
  string_of_expr cond.left ^ " " ^ string_of_comparison_op cond.op ^ " "
  ^ string_of_expr cond.right

let rec string_of_statement = function
  | Move (src, dst) -> "MOVE " ^ string_of_expr src ^ " TO " ^ string_of_expr dst
  | Display values ->
      "DISPLAY " ^ String.concat " " (List.map string_of_expr values)
  | If (cond, then_branch, else_branch) ->
      let then_block = String.concat " ; " (List.map string_of_statement then_branch) in
      let else_block = String.concat " ; " (List.map string_of_statement else_branch) in
      if else_branch = [] then "IF " ^ string_of_condition cond ^ " THEN " ^ then_block
      else
        "IF " ^ string_of_condition cond ^ " THEN " ^ then_block ^ " ELSE " ^ else_block
  | StopRun -> "STOP RUN"

let string_of_program program =
  String.concat "\n" (List.map string_of_statement program.statements)

