(* AST 抽象语法树 *)
type func_type =(* 函数返回类型 *)
  | Int
  | Void

type bin_op =(* 二元运算符*)
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | Eq
  | Neq
  | Lt
  | Leq
  | Gt
  | Geq
  | And
  | Or

type single_op = Not | Plus | Minus(* 一元运算符*)

type expr =
  | Binop of bin_op * expr * expr(* 二元运算表达式 *)
  | Single_op of single_op * expr(* 一元运算表达式 *)
  | ID of string(* 标识符 *)
  | Number of int(* 整数字面量 *)
  | Call of string * expr list(* 函数调用 *)

(* 语句 *)
type stmt =
  | Block of stmt list (* 语句块*)
  | Empty (* 空语句 ; *)
  | Expr of expr (* 表达式语句 *)
  | Declaration of string * expr option(* 声明语句（带或不带初始化）Declaration 的第二个参数是可选的表达式，表示变量的初始值*)
  | Assign of string * expr (* 赋值 *)
  | If of expr * stmt * stmt option
  | While of expr * stmt
  | Break
  | Continue
  | Return of expr option

type param_name = string (*函参名，int型*)

type func_def = {(* 函数定义 *)
  ret_type : func_type; (* 返回类型 *)
  func_name : string; (* 函数名 *)
  params : param_name list (* 参数列表 *);
  body : stmt list (* 函数体（语句列表） *);
}

type program = func_def list

let rec devide_andexpr = function(* 将逻辑与表达式拆分为多个表达式*)
  | Binop (And, x, y) -> devide_andexpr x @ devide_andexpr y
  | e                  -> [e]

let rec devide_orexpr = function(* 将逻辑或表达式拆分为多个表达式*)
  | Binop (Or, x, y) -> devide_orexpr x @ devide_orexpr y
  | e                 -> [e]

let string_of_func_type = function Int -> "int" | Void -> "void"

let string_of_binop = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "%"
  | Eq -> "=="
  | Neq -> "!="
  | Lt -> "<"
  | Leq -> "<="
  | Gt -> ">"
  | Geq -> ">="
  | And -> "&&"
  | Or -> "||"

let string_of_single_op = function Not -> "!" | Plus -> "+" | Minus -> "-"

let rec string_of_expr = function(*ast-->string*)
  | Number n -> Printf.sprintf "Number(%d)" n
  | ID s -> Printf.sprintf "ID(%s)" s
  | Call (fname, args) ->
      Printf.sprintf "Call(%s, [%s])" fname
        (String.concat "; " (List.map string_of_expr args))
  | Binop (op, e1, e2) ->
      Printf.sprintf "Binop(%s, %s, %s)" (string_of_binop op)
        (string_of_expr e1) (string_of_expr e2)
  | Single_op (op, e) ->
      Printf.sprintf "Single_op(%s, %s)" (string_of_single_op op) (string_of_expr e)

let rec string_of_stmt = function(*stmt--> string*)
  | Block stmts ->
      Printf.sprintf "Block([\n  %s\n])"
        (String.concat ";\n  " (List.map string_of_stmt stmts))
  | Empty -> "Empty"
  | Expr e -> Printf.sprintf "Expr(%s)" (string_of_expr e)
  | Assign (id, e) -> Printf.sprintf "Assign(%s, %s)" id (string_of_expr e)
  | Declaration (id, None) -> Printf.sprintf "Declaration(%s)" id
  | Declaration (id, Some e) -> Printf.sprintf "Declaration(%s, %s)" id (string_of_expr e)
  | If (cond, s1, None) ->
      Printf.sprintf "If(%s, %s)" (string_of_expr cond) (string_of_stmt s1)
  | If (cond, s1, Some s2) ->
      Printf.sprintf "If(%s, %s, %s)" (string_of_expr cond) (string_of_stmt s1)
        (string_of_stmt s2)
  | While (cond, body) ->
      Printf.sprintf "While(%s, %s)" (string_of_expr cond) (string_of_stmt body)
  | Break -> "Break"
  | Continue -> "Continue"
  | Return None -> "Return"
  | Return (Some e) -> Printf.sprintf "Return(%s)" (string_of_expr e)

let string_of_func_def f =
  Printf.sprintf "Function %s(%s) : %s {\n%s\n}" f.func_name
    (String.concat ", " f.params)
    (string_of_func_type f.ret_type)
    (String.concat "\n" (List.map (fun s -> "  " ^ string_of_stmt s) f.body))

let string_of_program (unit : program) : string =
  String.concat "\n\n" (List.map string_of_func_def unit)