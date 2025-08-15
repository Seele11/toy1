(* Tail Recursion Optimization Module *)

open Ast

(* This module provides an optimization pass to transform tail-recursive functions into a form suitable for compilation. *)

(* 修复 is_tail_call 函数以处理 expr 类型 *)
let rec is_tail_call expr =
  match expr with
  | Call (_, _) -> true
  | Binop (_, left, right) -> is_tail_call left && is_tail_call right
  | Single_op (_, sub_expr) -> is_tail_call sub_expr
  | _ -> false

(* 修复未使用的变量和冗余代码 *)
let optimize_tail_recursion func =
  match func with
  | { func_name = name; params; body; _ } ->
      let rec transform stmt =
        match stmt with
        | Expr (Call (func, args)) when func = name ->
            (* 替换尾递归调用为赋值和跳转 *)
            Block [
              (* 参数赋值 *)
              Block (List.map2 (fun param arg -> Assign (param, arg)) params args);
              (* 模拟循环结构 *)
              Continue
            ]
        | Block stmts ->
            Block (List.map transform stmts)
        | If (cond, then_branch, else_branch) ->
            If (cond, transform then_branch, Option.map transform else_branch)
        | _ -> stmt
      in
      { func with body = List.map transform body }

(* 提供一个接口函数供 semantic.ml 调用 *)
let optimize_tail_recursion_in_semantics program =
  List.map optimize_tail_recursion program

(* p06_tail_recursion运行时错误，Segmentation fault (core dumped)，rec-opt未完成 *)
