(* 语义分析模块 *)
open Ast
exception Semantic_error of string

(* 尝试优化尾递归tailrec *)
open Optimization_rec

(* 语义分析函数 *)

type operand =(*操作数*)
  | Reg of string    (* 临时寄存器 *)
  | Imm of int      (* 立即数 *)
  | Var of string   (* 变量名 *)

type ir_inst =(* IR 指令 *)
  | Binop of string * operand * operand * operand  (* t1 = t2 op t3 *)
  | Single_op of string * operand * operand        (* t1 = op t2 *)
  | Load of operand * operand                      (* t1 = *t2 *)
  | Store of operand * operand                     (* *t1 = t2 *)
  | Goto of string                                 (* 无条件跳转 *)
  | IfGoto of operand * string                     (* 条件跳转 *)
  | Label of string                                (* 标签 *)
  | Call of operand * string * operand list        (* t1 = call f(args) *)
  | Assign of operand * operand                    (* t1 = t2 *)
  | Ret of operand option
  | TailRet of operand option  (* 尾返回指令 *)
(* 函数IR表示 *)
type ir_func = {
  name : string;
  args : string list;
  body : ir_inst list;
}

(* type ir_block_o = {
  label : string;
  mutable insts : ir_inst list;
  mutable terminator : ir_term;
} *)

(* IR 基本块终止符 *)
(* 用于优化的基本块终止符 *)
type ir_term =
  | TermGoto of string
  | TermIf of operand * string * string
  | TermRet of operand option
  | TermTailRet of operand option  (* 新增 *)
  | TermSeq of string

(* 基本块表示 *)
type ir_block = {
  label : string;
  mutable insts : ir_inst list;
  mutable terminator : ir_term;
  mutable preds : string list;
  mutable succs : string list;
}

(* 优化后的函数表示 *)
type ir_func_o = {
  name : string;
  args : string list;
  blocks : ir_block list;
}

(* 程序IR表示 *)
type ir_program = 
  | Ir_funcs of ir_func list 
  | Ir_funcs_o of ir_func_o list

(*IR 打印功能*)

let string_of_operand = function
  | Reg name -> name
  | Imm i -> string_of_int i
  | Var name -> name

let string_of_operands ops = 
  String.concat ", " (List.map string_of_operand ops)

let string_of_ir_inst = function
  | Binop (op, dst, lhs, rhs) ->
      Printf.sprintf "%s = %s %s %s" 
        (string_of_operand dst) (string_of_operand lhs) op (string_of_operand rhs)
  | Single_op (op, dst, src) ->
      Printf.sprintf "%s = %s%s" (string_of_operand dst) op (string_of_operand src)
  | Load (dst, src) ->
      Printf.sprintf "%s = *%s" (string_of_operand dst) (string_of_operand src)
  | Store (dst, src) ->
      Printf.sprintf "*%s = %s" (string_of_operand dst) (string_of_operand src)
  | Goto label -> Printf.sprintf "goto %s" label
  | IfGoto (cond, label) ->
      Printf.sprintf "if %s goto %s" (string_of_operand cond) label
  | Label name -> Printf.sprintf "%s:" name
  | Call (ret, fname, args) ->
      Printf.sprintf "%s = call %s(%s)" 
        (string_of_operand ret) fname (string_of_operands args)
  | Ret None -> "return"
  | Ret (Some op) -> Printf.sprintf "return %s" (string_of_operand op)
  | TailRet None -> "tail return"
  | TailRet (Some op) -> Printf.sprintf "tail return %s" (string_of_operand op)
  | Assign (dst, src) ->
      Printf.sprintf "%s = %s" (string_of_operand dst) (string_of_operand src)

let print_ir_func (f : ir_func) =
  Printf.printf "function %s(%s):\n" f.name (String.concat ", " f.args);
  List.iter (fun inst -> Printf.printf "  %s\n" (string_of_ir_inst inst)) f.body

let string_of_ir_term = function
  | TermGoto l -> Printf.sprintf "  terminator: goto %s" l
  | TermIf (cond, l1, l2) ->
      Printf.sprintf "  terminator: if %s goto %s else goto %s"
        (string_of_operand cond) l1 l2
  | TermRet None -> "  terminator: return"
  | TermRet (Some op) ->
      Printf.sprintf "  terminator: return %s" (string_of_operand op)
  | TermTailRet None -> "  terminator: tail return"
  | TermTailRet (Some op) ->
      Printf.sprintf "  terminator: tail return %s" (string_of_operand op)
  | TermSeq l -> Printf.sprintf "  terminator: seqence %s" l

let print_ir_block (b : ir_block) =
  Printf.printf "%s:\n" b.label;
  List.iter (fun inst -> Printf.printf "    %s\n" (string_of_ir_inst inst)) b.insts;
  Printf.printf "%s\n" (string_of_ir_term b.terminator);
  Printf.printf "    preds: [%s]\n" (String.concat ", " b.preds);
  Printf.printf "    succs: [%s]\n" (String.concat ", " b.succs)

let print_ir_func_o (f : ir_func_o) =
  Printf.printf "function %s(%s):\n" f.name (String.concat ", " f.args);
  List.iter print_ir_block f.blocks

let print_ir_program (prog : ir_program) =
  match prog with
  | Ir_funcs funcs -> List.iter print_ir_func funcs
  | Ir_funcs_o funcs -> List.iter print_ir_func_o funcs

(*AST到IR转换功能*)

(* 环境栈模块 *)
module Env = Map.Make (String)

module EnvStack = struct
  type t = operand Env.t list
  let empty : t = [Env.empty]
  
  let enter (stk : t) : t = Env.empty :: stk
  
  let exit = function
    | _ :: tl -> tl
    | [] -> failwith "EnvStack.exit: empty stack"
  
  let add name v = function
    | top :: tl -> Env.add name v top :: tl
    | [] -> failwith "EnvStack.add: empty stack"
  
  let rec lookup name = function
    | [] -> failwith ("unbound variable: " ^ name)
    | m :: ms -> 
      match Env.find_opt name m with 
      | Some v -> v 
      | None -> lookup name ms
end

(* 翻译上下文 *)
type context = {
  env_stack : EnvStack.t ref;
  break_lbl : string option;    (* break 跳转目标 *)
  continue_lbl : string option; (* continue 跳转目标 *)
}

module LabelMap = Map.Make (String)

(* 临时寄存器与标签生成器 *)
let temp_id = ref 0
let fresh_temp () =
  let id = !temp_id in
  incr temp_id;
  Reg ("t" ^ string_of_int id)

let name_id = ref 0
let fresh_name base = 
  let id = !name_id in 
  incr name_id; 
  base ^ "_" ^ string_of_int id

let label_id = ref 0
let ir_label_id = ref 0

let fresh_label () =
  let id = !label_id in
  incr label_id;
  ".L" ^ string_of_int id

let fresh_IRlabel (label_map : string LabelMap.t) (l : param_name) : string * string LabelMap.t =
  match LabelMap.find_opt l label_map with
  | Some lbl -> (lbl, label_map)
  | None ->
      let id = !ir_label_id in
      incr ir_label_id;
      let lbl = "LABEL" ^ string_of_int id in
      let label_map' = LabelMap.add l lbl label_map in
      (lbl, label_map')

(* 操作符字符串转换 *)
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

let string_of_single_op = function 
  | Not -> "!" 
  | Plus -> "+" 
  | Minus -> "-"

(* 语句翻译结果 *)
type stmt_res = 
  | Normal of ir_inst list 
  | Returned of ir_inst list

let flatten = function 
  | Normal code 
  | Returned code -> code

(* 判断指令列表是否以跳转指令结尾 *)
let ends_with_jump_or_return insts =
  match List.rev insts with
  | Goto _ :: _ -> true
  | Ret _ :: _ -> true
  | _ -> false

(* 表达式到IR转换 *)
let rec expr_to_ir (ctx : context) (e : expr) : operand * ir_inst list =
  match e with
  | Number n -> (Imm n, [])
  | ID name ->
      let operand = EnvStack.lookup name !(ctx.env_stack) in
      (operand, [])
  | Single_op (op, e1) -> (
      let operand, code = expr_to_ir ctx e1 in
      match operand with
      | Imm n ->
          let folded =
            match op with
            | Plus -> Imm n
            | Minus -> Imm (-n)
            | Not -> Imm (if n = 0 then 1 else 0)
          in
          (folded, code)
      | _ ->
          let res = fresh_temp () in
          (res, code @ [Single_op (string_of_single_op op, res, operand)]))
  | Binop (op, e1, e2) -> (
      let lhs, c1 = expr_to_ir ctx e1 in
      let rhs, c2 = expr_to_ir ctx e2 in
      match (lhs, rhs) with
      | Imm a, Imm b ->
          let folded =
            match op with  (* 这里op是bin_op类型 *)
            | Add -> Imm (a + b)
            | Sub -> Imm (a - b)
            | Mul -> Imm (a * b)
            | Div -> Imm (a / b)
            | Mod -> Imm (a mod b)
            | Eq -> Imm (if a = b then 1 else 0)
            | Neq -> Imm (if a <> b then 1 else 0)
            | Lt -> Imm (if a < b then 1 else 0)
            | Leq -> Imm (if a <= b then 1 else 0)
            | Gt -> Imm (if a > b then 1 else 0)
            | Geq -> Imm (if a >= b then 1 else 0)
            | And -> Imm (if a <> 0 && b <> 0 then 1 else 0)
            | Or -> Imm (if a <> 0 || b <> 0 then 1 else 0)
          in
          (folded, c1 @ c2)
      | _ ->
          let dst = fresh_temp () in
          let op_str = match op with  (* 直接转换bin_op到字符串 *)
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
          in
          (dst, c1 @ c2 @ [Binop (op_str, dst, lhs, rhs)]))
  | Call (f, args) ->
      let codes, oprs =
        List.fold_left
          (fun (acc_code, acc_opr) arg ->
            let opr, code = expr_to_ir ctx arg in
            (acc_code @ code, acc_opr @ [opr]))
          ([], []) args
      in
      let ret = fresh_temp () in
      (ret, codes @ [Call (ret, f, oprs)])

(* 修改expr_to_ir函数，生成更高效的IR *)

      (* 添加辅助函数 *)
      (* let is_imm = function
        | Imm _ -> true
        | _ -> false
      let is_var = function
        | Var _ -> true
        | _ -> false *)

      (* 优化二元操作 *)
let string_of_single_op = function
  | Not -> "!"
  | Plus -> "+"
  | Minus -> "-"
(* 语句脱糖处理 *)
let rec desugar_stmt = function
  | If (cond, then_b, Some else_b) ->
      let ands = devide_andexpr cond in
      if List.length ands > 1 then
        let rec nest_and = function
          | [x] -> If(x, then_b, Some else_b)
          | hd::tl -> If(hd, Block [nest_and tl], Some else_b)
          | [] -> Block []
        in nest_and ands |> desugar_stmt
      else
      let ors = devide_orexpr cond in
      if List.length ors > 1 then
        let rec nest_or = function
          | [x] -> If(x, then_b, Some else_b)
          | hd::tl -> If(hd, then_b, Some (nest_or tl))
          | [] -> Block []
        in nest_or ors |> desugar_stmt
      else
        If(cond, desugar_stmt then_b, Some (desugar_stmt else_b))
  | If(cond, then_b, None) ->
      let ands = devide_andexpr cond in
      if List.length ands > 1 then
        let rec nest_and = function
          | [x] -> If(x, then_b, None)
          | hd::tl -> If(hd, Block [nest_and tl], None)
          | [] -> Block []
        in nest_and ands |> desugar_stmt
      else
      let ors = devide_orexpr cond in
      if List.length ors > 1 then
        let rec nest_or = function
          | [x] -> If(x, then_b, None)
          | hd::tl -> If(hd, then_b, Some (nest_or tl))
          | [] -> Block []
        in nest_or ors |> desugar_stmt
      else
        If(cond, desugar_stmt then_b, None)
  | While(cond, body) -> While(cond, desugar_stmt body)
  | Block ss -> Block(List.map desugar_stmt ss)
  | other -> other
let is_tail_context ctx =
  match !(ctx.env_stack) with
  | [_] -> true  (* 只有全局环境，说明在尾部位置 *)
  | _ -> false
(* 语句到IR转换 *)
(* let rec stmt_to_ir (ctx : context) (s : stmt) : ir_inst list =
  match s with
  | Empty -> []
  | Expr e ->
      let _, code = expr_to_ir ctx e in
      code
  | Declaration (x, None) -> []
  | Declaration (x, Some e) ->
      let v, c = expr_to_ir ctx e in *)

let rec stmt_to_res (ctx : context) (s : stmt) : stmt_res =
  match s with
  | Empty -> Normal []
  | Expr e ->
      let _, code = expr_to_ir ctx e in
      Normal code
  | Declaration (x, None) ->
      let new_name = fresh_name x in
      ctx.env_stack := EnvStack.add x (Var new_name) !(ctx.env_stack);
      Normal []
  | Declaration (x, Some e) ->
      let v, c = expr_to_ir ctx e in
      let new_name = fresh_name x in
      ctx.env_stack := EnvStack.add x (Var new_name) !(ctx.env_stack);
      Normal (c @ [Assign (Var new_name, v)])
  | Assign (x, e) ->
      let v, c = expr_to_ir ctx e in
      let var = EnvStack.lookup x !(ctx.env_stack) in
      Normal (c @ [Assign (var, v)])
  | Return None -> Returned [Ret None]
 (*| Return (Some e) ->
      let v, c = expr_to_ir ctx e in
      Returned (c @ [Ret (Some v)])*)
  | Return (Some e) ->
    let v, c = expr_to_ir ctx e in
    (* 结合两种优化策略 *)
    if is_tail_context ctx then
      (* 情况1：尾调用位置 - 使用尾返回优化 *)
      Returned (c @ [TailRet (Some v)])
    else if List.length c > 100 then 
      (* 情况2：深度递归保护 *)
      Returned (c @ [Ret (Some v); Goto "tail_recursion_exit"])
    else
      (* 情况3：普通返回 *)
      Returned (c @ [Ret (Some v)])
  | If (cond, tstmt, Some fstmt) -> (
      let cnd, cc = expr_to_ir ctx cond in
      let lthen = fresh_label ()
      and lelse = fresh_label ()
      and lend = fresh_label () in
      let then_res = stmt_to_res ctx tstmt
      and else_res = stmt_to_res ctx fstmt in
      let raw_then = flatten then_res in
      let then_code =
        if ends_with_jump_or_return raw_then then raw_then
        else raw_then @ [Goto lend]
      in
      let raw_else = flatten else_res in
      let else_code =
        if ends_with_jump_or_return raw_else then raw_else
        else raw_else @ [Goto lend]
      in
      let code =
        cc
        @ [IfGoto (cnd, lthen); Goto lelse]
        @ [Label lthen] @ then_code @ [Label lelse] @ else_code
        @ [Label lend]
      in
      match (then_res, else_res) with
      | Returned _, _ | _, Returned _ -> Returned code
      | _ -> Normal code)
  | If (cond, tstmt, None) ->
      let cnd, cc = expr_to_ir ctx cond in
      let lthen = fresh_label () and lskip = fresh_label () in
      let then_res = stmt_to_res ctx tstmt in
      let then_code = flatten then_res in
      let code =
        cc
        @ [IfGoto (cnd, lthen); Goto lskip]
        @ [Label lthen] @ then_code @ [Label lskip]
      in
      Normal code
  | While (cond, body) ->
      let lcond = fresh_label ()
      and lbody = fresh_label ()
      and lend = fresh_label () in
      let ctx_loop =
        { ctx with break_lbl = Some lend; continue_lbl = Some lcond }
      in
      let cnd, ccode = expr_to_ir ctx_loop cond in
      let body_res = stmt_to_res ctx_loop body in
      let bcode = flatten body_res in
      let code =
        [Goto lcond; Label lcond]
        @ ccode
        @ [IfGoto (cnd, lbody); Goto lend]
        @ [Label lbody] @ bcode @ [Goto lcond; Label lend]
      in
      Normal code
  | Break -> (
      match ctx.break_lbl with
      | Some lbl -> Normal [Goto lbl]
      | None -> failwith "break used outside loop")
  | Continue -> (
      match ctx.continue_lbl with
      | Some lbl -> Normal [Goto lbl]
      | None -> failwith "continue used outside loop")
  | Block stmts ->
      ctx.env_stack := EnvStack.enter !(ctx.env_stack);
      let rec loop acc = function
        | [] -> Normal acc
        | hd::tl -> 
          match stmt_to_res ctx hd with
          | Returned c -> Returned (acc @ c)
          | Normal c -> loop (acc @ c) tl
      in
      let res = loop [] stmts in
      ctx.env_stack := EnvStack.exit !(ctx.env_stack);
      res

(* 函数到IR转换 *)
(* let rec func_to_ir (f : func_def) : ir_func =
  let desugared_body =
    match desugar_stmt (Block f.body) with
    | Block ss -> ss
    | _ -> f.body
  in
  let f' = { f with body = desugared_body } in
  let init_env =
    List.fold_left (fun m x -> Env.add x (Var x) m) Env *)
let func_to_ir (f : func_def) : ir_func =
  let desugared_body =
    match desugar_stmt (Block f.body) with
    | Block ss -> ss
    | _ -> f.body
  in
  let f' = { f with body = desugared_body } in
  let init_env =
    List.fold_left (fun m x -> Env.add x (Var x) m) Env.empty f'.params
  in
  let ctx0 = { 
    env_stack = ref [init_env]; 
    break_lbl = None; 
    continue_lbl = None 
  } in
  let body_res = stmt_to_res ctx0 (Block f'.body) in
  let raw_code = flatten body_res in
  let body_code =
    match List.rev raw_code with
    | Label _ :: rest_rev -> List.rev rest_rev
    | _ -> raw_code
  in
  { name = f'.func_name; args = f'.params; body = body_code }

(*优化相关功能*)
module StringSet = Set.Make(String)
module StringMap = Map.Make(String)

type const_state = int option
type const_env = const_state StringMap.t

(* 32位取模 *)
(* let const_mod n =
  let m = Int32.of_int n in
  Int32.to_int (Int32.logand m 0x7FFFFFFFl) *)
let word_mod n =
  let m = Int32.of_int n in
  Int32.to_int (Int32.logand m 0xFFFFFFFFl)

(* 合并多个环境的状态 *)
(* let merge_env (env1 : const_env) (env2 : const_env) : const_env =
  StringMap.merge (fun k v1 v2 ->
      match (v1, v2) with
      | (Some _, Some _) -> v1
      | (Some v, None) | (None, Some v) -> Some v
      | (None, None) -> None
    ) env1 env2 *)
let merge_envs (envs : const_env list) : const_env =
  if envs = [] then StringMap.empty
  else
    let all_vars = List.fold_left (fun acc env ->
        StringMap.fold (fun k _ acc -> StringSet.add k acc) env acc
      ) StringSet.empty envs in
    StringSet.fold (fun var acc ->
        let states = List.map (fun env ->
            try StringMap.find var env with Not_found -> None
          ) envs in
        let is_same = match states with
          | [] -> true
          | hd::tl -> List.for_all ((=) hd) tl
        in
        if is_same then
          StringMap.add var (List.hd states) acc
        else
          StringMap.add var None acc
      ) all_vars StringMap.empty

(* 操作数常量求值 *)
let eval_operand env op =
  match op with
  | Var name | Reg name ->
      (try match StringMap.find name env with
       | Some i -> Imm i
       | None -> op
       with Not_found -> op)
  | Imm _ -> op

(* 二元操作常量求值 *)
let eval_binop op op1 op2 =
  match (op1, op2) with
  | (Imm a, Imm b) ->
    (match op with
     | "+" -> Some (word_mod (a + b))
     | "-" -> Some (word_mod (a - b))
     | "*" -> Some (word_mod (a * b))
     | "/" when b <> 0 -> Some (word_mod (a / b))
     | "%" when b <> 0 -> Some (word_mod (a mod b))
     | "==" -> Some (if a = b then 1 else 0)
     | "!=" -> Some (if a <> b then 1 else 0)
     | "<" -> Some (if a < b then 1 else 0)
     | "<=" -> Some (if a <= b then 1 else 0)
     | ">" -> Some (if a > b then 1 else 0)
     | ">=" -> Some (if a >= b then 1 else 0)
     | "&&" -> Some (if a <> 0 && b <> 0 then 1 else 0)
     | "||" -> Some (if a <> 0 || b <> 0 then 1 else 0)
     | _ -> None)
  (* 修改代数优化规则，返回计算后的值而不是操作数 *)
  | (_, Imm 0) when op = "+" -> 
      (match op1 with Imm a -> Some a | _ -> None)  (* x + 0 = x *)
  | (_, Imm 1) when op = "*" -> 
      (match op1 with Imm a -> Some a | _ -> None)  (* x * 1 = x *)
  | (_, Imm 0) when op = "*" -> Some 0  (* x * 0 = 0 *)
  | (_, Imm 1) when op = "&&" -> 
      (match op1 with Imm a -> Some a | _ -> None)  (* x && true = x *)
  | (_, Imm 0) when op = "||" -> 
      (match op1 with Imm a -> Some a | _ -> None)  (* x || false = x *)
  | _ -> None

(* 一元操作常量求值 *)
(* let eval_unop_op op op1 =
  match op1 with
  | Imm a ->
    (match op with
     | "!" -> a = 0
     | "-" -> -a
     | "+" -> a
     | _ -> failwith "unop_op: unknown op") |> Imm
  | _ -> failwith "unop_op: unknown op" *)
let eval_unop op op1 =
  match op1 with
  | Imm a ->
    (match op with
     | "!" -> Some (if a = 0 then 1 else 0)
     | "-" -> Some (word_mod (-a))
     | "+" -> Some (word_mod a)
     | _ -> None)
  | _ -> None

(* 指令处理 *)
let process_inst env inst =
  match inst with
  | Assign (dst, src) ->
      let src' = eval_operand env src in
      let env' =
        match dst with
        | Var name | Reg name ->
            (match src' with
             | Imm i -> StringMap.add name (Some i) env
             | _ -> StringMap.add name None env)
        | _ -> env
      in
      (Assign (dst, src'), env')
  | Binop (op, dst, src1, src2) ->
      let src1' = eval_operand env src1 in
      let src2' = eval_operand env src2 in
      (match eval_binop op src1' src2' with
       | Some i -> 
          Assign (dst, Imm i), 
          StringMap.add (match dst with Var v | Reg v -> v | _ -> "") (Some i) env
       | None -> 
          Binop (op, dst, src1', src2'), 
          StringMap.add (match dst with Var v | Reg v -> v | _ -> "") None env)
  | Single_op (op, dst, src) ->
      let src' = eval_operand env src in
      (match eval_unop op src' with
       | Some i -> 
          Assign (dst, Imm i), 
          StringMap.add (match dst with Var v | Reg v -> v | _ -> "") (Some i) env
       | None -> 
          Single_op (op, dst, src'), 
          StringMap.add (match dst with Var v | Reg v -> v | _ -> "") None env)
  | Call (dst, fname, args) ->
      let args' = List.map (eval_operand env) args in
      let env' = match dst with Var v | Reg v -> StringMap.add v None env | _ -> env in
      (Call (dst, fname, args'), env')
  | Load (dst, addr) ->
      let addr' = eval_operand env addr in
      let env' = match dst with Var v | Reg v -> StringMap.add v None env | _ -> env in
      (Load (dst, addr'), env')
  | Store (addr, value) ->
      let addr' = eval_operand env addr in
      let value' = eval_operand env value in
      (Store (addr', value'), env)
  | IfGoto (cond, label) ->
      (IfGoto (eval_operand env cond, label), env)
  | Ret op_opt ->
      (Ret (Option.map (eval_operand env) op_opt), env)
  | Goto _ | Label _ as t -> (t, env)
   | TailRet op_opt ->
      (TailRet (Option.map (eval_operand env) op_opt), env)

(* 终止符处理 *)
(* let process_terminator_op env op =
  match op with
  | Imm a ->
      (match a with
       | 0 -> None
       | _ -> Some a)
  | _ -> Some a *)
let process_terminator env term =
  match term with
  | TermIf (cond, l1, l2) -> TermIf (eval_operand env cond, l1, l2)
  | TermRet o -> TermRet (Option.map (eval_operand env) o)
  | TermGoto _ | TermSeq _ as t -> t
  | TermTailRet o -> TermTailRet (Option.map (eval_operand env) o)

(* 基本块划分 *)
let partition_blocks (insts : ir_inst list) : ir_block list =
  let rec split acc curr label label_map insts =
    match insts with
    | TailRet op :: rest ->
      let next_label, label_map' =
        fresh_IRlabel label_map ("__tailret" ^ string_of_int !ir_label_id)
      in
      let blk = {
        label;
        insts = List.rev (TailRet op :: curr);
        terminator = TermTailRet op;
        preds = [];
        succs = [];
      } in
      split (blk :: acc) [] next_label label_map' rest
    | [] -> List.rev acc
    | Label l :: rest -> (
        match curr with
        | [] ->
            let next_label, label_map' = fresh_IRlabel label_map l in
            split acc [Label l] next_label label_map' rest
        | _ ->
            let next_label, label_map' = fresh_IRlabel label_map l in
            let blk = {
              label;
              insts = List.rev curr;
              terminator = TermSeq next_label;
              preds = [];
              succs = [];
            } in
            let acc' = blk :: acc in
            split acc' [Label l] next_label label_map' rest)
    | Goto l :: rest ->
        let goto_label, label_map' = fresh_IRlabel label_map l in
        let next_label, label_map'' =
          fresh_IRlabel label_map' ("__blk" ^ string_of_int !ir_label_id)
        in
        let blk = {
          label;
          insts = List.rev (Goto l :: curr);
          terminator = TermGoto goto_label;
          preds = [];
          succs = [];
        } in
        split (blk :: acc) [] next_label label_map'' rest
    | IfGoto (cond, l) :: rest ->
        let then_label, label_map' = fresh_IRlabel label_map l in
        let else_label, label_map'' =
          fresh_IRlabel label_map' ("__else" ^ string_of_int !ir_label_id)
        in
        let blk = {
          label;
          insts = List.rev (IfGoto (cond, l) :: curr);
          terminator = TermIf (cond, then_label, else_label);
          preds = [];
          succs = [];
        } in
        split (blk :: acc) [] else_label label_map'' rest
    | Ret op :: rest ->
        let next_label, label_map' =
          fresh_IRlabel label_map ("__ret" ^ string_of_int !ir_label_id)
        in
        let blk = {
          label;
          insts = List.rev (Ret op :: curr);
          terminator = TermRet op;
          preds = [];
          succs = [];
        } in
        split (blk :: acc) [] next_label label_map' rest
    | inst :: rest -> split acc (inst :: curr) label label_map rest
  in
  let entry_label, label_map = fresh_IRlabel LabelMap.empty "entry" in
  split [] [] entry_label label_map insts

(* 构建控制流图 *)
(* let build_cfg (blocks : ir_block list) : ir_block list =
  if blocks = [] then [] else
  let label_map =
    List.fold_left (fun m b -> StringMap.add b.label b m) StringMap.empty blocks
  in
  List.iter (fun b ->
    let add_edge from_lbl to_lbl =
      match StringMap.find_opt to_lbl label_map with
      | Some succ ->
          b.succs <- to_lbl :: b.succs;
          succ.preds <- from_lbl :: succ.preds
      | None -> ()
    in
    match b.terminator with
    | TermGoto l -> add_edge b.label l
    | TermSeq l -> add_edge b.label l
    | TermIf (_, l1, l2) -> add_edge b.label l1; add_edge b.label l2
    | TermRet _ -> ()
  ) blocks;*)
let build_cfg (blocks : ir_block list) : ir_block list =
  if blocks = [] then [] else
  let label_map =
    List.fold_left (fun m b -> StringMap.add b.label b m) StringMap.empty blocks
  in
 (* List.iter (fun b -> b.preds <- []; b.succs <- []) blocks;
  List.iter (fun b ->
    let add_edge from_lbl to_lbl =
      match StringMap.find_opt to_lbl label_map with
      | Some succ ->
          b.succs <- to_lbl :: b.succs;
          succ.preds <- from_lbl :: succ.preds
      | None -> ()
    in
    match b.terminator with
    | TermGoto l -> add_edge b.label l
    | TermSeq l -> add_edge b.label l
    | TermIf (_, l1, l2) -> add_edge b.label l1; add_edge b.label l2
    | TermRet _ -> ()
  ) blocks;*)
  (* 更高效的preds/succs计算 *)
  List.iter (fun b ->
    b.preds <- [];
    b.succs <- [];
    match b.terminator with
    | TermGoto l | TermSeq l -> 
      (try 
        let succ = StringMap.find l label_map in
        b.succs <- [l];
        succ.preds <- b.label :: succ.preds
       with Not_found -> ())
    | TermIf (_, l1, l2) ->
      (try 
        let succ1 = StringMap.find l1 label_map in
        b.succs <- l1 :: b.succs;
        succ1.preds <- b.label :: succ1.preds
       with Not_found -> ());
      (try 
        let succ2 = StringMap.find l2 label_map in
        b.succs <- l2 :: b.succs;
        succ2.preds <- b.label :: succ2.preds
       with Not_found -> ())
    | TermRet _ | TermTailRet _ -> ()
  ) blocks; 
 (* let visited = Hashtbl.create (List.length blocks) in
  let rec dfs lbl =
    if not (Hashtbl.mem visited lbl) then begin
      Hashtbl.add visited lbl ();
      match StringMap.find_opt lbl label_map with
      | Some blk -> List.iter dfs blk.succs
      | None -> ()
    end
  in
  dfs (List.hd blocks).label;*)
   (* 更高效的DFS标记 *)
  let visited = Hashtbl.create (List.length blocks) in
  let rec dfs lbl =
    if not (Hashtbl.mem visited lbl) then
      match StringMap.find_opt lbl label_map with
      | Some blk -> 
        Hashtbl.add visited lbl ();
        List.iter dfs blk.succs
      | None -> ()
  in
  dfs (List.hd blocks).label;

 (* let reachable = List.filter (fun b -> Hashtbl.mem visited b.label) blocks in
  let reach_set = 
    List.fold_left (fun s b -> StringMap.add b.label () s) StringMap.empty reachable
  in
  List.iter (fun b ->
    b.succs <- List.filter (fun l -> StringMap.mem l reach_set) b.succs;
    b.preds <- List.filter (fun l -> StringMap.mem l reach_set) b.preds
  ) reachable;
  reachable*)
  (* 过滤并更新可达块 *)
  List.filter (fun b -> Hashtbl.mem visited b.label) blocks
  |> List.map (fun b ->
    { b with
      succs = List.filter (Hashtbl.mem visited) b.succs;
      preds = List.filter (Hashtbl.mem visited) b.preds
    })

(* 常量传播 *)
let constant_propagation (blocks : ir_block list) : ir_block list =
  let block_map = 
    List.fold_left (fun m b -> StringMap.add b.label b m) StringMap.empty blocks 
  in
  let in_envs = ref StringMap.empty in
  let out_envs = ref StringMap.empty in
  List.iter (fun b ->
    in_envs := StringMap.add b.label StringMap.empty !in_envs;
    out_envs := StringMap.add b.label StringMap.empty !out_envs
  ) blocks;
  let worklist = Queue.create () in
  List.iter (fun b -> Queue.add b.label worklist) blocks;
  while not (Queue.is_empty worklist) do
    let label = Queue.take worklist in
    let blk = StringMap.find label block_map in
    let preds = blk.preds in
    let in_env =
      if preds = [] then StringMap.empty
      else merge_envs (List.map (fun p -> StringMap.find p !out_envs) preds)
    in
    in_envs := StringMap.add label in_env !in_envs;
    let new_insts, out_env = 
      List.fold_left (fun (acc, env) inst ->
        let inst', env' = process_inst env inst in
        (acc @ [inst'], env')
      ) ([], in_env) blk.insts
    in
    let new_term = process_terminator out_env blk.terminator in
    let old_out = StringMap.find label !out_envs in
    if not (StringMap.equal (=) out_env old_out) then begin
      out_envs := StringMap.add label out_env !out_envs;
      List.iter (fun succ -> Queue.add succ worklist) blk.succs
    end;
    blk.insts <- new_insts;
    blk.terminator <- new_term;
  done;
  blocks

  (* 在constant_propagation函数后添加CSE优化 *)
(* 公共子表达式消除 *)
(* 该函数遍历每个基本块，查找并替换公共子表达式 *)
let common_subexpr_elimination blocks =
  let expr_map = Hashtbl.create 100 in
  List.map (fun block ->
    let new_insts = 
      List.fold_left (fun acc inst ->
        match inst with
        | Binop (op, dst, lhs, rhs) ->
            let key = (op, lhs, rhs) in
            if Hashtbl.mem expr_map key then
              (Assign (dst, Hashtbl.find expr_map key)) :: acc
            else (
              Hashtbl.add expr_map key dst;
              inst :: acc
            )
        | _ -> inst :: acc
      ) [] block.insts |> List.rev
    in
    { block with insts = new_insts }
  ) blocks

(* 更新optimize函数 *)
(* 优化入口 *)
let optimize blocks =
  blocks |> build_cfg |> constant_propagation

(* 优化后的函数转换 *)
let func_to_ir_o (f : func_def) : ir_func_o =
  let init_map =
    List.fold_left
      (fun m name -> Env.add name (Var name) m)
      Env.empty f.params
  in
  let ctx0 = { 
    env_stack = ref [init_map]; 
    break_lbl = None; 
    continue_lbl = None 
  } in
  let body_code = stmt_to_res ctx0 (Block f.body) |> flatten in
  let linear_ir =
    match List.rev body_code with
    | Label _ :: rest_rev -> List.rev rest_rev
    | _ -> body_code
  in
  let raw_blocks = partition_blocks linear_ir in
  let cfg_blocks = build_cfg raw_blocks in
  let opt_blocks = optimize cfg_blocks in
  { name = f.func_name; args = f.params; blocks = opt_blocks }

(* 程序到IR转换 *)
let program_to_ir (cu : program) (optimize_flag : bool) : ir_program =
  if optimize_flag then Ir_funcs_o (List.map func_to_ir_o cu)
  else Ir_funcs (List.map func_to_ir cu)

(* 语义分析函数 *)
let semantic_analysis program =
  let analyzed_program = (* 语义分析逻辑 *) program in
  optimize_tail_recursion_in_semantics analyzed_program