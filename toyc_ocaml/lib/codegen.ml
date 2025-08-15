(* lib/codegen.ml*)

open Semantic

(* RISC-V32 寄存器名 *)
(*let zero = "zero"(* 零寄存器 x0*)
let ra = "ra"(* 返回地址 x1*)
let sp = "sp"(* 栈指针 x2*)
let fp = "s0"(* 帧指针 x8*)
let a0 = "a0"(* 参数 x10*)
let t0 = "t0"(* 临时 x5*)
let t1 = "t1"(* 临时 x6*)*)

let stack_offset = ref 0
let var_env = Hashtbl.create 1600

let get_stack_offset var =
  try Hashtbl.find var_env var
  with Not_found -> failwith ("Unknown variable: " ^ var)

(* 变量是否已经在符号表里面了, 存在则直接返回偏移, 否则分配新偏移 *)
let alloc_stack var =
  try get_stack_offset var
  with _ ->
    stack_offset := !stack_offset + 4;
    Hashtbl.add var_env var !stack_offset;
    !stack_offset

let operand_to_str = function
  | Reg r | Var r -> Printf.sprintf "%d(sp)" (get_stack_offset r)
  | Imm i -> Printf.sprintf "%d" i

let load_operand (reg : string) (op : operand) : string =
  match op with
  | Imm i -> Printf.sprintf "\tli %s, %d\n" reg i
  | Reg r | Var r -> Printf.sprintf "\tlw %s, %d(sp)\n" reg (get_stack_offset r)

let compile_inst (inst : ir_inst) : string =
  match inst with
  | Binop (op, dst, lhs, rhs) ->
      let dst_off =
        alloc_stack
          (match dst with Reg r | Var r -> r | _ -> failwith "Bad dst")
      in
      let lhs_code = load_operand "t1" lhs in
      let rhs_code = load_operand "t2" rhs in
      let op_code =
        match op with
        | "+" -> "\tadd t0, t1, t2\n"
        | "-" -> "\tsub t0, t1, t2\n"
        | "*" -> "\tmul t0, t1, t2\n"
        | "/" -> "\tdiv t0, t1, t2\n"
        | "%" -> "\trem t0, t1, t2\n"
        | "==" -> "\tsub t0, t1, t2\n\tseqz t0, t0\n"
        | "!=" -> "\tsub t0, t1, t2\n\tsnez t0, t0\n"
        | "<=" -> "\tsgt t0, t1, t2\n\txori t0, t0, 1\n"
        | ">=" -> "\tslt t0, t1, t2\n\txori t0, t0, 1\n"
        | "<" -> "\tslt t0, t1, t2\n"
        | ">" -> "\tsgt t0, t1, t2\n"
        | "&&" -> "\tand t0, t1, t2\n"
        | "||" -> "\tor t0, t1, t2\n"
        | _ -> failwith ("Unknown binop: " ^ op)
      in
      lhs_code ^ rhs_code ^ op_code ^ Printf.sprintf "\tsw t0, %d(sp)\n" dst_off
  | Single_op (op, dst, src) ->
      let dst_off =
        alloc_stack
          (match dst with Reg r | Var r -> r | _ -> failwith "Bad dst")
      in
      let load_src = load_operand "t1" src in
      let op_code =
        match op with
        | "-" -> "\tneg t0, t1\n"
        | "!" -> "\tseqz t0, t1\n"
        | "+" -> "\tmv t0, t1\n"
        | _ -> failwith ("Unknown unop: " ^ op)
      in
      load_src ^ op_code ^ Printf.sprintf "\tsw t0, %d(sp)\n" dst_off
  | Assign (dst, src) ->
      let dst_off =
        alloc_stack
          (match dst with Reg r | Var r -> r | _ -> failwith "Bad dst")
      in
      let load_src = load_operand "t0" src in
      load_src ^ Printf.sprintf "\tsw t0, %d(sp)\n" dst_off
  | Load (dst, src) ->
      let dst_off =
        alloc_stack
          (match dst with Reg r | Var r -> r | _ -> failwith "Bad dst")
      in
      let src_code = load_operand "t1" src in
      src_code ^ "\tlw t0, 0(t1)\n" ^ Printf.sprintf "\tsw t0, %d(sp)\n" dst_off
  | Store (dst, src) ->
      let dst_code = load_operand "t1" dst in
      let src_code = load_operand "t2" src in
      dst_code ^ src_code ^ "\tsw t2, 0(t1)\n"
  | Call (dst, fname, args) ->
      let dst_off =
        alloc_stack
          (match dst with Reg r | Var r -> r | _ -> failwith "Bad dst")
      in
      let args_code =
        List.mapi
          (fun i arg ->
            if i < 8 then load_operand (Printf.sprintf "a%d" i) arg
            else
              let offset = 4 * (i - 8) in
              load_operand "t0" arg ^ Printf.sprintf "\tsw t0, %d(sp)\n" (-1600 - offset))
          args
        |> String.concat ""
      in
      args_code ^ Printf.sprintf "\tcall %s\n\tsw a0, %d(sp)\n" fname dst_off
  | Ret None ->
      let ra_offset = get_stack_offset "ra" in
      Printf.sprintf
        "\tlw ra, %d(sp)\n\taddi sp, sp, 800\n\taddi sp,sp,800\n\tret\n"
        ra_offset
  | Ret (Some op) ->
      let load_code = load_operand "a0" op in
      let ra_offset = get_stack_offset "ra" in
      load_code
      ^ Printf.sprintf
          "\tlw ra, %d(sp)\n\taddi sp, sp, 800\n\taddi sp,sp,800\n\tret\n"
          ra_offset
  | Goto label -> Printf.sprintf "\tj %s\n" label
  | IfGoto (cond, label) ->
      let cond_code = load_operand "t0" cond in
      cond_code ^ Printf.sprintf "\tbne t0, x0, %s\n" label
  | Label label -> Printf.sprintf "%s:\n" label
  | TailRet None -> "  jr ra\n"  (* 处理无操作数的尾返回 *)
  | TailRet (Some op) ->
      load_operand "a0" op ^ "  jr ra\n"

let compile_block (blk : ir_block) : string =
  blk.insts |> List.map compile_inst |> String.concat ""
(*
let rec gen_stmt env oc ret_label break_label cont_label = function
  (* | Block stmts ->
      let rec aux env = function
        | [] -> env
        | s::ss -> aux (gen_stmt env oc ret_label break_label cont_label s) ss
      in
      let env' = aux env stmts in
      { env with current_offset = env'.current_offset } *)(*仅保留了current_offset，新环境中的信息，但不完整，env中其他字段可能丢失*)
     (* | Block stmts ->
    let rec aux env = function
      | [] -> env
      | s::ss -> aux (gen_stmt env oc ret_label break_label cont_label s) ss
    in
    aux env stmts *)(*返回完整的env喜喜*)
    | Block stmts ->(*将变量作用域局限在block内，避免影响外部环境*)
      let old_env = env in
      let rec aux env = function
        | [] -> env
        | s::ss -> aux (gen_stmt env oc ret_label break_label cont_label s) ss
      in
      ignore (aux env stmts);
      old_env

  | Expr e -> ignore(gen_expr env oc e); env
  | VarDecl (_, id, e) ->
      let new_env = add_local_var env id in
      ignore(gen_expr env oc e);
      let offset = find_var new_env id in
      Printf.fprintf oc "  sw %s, %d(%s)\n" t0 offset fp;
      new_env
  | Assign (id, e) ->
      ignore(gen_expr env oc e);
      let offset = find_var env id in
      Printf.fprintf oc "  sw %s, %d(%s)\n" t0 offset fp;
      env
  | If (cond, s1, s2_opt) ->
      let else_label = new_label () in
      let end_label = new_label () in
      ignore(gen_expr env oc cond);
      Printf.fprintf oc "  beqz %s, %s\n" t0 else_label;
      let env1 = gen_stmt env oc ret_label break_label cont_label s1 in
      Printf.fprintf oc "  j %s\n" end_label;
      Printf.fprintf oc "%s:\n" else_label;
      let env2 = match s2_opt with Some s2 -> gen_stmt env oc ret_label break_label cont_label s2 | None -> env1 in
      Printf.fprintf oc "%s:\n" end_label;
      env2
  | While (cond, s) ->
      let start_label = new_label () in
      let end_label = new_label () in
      Printf.fprintf oc "%s:\n" start_label;
      ignore(gen_expr env oc cond);
      Printf.fprintf oc "  beqz %s, %s\n" t0 end_label;
      let env' = gen_stmt env oc ret_label end_label start_label s in
      Printf.fprintf oc "  j %s\n" start_label;
      Printf.fprintf oc "%s:\n" end_label;
      env'
  | Break -> Printf.fprintf oc "  j %s\n" break_label; env
  | Continue -> Printf.fprintf oc "  j %s\n" cont_label; env
  | Return None -> Printf.fprintf oc "  li %s, 0\n  j %s\n" a0 ret_label; env
  | Return (Some e) ->
      ignore(gen_expr env oc e);
      Printf.fprintf oc "  mv %s, %s\n  j %s\n" a0 t0 ret_label; env
*)
(* let gen_function oc func =(* 函数名*)
  let ret_label = func.name ^ "_ret" in(* 返回标签*)
  let env =
    List.mapi (fun i p -> (i, p)) func.params
    |> List.fold_left (fun env (i, p) -> add_param env p.pname i) (new_env ())
  in(*初步设置参数的位置，实际参数保存在栈上的操作是在后续 prologue 中完成的。*)
  (* 计算局部变量空间 *)
  let env_body = gen_stmt env oc ret_label "" "" (Block func.body) in
  let stack_size = -env_body.current_offset in
  let total_stack = 16 + stack_size in
  Printf.fprintf oc "\n%s:\n" func.name;
  (* prologue ，打印指令注记符，建立栈帧*)
  Printf.fprintf oc "  addi %s, %s, -%d\n" sp sp total_stack;
  Printf.fprintf oc "  sw %s, %d(%s)\n" ra (total_stack-4) sp;
  Printf.fprintf oc "  sw %s, %d(%s)\n" fp (total_stack-8) sp;
  Printf.fprintf oc "  addi %s, %s, %d\n" fp sp total_stack;
  (* 保存前8个参数到fp+8, fp+12... *)
  List.iteri (fun i _ ->
    if i < 8 then
      Printf.fprintf oc "  sw a%d, %d(%s)\n" i (8 + i * 4) fp
  ) func.params;
  (* 生成函数体 *)
  ignore (gen_stmt env oc ret_label "" "" (Block func.body));
  (* return标签 *)
  Printf.fprintf oc "%s:\n" ret_label;
  (* epilogue ，清理栈帧并返回*)
  Printf.fprintf oc "  lw %s, %d(%s)\n" ra (total_stack-4) sp;
  Printf.fprintf oc "  lw %s, %d(%s)\n" fp (total_stack-8) sp;
  Printf.fprintf oc "  addi %s, %s, %d\n" sp sp total_stack;
  Printf.fprintf oc "  ret\n" *)

let compile_func (f : ir_func) : string =
  Hashtbl.clear var_env;
  stack_offset := 0;

  (* 参数入栈 *)
  let param_setup =
    List.mapi
      (fun i name ->
        let off = alloc_stack name in
        if i < 8 then Printf.sprintf "\tsw a%d, %d(sp)\n" i off
        else
          Printf.sprintf "\tlw t0, %d(sp)\n\tsw t0, %d(sp)\n"
            (-4 * (i - 8))  (* 参数在栈上的偏移 *)
            off)
      f.args
    |> String.concat ""
  in

  (* ra 入栈 *)
  let param_setup =
    param_setup ^ Printf.sprintf "\tsw ra, %d(sp)\n" (alloc_stack "ra")
  in

  let body_code = f.body |> List.map compile_inst |> String.concat "" in

  (* 检查是否以 ret 或 jr ra 结束 *)
  let body_code =
    if not (String.ends_with ~suffix:"\tret\n" body_code || 
            String.ends_with ~suffix:"\tjr ra\n" body_code) then
      body_code ^ 
      Printf.sprintf "\tlw ra, %d(sp)\n\taddi sp, sp, 800\n\taddi sp,sp,800\n\tret\n"
        (get_stack_offset "ra")
    else body_code
  in

  let func_label = f.name in
  let prologue = Printf.sprintf "%s:\n\taddi sp, sp, -1600\n" func_label in
  prologue ^ param_setup ^ body_code

let compile_func_o (f : ir_func_o) : string =
  Hashtbl.clear var_env;
  stack_offset := 0;

  let param_setup =
    List.mapi
      (fun i name ->
        let off = alloc_stack name in
        if i < 8 then Printf.sprintf "\tsw a%d, %d(sp)\n" i off
        else
          Printf.sprintf "\tlw t0, %d(sp)\n\tsw t0, %d(sp)\n"
            (-4 * (i - 8))  (* 参数在栈上的偏移 *)
            off)
      f.args
    |> String.concat ""
  in

  (* ra 入栈 *)
  let param_setup =
    param_setup ^ Printf.sprintf "\tsw ra, %d(sp)\n" (alloc_stack "ra")
  in

  let body_code = f.blocks |> List.map compile_block |> String.concat "" in

  (* 检查是否以 ret 或 jr ra 结束 *)
  let body_code =
    if not (String.ends_with ~suffix:"\tret\n" body_code || 
            String.ends_with ~suffix:"\tjr ra\n" body_code) then
      body_code ^ 
      Printf.sprintf "\tlw ra, %d(sp)\n\taddi sp, sp, 800\n\taddi sp,sp,800\n\tret\n"
        (get_stack_offset "ra")
    else body_code
  in

  let func_label = f.name in
  let prologue = Printf.sprintf "%s:\n\taddi sp, sp, -1600\n" func_label in
  prologue ^ param_setup ^ body_code
  
let compile_program (prog : ir_program) : string =(* 编译程序，生成riscv32汇编*)
  let prologue = ".text\n .global main\n" in
  let body_asm =
    match prog with
    | Ir_funcs funcs -> List.map compile_func funcs |> String.concat "\n"
    | Ir_funcs_o funcs_o ->
        List.map compile_func_o funcs_o |> String.concat "\n"
  in
  prologue ^ body_asm
