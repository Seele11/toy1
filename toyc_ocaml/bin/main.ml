(* open Toyc_ocaml
open Ast

(* 解析源代码 *)
let parse_program (s : string) : func_def list =
  let lexbuf = Lexing.from_string s in
  try Parser.program Lexer.token lexbuf
  with Parsing.Parse_error ->
    let pos = lexbuf.Lexing.lex_curr_p in
    let line = pos.Lexing.pos_lnum in
    let col = pos.Lexing.pos_cnum - pos.Lexing.pos_bol + 1 in
    let token = Lexing.lexeme lexbuf in
    Printf.eprintf "Syntax error at line %d, column %d: unexpected token '%s'\n"
      line col token;
    exit 1

(* 读取整个文件内容 *)
let read_file filename =
  let ic = open_in filename in
  let rec loop acc =
    try
      let line = input_line ic in
      loop (line :: acc)
    with End_of_file ->
      close_in ic;
      String.concat "\n" (List.rev acc)
  in
  loop []

(* 由源文件名生成输出汇编文件名，写到 test/ 目录下 *)
let make_output_path input_path =
  let base =
    if Filename.check_suffix input_path ".tc" then
      Filename.chop_suffix input_path ".tc"
    else
      input_path
  in
  (* 强制输出目录是 test/ *)
  let filename = Filename.basename base ^ ".s" in
  Filename.concat "test" filename

(* 编译流程 *)
let compile_source_code
    ?(print_ast=false)
    ?(print_ir=false)
    ?(block_ir=false)
    ?(opt_flag=false)
    (source : string) : string =
  let ast = parse_program source in
  if print_ast then
    Printf.printf "AST:\n\n%s\n\n" (Ast.string_of_program ast);
  
  let ir = Semantic.program_to_ir ast true in

  if print_ir then begin
    Printf.printf "IR:\n\n";
    Semantic.print_ir_program ir;
  end;

  Codegen.compile_program ir

(* 主程序入口 *)
let () =
  Printexc.record_backtrace true;

  let argv = Array.to_list Sys.argv |> List.tl in
  match argv with
  | target :: input_file :: _ ->
      Printf.eprintf "Target: %s\n" target;
      Printf.eprintf "Input file: %s\n" input_file;

      let source = read_file input_file in
      let asm = compile_source_code source in

      let output_file = make_output_path input_file in
      let oc = open_out output_file in
      output_string oc asm;
      close_out oc;

      Printf.printf "Assembly generated and saved to: %s\n" output_file
  | _ ->
      Printf.eprintf
        "Usage: %s <target> <source.tc>\nExample: %s riscv32 test/example.tc\n"
        Sys.argv.(0) Sys.argv.(0);
      exit 1 *)

(* 以上为本地测试入口 *)

(* 以下为在线测试入口 *)
open Toyc_ocaml
open Ast

let parse_program (s : string) : func_def list =
  let lexbuf = Lexing.from_string s in
  try Parser.program Lexer.token lexbuf
  with Parsing.Parse_error ->
    let pos = lexbuf.Lexing.lex_curr_p in
    let line = pos.Lexing.pos_lnum in
    let col = pos.Lexing.pos_cnum - pos.Lexing.pos_bol + 1 in
    let token = Lexing.lexeme lexbuf in
    Printf.eprintf "Syntax error at line %d, column %d: unexpected token '%s'\n"
      line col token;
    exit 1

let () =
  Printexc.record_backtrace true;

  let read_all_input () =
    let rec aux acc =
      try
        let line = input_line stdin in
        aux (line :: acc)
      with End_of_file -> String.concat "\n" (List.rev acc)
    in
    aux []
  in
(* let read_stdin () =
  let buf = Buffer.create 4096 in
  try
    while true do
      Buffer.add_string buf (input_line stdin);
      Buffer.add_char buf '\n'
    done;
    assert false (* 永远不会执行到这里 *)
  with End_of_file ->
    Buffer.contents buf *)
  (* 处理命令行参数 调试优化*)
  let args = Array.to_list Sys.argv |> List.tl in
  let option_flags = [ "-print_ast"; "-print_ir"; "-block-ir"; "-opt" ] in
  let print_ast = List.exists (( = ) "-print_ast") args in
  let print_ir = List.exists (( = ) "-print_ir") args in
  let block_ir = List.exists (( = ) "-block-ir") args in
  let opt_flag = List.exists (( = ) "-opt") args in
  let opt_flag = block_ir || opt_flag in

  (* 读取 stdin 输入 *)
  let input = read_all_input () in

  (* 解析 AST *)
  let ast = parse_program input in

  if print_ast then
    Printf.printf "AST:\n\n%s\n\n" (Ast.string_of_program ast);

  let ir = Semantic.program_to_ir ast true in

  if print_ir then begin 
    Printf.printf "IR:\n\n";
    Semantic.print_ir_program ir;
  end ;

  let asm = Codegen.compile_program ir in

  Printf.printf "\n\n%s\n" asm
