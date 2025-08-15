{
open Parser
open Lexing

(*关键字映射，放外面避免每次调用token都重新创建映射表，减少性能开销*)
(* let reserved = [
  ("int", INT);
  ("void", VOID);
  ("if", IF);
  ("else", ELSE);
  ("while", WHILE);
  ("break", BREAK);
  ("continue", CONTINUE);
  ("return", RETURN);
] *)

}

(* Regular expression definitions *)
let digit = ('0' | ['1'-'9'] ['0'-'9']*)
let nondigit = ['a'-'z' 'A'-'Z' '_']
let ident = nondigit (nondigit | digit)*
(* let integer = '-'? ( '0' | ['1'-'9'] digit* ) *)
let whitespace = [' ' '\t' '\r']
(*let chinese_open_paren = "\xEF\xBC\x88"  (* UTF-8 for '（' *)
let chinese_close_paren = "\xEF\xBC\x89" (* UTF-8 for '）' *)*)

rule token = parse
  | whitespace+    { token lexbuf }  (* 跳过空白字符 *)
  | '\n'           { new_line lexbuf; token lexbuf } (* Count lines *)
    (* 单行注释：// 开头到行尾 *)
  (* | "//" [^ '\n' '\r']* { token lexbuf }
  
  (* 多行注释：/* ... */ 支持嵌套 *)
  | "/*"           { multi_line_comment 1 lexbuf } *)
  
  | "//" [^ '\n']* { token lexbuf }  (* 单行 *)
  | "/*"           { comment lexbuf } (* 多行 *)

  (*int*)
  | digit as n   { NUMBER (int_of_string n) }
  
  (* 标识符*)
  | ident as id    { 
    let reserved = [
        ("int", INT);
        ("void", VOID);
        ("if", IF);
        ("else", ELSE);
        ("while", WHILE);
        ("break", BREAK);
        ("continue", CONTINUE);
        ("return", RETURN);
      ] in
      try List.assoc id reserved 
      with Not_found -> ID id 
    }
  
  (* 运算符和分隔符 *)
  | "=="   { EQ }
  | "!="   { NEQ }
  | "<="   { LE }
  | ">="   { GE }
  | '<'    { LT }
  | '>'    { GT }
  | "&&"   { AND }
  | "||"   { OR }
  | '='    { ASSIGN }
  | '+'    { PLUS }
  | '-'    { MINUS }
  | '*'    { TIMES }
  | '/'    { DIV }
  | '%'    { MOD }
  | '!'    { NOT }
  | ';'    { SEMI }
  | ','    { COMMA }
  | '('    { LPAREN }
  | ')'    { RPAREN }
  | '{'    { LBRACE }
  | '}'    { RBRACE }
  
  | eof    { EOF }
  (*非法字符 *)
  | _ as c  {
      let pos = lexbuf.lex_curr_p in
      failwith (Printf.sprintf "Illegal character '%c' at line %d, column %d"
        c pos.pos_lnum (pos.pos_cnum - pos.pos_bol)) }
(* and multi_line_comment depth = parse
  | "/*"       { multi_line_comment (depth + 1) lexbuf }  (* 嵌套注释开始 *)
  | "*/"       { if depth = 1 then token lexbuf else multi_line_comment (depth - 1) lexbuf }  (* 注释结束 *)
  (*| newline    { update_pos lexbuf; multi_line_comment depth lexbuf }  (* 处理换行 *)*)
  | newline    { Lexing.new_line lexbuf; multi_line_comment depth lexbuf }
  (*| _          { multi_line_comment depth lexbuf }  (* 其他字符 *)*)
  | [^ '*' '/''\n' '\r']+ { multi_line_comment depth lexbuf }
  | '*' | '/'            { multi_line_comment depth lexbuf }

  | eof        { 
      raise (LexicalError "Unterminated multi-line comment") 
    } *)
(* Comment handling rule *)
and comment = parse
  | "*/"   { token lexbuf }        (* End of comment *)
  | '\n'   { new_line lexbuf; comment lexbuf }  (* Count lines in comments *)
  | _      { comment lexbuf }      (* Any other char in comment *)
  | eof    { failwith "Unterminated comment" }