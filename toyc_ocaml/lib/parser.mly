%{
open Ast
%}

%token <string> ID
%token <int> NUMBER
%token INT VOID IF IFX ELSE WHILE BREAK CONTINUE RETURN
%token PLUS MINUS TIMES DIV MOD
%token EQ NEQ LE GE LT GT
%token AND OR NOT
%token ASSIGN
%token SEMI COMMA
%token LPAREN RPAREN
%token LBRACE RBRACE
%token EOF

%nonassoc IFX
%nonassoc ELSE 
%left OR
%left AND
%nonassoc LT GT LE GE EQ NEQ
%left PLUS MINUS
%left TIMES DIV MOD
%right NOT UOP_MINUS UOP_PLUS


%start program
%type <Ast.program> program

%%

program:
  | func_def_list EOF   { $1 }

func_def_list:
  | func_def                  { [$1] }
  | func_def_list func_def    { $1 @ [$2] }

func_def:
  | func_type ID LPAREN param_list_opt RPAREN block
      {
        {
          ret_type = $1;
          func_name = $2;
          params = $4;
          body = $6;
        }
      }

func_type:
  | INT   { Int }
  | VOID  { Void }

param_list_opt:
  | { [] }
  | param_list    { $1 }

param_list:
  | param_name                   { [$1] }
  | param_list COMMA param_name  { $1 @ [$3] }

param_name:
  | INT ID   { $2 }

block:
  | LBRACE stmt_list RBRACE   { $2 }

stmt_list:
  | { [] }
  | stmt_list stmt { $1 @ [$2] }

stmt:
  | block   { Block $1 }
  | SEMI    { Empty }
  | expr SEMI   { Expr $1 }
  | ID ASSIGN expr SEMI   { Assign ($1, $3) }
  | INT ID SEMI   { Declaration ($2, None) }
  | INT ID ASSIGN expr SEMI   { Declaration ($2, Some $4) }
  | IF LPAREN expr RPAREN stmt %prec IFX
      { If ($3, $5, None) }
  | IF LPAREN expr RPAREN stmt ELSE stmt
      { If ($3, $5, Some $7) }
  | WHILE LPAREN expr RPAREN stmt
      { While ($3, $5) }
  | BREAK SEMI   { Break }
  | CONTINUE SEMI   { Continue }
  | RETURN SEMI   { Return None }
  | RETURN expr SEMI   { Return (Some $2) }


expr:
    | expr TIMES expr { Binop (Mul, $1, $3) }
    | expr DIV expr   { Binop (Div, $1, $3) }
    | expr MOD expr   { Binop (Mod, $1, $3)}
    | expr PLUS expr  { Binop (Add, $1, $3) }
    | expr MINUS expr { Binop (Sub, $1, $3) }
    | expr LE expr { Binop (Leq, $1, $3) }
    | expr GE expr { Binop (Geq, $1, $3) }
    | expr GT expr { Binop (Gt, $1, $3) }
    | expr LT expr { Binop (Lt, $1, $3) }
    | expr EQ expr { Binop (Eq, $1, $3) }
    | expr NEQ expr { Binop (Neq, $1, $3) }
    | expr AND expr { Binop (And, $1, $3) }
    | expr OR expr { Binop (Or, $1, $3) }
    | NOT expr { Single_op (Not, $2) }
    | MINUS expr { Single_op (Minus, $2)} %prec UOP_MINUS
    | PLUS expr { Single_op (Plus, $2)} %prec UOP_PLUS
    | primary { $1 }
// args:
//   | {[]}
//   | expr {[$1]}
//   | args COMMA expr { $1 @ [$3] }

primary:
  | ID   { ID $1 }
  | NUMBER   { Number $1 }
  | LPAREN expr RPAREN   { $2 }
  | ID LPAREN arg_list_opt RPAREN   { Call ($1, $3) }

arg_list_opt:
  |{ [] }
  | arg_list      { $1 }

arg_list:
  | expr                { [$1] }
  | arg_list COMMA expr { $1 @ [$3] }

%%