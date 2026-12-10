%{
open Ast
%}

%token AND
%token DIV
%token <int> INT
%token <string> IDENT
%token <bool> BOOL
%token ELSE
%token LBRACE
%token GE
%token READ
%token GT
%token IF
%token ASSIGNS
%token PRINT
%token WHILE
%token PLUS
%token MINUS
%token MULT
%token NOT
%token NE
%token LPAREN
%token LE
%token LT
%token OR
%token RPAREN
%token RBRACE
%token SEMI
%token TO
%token EQUALS
%token FROM
%token MAIN
%token FOR 
%token EOF
%token POW

%token INTTYPE

%right OR                               /* Or */
%right AND                              /* And */
%left EQUALS,NE, GT,GE,LE,LT            /* = */
%left PLUS MINUS                        /* + - * */
%left MULT  DIV                         /* *  / */
%right POW                              /* ^ */
%right NOT                              /* !e */

%start <Ast.stmt> prog

%%

prog:
	| INTTYPE; MAIN; LPAREN;RPAREN;LBRACE; s = stmt; RBRACE; EOF { s }
  | INTTYPE; MAIN; LPAREN;RPAREN; LBRACE;RBRACE; EOF { NoOp }
	;
	
stmt:
  | s1 = stmtopt s2 = stmt { Seq(s1,s2) }
  | s1 = stmtopt { s1 }
;

stmtopt:
  | x = IDENT; ASSIGNS; e = expr; SEMI { Assign(x,Unknown_Type(fresh ()),e) }
  | IF; LPAREN; e = expr; RPAREN; LBRACE; s1 = stmt; RBRACE; { If(e,s1,NoOp)}
  | IF; LPAREN; e = expr; RPAREN; LBRACE; s1 = stmt; RBRACE; ELSE; LBRACE; s2 = stmt; RBRACE; { If(e,s1,s2) }
  | FOR; LPAREN; x = IDENT; FROM; e1 = expr; TO; e2 = expr; RPAREN;LBRACE; s = stmt; RBRACE { For(x,e1,e2,s) }
  | WHILE; LPAREN; e = expr; RPAREN; LBRACE; s = stmt; RBRACE { While(e,s) }
  | PRINT; LPAREN; e = expr; RPAREN; SEMI { Print(e) } 

expr:
  | e = appl_expr  { e }
	| e1 = expr; PLUS; e2 = expr { Binop(Add, e1,e2) }
  | e1 = expr; MINUS; e2 = expr { Binop(Sub, e1,e2) }
  | e1 = expr; MULT; e2 = expr { Binop(Mult, e1,e2) }
  | e1 = expr; DIV; e2 = expr { Binop(Div, e1,e2) }
  | e1 = expr; POW; e2 = expr { Binop(Pow, e1,e2) }
  | e1 = expr; AND; e2 = expr { Binop(And, e1,e2) }
  | e1 = expr; OR; e2 = expr { Binop(Or, e1,e2) }
  | e1 = expr;NE; e2 = expr { Binop(NotEqual, e1,e2) }
  | e1 = expr; EQUALS; e2 = expr { Binop(Equal, e1,e2) }
  | e1 = expr; GT; e2 = expr { Binop(Greater, e1,e2) }
  | e1 = expr; GE; e2 = expr { Binop(GreaterEqual, e1,e2) }
  | e1 = expr; LT; e2 = expr { Binop(Less, e1,e2) }
  | e1 = expr; LE; e2 = expr { Binop(LessEqual, e1,e2) }
  | NOT e = expr { Not e }
;
	
appl_expr:
    e = simple_expr { e }
  | LPAREN; MINUS; e = INT; RPAREN { Int (-1 * e) }
;
  
 simple_expr:
 | i = INT { Int i }
 | b = BOOL { Bool b }
 | LPAREN; e = expr; RPAREN { e }
 | x = IDENT { ID x }
 | READ { Value }
;
