{
open Parser
}

let blank = [' ' '\t' '\n']+
let decimal_literal = ['0'-'9']+
let letter = ['a'-'z' 'A'-'Z']
let id = letter (letter |decimal_literal)*

rule token = 
  parse
  | blank   { token lexbuf }
  | "read()"  { READ }
  | "("     { LPAREN }
  | ")"     { RPAREN }
  | '{'     { LBRACE }
  | '}'     { RBRACE }
  | "=="    { EQUALS }
  | "!="    { NE }
  | "="     { ASSIGNS }
  | ">"     { GT }
  | "<"     { LT }
  | ">="    { GE }
  | "<="    { LE }
  | "||"    { OR }
  | "&&"    { AND }
  | "!"     { NOT }
  | ";"     { SEMI }
  | "printf" { PRINT }
  | "main"  { MAIN }
  | "if"    { IF }
  | "else"  { ELSE }
  | "for"   { FOR }
  | "from"  { FROM }
  | "to"    { TO }
  | "while" { WHILE }
  | "false" { BOOL false }
  | "true"  { BOOL true }
  | "+"   { PLUS }
  | "-"   { MINUS }
  | "*"   { MULT }
  | "/"   { DIV }
  | "^"   { POW }
  | "int"   { INTTYPE }
  | id    { IDENT (Lexing.lexeme lexbuf) }
  | decimal_literal   { INT (int_of_string (Lexing.lexeme lexbuf)) }
  | eof   { EOF }
