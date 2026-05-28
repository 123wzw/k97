{
open Parser

exception Error of string

let keywords = [
  ("let", LET);
  ("if", IF);
  ("else", ELSE);
  ("while", WHILE);
  ("for", FOR);
  ("return", RETURN);
  ("fn", FN);
  ("extern", EXTERN);
  ("import", IMPORT);
  ("true", TRUE);
  ("false", FALSE);
  ("float", FLOAT_TY);
  ("int", INT_TY);
  ("bool", BOOL_TY);
  ("void", VOID_TY);
  ("matrix", MATRIX_TY);
  ("vector", VECTOR_TY);
  ("to", TO);
]

}

let digit = ['0'-'9']
let alpha = ['a'-'z' 'A'-'Z' '_']
let alphanum = alpha | digit
let float_num = digit+ '.' digit*
let int_num = digit+
let whitespace = [' ' '\t' '\r']

rule token = parse
  | whitespace    { token lexbuf }
  | '\n'          { Lexing.new_line lexbuf; token lexbuf }
  | "/*"          { comment lexbuf }
  | "//" [^'\n']* { token lexbuf }
  | float_num as f { FLOAT (float_of_string f) }
  | int_num as i   { INT (int_of_string i) }
  | alpha alphanum* as id {
    try List.assoc id keywords
    with Not_found -> IDENT id
  }
  | "**"   { POWER }
  | "=="   { EQ }
  | "!="   { NEQ }
  | "<="   { LE }
  | ">="   { GE }
  | "&&"   { AND }
  | "||"   { OR }
  | "->"   { ARROW }
  | '+'    { PLUS }
  | '-'    { MINUS }
  | '*'    { STAR }
  | '/'    { SLASH }
  | '%'    { PERCENT }
  | '='    { ASSIGN }
  | '<'    { LT }
  | '>'    { GT }
  | '!'    { NOT }
  | "'"    { TRANSPOSE }
  | '('    { LPAREN }
  | ')'    { RPAREN }
  | '{'    { LBRACE }
  | '}'    { RBRACE }
  | '['    { LBRACKET }
  | ']'    { RBRACKET }
  | ';'    { SEMI }
  | ':'    { COLON }
  | ','    { COMMA }
  | '.'    { DOT }
  | eof    { EOF }
  | _ as c {
    raise (Error (Printf.sprintf "Unexpected character: %c at position %d" c (Lexing.lexeme_start lexbuf)))
  }

and comment = parse
  | "*/"  { token lexbuf }
  | '\n'  { Lexing.new_line lexbuf; comment lexbuf }
  | _     { comment lexbuf }
  | eof   { Printf.eprintf "Unterminated comment\n"; EOF }
