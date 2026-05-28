%{
open Ast

let mkloc_start_end startpos endpos =
  {
    filename = startpos.Lexing.pos_fname;
    line = startpos.Lexing.pos_lnum;
    col = startpos.Lexing.pos_cnum - startpos.Lexing.pos_bol;
  }

let mkexpr edesc startpos endpos =
  { edesc; eloc = mkloc_start_end startpos endpos }

let mkstmt sdesc startpos endpos =
  { sdesc; sloc = mkloc_start_end startpos endpos }

%}

%token <float> FLOAT
%token <int> INT
%token <string> IDENT
%token TRUE FALSE
%token LET IF ELSE WHILE FOR RETURN
%token FN EXTERN IMPORT
%token FLOAT_TY INT_TY BOOL_TY VOID_TY MATRIX_TY VECTOR_TY
%token TO
%token PLUS MINUS STAR SLASH PERCENT POWER
%token ASSIGN EQ NEQ LT LE GT GE
%token AND OR NOT TRANSPOSE
%token LPAREN RPAREN LBRACE RBRACE LBRACKET RBRACKET
%token SEMI COLON COMMA ARROW DOT
%token EOF

%nonassoc NOELSE
%nonassoc ELSE

%left OR
%left AND
%left EQ NEQ
%left LT LE GT GE
%left PLUS MINUS
%left STAR SLASH PERCENT
%left POWER
%right UMINUS UNOT TRANSPOSE

%start program
%type <Ast.program> program

%%

program:
  | decl_list EOF { $1 }

decl_list:
  | { [] }
  | decl_list decl { $1 @ [$2] }

decl:
  | func_def { DFunc $1 }
  | extern_decl { DExtern ($1) }
  | import_decl { DImport $1 }

func_def:
  | FN IDENT LPAREN param_list RPAREN ARROW ty LBRACE stmt_list RBRACE
    { { name = $2; params = $4; ret_ty = $7; body = $9; floc = mkloc_start_end $startpos $endpos } }
  | FN IDENT LPAREN param_list RPAREN LBRACE stmt_list RBRACE
    { { name = $2; params = $4; ret_ty = TVoid; body = $7; floc = mkloc_start_end $startpos $endpos } }

param_list:
  | { [] }
  | nonempty_param_list { $1 }

nonempty_param_list:
  | param { [$1] }
  | nonempty_param_list COMMA param { $1 @ [$3] }

param:
  | IDENT COLON ty { ($1, $3) }

extern_decl:
  | EXTERN FN IDENT LPAREN ty_list RPAREN ARROW ty SEMI
    { ($3, $8, $5) }

import_decl:
  | IMPORT IDENT SEMI { $2 }

ty_list:
  | { [] }
  | nonempty_ty_list { $1 }

nonempty_ty_list:
  | ty { [$1] }
  | nonempty_ty_list COMMA ty { $1 @ [$3] }

ty:
  | FLOAT_TY { TFloat }
  | INT_TY { TInt }
  | BOOL_TY { TBool }
  | VOID_TY { TVoid }
  | MATRIX_TY LT INT COMMA INT GT { TMatrix ($3, $5) }
  | VECTOR_TY LT INT GT { TVector ($3) }

stmt_list:
  | { [] }
  | stmt_list stmt { $1 @ [$2] }

stmt:
  | let_stmt { $1 }
  | assign_stmt { $1 }
  | if_stmt { $1 }
  | while_stmt { $1 }
  | for_stmt { $1 }
  | return_stmt { $1 }
  | expr_stmt { $1 }
  | block_stmt { $1 }

let_stmt:
  | LET IDENT COLON ty ASSIGN expr SEMI
    { mkstmt (SLet ($2, Some $4, $6)) $startpos $endpos }
  | LET IDENT ASSIGN expr SEMI
    { mkstmt (SLet ($2, None, $4)) $startpos $endpos }

assign_stmt:
  | IDENT ASSIGN expr SEMI
    { mkstmt (SAssign ($1, $3)) $startpos $endpos }
  | IDENT LBRACKET expr COMMA expr RBRACKET ASSIGN expr SEMI
    { mkstmt (SIndexAssign ($1, $3, $5, $8)) $startpos $endpos }

if_stmt:
  | IF LPAREN expr RPAREN LBRACE stmt_list RBRACE %prec NOELSE
    { mkstmt (SIf ($3, $6, [])) $startpos $endpos }
  | IF LPAREN expr RPAREN LBRACE stmt_list RBRACE ELSE LBRACE stmt_list RBRACE
    { mkstmt (SIf ($3, $6, $10)) $startpos $endpos }

while_stmt:
  | WHILE LPAREN expr RPAREN LBRACE stmt_list RBRACE
    { mkstmt (SWhile ($3, $6)) $startpos $endpos }

for_stmt:
  | FOR IDENT ASSIGN expr TO expr LBRACE stmt_list RBRACE
    { mkstmt (SFor ($2, $4, $6, $8)) $startpos $endpos }

return_stmt:
  | RETURN SEMI
    { mkstmt (SReturn None) $startpos $endpos }
  | RETURN expr SEMI
    { mkstmt (SReturn (Some $2)) $startpos $endpos }

expr_stmt:
  | expr SEMI
    { mkstmt (SExpr $1) $startpos $endpos }

block_stmt:
  | LBRACE stmt_list RBRACE
    { mkstmt (SBlock $2) $startpos $endpos }

expr:
  | INT
    { mkexpr (EInt $1) $startpos $endpos }
  | FLOAT
    { mkexpr (EFloat $1) $startpos $endpos }
  | TRUE
    { mkexpr (EBool true) $startpos $endpos }
  | FALSE
    { mkexpr (EBool false) $startpos $endpos }
  | IDENT
    { mkexpr (EVar $1) $startpos $endpos }
  | IDENT LPAREN arg_list RPAREN
    { mkexpr (ECall ($1, $3)) $startpos $endpos }
  | IDENT LBRACKET expr COMMA expr RBRACKET
    { mkexpr (EIndex ($1, $3, $5)) $startpos $endpos }
  | LBRACKET row_list RBRACKET
    { mkexpr (EMatrixLit $2) $startpos $endpos }
  | LBRACKET expr_list RBRACKET
    { mkexpr (EVectorLit $2) $startpos $endpos }
  | LPAREN ty RPAREN expr %prec UMINUS
    { mkexpr (ECast ($2, $4)) $startpos $endpos }
  | MINUS expr %prec UMINUS
    { mkexpr (EUnaryop (Neg, $2)) $startpos $endpos }
  | NOT expr %prec UNOT
    { mkexpr (EUnaryop (Not, $2)) $startpos $endpos }
  | expr TRANSPOSE %prec TRANSPOSE
    { mkexpr (EUnaryop (Transpose, $1)) $startpos $endpos }
  | expr PLUS expr
    { mkexpr (EBinop (Add, $1, $3)) $startpos $endpos }
  | expr MINUS expr
    { mkexpr (EBinop (Sub, $1, $3)) $startpos $endpos }
  | expr STAR expr
    { mkexpr (EBinop (Mul, $1, $3)) $startpos $endpos }
  | expr SLASH expr
    { mkexpr (EBinop (Div, $1, $3)) $startpos $endpos }
  | expr PERCENT expr
    { mkexpr (EBinop (Mod, $1, $3)) $startpos $endpos }
  | expr POWER expr
    { mkexpr (EBinop (Pow, $1, $3)) $startpos $endpos }
  | expr LT expr
    { mkexpr (EBinop (Lt, $1, $3)) $startpos $endpos }
  | expr LE expr
    { mkexpr (EBinop (Le, $1, $3)) $startpos $endpos }
  | expr GT expr
    { mkexpr (EBinop (Gt, $1, $3)) $startpos $endpos }
  | expr GE expr
    { mkexpr (EBinop (Ge, $1, $3)) $startpos $endpos }
  | expr EQ expr
    { mkexpr (EBinop (Eq, $1, $3)) $startpos $endpos }
  | expr NEQ expr
    { mkexpr (EBinop (Ne, $1, $3)) $startpos $endpos }
  | expr AND expr
    { mkexpr (EBinop (And, $1, $3)) $startpos $endpos }
  | expr OR expr
    { mkexpr (EBinop (Or, $1, $3)) $startpos $endpos }
  | LPAREN expr RPAREN { $2 }

arg_list:
  | { [] }
  | nonempty_arg_list { $1 }

nonempty_arg_list:
  | expr { [$1] }
  | nonempty_arg_list COMMA expr { $1 @ [$3] }

row_list:
  | expr_list SEMI row_list { $1 :: $3 }
  | expr_list { [$1] }

expr_list:
  | nonempty_expr_list { $1 }
  | { [] }

nonempty_expr_list:
  | expr { [$1] }
  | nonempty_expr_list COMMA expr { $1 @ [$3] }

%%
