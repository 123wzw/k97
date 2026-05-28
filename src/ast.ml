type loc = {
  filename : string;
  line : int;
  col : int;
}

let dummy_loc = { filename = ""; line = 0; col = 0 }

let make_loc filename line col = { filename; line; col }

let loc_of_position pos =
  {
    filename = pos.Lexing.pos_fname;
    line = pos.Lexing.pos_lnum;
    col = pos.Lexing.pos_cnum - pos.Lexing.pos_bol;
  }

type ty =
  | TFloat
  | TInt
  | TBool
  | TVoid
  | TMatrix of int * int
  | TVector of int
  | TFunc of ty * ty list

type binop =
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | Pow
  | Lt
  | Le
  | Gt
  | Ge
  | Eq
  | Ne
  | And
  | Or

type unaryop =
  | Neg
  | Not
  | Transpose

type expr_desc =
  | EFloat of float
  | EInt of int
  | EBool of bool
  | EVar of string
  | EBinop of binop * expr * expr
  | EUnaryop of unaryop * expr
  | ECall of string * expr list
  | EIndex of string * expr * expr
  | EMatrixLit of expr list list
  | EVectorLit of expr list
  | ECast of ty * expr

and expr = {
  edesc : expr_desc;
  eloc : loc;
}

type stmt_desc =
  | SLet of string * ty option * expr
  | SAssign of string * expr
  | SIndexAssign of string * expr * expr * expr
  | SIf of expr * stmt list * stmt list
  | SWhile of expr * stmt list
  | SFor of string * expr * expr * stmt list
  | SReturn of expr option
  | SExpr of expr
  | SBlock of stmt list

and stmt = {
  sdesc : stmt_desc;
  sloc : loc;
}

type func_def = {
  name : string;
  params : (string * ty) list;
  ret_ty : ty;
  body : stmt list;
  floc : loc;
}

type decl =
  | DFunc of func_def
  | DExtern of string * ty * ty list
  | DImport of string

type program = decl list

let rec ty_of_expr e =
  match e.edesc with
  | EFloat _ -> Some TFloat
  | EInt _ -> Some TInt
  | EBool _ -> Some TBool
  | EBinop (Add, _, _) | EBinop (Sub, _, _) | EBinop (Mul, _, _) | EBinop (Div, _, _) ->
    Some TFloat
  | EBinop (Pow, _, _) -> Some TFloat
  | EBinop _ -> Some TBool
  | EUnaryop (Neg, _) -> Some TFloat
  | EUnaryop (Not, _) -> Some TBool
  | EUnaryop (Transpose, _) -> None
  | ECall ("sin" | "cos" | "exp" | "log" | "sqrt" | "fabs" | "pow", _) -> Some TFloat
  | ECall ("mat_alloc" | "mat_mul" | "mat_add" | "mat_transpose" | "solve" | "mat_solve", _) ->
    Some (TMatrix (0, 0))
  | ECall ("mat_get", _) -> Some TFloat
  | ECall ("print" | "printi", _) -> Some TVoid
  | ECall _ -> None
  | EVar _ -> None
  | EIndex _ -> Some TFloat
  | EMatrixLit _ -> Some (TMatrix (0, 0))
  | EVectorLit _ -> Some (TVector 0)
  | ECast (ty, _) -> Some ty

let string_of_ty = function
  | TFloat -> "float"
  | TInt -> "int"
  | TBool -> "bool"
  | TVoid -> "void"
  | TMatrix (r, c) -> Printf.sprintf "matrix<%d,%d>" r c
  | TVector n -> Printf.sprintf "vector<%d>" n
  | TFunc (ret, args) ->
    Printf.sprintf "(%s) -> %s"
      (String.concat ", " (List.map string_of_ty args))
      (string_of_ty ret)

let string_of_binop = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "%"
  | Pow -> "**"
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | Eq -> "=="
  | Ne -> "!="
  | And -> "&&"
  | Or -> "||"

let string_of_unaryop = function
  | Neg -> "-"
  | Not -> "!"
  | Transpose -> "T"

let rec string_of_expr e =
  match e.edesc with
  | EFloat f -> string_of_float f
  | EInt i -> string_of_int i
  | EBool b -> string_of_bool b
  | EVar s -> s
  | EBinop (op, l, r) ->
    Printf.sprintf "(%s %s %s)" (string_of_expr l) (string_of_binop op) (string_of_expr r)
  | EUnaryop (op, e) ->
    Printf.sprintf "(%s %s)" (string_of_unaryop op) (string_of_expr e)
  | ECall (fn, args) ->
    Printf.sprintf "%s(%s)" fn (String.concat ", " (List.map string_of_expr args))
  | EIndex (v, i, j) ->
    Printf.sprintf "%s[%s, %s]" v (string_of_expr i) (string_of_expr j)
  | EMatrixLit rows ->
    let row_strs = List.map (fun row ->
      "[" ^ String.concat ", " (List.map string_of_expr row) ^ "]") rows in
    "[" ^ String.concat "; " row_strs ^ "]"
  | EVectorLit elts ->
    "[" ^ String.concat ", " (List.map string_of_expr elts) ^ "]"
  | ECast (ty, e) ->
    Printf.sprintf "(%s)(%s)" (string_of_ty ty) (string_of_expr e)

let rec string_of_stmt s =
  match s.sdesc with
  | SLet (name, None, e) -> Printf.sprintf "let %s = %s;" name (string_of_expr e)
  | SLet (name, Some ty, e) -> Printf.sprintf "let %s: %s = %s;" name (string_of_ty ty) (string_of_expr e)
  | SAssign (name, e) -> Printf.sprintf "%s = %s;" name (string_of_expr e)
  | SIndexAssign (name, i, j, e) ->
    Printf.sprintf "%s[%s, %s] = %s;" name (string_of_expr i) (string_of_expr j) (string_of_expr e)
  | SIf (cond, then_body, []) ->
    Printf.sprintf "if (%s) { ... }" (string_of_expr cond)
  | SIf (cond, then_body, else_body) ->
    Printf.sprintf "if (%s) { ... } else { ... }" (string_of_expr cond)
  | SWhile (cond, body) ->
    Printf.sprintf "while (%s) { ... }" (string_of_expr cond)
  | SFor (var, start, end_, body) ->
    Printf.sprintf "for %s = %s to %s { ... }" var (string_of_expr start) (string_of_expr end_)
  | SReturn None -> "return;"
  | SReturn (Some e) -> Printf.sprintf "return %s;" (string_of_expr e)
  | SExpr e -> Printf.sprintf "%s;" (string_of_expr e)
  | SBlock stmts -> "{ ... }"

let string_of_loc loc =
  if loc.filename = "" then
    Printf.sprintf "line %d, col %d" loc.line loc.col
  else
    Printf.sprintf "%s: line %d, col %d" loc.filename loc.line loc.col
