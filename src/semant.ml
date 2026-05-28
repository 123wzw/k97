open Ast

type env = {
  vars : (string, ty) Hashtbl.t;
  funcs : (string, ty * ty list) Hashtbl.t;
  in_loop : bool;
  in_func : bool;
}

type error =
  | UndeclaredVar of string
  | UndeclaredFunc of string
  | TypeMismatch of ty * ty
  | DuplicateDef of string
  | NotInLoop
  | NotInFunc
  | WrongArity of string * int * int
  | General of string

exception SemantError of error * loc

let error_to_string = function
  | UndeclaredVar name -> Printf.sprintf "Undeclared variable: %s" name
  | UndeclaredFunc name -> Printf.sprintf "Undeclared function: %s" name
  | TypeMismatch (expected, got) ->
    Printf.sprintf "Type mismatch: expected %s, got %s" (string_of_ty expected) (string_of_ty got)
  | DuplicateDef name -> Printf.sprintf "Duplicate definition: %s" name
  | NotInLoop -> "Break/continue not allowed outside loop"
  | NotInFunc -> "Return not allowed outside function"
  | WrongArity (fn, expected, got) ->
    Printf.sprintf "Function %s: expected %d arguments, got %d" fn expected got
  | General msg -> msg

let full_error_message err loc =
  Printf.sprintf "%s: %s" (string_of_loc loc) (error_to_string err)

let create_env () = {
  vars = Hashtbl.create 32;
  funcs = Hashtbl.create 16;
  in_loop = false;
  in_func = false;
}

let register_builtin_funcs env =
  List.iter (fun (name, ret_ty, param_tys) ->
    Hashtbl.replace env.funcs name (ret_ty, param_tys)
  ) [
    ("sin", TFloat, [TFloat]);
    ("cos", TFloat, [TFloat]);
    ("exp", TFloat, [TFloat]);
    ("log", TFloat, [TFloat]);
    ("sqrt", TFloat, [TFloat]);
    ("fabs", TFloat, [TFloat]);
    ("pow", TFloat, [TFloat; TFloat]);
    ("print", TVoid, [TFloat]);
    ("printi", TVoid, [TInt]);
    ("mat_alloc", TMatrix (0,0), [TInt; TInt]);
    ("mat_get", TFloat, [TMatrix(0,0); TInt; TInt; TInt]);
    ("mat_set", TVoid, [TMatrix(0,0); TInt; TInt; TInt; TFloat]);
    ("mat_mul", TMatrix(0,0), [TMatrix(0,0); TInt; TInt; TMatrix(0,0); TInt; TInt]);
    ("mat_add", TMatrix(0,0), [TMatrix(0,0); TInt; TInt; TMatrix(0,0)]);
    ("mat_transpose", TMatrix(0,0), [TMatrix(0,0); TInt; TInt]);
    ("solve", TMatrix(0,0), [TMatrix(0,0); TInt; TMatrix(0,0)]);
    ("mat_solve", TMatrix(0,0), [TMatrix(0,0); TInt; TMatrix(0,0)]);
  ]

let is_numeric = function
  | TFloat | TInt -> true
  | _ -> false

let is_comparable = function
  | TFloat | TInt | TBool -> true
  | _ -> false

let rec check_expr env e =
  match e.edesc with
  | EFloat _ -> TFloat
  | EInt _ -> TInt
  | EBool _ -> TBool
  | EVar name ->
    (try Hashtbl.find env.vars name
     with Not_found -> raise (SemantError (UndeclaredVar name, e.eloc)))
  | EBinop (op, lhs, rhs) ->
    let lt = check_expr env lhs in
    let rt = check_expr env rhs in
    check_binop op lt rt e.eloc
  | EUnaryop (Neg, e') ->
    let t = check_expr env e' in
    if is_numeric t then TFloat
    else raise (SemantError (TypeMismatch (TFloat, t), e.eloc))
  | EUnaryop (Not, e') ->
    let t = check_expr env e' in
    if is_comparable t then TBool
    else raise (SemantError (TypeMismatch (TBool, t), e.eloc))
  | EUnaryop (Transpose, e') ->
    (match check_expr env e' with
     | TMatrix _ as t -> t
     | TVector _ as t -> t
     | t -> raise (SemantError (General (Printf.sprintf "Cannot transpose non-matrix type: %s" (string_of_ty t)), e.eloc)))
  | ECall (fname, args) ->
    (try
       let (ret_ty, param_tys) = Hashtbl.find env.funcs fname in
       if List.length args <> List.length param_tys then
         raise (SemantError (WrongArity (fname, List.length param_tys, List.length args), e.eloc));
       List.iter2 (fun arg expected_ty ->
         let actual_ty = check_expr env arg in
         if not (type_compatible expected_ty actual_ty) then
           raise (SemantError (TypeMismatch (expected_ty, actual_ty), e.eloc))
       ) args param_tys;
       ret_ty
     with Not_found -> raise (SemantError (UndeclaredFunc fname, e.eloc)))
  | EIndex (var_name, i_expr, j_expr) ->
    (let var_ty = check_expr env { edesc = EVar var_name; eloc = e.eloc } in
     let _ = check_expr env i_expr in
     let _ = check_expr env j_expr in
     match var_ty with
     | TMatrix _ -> TFloat
     | TVector _ -> TFloat
     | t -> raise (SemantError (General (Printf.sprintf "Cannot index non-matrix type: %s" (string_of_ty t)), e.eloc)))
  | EMatrixLit rows ->
    (match rows with
     | [] -> TMatrix (0, 0)
     | first :: _ ->
       let cols = List.length first in
       List.iter (fun row ->
         if List.length row <> cols then
           raise (SemantError (General "Matrix rows must have equal length", e.eloc));
         List.iter (fun e' -> ignore (check_expr env e')) row
       ) rows;
       TMatrix (List.length rows, cols))
  | EVectorLit elts ->
    List.iter (fun e' -> ignore (check_expr env e')) elts;
    TVector (List.length elts)
  | ECast (target_ty, e') ->
    let _ = check_expr env e' in
    target_ty

and check_binop op lt rt loc =
  match op with
  | Add | Sub | Mul | Div | Mod ->
    if is_numeric lt && is_numeric rt then TFloat
    else raise (SemantError (TypeMismatch (TFloat, if not (is_numeric lt) then lt else rt), loc))
  | Pow ->
    if is_numeric lt && is_numeric rt then TFloat
    else raise (SemantError (TypeMismatch (TFloat, lt), loc))
  | Lt | Le | Gt | Ge ->
    if is_comparable lt && is_comparable rt then TBool
    else raise (SemantError (TypeMismatch (TFloat, lt), loc))
  | Eq | Ne ->
    TBool
  | And | Or ->
    if is_comparable lt && is_comparable rt then TBool
    else raise (SemantError (TypeMismatch (TBool, lt), loc))

and type_compatible expected actual =
  match expected, actual with
  | TFloat, (TFloat | TInt) -> true
  | TInt, TInt -> true
  | TBool, TBool -> true
  | TMatrix _, TMatrix _ -> true
  | TVector _, TVector _ -> true
  | TMatrix _, TVector _ -> true
  | _, _ -> expected = actual

let rec check_stmt env s =
  match s.sdesc with
  | SLet (name, ty_opt, expr) ->
    let expr_ty = check_expr env expr in
    (match ty_opt with
     | Some ty ->
       if not (type_compatible ty expr_ty) then
         raise (SemantError (TypeMismatch (ty, expr_ty), s.sloc));
       Hashtbl.replace env.vars name ty
     | None ->
       Hashtbl.replace env.vars name expr_ty)
  | SAssign (name, expr) ->
    let expr_ty = check_expr env expr in
    (try
       let var_ty = Hashtbl.find env.vars name in
       if not (type_compatible var_ty expr_ty) then
         raise (SemantError (TypeMismatch (var_ty, expr_ty), s.sloc))
     with Not_found ->
       Hashtbl.replace env.vars name expr_ty)
  | SIndexAssign (var_name, i_expr, j_expr, val_expr) ->
    let _ = check_expr env { edesc = EVar var_name; eloc = s.sloc } in
    let _ = check_expr env i_expr in
    let _ = check_expr env j_expr in
    let val_ty = check_expr env val_expr in
    if val_ty <> TFloat then
      raise (SemantError (TypeMismatch (TFloat, val_ty), s.sloc))
  | SIf (cond, then_body, else_body) ->
    let cond_ty = check_expr env cond in
    if not (is_comparable cond_ty) then
      raise (SemantError (TypeMismatch (TBool, cond_ty), s.sloc));
    List.iter (check_stmt env) then_body;
    List.iter (check_stmt env) else_body
  | SWhile (cond, body) ->
    let cond_ty = check_expr env cond in
    if not (is_comparable cond_ty) then
      raise (SemantError (TypeMismatch (TBool, cond_ty), s.sloc));
    let env' = { env with in_loop = true } in
    List.iter (check_stmt env') body
  | SFor (var, start_expr, end_expr, body) ->
    let start_ty = check_expr env start_expr in
    let end_ty = check_expr env end_expr in
    if not (is_numeric start_ty) then
      raise (SemantError (TypeMismatch (TInt, start_ty), s.sloc));
    if not (is_numeric end_ty) then
      raise (SemantError (TypeMismatch (TInt, end_ty), s.sloc));
    Hashtbl.replace env.vars var TInt;
    let env' = { env with in_loop = true } in
    List.iter (check_stmt env') body
  | SReturn None ->
    if not env.in_func then raise (SemantError (NotInFunc, s.sloc))
  | SReturn (Some expr) ->
    if not env.in_func then raise (SemantError (NotInFunc, s.sloc));
    ignore (check_expr env expr)
  | SExpr expr ->
    ignore (check_expr env expr)
  | SBlock stmts ->
    List.iter (check_stmt env) stmts

let check_func env func_def =
  let func_env = { env with in_func = true } in
  List.iter (fun (name, ty) ->
    Hashtbl.replace func_env.vars name ty
  ) func_def.params;
  List.iter (check_stmt func_env) func_def.body

let check_program prog =
  let env = create_env () in
  register_builtin_funcs env;
  let func_names = Hashtbl.create 8 in
  List.iter (function
    | DFunc func_def ->
      if Hashtbl.mem func_names func_def.name then
        raise (SemantError (DuplicateDef func_def.name, func_def.floc));
      Hashtbl.replace func_names func_def.name true;
      Hashtbl.replace env.funcs func_def.name (func_def.ret_ty, List.map snd func_def.params)
    | DExtern (name, ret_ty, param_tys) ->
      Hashtbl.replace env.funcs name (ret_ty, param_tys)
    | DImport _ -> ()
  ) prog;
  List.iter (function
    | DFunc func_def -> check_func env func_def
    | _ -> ()
  ) prog;
  env

let check_program_or_warn prog =
  try
    ignore (check_program prog);
    []
  with SemantError (err, loc) ->
    [full_error_message err loc]
