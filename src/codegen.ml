open Llvm
open Ast

type scope_entry =
  | VarBinding of string * llvalue option
  | ScopeMarker

type debug_env = {
  dibuilder : llmemory option;
  difile : llmetadata option;
  dicompileunit : llmetadata option;
  current_disubprogram : llmetadata option;
  current_scope : llmetadata option ref;
  generate_debug : bool;
  filename : string;
}

type codegen_env = {
  module_ : llmodule;
  builder : llbuilder;
  named_values : (string, llvalue) Hashtbl.t;
  named_meta : (string, llvalue) Hashtbl.t;
  current_function : llvalue option;
  scope_stack : scope_entry list ref;
  debug : debug_env;
}

let double_type = double_type
let i32_type = i32_type
let i1_type = i1_type
let void_type = void_type
let i8_type = i8_type
let ptr_type ty = pointer_type ty

let ty_to_llvm = function
  | TFloat -> double_type
  | TInt -> i32_type
  | TBool -> i1_type
  | TVoid -> void_type
  | TMatrix _ -> ptr_type double_type
  | TVector _ -> ptr_type double_type
  | TFunc (ret, _) -> ty_to_llvm ret

let md_kind_dbg =
  let ctx = global_context () in
  get_md_kind_id ctx "dbg"

let create_env ?(debug_info=false) () =
  let module_ = create_module "numl" in
  let builder = create_builder () in
  let debug =
    if debug_info then
      { dibuilder = None;
        difile = None;
        dicompileunit = None;
        current_disubprogram = None;
        current_scope = ref None;
        generate_debug = true;
        filename = "" }
    else
      { dibuilder = None;
        difile = None;
        dicompileunit = None;
        current_disubprogram = None;
        current_scope = ref None;
        generate_debug = false;
        filename = "" }
  in
  { module_; builder;
    named_values = Hashtbl.create 64;
    named_meta = Hashtbl.create 32;
    current_function = None;
    scope_stack = ref [];
    debug }

let init_debug_info env filename =
  if not env.debug.generate_debug then env
  else
    let ctx = module_context env.module_ in
    let dir = Sys.getcwd () in
    let file_md = mdnode ctx [| mdstring ctx filename; mdstring ctx dir |] in
    let producer_md = mdstring ctx "numl compiler" in
    let lang_md = const_int i32_type 12 in
    let cu_md =
      mdnode ctx [|
        const_int i32_type (1 lsl 24);
        file_md;
        producer_md;
        const_int i1_type 0;
        mdstring ctx "";
        const_int i32_type 0;
        mdstring ctx "";
        const_int i32_type 0;
        mdstring ctx "";
        mdstring ctx "";
        const_int i1_type 0;
        const_int i1_type 0;
        const_int i32_type 0;
      |]
    in
    { env with debug = { env.debug with
                        difile = Some file_md;
                        dicompileunit = Some cu_md;
                        current_scope := Some cu_md;
                        filename } }

let set_debug_loc env loc instr =
  if env.debug.generate_debug then begin
    let ctx = module_context env.module_ in
    let line = const_int i32_type (max loc.line 1) in
    let col = const_int i32_type (max loc.col 0) in
    let scope = match !(env.debug.current_scope) with
      | Some s -> s
      | None ->
        match env.debug.dicompileunit with
        | Some cu -> cu
        | None -> mdnode ctx [||]
    in
    let loc_md = mdnode ctx [| line; col; scope; mdnode ctx [||] |] in
    set_metadata instr loc_md md_kind_dbg
  end

let set_debug_loc_last_instr env loc =
  if env.debug.generate_debug then begin
    match Llvm.insertion_block env.builder |> Llvm.instr_end with
    | Some instr ->
      set_debug_loc env loc instr
    | None -> ()
  end

let clear_debug_loc env =
  ()

let with_debug_loc env loc f =
  let result = f () in
  if env.debug.generate_debug then
    set_debug_loc_last_instr env loc;
  result

let set_current_debug_loc env loc =
  if env.debug.generate_debug then
    ()

let create_debug_function env func_def dispatcher =
  if not env.debug.generate_debug then None
  else
    match env.debug.difile, env.debug.dicompileunit with
    | Some file_md, Some cu_md ->
      let ctx = module_context env.module_ in
      let name_md = mdstring ctx func_def.name in
      let linkage_md = mdstring ctx func_def.name in
      let line_md = const_int i32_type func_def.floc.line in
      let scope_line_md = const_int i32_type func_def.floc.line in
      let flags_md = const_int i32_type 0 in
      let optimized_md = const_int i1_type 0 in
      let is_local_md = const_int i1_type 0 in
      let is_definition_md = const_int i1_type 1 in

      let param_types =
        Array.of_list (List.map (fun (_, ty) -> ty_to_llvm ty) func_def.params)
      in
      let fn_ty = function_type (ty_to_llvm func_def.ret_ty) param_types in

      let type_md = mdnode ctx [|
        const_int i32_type 0;
        file_md;
        mdstring ctx "void";
        const_int i32_type 0;
        const_int i32_type 0;
        const_int i32_type 0;
        const_int i32_type 0;
        const_int i32_type 0;
      |] in

      let sp_md = mdnode ctx [|
        const_int i32_type ((46 lsl 16) lor 0x100);
        file_md;
        cu_md;
        name_md;
        linkage_md;
        file_md;
        line_md;
        type_md;
        is_local_md;
        is_definition_md;
        scope_line_md;
        flags_md;
        optimized_md;
      |] in

      set_subprogram dispatcher sp_md;
      env.debug.current_scope := Some sp_md;
      Some sp_md
    | _ -> None

let create_debug_variable env name var_alloca loc param_idx ditype =
  if not env.debug.generate_debug then ()
  else
    match env.debug.difile, env.debug.current_disubprogram with
    | Some file_md, Some sp_md ->
      let ctx = module_context env.module_ in
      let name_md = mdstring ctx name in
      let line_md = const_int i32_type loc.line in
      let scope_md = sp_md in
      let align_md = const_int i32_type 0 in
      let argno_md = const_int i32_type (if param_idx >= 0 then param_idx + 1 else 0) in
      let local_flags_md = const_int i1_type 1 in

      let var_tag = if param_idx >= 0 then 0x35 else 0x34 in
      let var_md = mdnode ctx [|
        const_int i32_type ((var_tag lsl 16) lor 0x100);
        file_md;
        scope_md;
        name_md;
        file_md;
        line_md;
        ditype;
        local_flags_md;
        const_int i32_type 0;
        align_md;
        argno_md;
      |] in

      let expr_md = mdnode ctx [| const_int i64_type 0L |] in
      let loc_md = mdnode ctx [|
        const_int i32_type loc.line;
        const_int i32_type loc.col;
        scope_md;
        const_null (ptr_type i8_type);
      |] in

      let declare_fn =
        match lookup_function "llvm.dbg.declare" env.module_ with
        | Some f -> f
        | None ->
          let declare_ty = function_type void_type [|
            ptr_type i8_type;
            ptr_type i8_type;
            ptr_type i8_type;
          |] in
          declare_function "llvm.dbg.declare" declare_ty env.module_
      in

      let var_alloca_i8 = const_bitcast var_alloca (ptr_type i8_type) in
      let var_md_i8 = const_bitcast (const_pointer_null (ptr_type double_type)) (ptr_type i8_type) in
      let expr_md_i8 = const_bitcast (const_pointer_null (ptr_type double_type)) (ptr_type i8_type) in

      let call = build_call declare_fn [| var_alloca_i8; var_md_i8; expr_md_i8 |] "" env.builder in
      set_metadata call loc_md md_kind_dbg
    | _ -> ()

let create_entry_block_alloca env name ty =
  let fn = match env.current_function with Some f -> f | None -> assert false in
  let entry_bb = entry_block fn in
  let old_bb = insertion_block env.builder in
  (match instr_begin entry_bb with
   | Some i -> position_before i env.builder
   | None -> position_at_end entry_bb env.builder);
  let alloca = build_alloca ty name env.builder in
  position_at_end old_bb env.builder;
  alloca

let get_var env name =
  try
    let alloca = Hashtbl.find env.named_values name in
    build_load alloca name env.builder
  with Not_found ->
    Printf.eprintf "Error: unknown variable '%s'\n" name;
    const_float double_type 0.0

let get_var_alloca env name =
  Hashtbl.find env.named_values name

let set_var env name val_ =
  try
    let alloca = Hashtbl.find env.named_values name in
    ignore (build_store val_ alloca env.builder)
  with Not_found ->
    Printf.eprintf "Error: unknown variable '%s' for assignment\n" name

let push_scope env =
  env.scope_stack := ScopeMarker :: !(env.scope_stack)

let pop_scope env =
  let rec pop_until_marker stk =
    match stk with
    | [] -> []
    | ScopeMarker :: rest -> rest
    | VarBinding (name, old_val) :: rest ->
      (match old_val with
       | Some v -> Hashtbl.replace env.named_values name v
       | None -> Hashtbl.remove env.named_values name);
      pop_until_marker rest
  in
  env.scope_stack := pop_until_marker !(env.scope_stack)

let push_var_scope env name =
  let old = try Some (Hashtbl.find env.named_values name) with Not_found -> None in
  env.scope_stack := VarBinding (name, old) :: !(env.scope_stack)

let declare_extern env name ret_ty param_tys =
  let llvm_ret = ty_to_llvm ret_ty in
  let llvm_params = List.map ty_to_llvm param_tys in
  let fn_type = function_type llvm_ret (Array.of_list llvm_params) in
  let fn = declare_function name fn_type env.module_ in
  fn

let declare_printf env =
  let printf_type = function_type i32_type [| ptr_type i8_type |] in
  ignore (declare_function "printf" printf_type env.module_)

let declare_math_funcs env =
  let declare_one name =
    let fn_type = function_type double_type [| double_type |] in
    ignore (declare_function name fn_type env.module_)
  in
  List.iter declare_one ["sin"; "cos"; "exp"; "log"; "sqrt"; "fabs"; "pow"];
  let printf_type = function_type i32_type [| ptr_type i8_type |] in
  ignore (declare_function "printf" printf_type env.module_);
  let malloc_type = function_type (ptr_type i8_type) [| i32_type |] in
  ignore (declare_function "malloc" malloc_type env.module_);
  let free_type = function_type void_type [| ptr_type i8_type |] in
  ignore (declare_function "free" free_type env.module_)

let declare_matrix_funcs env =
  let mat_alloc_type = function_type (ptr_type double_type) [| i32_type; i32_type |] in
  ignore (declare_function "numl_matrix_alloc" mat_alloc_type env.module_);
  let mat_free_type = function_type void_type [| ptr_type double_type |] in
  ignore (declare_function "numl_matrix_free" mat_free_type env.module_);
  let mat_get_type = function_type double_type [| ptr_type double_type; i32_type; i32_type; i32_type |] in
  ignore (declare_function "numl_matrix_get" mat_get_type env.module_);
  let mat_set_type = function_type void_type [| ptr_type double_type; i32_type; i32_type; i32_type; double_type |] in
  ignore (declare_function "numl_matrix_set" mat_set_type env.module_);
  let mat_mul_type = function_type (ptr_type double_type) [| ptr_type double_type; i32_type; i32_type; ptr_type double_type; i32_type; i32_type |] in
  ignore (declare_function "numl_matrix_mul" mat_mul_type env.module_);
  let mat_add_type = function_type (ptr_type double_type) [| ptr_type double_type; i32_type; i32_type; ptr_type double_type |] in
  ignore (declare_function "numl_matrix_add" mat_add_type env.module_);
  let mat_transpose_type = function_type (ptr_type double_type) [| ptr_type double_type; i32_type; i32_type |] in
  ignore (declare_function "numl_matrix_transpose" mat_transpose_type env.module_);
  let mat_solve_type = function_type (ptr_type double_type) [| ptr_type double_type; i32_type; ptr_type double_type |] in
  ignore (declare_function "numl_matrix_solve" mat_solve_type env.module_)

let rec codegen_expr env e =
  set_current_debug_loc env e.eloc;
  let result =
    match e.edesc with
    | EFloat f ->
      const_float double_type f

    | EInt i ->
      const_int i32_type i

    | EBool b ->
      const_int i1_type (if b then 1 else 0)

    | EVar name ->
      let v = get_var env name in
      set_debug_loc_last_instr env e.eloc;
      v

    | EBinop (op, lhs, rhs) ->
      let l = codegen_expr env lhs in
      let r = codegen_expr env rhs in
      let is_float = match Ast.ty_of_expr lhs, Ast.ty_of_expr rhs with
        | Some TFloat, _ | _, Some TFloat -> true
        | _ -> false
      in
      let v = codegen_binop env op l r is_float in
      set_debug_loc_last_instr env e.eloc;
      v

    | EUnaryop (Neg, e') ->
      let v = codegen_expr env e' in
      let zero = const_float double_type 0.0 in
      let v' = build_fsub zero v "negtmp" env.builder in
      set_debug_loc_last_instr env e.eloc;
      v'

    | EUnaryop (Not, e') ->
      let v = codegen_expr env e' in
      let v' = build_not v "nottmp" env.builder in
      set_debug_loc_last_instr env e.eloc;
      v'

    | EUnaryop (Transpose, e') ->
      (match e'.edesc with
       | EVar name ->
         (try
            let mat = get_var env name in
            let rows_val = (try Hashtbl.find env.named_meta (name ^ ".__rows") with Not_found -> const_int i32_type 0) in
            let cols_val = (try Hashtbl.find env.named_meta (name ^ ".__cols") with Not_found -> const_int i32_type 0) in
            let fn = lookup_function "numl_matrix_transpose" env.module_ |> Option.get in
            let v = build_call fn [| mat; rows_val; cols_val |] "transp" env.builder in
            set_debug_loc_last_instr env e.eloc;
            v
          with _ ->
            Printf.eprintf "Error: cannot transpose non-matrix\n";
            const_float double_type 0.0)
       | _ ->
         Printf.eprintf "Error: transpose only supported on variables\n";
         const_float double_type 0.0)

    | ECall (fname, args) ->
      let arg_vals = List.map (codegen_expr env) args in
      let v = codegen_call env fname arg_vals in
      set_debug_loc_last_instr env e.eloc;
      v

    | EIndex (var_name, i_expr, j_expr) ->
      let mat = get_var env var_name in
      let i_val = codegen_expr env i_expr in
      let j_val = codegen_expr env j_expr in
      let rows_val = (try Hashtbl.find env.named_meta (var_name ^ ".__rows") with Not_found -> const_int i32_type 1) in
      let fn = lookup_function "numl_matrix_get" env.module_ |> Option.get in
      let v = build_call fn [| mat; rows_val; i_val; j_val |] "matget" env.builder in
      set_debug_loc_last_instr env e.eloc;
      v

    | EMatrixLit rows ->
      let num_rows = List.length rows in
      let num_cols = if num_rows > 0 then List.length (List.hd rows) else 0 in
      let alloc_fn = lookup_function "numl_matrix_alloc" env.module_ |> Option.get in
      let mat = build_call alloc_fn [| const_int i32_type num_rows; const_int i32_type num_cols |] "matalloc" env.builder in
      let set_fn = lookup_function "numl_matrix_set" env.module_ |> Option.get in
      List.iteri (fun i row ->
        List.iteri (fun j expr ->
          let val_ = codegen_expr env expr in
          ignore (build_call set_fn [| mat; const_int i32_type num_rows; const_int i32_type i; const_int i32_type j; val_ |] "" env.builder)
        ) row
      ) rows;
      set_debug_loc_last_instr env e.eloc;
      mat

    | EVectorLit elts ->
      let n = List.length elts in
      let alloc_fn = lookup_function "numl_matrix_alloc" env.module_ |> Option.get in
      let vec = build_call alloc_fn [| const_int i32_type n; const_int i32_type 1 |] "vecalloc" env.builder in
      let set_fn = lookup_function "numl_matrix_set" env.module_ |> Option.get in
      List.iteri (fun i expr ->
        let val_ = codegen_expr env expr in
        ignore (build_call set_fn [| vec; const_int i32_type n; const_int i32_type i; const_int i32_type 0; val_ |] "" env.builder)
      ) elts;
      set_debug_loc_last_instr env e.eloc;
      vec

    | ECast (TFloat, e') ->
      let v = codegen_expr env e' in
      let v' = build_sitofp v double_type "castfp" env.builder in
      set_debug_loc_last_instr env e.eloc;
      v'

    | ECast (TInt, e') ->
      let v = codegen_expr env e' in
      let v' = build_fptosi v i32_type "castint" env.builder in
      set_debug_loc_last_instr env e.eloc;
      v'

    | ECast (_, e') ->
      codegen_expr env e'
  in
  result

and codegen_binop env op l r is_float =
  match op with
  | Add -> if is_float then build_fadd l r "addtmp" env.builder
           else build_add l r "addtmp" env.builder
  | Sub -> if is_float then build_fsub l r "subtmp" env.builder
           else build_sub l r "subtmp" env.builder
  | Mul -> if is_float then build_fmul l r "multmp" env.builder
           else build_mul l r "multmp" env.builder
  | Div -> if is_float then build_fdiv l r "divtmp" env.builder
           else build_sdiv l r "divtmp" env.builder
  | Mod -> if is_float then build_frem l r "modtmp" env.builder
           else build_srem l r "modtmp" env.builder
  | Pow ->
    let fn = lookup_function "pow" env.module_ |> Option.get in
    build_call fn [| l; r |] "powtmp" env.builder
  | Lt -> if is_float then
            let cmp = build_fcmp Fcmp.Olt l r "cmptmp" env.builder in
            build_zext cmp i32_type "booltmp" env.builder
          else build_icmp Icmp.Slt l r "cmptmp" env.builder
  | Le -> if is_float then
            let cmp = build_fcmp Fcmp.Ole l r "cmptmp" env.builder in
            build_zext cmp i32_type "booltmp" env.builder
          else build_icmp Icmp.Sle l r "cmptmp" env.builder
  | Gt -> if is_float then
            let cmp = build_fcmp Fcmp.Ogt l r "cmptmp" env.builder in
            build_zext cmp i32_type "booltmp" env.builder
          else build_icmp Icmp.Sgt l r "cmptmp" env.builder
  | Ge -> if is_float then
            let cmp = build_fcmp Fcmp.Oge l r "cmptmp" env.builder in
            build_zext cmp i32_type "booltmp" env.builder
          else build_icmp Icmp.Sge l r "cmptmp" env.builder
  | Eq -> if is_float then
            let cmp = build_fcmp Fcmp.Oeq l r "cmptmp" env.builder in
            build_zext cmp i32_type "booltmp" env.builder
          else build_icmp Icmp.Eq l r "cmptmp" env.builder
  | Ne -> if is_float then
            let cmp = build_fcmp Fcmp.One l r "cmptmp" env.builder in
            build_zext cmp i32_type "booltmp" env.builder
          else build_icmp Icmp.Ne l r "cmptmp" env.builder
  | And ->
    let l_bool = build_icmp Icmp.Ne l (const_int i32_type 0) "lbool" env.builder in
    let r_bool = build_icmp Icmp.Ne r (const_int i32_type 0) "rbool" env.builder in
    let and_val = build_and l_bool r_bool "andtmp" env.builder in
    build_zext and_val i32_type "boolres" env.builder
  | Or ->
    let l_bool = build_icmp Icmp.Ne l (const_int i32_type 0) "lbool" env.builder in
    let r_bool = build_icmp Icmp.Ne r (const_int i32_type 0) "rbool" env.builder in
    let or_val = build_or l_bool r_bool "ortmp" env.builder in
    build_zext or_val i32_type "boolres" env.builder

and codegen_call env fname arg_vals =
  match fname with
  | "sin" | "cos" | "exp" | "log" | "sqrt" | "fabs" ->
    (match lookup_function fname env.module_ with
     | Some fn -> build_call fn (Array.of_list arg_vals) "calltmp" env.builder
     | None ->
       Printf.eprintf "Error: unknown function '%s'\n" fname;
       const_float double_type 0.0)
  | "print" ->
    (match arg_vals with
     | [val_] ->
       let fmt = build_global_stringptr "%f\n" "fmt" env.builder in
       let printf_fn = lookup_function "printf" env.module_ |> Option.get in
       ignore (build_call printf_fn [| fmt; val_ |] "" env.builder);
       const_int i32_type 0
     | _ ->
       Printf.eprintf "Error: print expects 1 argument\n";
       const_int i32_type 0)
  | "printi" ->
    (match arg_vals with
     | [val_] ->
       let fmt = build_global_stringptr "%d\n" "fmti" env.builder in
       let printf_fn = lookup_function "printf" env.module_ |> Option.get in
       ignore (build_call printf_fn [| fmt; val_ |] "" env.builder);
       const_int i32_type 0
     | _ ->
       Printf.eprintf "Error: printi expects 1 argument\n";
       const_int i32_type 0)
  | "mat_alloc" ->
    (match arg_vals with
     | [rows; cols] ->
       let fn = lookup_function "numl_matrix_alloc" env.module_ |> Option.get in
       build_call fn [| rows; cols |] "matalloc" env.builder
     | _ -> const_null (ptr_type double_type))
  | "mat_get" ->
    (match arg_vals with
     | [mat; rows; i; j] ->
       let fn = lookup_function "numl_matrix_get" env.module_ |> Option.get in
       build_call fn [| mat; rows; i; j |] "matget" env.builder
     | _ -> const_float double_type 0.0)
  | "mat_set" ->
    (match arg_vals with
     | [mat; rows; i; j; val_] ->
       let fn = lookup_function "numl_matrix_set" env.module_ |> Option.get in
       ignore (build_call fn [| mat; rows; i; j; val_ |] "" env.builder);
       const_int i32_type 0
     | _ -> const_int i32_type 0)
  | "mat_mul" ->
    (match arg_vals with
     | [a; ra; ca; b; rb; cb] ->
       let fn = lookup_function "numl_matrix_mul" env.module_ |> Option.get in
       build_call fn [| a; ra; ca; b; rb; cb |] "matmul" env.builder
     | _ -> const_null (ptr_type double_type))
  | "mat_add" ->
    (match arg_vals with
     | [a; rows; cols; b] ->
       let fn = lookup_function "numl_matrix_add" env.module_ |> Option.get in
       build_call fn [| a; rows; cols; b |] "matadd" env.builder
     | _ -> const_null (ptr_type double_type))
  | "mat_transpose" ->
    (match arg_vals with
     | [a; rows; cols] ->
       let fn = lookup_function "numl_matrix_transpose" env.module_ |> Option.get in
       build_call fn [| a; rows; cols |] "mattrans" env.builder
     | _ -> const_null (ptr_type double_type))
  | "solve" | "mat_solve" ->
    (match arg_vals with
     | [a; n; b] ->
       let fn = lookup_function "numl_matrix_solve" env.module_ |> Option.get in
       build_call fn [| a; n; b |] "solve" env.builder
     | _ -> const_null (ptr_type double_type))
  | _ ->
    (match lookup_function fname env.module_ with
     | Some fn ->
       build_call fn (Array.of_list arg_vals) "calltmp" env.builder
     | None ->
       Printf.eprintf "Error: unknown function '%s'\n" fname;
       const_float double_type 0.0)

let rec codegen_stmt env s =
  set_current_debug_loc env s.sloc;
  let result =
    match s.sdesc with
    | SLet (name, ty, expr) ->
      let val_ = codegen_expr env expr in
      let alloca_ty = match ty with
        | Some (TMatrix _) | Some (TVector _) -> ptr_type double_type
        | Some TFloat -> double_type
        | Some TInt -> i32_type
        | Some TBool -> i1_type
        | None ->
          (match Ast.ty_of_expr expr with
           | Some TFloat -> double_type
           | Some TInt -> i32_type
           | Some TBool -> i1_type
           | Some (TMatrix _) | Some (TVector _) -> ptr_type double_type
           | _ -> double_type)
        | _ -> double_type
      in
      push_var_scope env name;
      let alloca = create_entry_block_alloca env name alloca_ty in
      ignore (build_store val_ alloca env.builder);
      Hashtbl.replace env.named_values name alloca;
      (match ty with
       | Some (TMatrix (rows, cols)) ->
         Hashtbl.replace env.named_meta (name ^ ".__rows") (const_int i32_type rows);
         Hashtbl.replace env.named_meta (name ^ ".__cols") (const_int i32_type cols)
       | Some (TVector n) ->
         Hashtbl.replace env.named_meta (name ^ ".__rows") (const_int i32_type n);
         Hashtbl.replace env.named_meta (name ^ ".__cols") (const_int i32_type 1)
       | _ -> ());
      if env.debug.generate_debug then
        create_debug_variable env name alloca s.sloc (-1)
          (mdnode (module_context env.module_) [||]);
      set_debug_loc_last_instr env s.sloc;
      val_

    | SAssign (name, expr) ->
      let val_ = codegen_expr env expr in
      set_var env name val_;
      set_debug_loc_last_instr env s.sloc;
      val_

    | SIndexAssign (var_name, i_expr, j_expr, val_expr) ->
      let mat = get_var env var_name in
      let i_val = codegen_expr env i_expr in
      let j_val = codegen_expr env j_expr in
      let val_ = codegen_expr env val_expr in
      let rows_val = (try Hashtbl.find env.named_meta (var_name ^ ".__rows") with Not_found -> const_int i32_type 1) in
      let fn = lookup_function "numl_matrix_set" env.module_ |> Option.get in
      ignore (build_call fn [| mat; rows_val; i_val; j_val; val_ |] "" env.builder);
      set_debug_loc_last_instr env s.sloc;
      val_

    | SIf (cond, then_body, else_body) ->
      let cond_val = codegen_expr env cond in
      let cond_bool = build_icmp Icmp.Ne cond_val (const_int i32_type 0) "ifcond" env.builder in
      let the_function = match env.current_function with Some f -> f | None -> assert false in
      let then_bb = append_block env.module_ "then" the_function in
      let else_bb = append_block env.module_ "else" the_function in
      let merge_bb = append_block env.module_ "ifmerge" the_function in
      ignore (build_cond_br cond_bool then_bb else_bb env.builder);

      Llvm.position_at_end then_bb env.builder;
      push_scope env;
      List.iter (codegen_stmt env) then_body;
      pop_scope env;
      (match block_terminator (insertion_block env.builder) with
       | None -> ignore (build_br merge_bb env.builder)
       | Some _ -> ());

      Llvm.position_at_end else_bb env.builder;
      push_scope env;
      List.iter (codegen_stmt env) else_body;
      pop_scope env;
      (match block_terminator (insertion_block env.builder) with
       | None -> ignore (build_br merge_bb env.builder)
       | Some _ -> ());

      Llvm.position_at_end merge_bb env.builder;
      set_debug_loc_last_instr env s.sloc;
      const_int i32_type 0

    | SWhile (cond, body) ->
      let the_function = match env.current_function with Some f -> f | None -> assert false in
      let cond_bb = append_block env.module_ "whilecond" the_function in
      let body_bb = append_block env.module_ "whilebody" the_function in
      let after_bb = append_block env.module_ "whileafter" the_function in

      ignore (build_br cond_bb env.builder);

      Llvm.position_at_end cond_bb env.builder;
      let cond_val = codegen_expr env cond in
      let cond_bool = build_icmp Icmp.Ne cond_val (const_int i32_type 0) "whilecond" env.builder in
      ignore (build_cond_br cond_bool body_bb after_bb env.builder);

      Llvm.position_at_end body_bb env.builder;
      push_scope env;
      List.iter (codegen_stmt env) body;
      pop_scope env;
      (match block_terminator (insertion_block env.builder) with
       | None -> ignore (build_br cond_bb env.builder)
       | Some _ -> ());

      Llvm.position_at_end after_bb env.builder;
      set_debug_loc_last_instr env s.sloc;
      const_int i32_type 0

    | SFor (var, start_expr, end_expr, body) ->
      let the_function = match env.current_function with Some f -> f | None -> assert false in
      let start_val = codegen_expr env start_expr in
      let end_val = codegen_expr env end_expr in

      push_var_scope env var;
      let var_alloca = create_entry_block_alloca env var i32_type in
      ignore (build_store start_val var_alloca env.builder);
      Hashtbl.replace env.named_values var var_alloca;
      if env.debug.generate_debug then
        create_debug_variable env var var_alloca s.sloc (-1)
          (mdnode (module_context env.module_) [||]);

      let cond_bb = append_block env.module_ "forcond" the_function in
      let body_bb = append_block env.module_ "forbody" the_function in
      let after_bb = append_block env.module_ "forafter" the_function in

      ignore (build_br cond_bb env.builder);

      Llvm.position_at_end cond_bb env.builder;
      let cur_var = build_load var_alloca var env.builder in
      let cond_val = build_icmp Icmp.Slt cur_var end_val "forcond" env.builder in
      ignore (build_cond_br cond_val body_bb after_bb env.builder);

      Llvm.position_at_end body_bb env.builder;
      push_scope env;
      List.iter (codegen_stmt env) body;
      pop_scope env;

      (match block_terminator (insertion_block env.builder) with
       | None ->
         let cur_var_next = build_load var_alloca (var ^ ".cur") env.builder in
         let next_var = build_add cur_var_next (const_int i32_type 1) "nextvar" env.builder in
         ignore (build_store next_var var_alloca env.builder);
         ignore (build_br cond_bb env.builder)
       | Some _ -> ());

      Llvm.position_at_end after_bb env.builder;
      pop_scope env;
      set_debug_loc_last_instr env s.sloc;
      const_int i32_type 0

    | SReturn None ->
      ignore (build_ret_void env.builder);
      set_debug_loc_last_instr env s.sloc;
      const_int i32_type 0

    | SReturn (Some expr) ->
      let val_ = codegen_expr env expr in
      ignore (build_ret val_ env.builder);
      set_debug_loc_last_instr env s.sloc;
      val_

    | SExpr expr ->
      codegen_expr env expr

    | SBlock stmts ->
      push_scope env;
      List.iter (codegen_stmt env) stmts;
      pop_scope env;
      const_int i32_type 0
  in
  result

let codegen_func env func_def =
  let param_tys = List.map (fun (_, ty) -> ty_to_llvm ty) func_def.params in
  let ret_ty = ty_to_llvm func_def.ret_ty in
  let fn_type = function_type ret_ty (Array.of_list param_tys) in
  let fn = declare_function func_def.name fn_type env.module_ in
  let entry = append_block env.module_ "entry" fn in
  position_at_end entry env.builder;

  let disub = create_debug_function env func_def fn in
  let env = { env with
              current_function = Some fn;
              debug = { env.debug with current_disubprogram = disub } } in

  set_debug_loc env func_def.floc;

  Hashtbl.clear env.named_values;
  Hashtbl.clear env.named_meta;
  env.scope_stack := [];
  Array.iteri (fun i param ->
    let name = fst (List.nth func_def.params i) in
    let alloca = create_entry_block_alloca env name (type_of param) in
    ignore (build_store param alloca env.builder);
    Hashtbl.replace env.named_values name alloca;
    if env.debug.generate_debug then
      create_debug_variable env name alloca func_def.floc i
        (mdnode (module_context env.module_) [||])
  ) (params fn);

  List.iter (codegen_stmt env) func_def.body;
  (match block_terminator (insertion_block env.builder) with
   | None ->
     (match func_def.ret_ty with
      | TVoid -> ignore (build_ret_void env.builder)
      | TFloat -> ignore (build_ret (const_float double_type 0.0) env.builder)
      | TInt -> ignore (build_ret (const_int i32_type 0) env.builder)
      | TBool -> ignore (build_ret (const_int i1_type 0) env.builder)
      | _ -> ignore (build_ret (const_null (ptr_type double_type)) env.builder))
   | Some _ -> ());

  clear_debug_loc env;
  fn

let finalize_debug_info env =
  ()

let codegen_program ?(optimize=false) ?(debug_info=false) ?(filename="") prog =
  let env = create_env ~debug_info () in
  let env = if debug_info then init_debug_info env filename else env in
  declare_math_funcs env;
  declare_matrix_funcs env;
  List.iter (function
    | DExtern (name, ret_ty, param_tys) ->
      ignore (declare_extern env name ret_ty param_tys)
    | DFunc func_def ->
      ignore (codegen_func env func_def)
    | DImport _ -> ()
  ) prog;
  if optimize then begin
    let pm = PassManager.create () in
    Llvm_scalar_opts.add_instruction_combining pm;
    Llvm_scalar_opts.add_reassociate pm;
    Llvm_scalar_opts.add_gvn pm;
    Llvm_scalar_opts.add_cfg_simplification pm;
    Llvm_scalar_opts.add_promote_memory_to_register pm;
    Llvm_scalar_opts.add_aggressive_dce pm;
    PassManager.run env.module_ pm |> ignore;
    PassManager.dispose pm
  end;
  finalize_debug_info env;
  env.module_

let emit_ir module_ output_file =
  let s = string_of_module module_ in
  let oc = open_out output_file in
  output_string oc s;
  close_out oc
