open Cmdliner

let input_file =
  let doc = "Input NUML source file" in
  Arg.(required & opt (some file) None & info ["f"; "file"] ~docv:"FILE" ~doc)

let output_file =
  let doc = "Output LLVM IR file" in
  Arg.(value & opt (some string) None & info ["o"; "output"] ~docv:"OUTPUT" ~doc)

let opt_level =
  let doc = "Optimization level (0, 1, or 2)" in
  Arg.(value & opt int 0 & info ["O"] ~docv:"LEVEL" ~doc)

let emit_llvm =
  let doc = "Emit LLVM IR (default) instead of compiling to native" in
  Arg.(value & flag & info ["emit-llvm"] ~doc)

let compile_native =
  let doc = "Compile to native executable using llc and cc" in
  Arg.(value & flag & info ["c"; "compile"] ~doc)

let runtime_dir =
  let doc = "Directory containing the NUML runtime library" in
  Arg.(value & opt (some string) None & info ["runtime-dir"] ~docv:"DIR" ~doc)

let print_ast =
  let doc = "Print the AST and exit" in
  Arg.(value & flag & info ["print-ast"] ~doc)

let print_ir =
  let doc = "Print the LLVM IR to stdout" in
  Arg.(value & flag & info ["print-ir"] ~doc)

let debug_info =
  let doc = "Generate debug information for gdb" in
  Arg.(value & flag & info ["g"] ~doc)

let parse_source filename =
  let ic = open_in filename in
  let len = in_channel_length ic in
  let buf = Bytes.create len in
  really_input ic buf 0 len;
  close_in ic;
  let content = Bytes.to_string buf in
  let lexbuf = Lexing.from_string content in
  Lexing.set_filename lexbuf filename;
  try
    let ast = Parser.program Lexer.token lexbuf in
    Ok ast
  with
  | Lexer.Error msg ->
    Error (Printf.sprintf "Lexer error: %s" msg)
  | Parser.Error ->
    Error (Printf.sprintf "Parse error at position %d" (Lexing.lexeme_start lexbuf))

let get_output_filename input_opt output_opt =
  match output_opt with
  | Some o -> o
  | None ->
    let base = match input_opt with Some f -> f | None -> "output" in
    let dot = String.rindex base '.' in
    String.sub base 0 dot ^ ".ll"

let get_native_output input_opt output_opt =
  match output_opt with
  | Some o ->
    if Filename.check_suffix o ".ll" then
      String.sub o 0 (String.length o - 3)
    else o
  | None ->
    let base = match input_opt with Some f -> f | None -> "output" in
    let dot = try String.rindex base '.' with Not_found -> String.length base in
    String.sub base 0 dot

let write_runtime_c dir =
  let runtime_c = Filename.concat dir "numl_runtime.c" in
  let oc = open_out runtime_c in
  output_string oc (Stdlib.get_c_runtime ());
  close_out oc;
  runtime_c

let compile_to_native ir_file output_file runtime_c_opt =
  let base = Filename.chop_extension ir_file in
  let s_file = base ^ ".s" in
  let o_file = base ^ ".o" in
  let llc_cmd = Printf.sprintf "llc -relocation-model=pic %s -o %s" ir_file s_file in
  let runtime_c = match runtime_c_opt with
    | Some c -> c
    | None ->
      let tmp = Filename.temp_file "numl_runtime" ".c" in
      let oc = open_out tmp in
      output_string oc (Stdlib.get_c_runtime ());
      close_out oc;
      tmp
  in
  let cc_cmd = Printf.sprintf "gcc -c %s -o %s -O2 -lm" runtime_c (Filename.chop_extension runtime_c ^ ".o") in
  let runtime_o = Filename.chop_extension runtime_c ^ ".o" in
  let link_cmd = Printf.sprintf "gcc %s %s -o %s -lm" o_file runtime_o output_file in
  let asm_cmd = Printf.sprintf "gcc -c %s -o %s" s_file o_file in
  let run cmd =
    let result = Sys.command cmd in
    if result <> 0 then
      Printf.eprintf "Command failed (exit %d): %s\n" result cmd
  in
  run llc_cmd;
  run cc_cmd;
  run asm_cmd;
  run link_cmd

let main input_file output_file opt_level emit_llvm compile_native runtime_dir print_ast print_ir debug_info =
  match parse_source input_file with
  | Error msg ->
    Printf.eprintf "Error: %s\n" msg;
    exit 1
  | Ok ast ->
    if print_ast then begin
      List.iter (function
        | Ast.DFunc f ->
          Printf.printf "fn %s(" f.name;
          Printf.printf "%s" (String.concat ", " (List.map (fun (n, t) -> Printf.sprintf "%s: %s" n (Ast.string_of_ty t)) f.params));
          Printf.printf ") -> %s {\n" (Ast.string_of_ty f.ret_ty);
          List.iter (fun s -> Printf.printf "  %s\n" (Ast.string_of_stmt s)) f.body;
          Printf.printf "}\n"
        | Ast.DExtern (name, ret_ty, param_tys) ->
          Printf.printf "extern fn %s(%s) -> %s;\n" name
            (String.concat ", " (List.map Ast.string_of_ty param_tys))
            (Ast.string_of_ty ret_ty)
        | Ast.DImport name ->
          Printf.printf "import %s;\n" name
      ) ast;
      exit 0
    end;
    let warnings = Semant.check_program_or_warn ast in
    List.iter (fun w -> Printf.eprintf "Warning: %s\n" w) warnings;
    let optimize = opt_level >= 2 in
    let module_ = Codegen.codegen_program ~optimize ~debug_info ~filename:input_file ast in
    let ir_string = Llvm.string_of_module module_ in
    if print_ir then begin
      print_endline ir_string;
      exit 0
    end;
    if compile_native then begin
      let ir_out = Filename.temp_file "numl_" ".ll" in
      let oc = open_out ir_out in
      output_string oc ir_string;
      close_out oc;
      let runtime_c = match runtime_dir with
        | Some dir -> write_runtime_c dir
        | None -> write_runtime_c (Filename.dirname ir_out)
      in
      let native_out = get_native_output (Some input_file) output_file in
      compile_to_native ir_out native_out (Some runtime_c);
      Printf.printf "Compiled to: %s\n" native_out
    end else begin
      let out_file = get_output_filename (Some input_file) output_file in
      let oc = open_out out_file in
      output_string oc ir_string;
      close_out oc;
      Printf.printf "LLVM IR written to: %s\n" out_file;
      Printf.printf "Compile with: llc %s -o output.s && gcc output.s -lm -o output\n" out_file
    end

let cmd =
  let doc = "NUML compiler - a DSL for numerical computation" in
  let man = [
    `S "DESCRIPTION";
    `P "NUML is a domain-specific language for numerical computation.";
    `P "It compiles to LLVM IR which can be further compiled to native code.";
    `S "EXAMPLES";
    `P "numlc -f program.numl -o output.ll";
    `P "numlc -f program.numl -O2 -c -o program";
    `P "numlc -f program.numl --print-ir";
    `P "numlc -f program.numl -g -o output.ll";
  ] in
  Cmd.v (Cmd.info "numlc" ~version:"0.1.0" ~doc ~man)
    Term.(const main $ input_file $ output_file $ opt_level $ emit_llvm $ compile_native $ runtime_dir $ print_ast $ print_ir $ debug_info)

let () = Cmd.eval cmd |> exit
