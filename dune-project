(lang dune 3.13)

(name numl)

(generate_opam_files true)

(package
 (name numl)
 (synopsis "NUML - A domain-specific language for numerical computation")
 (description "A DSL compiler for numerical computation with OCaml frontend and LLVM backend")
 (depends
  (ocaml (>= 5.0))
  (dune (>= 3.13))
  (menhir (>= 20220210))
  (llvm (>= 15.0))
  (ocamlfind (>= 1.9))
  (cmdliner (>= 1.1))))
