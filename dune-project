(lang dune 3.0)

(name ocaml-sci)

(generate_opam_files false)

(package
 (name ocaml-sci)
 (version 0.1.0)
 (synopsis "OCaml refactor of the SA (safe asm) compiler core (sci)")
 (description
  "A from-scratch OCaml implementation of the SA toolchain core: the
   Flattener (text -> flat IR), the linear-scan Referee (O(1) capability
   bitmask verification), an interpreter, JS / LLVM-IR / WASM emitters
   and the SAB v4 binary container. See docs/ARCHITECTURE.md for the
   sci (Zig) -> ocaml-sci module mapping and docs/MIGRATION.md for the
   phased porting ledger.")
 (depends
  (ocaml (>= 4.14))))
