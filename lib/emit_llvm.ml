exception Emit_error of string
let emit_llvm _m = raise (Emit_error "LLVM backend is deferred in ocaml-sci (ASM-only direction; see docs/MIGRATION.md)")
