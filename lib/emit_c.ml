exception Emit_error of string
let emit_c _m = raise (Emit_error "C backend is deferred in ocaml-sci (ASM-only direction; see docs/MIGRATION.md)")
