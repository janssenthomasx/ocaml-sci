exception Emit_error of string
let emit_wasm _m = raise (Emit_error "WASM backend is deferred in ocaml-sci (ASM-only direction; see docs/MIGRATION.md)")
