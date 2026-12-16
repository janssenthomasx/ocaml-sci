exception Emit_error of string
let emit_js _m ~format:_ = raise (Emit_error "JS backend is deferred in ocaml-sci (ASM-only direction; see docs/MIGRATION.md)")
