exception Emit_error of string
let emit_js _m ~format:_ = raise (Emit_error "stub")
