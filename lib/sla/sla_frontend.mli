val compile_to_sa : ?filename:string -> string -> string

val compile_and_verify :
  ?filename:string -> string -> Syntax.module_

val run_main : ?filename:string -> string -> int * string
