(* Type surface of a token stream: struct names, enum names,
   generic function names, and enum variant payload kinds.
   The import loader unions the surfaces of a whole import
   graph and seeds each file's parse with it. *)
type type_surface =
  string list
  * string list
  * string list
  * (string * string * [ `Struct | `Tuple | `Unit ]) list

val scan_type_surface : Sla_lexer.token list -> type_surface

val parse_source : ?seed:type_surface -> string -> Sla_ast.program
val parse_program : ?seed:type_surface -> Sla_lexer.token list -> Sla_ast.program
