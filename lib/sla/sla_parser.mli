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

val parse_source :
  ?seed:type_surface ->
  ?const_seed:Sla_const_eval.env ->
  ?seed_complete:bool ->
  string ->
  Sla_ast.program

val parse_program :
  ?seed:type_surface ->
  ?const_seed:Sla_const_eval.env ->
  ?seed_complete:bool ->
  ?macro_seed:Sla_lexer.token list ->
  Sla_lexer.token list ->
  Sla_ast.program

(* Top-level [macro_rules!] definitions of a token stream
   as (name, #[macro_export], definition tokens), for
   seeding another file/module's parse. *)
val macro_def_tokens :
  Sla_lexer.token list ->
  (string * bool * Sla_lexer.token list) list

(* Slabob R6 const-eval: register a file's top-level
   [const fn]/[const] declarations (parsed in isolation)
   into [env] under module [path], for seeding another
   file's parse. *)
val register_const_items :
  seed:type_surface ->
  path:string list ->
  Sla_const_eval.env ->
  Sla_lexer.token list ->
  unit
