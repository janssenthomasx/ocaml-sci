(* SAB v4 binary container: DEFERRED.

   The format is fully specified in sci/src/sab/ and sala chapter
   03_sa_asm/03+08 (framing: magic "SAB\\0" + version 4.0 + ULEB128
   section ids 1..4 with symbol pool / function sigs / const decls /
   instructions; empty-module golden vector is 19 bytes).  Per the
   project plan SAB interop is postponed until the text pipeline
   (Flattener -> Referee -> backends) is stable; every entry point
   here fails loudly instead of silently producing a wrong format. *)

exception Deferred of string

let deferred () =
  raise (Deferred "SAB support is deferred in ocaml-sci (see docs/MIGRATION.md phase 3)")

let encode _m = deferred ()
let decode _s = deferred ()
let disasm _s = deferred ()
let module_to_text _m = deferred ()
