(* Shared diagnostics for the SLA frontend.

   Every frontend failure (lex, parse, lower) is reported as an
   [Error] carrying a source span, mirroring the referee SLA
   compiler's loud-rejection style: unsupported surface is an
   explicit error, never a silent fallback. *)

type span = { start : int; stop : int; line : int; col : int }

exception Error of span * string

let dummy_span = { start = 0; stop = 0; line = 1; col = 1 }

let error span msg = raise (Error (span, msg))

let format ~filename (span, msg) =
  Printf.sprintf "%s:%d:%d: %s" filename span.line span.col msg
