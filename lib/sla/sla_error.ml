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

(* Explicit warnings for compatibility downgrades and
   proof omissions (user direction 2026-12-27): a place
   that accepts code by downgrading a check, omitting a
   proof, or reading an ambiguous form one way must say so
   with [warning: file:line:col: ...] on stderr, default
   on, silenced by [--quiet].  Warnings are deduplicated
   per (span, message) within one compilation and recorded
   so a driver can count/list them.  The filename is set
   per module file while parsing (Sla_rattle_mod), so
   parse-time warnings name their real file; spans do not
   carry their module file, so post-parse (async/lower)
   warnings still name the entry file with a module-local
   line, the same limitation errors have. *)
let quiet = ref false
(* Whether the current compilation is [@rattle_compat;]
   (set by the frontend entry and by the parser directive);
   rattle-only accept surface in later passes (mono generic
   struct-literal inference) scopes on it so plain SLA
   rejections stay loud. *)
let rattle_compat = ref false
let set_rattle_compat b = rattle_compat := b
let is_rattle_compat () = !rattle_compat
let current_filename = ref "<input>"
let recorded : (span * string) list ref = ref []
let seen : (string * int * int * string, unit) Hashtbl.t =
  Hashtbl.create 64

let set_quiet b = quiet := b
let set_filename f = current_filename := f

let reset_warnings () =
  recorded := [];
  Hashtbl.clear seen

let warning_count () = List.length !recorded
let warnings () = List.rev !recorded

let warn span msg =
  (* Collapse layout whitespace from multi-line literals. *)
  let msg =
    let buf = Buffer.create (String.length msg) in
    let space = ref false in
    String.iter
      (fun c ->
         if c = ' ' || c = '\n' || c = '\t' || c = '\r' then
           space := true
         else begin
           if !space && Buffer.length buf > 0 then
             Buffer.add_char buf ' ';
           space := false;
           Buffer.add_char buf c
         end)
      msg;
    Buffer.contents buf
  in
  if not !quiet then begin
    let key = (!current_filename, span.line, span.col, msg) in
    if not (Hashtbl.mem seen key) then begin
      Hashtbl.add seen key ();
      recorded := (span, msg) :: !recorded;
      Printf.eprintf "warning: %s:%d:%d: %s\n%!"
        !current_filename span.line span.col msg
    end
  end
