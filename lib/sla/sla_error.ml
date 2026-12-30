(* Shared diagnostics for the SLA frontend.

   Every frontend failure (lex, parse, lower) is reported as an
   [Error] carrying a source span, mirroring the referee SLA
   compiler's loud-rejection style: unsupported surface is an
   explicit error, never a silent fallback. *)

type span = { start : int; stop : int; line : int; col : int }

exception Error of span * string

let dummy_span = { start = 0; stop = 0; line = 1; col = 1 }

let error span msg = raise (Error (span, msg))

(* Tokens from different Rattle modules have overlapping byte offsets and
   line numbers. Keep their original span objects distinct rather than
   pretending a module-local line belongs to the crate entry file. *)
module Span_sources = Hashtbl.Make (struct
  type t = span
  let equal a b = a == b
  let hash = Hashtbl.hash
end)

let span_sources = Span_sources.create 1024
let register_span_source ~filename span = Span_sources.replace span_sources span filename
let filename_of_span ~fallback span =
  match Span_sources.find_opt span_sources span with
  | Some filename -> filename
  | None -> fallback

(* Char literals lex as their codepoint integer literal (the
   slabob subset models [char] as [u32]).  The lexer token span of
   a char literal is recorded here (physical identity, like
   [span_sources]) so method dispatch on a literal receiver can
   pick an [impl .. for char] over an [impl .. for u32]
   (bob [words!(s, '\n')] / [Piece for char]). *)
let char_lit_spans : unit Span_sources.t = Span_sources.create 256
let mark_char_literal span = Span_sources.replace char_lit_spans span ()
let is_char_literal span = Span_sources.mem char_lit_spans span

let format ~filename (span, msg) =
  let filename = filename_of_span ~fallback:filename span in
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
   parse-time warnings name their real file; original Rattle token
   spans also retain their module filename through [span_sources].
   Synthesized/copied spans without a registered origin still use the
   current file: this is not a complete macro expansion backtrace. *)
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
  Hashtbl.clear seen;
  Span_sources.clear span_sources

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
    let filename = filename_of_span ~fallback:!current_filename span in
    let key = (filename, span.line, span.col, msg) in
    if not (Hashtbl.mem seen key) then begin
      Hashtbl.add seen key ();
      recorded := (span, msg) :: !recorded;
      Printf.eprintf "warning: %s:%d:%d: %s\n%!"
        filename span.line span.col msg
    end
  end
