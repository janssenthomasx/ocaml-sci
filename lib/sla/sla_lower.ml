(* SLA -> SA text lowering for the unit-7 subset.

   The emitted SA is deliberately plain: scalar registers only, one
   instruction per line, explicit labels, [trunc] wraps for sub-64
   bit integer widths.  Unit 2 added string literals (lowered to
   [@const utf8] blobs), the [println] builtin (lowered to the
   [sa_print_bytes] extern surface) and the [str_eq] builtin
   (lowered to a byte-compare helper).  Unit 3 adds [while]/[for]
   loops with [break]/[continue]: loop-carried variables are
   pinned to a single SA slot so back edges read current values,
   and the [for] counter lives in its own slot with the loop
   variable bound as a per-iteration copy, matching the referee
   codegen.  Unit 4 resolves [@import] paths against the referee
   stdlib surfaces the subset implements ([sa_std/fmt.sai],
   [sa_std/io/print.sai], [sa_std/string.sa]; any other path is a
   loud error naming it) and adds format [println]: a string
   literal format with [{}] placeholders ([{{]/[}}] escapes) over
   integer/bool/string arguments, lowered to generated
   digit-printing helpers on the [sa_print_bytes] surface;
   [format(...)] is accepted only as [println]'s argument.
   Unit 5 adds string-valued [if] expressions and fixed arrays
   on [stack_alloc] homes.  Unit 6 adds structs and enums on
   the same home model: a struct/enum value is a [stack_alloc]
   home holding its fields at fixed offsets (an enum keeps an
   [i64] discriminant at offset 0 and its payload after it);
   [let]/assignment/parameter/return positions copy aggregates
   value-wise (referee demo 182 pins struct parameters as
   value copies, unlike caller-visible array parameters), a
   struct/enum return travels through a caller-allocated
   out-parameter home, [impl] methods lower to mangled
   functions taking the receiver home as first argument, and
   [match]/[switch] dispatch on the discriminant (or the
   integer scrutinee) with payload bindings copied out of the
   scrutinee home.  Unit 7 adds computed strings:
   [format(...)] as a value, template literals (desugared to
   [format] by the parser, as in the referee), [+]-concatenation
   of two strings, string parameters (a borrowed ptr plus a
   hidden length parameter) and string returns (through a
   caller-allocated (ptr, len) pair home).  A computed string
   is built in a [stack_alloc] buffer sized by its runtime
   length; bytes that must outlive the frame (stored into an
   aggregate field, returned) are copied to a heap [alloc]
   unless already durable ([&const] blobs, string parameters).
   String indexing stays loudly rejected.  The result is fed
   through the existing ocaml-sci
   Flattener + Referee, so every lowered program is verified by
   the same checker that verifies hand-written SA. *)

open Sla_ast

type operand = Reg of string | Imm of string

let operand_text = function Reg r -> r | Imm s -> s

(* Render an f64 value as SA immediate text.  The SA operand
   parser tries integer patterns first, so the text must always
   carry a [.] or an exponent; [%.17g] round-trips through
   [float_of_string] exactly. *)
let float_text f =
  let s = Printf.sprintf "%.17g" f in
  if
    String.contains s '.' || String.contains s 'e' || String.contains s 'n'
  then s
  else s ^ ".0"

(* Zero immediate text for a scalar slot initialisation: a
   float slot must initialise with a float literal so both the
   interpreter and the ASM backend type it f64. *)
let zero_text = function Sa_types.F64 -> "0.0" | _ -> "0"

(* Aggregate layouts (unit 7).  A struct layout lists its fields
   with byte offsets; an enum layout lists its variants with
   effective discriminants and payload field offsets (payloads
   start at offset 8, after the [i64] tag). *)
type struct_layout = {
  sl_fields : (string * ty * int) list;
  sl_size : int;
}

type enum_layout = {
  el_variants : (string * int64 * (string * ty * int) list * bool) list;
      (* variant name, discriminant, payload fields with
         offsets, tuple-payload flag *)
  el_size : int;
}

(* A top-level [const] value (unit 8): integer constants keep
   their wrapped [int64] bits, bool/string constants their
   literal value. *)
type const_scalar =
  [ `Int of int64 | `Bool of bool | `Str of string | `Float of float ]

type const_value = {
  cv_ty : ty;
  cv_val : [ const_scalar | `Arr of const_scalar list ];
}

type ctx = {
  sigs : (string, func_decl) Hashtbl.t;
  structs : (string, struct_layout) Hashtbl.t;
  enums : (string, enum_layout) Hashtbl.t;
  const_values : (string, const_value) Hashtbl.t;
  (* (type name, method name) -> (mangled function, has_self) *)
  methods : (string * string, func_decl * bool) Hashtbl.t;
  out : Buffer.t;
  mutable reg_counter : int;
  mutable label_counter : int;
  mutable cur_ret : ty;
  (* out-parameter home register when [cur_ret] is an aggregate *)
  mutable cur_out : string option;
  mutable cur_fname : string;
  mutable diverged : bool;
  (* string literal content -> const name (without [&]) *)
  consts : (string, string) Hashtbl.t;
  mutable const_order : string list;
  (* ptr operand text ([&SLA_STR_n]) -> (byte length, content) *)
  str_info : (string, int * string) Hashtbl.t;
  (* string ptr operand text -> length operand text (immediate
     digits for literal strings, a register for string-valued
     [if] expressions whose length is chosen at run time) *)
  str_lens : (string, string) Hashtbl.t;
  (* string ptr operand text -> maximum byte length (buffer size
     for string-valued [if] expressions) *)
  str_maxlen : (string, int) Hashtbl.t;
  (* string ptr operand text -> whether the pointed-to bytes
     outlive the current frame ([&const] blobs, string
     parameters, heap copies).  Frame-local buffers (computed
     strings, [if]/[match] copy buffers, field loads) are not
     durable: storing one into an aggregate field or returning
     it first copies the bytes to a heap [alloc]. *)
  str_durable : (string, bool) Hashtbl.t;
  (* unit 18: string ptr operand text -> (variable name, how it
     was moved) for owned Strings already consumed by a
     by-value use (a plain let-binding, a by-value call
     argument, a return).  A later read of the same operand is
     a referee [UseAfterMove].  Literal const operands
     ([str_info] keys) and borrow parameters never enter this
     table: literals are shared consts, and a borrow is not a
     transfer.  Cleared at every function entry. *)
  str_moved : (string, string * string) Hashtbl.t;
  (* unit 19: field place ("h.data", "h.inner.v") -> how it was
     moved, for owned (Vec / String / owned-aggregate) fields
     consumed by a by-value use.  A later read of the place, of
     a place under it, or of an ancestor place that contains it
     is a referee [UseAfterMove]; disjoint sibling fields stay
     usable (partial moves).  Assigning to a place reinitialises
     it.  Cleared at every function entry. *)
  place_moved : (string, string) Hashtbl.t;
  (* unit 19: true while lowering a [return] value, so loop
     consumption recorded under a return is exempt from the
     [LoopConditionalConsume] guard. *)
  mutable in_return : bool;
  (* unit 19: loop frames, innermost first.  Each frame is
     (binding name -> register at loop entry, place-or-binding
     key -> (consumption span, how), environment at loop
     entry) for by-value consumptions of pre-loop bindings
     inside the body; a key still present at the end of the
     body (never reinitialised) is a [LoopConditionalConsume].
     The entry environment (unit 21 S4b-3) lets loop-exit
     edges release exactly the locals the body declared. *)
  mutable loop_frames :
    ((string, string) Hashtbl.t
     * (string, Sla_error.span * string) Hashtbl.t
     * (string * (string * ty * bool)) list)
    list;
  mutable need_print_extern : bool;
  mutable need_str_eq_helper : bool;
  mutable need_str_cmp_helper : bool;
  (* unit 20 slice B: [len] on a raw ptr is a NUL scan through
     the [__sla_cstr_len] helper; [raw_ptr_add_regs] tracks
     live [ptr_add] result registers so [PTR_READ_U8] can
     release the one it consumes (loop back edges trap on
     redefinition of a still-live ptr_add register). *)
  mutable need_cstr_len_helper : bool;
  raw_ptr_add_regs : (string, unit) Hashtbl.t;
  (* unit 21 S3b L2b: [RAW_ALLOC] ownership.  [alloc] blocks
     handed to a raw-ptr binding (directly, or through an
     assigned-output macro) are owned by that binding and
     must be released when it dies, or the referee leak
     checker traps [MemoryLeak].  [raw_ptr_alloc_regs]
     records fresh [RAW_ALLOC] result registers so binding
     and assignment sites can recognise an alloc-derived
     value; [raw_ptr_owned] records the binding names that
     own a block.  Views ([PTR_BYTE_ADD], [VEC_AS_PTR],
     string/buffer data pointers) never enter either set,
     and a plain alias copy ([let q = p], macro value
     temps) does not transfer ownership, so the block is
     released exactly once, by its original binding.
     Per function; cleared at each entry. *)
  raw_ptr_alloc_regs : (string, unit) Hashtbl.t;
  raw_ptr_owned : (string, unit) Hashtbl.t;
  (* unit 21 S4b-3 route A: Vec buffer alloc-root tracking.
     The machine layers free a [Release] only for a register
     defined exactly once by a heap [Alloc] (F4 provenance),
     so releasing a buffer pointer loaded out of a Vec home
     is a machine no-op and the buffer leaks.  Route A keeps
     the alloc-root register of every buffer generation a
     home may hold: [vec_roots] maps a canonical home
     address (see [addr_canon]) to its root registers in
     index order, and the home's +24 word stores the index
     of the generation currently in the home, so a release
     site frees exactly the current root through an index
     branch chain.  A root becomes untracked in the referee
     once stored into the home, so releasing it on the
     index branch is referee-legal, and the validated heap
     free makes a stale-root release a no-op.  Homes with
     no registered roots (parameters, call results, Box
     payloads) keep the old load-and-release fallback.
     Per function; cleared at each entry. *)
  vec_roots : (string, string list) Hashtbl.t;
  (* unit 21 d23: refined element types for unannotated
     [Vec::new()] let-bindings, keyed by
     [fname:start:stop] of the constructor expression.
     Filled by the per-function inference pre-pass
     ([vec_infer_scan]) before the body lowers, so index /
     field reads that precede the refining push lower with
     the refined element type directly (the referee's
     [refreshInferredPlaceTypes] outcome). *)
  vec_infer : (string, ty) Hashtbl.t;
  (* unit 21 S4b-3 route A: canonical address of a register
     naming a Vec home or a Vec element slot, so the copy
     site that allocated a buffer and the release site that
     frees it agree on the home key even though each site
     materialises its own [ptr_add]/load register.  Field
     homes canonicalise to [base+off], buffer loads to
     [B(base)], element slots to [B(base)+dyn]. *)
  addr_canon : (string, string) Hashtbl.t;
  (* unit 21 S3b L3b1: modelled JSON handle registers.
     The sai surface carries JSON node handles as owned
     [u64] values (copyable integers), while sla user
     functions declare node parameters [ptr]; a handle
     register may therefore cast to a raw ptr at a ptr
     argument position (a fresh capability per cast, the
     integer source stays copyable), where a general
     [u64] may not.  Per function; cleared at each entry. *)
  handle_regs : (string, unit) Hashtbl.t;
  mutable need_print_i64 : bool;
  mutable need_print_u64 : bool;
  mutable need_print_bool : bool;
  (* computed-string buffer helpers ([__sla_copy_bytes],
     [__sla_u64_len]/[__sla_i64_len],
     [__sla_write_u64]/[__sla_write_i64]/[__sla_write_bool]) *)
  mutable need_str_build : bool;
  (* float formatting through the sci runtime's
     [sa_fmt_f64_shortest_into] extern (unit 9) *)
  mutable need_fmt_f64 : bool;
  (* innermost first: (break label, continue label) *)
  mutable loops : (string * string) list;
  (* borrow ([^]) parameter names of the function currently
     being lowered (unit 11); cleared at each function entry *)
  borrow_params : (string, unit) Hashtbl.t;
  (* unit 21 slice S2: [&] (pref) parameter names of the
     function currently being lowered; cleared at each entry *)
  ref_params : (string, unit) Hashtbl.t;
  (* unit 21 S3a (muse 65086): per-parameter may-write summary
     keyed by (function name, parameter index): true when the
     callee may write through that borrow parameter, directly
     or by forwarding it to a may-write parameter.  Computed
     once by [ensure_may_write]; proto/extern parameters count
     as may-write. *)
  may_write : (string * int, bool) Hashtbl.t;
  mutable may_write_ready : bool;
  (* unit 21 S3a (muse 65086): local borrows currently in
     scope as (variable, resolved origin place, group id),
     innermost first.  A plain [let] alias of a borrow shares
     its group; a reborrow ([&x.f] rooted at a borrow) starts
     a new group exempt from conflicting with its parent.
     Saved/restored at every [lower_stmts] block boundary, so
     a borrow's scope is its lexical block (the referee's
     B2 control rejects a direct write after an unused
     borrow, so liveness is lexical, not last-use). *)
  mutable active_borrows : (string * string * int) list;
  mutable borrow_group_counter : int;
  (* unit 21 S4b-2 (borrow-origin diagnostics, referee
     E_res): view bindings currently in scope as (binding,
     origin root), innermost first; a view is a [&[u8]] value
     produced by an origin-annotated call or the
     [__slice_view] intrinsic, or bound from another view.
     Saved/restored at every [lower_stmts] block boundary
     like [active_borrows].  [view_invalidated] holds origin
     roots killed by an owner move or a may-invalidate call;
     it is per function body and monotone (once an origin is
     invalidated, later views of it stay dead, matching the
     referee's origin-level invalidation).  [cur_ret_origin]
     is the current function's borrow-return annotation. *)
  mutable view_origins : (string * string) list;
  view_invalidated : (string, unit) Hashtbl.t;
  mutable cur_ret_origin : string option;
  (* per-block written-through maps (borrow variable -> the
     block writes through it, directly or via a may-write
     call), innermost first; computed by
     [compute_borrow_writes] at block entry. *)
  mutable borrow_write_stack : (string, bool) Hashtbl.t list;
  (* unit 21 S3a L5: all parameter names of the function
     currently being lowered; parameters arrive as untracked
     ptr registers (or shallow home copies), so the owned
     release pass never frees through them.  Cleared at each
     function entry. *)
  fn_params : (string, unit) Hashtbl.t;
  (* unit 21 slice S2: register -> pointee type for pref
     parameters whose SA register is a pointer to the caller's
     slot (scalar, string and slice pref parameters; aggregate,
     Vec and array pref parameters bind the caller's home
     directly and need no entry).  Reads load through the
     pointer, assignments store through it. *)
  ref_slots : (string, ty) Hashtbl.t;
  (* unit 21 S3b L4: registers bound by an unannotated,
     unsuffixed integer-literal [let] (the slot took the
     i32 default).  A [&i64] argument against such a slot
     widens it at the call site (the referee infers the
     literal slot at the wider use type); annotated or
     suffixed slots keep the strict width check. *)
  lit_slots : (string, unit) Hashtbl.t;
  (* unit 21 slice S2: pair-pointer operand text -> (ptr, len)
     written back by a pref call argument after the call, for
     string/slice bindings whose env register is the pair
     pointer text itself and cannot be rebound from inside
     [lower_arg].  Consulted by [string_operand] and
     [slice_pair] before the stale pair. *)
  pair_writeback : (string, string * string) Hashtbl.t;
  (* unit 21 slice S2: registers that are 16-byte (ptr, len)
     pair homes rather than pair pointers (slice branch-join
     result slots); pair consumers load through them. *)
  slice_homes : (string, unit) Hashtbl.t;
  (* unit 21 slice S2: pref-argument write-backs and
     out-of-bounds miss labels registered while lowering call
     arguments, drained by [lower_user_call] right after the
     call instruction (write-backs on the hit path, then the
     miss labels panic 87). *)
  mutable pending_writebacks : (unit -> unit) list;
  mutable pending_miss : string list;
  va_cursors : (string, string) Hashtbl.t;
      (* variadic parameter name -> cursor home register
         (unit 21 S1c2); set for the current function only *)
  (* closure bindings (unit 12): binding register ->
     (parameters, body, definition-point environment).
     Calls inline the body over the definition environment
     with parameters bound to fresh slots, mirroring the
     referee's genClosureCall expansion. *)
  closure_lits :
    (string,
     closure_param list * expr * (string * (string * ty * bool)) list)
    Hashtbl.t;
  (* inline expansion depth guard (unit 12) *)
  mutable closure_depth : int;
  (* unit 19 fix4: aggregate types whose deep copy is currently
     being expanded inline.  Re-entering one of them (a recursive
     type such as [items: Vec<RNode>]) would expand forever at
     codegen time, so the inner copy becomes a call to a
     generated [__sla_deepcopy_<Type>] helper instead, turning
     the recursion into a run-time call. *)
  mutable copy_expanding : string list;
  (* type name -> type, for every generated deep-copy helper *)
  copy_helpers : (string, ty) Hashtbl.t;
  dc_heavy_cache : (string, bool) Hashtbl.t;
  mutable copy_helper_order : string list;
  (* unit 21 S4b-3: same expansion guard for deep release.
     [release_at] recurses through Vec elements, so a
     recursive type ([items: Vec<RNode>]) would expand
     forever at codegen time; the inner release becomes a
     call to a generated [__sla_release_<Type>] helper.
     [release_dup_at] gets its own family. *)
  mutable release_expanding : string list;
  release_helpers : (string, ty) Hashtbl.t;
  mutable release_helper_order : string list;
  mutable reldup_expanding : string list;
  reldup_helpers : (string, ty) Hashtbl.t;
  mutable reldup_helper_order : string list;
  (* user macros (unit 21 S3a): name -> declaration, expanded
     inline at each call site by [lower_macro_call] *)
  macros : (string, macro_decl) Hashtbl.t;
  (* macro expansion nesting depth (recursion guard) and the
     fresh-name counter for hygienic renaming *)
  mutable macro_depth : int;
  mutable macro_counter : int;
}

let mark_on = Sys.getenv_opt "SLA_COPY_MARK" <> None
let mark_depth = ref 0

(* hark sla-size phase 1: outline large deep-copy expansions into
   shared per-type helpers.  A copy site whose inline expansion
   reaches [copy_outline_min] SA instructions is replaced by one
   call to [__sla_deepcopy_<T>] (struct/enum) or
   [__sla_vcopy_<elem>] (Vec buffer copy).  The helper body is
   produced by the very same [copy_bytes]/[deep_fixup]/
   [vec_copy_into] generator as the inline path, so field layout
   handling cannot drift (GAPS G83).  SLA_COPY_OUTLINE_MIN=N sets
   the threshold; 0 disables outlining (pre-change output,
   byte-identical). *)
let copy_outline_min =
  match Sys.getenv_opt "SLA_COPY_OUTLINE_MIN" with
  | Some v -> (try int_of_string (String.trim v) with _ -> 4)
  | None -> 4  (* hark sla-size phase 4: 64 -> 4 (SLA_COPY_OUTLINE_MIN=64 restores) *)

(* hark sla-size phase 2: last-use copy -> move.  A deep copy
   whose source is provably dead right after the copy is
   replaced by a byte move (the destination takes over the
   source's Vec buffers; no fresh buffers, no deep fixup):
   - the source is a fresh temporary home: a literal, call or
     value-branch result allocated while lowering this very
     expression (never named, never borrowed, never released);
   - the source is the returned / block-tail binding itself,
     owned by this frame (let-bound home, by-value parameter
     entry copy, match payload copy) and exempt from the
     exit release;
   - Vec growth: the old buffer dies, so its elements move
     into the new buffer instead of being deep-copied and the
     duplicates released.
   SLA_MOVE=0 disables every rewrite (output byte-identical to
   the pre-phase-2 frontend).  SLA_MOVE_STATS=1 prints per-kind
   site counts to stderr. *)
let move_on =
  match Sys.getenv_opt "SLA_MOVE" with
  | Some "0" -> false
  | _ -> true
let move_stats_on = Sys.getenv_opt "SLA_MOVE_STATS" <> None
let move_stats : (string, int) Hashtbl.t = Hashtbl.create 8
let move_count kind =
  Hashtbl.replace move_stats kind
    (1 + (try Hashtbl.find move_stats kind with Not_found -> 0))
let () =
  at_exit (fun () ->
      if move_stats_on then
        Hashtbl.iter
          (fun k v -> Printf.eprintf "sla-move: %s %d\n" k v)
          move_stats)
(* moves of at least this many bytes call the shared
   [__sla_move_<n>] helper (SLA_MOVE_OUTLINE_BYTES, default 48:
   six word copies already outweigh the call sequence) *)
let move_outline_bytes =
  match Sys.getenv_opt "SLA_MOVE_OUTLINE_BYTES" with
  | Some v -> (try int_of_string (String.trim v) with _ -> 16)
  | None -> 16  (* hark sla-size phase 4: 48 -> 16 (SLA_MOVE_OUTLINE_BYTES=48 restores) *)
(* home register -> allocation sequence number (aggregate
   and Vec homes); the counter orders allocations so a home
   allocated while lowering an expression is recognisable *)
let fresh_home_seq : (string, int) Hashtbl.t = Hashtbl.create 4096
let fresh_home_ctr = ref 0
let note_fresh_home home =
  incr fresh_home_ctr;
  Hashtbl.replace fresh_home_seq home !fresh_home_ctr
(* homes owned by a binding of the current function *)
let owned_homes : (string, unit) Hashtbl.t = Hashtbl.create 256
(* hark sla-size phase 2b: release-glue outlining.  The ASM
   route frees a block only through F4 provenance
   (ocaml-sci lib/release_prov.ml): an alloc root, or a load
   from a slot of a fresh Alloc home that never escapes, where
   escaping includes deriving a pointer from the home
   ([ptr_add]).  So
   - a struct release with any releasable field at offset > 0
     derives a pointer from the struct's address inline, which
     already disqualifies every slot of that home: none of the
     releases it emits can be a real free, and a call to the
     shared [__sla_release_<T>] helper (which also escapes the
     address) frees exactly as much;
   - a Vec's per-element interior loop releases through
     [ptr_add] slots of the buffer, which are never homes, so
     it frees nothing either and moves into
     [__sla_relelems_<elem>(buf, len)]; the buffer's own root
     release (a fresh load of home+0) stays inline, so a
     qualifying Vec home still frees its buffer.
   Struct releases whose releasable fields all sit at offset 0
   stay inline.  SLA_REL_OUTLINE=0 disables (byte-identical to
   phase 2 output). *)
let rel_outline_on =
  match Sys.getenv_opt "SLA_REL_OUTLINE" with
  | Some "0" -> false
  | _ -> true
let relelems_helpers : (string, ty) Hashtbl.t = Hashtbl.create 16
let relelems_helper_order : string list ref = ref []
(* byte-move helpers shared by size: size -> unit, in order *)
let move_helpers : (int, unit) Hashtbl.t = Hashtbl.create 16
let move_helper_order : int list ref = ref []

(* hark sla-size phase 3 (density): Vec buffer copies whose
   element copy is a plain word copy (scalars, string / slice
   ptr+len pairs, and the phase-2 grow move of aggregates) are
   one SA [memcpy] instead of an inline per-element loop:
   - vec_push grow (both ping-pong roots);
   - vec_copy_into of a Vec of scalars / strings / slices.
   Provenance (lib/release_prov.ml) is unchanged: the loops
   already derived [ptr_add] slots from both buffers, which
   escapes them exactly as [memcpy] does, and the old buffer is
   still released through the fresh home load.
   SLA_MEMCPY=0 disables (byte-identical to phase 2b output). *)
let memcpy_on =
  match Sys.getenv_opt "SLA_MEMCPY" with
  | Some "0" -> false
  | _ -> true
let vgrow_on =
  match Sys.getenv_opt "SLA_VGROW" with
  | Some "0" -> false
  | _ -> true
let vgrow_used = ref false
(* hark sla-size r20m: Vec index / push outlining.  A bounds-checked
   element address becomes one call to the shared __sla_vidx<code>
   (code = the miss panic: 32 reads, 87 writes), and a push whose grow
   already goes through __sla_vgrow becomes one call to __sla_vpush
   (grow if full, return the new slot address, length + 1); the element
   store follows the call.  The callers' miss blocks become unreachable
   (no branch targets them) and the backend drops them.
   SLA_VEC_OUTLINE=0 restores the inline sequences. *)
let vec_outline_on =
  match Sys.getenv_opt "SLA_VEC_OUTLINE" with
  | Some "0" -> false
  | _ -> true
(* (code, stride) / stride pairs in first-use order; the stride is
   baked into each helper (one fewer argument per call site) *)
let vidx_used : (int * int, unit) Hashtbl.t = Hashtbl.create 8
let vidx_order = ref []
let vpush_used : (int, unit) Hashtbl.t = Hashtbl.create 8
let vpush_order = ref []
let memcpy_elem_ok = function
  | Prim _ | Slice_ty _ -> true
  | _ -> false

(* elem-type helper name -> element type, in registration order *)
let vcopy_helpers : (string, ty) Hashtbl.t = Hashtbl.create 16
let vcopy_helper_order : string list ref = ref []

(* hark sla-size (rebase on 562f2a5): upstream SLA_COPY_BEGIN/END
   comment markers are always emitted; comment lines ("    //")
   are not counted, so the outline threshold sees the same
   instruction count as before the markers. *)
let count_lines_from buf start =
  let n = ref 0 in
  let len = Buffer.length buf in
  let line_start = ref start in
  for i = start to len - 1 do
    if Buffer.nth buf i = '\n' then begin
      let j = !line_start in
      let is_comment =
        j + 5 < len
        && Buffer.nth buf j = ' ' && Buffer.nth buf (j + 4) = '/'
        && Buffer.nth buf (j + 5) = '/'
      in
      if not is_comment then incr n;
      line_start := i + 1
    end
  done;
  !n

let emit ctx line =
  if not ctx.diverged then begin
    Buffer.add_string ctx.out "    ";
    Buffer.add_string ctx.out line;
    Buffer.add_char ctx.out '\n'
  end

let emit_terminator ctx line =
  emit ctx line;
  ctx.diverged <- true

let emit_label ctx label =
  Buffer.add_string ctx.out label;
  Buffer.add_string ctx.out ":\n";
  ctx.diverged <- false

let fresh_reg ctx =
  ctx.reg_counter <- ctx.reg_counter + 1;
  Printf.sprintf "sla_t%d" ctx.reg_counter

let fresh_label ctx tag =
  ctx.label_counter <- ctx.label_counter + 1;
  Printf.sprintf "L_SLA_%s_%d" tag ctx.label_counter

let err span msg = Sla_error.error span msg

let is_integer_ty = function
  | Sa_types.I8 | Sa_types.I16 | Sa_types.I32 | Sa_types.I64
  | Sa_types.U8 | Sa_types.U16 | Sa_types.U32 | Sa_types.U64 -> true
  | _ -> false

let is_signed_ty = function
  | Sa_types.I8 | Sa_types.I16 | Sa_types.I32 | Sa_types.I64 -> true
  | _ -> false

(* Unit 9 float surface: [f64] only.  The SA float ops operate
   on f64 values (f32 would need trunc/ext plumbing at every
   operation and has no corpus demand), so [f32] stays loudly
   rejected everywhere. *)
let is_float_ty = function Sa_types.F64 -> true | _ -> false

let prim_name = Sa_types.prim_type_name

let coll_kind_name is_map = function
  | Hash -> if is_map then "HashMap" else "HashSet"
  | Btree -> if is_map then "BTreeMap" else "BTreeSet"

let coll_key_name = function
  | Some Str_key -> "str"
  | Some I32_key -> "i32"
  | None -> "?"

let rec ty_name = function
  | Prim t -> prim_name t
  | Raw_ptr -> "ptr"
  | Array_ty (elem, n) -> Printf.sprintf "[%s; %d]" (ty_name elem) n
  | Struct_ty name -> name
  | Enum_ty name -> name
  | Vec_ty elem -> Printf.sprintf "Vec<%s>" (ty_name elem)
  | Box_ty elem -> Printf.sprintf "Box<%s>" (ty_name elem)
  | Refcell_ty elem -> Printf.sprintf "RefCell<%s>" (ty_name elem)
  | Slice_ty elem -> Printf.sprintf "&[%s]" (ty_name elem)
  | Ref_ty elem -> Printf.sprintf "&%s" (ty_name elem)
  | Iter_ty elem -> Printf.sprintf "Iter<%s>" (ty_name elem)
  | Map_ty (kind, key) ->
      Printf.sprintf "%s<%s, i32>" (coll_kind_name true kind)
        (coll_key_name !key)
  | Set_ty (kind, key) ->
      Printf.sprintf "%s<%s>" (coll_kind_name false kind)
        (coll_key_name !key)
  | Closure_ty (params, ret) ->
      Printf.sprintf "|%s| -> %s"
        (String.concat ", " (List.map ty_name params))
        (ty_name ret)
  | Ty_var name -> name
  | Generic_ty (name, args) ->
      Printf.sprintf "%s<%s>" name
        (String.concat ", " (List.map ty_name args))

let is_aggregate_ty = function
  | Struct_ty _ | Enum_ty _ -> true
  | _ -> false

let is_vec_ty = function Vec_ty _ -> true | _ -> false

let is_slice_ty = function Slice_ty _ -> true | _ -> false

(* Box payload types in this subset (unit 21 S2a2): scalar
   payloads stored in the canonical 8-byte [Box_value] slot
   at offset +0 — integers and bool widened to the full slot
   (the canonical [BOX_NEW] stores [as u64]), [f64] bits, and
   raw pointers.  String (pair) and aggregate payloads stay
   loud rejections until a later slice models their slots. *)
let rec box_check_elem span elem =
  match elem with
  | Prim t when is_integer_ty t || t = Sa_types.I1 || t = Sa_types.F64 -> ()
  | Raw_ptr -> ()
  | Box_ty inner ->
      (* unit 21 S3a L5: [Box<Box<T>>] stores the inner
         alloc base in the 8-byte slot, like a raw ptr. *)
      box_check_elem span inner
  | Refcell_ty _ -> ()
  | Prim Sa_types.Ptr ->
      err span
        "Box<string> is not in the sla unit 21 subset (string \
         payloads are a later slice)"
  | Prim t ->
      err span
        (Printf.sprintf
           "Box<%s> is not in the sla unit 21 subset (integer/\
            bool/f64 and raw ptr payloads only)"
           (prim_name t))
  | _ ->
      err span
        (Printf.sprintf
           "Box<%s> is not in the sla unit 21 subset (scalar \
            payloads only; aggregate payloads are a later slice)"
           (ty_name elem))

(* Normalise a parameter whose type still carries the [&T]
   borrow spelling (unit 21 slice S2): the parser unwraps it
   into a [pref] parameter, but a generic instantiation can
   substitute a [Ref_ty] into a parameter position after
   parsing, so lowering normalises again at its boundaries. *)
let norm_param (p : param) : param =
  match p.pty with
  | Ref_ty t -> { p with pty = t; pref = true }
  | _ -> p

(* Slice element types in this subset (unit 21 slice S2):
   primitives (the view indexes raw memory at the element
   width), raw pointers, and declared struct/enum/Vec
   elements (the view aliases their slots).  Nested slices,
   references, maps/sets, closures and iterators stay loud
   rejections.  The [declared] check is supplied by the
   caller (layout tables differ between [build_layouts] and
   the lowering context). *)
let check_slice_elem_with span ~declared elem =
  match elem with
  | Prim t ->
      if
        not
          (is_integer_ty t || is_float_ty t || t = Sa_types.I1
           || t = Sa_types.Ptr)
      then
        err span
          (Printf.sprintf
             "slices of '%s' are not in the sla unit 21 subset \
              (integer/bool/float/string, raw ptr, and declared \
              struct/enum/Vec elements only)"
             (prim_name t))
  | Raw_ptr -> ()
  | Struct_ty name | Enum_ty name ->
      if not (declared name) then
        err span (Printf.sprintf "type '%s' is not declared" name)
  | Vec_ty _ -> ()
  | Box_ty _ | Refcell_ty _ ->
      err span
        "slices of Box/RefCell are not in the sla unit 21 subset \
         (Box/RefCell elements are a later slice)"
  | Slice_ty _ ->
      err span
        "slices of slices are not in the sla unit 21 subset \
         (nested slice views are a later slice)"
  | Ref_ty _ ->
      err span
        "slices of references are not in the sla unit 21 subset \
         (references cannot be stored)"
  | Array_ty _ ->
      err span "slices of fixed arrays are not in the sla unit 21 subset"
  | Map_ty _ | Set_ty _ ->
      err span "slices of maps/sets are not in the sla unit 21 subset"
  | Closure_ty _ ->
      err span
        "slices of closures are not in the sla unit 21 subset \
         (closures cannot be stored)"
  | Iter_ty _ ->
      err span
        "slices of iterators are not in the sla unit 21 subset \
         (iterators cannot be stored)"
  | Ty_var _ | Generic_ty _ ->
      err span "internal: generic type was not monomorphized"

let is_array_ty = function Array_ty _ -> true | _ -> false

let is_coll_ty = function Map_ty _ | Set_ty _ -> true | _ -> false

(* Method functions are mangled [__sla_m_<Type>_<name>] in SA;
   diagnostics show the source-level [Type::name] form. *)
let display_fname name =
  let prefix = "__sla_m_" in
  let lp = String.length prefix in
  if String.length name > lp && String.sub name 0 lp = prefix then
    let rest = String.sub name lp (String.length name - lp) in
    match String.index_opt rest '_' with
    | Some i ->
        String.sub rest 0 i ^ "::"
        ^ String.sub rest (i + 1) (String.length rest - i - 1)
    | None -> name
  else name

let check_lowerable_ty span ty =
  if
    not
      (is_integer_ty ty || is_float_ty ty || ty = Sa_types.I1
       || ty = Sa_types.Void || ty = Sa_types.Ptr)
  then
    err span
      (Printf.sprintf
         "type '%s' is not in the sla unit 9 subset (integer/bool/float/\
          void/string parameters and returns)"
         (prim_name ty))

(* Array element types in this subset: integers, bool, f64, and
   strings (unit 17: a string element slot holds the ptr+len
   pair, 16 bytes, like a string field). *)
let check_array_elem span elem =
  if
    not
      (is_integer_ty elem || is_float_ty elem || elem = Sa_types.I1
       || elem = Sa_types.Ptr)
  then
    err span
      (Printf.sprintf
         "arrays of '%s' are not in the sla unit 17 subset (integer/bool/\
          float/string elements only)"
         (prim_name elem))

let elem_stride elem =
  match elem with
  | Sa_types.I1 | Sa_types.I8 | Sa_types.U8 -> 1
  | Sa_types.I16 | Sa_types.U16 -> 2
  | Sa_types.I32 | Sa_types.U32 -> 4
  | Sa_types.Ptr -> 16
  | _ -> 8

(* Array element types since unit 21 slice S1b: the primitive
   elements above plus declared struct/enum elements (the
   import52 chain fixture's [[ChainEntry; 4]]).  Vec, raw-ptr,
   nested-array and collection elements stay loud rejections. *)
let check_array_elem_ty span elem =
  match elem with
  | Prim t -> check_array_elem span t
  | Struct_ty _ | Enum_ty _ -> ()
  | Array_ty _ ->
      err span "nested arrays are not in the sla unit 7 subset"
  | Box_ty _ | Refcell_ty _ ->
      err span
        "arrays of Box/RefCell are not in the sla unit 21 subset \
         (Box/RefCell elements in a fixed array are a later slice)"
  | Vec_ty _ ->
      err span
        "arrays of Vec are not in the sla unit 21 subset (Vec          elements in a fixed array are a later slice)"
  | Raw_ptr ->
      err span
        "arrays of raw ptr are not in the sla unit 21 subset          (raw ptr elements are a later slice)"
  | Map_ty _ | Set_ty _ ->
      err span "arrays of maps/sets are not in the sla unit 21 subset"
  | Closure_ty _ ->
      err span
        "arrays of closures are not in the sla unit 12 subset          (closures cannot be stored)"
  | Iter_ty _ ->
      err span
        "arrays of iterators are not in the sla unit 20 subset          (iterators cannot be stored)"
  | Slice_ty inner ->
      (* An array of slice views: each slot is the 16-byte
         (ptr, len) pair, like a string element. *)
      check_slice_elem_with span ~declared:(fun _ -> true) inner
  | Ref_ty _ ->
      err span
        "arrays of references are not in the sla unit 21 subset \
         (references cannot be stored)"
  | Ty_var _ | Generic_ty _ ->
      err span "internal: generic type was not monomorphized"

(* ---- aggregate layouts (unit 7) ----

   Field sizes: integer/bool fields take their width, a string
   ([ptr]) field takes 16 bytes (pointer + length, the pair
   [len]/[str_eq]/[println] consume), arrays take [n * stride],
   nested aggregates take their layout size.  Offsets are
   naturally aligned (alignment = min(size, 8) for scalars, 8
   for aggregates/strings, the element stride for arrays).
   Enum payloads share the region after the 8-byte tag, sized
   by the largest variant payload.  Layouts are computed for
   every declaration before any function lowers; recursive
   aggregates (a struct containing itself by value) are loud
   errors, as they have no finite layout. *)

let align_up off align =
  if align <= 1 then off else ((off + align - 1) / align) * align

(* Size/alignment of scalar and array field types; aggregate
   field sizes come from the memoised layout computation in
   [build_layouts]. *)
let scalar_size_align span ty : int * int =
  match ty with
  | Prim t ->
      if is_integer_ty t || t = Sa_types.I1 then
        let s = elem_stride t in
        (s, s)
      else if t = Sa_types.Ptr then (16, 8)
      else
        err span
          (Printf.sprintf
             "fields of type '%s' are not in the sla unit 9 subset \
              (integer/bool/string fields, fixed arrays, and \
              declared struct/enum types; float fields are a \
              later unit)"
             (prim_name t))
  | Raw_ptr -> (8, 8) (* unit 20 slice B: a raw ptr field is one address *)
  | Array_ty (Prim elem, n) ->
      check_array_elem span elem;
      (n * elem_stride elem,
       if elem = Sa_types.Ptr then 8 else elem_stride elem)
  | Array_ty _ ->
      err span "internal: scalar_size_align on an aggregate-element array"
  | Vec_ty _ -> (32, 8) (* unit 19: a Vec field is its home; unit 21 S4b-3 route A: 32 bytes, +24 holds the current buffer root index *)
  | Box_ty elem ->
      (* unit 21 S2a2: a Box field is its 8-byte alloc-base
         slot, like a raw ptr field *)
      box_check_elem span elem;
      (8, 8)
  | Slice_ty elem ->
      (* unit 21 slice S2: a slice field is the (ptr, len)
         pair slot, like a string field *)
      check_slice_elem_with span ~declared:(fun _ -> true) elem;
      (16, 8)
  | Ref_ty _ ->
      err span
        "reference fields are not in the sla unit 21 subset \
         (references cannot be stored)"
  | Map_ty _ | Set_ty _ ->
      err span
        "map/set fields are not in the sla unit 10 subset (a \
         map or set cannot be a struct/enum field yet)"
  | Ty_var _ | Generic_ty _ ->
      err span "internal: generic type was not monomorphized"
  | _ -> err span "internal: scalar_size_align on an aggregate type"

let max_aggregate_size = 65536

(* Compute layouts for all struct/enum declarations.  Two
   passes: sizes may reference later declarations, so compute
   with memoised recursion over the declaration tables. *)
let build_layouts (prog : program) :
    (string, struct_layout) Hashtbl.t * (string, enum_layout) Hashtbl.t =
  let sdecls = Hashtbl.create 16 in
  let edecls = Hashtbl.create 16 in
  List.iter
    (fun d ->
       match d with
       | Struct sd ->
           if Hashtbl.mem sdecls sd.sname || Hashtbl.mem edecls sd.sname
           then
             err sd.sspan
               (Printf.sprintf "duplicate type declaration '%s'" sd.sname);
           let seen = ref [] in
           List.iter
             (fun (fname, _) ->
                if List.mem fname !seen then
                  err sd.sspan
                    (Printf.sprintf
                       "duplicate field '%s' in struct '%s'" fname sd.sname);
                seen := fname :: !seen)
             sd.sfields;
           Hashtbl.add sdecls sd.sname sd
       | Enum ed ->
           if Hashtbl.mem sdecls ed.ename || Hashtbl.mem edecls ed.ename
           then
             err ed.espan
               (Printf.sprintf "duplicate type declaration '%s'" ed.ename);
           Hashtbl.add edecls ed.ename ed
       | _ -> ())
    prog.decls;
  let structs = Hashtbl.create 16 in
  let enums = Hashtbl.create 16 in
  (* Unit 19: validate a Vec field's element type.  The field
     itself is the 24-byte Vec home, so an aggregate element
     needs only a declaration check, not a layout: [Vec<Self>]
     is not by-value recursion.  Wording matches
     [vec_check_elem]. *)
  let rec check_vec_field_elem span elem =
    match elem with
    | Prim t when is_integer_ty t || t = Sa_types.I1 -> ()
    | Prim Sa_types.Ptr -> () (* unit 20 slice C: string elements *)
    | Raw_ptr ->
        err span
          "Vec<ptr> is not in the sla unit 20 subset (raw ptr \
           elements are a later slice)"
    | Prim t ->
        err span
          (Printf.sprintf
             "Vec<%s> is not in the sla unit 9 subset (integer/\
              bool, struct/enum, and nested Vec elements; float \
              elements are a later unit)"
             (prim_name t))
    | Struct_ty name ->
        if not (Hashtbl.mem sdecls name) then
          err span (Printf.sprintf "struct '%s' is not declared" name)
    | Enum_ty name ->
        if not (Hashtbl.mem edecls name) then
          err span (Printf.sprintf "enum '%s' is not declared" name)
    | Vec_ty inner -> check_vec_field_elem span inner
    | Box_ty _ | Refcell_ty _ ->
        err span
          "Vec of Box/RefCell is not in the sla unit 21 subset \
           (Box/RefCell elements are a later slice)"
    | Array_ty _ ->
        err span "Vec of fixed arrays is not in the sla unit 8 subset"
    | Map_ty _ | Set_ty _ ->
        err span "Vec of maps/sets is not in the sla unit 10 subset"
    | Closure_ty _ ->
        err span
          "Vec of closures is not in the sla unit 12 subset \
           (closures cannot be stored)"
    | Iter_ty _ ->
        err span
          "Vec of iterators is not in the sla unit 20 subset \
           (iterators cannot be stored)"
    | Slice_ty inner ->
        (* A Vec of slice views: each slot is the 16-byte
           (ptr, len) pair; the view's element needs only the
           slice-element validity check. *)
        check_slice_elem_with span
          ~declared:(fun name ->
             Hashtbl.mem sdecls name || Hashtbl.mem edecls name)
          inner
    | Ref_ty _ ->
        err span
          "Vec of references is not in the sla unit 21 subset \
           (references cannot be stored)"
    | Ty_var _ | Generic_ty _ ->
        err span "internal: generic type was not monomorphized"
  in
  let rec size_align visiting span ty =
    match ty with
    | Array_ty (elem, n) ->
        (match elem with
         | Prim _ -> scalar_size_align span ty
         | Struct_ty _ | Enum_ty _ ->
             let (esize, ealign) = size_align visiting span elem in
             (n * align_up esize ealign, ealign)
         | _ -> check_array_elem_ty span elem; (0, 8))
    | Prim _ | Raw_ptr -> scalar_size_align span ty
    | Struct_ty name ->
        let sl = compute_struct visiting span name in
        (sl.sl_size, 8)
    | Enum_ty name ->
        let el = compute_enum visiting span name in
        (el.el_size, 8)
    | Vec_ty elem ->
        check_vec_field_elem span elem;
        (32, 8) (* unit 21 S4b-3 route A: 32-byte home, +24 root index *)
    | Box_ty elem ->
        (* unit 21 S2a2: a Box field is the 8-byte alloc-base
           slot; the payload needs validity, not a layout
           (it lives in the heap block). *)
        box_check_elem span elem;
        (8, 8)
    | Refcell_ty _elem ->
        (* unit 21 S3a L5: a RefCell field is the 8-byte
           alloc-base slot, like Box. *)
        (8, 8)
    | Map_ty _ | Set_ty _ -> scalar_size_align span ty
    | Closure_ty _ ->
        err span
          "closure values have no storage layout in sla unit \
           12 (closures cannot be struct/enum fields)"
    | Iter_ty _ ->
        err span
          "iterator values have no storage layout in sla unit \
           20 (iterators cannot be struct/enum fields)"
    | Slice_ty elem ->
        (* unit 21 slice S2: a slice field is the 16-byte
           (ptr, len) pair slot; the element needs validity,
           not a layout (the view aliases the owner's slots). *)
        check_slice_elem_with span
          ~declared:(fun name ->
             Hashtbl.mem sdecls name || Hashtbl.mem edecls name)
          elem;
        (16, 8)
    | Ref_ty _ ->
        err span
          "reference values have no storage layout in sla unit \
           21 (references cannot be struct/enum fields)"
    | Ty_var _ | Generic_ty _ ->
        err span "internal: generic type was not monomorphized"
  and compute_struct visiting span name =
    match Hashtbl.find_opt structs name with
    | Some sl -> sl
    | None ->
        if List.mem name visiting then
          err span
            (Printf.sprintf
               "struct '%s' contains itself by value; recursive \
                aggregates have no finite layout in sla unit 7"
               name);
        (match Hashtbl.find_opt sdecls name with
         | None -> err span (Printf.sprintf "struct '%s' is not declared" name)
         | Some sd ->
             let visiting = name :: visiting in
             let off = ref 0 in
             let laid =
               List.map
                 (fun (fname, fty) ->
                    let (size, align) = size_align visiting sd.sspan fty in
                    off := align_up !off align;
                    let o = !off in
                    off := !off + size;
                    (fname, fty, o))
                 sd.sfields
             in
             if !off > max_aggregate_size then
               err sd.sspan
                 (Printf.sprintf
                    "struct '%s' layout is %d bytes, over the sla \
                     unit 7 cap of %d"
                    name !off max_aggregate_size);
             let sl = { sl_fields = laid; sl_size = !off } in
             Hashtbl.add structs name sl;
             sl)
  and compute_enum visiting span name =
    match Hashtbl.find_opt enums name with
    | Some el -> el
    | None ->
        if List.mem name visiting then
          err span
            (Printf.sprintf
               "enum '%s' contains itself by value; recursive \
                aggregates have no finite layout in sla unit 7"
               name);
        (match Hashtbl.find_opt edecls name with
         | None -> err span (Printf.sprintf "enum '%s' is not declared" name)
         | Some ed ->
             let visiting = name :: visiting in
             (* Effective discriminants: explicit values only on
                fieldless variants, auto-increment from 0 (or
                previous + 1), duplicates rejected — the
                referee parser's rules. *)
             let next_auto = ref 0L in
             let seen_disc = ref [] in
             let seen_var = ref [] in
             let payload_size = ref 0 in
             let variants =
               List.map
                 (fun (v : enum_variant) ->
                    if List.mem v.vname !seen_var then
                      err v.vspan
                        (Printf.sprintf
                           "duplicate variant '%s' in enum '%s'"
                           v.vname name);
                    seen_var := v.vname :: !seen_var;
                    let seen_f = ref [] in
                    List.iter
                      (fun (fname, _) ->
                         if List.mem fname !seen_f then
                           err v.vspan
                             (Printf.sprintf
                                "duplicate payload field '%s' in \
                                 variant '%s::%s'"
                                fname name v.vname);
                         seen_f := fname :: !seen_f)
                      v.vfields;
                    (match v.vdisc with
                     | Some _ when v.vfields <> [] ->
                         err v.vspan
                           (Printf.sprintf
                              "variant '%s::%s' has payload fields \
                               and an explicit discriminant; the \
                               referee grammar allows explicit \
                               discriminants only on fieldless \
                               variants"
                              name v.vname)
                     | _ -> ());
                    let disc =
                      match v.vdisc with
                      | Some d -> d
                      | None -> !next_auto
                    in
                    if List.mem disc !seen_disc then
                      err v.vspan
                        (Printf.sprintf
                           "duplicate discriminant %Ld in enum '%s' \
                            (variant '%s')"
                           disc name v.vname);
                    seen_disc := disc :: !seen_disc;
                    next_auto := Int64.add disc 1L;
                    let off = ref 8 in
                    let laid =
                      List.map
                        (fun (fname, fty) ->
                           let (size, align) =
                             size_align visiting v.vspan fty
                           in
                           off := align_up !off align;
                           let o = !off in
                           off := !off + size;
                           (fname, fty, o))
                        v.vfields
                    in
                    payload_size := max !payload_size (!off - 8);
                    (v.vname, disc, laid, v.vtuple))
                 ed.evariants
             in
             let size = 8 + !payload_size in
             if size > max_aggregate_size then
               err ed.espan
                 (Printf.sprintf
                    "enum '%s' layout is %d bytes, over the sla \
                     unit 7 cap of %d"
                    name size max_aggregate_size);
             let el = { el_variants = variants; el_size = size } in
             Hashtbl.add enums name el;
             el)
  in
  Hashtbl.iter (fun name sd -> ignore (compute_struct [] sd.sspan name)) sdecls;
  Hashtbl.iter (fun name ed -> ignore (compute_enum [] ed.espan name)) edecls;
  (structs, enums)

let struct_layout ctx span name =
  match Hashtbl.find_opt ctx.structs name with
  | Some sl -> sl
  | None -> err span (Printf.sprintf "struct '%s' is not declared" name)

let enum_layout ctx span name =
  match Hashtbl.find_opt ctx.enums name with
  | Some el -> el
  | None -> err span (Printf.sprintf "enum '%s' is not declared" name)

let aggregate_size ctx span = function
  | Struct_ty name -> (struct_layout ctx span name).sl_size
  | Enum_ty name -> (enum_layout ctx span name).el_size
  | ty -> err span (Printf.sprintf "type %s is not an aggregate" (ty_name ty))

(* Register (or reuse) an [@const utf8] blob for [content] and
   return its ptr operand text ([&SLA_STR_n]). *)
let string_const ctx content =
  match Hashtbl.find_opt ctx.consts content with
  | Some name -> "&" ^ name
  | None ->
      let name =
        Printf.sprintf "SLA_STR_%d" (Hashtbl.length ctx.consts + 1)
      in
      Hashtbl.add ctx.consts content name;
      ctx.const_order <- name :: ctx.const_order;
      Hashtbl.replace ctx.str_info ("&" ^ name)
        (String.length content, content);
      Hashtbl.replace ctx.str_lens ("&" ^ name)
        (string_of_int (String.length content));
      Hashtbl.replace ctx.str_maxlen ("&" ^ name) (String.length content);
      Hashtbl.replace ctx.str_durable ("&" ^ name) true;
      "&" ^ name

(* Call-argument text for a string ptr operand at a [&ptr]
   parameter: [&SLA_STR_n] consts already carry the borrow
   prefix; register buffers need it added (SA call-site
   prefixes must match the signature exactly). *)
let borrow_text text =
  if String.length text > 0 && text.[0] = '&' then text else "&" ^ text

let escape_utf8 content =
  let b = Buffer.create (String.length content + 8) in
  String.iter
    (fun c ->
       match c with
       | '"' -> Buffer.add_string b "\\\""
       | '\\' -> Buffer.add_string b "\\\\"
       | '\n' -> Buffer.add_string b "\\n"
       | '\t' -> Buffer.add_string b "\\t"
       | '\r' -> Buffer.add_string b "\\r"
       | c when Char.code c < 0x20 || Char.code c = 0x7f ->
           Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c))
       | c -> Buffer.add_char b c)
    content;
  Buffer.contents b

(* Magnitude of an integer lexeme modulo 2^64, with the
   referee's parse bound (decimal <= u64 max, hex <= 16 digits;
   the referee parser reads unsuffixed literals as i64, so a
   magnitude past i64 max is rejected by the fits check at
   [i64] below, matching its parse failure).  Returns
   [(bits, magnitude_ok)]. *)
let int_lit_bits lexeme suffix_ty =
  let clean =
    let b = Buffer.create (String.length lexeme) in
    String.iter (fun c -> if c <> '_' then Buffer.add_char b c) lexeme;
    Buffer.contents b
  in
  let strip_suffix s =
    match suffix_ty with
    | None -> s
    | Some _ ->
        let suffixes = [ "isize"; "usize"; "i16"; "i32"; "i64"; "u16";
                         "u32"; "u64"; "i8"; "u8" ] in
        let rec go = function
          | [] -> s
          | suf :: rest ->
              let m = String.length suf and n = String.length s in
              if n > m && String.sub s (n - m) m = suf then
                String.sub s 0 (n - m)
              else go rest
        in
        go suffixes
  in
  let digits = strip_suffix clean in
  let is_hex =
    String.length digits > 2 && digits.[0] = '0'
    && (digits.[1] = 'x' || digits.[1] = 'X')
  in
  let magnitude_ok =
    if is_hex then begin
      let hexpart = String.sub digits 2 (String.length digits - 2) in
      let trimmed =
        let rec drop i =
          if i < String.length hexpart && hexpart.[i] = '0' then drop (i + 1)
          else String.sub hexpart i (String.length hexpart - i)
        in
        drop 0
      in
      String.length trimmed <= 16
    end else begin
      let trimmed =
        let rec drop i =
          if i < String.length digits && digits.[i] = '0' then drop (i + 1)
          else String.sub digits i (String.length digits - i)
        in
        drop 0
      in
      let max_u64 = "18446744073709551615" in
      String.length trimmed < String.length max_u64
      || (String.length trimmed = String.length max_u64 && trimmed <= max_u64)
    end
  in
  let bits =
    if is_hex then begin
      let acc = ref 0L in
      String.iter
        (fun c ->
           let d =
             if c >= '0' && c <= '9' then Char.code c - Char.code '0'
             else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
             else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
             else -1
           in
           if d >= 0 then
             acc := Int64.add (Int64.mul !acc 16L) (Int64.of_int d))
        (String.sub digits 2 (String.length digits - 2));
      !acc
    end else begin
      let acc = ref 0L in
      String.iter
        (fun c ->
           if c >= '0' && c <= '9' then
             acc := Int64.add (Int64.mul !acc 10L)
                      (Int64.of_int (Char.code c - Char.code '0')))
        digits;
      !acc
    end
  in
  (bits, magnitude_ok)

(* Whether [lexeme] (with a folded unary minus when [neg])
   fits in [ty] (unit 16 value-aware literal typing). *)
let int_lit_fits lexeme suffix_ty ty ~neg =
  let (bits, magnitude_ok) = int_lit_bits lexeme suffix_ty in
  if not magnitude_ok then false
  else begin
    let width = Sa_types.prim_type_bits ty in
    if is_signed_ty ty then begin
      if neg then
        (* magnitude <= 2^(width-1) *)
        let limit = Int64.shift_left 1L (width - 1) in
        Int64.unsigned_compare bits limit <= 0
      else
        let limit = Int64.sub (Int64.shift_left 1L (width - 1)) 1L in
        Int64.unsigned_compare bits limit <= 0
    end else if neg then bits = 0L
    else if width >= 64 then true
    else
      let limit = Int64.sub (Int64.shift_left 1L width) 1L in
      Int64.unsigned_compare bits limit <= 0
  end

(* Parse an integer lexeme into (rendered immediate text, fits) for
   [ty].  [neg] folds a unary minus into the literal so that
   [-2147483648] is accepted for i32. *)
let int_operand span lexeme suffix_ty ty ~neg =
  let (bits, magnitude_ok) = int_lit_bits lexeme suffix_ty in
  if not magnitude_ok then
    err span (Printf.sprintf "integer literal '%s' is out of range" lexeme);
  if not (int_lit_fits lexeme suffix_ty ty ~neg) then
    err span
      (Printf.sprintf "integer literal '%s' does not fit in %s" lexeme
         (prim_name ty));
  let unsigned_decimal v =
    if v = 0L then "0"
    else begin
      let buf = Buffer.create 20 in
      let rec go x =
        if x <> 0L then begin
          let d = Int64.unsigned_rem x 10L in
          go (Int64.unsigned_div x 10L);
          Buffer.add_char buf (Char.chr (Char.code '0' + Int64.to_int d))
        end
      in
      go v;
      Buffer.contents buf
    end
  in
  let rendered =
    if neg then Int64.to_string (Int64.neg bits)
    else if is_signed_ty ty then Int64.to_string bits
    else unsigned_decimal bits
  in
  Imm rendered

(* ---- top-level const evaluation (unit 8) ----

   Integer const expressions fold at lowering time in [int64]
   and wrap to the declared width (the same wrap runtime
   arithmetic gets from [trunc]); bool consts fold comparisons
   and logicals; string consts fold literals and [+].  A const
   may reference earlier consts only.  Float consts (unit 9)
   fold literals and [+ - * /] over earlier float consts in
   host [float] arithmetic, which is IEEE double exactly as
   the runtime [fadd] family computes; mixed int/float const
   arithmetic rejects loudly, mirroring expression typing. *)

let const_bits_of_lexeme span lexeme suffix_ty =
  (* Range-check through [int_operand] at [i64] (magnitude
     bound), then recompute the modulo-2^64 bits. *)
  ignore (int_operand span lexeme suffix_ty Sa_types.I64 ~neg:false);
  let clean =
    let b = Buffer.create (String.length lexeme) in
    String.iter (fun c -> if c <> '_' then Buffer.add_char b c) lexeme;
    Buffer.contents b
  in
  let digits =
    match suffix_ty with
    | None -> clean
    | Some _ ->
        let suffixes = [ "isize"; "usize"; "i16"; "i32"; "i64"; "u16";
                         "u32"; "u64"; "i8"; "u8" ] in
        let rec go = function
          | [] -> clean
          | suf :: rest ->
              let m = String.length suf and n = String.length clean in
              if n > m && String.sub clean (n - m) m = suf then
                String.sub clean 0 (n - m)
              else go rest
        in
        go suffixes
  in
  if
    String.length digits > 2 && digits.[0] = '0'
    && (digits.[1] = 'x' || digits.[1] = 'X')
  then begin
    let acc = ref 0L in
    String.iter
      (fun c ->
         let d =
           if c >= '0' && c <= '9' then Char.code c - Char.code '0'
           else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
           else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
           else -1
         in
         if d >= 0 then
           acc := Int64.add (Int64.mul !acc 16L) (Int64.of_int d))
      (String.sub digits 2 (String.length digits - 2));
    !acc
  end else begin
    let acc = ref 0L in
    String.iter
      (fun c ->
         if c >= '0' && c <= '9' then
           acc := Int64.add (Int64.mul !acc 10L)
                    (Int64.of_int (Char.code c - Char.code '0')))
      digits;
    !acc
  end

let wrap_bits bits ty =
  let width = Sa_types.prim_type_bits ty in
  if width >= 64 then bits
  else begin
    let masked =
      Int64.logand bits (Int64.sub (Int64.shift_left 1L width) 1L)
    in
    if is_signed_ty ty && Int64.logand masked (Int64.shift_left 1L (width - 1)) <> 0L
    then Int64.logor masked (Int64.shift_left (-1L) width)
    else masked
  end

let const_lookup ctx span name =
  match Hashtbl.find_opt ctx.const_values name with
  | Some cv -> cv
  | None ->
      err span
        (Printf.sprintf
           "const expression references '%s', which is not an \
            earlier top-level const"
           name)

let rec eval_const_int ctx ty (e : expr) : int64 =
  let w v = wrap_bits v ty in
  match e.edesc with
  | Int_lit (lexeme, suf) -> w (const_bits_of_lexeme e.espan lexeme suf)
  | Ident name ->
      (match (const_lookup ctx e.espan name).cv_val with
       | `Int v -> w v
       | _ ->
           err e.espan
             (Printf.sprintf "const '%s' is not an integer const" name))
  | Unary (Neg, inner) -> w (Int64.neg (eval_const_int ctx ty inner))
  | Unary (Bit_not, inner) -> w (Int64.lognot (eval_const_int ctx ty inner))
  | Cast (inner, Prim pt) when is_integer_ty pt ->
      if const_expr_is_float ctx inner then
        w (Int64.of_float (eval_const_float ctx inner))
      else w (eval_const_int ctx pt inner)
  | Cast (_, _) ->
      err e.espan
        "only numeric casts are allowed in const expressions \
         in sla unit 9"
  | Binary (op, a, b) ->
      let x = eval_const_int ctx ty a in
      let y = eval_const_int ctx ty b in
      (match op with
       | Add -> w (Int64.add x y)
       | Sub -> w (Int64.sub x y)
       | Mul -> w (Int64.mul x y)
       | Div ->
           if y = 0L then err e.espan "const division by zero";
           w (if is_signed_ty ty then Int64.div x y
              else Int64.unsigned_div x y)
       | Rem ->
           if y = 0L then err e.espan "const division by zero";
           w (if is_signed_ty ty then Int64.rem x y
              else Int64.unsigned_rem x y)
       | Bit_and -> w (Int64.logand x y)
       | Bit_or -> w (Int64.logor x y)
       | Bit_xor -> w (Int64.logxor x y)
       | Shl ->
           w (Int64.shift_left x (Int64.to_int (Int64.logand y 63L)))
       | Shr ->
           w (if is_signed_ty ty
              then Int64.shift_right x (Int64.to_int (Int64.logand y 63L))
              else Int64.shift_right_logical x
                     (Int64.to_int (Int64.logand y 63L)))
       | _ ->
           err e.espan
             "this operator is not allowed in an integer const \
              expression in sla unit 8")
  | Float_lit _ ->
      err e.espan
        "float literal in an integer const expression (declare \
         the const f64, or cast explicitly)"
  | _ ->
      err e.espan
        "const expressions in sla unit 8 are integer/bool/string \
         literals, earlier consts, and arithmetic over them"

and eval_const_float ctx (e : expr) : float =
  match e.edesc with
  | Float_lit f -> f
  | Ident name ->
      (match (const_lookup ctx e.espan name).cv_val with
       | `Float f -> f
       | _ ->
           err e.espan
             (Printf.sprintf "const '%s' is not a float const" name))
  | Unary (Neg, inner) -> -.eval_const_float ctx inner
  | Cast (inner, Prim pt) when is_float_ty pt ->
      if const_expr_is_float ctx inner then eval_const_float ctx inner
      else begin
        (* Integer const cast to f64 ([3 as f64]): convert by
           the source signedness (an int const reference keeps
           its declared signedness; a bare integer expression
           converts signed, as [sitofp] on a generic integer
           literal does). *)
        let (v, signed) =
          match inner.edesc with
          | Ident name ->
              let cv = const_lookup ctx inner.espan name in
              (match cv.cv_val with
               | `Int v ->
                   (v,
                    match cv.cv_ty with
                    | Prim t -> is_signed_ty t
                    | _ -> true)
               | _ ->
                   err inner.espan
                     (Printf.sprintf
                        "const '%s' is not an integer const" name))
          | _ -> (eval_const_int ctx Sa_types.I64 inner, true)
        in
        if signed || v >= 0L then Int64.to_float v
        else 18446744073709551616.0 +. Int64.to_float v
      end
  | Cast (_inner, Prim pt) when is_integer_ty pt ->
      (* A float const cast through an integer type and back
         ([(7.9 as i32) as f64] reaches here only via the
         outer f64 arm's integer path); a bare integer cast
         in float position is a type error. *)
      err e.espan
        (Printf.sprintf
           "integer cast to %s in a float const expression \
            (cast the result to f64 explicitly)"
           (prim_name pt))
  | Cast (_, _) ->
      err e.espan
        "only numeric casts are allowed in float const \
         expressions in sla unit 9"
  | Binary (op, a, b) ->
      let x = eval_const_float ctx a in
      let y = eval_const_float ctx b in
      (match op with
       | Add -> x +. y
       | Sub -> x -. y
       | Mul -> x *. y
       | Div -> x /. y
       | _ ->
           err e.espan
             "this operator is not allowed in a float const \
              expression in sla unit 9 (only + - * /)")
  | Int_lit _ ->
      err e.espan
        "integer literal in a float const expression (write a \
         float literal or an explicit cast)"
  | _ ->
      err e.espan
        "float const expressions in sla unit 9 are float \
         literals, earlier float consts, and + - * / over them"

(* Whether a const expression is float-typed by shape (for
   bool const comparisons, which fold either integer or float
   comparisons). *)
and const_expr_is_float ctx (e : expr) : bool =
  match e.edesc with
  | Float_lit _ -> true
  | Ident name ->
      (match Hashtbl.find_opt ctx.const_values name with
       | Some { cv_val = `Float _; _ } -> true
       | _ -> false)
  | Unary (Neg, inner) -> const_expr_is_float ctx inner
  | Cast (_, Prim pt) -> is_float_ty pt
  | Binary (op, a, b) ->
      (match op with
       | Add | Sub | Mul | Div ->
           const_expr_is_float ctx a || const_expr_is_float ctx b
       | _ -> false)
  | _ -> false

(* FB-025: [stack_alloc] size constant evaluation, mirroring the
   referee's [intConstantExprValue] (lowering_rules.zig): a
   checked i64 fold over literals, int consts, casts and
   [+ - * / % & | ^ << >>].  Overflow (including [MIN / -1]
   and [MIN % -1]) and division by zero abandon the fold
   instead of trapping; the caller falls back to the
   referee's default size 16.  [`Runtime] means the size is
   not a constant expression at all and keeps the runtime
   lowering. *)
and const_size_value ctx (e : expr)
    : [ `Value of int64 | `Abandon | `Runtime ] =
  let both a b f =
    match (const_size_value ctx a, const_size_value ctx b) with
    | `Value x, `Value y -> f x y
    | `Runtime, _ | _, `Runtime -> `Runtime
    | _ -> `Abandon
  in
  match e.edesc with
  | Int_lit (lexeme, suf) ->
      (try `Value (const_bits_of_lexeme e.espan lexeme suf)
       with Sla_error.Error _ -> `Abandon)
  | Ident name ->
      (match Hashtbl.find_opt ctx.const_values name with
       | Some { cv_val = `Int v; _ } -> `Value v
       | _ -> `Runtime)
  | Cast (inner, _) -> const_size_value ctx inner
  | Binary (op, a, b) ->
      (match op with
       | Add ->
           both a b (fun x y ->
             let r = Int64.add x y in
             if (x > 0L && y > 0L && r < 0L)
                || (x < 0L && y < 0L && r > 0L)
             then `Abandon else `Value r)
       | Sub ->
           both a b (fun x y ->
             let r = Int64.sub x y in
             if (x > 0L && y < 0L && r < 0L)
                || (x < 0L && y > 0L && r > 0L)
             then `Abandon else `Value r)
       | Mul ->
           both a b (fun x y ->
             let r = Int64.mul x y in
             if x <> 0L && Int64.div r x <> y then `Abandon
             else `Value r)
       | Div ->
           both a b (fun x y ->
             if y = 0L || (x = Int64.min_int && y = -1L)
             then `Abandon else `Value (Int64.div x y))
       | Rem ->
           both a b (fun x y ->
             if y = 0L || (x = Int64.min_int && y = -1L)
             then `Abandon else `Value (Int64.rem x y))
       | Bit_and -> both a b (fun x y -> `Value (Int64.logand x y))
       | Bit_or -> both a b (fun x y -> `Value (Int64.logor x y))
       | Bit_xor -> both a b (fun x y -> `Value (Int64.logxor x y))
       | Shl ->
           both a b (fun x y ->
             if y >= 0L && y < 64L
             then `Value (Int64.shift_left x (Int64.to_int y))
             else `Abandon)
       | Shr ->
           both a b (fun x y ->
             if y >= 0L && y < 64L
             then `Value (Int64.shift_right x (Int64.to_int y))
             else `Abandon)
       | _ -> `Runtime)
  | _ -> `Runtime

and eval_const_bool ctx (e : expr) : bool =
  match e.edesc with
  | Bool_lit b -> b
  | Ident name ->
      (match (const_lookup ctx e.espan name).cv_val with
       | `Bool b -> b
       | _ ->
           err e.espan
             (Printf.sprintf "const '%s' is not a bool const" name))
  | Unary (Not, inner) -> not (eval_const_bool ctx inner)
  | Binary (And, a, b) -> eval_const_bool ctx a && eval_const_bool ctx b
  | Binary (Or, a, b) -> eval_const_bool ctx a || eval_const_bool ctx b
  | Binary (op, a, b) ->
      if const_expr_is_float ctx a || const_expr_is_float ctx b then begin
        let x = eval_const_float ctx a in
        let y = eval_const_float ctx b in
        match op with
        | Eq -> x = y
        | Ne -> x <> y
        | Lt -> x < y
        | Le -> x <= y
        | Gt -> x > y
        | Ge -> x >= y
        | _ ->
            err e.espan
              "this operator is not allowed in a bool const \
               expression in sla unit 8"
      end else begin
        let x = eval_const_int ctx Sa_types.I64 a in
        let y = eval_const_int ctx Sa_types.I64 b in
        match op with
        | Eq -> x = y
        | Ne -> x <> y
        | Lt -> Int64.compare x y < 0
        | Le -> Int64.compare x y <= 0
        | Gt -> Int64.compare x y > 0
        | Ge -> Int64.compare x y >= 0
        | _ ->
            err e.espan
              "this operator is not allowed in a bool const \
               expression in sla unit 8"
      end
  | _ ->
      err e.espan
        "bool const expressions in sla unit 8 are literals, \
         earlier bool consts, comparisons, and logicals"

and eval_const_str ctx (e : expr) : string =
  match e.edesc with
  | String_lit s -> s
  | Ident name ->
      (match (const_lookup ctx e.espan name).cv_val with
       | `Str s -> s
       | _ ->
           err e.espan
             (Printf.sprintf "const '%s' is not a string const" name))
  | Binary (Add, a, b) -> eval_const_str ctx a ^ eval_const_str ctx b
  | _ ->
      err e.espan
        "string const expressions in sla unit 8 are string \
         literals, earlier string consts, and [+] over them"

(* Evaluate and register every top-level const, in declaration
   order.  Called once from [lower_program] before any
   function lowers. *)
let build_consts ctx (prog : program) =
  List.iter
    (fun d ->
       match d with
       | Const cd ->
           if Hashtbl.mem ctx.const_values cd.cname then
             err cd.cspan
               (Printf.sprintf "duplicate const '%s'" cd.cname);
           (* Redeclaration (unit 18): the top-level value
              namespace is shared, so a const may not reuse a
              function name.  [ctx.sigs] is complete before
              [build_consts] runs, so the check is
              declaration-order independent. *)
           if Hashtbl.mem ctx.sigs cd.cname then
             err cd.cspan
               (Printf.sprintf
                  "const '%s' redeclares function '%s' in sla \
                   unit 18 (a top-level const and a function may \
                   not share a name)"
                  cd.cname cd.cname);
           let cv =
             match cd.cty with
             | Prim t when is_integer_ty t ->
                 { cv_ty = cd.cty;
                   cv_val = `Int (eval_const_int ctx t cd.cvalue) }
             | Prim Sa_types.I1 ->
                 { cv_ty = cd.cty;
                   cv_val = `Bool (eval_const_bool ctx cd.cvalue) }
             | Prim Sa_types.Ptr ->
                 { cv_ty = cd.cty;
                   cv_val = `Str (eval_const_str ctx cd.cvalue) }
             | Prim t when is_float_ty t ->
                 { cv_ty = cd.cty;
                   cv_val = `Float (eval_const_float ctx cd.cvalue) }
             | Prim t ->
                 err cd.cspan
                   (Printf.sprintf
                      "consts of type '%s' are not in the sla \
                       unit 9 subset (integer/bool/string/float \
                       consts)"
                      (prim_name t))
             | Array_ty (Prim elem, n) ->
                 check_array_elem cd.cspan elem;
                 let eval_elem (el : expr) : const_scalar =
                   if is_integer_ty elem then
                     `Int (eval_const_int ctx elem el)
                   else if elem = Sa_types.I1 then
                     `Bool (eval_const_bool ctx el)
                   else if elem = Sa_types.Ptr then
                     `Str (eval_const_str ctx el)
                   else if is_float_ty elem then
                     `Float (eval_const_float ctx el)
                   else
                     err el.espan
                       (Printf.sprintf
                          "const array elements of type '%s' are \
                           not in the sla unit 17 subset"
                          (prim_name elem))
                 in
                 let elems =
                   match cd.cvalue.edesc with
                   | Array_lit els ->
                       if List.length els <> n then
                         err cd.cvalue.espan
                           (Printf.sprintf
                              "const array literal has %d element(s) \
                               but the declared type is %s"
                              (List.length els) (ty_name cd.cty));
                       List.map eval_elem els
                   | Array_repeat (v, m) ->
                       if m <> n then
                         err cd.cvalue.espan
                           (Printf.sprintf
                              "const array repeat has %d element(s) \
                               but the declared type is %s"
                              m (ty_name cd.cty));
                       let x = eval_elem v in
                       List.init n (fun _ -> x)
                   | Ident other ->
                       (match
                          (const_lookup ctx cd.cvalue.espan other).cv_val
                        with
                        | `Arr els ->
                            if List.length els <> n then
                              err cd.cvalue.espan
                                (Printf.sprintf
                                   "const '%s' has %d element(s) but \
                                    the declared type is %s"
                                   other (List.length els)
                                   (ty_name cd.cty));
                            els
                        | _ ->
                            err cd.cvalue.espan
                              (Printf.sprintf
                                 "const '%s' is not an array const"
                                 other))
                   | _ ->
                       err cd.cvalue.espan
                         "array const values in sla unit 17 are \
                          array literals, repeats, or earlier \
                          array consts"
                 in
                 { cv_ty = cd.cty; cv_val = `Arr elems }
             | _ ->
                 err cd.cspan
                   (Printf.sprintf
                      "consts of type '%s' are not in the sla \
                       unit 8 subset (integer/bool/string consts)"
                      (ty_name cd.cty))
           in
           Hashtbl.add ctx.const_values cd.cname cv
       | _ -> ())
    prog.decls

(* Render a const value as an operand in expression position. *)
let const_operand ctx _span _name (cv : const_value) : operand * ty =
  match cv.cv_val with
  | `Int v ->
      let rendered =
        match cv.cv_ty with
        | Prim t when is_signed_ty t -> Int64.to_string v
        | Prim _ ->
            if v >= 0L then Int64.to_string v
            else
              (* unsigned decimal for high-bit u64 values *)
              let buf = Buffer.create 20 in
              let rec go x =
                if x <> 0L then begin
                  let d = Int64.unsigned_rem x 10L in
                  go (Int64.unsigned_div x 10L);
                  Buffer.add_char buf
                    (Char.chr (Char.code '0' + Int64.to_int d))
                end
              in
              go v;
              Buffer.contents buf
        | _ -> Int64.to_string v
      in
      (Imm rendered, cv.cv_ty)
  | `Bool b -> (Imm (if b then "1" else "0"), Prim Sa_types.I1)
  | `Str s -> (Imm (string_const ctx s), Prim Sa_types.Ptr)
  | `Float f -> (Imm (float_text f), Prim Sa_types.F64)
  | `Arr elems ->
      (* Array const (unit 17): materialise a fresh home at
         each use, like an array literal, so callers get
         value semantics and the const itself stays
         immutable (writes go to the copy, never back). *)
      (match cv.cv_ty with
       | Array_ty (Prim elem, n) ->
           let home = fresh_reg ctx in
           emit ctx
             (Printf.sprintf "%s = stack_alloc %d" home
                (max 1 (n * elem_stride elem)));
           List.iteri
             (fun i (sc : const_scalar) ->
                let off = i * elem_stride elem in
                (match sc with
                 | `Int v ->
                     let text =
                       if is_signed_ty elem || v >= 0L then
                         Int64.to_string v
                       else
                         let buf = Buffer.create 20 in
                         let rec go x =
                           if x <> 0L then begin
                             let d = Int64.unsigned_rem x 10L in
                             go (Int64.unsigned_div x 10L);
                             Buffer.add_char buf
                               (Char.chr
                                  (Char.code '0' + Int64.to_int d))
                           end
                         in
                         go v;
                         Buffer.contents buf
                     in
                     let text =
                       match elem with
                       | Sa_types.I8 | Sa_types.I16 | Sa_types.I32
                       | Sa_types.U8 | Sa_types.U16 | Sa_types.U32 ->
                           let r = fresh_reg ctx in
                           emit ctx
                             (Printf.sprintf "%s = trunc %s as %s" r
                                text (prim_name elem));
                           r
                       | _ -> text
                     in
                     emit ctx
                       (Printf.sprintf "store %s+%d, %s as %s" home
                          off text (prim_name elem))
                 | `Bool b ->
                     emit ctx
                       (Printf.sprintf "store %s+%d, %s as i1" home
                          off (if b then "1" else "0"))
                 | `Str s ->
                     let text = string_const ctx s in
                     emit ctx
                       (Printf.sprintf "store %s+%d, %s as ptr" home
                          off text);
                     emit ctx
                       (Printf.sprintf "store %s+%d, %d as u64" home
                          (off + 8) (String.length s))
                 | `Float f ->
                     emit ctx
                       (Printf.sprintf "store %s+%d, %s as %s" home
                          off (float_text f) (prim_name elem))))
             elems;
           (Reg home, cv.cv_ty)
       | _ -> err _span "internal: array const without array type")

let wrap ctx span operand ty =
  match ty with
  | Sa_types.I8 | Sa_types.I16 | Sa_types.I32
  | Sa_types.U8 | Sa_types.U16 | Sa_types.U32 ->
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = trunc %s as %s" r (operand_text operand)
           (prim_name ty));
      Reg r
  | Sa_types.I64 | Sa_types.U64 | Sa_types.I1 -> operand
  | Sa_types.F64 -> operand
  | _ ->
      err span
        (Printf.sprintf "cannot wrap a value of type '%s'" (prim_name ty))

let ensure_reg ctx operand ty =
  match operand with
  | Reg _ -> operand
  | Imm s ->
      (* A [&SLA_STR_n] const operand must materialise through a
         borrow temp first (unit 21 S4a): the flattener parses
         [&<src>] as a borrow whose source must be a bare
         register/@const name, so [&SLA_STR_1 as u64] traps
         ForbiddenSyntax ("borrow source must be a register").
         Borrow bare, then cast the register. *)
      let src =
        if String.length s > 0 && s.[0] = '&' then begin
          let t = fresh_reg ctx in
          emit ctx (Printf.sprintf "%s = %s" t s);
          t
        end
        else s
      in
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = %s as %s" r src (prim_name ty));
      Reg r

(* Copy a register operand through a value-preserving op so the
   destination slot owns a fresh SA object.  A plain [dst = src]
   copy aliases the source register's object in the Referee's
   state model; two loop-carried slots initialised from the same
   source register then conflict at the back-edge merge
   (UseAfterMove, referee demos 429/432).  Op results are fresh
   objects, so routing copies through [add]/[eq] keeps every
   slot independent. *)
let copy_operand ctx span operand ty =
  match operand with
  | Imm _ -> operand
  | Reg r ->
      let t = fresh_reg ctx in
      (match ty with
       | Sa_types.I1 -> emit ctx (Printf.sprintf "%s = eq %s, 1" t r)
       | Sa_types.F64 ->
           (* [fmul] by 1.0 is exact for every finite value and
              preserves -0.0/inf signs, unlike an integer [add]
              on the bit pattern. *)
           emit ctx (Printf.sprintf "%s = fmul %s, 1.0" t r)
       | _ -> emit ctx (Printf.sprintf "%s = add %s, 0" t r));
      wrap ctx span (Reg t) ty

(* Convert an integer operand to another integer type (the
   referee checker coerces integer widths in assignment, return,
   argument and binary positions; bool is never coerced).
   Narrowing truncates; widening sign- or zero-extends by the
   source signedness.  Float conversions (unit 9) go through
   [sitofp]/[uitofp] (by source signedness) and [fptosi]
   (truncation toward zero, the referee's [as] cast semantics);
   they are reached only from explicit casts, never from
   [coerce] (the referee's typesEqual keeps int and float
   apart). *)
let convert ctx span (opnd : operand) from_ty to_ty =
  if from_ty = to_ty then opnd
  else if is_integer_ty from_ty && is_float_ty to_ty then begin
    let r = fresh_reg ctx in
    emit ctx
      (Printf.sprintf "%s = %s %s as f64" r
         (if is_signed_ty from_ty then "sitofp" else "uitofp")
         (operand_text opnd));
    Reg r
  end else if is_float_ty from_ty && is_integer_ty to_ty then begin
    (* [fptosi] to i64 first, then [wrap]: the interpreter's
       fptosi masks to the target width without sign
       extension, while [trunc] sign-extends signed targets
       in both backends, so narrow signed results keep their
       sign. *)
    let r = fresh_reg ctx in
    emit ctx
      (Printf.sprintf "%s = fptosi %s as i64" r (operand_text opnd));
    wrap ctx span (Reg r) to_ty
  end else if is_integer_ty from_ty && is_integer_ty to_ty then begin
    let wf = Sa_types.prim_type_bits from_ty in
    let wt = Sa_types.prim_type_bits to_ty in
    if wt < wf then wrap ctx span opnd to_ty
    else if wt = wf then wrap ctx span opnd to_ty
    else begin
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s as %s" r
           (if is_signed_ty from_ty then "sext" else "zext")
           (operand_text opnd) (prim_name to_ty));
      Reg r
    end
  end else opnd

(* Coerce an operand to an expected primitive type at a scalar
   position (assignment, return, argument, branch tail, array
   element): integer-to-integer converts, anything else must
   already match. *)
let coerce ctx span (opnd : operand) from_ty to_ty =
  match (from_ty, to_ty) with
  | _ when from_ty = to_ty -> opnd
  | Raw_ptr, Raw_ptr -> opnd
  | Prim pf, Prim pt ->
      if pf = pt then opnd
      else if is_integer_ty pf && is_integer_ty pt then
        convert ctx span opnd pf pt
      else
        err span
          (Printf.sprintf "type mismatch: %s where %s was expected"
             (prim_name pf) (prim_name pt))
  | Iter_ty _, Iter_ty _ when from_ty = to_ty -> opnd
  | _ ->
      err span
        (Printf.sprintf "type mismatch: %s where %s was expected"
           (ty_name from_ty) (ty_name to_ty))

(* Common integer type for a binary operation: the wider width
   wins; on a tie the signed type wins. *)
let promote_ty a b =
  let wa = Sa_types.prim_type_bits a and wb = Sa_types.prim_type_bits b in
  if wa > wb then a
  else if wb > wa then b
  else if is_signed_ty a then a
  else b

(* (name, (register, type, pinned)).  A pinned binding keeps one
   SA slot across assignments; loop-carried variables and [for]
   variables are pinned so loop back edges observe current values
   (SA registers are mutable slots, as the referee codegen's
   assigned-binding collection assumes). *)
type env = (string * (string * ty * bool)) list

let lookup_env span env name =
  match List.assoc_opt name env with
  | Some v -> v
  | None -> err span (Printf.sprintf "undefined variable '%s'" name)

(* Unit 18 String move tracking.  An owned String (a computed
   string, a string call result, a by-value String parameter)
   is consumed by a by-value use: a plain let-binding from the
   variable, a by-value call argument, or a return of the
   variable.  Borrowing reads ([len], [str_eq], [println],
   concatenation, comparisons, [format] display arguments) do
   not consume.  Literal const operands are shared and never
   move; borrow parameters are not transfers.  Vec/GrowVec
   bindings keep their copy semantics and are not Strings. *)
let check_not_moved ctx span name reg =
  match Hashtbl.find_opt ctx.str_moved reg with
  | Some (vname, how) ->
      err span
        (Printf.sprintf
           "use of moved String '%s' in sla unit 18 \
            (error.UseAfterMove: '%s' was moved %s; a String \
            is owned and a by-value use transfers ownership \
            — make an explicit copy (format(\"{}\", %s)) \
            before the move, or use the new binding)"
           name vname how vname)
  | None -> ()

let mark_string_moved ctx name reg how =
  if
    (not (Hashtbl.mem ctx.str_info reg))
    && not (Hashtbl.mem ctx.borrow_params name)
    && not (Hashtbl.mem ctx.ref_params name)
    && not (Hashtbl.mem ctx.str_moved reg)
  then Hashtbl.replace ctx.str_moved reg (name, how)

(* Branch merge for move tracking: a binding counts as moved
   after a branch join only when every path reaching the join
   moved it.  Snapshot before the first arm, restore for each
   later arm, and intersect the arm states at the join; a
   diverging arm (return/panic) does not reach the join and
   drops out of the merge. *)
let moved_snapshot ctx = Hashtbl.copy ctx.str_moved

let moved_restore ctx snap =
  Hashtbl.clear ctx.str_moved;
  Hashtbl.iter (Hashtbl.replace ctx.str_moved) snap

let moved_merge ctx pre arms =
  (* [arms]: (state, diverges) per arm that was lowered. *)
  let reaching =
    List.filter_map
      (fun (st, diverges) -> if diverges then None else Some st)
      arms
  in
  moved_restore ctx pre;
  match reaching with
  | [] -> ()
  | first :: rest ->
      Hashtbl.iter
        (fun reg v ->
           if List.for_all (fun st -> Hashtbl.mem st reg) rest then
             Hashtbl.replace ctx.str_moved reg v)
        first

(* ---- Unit 19: field-place move tracking and the loop
   consumption guard ----

   A place is a variable-rooted field path rendered
   "root.f1.f2".  An owned place (Vec, String, or an aggregate
   containing owned fields) passed by value is consumed: a
   later read of the place, of a place under it, or of an
   ancestor containing it is a referee [UseAfterMove], while
   disjoint sibling fields stay usable (partial moves,
   DEF-SLA-FIELD-MOVE-UNTRACKED).  A field projection rooted
   at a call result or another temporary cannot be modelled
   as a place: consuming it by value is a loud diagnostic
   rather than a silent untracked move.  Scalar field reads
   copy and never move. *)

(* Leading-output name rule for user macros (unit 21 S3a L4,
   J-4): exactly the referee's imported-SA-macro rule
   (plugin_imported_macros.isLeadingOutputMacroParam) — a
   parameter name starting with [out], or one of the listed
   names.  The leading-output count is the length of the
   leading run of such parameters. *)
let macro_is_leading_output_name (name : string) : bool =
  (String.length name >= 3 && String.sub name 0 3 = "out")
  || List.mem name
       [ "nonnull_ptr"; "type_id"; "any_ref"; "cursor"; "take";
         "repeat" ]

let macro_leading_output_count (m : macro_decl) : int =
  let rec go n = function
    | p :: rest when macro_is_leading_output_name p.mpname ->
        go (n + 1) rest
    | _ -> n
  in
  go 0 m.mparams

(* J-4 call offset: a full-arity call is the statement form
   (offset 0); a call with one argument fewer than the
   parameter count is the expression form (offset 1) only
   when the macro has exactly one leading output.  Anything
   else is an arity error, including a one-short call whose
   first parameter fails the name rule. *)
let macro_call_offset (m : macro_decl) (argc : int) : int option =
  let n = List.length m.mparams in
  if argc = n then Some 0
  else if argc + 1 = n && macro_leading_output_count m = 1 then
    Some 1
  else None

let rec place_of_expr (e : expr) : string option =
  match e.edesc with
  | Ident name -> Some name
  | Field (base, fname) -> (
      match place_of_expr base with
      | Some p -> Some (p ^ "." ^ fname)
      | None -> None)
  | _ -> None

and place_root place =
  match String.index_opt place '.' with
  | Some i -> String.sub place 0 i
  | None -> place

and place_is_prefix a b =
  (* [a] is [b] itself or an ancestor place of [b]. *)
  a = b
  || (String.length a < String.length b
      && String.sub b 0 (String.length a) = a
      && b.[String.length a] = '.')

and ty_is_owned ctx span visiting ty =
  match ty with
  | Vec_ty _ -> true
  | Box_ty _ -> true (* unit 21 S2a2: a Box owns its alloc block *)
  | Refcell_ty _ -> true (* unit 21 S3a L5: a RefCell owns its alloc block *)
  | Prim Sa_types.Ptr -> true
  | Struct_ty name ->
      if List.mem name visiting then false
      else
        let sl = struct_layout ctx span name in
        List.exists
          (fun (_, fty, _) -> ty_is_owned ctx span (name :: visiting) fty)
          sl.sl_fields
  | Enum_ty name ->
      if List.mem name visiting then false
      else
        let el = enum_layout ctx span name in
        List.exists
          (fun (_, _, fields, _) ->
             List.exists
               (fun (_, fty, _) ->
                  ty_is_owned ctx span (name :: visiting) fty)
               fields)
          el.el_variants
  | Array_ty (elem, _) -> ty_is_owned ctx span visiting elem
  | _ -> false

and check_place_read ctx span place =
  Hashtbl.iter
    (fun moved how ->
       if place_is_prefix moved place || place_is_prefix place moved
       then
         err span
           (Printf.sprintf
              "use of moved field '%s' in sla unit 19 \
               (error.UseAfterMove: '%s' was moved %s; an owned \
               field passed by value is consumed — read it \
               before the move, clone it first, or assign a new \
               value to the field)"
              place moved how))
    ctx.place_moved

and check_place_nav ctx span place =
  (* Navigation through a place (resolving a deeper field):
     only a moved ancestor-or-self blocks it; a moved
     descendant does not, so sibling fields stay reachable. *)
  Hashtbl.iter
    (fun moved how ->
       if place_is_prefix moved place then
         err span
           (Printf.sprintf
              "use of moved field '%s' in sla unit 19 \
               (error.UseAfterMove: '%s' was moved %s; an owned \
               field passed by value is consumed — read it \
               before the move, clone it first, or assign a new \
               value to the field)"
              place moved how))
    ctx.place_moved

and loop_record_consume ctx env span key how =
  if not ctx.in_return then
    match ctx.loop_frames with
    | (pre_regs, consumed, _pre_env) :: _ ->
        let root = place_root key in
        (match
           ( Hashtbl.find_opt pre_regs root,
             List.assoc_opt root env )
         with
         | Some pre_reg, Some (reg, _, _) when pre_reg = reg ->
             if not (Hashtbl.mem consumed key) then
               Hashtbl.replace consumed key (span, how)
         | _ -> ())
    | [] -> ()

and clear_place ctx place =
  let dead =
    Hashtbl.fold
      (fun k _ acc -> if place_is_prefix place k then k :: acc else acc)
      ctx.place_moved []
  in
  List.iter (Hashtbl.remove ctx.place_moved) dead;
  List.iter
    (fun (_, consumed, _) ->
       let dead =
         Hashtbl.fold
           (fun k _ acc ->
              if place_is_prefix place k then k :: acc else acc)
           consumed []
       in
       List.iter (Hashtbl.remove consumed) dead)
    ctx.loop_frames

and mark_place_moved ctx env span place how =
  check_place_read ctx span place;
  Hashtbl.replace ctx.place_moved place how;
  loop_record_consume ctx env span place how

(* Record a by-value consumption of [e] (call argument, let
   binding, struct/enum fill, return value, assignment
   right-hand side, push/insert argument) after [e] itself
   has been lowered.  Field places of owned type are marked
   moved; whole bindings only feed the loop guard (plain
   bindings keep their copy semantics outside loops). *)
and place_root_is_index (e : expr) =
  match e.edesc with
  | Field (base, _) -> place_root_is_index base
  | Index _ -> true
  | _ -> false

and consume_place_expr ctx env (e : expr) how ~record_loop_ident =
  match e.edesc with
  | Field _ -> (
      match static_ty ctx env e with
      | Some ty when ty_is_owned ctx e.espan [] ty -> (
          match place_of_expr e with
          | Some place -> mark_place_moved ctx env e.espan place how
          | None when place_root_is_index e -> ()
          | None ->
              err e.espan
                "by-value move of a field of a temporary value \
                 in sla unit 19 (error.UseAfterMove: this field \
                 projection is rooted at a call result or \
                 another temporary, so the move cannot be \
                 tracked as a place — bind the value first, \
                 e.g. let h = make(); then use h.<field>)")
      | _ -> ())
  | Ident name -> (
      match List.assoc_opt name env with
      | Some (_, ty, _) ->
          if ty_is_owned ctx e.espan [] ty then begin
            check_place_read ctx e.espan name;
            (* A whole binding passed by value to a callee is
               clone-transferred (the source stays live, even
               across a loop); only storing uses (field fill,
               push, insert, assignment) feed the loop guard
               for plain bindings. *)
            if record_loop_ident then
              loop_record_consume ctx env e.espan name how
          end
      | None -> ())
  | _ -> ()

(* unit 20: a struct/enum literal field filled from a live
   binding of a deep (handle-owning) aggregate type transfers
   ownership into the literal (referee DEF-deep-copy: the
   binding is moved, a later read is [UseAfterMove]); only
   [.clone()] deep-copies and keeps the source live.  Field
   places already move via [consume_place_expr]; this covers
   the whole-binding form.  Vec/String fills keep their copy
   materialisation and are not marked here. *)
and consume_literal_fill_ident ctx env (value : expr) how =
  match value.edesc with
  | Ident name -> (
      match List.assoc_opt name env with
      | Some (_, ((Struct_ty _ | Enum_ty _) as ty), _)
        when ty_is_owned ctx value.espan [] ty ->
          mark_place_moved ctx env value.espan name how
      | Some (_, (Box_ty _ | Refcell_ty _), _) ->
          (* unit 21 S2a2: a Box filled into a literal moves
             (its alloc base now lives in the field slot; a
             later read of the binding would alias the block). *)
          mark_place_moved ctx env value.espan name how
      | _ -> ())
  | _ -> ()

(* A plain read of a field place (field load, Vec home,
   aggregate home, method receiver): reject when the place
   was already moved. *)
and check_field_read ctx _env (e : expr) =
  match e.edesc with
  | Field _ -> (
      match place_of_expr e with
      | Some place -> check_place_read ctx e.espan place
      | None -> ())
  | _ -> ()

and place_snapshot ctx = Hashtbl.copy ctx.place_moved

and place_restore ctx snap =
  Hashtbl.clear ctx.place_moved;
  Hashtbl.iter (Hashtbl.replace ctx.place_moved) snap

(* Branch merge for field places: unlike String bindings, a
   field moved on any reaching path counts as moved after the
   join (the referee rejects a read after a branch-merge field
   move); diverging arms drop out. *)
and place_merge ctx pre arms =
  let reaching =
    List.filter_map
      (fun (st, diverges) -> if diverges then None else Some st)
      arms
  in
  place_restore ctx pre;
  List.iter
    (fun st -> Hashtbl.iter (Hashtbl.replace ctx.place_moved) st)
    reaching

and loop_frame_push ctx env =
  let pre_regs = Hashtbl.create 16 in
  List.iter
    (fun (name, (reg, _, _)) ->
       if not (Hashtbl.mem pre_regs name) then
         Hashtbl.replace pre_regs name reg)
    env;
  ctx.loop_frames <- (pre_regs, Hashtbl.create 8, env) :: ctx.loop_frames

and loop_frame_pop ctx =
  match ctx.loop_frames with
  | (_, consumed, _pre_env) :: rest ->
      ctx.loop_frames <- rest;
      Hashtbl.iter
        (fun key (span, how) ->
           err span
             (Printf.sprintf
                "consumption of '%s' inside a loop body in sla \
                 unit 19 (error.LoopConditionalConsume: '%s' is \
                 declared before the loop and is consumed %s on \
                 a path that reaches the next iteration, so the \
                 second iteration would use an already-consumed \
                 value — consume it on a return path, or \
                 reinitialise it before the iteration ends)"
                key key how))
        consumed
  | [] -> ()

(* Closure parameter types (unit 12): the annotation when
   written, else the argument's static type, else [i32]
   (the integer-literal default).  [args] is [None] when
   typing a literal outside a call. *)
and closure_param_tys ctx env (params : closure_param list)
    (args : expr list option) : ty list =
  List.mapi
    (fun i (p : closure_param) ->
       match p.cpty with
       | Some ty -> ty
       | None ->
           (match args with
            | Some args when i < List.length args ->
                (match static_ty ctx env (List.nth args i) with
                 | Some (Prim _ as t) -> t
                 | _ -> Prim Sa_types.I32)
            | _ -> Prim Sa_types.I32))
    params

(* Static type of a closure literal (unit 12): parameter
   types as above, result type from the body's static type
   under the parameter bindings (defaulting to [i32] when
   the body type is not statically known; the lowering
   computes the real result type from the lowered body). *)
and closure_static_ty ctx env (params : closure_param list)
    (args : expr list option) (body : expr) : ty =
  let ptys = closure_param_tys ctx env params args in
  let env' =
    List.map2 (fun (p : closure_param) ty -> (p.cpname, ("", ty, false)))
      params ptys
    @ env
  in
  let ret =
    match static_ty ctx env' body with
    | Some t -> t
    | None -> Prim Sa_types.I32
  in
  Closure_ty (ptys, ret)

(* [Option] instantiation payload (unit 13): the synthetic
   enum's [Some] variant carries one tuple field. *)
and opt_payload_ty ctx tname : ty option =
  if not (is_opt_enum_name tname) then None
  else
    match Hashtbl.find_opt ctx.enums tname with
    | Some el ->
        (match
           List.find_opt (fun (n, _, _, _) -> n = "Some") el.el_variants
         with
         | Some (_, _, [ (_, fty, _) ], _) -> Some fty
         | _ -> None)
    | None -> None

(* [Result] instantiation payloads (unit 14): the synthetic
   enum's [Ok] and [Err] variants each carry one tuple
   field. *)
and res_payloads_ty ctx tname : (ty * ty) option =
  if not (is_res_enum_name tname) then None
  else
    match Hashtbl.find_opt ctx.enums tname with
    | Some el ->
        let field_of vname =
          match
            List.find_opt (fun (n, _, _, _) -> n = vname) el.el_variants
          with
          | Some (_, _, [ (_, fty, _) ], _) -> Some fty
          | _ -> None
        in
        (match (field_of "Ok", field_of "Err") with
         | Some t, Some e -> Some (t, e)
         | _ -> None)
    | None -> None

(* Result type of a one-parameter closure applied to an
   [Option] payload (unit 13 [map]/[and_then]). *)
and opt_closure_result_ty ctx env payload (c : expr) : ty option =
  match c.edesc with
  | Closure (params, body) ->
      (match params with
       | [ p ] ->
           let pty =
             match p.cpty with Some t -> t | None -> payload
           in
           let env' = (p.cpname, ("", pty, false)) :: env in
           static_ty ctx env' body
       | _ -> None)
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (_, Closure_ty (_, ret), _) -> Some ret
       | _ -> None)
  | _ -> None

(* Accumulator type of [iter().fold(init, |acc, x| body)]
   (unit 20 slice D), mirroring the monomorphizer's
   [fold_acc_ty]: the accumulator parameter annotation wins,
   then an anchored [init] type ([static_ty] is [None] for an
   unanchored integer literal, unit 16); an unanchored [init]
   takes the element type when the body combines the
   accumulator with the element, and otherwise the body type
   with the accumulator read as [i32]. *)
and iter_fold_acc_ty ctx env (init : expr) (c : expr) elem : ty option =
  match c.edesc with
  | Closure (params, body) ->
      (match params with
       | [ pa; px ] ->
           (match pa.cpty with
            | Some t -> Some t
            | None ->
                (match static_ty ctx env init with
                 | Some _ as t -> t
                 | None ->
                     let env_e =
                       (pa.cpname, ("", elem, false))
                       :: (px.cpname, ("", elem, false)) :: env
                     in
                     (match static_ty ctx env_e body with
                      | Some t when t = elem -> Some elem
                      | _ ->
                          let env_i =
                            (pa.cpname, ("", Prim Sa_types.I32, false))
                            :: (px.cpname, ("", elem, false)) :: env
                          in
                          (match static_ty ctx env_i body with
                           | Some (Prim Sa_types.I1) ->
                               (* Mirror the monomorphizer: an
                                  unanchored integer [init]
                                  cannot seed a bool
                                  accumulator. *)
                               Some (Prim Sa_types.I32)
                           | Some _ as t -> t
                           | None -> Some (Prim Sa_types.I32)))))
       | _ -> None)
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (_, Closure_ty ([ a; _ ], _), _) -> Some a
       | _ -> None)
  | _ -> None

(* Element type of an unanchored integer-literal [Box::new]
   argument (unit 21 S2a2): the literal's own type ([i32]
   when it fits, else [i64], unit 16), so [Box::new(424242)]
   is a [Box<i32>] whose slot still stores the full 8-byte
   widened value.  [None] for non-literal arguments. *)
and box_literal_elem (e : expr) : ty option =
  match e.edesc with
  | Int_lit (lexeme, suf) ->
      Some
        (Prim
           (match suf with
            | Some t -> t
            | None ->
                if int_lit_fits lexeme suf Sa_types.I32 ~neg:false
                then Sa_types.I32
                else Sa_types.I64))
  | Unary (Neg, { edesc = Int_lit (lexeme, suf); _ }) ->
      Some
        (Prim
           (match suf with
            | Some t -> t
            | None ->
                if int_lit_fits lexeme suf Sa_types.I32 ~neg:true
                then Sa_types.I32
                else Sa_types.I64))
  | _ -> None

and static_ty ctx env (e : expr) : ty option =
  match e.edesc with
  | Int_lit (lexeme, suf) ->
      (* Unit 16: an unsuffixed literal past i32 anchors as
         [i64] (the referee's literal type); one that fits
         [i32] stays unanchored so existing i32 contexts keep
         their typing. *)
      (match suf with
       | Some t -> Some (Prim t)
       | None ->
           if int_lit_fits lexeme suf Sa_types.I32 ~neg:false then None
           else Some (Prim Sa_types.I64))
  | Float_lit _ -> Some (Prim Sa_types.F64)
  | String_lit _ -> Some (Prim Sa_types.Ptr)
  | Bool_lit _ -> Some (Prim Sa_types.I1)
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (_, ty, _) -> Some ty
       | None ->
           (match Hashtbl.find_opt ctx.const_values name with
            | Some cv -> Some cv.cv_ty
            | None -> None))
  | Call ("str_eq", _) -> Some (Prim Sa_types.I1)
  | Call ("println", _) -> Some (Prim Sa_types.Void)
  | Call ("format", _) -> Some (Prim Sa_types.Ptr)
  | Call ("len", _) -> Some (Prim Sa_types.I32)
  | Call ("__slice_view", [ a ]) ->
      (match static_ty ctx env a with
       | Some (Vec_ty e) -> Some (Slice_ty e)
       | Some (Array_ty (e, _)) -> Some (Slice_ty e)
       | Some (Slice_ty e) -> Some (Slice_ty e)
       | _ -> Some (Slice_ty (Prim Sa_types.U8)))
  | Call ("__slice_view", _) -> Some (Slice_ty (Prim Sa_types.U8))
  | Call ("STR_PTR", _) -> Some Raw_ptr
  | Call ("STR_LEN", _) -> Some (Prim Sa_types.U64)
  | Call ("PTR_BYTE_ADD", _) -> Some Raw_ptr
  | Call ("PTR_NULL", _) -> Some Raw_ptr
  | Call ("PTR_READ_U8", _) -> Some (Prim Sa_types.U8)
  | Call ("PTR_READ_U64", _) -> Some (Prim Sa_types.U64)
  | Call ("PTR_BYTE_AT", _) -> Some (Prim Sa_types.U8)
  | Call ("PTR_BYTE_PUT", _) -> Some (Prim Sa_types.I32)
  | Call ("PTR_WRITE_U64", _) -> Some (Prim Sa_types.I32)
  | Call ("RAW_ALLOC", _) -> Some Raw_ptr
  | Call ("VEC_AS_PTR", _) -> Some Raw_ptr
  | Call ("va_next_i32", _) -> Some (Prim Sa_types.I32)
  | Call ("va_next_i64", _) -> Some (Prim Sa_types.I64)
  | Call ("va_next_f64", _) -> Some (Prim Sa_types.F64)
  | Call ("va_next_ptr", _) -> Some Raw_ptr
  | Call ("stack_alloc", _) -> Some Raw_ptr
  | Call (name, args) ->
      (match List.assoc_opt name env with
       | Some (reg, Closure_ty _, _) ->
           (match Hashtbl.find_opt ctx.closure_lits reg with
            | Some (params, body, denv) ->
                (match closure_static_ty ctx denv params (Some args) body with
                 | Closure_ty (_, ret) -> Some ret
                 | _ -> None)
            | None -> None)
       | _ ->
           (match Hashtbl.find_opt ctx.macros name with
            | Some m ->
                (* J-4 expression form: the declared type of
                   the single leading output. *)
                (match macro_call_offset m (List.length args) with
                 | Some 1 ->
                     (match m.mparams with
                      | p :: _ -> p.mpty
                      | [] -> None)
                 | _ -> Some (Prim Sa_types.Void))
            | None ->
                (match Hashtbl.find_opt ctx.sigs name with
                 | Some f -> Some f.ret_ty
                 | None -> None)))
  | Closure (params, body) ->
      Some (closure_static_ty ctx env params None body)
  | Apply (callee, args) ->
      (match callee.edesc with
       | Closure (params, body) ->
           (match closure_static_ty ctx env params (Some args) body with
            | Closure_ty (_, ret) -> Some ret
            | _ -> None)
       | _ -> None)
  | Binary (op, a, b) ->
      (match op with
       | Eq | Ne | Lt | Le | Gt | Ge | And | Or -> Some (Prim Sa_types.I1)
       | _ ->
           (match static_ty ctx env a with
            | Some _ as t -> t
            | None -> static_ty ctx env b))
  | Unary (Not, _) -> Some (Prim Sa_types.I1)
  | Unary (_, e') -> static_ty ctx env e'
  | Borrow e' -> static_ty ctx env e'
  | Deref e' ->
      (match static_ty ctx env e' with
       | Some (Box_ty elem) | Some (Refcell_ty elem)
       | Some (Ref_ty elem) -> Some elem
       | Some Raw_ptr -> None
       | t -> t)
  | Try e' ->
      (match static_ty ctx env e' with
       | Some (Enum_ty tname) when opt_payload_ty ctx tname <> None ->
           opt_payload_ty ctx tname
       | Some (Enum_ty tname) when res_payloads_ty ctx tname <> None ->
           let (ok_ty, _) = Option.get (res_payloads_ty ctx tname) in
           Some ok_ty
       | Some (Struct_ty sname) ->
           (match Hashtbl.find_opt ctx.structs sname with
            | Some sl ->
                (match
                   ( List.find_opt
                       (fun (n, _, _) -> n = "is_err") sl.sl_fields,
                     List.find_opt
                       (fun (n, _, _) -> n = "value") sl.sl_fields )
                 with
                 | Some _, Some (_, fty, _) -> Some fty
                 | _ -> None)
            | None -> None)
       | _ -> None)
  | Ref e' ->
      (match static_ty ctx env e' with
       | Some t -> Some (Ref_ty t)
       | None -> None)
  | If_expr (_, then_b, else_b) ->
      (match then_b.tail with
       | Some t -> static_ty ctx env t
       | None ->
           (match else_b with
            | Some b ->
                (match b.tail with
                 | Some t -> static_ty ctx env t
                 | None -> None)
            | None -> None))
  | Array_lit elems ->
      (match elems with
       | [] -> None
       | first :: _ ->
           (match static_ty ctx env first with
            | Some (Prim elem) ->
                Some (Array_ty (Prim elem, List.length elems))
            | Some Raw_ptr ->
                (* unit 20: a raw-ptr element infers a string
                   ([ptr]) array, the pair-slot array form. *)
                Some (Array_ty (Prim Sa_types.Ptr, List.length elems))
            | Some ((Struct_ty _ | Enum_ty _) as elem) ->
                Some (Array_ty (elem, List.length elems))
            | None ->
                (match first.edesc with
                 | Int_lit _ ->
                     Some (Array_ty (Prim Sa_types.I64, List.length elems))
                 | _ -> None)
            | _ -> None))
  | Array_repeat (v, n) ->
      (match static_ty ctx env v with
       | Some (Prim elem) -> Some (Array_ty (Prim elem, n))
       | Some Raw_ptr -> Some (Array_ty (Prim Sa_types.Ptr, n))
       | Some ((Struct_ty _ | Enum_ty _) as elem) ->
           Some (Array_ty (elem, n))
       | None ->
           (match v.edesc with
            | Int_lit _ -> Some (Array_ty (Prim Sa_types.I64, n))
            | _ -> None)
       | _ -> None)
  | Index (target, _) ->
      (match static_ty ctx env target with
       | Some (Array_ty (elem, _)) -> Some elem
       | Some (Vec_ty elem) -> Some elem
       | Some (Slice_ty elem) -> Some elem
       | _ -> None)
  | Struct_lit (name, _, _) -> Some (Struct_ty name)
  | Enum_lit (name, _, _) -> Some (Enum_ty name)
  | Field (base, fname) ->
      (match static_ty ctx env base with
       | Some (Ref_ty (Struct_ty sname)) | Some (Struct_ty sname) ->
           (match Hashtbl.find_opt ctx.structs sname with
            | Some sl ->
                (match
                   List.find_opt (fun (n, _, _) -> n = fname) sl.sl_fields
                 with
                 | Some (_, fty, _) -> Some fty
                 | None -> None)
            | None -> None)
       | _ -> None)
  | Method_call (recv, mname, _) ->
      (* [m.get(k).copied().unwrap_or_default()] /
         [.unwrap_or(v)] is fused in the lowering; its static
         type is the map value type [i32] (unit 10). *)
      (match (recv.edesc, mname) with
       | Method_call (grecv, "copied", []),
         ("unwrap_or_default" | "unwrap_or") ->
           (match grecv.edesc with
            | Method_call (mrecv, "get", [ _ ]) ->
                (match static_ty ctx env mrecv with
                 | Some (Map_ty _) -> Some (Prim Sa_types.I32)
                 | _ -> None)
            | _ -> None)
       | _ ->
      (match static_ty ctx env recv with
       | Some (Enum_ty tname) when res_payloads_ty ctx tname <> None ->
           let (ok_ty, _) = Option.get (res_payloads_ty ctx tname) in
           (match mname with
            | "is_ok" | "is_err" -> Some (Prim Sa_types.I1)
            | "unwrap" | "unwrap_or" -> Some ok_ty
            | "clone" -> Some (Enum_ty tname)
            | _ -> None)
       | Some (Enum_ty tname) when opt_payload_ty ctx tname <> None ->
           let payload = Option.get (opt_payload_ty ctx tname) in
           (match mname with
            | "is_some" | "is_none" -> Some (Prim Sa_types.I1)
            | "clone" -> Some (Enum_ty tname)
            | "unwrap" | "unwrap_or" | "unwrap_or_else" -> Some payload
            | "map" ->
                (match e.edesc with
                 | Method_call (_, _, [ c ]) ->
                     (match opt_closure_result_ty ctx env payload c with
                      | Some u -> Some (Enum_ty (opt_enum_name u))
                      | None -> None)
                 | _ -> None)
            | "and_then" ->
                (match e.edesc with
                 | Method_call (_, _, [ c ]) ->
                     opt_closure_result_ty ctx env payload c
                 | _ -> None)
            | _ -> None)
       | Some (Struct_ty tname) ->
           (match Hashtbl.find_opt ctx.methods (tname, mname) with
            | Some (f, _) -> Some f.ret_ty
            | None when mname = "clone" -> Some (Struct_ty tname)
            | None -> None)
       | Some (Enum_ty tname) ->
           (match Hashtbl.find_opt ctx.methods (tname, mname) with
            | Some (f, _) -> Some f.ret_ty
            | None when mname = "clone" -> Some (Enum_ty tname)
            | None -> None)
       | Some (Refcell_ty elem) ->
           (match mname with
            | "borrow" | "borrow_mut" -> Some (Ref_ty elem)
            | _ -> None)
       | Some (Vec_ty elem) ->
           (match mname with
            | "push" -> Some (Prim Sa_types.Void)
            | "len" -> Some (Prim Sa_types.I32)
            | "clone" -> Some (Vec_ty elem)
            | "remove" -> Some elem
            | "iter" -> Some (Iter_ty elem)
            | _ -> None)
       | Some (Slice_ty elem) ->
           (match mname with
            | "len" -> Some (Prim Sa_types.I32)
            | "clone" -> Some (Slice_ty elem)
            | _ -> None)
       | Some (Iter_ty elem) ->
           (match mname with
            | "rev" | "skip" | "take" -> Some (Iter_ty elem)
            | "count" -> Some (Prim Sa_types.I32)
            | "sum" -> Some elem
            | "find" | "max" -> Some (Enum_ty (opt_enum_name elem))
            | "fold" ->
                (match e.edesc with
                 | Method_call (_, _, [ init; c ]) ->
                     iter_fold_acc_ty ctx env init c elem
                 | _ -> None)
            | "map" ->
                (match e.edesc with
                 | Method_call (_, _, [ c ]) ->
                     (match opt_closure_result_ty ctx env elem c with
                      | Some u -> Some (Vec_ty u)
                      | None -> None)
                 | _ -> None)
            | _ -> None)
       | Some (Map_ty _) ->
           (match mname with
            | "insert" | "clear" -> Some (Prim Sa_types.Void)
            | "contains_key" -> Some (Prim Sa_types.I1)
            | "len" -> Some (Prim Sa_types.I32)
            | _ -> None)
       | Some (Set_ty _) ->
           (match mname with
            | "clear" -> Some (Prim Sa_types.Void)
            | "insert" | "contains" -> Some (Prim Sa_types.I1)
            | "len" -> Some (Prim Sa_types.I32)
            | _ -> None)
       | _ ->
           (* [v.pop().unwrap()] is fused in the lowering; its
              static type is the element type. *)
           (match recv.edesc with
            | Method_call (vrecv, "pop", []) when mname = "unwrap" ->
                (match static_ty ctx env vrecv with
                 | Some (Vec_ty elem) -> Some elem
                 | _ -> None)
            | _ -> None)))
  | Assoc_call (tname, mname, args) ->
      (match Hashtbl.find_opt ctx.methods (tname, mname) with
       | Some (f, _) -> Some f.ret_ty
       | None ->
           (* Builtin [Box] (unit 21 S2a2), only when no user
              type named [Box] claims the name. *)
           if
             tname = "Box"
             && not (Hashtbl.mem ctx.structs "Box")
             && not (Hashtbl.mem ctx.enums "Box")
           then
             (match (mname, args) with
              | "new", [ v ] ->
                  (match static_ty ctx env v with
                   | Some elem -> Some (Box_ty elem)
                   | None ->
                       (match box_literal_elem v with
                        | Some elem -> Some (Box_ty elem)
                        | None -> None))
              | "into_raw", [ _ ] -> Some (Prim Sa_types.U64)
              | _ -> None)
           else if
             tname = "RefCell"
             && not (Hashtbl.mem ctx.structs "RefCell")
             && not (Hashtbl.mem ctx.enums "RefCell")
           then
             (match (mname, args) with
              | "new", [ v ] ->
                  (match static_ty ctx env v with
                   | Some elem -> Some (Refcell_ty elem)
                   | None -> None)
              | _ -> None)
           else if
             tname = "Vec" && mname = "new" && args = []
             && not (Hashtbl.mem ctx.structs "Vec")
             && not (Hashtbl.mem ctx.enums "Vec")
           then
             (* unit 21 d23: an unannotated [Vec::new()] whose
                element type the inference pre-pass refined
                has that static type, so branch tails and
                block-local bindings naming it resolve (the
                referee's [Vec<infer>] after refinement).  An
                unrefined [Vec::new()] stays typeless here
                and keeps the loud unit 8 rejection at
                lowering. *)
             (match
                Hashtbl.find_opt ctx.vec_infer
                  (Printf.sprintf "%s:%d:%d" ctx.cur_fname
                     e.espan.start e.espan.stop)
              with
              | Some elem -> Some (Vec_ty elem)
              | None -> None)
           else None)
  | Match_expr (_, arms) ->
      let rec first_tail = function
        | [] -> None
        | (arm : match_arm) :: rest ->
            (match arm.body.tail with
             | Some t ->
                 (match static_ty ctx env t with
                  | Some _ as r -> r
                  | None -> first_tail rest)
             | None -> first_tail rest)
      in
      first_tail arms
  | Switch_expr _ -> Some (Prim Sa_types.Void)
  | Cast (_, ty) -> Some ty
  | Generic_call _ | Generic_struct_lit _ | Some_ctor _ | None_ctor
  | Ok_ctor _ | Err_ctor _ ->
      None

(* The primitive type an integer literal should take (unit 16,
   value-aware): its suffix when written (a suffixed literal
   past its type still rejects loudly in [int_operand]); else
   the expected primitive when the value fits it; an [i32]
   expectation past i32 range widens to [i64] (the referee
   reads literals as i64 and coerces at i32 positions, and
   binary positions promote), as does a literal with no
   expectation past i32 range; narrower expectations keep
   their type so [int_operand] rejects loudly.  A value past
   i64 range rejects in [int_operand] at [i64], matching the
   referee parser's i64 parse bound. *)
let int_lit_prim expected lexeme suf ~neg =
  match suf with
  | Some t -> t
  | None ->
      (match expected with
       | Some (Prim t) when is_integer_ty t ->
           if int_lit_fits lexeme suf t ~neg then t
           else if t = Sa_types.I32
                   && int_lit_fits lexeme suf Sa_types.I64 ~neg
           then Sa_types.I64
           else t
       | Some (Prim t) -> t
       | _ ->
           if int_lit_fits lexeme suf Sa_types.I32 ~neg then Sa_types.I32
           else Sa_types.I64)

(* Default type of a bare integer-literal tail (if/match result
   slots): [i32] when the value fits, else [i64] (unit 16). *)
let int_lit_tail_prim (e : expr) =
  match e.edesc with
  | Int_lit (lexeme, suf) -> int_lit_prim None lexeme suf ~neg:false
  | Unary (Neg, { edesc = Int_lit (lexeme, suf); _ }) ->
      int_lit_prim None lexeme suf ~neg:true
  | _ -> Sa_types.I32

(* ---- user macro expansion (unit 21 S3a) ----

   A macro call expands inline at the call site: parameters
   are classified from the body, the body is substituted and
   hygienically renamed, and the result lowers as an ordinary
   block in the caller's environment, so block-exit retire of
   aggregate locals, loop break/continue binding, and early
   return through [match]/try inherit the existing lowering.

   A parameter is a PLACE parameter when the body assigns to
   it (or through a field/index rooted at it), forwards it
   as a plain argument to a nested macro call, takes its
   address ([&]/[^] rooted at it), or calls a method on it:
   the caller's place (variable, field, or index chain) is
   substituted, so writes go through the caller's slot.  Any
   other parameter is a VALUE parameter: the argument is
   evaluated once into a fresh temp at the call site and the
   temp is substituted, so a side-effecting argument runs
   exactly once however often the body reads the parameter.

   Hygiene: every binder in the body ([let], [for] variable,
   match payload bindings, closure parameters) is renamed to
   a fresh name per expansion, so a macro-local [temp] never
   captures or is captured by a caller's [temp].  Free names
   in the body (neither parameters nor body locals) resolve
   in the caller's environment, matching the referee's
   textual macro semantics. *)

type macro_param_class = Macro_place | Macro_value

let macro_root_ident (e : expr) : string option =
  let rec go (x : expr) =
    match x.edesc with
    | Ident n -> Some n
    | Field (b, _) -> go b
    | Index (t, _) -> go t
    | Deref inner -> go inner
    | _ -> None
  in
  go e

let macro_pattern_bindings (pat : pattern) : string list =
  match pat.pdesc with
  | PEnum (_, _, bs) -> bs
  | PSome bs | POk bs | PErr bs -> bs
  | PWildcard | PNone -> []

let macro_classify_params (macros : (string, macro_decl) Hashtbl.t)
    (nested_is_place : string -> string -> bool) (m : macro_decl)
    : (string * macro_param_class) list =
  let place = Hashtbl.create 8 in
  let params = List.map (fun p -> p.mpname) m.mparams in
  let mark_place shadowed name =
    if List.mem name params && not (List.mem name shadowed) then
      Hashtbl.replace place name ()
  in
  let rec walk_block shadowed (b : block) =
    let shadowed = List.fold_left walk_stmt shadowed b.stmts in
    (match b.tail with Some e -> walk_expr shadowed e | None -> ())
  and walk_stmt shadowed (s : stmt) =
    match s.sdesc with
    | Let (n, _, v) -> walk_expr shadowed v; n :: shadowed
    | Place_assign (p, _, v) ->
        (match macro_root_ident p with
         | Some n -> mark_place shadowed n
         | None -> ());
        walk_expr shadowed p;
        walk_expr shadowed v;
        shadowed
    | Return (Some e) -> walk_expr shadowed e; shadowed
    | Return None | Break | Continue -> shadowed
    | Expr_stmt e -> walk_expr shadowed e; shadowed
    | Block_stmt b -> walk_block shadowed b; shadowed
    | While (c, b) ->
        walk_expr shadowed c; walk_block shadowed b; shadowed
    | For (n, lo, hi, b) ->
        walk_expr shadowed lo;
        walk_expr shadowed hi;
        walk_block (n :: shadowed) b;
        shadowed
  and walk_expr shadowed (e : expr) =
    match e.edesc with
    | Borrow inner | Ref inner ->
        (match macro_root_ident inner with
         | Some n -> mark_place shadowed n
         | None -> ());
        walk_expr shadowed inner
    | Deref inner | Try inner ->
        (* A deref or try reads through the argument's own
           storage (a Box payload, an Option home), so the
           parameter substitutes the caller's place rather
           than a copied temp (unit 21 S3a L5). *)
        (match macro_root_ident inner with
         | Some n -> mark_place shadowed n
         | None -> ());
        walk_expr shadowed inner
    | Call (name, args) ->
        (match Hashtbl.find_opt macros name with
         | Some inner ->
             let offset =
               match macro_call_offset inner (List.length args) with
               | Some o -> o
               | None -> 0
             in
             let iparams =
               match offset with
               | 0 -> inner.mparams
               | _ -> (match inner.mparams with _ :: r -> r | [] -> [])
             in
             (* Forwarding needs a place only when the nested
                parameter is itself a place parameter (unit 21
                S3b L2): a parameter forwarded solely to value
                positions substitutes a once-evaluated temp, so
                literal arguments stay legal at the outer call.
                Lengths can differ on an arity error, which
                the nested call reports itself; pair up to
                the shorter side. *)
             let rec pair args iparams =
               match (args, iparams) with
               | a :: arest, (ip : macro_param) :: irest ->
                   if nested_is_place name ip.mpname then
                     (match macro_root_ident a with
                      | Some n -> mark_place shadowed n
                      | None -> ());
                   pair arest irest
               | _ -> ()
             in
             pair args iparams
         | None -> ());
        List.iter (walk_expr shadowed) args
    | Method_call (recv, _, args) ->
        (* A method receiver is a place: mutating methods
           (Vec push and kin) write through the receiver
           home, so aliasing the caller's place is the
           referee's register-aliasing semantics. *)
        (match macro_root_ident recv with
         | Some n -> mark_place shadowed n
         | None -> ());
        walk_expr shadowed recv;
        List.iter (walk_expr shadowed) args
    | If_expr (c, t, el) ->
        walk_expr shadowed c;
        walk_block shadowed t;
        (match el with Some b -> walk_block shadowed b | None -> ())
    | Match_expr (scrut, arms) ->
        walk_expr shadowed scrut;
        List.iter
          (fun (arm : match_arm) ->
             let shadowed' = macro_pattern_bindings arm.pat @ shadowed in
             (match arm.guard with
              | Some g -> walk_expr shadowed' g
              | None -> ());
             walk_block shadowed' arm.body)
          arms
    | Switch_expr (scrut, cases) ->
        walk_expr shadowed scrut;
        List.iter (fun c -> walk_block shadowed c.sbody) cases
    | Binary (_, a, b) -> walk_expr shadowed a; walk_expr shadowed b
    | Unary (_, e') -> walk_expr shadowed e'
    | Cast (e', _) -> walk_expr shadowed e'
    | Field (b, _) -> walk_expr shadowed b
    | Index (t, i) -> walk_expr shadowed t; walk_expr shadowed i
    | Array_lit elems -> List.iter (walk_expr shadowed) elems
    | Array_repeat (v, _) -> walk_expr shadowed v
    | Struct_lit (_, fields, update) ->
        List.iter (fun (_, v) -> walk_expr shadowed v) fields;
        (match update with Some b -> walk_expr shadowed b | None -> ())
    | Enum_lit (_, _, fields) ->
        List.iter (fun (_, v) -> walk_expr shadowed v) fields
    | Assoc_call (_, _, args) -> List.iter (walk_expr shadowed) args
    | Closure (ps, body) ->
        walk_expr (List.map (fun p -> p.cpname) ps @ shadowed) body
    | Apply (callee, args) ->
        walk_expr shadowed callee;
        List.iter (walk_expr shadowed) args
    | Generic_call (_, _, args) -> List.iter (walk_expr shadowed) args
    | Generic_struct_lit (_, _, fields, update) ->
        List.iter (fun (_, v) -> walk_expr shadowed v) fields;
        (match update with Some b -> walk_expr shadowed b | None -> ())
    | Some_ctor v | Ok_ctor v | Err_ctor v -> walk_expr shadowed v
    | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ | Ident _
    | None_ctor -> ()
  in
  walk_block [] m.mbody;
  List.map
    (fun p ->
       ( p.mpname,
         if Hashtbl.mem place p.mpname then Macro_place
         else Macro_value ))
    m.mparams

(* Place classes for every macro, by fixpoint (unit 21 S3b
   L2): a parameter is a place parameter when the body
   assigns it, borrows or derefs through it, uses it as a
   method receiver, or forwards it to a place parameter of
   a nested macro.  A parameter forwarded only to value
   parameters keeps the value class, so a literal argument
   remains legal at the outer call.  The iteration is
   monotone (places only accumulate), so it terminates;
   recursive macros settle at the least fixpoint. *)
let macro_place_classes (macros : (string, macro_decl) Hashtbl.t)
    : (string, (string * macro_param_class) list) Hashtbl.t =
  let sets = Hashtbl.create 16 in
  Hashtbl.iter
    (fun name _ -> Hashtbl.replace sets name (Hashtbl.create 8))
    macros;
  let nested_is_place mname pname =
    match Hashtbl.find_opt sets mname with
    | Some s -> Hashtbl.mem s pname
    | None -> false
  in
  let changed = ref true in
  while !changed do
    changed := false;
    Hashtbl.iter
      (fun name (m : macro_decl) ->
         let classes = macro_classify_params macros nested_is_place m in
         let s = Hashtbl.find sets name in
         List.iter
           (fun (pname, cls) ->
              if cls = Macro_place && not (Hashtbl.mem s pname) then begin
                Hashtbl.replace s pname ();
                changed := true
              end)
           classes)
      macros
  done;
  let table = Hashtbl.create 16 in
  Hashtbl.iter
    (fun name (m : macro_decl) ->
       let s = Hashtbl.find sets name in
       Hashtbl.replace table name
         (List.map
            (fun (p : macro_param) ->
               ( p.mpname,
                 if Hashtbl.mem s p.mpname then Macro_place
                 else Macro_value ))
            m.mparams))
    macros;
  table

(* Conditional-consume analysis (unit 21 S3a L5): a macro
   parameter consumed on some but not all paths through the
   body rejects with MacroConditionalConsume; consumption on
   every path (both if branches, a match's every arm, before
   every return) is legal.  Per parameter the analysis tracks
   [cmay] (consumed on some path), [cmust] (consumed on every
   fallthrough path) and [cexit] (consumed on every return /
   try-error exit path).  A consume event is a move ([^p],
   the [Borrow] node), a try on the parameter, a match
   scrutinee rooted at the parameter, or forwarding the
   parameter to a nested macro whose corresponding parameter
   is itself consumed (propagated by fixpoint over the macro
   registry, so conditional forwarding to an always-consuming
   macro also rejects). *)
type macro_consume_state = { cmay : bool; cmust : bool; cexit : bool }

let macro_consume_classes (macros : (string, macro_decl) Hashtbl.t) =
  let table = Hashtbl.create 8 in
  Hashtbl.iter
    (fun name m ->
       Hashtbl.replace table name
         ( true,
           List.map
             (fun p ->
                (p.mpname, { cmay = false; cmust = false; cexit = true }))
             m.mparams ))
    macros;
  let analyze (m : macro_decl) =
    let params = List.map (fun p -> p.mpname) m.mparams in
    let fresh_state () =
      let st = Hashtbl.create 8 in
      List.iter
        (fun p ->
           Hashtbl.replace st p { cmay = false; cmust = false; cexit = true })
        params;
      st
    in
    let copy st = Hashtbl.copy st in
    let get st p =
      match Hashtbl.find_opt st p with
      | Some s -> s
      | None -> { cmay = false; cmust = false; cexit = true }
    in
    let is_param shadowed p =
      List.mem p params && not (List.mem p shadowed)
    in
    let consume st p =
      let s = get st p in
      Hashtbl.replace st p { s with cmay = true; cmust = true }
    in
    let merge_branches branches =
      (* branches: (state * falls) list, at least one *)
      let st = fresh_state () in
      let falls = List.exists snd branches in
      List.iter
        (fun p ->
           let ss = List.map (fun (s, _) -> get s p) branches in
           let falling =
             List.filter_map
               (fun (s, f) -> if f then Some (get s p) else None)
               branches
           in
           let must_pool = if falling = [] then ss else falling in
           Hashtbl.replace st p
             { cmay = List.exists (fun s -> s.cmay) ss;
               cmust = List.for_all (fun s -> s.cmust) must_pool;
               cexit = List.for_all (fun s -> s.cexit) ss })
        params;
      (st, falls)
    in
    let rec walk_block breaks shadowed st (b : block) =
      let (st, falls, shadowed) =
        List.fold_left
          (fun (st, falls, shadowed) s ->
             if not falls then (st, falls, shadowed)
             else walk_stmt breaks shadowed st s)
          (st, true, shadowed) b.stmts
      in
      if not falls then (st, false)
      else
        match b.tail with
        | Some e -> walk_expr breaks shadowed st e
        | None -> (st, true)
    and walk_stmt breaks shadowed st (s : stmt) =
      match s.sdesc with
      | Let (n, _, v) ->
          let (st, falls) = walk_expr breaks shadowed st v in
          (st, falls, n :: shadowed)
      | Place_assign (p, _, v) ->
          let (st, falls) = walk_expr breaks shadowed st p in
          if not falls then (st, false, shadowed)
          else
            let (st, falls) = walk_expr breaks shadowed st v in
            (st, falls, shadowed)
      | Return e_opt ->
          let (st, _) =
            match e_opt with
            | Some e -> walk_expr breaks shadowed st e
            | None -> (st, true)
          in
          List.iter
            (fun p ->
               let s = get st p in
               Hashtbl.replace st p { s with cexit = s.cexit && s.cmust })
            params;
          (st, false, shadowed)
      | Break ->
          (match breaks with
           | Some r -> r := copy st :: !r
           | None -> ());
          (st, false, shadowed)
      | Continue -> (st, false, shadowed)
      | Expr_stmt e ->
          let (st, falls) = walk_expr breaks shadowed st e in
          (st, falls, shadowed)
      | Block_stmt b ->
          let (st, falls) = walk_block breaks shadowed st b in
          (st, falls, shadowed)
      | While (c, b) ->
          let (st, falls) = walk_expr breaks shadowed st c in
          if not falls then (st, false, shadowed)
          else
            let brks = ref [] in
            let (bst, _) = walk_block (Some brks) shadowed (copy st) b in
            List.iter
              (fun p ->
                 let s = get st p in
                 let bs = get bst p in
                 let bmay =
                   bs.cmay
                   || List.exists (fun b2 -> (get b2 p).cmay) !brks
                 in
                 Hashtbl.replace st p
                   { s with cmay = s.cmay || bmay;
                            cexit = s.cexit && bs.cexit })
              params;
            (st, true, shadowed)
      | For (n, lo, hi, b) ->
          let (st, falls) = walk_expr breaks shadowed st lo in
          if not falls then (st, false, shadowed)
          else
            let (st, falls) = walk_expr breaks shadowed st hi in
            if not falls then (st, false, shadowed)
            else
              let brks = ref [] in
              let (bst, _) =
                walk_block (Some brks) (n :: shadowed) (copy st) b
              in
              List.iter
                (fun p ->
                   let s = get st p in
                   let bs = get bst p in
                   let bmay =
                     bs.cmay
                     || List.exists (fun b2 -> (get b2 p).cmay) !brks
                   in
                   Hashtbl.replace st p
                     { s with cmay = s.cmay || bmay;
                              cexit = s.cexit && bs.cexit })
                params;
              (st, true, shadowed)
    and walk_expr breaks shadowed st (e : expr) =
      let seq st falls f = if falls then f st else (st, false) in
      match e.edesc with
      | Borrow inner ->
          let (st, falls) = walk_expr breaks shadowed st inner in
          (match macro_root_ident inner with
           | Some p when is_param shadowed p -> consume st p
           | _ -> ());
          (st, falls)
      | Try inner ->
          let (st, falls) = walk_expr breaks shadowed st inner in
          (match macro_root_ident inner with
           | Some p when is_param shadowed p -> consume st p
           | _ -> ());
          (* The error edge returns from the enclosing
             function: a parameter not yet consumed on every
             path leaves unconsumed on that edge. *)
          List.iter
            (fun p ->
               let s = get st p in
               if not s.cmust then
                 Hashtbl.replace st p { s with cexit = false })
            params;
          (st, falls)
      | Call ("panic", args) ->
          let (st, _) =
            List.fold_left
              (fun (st, falls) a -> seq st falls (fun st -> walk_expr breaks shadowed st a))
              (st, true) args
          in
          (st, false)
      | Call (name, args) ->
          let (st, falls) =
            List.fold_left
              (fun (st, falls) a -> seq st falls (fun st -> walk_expr breaks shadowed st a))
              (st, true) args
          in
          if not falls then (st, false)
          else
            (match Hashtbl.find_opt macros name with
             | None -> (st, true)
             | Some inner ->
                 let offset =
                   match macro_call_offset inner (List.length args) with
                   | Some o -> o
                   | None -> 0
                 in
                 let iparams =
                   match offset with
                   | 0 -> inner.mparams
                   | _ -> (match inner.mparams with _ :: r -> r | [] -> [])
                 in
                 let (ifalls, istates) =
                   match Hashtbl.find_opt table name with
                   | Some v -> v
                   | None -> (true, [])
                 in
                 List.iter2
                   (fun arg (ip : macro_param) ->
                      match macro_root_ident arg with
                      | Some p when is_param shadowed p ->
                          (match List.assoc_opt ip.mpname istates with
                           | Some cs ->
                               let s = get st p in
                               Hashtbl.replace st p
                                 { cmay = s.cmay || cs.cmay;
                                   cmust = s.cmust || cs.cmust;
                                   cexit = s.cexit && cs.cexit }
                           | None -> ())
                      | _ -> ())
                   args iparams;
                 (st, ifalls))
      | If_expr (c, t, el) ->
          let (st, falls) = walk_expr breaks shadowed st c in
          if not falls then (st, false)
          else
            let then_r = walk_block breaks shadowed (copy st) t in
            let else_r =
              match el with
              | Some b -> walk_block breaks shadowed (copy st) b
              | None -> (copy st, true)
            in
            merge_branches [ then_r; else_r ]
      | Match_expr (scrut, arms) ->
          let (st, falls) = walk_expr breaks shadowed st scrut in
          if not falls then (st, false)
          else begin
            (match macro_root_ident scrut with
             | Some p when is_param shadowed p -> consume st p
             | _ -> ());
            let arm_rs =
              List.map
                (fun (arm : match_arm) ->
                   let shadowed' =
                     macro_pattern_bindings arm.pat @ shadowed
                   in
                   let ast = copy st in
                   let (ast, afalls) =
                     match arm.guard with
                     | Some g -> walk_expr breaks shadowed' ast g
                     | None -> (ast, true)
                   in
                   if not afalls then (ast, false)
                   else walk_block breaks shadowed' ast arm.body)
                arms
            in
            match arm_rs with
            | [] -> (st, true)
            | _ -> merge_branches arm_rs
          end
      | Switch_expr (scrut, cases) ->
          let (st, falls) = walk_expr breaks shadowed st scrut in
          if not falls then (st, false)
          else
            let case_rs =
              List.map
                (fun c -> walk_block breaks shadowed (copy st) c.sbody)
                cases
            in
            (match case_rs with
             | [] -> (st, true)
             | _ -> merge_branches case_rs)
      | Binary ((And | Or), a, b) ->
          let (st, falls) = walk_expr breaks shadowed st a in
          if not falls then (st, false)
          else
            let (bst, _) = walk_expr breaks shadowed (copy st) b in
            List.iter
              (fun p ->
                 let s = get st p in
                 let bs = get bst p in
                 Hashtbl.replace st p
                   { s with cmay = s.cmay || bs.cmay;
                            cexit = s.cexit && bs.cexit })
              params;
            (st, true)
      | Binary (_, a, b) ->
          let (st, falls) = walk_expr breaks shadowed st a in
          seq st falls (fun st -> walk_expr breaks shadowed st b)
      | Unary (_, e') | Cast (e', _) | Ref e' | Deref e' ->
          walk_expr breaks shadowed st e'
      | Field (b, _) -> walk_expr breaks shadowed st b
      | Index (t, i) ->
          let (st, falls) = walk_expr breaks shadowed st t in
          seq st falls (fun st -> walk_expr breaks shadowed st i)
      | Method_call (recv, _, args) ->
          let (st, falls) = walk_expr breaks shadowed st recv in
          List.fold_left
            (fun (st, falls) a -> seq st falls (fun st -> walk_expr breaks shadowed st a))
            (st, falls) args
      | Assoc_call (_, _, args) | Generic_call (_, _, args) ->
          List.fold_left
            (fun (st, falls) a -> seq st falls (fun st -> walk_expr breaks shadowed st a))
            (st, true) args
      | Apply (callee, args) ->
          let (st, falls) = walk_expr breaks shadowed st callee in
          List.fold_left
            (fun (st, falls) a -> seq st falls (fun st -> walk_expr breaks shadowed st a))
            (st, falls) args
      | Array_lit elems ->
          List.fold_left
            (fun (st, falls) a -> seq st falls (fun st -> walk_expr breaks shadowed st a))
            (st, true) elems
      | Array_repeat (v, _) -> walk_expr breaks shadowed st v
      | Struct_lit (_, fields, update) ->
          let (st, falls) =
            List.fold_left
              (fun (st, falls) (_, v) -> seq st falls (fun st -> walk_expr breaks shadowed st v))
              (st, true) fields
          in
          (match update with
           | Some b -> seq st falls (fun st -> walk_expr breaks shadowed st b)
           | None -> (st, falls))
      | Generic_struct_lit (_, _, fields, update) ->
          let (st, falls) =
            List.fold_left
              (fun (st, falls) (_, v) -> seq st falls (fun st -> walk_expr breaks shadowed st v))
              (st, true) fields
          in
          (match update with
           | Some b -> seq st falls (fun st -> walk_expr breaks shadowed st b)
           | None -> (st, falls))
      | Enum_lit (_, _, fields) ->
          List.fold_left
            (fun (st, falls) (_, v) -> seq st falls (fun st -> walk_expr breaks shadowed st v))
            (st, true) fields
      | Some_ctor v | Ok_ctor v | Err_ctor v ->
          walk_expr breaks shadowed st v
      | Closure (ps, body) ->
          let (bst, _) =
            walk_expr breaks
              (List.map (fun p -> p.cpname) ps @ shadowed)
              (copy st) body
          in
          List.iter
            (fun p ->
               let s = get st p in
               let bs = get bst p in
               Hashtbl.replace st p
                 { s with cmay = s.cmay || bs.cmay;
                          cexit = s.cexit && bs.cexit })
            params;
          (st, true)
      | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ | Ident _
      | None_ctor -> (st, true)
    in
    let (st, falls) = walk_block None [] (fresh_state ()) m.mbody in
    ( falls,
      List.map (fun p -> (p.mpname, get st p.mpname)) m.mparams )
  in
  let rec fixpoint rounds =
    let changed = ref false in
    Hashtbl.iter
      (fun name m ->
         let v = analyze m in
         if Hashtbl.find_opt table name <> Some v then begin
           changed := true;
           Hashtbl.replace table name v
         end)
      macros;
    if !changed && rounds > 0 then fixpoint (rounds - 1)
  in
  fixpoint 64;
  table

type macro_subst =
  | Macro_subst_place of expr
  | Macro_subst_ident of string

(* Substitute parameters and rename body locals.  [subst]
   maps each parameter name to the caller's place (place
   parameters) or the fresh temp name (value parameters);
   [fresh] mints a hygienic name for one body binder.  The
   walk is scope-aware: a [let] shadows parameters and outer
   locals for the rest of its block, exactly as the lowering
   scopes it, and a second [let] of one name in a single
   block is the same redeclaration the lowering rejects. *)
let macro_expand_body (fresh : string -> string) (m : macro_decl)
    (subst : (string * macro_subst) list) : block =
  let rec subst_block env (b : block) : block =
    let declared = ref [] in
    let rec go env acc = function
      | [] -> (env, List.rev acc)
      | s :: rest ->
          let (env', s') = subst_stmt env declared s in
          go env' (s' :: acc) rest
    in
    let (env', stmts) = go env [] b.stmts in
    { stmts; tail = Option.map (subst_expr env') b.tail }
  and subst_stmt env declared (s : stmt)
      : (string * macro_subst) list * stmt =
    let mk sdesc = { sdesc; sspan = s.sspan } in
    match s.sdesc with
    | Let (n, ann, v) ->
        if List.mem n !declared then
          err s.sspan
            (Printf.sprintf
               "redeclaration of '%s' in the same scope in \
                sla unit 18 (a second let of the same name in \
                one block is rejected; shadow it in a nested \
                block or rename one binding)"
               n);
        declared := n :: !declared;
        let v' = subst_expr env v in
        let n' = fresh n in
        ((n, Macro_subst_ident n') :: env, mk (Let (n', ann, v')))
    | Place_assign (p, op, v) ->
        (env, mk (Place_assign (subst_expr env p, op, subst_expr env v)))
    | Return (Some e) -> (env, mk (Return (Some (subst_expr env e))))
    | Return None | Break | Continue -> (env, s)
    | Expr_stmt e -> (env, mk (Expr_stmt (subst_expr env e)))
    | Block_stmt b -> (env, mk (Block_stmt (subst_block env b)))
    | While (c, b) ->
        (env, mk (While (subst_expr env c, subst_block env b)))
    | For (n, lo, hi, b) ->
        let lo' = subst_expr env lo in
        let hi' = subst_expr env hi in
        let n' = fresh n in
        ( env,
          mk
            (For
               ( n', lo', hi',
                 subst_block ((n, Macro_subst_ident n') :: env) b )) )
  and subst_expr env (e : expr) : expr =
    let mk edesc = { edesc; espan = e.espan } in
    match e.edesc with
    | Ident n ->
        (match List.assoc_opt n env with
         | Some (Macro_subst_place p) -> p
         | Some (Macro_subst_ident n') -> mk (Ident n')
         | None -> e)
    | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ | None_ctor ->
        e
    | Call (name, args) ->
        mk (Call (name, List.map (subst_expr env) args))
    | Binary (op, a, b) ->
        mk (Binary (op, subst_expr env a, subst_expr env b))
    | Unary (op, e') -> mk (Unary (op, subst_expr env e'))
    | If_expr (c, t, el) ->
        mk
          (If_expr
             ( subst_expr env c, subst_block env t,
               Option.map (subst_block env) el ))
    | Array_lit elems -> mk (Array_lit (List.map (subst_expr env) elems))
    | Array_repeat (v, n) -> mk (Array_repeat (subst_expr env v, n))
    | Index (t, i) -> mk (Index (subst_expr env t, subst_expr env i))
    | Struct_lit (name, fields, update) ->
        mk
          (Struct_lit
             ( name,
               List.map (fun (f, v) -> (f, subst_expr env v)) fields,
               Option.map (subst_expr env) update ))
    | Enum_lit (en, vn, fields) ->
        mk
          (Enum_lit
             ( en, vn,
               List.map (fun (f, v) -> (f, subst_expr env v)) fields ))
    | Field (b, f) -> mk (Field (subst_expr env b, f))
    | Method_call (recv, mn, args) ->
        mk
          (Method_call
             (subst_expr env recv, mn, List.map (subst_expr env) args))
    | Assoc_call (tn, mn, args) ->
        mk (Assoc_call (tn, mn, List.map (subst_expr env) args))
    | Match_expr (scrut, arms) ->
        mk
          (Match_expr
             (subst_expr env scrut, List.map (subst_arm env) arms))
    | Switch_expr (scrut, cases) ->
        mk
          (Switch_expr
             ( subst_expr env scrut,
               List.map
                 (fun c -> { c with sbody = subst_block env c.sbody })
                 cases ))
    | Cast (e', ty) -> mk (Cast (subst_expr env e', ty))
    | Ref e' -> mk (Ref (subst_expr env e'))
    | Borrow e' -> mk (Borrow (subst_expr env e'))
    | Deref e' -> mk (Deref (subst_expr env e'))
    | Try e' -> mk (Try (subst_expr env e'))
    | Closure (ps, body) ->
        let (env', ps') =
          List.fold_left
            (fun (env, acc) (p : closure_param) ->
               let n' = fresh p.cpname in
               ( (p.cpname, Macro_subst_ident n') :: env,
                 { p with cpname = n' } :: acc ))
            (env, []) ps
        in
        mk (Closure (List.rev ps', subst_expr env' body))
    | Apply (callee, args) ->
        mk (Apply (subst_expr env callee, List.map (subst_expr env) args))
    | Generic_call (name, targs, args) ->
        mk (Generic_call (name, targs, List.map (subst_expr env) args))
    | Generic_struct_lit (name, targs, fields, update) ->
        mk
          (Generic_struct_lit
             ( name, targs,
               List.map (fun (f, v) -> (f, subst_expr env v)) fields,
               Option.map (subst_expr env) update ))
    | Some_ctor v -> mk (Some_ctor (subst_expr env v))
    | Ok_ctor v -> mk (Ok_ctor (subst_expr env v))
    | Err_ctor v -> mk (Err_ctor (subst_expr env v))
  and subst_arm env (arm : match_arm) : match_arm =
    (* Pattern bindings keep their names: a struct-payload
       binding name is also the field selector the lowering
       looks up, so renaming it would break the bind.  Hygiene
       does not need the rename here: the identity entries
       below shadow any parameter substitution inside the
       arm, and the lowering binds the payload names in the
       arm environment, shadowing caller locals of the same
       name. *)
    let env' =
      List.fold_left
        (fun env b ->
           if b = "_" then env
           else (b, Macro_subst_ident b) :: env)
        env (macro_pattern_bindings arm.pat)
    in
    { arm with
      guard = Option.map (subst_expr env') arm.guard;
      body = subst_block env' arm.body }
  in
  subst_block subst m.mbody

(* ---- deref / try / ref values (unit 21 S3a L5) ----

   A [Box]/[RefCell] value is its alloc-base register with
   the payload at offset +0; a [&] value is a slot pointer
   (scalars, strings, slices) or a home pointer
   (aggregates, Vecs, arrays, Box/RefCell payloads).  The
   helpers below share one payload load and one
   address-of-deref computation across [*e], [&*p] and
   [*p = v]. *)

(* Storage size of a [RefCell] payload in its alloc block
   (unit 21 S3a L5): scalars and pointers take the 8-byte
   word, aggregates their layout size, Vecs their 24-byte
   home, arrays their full stride span. *)
(* unit 21 S3a (muse 65086): per-parameter may-write summary.
   A borrow parameter ([&]/[^], or a method [self] receiver,
   which travels as a caller home pointer) may-write when the
   body assigns through a place rooted at it ([*p =], [p.f =],
   [p[i] =], or through a local borrow alias of it), or passes
   a place rooted at it to a may-write parameter of another
   call (transitive fixpoint, referee D8).  Proto/extern
   callees count as may-write; unknown builtin names are
   read-only.  Method receivers resolve through the methods
   table by name (any same-named method whose self may-write
   marks the receiver written). *)
let rec mw_root_of_expr (e : expr) : string option =
  match e.edesc with
  | Ident n -> Some n
  | Field (b, _) | Index (b, _) | Deref b | Ref b | Borrow b | Try b ->
      mw_root_of_expr b
  | _ -> None

let mw_pattern_names (pat : pattern) : string list =
  match pat.pdesc with
  | PEnum (_, _, names) | PSome names | POk names | PErr names -> names
  | PWildcard | PNone -> []

let mw_param_is_borrow (idx : int) (p : param) : bool =
  p.pref || p.pborrow || (idx = 0 && p.pname = "self")

let mw_callee_param_writes ctx (f : func_decl) (idx : int) : bool =
  if f.is_proto then true
  else
    match List.nth_opt f.params idx with
    | Some p when mw_param_is_borrow idx p ->
        (match Hashtbl.find_opt ctx.may_write (f.fname, idx) with
         | Some b -> b
         | None -> false)
    | _ -> false

let mw_scan_func ctx (target : string) (body : block) : bool =
  let found = ref false in
  (* local borrow aliases of [target] currently in scope *)
  let aliases = ref [] in
  let root_is_target shadow (e : expr) : bool =
    match mw_root_of_expr e with
    | Some n ->
        (n = target && not (List.mem n shadow)) || List.mem n !aliases
    | None -> false
  in
  let rec scan_expr shadow (e : expr) : unit =
    if not !found then
      match e.edesc with
      | Call (name, args) | Generic_call (name, _, args) ->
          (match Hashtbl.find_opt ctx.sigs name with
           | Some f ->
               List.iteri
                 (fun i arg ->
                    if root_is_target shadow arg
                       && mw_callee_param_writes ctx f i
                    then found := true)
                 args
           | None -> ());
          List.iter (scan_expr shadow) args
      | Method_call (recv, mname, args) ->
          let cands =
            Hashtbl.fold
              (fun (_, m) (f, has_self) acc ->
                 if m = mname && has_self then f :: acc else acc)
              ctx.methods []
          in
          if root_is_target shadow recv
             && (cands = []
                 || List.exists
                      (fun f -> mw_callee_param_writes ctx f 0)
                      cands)
          then found := true;
          List.iteri
            (fun i arg ->
               if root_is_target shadow arg
                  && (cands = []
                      || List.exists
                           (fun f -> mw_callee_param_writes ctx f (i + 1))
                           cands)
               then found := true)
            args;
          scan_expr shadow recv;
          List.iter (scan_expr shadow) args
      | Assoc_call (tname, mname, args) ->
          (match Hashtbl.find_opt ctx.methods (tname, mname) with
           | Some (f, has_self) ->
               let off = if has_self then 1 else 0 in
               List.iteri
                 (fun i arg ->
                    if root_is_target shadow arg
                       && mw_callee_param_writes ctx f (i + off)
                    then found := true)
                 args
           | None ->
               List.iter
                 (fun arg ->
                    match arg.edesc with
                    | Ref inner | Borrow inner ->
                        if root_is_target shadow inner then found := true
                    | _ -> ())
                 args);
          List.iter (scan_expr shadow) args
      | Closure (cps, body_e) ->
          let shadow' =
            List.fold_left (fun s cp -> cp.cpname :: s) shadow cps
          in
          scan_expr shadow' body_e
      | Apply (fn_e, args) ->
          scan_expr shadow fn_e;
          List.iter (scan_expr shadow) args
      | If_expr (c, t, eopt) ->
          scan_expr shadow c;
          scan_block shadow t;
          (match eopt with Some b -> scan_block shadow b | None -> ())
      | Match_expr (scrut, arms) ->
          scan_expr shadow scrut;
          List.iter
            (fun arm ->
               let shadow' =
                 List.fold_left
                   (fun s n -> n :: s) shadow (mw_pattern_names arm.pat)
               in
               (match arm.guard with
                | Some g -> scan_expr shadow' g
                | None -> ());
               scan_block shadow' arm.body)
            arms
      | Switch_expr (scrut, cases) ->
          scan_expr shadow scrut;
          List.iter (fun c -> scan_block shadow c.sbody) cases
      | Binary (_, a, b) ->
          scan_expr shadow a;
          scan_expr shadow b
      | Unary (_, a) | Cast (a, _) | Ref a | Borrow a | Deref a | Try a
      | Some_ctor a | Ok_ctor a | Err_ctor a ->
          scan_expr shadow a
      | Index (a, i) ->
          scan_expr shadow a;
          scan_expr shadow i
      | Field (a, _) -> scan_expr shadow a
      | Array_lit es -> List.iter (scan_expr shadow) es
      | Array_repeat (a, _) -> scan_expr shadow a
      | Struct_lit (_, fields, base) ->
          List.iter (fun (_, fe) -> scan_expr shadow fe) fields;
          (match base with Some b -> scan_expr shadow b | None -> ())
      | Enum_lit (_, _, fields) ->
          List.iter (fun (_, fe) -> scan_expr shadow fe) fields
      | Generic_struct_lit (_, _, fields, base) ->
          List.iter (fun (_, fe) -> scan_expr shadow fe) fields;
          (match base with Some b -> scan_expr shadow b | None -> ())
      | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ | Ident _
      | None_ctor ->
          ()
  and scan_block shadow (b : block) : unit =
    let saved_aliases = !aliases in
    let shadow = ref shadow in
    List.iter
      (fun st ->
         if not !found then
           match st.sdesc with
           | Let (name, _, v) ->
               scan_expr !shadow v;
               (match v.edesc with
                | Ref inner | Borrow inner ->
                    if root_is_target !shadow inner then
                      aliases := name :: !aliases
                | Ident n ->
                    if root_is_target !shadow v then
                      aliases := name :: !aliases
                    else ignore n
                | _ -> ());
               shadow := name :: !shadow
           | Place_assign (target_e, _, v) ->
               if root_is_target !shadow target_e then found := true;
               scan_expr !shadow target_e;
               scan_expr !shadow v
           | Return (Some v) -> scan_expr !shadow v
           | Return None -> ()
           | Expr_stmt e -> scan_expr !shadow e
           | Block_stmt b -> scan_block !shadow b
           | While (c, b) ->
               scan_expr !shadow c;
               scan_block !shadow b
           | For (vname, lo, hi, b) ->
               scan_expr !shadow lo;
               scan_expr !shadow hi;
               scan_block (vname :: !shadow) b
           | Break | Continue -> ())
      b.stmts;
    (match b.tail with Some t -> scan_expr !shadow t | None -> ());
    aliases := saved_aliases
  in
  scan_block [] body;
  !found

let ensure_may_write ctx : unit =
  if not ctx.may_write_ready then begin
    ctx.may_write_ready <- true;
    let funcs = Hashtbl.fold (fun _ f acc -> f :: acc) ctx.sigs [] in
    let changed = ref true in
    let rounds = ref 0 in
    while !changed && !rounds < 64 do
      changed := false;
      incr rounds;
      List.iter
        (fun f ->
           if not f.is_proto then
             List.iteri
               (fun i p ->
                  if mw_param_is_borrow i p then begin
                    let cur =
                      match Hashtbl.find_opt ctx.may_write (f.fname, i) with
                      | Some b -> b
                      | None -> false
                    in
                    if not cur && mw_scan_func ctx p.pname f.body then begin
                      Hashtbl.replace ctx.may_write (f.fname, i) true;
                      changed := true
                    end
                  end)
               f.params)
        funcs
    done
  end

let param_may_write ctx (f : func_decl) (idx : int) : bool =
  ensure_may_write ctx;
  mw_callee_param_writes ctx f idx

(* unit 21 S3a (muse 65086): local borrow conflict checks
   (referee view stage 1).  A block pre-scan records which
   names the block writes through — a place assignment rooted
   at the name, or the name passed to a may-write parameter —
   with alias propagation through plain [let] aliases and
   reborrows.  Creating a borrow of a place that overlaps a
   live borrow rejects when either borrow is written through
   in the block; a direct write to a place overlapping a
   live borrow rejects outright (B2: even an unused borrow
   conflicts).  Disjoint field places never conflict. *)
let compute_borrow_writes ctx (stmts : stmt list) (tail : expr option) :
    (string, bool) Hashtbl.t =
  let writes = Hashtbl.create 16 in
  let aliases = ref [] in
  let mark n = Hashtbl.replace writes n true in
  let root_name (e : expr) : string option = mw_root_of_expr e in
  let rec scan_expr shadow (e : expr) : unit =
    match e.edesc with
    | Call (name, args) | Generic_call (name, _, args) ->
        (match Hashtbl.find_opt ctx.sigs name with
         | Some f ->
             List.iteri
               (fun i arg ->
                  match root_name arg with
                  | Some n
                    when not (List.mem n shadow)
                         && mw_callee_param_writes ctx f i ->
                      mark n
                  | _ -> ())
               args
         | None -> ());
        List.iter (scan_expr shadow) args
    | Method_call (recv, mname, args) ->
        let cands =
          Hashtbl.fold
            (fun (_, m) (f, has_self) acc ->
               if m = mname && has_self then f :: acc else acc)
            ctx.methods []
        in
        (match root_name recv with
         | Some n
           when not (List.mem n shadow)
                && (cands = []
                    || List.exists
                         (fun f -> mw_callee_param_writes ctx f 0)
                         cands) ->
             mark n
         | _ -> ());
        List.iteri
          (fun i arg ->
             match root_name arg with
             | Some n
               when not (List.mem n shadow)
                    && (cands = []
                        || List.exists
                             (fun f -> mw_callee_param_writes ctx f (i + 1))
                             cands) ->
                 mark n
             | _ -> ())
          args;
        scan_expr shadow recv;
        List.iter (scan_expr shadow) args
    | Assoc_call (tname, mname, args) ->
        (match Hashtbl.find_opt ctx.methods (tname, mname) with
         | Some (f, has_self) ->
             let off = if has_self then 1 else 0 in
             List.iteri
               (fun i arg ->
                  match root_name arg with
                  | Some n
                    when not (List.mem n shadow)
                         && mw_callee_param_writes ctx f (i + off) ->
                      mark n
                  | _ -> ())
               args
         | None -> ());
        List.iter (scan_expr shadow) args
    | Closure (cps, body_e) ->
        let shadow' =
          List.fold_left (fun s cp -> cp.cpname :: s) shadow cps
        in
        scan_expr shadow' body_e
    | Apply (fn_e, args) ->
        scan_expr shadow fn_e;
        List.iter (scan_expr shadow) args
    | If_expr (c, t, eopt) ->
        scan_expr shadow c;
        scan_block shadow t;
        (match eopt with Some b -> scan_block shadow b | None -> ())
    | Match_expr (scrut, arms) ->
        scan_expr shadow scrut;
        List.iter
          (fun arm ->
             let shadow' =
               List.fold_left
                 (fun s n -> n :: s) shadow (mw_pattern_names arm.pat)
             in
             (match arm.guard with
              | Some g -> scan_expr shadow' g
              | None -> ());
             scan_block shadow' arm.body)
          arms
    | Switch_expr (scrut, cases) ->
        scan_expr shadow scrut;
        List.iter (fun c -> scan_block shadow c.sbody) cases
    | Binary (_, a, b) ->
        scan_expr shadow a;
        scan_expr shadow b
    | Unary (_, a) | Cast (a, _) | Ref a | Borrow a | Deref a | Try a
    | Some_ctor a | Ok_ctor a | Err_ctor a ->
        scan_expr shadow a
    | Index (a, i) ->
        scan_expr shadow a;
        scan_expr shadow i
    | Field (a, _) -> scan_expr shadow a
    | Array_lit es -> List.iter (scan_expr shadow) es
    | Array_repeat (a, _) -> scan_expr shadow a
    | Struct_lit (_, fields, base) ->
        List.iter (fun (_, fe) -> scan_expr shadow fe) fields;
        (match base with Some b -> scan_expr shadow b | None -> ())
    | Enum_lit (_, _, fields) ->
        List.iter (fun (_, fe) -> scan_expr shadow fe) fields
    | Generic_struct_lit (_, _, fields, base) ->
        List.iter (fun (_, fe) -> scan_expr shadow fe) fields;
        (match base with Some b -> scan_expr shadow b | None -> ())
    | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ | Ident _
    | None_ctor ->
        ()
  and scan_block shadow (b : block) : unit =
    List.iter (scan_stmt shadow) b.stmts;
    (match b.tail with Some t -> scan_expr shadow t | None -> ())
  and scan_stmt shadow (st : stmt) : unit =
    match st.sdesc with
    | Let (name, _, v) ->
        scan_expr shadow v;
        (match v.edesc with
         | Ident src -> aliases := (name, src) :: !aliases
         | Ref inner | Borrow inner ->
             (match root_name inner with
              | Some src -> aliases := (name, src) :: !aliases
              | None -> ())
         | _ -> ())
    | Place_assign (target_e, _, v) ->
        (match root_name target_e with
         | Some n when not (List.mem n shadow) -> mark n
         | _ -> ());
        scan_expr shadow target_e;
        scan_expr shadow v
    | Return (Some v) -> scan_expr shadow v
    | Return None -> ()
    | Expr_stmt e -> scan_expr shadow e
    | Block_stmt b -> scan_block shadow b
    | While (c, b) ->
        scan_expr shadow c;
        scan_block shadow b
    | For (vname, lo, hi, b) ->
        scan_expr shadow lo;
        scan_expr shadow hi;
        scan_block (vname :: shadow) b
    | Break | Continue -> ()
  in
  List.iter (scan_stmt []) stmts;
  (match tail with Some t -> scan_expr [] t | None -> ());
  (* alias propagation: writing through an alias writes the
     borrowed place, and a write to the place is a write
     through every alias of it *)
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (a, b) ->
         let wa = Hashtbl.mem writes a and wb = Hashtbl.mem writes b in
         if wa && not wb then begin
           mark b;
           changed := true
         end;
         if wb && not wa then begin
           mark a;
           changed := true
         end)
      !aliases
  done;
  writes

let borrow_written_through ctx (name : string) : bool =
  List.exists
    (fun m ->
       match Hashtbl.find_opt m name with Some b -> b | None -> false)
    ctx.borrow_write_stack

let resolve_borrow_place ctx (place : string) : string =
  let root = place_root place in
  match
    List.find_opt (fun (v, _, _) -> v = root) ctx.active_borrows
  with
  | Some (_, origin, _) ->
      origin
      ^ String.sub place (String.length root)
          (String.length place - String.length root)
  | None -> place

let borrow_group_of ctx (name : string) : int option =
  match
    List.find_opt (fun (v, _, _) -> v = name) ctx.active_borrows
  with
  | Some (_, _, g) -> Some g
  | None -> None

let places_overlap a b = place_is_prefix a b || place_is_prefix b a

(* unit 21 S4b-2: borrow-origin view tracking (referee
   E_res).  The root binding of a place expression, through
   field/index projections and [&]/[^]/[*] wrappers; [None]
   for temporaries (call results, literals). *)
let rec place_root_of_expr (e : expr) : string option =
  match e.edesc with
  | Ident name -> Some name
  | Field (base, _) -> place_root_of_expr base
  | Index (target, _) -> place_root_of_expr target
  | Deref inner | Ref inner | Borrow inner -> place_root_of_expr inner
  | _ -> None

(* The origin root of a view-producing expression: a view
   binding, an origin-annotated call (the root of its
   origin argument), or a [__slice_view] production (the
   root of its data argument's first argument, the
   generated wrapper shape, or of the argument itself).
   Anything else is not a view. *)
let view_origin_of_expr ctx (e : expr) : string option =
  match e.edesc with
  | Ident name -> List.assoc_opt name ctx.view_origins
  | Call ("__slice_view", p :: _) -> (
      match p.edesc with
      | Call (_, a0 :: _) -> place_root_of_expr a0
      | _ -> place_root_of_expr p)
  | Call (name, args) -> (
      match Hashtbl.find_opt ctx.sigs name with
      | Some f -> (
          match f.ret_borrow_origin with
          | Some origin ->
              let rec find i = function
                | [] -> None
                | (p : param) :: rest ->
                    if p.pname = origin then
                      match List.nth_opt args i with
                      | Some arg -> place_root_of_expr arg
                      | None -> None
                    else find (i + 1) rest
              in
              find 0 f.params
          | None -> None)
      | None -> None)
  | _ -> None

(* A read of a view whose origin was invalidated by an
   intervening owner move or may-invalidate call rejects
   (referee BorrowUseAfterInvalidation). *)
let check_view_read ctx span (name : string) : unit =
  match List.assoc_opt name ctx.view_origins with
  | Some origin when Hashtbl.mem ctx.view_invalidated origin ->
      err span
        (Printf.sprintf
           "borrow view used after invalidation in sla unit 21 \
            (error.BorrowUseAfterInvalidation: view '%s' borrows \
            from '%s', which was moved, freed, or passed to a \
            call that may invalidate it; the view may not be \
            used after that point)"
           name origin)
  | _ -> ()

(* Kill every live view of [root]: record the origin as
   invalidated when a view of it is currently in scope.
   An origin with no live view records nothing, so a view
   created after the event starts live. *)
let invalidate_view_origin ctx (root : string) : unit =
  if List.exists (fun (_, origin) -> origin = root) ctx.view_origins
  then Hashtbl.replace ctx.view_invalidated root ()

(* A view may leave the function only through an
   origin-annotated return naming the same root (referee
   BorrowEscape). *)
let check_return_view_escape ctx (e : expr) : unit =
  match view_origin_of_expr ctx e with
  | None -> ()
  | Some origin -> (
      match ctx.cur_ret_origin with
      | None ->
          err e.espan
            (Printf.sprintf
               "borrow view escapes in sla unit 21 \
                (error.BorrowEscape: returning a borrow view \
                from '%s', which has no origin annotation; v1 \
                borrows are non-escaping and may only be \
                returned through a '-> &[u8][param]' annotation)"
               ctx.cur_fname)
      | Some expected when expected <> origin ->
          err e.espan
            (Printf.sprintf
               "borrow view escapes in sla unit 21 \
                (error.BorrowEscape: the returned view borrows \
                from '%s', but the return annotation of '%s' \
                names '%s')"
               origin ctx.cur_fname expected)
      | Some _ -> ())

(* A handle newtype (the E_res owner families): a struct
   whose only field is the integer [raw] handle word.
   Handle newtypes are move-only at a let binding (referee
   stock checker behavior: a plain let from a non-Copy
   binding consumes it), so the source binding is dead
   after the move. *)
let is_handle_newtype_ty ctx span (ty : ty) : bool =
  match ty with
  | Struct_ty name -> (
      match (struct_layout ctx span name).sl_fields with
      | [ ("raw", Prim t, _) ] -> is_integer_ty t
      | _ -> false)
  | _ -> false

(* A new local borrow of [origin] (already resolved through
   any parent borrow) conflicts with a live borrow of an
   overlapping place when either side is written through in
   its block.  [parent_group] exempts the reborrow parent. *)
let check_new_local_borrow ctx span (name : string) (origin : string)
    (parent_group : int option) : unit =
  let w_new = borrow_written_through ctx name in
  List.iter
    (fun (v, oplace, g) ->
       if Some g <> parent_group && places_overlap origin oplace
          && (w_new || borrow_written_through ctx v)
       then
         err span
           (Printf.sprintf
              "borrow conflict in sla unit 21 \
               (error.BorrowConflict: '%s' borrows '%s' while \
               '%s' already borrows '%s', and at least one of \
               them is written through — overlapping borrows \
               would alias; borrow disjoint fields or end the \
               earlier borrow's scope first)"
              name origin v oplace))
    ctx.active_borrows

(* A write to [place] (resolved) conflicts with every live
   borrow of an overlapping place except the borrow group
   the write goes through ([through_group]). *)
let check_write_against_borrows ctx span (place : string)
    (through_group : int option) : unit =
  List.iter
    (fun (v, oplace, g) ->
       if Some g <> through_group && places_overlap place oplace then
         err span
           (Printf.sprintf
              "borrow conflict in sla unit 21 \
               (error.BorrowConflict: this write to '%s' \
               overlaps '%s', borrowed by '%s' — writing a \
               borrowed place directly would alias the borrow; \
               write a disjoint field or end the borrow's \
               scope first)"
              place oplace v))
    ctx.active_borrows

let rec refcell_payload_size ctx span (elem : ty) : int =
  match elem with
  | Prim Sa_types.Ptr -> 16
  | Prim _ | Raw_ptr | Box_ty _ | Refcell_ty _ -> 8
  | Struct_ty _ | Enum_ty _ -> aggregate_size ctx span elem
  | Vec_ty _ -> 32
  | Array_ty (e, n) -> n * array_elem_stride ctx span e
  | _ ->
      err span
        (Printf.sprintf
           "RefCell<%s> is not in the sla unit 21 subset"
           (ty_name elem))

and refcell_clone ctx span (opnd : operand) (elem : ty) : string =
  (* Clone-transfer a RefCell value: a fresh block holding a
     byte copy of the payload, like the Box clone. *)
  let (base, mat) = ptr_reg_of ctx opnd in
  let nb = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = alloc %d" nb
       (refcell_payload_size ctx span elem));
  copy_bytes ctx nb base (refcell_payload_size ctx span elem);
  if mat then emit ctx (Printf.sprintf "!%s" base);
  nb

and load_payload_at ctx span base off (elem : ty) : operand * ty =
  match elem with
  | Prim Sa_types.Ptr ->
      let a = addr_of ctx base off in
      let p = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p a);
      let l = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" l a);
      Hashtbl.replace ctx.str_lens p l;
      Hashtbl.replace ctx.str_durable p false;
      (Reg p, Prim Sa_types.Ptr)
  | Prim t ->
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+%d as %s" r base off
           (prim_name t));
      (Reg r, Prim t)
  | Raw_ptr | Box_ty _ | Refcell_ty _ ->
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+%d as ptr" r base off);
      (Reg r, elem)
  | Struct_ty _ | Enum_ty _ | Array_ty _ | Vec_ty _ ->
      (* The payload home sits inline at [base + off]; the
         result aliases it (consumers copy at binding
         boundaries, like a field projection). *)
      (Reg (addr_of ctx base off), elem)
  | _ ->
      err span
        (Printf.sprintf
           "dereference of a %s payload is not in the sla unit \
            21 subset"
           (ty_name elem))

(* The address a dereference of [e] reads through, with the
   pointee type when it is known statically ([None] for a
   raw pointer, whose pointee comes from the use site). *)
and deref_pointer ctx env (e : expr) : string * ty option =
  match e.edesc with
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env e.espan env name in
      if Hashtbl.mem ctx.ref_slots reg then (reg, Some ty)
      else if Hashtbl.mem ctx.ref_params name then (reg, Some ty)
      else begin
        let (opnd, ty) = lower_expr ctx env ~expected:None e in
        pointer_of_value ctx e.espan opnd ty
      end
  | Deref inner ->
      let (addr, pointee) = deref_pointer ctx env inner in
      (match pointee with
       | Some (Box_ty elem) | Some (Refcell_ty elem)
       | Some (Ref_ty elem) ->
           let r = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+0 as ptr" r addr);
           (r, Some elem)
       | Some Raw_ptr ->
           let r = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+0 as ptr" r addr);
           (r, None)
       | Some ty ->
           err e.espan
             (Printf.sprintf
                "cannot dereference a value of type %s in sla \
                 unit 21 (deref needs a & borrow, a raw ptr, \
                 or a Box/RefCell)"
                (ty_name ty))
       | None ->
           err e.espan
             "cannot dereference through a raw pointer twice \
              in sla unit 21 (the pointee type is unknown)")
  | Borrow inner ->
      let (opnd, ty) = lower_borrow_move ctx env e inner in
      pointer_of_value ctx e.espan opnd ty
  | Ref place -> 
      let (addr, pointee) = ref_value_addr ctx env place in
      (addr, Some pointee)
  | _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      pointer_of_value ctx e.espan opnd ty

and pointer_of_value ctx span (opnd : operand) (ty : ty)
    : string * ty option =
  match ty with
  | Box_ty elem | Refcell_ty elem | Ref_ty elem ->
      let (base, _mat) = ptr_reg_of ctx opnd in
      (base, Some elem)
  | Raw_ptr ->
      let (base, _mat) = ptr_reg_of ctx opnd in
      (base, None)
  | _ ->
      err span
        (Printf.sprintf
           "cannot dereference a value of type %s in sla unit \
            21 (deref needs a & borrow, a raw ptr, or a \
            Box/RefCell)"
           (ty_name ty))

(* Lower [^inner] as the referee move expression: the value
   of [inner], with its place consumed exactly once.  Call
   arguments against [^] parameters are intercepted in
   [lower_arg] before reaching here. *)
and lower_borrow_move ctx env (e : expr) (inner : expr)
    : operand * ty =
  let (opnd, ty) = lower_expr ctx env ~expected:None inner in
  (match place_of_expr inner with
   | Some place ->
       mark_place_moved ctx env e.espan place
         "by the move (^) expression"
   | None -> ());
  (opnd, ty)

(* The address of a place taken as a [&] value, with the
   pointee type: the [ref_place_addr] computation without a
   parameter to check against.  Scalar/string/slice places
   pass a caller slot seeded with the current value, with a
   write-back registered for the next call drain, exactly
   like a [&] argument. *)
and ref_value_addr ctx env (place : expr) : string * ty =
  (match place_of_expr place with
   | Some p -> check_place_read ctx place.espan p
   | None -> ());
  match place.edesc with
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env place.espan env name in
      (* A [&] parameter's reg already is the address a [&]
         value needs (see [ref_place_addr]); do not wrap it
         in a second slot (unit 21 S3a fix2). *)
      if reg = name && Hashtbl.mem ctx.ref_params name then (reg, ty)
      else
      (match Hashtbl.find_opt ctx.ref_slots reg with
       | Some _ -> (reg, ty)
       | None ->
           (match ty with
            | Struct_ty _ | Enum_ty _ | Vec_ty _ | Array_ty _ ->
                (reg, ty)
            | Box_ty _ | Refcell_ty _ ->
                let slot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 8" slot);
                emit ctx
                  (Printf.sprintf "store %s+0, %s as ptr" slot reg);
                ctx.pending_writebacks <-
                  (fun () ->
                     let v = fresh_reg ctx in
                     emit ctx
                       (Printf.sprintf "%s = load %s+0 as ptr" v slot);
                     if v <> reg then
                       emit ctx (Printf.sprintf "%s = %s" reg v))
                  :: ctx.pending_writebacks;
                (slot, ty)
            | Slice_ty _ ->
                let (ptr, len, _e) = slice_pair ctx env place in
                let slot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 16" slot);
                emit ctx
                  (Printf.sprintf "store %s+0, %s as ptr" slot ptr);
                emit ctx
                  (Printf.sprintf "store %s+8, %s as u64" slot len);
                ctx.pending_writebacks <-
                  (fun () ->
                     let (p2, l2) = slice_pair_load ctx slot in
                     Hashtbl.replace ctx.pair_writeback reg (p2, l2))
                  :: ctx.pending_writebacks;
                (slot, ty)
            | Prim Sa_types.Ptr ->
                let (ptr, len) = string_operand ctx env place in
                let slot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 16" slot);
                emit ctx
                  (Printf.sprintf "store %s+0, %s as ptr" slot ptr);
                emit ctx
                  (Printf.sprintf "store %s+8, %s as u64" slot len);
                ctx.pending_writebacks <-
                  (fun () ->
                     let (p2, l2) = slice_pair_load ctx slot in
                     Hashtbl.replace ctx.pair_writeback reg (p2, l2))
                  :: ctx.pending_writebacks;
                (slot, ty)
            | Prim t ->
                let slot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 8" slot);
                emit ctx
                  (Printf.sprintf "store %s+0, %s as %s" slot reg
                     (prim_name t));
                ctx.pending_writebacks <-
                  (fun () ->
                     let v = fresh_reg ctx in
                     emit ctx
                       (Printf.sprintf "%s = load %s+0 as %s" v slot
                          (prim_name t));
                     let cv = copy_operand ctx place.espan (Reg v) t in
                     match cv with
                     | Imm txt ->
                         emit ctx
                           (Printf.sprintf "%s = %s as %s" reg txt
                              (prim_name t))
                     | Reg r ->
                         if r <> reg then
                           emit ctx (Printf.sprintf "%s = %s" reg r))
                  :: ctx.pending_writebacks;
                (slot, ty)
            | Raw_ptr ->
                let slot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 8" slot);
                emit ctx
                  (Printf.sprintf "store %s+0, %s as ptr" slot reg);
                ctx.pending_writebacks <-
                  (fun () ->
                     let v = fresh_reg ctx in
                     emit ctx
                       (Printf.sprintf "%s = load %s+0 as ptr" v slot);
                     if v <> reg then
                       emit ctx (Printf.sprintf "%s = %s" reg v))
                  :: ctx.pending_writebacks;
                (slot, ty)
            | _ ->
                err place.espan
                  (Printf.sprintf
                     "ref values of type %s are not in the sla \
                      unit 21 subset"
                     (ty_name ty))))
  | Field _ | Index _ ->
      let (addr, fty, miss) = resolve_place ctx env place in
      (match miss with
       | Some m -> ctx.pending_miss <- m :: ctx.pending_miss
       | None -> ());
      (addr, fty)
  | Deref inner ->
      (match deref_pointer ctx env inner with
       | (addr, Some pointee) -> (addr, pointee)
       | (_, None) ->
           err place.espan
             "cannot take the address of a raw-pointer \
              dereference in sla unit 21 (the pointee type \
              is unknown)")
  | _ ->
      err place.espan
        "ref argument must be a place (a variable, field \
         path, index, or dereference) in sla unit 21"

and lower_deref ctx env ~expected (e : expr) (inner : expr)
    : operand * ty =
  match inner.edesc with
  | Ident name ->
      let (reg, _ty, _pinned) = lookup_env inner.espan env name in
      if Hashtbl.mem ctx.ref_slots reg || Hashtbl.mem ctx.ref_params name
      then
        (* A [&] binding already reads through its slot/home. *)
        lower_expr ctx env ~expected inner
      else begin
        let (addr, pointee) = deref_pointer ctx env inner in
        let elem =
          match pointee with
          | Some t -> t
          | None ->
              (match expected with
               | Some t -> t
               | None ->
                   err e.espan
                     "cannot infer the pointee type of a raw \
                      pointer dereference in sla unit 21 \
                      (annotate the binding)")
        in
        load_payload_at ctx e.espan addr 0 elem
      end
  | Ref place ->
      (* [*&place] is the place's own value. *)
      lower_expr ctx env ~expected place
  | _ ->
      let (addr, pointee) = deref_pointer ctx env inner in
      let elem =
        match pointee with
        | Some t -> t
        | None ->
            (match expected with
             | Some t -> t
             | None ->
                 err e.espan
                   "cannot infer the pointee type of a raw \
                    pointer dereference in sla unit 21 \
                    (annotate the binding)")
      in
      let result = load_payload_at ctx e.espan addr 0 elem in
      (* [*^box] consumes the Box: the payload value escapes
         as the result, so only the shell block is released
         (unit 21 S3a L5). *)
      (match (inner.edesc, static_ty ctx env inner) with
       | Borrow _, Some (Box_ty _ | Refcell_ty _)
         when addr <> ""
              && not (String.contains addr '+')
              && not (String.contains addr ' ') ->
           emit ctx (Printf.sprintf "!%s" addr)
       | _ -> ());
      result

(* Owned-pointer release (unit 21 S3a L5): SA has no implicit
   drops, so a Box/RefCell block whose binding dies (block
   exit, return, try error edge, assignment overwrite) must be
   released with [!] or the referee leak checker traps.  A
   binding whose place was moved, a [&] borrow, and a binding
   whose value escapes as the block/return result are exempt. *)
(* Unit 21 S4b-3 route A helpers: Vec buffer root tracking
   (see the [vec_roots] field comment).  [vec_canon] is the
   home key both the allocating site and the release site
   compute; [vec_root_add] registers an alloc-root register
   as a new generation of the home and returns its index
   (the value stored at home+24 while that generation is
   current); [vec_release_current_root] frees the current
   generation through an index branch chain, or falls back
   to releasing the loaded buffer pointer [buf] when the
   home has no registered roots in this function. *)
and vec_canon ctx r =
  match Hashtbl.find_opt ctx.addr_canon r with
  | Some c -> c
  | None -> r

and vec_root_add ctx home root =
  let key = vec_canon ctx home in
  let roots =
    match Hashtbl.find_opt ctx.vec_roots key with
    | Some rs -> rs
    | None -> []
  in
  let rec find i = function
    | [] -> None
    | r :: rest -> if r = root then Some i else find (i + 1) rest
  in
  match find 0 roots with
  | Some i -> i
  | None ->
      Hashtbl.replace ctx.vec_roots key (roots @ [ root ]);
      List.length roots

and vec_roots_of ctx home =
  match Hashtbl.find_opt ctx.vec_roots (vec_canon ctx home) with
  | Some rs -> rs
  | None -> []

and vec_store_root_idx ctx home idx =
  emit ctx (Printf.sprintf "store %s+24, %d as u64" home idx)

(* Free the root named by the home's +24 index, skipping
   [except] (the root a grow just allocated, which is not
   the generation being replaced).  With no registered
   roots, release [buf] as before route A. *)
and vec_release_current_root ctx home buf ~except =
  (* Release the buffer currently in the home through a
     fresh load used for nothing else.  F4 home-slot
     provenance (release_prov) hands the slot's alloc-root
     provenance to such a load when the home is a fresh
     single-Alloc object whose +0 slot only ever stores
     alloc roots, so this frees the current generation
     whichever root allocated it.  The earlier index chain
     over the root registers cannot work: grow roots are
     allocated in sibling branches, and the referee traps
     a release naming a register with no definition on the
     current path (UnknownRegister), while joining the
     branches first traps PhiStateConflict / the same
     UnknownRegister on the not-yet-merged predecessor.
     [buf] (a load the caller also derives pointers from)
     never qualifies for provenance, hence the fresh load.
     Homes whose slot does not qualify (parameters, escaped
     homes) keep the pre-existing no-op release. *)
  ignore (buf, except);
  let fr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = load %s+0 as ptr" fr home);
  emit ctx (Printf.sprintf "!%s" fr)

and release_helper_name prefix name =
  let b = Buffer.create (String.length name + 16) in
  Buffer.add_string b prefix;
  String.iter
    (fun c ->
       match c with
       | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' ->
           Buffer.add_char b c
       | _ -> Buffer.add_char b '_')
    name;
  Buffer.contents b

(* Whether [release_at] on a value of this type emits any
   release work at all (seg80 frontend cleanup, muse 69251):
   a Vec element with no releasable interior needs no
   per-element release loop, only the buffer root release.
   Mirrors [release_at]'s own dispatch: Box/RefCell blocks
   and Vec buffers always release, struct/array interiors
   recurse, everything else (scalar, string, enum payload,
   raw pointer) releases nothing.  A struct name revisited
   on the current path counts as releasable: the recursive
   case delegates to the generated helper, and staying
   conservative keeps the loop. *)
and has_releasable_interior ctx ty =
  let rec go seen = function
    | Box_ty _ | Refcell_ty _ | Vec_ty _ -> true
    | Array_ty (elem, n) -> n > 0 && go seen elem
    | Struct_ty name ->
        if List.mem name seen then true
        else
          let sl = struct_layout ctx Sla_error.dummy_span name in
          List.exists
            (fun (_, fty, _) -> go (name :: seen) fty)
            sl.sl_fields
    | _ -> false
  in
  go [] ty

(* The [release_dup_at] counterpart: Box/RefCell blocks are
   shared with the copy and stay, so only Vec buffers (and
   struct/array interiors holding them) count. *)
and has_dup_releasable_interior ctx ty =
  let rec go seen = function
    | Vec_ty _ -> true
    | Array_ty (elem, n) -> n > 0 && go seen elem
    | Struct_ty name ->
        if List.mem name seen then true
        else
          let sl = struct_layout ctx Sla_error.dummy_span name in
          List.exists
            (fun (_, fty, _) -> go (name :: seen) fty)
            sl.sl_fields
    | _ -> false
  in
  go [] ty

(* Deep release of the owned value stored at [addr]: a
   Box/RefCell slot's block is freed after its payload's own
   owned fields (a [Box<Box<T>>] frees the inner block too);
   struct/array values release field/element-wise.  Enum
   payloads are tag-dependent and stay unreleased here, as
   before.  A Vec value (unit 21 S4b-3 dropplan deep
   release): every live element slot releases its own owned
   interior first (a struct element's Box/Vec fields, a
   nested Vec's buffer), then the buffer itself is freed;
   the 24-byte home is frame storage and needs no release.
   Scalar, string and slice elements own nothing releasable
   here, matching the pre-existing release policy for those
   types everywhere else. *)
and release_at ctx addr ty =
  match ty with
  | Box_ty _ | Refcell_ty _ | Struct_ty _ | Array_ty _ | Vec_ty _ ->
      with_mark ctx "REL" (ty_name ty) (fun () -> release_at_raw ctx addr ty)
  | _ -> ()

and release_at_raw ctx addr ty =
  match ty with
  | Box_ty elem | Refcell_ty elem ->
      let base = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" base addr);
      release_at ctx base elem;
      emit ctx (Printf.sprintf "!%s" base)
  | Struct_ty name ->
      if List.mem name ctx.release_expanding then begin
        (* Recursive type: delegate to the generated helper
           so the recursion is a run-time call. *)
        if not (Hashtbl.mem ctx.release_helpers name) then begin
          Hashtbl.add ctx.release_helpers name ty;
          ctx.release_helper_order <-
            ctx.release_helper_order @ [ name ]
        end;
        emit ctx
          (Printf.sprintf "call @%s(%s)"
             (release_helper_name "__sla_release_" name) addr)
      end else begin
        let sl = struct_layout ctx Sla_error.dummy_span name in
        let expand () =
          ctx.release_expanding <- name :: ctx.release_expanding;
          List.iter
            (fun (_, fty, off) ->
               release_at ctx (addr_of ctx addr off) fty)
            sl.sl_fields;
          ctx.release_expanding <-
            (match ctx.release_expanding with
             | _ :: rest -> rest
             | [] -> [])
        in
        let derives =
          List.exists
            (fun (_, fty, off) -> off > 0 && has_releasable_interior ctx fty)
            sl.sl_fields
        in
        if rel_outline_on && copy_outline_min > 0 && derives then
          outline_or_inline ctx
            ~register:(fun () ->
                if not (Hashtbl.mem ctx.release_helpers name) then begin
                  Hashtbl.add ctx.release_helpers name ty;
                  ctx.release_helper_order <-
                    ctx.release_helper_order @ [ name ]
                end)
            ~call:(Printf.sprintf "call @%s(%s)"
                     (release_helper_name "__sla_release_" name) addr)
            expand
        else expand ()
      end
  | Array_ty (elem, n) ->
      List.iter
        (fun i ->
           release_at ctx
             (addr_of ctx addr
                (i * array_elem_stride ctx Sla_error.dummy_span elem))
             elem)
        (List.init n Fun.id)
  | Vec_ty elem ->
      let buf = vec_load_buf ctx addr in
      (* seg80 frontend cleanup (muse 69251): an element
         with no releasable interior needs no per-element
         loop at all; only the buffer root release below
         remains.  When the loop is kept, the interior slot
         pointer is settled with a move ([^slot]) instead of
         a release: the slot is not a heap block, the
         referee only needs the register consumed before
         the back edge (a [ptr_add] on a heap base is not
         ephemeral), and a move emits no release on either
         backend. *)
      if has_releasable_interior ctx elem then begin
        let len = vec_load_len ctx addr in
        if rel_outline_on && copy_outline_min > 0 then begin
          let hname = relelems_helper_name elem in
          outline_or_inline ctx
            ~register:(fun () ->
                if not (Hashtbl.mem relelems_helpers hname) then begin
                  Hashtbl.add relelems_helpers hname elem;
                  relelems_helper_order := !relelems_helper_order @ [ hname ]
                end)
            ~call:(Printf.sprintf "call @%s(%s, %s)" hname buf len)
            (fun () -> release_elems_loop ctx buf len elem)
        end else
          release_elems_loop ctx buf len elem
      end;
      (* Route A: free the current buffer generation's
         alloc root; releasing the loaded [buf] alone is a
         machine no-op (F4 provenance). *)
      vec_release_current_root ctx addr buf ~except:None
  | _ -> ()

(* hark sla-size phase 2b: the per-element interior release
   loop of a Vec value ([buf], [len] already loaded). *)
and release_elems_loop ctx buf len elem =
      begin
        let stride = vec_elem_stride ctx Sla_error.dummy_span elem in
        let i = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as u64" i);
        let l_cond = fresh_label ctx "VREL_COND" in
        let l_body = fresh_label ctx "VREL_BODY" in
        let l_end = fresh_label ctx "VREL_END" in
        emit_label ctx l_cond;
        let more = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = ult %s, %s" more i len);
        emit_terminator ctx
          (Printf.sprintf "br %s -> %s, %s" more l_body l_end);
        emit_label ctx l_body;
        let off = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = mul %s, %d" off i stride);
        let slot = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = ptr_add %s, %s" slot buf off);
        Hashtbl.replace ctx.addr_canon slot
          (vec_canon ctx buf ^ "+dyn");
        release_at ctx slot elem;
        emit ctx (Printf.sprintf "^%s" slot);
        emit ctx (Printf.sprintf "%s = add %s, 1" i i);
        emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
        emit_label ctx l_end
      end

and relelems_helper_name elem =
  let tn = ty_name elem in
  let b = Buffer.create (String.length tn + 24) in
  Buffer.add_string b "__sla_relelems_";
  String.iter
    (fun c ->
       match c with
       | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> Buffer.add_char b c
       | _ -> Buffer.add_char b '_')
    tn;
  Buffer.add_char b '_';
  Buffer.add_string b (String.sub (Digest.to_hex (Digest.string tn)) 0 8);
  Buffer.contents b

(* Release only the interiors a deep copy duplicated (unit
   21 S4b-3): [deep_fixup] gives every Vec field a fresh
   buffer but byte-copies Box/RefCell fields, so after a
   copy the source slot still owns its Vec buffers while its
   Box blocks are shared with (owned by) the destination.
   Used where a copied-from slot dies but its copy lives on
   (Vec grow): Vec buffers release in full, struct/array
   interiors recurse, Box/RefCell blocks and enum payloads
   stay. *)
and release_dup_at ctx addr ty =
  with_mark ctx "RELDUP" (ty_name ty) (fun () -> release_dup_at_raw ctx addr ty)

and release_dup_at_raw ctx addr ty =
  match ty with
  | Vec_ty elem ->
      let buf = vec_load_buf ctx addr in
      (* Same seg80 cleanup as [release_at]: skip the loop
         when no element interior is duplicated-owned, and
         settle the interior slot with a move when the loop
         is kept. *)
      if has_dup_releasable_interior ctx elem then begin
        let stride = vec_elem_stride ctx Sla_error.dummy_span elem in
        let len = vec_load_len ctx addr in
        let i = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as u64" i);
        let l_cond = fresh_label ctx "VDREL_COND" in
        let l_body = fresh_label ctx "VDREL_BODY" in
        let l_end = fresh_label ctx "VDREL_END" in
        emit_label ctx l_cond;
        let more = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = ult %s, %s" more i len);
        emit_terminator ctx
          (Printf.sprintf "br %s -> %s, %s" more l_body l_end);
        emit_label ctx l_body;
        let off = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = mul %s, %d" off i stride);
        let slot = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = ptr_add %s, %s" slot buf off);
        Hashtbl.replace ctx.addr_canon slot
          (vec_canon ctx buf ^ "+dyn");
        release_dup_at ctx slot elem;
        emit ctx (Printf.sprintf "^%s" slot);
        emit ctx (Printf.sprintf "%s = add %s, 1" i i);
        emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
        emit_label ctx l_end
      end;
      vec_release_current_root ctx addr buf ~except:None
  | Struct_ty name ->
      if List.mem name ctx.reldup_expanding then begin
        if not (Hashtbl.mem ctx.reldup_helpers name) then begin
          Hashtbl.add ctx.reldup_helpers name ty;
          ctx.reldup_helper_order <-
            ctx.reldup_helper_order @ [ name ]
        end;
        emit ctx
          (Printf.sprintf "call @%s(%s)"
             (release_helper_name "__sla_reldup_" name) addr)
      end else begin
        ctx.reldup_expanding <- name :: ctx.reldup_expanding;
        let sl = struct_layout ctx Sla_error.dummy_span name in
        List.iter
          (fun (_, fty, off) ->
             release_dup_at ctx (addr_of ctx addr off) fty)
          sl.sl_fields;
        ctx.reldup_expanding <-
          (match ctx.reldup_expanding with
           | _ :: rest -> rest
           | [] -> [])
      end
  | Array_ty (elem, n) ->
      List.iter
        (fun i ->
           release_dup_at ctx
             (addr_of ctx addr
                (i * array_elem_stride ctx Sla_error.dummy_span elem))
             elem)
        (List.init n Fun.id)
  | _ -> ()

(* Release a Box/RefCell binding whose register is the block
   base itself (payload at [base+0]). *)
and release_box_base ctx base elem =
  release_at ctx base elem;
  emit ctx (Printf.sprintf "!%s" base)

and release_owned_locals ctx env ~except =
  let seen = ref [] in
  (* One release per register per call: shadowed or aliased
     entries for the same register must not double-release. *)
  let released_regs = Hashtbl.create 8 in
  List.iter
    (fun (name, (reg, ty, _pinned)) ->
       if List.mem name !seen then ()
       else begin
         seen := name :: !seen;
         if List.mem name except then ()
         else if reg = "" then ()
         else if Hashtbl.mem ctx.place_moved name then ()
         else if Hashtbl.mem ctx.ref_slots reg then ()
         else if Hashtbl.mem ctx.ref_params name then ()
         else if Hashtbl.mem ctx.fn_params name then ()
         else
           match ty with
           | Box_ty elem | Refcell_ty elem ->
               release_box_base ctx reg elem
           | Struct_ty _ | Array_ty _ | Vec_ty _ ->
               release_at ctx reg ty
           | Raw_ptr ->
               (* unit 21 S3b L2b: a raw-ptr binding that owns
                  a [RAW_ALLOC] block releases it here; view
                  bindings never enter [raw_ptr_owned]. *)
               if Hashtbl.mem ctx.raw_ptr_owned name
                  && not (Hashtbl.mem released_regs reg)
               then begin
                 Hashtbl.replace released_regs reg ();
                 emit ctx (Printf.sprintf "!%s" reg)
               end
           | _ -> ()
       end)
    env

(* Loop-exit release (unit 21 S4b-3): loop bodies lower
   through [lower_stmts] directly, so the block-exit release
   in [lower_block_into] never runs for body locals; without
   this, an owned local declared in a loop body (a Vec
   buffer, a Box block) leaked once per iteration.  Release
   exactly the bindings added since the innermost loop's
   entry environment: the iteration fallthrough, [break]
   and [continue] edges all call this before their jump.
   Locals of nested blocks inside the body are not in the
   added set on the fallthrough path (their own block exit
   released them), but a [break]/[continue] inside such a
   block sees them in its environment and releases them
   here, where the block exit is unreachable. *)
and release_loop_locals ctx env =
  match ctx.loop_frames with
  | (_, _, pre_env) :: _ ->
      let rec added e =
        if e == pre_env then []
        else match e with x :: r -> x :: added r | [] -> []
      in
      release_owned_locals ctx (added env) ~except:[]
  | [] -> ()

(* Whether [value], lowered to [opnd], carries a fresh
   [RAW_ALLOC] block (unit 21 S3b L2b).  A plain place read
   ([Ident]/[Field]/[Index]) is an alias copy: ownership
   stays with the source binding, so it never counts here. *)
and raw_ptr_alloc_derived ctx (value : expr) opnd =
  match value.edesc with
  | Ident _ | Field _ | Index _ -> false
  | _ -> (
      match opnd with
      | Reg r -> Hashtbl.mem ctx.raw_ptr_alloc_regs r
      | Imm _ -> false)

and expr_root_name (e : expr) : string list =
  match e.edesc with
  | Ident n -> [ n ]
  | Borrow inner | Deref inner | Try inner -> expr_root_name inner
  | Field (b, _) -> expr_root_name b
  | _ -> []

(* Function-exit release (unit 21 S3a L5): the function body
   is lowered with [lower_stmts] directly, so the block-exit
   release in [lower_block_into] never runs for top-level
   locals; every [return] edge must release them itself.
   A return value that carries ownership out (a Box/RefCell
   base, an aggregate/Vec/array copied into the out-home,
   a raw pointer into a local) exempts its root place; a
   scalar return is a copy, so every owned local dies. *)
and release_for_return ctx env (e_opt : expr option) =
  let except =
    match (ctx.cur_ret, e_opt) with
    | ( ( Box_ty _ | Refcell_ty _ | Struct_ty _ | Enum_ty _
        | Vec_ty _ | Array_ty _ | Raw_ptr ),
        Some e ) ->
        expr_root_name e
    | _ -> []
  in
  release_owned_locals ctx env ~except

(* Assignment-overwrite release (unit 21 S3a L5): storing a
   new owned value over a live Box/RefCell binding (or over
   the owned fields of a struct/array binding) abandons the
   old block unless it is released first.  A binding whose
   place (or a field place under it) was already moved, a
   parameter binding (untracked ptr / shallow home copy),
   and a [&] slot are exempt: their old block is not this
   frame's to free. *)
and place_or_field_moved ctx name =
  Hashtbl.fold
    (fun place _ acc ->
       acc || place = name
       || (String.length place > String.length name
           && String.sub place 0 (String.length name + 1) = name ^ "."))
    ctx.place_moved false

and release_overwritten ctx name old_reg ty =
  if old_reg = "" then ()
  else if place_or_field_moved ctx name then ()
  else if Hashtbl.mem ctx.ref_slots old_reg then ()
  else if Hashtbl.mem ctx.fn_params name then ()
  else if Hashtbl.mem ctx.ref_params name then ()
  else
    match ty with
    | Box_ty elem | Refcell_ty elem ->
        release_box_base ctx old_reg elem
    | Struct_ty _ | Array_ty _ | Vec_ty _ ->
        release_at ctx old_reg ty
    | _ -> ()

(* [e?] try propagation: on the error edge, write the
   error/None form of the enclosing function's return type
   to the out-home and return; on the ok edge, yield the
   payload.  No scoped cleanup is emitted on the error
   edge, matching this subset's plain [return] (Box locals
   are not explicitly released at function exit here). *)
and lower_try ctx env (e : expr) (inner : expr) : operand * ty =
  let (home, ity) = aggregate_home ctx env inner in
  let out_home () =
    match ctx.cur_out with
    | Some o -> o
    | None ->
        err e.espan
          "try (?) used in a function whose return type is \
           not an aggregate in sla unit 21 (the error edge \
           returns from the enclosing function)"
  in
  let emit_return () =
    release_owned_locals ctx env ~except:[];
    emit_terminator ctx "return"
  in
  match ity with
  | Enum_ty tname when opt_payload_ty ctx tname <> None ->
      let payload = Option.get (opt_payload_ty ctx tname) in
      let el = enum_layout ctx e.espan tname in
      let (_, some_disc, some_fields, _) =
        List.find (fun (n, _, _, _) -> n = "Some") el.el_variants
      in
      let payload_off =
        match some_fields with [ (_, _, off) ] -> off | _ -> 8
      in
      (match ctx.cur_ret with
       | Enum_ty rname when opt_payload_ty ctx rname = Some payload ->
           ()
       | ret ->
           err e.espan
             (Printf.sprintf
                "try (?) on %s in a function returning %s in \
                 sla unit 21 (the None edge must return an \
                 Option of the same payload)"
                (ty_name ity) (ty_name ret)));
      let tag = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
      let c = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, %Ld" c tag some_disc);
      let l_ok = fresh_label ctx "TRY_OK" in
      let l_err = fresh_label ctx "TRY_ERR" in
      emit_terminator ctx (Printf.sprintf "br %s -> %s, %s" c l_ok l_err);
      emit_label ctx l_err;
      let out = out_home () in
      let rel = enum_layout ctx e.espan (match ctx.cur_ret with Enum_ty n -> n | _ -> tname) in
      let (_, none_disc, _, _) =
        List.find (fun (n, _, _, _) -> n = "None") rel.el_variants
      in
      emit ctx (Printf.sprintf "store %s+0, %Ld as i64" out none_disc);
      emit_return ();
      emit_label ctx l_ok;
      load_payload_at ctx e.espan home payload_off payload
  | Enum_ty tname when res_payloads_ty ctx tname <> None ->
      let (_ok_ty, err_ty) = Option.get (res_payloads_ty ctx tname) in
      let el = enum_layout ctx e.espan tname in
      let (_, ok_disc, ok_fields, _) =
        List.find (fun (n, _, _, _) -> n = "Ok") el.el_variants
      in
      let (_, _, err_fields, _) =
        List.find (fun (n, _, _, _) -> n = "Err") el.el_variants
      in
      let ok_off = match ok_fields with [ (_, _, off) ] -> off | _ -> 8 in
      let err_off =
        match err_fields with [ (_, _, off) ] -> off | _ -> 8
      in
      let rname =
        match ctx.cur_ret with
        | Enum_ty rname
          when (match res_payloads_ty ctx rname with
                | Some (_, e2) -> e2 = err_ty
                | None -> false) ->
            rname
        | ret ->
            err e.espan
              (Printf.sprintf
                 "try (?) on %s in a function returning %s in \
                  sla unit 21 (the Err edge must return a \
                  Result with the same error type)"
                 (ty_name ity) (ty_name ret))
      in
      let tag = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
      let c = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, %Ld" c tag ok_disc);
      let l_ok = fresh_label ctx "TRY_OK" in
      let l_err = fresh_label ctx "TRY_ERR" in
      emit_terminator ctx (Printf.sprintf "br %s -> %s, %s" c l_ok l_err);
      emit_label ctx l_err;
      let env' =
        bind_payload_field ctx env e.espan home err_ty err_off
          "__sla_try_err"
      in
      let err_expr =
        { edesc =
            Enum_lit
              ( rname, "Err",
                [ ( "0",
                    { edesc = Ident "__sla_try_err"; espan = e.espan } )
                ] );
          espan = e.espan }
      in
      let (src, _sty) = aggregate_home ctx env' err_expr in
      copy_aggregate ctx e.espan (out_home ()) src (Enum_ty rname);
      emit_return ();
      emit_label ctx l_ok;
      load_payload_at ctx e.espan home ok_off _ok_ty
  | Struct_ty sname ->
      let sl = struct_layout ctx e.espan sname in
      (match
         ( List.find_opt (fun (n, _, _) -> n = "is_err") sl.sl_fields,
           List.find_opt (fun (n, _, _) -> n = "value") sl.sl_fields )
       with
       | Some (_, Prim Sa_types.I1, is_err_off), Some (_, vty, value_off) ->
           if ctx.cur_ret <> ity then
             err e.espan
               (Printf.sprintf
                  "try (?) on %s in a function returning %s in \
                   sla unit 21 (the error edge returns the \
                   try-result itself)"
                  (ty_name ity) (ty_name ctx.cur_ret));
           let is_err = fresh_reg ctx in
           emit ctx
             (Printf.sprintf "%s = load %s+%d as i1" is_err home
                is_err_off);
           let l_ok = fresh_label ctx "TRY_OK" in
           let l_err = fresh_label ctx "TRY_ERR" in
           emit_terminator ctx
             (Printf.sprintf "br %s -> %s, %s" is_err l_err l_ok);
           emit_label ctx l_err;
           copy_aggregate ctx e.espan (out_home ()) home ity;
           emit_return ();
           emit_label ctx l_ok;
           load_payload_at ctx e.espan home value_off vty
       | _ ->
           err e.espan
             (Printf.sprintf
                "try (?) on struct '%s' in sla unit 21 (a \
                 custom try-result needs is_err: bool and \
                 value fields)"
                sname))
  | _ ->
      err e.espan
        (Printf.sprintf
           "try (?) requires an Option, Result, or custom \
            try-result operand in sla unit 21, got %s"
           (ty_name ity))

and lower_expr ctx env ~expected (e : expr) : operand * ty =
  match e.edesc with
  | Int_lit (lexeme, suf) ->
      let ty = int_lit_prim expected lexeme suf ~neg:false in
      check_lowerable_ty e.espan ty;
      if not (is_integer_ty ty) then
        err e.espan
          "integer literal used where a non-integer was expected \
           (write a float literal or an explicit cast)";
      (int_operand e.espan lexeme suf ty ~neg:false, Prim ty)
  | Float_lit f ->
      (match expected with
       | Some (Prim Sa_types.F32) ->
           err e.espan
             "f32 is not in the sla unit 9 subset (floats are f64)"
       | Some (Prim t) when not (is_float_ty t) ->
           err e.espan
             (Printf.sprintf
                "float literal used where %s was expected (write an \
                 explicit cast)"
                (prim_name t))
       | _ -> ());
      (Imm (float_text f), Prim Sa_types.F64)
  | String_lit s -> (Imm (string_const ctx s), Prim Sa_types.Ptr)
  | Bool_lit b -> (Imm (if b then "1" else "0"), Prim Sa_types.I1)
  | Ident name ->
      check_view_read ctx e.espan name;
      (match List.assoc_opt name env with
       | Some (reg, ty, _pinned) ->
           (match Hashtbl.find_opt ctx.ref_slots reg with
            | Some (Prim t) when t <> Sa_types.Ptr ->
                (* unit 21 slice S2: a scalar [&] parameter reads
                   through the caller's slot pointer. *)
                let r = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = load %s+0 as %s" r reg
                     (prim_name t));
                (Reg r, ty)
            | Some Raw_ptr ->
                let r = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = load %s+0 as ptr" r reg);
                (Reg r, ty)
            | Some (Box_ty _) | Some (Refcell_ty _) ->
                (* A [&Box]/[&RefCell] binding reads its alloc
                   base through the caller's slot. *)
                let r = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = load %s+0 as ptr" r reg);
                (Reg r, ty)
            | Some (Prim Sa_types.Ptr) | Some (Slice_ty _) ->
                (* A string/slice [&] parameter reads its (ptr,
                   len) pair through the caller's pair slot. *)
                let p = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p reg);
                let l = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = load %s+8 as u64" l reg);
                Hashtbl.replace ctx.str_lens p l;
                Hashtbl.replace ctx.str_durable p true;
                (Reg p, ty)
            | _ ->
           (match Hashtbl.find_opt ctx.pair_writeback reg with
            | Some (p, l) when ty = Prim Sa_types.Ptr || is_slice_ty ty ->
                (* A pref call wrote a fresh pair back into this
                   binding's slot; the env register still names
                   the stale pair text. *)
                check_not_moved ctx e.espan name reg;
                Hashtbl.replace ctx.str_lens p l;
                (Reg p, ty)
            | _ ->
           (match ty with
            | Closure_ty _ ->
                err e.espan
                  (Printf.sprintf
                     "closure '%s' used as a value; closures in \
                      sla unit 12 may only be called or bound \
                      with a plain let alias (they cannot be \
                      passed, returned, or stored)"
                     name)
            | Prim Sa_types.Ptr ->
                check_not_moved ctx e.espan name reg;
                (Imm reg, ty)
            | Struct_ty _ | Enum_ty _ ->
                (* unit 20: a whole-binding aggregate read after
                   a deep literal fill moved the binding (or a
                   field of it) is a use after move. *)
                check_place_read ctx e.espan name;
                (Reg reg, ty)
            | _ ->
                (* A scalar or raw-pointer binding moved by a
                   consuming [^] argument (unit 21 S2) is likewise
                   dead until reassigned. *)
                check_place_read ctx e.espan name;
                (Reg reg, ty))))
       | None ->
           (match Hashtbl.find_opt ctx.const_values name with
            | Some cv -> const_operand ctx e.espan name cv
            | None ->
                err e.espan
                  (Printf.sprintf "undefined variable '%s'" name)))
  | Array_lit elems -> lower_array_lit ctx env ~expected e elems
  | Array_repeat (v, n) -> lower_array_repeat ctx env ~expected e v n
  | Index (target, idx) -> lower_index_read ctx env e target idx
  | Call (name, args) -> lower_call ctx env ~expected e name args
  | Binary (op, a, b) -> lower_binary ctx env ~expected e op a b
  | Unary (Neg, inner) ->
      (match inner.edesc with
       | Int_lit (lexeme, suf) ->
           (* A float expectation (from an enclosing cast) does
              not retype the literal: [-5 as f64] negates as an
              integer, then the cast converts. *)
           let expected =
             match expected with
             | Some (Prim t) when is_float_ty t -> None
             | other -> other
           in
           let ty = int_lit_prim expected lexeme suf ~neg:true in
           if not (is_signed_ty ty) then
             err e.espan "unary '-' on an unsigned literal";
           (int_operand e.espan lexeme suf ty ~neg:true, Prim ty)
       | Float_lit f -> (Imm (float_text (-.f)), Prim Sa_types.F64)
       | _ ->
           let (opnd, ty) = lower_expr ctx env ~expected inner in
           (match ty with
            | Prim t when is_integer_ty t ->
                let r = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = neg %s" r (operand_text opnd));
                (wrap ctx e.espan (Reg r) t, Prim t)
            | Prim t when is_float_ty t ->
                let r = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = fneg %s" r (operand_text opnd));
                (Reg r, Prim t)
            | _ ->
                err e.espan
                  "unary '-' requires an integer or float operand"))
  | Unary (Not, inner) ->
      let (opnd, ty) = lower_expr ctx env ~expected:None inner in
      (match ty with
       | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
       | _ -> err e.espan "unary '!' requires a bool or integer operand");
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, 0" r (operand_text opnd));
      (Reg r, Prim Sa_types.I1)
  | Unary (Bit_not, inner) ->
      let (opnd, ty) = lower_expr ctx env ~expected inner in
      let ty =
        match ty with
        | Prim t when is_integer_ty t -> t
        | _ -> err e.espan "bitwise not requires an integer operand"
      in
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = not %s" r (operand_text opnd));
      (wrap ctx e.espan (Reg r) ty, Prim ty)
  | If_expr (cond, then_b, else_b) ->
      lower_if ctx env ~expected e cond then_b else_b
  | Struct_lit (name, fields, update) ->
      lower_struct_lit ctx env e name fields update
  | Enum_lit (ename, vname, fields) ->
      lower_enum_lit ctx env e ename vname fields
  | Field (base, fname) -> lower_field_read ctx env e base fname
  | Method_call (recv, mname, args) ->
      lower_method_call ctx env e recv mname args
  | Assoc_call (tname, mname, args) ->
      lower_assoc_call ctx env ~expected e tname mname args
  | Match_expr (scrut, arms) -> lower_match ctx env ~expected e scrut arms
  | Switch_expr (scrut, cases) -> lower_switch ctx env e scrut cases
  | Closure _ ->
      err e.espan
        "a closure literal in sla unit 12 may only appear as \
         a let binding or be called directly; closures cannot \
         be passed, returned, or stored"
  | Apply (callee, args) ->
      (match callee.edesc with
       | Closure (params, body) ->
           lower_closure_call ctx env e params body env args
       | _ ->
           err e.espan
             "only a closure literal can be called directly \
              in sla unit 12")
  | Borrow { edesc = Closure _; _ } ->
      err e.espan
        "a move closure (^|x| ...) in sla unit 12 may only \
         appear as a let binding or be called directly"
  | Borrow inner ->
      (* The referee move expression (unit 21 S3a L5): call
         arguments against [^] parameters are intercepted in
         [lower_arg]; every other position moves the place
         exactly once and yields the value. *)
      lower_borrow_move ctx env e inner
  | Deref inner -> lower_deref ctx env ~expected e inner
  | Try inner -> lower_try ctx env e inner
  | Ref place ->
      (* A [&place] value (unit 21 S3a L5): call arguments
         against [&] parameters are intercepted in
         [lower_arg]; as a value it is the place's slot/home
         pointer at type [&pointee]. *)
      let (addr, pointee) = ref_value_addr ctx env place in
      (Reg addr, Ref_ty pointee)
  | Generic_call _ | Generic_struct_lit _ | Some_ctor _ | None_ctor
  | Ok_ctor _ | Err_ctor _ ->
      err e.espan "internal: generic construct was not monomorphized"
  | Cast (inner, ty) ->
      (match ty with
       | Raw_ptr ->
           let (opnd, ity) = lower_expr ctx env ~expected:None inner in
           (match ity with
            | Raw_ptr -> (opnd, Raw_ptr)
            | Prim pf when is_integer_ty pf ->
                let r = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = %s as ptr" r
                     (operand_text opnd));
                (Reg r, Raw_ptr)
            | Prim Sa_types.Ptr ->
                let (text, _l) = string_operand ctx env inner in
                let opnd =
                  if String.length text > 0 && text.[0] = '&' then
                    Imm text
                  else Reg text
                in
                (opnd, Raw_ptr)
            | _ ->
                err e.espan
                  (Printf.sprintf
                     "cannot cast %s to ptr in sla unit 20 \
                      (integer or string to raw ptr casts)"
                     (ty_name ity)))
       | Prim pt ->
           check_lowerable_ty e.espan pt;
           (* A float-typed operand lowers without the target as
              its expectation, so [1.5 as i32] reaches the
              conversion instead of tripping the literal
              expectation check. *)
           let inner_expected =
             match static_ty ctx env inner with
             | Some (Prim t) when is_float_ty t -> None
             | _ when is_float_ty pt -> None
             | _ -> Some ty
           in
           let (opnd, ity) =
             lower_expr ctx env ~expected:inner_expected inner
           in
           (match ity with
            | Raw_ptr when is_integer_ty pt ->
                (* A [&SLA_STR_n] const operand (STR_PTR on a
                   literal) must materialise through a borrow
                   temp before the cast (unit 21 S4a): the
                   flattener parses [&<src>] as a borrow whose
                   source must be a bare register/@const name,
                   so [&SLA_STR_1 as u64] traps
                   ForbiddenSyntax. *)
                let src =
                  match opnd with
                  | Imm s
                    when String.length s > 0 && s.[0] = '&' ->
                      let t = fresh_reg ctx in
                      emit ctx (Printf.sprintf "%s = %s" t s);
                      t
                  | _ -> operand_text opnd
                in
                let r = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = %s as %s" r src
                     (prim_name pt));
                (Reg r, Prim pt)
            | Prim pf when is_integer_ty pf && is_integer_ty pt ->
                (convert ctx e.espan opnd pf pt, Prim pt)
            | Prim pf when is_integer_ty pf && is_float_ty pt ->
                (convert ctx e.espan opnd pf pt, Prim pt)
            | Prim pf when is_float_ty pf && is_integer_ty pt ->
                (convert ctx e.espan opnd pf pt, Prim pt)
            | Prim pf when pf = Sa_types.I1 && is_integer_ty pt ->
                (wrap ctx e.espan opnd pt, Prim pt)
            | Prim pf when is_integer_ty pf && pt = Sa_types.I1 ->
                let r = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = ne %s, 0" r (operand_text opnd));
                (Reg r, Prim Sa_types.I1)
            | Prim pf when pf = pt -> (opnd, Prim pt)
            | _ ->
                err e.espan
                  (Printf.sprintf
                     "cannot cast %s to %s in sla unit 9 (numeric \
                      casts between integer/bool/float types)"
                     (ty_name ity) (ty_name ty)))
       | _ ->
           err e.espan
             (Printf.sprintf
                "casts to %s are not in the sla unit 9 subset \
                 (numeric casts between integer/bool/float types)"
                (ty_name ty)))

(* Resolve a string-typed expression to (ptr operand text, length
   operand text).  Literal and let-bound literal strings have a
   compile-time length (immediate text); a string-valued [if]
   expression lowers to a ptr/len slot pair chosen at run time.
   Anything else is a loud error. *)
and string_operand ctx env (e : expr) : string * string =
  match e.edesc with
  | String_lit s ->
      let t = string_const ctx s in
      (t, string_of_int (String.length s))
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (reg, ty, _pinned) ->
           if ty <> Prim Sa_types.Ptr && ty <> Raw_ptr then
             err e.espan
               (Printf.sprintf
                  "expected a string, but '%s' has type %s" name
                  (ty_name ty));
           check_not_moved ctx e.espan name reg;
           (match Hashtbl.find_opt ctx.pair_writeback reg with
            | Some (p, l) -> (p, l)
            | None ->
           (match Hashtbl.find_opt ctx.ref_slots reg with
            | Some (Prim Sa_types.Ptr) ->
                (* unit 21 slice S2: a string [&] parameter reads
                   its pair through the caller's pair slot; the
                   bytes are the caller's and outlive this frame. *)
                let p = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p reg);
                let l = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = load %s+8 as u64" l reg);
                Hashtbl.replace ctx.str_lens p l;
                Hashtbl.replace ctx.str_durable p true;
                (p, l)
            | _ ->
           (match Hashtbl.find_opt ctx.str_lens reg with
            | Some len_text -> (reg, len_text)
            | None when ty = Raw_ptr ->
                (* A raw ptr read as a C string: known length
                   wins, otherwise a NUL scan (unit 20). *)
                let (base, mat) = ptr_reg_of ctx (Reg reg) in
                let l = cstr_len_reg ctx base in
                if mat then emit ctx (Printf.sprintf "!%s" base);
                (reg, l)
            | None ->
                err e.espan
                  (Printf.sprintf
                     "string variable '%s' has no known literal \
                      length in sla unit 7"
                     name))))
       | None ->
           (match Hashtbl.find_opt ctx.const_values name with
            | Some { cv_val = `Str s; _ } ->
                (string_const ctx s, string_of_int (String.length s))
            | _ ->
                err e.espan
                  (Printf.sprintf "undefined variable '%s'" name)))
  | If_expr _ | Match_expr _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:(Some (Prim Sa_types.Ptr)) e in
      if ty <> Prim Sa_types.Ptr then
        err e.espan "expected a string-valued if/match expression";
      let text = operand_text opnd in
      (match Hashtbl.find_opt ctx.str_lens text with
       | Some len_text -> (text, len_text)
       | None ->
           err e.espan
             "string-valued if/match expression lost its length slot")
  | Field _ ->
      (match static_ty ctx env e with
       | Some (Prim Sa_types.Ptr) ->
           let (opnd, _ty) = lower_expr ctx env ~expected:None e in
           let text = operand_text opnd in
           (match Hashtbl.find_opt ctx.str_lens text with
            | Some len_text -> (text, len_text)
            | None -> err e.espan "string field lost its length")
       | Some Raw_ptr ->
           let (opnd, _ty) = lower_expr ctx env ~expected:None e in
           let text = operand_text opnd in
           (match Hashtbl.find_opt ctx.str_lens text with
            | Some len_text -> (text, len_text)
            | None ->
                let (base, mat) = ptr_reg_of ctx opnd in
                let l = cstr_len_reg ctx base in
                if mat then emit ctx (Printf.sprintf "!%s" base);
                (text, l))
       | _ ->
           err e.espan
             "expected a string field (a struct field of type \
              ptr/string) in sla unit 7")
  | Index _ ->
      (* unit 17: a string array element read registers its
         length in [str_lens] (see [lower_index_read]). *)
      (match static_ty ctx env e with
       | Some (Prim Sa_types.Ptr) ->
           let (opnd, _ty) = lower_expr ctx env ~expected:None e in
           let text = operand_text opnd in
           (match Hashtbl.find_opt ctx.str_lens text with
            | Some len_text -> (text, len_text)
            | None -> err e.espan "string array element lost its length")
       | _ ->
           err e.espan
             "expected a string array element in sla unit 17")
  | Call _ | Apply _ | Method_call _ | Assoc_call _ | Binary (Add, _, _) ->
      (* Computed strings ([format(...)], templates desugared to
         [format], [+]-concatenation) and string-returning calls
         lower to a ptr register whose length is registered in
         [str_lens]. *)
      (match static_ty ctx env e with
       | Some (Prim Sa_types.Ptr) ->
           let (opnd, ty) =
             lower_expr ctx env ~expected:(Some (Prim Sa_types.Ptr)) e
           in
           if ty <> Prim Sa_types.Ptr then
             err e.espan "expected a string value";
           let text = operand_text opnd in
           (match Hashtbl.find_opt ctx.str_lens text with
            | Some len_text -> (text, len_text)
            | None -> err e.espan "computed string lost its length")
       | Some Raw_ptr ->
           let (opnd, ty) =
             lower_expr ctx env ~expected:(Some Raw_ptr) e
           in
           if ty <> Raw_ptr then
             err e.espan "expected a string value";
           let text = operand_text opnd in
           (match Hashtbl.find_opt ctx.str_lens text with
            | Some len_text -> (text, len_text)
            | None ->
                let (base, mat) = ptr_reg_of ctx opnd in
                let l = cstr_len_reg ctx base in
                if mat then emit ctx (Printf.sprintf "!%s" base);
                (text, l))
       | Some _ ->
           err e.espan
             "expected a string literal, string variable, string \
              field or computed string in sla unit 7"
       | None ->
           (* Surface the lowering's own error (undefined
              function, non-string arithmetic, ...). *)
           let (_opnd, _ty) = lower_expr ctx env ~expected:None e in
           err e.espan
             "expected a string literal, string variable, string \
              field or computed string in sla unit 7")
  | _ ->
      (match static_ty ctx env e with
       | Some Raw_ptr ->
           let (opnd, _ty) = lower_expr ctx env ~expected:None e in
           let text = operand_text opnd in
           (match Hashtbl.find_opt ctx.str_lens text with
            | Some len_text -> (text, len_text)
            | None ->
                let (base, mat) = ptr_reg_of ctx opnd in
                let l = cstr_len_reg ctx base in
                if mat then emit ctx (Printf.sprintf "!%s" base);
                (text, l))
       | _ ->
           err e.espan
             "expected a string literal, string variable, string \
              field or computed string in sla unit 7")

(* ---- fixed arrays (unit 5) ----

   An array value is a [stack_alloc] home pointer plus a
   compile-time (element type, length).  Elements live at
   [home + i * stride] with the element's own width as stride
   (the referee's [i32; 5] stride defect, POTENTIAL_ISSUES #1,
   is referee-side; this frontend stores and loads at the
   element width, so [i32; N] behaves as the referee corpus
   asserts).  Array parameters are SA [ptr] parameters pointing
   at the caller's home: referee semantics make them
   caller-visible mutable references (demo 127_arr_swap).
   Whole-array [let]/assignment copies element-wise into a
   fresh (or the existing) home: value semantics for locals.
   Index reads are bounds-checked with [ult]: an out-of-bounds
   read yields 0 (demo 137_oob_zero); an out-of-bounds write
   panics with code 87 (the referee index-assign path's code).
   Array [==]/[!=] is home-pointer identity (demo
   167_arr_identity). *)

and array_elem_stride ctx span elem =
  match elem with
  | Prim t -> elem_stride t
  | Struct_ty name -> align_up (struct_layout ctx span name).sl_size 8
  | Enum_ty name -> align_up (enum_layout ctx span name).el_size 8
  | Slice_ty _ -> 16 (* unit 21 slice S2: ptr+len pair slot *)
  | _ ->
      check_array_elem_ty span elem;
      err span "internal: array stride of a rejected element type"

and array_home ctx span elem n =
  let home = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = stack_alloc %d" home
       (max 1 (n * array_elem_stride ctx span elem)));
  home

and store_elem ctx span home elem i (opnd : operand) =
  match elem with
  | Prim Sa_types.Ptr ->
      (* String element: store the ptr+len pair; a frame-local
         buffer is copied to the heap first, like a string
         field store, so an escaping array cannot dangle. *)
      let text = operand_text opnd in
      let len_text =
        match Hashtbl.find_opt ctx.str_lens text with
        | Some l -> l
        | None ->
            err span "string array element value lost its length"
      in
      let text =
        if Hashtbl.find_opt ctx.str_durable text = Some true then text
        else begin
          let hb = fresh_reg ctx in
          emit ctx (Printf.sprintf "%s = alloc %s" hb len_text);
          copy_string_into ctx hb (text, len_text);
          Hashtbl.replace ctx.str_durable hb true;
          hb
        end
      in
      emit ctx
        (Printf.sprintf "store %s+%d, %s as ptr" home
           (i * elem_stride Sa_types.Ptr) text);
      emit ctx
        (Printf.sprintf "store %s+%d, %s as u64" home
           (i * elem_stride Sa_types.Ptr + 8) len_text)
  | Prim t ->
      let v = wrap ctx span opnd t in
      emit ctx
        (Printf.sprintf "store %s+%d, %s as %s" home (i * elem_stride t)
           (operand_text v) (prim_name t))
  | Slice_ty inner ->
      (* Slice element: store the ptr+len pair; frame-local
         viewed bytes are heap-copied first, like a string
         element store. *)
      let text = operand_text opnd in
      let len_text =
        match Hashtbl.find_opt ctx.str_lens text with
        | Some l -> l
        | None -> err span "slice array element value lost its length"
      in
      let text = slice_heap_copy ctx span text len_text inner in
      emit ctx
        (Printf.sprintf "store %s+%d, %s as ptr" home (i * 16) text);
      emit ctx
        (Printf.sprintf "store %s+%d, %s as u64" home (i * 16 + 8)
           len_text)
  | _ -> err span "internal: store_elem on an aggregate element"

and load_elem ctx home elem i =
  let t =
    match elem with
    | Prim t -> t
    | _ -> err Sla_error.dummy_span "internal: load_elem on an aggregate element"
  in
  let r = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = load %s+%d as %s" r home (i * elem_stride t)
       (prim_name t));
  (match t with
   | Sa_types.Ptr ->
       let l = fresh_reg ctx in
       emit ctx
         (Printf.sprintf "%s = load %s+%d as u64" l home
            (i * elem_stride t + 8));
       Hashtbl.replace ctx.str_lens r l;
       (* Stored string elements are durable by construction
          (consts, or heap-copied at store time). *)
       Hashtbl.replace ctx.str_durable r true
   | _ -> ());
  r

(* Copy [n] elements from [src] home to [dst] home. *)
and array_copy ctx span dst src elem n =
  match elem with
  | Prim _ ->
      for i = 0 to n - 1 do
        let r = load_elem ctx src elem i in
        store_elem ctx span dst elem i (Reg r)
      done
  | Slice_ty _ ->
      (* Pair slots copy verbatim; stored views are durable by
         construction (heap-copied at store time). *)
      for i = 0 to n - 1 do
        let p = fresh_reg ctx in
        emit ctx
          (Printf.sprintf "%s = load %s+%d as ptr" p src (i * 16));
        emit ctx
          (Printf.sprintf "store %s+%d, %s as ptr" dst (i * 16) p);
        let l = fresh_reg ctx in
        emit ctx
          (Printf.sprintf "%s = load %s+%d as u64" l src (i * 16 + 8));
        emit ctx
          (Printf.sprintf "store %s+%d, %s as u64" dst (i * 16 + 8) l)
      done
  | Struct_ty _ | Enum_ty _ ->
      let stride = array_elem_stride ctx span elem in
      for i = 0 to n - 1 do
        let off = i * stride in
        let d = addr_of ctx dst off in
        let s = addr_of ctx src off in
        copy_aggregate ctx span d s elem;
        if off <> 0 then begin
          emit ctx (Printf.sprintf "!%s" s);
          emit ctx (Printf.sprintf "!%s" d)
        end
      done
  | _ -> check_array_elem_ty span elem

(* Element type for an array literal: the expected array type
   wins; otherwise infer from the elements (integer literals
   infer [int]/i64, matching the referee's [[3, 1, 4, 1, 5] :
   [int; 5]] inference). *)
and array_lit_elem ctx env ~expected (e : expr) elems =
  match expected with
  | Some (Array_ty (elem, m)) ->
      if m <> List.length elems then
        err e.espan
          (Printf.sprintf
             "array literal has %d element(s) but the expected type is %s"
             (List.length elems) (ty_name (Array_ty (elem, m))));
      check_array_elem_ty e.espan elem;
      elem
  | _ ->
      (match elems with
       | [] ->
           err e.espan
             "cannot infer the element type of an empty array literal \
              in sla unit 7 (annotate it, e.g. let a: [int; 0] = [];)"
       | first :: _ ->
           (match static_ty ctx env first with
            | Some (Prim t) ->
                check_array_elem e.espan t;
                Prim t
            | Some Raw_ptr ->
                (* unit 20: raw-ptr elements infer the string
                   ([ptr]) pair-slot array form. *)
                Prim Sa_types.Ptr
            | Some ((Struct_ty _ | Enum_ty _) as elem) -> elem
            | Some (Slice_ty _ as elem) ->
                check_slice_elem ctx e.espan
                  (match elem with Slice_ty i -> i | _ -> elem);
                elem
            | Some (Array_ty _) ->
                err e.espan
                  "nested arrays are not in the sla unit 7 subset"
            | Some ty ->
                err e.espan
                  (Printf.sprintf
                     "arrays of '%s' are not in the sla unit 21 \
                      subset (integer/bool/float/string and \
                      declared struct/enum elements only)"
                     (ty_name ty))
            | None ->
                (match first.edesc with
                 | Int_lit _ -> Prim Sa_types.I64
                 | Array_lit _ | Array_repeat _ ->
                     err e.espan
                       "nested arrays are not in the sla unit 7 subset"
                 | _ ->
                     err e.espan
                       "cannot infer the array element type in sla \
                        unit 7 (annotate the binding)")))

and lower_array_lit ctx env ~expected (e : expr) elems : operand * ty =
  let elem = array_lit_elem ctx env ~expected e elems in
  let n = List.length elems in
  let home = array_home ctx e.espan elem n in
  List.iteri
    (fun i el ->
       match elem with
       | Prim p ->
           let (opnd, ty) =
             lower_expr ctx env ~expected:(Some (Prim p)) el
           in
           let opnd =
             match ty with
             | Prim pf when is_integer_ty pf && is_integer_ty p ->
                 convert ctx el.espan opnd pf p
             | Prim pf when pf = p -> opnd
             | Raw_ptr when p = Sa_types.Ptr ->
                 (* unit 20: a raw ptr stored into a string ([ptr])
                    array slot materialises as the ptr+len pair,
                    reading the raw ptr as a C string (known length
                    wins, otherwise a NUL scan), like [string_operand]
                    on a raw ptr. *)
                 let text = operand_text opnd in
                 (match Hashtbl.find_opt ctx.str_lens text with
                  | Some _ -> ()
                  | None ->
                      let (base, mat) = ptr_reg_of ctx opnd in
                      let l = cstr_len_reg ctx base in
                      if mat then emit ctx (Printf.sprintf "!%s" base);
                      Hashtbl.replace ctx.str_lens text l);
                 opnd
             | _ ->
                 err el.espan
                   (Printf.sprintf
                      "array element has type %s, expected %s" (ty_name ty)
                      (prim_name p))
           in
           store_elem ctx el.espan home elem i opnd
       | Struct_ty _ | Enum_ty _ ->
           let (src, sty) = aggregate_home ctx env el in
           if sty <> elem then
             err el.espan
               (Printf.sprintf
                  "array element has type %s, expected %s" (ty_name sty)
                  (ty_name elem));
           let off = i * array_elem_stride ctx el.espan elem in
           let d = addr_of ctx home off in
           copy_aggregate ctx el.espan d src elem;
           if off <> 0 then emit ctx (Printf.sprintf "!%s" d);
           consume_place_expr ctx env el
             "by the array literal element fill"
             ~record_loop_ident:true
       | Slice_ty inner ->
           let (ptr, len, eelem) = slice_pair ctx env el in
           if eelem <> inner then
             err el.espan
               (Printf.sprintf
                  "array element has type %s, expected %s"
                  (ty_name (Slice_ty eelem)) (ty_name elem));
           let ptr = slice_heap_copy ctx el.espan ptr len inner in
           emit ctx
             (Printf.sprintf "store %s+%d, %s as ptr" home (i * 16)
                ptr);
           emit ctx
             (Printf.sprintf "store %s+%d, %s as u64" home
                (i * 16 + 8) len)
       | _ -> check_array_elem_ty el.espan elem)
    elems;
  (Reg home, Array_ty (elem, n))

(* [[v; N]]: a primitive value repeats through the literal
   path; an aggregate value is materialised once and deep-copied
   into every slot, so an owned element (a struct holding a
   Vec) is never aliased between slots and a moved binding is
   consumed once, not [N] times. *)
and lower_array_repeat ctx env ~expected (e : expr) v n : operand * ty =
  match static_ty ctx env v with
  | Some ((Struct_ty _ | Enum_ty _) as elem) ->
      (match expected with
       | Some (Array_ty (eelem, m)) ->
           if eelem <> elem || m <> n then
             err e.espan
               (Printf.sprintf
                  "array repeat has type %s, expected %s"
                  (ty_name (Array_ty (elem, n)))
                  (ty_name (Array_ty (eelem, m))))
       | _ -> ());
      let (src, sty) = aggregate_home ctx env v in
      if sty <> elem then
        err v.espan
          (Printf.sprintf
             "array element has type %s, expected %s" (ty_name sty)
             (ty_name elem));
      let home = array_home ctx e.espan elem n in
      let stride = array_elem_stride ctx e.espan elem in
      for i = 0 to n - 1 do
        let off = i * stride in
        let d = addr_of ctx home off in
        copy_aggregate ctx v.espan d src elem;
        if off <> 0 then emit ctx (Printf.sprintf "!%s" d)
      done;
      consume_place_expr ctx env v "by the array repeat element fill"
        ~record_loop_ident:true;
      (Reg home, Array_ty (elem, n))
  | _ -> lower_array_lit ctx env ~expected e (List.init n (fun _ -> v))

(* Lower an array-valued expression to its home register. *)
and lower_array_value ctx env (e : expr) : string * ty * int =
  match e.edesc with
  | Ident name ->
      (match List.assoc_opt name env with
       | None ->
           (match Hashtbl.find_opt ctx.const_values name with
            | Some ({ cv_val = `Arr _; _ } as cv) ->
                let (opnd, ty) = const_operand ctx e.espan name cv in
                (match ty with
                 | Array_ty (elem, n) -> (operand_text opnd, elem, n)
                 | _ ->
                     err e.espan
                       "internal: array const did not materialise")
            | Some cv ->
                err e.espan
                  (Printf.sprintf
                     "'%s' has type %s, not an array" name
                     (ty_name cv.cv_ty))
            | None ->
                err e.espan
                  (Printf.sprintf "undefined variable '%s'" name))
       | Some (reg, ty, _pinned) ->
           (match ty with
            | Array_ty (elem, n) -> (reg, elem, n)
            | _ ->
                err e.espan
                  (Printf.sprintf
                     "'%s' has type %s, not an array" name
                     (ty_name ty))))
  | Array_lit _ | Array_repeat _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (match ty with
       | Array_ty (elem, n) -> (operand_text opnd, elem, n)
       | _ -> err e.espan "internal: array literal did not lower to an array")
  | If_expr _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (match ty with
       | Array_ty (elem, n) -> (operand_text opnd, elem, n)
       | _ ->
           err e.espan
             "this if expression does not produce an array in sla unit 7")
  | Field _ ->
      (match static_ty ctx env e with
       | Some (Array_ty (elem, n)) ->
           let (opnd, _) = lower_expr ctx env ~expected:None e in
           (operand_text opnd, elem, n)
       | _ ->
           err e.espan
             "only array variables, array fields, array literals \
              and array-valued if/match expressions can be \
              indexed or passed as arrays in sla unit 7")
  | Match_expr _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (match ty with
       | Array_ty (elem, n) -> (operand_text opnd, elem, n)
       | _ ->
           err e.espan
             "this match expression does not produce an array in \
              sla unit 7")
  | Call _ | Method_call _ | Assoc_call _ ->
      (* Array return values (unit 11): the call lowered into
         a caller out-home whose register is the array home. *)
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (match ty with
       | Array_ty (elem, n) -> (operand_text opnd, elem, n)
       | _ ->
           err e.espan
             (Printf.sprintf
                "this call produces %s, not an array" (ty_name ty)))
  | Index _ ->
      err e.espan "nested arrays are not in the sla unit 7 subset"
  | _ ->
      err e.espan
        "only array variables, array fields, array literals, \
         array-valued if/match expressions and array-returning \
         calls can be indexed or passed as arrays in sla unit 11"

(* Bounds-checked element address: emits the [ult] check and
   branches to [l_hit] (in bounds, element pointer in the
   returned register) or [l_miss].  The caller emits both
   labels' bodies. *)
and index_addr ctx env (_e : expr) home elem n idx =
  let (oix, tix) = lower_expr ctx env ~expected:(Some (Prim Sa_types.I64)) idx in
  (match tix with
   | Prim t when is_integer_ty t -> ()
   | _ -> err idx.espan "array index must be an integer");
  let ix =
    match tix with
    | Prim t -> ensure_reg ctx (convert ctx idx.espan oix t Sa_types.I64) Sa_types.I64
    | _ -> ensure_reg ctx oix Sa_types.I64
  in
  let inb = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %d" inb (operand_text ix) n);
  let l_hit = fresh_label ctx "IDX_HIT" in
  let l_miss = fresh_label ctx "IDX_MISS" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" inb l_hit l_miss);
  emit_label ctx l_hit;
  let off = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = mul %s, %d" off (operand_text ix)
       (array_elem_stride ctx idx.espan elem));
  let ptr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" ptr home off);
  (ptr, l_miss)

(* Element home of an aggregate array index (value read): a
   fresh zeroed home that the in-bounds branch copies the
   element into, so an out-of-bounds read yields the zero
   aggregate, the aggregate form of the fixed-array read-zero
   rule (137_oob_zero).  The result is a copy, like every
   aggregate value read; place writes and method receivers use
   [array_elem_ptr] instead. *)
and array_elem_home ctx env (e : expr) : string * ty =
  match e.edesc with
  | Index (target, idx) ->
      let (home, elem, n) = lower_array_value ctx env target in
      (match elem with
       | Struct_ty _ | Enum_ty _ -> ()
       | _ -> err e.espan "internal: array element home of a non-aggregate element");
      let size = aggregate_size ctx e.espan elem in
      let result = aggregate_alloc ctx size in
      let rec zero_go off =
        if off + 8 <= size then begin
          emit ctx (Printf.sprintf "store %s+%d, 0 as u64" result off);
          zero_go (off + 8)
        end else if off < size then begin
          emit ctx (Printf.sprintf "store %s+%d, 0 as u8" result off);
          zero_go (off + 1)
        end
      in
      zero_go 0;
      let (ptr, l_miss) = index_addr ctx env e home elem n idx in
      copy_aggregate ctx e.espan result ptr elem;
      let l_end = fresh_label ctx "AIDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      emit_label ctx l_end;
      (result, elem)
  | _ -> err e.espan "internal: array element home of a non-index"

(* Element address of an aggregate array index for a method
   receiver: aliases the element slot so receiver mutation
   lands in the array, bounds-checked with the Vec element
   home's panic(32) on a miss (a receiver is a write-flavoured
   use, not a read-zero value). *)
and array_elem_ptr ctx env (e : expr) : string * ty =
  match e.edesc with
  | Index (target, idx) ->
      let (home, elem, n) = lower_array_value ctx env target in
      (match elem with
       | Struct_ty _ | Enum_ty _ -> ()
       | _ -> err e.espan "internal: array element ptr of a non-aggregate element");
      let (ptr, l_miss) = index_addr ctx env e home elem n idx in
      let l_end = fresh_label ctx "AIDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      emit_terminator ctx "panic(32)";
      emit_label ctx l_end;
      (ptr, elem)
  | _ -> err e.espan "internal: array element ptr of a non-index"

and lower_index_read ctx env (e : expr) target idx : operand * ty =
  match static_ty ctx env target with
  | Some (Vec_ty elem) -> lower_vec_index_read ctx env e target idx elem
  | Some (Slice_ty elem) ->
      lower_slice_index_read ctx env e target idx elem
  | Some (Map_ty _) | Some (Set_ty _) ->
      err e.espan
        "indexing a map or set is not in the sla unit 10 \
         subset (use m.get(k).copied().unwrap_or_default() or \
         .unwrap_or(v))"
  | Some (Array_ty ((Struct_ty _ | Enum_ty _) as elem, _)) ->
      let (ptr, _elem) = array_elem_home ctx env e in
      (Reg ptr, elem)
  | Some (Array_ty (Slice_ty _ as elem, _)) ->
      (* Slice element: load the pair; an out-of-bounds read
         yields the empty slice, the pair form of the
         fixed-array read-zero rule. *)
      let (home, _selem, n) = lower_array_value ctx env target in
      let result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as ptr" result);
      let len_result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" len_result);
      let (ptr, l_miss) = index_addr ctx env e home elem n idx in
      let v = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" v ptr);
      emit ctx (Printf.sprintf "%s = %s" result v);
      let lv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv ptr);
      emit ctx (Printf.sprintf "%s = %s" len_result lv);
      let l_end = fresh_label ctx "IDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      emit_label ctx l_end;
      Hashtbl.replace ctx.str_lens result len_result;
      Hashtbl.replace ctx.str_durable result true;
      (Reg result, elem)
  | _ ->
      let (home, elem, n) = lower_array_value ctx env target in
      let elem =
        match elem with
        | Prim t -> t
        | _ ->
            err e.espan
              "internal: aggregate array read reached the scalar path"
      in
      let result = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s as %s" result (zero_text elem)
           (prim_name elem));
      (* String elements (unit 17) carry a length slot beside
         the pointer result; an out-of-bounds read yields the
         empty string (ptr 0, len 0), like the numeric 0. *)
      let len_result =
        match elem with
        | Sa_types.Ptr ->
            let lr = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = 0 as u64" lr);
            Some lr
        | _ -> None
      in
      let (ptr, l_miss) = index_addr ctx env e home (Prim elem) n idx in
      let v = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+0 as %s" v ptr (prim_name elem));
      (match len_result with
       | Some lr ->
           emit ctx (Printf.sprintf "%s = %s" result v);
           let lv = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv ptr);
           emit ctx (Printf.sprintf "%s = %s" lr lv)
       | None ->
           let cv = copy_operand ctx e.espan (Reg v) elem in
           emit ctx (Printf.sprintf "%s = %s" result (operand_text cv)));
      let l_end = fresh_label ctx "IDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      (* Out-of-bounds read yields 0 (referee demo 137_oob_zero):
         the result slot already holds 0. *)
      emit_label ctx l_end;
      (match len_result with
       | Some lr ->
           Hashtbl.replace ctx.str_lens result lr;
           Hashtbl.replace ctx.str_durable result true
       | None -> ());
      (Reg result, Prim elem)

(* ---- slices and refs (unit 21 slice S2) ----

   A [&[T]] slice value is a non-owning (ptr, len) pair view,
   carried exactly like a string pair: the env register is the
   pointer operand text and [str_lens] holds the length text,
   [str_durable] whether the viewed bytes outlive the frame.
   The view aliases the owner's slots: indexing loads at the
   element's natural width (unlike Vec's 8-byte slots), writes
   land in the owner, and binding boundaries copy only the
   pair.  Storing a view into a longer-lived home (a field, a
   Vec/array slot, a return) heap-copies the viewed bytes
   first when they are frame-local, like a string store.  A
   [&T] ref parameter receives the address of the caller's
   place: aggregates, Vecs and arrays pass their home
   directly, scalars/strings/slices pass a caller slot whose
   contents are written back after the call. *)

and check_slice_elem ctx span elem =
  check_slice_elem_with span
    ~declared:(fun name ->
       Hashtbl.mem ctx.structs name || Hashtbl.mem ctx.enums name)
    elem;
  match elem with
  | Vec_ty inner -> vec_check_elem ctx span inner
  | _ -> ()

and slice_elem_stride ctx span elem =
  check_slice_elem ctx span elem;
  match elem with
  | Prim t -> elem_stride t
  | Raw_ptr -> 8
  | Struct_ty name -> align_up (struct_layout ctx span name).sl_size 8
  | Enum_ty name -> align_up (enum_layout ctx span name).el_size 8
  | Vec_ty _ -> 32
  | _ -> err span "internal: slice stride of a rejected element type"

and slice_pair_load ctx home =
  let p = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p home);
  let l = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = load %s+8 as u64" l home);
  Hashtbl.replace ctx.str_lens p l;
  (p, l)

(* Resolve a slice-typed expression to (ptr text, len text,
   element type).  Strings coerce to [&[u8]], arrays and Vecs
   view their storage; anything else must lower to a slice
   value whose pair is registered. *)
and slice_pair ctx env (e : expr) : string * string * ty =
  match e.edesc with
  | Ident name ->
      check_view_read ctx e.espan name;
      let (reg, ty, _pinned) = lookup_env e.espan env name in
      (match ty with
       | Slice_ty elem ->
           check_slice_elem ctx e.espan elem;
           (match Hashtbl.find_opt ctx.pair_writeback reg with
            | Some (p, l) -> (p, l, elem)
            | None ->
                (match Hashtbl.find_opt ctx.ref_slots reg with
                 | Some (Slice_ty _) ->
                     let (p, l) = slice_pair_load ctx reg in
                     Hashtbl.replace ctx.str_durable p true;
                     (p, l, elem)
                 | _ ->
                     if Hashtbl.mem ctx.slice_homes reg then begin
                       let (p, l) = slice_pair_load ctx reg in
                       (p, l, elem)
                     end else
                       (match Hashtbl.find_opt ctx.str_lens reg with
                        | Some l -> (reg, l, elem)
                        | None ->
                            err e.espan
                              (Printf.sprintf
                                 "slice variable '%s' lost its length \
                                  in sla unit 21"
                                 name))))
       | Prim Sa_types.Ptr ->
           let (p, l) = string_operand ctx env e in
           (p, l, Prim Sa_types.U8)
       | Array_ty (elem, n) ->
           check_slice_elem ctx e.espan elem;
           Hashtbl.replace ctx.str_durable reg false;
           (reg, string_of_int n, elem)
       | Vec_ty elem ->
           check_slice_elem ctx e.espan elem;
           let (home, _e) = lower_vec_value ctx env e in
           let buf = vec_load_buf ctx home in
           let len = vec_load_len ctx home in
           Hashtbl.replace ctx.str_lens buf len;
           Hashtbl.replace ctx.str_durable buf true;
           (buf, len, elem)
       | _ ->
           err e.espan
             (Printf.sprintf
                "expected a slice value, but '%s' has type %s" name
                (ty_name ty)))
  | String_lit _ ->
      let (p, l) = string_operand ctx env e in
      (p, l, Prim Sa_types.U8)
  | Call ("__slice_view", args) -> slice_view_pair ctx env e args None
  | Ref _ ->
      err e.espan
        "ref expressions (&x) are only supported as call \
         arguments against & parameters in sla unit 21"
  | _ ->
      (match static_ty ctx env e with
       | Some (Prim Sa_types.Ptr) ->
           let (p, l) = string_operand ctx env e in
           (p, l, Prim Sa_types.U8)
       | Some (Array_ty (elem, _n)) ->
           check_slice_elem ctx e.espan elem;
           let (home, _selem, sn) = lower_array_value ctx env e in
           Hashtbl.replace ctx.str_durable home false;
           (home, string_of_int sn, elem)
       | Some (Vec_ty elem) ->
           check_slice_elem ctx e.espan elem;
           let (home, _e) = lower_vec_value ctx env e in
           let buf = vec_load_buf ctx home in
           let len = vec_load_len ctx home in
           Hashtbl.replace ctx.str_lens buf len;
           Hashtbl.replace ctx.str_durable buf true;
           (buf, len, elem)
       | _ ->
           let (opnd, ty) = lower_expr ctx env ~expected:None e in
           (match ty with
            | Slice_ty elem ->
                check_slice_elem ctx e.espan elem;
                let text = operand_text opnd in
                if Hashtbl.mem ctx.slice_homes text then begin
                  let (p, l) = slice_pair_load ctx text in
                  (p, l, elem)
                end else
                  (match Hashtbl.find_opt ctx.str_lens text with
                   | Some l -> (text, l, elem)
                   | None ->
                       err e.espan "slice value lost its length in sla unit 21")
            | Prim Sa_types.Ptr ->
                let text = operand_text opnd in
                (match Hashtbl.find_opt ctx.str_lens text with
                 | Some l -> (text, l, Prim Sa_types.U8)
                 | None ->
                     err e.espan "string value lost its length in sla unit 21")
            | _ ->
                err e.espan
                  (Printf.sprintf
                     "expected a slice value, got %s" (ty_name ty))))

(* The [__slice_view] intrinsic: one argument views an owner
   (a Vec, array, string or slice), two arguments build the
   view from a raw pointer and an element count. *)
and slice_view_pair ctx env (e : expr) args expected_elem
    : string * string * ty =
  match args with
  | [ owner ] ->
      let (p, l, elem) = slice_pair ctx env owner in
      (match expected_elem with
       | Some ee when ee <> elem ->
           err e.espan
             (Printf.sprintf
                "__slice_view of %s does not produce %s"
                (ty_name (Slice_ty elem)) (ty_name (Slice_ty ee)))
       | _ -> (p, l, elem))
  | [ p; l ] ->
      let elem =
        match expected_elem with
        | Some ee -> ee
        | None -> Prim Sa_types.U8
      in
      check_slice_elem ctx e.espan elem;
      let popnd = lower_raw_ptr_arg ctx env p in
      let ptext = operand_text popnd in
      let (lopnd, lty) =
        lower_expr ctx env ~expected:(Some (Prim Sa_types.U64)) l
      in
      let lopnd = coerce ctx l.espan lopnd lty (Prim Sa_types.U64) in
      let ltext = operand_text lopnd in
      Hashtbl.replace ctx.str_lens ptext ltext;
      Hashtbl.replace ctx.str_durable ptext false;
      (ptext, ltext, elem)
  | _ ->
      err e.espan
        "__slice_view takes an owner or a (ptr, len) pair in sla \
         unit 21"

(* A u64 register holding the length text (immediate or
   register). *)
and len_reg_of ctx len_text =
  let r = fresh_reg ctx in
  let is_digits =
    String.length len_text > 0
    && len_text.[0] >= '0' && len_text.[0] <= '9'
  in
  if is_digits then
    emit ctx (Printf.sprintf "%s = %s as u64" r len_text)
  else emit ctx (Printf.sprintf "%s = %s" r len_text);
  r

(* Bounds-checked slice element address, mirroring
   [vec_index_addr]: branches to the hit body (element pointer
   returned) or the miss label; the caller emits the miss body
   (panic 32 for reads, 87 for writes). *)
and slice_index_addr ctx env ptr_text len_text elem (idx : expr) =
  let stride = slice_elem_stride ctx idx.espan elem in
  let (oix, tix) =
    lower_expr ctx env ~expected:(Some (Prim Sa_types.I64)) idx
  in
  (match tix with
   | Prim t when is_integer_ty t -> ()
   | _ -> err idx.espan "slice index must be an integer");
  let ix =
    match tix with
    | Prim t ->
        ensure_reg ctx (convert ctx idx.espan oix t Sa_types.I64)
          Sa_types.I64
    | _ -> ensure_reg ctx oix Sa_types.I64
  in
  let len = len_reg_of ctx len_text in
  let inb = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = ult %s, %s" inb (operand_text ix) len);
  let l_hit = fresh_label ctx "SIDX_HIT" in
  let l_miss = fresh_label ctx "SIDX_MISS" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" inb l_hit l_miss);
  emit_label ctx l_hit;
  let (base, mat) =
    ptr_reg_of ctx
      (if String.length ptr_text > 0 && ptr_text.[0] = '&' then
         Imm ptr_text
       else Reg ptr_text)
  in
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off (operand_text ix) stride);
  let ptr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" ptr base off);
  if mat then emit ctx (Printf.sprintf "!%s" base);
  (ptr, l_miss)

and slice_elem_home ctx env (e : expr) : string * ty =
  match e.edesc with
  | Index (target, idx) ->
      let (ptr_text, len_text, elem) = slice_pair ctx env target in
      let (ptr, l_miss) =
        slice_index_addr ctx env ptr_text len_text elem idx
      in
      let l_end = fresh_label ctx "SIDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      emit_terminator ctx "panic(32)";
      emit_label ctx l_end;
      (ptr, elem)
  | _ -> err e.espan "internal: slice element home of a non-index"

and lower_slice_index_read ctx env (e : expr) target idx elem
    : operand * ty =
  let (ptr_text, len_text, eelem) = slice_pair ctx env target in
  if eelem <> elem then
    err e.espan
      (Printf.sprintf
         "slice index on %s where %s was expected"
         (ty_name (Slice_ty eelem)) (ty_name (Slice_ty elem)));
  match elem with
  | Prim Sa_types.Ptr ->
      let result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as ptr" result);
      let len_result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" len_result);
      let (ptr, l_miss) =
        slice_index_addr ctx env ptr_text len_text elem idx
      in
      let v = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" v ptr);
      emit ctx (Printf.sprintf "%s = %s" result v);
      let lv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv ptr);
      emit ctx (Printf.sprintf "%s = %s" len_result lv);
      let l_end = fresh_label ctx "SIDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      emit_terminator ctx "panic(32)";
      emit_label ctx l_end;
      Hashtbl.replace ctx.str_lens result len_result;
      Hashtbl.replace ctx.str_durable result true;
      (Reg result, Prim Sa_types.Ptr)
  | Prim t ->
      let result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as %s" result (prim_name t));
      let (ptr, l_miss) =
        slice_index_addr ctx env ptr_text len_text elem idx
      in
      let v = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as %s" v ptr (prim_name t));
      let cv = copy_operand ctx e.espan (Reg v) t in
      emit ctx (Printf.sprintf "%s = %s" result (operand_text cv));
      let l_end = fresh_label ctx "SIDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      (* Slice index reads trap out of bounds, like Vec reads:
         the length is a runtime value, so there is no
         read-zero rule. *)
      emit_terminator ctx "panic(32)";
      emit_label ctx l_end;
      (Reg result, Prim t)
  | Raw_ptr ->
      let result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as ptr" result);
      let (ptr, l_miss) =
        slice_index_addr ctx env ptr_text len_text elem idx
      in
      let v = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" v ptr);
      emit ctx (Printf.sprintf "%s = %s" result v);
      let l_end = fresh_label ctx "SIDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      emit_terminator ctx "panic(32)";
      emit_label ctx l_end;
      (Reg result, Raw_ptr)
  | Struct_ty _ | Enum_ty _ | Vec_ty _ ->
      let (ptr, _elem) = slice_elem_home ctx env e in
      (Reg ptr, elem)
  | _ ->
      err e.espan
        (Printf.sprintf
           "indexing a slice of %s is not in the sla unit 21 \
            subset"
           (ty_name elem))

(* Slice content equality: lengths equal and every element
   equal, mirroring [vec_content_eq] over the viewed slots. *)
and slice_content_eq ctx span (pa, la) (pb, lb) elem : string =
  let stride = slice_elem_stride ctx span elem in
  let la_r = len_reg_of ctx la in
  let lb_r = len_reg_of ctx lb in
  let result = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as i1" result);
  let leneq = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = eq %s, %s" leneq la_r lb_r);
  let l_loop = fresh_label ctx "SEQ_LOOP" in
  let l_end = fresh_label ctx "SEQ_END" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" leneq l_loop l_end);
  emit_label ctx l_loop;
  let (ba, mata) =
    ptr_reg_of ctx
      (if String.length pa > 0 && pa.[0] = '&' then Imm pa else Reg pa)
  in
  let (bb, matb) =
    ptr_reg_of ctx
      (if String.length pb > 0 && pb.[0] = '&' then Imm pb else Reg pb)
  in
  let i = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as u64" i);
  let ok = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 1 as i1" ok);
  let l_cond = fresh_label ctx "SEQ_COND" in
  let l_body = fresh_label ctx "SEQ_BODY" in
  let l_done = fresh_label ctx "SEQ_DONE" in
  emit_label ctx l_cond;
  let more = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" more i la_r);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" more l_body l_done);
  emit_label ctx l_body;
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off i stride);
  let xa = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" xa ba off);
  let xb = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" xb bb off);
  let feq = vec_elem_eq ctx span xa xb elem in
  emit ctx (Printf.sprintf "!%s" xa);
  emit ctx (Printf.sprintf "!%s" xb);
  emit ctx (Printf.sprintf "%s = and %s, %s" ok ok feq);
  emit ctx (Printf.sprintf "%s = add %s, 1" i i);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
  emit_label ctx l_done;
  emit ctx (Printf.sprintf "%s = %s" result ok);
  if mata then emit ctx (Printf.sprintf "!%s" ba);
  if matb then emit ctx (Printf.sprintf "!%s" bb);
  emit_label ctx l_end;
  result

(* Heap-copy the viewed bytes when they are frame-local, so a
   stored or returned view cannot dangle; durable views pass
   by pointer.  Returns the (possibly fresh) pointer text. *)
and slice_heap_copy ctx span ptr_text len_text elem =
  if Hashtbl.find_opt ctx.str_durable ptr_text = Some true then ptr_text
  else begin
    let stride = slice_elem_stride ctx span elem in
    let bytes_text =
      if stride = 1 then len_text
      else begin
        let len_r = len_reg_of ctx len_text in
        let bytes = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = mul %s, %d" bytes len_r stride);
        bytes
      end
    in
    let hb = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = alloc %s" hb bytes_text);
    copy_string_into ctx hb (ptr_text, bytes_text);
    Hashtbl.replace ctx.str_durable hb true;
    Hashtbl.replace ctx.str_lens hb len_text;
    hb
  end

(* Return a slice value through the caller-allocated (ptr,
   len) pair home, heap-copying frame-local viewed bytes
   first, like [lower_string_return]. *)
and lower_slice_return ctx env (e : expr) elem =
  let out =
    match ctx.cur_out with
    | Some o -> o
    | None ->
        err e.espan
          "internal: slice return without an out-parameter home"
  in
  let (ptr, len, eelem) = slice_pair ctx env e in
  if eelem <> elem then
    err e.espan
      (Printf.sprintf
         "return value has type %s, expected %s"
         (ty_name (Slice_ty eelem)) (ty_name (Slice_ty elem)));
  let ptr = slice_heap_copy ctx e.espan ptr len elem in
  emit ctx (Printf.sprintf "store %s+0, %s as ptr" out ptr);
  emit ctx (Printf.sprintf "store %s+8, %s as u64" out len);
  release_for_return ctx env (Some e);
  emit_terminator ctx "return"

(* Drain pref-argument write-backs and index miss labels
   registered while lowering a call's arguments: write-backs
   run on the hit path right after the call, then each miss
   label panics 87 (the index-assign write code). *)
and drain_pending ctx =
  let wbs = List.rev ctx.pending_writebacks in
  ctx.pending_writebacks <- [];
  List.iter (fun f -> f ()) wbs;
  match ctx.pending_miss with
  | [] -> ()
  | misses ->
      ctx.pending_miss <- [];
      let l_end = fresh_label ctx "REFW_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      List.iter
        (fun m ->
           emit_label ctx m;
           emit_terminator ctx "panic(87)")
        misses;
      emit_label ctx l_end

(* Address of the place a [&] argument names: aggregate, Vec
   and array places pass their home directly (callee writes
   land in the caller's storage); scalar, string and slice
   places pass a caller slot seeded with the current value,
   with a write-back registered for after the call.  A place
   that is itself a [&] parameter of the current function
   passes its slot pointer onward unchanged. *)
and ref_place_addr ctx env (p : param) (inner : expr) : string =
  (match place_of_expr inner with
   | Some place -> check_place_read ctx inner.espan place
   | None -> ());
  match inner.edesc with
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env inner.espan env name in
      if ty <> p.pty then
        (match (ty, p.pty) with
         | Prim pf, Prim pt
           when is_integer_ty pf && is_integer_ty pt
                && is_signed_ty pf = is_signed_ty pt
                && elem_stride pt > elem_stride pf
                && Hashtbl.mem ctx.lit_slots reg ->
             (* Literal slot widening (unit 21 S3b L4): an
                unannotated integer-literal binding took the
                i32 default, but the referee infers the slot
                at the wider [&] use type ([let value = 0]
                taken by [&i64]).  Mirror the dereference
                widening: a widened slot seeded from the
                binding, written back truncated after the
                call.  Annotated or suffixed slots never
                reach here and keep the strict error. *)
             let wide =
               coerce ctx inner.espan (Reg reg) (Prim pf) (Prim pt)
             in
             let slot = fresh_reg ctx in
             emit ctx (Printf.sprintf "%s = stack_alloc 8" slot);
             emit ctx
               (Printf.sprintf "store %s+0, %s as %s" slot
                  (operand_text wide) (prim_name pt));
             ctx.pending_writebacks <-
               (fun () ->
                  let v = fresh_reg ctx in
                  emit ctx
                    (Printf.sprintf "%s = load %s+0 as %s" v slot
                       (prim_name pt));
                  let back =
                    coerce ctx inner.espan (Reg v) (Prim pt)
                      (Prim pf)
                  in
                  let cv = copy_operand ctx inner.espan back pf in
                  match cv with
                  | Imm txt ->
                      emit ctx
                        (Printf.sprintf "%s = %s as %s" reg txt
                           (prim_name pf))
                  | Reg r ->
                      if r <> reg then
                        emit ctx (Printf.sprintf "%s = %s" reg r))
               :: ctx.pending_writebacks;
             slot
         | _ ->
             err inner.espan
               (Printf.sprintf
                  "argument for '%s' has type &%s, expected &%s"
                  p.pname (ty_name ty) (ty_name p.pty)))
      else
      (* A [&] parameter passed onward already travels as the
         address the callee expects (slot pointer or home);
         forward it unchanged instead of wrapping it in a
         second slot (unit 21 S3a fix2: [&RefCell] parameters
         are not in [ref_slots], so they double-wrapped). *)
      if reg = name && Hashtbl.mem ctx.ref_params name then reg
      else
      (match Hashtbl.find_opt ctx.ref_slots reg with
       | Some _ -> reg
       | None ->
           (match ty with
            | Struct_ty _ | Enum_ty _ | Vec_ty _ | Array_ty _ -> reg
            | Slice_ty elem ->
                let (ptr, len, _e) = slice_pair ctx env inner in
                let slot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 16" slot);
                emit ctx
                  (Printf.sprintf "store %s+0, %s as ptr" slot ptr);
                emit ctx
                  (Printf.sprintf "store %s+8, %s as u64" slot len);
                ctx.pending_writebacks <-
                  (fun () ->
                     let (p2, l2) = slice_pair_load ctx slot in
                     Hashtbl.replace ctx.pair_writeback reg (p2, l2))
                  :: ctx.pending_writebacks;
                ignore elem;
                slot
            | Prim Sa_types.Ptr ->
                let (ptr, len) = string_operand ctx env inner in
                let slot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 16" slot);
                emit ctx
                  (Printf.sprintf "store %s+0, %s as ptr" slot ptr);
                emit ctx
                  (Printf.sprintf "store %s+8, %s as u64" slot len);
                ctx.pending_writebacks <-
                  (fun () ->
                     let (p2, l2) = slice_pair_load ctx slot in
                     Hashtbl.replace ctx.pair_writeback reg (p2, l2))
                  :: ctx.pending_writebacks;
                slot
            | Prim t ->
                let slot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 8" slot);
                emit ctx
                  (Printf.sprintf "store %s+0, %s as %s" slot reg
                     (prim_name t));
                ctx.pending_writebacks <-
                  (fun () ->
                     let v = fresh_reg ctx in
                     emit ctx
                       (Printf.sprintf "%s = load %s+0 as %s" v slot
                          (prim_name t));
                     let cv = copy_operand ctx inner.espan (Reg v) t in
                     match cv with
                     | Imm txt ->
                         emit ctx
                           (Printf.sprintf "%s = %s as %s" reg txt
                              (prim_name t))
                     | Reg r ->
                         if r <> reg then
                           emit ctx (Printf.sprintf "%s = %s" reg r))
                  :: ctx.pending_writebacks;
                slot
            | Raw_ptr | Box_ty _ | Refcell_ty _ ->
                let slot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 8" slot);
                emit ctx
                  (Printf.sprintf "store %s+0, %s as ptr" slot reg);
                ctx.pending_writebacks <-
                  (fun () ->
                     let v = fresh_reg ctx in
                     emit ctx
                       (Printf.sprintf "%s = load %s+0 as ptr" v slot);
                     if v <> reg then
                       emit ctx (Printf.sprintf "%s = %s" reg v))
                  :: ctx.pending_writebacks;
                slot
            | _ ->
                err inner.espan
                  (Printf.sprintf
                     "ref arguments of type %s are not in the sla \
                      unit 21 subset"
                     (ty_name ty))))
  | Field _ | Index _ ->
      let (addr, fty, miss) = resolve_place ctx env inner in
      if fty <> p.pty then
        err inner.espan
          (Printf.sprintf
             "argument for '%s' has type &%s, expected &%s" p.pname
             (ty_name fty) (ty_name p.pty));
      (match miss with
       | Some m -> ctx.pending_miss <- m :: ctx.pending_miss
       | None -> ());
      addr
  | Deref _ ->
      (* [&*p] / [&**b] (unit 21 S3a L5): the address is the
         pointee storage itself; callee writes land there
         directly, so no slot or write-back is needed. *)
      let (addr, fty, _miss) = resolve_place ctx env inner in
      if fty = p.pty then addr
      else
        (match (fty, p.pty) with
         | Prim pf, Prim pt
           when is_integer_ty pf && is_integer_ty pt ->
             (* Integer pointee width mismatch through a
                dereference (unit 21 S3a L5): the referee
                infers the pointee storage at the wider use
                type (an unannotated literal binding taken by
                address and read through [&i64]); mirror it
                with a widened slot seeded from the place and
                written back truncated after the call. *)
             let cur = fresh_reg ctx in
             emit ctx
               (Printf.sprintf "%s = load %s+0 as %s" cur addr
                  (prim_name pf));
             let wide =
               coerce ctx inner.espan (Reg cur) (Prim pf) (Prim pt)
             in
             let slot = fresh_reg ctx in
             emit ctx (Printf.sprintf "%s = stack_alloc 8" slot);
             emit ctx
               (Printf.sprintf "store %s+0, %s as %s" slot
                  (operand_text wide) (prim_name pt));
             ctx.pending_writebacks <-
               (fun () ->
                  let v = fresh_reg ctx in
                  emit ctx
                    (Printf.sprintf "%s = load %s+0 as %s" v slot
                       (prim_name pt));
                  let back =
                    coerce ctx inner.espan (Reg v) (Prim pt)
                      (Prim pf)
                  in
                  emit ctx
                    (Printf.sprintf "store %s+0, %s as %s" addr
                       (operand_text back) (prim_name pf)))
               :: ctx.pending_writebacks;
             slot
         | _ ->
             err inner.espan
               (Printf.sprintf
                  "argument for '%s' has type &%s, expected &%s"
                  p.pname (ty_name fty) (ty_name p.pty)))
  | _ ->
      err inner.espan
        "ref argument must be a place (a variable, field path, \
         index, or dereference) in sla unit 21"

(* Address of a [&place] argument taken as a raw [ptr] value
   (unit 21 slice S4b-1 G4): the SA extern surface takes
   [&argv[0]] / [&argv] for its plain [ptr] parameters (the
   referee accepts the address-of-place form, e.g.
   [sa_pty_spawn(..., &argv[0], ...)]), where the SLA subset
   previously rejected every [&] argument against a plain
   parameter.  Materialise the place address the way
   [ref_place_addr] does, without its pointee-type equality
   demand: aggregate homes and resolved places already are
   addresses, scalar bindings take a seeded slot with
   write-back, and a string binding contributes its byte
   pointer. *)
and place_addr_as_ptr ctx env (p : param) (inner : expr) : string =
  (match place_of_expr inner with
   | Some place -> check_place_read ctx inner.espan place
   | None -> ());
  match inner.edesc with
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env inner.espan env name in
      (match ty with
       | Struct_ty _ | Enum_ty _ | Vec_ty _ | Array_ty _ -> reg
       | Prim Sa_types.Ptr ->
           let (ptr, _len) = string_operand ctx env inner in
           borrow_text ptr
       | Prim t ->
           let slot = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = stack_alloc 8" slot);
           emit ctx
             (Printf.sprintf "store %s+0, %s as %s" slot reg
                (prim_name t));
           ctx.pending_writebacks <-
             (fun () ->
                let v = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = load %s+0 as %s" v slot
                     (prim_name t));
                let cv = copy_operand ctx inner.espan (Reg v) t in
                match cv with
                | Imm txt ->
                    emit ctx
                      (Printf.sprintf "%s = %s as %s" reg txt
                         (prim_name t))
                | Reg r ->
                    if r <> reg then
                      emit ctx (Printf.sprintf "%s = %s" reg r))
             :: ctx.pending_writebacks;
           slot
       | Raw_ptr ->
           let slot = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = stack_alloc 8" slot);
           emit ctx
             (Printf.sprintf "store %s+0, %s as ptr" slot reg);
           ctx.pending_writebacks <-
             (fun () ->
                let v = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = load %s+0 as ptr" v slot);
                if v <> reg then
                  emit ctx (Printf.sprintf "%s = %s" reg v))
             :: ctx.pending_writebacks;
           slot
       | _ ->
           err inner.espan
             (Printf.sprintf
                "ref argument of type %s cannot be taken as a \
                 ptr for parameter '%s' in sla unit 21"
                (ty_name ty) p.pname))
  | Field _ | Index _ | Deref _ ->
      let (addr, _fty, miss) = resolve_place ctx env inner in
      (match miss with
       | Some m -> ctx.pending_miss <- m :: ctx.pending_miss
       | None -> ());
      addr
  | _ ->
      err inner.espan
        "ref argument must be a place (a variable, field path, \
         index, or dereference) in sla unit 21"

(* A bare fallible ([T!]) value may not be dropped: the
   referee rejects a fallible result discarded without
   handling, mirrored here at every discard site. *)
and check_fallible_not_discarded ctx span ty =
  match ty with
  | Enum_ty name when res_payloads_ty ctx name <> None ->
      err span
        "fallible result discarded without handling in sla \
         unit 21 (bind the Result and match it, or call \
         unwrap/is_ok; a bare fallible call drops the error \
         status)"
  | _ -> ()

(* ---- Vec (unit 8) ----

   A [Vec<T>] value is a [stack_alloc] home of 32 bytes:
   buffer pointer at +0, length (u64) at +8, capacity (u64)
   at +16, and (unit 21 S4b-3 route A) the current buffer
   generation's alloc-root index (u64) at +24.  The buffer
   is a heap [alloc] of [cap * stride]
   bytes; [push] grows it (doubling, minimum 4) with an
   element copy loop.  Element stride is the element width
   for scalars, the layout size aligned to 8 for
   structs/enums, and 32 for nested [Vec]s (the element slot
   is itself a Vec home).  Vecs have value semantics at every
   binding boundary, like aggregates: [let]/assignment/
   parameter/return deep-copy (fresh buffer, recursive
   element copy), so no aliasing escapes.  Referee trap
   semantics (codegen.zig [genVecIndexRead]/[genIndexAssign]
   and the fused [pop().unwrap()]): an out-of-bounds index
   read panics 32, an out-of-bounds index write panics 87,
   and [pop().unwrap()] on an empty Vec panics 17.  Vec
   [==]/[!=] is content equality (length, then elementwise),
   per the referee's RESULT-VEC-EQ ruling. *)

and vec_check_elem ctx span elem =
  match elem with
  | Prim t when is_integer_ty t || t = Sa_types.I1 -> ()
  | Prim Sa_types.Ptr -> () (* unit 20 slice C: string elements *)
  | Raw_ptr ->
      err span
        "Vec<ptr> is not in the sla unit 20 subset (raw ptr \
         elements are a later slice)"
  | Prim t ->
      err span
        (Printf.sprintf
           "Vec<%s> is not in the sla unit 9 subset (integer/\
            bool, struct/enum, and nested Vec elements; float \
            elements are a later unit)"
           (prim_name t))
  | Struct_ty name -> ignore (struct_layout ctx span name)
  | Enum_ty name -> ignore (enum_layout ctx span name)
  | Vec_ty inner -> vec_check_elem ctx span inner
  | Array_ty _ ->
      err span
        "Vec of fixed arrays is not in the sla unit 8 subset"
  | Map_ty _ | Set_ty _ ->
      err span
        "Vec of maps/sets is not in the sla unit 10 subset"
  | Closure_ty _ ->
      err span
        "Vec of closures is not in the sla unit 12 subset \
         (closures cannot be stored)"
  | Iter_ty _ ->
      err span
        "Vec of iterators is not in the sla unit 20 subset \
         (iterators cannot be stored)"
  | Slice_ty inner -> check_slice_elem ctx span inner
  | Box_ty _ | Refcell_ty _ ->
      err span
        "Vec of Box/RefCell is not in the sla unit 21 subset \
         (Box/RefCell elements are a later slice)"
  | Ref_ty _ ->
      err span
        "Vec of references is not in the sla unit 21 subset \
         (references cannot be stored)"
  | Ty_var _ | Generic_ty _ -> err span "internal: generic type was not monomorphized"

and vec_elem_stride ctx span elem =
  vec_check_elem ctx span elem;
  match elem with
  | Prim Sa_types.Ptr -> 16 (* unit 20 slice C: ptr+len pair slot *)
  | Prim _ ->
      (* Referee Vec slots are 8-byte words holding the
         sign/zero-extended element (byte-observing corpus:
         PTR_BYTE_AT over a Vec<i32> buffer reads the
         extension bytes), so every primitive element takes
         an 8-byte slot regardless of its width. *)
      8
  | Struct_ty name -> align_up (struct_layout ctx span name).sl_size 8
  | Enum_ty name -> align_up (enum_layout ctx span name).el_size 8
  | Vec_ty _ -> 32
  | Raw_ptr -> err span "internal: vec stride of a raw ptr element"
  | Array_ty _ -> err span "internal: vec stride of an array element"
  | Map_ty _ | Set_ty _ -> err span "internal: vec stride of a map/set element"
  | Closure_ty _ -> err span "internal: vec stride of a closure element"
  | Iter_ty _ -> err span "internal: vec stride of an iterator element"
  | Slice_ty _ -> 16 (* unit 21 slice S2: ptr+len pair slot *)
  | Box_ty _ | Refcell_ty _ -> err span "internal: vec stride of a Box/RefCell element"
  | Ref_ty _ -> err span "internal: vec stride of a reference element"
  | Ty_var _ | Generic_ty _ -> err span "internal: generic type was not monomorphized"

and vec_home_alloc ctx =
  let home = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = stack_alloc 32" home);
  note_fresh_home home;
  let buf = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = alloc 8" buf);
  emit ctx (Printf.sprintf "store %s+0, %s as ptr" home buf);
  emit ctx (Printf.sprintf "store %s+8, 0 as u64" home);
  emit ctx (Printf.sprintf "store %s+16, 0 as u64" home);
  (* Route A: the initial buffer's alloc root is generation
     0 of this home. *)
  let idx = vec_root_add ctx home buf in
  vec_store_root_idx ctx home idx;
  home

and vec_load_field ctx home off tyname =
  let r = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = load %s+%d as %s" r home off tyname);
  r

and vec_load_len ctx home = vec_load_field ctx home 8 "u64"

and vec_load_buf ctx home =
  let r = vec_load_field ctx home 0 "ptr" in
  Hashtbl.replace ctx.addr_canon r ("B(" ^ vec_canon ctx home ^ ")");
  r

and vec_load_cap ctx home = vec_load_field ctx home 16 "u64"

(* Copy one element from [src] address to [dst] address. *)
and vec_copy_elem ctx span dst src elem =
  match elem with
  | Prim Sa_types.Ptr ->
      (* String element: copy the ptr+len pair.  Stored
         elements are durable by construction (consts, or
         heap-copied at push/store time), like array string
         elements, so the pair copy shares immutable bytes. *)
      let pv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" pv src);
      emit ctx (Printf.sprintf "store %s+0, %s as ptr" dst pv);
      let lv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv src);
      emit ctx (Printf.sprintf "store %s+8, %s as u64" dst lv)
  | Prim t ->
      (* Copy the full 8-byte slot word so the extension
         bytes travel with the element. *)
      let wide =
        if is_signed_ty t then Sa_types.I64 else Sa_types.U64
      in
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+0 as %s" r src (prim_name wide));
      emit ctx
        (Printf.sprintf "store %s+0, %s as %s" dst r (prim_name wide))
  | Struct_ty _ | Enum_ty _ -> copy_aggregate ctx span dst src elem
  | Vec_ty inner -> vec_copy_into ctx span dst src inner
  | Raw_ptr -> err span "internal: vec copy of a raw ptr element"
  | Array_ty _ -> err span "internal: vec copy of an array element"
  | Map_ty _ | Set_ty _ -> err span "internal: vec copy of a map/set element"
  | Closure_ty _ -> err span "internal: vec copy of a closure element"
  | Iter_ty _ -> err span "internal: vec copy of an iterator element"
  | Slice_ty _ ->
      (* Slice element: copy the ptr+len pair; the view is
         non-owning, so the copy shares the owner's slots. *)
      let pv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" pv src);
      emit ctx (Printf.sprintf "store %s+0, %s as ptr" dst pv);
      let lv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv src);
      emit ctx (Printf.sprintf "store %s+8, %s as u64" dst lv)
  | Box_ty _ | Refcell_ty _ -> err span "internal: vec copy of a Box/RefCell element"
  | Ref_ty _ -> err span "internal: vec copy of a reference element"
  | Ty_var _ | Generic_ty _ -> err span "internal: generic type was not monomorphized"

(* Runtime element-copy loop: copy [n] elements of [elem] from
   [src_buf] to [dst_buf]. *)
and vec_copy_loop ctx span dst_buf src_buf n_reg elem =
  let stride = vec_elem_stride ctx span elem in
  let i = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as u64" i);
  let l_cond = fresh_label ctx "VCPY_COND" in
  let l_body = fresh_label ctx "VCPY_BODY" in
  let l_end = fresh_label ctx "VCPY_END" in
  emit_label ctx l_cond;
  let more = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" more i n_reg);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" more l_body l_end);
  emit_label ctx l_body;
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off i stride);
  let sp = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" sp src_buf off);
  Hashtbl.replace ctx.addr_canon sp (vec_canon ctx src_buf ^ "+dyn");
  let dp = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" dp dst_buf off);
  Hashtbl.replace ctx.addr_canon dp (vec_canon ctx dst_buf ^ "+dyn");
  vec_copy_elem ctx span dp sp elem;
  (* Settle the interior pointers with moves before the
     back edge (a [ptr_add] on a heap base is not
     ephemeral), and update the counter with a self-op: a
     plain register assign would trap
     RegisterRedefinition on the next iteration.  seg80
     frontend cleanup (muse 69251): [sp]/[dp] are
     interior slots, not heap blocks, so a move ([^sp] /
     [^dp]) consumes the registers without emitting a
     release on either backend, as in [release_at]'s Vec
     branch. *)
  emit ctx (Printf.sprintf "^%s" sp);
  emit ctx (Printf.sprintf "^%s" dp);
  emit ctx (Printf.sprintf "%s = add %s, 1" i i);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
  emit_label ctx l_end

(* Deep-copy the Vec at [src] home into the Vec home at [dst]
   (fresh buffer; the old [dst] buffer is abandoned). *)
and vec_copy_into ctx span dst src elem =
  with_mark ctx "VCOPY" (ty_name elem) (fun () ->
      if copy_outline_min > 0 && dst <> src then begin
        let hname = vcopy_helper_name elem in
        outline_or_inline ctx
          ~register:(fun () ->
              if not (Hashtbl.mem vcopy_helpers hname) then begin
                Hashtbl.add vcopy_helpers hname elem;
                vcopy_helper_order := !vcopy_helper_order @ [ hname ]
              end)
          ~call:(Printf.sprintf "call @%s(%s, %s)" hname dst src)
          (fun () -> vec_copy_into_raw ctx span dst src elem)
      end else vec_copy_into_raw ctx span dst src elem)

(* [__sla_vcopy_<elem>]: identifier-safe element type name plus a
   short digest of the exact type text, so two element types whose
   names sanitize alike cannot share a helper. *)
and vcopy_helper_name elem =
  let tn = ty_name elem in
  let b = Buffer.create (String.length tn + 24) in
  Buffer.add_string b "__sla_vcopy_";
  String.iter
    (fun c ->
       match c with
       | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> Buffer.add_char b c
       | _ -> Buffer.add_char b '_')
    tn;
  Buffer.add_char b '_';
  Buffer.add_string b (String.sub (Digest.to_hex (Digest.string tn)) 0 8);
  Buffer.contents b

and vec_copy_into_raw ctx span dst src elem =
  emit ctx
    (Printf.sprintf "// SLA_COPY_BEGIN Vec<%s> dst=%s src=%s"
       (match elem with
        | Struct_ty n | Enum_ty n -> n
        | Vec_ty _ -> "Vec"
        | _ -> "scalar")
       dst src);
  let stride = vec_elem_stride ctx span elem in
  let n = vec_load_len ctx src in
  let src_buf = vec_load_buf ctx src in
  let slots = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, 1" slots n);
  let bytes = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" bytes slots stride);
  let dst_buf = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = alloc %s" dst_buf bytes);
  (* Route A: [dst_buf] is a new generation of [dst]; the
     copy loop reads the source buffer first, then the
     generation [dst] held before (a fresh home's initial
     buffer, or an overwritten home's old buffer) is
     released through its root before the new buffer is
     stored.  A zero buffer word (a fresh element slot)
     holds no generation and skips the release. *)
  let idx = vec_root_add ctx dst dst_buf in
  Hashtbl.replace ctx.addr_canon dst_buf
    ("B(" ^ vec_canon ctx dst ^ ")");
  if memcpy_on && memcpy_elem_ok elem then begin
    move_count "vcopy_memcpy";
    let nbytes = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = mul %s, %d" nbytes n stride);
    emit ctx (Printf.sprintf "memcpy %s, %s, %s" dst_buf src_buf nbytes)
  end else
  vec_copy_loop ctx span dst_buf src_buf n elem;
  let oldbuf = vec_load_buf ctx dst in
  let isnull = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = eq %s, 0" isnull oldbuf);
  let l_rel = fresh_label ctx "VCPY_REL" in
  let l_skip = fresh_label ctx "VCPY_SKIPREL" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" isnull l_skip l_rel);
  emit_label ctx l_rel;
  (* Alias guard (unit 21 S4b-3): a byte-copied destination
     home (struct/array clone, Vec element copy) still holds
     the source buffer word, so [oldbuf] is [src_buf], owned
     by the source home, not a dead generation of [dst];
     releasing it would free the source buffer under its
     owner.  Skip the release when the words match, except
     for a self-copy ([dst] is [src]), where the old buffer
     really is the replaced generation. *)
  if dst <> src then begin
    let isalias = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = eq %s, %s" isalias oldbuf src_buf);
    let l_dorel = fresh_label ctx "VCPY_DOREL" in
    emit_terminator ctx
      (Printf.sprintf "br %s -> %s, %s" isalias l_skip l_dorel);
    emit_label ctx l_dorel
  end;
  vec_release_current_root ctx dst oldbuf ~except:(Some dst_buf);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_skip);
  emit_label ctx l_skip;
  emit ctx (Printf.sprintf "store %s+0, %s as ptr" dst dst_buf);
  emit ctx (Printf.sprintf "store %s+8, %s as u64" dst n);
  emit ctx (Printf.sprintf "store %s+16, %s as u64" dst n);
  vec_store_root_idx ctx dst idx;
  emit ctx "// SLA_COPY_END"

(* Unit 20 slice D: Vec iterators.  An iterator value is a
   [stack_alloc] descriptor home of 32 bytes: the borrowed Vec
   home at +0, the storage index of the first remaining element
   (in iteration order) at +8, the remaining element count at
   +16, and the step (+1 forward, -1 reversed) at +24.
   Adapters ([rev]/[skip]/[take]) produce a fresh descriptor;
   consumers ([count]/[sum]) read or loop over it.  The
   descriptor owns nothing: the source Vec binding keeps the
   buffer, so an iterator local needs no release and can sit
   next to owned locals at a block tail. *)

and iter_desc_alloc ctx =
  let home = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = stack_alloc 32" home);
  home

and iter_desc_store ctx desc vhome first count step =
  emit ctx (Printf.sprintf "store %s+0, %s as ptr" desc vhome);
  emit ctx (Printf.sprintf "store %s+8, %s as i64" desc first);
  emit ctx (Printf.sprintf "store %s+16, %s as u64" desc count);
  emit ctx (Printf.sprintf "store %s+24, %s as i64" desc step)

and iter_desc_load ctx desc off tyname =
  let r = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = load %s+%d as %s" r desc off tyname);
  r

and vec_iter_make ctx vhome =
  let len = vec_load_len ctx vhome in
  let desc = iter_desc_alloc ctx in
  iter_desc_store ctx desc vhome "0" len "1";
  desc

and iter_desc_copy_into ctx dst src =
  let vhome = iter_desc_load ctx src 0 "ptr" in
  let first = iter_desc_load ctx src 8 "i64" in
  let count = iter_desc_load ctx src 16 "u64" in
  let step = iter_desc_load ctx src 24 "i64" in
  iter_desc_store ctx dst vhome first count step

and iter_desc_copy ctx src =
  let desc = iter_desc_alloc ctx in
  iter_desc_copy_into ctx desc src;
  desc

(* Lower an iterator-valued expression to its descriptor home
   and element type. *)
and lower_iter_value ctx env (e : expr) : string * ty =
  let (opnd, ty) = lower_expr ctx env ~expected:None e in
  match ty with
  | Iter_ty elem -> (operand_text opnd, elem)
  | _ ->
      err e.espan
        (Printf.sprintf
           "iterator method on a value of type %s in sla unit 20"
           (ty_name ty))

and iter_rev ctx src =
  let vhome = iter_desc_load ctx src 0 "ptr" in
  let first = iter_desc_load ctx src 8 "i64" in
  let count = iter_desc_load ctx src 16 "u64" in
  let step = iter_desc_load ctx src 24 "i64" in
  (* new first = first + (count-1)*step; for an empty iterator
     this shifts by one step but the count stays 0, and a
     second rev restores the original first *)
  let cntm1 = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = sub %s, 1" cntm1 count);
  let adj = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %s" adj cntm1 step);
  let nfirst = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, %s" nfirst first adj);
  let nstep = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = neg %s" nstep step);
  let desc = iter_desc_alloc ctx in
  iter_desc_store ctx desc vhome nfirst count nstep;
  desc

and iter_count_arg ctx env arg =
  let (oarg, targ) =
    lower_expr ctx env ~expected:(Some (Prim Sa_types.I64)) arg
  in
  (match targ with
   | Prim t when is_integer_ty t -> ()
   | _ -> err arg.espan "iterator skip/take count must be an integer");
  let n =
    match targ with
    | Prim t ->
        ensure_reg ctx (convert ctx arg.espan oarg t Sa_types.I64)
          Sa_types.I64
    | _ -> ensure_reg ctx oarg Sa_types.I64
  in
  operand_text n

(* k = min(n, count), both in the u64 domain. *)
and iter_min_count ctx span n count =
  let k = operand_text (copy_operand ctx span (Reg n) Sa_types.U64) in
  let lt = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" lt k count);
  let l_keep = fresh_label ctx "ITER_MIN_KEEP" in
  let l_clamp = fresh_label ctx "ITER_MIN_CLAMP" in
  let l_end = fresh_label ctx "ITER_MIN_END" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" lt l_keep l_clamp);
  emit_label ctx l_clamp;
  emit ctx (Printf.sprintf "%s = add %s, 0" k count);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  emit_label ctx l_keep;
  emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  emit_label ctx l_end;
  k

and iter_skip ctx env (e : expr) src arg =
  let n = iter_count_arg ctx env arg in
  let vhome = iter_desc_load ctx src 0 "ptr" in
  let first = iter_desc_load ctx src 8 "i64" in
  let count = iter_desc_load ctx src 16 "u64" in
  let step = iter_desc_load ctx src 24 "i64" in
  let k = iter_min_count ctx e.espan n count in
  let adj = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %s" adj k step);
  let nfirst = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, %s" nfirst first adj);
  let ncount = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = sub %s, %s" ncount count k);
  let desc = iter_desc_alloc ctx in
  iter_desc_store ctx desc vhome nfirst ncount step;
  desc

and iter_take ctx env (e : expr) src arg =
  let n = iter_count_arg ctx env arg in
  let vhome = iter_desc_load ctx src 0 "ptr" in
  let first = iter_desc_load ctx src 8 "i64" in
  let count = iter_desc_load ctx src 16 "u64" in
  let step = iter_desc_load ctx src 24 "i64" in
  let ncount = iter_min_count ctx e.espan n count in
  let desc = iter_desc_alloc ctx in
  iter_desc_store ctx desc vhome first ncount step;
  desc

and iter_count ctx (e : expr) src : operand * ty =
  let count = iter_desc_load ctx src 16 "u64" in
  (wrap ctx e.espan (Reg count) Sa_types.I32, Prim Sa_types.I32)

and iter_sum ctx (e : expr) src elem : operand * ty =
  let stride = vec_elem_stride ctx e.espan elem in
  let (wide, t) =
    match elem with
    | Prim t when is_integer_ty t ->
        ((if is_signed_ty t then Sa_types.I64 else Sa_types.U64), t)
    | _ ->
        err e.espan
          (Printf.sprintf
             "iterator sum needs integer elements in sla unit 20, \
              not %s"
             (ty_name elem))
  in
  let vhome = iter_desc_load ctx src 0 "ptr" in
  let buf = vec_load_buf ctx vhome in
  let first = iter_desc_load ctx src 8 "i64" in
  let count = iter_desc_load ctx src 16 "u64" in
  let step = iter_desc_load ctx src 24 "i64" in
  (* Accumulate in the wide slot type (elements are stored as
     canonical extended 8-byte words) and wrap once at the
     end; modular addition makes this equal to wrapping at
     the element width. *)
  let acc = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as %s" acc (prim_name wide));
  let i = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as u64" i);
  let l_cond = fresh_label ctx "ISUM_COND" in
  let l_body = fresh_label ctx "ISUM_BODY" in
  let l_end = fresh_label ctx "ISUM_END" in
  emit_label ctx l_cond;
  let more = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" more i count);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" more l_body l_end);
  emit_label ctx l_body;
  let ioff = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %s" ioff i step);
  let idx = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, %s" idx first ioff);
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off idx stride);
  let addr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" addr buf off);
  let ev = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = load %s+0 as %s" ev addr (prim_name wide));
  emit ctx (Printf.sprintf "!%s" addr);
  emit ctx (Printf.sprintf "%s = add %s, %s" acc acc ev);
  emit ctx (Printf.sprintf "%s = add %s, 1" i i);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
  emit_label ctx l_end;
  (wrap ctx e.espan (Reg acc) t, elem)

and iter_closure ctx env mname (c : expr) =
  match c.edesc with
  | Closure (params, body) -> (params, body, env)
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env c.espan env name in
      (match ty with
       | Closure_ty _ ->
           (match Hashtbl.find_opt ctx.closure_lits reg with
            | Some (params, body, denv) -> (params, body, denv)
            | None ->
                err c.espan
                  "closure binding lost its literal in sla unit 20")
       | _ ->
           err c.espan
             (Printf.sprintf
                "iterator %s argument must be a closure literal \
                 or closure binding in sla unit 20"
                mname))
  | _ ->
      err c.espan
        (Printf.sprintf
           "iterator %s argument must be a closure literal or \
            closure binding in sla unit 20"
           mname)

(* Bind an iterator closure parameter to the element at
   [addr]: primitive elements are loaded out of their 8-byte
   slot word and wrapped to the element width, string
   elements load their durable ptr+len pair, and aggregate /
   Vec elements bind to the slot address itself (a borrowed
   view; the source Vec keeps ownership). *)
and iter_bind_elem ctx (e : expr) addr elem pname denv =
  match elem with
  | Prim Sa_types.Ptr ->
      let pv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" pv addr);
      let lv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv addr);
      Hashtbl.replace ctx.str_lens pv lv;
      Hashtbl.replace ctx.str_durable pv true;
      (pname, (pv, elem, false)) :: denv
  | Prim t ->
      let wide =
        if is_signed_ty t then Sa_types.I64 else Sa_types.U64
      in
      let ev = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+0 as %s" ev addr
           (prim_name wide));
      let w = wrap ctx e.espan (Reg ev) t in
      (pname, (operand_text w, elem, false)) :: denv
  | Struct_ty _ | Enum_ty _ | Vec_ty _ ->
      (pname, (addr, elem, true)) :: denv
  | _ ->
      err e.espan
        (Printf.sprintf
           "iterator over %s elements is not in the sla \
            unit 20 subset"
           (ty_name elem))

(* Walk the remaining elements of descriptor [src] in
   iteration order, calling [body_fn] with the element slot
   address and the 0-based iteration index register.  The
   interior pointer is released before the back edge and the
   counter updates with a self-op, as in [vec_copy_loop]. *)
and iter_walk ctx (e : expr) src elem body_fn =
  let stride = vec_elem_stride ctx e.espan elem in
  let vhome = iter_desc_load ctx src 0 "ptr" in
  let buf = vec_load_buf ctx vhome in
  let first = iter_desc_load ctx src 8 "i64" in
  let count = iter_desc_load ctx src 16 "u64" in
  let step = iter_desc_load ctx src 24 "i64" in
  let i = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as u64" i);
  let l_cond = fresh_label ctx "ITERWALK_COND" in
  let l_body = fresh_label ctx "ITERWALK_BODY" in
  let l_end = fresh_label ctx "ITERWALK_END" in
  emit_label ctx l_cond;
  let more = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" more i count);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" more l_body l_end);
  emit_label ctx l_body;
  let ioff = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %s" ioff i step);
  let idx = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, %s" idx first ioff);
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off idx stride);
  let addr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" addr buf off);
  body_fn addr i;
  emit ctx (Printf.sprintf "!%s" addr);
  emit ctx (Printf.sprintf "%s = add %s, 1" i i);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
  emit_label ctx l_end

(* [find]: scan in iteration order, expanding the predicate
   closure per element; the first match is stored into a
   fresh [Option] home (tag 0 = [None] until a match). *)
and iter_find ctx env (e : expr) src elem c : operand * ty =
  let stride = vec_elem_stride ctx e.espan elem in
  let rname = opt_enum_name elem in
  let rel = enum_layout ctx e.espan rname in
  let (_, some_disc, some_fields, _) =
    List.find (fun (n, _, _, _) -> n = "Some") rel.el_variants
  in
  let payload_off =
    match some_fields with [ (_, _, off) ] -> off | _ -> 8
  in
  let (params, body, denv) = iter_closure ctx env "find" c in
  let pname =
    match params with
    | [ p ] ->
        (match p.cpty with
         | Some t when t <> elem ->
             err e.espan
               (Printf.sprintf
                  "iterator find closure parameter has type %s, \
                   expected %s"
                  (ty_name t) (ty_name elem))
         | _ -> ());
        p.cpname
    | _ ->
        err e.espan
          "iterator find takes a one-parameter closure in sla \
           unit 20"
  in
  if ctx.closure_depth >= 64 then
    err e.espan
      "closure expansion nested too deeply in sla unit 20 \
       (inline expansion limit 64)";
  ctx.closure_depth <- ctx.closure_depth + 1;
  let result_home = aggregate_alloc ctx rel.el_size in
  emit ctx (Printf.sprintf "store %s+0, 0 as i64" result_home);
  let vhome = iter_desc_load ctx src 0 "ptr" in
  let buf = vec_load_buf ctx vhome in
  let first = iter_desc_load ctx src 8 "i64" in
  let count = iter_desc_load ctx src 16 "u64" in
  let step = iter_desc_load ctx src 24 "i64" in
  let i = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as u64" i);
  let l_cond = fresh_label ctx "IFIND_COND" in
  let l_body = fresh_label ctx "IFIND_BODY" in
  let l_found = fresh_label ctx "IFIND_FOUND" in
  let l_next = fresh_label ctx "IFIND_NEXT" in
  let l_end = fresh_label ctx "IFIND_END" in
  emit_label ctx l_cond;
  let more = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" more i count);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" more l_body l_end);
  emit_label ctx l_body;
  let ioff = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %s" ioff i step);
  let idx = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, %s" idx first ioff);
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off idx stride);
  let addr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" addr buf off);
  let env' = iter_bind_elem ctx e addr elem pname denv in
  let (popnd, pty) =
    lower_expr ctx env' ~expected:(Some (Prim Sa_types.I1)) body
  in
  if pty <> Prim Sa_types.I1 then
    err body.espan
      (Printf.sprintf
         "iterator find closure returns %s; it must return \
          bool in sla unit 20"
         (ty_name pty));
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" (operand_text popnd) l_found
       l_next);
  emit_label ctx l_found;
  store_value_at ctx env' e.espan result_home payload_off elem
    { edesc = Ident pname; espan = e.espan };
  emit ctx
    (Printf.sprintf "store %s+0, %Ld as i64" result_home some_disc);
  emit ctx (Printf.sprintf "!%s" addr);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  emit_label ctx l_next;
  emit ctx (Printf.sprintf "!%s" addr);
  emit ctx (Printf.sprintf "%s = add %s, 1" i i);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
  emit_label ctx l_end;
  ctx.closure_depth <- ctx.closure_depth - 1;
  (Reg result_home, Enum_ty rname)

(* [max]: scan in iteration order keeping the greatest
   element word in an 8-byte slot (the first element seeds
   it); the result is [Some(best)] for a non-empty iterator
   and [None] otherwise.  Integer (and bool) elements only:
   ordering over strings or aggregates needs an [Ord]
   surface this subset does not model. *)
and iter_max ctx (e : expr) src elem : operand * ty =
  let (wide, t) =
    match elem with
    | Prim t when is_integer_ty t ->
        ((if is_signed_ty t then Sa_types.I64 else Sa_types.U64), t)
    | Prim Sa_types.I1 -> (Sa_types.U64, Sa_types.I1)
    | _ ->
        err e.espan
          (Printf.sprintf
             "iterator max needs integer elements in sla unit 20, \
              not %s"
             (ty_name elem))
  in
  let rname = opt_enum_name elem in
  let rel = enum_layout ctx e.espan rname in
  let (_, some_disc, some_fields, _) =
    List.find (fun (n, _, _, _) -> n = "Some") rel.el_variants
  in
  let payload_off =
    match some_fields with [ (_, _, off) ] -> off | _ -> 8
  in
  let result_home = aggregate_alloc ctx rel.el_size in
  emit ctx (Printf.sprintf "store %s+0, 0 as i64" result_home);
  let best_slot = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = stack_alloc 8" best_slot);
  emit ctx (Printf.sprintf "store %s+0, 0 as %s" best_slot (prim_name wide));
  iter_walk ctx e src elem (fun addr i ->
      let ev = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+0 as %s" ev addr
           (prim_name wide));
      let l_set = fresh_label ctx "IMAX_SET" in
      let l_cmp = fresh_label ctx "IMAX_CMP" in
      let l_next = fresh_label ctx "IMAX_NEXT" in
      let first = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, 0" first i);
      emit_terminator ctx
        (Printf.sprintf "br %s -> %s, %s" first l_set l_cmp);
      emit_label ctx l_cmp;
      let cur = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+0 as %s" cur best_slot
           (prim_name wide));
      let lt = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s, %s" lt
           (if is_signed_ty t then "slt" else "ult")
           cur ev);
      emit_terminator ctx
        (Printf.sprintf "br %s -> %s, %s" lt l_set l_next);
      emit_label ctx l_set;
      emit ctx
        (Printf.sprintf "store %s+0, %s as %s" best_slot ev
           (prim_name wide));
      emit_terminator ctx (Printf.sprintf "jmp %s" l_next);
      emit_label ctx l_next);
  let count = iter_desc_load ctx src 16 "u64" in
  let l_some = fresh_label ctx "IMAX_SOME" in
  let l_end = fresh_label ctx "IMAX_END" in
  let nz = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ne %s, 0" nz count);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" nz l_some l_end);
  emit_label ctx l_some;
  let bv = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = load %s+0 as %s" bv best_slot
       (prim_name wide));
  let w = wrap ctx e.espan (Reg bv) t in
  let env1 =
    [ ("__sla_iter_max_best", (operand_text w, elem, false)) ]
  in
  store_value_at ctx env1 e.espan result_home payload_off elem
    { edesc = Ident "__sla_iter_max_best"; espan = e.espan };
  emit ctx
    (Printf.sprintf "store %s+0, %Ld as i64" result_home some_disc);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  emit_label ctx l_end;
  (Reg result_home, Enum_ty rname)

(* [fold(init, |acc, x| body)]: the accumulator lives in a
   result slot seeded with [init]; each element rebinds the
   accumulator parameter to the slot and lowers the closure
   body back into it, so captures read the defining
   environment exactly as in [find].  A string accumulator
   keeps its ptr+len pair in a 16-byte slot, heap-copying
   non-durable results so the pair stays valid across
   iterations. *)
and iter_fold ctx env (e : expr) src elem init c : operand * ty =
  let acc_ty =
    match iter_fold_acc_ty ctx env init c elem with
    | Some t -> t
    | None ->
        err e.espan
          "cannot infer the iterator fold accumulator type in \
           sla unit 20"
  in
  let (params, body, denv) = iter_closure ctx env "fold" c in
  let (aname, xname) =
    match params with
    | [ pa; px ] ->
        (match pa.cpty with
         | Some t when t <> acc_ty ->
             err e.espan
               (Printf.sprintf
                  "iterator fold accumulator parameter has type \
                   %s, expected %s"
                  (ty_name t) (ty_name acc_ty))
         | _ -> ());
        (match px.cpty with
         | Some t when t <> elem ->
             err e.espan
               (Printf.sprintf
                  "iterator fold closure parameter has type %s, \
                   expected %s"
                  (ty_name t) (ty_name elem))
         | _ -> ());
        (pa.cpname, px.cpname)
    | _ ->
        err e.espan
          "iterator fold takes a two-parameter closure in sla \
           unit 20"
  in
  let env_chk =
    (aname, ("", acc_ty, false)) :: (xname, ("", elem, false))
    :: denv
  in
  (match static_ty ctx env_chk body with
   | Some t when t <> acc_ty ->
       err body.espan
         (Printf.sprintf
            "iterator fold closure returns %s; it must return \
             the accumulator type %s in sla unit 20"
            (ty_name t) (ty_name acc_ty))
   | _ -> ());
  if ctx.closure_depth >= 64 then
    err e.espan
      "closure expansion nested too deeply in sla unit 20 \
       (inline expansion limit 64)";
  ctx.closure_depth <- ctx.closure_depth + 1;
  let result =
    match acc_ty with
    | Prim Sa_types.Ptr ->
        let pair = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = stack_alloc 16" pair);
        let store_str (text, len_text) =
          let text =
            if Hashtbl.find_opt ctx.str_durable text = Some true
            then text
            else begin
              let hb = fresh_reg ctx in
              emit ctx (Printf.sprintf "%s = alloc %s" hb len_text);
              copy_string_into ctx hb (text, len_text);
              Hashtbl.replace ctx.str_durable hb true;
              hb
            end
          in
          emit ctx (Printf.sprintf "store %s+0, %s as ptr" pair text);
          emit ctx
            (Printf.sprintf "store %s+8, %s as u64" pair len_text)
        in
        store_str (string_operand ctx env init);
        iter_walk ctx e src elem (fun addr _i ->
            let pv = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = load %s+0 as ptr" pv pair);
            let lv = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv pair);
            Hashtbl.replace ctx.str_lens pv lv;
            Hashtbl.replace ctx.str_durable pv true;
            let env' = iter_bind_elem ctx e addr elem xname denv in
            let env'' = (aname, (pv, acc_ty, false)) :: env' in
            store_str (string_operand ctx env'' body));
        let pv = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = load %s+0 as ptr" pv pair);
        let lv = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv pair);
        Hashtbl.replace ctx.str_lens pv lv;
        Hashtbl.replace ctx.str_durable pv true;
        (Reg pv, Prim Sa_types.Ptr)
    | Prim Sa_types.Void ->
        err e.espan
          "iterator fold accumulator cannot be void in sla \
           unit 20"
    | _ ->
        let slot = make_result_slot ctx e.espan acc_ty 1 in
        let acc_bind =
          match slot with
          | `Scalar (r, t) -> (r, Prim t, false)
          | `Agg (home, ty) -> (home, ty, true)
          | `Vec (home, el) -> (home, Vec_ty el, true)
          | `Slice (home, el) -> (home, Slice_ty el, true)
          | `Array (home, el, n) -> (home, Array_ty (el, n), true)
          | `Coll (home, ty) -> (home, ty, true)
          | `Str _ | `Void ->
              err e.espan
                "internal: fold accumulator slot has no binding"
        in
        lower_block_into ctx env
          { stmts = []; tail = Some init } slot;
        iter_walk ctx e src elem (fun addr _i ->
            let env' = iter_bind_elem ctx e addr elem xname denv in
            let env'' = (aname, acc_bind) :: env' in
            lower_block_into ctx env''
              { stmts = []; tail = Some body } slot);
        result_operand slot
  in
  ctx.closure_depth <- ctx.closure_depth - 1;
  result

(* [map(|x| body)]: materialise a fresh Vec, pushing the
   closure result for each element in iteration order.
   [vec_push] materialises the body value before growing, so
   captures and element reads see the pre-push state. *)
and iter_map ctx env (e : expr) src elem c : operand * ty =
  let u =
    match opt_closure_result_ty ctx env elem c with
    | Some u -> u
    | None ->
        err e.espan
          "cannot infer the iterator map result type in sla \
           unit 20"
  in
  vec_check_elem ctx e.espan u;
  let (params, body, denv) = iter_closure ctx env "map" c in
  let pname =
    match params with
    | [ p ] ->
        (match p.cpty with
         | Some t when t <> elem ->
             err e.espan
               (Printf.sprintf
                  "iterator map closure parameter has type %s, \
                   expected %s"
                  (ty_name t) (ty_name elem))
         | _ -> ());
        p.cpname
    | _ ->
        err e.espan
          "iterator map takes a one-parameter closure in sla \
           unit 20"
  in
  if ctx.closure_depth >= 64 then
    err e.espan
      "closure expansion nested too deeply in sla unit 20 \
       (inline expansion limit 64)";
  ctx.closure_depth <- ctx.closure_depth + 1;
  let dst = vec_home_alloc ctx in
  iter_walk ctx e src elem (fun addr _i ->
      let env' = iter_bind_elem ctx e addr elem pname denv in
      ignore (vec_push ctx env' e dst u body));
  ctx.closure_depth <- ctx.closure_depth - 1;
  (Reg dst, Vec_ty u)

(* Lower a Vec-valued expression to its home register and
   element type. *)
and lower_vec_value ctx env ?expected (e : expr) : string * ty =
  match e.edesc with
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (reg, Vec_ty elem, _) -> (reg, elem)
       | Some (_, ty, _) ->
           err e.espan
             (Printf.sprintf
                "'%s' has type %s, not a Vec" name (ty_name ty))
       | None ->
           err e.espan
             (Printf.sprintf "undefined variable '%s'" name))
  | Field (base, fname) ->
      (* unit 19: a Vec field is its own Vec home at the field
         offset inside the base aggregate home, so push / index /
         len mutate and read the field in place. *)
      check_field_read ctx env e;
      let (home, bty) = aggregate_home ctx env base in
      (match bty with
       | Struct_ty sname ->
           let sl = struct_layout ctx e.espan sname in
           (match
              List.find_opt (fun (n, _, _) -> n = fname) sl.sl_fields
            with
            | Some (_, Vec_ty elem, off) -> (addr_of ctx home off, elem)
            | Some (_, fty, _) ->
                err e.espan
                  (Printf.sprintf
                     "field '%s' of struct '%s' has type %s, not a \
                      Vec"
                     fname sname (ty_name fty))
            | None ->
                err e.espan
                  (Printf.sprintf "struct '%s' has no field '%s'"
                     sname fname))
       | Enum_ty ename ->
           err e.espan
             (Printf.sprintf
                "enum '%s' values have no fields; use match to \
                 inspect them"
                ename)
       | _ ->
           err e.espan
             (Printf.sprintf
                "field access on a value of type %s; only structs \
                 have fields in sla unit 7"
                (ty_name bty)))
  | Index _ ->
      (match static_ty ctx env e with
       | Some (Vec_ty elem) ->
           let (ptr, _elem) = vec_elem_home ctx env e in
           (ptr, elem)
       | _ ->
           err e.espan
             "this index expression does not produce a Vec in \
              sla unit 8")
  | Assoc_call ("Vec", "new", _) ->
      (match expected with
       | Some elem ->
           vec_check_elem ctx e.espan elem;
           (vec_home_alloc ctx, elem)
       | None ->
           err e.espan
             "Vec::new() needs a Vec<T> type annotation at this \
              position in sla unit 8")
  | Call _ | Method_call _ | Assoc_call _ | If_expr _ | Match_expr _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (match ty with
       | Vec_ty elem -> (operand_text opnd, elem)
       | _ ->
           err e.espan
             (Printf.sprintf
                "expected a Vec value, got %s" (ty_name ty)))
  | _ ->
      err e.espan
        "expected a Vec value (a Vec variable, a nested Vec \
         element, a call, or a value branch) in sla unit 8"

(* Bounds-checked Vec element address.  Emits the [ult] check
   against the runtime length and branches to the hit body
   (element pointer returned) or [l_miss]; the caller emits
   the miss body (panic 32 for reads, 87 for writes). *)
and vec_index_addr ?(code = 32) ctx env home elem (idx : expr) =
  let stride = vec_elem_stride ctx idx.espan elem in
  let (oix, tix) =
    lower_expr ctx env ~expected:(Some (Prim Sa_types.I64)) idx
  in
  (match tix with
   | Prim t when is_integer_ty t -> ()
   | _ -> err idx.espan "Vec index must be an integer");
  let ix =
    match tix with
    | Prim t ->
        ensure_reg ctx (convert ctx idx.espan oix t Sa_types.I64)
          Sa_types.I64
    | _ -> ensure_reg ctx oix Sa_types.I64
  in
  if vec_outline_on then begin
    if not (Hashtbl.mem vidx_used (code, stride)) then begin
      Hashtbl.replace vidx_used (code, stride) ();
      vidx_order := (code, stride) :: !vidx_order
    end;
    let ptr = fresh_reg ctx in
    emit ctx
      (Printf.sprintf "%s = call @__sla_vidx%d_%d(%s, %s)" ptr code stride home
         (operand_text ix));
    Hashtbl.replace ctx.addr_canon ptr
      ("B(" ^ vec_canon ctx home ^ ")+dyn");
    (ptr, fresh_label ctx "VIDX_MISS")
  end else
  let len = vec_load_len ctx home in
  let inb = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = ult %s, %s" inb (operand_text ix) len);
  let l_hit = fresh_label ctx "VIDX_HIT" in
  let l_miss = fresh_label ctx "VIDX_MISS" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" inb l_hit l_miss);
  emit_label ctx l_hit;
  let buf = vec_load_buf ctx home in
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off (operand_text ix) stride);
  let ptr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" ptr buf off);
  Hashtbl.replace ctx.addr_canon ptr (vec_canon ctx buf ^ "+dyn");
  (ptr, l_miss)

(* Element home of a Vec index expression (for struct/enum/Vec
   elements): bounds-checked, out-of-bounds panics 32. *)
and vec_elem_home ctx env (e : expr) : string * ty =
  match e.edesc with
  | Index (target, idx) ->
      (match static_ty ctx env target with
       | Some (Vec_ty elem) ->
           let (home, _elem) = lower_vec_value ctx env target in
           let (ptr, l_miss) = vec_index_addr ctx env home elem idx in
           let l_end = fresh_label ctx "VIDX_END" in
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_miss;
           emit_terminator ctx "panic(32)";
           emit_label ctx l_end;
           (ptr, elem)
       | _ -> err e.espan "internal: vec element home of a non-Vec index")
  | _ -> err e.espan "internal: vec element home of a non-index"

and lower_vec_index_read ctx env (e : expr) target idx elem
    : operand * ty =
  match elem with
  | Prim Sa_types.Ptr ->
      (* String element (unit 20 slice C): load the ptr+len
         pair into result slots, mirroring the array string
         read; stored elements are durable. *)
      let (home, _elem) = lower_vec_value ctx env target in
      let result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as ptr" result);
      let len_result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" len_result);
      let (ptr, l_miss) = vec_index_addr ctx env home elem idx in
      let v = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" v ptr);
      emit ctx (Printf.sprintf "%s = %s" result v);
      let lv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv ptr);
      emit ctx (Printf.sprintf "%s = %s" len_result lv);
      let l_end = fresh_label ctx "VIDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      emit_terminator ctx "panic(32)";
      emit_label ctx l_end;
      Hashtbl.replace ctx.str_lens result len_result;
      Hashtbl.replace ctx.str_durable result true;
      (Reg result, Prim Sa_types.Ptr)
  | Prim t ->
      let (home, _elem) = lower_vec_value ctx env target in
      let result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as %s" result (prim_name t));
      let (ptr, l_miss) = vec_index_addr ctx env home elem idx in
      let v = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as %s" v ptr (prim_name t));
      let cv = copy_operand ctx e.espan (Reg v) t in
      emit ctx (Printf.sprintf "%s = %s" result (operand_text cv));
      let l_end = fresh_label ctx "VIDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      (* Vec index reads trap out of bounds (referee
         [genVecIndexRead] panic(32)), unlike fixed arrays. *)
      emit_terminator ctx "panic(32)";
      emit_label ctx l_end;
      (Reg result, Prim t)
  | Struct_ty _ | Enum_ty _ | Vec_ty _ ->
      let (ptr, _elem) = vec_elem_home ctx env e in
      (Reg ptr, elem)
  | Slice_ty _ ->
      (* Slice element: load the ptr+len pair into result
         slots, mirroring the string element read. *)
      let (home, _elem) = lower_vec_value ctx env target in
      let result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as ptr" result);
      let len_result = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" len_result);
      let (ptr, l_miss) = vec_index_addr ctx env home elem idx in
      let v = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" v ptr);
      emit ctx (Printf.sprintf "%s = %s" result v);
      let lv = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv ptr);
      emit ctx (Printf.sprintf "%s = %s" len_result lv);
      let l_end = fresh_label ctx "VIDX_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      emit_terminator ctx "panic(32)";
      emit_label ctx l_end;
      Hashtbl.replace ctx.str_lens result len_result;
      Hashtbl.replace ctx.str_durable result true;
      (Reg result, elem)
  | Ref_ty _ ->
      err e.espan
        "Vec of references is not in the sla unit 21 subset \
         (references cannot be stored)"
  | Raw_ptr ->
      err e.espan
        "Vec<ptr> is not in the sla unit 20 subset (raw ptr \
         elements are a later slice)"
  | Array_ty _ ->
      err e.espan "Vec of fixed arrays is not in the sla unit 8 subset"
  | Map_ty _ | Set_ty _ ->
      err e.espan "Vec of maps/sets is not in the sla unit 10 subset"
  | Closure_ty _ ->
      err e.espan
        "Vec of closures is not in the sla unit 12 subset \
         (closures cannot be stored)"
  | Iter_ty _ ->
      err e.espan
        "Vec of iterators is not in the sla unit 20 subset \
         (iterators cannot be stored)"
  | Box_ty _ | Refcell_ty _ ->
      err e.espan
        "Vec of Box/RefCell is not in the sla unit 21 subset \
         (Box/RefCell elements are a later slice)"
  | Ty_var _ | Generic_ty _ -> err e.espan "internal: generic type was not monomorphized"

(* [v.push(x)]: the argument is materialised first (it may
   read [v] itself), then the buffer grows if full, then the
   element stores and the length increments. *)
and vec_push ctx env (e : expr) home elem arg : operand * ty =
  let stride = vec_elem_stride ctx e.espan elem in
  (* Materialise the argument first: it may read (or pop)
     this very Vec, so its evaluation must precede the
     length load and the grow.  The returned closure stores
     the materialised value at a given address. *)
  let store_materialised : string -> unit =
    match elem with
    | Prim Sa_types.Ptr ->
        (* String element (unit 20 slice C): materialise the
           ptr+len pair first; a frame-local buffer is copied
           to the heap so the stored element is durable, like
           a string array element store. *)
        let (text, len_text) = string_operand ctx env arg in
        (* Unit 20 slice C fix: a vec push moves a non-copy-like
           element into the container, so an owned String
           binding pushed once is moved; a second push of the
           same binding is a referee [UseAfterMove]
           (test_error_push_element_reuse).  [string_operand]
           already rejected an already-moved binding above;
           record the move here, mirroring the by-value call
           argument accounting.  Literal const operands are
           shared and never move ([mark_string_moved] guards
           them), and borrow parameters are not transfers. *)
        (match arg.edesc with
         | Ident name ->
             mark_string_moved ctx name text
               "by the vec push into the container (push moves \
                an owned String element)"
         | _ -> ());
        let text =
          if Hashtbl.find_opt ctx.str_durable text = Some true then text
          else begin
            let hb = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = alloc %s" hb len_text);
            copy_string_into ctx hb (text, len_text);
            Hashtbl.replace ctx.str_durable hb true;
            hb
          end
        in
        fun addr ->
          emit ctx
            (Printf.sprintf "store %s+0, %s as ptr" addr text);
          emit ctx
            (Printf.sprintf "store %s+8, %s as u64" addr len_text)
    | Prim t ->
        let (opnd, ty) =
          lower_expr ctx env ~expected:(Some (Prim t)) arg
        in
        let opnd = coerce ctx arg.espan opnd ty (Prim t) in
        (* Store the canonical 8-byte slot word: narrow
           signed elements sign-extend, unsigned/bool
           zero-extend (referee slot caliber). *)
        let wide =
          if is_signed_ty t then Sa_types.I64 else Sa_types.U64
        in
        let v =
          if t = Sa_types.I1 then opnd
          else convert ctx arg.espan opnd t wide
        in
        fun addr ->
          emit ctx
            (Printf.sprintf "store %s+0, %s as %s" addr
               (operand_text v) (prim_name wide))
    | Struct_ty _ | Enum_ty _ ->
        let (src, sty, fresh) = aggregate_home_mv ctx env arg in
        if sty <> elem then
          err arg.espan
            (Printf.sprintf
               "push argument has type %s, expected %s"
               (ty_name sty) (ty_name elem));
        (* hark sla-size phase 2: the staging copy [tmp] (it
           guards against [src] aliasing the pushed Vec's own
           buffer across a grow) is dead after the store, so the
           store moves it; a fresh temporary [src] is its own
           staging home. *)
        if fresh then begin
          move_count "push_src";
          (fun addr -> move_aggregate ctx arg.espan "push" addr src elem)
        end else begin
          let tmp =
            aggregate_alloc ctx (aggregate_size ctx arg.espan elem)
          in
          copy_aggregate ctx arg.espan tmp src elem;
          if move_on then
            (fun addr -> move_aggregate ctx arg.espan "push" addr tmp elem)
          else (fun addr -> copy_aggregate ctx arg.espan addr tmp elem)
        end
    | Vec_ty inner ->
        let (src, selem, fresh) = lower_vec_value_mv ctx env ~expected:inner arg in
        if Vec_ty selem <> elem then
          err arg.espan
            (Printf.sprintf
               "push argument has type %s, expected %s"
               (ty_name (Vec_ty selem)) (ty_name elem));
        if fresh then begin
          move_count "push_src_vec";
          (fun addr -> move_home ctx "push_vec" addr src 32)
        end else begin
          let tmp = vec_home_alloc ctx in
          vec_copy_into ctx arg.espan tmp src inner;
          if move_on then (fun addr -> move_home ctx "push_vec" addr tmp 32)
          else (fun addr -> vec_copy_into ctx arg.espan addr tmp inner)
        end
    | Slice_ty inner ->
        (* Slice element: materialise the pair first; a
           frame-local view is heap-copied so the stored
           element cannot dangle, like a string element. *)
        let (ptr, len, eelem) = slice_pair ctx env arg in
        if eelem <> inner then
          err arg.espan
            (Printf.sprintf
               "push argument has type %s, expected %s"
               (ty_name (Slice_ty eelem)) (ty_name elem));
        let ptr = slice_heap_copy ctx arg.espan ptr len inner in
        fun addr ->
          emit ctx
            (Printf.sprintf "store %s+0, %s as ptr" addr ptr);
          emit ctx
            (Printf.sprintf "store %s+8, %s as u64" addr len)
    | Ref_ty _ ->
        err arg.espan
          "Vec of references is not in the sla unit 21 subset \
           (references cannot be stored)"
    | Raw_ptr ->
        err arg.espan
          "Vec<ptr> is not in the sla unit 20 subset (raw ptr \
           elements are a later slice)"
    | Array_ty _ ->
        err arg.espan "Vec of fixed arrays is not in the sla unit 8 subset"
    | Map_ty _ | Set_ty _ ->
        err arg.espan "Vec of maps/sets is not in the sla unit 10 subset"
    | Closure_ty _ ->
        err arg.espan
          "Vec of closures is not in the sla unit 12 subset \
           (closures cannot be stored)"
    | Iter_ty _ ->
        err arg.espan
          "Vec of iterators is not in the sla unit 20 subset \
           (iterators cannot be stored)"
    | Box_ty _ | Refcell_ty _ ->
        err arg.espan
          "Vec of Box/RefCell is not in the sla unit 21 subset \
           (Box/RefCell elements are a later slice)"
    | Ty_var _ | Generic_ty _ -> err arg.espan "internal: generic type was not monomorphized"
  in
  (* Grow if full: new capacity is max(4, 2*cap). *)
  let word_grow0 =
    memcpy_on
    && (memcpy_elem_ok elem
        || (move_on
            && (match elem with
                | Struct_ty _ | Enum_ty _ | Vec_ty _ -> stride mod 8 = 0
                | _ -> false)))
  in
  if vec_outline_on && vgrow_on && word_grow0 then begin
    move_count "vpush_call";
    vgrow_used := true;
    if not (Hashtbl.mem vpush_used stride) then begin
      Hashtbl.replace vpush_used stride ();
      vpush_order := stride :: !vpush_order
    end;
    let addr = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = call @__sla_vpush_%d(%s)" addr stride home);
    store_materialised addr;
    (Imm "0", Prim Sa_types.Void)
  end else
  let len = vec_load_len ctx home in
  let cap = vec_load_cap ctx home in
  let full = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = eq %s, %s" full len cap);
  let l_grow = fresh_label ctx "VPUSH_GROW" in
  let l_store = fresh_label ctx "VPUSH_STORE" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" full l_grow l_store);
  emit_label ctx l_grow;
  let word_grow =
    memcpy_on
    && (memcpy_elem_ok elem
        || (move_on
            && (match elem with
                | Struct_ty _ | Enum_ty _ | Vec_ty _ -> stride mod 8 = 0
                | _ -> false)))
  in
  if vgrow_on && word_grow then begin
    (* hark sla-size phase 3b: the whole word-copy grow is one
       call to the shared [__sla_vgrow] (same capacity rule,
       alloc, memcpy, release of the old buffer through a
       fresh home load, stores).  The inline grow's release
       of the old buffer is not a real free on the ASM route
       (checked: no free call in any inline grow block), so
       no free is lost there. *)
    move_count "vgrow_call";
    vgrow_used := true;
    emit ctx (Printf.sprintf "call @__sla_vgrow(%s, %d)" home stride);
    emit_terminator ctx (Printf.sprintf "jmp %s" l_store)
  end else begin
  let newcap = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 4 as u64" newcap);
  let cap0 = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = eq %s, 0" cap0 cap);
  let l_cap4 = fresh_label ctx "VPUSH_CAP4" in
  let l_cap2 = fresh_label ctx "VPUSH_CAP2" in
  let l_capdone = fresh_label ctx "VPUSH_CAPDONE" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" cap0 l_cap4 l_cap2);
  emit_label ctx l_cap2;
  emit ctx (Printf.sprintf "%s = mul %s, 2" newcap cap);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_capdone);
  emit_label ctx l_cap4;
  emit_terminator ctx (Printf.sprintf "jmp %s" l_capdone);
  emit_label ctx l_capdone;
  let bytes = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" bytes newcap stride);
  (* Unit 21 S4b-3 route A: the grow allocates into one of
     two root registers owned by this push site, chosen by
     the home's current root index (+24): if the current
     generation is this site's first root, grow into the
     second, else into the first.  A single root would be
     overwritten by its own next [alloc] before the
     previous generation could be freed through it; the
     ping-pong pair keeps the previous generation's root
     intact until the grow releases it.  A home with no
     registered roots yet (a Vec parameter: its +24 index
     belongs to the caller's frame) grows into the first
     root and keeps the old load-and-release fallback for
     the buffer it replaces. *)
  let known = vec_roots_of ctx home <> [] in
  let root_a = fresh_reg ctx in
  let idx_a = vec_root_add ctx home root_a in
  Hashtbl.replace ctx.addr_canon root_a
    ("B(" ^ vec_canon ctx home ^ ")");
  let oldbuf = vec_load_buf ctx home in
  let grow_move =
    move_on
    && (match elem with
        | Struct_ty _ | Enum_ty _ | Vec_ty _ -> stride mod 8 = 0
        | _ -> false)
  in
  let grow_into root idx =
    emit ctx (Printf.sprintf "%s = alloc %s" root bytes);
    if memcpy_on && (grow_move || memcpy_elem_ok elem) then begin
      move_count "grow_memcpy";
      let nbytes = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = mul %s, %d" nbytes len stride);
      emit ctx (Printf.sprintf "memcpy %s, %s, %s" root oldbuf nbytes)
    end else
    if grow_move then begin
      (* hark sla-size phase 2: the old buffer dies with the
         grow, so its elements move (word copy of len*stride
         bytes) instead of a deep copy plus duplicate release. *)
      move_count "grow";
      let nbytes = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = mul %s, %d" nbytes len stride);
      let wi = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" wi);
      let l_c = fresh_label ctx "VGROW_MV_COND" in
      let l_b = fresh_label ctx "VGROW_MV_BODY" in
      let l_e = fresh_label ctx "VGROW_MV_END" in
      emit_label ctx l_c;
      let more = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ult %s, %s" more wi nbytes);
      emit_terminator ctx (Printf.sprintf "br %s -> %s, %s" more l_b l_e);
      emit_label ctx l_b;
      let sp = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ptr_add %s, %s" sp oldbuf wi);
      Hashtbl.replace ctx.addr_canon sp (vec_canon ctx oldbuf ^ "+dyn");
      let dp = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ptr_add %s, %s" dp root wi);
      Hashtbl.replace ctx.addr_canon dp (vec_canon ctx root ^ "+dyn");
      let w = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as u64" w sp);
      emit ctx (Printf.sprintf "store %s+0, %s as u64" dp w);
      emit ctx (Printf.sprintf "^%s" sp);
      emit ctx (Printf.sprintf "^%s" dp);
      emit ctx (Printf.sprintf "%s = add %s, 8" wi wi);
      emit_terminator ctx (Printf.sprintf "jmp %s" l_c);
      emit_label ctx l_e
    end else
    vec_copy_loop ctx e.espan root oldbuf len elem;
    (* unit 21 S4b-3: the grow copy duplicates every element
       into [root], so the old buffer is dead here.  Release
       exactly the interiors the copy duplicated (Vec
       buffers, via [release_dup_at]: Box/RefCell blocks are
       shared by the byte copy and stay owned by the new
       slots), then free the old buffer through its root,
       so repeated growth leaks no generation. *)
    (* seg80 frontend cleanup (muse 69251): when the
       element has no dup-releasable interior the copy
       duplicated nothing releasable, so the per-element
       loop is skipped and only the old buffer root
       release below remains.  When the loop is kept, the
       interior slot pointer is settled with a move
       ([^gslot]) instead of a release, as in
       [release_at]'s Vec branch. *)
    if (not grow_move) && has_dup_releasable_interior ctx elem then begin
      let gi = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" gi);
      let l_gcond = fresh_label ctx "VGROW_REL_COND" in
      let l_gbody = fresh_label ctx "VGROW_REL_BODY" in
      let l_gend = fresh_label ctx "VGROW_REL_END" in
      emit_label ctx l_gcond;
      let gmore = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ult %s, %s" gmore gi len);
      emit_terminator ctx
        (Printf.sprintf "br %s -> %s, %s" gmore l_gbody l_gend);
      emit_label ctx l_gbody;
      let goff = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = mul %s, %d" goff gi stride);
      let gslot = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ptr_add %s, %s" gslot oldbuf goff);
      Hashtbl.replace ctx.addr_canon gslot
        (vec_canon ctx oldbuf ^ "+dyn");
      release_dup_at ctx gslot elem;
      emit ctx (Printf.sprintf "^%s" gslot);
      emit ctx (Printf.sprintf "%s = add %s, 1" gi gi);
      emit_terminator ctx (Printf.sprintf "jmp %s" l_gcond);
      emit_label ctx l_gend
    end;
    if known then
      vec_release_current_root ctx home oldbuf ~except:(Some root)
    else emit ctx (Printf.sprintf "!%s" oldbuf);
    emit ctx (Printf.sprintf "store %s+0, %s as ptr" home root);
    emit ctx (Printf.sprintf "store %s+16, %s as u64" home newcap);
    vec_store_root_idx ctx home idx;
    emit_terminator ctx (Printf.sprintf "jmp %s" l_store)
  in
  let l_grow_a = fresh_label ctx "VPUSH_GROWA" in
  let root_b = fresh_reg ctx in
  if known then begin
    let idx_b = vec_root_add ctx home root_b in
    Hashtbl.replace ctx.addr_canon root_b
      ("B(" ^ vec_canon ctx home ^ ")");
    let l_grow_b = fresh_label ctx "VPUSH_GROWB" in
    let p = vec_load_field ctx home 24 "u64" in
    let use_b = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = eq %s, %d" use_b p idx_a);
    emit_terminator ctx
      (Printf.sprintf "br %s -> %s, %s" use_b l_grow_b l_grow_a);
    emit_label ctx l_grow_a;
    grow_into root_a idx_a;
    emit_label ctx l_grow_b;
    grow_into root_b idx_b
  end else begin
    emit_terminator ctx (Printf.sprintf "jmp %s" l_grow_a);
    emit_label ctx l_grow_a;
    grow_into root_a idx_a
  end;
  end;
  emit_label ctx l_store;
  let buf = vec_load_buf ctx home in
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off len stride);
  let addr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" addr buf off);
  store_materialised addr;
  let newlen = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, 1" newlen len);
  emit ctx (Printf.sprintf "store %s+8, %s as u64" home newlen);
  (Imm "0", Prim Sa_types.Void)

(* Fused [v.pop().unwrap()]: decrement the length and copy
   the last element out; an empty Vec panics 17 (the
   referee's OPTION_UNWRAP panic). *)
and vec_pop_unwrap ctx _env (e : expr) home elem : operand * ty =
  let stride = vec_elem_stride ctx e.espan elem in
  let len = vec_load_len ctx home in
  let empty = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = eq %s, 0" empty len);
  let l_none = fresh_label ctx "VPOP_NONE" in
  let l_some = fresh_label ctx "VPOP_SOME" in
  let l_end = fresh_label ctx "VPOP_END" in
  let result_home =
    match elem with
    | Prim _ -> None
    | Struct_ty _ | Enum_ty _ ->
        Some (aggregate_alloc ctx (aggregate_size ctx e.espan elem))
    | Vec_ty _ -> Some (vec_home_alloc ctx)
    | Slice_ty _ -> None (* pair result slots below *)
    | Ref_ty _ ->
        err e.espan
          "Vec of references is not in the sla unit 21 subset \
           (references cannot be stored)"
    | Raw_ptr ->
        err e.espan
          "Vec<ptr> is not in the sla unit 20 subset (raw ptr \
           elements are a later slice)"
    | Array_ty _ ->
        err e.espan "Vec of fixed arrays is not in the sla unit 8 subset"
    | Map_ty _ | Set_ty _ ->
        err e.espan "Vec of maps/sets is not in the sla unit 10 subset"
    | Closure_ty _ ->
        err e.espan
          "Vec of closures is not in the sla unit 12 subset \
           (closures cannot be stored)"
    | Iter_ty _ ->
        err e.espan
          "Vec of iterators is not in the sla unit 20 subset \
           (iterators cannot be stored)"
    | Box_ty _ | Refcell_ty _ ->
        err e.espan
          "Vec of Box/RefCell is not in the sla unit 21 subset \
           (Box/RefCell elements are a later slice)"
    | Ty_var _ | Generic_ty _ -> err e.espan "internal: generic type was not monomorphized"
  in
  let result_slot =
    match elem with
    | Prim t ->
        let r = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as %s" r (prim_name t));
        Some r
    | Slice_ty _ ->
        let r = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as ptr" r);
        Some r
    | _ -> None
  in
  (* String elements (unit 20 slice C) also carry a length
     slot beside the pointer result. *)
  let result_len_slot =
    match elem with
    | Prim Sa_types.Ptr | Slice_ty _ ->
        let r = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as u64" r);
        Some r
    | _ -> None
  in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" empty l_none l_some);
  emit_label ctx l_some;
  let newlen = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = sub %s, 1" newlen len);
  emit ctx (Printf.sprintf "store %s+8, %s as u64" home newlen);
  let buf = vec_load_buf ctx home in
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off newlen stride);
  let addr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" addr buf off);
  (match (elem, result_slot, result_home) with
   | Prim Sa_types.Ptr, Some slot, _ ->
       let v = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+0 as ptr" v addr);
       emit ctx (Printf.sprintf "%s = %s" slot v);
       (match result_len_slot with
        | Some lslot ->
            let lv = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv addr);
            emit ctx (Printf.sprintf "%s = %s" lslot lv)
        | None -> ())
   | Prim t, Some slot, _ ->
       let v = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+0 as %s" v addr (prim_name t));
       let cv = copy_operand ctx e.espan (Reg v) t in
       emit ctx (Printf.sprintf "%s = %s" slot (operand_text cv))
   | Slice_ty _, Some slot, _ ->
       let v = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+0 as ptr" v addr);
       emit ctx (Printf.sprintf "%s = %s" slot v);
       (match result_len_slot with
        | Some lslot ->
            let lv = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv addr);
            emit ctx (Printf.sprintf "%s = %s" lslot lv)
        | None -> ())
   | (Struct_ty _ | Enum_ty _), _, Some dst ->
       copy_aggregate ctx e.espan dst addr elem
   | Vec_ty inner, _, Some dst -> vec_copy_into ctx e.espan dst addr inner
   | _ -> err e.espan "internal: vec pop result shape");
  emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  emit_label ctx l_none;
  emit_terminator ctx "panic(17)";
  emit_label ctx l_end;
  (match (result_slot, result_len_slot) with
   | Some slot, Some lslot ->
       Hashtbl.replace ctx.str_lens slot lslot;
       Hashtbl.replace ctx.str_durable slot true
   | _ -> ());
  match (elem, result_slot, result_home) with
  | Prim t, Some slot, _ -> (Reg slot, Prim t)
  | Slice_ty _, Some slot, _ -> (Reg slot, elem)
  | _, _, Some dst -> (Reg dst, elem)
  | _ -> err e.espan "internal: vec pop result shape"

(* [v.remove(i)] (unit 19): copy element [i] out, shift the
   tail one slot forward, decrement the length; an
   out-of-bounds index panics 86 (the referee VEC_REMOVE
   miss branch, codegen.zig:25316-25323).  The copy-out
   happens before the shift overwrites slot [i]. *)
and vec_remove ctx env (e : expr) home elem idx : operand * ty =
  let stride = vec_elem_stride ctx e.espan elem in
  let (oix, tix) =
    lower_expr ctx env ~expected:(Some (Prim Sa_types.I64)) idx
  in
  (match tix with
   | Prim t when is_integer_ty t -> ()
   | _ -> err idx.espan "Vec.remove index must be an integer");
  let ix =
    match tix with
    | Prim t ->
        ensure_reg ctx (convert ctx idx.espan oix t Sa_types.I64)
          Sa_types.I64
    | _ -> ensure_reg ctx oix Sa_types.I64
  in
  let result_home =
    match elem with
    | Prim _ -> None
    | Struct_ty _ | Enum_ty _ ->
        Some (aggregate_alloc ctx (aggregate_size ctx e.espan elem))
    | Vec_ty _ -> Some (vec_home_alloc ctx)
    | Slice_ty _ -> None (* pair result slots below *)
    | Ref_ty _ ->
        err e.espan
          "Vec of references is not in the sla unit 21 subset \
           (references cannot be stored)"
    | Raw_ptr ->
        err e.espan
          "Vec<ptr> is not in the sla unit 20 subset (raw ptr \
           elements are a later slice)"
    | Array_ty _ ->
        err e.espan "Vec of fixed arrays is not in the sla unit 8 subset"
    | Map_ty _ | Set_ty _ ->
        err e.espan "Vec of maps/sets is not in the sla unit 10 subset"
    | Closure_ty _ ->
        err e.espan
          "Vec of closures is not in the sla unit 12 subset \
           (closures cannot be stored)"
    | Iter_ty _ ->
        err e.espan
          "Vec of iterators is not in the sla unit 20 subset \
           (iterators cannot be stored)"
    | Box_ty _ | Refcell_ty _ ->
        err e.espan
          "Vec of Box/RefCell is not in the sla unit 21 subset \
           (Box/RefCell elements are a later slice)"
    | Ty_var _ | Generic_ty _ -> err e.espan "internal: generic type was not monomorphized"
  in
  let result_slot =
    match elem with
    | Prim t ->
        let r = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as %s" r (prim_name t));
        Some r
    | Slice_ty _ ->
        let r = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as ptr" r);
        Some r
    | _ -> None
  in
  let result_len_slot =
    match elem with
    | Prim Sa_types.Ptr | Slice_ty _ ->
        let r = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as u64" r);
        Some r
    | _ -> None
  in
  let len = vec_load_len ctx home in
  let inb = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = ult %s, %s" inb (operand_text ix) len);
  let l_hit = fresh_label ctx "VRM_HIT" in
  let l_miss = fresh_label ctx "VRM_MISS" in
  let l_end = fresh_label ctx "VRM_END" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" inb l_hit l_miss);
  emit_label ctx l_hit;
  let buf = vec_load_buf ctx home in
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off (operand_text ix) stride);
  let addr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" addr buf off);
  (match (elem, result_slot, result_home) with
   | Prim Sa_types.Ptr, Some slot, _ ->
       let v = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+0 as ptr" v addr);
       emit ctx (Printf.sprintf "%s = %s" slot v);
       (match result_len_slot with
        | Some lslot ->
            let lv = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv addr);
            emit ctx (Printf.sprintf "%s = %s" lslot lv)
        | None -> ())
   | Prim t, Some slot, _ ->
       let v = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+0 as %s" v addr (prim_name t));
       let cv = copy_operand ctx e.espan (Reg v) t in
       emit ctx (Printf.sprintf "%s = %s" slot (operand_text cv))
   | Slice_ty _, Some slot, _ ->
       let v = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+0 as ptr" v addr);
       emit ctx (Printf.sprintf "%s = %s" slot v);
       (match result_len_slot with
        | Some lslot ->
            let lv = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = load %s+8 as u64" lv addr);
            emit ctx (Printf.sprintf "%s = %s" lslot lv)
        | None -> ())
   | (Struct_ty _ | Enum_ty _), _, Some dst ->
       copy_aggregate ctx e.espan dst addr elem
   | Vec_ty inner, _, Some dst -> vec_copy_into ctx e.espan dst addr inner
   | _ -> err e.espan "internal: vec remove result shape");
  emit ctx (Printf.sprintf "!%s" addr);
  (* Shift the tail forward: for i in ix..len-1, elem[i] = elem[i+1]. *)
  let i = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = %s" i (operand_text ix));
  let l_cond = fresh_label ctx "VRM_COND" in
  let l_body = fresh_label ctx "VRM_BODY" in
  let l_done = fresh_label ctx "VRM_DONE" in
  emit_label ctx l_cond;
  let next = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, 1" next i);
  let more = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" more next len);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" more l_body l_done);
  emit_label ctx l_body;
  let doff = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" doff i stride);
  let dp = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" dp buf doff);
  let soff = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" soff next stride);
  let sp = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" sp buf soff);
  vec_copy_elem ctx e.espan dp sp elem;
  emit ctx (Printf.sprintf "!%s" sp);
  emit ctx (Printf.sprintf "!%s" dp);
  emit ctx (Printf.sprintf "%s = add %s, 1" i i);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
  emit_label ctx l_done;
  let newlen = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = sub %s, 1" newlen len);
  emit ctx (Printf.sprintf "store %s+8, %s as u64" home newlen);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  emit_label ctx l_miss;
  emit_terminator ctx "panic(86)";
  emit_label ctx l_end;
  (match (result_slot, result_len_slot) with
   | Some slot, Some lslot ->
       Hashtbl.replace ctx.str_lens slot lslot;
       Hashtbl.replace ctx.str_durable slot true
   | _ -> ());
  match (elem, result_slot, result_home) with
  | Prim t, Some slot, _ -> (Reg slot, Prim t)
  | Slice_ty _, Some slot, _ -> (Reg slot, elem)
  | _, _, Some dst -> (Reg dst, elem)
  | _ -> err e.espan "internal: vec remove result shape"

(* ---- Maps and sets (unit 10) ----

   A [HashMap<K, i32>] / [BTreeMap<K, i32>] / [HashSet<K>] /
   [BTreeSet<K>] value reuses the Vec home shape: a
   [stack_alloc] home of 24 bytes (buffer pointer at +0,
   length (u64) at +8, capacity (u64) at +16) over a heap
   entry buffer.  Entries are stored in insertion order and
   found by linear scan; no iteration surface is exposed, so
   the referee's hash/B-tree orderings are unobservable in
   this subset.  Entry layouts: [str -> i32] is key ptr +0,
   key len +8, value +16 (stride 24); [i32 -> i32] is key
   +0, value +4 (stride 8); a [str] set entry is ptr +0,
   len +8 (stride 16); an [i32] set entry is the key at +0
   (stride 8).  String keys are copied into fresh heap
   allocations on insert, so a stored key never aliases the
   caller's buffer; string-key comparison goes through the
   [__sla_str_eq] helper.  Maps and sets have value
   semantics at every binding boundary (deep copy), like
   Vecs.  Referee semantics pinned from the corpus and
   [codegen.zig] ([MAP_TRY_GET] / [MAP_INSERT]): [get] on a
   missing key is [None] (no trap), [insert] overwrites an
   existing key without changing the length, set [insert]
   deduplicates, and B-tree [i32] keys are a loud referee
   gate (gaps #30/#16), mirrored here at key-type
   resolution.  The [Option] returned by [get] is not
   modelled as a value: only the fused
   [get(k).copied().unwrap_or_default()] / [.unwrap_or(v)]
   chains lower, mirroring [pop().unwrap()]. *)

and coll_stride is_map = function
  | Str_key -> if is_map then 24 else 16
  | I32_key -> 8

(* The key type a key expression carries, before lowering:
   string-typed expressions give [Str_key], [i32] integer
   expressions and bare integer literals give [I32_key]. *)
and coll_key_of_expr ctx env (e : expr) : coll_key =
  match e.edesc with
  | Int_lit (_, Some Sa_types.I32) | Int_lit (_, None) -> I32_key
  | Int_lit _ ->
      err e.espan
        "map/set keys must be str or i32 in sla unit 10 (this \
         literal carries another integer suffix)"
  | _ ->
      (match static_ty ctx env e with
       | Some (Prim Sa_types.Ptr) -> Str_key
       | Some (Prim Sa_types.I32) -> I32_key
       | Some (Prim t) when is_integer_ty t ->
           err e.espan
             (Printf.sprintf
                "map/set keys must be str or i32 in sla unit 10, \
                 got %s (cast with 'as i32' if intended)"
                (prim_name t))
       | Some ty ->
           err e.espan
             (Printf.sprintf
                "map/set keys must be str or i32 in sla unit 10, \
                 got %s"
                (ty_name ty))
       | None ->
           err e.espan
             "cannot infer the map/set key type of this \
              expression in sla unit 10 (keys must be str or \
              i32)")

(* Resolve (or check) a collection's key type against a key
   expression.  The first key use fixes the type; B-tree
   [i32] keys are rejected loudly (referee gaps #30/#16). *)
and coll_resolve_key ctx env is_map kind keyref (e : expr) : coll_key =
  let inferred = coll_key_of_expr ctx env e in
  (match !keyref with
   | Some k ->
       if k <> inferred then
         err e.espan
           (Printf.sprintf
              "key has type %s, but this %s was already fixed to \
               %s keys by its first use"
              (coll_key_name (Some inferred))
              (coll_kind_name is_map kind)
              (coll_key_name (Some k)))
   | None ->
       if kind = Btree && inferred = I32_key then
         err e.espan
           (Printf.sprintf
              "%s with i32 keys is not in the sla unit 10 subset \
               (the referee gates B-tree integer keys loudly, \
               gaps #30/#16; use %s for i32 keys)"
              (coll_kind_name is_map kind)
              (coll_kind_name is_map Hash));
       keyref := Some inferred);
  inferred

(* Materialise a key expression: [`Str (ptr_text, len_text)]
   or [`I32 operand_text].  Resolves the key type first. *)
and coll_key_materialise ctx env is_map kind keyref (e : expr) =
  match coll_resolve_key ctx env is_map kind keyref e with
  | Str_key ->
      let (ptr, len) = string_operand ctx env e in
      `Str (ptr, len)
  | I32_key ->
      let (opnd, ty) =
        lower_expr ctx env ~expected:(Some (Prim Sa_types.I32)) e
      in
      let opnd = coerce ctx e.espan opnd ty (Prim Sa_types.I32) in
      `I32 (operand_text (wrap ctx e.espan opnd Sa_types.I32))

(* Linear-scan lookup.  Emits the scan loop; [hit] receives
   the entry address register (live: the callback must emit
   [!addr] after use and jump to the end label it is given),
   [miss] emits the not-found body and falls through to the
   end label. *)
and coll_lookup ctx home is_map key keymat hit miss =
  let stride = coll_stride is_map key in
  let len = vec_load_len ctx home in
  let buf = vec_load_buf ctx home in
  let i = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as u64" i);
  let l_cond = fresh_label ctx "COLL_COND" in
  let l_body = fresh_label ctx "COLL_BODY" in
  let l_hit = fresh_label ctx "COLL_HIT" in
  let l_next = fresh_label ctx "COLL_NEXT" in
  let l_miss = fresh_label ctx "COLL_MISS" in
  let l_end = fresh_label ctx "COLL_END" in
  emit_label ctx l_cond;
  let more = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" more i len);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" more l_body l_miss);
  emit_label ctx l_body;
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off i stride);
  let ep = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" ep buf off);
  let eqr =
    match (key, keymat) with
    | Str_key, `Str (qptr, qlen) ->
        ctx.need_str_eq_helper <- true;
        let kp = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = load %s+0 as ptr" kp ep);
        let kl = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = load %s+8 as u64" kl ep);
        let r = fresh_reg ctx in
        emit ctx
          (Printf.sprintf "%s = call @__sla_str_eq(%s, %s, %s, %s)" r
             (borrow_text kp) kl (borrow_text qptr) qlen);
        r
    | I32_key, `I32 q ->
        let kv = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = load %s+0 as i32" kv ep);
        let r = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = eq %s, %s" r kv q);
        r
    | _ -> err Sla_error.dummy_span "internal: coll key shape"
  in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" eqr l_hit l_next);
  emit_label ctx l_next;
  emit ctx (Printf.sprintf "!%s" ep);
  emit ctx (Printf.sprintf "%s = add %s, 1" i i);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
  emit_label ctx l_hit;
  hit ep l_end;
  emit_label ctx l_miss;
  miss ();
  emit_label ctx l_end

(* Grow the entry buffer if full (same policy as [vec_push]:
   new capacity max(4, 2*cap)); entries move verbatim, so
   stored string-key pointers stay valid. *)
and coll_grow_if_full ctx span home is_map key =
  let stride = coll_stride is_map key in
  let len = vec_load_len ctx home in
  let cap = vec_load_cap ctx home in
  let full = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = eq %s, %s" full len cap);
  let l_grow = fresh_label ctx "COLL_GROW" in
  let l_done = fresh_label ctx "COLL_GROWDONE" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" full l_grow l_done);
  emit_label ctx l_grow;
  let newcap = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 4 as u64" newcap);
  let cap0 = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = eq %s, 0" cap0 cap);
  let l_cap4 = fresh_label ctx "COLL_CAP4" in
  let l_cap2 = fresh_label ctx "COLL_CAP2" in
  let l_capdone = fresh_label ctx "COLL_CAPDONE" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" cap0 l_cap4 l_cap2);
  emit_label ctx l_cap2;
  emit ctx (Printf.sprintf "%s = mul %s, 2" newcap cap);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_capdone);
  emit_label ctx l_cap4;
  emit_terminator ctx (Printf.sprintf "jmp %s" l_capdone);
  emit_label ctx l_capdone;
  let bytes = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" bytes newcap stride);
  let newbuf = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = alloc %s" newbuf bytes);
  let oldbuf = vec_load_buf ctx home in
  let oldbytes = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" oldbytes len stride);
  ctx.need_str_build <- true;
  emit ctx
    (Printf.sprintf "call @__sla_copy_bytes(%s, %s, %s)" newbuf
       (borrow_text oldbuf) oldbytes);
  emit ctx (Printf.sprintf "store %s+0, %s as ptr" home newbuf);
  emit ctx (Printf.sprintf "store %s+16, %s as u64" home newcap);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_done);
  emit_label ctx l_done;
  ignore span

(* Copy a string key's bytes into a fresh heap allocation;
   returns the (ptr, len) registers to store. *)
and coll_copy_key_bytes ctx ptr len =
  ctx.need_str_build <- true;
  let allocn = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, 1" allocn len);
  let dst = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = alloc %s" dst allocn);
  emit ctx
    (Printf.sprintf "call @__sla_copy_bytes(%s, %s, %s)" dst
       (borrow_text ptr) len);
  (dst, len)

(* Append a fresh entry (the miss path of [insert]): grow if
   full, store key (and value), bump the length. *)
and coll_append ctx span home is_map key keymat value_text =
  coll_grow_if_full ctx span home is_map key;
  let stride = coll_stride is_map key in
  let len = vec_load_len ctx home in
  let buf = vec_load_buf ctx home in
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off len stride);
  let addr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" addr buf off);
  (match (key, keymat) with
   | Str_key, `Str (ptr, klen) ->
       let (kp, kl) = coll_copy_key_bytes ctx ptr klen in
       emit ctx (Printf.sprintf "store %s+0, %s as ptr" addr kp);
       emit ctx (Printf.sprintf "store %s+8, %s as u64" addr kl);
       if is_map then
         (match value_text with
          | Some v ->
              emit ctx (Printf.sprintf "store %s+16, %s as i32" addr v)
          | None -> err span "internal: map append without value")
   | I32_key, `I32 q ->
       emit ctx (Printf.sprintf "store %s+0, %s as i32" addr q);
       if is_map then
         (match value_text with
          | Some v ->
              emit ctx (Printf.sprintf "store %s+4, %s as i32" addr v)
          | None -> err span "internal: map append without value")
   | _ -> err span "internal: coll append key shape");
  let newlen = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, 1" newlen len);
  emit ctx (Printf.sprintf "store %s+8, %s as u64" home newlen)

(* [m.insert(k, v)] / [s.insert(k)]: overwrite in place on a
   hit (map), no-op on a hit (set), append on a miss.  The
   key and value are materialised before the scan, so a
   value reading this very collection is safe. *)
and coll_insert ctx env (e : expr) home is_map kind keyref args
    : operand * ty =
  let (key_e, value_e) =
    match (is_map, args) with
    | true, [ k; v ] -> (k, Some v)
    | false, [ k ] -> (k, None)
    | true, _ ->
        err e.espan
          (Printf.sprintf "%s.insert takes a key and a value"
             (coll_kind_name true kind))
    | false, _ ->
        err e.espan
          (Printf.sprintf "%s.insert takes exactly one argument"
             (coll_kind_name false kind))
  in
  let keymat = coll_key_materialise ctx env is_map kind keyref key_e in
  let key =
    match !keyref with
    | Some k -> k
    | None -> err e.espan "internal: unresolved coll key"
  in
  let value_text =
    match value_e with
    | None -> None
    | Some v ->
        let (opnd, ty) =
          lower_expr ctx env ~expected:(Some (Prim Sa_types.I32)) v
        in
        (match ty with
         | Prim Sa_types.I32 -> ()
         | Prim t when is_integer_ty t ->
             err v.espan
               (Printf.sprintf
                  "map values are i32 in sla unit 10, got %s \
                   (cast with 'as i32' if intended)"
                  (prim_name t))
         | _ ->
             err v.espan
               (Printf.sprintf
                  "map values are i32 in sla unit 10, got %s"
                  (ty_name ty)));
        Some (operand_text (wrap ctx v.espan opnd Sa_types.I32))
  in
  (* Set [insert] returns whether the element was newly
     inserted (referee [test_unit_sets]); map [insert]'s
     [Option] old-value result is not modelled, so it stays
     a void statement form. *)
  let inserted_slot =
    if is_map then None
    else begin
      let s = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as i1" s);
      Some s
    end
  in
  coll_lookup ctx home is_map key keymat
    (fun ep l_end ->
       (match value_text with
        | Some v ->
            let voff = match key with Str_key -> 16 | I32_key -> 4 in
            emit ctx (Printf.sprintf "store %s+%d, %s as i32" ep voff v)
        | None -> ());
       emit ctx (Printf.sprintf "!%s" ep);
       emit_terminator ctx (Printf.sprintf "jmp %s" l_end))
    (fun () ->
       coll_append ctx e.espan home is_map key keymat value_text;
       (match inserted_slot with
        | Some s ->
            let one = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = 1 as i1" one);
            emit ctx (Printf.sprintf "%s = %s" s one)
        | None -> ()));
  (match inserted_slot with
   | Some s -> (Reg s, Prim Sa_types.I1)
   | None -> (Imm "0", Prim Sa_types.Void))

(* Fused [m.get(k).copied().unwrap_or_default()] /
   [.unwrap_or(v)]: the stored value on a hit, the default
   on a miss (referee [MAP_TRY_GET]: a missing key is
   [None], never a trap). *)
and coll_get_or ctx env (e : expr) home kind keyref key_e default_e
    : operand * ty =
  let keymat = coll_key_materialise ctx env true kind keyref key_e in
  let key =
    match !keyref with
    | Some k -> k
    | None -> err e.espan "internal: unresolved coll key"
  in
  let slot = fresh_reg ctx in
  (match default_e with
   | None -> emit ctx (Printf.sprintf "%s = 0 as i32" slot)
   | Some d ->
       let (opnd, ty) =
         lower_expr ctx env ~expected:(Some (Prim Sa_types.I32)) d
       in
       let opnd = coerce ctx d.espan opnd ty (Prim Sa_types.I32) in
       let v = copy_operand ctx d.espan opnd Sa_types.I32 in
       (match v with
        | Imm txt ->
            emit ctx (Printf.sprintf "%s = %s as i32" slot txt)
        | Reg r -> emit ctx (Printf.sprintf "%s = %s" slot r)));
  coll_lookup ctx home true key keymat
    (fun ep l_end ->
       let voff = match key with Str_key -> 16 | I32_key -> 4 in
       let v = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+%d as i32" v ep voff);
       emit ctx (Printf.sprintf "!%s" ep);
       emit ctx (Printf.sprintf "%s = %s" slot v);
       emit_terminator ctx (Printf.sprintf "jmp %s" l_end))
    (fun () -> ());
  (Reg slot, Prim Sa_types.I32)

(* [s.contains(k)] / [m.contains_key(k)]. *)
and coll_contains ctx env (e : expr) home is_map kind keyref key_e
    : operand * ty =
  let keymat = coll_key_materialise ctx env is_map kind keyref key_e in
  let key =
    match !keyref with
    | Some k -> k
    | None -> err e.espan "internal: unresolved coll key"
  in
  let slot = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as i1" slot);
  coll_lookup ctx home is_map key keymat
    (fun ep l_end ->
       emit ctx (Printf.sprintf "!%s" ep);
       let one = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = 1 as i1" one);
       emit ctx (Printf.sprintf "%s = %s" slot one);
       emit_terminator ctx (Printf.sprintf "jmp %s" l_end))
    (fun () -> ());
  (Reg slot, Prim Sa_types.I1)

(* Deep-copy the collection at [src] home into [dst] (fresh
   buffer; string keys are re-copied so no aliasing escapes). *)
and coll_copy_into ctx span dst src (ty : ty) =
  let (is_map, _kind, key) =
    match ty with
    | Map_ty (kind, keyref) ->
        (match !keyref with
         | Some k -> (true, kind, k)
         | None ->
             err span
               "cannot copy a map whose key type is not yet \
                inferred in sla unit 10 (insert a key first)")
    | Set_ty (kind, keyref) ->
        (match !keyref with
         | Some k -> (false, kind, k)
         | None ->
             err span
               "cannot copy a set whose key type is not yet \
                inferred in sla unit 10 (insert a key first)")
    | _ -> err span "internal: coll copy of a non-collection"
  in
  let stride = coll_stride is_map key in
  let n = vec_load_len ctx src in
  let src_buf = vec_load_buf ctx src in
  let slots = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = add %s, 1" slots n);
  let bytes = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" bytes slots stride);
  let dst_buf = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = alloc %s" dst_buf bytes);
  let i = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as u64" i);
  let l_cond = fresh_label ctx "CCPY_COND" in
  let l_body = fresh_label ctx "CCPY_BODY" in
  let l_end = fresh_label ctx "CCPY_END" in
  emit_label ctx l_cond;
  let more = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" more i n);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" more l_body l_end);
  emit_label ctx l_body;
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off i stride);
  let sp = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" sp src_buf off);
  let dp = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" dp dst_buf off);
  (match key with
   | Str_key ->
       let kp = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+0 as ptr" kp sp);
       let kl = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+8 as u64" kl sp);
       let (nkp, nkl) = coll_copy_key_bytes ctx kp kl in
       emit ctx (Printf.sprintf "store %s+0, %s as ptr" dp nkp);
       emit ctx (Printf.sprintf "store %s+8, %s as u64" dp nkl);
       if is_map then begin
         let v = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = load %s+16 as i32" v sp);
         emit ctx (Printf.sprintf "store %s+16, %s as i32" dp v)
       end
   | I32_key ->
       let k = fresh_reg ctx in
       emit ctx (Printf.sprintf "%s = load %s+0 as i32" k sp);
       emit ctx (Printf.sprintf "store %s+0, %s as i32" dp k);
       if is_map then begin
         let v = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = load %s+4 as i32" v sp);
         emit ctx (Printf.sprintf "store %s+4, %s as i32" dp v)
       end);
  emit ctx (Printf.sprintf "!%s" sp);
  emit ctx (Printf.sprintf "!%s" dp);
  emit ctx (Printf.sprintf "%s = add %s, 1" i i);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
  emit_label ctx l_end;
  emit ctx (Printf.sprintf "store %s+0, %s as ptr" dst dst_buf);
  emit ctx (Printf.sprintf "store %s+8, %s as u64" dst n);
  emit ctx (Printf.sprintf "store %s+16, %s as u64" dst n)

(* Lower a map/set-valued expression to its home register
   and type. *)
and lower_coll_value ctx env (e : expr) : string * ty =
  match e.edesc with
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (reg, (Map_ty _ | Set_ty _ as ty), _) -> (reg, ty)
       | Some (_, ty, _) ->
           err e.espan
             (Printf.sprintf
                "'%s' has type %s, not a map or set" name (ty_name ty))
       | None ->
           err e.espan
             (Printf.sprintf "undefined variable '%s'" name))
  | Assoc_call (("HashMap" | "BTreeMap" | "HashSet" | "BTreeSet"), _, _) ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (operand_text opnd, ty)
  | Call _ | Method_call _ | If_expr _ | Match_expr _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (match ty with
       | Map_ty _ | Set_ty _ -> (operand_text opnd, ty)
       | _ ->
           err e.espan
             (Printf.sprintf
                "expected a map or set value, got %s" (ty_name ty)))
  | _ ->
      err e.espan
        "expected a map or set value (a map/set variable, a \
         HashMap::new() constructor, a call, or a value branch) \
         in sla unit 10"

(* Vec content equality: lengths equal and every element
   equal (scalar [eq], nested Vecs recurse, struct elements
   compare fieldwise over scalar fields). *)
and vec_elem_eq ctx span a_addr b_addr elem : string =
  match elem with
  | Prim Sa_types.Ptr ->
      (* String elements compare by content (unit 20 slice
         C), through the [__sla_str_eq] helper. *)
      ctx.need_str_eq_helper <- true;
      let x = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" x a_addr);
      let xl = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" xl a_addr);
      let y = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" y b_addr);
      let yl = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" yl b_addr);
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = call @__sla_str_eq(%s, %s, %s, %s)" r
           (borrow_text x) xl (borrow_text y) yl);
      let r1 = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, 1" r1 r);
      r1
  | Prim t ->
      let x = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as %s" x a_addr (prim_name t));
      let y = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as %s" y b_addr (prim_name t));
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, %s" r x y);
      r
  | Raw_ptr ->
      let x = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" x a_addr);
      let y = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" y b_addr);
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, %s" r x y);
      r
  | Vec_ty inner -> vec_content_eq ctx span a_addr b_addr inner
  | Struct_ty sname ->
      let sl = struct_layout ctx span sname in
      let acc = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 1 as i1" acc);
      List.iter
        (fun (fname, fty, off) ->
           match fty with
           | Prim t
             when is_integer_ty t || t = Sa_types.I1
                  || t = Sa_types.Ptr ->
               let aa = addr_of ctx a_addr off in
               let bb = addr_of ctx b_addr off in
               let feq = vec_elem_eq ctx span aa bb (Prim t) in
               emit ctx (Printf.sprintf "%s = and %s, %s" acc acc feq)
           | _ ->
               err span
                 (Printf.sprintf
                    "Vec<%s> equality over field '%s' of type %s \
                     is not in the sla unit 8 subset (scalar \
                     fields only)"
                    sname fname (ty_name fty)))
        sl.sl_fields;
      acc
  | Enum_ty ename ->
      err span
        (Printf.sprintf
           "Vec<%s> equality is not in the sla unit 8 subset \
            (enum elements compare through match)"
           ename)
  | Array_ty _ ->
      err span "Vec of fixed arrays is not in the sla unit 8 subset"
  | Map_ty _ | Set_ty _ ->
      err span "Vec of maps/sets is not in the sla unit 10 subset"
  | Closure_ty _ ->
      err span
        "Vec of closures is not in the sla unit 12 subset \
         (closures cannot be stored)"
  | Iter_ty _ ->
      err span
        "Vec of iterators is not in the sla unit 20 subset \
         (iterators cannot be stored)"
  | Slice_ty inner ->
      (* Slice elements compare by viewed content. *)
      let pa = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" pa a_addr);
      let la = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" la a_addr);
      let pb = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" pb b_addr);
      let lb = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" lb b_addr);
      slice_content_eq ctx span (pa, la) (pb, lb) inner
  | Box_ty _ | Refcell_ty _ ->
      err span
        "Vec of Box/RefCell is not in the sla unit 21 subset \
         (Box/RefCell elements are a later slice)"
  | Ref_ty _ ->
      err span
        "Vec of references is not in the sla unit 21 subset \
         (references cannot be stored)"
  | Ty_var _ | Generic_ty _ -> err span "internal: generic type was not monomorphized"

and vec_content_eq ctx span a_home b_home elem : string =
  let stride = vec_elem_stride ctx span elem in
  let la = vec_load_len ctx a_home in
  let lb = vec_load_len ctx b_home in
  let result = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as i1" result);
  let leneq = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = eq %s, %s" leneq la lb);
  let l_loop = fresh_label ctx "VEQ_LOOP" in
  let l_end = fresh_label ctx "VEQ_END" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" leneq l_loop l_end);
  emit_label ctx l_loop;
  let ba = vec_load_buf ctx a_home in
  let bb = vec_load_buf ctx b_home in
  let i = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as u64" i);
  let ok = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 1 as i1" ok);
  let l_cond = fresh_label ctx "VEQ_COND" in
  let l_body = fresh_label ctx "VEQ_BODY" in
  let l_done = fresh_label ctx "VEQ_DONE" in
  emit_label ctx l_cond;
  let more = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %s" more i la);
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" more l_body l_done);
  emit_label ctx l_body;
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = mul %s, %d" off i stride);
  let pa = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" pa ba off);
  let pb = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" pb bb off);
  let feq = vec_elem_eq ctx span pa pb elem in
  emit ctx (Printf.sprintf "!%s" pa);
  emit ctx (Printf.sprintf "!%s" pb);
  emit ctx (Printf.sprintf "%s = and %s, %s" ok ok feq);
  emit ctx (Printf.sprintf "%s = add %s, 1" i i);
  emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
  emit_label ctx l_done;
  emit ctx (Printf.sprintf "%s = %s" result ok);
  emit_label ctx l_end;
  result

(* ---- structs and enums (unit 7) ----

   A struct/enum value is a [stack_alloc] home pointer, like an
   array home.  Fields sit at layout offsets; an enum keeps
   its [i64] discriminant at offset 0 and payload fields after
   it.  Aggregates have value semantics at every binding
   boundary (referee demo 182): [let]/assignment copies into
   the target home, parameters copy at callee entry, returns
   copy into a caller-allocated out-parameter home.  Field
   reads of aggregate fields yield a sub-home address into
   the base home; every consumer that binds or stores the
   value copies it, so aliasing never escapes. *)

and aggregate_alloc ctx size =
  let home = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = stack_alloc %d" home (max 1 size));
  note_fresh_home home;
  home

(* hark sla-size phase 2: syntactic forms whose value is a
   fresh owned home (the same set [let] binds directly). *)
and fresh_value_kind (e : expr) =
  match e.edesc with
  | Struct_lit _ | Enum_lit _ | Call _ | Method_call _ | Assoc_call _
  | If_expr _ | Match_expr _ -> true
  | _ -> false

(* [aggregate_home] plus whether the home is a fresh
   temporary: a fresh-value form whose home register was
   allocated while lowering [e] itself. *)
and aggregate_home_mv ctx env (e : expr) : string * ty * bool =
  let c0 = !fresh_home_ctr in
  let (src, ty) = aggregate_home ctx env e in
  let fresh =
    move_on && fresh_value_kind e
    && (match Hashtbl.find_opt fresh_home_seq src with
        | Some n -> n > c0
        | None -> false)
  in
  (src, ty, fresh)

and lower_vec_value_mv ctx env ?expected (e : expr) : string * ty * bool =
  let c0 = !fresh_home_ctr in
  let (src, elem) = lower_vec_value ctx env ?expected e in
  let fresh =
    move_on
    && (fresh_value_kind e
        || (match e.edesc with Assoc_call ("Vec", "new", _) -> true | _ -> false))
    && (match Hashtbl.find_opt fresh_home_seq src with
        | Some n -> n > c0
        | None -> false)
  in
  (src, elem, fresh)

(* The returned / block-tail binding owned by this frame:
   [Some reg] when [e] is a plain binding whose home this
   function allocated for it and nothing was moved out of it. *)
and owned_local_home ctx env (e : expr) =
  if not move_on then None
  else
    match e.edesc with
    | Ident name -> (
        match List.assoc_opt name env with
        | Some (reg, (Struct_ty _ | Enum_ty _ | Vec_ty _), _)
          when Hashtbl.mem owned_homes reg
               && not (Hashtbl.mem ctx.ref_params name)
               && not (Hashtbl.mem ctx.ref_slots reg)
               && not (place_or_field_moved ctx name) ->
            Some reg
        | _ -> None)
    | _ -> None

(* Byte move of an aggregate/Vec home: the destination takes
   the source's buffers.  Large moves call a helper shared by
   size ([__sla_move_<n>]). *)
and move_home ctx kind dst src size =
  move_count kind;
  if dst <> src then
    with_mark ctx "MOVE" kind (fun () ->
        if copy_outline_min > 0 && size >= move_outline_bytes
        then begin
          if not (Hashtbl.mem move_helpers size) then begin
            Hashtbl.add move_helpers size ();
            move_helper_order := !move_helper_order @ [ size ]
          end;
          emit ctx (Printf.sprintf "call @__sla_move_%d(%s, %s)" size dst src)
        end else copy_bytes ctx dst src size)

and move_aggregate ctx span kind dst src ty =
  move_home ctx kind dst src (aggregate_size ctx span ty)

and copy_or_move_aggregate ctx span kind dst src ty fresh =
  if fresh then move_aggregate ctx span kind dst src ty
  else copy_aggregate ctx span dst src ty

and copy_or_move_vec ctx span kind dst src elem fresh =
  if fresh then move_home ctx kind dst src 32
  else vec_copy_into ctx span dst src elem

and addr_of ctx home off =
  if off = 0 then home
  else begin
    let r = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = ptr_add %s, %d" r home off);
    Hashtbl.replace ctx.addr_canon r
      (vec_canon ctx home ^ "+" ^ string_of_int off);
    r
  end

(* hark sla-size r20m SLA_COPY_MEMCPY_MIN (default 32; 0 = off): a byte
   copy of at least that many bytes is one [memcpy dst, src, size]
   instead of size/8 load/store pairs (the backend lowers it to a
   shared runtime copy in --object builds).  Struct copies never
   overlap their source. *)
and copy_memcpy_min =
  lazy (match Sys.getenv_opt "SLA_COPY_MEMCPY_MIN" with
        | Some s -> (match int_of_string_opt s with Some n -> n | None -> 32)
        | None -> 32)

and copy_bytes ctx dst src size =
  let mn = Lazy.force copy_memcpy_min in
  if mn > 0 && size >= mn then
    emit ctx (Printf.sprintf "memcpy %s, %s, %d" dst src size)
  else
  let rec go off =
    if off + 8 <= size then begin
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+%d as u64" r src off);
      emit ctx (Printf.sprintf "store %s+%d, %s as u64" dst off r);
      go (off + 8)
    end else if off < size then begin
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+%d as u8" r src off);
      emit ctx (Printf.sprintf "store %s+%d, %s as u8" dst off r);
      go (off + 1)
    end
  in
  go 0

and deepcopy_helper_name name =
  let b = Buffer.create (String.length name + 16) in
  Buffer.add_string b "__sla_deepcopy_";
  String.iter
    (fun c ->
       match c with
       | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' ->
           Buffer.add_char b c
       | _ -> Buffer.add_char b '_')
    name;
  Buffer.contents b

(* Deepcopy-helper pilot (Astra review 2026-12-21): heavy
   aggregate types delegate their deep copy to the generated
   [__sla_deepcopy_<Type>] helper (the same mechanism recursive
   types already use) instead of expanding [copy_bytes] +
   [deep_fixup] inline at every copy site.  The helper body is
   emitted by [emit_copy_helpers] through the identical
   [copy_bytes] + [deep_fixup] code path, so inline and helper
   copies share one field-layout generator (no G83 fork).

   [dc_helper_min_cost] is the estimated inline-expansion cost
   (SA instructions) at or above which a Struct/Enum type is
   delegated.  The estimate counts the byte copy (two
   instructions per 8-byte word) plus the deep-fixup work:
   a Vec field costs the [vec_copy_into] fixed sequence plus
   its element copy, a nested aggregate its own fixup, an
   array [n] element fixups, an enum its tag dispatch plus
   every active variant's fixup.  Small types (a few scalar
   words, no heap pointers) stay inline: a call would not be
   shorter.  The threshold is tunable through the environment
   for the pilot sweep; delegation itself is gated by
   [SLA_DC_HELPER=1] so the marker-only measurement arm keeps
   baseline semantics. *)
and dc_helper_enabled =
  match Sys.getenv_opt "SLA_DC_HELPER" with
  | Some "1" -> true
  | _ -> false

and dc_helper_min_cost =
  match Sys.getenv_opt "SLA_DC_HELPER_MIN_COST" with
  | Some s -> (try int_of_string s with _ -> 200)
  | None -> 200

and dc_fixup_cost ctx span visiting ty =
  let field_cost (_, fty, _) =
    match fty with
    | Vec_ty _ | Struct_ty _ | Enum_ty _ | Array_ty _ ->
        dc_fixup_cost ctx span visiting fty
    | _ -> 0
  in
  match ty with
  | Vec_ty elem -> 55 + dc_elem_copy_cost ctx span visiting elem
  | Struct_ty name ->
      if List.mem name visiting then 100000
      else
        let sl = struct_layout ctx span name in
        List.fold_left
          (fun acc f -> acc + field_cost f)
          0 sl.sl_fields
  | Enum_ty name ->
      if List.mem name visiting then 100000
      else
        let el = enum_layout ctx span name in
        List.fold_left
          (fun acc (_, _, fields, _) ->
             acc + 8
             + List.fold_left
                 (fun a f -> a + field_cost f)
                 0 fields)
          0 el.el_variants
  | Array_ty (elem, n) -> n * dc_fixup_cost ctx span visiting elem
  | _ -> 0

and dc_elem_copy_cost ctx span visiting = function
  | Struct_ty _ | Enum_ty _ as ty -> dc_copy_cost ctx span visiting ty
  | Vec_ty elem -> 55 + dc_elem_copy_cost ctx span visiting elem
  | _ -> 2

and dc_copy_cost ctx span visiting ty =
  let size = aggregate_size ctx span ty in
  (2 * ((size + 7) / 8)) + dc_fixup_cost ctx span visiting ty

and dc_is_heavy ctx span = function
  | Struct_ty name | Enum_ty name as ty ->
      dc_helper_enabled
      && not (List.mem name ctx.copy_expanding)
      && (match Hashtbl.find_opt ctx.dc_heavy_cache name with
          | Some heavy -> heavy
          | None ->
              let heavy =
                dc_copy_cost ctx span [ name ] ty >= dc_helper_min_cost
              in
              Hashtbl.add ctx.dc_heavy_cache name heavy;
              heavy)
  | _ -> false

and emit_copy_call ctx name ty dst src =
  if not (Hashtbl.mem ctx.copy_helpers name) then begin
    Hashtbl.add ctx.copy_helpers name ty;
    ctx.copy_helper_order <- ctx.copy_helper_order @ [ name ]
  end;
  emit ctx
    (Printf.sprintf "call @%s(%s, %s)"
       (deepcopy_helper_name name) dst src)

and copy_aggregate ctx span dst src ty =
  with_mark ctx "COPY" (ty_name ty) (fun () ->
      match ty with
      | (Struct_ty name | Enum_ty name)
        when copy_outline_min > 0 && dst <> src
             && not (List.mem name ctx.copy_expanding) ->
          outline_or_inline ctx
            ~register:(fun () ->
                if not (Hashtbl.mem ctx.copy_helpers name) then begin
                  Hashtbl.add ctx.copy_helpers name ty;
                  ctx.copy_helper_order <- ctx.copy_helper_order @ [ name ]
                end)
            ~call:(Printf.sprintf "call @%s(%s, %s)"
                     (deepcopy_helper_name name) dst src)
            (fun () -> copy_aggregate_raw ctx span dst src ty)
      | _ -> copy_aggregate_raw ctx span dst src ty)

(* Emit [f]'s inline expansion; when it reaches
   [copy_outline_min] SA lines, roll the buffer (and the Vec
   root registrations the expansion made) back and emit [call]
   to the shared helper instead.  Register numbering advances
   either way, which only renames SA temporaries. *)
and outline_or_inline ctx ~register ~call f =
  if ctx.diverged then f ()
  else begin
    let len0 = Buffer.length ctx.out in
    let roots0 = Hashtbl.copy ctx.vec_roots in
    f ();
    if (not ctx.diverged)
       && count_lines_from ctx.out len0 >= copy_outline_min then begin
      Buffer.truncate ctx.out len0;
      Hashtbl.reset ctx.vec_roots;
      Hashtbl.iter (fun k v -> Hashtbl.replace ctx.vec_roots k v) roots0;
      register ();
      emit ctx call
    end
  end

(* hark sla-size M2: SLA_COPY_MARK=1 brackets every outermost
   copy / release expansion with SA comment lines so the share
   of copy glue can be counted per function and per type.
   Comments are ignored by build-asm; default off (output
   byte-identical). *)
and with_mark ctx kind tname f =
  if not mark_on then f ()
  else if !mark_depth > 0 then begin
    incr mark_depth; f (); decr mark_depth
  end else begin
    emit ctx (Printf.sprintf "// SLA_M_BEGIN %s %s" kind tname);
    incr mark_depth; f (); decr mark_depth;
    emit ctx (Printf.sprintf "// SLA_M_END %s" kind)
  end

and copy_aggregate_raw ctx span dst src ty =
  let name_opt =
    match ty with
    | Struct_ty name | Enum_ty name -> Some name
    | _ -> None
  in
  match name_opt with
  | Some name when List.mem name ctx.copy_expanding ->
      (* Recursive type: the inline expansion would never
         terminate, so delegate to the generated helper, whose
         body performs this same copy with the recursion as a
         run-time call. *)
      emit_copy_call ctx name ty dst src
  | Some name when dc_is_heavy ctx span ty ->
      (* Heavy type (pilot): delegate to the shared helper;
         the helper body runs the identical [copy_bytes] +
         [deep_fixup] sequence, so semantics are unchanged. *)
      emit_copy_call ctx name ty dst src
  | Some name ->
      emit ctx
        (Printf.sprintf "// SLA_COPY_BEGIN %s dst=%s src=%s" name dst src);
      ctx.copy_expanding <- name :: ctx.copy_expanding;
      copy_bytes ctx dst src (aggregate_size ctx span ty);
      deep_fixup ctx span dst src ty;
      ctx.copy_expanding <-
        (match ctx.copy_expanding with
         | _ :: rest -> rest
         | [] -> []);
      emit ctx "// SLA_COPY_END"
  | None ->
      copy_bytes ctx dst src (aggregate_size ctx span ty);
      deep_fixup ctx span dst src ty

(* Unit 19: after the byte copy, deep-copy every Vec field
   (fresh buffer via [vec_copy_into]) and recurse into nested
   aggregates, so no Vec buffer is ever aliased between two
   aggregate homes.  Scalar, string (immutable pair) and
   fixed-array (scalar/string elements only) fields are
   already correct as byte copies.  Enum payloads dispatch on
   the tag: only the active variant's fields are fixed up. *)
and deep_fixup ctx span dst src ty =
  let rec ty_needs_fixup = function
    | Vec_ty _ | Struct_ty _ | Enum_ty _ -> true
    | Array_ty (elem, _) -> ty_needs_fixup elem
    | _ -> false
  in
  let fixup_fields fields =
    List.iter
      (fun (_, fty, off) ->
         (* Release the interior field pointers after the fixup:
            a deep copy inside a loop body (a Vec element copy)
            re-executes these definitions every iteration, and a
            still-live [ptr_add] register would trap
            RegisterRedefinition on the back edge.  Offset 0
            yields the base home itself, which must stay live. *)
         let release r = if off <> 0 then emit ctx (Printf.sprintf "!%s" r) in
         match fty with
         | Vec_ty elem ->
             let da = addr_of ctx dst off in
             let sa = addr_of ctx src off in
             vec_copy_into ctx span da sa elem;
             release sa;
             release da
         | Struct_ty fname | Enum_ty fname ->
             let da = addr_of ctx dst off in
             let sa = addr_of ctx src off in
             (* Pilot: a heavy nested aggregate delegates to its
                shared helper.  The parent byte copy already
                landed the field bytes; the helper re-copies the
                same bytes and then fixups (the Vec alias guard
                in [vec_copy_into] covers the re-copy), so the
                result is identical to the inline fixup. *)
             if dc_is_heavy ctx span fty then
               emit_copy_call ctx fname fty da sa
             else deep_fixup ctx span da sa fty;
             release sa;
             release da
         | Array_ty (elem, n) when ty_needs_fixup elem ->
             (* Aggregate-element array (unit 21 S1b): the byte
                copy already landed; fix up each element's owned
                fields in place. *)
             let stride = array_elem_stride ctx span elem in
             for i = 0 to n - 1 do
               let eoff = off + i * stride in
               let da = addr_of ctx dst eoff in
               let sa = addr_of ctx src eoff in
               (match elem with
                | Vec_ty velem -> vec_copy_into ctx span da sa velem
                | Struct_ty ename | Enum_ty ename ->
                    if dc_is_heavy ctx span elem then
                      emit_copy_call ctx ename elem da sa
                    else deep_fixup ctx span da sa elem
                | _ -> ());
               if eoff <> 0 then begin
                 emit ctx (Printf.sprintf "!%s" sa);
                 emit ctx (Printf.sprintf "!%s" da)
               end
             done
         | _ -> ())
      fields
  in
  let needs_fixup fields =
    List.exists (fun (_, fty, _) -> ty_needs_fixup fty) fields
  in
  match ty with
  | Struct_ty name ->
      let sl = struct_layout ctx span name in
      if needs_fixup sl.sl_fields then fixup_fields sl.sl_fields
  | Enum_ty name ->
      let el = enum_layout ctx span name in
      let active =
        List.filter
          (fun (_, _, fields, _) -> needs_fixup fields)
          el.el_variants
      in
      (match active with
       | [] -> ()
       | _ ->
           let tag = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag src);
           let l_end = fresh_label ctx "AGGCPY_END" in
           List.iter
             (fun (_, disc, fields, _) ->
                let c = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = eq %s, %Ld" c tag disc);
                let l_fix = fresh_label ctx "AGGCPY_FIX" in
                let l_next = fresh_label ctx "AGGCPY_NEXT" in
                emit_terminator ctx
                  (Printf.sprintf "br %s -> %s, %s" c l_fix l_next);
                emit_label ctx l_fix;
                fixup_fields fields;
                emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
                emit_label ctx l_next)
             active;
           emit_label ctx l_end)
  | _ -> err span "internal: deep_fixup on a non-aggregate type"

(* Lower an aggregate-valued expression to its home register
   and type.  Field chains yield sub-home addresses into the
   base home; literals, calls and value-producing branches
   yield fresh homes. *)
and aggregate_home ctx env (e : expr) : string * ty =
  match e.edesc with
  | Ident name ->
      (* unit 20: navigating from a binding moved whole (a
         deep literal fill) is a use after move; a moved
         descendant field does not block sibling navigation. *)
      check_place_nav ctx e.espan name;
      let (reg, ty, _pinned) = lookup_env e.espan env name in
      (match ty with
       | Struct_ty _ | Enum_ty _ -> (reg, ty)
       | _ ->
           err e.espan
             (Printf.sprintf
                "'%s' has type %s, not a struct/enum value" name
                (ty_name ty)))
  | Field (base, fname) ->
      (match place_of_expr e with
       | Some place -> check_place_nav ctx e.espan place
       | None -> ());
      let (home, bty) = aggregate_home ctx env base in
      (match bty with
       | Struct_ty sname ->
           let sl = struct_layout ctx e.espan sname in
           (match
              List.find_opt (fun (n, _, _) -> n = fname) sl.sl_fields
            with
            | Some (_, fty, off) ->
                (match fty with
                 | Struct_ty _ | Enum_ty _ -> (addr_of ctx home off, fty)
                 | _ ->
                     err e.espan
                       (Printf.sprintf
                          "field '%s' of struct '%s' has type %s, \
                           not a struct/enum value"
                          fname sname (ty_name fty)))
            | None ->
                err e.espan
                  (Printf.sprintf "struct '%s' has no field '%s'"
                     sname fname))
       | Enum_ty ename ->
           err e.espan
             (Printf.sprintf
                "enum '%s' values have no fields; use match to \
                 inspect them"
                ename)
       | _ ->
           err e.espan
             (Printf.sprintf
                "field access on a value of type %s; only structs \
                 have fields in sla unit 7"
                (ty_name bty)))
  | Struct_lit _ | Enum_lit _ | Call _ | Method_call _
  | Assoc_call _ | If_expr _ | Match_expr _ | Deref _ | Try _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (match ty with
       | Struct_ty _ | Enum_ty _ -> (operand_text opnd, ty)
       | Ref_ty ((Struct_ty _ | Enum_ty _) as elem) ->
           (* A [&] aggregate value (a RefCell borrow) homes
              at its payload pointer. *)
           (operand_text opnd, elem)
       | _ ->
           err e.espan
             (Printf.sprintf
                "expected a struct/enum value, got %s" (ty_name ty)))
  | Index _ ->
      (match static_ty ctx env e with
       | Some ((Struct_ty _ | Enum_ty _) as elem) ->
           (match e.edesc with
            | Index (target, _) ->
                (match static_ty ctx env target with
                 | Some (Array_ty _) ->
                     let (ptr, _elem) = array_elem_home ctx env e in
                     (ptr, elem)
                 | Some (Slice_ty _) ->
                     let (ptr, _elem) = slice_elem_home ctx env e in
                     (ptr, elem)
                 | _ ->
                     let (ptr, _elem) = vec_elem_home ctx env e in
                     (ptr, elem))
            | _ -> err e.espan "internal: aggregate home of a non-index")
       | _ ->
           err e.espan
             "expected a struct/enum value (a variable, \
              literal, field path, Vec element, call, or value \
              branch) in sla unit 8")
  | _ ->
      err e.espan
        "expected a struct/enum value (a variable, literal, \
         field path, Vec element, call, or value branch) in \
         sla unit 8"

(* Store [value] into memory at [home + off] as field type
   [fty]: scalars coerce and store at their width, strings
   store their (pointer, length) pair, arrays and aggregates
   copy in. *)
and store_value_at ctx env span home off fty (value : expr) =
  (match fty with
  | Prim Sa_types.Ptr ->
      let (text, len_text) = string_operand ctx env value in
      (* A frame-local buffer stored into an aggregate would
         dangle if the aggregate escapes (returned, or stored
         into a longer-lived home): copy non-durable bytes to a
         heap [alloc] first. *)
      let text =
        if Hashtbl.find_opt ctx.str_durable text = Some true then text
        else begin
          let hb = fresh_reg ctx in
          emit ctx (Printf.sprintf "%s = alloc %s" hb len_text);
          copy_string_into ctx hb (text, len_text);
          Hashtbl.replace ctx.str_durable hb true;
          hb
        end
      in
      let a = addr_of ctx home off in
      emit ctx (Printf.sprintf "store %s+0, %s as ptr" a text);
      emit ctx (Printf.sprintf "store %s+8, %s as u64" a len_text)
  | Raw_ptr ->
      let text =
        match static_ty ctx env value with
        | Some (Prim Sa_types.Ptr) ->
            let (text, len_text) = string_operand ctx env value in
            (* A frame-local string buffer stored as a raw ptr
               would dangle if the aggregate escapes: heap-copy
               non-durable bytes first, like a string field. *)
            if Hashtbl.find_opt ctx.str_durable text = Some true then
              text
            else begin
              let hb = fresh_reg ctx in
              emit ctx (Printf.sprintf "%s = alloc %s" hb len_text);
              copy_string_into ctx hb (text, len_text);
              Hashtbl.replace ctx.str_durable hb true;
              hb
            end
        | _ -> operand_text (lower_raw_ptr_arg ctx env value)
      in
      emit ctx
        (Printf.sprintf "store %s+%d, %s as ptr" home off text)
  | Prim t ->
      let (opnd, ty) = lower_expr ctx env ~expected:(Some fty) value in
      let opnd = coerce ctx span opnd ty fty in
      let v = wrap ctx span opnd t in
      emit ctx
        (Printf.sprintf "store %s+%d, %s as %s" home off
           (operand_text v) (prim_name t))
  | Array_ty (elem, n) ->
      let (opnd, vty) = lower_expr ctx env ~expected:(Some fty) value in
      if vty <> fty then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name vty) (ty_name fty));
      array_copy ctx span (addr_of ctx home off) (operand_text opnd)
        elem n
  | Struct_ty _ | Enum_ty _ ->
      let (src, sty, fresh) = aggregate_home_mv ctx env value in
      if sty <> fty then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name sty) (ty_name fty));
      copy_or_move_aggregate ctx span "fill" (addr_of ctx home off) src fty fresh
  | Vec_ty elem ->
      let (src, selem, fresh) = lower_vec_value_mv ctx env ~expected:elem value in
      if Vec_ty selem <> fty then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name (Vec_ty selem)) (ty_name fty));
      copy_or_move_vec ctx span "fill_vec" (addr_of ctx home off) src elem fresh
  | Box_ty elem ->
      (* Box field: store the alloc-base register in the
         8-byte slot; the field fill consumes the source
         place below (owned-place tracking). *)
      box_check_elem span elem;
      let (opnd, vty) = lower_expr ctx env ~expected:(Some fty) value in
      if vty <> fty then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name vty) (ty_name fty));
      emit ctx
        (Printf.sprintf "store %s+%d, %s as ptr" home off
           (operand_text opnd))
  | Refcell_ty _elem ->
      (* RefCell field: store the alloc-base register in the
         8-byte slot, like Box. *)
      let (opnd, vty) = lower_expr ctx env ~expected:(Some fty) value in
      if vty <> fty then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name vty) (ty_name fty));
      emit ctx
        (Printf.sprintf "store %s+%d, %s as ptr" home off
           (operand_text opnd))
  | Slice_ty elem ->
      (* Slice field: store the (ptr, len) pair, heap-copying
         frame-local viewed bytes first, like a string field. *)
      let (ptr, len, eelem) = slice_pair ctx env value in
      if eelem <> elem then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name (Slice_ty eelem)) (ty_name fty));
      let ptr = slice_heap_copy ctx span ptr len elem in
      let a = addr_of ctx home off in
      emit ctx (Printf.sprintf "store %s+0, %s as ptr" a ptr);
      emit ctx (Printf.sprintf "store %s+8, %s as u64" a len)
  | Ref_ty _ ->
      err span
        "reference fields are not in the sla unit 21 subset \
         (references cannot be stored)"
  | Map_ty _ | Set_ty _ ->
      err span
        "map/set fields are not in the sla unit 10 subset"
  | Closure_ty _ ->
      err span
        "closure fields are not in the sla unit 12 subset \
         (closures cannot be stored)"
  | Iter_ty _ ->
      err span
        "iterator fields are not in the sla unit 20 subset \
         (iterators cannot be stored)"
  | Ty_var _ | Generic_ty _ -> err span "internal: generic type was not monomorphized");
  (* unit 19: storing an owned place into a field consumes it. *)
  consume_place_expr ctx env value "by the field fill"
    ~record_loop_ident:true

and lower_struct_lit ctx env (e : expr) name fields update : operand * ty =
  let sl = struct_layout ctx e.espan name in
  let home = aggregate_alloc ctx sl.sl_size in
  (match update with
   | Some base ->
       let (src, sty) = aggregate_home ctx env base in
       if sty <> Struct_ty name then
         err base.espan
           (Printf.sprintf
              "struct update base has type %s, expected %s"
              (ty_name sty) name);
       copy_aggregate ctx e.espan home src (Struct_ty name)
   | None -> ());
  let seen = ref [] in
  List.iter
    (fun (fname, (value : expr)) ->
       if List.mem fname !seen then
         err value.espan
           (Printf.sprintf
              "duplicate field '%s' in struct literal for '%s'"
              fname name);
       seen := fname :: !seen;
       match List.find_opt (fun (n, _, _) -> n = fname) sl.sl_fields with
       | None ->
           err value.espan
             (Printf.sprintf "struct '%s' has no field '%s'" name fname)
       | Some (_, fty, off) ->
           (* unit 21 S4b-2: a view stored into a struct
              field escapes its owner's borrow region
              (referee BorrowEscape) *)
           (match value.edesc with
            | Ident n -> check_view_read ctx value.espan n
            | _ -> ());
           (match view_origin_of_expr ctx value with
            | Some _ ->
                err value.espan
                  (Printf.sprintf
                     "borrow view escapes in sla unit 21 \
                      (error.BorrowEscape: a borrow view may \
                      not be stored into struct field '%s.%s' \
                      — v1 borrows are non-escaping)"
                     name fname)
            | None -> ());
           store_value_at ctx env value.espan home off fty value;
           consume_literal_fill_ident ctx env value
             "by the struct literal field fill")
    fields;
  (match update with
   | None ->
       List.iter
         (fun (fname, _, _) ->
            if not (List.mem fname !seen) then
              err e.espan
                (Printf.sprintf
                   "struct literal for '%s' is missing field '%s' \
                    (write every field, or use the ..base update \
                    form)"
                   name fname))
         sl.sl_fields
   | Some _ -> ());
  (Reg home, Struct_ty name)

and lower_enum_lit ctx env (e : expr) ename vname fields : operand * ty =
  let el = enum_layout ctx e.espan ename in
  match
    List.find_opt (fun (n, _, _, _) -> n = vname) el.el_variants
  with
  | None ->
      err e.espan
        (Printf.sprintf "enum '%s' has no variant '%s'" ename vname)
  | Some (_, disc, vfields, vtuple) ->
      if vtuple && List.length fields <> List.length vfields then
        err e.espan
          (Printf.sprintf
             "variant '%s::%s' takes %d payload value(s), got %d"
             ename vname (List.length vfields) (List.length fields));
      let home = aggregate_alloc ctx el.el_size in
      emit ctx (Printf.sprintf "store %s+0, %Ld as i64" home disc);
      let seen = ref [] in
      List.iter
        (fun (fname, (value : expr)) ->
           if List.mem fname !seen then
             err value.espan
               (Printf.sprintf
                  "duplicate payload field '%s' in '%s::%s' literal"
                  fname ename vname);
           seen := fname :: !seen;
           match
             List.find_opt (fun (n, _, _) -> n = fname) vfields
           with
           | None ->
               err value.espan
                 (Printf.sprintf
                    "variant '%s::%s' has no payload field '%s'"
                    ename vname fname)
           | Some (_, fty, off) ->
               store_value_at ctx env value.espan home off fty value;
               consume_literal_fill_ident ctx env value
                 "by the enum literal payload fill")
        fields;
      List.iter
        (fun (fname, _, _) ->
           if not (List.mem fname !seen) then
             err e.espan
               (Printf.sprintf
                  "'%s::%s' literal is missing payload field '%s'"
                  ename vname fname))
        vfields;
      (Reg home, Enum_ty ename)

and lower_field_read ctx env (e : expr) base fname : operand * ty =
  check_field_read ctx env e;
  match static_ty ctx env base with
  | Some (Map_ty _) | Some (Set_ty _) ->
      err e.espan
        (Printf.sprintf
           "maps and sets have no field '%s' in sla unit 10 \
            (use len(m) for the length)"
           fname)
  | Some (Struct_ty sname) ->
      let sl = struct_layout ctx e.espan sname in
      (match List.find_opt (fun (n, _, _) -> n = fname) sl.sl_fields with
       | None ->
           err e.espan
             (Printf.sprintf "struct '%s' has no field '%s'" sname fname)
       | Some (_, fty, off) ->
           let (home, _) = aggregate_home ctx env base in
           (match fty with
            | Prim Sa_types.Ptr ->
                let a = addr_of ctx home off in
                let p = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p a);
                let l = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = load %s+8 as u64" l a);
                Hashtbl.replace ctx.str_lens p l;
                (Reg p, Prim Sa_types.Ptr)
            | Prim t ->
                let r = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = load %s+%d as %s" r home off
                     (prim_name t));
                (Reg r, Prim t)
            | Raw_ptr ->
                let r = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = load %s+%d as ptr" r home off);
                (Reg r, Raw_ptr)
            | Box_ty _ | Refcell_ty _ ->
                (* Box/RefCell field: load the stored alloc base. *)
                let r = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = load %s+%d as ptr" r home off);
                (Reg r, fty)
            | Slice_ty _ ->
                (* Slice field: load the stored (ptr, len)
                   pair; stored views are durable by
                   construction (heap-copied at store time). *)
                let a = addr_of ctx home off in
                let (p, _l) = slice_pair_load ctx a in
                Hashtbl.replace ctx.str_durable p true;
                (Reg p, fty)
            | Ref_ty _ ->
                err e.espan
                  "reference fields are not in the sla unit 21 \
                   subset (references cannot be stored)"
            | Array_ty _ | Struct_ty _ | Enum_ty _ | Vec_ty _ ->
                (Reg (addr_of ctx home off), fty)
            | Map_ty _ | Set_ty _ ->
                err e.espan
                  "map/set fields are not in the sla unit 10 subset"
            | Closure_ty _ ->
                err e.espan
                  "closure fields are not in the sla unit 12 \
                   subset (closures cannot be stored)"
            | Iter_ty _ ->
                err e.espan
                  "iterator fields are not in the sla unit 20 \
                   subset (iterators cannot be stored)"
            | Ty_var _ | Generic_ty _ -> err e.espan "internal: generic type was not monomorphized"))
  | Some (Enum_ty ename) ->
      err e.espan
        (Printf.sprintf
           "enum '%s' values have no fields; use match to inspect \
            them"
           ename)
  | Some ty ->
      err e.espan
        (Printf.sprintf
           "field access on a value of type %s; only structs have \
            fields in sla unit 7"
           (ty_name ty))
  | None ->
      let (_home, bty) = aggregate_home ctx env base in
      err e.espan
        (Printf.sprintf
           "field access on a value of type %s; only structs have \
            fields in sla unit 7"
           (ty_name bty))

(* Lower one call argument against its parameter type.  A
   string argument travels as a (ptr, len) pair of SA
   arguments; everything else is a single argument. *)
and lower_arg ctx env (p : param) arg : string list =
  (* Borrow arguments (unit 11): a [^] parameter takes a
     [^place] argument, or a borrow parameter of the current
     function passed onward (already borrow-typed, as in the
     referee checker); a [^] argument against a plain
     parameter is a referee TypeMismatch, mirrored here as a
     loud error. *)
  let arg =
    match (p.pborrow, arg.edesc) with
    | true, Borrow inner -> inner
    | true, Ident name when Hashtbl.mem ctx.borrow_params name -> arg
    | true, _ ->
        err arg.espan
          (Printf.sprintf
             "argument for borrow parameter '%s' must be a \
              borrow argument (^place) in sla unit 11" p.pname)
    | false, Borrow _ ->
        err arg.espan
          (Printf.sprintf
             "borrow argument passed to plain parameter '%s' \
              (the referee rejects capability arguments to \
              plain parameters)" p.pname)
    | false, _ -> arg
  in
  (* unit 21 S4b-2: reading a view as a call argument
     (by value, [&view], or [^view]) is a view read; moving
     a view into a [^] parameter escapes it (referee
     BorrowEscape) *)
  (match place_root_of_expr arg with
   | Some root -> check_view_read ctx arg.espan root
   | None -> ());
  (if p.pborrow && view_origin_of_expr ctx arg <> None then
     err arg.espan
       (Printf.sprintf
          "borrow view escapes in sla unit 21 \
           (error.BorrowEscape: a borrow view may not be moved \
           into parameter '%s' — v1 borrows are non-escaping)"
          p.pname));
  (if p.pborrow then
     match arg.edesc with
     | Ident _ | Field _ -> ()
     | _ ->
         (* A consuming scalar/raw-ptr borrow parameter
            travels by value (unit 21 S3b L3b1), so a
            value move such as [^0] (the null handle) or
            [^cell[i]] needs no caller home; aggregate
            borrow parameters still require a place (a
            variable or field path, not an index). *)
         (match p.pty with
          | Prim Sa_types.Ptr ->
              err arg.espan
                "borrow argument must be a place (a variable or \
                 field path) in sla unit 11"
          | Prim _ | Raw_ptr -> ()
          | _ ->
              err arg.espan
                "borrow argument must be a place (a variable or \
                 field path) in sla unit 11"));
  (if p.pborrow then
     match place_of_expr arg with
     | Some place -> check_place_read ctx arg.espan place
     | None -> ());
  let p = norm_param p in
  (* Ref arguments (unit 21 slice S2): a [&] parameter takes a
     [&place] argument, or a [&] parameter of the current
     function passed onward (its slot pointer travels
     unchanged, via [ref_place_addr]); a [&] argument against
     a plain parameter is a loud error, mirroring the borrow
     rule above. *)
  let texts =
  if p.pref then begin
    let inner =
      match arg.edesc with
      | Ref inner -> inner
      | Ident name when Hashtbl.mem ctx.ref_params name -> arg
      | _ ->
          err arg.espan
            (Printf.sprintf
               "argument for & parameter '%s' must be a ref \
                argument (&place) in sla unit 21" p.pname)
    in
    [ ref_place_addr ctx env p inner ]
  end else begin
    (match arg.edesc with
     | Ref _ when p.pty <> Raw_ptr ->
         err arg.espan
           (Printf.sprintf
              "ref argument passed to plain parameter '%s' \
               in sla unit 21" p.pname)
     | _ -> ());
  match p.pty with
  | Ty_var _ | Generic_ty _ -> err arg.espan "internal: generic type was not monomorphized"
  | Ref_ty _ -> err arg.espan "internal: ref type was not normalised"
  | Slice_ty elem ->
      let (ptr, len, eelem) = slice_pair ctx env arg in
      if eelem <> elem then
        err arg.espan
          (Printf.sprintf
             "argument for '%s' has type %s, expected %s" p.pname
             (ty_name (Slice_ty eelem)) (ty_name p.pty));
      [ borrow_text ptr; len ]
  | Array_ty (elem, n) ->
      let (home, aelem, an) = lower_array_value ctx env arg in
      if Array_ty (aelem, an) <> Array_ty (elem, n) then
        err arg.espan
          (Printf.sprintf
             "argument for '%s' has type %s, expected %s" p.pname
             (ty_name (Array_ty (aelem, an))) (ty_name p.pty));
      [ home ]
  | Struct_ty _ | Enum_ty _ ->
      let (home, ty) = aggregate_home ctx env arg in
      if ty <> p.pty then
        err arg.espan
          (Printf.sprintf
             "argument for '%s' has type %s, expected %s" p.pname
             (ty_name ty) (ty_name p.pty));
      [ home ]
  | Vec_ty _ ->
      let (home, selem) = lower_vec_value ctx env ~expected:(match p.pty with Vec_ty e -> e | _ -> p.pty) arg in
      if Vec_ty selem <> p.pty then
        err arg.espan
          (Printf.sprintf
             "argument for '%s' has type %s, expected %s" p.pname
             (ty_name (Vec_ty selem)) (ty_name p.pty));
      [ home ]
  | Box_ty elem ->
      (* Box parameter (unit 21 S2a2): the alloc base travels
         as one ptr argument.  A plain by-value argument is
         clone-transferred (fresh block, payload word copied)
         so the source binding stays live, like a Vec
         argument; a [^] borrow argument passes the base
         itself. *)
      box_check_elem arg.espan elem;
      let (opnd, ty) = lower_expr ctx env ~expected:(Some p.pty) arg in
      if ty <> p.pty then
        err arg.espan
          (Printf.sprintf
             "argument for '%s' has type %s, expected %s" p.pname
             (ty_name ty) (ty_name p.pty));
      if p.pborrow then [ operand_text opnd ]
      else begin
        let (base, mat) = ptr_reg_of ctx opnd in
        let nb = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = alloc 8" nb);
        let w = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = load %s+0 as u64" w base);
        emit ctx (Printf.sprintf "store %s+0, %s as u64" nb w);
        if mat then emit ctx (Printf.sprintf "!%s" base);
        [ nb ]
      end
  | Refcell_ty elem ->
      (* RefCell parameter (unit 21 S3a L5): the alloc base
         travels as one ptr argument, clone-transferred like
         Box; a [^] borrow argument passes the base itself. *)
      let (opnd, ty) = lower_expr ctx env ~expected:(Some p.pty) arg in
      if ty <> p.pty then
        err arg.espan
          (Printf.sprintf
             "argument for '%s' has type %s, expected %s" p.pname
             (ty_name ty) (ty_name p.pty));
      if p.pborrow then [ operand_text opnd ]
      else [ refcell_clone ctx arg.espan opnd elem ]
  | Map_ty _ | Set_ty _ ->
      err arg.espan
        "map/set parameters are not in the sla unit 10 subset          (generic parameter annotations are outside the subset)"
  | Closure_ty _ ->
      err arg.espan
        "closure parameters are not in the sla unit 12 \
         subset (closures cannot be passed)"
  | Iter_ty _ ->
      err arg.espan
        "iterator parameters are not in the sla unit 20 \
         subset (iterators cannot be passed)"
  | Prim Sa_types.Ptr ->
      let (t, l) = string_operand ctx env arg in
      (* Unit 18: a by-value String argument transfers
         ownership to the callee. *)
      (match arg.edesc with
       | Ident name ->
           mark_string_moved ctx name t
             (Printf.sprintf
                "by the by-value argument for parameter '%s'"
                p.pname)
       | _ -> ());
      [ borrow_text t; l ]
  | Raw_ptr ->
      (match arg.edesc with
       | Ref inner ->
           (* [&place] for a plain [ptr] parameter (unit 21
              slice S4b-1 G4): the SA extern surface takes
              the place address; see [place_addr_as_ptr]. *)
           [ place_addr_as_ptr ctx env p inner ]
       | _ ->
           let opnd = lower_raw_ptr_arg ctx env arg in
           [ operand_text opnd ])
  | Prim _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:(Some p.pty) arg in
      if ty <> p.pty then
        (match (ty, p.pty) with
         | Prim _, Prim _ ->
             [ operand_text (coerce ctx arg.espan opnd ty p.pty) ]
         | Raw_ptr, Prim pt when is_integer_ty pt ->
             (* A raw pointer passed where an integer handle is
                expected drops its capability at the same width
                (the wrap surfaces carry buffer handles as
                [ptr] fields over [u64] extern handles).  The
                drop casts a [ptr_add] view of the source, so
                the cast consumes only the view and the source
                capability stays live for later uses (unit 21
                S3b L3b1: a [ptr] node parameter feeds several
                handle calls); a capability register passed as
                a plain value traps, and a cast of a borrow is
                not SA syntax. *)
             let (base, mat) = ptr_reg_of ctx opnd in
             let view = fresh_reg ctx in
             emit ctx (Printf.sprintf "%s = ptr_add %s, 0" view base);
             let r = fresh_reg ctx in
             emit ctx (Printf.sprintf "%s = %s as u64" r view);
             if mat then emit ctx (Printf.sprintf "!%s" base);
             [ operand_text
                 (coerce ctx arg.espan (Reg r) (Prim Sa_types.U64) p.pty) ]
         | _ ->
             err arg.espan
               (Printf.sprintf
                  "argument for '%s' has type %s, expected %s"
                  p.pname (ty_name ty) (ty_name p.pty)))
      else [ operand_text opnd ]
  end
  in
  (* unit 19: a by-value argument consumes an owned place;
     borrow and ref arguments do not.  A [^] scalar or raw
     pointer parameter is the consuming form (the wrap
     surfaces release handles through it), so its argument
     place is consumed like a by-value argument. *)
  let scalar_consume =
    match p.pty with
    | Prim Sa_types.Ptr -> false
    | Prim _ | Raw_ptr -> p.pborrow
    | _ -> false
  in
  if (not p.pborrow || scalar_consume) && not p.pref then
    consume_place_expr ctx env arg
      (Printf.sprintf "by the by-value argument for parameter '%s'"
         p.pname)
      ~record_loop_ident:false;
  (* A consuming [^] scalar argument moves its place outright
     (a released handle must not be read again), where a plain
     by-value scalar argument keeps copy semantics. *)
  if scalar_consume then
    (match place_of_expr arg with
     | Some place ->
         mark_place_moved ctx env arg.espan place
           (Printf.sprintf
              "by the consuming argument for parameter '%s'" p.pname)
     | None -> ());
  texts

(* Shared call lowering for plain functions, methods and
   associated functions.  [f.params] excludes the receiver;
   [receiver] carries the receiver home for methods.
   Aggregate returns travel through a caller-allocated
   out-parameter home passed first. *)
and lower_user_call ctx env (e : expr) (f : func_decl) args receiver
    : operand * ty =
  (* [f.params] includes the [self] receiver for methods; the
     call-site arguments cover only the remaining parameters. *)
  let call_params =
    match receiver with
    | Some _ -> List.tl f.params
    | None -> f.params
  in
  if f.is_variadic then begin
    if List.length args < List.length call_params then
      err e.espan
        (Printf.sprintf
           "function '%s' expects at least %d arguments, got %d"
           (display_fname f.fname) (List.length call_params)
           (List.length args))
  end else if List.length args <> List.length call_params then
    err e.espan
      (Printf.sprintf "function '%s' expects %d arguments, got %d"
         (display_fname f.fname) (List.length call_params)
         (List.length args));
  (* A fallible ([T!]) extern returns its ABI container in a
     register (status at +0, payload at its C-aligned offset),
     not through an out-home; the call materialises the
     [Result<T, i32>] value from the container (unit 21). *)
  let fallible_ext =
    if f.is_extern then
      match f.ret_ty with
      | Enum_ty n -> res_payloads_ty ctx n
      | _ -> None
    else None
  in
  let out_home =
    match (fallible_ext, f.ret_ty) with
    | Some _, _ -> None
    | None, (Struct_ty _ | Enum_ty _) ->
        Some (aggregate_alloc ctx (aggregate_size ctx e.espan f.ret_ty))
    | None, Vec_ty _ -> Some (vec_home_alloc ctx)
    | None, Array_ty (elem, n) -> Some (array_home ctx e.espan elem n)
    | None, (Prim Sa_types.Ptr | Slice_ty _) ->
        (* String and slice returns travel through a
           caller-allocated (ptr, len) pair home passed first,
           like aggregate out-homes. *)
        let pair = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = stack_alloc 16" pair);
        Some pair
    | _ -> None
  in
  let nfixed = List.length call_params in
  let fixed_args = List.filteri (fun i _ -> i < nfixed) args in
  let trailing_args = List.filteri (fun i _ -> i >= nfixed) args in
  (* Borrow conflict (unit 21 slice S2, referee
     test_error_view_args_copy_read_move_hazard): one call may
     not both borrow a root (a [&]/[^] argument) and move an
     owned field place of that root by value — the callee's
     view would observe the moved-from field.  Copy scalar
     reads of the borrowed root stay exempt (DEF-12); only a
     true move (an owned field place, the places
     [consume_place_expr] marks moved) conflicts. *)
  let borrowed_places =
    List.filter_map
      (fun (p, arg) ->
         if p.pref || p.pborrow then
           let inner =
             match arg.edesc with
             | Ref inner | Borrow inner -> inner
             | _ -> arg
           in
           place_of_expr inner
         else None)
      (List.combine call_params fixed_args)
  in
  (* Borrow conflict (unit 21 S3a, muse 65086; referee view
     stage 1): one call may not borrow two overlapping places
     (same place, or one a prefix of the other) when the
     callee writes through at least one of the two borrow
     parameters — the writes would alias.  Disjoint field
     places and overlapping read-only borrows stay legal
     (test_unit_view_types_stage1).  Parameter write behaviour
     comes from the transitive may-write summary (D8). *)
  let borrowed_args =
    List.filter_map
      (fun (i, (p, arg)) ->
         if p.pref || p.pborrow then
           let inner =
             match arg.edesc with
             | Ref inner | Borrow inner -> inner
             | _ -> arg
           in
           match place_of_expr inner with
           | Some place ->
               Some
                 ( i + (match receiver with Some _ -> 1 | None -> 0),
                   p, place, arg.espan )
           | None -> None
         else None)
      (List.mapi (fun i x -> (i, x)) (List.combine call_params fixed_args))
  in
  List.iter
    (fun (i, pi, place_i, _) ->
       List.iter
         (fun (j, pj, place_j, span_j) ->
            if i < j
               && (place_is_prefix place_i place_j
                   || place_is_prefix place_j place_i)
               && (param_may_write ctx f i || param_may_write ctx f j)
            then
              err span_j
                (Printf.sprintf
                   "borrow conflict in sla unit 21 \
                    (error.BorrowConflict: this call borrows '%s' \
                    for parameter '%s' and '%s' for parameter \
                    '%s', and '%s' writes through at least one of \
                    them — overlapping borrows in one call would \
                    alias; borrow disjoint fields or split the \
                    call)"
                   place_i pi.pname place_j pj.pname
                   (display_fname f.fname)))
         borrowed_args)
    borrowed_args;
  (* unit 21 S3a: a borrow argument the callee writes
     through also conflicts with a live local borrow of an
     overlapping place (the call's write would alias it),
     unless the argument itself goes through that borrow *)
  List.iter
    (fun (i, _p, place, span) ->
       if param_may_write ctx f i then
         check_write_against_borrows ctx span
           (resolve_borrow_place ctx place)
           (borrow_group_of ctx (place_root place)))
    borrowed_args;
  List.iter
    (fun (p, arg) ->
       if (not p.pref) && not p.pborrow then
         match (place_of_expr arg, static_ty ctx env arg) with
         | Some place, Some ty
           when (match arg.edesc with Field _ -> true | _ -> false)
                && ty_is_owned ctx arg.espan [] ty ->
             List.iter
               (fun borrowed ->
                  if
                    place_is_prefix borrowed place
                    || place_is_prefix place borrowed
                  then
                    err arg.espan
                      (Printf.sprintf
                         "borrow conflict in sla unit 21 \
                          (error.BorrowConflict: this call borrows \
                          '%s' while also passing '%s' by value, \
                          which moves the owned field out of the \
                          borrowed root — the callee's view would \
                          observe the moved-from field; clone the \
                          field first or split the call)"
                         borrowed place))
               borrowed_places
         | _ -> ())
    (List.combine call_params fixed_args);
  let arg_texts =
    List.concat (List.map2 (lower_arg ctx env) call_params fixed_args)
  in
  (* unit 21 S4b-2: call invalidation (referee
     noteCallInvalidation).  A completed call kills every
     live view whose origin root it was handed, unless the
     argument feeds the origin parameter of an
     origin-annotated callee (the view-forwarding shape).
     Extern frees, moves and unknown-effect calls all land
     here: a root passed to any other call may be
     invalidated by it, so the conservative default is
     may-invalidate.  The referee's D8 read-only-summary
     fallback for unannotated borrow-returning callees is
     not modelled: reference returns are outside this
     subset, so no passing program can reach it. *)
  List.iter
    (fun ((p : param), arg) ->
       if f.ret_borrow_origin <> Some p.pname then
         match place_root_of_expr arg with
         | Some root -> invalidate_view_origin ctx root
         | None -> ())
    (List.combine call_params fixed_args);
  (* Variadic trailing arguments (unit 21 S1c2) travel in a
     caller-allocated buffer of 8-byte slots passed as the
     hidden [__sla_va] argument; the callee's [va_next_*]
     reads advance a cursor over it.  Integer/bool values
     store sign-extended as [i64], floats as [f64] bits,
     raw pointers as [ptr]; anything else is rejected
     loudly. *)
  let va_texts =
    if not f.is_variadic then []
    else begin
      let buf = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = stack_alloc %d" buf
           (8 * max 1 (List.length trailing_args)));
      List.iteri
        (fun i arg ->
           let (val_text, store_ty) =
             match static_ty ctx env arg with
             | Some (Prim Sa_types.F64) | Some (Prim Sa_types.F32) ->
                 let (opnd, ty) =
                   lower_expr ctx env
                     ~expected:(Some (Prim Sa_types.F64)) arg
                 in
                 ( operand_text
                     (coerce ctx arg.espan opnd ty (Prim Sa_types.F64)),
                   "f64" )
             | Some Raw_ptr ->
                 (operand_text (lower_raw_ptr_arg ctx env arg), "ptr")
             | Some (Prim Sa_types.Ptr) ->
                 err arg.espan
                   "string variadic trailing arguments are not                     in the sla unit 21 subset"
             | Some (Prim t) when is_integer_ty t || t = Sa_types.I1 ->
                 let (opnd, ty) =
                   lower_expr ctx env
                     ~expected:(Some (Prim Sa_types.I64)) arg
                 in
                 ( operand_text
                     (coerce ctx arg.espan opnd ty (Prim Sa_types.I64)),
                   "i64" )
             | Some ty ->
                 err arg.espan
                   (Printf.sprintf
                      "variadic trailing argument of type %s is                        not in the sla unit 21 subset (integer,                        float and ptr trailing arguments only)"
                      (ty_name ty))
             | None ->
                 let (opnd, ty) =
                   lower_expr ctx env
                     ~expected:(Some (Prim Sa_types.I64)) arg
                 in
                 (match ty with
                  | Prim t when is_integer_ty t || t = Sa_types.I1 ->
                      ( operand_text
                          (coerce ctx arg.espan opnd ty
                             (Prim Sa_types.I64)),
                        "i64" )
                  | _ ->
                      err arg.espan
                        (Printf.sprintf
                           "variadic trailing argument of type %s                             is not in the sla unit 21 subset"
                           (ty_name ty)))
           in
           let addr = fresh_reg ctx in
           emit ctx
             (Printf.sprintf "%s = ptr_add %s, %d" addr buf (i * 8));
           emit ctx
             (Printf.sprintf "store %s+0, %s as %s" addr val_text
                store_ty);
           emit ctx (Printf.sprintf "!%s" addr))
        trailing_args;
      [ buf ]
    end
  in
  (* Trailing variadic arguments invalidate like fixed
     ones, after their own lowering (see above). *)
  List.iter
    (fun arg ->
       match place_root_of_expr arg with
       | Some root -> invalidate_view_origin ctx root
       | None -> ())
    trailing_args;
  let all_texts =
    (match out_home with Some h -> [ h ] | None -> [])
    @ (match receiver with Some h -> [ h ] | None -> [])
    @ arg_texts @ va_texts
  in
  let call_text =
    Printf.sprintf "call @%s(%s)" f.fname (String.concat ", " all_texts)
  in
  match f.ret_ty with
  | Enum_ty tname when fallible_ext <> None ->
      let (ok_ty, _err_ty) = Option.get fallible_ext in
      let el = enum_layout ctx e.espan tname in
      let (_, ok_disc, ok_fields, _) =
        List.find (fun (n, _, _, _) -> n = "Ok") el.el_variants
      in
      let (_, err_disc, err_fields, _) =
        List.find (fun (n, _, _, _) -> n = "Err") el.el_variants
      in
      let ok_off =
        match ok_fields with [ (_, _, off) ] -> off | _ -> 8
      in
      let err_off =
        match err_fields with [ (_, _, off) ] -> off | _ -> 8
      in
      let home = aggregate_alloc ctx el.el_size in
      let c = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = %s" c call_text);
      drain_pending ctx;
      let status = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as i32" status c);
      let ok = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, 0" ok status);
      let l_ok = fresh_label ctx "FALLIBLE_OK" in
      let l_err = fresh_label ctx "FALLIBLE_ERR" in
      let l_end = fresh_label ctx "FALLIBLE_END" in
      emit_terminator ctx
        (Printf.sprintf "br %s -> %s, %s" ok l_ok l_err);
      emit_label ctx l_ok;
      emit ctx (Printf.sprintf "store %s+0, %Ld as i64" home ok_disc);
      (match ok_ty with
       | Prim t ->
           (* The payload sits at its C-aligned offset past
              the i32 status word (i32 at +4, wider at +8) and
              is loaded only on the Ok arm. *)
           let poff = if elem_stride t <= 4 then 4 else 8 in
           let pv = fresh_reg ctx in
           emit ctx
             (Printf.sprintf "%s = load %s+%d as %s" pv c poff
                (prim_name t));
           emit ctx
             (Printf.sprintf "store %s+%d, %s as %s" home ok_off pv
                (prim_name t))
       | Raw_ptr ->
           let pv = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+8 as ptr" pv c);
           emit ctx
             (Printf.sprintf "store %s+%d, %s as ptr" home ok_off pv)
       | _ ->
           err e.espan
             (Printf.sprintf
                "fallible extern payload of type %s is not in \
                 the sla unit 21 subset (scalar and ptr \
                 payloads only)"
                (ty_name ok_ty)));
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_err;
      emit ctx (Printf.sprintf "store %s+0, %Ld as i64" home err_disc);
      emit ctx
        (Printf.sprintf "store %s+%d, %s as i32" home err_off status);
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_end;
      (* The fallible container register is a live owned
         register once its status and payload are copied out;
         SA has no implicit drops, so release it. *)
      emit ctx (Printf.sprintf "!%s" c);
      (Reg home, f.ret_ty)
  | Prim Sa_types.Void ->
      emit ctx call_text;
      drain_pending ctx;
      (Imm "0", Prim Sa_types.Void)
  | Struct_ty _ | Enum_ty _ | Vec_ty _ | Array_ty _ ->
      emit ctx call_text;
      drain_pending ctx;
      (Reg (Option.get out_home), f.ret_ty)
  | Prim Sa_types.Ptr ->
      emit ctx call_text;
      drain_pending ctx;
      let pair = Option.get out_home in
      let p = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p pair);
      let l = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" l pair);
      Hashtbl.replace ctx.str_lens p l;
      (Reg p, Prim Sa_types.Ptr)
  | Slice_ty _ ->
      emit ctx call_text;
      drain_pending ctx;
      let pair = Option.get out_home in
      let (p, _l) = slice_pair_load ctx pair in
      Hashtbl.replace ctx.str_durable p true;
      (Reg p, f.ret_ty)
  | _ ->
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = %s" r call_text);
      drain_pending ctx;
      (Reg r, f.ret_ty)

(* Closure parameter annotations in this subset (unit 12):
   integer/bool/float/string scalars only. *)
and validate_closure_params span (params : closure_param list) =
  List.iter
    (fun (p : closure_param) ->
       match p.cpty with
       | None -> ()
       | Some (Prim t)
         when is_integer_ty t || is_float_ty t || t = Sa_types.I1
              || t = Sa_types.Ptr -> ()
       | Some (Prim Sa_types.F32) ->
           err span
             (Printf.sprintf
                "closure parameter '%s' has type f32; f32 is \
                 not in the sla unit 9 subset (floats are f64)"
                p.cpname)
       | Some ty ->
           err span
             (Printf.sprintf
                "closure parameter '%s' has type %s; closure \
                 parameters are integer/bool/float/string in \
                 sla unit 12"
                p.cpname (ty_name ty)))
    params

(* Inline closure call (unit 12), mirroring the referee's
   genClosureCall: arguments are evaluated in the caller's
   environment, parameters bind to fresh slots, and the body
   is lowered over the definition-point environment ([denv])
   with the parameters in front.  Scalar captures were
   pinned at the definition point, so body reads observe
   assignments made after the binding, as the referee's
   expansion-point resolution does.  Results are limited to
   scalar/string/void values. *)
and lower_closure_call ctx env (e : expr)
    (params : closure_param list) (body : expr) (denv : env) args
    : operand * ty =
  if List.length args <> List.length params then
    err e.espan
      (Printf.sprintf "closure expects %d arguments, got %d"
         (List.length params) (List.length args));
  validate_closure_params e.espan params;
  if ctx.closure_depth >= 64 then
    err e.espan
      "closure expansion nested too deeply in sla unit 12 \
       (inline expansion limit 64)";
  ctx.closure_depth <- ctx.closure_depth + 1;
  let bind_param (p : closure_param) arg =
    let annotated =
      match p.cpty with
      | Some (Prim t) -> Some t
      | _ -> None
    in
    let string_arg =
      match annotated with
      | Some Sa_types.Ptr -> true
      | Some _ -> false
      | None ->
          (match static_ty ctx env arg with
           | Some (Prim Sa_types.Ptr) -> true
           | _ -> false)
    in
    if string_arg then begin
      let (text, len_text) = string_operand ctx env arg in
      Hashtbl.replace ctx.str_lens text len_text;
      (p.cpname, (text, Prim Sa_types.Ptr, false))
    end else begin
      let expected = Option.map (fun t -> Prim t) annotated in
      let (opnd, aty) = lower_expr ctx env ~expected arg in
      let pty =
        match annotated with Some t -> Prim t | None -> aty
      in
      match pty with
      | Prim Sa_types.Ptr ->
          let text = operand_text opnd in
          (match Hashtbl.find_opt ctx.str_lens text with
           | Some _ -> (p.cpname, (text, Prim Sa_types.Ptr, false))
           | None ->
               err arg.espan
                 (Printf.sprintf
                    "argument for closure parameter '%s' is a \
                     string without a known length in sla \
                     unit 12"
                    p.cpname))
      | Prim t when is_integer_ty t || is_float_ty t || t = Sa_types.I1 ->
          let opnd = coerce ctx arg.espan opnd aty pty in
          ctx.reg_counter <- ctx.reg_counter + 1;
          let reg = Printf.sprintf "%s_%d" p.cpname ctx.reg_counter in
          let v = copy_operand ctx arg.espan opnd t in
          (match v with
           | Imm txt ->
               emit ctx
                 (Printf.sprintf "%s = %s as %s" reg txt (prim_name t))
           | Reg r ->
               if r <> reg then emit ctx (Printf.sprintf "%s = %s" reg r));
          (p.cpname, (reg, pty, false))
      | _ ->
          err arg.espan
            (Printf.sprintf
               "argument for closure parameter '%s' has type \
                %s; closure parameters are \
                integer/bool/float/string in sla unit 12"
               p.cpname (ty_name aty))
    end
  in
  let bindings =
    List.rev
      (List.fold_left2
         (fun acc p arg -> bind_param p arg :: acc)
         [] params args)
  in
  let body_env = bindings @ denv in
  let result =
    match static_ty ctx body_env body with
    | Some (Prim Sa_types.Ptr) ->
        let (text, len_text) = string_operand ctx body_env body in
        Hashtbl.replace ctx.str_lens text len_text;
        (Imm text, Prim Sa_types.Ptr)
    | _ ->
        let (opnd, rty) = lower_expr ctx body_env ~expected:None body in
        (match rty with
         | Prim Sa_types.Ptr ->
             let text = operand_text opnd in
             if Hashtbl.mem ctx.str_lens text then (opnd, rty)
             else
               err e.espan
                 "closure string result lost its length in \
                  sla unit 12"
         | Prim Sa_types.Void -> (Imm "0", Prim Sa_types.Void)
         | Prim t
           when is_integer_ty t || is_float_ty t || t = Sa_types.I1 ->
             (opnd, rty)
         | _ ->
             err e.espan
               (Printf.sprintf
                  "closure result of type %s is not in the sla \
                   unit 12 subset (closure results are \
                   integer/bool/float/string/void)"
                  (ty_name rty)))
  in
  ctx.closure_depth <- ctx.closure_depth - 1;
  result

(* [Option] method surface (unit 13), mirroring the SA
   stdlib [OPTION_*] macros: [is_some]/[is_none] compare
   the tag, [unwrap] panics 17 on [None] (the referee's
   OPTION_UNWRAP panic), [unwrap_or] evaluates its default
   eagerly (the macro binds it first), [unwrap_or_else]
   expands its closure only on the [None] edge, and
   [map]/[and_then] expand their closure only on the
   [Some] edge with the payload bound to the parameter. *)
and lower_option_method ctx env (e : expr) recv tname payload mname args
    : operand * ty =
  let (home, _ty) = aggregate_home ctx env recv in
  let el = enum_layout ctx e.espan tname in
  let (_, some_disc, some_fields, _) =
    List.find (fun (n, _, _, _) -> n = "Some") el.el_variants
  in
  let payload_off =
    match some_fields with [ (_, _, off) ] -> off | _ -> 8
  in
  let opt_closure c =
    match c.edesc with
    | Closure (params, body) -> (params, body, env)
    | Ident name ->
        let (reg, ty, _pinned) = lookup_env c.espan env name in
        (match ty with
         | Closure_ty _ ->
             (match Hashtbl.find_opt ctx.closure_lits reg with
              | Some (params, body, denv) -> (params, body, denv)
              | None ->
                  err c.espan
                    "closure binding lost its literal in sla unit 13")
         | _ ->
             err c.espan
               "Option.map/and_then/unwrap_or_else argument must \
                be a closure literal or closure binding in sla \
                unit 13")
    | _ ->
        err c.espan
          "Option.map/and_then/unwrap_or_else argument must be \
           a closure literal or closure binding in sla unit 13"
  in
  let bind_default d =
    match payload with
    | Prim Sa_types.Ptr ->
        let (text, len_text) = string_operand ctx env d in
        Hashtbl.replace ctx.str_lens text len_text;
        ("__sla_opt_default", (text, payload, false)) :: env
    | Prim _ ->
        let (opnd, ty) = lower_expr ctx env ~expected:(Some payload) d in
        let opnd = coerce ctx d.espan opnd ty payload in
        ("__sla_opt_default", (operand_text opnd, payload, false)) :: env
    | Struct_ty _ | Enum_ty _ ->
        let (h, ty) = aggregate_home ctx env d in
        if ty <> payload then
          err d.espan
            (Printf.sprintf
               "unwrap_or default has type %s, expected %s"
               (ty_name ty) (ty_name payload));
        ("__sla_opt_default", (h, payload, true)) :: env
    | Array_ty (elem, n) ->
        let (h, selem, sn) = lower_array_value ctx env d in
        if Array_ty (selem, sn) <> Array_ty (elem, n) then
          err d.espan
            (Printf.sprintf
               "unwrap_or default has type %s, expected %s"
               (ty_name (Array_ty (selem, sn))) (ty_name payload));
        ("__sla_opt_default", (h, payload, true)) :: env
    | _ ->
        err d.espan
          (Printf.sprintf
             "Option payloads of type %s are not in the sla unit \
              13 subset"
             (ty_name payload))
  in
  let payload_tail name =
    { stmts = []; tail = Some { edesc = Ident name; espan = e.espan } }
  in
  let branch_on_tag () =
    let tag = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
    let c = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = eq %s, %Ld" c tag some_disc);
    let l_some = fresh_label ctx "OPT_SOME" in
    let l_none = fresh_label ctx "OPT_NONE" in
    let l_end = fresh_label ctx "OPT_END" in
    emit_terminator ctx
      (Printf.sprintf "br %s -> %s, %s" c l_some l_none);
    (l_some, l_none, l_end)
  in
  match (mname, args) with
  | "is_some", [] ->
      let tag = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
      let c = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, %Ld" c tag some_disc);
      (Reg c, Prim Sa_types.I1)
  | "is_none", [] ->
      let tag = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
      let c = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, 0" c tag);
      (Reg c, Prim Sa_types.I1)
  | "is_some", _ | "is_none", _ ->
      err e.espan (Printf.sprintf "%s takes no arguments" mname)
  | "unwrap", [] ->
      (match payload with
       | Prim Sa_types.Ptr ->
           let pair = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = stack_alloc 16" pair);
           let (l_some, l_none, l_end) = branch_on_tag () in
           emit_label ctx l_some;
           copy_bytes ctx pair (addr_of ctx home payload_off) 16;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_none;
           emit_terminator ctx "panic(17)";
           emit_label ctx l_end;
           let p = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p pair);
           let l = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+8 as u64" l pair);
           Hashtbl.replace ctx.str_lens p l;
           Hashtbl.replace ctx.str_durable p false;
           (Reg p, Prim Sa_types.Ptr)
       | _ ->
           let result = make_result_slot ctx e.espan payload 1 in
           let (l_some, l_none, l_end) = branch_on_tag () in
           emit_label ctx l_some;
           let env' =
             bind_payload_field ctx env e.espan home payload payload_off
               "__sla_opt_payload"
           in
           lower_block_into ctx env' (payload_tail "__sla_opt_payload")
             result;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_none;
           emit_terminator ctx "panic(17)";
           emit_label ctx l_end;
           result_operand result)
  | "unwrap", _ -> err e.espan "unwrap takes no arguments"
  | "unwrap_or", [ d ] ->
      let env_d = bind_default d in
      (match payload with
       | Prim Sa_types.Ptr ->
           let pair = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = stack_alloc 16" pair);
           let (l_some, l_none, l_end) = branch_on_tag () in
           emit_label ctx l_some;
           copy_bytes ctx pair (addr_of ctx home payload_off) 16;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_none;
           let (text, len_text) =
             string_operand ctx env_d
               { edesc = Ident "__sla_opt_default"; espan = e.espan }
           in
           emit ctx (Printf.sprintf "store %s+0, %s as ptr" pair text);
           emit ctx (Printf.sprintf "store %s+8, %s as u64" pair len_text);
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_end;
           let p = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p pair);
           let l = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+8 as u64" l pair);
           Hashtbl.replace ctx.str_lens p l;
           Hashtbl.replace ctx.str_durable p false;
           (Reg p, Prim Sa_types.Ptr)
       | _ ->
           let result = make_result_slot ctx e.espan payload 1 in
           let (l_some, l_none, l_end) = branch_on_tag () in
           emit_label ctx l_some;
           let env' =
             bind_payload_field ctx env e.espan home payload payload_off
               "__sla_opt_payload"
           in
           lower_block_into ctx env' (payload_tail "__sla_opt_payload")
             result;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_none;
           lower_block_into ctx env_d (payload_tail "__sla_opt_default")
             result;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_end;
           result_operand result)
  | "unwrap_or", _ -> err e.espan "unwrap_or takes exactly one argument"
  | "unwrap_or_else", [ c ] ->
      let (params, body, denv) = opt_closure c in
      if params <> [] then
        err e.espan
          "Option.unwrap_or_else takes a zero-parameter closure \
           in sla unit 13";
      if ctx.closure_depth >= 64 then
        err e.espan
          "closure expansion nested too deeply in sla unit 13 \
           (inline expansion limit 64)";
      ctx.closure_depth <- ctx.closure_depth + 1;
      let result =
        match payload with
        | Prim Sa_types.Ptr ->
            let pair = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = stack_alloc 16" pair);
            let (l_some, l_none, l_end) = branch_on_tag () in
            emit_label ctx l_some;
            copy_bytes ctx pair (addr_of ctx home payload_off) 16;
            emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
            emit_label ctx l_none;
            let (text, len_text) = string_operand ctx denv body in
            emit ctx (Printf.sprintf "store %s+0, %s as ptr" pair text);
            emit ctx
              (Printf.sprintf "store %s+8, %s as u64" pair len_text);
            emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
            emit_label ctx l_end;
            let p = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p pair);
            let l = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = load %s+8 as u64" l pair);
            Hashtbl.replace ctx.str_lens p l;
            Hashtbl.replace ctx.str_durable p false;
            (Reg p, Prim Sa_types.Ptr)
        | _ ->
            let result = make_result_slot ctx e.espan payload 1 in
            let (l_some, l_none, l_end) = branch_on_tag () in
            emit_label ctx l_some;
            let env' =
              bind_payload_field ctx env e.espan home payload payload_off
                "__sla_opt_payload"
            in
            lower_block_into ctx env' (payload_tail "__sla_opt_payload")
              result;
            emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
            emit_label ctx l_none;
            lower_block_into ctx denv
              { stmts = []; tail = Some body } result;
            emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
            emit_label ctx l_end;
            result_operand result
      in
      ctx.closure_depth <- ctx.closure_depth - 1;
      result
  | "unwrap_or_else", _ ->
      err e.espan
        "unwrap_or_else takes exactly one argument (a closure)"
  | "map", [ c ] ->
      let u =
        match opt_closure_result_ty ctx env payload c with
        | Some u -> u
        | None ->
            err e.espan
              "cannot infer the Option.map result type in sla \
               unit 13"
      in
      let rname = opt_enum_name u in
      let rel = enum_layout ctx e.espan rname in
      let (_, rdisc, rfields, _) =
        List.find (fun (n, _, _, _) -> n = "Some") rel.el_variants
      in
      let u_off = match rfields with [ (_, _, off) ] -> off | _ -> 8 in
      let (params, body, denv) = opt_closure c in
      let pname =
        match params with
        | [ p ] -> p.cpname
        | _ ->
            err e.espan
              "Option.map takes a one-parameter closure in sla \
               unit 13"
      in
      if ctx.closure_depth >= 64 then
        err e.espan
          "closure expansion nested too deeply in sla unit 13 \
           (inline expansion limit 64)";
      ctx.closure_depth <- ctx.closure_depth + 1;
      let result_home = aggregate_alloc ctx rel.el_size in
      let (l_some, l_none, l_end) = branch_on_tag () in
      emit_label ctx l_some;
      let env' =
        bind_payload_field ctx denv e.espan home payload payload_off pname
      in
      store_value_at ctx env' e.espan result_home u_off u body;
      emit ctx (Printf.sprintf "store %s+0, %Ld as i64" result_home rdisc);
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_none;
      emit ctx (Printf.sprintf "store %s+0, 0 as i64" result_home);
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_end;
      ctx.closure_depth <- ctx.closure_depth - 1;
      (Reg result_home, Enum_ty rname)
  | "map", _ ->
      err e.espan "map takes exactly one argument (a closure)"
  | "and_then", [ c ] ->
      let rty =
        match opt_closure_result_ty ctx env payload c with
        | Some (Enum_ty rname) when opt_payload_ty ctx rname <> None ->
            Enum_ty rname
        | Some t ->
            err e.espan
              (Printf.sprintf
                 "Option.and_then closure returns %s; it must \
                  return an Option in sla unit 13"
                 (ty_name t))
        | None ->
            err e.espan
              "cannot infer the Option.and_then result type in \
               sla unit 13"
      in
      let (params, body, denv) = opt_closure c in
      let pname =
        match params with
        | [ p ] -> p.cpname
        | _ ->
            err e.espan
              "Option.and_then takes a one-parameter closure in \
               sla unit 13"
      in
      if ctx.closure_depth >= 64 then
        err e.espan
          "closure expansion nested too deeply in sla unit 13 \
           (inline expansion limit 64)";
      ctx.closure_depth <- ctx.closure_depth + 1;
      let result_home =
        aggregate_alloc ctx (aggregate_size ctx e.espan rty)
      in
      let (l_some, l_none, l_end) = branch_on_tag () in
      emit_label ctx l_some;
      let env' =
        bind_payload_field ctx denv e.espan home payload payload_off pname
      in
      let (src, sty) = aggregate_home ctx env' body in
      if sty <> rty then
        err body.espan
          (Printf.sprintf
             "Option.and_then closure returns %s, expected %s"
             (ty_name sty) (ty_name rty));
      copy_aggregate ctx e.espan result_home src rty;
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_none;
      emit ctx (Printf.sprintf "store %s+0, 0 as i64" result_home);
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_end;
      ctx.closure_depth <- ctx.closure_depth - 1;
      (Reg result_home, rty)
  | "and_then", _ ->
      err e.espan "and_then takes exactly one argument (a closure)"
  | _ ->
      err e.espan
        (Printf.sprintf
           "Option has no method '%s' in sla unit 13 (the Option \
            method surface is is_some, is_none, unwrap, \
            unwrap_or, unwrap_or_else, map, and and_then)"
           mname)

(* [Result] method surface (unit 14), mirroring the SA
   stdlib [RESULT_*] macros and the referee codegen:
   [is_ok]/[is_err] compare the tag ([Ok] = 0), [unwrap]
   panics 17 on [Err] (the referee's RESULT_UNWRAP panic),
   and [unwrap_or] evaluates its default eagerly (the macro
   binds it first). *)
and lower_result_method ctx env (e : expr) recv tname (ok_ty, _err_ty)
    mname args : operand * ty =
  let (home, _ty) = aggregate_home ctx env recv in
  let el = enum_layout ctx e.espan tname in
  let (_, ok_disc, ok_fields, _) =
    List.find (fun (n, _, _, _) -> n = "Ok") el.el_variants
  in
  let (_, err_disc, _, _) =
    List.find (fun (n, _, _, _) -> n = "Err") el.el_variants
  in
  let ok_off =
    match ok_fields with [ (_, _, off) ] -> off | _ -> 8
  in
  let bind_default d =
    match ok_ty with
    | Prim Sa_types.Ptr ->
        let (text, len_text) = string_operand ctx env d in
        Hashtbl.replace ctx.str_lens text len_text;
        ("__sla_res_default", (text, ok_ty, false)) :: env
    | Prim _ ->
        let (opnd, ty) = lower_expr ctx env ~expected:(Some ok_ty) d in
        let opnd = coerce ctx d.espan opnd ty ok_ty in
        ("__sla_res_default", (operand_text opnd, ok_ty, false)) :: env
    | Struct_ty _ | Enum_ty _ ->
        let (h, ty) = aggregate_home ctx env d in
        if ty <> ok_ty then
          err d.espan
            (Printf.sprintf
               "unwrap_or default has type %s, expected %s"
               (ty_name ty) (ty_name ok_ty));
        ("__sla_res_default", (h, ok_ty, true)) :: env
    | Array_ty (elem, n) ->
        let (h, selem, sn) = lower_array_value ctx env d in
        if Array_ty (selem, sn) <> Array_ty (elem, n) then
          err d.espan
            (Printf.sprintf
               "unwrap_or default has type %s, expected %s"
               (ty_name (Array_ty (selem, sn))) (ty_name ok_ty));
        ("__sla_res_default", (h, ok_ty, true)) :: env
    | _ ->
        err d.espan
          (Printf.sprintf
             "Result ok payloads of type %s are not in the sla \
              unit 14 subset"
             (ty_name ok_ty))
  in
  let payload_tail name =
    { stmts = []; tail = Some { edesc = Ident name; espan = e.espan } }
  in
  let branch_on_tag () =
    let tag = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
    let c = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = eq %s, %Ld" c tag ok_disc);
    let l_ok = fresh_label ctx "RES_OK" in
    let l_err = fresh_label ctx "RES_ERR" in
    let l_end = fresh_label ctx "RES_END" in
    emit_terminator ctx
      (Printf.sprintf "br %s -> %s, %s" c l_ok l_err);
    (l_ok, l_err, l_end)
  in
  match (mname, args) with
  | "is_ok", [] ->
      let tag = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
      let c = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, %Ld" c tag ok_disc);
      (Reg c, Prim Sa_types.I1)
  | "is_err", [] ->
      let tag = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
      let c = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, %Ld" c tag err_disc);
      (Reg c, Prim Sa_types.I1)
  | "is_ok", _ | "is_err", _ ->
      err e.espan (Printf.sprintf "%s takes no arguments" mname)
  | "unwrap", [] ->
      (match ok_ty with
       | Prim Sa_types.Ptr ->
           let pair = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = stack_alloc 16" pair);
           let (l_ok, l_err, l_end) = branch_on_tag () in
           emit_label ctx l_ok;
           copy_bytes ctx pair (addr_of ctx home ok_off) 16;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_err;
           emit_terminator ctx "panic(17)";
           emit_label ctx l_end;
           let p = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p pair);
           let l = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+8 as u64" l pair);
           Hashtbl.replace ctx.str_lens p l;
           Hashtbl.replace ctx.str_durable p false;
           (Reg p, Prim Sa_types.Ptr)
       | _ ->
           let result = make_result_slot ctx e.espan ok_ty 1 in
           let (l_ok, l_err, l_end) = branch_on_tag () in
           emit_label ctx l_ok;
           let env' =
             bind_payload_field ctx env e.espan home ok_ty ok_off
               "__sla_res_payload"
           in
           lower_block_into ctx env' (payload_tail "__sla_res_payload")
             result;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_err;
           emit_terminator ctx "panic(17)";
           emit_label ctx l_end;
           result_operand result)
  | "unwrap", _ -> err e.espan "unwrap takes no arguments"
  | "unwrap_or", [ d ] ->
      let env_d = bind_default d in
      (match ok_ty with
       | Prim Sa_types.Ptr ->
           let pair = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = stack_alloc 16" pair);
           let (l_ok, l_err, l_end) = branch_on_tag () in
           emit_label ctx l_ok;
           copy_bytes ctx pair (addr_of ctx home ok_off) 16;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_err;
           let (text, len_text) =
             string_operand ctx env_d
               { edesc = Ident "__sla_res_default"; espan = e.espan }
           in
           emit ctx (Printf.sprintf "store %s+0, %s as ptr" pair text);
           emit ctx (Printf.sprintf "store %s+8, %s as u64" pair len_text);
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_end;
           let p = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p pair);
           let l = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = load %s+8 as u64" l pair);
           Hashtbl.replace ctx.str_lens p l;
           Hashtbl.replace ctx.str_durable p false;
           (Reg p, Prim Sa_types.Ptr)
       | _ ->
           let result = make_result_slot ctx e.espan ok_ty 1 in
           let (l_ok, l_err, l_end) = branch_on_tag () in
           emit_label ctx l_ok;
           let env' =
             bind_payload_field ctx env e.espan home ok_ty ok_off
               "__sla_res_payload"
           in
           lower_block_into ctx env' (payload_tail "__sla_res_payload")
             result;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_err;
           lower_block_into ctx env_d (payload_tail "__sla_res_default")
             result;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_end;
           result_operand result)
  | "unwrap_or", _ -> err e.espan "unwrap_or takes exactly one argument"
  | _ ->
      err e.espan
        (Printf.sprintf
           "Result has no method '%s' in sla unit 14 (the Result \
            method surface is is_ok, is_err, unwrap, and \
            unwrap_or)"
           mname)

(* Unit 19: builtin aggregate [clone()] — a fresh home filled
   by [copy_aggregate], whose deep fixup gives every Vec field
   (and Vec payload) its own buffer, so the clone is fully
   independent of the source.  A user-defined [clone] method
   takes precedence (the methods table is consulted first). *)
and aggregate_clone ctx env (e : expr) recv ty : operand * ty =
  (match place_of_expr recv with
   | Some place -> check_place_read ctx e.espan place
   | None -> ());
  let (home, _rty) = aggregate_home ctx env recv in
  let dst = aggregate_alloc ctx (aggregate_size ctx e.espan ty) in
  copy_aggregate ctx e.espan dst home ty;
  (Reg dst, ty)

and lower_method_call ctx env (e : expr) recv mname args : operand * ty =
  (* Fused [v.pop().unwrap()] (the referee's DIAG fix-4
     shape): [pop] alone is an Option value, which this
     subset does not model. *)
  match (recv.edesc, mname, args) with
  | Method_call (_, "pop", _), "unwrap", _ :: _ ->
      err e.espan "unwrap() takes no arguments"
  | Method_call (vrecv, "pop", []), "unwrap", [] ->
      (match static_ty ctx env vrecv with
       | Some (Vec_ty elem) ->
           let (home, _elem) = lower_vec_value ctx env vrecv in
           vec_pop_unwrap ctx env e home elem
       | _ ->
           err e.espan
             "pop().unwrap() needs a Vec receiver in sla unit 8")
  (* Fused [m.get(k).copied().unwrap_or_default()] /
     [.unwrap_or(v)] (unit 10): [get] alone is an [Option]
     value, which this subset does not model. *)
  | Method_call (grecv, "copied", []), "unwrap_or_default", [] ->
      (match grecv.edesc with
       | Method_call (mrecv, "get", [ k ]) ->
           (match static_ty ctx env mrecv with
            | Some (Map_ty (kind, keyref)) ->
                let (home, _ty) = lower_coll_value ctx env mrecv in
                coll_get_or ctx env e home kind keyref k None
            | _ ->
                err e.espan
                  "get(k).copied().unwrap_or_default() needs a \
                   map receiver in sla unit 10")
       | _ ->
           err e.espan
             "copied() is only supported in the \
              m.get(k).copied().unwrap_or_default() / \
              .unwrap_or(v) chains in sla unit 10")
  | Method_call (grecv, "copied", []), "unwrap_or", [ d ] ->
      (match grecv.edesc with
       | Method_call (mrecv, "get", [ k ]) ->
           (match static_ty ctx env mrecv with
            | Some (Map_ty (kind, keyref)) ->
                let (home, _ty) = lower_coll_value ctx env mrecv in
                coll_get_or ctx env e home kind keyref k (Some d)
            | _ ->
                err e.espan
                  "get(k).copied().unwrap_or(v) needs a map \
                   receiver in sla unit 10")
       | _ ->
           err e.espan
             "copied() is only supported in the \
              m.get(k).copied().unwrap_or_default() / \
              .unwrap_or(v) chains in sla unit 10")
  | Method_call (_, "get", _), "copied", _ ->
      err e.espan
        "get(k).copied() must end in unwrap_or_default() or \
         unwrap_or(v) in sla unit 10 (the Option surface is \
         not modelled as a value)"
  | Method_call (_, "get", _), _, _ ->
      err e.espan
        "get(k) returns an Option, which is not in the sla \
         unit 10 subset as a value; use \
         m.get(k).copied().unwrap_or_default() or \
         .unwrap_or(v)"
  | _ ->
  match static_ty ctx env recv with
  | Some (Map_ty (kind, keyref)) ->
      let (home, _ty) = lower_coll_value ctx env recv in
      (match (mname, args) with
       | "insert", _ ->
           let r = coll_insert ctx env e home true kind keyref args in
           List.iter
             (fun a ->
                 consume_place_expr ctx env a "by the insert"
                   ~record_loop_ident:true)
             args;
           r
       | "get", _ ->
           err e.espan
             "get(k) returns an Option, which is not in the \
              sla unit 10 subset as a value; use \
              m.get(k).copied().unwrap_or_default() or \
              .unwrap_or(v)"
       | "contains_key", [ k ] ->
           coll_contains ctx env e home true kind keyref k
       | "contains_key", _ ->
           err e.espan "contains_key takes exactly one argument"
       | "clear", [] ->
           emit ctx (Printf.sprintf "store %s+8, 0 as u64" home);
           (Imm "0", Prim Sa_types.Void)
       | "clear", _ -> err e.espan "clear takes no arguments"
       | "len", [] ->
           let len = vec_load_len ctx home in
           (wrap ctx e.espan (Reg len) Sa_types.I32, Prim Sa_types.I32)
       | "len", _ -> err e.espan "len takes no arguments"
       | _ ->
           err e.espan
             (Printf.sprintf
                "%s has no method '%s' in sla unit 10 (the map \
                 method surface is insert, \
                 get(k).copied().unwrap_or_default()/\
                 unwrap_or(v), contains_key, clear, and len)"
                (coll_kind_name true kind) mname))
  | Some (Set_ty (kind, keyref)) ->
      let (home, _ty) = lower_coll_value ctx env recv in
      (match (mname, args) with
       | "insert", _ ->
           let r = coll_insert ctx env e home false kind keyref args in
           List.iter
             (fun a ->
                 consume_place_expr ctx env a "by the insert"
                   ~record_loop_ident:true)
             args;
           r
       | "contains", [ k ] ->
           coll_contains ctx env e home false kind keyref k
       | "contains", _ ->
           err e.espan "contains takes exactly one argument"
       | "clear", [] ->
           emit ctx (Printf.sprintf "store %s+8, 0 as u64" home);
           (Imm "0", Prim Sa_types.Void)
       | "clear", _ -> err e.espan "clear takes no arguments"
       | "len", [] ->
           let len = vec_load_len ctx home in
           (wrap ctx e.espan (Reg len) Sa_types.I32, Prim Sa_types.I32)
       | "len", _ -> err e.espan "len takes no arguments"
       | _ ->
           err e.espan
             (Printf.sprintf
                "%s has no method '%s' in sla unit 10 (the set \
                 method surface is insert, contains, clear, and len)"
                (coll_kind_name false kind) mname))
  | Some (Vec_ty elem) ->
      let (home, _elem) = lower_vec_value ctx env recv in
      (match (mname, args) with
       | "push", [ arg ] ->
           let r = vec_push ctx env e home elem arg in
           consume_place_expr ctx env arg "by the push"
             ~record_loop_ident:true;
           r
       | "push", _ ->
           err e.espan "Vec.push takes exactly one argument"
       | "len", [] ->
           let len = vec_load_len ctx home in
           (wrap ctx e.espan (Reg len) Sa_types.I32, Prim Sa_types.I32)
       | "len", _ -> err e.espan "len takes no arguments"
       | "clone", [] ->
           let dst = vec_home_alloc ctx in
           vec_copy_into ctx e.espan dst home elem;
           (Reg dst, Vec_ty elem)
       | "clone", _ -> err e.espan "clone takes no arguments"
       | "remove", [ arg ] -> vec_remove ctx env e home elem arg
       | "remove", _ ->
           err e.espan "Vec.remove takes exactly one argument"
       | "pop", _ ->
           err e.espan
             "Vec.pop() returns an Option, which is not in the \
              sla unit 8 subset as a value; use \
              v.pop().unwrap()"
       | "iter", [] ->
           (match place_of_expr recv with
            | Some place -> check_place_read ctx e.espan place
            | None -> ());
           (Reg (vec_iter_make ctx home), Iter_ty elem)
       | "iter", _ -> err e.espan "iter takes no arguments"
       | _ ->
           err e.espan
             (Printf.sprintf
                "Vec has no method '%s' in sla unit 8 (the Vec \
                 method surface is push, len, clone, remove, \
                 iter and pop().unwrap())"
                mname))
  | Some (Slice_ty elem) ->
      (match (mname, args) with
       | "len", [] ->
           let (_ptr, len, _e) = slice_pair ctx env recv in
           let is_digits =
             String.length len > 0 && len.[0] >= '0' && len.[0] <= '9'
           in
           if is_digits then
             (int_operand e.espan len None Sa_types.I32 ~neg:false,
              Prim Sa_types.I32)
           else (wrap ctx e.espan (Reg len) Sa_types.I32, Prim Sa_types.I32)
       | "len", _ -> err e.espan "len takes no arguments"
       | "clone", [] ->
           (* A slice clone is the same view: slices are
              non-owning (ptr, len) pairs, so the pair copies
              verbatim. *)
           let (ptr, _len, _e) = slice_pair ctx env recv in
           (Reg ptr, Slice_ty elem)
       | "clone", _ -> err e.espan "clone takes no arguments"
       | _ ->
           err e.espan
             (Printf.sprintf
                "slice has no method '%s' in sla unit 21 (the \
                 slice method surface is len and clone)"
                mname))
  | Some (Iter_ty elem) ->
      let (desc, _elem) = lower_iter_value ctx env recv in
      (match (mname, args) with
       | "rev", [] -> (Reg (iter_rev ctx desc), Iter_ty elem)
       | "rev", _ -> err e.espan "rev takes no arguments"
       | "skip", [ arg ] ->
           (Reg (iter_skip ctx env e desc arg), Iter_ty elem)
       | "skip", _ -> err e.espan "skip takes exactly one argument"
       | "take", [ arg ] ->
           (Reg (iter_take ctx env e desc arg), Iter_ty elem)
       | "take", _ -> err e.espan "take takes exactly one argument"
       | "count", [] -> iter_count ctx e desc
       | "count", _ -> err e.espan "count takes no arguments"
       | "sum", [] -> iter_sum ctx e desc elem
       | "sum", _ -> err e.espan "sum takes no arguments"
       | "find", [ c ] -> iter_find ctx env e desc elem c
       | "find", _ ->
           err e.espan "find takes exactly one argument (a closure)"
       | "max", [] -> iter_max ctx e desc elem
       | "max", _ -> err e.espan "max takes no arguments"
       | "fold", [ init; c ] -> iter_fold ctx env e desc elem init c
       | "fold", _ ->
           err e.espan
             "fold takes exactly two arguments (an initial \
              value and a closure)"
       | "map", [ c ] -> iter_map ctx env e desc elem c
       | "map", _ ->
           err e.espan "map takes exactly one argument (a closure)"
       | _ ->
           err e.espan
             (Printf.sprintf
                "iterator has no method '%s' in sla unit 20 \
                 (the iterator method surface is rev, skip, \
                 take, count, sum, find, max, fold and map)"
                mname))
  | Some (Enum_ty tname)
    when mname = "clone"
         && (res_payloads_ty ctx tname <> None
             || opt_payload_ty ctx tname <> None) ->
      (match args with
       | [] -> aggregate_clone ctx env e recv (Enum_ty tname)
       | _ -> err e.espan "clone takes no arguments")
  | Some (Enum_ty tname) when res_payloads_ty ctx tname <> None ->
      lower_result_method ctx env e recv tname
        (Option.get (res_payloads_ty ctx tname))
        mname args
  | Some (Enum_ty tname) when opt_payload_ty ctx tname <> None ->
      lower_option_method ctx env e recv tname
        (Option.get (opt_payload_ty ctx tname))
        mname args
  | Some (Struct_ty tname) | Some (Enum_ty tname) ->
      (match Hashtbl.find_opt ctx.methods (tname, mname) with
       | None when mname = "clone" ->
           (match args with
            | [] ->
                let rty =
                  match static_ty ctx env recv with
                  | Some ty -> ty
                  | None -> Struct_ty tname
                in
                aggregate_clone ctx env e recv rty
            | _ -> err e.espan "clone takes no arguments")
       | None ->
           err e.espan
             (Printf.sprintf
                "type '%s' has no method '%s' in sla unit 7" tname mname)
       | Some (_, false) ->
           err e.espan
             (Printf.sprintf
                "'%s::%s' is an associated function without a \
                 receiver; call it as %s::%s(...)"
                tname mname tname mname)
       | Some (f, true) ->
           (* unit 21 S3a: a method that writes through self
              may not run on a place a live local borrow
              overlaps, unless it runs through that borrow *)
           (match place_of_expr recv with
            | Some p when param_may_write ctx f 0 ->
                check_write_against_borrows ctx e.espan
                  (resolve_borrow_place ctx p)
                  (borrow_group_of ctx (place_root p))
            | _ -> ());
           let (home, _rty) =
             match recv.edesc with
             | Index (target, _) ->
                 (match static_ty ctx env target with
                  | Some (Array_ty _) -> array_elem_ptr ctx env recv
                  | _ -> aggregate_home ctx env recv)
             | _ -> aggregate_home ctx env recv
           in
           let result = lower_user_call ctx env e f args (Some home) in
           (* unit 21 S4b-2: the receiver is handed to the
              call like an argument, so it invalidates live
              views of its root unless the method's return
              annotation names [self] as the origin *)
           (if f.ret_borrow_origin <> Some "self" then
              match place_root_of_expr recv with
              | Some root -> invalidate_view_origin ctx root
              | None -> ());
           result)
  | Some (Refcell_ty elem) ->
      (* RefCell borrow surface (unit 21 S3a L5): [borrow] and
         [borrow_mut] both yield the payload address as a [&]
         value; the cell block holds the payload inline at
         offset 0.  A [&RefCell] receiver arrives as a slot
         holding the block base, an owned receiver as the base
         itself. *)
      (match mname with
       | "borrow" | "borrow_mut" ->
           if args <> [] then
             err e.espan
               (Printf.sprintf "%s takes no arguments" mname);
           let base =
             match recv.edesc with
             | Ident name ->
                 let (reg, _ty, _pinned) =
                   lookup_env recv.espan env name
                 in
                 (* A [&RefCell] parameter's env reg is its
                   parameter name; a [&] binding of a RefCell
                   is registered in [ref_slots] by reg.  The
                   [reg = name] guard keeps a same-named
                   owned local from being mistaken for the
                   parameter (unit 21 S3a fix2). *)
                if Hashtbl.mem ctx.ref_slots reg
                    || (reg = name
                        && Hashtbl.mem ctx.ref_params name)
                 then begin
                   let r = fresh_reg ctx in
                   emit ctx
                     (Printf.sprintf "%s = load %s+0 as ptr" r reg);
                   r
                 end
                 else begin
                   let (opnd, _ty) =
                     lower_expr ctx env ~expected:None recv
                   in
                   fst (ptr_reg_of ctx opnd)
                 end
             | _ ->
                 let (opnd, _ty) =
                   lower_expr ctx env ~expected:None recv
                 in
                 fst (ptr_reg_of ctx opnd)
           in
           (Reg base, Ref_ty elem)
       | _ ->
           err e.espan
             (Printf.sprintf
                "RefCell has no method '%s' in sla unit 21 \
                 (the RefCell method surface is borrow and \
                 borrow_mut)"
                mname))
  | Some ty ->
      err e.espan
        (Printf.sprintf
           "method call on a value of type %s; methods exist only \
            on struct/enum/Vec/map/set types in sla unit 10"
           (ty_name ty))
  | None ->
      let (_home, rty) = aggregate_home ctx env recv in
      err e.espan
        (Printf.sprintf
           "method call on a value of type %s; methods exist only \
            on struct/enum/Vec/map/set types in sla unit 10"
           (ty_name rty))

and lower_assoc_call ctx env ~expected (e : expr) tname mname args
    : operand * ty =
  if List.mem tname [ "HashMap"; "BTreeMap"; "HashSet"; "BTreeSet" ]
  then begin
    if mname <> "new" then
      err e.espan
        (Printf.sprintf
           "%s has no associated function '%s' in sla unit 10 \
            (%s::new() is the constructor)"
           tname mname tname);
    if args <> [] then
      err e.espan (Printf.sprintf "%s::new() takes no arguments" tname);
    let kind =
      if tname = "BTreeMap" || tname = "BTreeSet" then Btree else Hash
    in
    let is_map = tname = "HashMap" || tname = "BTreeMap" in
    let ty =
      if is_map then Map_ty (kind, ref None) else Set_ty (kind, ref None)
    in
    (match expected with
     | Some (Map_ty (ek, _)) when is_map && ek = kind -> ()
     | Some (Set_ty (ek, _)) when (not is_map) && ek = kind -> ()
     | Some ety when is_coll_ty ety ->
         err e.espan
           (Printf.sprintf "%s::new() used where %s was expected"
              tname (ty_name ety))
     | Some ety ->
         err e.espan
           (Printf.sprintf "%s::new() used where %s was expected"
              tname (ty_name ety))
     | None -> ());
    (Reg (vec_home_alloc ctx), ty)
  end else
  if tname = "Vec" then begin
    if mname <> "new" then
      err e.espan
        (Printf.sprintf
           "Vec has no associated function '%s' in sla unit 8 \
            (Vec::new() is the constructor)"
           mname);
    if args <> [] then err e.espan "Vec::new() takes no arguments";
    match expected with
    | Some (Vec_ty elem) ->
        vec_check_elem ctx e.espan elem;
        (Reg (vec_home_alloc ctx), Vec_ty elem)
    | Some ty ->
        err e.espan
          (Printf.sprintf
             "Vec::new() used where %s was expected" (ty_name ty))
    | None ->
        (* unit 21 d23: an unannotated [Vec::new()] binding
           whose element type the inference pre-pass refined
           (a later [push], or an expected-type flow in the
           same function) lowers at the refined type; a
           binding that is never refined keeps the loud
           unit 8 rejection. *)
        (match
           Hashtbl.find_opt ctx.vec_infer
             (Printf.sprintf "%s:%d:%d" ctx.cur_fname e.espan.start
                e.espan.stop)
         with
         | Some elem ->
             vec_check_elem ctx e.espan elem;
             (Reg (vec_home_alloc ctx), Vec_ty elem)
         | None ->
             err e.espan
               "cannot infer the Vec element type of Vec::new() in \
                sla unit 8 (annotate the binding, e.g. let v: \
                Vec<i32> = Vec::new();)")
  end else
  if
    tname = "Box"
    && not (Hashtbl.mem ctx.structs "Box")
    && not (Hashtbl.mem ctx.enums "Box")
  then begin
    (* Builtin [Box] (unit 21 S2a2), mirroring the canonical
       [BOX_NEW]/[BOX_INTO_RAW] (sa_std/core/box.sal,
       [Box_value] at +0): [new] allocates the 8-byte block
       and stores the payload widened to the full slot;
       [into_raw] consumes the binding and yields the alloc
       base as a [u64], so the later [sla_mem_free(^p)] is
       the single release. *)
    match mname with
    | "new" ->
        (match args with
         | [ v ] ->
             let elem =
               match expected with
               | Some (Box_ty elem) -> elem
               | Some ty ->
                   err e.espan
                     (Printf.sprintf
                        "Box::new() used where %s was expected"
                        (ty_name ty))
               | None ->
                   (match static_ty ctx env v with
                    | Some elem -> elem
                    | None ->
                        (match box_literal_elem v with
                         | Some elem -> elem
                         | None ->
                             err e.espan
                               "cannot infer the Box element \
                                type of Box::new() in sla unit \
                                21 (annotate the binding, e.g. \
                                let b: Box<i32> = Box::new(v);)"))
             in
             box_check_elem e.espan elem;
             let (opnd, vty) =
               lower_expr ctx env ~expected:(Some elem) v
             in
             let opnd = coerce ctx v.espan opnd vty elem in
             consume_place_expr ctx env v
               "by the Box::new argument"
               ~record_loop_ident:false;
             let b = fresh_reg ctx in
             emit ctx (Printf.sprintf "%s = alloc 8" b);
             (match elem with
              | Prim t when is_integer_ty t ->
                  let wide =
                    if is_signed_ty t then Sa_types.I64 else Sa_types.U64
                  in
                  let v = convert ctx v.espan opnd t wide in
                  emit ctx
                    (Printf.sprintf "store %s+0, %s as %s" b
                       (operand_text v) (prim_name wide))
              | Prim Sa_types.I1 ->
                  let v = fresh_reg ctx in
                  emit ctx
                    (Printf.sprintf "%s = zext %s as u64" v
                       (operand_text opnd));
                  emit ctx
                    (Printf.sprintf "store %s+0, %s as u64" b v)
              | Prim Sa_types.F64 ->
                  emit ctx
                    (Printf.sprintf "store %s+0, %s as f64" b
                       (operand_text opnd))
              | Raw_ptr | Box_ty _ | Refcell_ty _ ->
                  (* Pointer payloads (nested Box/RefCell, unit
                     21 S3a L5) store their base pointer. *)
                  emit ctx
                    (Printf.sprintf "store %s+0, %s as ptr" b
                       (operand_text opnd))
              | _ -> err e.espan "internal: Box store of a rejected element");
             (Reg b, Box_ty elem)
         | _ -> err e.espan "Box::new() takes exactly one argument")
    | "into_raw" ->
        (match args with
         | [ v ] ->
             let (opnd, vty) = lower_expr ctx env ~expected:None v in
             (match vty with
              | Box_ty _ -> ()
              | _ ->
                  err v.espan
                    (Printf.sprintf
                       "Box::into_raw takes a Box value, got %s"
                       (ty_name vty)));
             (* The binding is consumed: a later read is a
                use after move, and the [u64] base carries the
                ownership to its single release. *)
             (match place_of_expr v with
              | Some place ->
                  mark_place_moved ctx env v.espan place
                    "by Box::into_raw"
              | None -> ());
             let (base, mat) = ptr_reg_of ctx opnd in
             let r = fresh_reg ctx in
             emit ctx (Printf.sprintf "%s = %s as u64" r base);
             if mat then emit ctx (Printf.sprintf "!%s" base);
             (Reg r, Prim Sa_types.U64)
         | _ ->
             err e.espan "Box::into_raw() takes exactly one argument")
    | _ ->
        err e.espan
          (Printf.sprintf
             "Box has no associated function '%s' in sla unit 21 \
              (Box::new and Box::into_raw are the modelled \
              surface)"
             mname)
  end else
  if
    tname = "RefCell"
    && not (Hashtbl.mem ctx.structs "RefCell")
    && not (Hashtbl.mem ctx.enums "RefCell")
  then begin
    (* Builtin [RefCell] (unit 21 S3a L5): [new] allocates the
       payload block and stores the value inline at offset 0;
       [borrow]/[borrow_mut] are methods yielding the payload
       address. *)
    match mname with
    | "new" ->
        (match args with
         | [ v ] ->
             let elem =
               match expected with
               | Some (Refcell_ty elem) -> elem
               | Some ty ->
                   err e.espan
                     (Printf.sprintf
                        "RefCell::new() used where %s was expected"
                        (ty_name ty))
               | None ->
                   (match static_ty ctx env v with
                    | Some elem -> elem
                    | None ->
                        err e.espan
                          "cannot infer the RefCell element \
                           type of RefCell::new() in sla unit \
                           21 (annotate the binding)")
             in
             ignore (refcell_payload_size ctx e.espan elem);
             let b = fresh_reg ctx in
             emit ctx
               (Printf.sprintf "%s = alloc %d" b
                  (refcell_payload_size ctx e.espan elem));
             store_value_at ctx env v.espan b 0 elem v;
             consume_place_expr ctx env v
               "by the RefCell::new argument"
               ~record_loop_ident:false;
             (Reg b, Refcell_ty elem)
         | _ ->
             err e.espan "RefCell::new() takes exactly one argument")
    | _ ->
        err e.espan
          (Printf.sprintf
             "RefCell has no associated function '%s' in sla \
              unit 21 (RefCell::new is the modelled surface)"
             mname)
  end else
  match Hashtbl.find_opt ctx.methods (tname, mname) with
  | None ->
      if Hashtbl.mem ctx.structs tname || Hashtbl.mem ctx.enums tname
      then
        err e.espan
          (Printf.sprintf
             "type '%s' has no associated function '%s'" tname mname)
      else
        err e.espan
          (Printf.sprintf
             "'%s::%s' cannot be resolved: type '%s' is not \
              declared in this program (module and std \
              associated functions are outside sla unit 7)"
             tname mname tname)
  | Some (_, true) ->
      err e.espan
        (Printf.sprintf
           "'%s::%s' is a method with a receiver; call it on a \
            value of type '%s'"
           tname mname tname)
  | Some (f, false) -> lower_user_call ctx env e f args None

(* Format-string pieces for unit-4 [println]: literal text and
   [{}] holes.  [{{] and [}}] are literal-brace escapes (referee
   fmt surface); any other placeholder shape is a loud error. *)
and parse_format span (fmt : string) =
  let n = String.length fmt in
  let pieces = ref [] in
  let text = Buffer.create 16 in
  let flush () =
    if Buffer.length text > 0 then begin
      pieces := `Text (Buffer.contents text) :: !pieces;
      Buffer.clear text
    end
  in
  let rec go i =
    if i < n then begin
      match fmt.[i] with
      | '{' ->
          if i + 1 < n && fmt.[i + 1] = '{' then begin
            Buffer.add_char text '{';
            go (i + 2)
          end else if i + 1 < n && fmt.[i + 1] = '}' then begin
            flush ();
            pieces := `Hole :: !pieces;
            go (i + 2)
          end else begin
            let j = ref (i + 1) in
            while !j < n && fmt.[!j] <> '}' do incr j done;
            if !j < n then
              err span
                (Printf.sprintf
                   "format placeholder '%s' is not in the sla unit 7 \
                    subset (only {} placeholders)"
                   (String.sub fmt i (!j - i + 1)))
            else
              err span
                "unterminated '{' in format string (write {{ for a \
                 literal brace)"
          end
      | '}' ->
          if i + 1 < n && fmt.[i + 1] = '}' then begin
            Buffer.add_char text '}';
            go (i + 2)
          end else
            err span
              "unmatched '}' in format string (write }} for a literal \
               brace)"
      | c -> Buffer.add_char text c; go (i + 1)
    end
  in
  go 0;
  flush ();
  List.rev !pieces

(* Lower one format argument to a classified value: strings by
   (ptr, len), bools, integers split by signedness, and f64
   (unit 9, rendered through the runtime's shortest-form
   formatter, the referee codegen's [sa_fmt_f64_shortest]
   surface).  Shared by format [println] and computed strings
   ([format(...)] as a value, templates, concatenation).
   Aggregates are loud errors. *)
and lower_fmt_arg ctx env (a : expr) =
  match static_ty ctx env a with
  | Some (Prim Sa_types.Ptr) ->
      let (t, l) = string_operand ctx env a in
      `Str (t, l)
  | Some Raw_ptr ->
      let (t, l) = string_operand ctx env a in
      `Str (t, l)
  | Some (Array_ty _) ->
      err a.espan
        "arrays cannot be formatted with {} in sla unit 7 \
         (format elements or len(a))"
  | _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None a in
      (match ty with
       | Prim Sa_types.I1 -> `Bool opnd
       | Prim t when is_integer_ty t ->
           if is_signed_ty t then `I64 (opnd, t) else `U64 (opnd, t)
       | Prim t when is_float_ty t ->
           ctx.need_fmt_f64 <- true;
           `F64 opnd
       | _ ->
           err a.espan
             (Printf.sprintf
                "a value of type %s cannot be formatted with {} in \
                 sla unit 9"
                (ty_name ty)))

(* Static maximum byte length of one format argument, for
   sizing [if]/[match] copy buffers around computed strings.
   Integer literals and arithmetic over them carry no static
   type, so they are recognised structurally. *)
and fmt_arg_maxlen ctx env (a : expr) : int option =
  let rec int_expr (e : expr) =
    match static_ty ctx env e with
    | Some (Prim t) -> is_integer_ty t
    | _ ->
        (match e.edesc with
         | Int_lit _ -> true
         | Unary (Neg, x) -> int_expr x
         | Binary (op, x, y) ->
             (match op with
              | Add | Sub | Mul | Div | Rem | Bit_and | Bit_or | Bit_xor
              | Shl | Shr -> int_expr x || int_expr y
              | _ -> false)
         | _ -> false)
  in
  match static_ty ctx env a with
  | Some (Prim Sa_types.Ptr) -> string_static_maxlen ctx env a
  | Some (Prim Sa_types.I1) -> Some 5
  (* Shortest f64 text is at most 24 bytes
     ([-1.7976931348623157e+308]); 32 leaves margin. *)
  | Some (Prim t) when is_float_ty t -> Some 32
  | _ -> if int_expr a then Some 20 else None

(* Build a computed string from text/argument pieces into a
   fresh [stack_alloc] buffer: the total length is computed at
   run time first (text lengths are immediate; integer decimal
   lengths come from the [__sla_*_len] helpers; string lengths
   are the operands' own), the buffer is allocated at exactly
   that size, then filled left to right.  Arguments arrive
   already lowered (referee evaluation order).  The result is a
   frame-local buffer: [str_lens] records its runtime length,
   [str_maxlen] its static maximum when computable. *)
and lower_computed_pieces ctx span pieces maxlen =
  ctx.need_str_build <- true;
  (* Float pieces are rendered into a scratch buffer up front
     (the runtime shortest formatter writes bytes + length),
     so both the length pass and the write pass consume the
     same rendered bytes. *)
  let pieces =
    List.map
      (fun p ->
         match p with
         | `Arg (`F64 opnd) ->
             let scratch = fresh_reg ctx in
             emit ctx (Printf.sprintf "%s = stack_alloc 64" scratch);
             let lenslot = fresh_reg ctx in
             emit ctx (Printf.sprintf "%s = stack_alloc 8" lenslot);
             emit ctx
               (Printf.sprintf
                  "call @sa_fmt_f64_shortest_into(%s, %s, 64, %s)"
                  (operand_text opnd) scratch lenslot);
             let lenr = fresh_reg ctx in
             emit ctx (Printf.sprintf "%s = load %s+0 as u64" lenr lenslot);
             `Arg (`F64buf (scratch, lenr))
         | other -> other)
      pieces
  in
  let acc = fresh_reg ctx in
  let text_total =
    List.fold_left
      (fun n p -> match p with `Text s -> n + String.length s | `Arg _ -> n)
      0 pieces
  in
  emit ctx (Printf.sprintf "%s = %d as u64" acc text_total);
  (* Slot updates go through [add] self-ops: an [Op] rebinds
     ephemerally, while a plain register [Assign] would make
     the slot a live non-ephemeral register whose next update
     traps RegisterRedefinition. *)
  let add_len len_text =
    emit ctx (Printf.sprintf "%s = add %s, %s" acc acc len_text)
  in
  let i64_value opnd t =
    if t = Sa_types.I64 then opnd
    else begin
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = sext %s as i64" r (operand_text opnd));
      Reg r
    end
  in
  let u64_value opnd t =
    if t = Sa_types.U64 then opnd
    else begin
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = zext %s as u64" r (operand_text opnd));
      Reg r
    end
  in
  List.iter
    (fun p ->
       match p with
       | `Text _ -> ()
       | `Arg (`Str (_t, l)) -> add_len l
       | `Arg (`Bool opnd) ->
           let b64 = fresh_reg ctx in
           emit ctx
             (Printf.sprintf "%s = zext %s as u64" b64 (operand_text opnd));
           let bl = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = sub 5, %s" bl b64);
           add_len bl
       | `Arg (`I64 (opnd, t)) ->
           let v = i64_value opnd t in
           let n = fresh_reg ctx in
           emit ctx
             (Printf.sprintf "%s = call @__sla_i64_len(%s)" n
                (operand_text v));
           add_len n
       | `Arg (`U64 (opnd, t)) ->
           let v = u64_value opnd t in
           let n = fresh_reg ctx in
           emit ctx
             (Printf.sprintf "%s = call @__sla_u64_len(%s)" n
                (operand_text v));
           add_len n
       | `Arg (`F64buf (_scratch, lenr)) -> add_len lenr
       | `Arg (`F64 _) -> err span "internal: unrendered float piece")
    pieces;
  let buf = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = stack_alloc %s" buf acc);
  let off = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as u64" off);
  let advance len_text =
    emit ctx (Printf.sprintf "%s = add %s, %s" off off len_text)
  in
  (* A call result cannot redefine an existing slot register
     (the referee traps RegisterRedefinition), so write-helper
     results land in a fresh register and move into the slot
     through an [add] self-op. *)
  let advance_call call_text =
    let next = fresh_reg ctx in
    emit ctx (Printf.sprintf "%s = %s" next call_text);
    emit ctx (Printf.sprintf "%s = add %s, 0" off next)
  in
  List.iter
    (fun p ->
       match p with
       | `Text s ->
           let dst = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = ptr_add %s, %s" dst buf off);
           String.iteri
             (fun i c ->
                emit ctx
                  (Printf.sprintf "store %s+%d, %d as u8" dst i
                     (Char.code c)))
             s;
           advance (string_of_int (String.length s))
       | `Arg (`Str (t, l)) ->
           let dst = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = ptr_add %s, %s" dst buf off);
           emit ctx
             (Printf.sprintf "call @__sla_copy_bytes(%s, %s, %s)" dst
                (borrow_text t) l);
           advance l
       | `Arg (`Bool opnd) ->
           advance_call
             (Printf.sprintf "call @__sla_write_bool(%s, %s, %s)" buf off
                (operand_text opnd))
       | `Arg (`I64 (opnd, t)) ->
           let v = i64_value opnd t in
           advance_call
             (Printf.sprintf "call @__sla_write_i64(%s, %s, %s)" buf off
                (operand_text v))
       | `Arg (`U64 (opnd, t)) ->
           let v = u64_value opnd t in
           advance_call
             (Printf.sprintf "call @__sla_write_u64(%s, %s, %s)" buf off
                (operand_text v))
       | `Arg (`F64buf (scratch, lenr)) ->
           let dst = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = ptr_add %s, %s" dst buf off);
           emit ctx
             (Printf.sprintf "call @__sla_copy_bytes(%s, %s, %s)" dst
                (borrow_text scratch) lenr);
           advance lenr
       | `Arg (`F64 _) -> err span "internal: unrendered float piece")
    pieces;
  ignore span;
  Hashtbl.replace ctx.str_lens buf acc;
  (match maxlen with
   | Some m -> Hashtbl.replace ctx.str_maxlen buf m
   | None -> ());
  (Reg buf, Prim Sa_types.Ptr)

(* [format(fmt, args...)] as a value: parse the format string,
   lower the arguments first, then build the computed string. *)
and lower_format_value ctx env (e : expr) (fmt : string) (args : expr list) =
  let pieces = parse_format e.espan fmt in
  let holes =
    List.fold_left
      (fun acc p -> match p with `Hole -> acc + 1 | `Text _ -> acc)
      0 pieces
  in
  if holes <> List.length args then
    err e.espan
      (Printf.sprintf
         "format string has %d {} placeholder(s) but %d argument(s) \
          were given"
         holes (List.length args));
  let lowered = List.map (lower_fmt_arg ctx env) args in
  let maxlen =
    let text_total =
      List.fold_left
        (fun n p ->
           match p with `Text s -> n + String.length s | `Hole -> n)
        0 pieces
    in
    let arg_maxima = List.map (fmt_arg_maxlen ctx env) args in
    if List.exists (fun m -> m = None) arg_maxima then None
    else
      Some
        (List.fold_left
           (fun n m -> n + Option.value m ~default:0)
           text_total arg_maxima)
  in
  let queue = ref lowered in
  let pieces =
    List.map
      (fun p ->
         match p with
         | `Text s -> `Text s
         | `Hole ->
             (match !queue with
              | a :: rest ->
                  queue := rest;
                  `Arg a
              | [] -> err e.espan "internal: format argument queue underflow"))
      pieces
  in
  lower_computed_pieces ctx e.espan pieces maxlen

(* Lower one format [println] body (without the trailing newline):
   arguments are evaluated first (referee order), then the pieces
   are printed left to right.  Integer arguments print in decimal
   via generated helpers; bools print as [true]/[false]; string
   arguments print their bytes. *)
and lower_format_print ctx env span (fmt : string) (args : expr list) =
  let pieces = parse_format span fmt in
  let holes =
    List.fold_left
      (fun acc p -> match p with `Hole -> acc + 1 | `Text _ -> acc)
      0 pieces
  in
  if holes <> List.length args then
    err span
      (Printf.sprintf
         "format string has %d {} placeholder(s) but %d argument(s) \
          were given"
         holes (List.length args));
  ctx.need_print_extern <- true;
  let lowered =
    List.map
      (fun a ->
         let r = lower_fmt_arg ctx env a in
         (match r with
          | `Bool _ -> ctx.need_print_bool <- true
          | `I64 _ -> ctx.need_print_i64 <- true
          | `U64 _ -> ctx.need_print_u64 <- true
          | `F64 _ -> ()
          | `F64buf _ -> ()
          | `Str _ -> ());
         r)
      args
  in
  let queue = ref lowered in
  let next_arg () =
    match !queue with
    | a :: rest -> queue := rest; a
    | [] -> err span "internal: format argument queue underflow"
  in
  List.iter
    (fun piece ->
       match piece with
       | `Text s ->
           let t = string_const ctx s in
           emit ctx
             (Printf.sprintf "call @sa_print_bytes(%s, %d)" t
                (String.length s))
       | `Hole ->
           (match next_arg () with
            | `Str (t, l) ->
                emit ctx
                  (Printf.sprintf "call @sa_print_bytes(%s, %s)"
                     (borrow_text t) l)
            | `Bool opnd ->
                emit ctx
                  (Printf.sprintf "call @__sla_print_bool(%s)"
                     (operand_text opnd))
            | `I64 (opnd, t) ->
                let v =
                  if t = Sa_types.I64 then opnd
                  else begin
                    let r = fresh_reg ctx in
                    emit ctx
                      (Printf.sprintf "%s = sext %s as i64" r
                         (operand_text opnd));
                    Reg r
                  end
                in
                emit ctx
                  (Printf.sprintf "call @__sla_print_i64(%s)"
                     (operand_text v))
            | `U64 (opnd, t) ->
                let v =
                  if t = Sa_types.U64 then opnd
                  else begin
                    let r = fresh_reg ctx in
                    emit ctx
                      (Printf.sprintf "%s = zext %s as u64" r
                         (operand_text opnd));
                    Reg r
                  end
                in
                emit ctx
                  (Printf.sprintf "call @__sla_print_u64(%s)"
                     (operand_text v))
            | `F64 opnd ->
                let scratch = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 64" scratch);
                let lenslot = fresh_reg ctx in
                emit ctx (Printf.sprintf "%s = stack_alloc 8" lenslot);
                emit ctx
                  (Printf.sprintf
                     "call @sa_fmt_f64_shortest_into(%s, %s, 64, %s)"
                     (operand_text opnd) scratch lenslot);
                let lenr = fresh_reg ctx in
                emit ctx
                  (Printf.sprintf "%s = load %s+0 as u64" lenr lenslot);
                emit ctx
                  (Printf.sprintf "call @sa_print_bytes(%s, %s)"
                     (borrow_text scratch) lenr)
            | `F64buf _ -> err span "internal: rendered float piece"))
    pieces

(* ---- raw ptr surface (unit 20 slice B) ----

   [STR_PTR] projects a string value to its raw address,
   [STR_LEN] its length; [PTR_BYTE_ADD]/[PTR_READ_U8]/
   [PTR_BYTE_AT] are the byte-addressing primitives over raw
   ptrs; [VEC_AS_PTR] exposes a Vec buffer base; [len] on a
   raw ptr is a NUL scan ([__sla_cstr_len]).  SA [ptr_add]
   needs a register base, so a [&SLA_STR_n] const operand is
   materialised through a borrow temp first; the temp is
   released after the consuming op.  A [PTR_READ_U8] on a
   [ptr_add] result releases that register (the loop
   redefinition guard), matching the referee's ephemeral
   ptr_add temps. *)

and ptr_reg_of ctx (opnd : operand) : string * bool =
  match opnd with
  | Reg r when String.length r > 0 && r.[0] = '&' ->
      (* A string-const borrow bound as a raw-ptr register
         (unit 21 S4b-1 G3): [&SLA_STR_n] inline in a
         [ptr_add]/load operand traps ForbiddenSyntax
         ("borrow source must be a register"), so
         materialise the borrow into a temp first, exactly
         as the [Imm] arm below does. *)
      let t = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = %s" t r);
      (t, true)
  | Reg r -> (r, false)
  | Imm txt ->
      let t = fresh_reg ctx in
      if String.length txt > 0 && txt.[0] = '&' then
        emit ctx (Printf.sprintf "%s = %s" t txt)
      else emit ctx (Printf.sprintf "%s = %s as ptr" t txt);
      (t, true)

and lower_raw_ptr_arg ctx env (a : expr) : operand =
  (* A [&] parameter (or a [&place] value) over an integer
     pointee used as a raw byte base (unit 21 S3b L3b1):
     the SA register already holds the slot address, which
     is the buffer base the byte primitives address. *)
  let ref_base =
    match a.edesc with
    | Ident name when Hashtbl.mem ctx.ref_params name ->
        let (addr, pointee) = ref_value_addr ctx env a in
        (match pointee with
         | Prim t when is_integer_ty t -> Some (Reg addr)
         | _ -> None)
    | Ref place ->
        let (addr, pointee) = ref_value_addr ctx env place in
        (match pointee with
         | Prim t when is_integer_ty t -> Some (Reg addr)
         | _ -> None)
    | _ -> None
  in
  match ref_base with
  | Some opnd -> opnd
  | None ->
  let (opnd, ty) = lower_expr ctx env ~expected:(Some Raw_ptr) a in
  match ty with
  | Raw_ptr -> opnd
  | Prim Sa_types.Ptr ->
      let (text, _len) = string_operand ctx env a in
      if String.length text > 0 && text.[0] = '&' then Imm text
      else Reg text
  | Prim Sa_types.U64 ->
      (* A modelled JSON node handle (unit 21 S3b L3b1)
         casts to a fresh raw ptr capability; the u64
         source stays copyable for later handle uses. *)
      (match opnd with
       | Reg r when Hashtbl.mem ctx.handle_regs r ->
           let nr = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = %s as ptr" nr r);
           Reg nr
       | _ ->
           err a.espan
             (Printf.sprintf "expected a raw ptr, got %s" (ty_name ty)))
  | _ ->
      err a.espan
        (Printf.sprintf "expected a raw ptr, got %s" (ty_name ty))

and cstr_len_reg ctx base =
  ctx.need_cstr_len_helper <- true;
  let r = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = call @__sla_cstr_len(%s)" r
       (borrow_text base));
  r

(* A raw ptr return value: a string value returned as [ptr]
   heap-copies its bytes when they are frame-local, so the
   returned address never dangles (mirrors the string return
   durability rule). *)
and raw_ptr_return_operand ctx env (e : expr) : operand =
  let (opnd, ty) = lower_expr ctx env ~expected:(Some Raw_ptr) e in
  match ty with
  | Raw_ptr -> opnd
  | Prim Sa_types.Ptr ->
      let (text, len_text) = string_operand ctx env e in
      if Hashtbl.find_opt ctx.str_durable text = Some true then
        if String.length text > 0 && text.[0] = '&' then Imm text
        else Reg text
      else begin
        let hb = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = alloc %s" hb len_text);
        copy_string_into ctx hb (text, len_text);
        Hashtbl.replace ctx.str_durable hb true;
        Reg hb
      end
  | _ ->
      err e.espan
        (Printf.sprintf
           "return value has type %s, expected ptr" (ty_name ty))

and lower_call ctx env ~expected (e : expr) name args =
  match List.assoc_opt name env with
  | Some (reg, Closure_ty _, _) ->
      (* A closure binding shadows function names (unit 12). *)
      (match Hashtbl.find_opt ctx.closure_lits reg with
       | Some (params, body, denv) ->
           lower_closure_call ctx env e params body denv args
       | None ->
           err e.espan
             (Printf.sprintf
                "internal: closure binding '%s' has no literal"
                name))
  | _ ->
  (match Hashtbl.find_opt ctx.macros name with
   | Some m -> lower_macro_call ctx env ~expected e m args
   | None ->
  if name = "__slice_view" then begin
    (* The slice-view intrinsic (unit 21 slice S2): the
       expected element type, when known, pins the two-
       argument (ptr, len) form. *)
    let expected_elem =
      match expected with
      | Some (Slice_ty e) -> Some e
      | _ -> None
    in
    let (ptr, _len, elem) =
      slice_view_pair ctx env e args expected_elem
    in
    (Reg ptr, Slice_ty elem)
  end else if name = "println" then begin
    let newline () =
      let nl = string_const ctx "\n" in
      emit ctx (Printf.sprintf "call @sa_print_bytes(%s, 1)" nl)
    in
    (match args with
     | [] ->
         err e.espan "println takes at least one argument in sla unit 7"
     | [ { edesc = Call ("format", fargs); _ } ] ->
         (match fargs with
          | { edesc = String_lit fmt; _ } :: rest ->
              lower_format_print ctx env e.espan fmt rest;
              newline ()
          | _ ->
              err e.espan
                "format(...) takes a string literal format as its \
                 first argument in sla unit 7");
         (Imm "0", Prim Sa_types.Void)
     | [ arg ] ->
         ctx.need_print_extern <- true;
         (match arg.edesc with
          | String_lit s ->
              lower_format_print ctx env e.espan s [];
              newline ()
          | _ ->
              let (text, len) = string_operand ctx env arg in
              emit ctx
                (Printf.sprintf "call @sa_print_bytes(%s, %s)"
                   (borrow_text text) len);
              newline ());
         (Imm "0", Prim Sa_types.Void)
     | fmt_arg :: rest ->
         (match fmt_arg.edesc with
          | String_lit fmt ->
              lower_format_print ctx env e.espan fmt rest;
              newline ()
          | _ ->
              err fmt_arg.espan
                "println format string must be a string literal in \
                 sla unit 7");
         (Imm "0", Prim Sa_types.Void))
  end else if name = "format" then begin
    match args with
    | { edesc = String_lit fmt; _ } :: rest ->
        lower_format_value ctx env e fmt rest
    | _ ->
        err e.espan
          "format(...) takes a string literal format as its \
           first argument in sla unit 7"
  end else if name = "str_eq" then begin
    (match args with
     | [ a; b ] ->
         ctx.need_str_eq_helper <- true;
         let (ta, la) = string_operand ctx env a in
         let (tb, lb) = string_operand ctx env b in
         let r = fresh_reg ctx in
         emit ctx
           (Printf.sprintf "%s = call @__sla_str_eq(%s, %s, %s, %s)" r
              (borrow_text ta) la (borrow_text tb) lb);
         (Reg r, Prim Sa_types.I1)
     | _ ->
         err e.espan
           "str_eq takes exactly two string arguments in sla unit 7")
  end else if name = "STR_PTR" then begin
    (match args with
     | [ a ] ->
         let (text, _len) = string_operand ctx env a in
         let opnd =
           if String.length text > 0 && text.[0] = '&' then Imm text
           else Reg text
         in
         (opnd, Raw_ptr)
     | _ -> err e.espan "STR_PTR takes exactly one argument")
  end else if name = "STR_LEN" then begin
    (match args with
     | [ a ] ->
         (match static_ty ctx env a with
          | Some Raw_ptr ->
              let (text, len_text) = string_operand ctx env a in
              ignore text;
              let is_digits =
                String.length len_text > 0
                && len_text.[0] >= '0' && len_text.[0] <= '9'
              in
              if is_digits then (Imm len_text, Prim Sa_types.U64)
              else
                (wrap ctx e.espan (Reg len_text) Sa_types.U64,
                 Prim Sa_types.U64)
          | _ ->
              let (_text, len_text) = string_operand ctx env a in
              let is_digits =
                String.length len_text > 0
                && len_text.[0] >= '0' && len_text.[0] <= '9'
              in
              if is_digits then (Imm len_text, Prim Sa_types.U64)
              else
                (wrap ctx e.espan (Reg len_text) Sa_types.U64,
                 Prim Sa_types.U64))
     | _ -> err e.espan "STR_LEN takes exactly one argument")
  end else if name = "PTR_BYTE_ADD" then begin
    (match args with
     | [ p; n ] ->
         let popnd = lower_raw_ptr_arg ctx env p in
         let (nopnd, nty) =
           lower_expr ctx env ~expected:(Some (Prim Sa_types.U64)) n
         in
         let nopnd = coerce ctx n.espan nopnd nty (Prim Sa_types.U64) in
         let (base, mat) = ptr_reg_of ctx popnd in
         let r = fresh_reg ctx in
         emit ctx
           (Printf.sprintf "%s = ptr_add %s, %s" r base
              (operand_text nopnd));
         Hashtbl.replace ctx.raw_ptr_add_regs r ();
         if mat then emit ctx (Printf.sprintf "!%s" base);
         (Reg r, Raw_ptr)
     | _ -> err e.espan "PTR_BYTE_ADD takes exactly two arguments")
  end else if name = "PTR_READ_U8" then begin
    (match args with
     | [ p ] ->
         let popnd = lower_raw_ptr_arg ctx env p in
         let (base, mat) = ptr_reg_of ctx popnd in
         let r = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = load %s+0 as u8" r base);
         if Hashtbl.mem ctx.raw_ptr_add_regs base then begin
           emit ctx (Printf.sprintf "!%s" base);
           Hashtbl.remove ctx.raw_ptr_add_regs base
         end else if mat then emit ctx (Printf.sprintf "!%s" base);
         (Reg r, Prim Sa_types.U8)
     | _ -> err e.espan "PTR_READ_U8 takes exactly one argument")
  end else if name = "PTR_NULL" then begin
    (match args with
     | [] ->
         let r = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = 0 as ptr" r);
         (Reg r, Raw_ptr)
     | _ -> err e.espan "PTR_NULL takes no arguments")
  end else if name = "PTR_READ_U64" then begin
    (match args with
     | [ p ] ->
         let popnd = lower_raw_ptr_arg ctx env p in
         let (base, mat) = ptr_reg_of ctx popnd in
         let r = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = load %s+0 as u64" r base);
         if Hashtbl.mem ctx.raw_ptr_add_regs base then begin
           emit ctx (Printf.sprintf "!%s" base);
           Hashtbl.remove ctx.raw_ptr_add_regs base
         end else if mat then emit ctx (Printf.sprintf "!%s" base);
         (Reg r, Prim Sa_types.U64)
     | _ -> err e.espan "PTR_READ_U64 takes exactly one argument")
  end else if name = "PTR_BYTE_AT" then begin
    (match args with
     | [ p; n ] ->
         let popnd = lower_raw_ptr_arg ctx env p in
         let (nopnd, nty) =
           lower_expr ctx env ~expected:(Some (Prim Sa_types.U64)) n
         in
         let nopnd = coerce ctx n.espan nopnd nty (Prim Sa_types.U64) in
         let (base, mat) = ptr_reg_of ctx popnd in
         let t = fresh_reg ctx in
         emit ctx
           (Printf.sprintf "%s = ptr_add %s, %s" t base
              (operand_text nopnd));
         let r = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = load %s+0 as u8" r t);
         emit ctx (Printf.sprintf "!%s" t);
         if mat then emit ctx (Printf.sprintf "!%s" base);
         (Reg r, Prim Sa_types.U8)
     | _ -> err e.espan "PTR_BYTE_AT takes exactly two arguments")
  end else if name = "PTR_BYTE_PUT" then begin
    (* Store counterpart of [PTR_BYTE_AT] (unit 21 slice
       S3b): the SA [SLA_BYTE_PUT] macro body is [ptr_add] +
       [store u8] + release of the address temp; the release
       is load-bearing at loop back-edges (the SAB phistate
       regression), so it is emitted here exactly like
       [PTR_BYTE_AT]'s.  Yields a dummy [i32] 0 for statement
       position. *)
    (match args with
     | [ p; n; v ] ->
         let popnd = lower_raw_ptr_arg ctx env p in
         let (nopnd, nty) =
           lower_expr ctx env ~expected:(Some (Prim Sa_types.U64)) n
         in
         let nopnd = coerce ctx n.espan nopnd nty (Prim Sa_types.U64) in
         let (vopnd, vty) =
           lower_expr ctx env ~expected:(Some (Prim Sa_types.U8)) v
         in
         let vopnd = coerce ctx v.espan vopnd vty (Prim Sa_types.U8) in
         let vopnd = wrap ctx v.espan vopnd Sa_types.U8 in
         let (base, mat) = ptr_reg_of ctx popnd in
         let t = fresh_reg ctx in
         emit ctx
           (Printf.sprintf "%s = ptr_add %s, %s" t base
              (operand_text nopnd));
         emit ctx
           (Printf.sprintf "store %s+0, %s as u8" t (operand_text vopnd));
         emit ctx (Printf.sprintf "!%s" t);
         if mat then emit ctx (Printf.sprintf "!%s" base);
         let r = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = 0" r);
         (Reg r, Prim Sa_types.I32)
     | _ -> err e.espan "PTR_BYTE_PUT takes exactly three arguments")
  end else if name = "PTR_WRITE_U64" then begin
    (* Store counterpart of [PTR_READ_U64] (unit 21 slice
       S3b): [store u64] at the raw ptr, releasing a
       [ptr_add] base register like the read side. *)
    (match args with
     | [ p; v ] ->
         let popnd = lower_raw_ptr_arg ctx env p in
         let (vopnd, vty) =
           lower_expr ctx env ~expected:(Some (Prim Sa_types.U64)) v
         in
         let vopnd = coerce ctx v.espan vopnd vty (Prim Sa_types.U64) in
         let (base, mat) = ptr_reg_of ctx popnd in
         emit ctx
           (Printf.sprintf "store %s+0, %s as u64" base
              (operand_text vopnd));
         if Hashtbl.mem ctx.raw_ptr_add_regs base then begin
           emit ctx (Printf.sprintf "!%s" base);
           Hashtbl.remove ctx.raw_ptr_add_regs base
         end else if mat then emit ctx (Printf.sprintf "!%s" base);
         let r = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = 0" r);
         (Reg r, Prim Sa_types.I32)
     | _ -> err e.espan "PTR_WRITE_U64 takes exactly two arguments")
  end else if name = "RAW_ALLOC" then begin
    (* SA [alloc] over a byte count (unit 21 slice S3b): the
       modelled [SLA_BUF_ALLOC] / assigned-ptr-new macros
       allocate untyped blocks whose ownership passes to the
       binding the result is stored into, like a Box base. *)
    (match args with
     | [ n ] ->
         let (nopnd, nty) =
           lower_expr ctx env ~expected:(Some (Prim Sa_types.U64)) n
         in
         let nopnd = coerce ctx n.espan nopnd nty (Prim Sa_types.U64) in
         let r = fresh_reg ctx in
         emit ctx
           (Printf.sprintf "%s = alloc %s" r (operand_text nopnd));
         Hashtbl.replace ctx.raw_ptr_alloc_regs r ();
         (Reg r, Raw_ptr)
     | _ -> err e.espan "RAW_ALLOC takes exactly one argument")
  end else if name = "VEC_AS_PTR" then begin
    (match args with
     | [ v ] ->
         let (home, _elem) = lower_vec_value ctx env v in
         (Reg (vec_load_buf ctx home), Raw_ptr)
     | _ -> err e.espan "VEC_AS_PTR takes exactly one argument")
  end else if name = "len" then begin
    (match args with
     | [ a ] ->
         let ty = int_lit_prim expected "0" None ~neg:false in
         if not (is_integer_ty ty) then
           err e.espan "len(...) result used where a non-integer was expected";
         (match static_ty ctx env a with
          | Some (Array_ty (_, n)) ->
              (int_operand e.espan (string_of_int n) None ty ~neg:false,
               Prim ty)
          | Some (Vec_ty _) ->
              let (home, _elem) = lower_vec_value ctx env a in
              let len = vec_load_len ctx home in
              (wrap ctx e.espan (Reg len) ty, Prim ty)
          | Some (Map_ty _) | Some (Set_ty _) ->
              let (home, _ty) = lower_coll_value ctx env a in
              let len = vec_load_len ctx home in
              (wrap ctx e.espan (Reg len) ty, Prim ty)
          | Some (Slice_ty _) ->
              let (_ptr, len, _e) = slice_pair ctx env a in
              let is_digits =
                String.length len > 0 && len.[0] >= '0'
                && len.[0] <= '9'
              in
              if is_digits then
                (int_operand e.espan len None ty ~neg:false, Prim ty)
              else (wrap ctx e.espan (Reg len) ty, Prim ty)
          | Some Raw_ptr ->
              (* len on a raw ptr: a known string length wins,
                 otherwise a NUL scan (referee DEF-2 caliber),
                 never a slice field.  [string_operand] carries
                 both routes. *)
              let (_t, len_text) = string_operand ctx env a in
              let is_digits =
                String.length len_text > 0
                && len_text.[0] >= '0' && len_text.[0] <= '9'
              in
              if is_digits then
                (int_operand e.espan len_text None ty ~neg:false,
                 Prim ty)
              else (wrap ctx e.espan (Reg len_text) ty, Prim ty)
          | Some (Prim Sa_types.Ptr) ->
              let (_t, len_text) = string_operand ctx env a in
              let is_digits =
                String.length len_text > 0
                && len_text.[0] >= '0' && len_text.[0] <= '9'
              in
              if is_digits then
                (int_operand e.espan len_text None ty ~neg:false, Prim ty)
              else
                (wrap ctx e.espan (Reg len_text) ty, Prim ty)
          | _ ->
              err a.espan
                "len(...) takes an array, a Vec, a map, a set, or \
                 a string in sla unit 10")
     | _ -> err e.espan "len takes exactly one argument in sla unit 7")
  end else if name = "panic" then begin
    (match args with
     | [ code ] ->
         let (opnd, ty) =
           lower_expr ctx env ~expected:(Some (Prim Sa_types.I64)) code
         in
         (match ty with
          | Prim t when is_integer_ty t -> ()
          | _ ->
              err code.espan
                (Printf.sprintf
                   "panic code must be an integer, got %s" (ty_name ty)));
         emit_terminator ctx (Printf.sprintf "panic(%s)" (operand_text opnd));
         (Imm "0", Prim Sa_types.I32)
     | _ -> err e.espan "panic takes exactly one argument in sla unit 7")
  end else if
    List.mem name
      [ "va_next_i32"; "va_next_i64"; "va_next_f64"; "va_next_ptr" ]
  then begin
    (match args with
     | [ { edesc = Ident vname; _ } ] ->
         (match Hashtbl.find_opt ctx.va_cursors vname with
          | Some cursor ->
              let cur = fresh_reg ctx in
              emit ctx (Printf.sprintf "%s = load %s+0 as ptr" cur cursor);
              let (load_ty, ret_ty) =
                match name with
                | "va_next_i32" -> ("i32", Prim Sa_types.I32)
                | "va_next_i64" -> ("i64", Prim Sa_types.I64)
                | "va_next_f64" -> ("f64", Prim Sa_types.F64)
                | _ -> ("ptr", Raw_ptr)
              in
              let r = fresh_reg ctx in
              emit ctx
                (Printf.sprintf "%s = load %s+0 as %s" r cur load_ty);
              let nxt = fresh_reg ctx in
              emit ctx (Printf.sprintf "%s = ptr_add %s, 8" nxt cur);
              emit ctx
                (Printf.sprintf "store %s+0, %s as ptr" cursor nxt);
              emit ctx (Printf.sprintf "!%s" nxt);
              (Reg r, ret_ty)
          | None ->
              err e.espan
                (Printf.sprintf
                   "%s argument '%s' is not the variadic                     parameter of the enclosing function"
                   name vname))
     | _ ->
         err e.espan
           (Printf.sprintf
              "%s takes exactly the variadic parameter as its                argument"
              name))
  end else if name = "stack_alloc" then begin
    (match args with
     | [ n ] ->
         let r = fresh_reg ctx in
         (match const_size_value ctx n with
          | `Value v when Int64.compare v 0L >= 0 ->
              emit ctx (Printf.sprintf "%s = stack_alloc %Ld" r v)
          | `Value _ | `Abandon ->
              (* FB-025: an abandoned constant size (checked
                 overflow such as [MIN % -1], or division by
                 zero) falls back to the referee's default
                 size 16 instead of trapping. *)
              emit ctx (Printf.sprintf "%s = stack_alloc 16" r)
          | `Runtime ->
              let (opnd, ty) =
                lower_expr ctx env ~expected:(Some (Prim Sa_types.U64)) n
              in
              let opnd = coerce ctx n.espan opnd ty (Prim Sa_types.U64) in
              emit ctx
                (Printf.sprintf "%s = stack_alloc %s" r
                   (operand_text opnd)));
         (Reg r, Raw_ptr)
     | _ -> err e.espan "stack_alloc takes exactly one argument")
  end else begin
    match Hashtbl.find_opt ctx.sigs name with
    | None ->
        err e.espan
          (Printf.sprintf
             "call to undefined function '%s' (not defined in this \
              program; sla unit 7 resolves imports sa_std/fmt.sai, \
              sa_std/io/print.sai, sa_std/string.sa)"
             name)
    | Some f -> lower_user_call ctx env e f args None
  end)

(* Expand one user macro call (unit 21 S3a): classify the
   parameters, evaluate value arguments once into fresh
   temps, substitute place arguments and hygienically rename
   body locals, then lower the expansion as one block in the
   caller's environment.  A full-arity call is the statement
   form and yields no value.  The J-4 expression form (one
   argument fewer, exactly one leading output) binds the
   output parameter to a fresh temp slot declared before the
   expansion and yields the temp at the output's declared
   type; an untyped leading output rejects with
   MacroExpressionOutputUntyped, and a one-short call whose
   first parameter fails the name rule is an arity error.
   [break]/[continue] in the body bind to loops inside the
   body, so the caller's loop stack is cleared for the
   expansion and restored after it. *)
and lower_macro_call ctx env ~expected (e : expr) (m : macro_decl) args =
  let offset =
    match macro_call_offset m (List.length args) with
    | Some o -> o
    | None ->
        err e.espan
          (Printf.sprintf "macro '%s' expects %d argument(s), got %d"
             m.mname (List.length m.mparams) (List.length args))
  in
  let expr_output =
    if offset = 0 then begin
      (match expected with
       | Some t when t <> Prim Sa_types.Void ->
           err e.espan
             (Printf.sprintf
                "macro '%s' called in expression position in sla \
                 unit 21 (a full-arity macro call yields no \
                 value; omit the leading output argument for \
                 the expression form)"
                m.mname)
       | _ -> ());
      None
    end
    else
      match m.mparams with
      | [] -> None
      | first :: _ ->
          (match first.mpty with
           | None ->
               err e.espan
                 (Printf.sprintf
                    "MacroExpressionOutputUntyped: macro `%s` is \
                     used as an expression, so its leading \
                     output parameter `%s` must declare a type \
                     (J-3 typed macro parameters)"
                    m.mname first.mpname)
           | Some declared -> Some (first, declared))
  in
  if ctx.macro_depth >= 64 then
    err e.espan
      (Printf.sprintf
         "macro expansion nested too deeply at '%s' in sla \
          unit 21 (a recursive macro?)"
         m.mname);
  (* MacroConditionalConsume (unit 21 S3a L5): a parameter
     consumed on only some paths through the body leaves the
     caller's place in an unknown state at the join, so the
     expansion rejects; consumption on every path is legal.
     The omitted leading output binds a fresh temp, so it is
     exempt from the check in the expression form. *)
  let consume_table = macro_consume_classes ctx.macros in
  (match Hashtbl.find_opt consume_table m.mname with
   | Some (falls, states) ->
       List.iter
         (fun (pname, cs) ->
            let is_omitted_output =
              offset <> 0
              && (match m.mparams with
                  | first :: _ -> first.mpname = pname
                  | [] -> false)
            in
            if
              (not is_omitted_output) && cs.cmay
              && not (cs.cexit && ((not falls) || cs.cmust))
            then
              err e.espan
                (Printf.sprintf
                   "MacroConditionalConsume: macro `%s` consumes \
                    parameter `%s` on only some paths through \
                    its body in sla unit 21 (a macro parameter \
                    must be consumed on every path or on none)"
                   m.mname pname))
         states
   | None -> ());
  let classes =
    match Hashtbl.find_opt (macro_place_classes ctx.macros) m.mname with
    | Some cs -> cs
    | None ->
        (* Not in the macro table: fall back to the
           conservative classification (every nested
           parameter counts as a place). *)
        macro_classify_params ctx.macros (fun _ _ -> true) m
  in
  let fresh name =
    ctx.macro_counter <- ctx.macro_counter + 1;
    Printf.sprintf "__sla_macro%d_%s" ctx.macro_counter name
  in
  let temp_lets = ref [] in
  let subst =
    List.map2
      (fun (p : macro_param) arg ->
         match List.assoc p.mpname classes with
         | Macro_place ->
             let place =
               match arg.edesc with
               | Borrow inner | Ref inner -> inner
               | Ident _ | Field _ | Index _ -> arg
               | Deref _ -> arg
               (* A dereference is a place (unit 21 S3b L4):
                  [*boxed] / [**nested] / [*ptr] forwarded to
                  a modelled macro's [&%value] body resolves
                  through [ref_place_addr]'s dereference
                  branch to the pointee storage. *)
               | _ ->
                   err arg.espan
                     (Printf.sprintf
                        "macro '%s' parameter '%s' is assigned \
                         or forwarded in the macro body and \
                         needs a place argument (a variable, \
                         field, index, or dereference) in sla \
                         unit 21"
                        m.mname p.mpname)
             in
             (match p.mpty with
              | Some declared ->
                  (match static_ty ctx env place with
                   | Some actual when actual <> declared ->
                       err arg.espan
                         (Printf.sprintf
                            "TypeMismatch: macro '%s' \
                             parameter '%s' declared %s but \
                             the argument has type %s"
                            m.mname p.mpname (ty_name declared)
                            (ty_name actual))
                   | _ -> ())
              | None -> ());
             (p.mpname, Macro_subst_place place)
         | Macro_value ->
             let tmp = fresh p.mpname in
             (* A [&] argument over an integer pointee (a
                [&] parameter passed onward, or a [&place]
                value) binds the temp as a ref alias instead
                of a value copy (unit 21 S3b L3b1): the
                body's raw-ptr primitives address through
                the slot, where a value copy would load the
                pointee byte and lose the buffer base.  A
                value parameter is never assigned in the
                body (assignment classifies it a place), so
                the alias only ever reads through. *)
             let ref_alias =
               match arg.edesc with
               | Ident name when Hashtbl.mem ctx.ref_params name ->
                   (match static_ty ctx env arg with
                    | Some (Prim t) when is_integer_ty t ->
                        Some (Prim t)
                    | _ -> None)
               | Ref _ ->
                   (match static_ty ctx env arg with
                    | Some (Ref_ty (Prim t)) when is_integer_ty t ->
                        Some (Prim t)
                    | _ -> None)
               | _ -> None
             in
             (match ref_alias with
              | Some pointee ->
                  let value =
                    match arg.edesc with
                    | Ref _ -> arg
                    | _ -> { edesc = Ref arg; espan = arg.espan }
                  in
                  temp_lets :=
                    { sdesc = Let (tmp, Some (Ref_ty pointee), value);
                      sspan = arg.espan }
                    :: !temp_lets
              | None ->
                  temp_lets :=
                    { sdesc = Let (tmp, p.mpty, arg); sspan = arg.espan }
                    :: !temp_lets);
             (p.mpname, Macro_subst_ident tmp))
      (match offset with
       | 0 -> m.mparams
       | _ -> (match m.mparams with _ :: rest -> rest | [] -> []))
      args
  in
  (* J-4: the omitted leading output binds to a fresh temp
     slot.  The temp is declared (with a scalar default the
     body's first store overwrites) before the expansion
     block so it stays readable after the block lowers; a
     [ptr] output (string pair or raw address) binds a
     slot registered in [ref_slots], so the body's
     assignment writes through the slot and the final read
     loads it back (unit 21 S3b L3a2: a plain string
     binding rebinds instead of writing through, and the
     expansion block's environment is discarded, so a
     rebind would lose the body's value).  Any other
     non-scalar declared output is a later slice and
     rejects loudly here. *)
  let (output_tmp, subst) =
    match expr_output with
    | None -> (None, subst)
    | Some (first, declared) ->
        let kind =
          let mk edesc = { edesc; espan = e.espan } in
          match declared with
          | Prim Sa_types.I1 -> `Let (mk (Bool_lit false))
          | Prim (Sa_types.F32 | Sa_types.F64) ->
              `Let (mk (Float_lit 0.0))
          | Prim p when is_integer_ty p ->
              `Let (mk (Int_lit ("0", Some p)))
          | Prim Sa_types.Ptr -> `Slot 16
          | Raw_ptr -> `Slot 8
          | _ ->
              err e.espan
                (Printf.sprintf
                   "macro '%s' leading output '%s' has type %s: \
                    the expression form for a non-scalar output \
                    is not in this sla unit 21 slice (use the \
                    full-arity statement form)"
                   m.mname first.mpname (ty_name declared))
        in
        let tmp = fresh first.mpname in
        ( Some (tmp, declared, kind),
          ( first.mpname,
            Macro_subst_place { edesc = Ident tmp; espan = e.espan } )
          :: subst )
  in
  let body = macro_expand_body fresh m subst in
  let expansion =
    { sdesc =
        Block_stmt
          { stmts = List.rev !temp_lets @ body.stmts; tail = body.tail };
      sspan = e.espan }
  in
  let saved_loops = ctx.loops in
  ctx.loops <- [];
  ctx.macro_depth <- ctx.macro_depth + 1;
  let env =
    match output_tmp with
    | None -> env
    | Some (tmp, declared, `Let default_expr) ->
        let (env', _) =
          lower_stmt ctx env
            { sdesc = Let (tmp, Some declared, default_expr);
              sspan = e.espan }
        in
        env'
    | Some (tmp, declared, `Slot size) ->
        (* Seed the slot with the null/empty value the body's
           first store overwrites, exactly like a [&]
           parameter's caller slot: a [ptr] (string pair)
           output gets the empty pair, a raw [ptr] output
           the null address. *)
        let slot = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = stack_alloc %d" slot size);
        (match declared with
         | Prim Sa_types.Ptr ->
             emit ctx
               (Printf.sprintf "store %s+0, %s as ptr" slot
                  (string_const ctx ""));
             emit ctx (Printf.sprintf "store %s+8, 0 as u64" slot)
         | _ -> emit ctx (Printf.sprintf "store %s+0, 0 as ptr" slot));
        Hashtbl.replace ctx.ref_slots slot declared;
        clear_place ctx tmp;
        (tmp, (slot, declared, true)) :: env
  in
  (try ignore (lower_stmt ctx env expansion)
   with exn ->
     ctx.loops <- saved_loops;
     ctx.macro_depth <- ctx.macro_depth - 1;
     raise exn);
  ctx.loops <- saved_loops;
  ctx.macro_depth <- ctx.macro_depth - 1;
  (* Drain write-backs and index miss labels registered while
     lowering the expansion's arguments and body (unit 21
     slice S4b-1 G4): a [&place] macro argument such as
     [SLA_BYTE_AT(&chunk[0], j)] registers its bounds-check
     miss label through [ref_value_addr], and without a drain
     here the label stays dangling when no later call in the
     function drains it (SA trap ForbiddenSyntax, unknown
     label).  Mirrors the post-call drain in
     [lower_user_call]. *)
  drain_pending ctx;
  (match output_tmp with
   | None -> (Imm "0", Prim Sa_types.Void)
   | Some (tmp, declared, _) ->
       let (opnd, _ty) =
         lower_expr ctx env ~expected:(Some declared)
           { edesc = Ident tmp; espan = e.espan }
       in
       (* Modelled JSON node handles (unit 21 S3b L3b1):
          record the output register so a later ptr
          argument position may cast the handle. *)
       (match (m.mname, opnd) with
        | ("JSON_PARSE" | "SLA_JSON_OBJECT_GET"), Reg r ->
            Hashtbl.replace ctx.handle_regs r ()
        | _ -> ());
       (opnd, declared))

and lower_binary ctx env ~expected (e : expr) op a b =
  (* Maps and sets have no binary operators in this subset
     (no [==] surface: the referee's content-equality ruling
     is Vec-specific, RESULT-VEC-EQ). *)
  (match (static_ty ctx env a, static_ty ctx env b) with
   | Some (Map_ty _ | Set_ty _), _ | _, Some (Map_ty _ | Set_ty _) ->
       err e.espan
         "binary operators on map/set values are not in the \
          sla unit 10 subset (compare len(...) or membership \
          instead)"
   | _ -> ());
  (* Vec [==]/[!=] is content equality (referee
     RESULT-VEC-EQ: length first, then elementwise). *)
  (match op with
   | Eq | Ne ->
       (match (static_ty ctx env a, static_ty ctx env b) with
        | Some (Vec_ty ea), Some (Vec_ty eb) ->
            if ea <> eb then
              err e.espan
                (Printf.sprintf
                   "cannot compare %s with %s"
                   (ty_name (Vec_ty ea)) (ty_name (Vec_ty eb)));
            let (ha, _) = lower_vec_value ctx env a in
            let (hb, _) = lower_vec_value ctx env b in
            let eq = vec_content_eq ctx e.espan ha hb ea in
            if op = Eq then (Reg eq, Prim Sa_types.I1)
            else begin
              let r = fresh_reg ctx in
              emit ctx (Printf.sprintf "%s = eq %s, 0" r eq);
              (Reg r, Prim Sa_types.I1)
            end
        | Some (Vec_ty _), _ | _, Some (Vec_ty _) ->
            err e.espan
              "cannot compare a Vec with a non-Vec value"
        | _ -> lower_binary_rest ctx env ~expected e op a b)
   | _ -> lower_binary_rest ctx env ~expected e op a b)

and lower_binary_rest ctx env ~expected (e : expr) op a b =
  (* Struct/enum operands have no binary operators in the
     referee grammar (enum equality in particular is not
     parseable there; [match]/[switch] consume enums).  Array
     [==]/[!=] identity below is the one aggregate exception. *)
  let is_array_eq =
    match op with
    | Eq | Ne ->
        (match (static_ty ctx env a, static_ty ctx env b) with
         | Some (Array_ty _), _ | _, Some (Array_ty _) -> true
         | _ -> false)
    | _ -> false
  in
  if not is_array_eq then begin
    let agg_check (x : expr) =
      match static_ty ctx env x with
      | Some (Enum_ty ename) ->
          err x.espan
            (Printf.sprintf
               "enum '%s' values cannot be used in binary \
                operations; consume them with match or switch"
               ename)
      | Some (Struct_ty sname) ->
          err x.espan
            (Printf.sprintf
               "struct '%s' values cannot be used in binary \
                operations in sla unit 7"
               sname)
      | Some (Vec_ty _) ->
          err x.espan
            "Vec values cannot be used in binary operations \
             other than ==/!= content equality in sla unit 8"
      | _ -> ()
    in
    agg_check a;
    agg_check b
  end;
  (* String concatenation: [+] over two strings builds a
     computed string (the referee's [str_concat] surface).
     One string operand with a non-string other is a loud
     error, not arithmetic. *)
  let concat =
    if op = Add then
      match (static_ty ctx env a, static_ty ctx env b) with
      | Some (Prim Sa_types.Ptr), Some (Prim Sa_types.Ptr) -> true
      | Some (Prim Sa_types.Ptr), _ | _, Some (Prim Sa_types.Ptr) ->
          err e.espan
            "string concatenation needs two strings (the other \
             operand is not a string)"
      | _ -> false
    else false
  in
  if concat then begin
    let (ta, la) = string_operand ctx env a in
    let (tb, lb) = string_operand ctx env b in
    let maxlen =
      match
        (string_static_maxlen ctx env a, string_static_maxlen ctx env b)
      with
      | Some x, Some y -> Some (x + y)
      | _ -> None
    in
    lower_computed_pieces ctx e.espan
      [ `Arg (`Str (ta, la)); `Arg (`Str (tb, lb)) ] maxlen
  end else
  match op with
  | And | Or -> lower_logical ctx env e op a b
  | Eq | Ne
    when (match (static_ty ctx env a, static_ty ctx env b) with
          | Some (Array_ty _), _ | _, Some (Array_ty _) -> true
          | _ -> false) ->
      (* Array equality is home-pointer identity (referee demo
         167_arr_identity): same binding true, distinct bindings
         with equal contents false. *)
      let (ha, ea, na) = lower_array_value ctx env a in
      let (hb, eb, nb) = lower_array_value ctx env b in
      if Array_ty (ea, na) <> Array_ty (eb, nb) then
        err e.espan
          (Printf.sprintf
             "cannot compare %s with %s" (ty_name (Array_ty (ea, na)))
             (ty_name (Array_ty (eb, nb))));
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s, %s" r
           (match op with Eq -> "eq" | _ -> "ne") ha hb);
      (Reg r, Prim Sa_types.I1)
  | Eq | Ne
    when (match (static_ty ctx env a, static_ty ctx env b) with
          | Some Raw_ptr, Some Raw_ptr -> true
          | _ -> false) ->
      (* Raw ptr equality is address equality (unit 20). *)
      let (oa, _) = lower_expr ctx env ~expected:(Some Raw_ptr) a in
      let (ob, _) = lower_expr ctx env ~expected:(Some Raw_ptr) b in
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s, %s" r
           (match op with Eq -> "eq" | _ -> "ne")
           (operand_text oa) (operand_text ob));
      (Reg r, Prim Sa_types.I1)
  | Eq | Ne
    when (match (static_ty ctx env a, static_ty ctx env b) with
          | Some Raw_ptr, Some (Prim Sa_types.Ptr) ->
              (match b.edesc with String_lit _ -> true | _ -> false)
          | Some (Prim Sa_types.Ptr), Some Raw_ptr ->
              (match a.edesc with String_lit _ -> true | _ -> false)
          | _ -> false) ->
      (* Raw ptr vs string literal (unit 21 S3b L3b2): the
         modelled ptr surface compares a C string against a
         literal (the empty literal is the empty check), so
         this is a content comparison through [__sla_str_cmp]
         with the raw ptr read as a C string, not address
         equality and not a general string/non-string widening
         (non-literal string operands keep the error below). *)
      ctx.need_str_cmp_helper <- true;
      let (ta, la) = string_operand ctx env a in
      let (tb, lb) = string_operand ctx env b in
      let c = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = call @__sla_str_cmp(%s, %s, %s, %s)" c
           (borrow_text ta) la (borrow_text tb) lb);
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s, 0" r
           (match op with Eq -> "eq" | _ -> "ne") c);
      (Reg r, Prim Sa_types.I1)
  | Eq | Ne
    when (match (static_ty ctx env a, static_ty ctx env b) with
          | Some (Prim Sa_types.Ptr), Some (Prim Sa_types.Ptr) -> true
          | _ -> false) ->
      (* String equality stays with [str_eq] (referee caliber);
         only the relational operators lower natively. *)
      err e.espan
        "string equality uses str_eq(a, b), not == or !="
  | Lt | Le | Gt | Ge
    when (match (static_ty ctx env a, static_ty ctx env b) with
          | Some (Prim Sa_types.Ptr), Some (Prim Sa_types.Ptr) -> true
          | _ -> false) ->
      (* String comparisons (unit 17, demo 122): lexicographic
         byte order, a proper prefix compares smaller.  Routed
         through [__sla_str_cmp] (-1/0/1) against zero. *)
      ctx.need_str_cmp_helper <- true;
      let (ta, la) = string_operand ctx env a in
      let (tb, lb) = string_operand ctx env b in
      let c = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = call @__sla_str_cmp(%s, %s, %s, %s)" c
           (borrow_text ta) la (borrow_text tb) lb);
      let sa_op =
        match op with
        | Eq -> "eq" | Ne -> "ne" | Lt -> "slt" | Le -> "sle"
        | Gt -> "sgt" | _ -> "sge"
      in
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = %s %s, 0" r sa_op c);
      (Reg r, Prim Sa_types.I1)
  | Eq | Ne | Lt | Le | Gt | Ge
    when (match (static_ty ctx env a, static_ty ctx env b) with
          | Some (Prim Sa_types.Ptr), _ | _, Some (Prim Sa_types.Ptr) ->
              true
          | _ -> false) ->
      err e.espan
        "cannot compare a string with a non-string operand"
  | Eq | Ne | Lt | Le | Gt | Ge ->
      let prim_of = function Some (Prim t) -> Some t | _ -> None in
      let float_cmp =
        match (prim_of (static_ty ctx env a), prim_of (static_ty ctx env b)) with
        | Some t, _ when is_float_ty t -> true
        | _, Some t when is_float_ty t -> true
        | _ -> false
      in
      if float_cmp then begin
        (* Float comparisons: both operands must be f64 (the
           referee's typesEqual keeps int and float apart);
           [fcmp_*] carries IEEE semantics, so NaN compares
           unequal to everything, itself included. *)
        let (oa, ta) =
          lower_expr ctx env ~expected:(Some (Prim Sa_types.F64)) a
        in
        let (ob, tb) =
          lower_expr ctx env ~expected:(Some (Prim Sa_types.F64)) b
        in
        (match (ta, tb) with
         | Prim pa, Prim pb when is_float_ty pa && is_float_ty pb -> ()
         | _ ->
             err e.espan
               "comparison operand type mismatch (float comparisons \
                need two f64 operands; cast explicitly)");
        let sa_op =
          match op with
          | Eq -> "fcmp_eq" | Ne -> "fcmp_ne" | Lt -> "fcmp_lt"
          | Le -> "fcmp_le" | Gt -> "fcmp_gt" | _ -> "fcmp_ge"
        in
        let r = fresh_reg ctx in
        emit ctx
          (Printf.sprintf "%s = %s %s, %s" r sa_op (operand_text oa)
             (operand_text ob));
        (Reg r, Prim Sa_types.I1)
      end else begin
        let ty =
          match (prim_of (static_ty ctx env a), prim_of (static_ty ctx env b)) with
          | Some t, _ -> t
          | None, Some t -> t
          (* Unit 16: unanchored literal comparisons take the
             referee's i64 literal type, so [1 << 31] compares
             as a positive 64-bit value. *)
          | None, None -> Sa_types.I64
        in
        if not (is_integer_ty ty || ty = Sa_types.I1) then
          err e.espan
            "comparison operands must be integers, bools, floats, \
             or strings";
        (* Unit 18: an unsigned comparison against literal zero
           whose result is constant ([n < 0], [n >= 0], [0 > n],
           [0 <= n]) is rejected loudly, mirroring the referee's
           UnsignedZeroComparison; [n <= 0], [n > 0], [0 < n] and
           [0 >= n] stay legal because their result varies. *)
        let is_zero_lit (x : expr) =
          match x.edesc with
          | Int_lit (lexeme, suf) ->
              const_bits_of_lexeme x.espan lexeme suf = 0L
          | _ -> false
        in
        let is_unsigned_prim = function
          | Some (Prim t) -> is_integer_ty t && not (is_signed_ty t)
          | _ -> false
        in
        let unsigned_cmp =
          is_unsigned_prim (static_ty ctx env a)
          || is_unsigned_prim (static_ty ctx env b)
        in
        if unsigned_cmp then begin
          let always =
            if is_zero_lit b then
              (match op with Lt -> Some "false" | Ge -> Some "true"
               | _ -> None)
            else if is_zero_lit a then
              (match op with Gt -> Some "false" | Le -> Some "true"
               | _ -> None)
            else None
          in
          match always with
          | Some verdict ->
              err e.espan
                (Printf.sprintf
                   "unsigned zero comparison is always %s in sla \
                    unit 18 (an unsigned value is never negative; \
                    compare against a nonzero bound or use == 0)"
                   verdict)
          | None -> ()
        end;
        let (oa, ta) = lower_expr ctx env ~expected:(Some (Prim ty)) a in
        let (ob, tb) = lower_expr ctx env ~expected:(Some (Prim ty)) b in
        let (oa, ob, ty) =
          match (ta, tb) with
          | Prim pa, Prim pb
            when (is_integer_ty pa || pa = Sa_types.I1)
                 && (is_integer_ty pb || pb = Sa_types.I1) ->
              if pa = Sa_types.I1 || pb = Sa_types.I1 then begin
                if pa <> pb then
                  err e.espan "comparison operand type mismatch";
                (oa, ob, pa)
              end else begin
                let common = promote_ty pa pb in
                (convert ctx a.espan oa pa common,
                 convert ctx b.espan ob pb common, common)
              end
          | _ -> err e.espan "comparison operand type mismatch"
        in
        let sa_op =
          match (op, is_signed_ty ty) with
          | Eq, _ -> "eq" | Ne, _ -> "ne"
          | Lt, true -> "slt" | Lt, false -> "ult"
          | Le, true -> "sle" | Le, false -> "ule"
          | Gt, true -> "sgt" | Gt, false -> "ugt"
          | Ge, true -> "sge" | Ge, false -> "uge"
          | _ -> "eq"
        in
        let r = fresh_reg ctx in
        emit ctx
          (Printf.sprintf "%s = %s %s, %s" r sa_op (operand_text oa)
             (operand_text ob));
        (Reg r, Prim Sa_types.I1)
      end
  | Add | Sub | Mul | Div | Rem | Bit_and | Bit_or | Bit_xor | Shl | Shr ->
      let prim_of = function Some (Prim t) -> Some t | _ -> None in
      let float_op =
        match (prim_of (static_ty ctx env a), prim_of (static_ty ctx env b)) with
        | Some t, _ when is_float_ty t -> true
        | _, Some t when is_float_ty t -> true
        | _ -> false
      in
      if float_op then begin
        (* Float arithmetic: [+ - * /] only, both operands f64.
           Remainder, bit operations, and shifts have no float
           form; mixed int/float operands are rejected (the
           referee's typesEqual keeps them apart, so an explicit
           cast is required).  Division by zero follows IEEE
           through [fdiv], as in the referee. *)
        let sa_op =
          match op with
          | Add -> "fadd" | Sub -> "fsub" | Mul -> "fmul" | Div -> "fdiv"
          | Rem ->
              err e.espan
                "float remainder (%) is not in the sla unit 9 subset"
          | Bit_and | Bit_or | Bit_xor ->
              err e.espan "bitwise operations need integer operands"
          | _ -> err e.espan "shifts need integer operands"
        in
        let (oa, ta) =
          lower_expr ctx env ~expected:(Some (Prim Sa_types.F64)) a
        in
        let (ob, tb) =
          lower_expr ctx env ~expected:(Some (Prim Sa_types.F64)) b
        in
        (match (ta, tb) with
         | Prim pa, Prim pb when is_float_ty pa && is_float_ty pb -> ()
         | _ ->
             err e.espan
               "arithmetic operand type mismatch (float arithmetic \
                needs two f64 operands; cast explicitly)");
        let r = fresh_reg ctx in
        emit ctx
          (Printf.sprintf "%s = %s %s, %s" r sa_op (operand_text oa)
             (operand_text ob));
        (Reg r, Prim Sa_types.F64)
      end else begin
      let ty =
        match (expected, prim_of (static_ty ctx env a), prim_of (static_ty ctx env b)) with
        | Some (Prim t), _, _ when is_integer_ty t -> t
        | _, Some t, _ -> t
        | _, None, Some t -> t
        (* Unit 16: unanchored literal arithmetic takes the
           referee's i64 literal type (64-bit, no i32 wrap:
           [2147483647 + 1], [1 << 31], [1 << 33]).  Anchored
           i32 arithmetic above keeps its i32 wrap. *)
        | _, None, None -> Sa_types.I64
      in
      if not (is_integer_ty ty) then
        err e.espan "arithmetic operands must be integers";
      if (match static_ty ctx env a with Some (Array_ty _) -> true | _ -> false)
         || (match static_ty ctx env b with Some (Array_ty _) -> true | _ -> false)
      then
        err e.espan "arithmetic operands must be integers";
      let (oa, ta) = lower_expr ctx env ~expected:(Some (Prim ty)) a in
      let rhs_expected =
        match op with Shl | Shr -> Some (Prim Sa_types.I64) | _ -> Some (Prim ty)
      in
      let (ob, tb) = lower_expr ctx env ~expected:rhs_expected b in
      let (oa, ob, ty) =
        match (ta, tb) with
        | Prim pa, Prim pb when is_integer_ty pa && is_integer_ty pb ->
            (match op with
             | Shl | Shr ->
                 (oa, convert ctx b.espan ob pb Sa_types.I64, pa)
             | _ ->
                 let common = promote_ty pa pb in
                 (convert ctx a.espan oa pa common,
                  convert ctx b.espan ob pb common, common))
        | Prim _, _ when (match op with Shl | Shr -> true | _ -> false) ->
            err b.espan "shift amount must be an integer"
        | _ -> err e.espan "arithmetic operands must be integers"
      in
      let sa_op =
        match op with
        | Add -> "add" | Sub -> "sub" | Mul -> "mul"
        | Div -> if is_signed_ty ty then "sdiv" else "udiv"
        | Rem -> if is_signed_ty ty then "srem" else "urem"
        | Bit_and -> "and" | Bit_or -> "or" | Bit_xor -> "xor"
        | Shl -> "shl" | Shr -> if is_signed_ty ty then "ashr" else "lshr"
        | _ -> "add"
      in
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s, %s" r sa_op (operand_text oa)
           (operand_text ob));
      (wrap ctx e.espan (Reg r) ty, Prim ty)
      end

and lower_logical ctx env (e : expr) op a b =
  let result = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as i32" result);
  let (oa, ta) = lower_expr ctx env ~expected:(Some (Prim Sa_types.I1)) a in
  (match ta with
   | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
   | _ -> err a.espan "logical operands must be bools");
  let ca = ensure_reg ctx oa Sa_types.I32 in
  let l_rhs = fresh_label ctx "LOGIC_RHS" in
  let l_end = fresh_label ctx "LOGIC_END" in
  (match op with
   | And ->
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text ca) l_rhs l_end)
   | Or ->
       let l_true = fresh_label ctx "LOGIC_TRUE" in
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text ca) l_true l_rhs);
       emit_label ctx l_true;
       emit ctx (Printf.sprintf "%s = 1 as i32" result);
       emit_terminator ctx (Printf.sprintf "jmp %s" l_end)
   | _ -> ());
  emit_label ctx l_rhs;
  let (ob, tb) = lower_expr ctx env ~expected:(Some (Prim Sa_types.I1)) b in
  (match tb with
   | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
   | _ -> err b.espan "logical operands must be bools");
  let cb = ensure_reg ctx ob Sa_types.I32 in
  let v = copy_operand ctx e.espan cb Sa_types.I1 in
  emit ctx (Printf.sprintf "%s = %s" result (operand_text v));
  emit_label ctx l_end;
  ignore e;
  (Reg result, Prim Sa_types.I1)

(* Maximum byte length of a string-valued expression, for sizing
   the copy buffer of a string-valued [if].  [None] when a branch
   is not a literal / let-bound literal / nested string [if]
   (the lowering then rejects it through [string_operand]). *)
and string_static_maxlen ctx env (e : expr) : int option =
  match e.edesc with
  | String_lit s -> Some (String.length s)
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (reg, Prim Sa_types.Ptr, _) -> Hashtbl.find_opt ctx.str_maxlen reg
       | _ -> None)
  | If_expr (_, then_b, else_b) ->
      let branch_max (b : block) =
        match b.tail with
        | Some t -> string_static_maxlen ctx env t
        | None -> None
      in
      (match (branch_max then_b, else_b) with
       | Some a, Some eb ->
           (match branch_max eb with
            | Some b -> Some (max a b)
            | None -> None)
       | _ -> None)
  | Match_expr (_, arms) ->
      let maxima =
        List.map
          (fun (arm : match_arm) ->
             match arm.body.tail with
             | Some t -> string_static_maxlen ctx env t
             | None -> None)
          arms
      in
      if List.exists (fun m -> m = None) maxima then None
      else
        Some
          (List.fold_left
             (fun acc m -> max acc (Option.value m ~default:0))
             0 maxima)
  | Call ("format", { edesc = String_lit fmt; _ } :: args) ->
      let pieces = parse_format e.espan fmt in
      let holes =
        List.fold_left
          (fun acc p -> match p with `Hole -> acc + 1 | `Text _ -> acc)
          0 pieces
      in
      if holes <> List.length args then None
      else begin
        let text_total =
          List.fold_left
            (fun n p ->
               match p with `Text s -> n + String.length s | `Hole -> n)
            0 pieces
        in
        let arg_maxima = List.map (fmt_arg_maxlen ctx env) args in
        if List.exists (fun m -> m = None) arg_maxima then None
        else
          Some
            (List.fold_left
               (fun n m -> n + Option.value m ~default:0)
               text_total arg_maxima)
      end
  | Binary (Add, a, b) ->
      (match
         (string_static_maxlen ctx env a, string_static_maxlen ctx env b)
       with
       | Some x, Some y -> Some (x + y)
       | _ -> None)
  | _ -> None

(* Copy the string [(text, len_text)] into buffer [buf]: unrolled
   byte stores for literal sources, a byte loop otherwise.  The
   buffer is an owned [stack_alloc] home, so branch merges see
   one Active register on every path (a borrowed [&const]
   pointer in a slot would trip the SA capability merge). *)
and copy_string_into ctx buf (text, len_text) =
  match Hashtbl.find_opt ctx.str_info text with
  | Some (_len, content) ->
      String.iteri
        (fun i c ->
           emit ctx
             (Printf.sprintf "store %s+%d, %d as u8" buf i (Char.code c)))
        content
  | None ->
      let src = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = %s" src text);
      let len_r = ensure_reg ctx (Reg len_text) Sa_types.U64 in
      let i_slot = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" i_slot);
      let l_cond = fresh_label ctx "SCP_COND" in
      let l_body = fresh_label ctx "SCP_BODY" in
      let l_end = fresh_label ctx "SCP_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
      emit_label ctx l_cond;
      let c = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = ult %s, %s" c i_slot (operand_text len_r));
      emit_terminator ctx (Printf.sprintf "br %s -> %s, %s" c l_body l_end);
      emit_label ctx l_body;
      let p1 = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ptr_add %s, %s" p1 src i_slot);
      let b = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as u8" b p1);
      (* Release the interior pointers before the back edge: a
         [ptr_add] on a heap base is not ephemeral, so a still
         live interior register would trap RegisterRedefinition
         on the next iteration. *)
      emit ctx (Printf.sprintf "!%s" p1);
      let p2 = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ptr_add %s, %s" p2 buf i_slot);
      emit ctx (Printf.sprintf "store %s+0, %s as u8" p2 b);
      emit ctx (Printf.sprintf "!%s" p2);
      let nxt = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = add %s, 1" nxt i_slot);
      emit ctx (Printf.sprintf "%s = %s" i_slot nxt);
      emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
      emit_label ctx l_end

(* Allocate the result slot(s) a value-producing branch
   construct ([if]/[match]) writes before its join: a scalar
   slot, a string buffer+length pair (sized by the caller from
   branch maxima), an array home, or an aggregate home. *)
and make_result_slot ctx span result_ty string_buf_size =
  match result_ty with
  | Prim Sa_types.Void -> `Void
  | Prim Sa_types.Ptr ->
      let buf = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = stack_alloc %d" buf string_buf_size);
      let len_slot = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" len_slot);
      Hashtbl.replace ctx.str_lens buf len_slot;
      Hashtbl.replace ctx.str_maxlen buf string_buf_size;
      `Str (buf, len_slot)
  | Raw_ptr ->
      err span
        "a branch producing a raw ptr is not in the sla unit \
         20 subset (raw ptr branch results are a later slice)"
  | Prim t ->
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s as %s" r (zero_text t) (prim_name t));
      `Scalar (r, t)
  | Array_ty (elem, n) ->
      check_array_elem_ty span elem;
      `Array (array_home ctx span elem n, elem, n)
  | Struct_ty _ | Enum_ty _ ->
      `Agg (aggregate_alloc ctx (aggregate_size ctx span result_ty),
            result_ty)
  | Vec_ty elem -> `Vec (vec_home_alloc ctx, elem)
  | Slice_ty elem ->
      (* A slice branch result lives in a 16-byte (ptr, len)
         pair home; branches store their pair into it and
         pair consumers load through it ([slice_homes]). *)
      check_slice_elem ctx span elem;
      let home = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = stack_alloc 16" home);
      Hashtbl.replace ctx.slice_homes home ();
      `Slice (home, elem)
  | Box_ty _ | Refcell_ty _ ->
      err span
        "a branch producing a Box/RefCell is not in the sla \
         unit 21 subset (Box/RefCell branch results are a \
         later slice)"
  | Ref_ty _ ->
      err span
        "a branch producing a reference is not in the sla \
         unit 21 subset (references cannot be stored)"
  | Map_ty _ | Set_ty _ -> `Coll (vec_home_alloc ctx, result_ty)
  | Closure_ty _ ->
      err span
        "a branch producing a closure is not in the sla \
         unit 12 subset (closures cannot be stored or \
         returned)"
  | Iter_ty _ ->
      err span
        "a branch producing an iterator is not in the sla \
         unit 20 subset (iterators cannot be stored or \
         returned)"
  | Ty_var _ | Generic_ty _ -> err span "internal: generic type was not monomorphized"

and result_operand = function
  | `Scalar (r, t) -> (Reg r, Prim t)
  | `Str (buf, _) -> (Reg buf, Prim Sa_types.Ptr)
  | `Array (home, elem, n) -> (Reg home, Array_ty (elem, n))
  | `Agg (home, ty) -> (Reg home, ty)
  | `Vec (home, elem) -> (Reg home, Vec_ty elem)
  | `Slice (home, elem) -> (Reg home, Slice_ty elem)
  | `Coll (home, ty) -> (Reg home, ty)
  | `Void -> (Imm "0", Prim Sa_types.Void)

(* Static type of a block's tail, extending [env] with the
   block's own [let] bindings (annotation or value static
   type) so tails naming branch-local bindings resolve. *)
and block_tail_static_ty ctx env (b : block) : ty option =
  let env =
    List.fold_left
      (fun env (s : stmt) ->
         match s.sdesc with
         | Let (name, ann, value) ->
             let ty =
               match ann with
               | Some t -> Some t
               | None -> static_ty ctx env value
             in
             (match ty with
              | Some t -> (name, ("", t, true)) :: env
              | None -> env)
         | _ -> env)
      env b.stmts
  in
  match b.tail with
  | Some t -> static_ty ctx env t
  | None -> None

and lower_if ctx env ~expected (e : expr) cond then_b else_b =
  (* Variables assigned inside a branch that resolve to bindings
     outside it must write through to the outer slot: branch
     environments are discarded at the join, so unpinned
     assignments (fresh-slot renaming) would be lost.  Pinning
     makes branch assignments write the shared slot, as loop
     bodies already do for carried variables.  (Array homes are
     fixed pointers, so index writes already write through.) *)
  let carried =
    collect_carried env then_b
    @ (match else_b with
       | Some b -> collect_carried env b
       | None -> [])
  in
  let env = pin_env env carried in
  let (oc, tc) = lower_expr ctx env ~expected:(Some (Prim Sa_types.I1)) cond in
  (match tc with
   | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
   | _ -> err cond.espan "if condition must be a bool");
  let cc = ensure_reg ctx oc Sa_types.I32 in
  let l_then = fresh_label ctx "IF_THEN" in
  let l_else = fresh_label ctx "IF_ELSE" in
  let l_end = fresh_label ctx "IF_END" in
  let result_ty =
    match expected with
    | Some t -> t
    | None ->
        (match static_ty ctx env e with
         | Some t -> t
         | None ->
             (match block_tail_static_ty ctx env then_b with
              | Some t -> t
              | None ->
                  (match else_b with
                   | Some eb ->
                       (match block_tail_static_ty ctx env eb with
                        | Some t -> t
                        | None ->
                            (* Integer-literal tails carry no
                               static type; they take the scalar
                               default [i32], as a bare literal
                               would. *)
                            let tail_is_int_lit b =
                              match b.tail with
                              | Some { edesc = Int_lit _; _ } -> true
                              | Some
                                  { edesc =
                                      Unary (Neg, { edesc = Int_lit _; _ });
                                    _ } -> true
                              | _ -> false
                            in
                            if tail_is_int_lit then_b || tail_is_int_lit eb
                            then
                              Prim
                                (match (then_b.tail, eb.tail) with
                                 | Some t, _ -> int_lit_tail_prim t
                                 | None, Some t -> int_lit_tail_prim t
                                 | None, None -> Sa_types.I32)
                            else Prim Sa_types.Void)
                   | None ->
                       (match then_b.tail with
                        | Some ({ edesc = Int_lit _; _ } as t) ->
                            Prim (int_lit_tail_prim t)
                        | Some
                            ({ edesc =
                                 Unary (Neg, { edesc = Int_lit _; _ });
                               _ } as t) -> Prim (int_lit_tail_prim t)
                        | _ -> Prim Sa_types.Void))))
  in
  (* Result slot(s), allocated before the branch so both arms
     write the same slot(s). *)
  let string_buf_size =
    match result_ty with
    | Prim Sa_types.Ptr ->
        (* The chosen string is copied into a pre-allocated
           buffer (see [copy_string_into]). *)
        let branch_max (b : block) =
          match b.tail with
          | Some t -> string_static_maxlen ctx env t
          | None -> None
        in
        (match (branch_max then_b, else_b) with
         | Some a, Some eb ->
             (match branch_max eb with
              | Some b -> max 1 (max a b)
              | None ->
                  err e.espan
                    "string-valued if branches must be string literals \
                     or string variables in sla unit 7")
         | _ ->
             err e.espan
               "string-valued if branches must be string literals or \
                string variables in sla unit 7")
    | _ -> 1
  in
  let result = make_result_slot ctx e.espan result_ty string_buf_size in
  (match else_b with
   | Some _ ->
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text cc) l_then l_else)
   | None ->
       (* A literal-true condition is the [unsafe { ... }]
          block desugar (unit 21 S3a L5): the else edge is
          unreachable, so the then value is the value. *)
       let cond_is_true =
         match e.edesc with
         | If_expr ({ edesc = Bool_lit true; _ }, _, _) -> true
         | _ -> false
       in
       if result_ty <> Prim Sa_types.Void && not cond_is_true then
         err e.espan "if expression without else used as a value";
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text cc) l_then l_end));
  let moved_pre = moved_snapshot ctx in
  let place_pre = place_snapshot ctx in
  emit_label ctx l_then;
  lower_block_into ctx env then_b result;
  let moved_then = moved_snapshot ctx in
  let place_then = place_snapshot ctx in
  if not (block_diverges ctx env then_b) then
    emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  (match else_b with
   | Some eb ->
       moved_restore ctx moved_pre;
       place_restore ctx place_pre;
       emit_label ctx l_else;
       lower_block_into ctx env eb result;
       let moved_else = moved_snapshot ctx in
       let place_else = place_snapshot ctx in
       if not (block_diverges ctx env eb) then
         emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
       moved_merge ctx moved_pre
         [ (moved_then, block_diverges ctx env then_b);
           (moved_else, block_diverges ctx env eb) ];
       place_merge ctx place_pre
         [ (place_then, block_diverges ctx env then_b);
           (place_else, block_diverges ctx env eb) ]
   | None ->
       (* The skip path reaches the join with the pre state, so
          only pre-existing moves survive the merge. *)
       moved_merge ctx moved_pre
         [ (moved_then, block_diverges ctx env then_b);
           (moved_pre, false) ];
       place_merge ctx place_pre
         [ (place_then, block_diverges ctx env then_b);
           (place_pre, false) ]);
  let both_diverge =
    block_diverges ctx env then_b
    && (match else_b with
        | Some eb -> block_diverges ctx env eb
        | None -> false)
  in
  if both_diverge then ctx.diverged <- true else emit_label ctx l_end;
  result_operand result

(* hark sla-size phase 2: a block tail naming an owned binding
   declared in this very block: the block-exit release exempts
   it (its value leaves as the result), so the tail copy is the
   binding's last use. *)
and block_local_owned ctx env env' (t : expr) =
  match t.edesc with
  | Ident name -> (
      match owned_local_home ctx env' t with
      | Some reg -> (
          match List.assoc_opt name env with
          | Some (outer_reg, _, _) -> outer_reg <> reg
          | None -> true)
      | None -> false)
  | _ -> false

and lower_block_into ctx env (b : block) result =
  (* unit 21 S3a: the block's written-through map covers the
     tail expression too, so a borrow written through only in
     the tail still counts at its creation check *)
  ctx.borrow_write_stack <-
    compute_borrow_writes ctx b.stmts b.tail :: ctx.borrow_write_stack;
  let (env', _ret) = lower_stmts ctx env b.stmts in
  let need_tail () =
    (* Branch yields no value: acceptable only when the branch
       definitely diverges (return/panic/break/continue);
       otherwise the pre-initialised slot would silently invent
       a value. *)
    if not (block_diverges ctx env' b) then
      err Sla_error.dummy_span
        "branch used as a value must end with a tail expression or return"
  in
  (match (b.tail, result) with
  | Some t, `Scalar (r, rt) ->
      let (opnd, ty) = lower_expr ctx env' ~expected:(Some (Prim rt)) t in
      let opnd = coerce ctx t.espan opnd ty (Prim rt) in
      let v = copy_operand ctx t.espan opnd rt in
      emit ctx (Printf.sprintf "%s = %s" r (operand_text v))
  | Some t, `Str (buf, len_slot) ->
      let (text, len_text) = string_operand ctx env' t in
      copy_string_into ctx buf (text, len_text);
      emit ctx (Printf.sprintf "%s = %s as u64" len_slot len_text)
  | Some t, `Array (home, elem, n) ->
      let (src, selem, sn) = lower_array_value ctx env' t in
      if Array_ty (selem, sn) <> Array_ty (elem, n) then
        err t.espan
          (Printf.sprintf
             "branch tail has type %s, expected %s"
             (ty_name (Array_ty (selem, sn))) (ty_name (Array_ty (elem, n))));
      array_copy ctx t.espan home src elem n
  | Some t, `Agg (home, aty) ->
      let local = block_local_owned ctx env env' t in
      let (src, sty, fresh) = aggregate_home_mv ctx env' t in
      if sty <> aty then
        err t.espan
          (Printf.sprintf
             "branch tail has type %s, expected %s" (ty_name sty)
             (ty_name aty));
      copy_or_move_aggregate ctx t.espan
        (if local then "tail_local" else "tail") home src aty
        (fresh || local)
  | Some t, `Vec (home, elem) ->
      let local = block_local_owned ctx env env' t in
      let (src, selem, fresh) = lower_vec_value_mv ctx env' ~expected:elem t in
      if Vec_ty selem <> Vec_ty elem then
        err t.espan
          (Printf.sprintf
             "branch tail has type %s, expected %s"
             (ty_name (Vec_ty selem)) (ty_name (Vec_ty elem)));
      copy_or_move_vec ctx t.espan
        (if local then "tail_local_vec" else "tail_vec") home src elem
        (fresh || local)
  | Some t, `Slice (home, elem) ->
      let (ptr, len, eelem) = slice_pair ctx env' t in
      if eelem <> elem then
        err t.espan
          (Printf.sprintf
             "branch tail has type %s, expected %s"
             (ty_name (Slice_ty eelem)) (ty_name (Slice_ty elem)));
      (* The pair home outlives the branch, so frame-local
         viewed bytes heap-copy first, like a field store. *)
      let ptr = slice_heap_copy ctx t.espan ptr len elem in
      emit ctx (Printf.sprintf "store %s+0, %s as ptr" home ptr);
      emit ctx (Printf.sprintf "store %s+8, %s as u64" home len)
  | Some t, `Coll (home, cty) ->
      let (src, sty) = lower_coll_value ctx env' t in
      (match (cty, sty) with
       | Map_ty (k1, r1), Map_ty (k2, r2)
       | Set_ty (k1, r1), Set_ty (k2, r2) ->
           if k1 <> k2 then
             err t.espan
               (Printf.sprintf
                  "branch tail has type %s, expected %s"
                  (ty_name sty) (ty_name cty));
           (match (!r1, !r2) with
            | Some a, Some b when a <> b ->
                err t.espan
                  (Printf.sprintf
                     "branch tail has type %s, expected %s"
                     (ty_name sty) (ty_name cty))
            | None, Some b -> r1 := Some b
            | _ -> ())
       | _ ->
           err t.espan
             (Printf.sprintf
                "branch tail has type %s, expected %s"
                (ty_name sty) (ty_name cty)));
      coll_copy_into ctx t.espan home src cty
  | Some t, `Void ->
      let (_opnd, _ty) = lower_expr ctx env' ~expected:None t in
      ()
  | None, `Void -> ()
  | None, _ -> need_tail ());
  (* Block-exit release of owned locals declared in this block
     (unit 21 S3a L5); a diverging block already released on
     its return edge. *)
  if not ctx.diverged then begin
    let rec added e =
      if e == env then []
      else match e with x :: r -> x :: added r | [] -> []
    in
    (* Only a tail whose value is copied into an owned result
       home (aggregate/Vec/array/collection) carries ownership
       out of the block, so only then is its root place exempt
       from the block-exit release.  A scalar/string/slice tail
       is a copy (e.g. [*b] reads through a Box without moving
       it), so the root local still dies here; exempting it
       leaked the block (unit 21 S3a L5 MemoryLeak). *)
    let except =
      match (b.tail, result) with
      | Some t, (`Agg _ | `Vec _ | `Array _ | `Coll _) ->
          expr_root_name t
      | _ -> []
    in
    release_owned_locals ctx (added env') ~except
  end;
  ctx.borrow_write_stack <- List.tl ctx.borrow_write_stack

(* A block diverges when control never falls through to whatever
   follows it: a [return]/[panic]/[break]/[continue], an [if]
   whose branches all diverge, an exhaustive [match] whose arms
   all diverge, or a [switch] (default required) whose cases
   all diverge.  Loops never diverge by this analysis
   (conservative may-fall-through, matching the unit-3 prep
   ruling), so a function ending in a loop still needs a
   [return] after it.  [env] is threaded so match scrutinee
   types resolve for the exhaustiveness check. *)
and block_diverges ctx env (b : block) =
  List.exists (stmt_diverges ctx env) b.stmts
  || (match b.tail with
      | Some { edesc = If_expr (_, t, Some el); _ } ->
          block_diverges ctx env t && block_diverges ctx env el
      | Some { edesc = Call ("panic", _); _ } -> true
      | Some { edesc = Match_expr (scrut, arms); _ } ->
          match_diverges ctx env scrut arms
      | Some { edesc = Switch_expr (_, cases); _ } ->
          switch_diverges ctx env cases
      | _ -> false)

and stmt_diverges ctx env (s : stmt) =
  match s.sdesc with
  | Return _ | Break | Continue -> true
  | Expr_stmt e ->
      (match e.edesc with
       | If_expr (_, t, Some el) ->
           block_diverges ctx env t && block_diverges ctx env el
       | Call ("panic", _) -> true
       | Match_expr (scrut, arms) -> match_diverges ctx env scrut arms
       | Switch_expr (_, cases) -> switch_diverges ctx env cases
       | _ -> false)
  | Block_stmt b -> block_diverges ctx env b
  | _ -> false

(* Environment extension with a match arm's payload bindings
   (types only; registers are dummies) for static analyses. *)
and normalize_opt_pat ename (pat : pattern) : pattern =
  (* Option/Result patterns inside macro bodies reach lowering
     unmonomorphized (unit 21 S3a L5): rewrite them against the
     scrutinee's concrete enum, exactly as the mono pass does
     for ordinary bodies. *)
  match pat.pdesc with
  | PSome bs -> { pat with pdesc = PEnum (ename, "Some", bs) }
  | PNone -> { pat with pdesc = PEnum (ename, "None", []) }
  | POk bs -> { pat with pdesc = PEnum (ename, "Ok", bs) }
  | PErr bs -> { pat with pdesc = PEnum (ename, "Err", bs) }
  | PEnum _ | PWildcard -> pat

and match_arm_static_env ctx env scrut_ty (arm : match_arm) =
  let arm =
    match scrut_ty with
    | Some (Enum_ty ename) ->
        { arm with pat = normalize_opt_pat ename arm.pat }
    | _ -> arm
  in
  match (arm.pat.pdesc, scrut_ty) with
  | PEnum (_, pv, bindings), Some (Enum_ty ename) ->
      (match Hashtbl.find_opt ctx.enums ename with
       | Some el ->
           (match
              List.find_opt (fun (n, _, _, _) -> n = pv) el.el_variants
            with
            | Some (_, _, vfields, vtuple) ->
                if vtuple then
                  List.fold_left2
                    (fun env bname (_, fty, _) ->
                       if bname = "_" then env
                       else (bname, ("", fty, true)) :: env)
                    env
                    (bindings
                     @ List.init
                         (max 0 (List.length vfields - List.length bindings))
                         (fun _ -> "_"))
                    vfields
                else
                  List.fold_left
                    (fun env bname ->
                       match
                         List.find_opt (fun (n, _, _) -> n = bname) vfields
                       with
                       | Some (_, fty, _) -> (bname, ("", fty, true)) :: env
                       | None -> env)
                    env bindings
            | None -> env)
       | None -> env)
  | _ -> env

and match_diverges ctx env scrut arms =
  let scrut_ty = static_ty ctx env scrut in
  let exhaustive =
    match scrut_ty with
    | Some (Enum_ty ename) ->
        (match Hashtbl.find_opt ctx.enums ename with
         | Some el ->
             let covered_unguarded =
               List.fold_left
                 (fun acc arm ->
                    match (arm.pat.pdesc, arm.guard) with
                    | PEnum (_, pv, _), None -> pv :: acc
                    | _ -> acc)
                 [] arms
             in
             let has_unguarded_wildcard =
               List.exists
                 (fun (arm : match_arm) ->
                    arm.pat.pdesc = PWildcard && arm.guard = None)
                 arms
             in
             has_unguarded_wildcard
             || List.for_all
                  (fun (vname, _, _, _) -> List.mem vname covered_unguarded)
                  el.el_variants
         | None -> false)
    | _ -> false
  in
  exhaustive
  && List.for_all
       (fun (arm : match_arm) ->
          block_diverges ctx
            (match_arm_static_env ctx env scrut_ty arm)
            arm.body)
       arms

and switch_diverges ctx env cases =
  List.exists (fun c -> c.spat = SDefault) cases
  && List.for_all (fun c -> block_diverges ctx env c.sbody) cases

(* Bind one payload field of a matched variant into [env]:
   scalars load, strings load their (pointer, length) pair,
   arrays and aggregates copy into fresh homes (value
   semantics, like every other binding boundary). *)
and bind_payload_field ctx env span home fty off bname =
  match fty with
  | Prim Sa_types.Ptr ->
      let a = addr_of ctx home off in
      let p = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as ptr" p a);
      let l = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+8 as u64" l a);
      Hashtbl.replace ctx.str_lens p l;
      (bname, (p, Prim Sa_types.Ptr, false)) :: env
  | Prim t ->
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+%d as %s" r home off (prim_name t));
      (bname, (r, Prim t, false)) :: env
  | Raw_ptr ->
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+%d as ptr" r home off);
      (bname, (r, Raw_ptr, false)) :: env
  | Array_ty (elem, n) ->
      let dst = array_home ctx span elem n in
      array_copy ctx span dst (addr_of ctx home off) elem n;
      (bname, (dst, fty, true)) :: env
  | Struct_ty _ | Enum_ty _ ->
      let dst = aggregate_alloc ctx (aggregate_size ctx span fty) in
      copy_aggregate ctx span dst (addr_of ctx home off) fty;
      Hashtbl.replace owned_homes dst ();
      (bname, (dst, fty, true)) :: env
  | Vec_ty elem ->
      let dst = vec_home_alloc ctx in
      vec_copy_into ctx span dst (addr_of ctx home off) elem;
      Hashtbl.replace owned_homes dst ();
      (bname, (dst, fty, true)) :: env
  | Box_ty elem ->
      (* Box payload: load the stored alloc base; the match
         consumes the scrutinee, so the binding owns it. *)
      box_check_elem span elem;
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+%d as ptr" r home off);
      (bname, (r, fty, true)) :: env
  | Refcell_ty _elem ->
      (* RefCell payload: load the stored alloc base, like
         Box. *)
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = load %s+%d as ptr" r home off);
      (bname, (r, fty, true)) :: env
  | Slice_ty _ ->
      (* Slice payload: load the stored (ptr, len) pair;
         stored views are durable by construction. *)
      let (p, _l) = slice_pair_load ctx (addr_of ctx home off) in
      Hashtbl.replace ctx.str_durable p true;
      (bname, (p, fty, false)) :: env
  | Ref_ty _ ->
      err span
        "reference payload fields are not in the sla unit 21 \
         subset (references cannot be stored)"
  | Map_ty _ | Set_ty _ ->
      err span "map/set payload fields are not in the sla unit 10 subset"
  | Closure_ty _ ->
      err span
        "closure payload fields are not in the sla unit 12 \
         subset (closures cannot be stored)"
  | Iter_ty _ ->
      err span
        "iterator payload fields are not in the sla unit 20 \
         subset (iterators cannot be stored)"
  | Ty_var _ | Generic_ty _ -> err span "internal: generic type was not monomorphized"

and bind_match_arm ctx env home el (arm : match_arm) =
  match arm.pat.pdesc with
  | PWildcard -> env
  | PSome _ | PNone | POk _ | PErr _ ->
      err arm.pat.pspan "internal: Option/Result pattern was not monomorphized"
  | PEnum (_, pv, bindings) ->
      let (_, _, vfields, vtuple) =
        List.find (fun (n, _, _, _) -> n = pv) el.el_variants
      in
      let seen = ref [] in
      let bind env bname fty off =
        if bname = "_" then env
        else begin
          if List.mem bname !seen then
            err arm.pat.pspan
              (Printf.sprintf
                 "duplicate payload binding '%s' in match pattern"
                 bname);
          seen := bname :: !seen;
          bind_payload_field ctx env arm.pat.pspan home fty off bname
        end
      in
      if vtuple then begin
        if List.length bindings <> List.length vfields then
          err arm.pat.pspan
            (Printf.sprintf
               "pattern for variant '%s' binds %d payload \
                value(s) but the variant has %d (use _ to skip)"
               pv (List.length bindings) (List.length vfields));
        List.fold_left2
          (fun env bname (_, fty, off) -> bind env bname fty off)
          env bindings vfields
      end else
        List.fold_left
          (fun env bname ->
             if bname = "_" then env
             else
               match
                 List.find_opt (fun (n, _, _) -> n = bname) vfields
               with
               | None ->
                   err arm.pat.pspan
                     (Printf.sprintf
                        "variant '%s' has no payload field '%s' to \
                         bind"
                        pv bname)
               | Some (_, fty, off) -> bind env bname fty off)
          env bindings

and lower_match ctx env ~expected (e : expr) scrut arms : operand * ty =
  let carried =
    List.concat_map (fun (arm : match_arm) -> collect_carried env arm.body) arms
  in
  let env = pin_env env carried in
  (match static_ty ctx env scrut with
   | Some (Enum_ty _) | None -> ()
   | Some ty ->
       err scrut.espan
         (Printf.sprintf
            "match scrutinee must be an enum value, got %s \
             (switch covers integer scrutinees)"
            (ty_name ty)));
  let (home, sty) = aggregate_home ctx env scrut in
  let ename =
    match sty with
    | Enum_ty n -> n
    | _ ->
        err scrut.espan
          (Printf.sprintf
             "match scrutinee must be an enum value, got %s \
              (switch covers integer scrutinees)"
             (ty_name sty))
  in
  let el = enum_layout ctx e.espan ename in
  let arms =
    List.map
      (fun (arm : match_arm) ->
         { arm with pat = normalize_opt_pat ename arm.pat })
      arms
  in
  (* Validate arms: pattern enum, variant existence,
     reachability (an unguarded arm covers its variant; a
     guarded arm does not), and exhaustiveness. *)
  let covered_unguarded = ref [] in
  let wildcard_unguarded = ref false in
  List.iter
    (fun (arm : match_arm) ->
       match arm.pat.pdesc with
       | PSome _ | PNone | POk _ | PErr _ ->
           err arm.pat.pspan
             "internal: Option/Result pattern was not monomorphized"
       | PWildcard ->
           if !wildcard_unguarded then
             err arm.pat.pspan "unreachable match arm after an unguarded _ arm";
           if arm.guard = None then wildcard_unguarded := true
       | PEnum (pe, pv, _) ->
           if pe <> ename then
             err arm.pat.pspan
               (Printf.sprintf
                  "pattern names enum '%s' but the scrutinee has \
                   type '%s'"
                  pe ename);
           (match
              List.find_opt (fun (n, _, _, _) -> n = pv) el.el_variants
            with
            | None ->
                err arm.pat.pspan
                  (Printf.sprintf "enum '%s' has no variant '%s'" ename pv)
            | Some _ -> ());
           if !wildcard_unguarded || List.mem pv !covered_unguarded then
             err arm.pat.pspan
               (Printf.sprintf
                  "unreachable match arm for variant '%s' (an \
                   earlier unguarded arm already covers it)"
                  pv);
           if arm.guard = None then
             covered_unguarded := pv :: !covered_unguarded)
    arms;
  if not !wildcard_unguarded then begin
    let missing =
      List.filter_map
        (fun (vname, _, _, _) ->
           if List.mem vname !covered_unguarded then None else Some vname)
        el.el_variants
    in
    if missing <> [] then
      err e.espan
        (Printf.sprintf
           "non-exhaustive match on enum '%s': variant(s) %s not \
            covered by an unguarded arm (add arms or a _ arm)"
           ename (String.concat ", " missing))
  end;
  (* Result type: expected wins; otherwise the first arm tail
     with a static type (binding-aware), else the integer
     literal default, else void. *)
  let result_ty =
    match expected with
    | Some t -> t
    | None ->
        let rec find_ty = function
          | [] -> None
          | (arm : match_arm) :: rest ->
              (match arm.body.tail with
               | Some t ->
                   let env' =
                     match_arm_static_env ctx env (Some sty) arm
                   in
                   (match static_ty ctx env' t with
                    | Some _ as r -> r
                    | None -> find_ty rest)
               | None -> find_ty rest)
        in
        (match find_ty arms with
         | Some t -> t
         | None ->
             let tail_is_int_lit (arm : match_arm) =
               match arm.body.tail with
               | Some { edesc = Int_lit _; _ } -> true
               | Some { edesc = Unary (Neg, { edesc = Int_lit _; _ }); _ } ->
                   true
               | _ -> false
             in
             if List.exists tail_is_int_lit arms then
               Prim
                 (if
                    List.exists
                      (fun (arm : match_arm) ->
                         match arm.body.tail with
                         | Some t -> int_lit_tail_prim t = Sa_types.I64
                         | None -> false)
                      arms
                  then Sa_types.I64
                  else Sa_types.I32)
             else Prim Sa_types.Void)
  in
  let string_buf_size =
    match result_ty with
    | Prim Sa_types.Ptr ->
        let maxima =
          List.map
            (fun (arm : match_arm) ->
               match arm.body.tail with
               | Some t ->
                   let env' =
                     match_arm_static_env ctx env (Some sty) arm
                   in
                   string_static_maxlen ctx env' t
               | None -> None)
            arms
        in
        if List.exists (fun m -> m = None) maxima then
          err e.espan
            "string-valued match arms must end with string \
             literals or string variables in sla unit 7";
        List.fold_left
          (fun acc m -> max acc (Option.value m ~default:1))
          1 maxima
    | _ -> 1
  in
  let result = make_result_slot ctx e.espan result_ty string_buf_size in
  let tag = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
  let l_end = fresh_label ctx "MATCH_END" in
  let place_pre_match = place_snapshot ctx in
  let place_arms = ref [] in
  List.iter
    (fun (arm : match_arm) ->
       place_restore ctx place_pre_match;
       let l_body = fresh_label ctx "MATCH_ARM" in
       let l_next = fresh_label ctx "MATCH_NEXT" in
       (match arm.pat.pdesc with
        | PSome _ | PNone | POk _ | PErr _ ->
            err arm.pat.pspan
              "internal: Option/Result pattern was not monomorphized"
        | PWildcard ->
            emit_terminator ctx (Printf.sprintf "jmp %s" l_body)
        | PEnum (_, pv, _) ->
            let (_, disc, _, _) =
              List.find (fun (n, _, _, _) -> n = pv) el.el_variants
            in
            let c = fresh_reg ctx in
            emit ctx (Printf.sprintf "%s = eq %s, %Ld" c tag disc);
            emit_terminator ctx
              (Printf.sprintf "br %s -> %s, %s" c l_body l_next));
       emit_label ctx l_body;
       let env' = bind_match_arm ctx env home el arm in
       (match arm.guard with
        | Some g ->
            let (og, tg) =
              lower_expr ctx env' ~expected:(Some (Prim Sa_types.I1)) g
            in
            (match tg with
             | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
             | _ -> err g.espan "match guard must be a bool");
            let cg = ensure_reg ctx og Sa_types.I32 in
            let l_go = fresh_label ctx "MATCH_GO" in
            emit_terminator ctx
              (Printf.sprintf "br %s -> %s, %s" (operand_text cg)
                 l_go l_next);
            emit_label ctx l_go
        | None -> ());
       lower_block_into ctx env' arm.body result;
       place_arms :=
         (place_snapshot ctx, block_diverges ctx env' arm.body)
         :: !place_arms;
       if not (block_diverges ctx env' arm.body) then
         emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
       emit_label ctx l_next)
    arms;
  place_merge ctx place_pre_match !place_arms;
  (* Exhaustiveness makes the fallthrough unreachable; panic
     loudly rather than inventing a result if a tag ever
     arrives that no arm claimed. *)
  emit_terminator ctx "panic(88)";
  let all_diverge =
    List.for_all
      (fun (arm : match_arm) ->
         block_diverges ctx (match_arm_static_env ctx env (Some sty) arm)
           arm.body)
      arms
  in
  if all_diverge then ctx.diverged <- true else emit_label ctx l_end;
  result_operand result

and lower_switch_string ctx env (e : expr) (scrut : expr) cases
    scrut_is_string : operand * ty =
  (* String switch (unit 15): the scrutinee's (ptr, len) is
     taken once and each string-literal arm dispatches through
     [__sla_str_eq].  Only literal and bound-variable
     scrutinees are in the subset (the referee surface);
     computed scrutinees stay loudly rejected. *)
  if not scrut_is_string then
    err scrut.espan
      "string switch pattern against a non-string scrutinee; \
       string switch patterns need a string scrutinee";
  List.iter
    (fun c ->
       match c.spat with
       | SStr _ | SDefault -> ()
       | _ ->
           err e.espan
             "non-string switch pattern against a string \
              scrutinee; string switch patterns are string \
              literals or default")
    cases;
  let defaults =
    List.filter (fun c -> c.spat = SDefault) cases
  in
  (match defaults with
   | [] ->
       err e.espan
         "switch without a default arm is not in the sla unit 7 \
          subset (the referee grammar requires default)"
   | [ _ ] -> ()
   | _ -> err e.espan "switch has more than one default arm");
  let (sptr, slen) =
    match scrut.edesc with
    | String_lit _ | Ident _ -> string_operand ctx env scrut
    | _ ->
        err scrut.espan
          "switch scrutinee must be a string literal or a \
           string variable for a string switch in sla unit 15"
  in
  let seen = ref [] in
  List.iter
    (fun c ->
       match c.spat with
       | SStr s ->
           if List.mem s !seen then
             err e.espan
               (Printf.sprintf
                  "duplicate switch pattern for string %S" s);
           seen := s :: !seen
       | _ -> ())
    cases;
  ctx.need_str_eq_helper <- true;
  let l_end = fresh_label ctx "SWITCH_END" in
  let place_pre_switch = place_snapshot ctx in
  let place_cases = ref [] in
  List.iter
    (fun c ->
       place_restore ctx place_pre_switch;
       match c.spat with
       | SStr s ->
           let l_body = fresh_label ctx "SWITCH_CASE" in
           let l_next = fresh_label ctx "SWITCH_NEXT" in
           let cmp = fresh_reg ctx in
           emit ctx
             (Printf.sprintf "%s = call @__sla_str_eq(%s, %s, %s, %s)"
                cmp (borrow_text sptr) slen
                (borrow_text (string_const ctx s))
                (string_of_int (String.length s)));
           emit_terminator ctx
             (Printf.sprintf "br %s -> %s, %s" cmp l_body l_next);
           emit_label ctx l_body;
           lower_block_into ctx env c.sbody `Void;
           place_cases :=
             (place_snapshot ctx, block_diverges ctx env c.sbody)
             :: !place_cases;
           if not (block_diverges ctx env c.sbody) then
             emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
           emit_label ctx l_next
       | _ -> ())
    cases;
  let default_case = List.find (fun c -> c.spat = SDefault) cases in
  place_restore ctx place_pre_switch;
  lower_block_into ctx env default_case.sbody `Void;
  place_cases :=
    (place_snapshot ctx, block_diverges ctx env default_case.sbody)
    :: !place_cases;
  place_merge ctx place_pre_switch !place_cases;
  if switch_diverges ctx env cases then ctx.diverged <- true
  else emit_label ctx l_end;
  (Imm "0", Prim Sa_types.Void)

and lower_switch ctx env (e : expr) scrut cases : operand * ty =
  let carried =
    List.concat_map (fun c -> collect_carried env c.sbody) cases
  in
  let env = pin_env env carried in
  let has_str_pat =
    List.exists
      (fun c -> match c.spat with SStr _ -> true | _ -> false)
      cases
  in
  let scrut_is_string =
    match static_ty ctx env scrut with
    | Some (Prim Sa_types.Ptr) -> true
    | Some Raw_ptr -> true
    | _ -> false
  in
  if has_str_pat || scrut_is_string then
    lower_switch_string ctx env e scrut cases scrut_is_string
  else begin
  (* Scrutinee: an enum (dispatch on its tag) or an integer. *)
  let (disc_text, disc_ty, enum_name) =
    match static_ty ctx env scrut with
    | Some (Enum_ty ename) ->
        let (home, _) = aggregate_home ctx env scrut in
        let tag = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = load %s+0 as i64" tag home);
        (tag, Sa_types.I64, Some ename)
    | Some (Prim t) when is_integer_ty t ->
        let (opnd, _) =
          lower_expr ctx env ~expected:(Some (Prim t)) scrut
        in
        (operand_text (ensure_reg ctx opnd t), t, None)
    | Some (Prim Sa_types.I1) ->
        let (opnd, _) =
          lower_expr ctx env ~expected:(Some (Prim Sa_types.I1)) scrut
        in
        (operand_text (ensure_reg ctx opnd Sa_types.I1), Sa_types.I1, None)
    | _ ->
        let (opnd, ty) = lower_expr ctx env ~expected:None scrut in
        (match ty with
         | Enum_ty ename ->
             let tag = fresh_reg ctx in
             emit ctx
               (Printf.sprintf "%s = load %s+0 as i64" tag
                  (operand_text opnd));
             (tag, Sa_types.I64, Some ename)
         | Prim t when is_integer_ty t ->
             (operand_text (ensure_reg ctx opnd t), t, None)
         | Prim Sa_types.I1 ->
             (operand_text (ensure_reg ctx opnd Sa_types.I1),
              Sa_types.I1, None)
         | _ ->
             err scrut.espan
               (Printf.sprintf
                  "switch scrutinee must be an integer, a bool, \
                   or an enum value, got %s"
                  (ty_name ty)))
  in
  (* Validate cases: exactly one default (the referee grammar
     requires it), no duplicate patterns. *)
  let defaults =
    List.filter (fun c -> c.spat = SDefault) cases
  in
  (match defaults with
   | [] ->
       err e.espan
         "switch without a default arm is not in the sla unit 7 \
          subset (the referee grammar requires default)"
   | [ _ ] -> ()
   | _ -> err e.espan "switch has more than one default arm");
  let seen = ref [] in
  let case_value (c : switch_case) : string =
    match c.spat with
    | SStr _ ->
        err e.espan
          "string switch pattern against a non-string \
           scrutinee"
    | SDefault -> "default"
    | SBool b ->
        (match enum_name with
         | Some ename ->
             err e.espan
               (Printf.sprintf
                  "bool switch pattern against enum '%s' \
                   scrutinee; use %s::Variant patterns"
                  ename ename)
         | None ->
             if disc_ty = Sa_types.I1 then if b then "1" else "0"
             else
               err e.espan
                 "bool switch pattern against an integer \
                  scrutinee")
    | SInt (lexeme, neg) ->
        (match enum_name with
         | Some ename ->
             err e.espan
               (Printf.sprintf
                  "integer switch pattern against enum '%s' \
                   scrutinee; use %s::Variant patterns"
                  ename ename)
         | None ->
             if disc_ty = Sa_types.I1 then
               err e.espan
                 "integer switch pattern against a bool \
                  scrutinee; use true/false patterns"
             else
               let opnd =
                 int_operand e.espan lexeme None disc_ty ~neg
               in
               operand_text opnd)
    | SConst (name, neg) ->
        (match enum_name with
         | Some ename ->
             err e.espan
               (Printf.sprintf
                  "const switch pattern '%s' against enum '%s' \
                   scrutinee; use %s::Variant patterns"
                  name ename ename)
         | None ->
             (match Hashtbl.find_opt ctx.const_values name with
              | Some { cv_val = `Bool b; _ } ->
                  if neg then
                    err e.espan
                      (Printf.sprintf
                         "switch pattern '-%s' negates a bool \
                          const"
                         name)
                  else if disc_ty = Sa_types.I1 then
                    if b then "1" else "0"
                  else
                    err e.espan
                      (Printf.sprintf
                         "bool const switch pattern '%s' against \
                          an integer scrutinee"
                         name)
              | Some { cv_val = `Int v; _ } ->
                  if disc_ty = Sa_types.I1 then
                    err e.espan
                      (Printf.sprintf
                         "integer const switch pattern '%s' \
                          against a bool scrutinee; use \
                          true/false patterns"
                         name)
                  else
                  let v = if neg then Int64.neg v else v in
                  let v = wrap_bits v disc_ty in
                  (match disc_ty with
                   | t when is_signed_ty t -> Int64.to_string v
                   | _ ->
                       if v >= 0L then Int64.to_string v
                       else
                         let buf = Buffer.create 20 in
                         let rec go x =
                           if x <> 0L then begin
                             let d = Int64.unsigned_rem x 10L in
                             go (Int64.unsigned_div x 10L);
                             Buffer.add_char buf
                               (Char.chr
                                  (Char.code '0' + Int64.to_int d))
                           end
                         in
                         go v;
                         Buffer.contents buf)
              | Some _ ->
                  err e.espan
                    (Printf.sprintf
                       "switch pattern const '%s' is not an \
                        integer const"
                       name)
              | None ->
                  err e.espan
                    (Printf.sprintf
                       "switch pattern '%s' is not a top-level \
                        const (switch patterns are integer \
                        literals, integer consts, Enum::Variant, \
                        or default)"
                       name)))
    | SEnum (pe, pv) ->
        (match enum_name with
         | None ->
             err e.espan
               (Printf.sprintf
                  "enum switch pattern '%s::%s' against an \
                   integer scrutinee"
                  pe pv)
         | Some ename ->
             if pe <> ename then
               err e.espan
                 (Printf.sprintf
                    "switch pattern names enum '%s' but the \
                     scrutinee has type '%s'"
                    pe ename);
             let el = enum_layout ctx e.espan ename in
             (match
                List.find_opt (fun (n, _, _, _) -> n = pv) el.el_variants
              with
              | None ->
                  err e.espan
                    (Printf.sprintf
                       "enum '%s' has no variant '%s'" ename pv)
              | Some (_, disc, _, _) -> Int64.to_string disc))
  in
  let valued_cases =
    List.map
      (fun c ->
         let v = case_value c in
         if c.spat <> SDefault then begin
           if List.mem v !seen then
             err e.espan
               (Printf.sprintf "duplicate switch pattern for value %s" v);
           seen := v :: !seen
         end;
         (v, c))
      cases
  in
  let l_end = fresh_label ctx "SWITCH_END" in
  let place_pre_switch = place_snapshot ctx in
  let place_cases = ref [] in
  List.iter
    (fun (v, c) ->
       if c.spat <> SDefault then begin
         place_restore ctx place_pre_switch;
         let l_body = fresh_label ctx "SWITCH_CASE" in
         let l_next = fresh_label ctx "SWITCH_NEXT" in
         let cmp = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = eq %s, %s" cmp disc_text v);
         emit_terminator ctx
           (Printf.sprintf "br %s -> %s, %s" cmp l_body l_next);
         emit_label ctx l_body;
         lower_block_into ctx env c.sbody `Void;
         place_cases :=
           (place_snapshot ctx, block_diverges ctx env c.sbody)
           :: !place_cases;
         if not (block_diverges ctx env c.sbody) then
           emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
         emit_label ctx l_next
       end)
    valued_cases;
  (* The default body runs at the fallthrough. *)
  let default_case = List.find (fun c -> c.spat = SDefault) cases in
  place_restore ctx place_pre_switch;
  lower_block_into ctx env default_case.sbody `Void;
  place_cases :=
    (place_snapshot ctx, block_diverges ctx env default_case.sbody)
    :: !place_cases;
  place_merge ctx place_pre_switch !place_cases;
  if switch_diverges ctx env cases then ctx.diverged <- true
  else emit_label ctx l_end;
  (Imm "0", Prim Sa_types.Void)
  end

(* Names assigned inside [b] that resolve to bindings in [env]
   (not shadowed by a [let] inside [b]): the loop-carried set.
   These must be pinned to one slot before the loop head so back
   edges observe current values. *)
(* Scalar variables captured by a closure body (unit 12):
   free [Ident] uses resolving to integer/bool/float
   bindings in [env].  These are pinned at the definition
   point so the inlined body observes later assignments,
   matching the referee's expansion-point capture
   resolution.  Aggregate/array/Vec/map homes are fixed
   pointers and need no pinning; string captures keep
   their definition-point text (string assignment rebinds
   rather than writing a slot). *)
and free_scalar_captures (env : env) (params : closure_param list)
    (body : expr) : string list =
  let acc = ref [] in
  let note bound name =
    if not (List.mem name bound) then
      match List.assoc_opt name env with
      | Some (_, Prim t, _)
        when is_integer_ty t || is_float_ty t || t = Sa_types.I1 ->
          if not (List.mem name !acc) then acc := name :: !acc
      | _ -> ()
  in
  let rec walk_block bound (b : block) =
    let bound = List.fold_left walk_stmt bound b.stmts in
    (match b.tail with Some e -> walk_expr bound e | None -> ())
  and walk_stmt bound (s : stmt) =
    match s.sdesc with
    | Let (n, _, v) -> walk_expr bound v; n :: bound
    | Place_assign (place, _, v) ->
        walk_expr bound place; walk_expr bound v; bound
    | Return (Some e) -> walk_expr bound e; bound
    | Return None | Break | Continue -> bound
    | Expr_stmt e -> walk_expr bound e; bound
    | Block_stmt b -> walk_block bound b; bound
    | While (c, b) -> walk_expr bound c; walk_block bound b; bound
    | For (n, lo, hi, b) ->
        walk_expr bound lo; walk_expr bound hi;
        walk_block (n :: bound) b; bound
  and walk_expr bound (e : expr) =
    match e.edesc with
    | Ident name -> note bound name
    | Closure (ps, b) ->
        walk_expr (List.map (fun (p : closure_param) -> p.cpname) ps @ bound) b
    | Apply (callee, args) ->
        walk_expr bound callee; List.iter (walk_expr bound) args
    | Borrow inner -> walk_expr bound inner
    | If_expr (c, t, el) ->
        walk_expr bound c;
        walk_block bound t;
        (match el with Some b -> walk_block bound b | None -> ())
    | Match_expr (scrut, arms) ->
        walk_expr bound scrut;
        List.iter
          (fun (arm : match_arm) ->
             let bindings =
               match arm.pat.pdesc with
               | PEnum (_, _, bs) -> bs
               | PWildcard -> []
               | PSome bs | POk bs | PErr bs -> bs
               | PNone -> []
             in
             let bound' = bindings @ bound in
             (match arm.guard with
              | Some g -> walk_expr bound' g
              | None -> ());
             walk_block bound' arm.body)
          arms
    | Switch_expr (scrut, cases) ->
        walk_expr bound scrut;
        List.iter (fun c -> walk_block bound c.sbody) cases
    | Binary (_, a, b) -> walk_expr bound a; walk_expr bound b
    | Unary (_, e') -> walk_expr bound e'
    | Cast (e', _) -> walk_expr bound e'
    | Call (_, args) -> List.iter (walk_expr bound) args
    | Method_call (recv, _, args) ->
        walk_expr bound recv; List.iter (walk_expr bound) args
    | Assoc_call (_, _, args) -> List.iter (walk_expr bound) args
    | Field (base, _) -> walk_expr bound base
    | Struct_lit (_, fields, update) ->
        List.iter (fun (_, v) -> walk_expr bound v) fields;
        (match update with Some b -> walk_expr bound b | None -> ())
    | Enum_lit (_, _, fields) ->
        List.iter (fun (_, v) -> walk_expr bound v) fields
    | Array_lit elems -> List.iter (walk_expr bound) elems
    | Array_repeat (v, _) -> walk_expr bound v
    | Index (t, i) -> walk_expr bound t; walk_expr bound i
    | _ -> ()
  in
  walk_expr (List.map (fun (p : closure_param) -> p.cpname) params) body;
  !acc

and collect_carried env (b : block) : string list =
  let acc = ref [] in
  let rec walk_block locals (b : block) =
    let locals = List.fold_left walk_stmt locals b.stmts in
    (match b.tail with Some e -> walk_expr locals e | None -> ())
  and walk_stmt locals (s : stmt) =
    match s.sdesc with
    | Let (n, _, v) -> walk_expr locals v; n :: locals
    | Place_assign (place, _, v) ->
        walk_expr locals place;
        walk_expr locals v;
        (match place.edesc with
         | Ident n ->
             if (not (List.mem n locals)) && List.mem_assoc n env
                && not (List.mem n !acc)
             then acc := n :: !acc
         | _ ->
             (* Field/index writes go through fixed home
                pointers, so the aggregate binding itself is
                not loop-carried. *)
             ());
        locals
    | Return (Some e) -> walk_expr locals e; locals
    | Return None | Break | Continue -> locals
    | Expr_stmt e -> walk_expr locals e; locals
    | Block_stmt b -> walk_block locals b; locals
    | While (c, b) -> walk_expr locals c; walk_block locals b; locals
    | For (n, lo, hi, b) ->
        walk_expr locals lo; walk_expr locals hi;
        walk_block (n :: locals) b; locals
  and walk_expr locals (e : expr) =
    match e.edesc with
    | If_expr (c, t, el) ->
        walk_expr locals c;
        walk_block locals t;
        (match el with Some b -> walk_block locals b | None -> ())
    | Match_expr (scrut, arms) ->
        walk_expr locals scrut;
        List.iter
          (fun (arm : match_arm) ->
             let bindings =
               match arm.pat.pdesc with
               | PEnum (_, _, bs) -> bs
               | PWildcard -> []
               | PSome bs | POk bs | PErr bs -> bs
               | PNone -> []
             in
             let locals' = bindings @ locals in
             (match arm.guard with
              | Some g -> walk_expr locals' g
              | None -> ());
             walk_block locals' arm.body)
          arms
    | Switch_expr (scrut, cases) ->
        walk_expr locals scrut;
        List.iter (fun c -> walk_block locals c.sbody) cases
    | Binary (_, a, b) -> walk_expr locals a; walk_expr locals b
    | Unary (_, e') -> walk_expr locals e'
    | Call (_, args) -> List.iter (walk_expr locals) args
    | Method_call (recv, _, args) ->
        walk_expr locals recv; List.iter (walk_expr locals) args
    | Assoc_call (_, _, args) -> List.iter (walk_expr locals) args
    | Field (base, _) -> walk_expr locals base
    | Struct_lit (_, fields, update) ->
        List.iter (fun (_, v) -> walk_expr locals v) fields;
        (match update with Some b -> walk_expr locals b | None -> ())
    | Enum_lit (_, _, fields) ->
        List.iter (fun (_, v) -> walk_expr locals v) fields
    | Array_lit elems -> List.iter (walk_expr locals) elems
    | Array_repeat (v, _) -> walk_expr locals v
    | Index (t, i) -> walk_expr locals t; walk_expr locals i
    | Closure (ps, body) ->
        walk_expr
          (List.map (fun (p : closure_param) -> p.cpname) ps @ locals)
          body
    | Apply (callee, args) ->
        walk_expr locals callee; List.iter (walk_expr locals) args
    | Borrow inner -> walk_expr locals inner
    | Cast (e', _) -> walk_expr locals e'
    | _ -> ()
  in
  walk_block [] b;
  !acc

(* Mark the first (innermost) binding of each name in [names] as
   pinned, keeping its current register as the loop slot. *)
and pin_env env names =
  let rec go seen = function
    | [] -> []
    | (n, (r, t, p)) :: rest ->
        if List.mem n names && not (List.mem n seen)
        then (n, (r, t, true)) :: go (n :: seen) rest
        else (n, (r, t, p)) :: go seen rest
  in
  go [] env

(* Whether [b] contains a [continue] targeting the loop whose body
   [b] is (continues inside nested loops target those loops). *)
and body_has_continue (b : block) : bool =
  let rec in_block (b : block) =
    List.exists in_stmt b.stmts
    || (match b.tail with Some e -> in_expr e | None -> false)
  and in_stmt (s : stmt) =
    match s.sdesc with
    | Continue -> true
    | Block_stmt b -> in_block b
    | Expr_stmt e -> in_expr e
    | Place_assign (p, _, v) -> in_expr p || in_expr v
    | Let (_, _, v) -> in_expr v
    | Return (Some e) -> in_expr e
    | _ -> false
  and in_expr (e : expr) =
    match e.edesc with
    | If_expr (_, t, el) ->
        in_block t
        || (match el with Some b -> in_block b | None -> false)
    | Match_expr (scrut, arms) ->
        in_expr scrut
        || List.exists
             (fun (arm : match_arm) ->
                (match arm.guard with
                 | Some g -> in_expr g
                 | None -> false)
                || in_block arm.body)
             arms
    | Switch_expr (scrut, cases) ->
        in_expr scrut
        || List.exists (fun c -> in_block c.sbody) cases
    | Binary (_, a, b) -> in_expr a || in_expr b
    | Unary (_, e') -> in_expr e'
    | Call (_, args) -> List.exists in_expr args
    | Method_call (recv, _, args) ->
        in_expr recv || List.exists in_expr args
    | Assoc_call (_, _, args) -> List.exists in_expr args
    | Field (base, _) -> in_expr base
    | Struct_lit (_, fields, update) ->
        List.exists (fun (_, v) -> in_expr v) fields
        || (match update with Some b -> in_expr b | None -> false)
    | Enum_lit (_, _, fields) ->
        List.exists (fun (_, v) -> in_expr v) fields
    | Array_lit elems -> List.exists in_expr elems
    | Array_repeat (v, _) -> in_expr v
    | Index (t, i) -> in_expr t || in_expr i
    | Closure (_, body) -> in_expr body
    | Apply (callee, args) -> in_expr callee || List.exists in_expr args
    | Borrow inner -> in_expr inner
    | Cast (e', _) -> in_expr e'
    | _ -> false
  in
  in_block b

(* Resolve an assignment place ([Field]/[Index] chains rooted
   at a variable or aggregate field) to the address register
   pointing at the place value, its type, and an optional
   out-of-bounds miss label from index steps (the caller emits
   the panic-87 write path there). *)
and resolve_place ctx env (e : expr) : string * ty * string option =
  (* A place rooted at a top-level const (unit 17 array
     consts included) is not writable: consts are immutable,
     and materialised copies must never be written back. *)
  let rec check_root (x : expr) =
    match x.edesc with
    | Ident name ->
        if
          List.assoc_opt name env = None
          && Hashtbl.mem ctx.const_values name
        then
          err e.espan
            (Printf.sprintf
               "cannot assign to const '%s' (top-level consts \
                are immutable)"
               name)
    | Index (t, _) -> check_root t
    | Field (b, _) -> check_root b
    | Deref inner -> check_root inner
    | _ -> ()
  in
  check_root e;
  match e.edesc with
  | Field (base, fname) ->
      (match static_ty ctx env base with
       | Some (Ref_ty (Struct_ty sname)) | Some (Struct_ty sname) ->
           let sl = struct_layout ctx e.espan sname in
           (match
              List.find_opt (fun (n, _, _) -> n = fname) sl.sl_fields
            with
            | None ->
                err e.espan
                  (Printf.sprintf "struct '%s' has no field '%s'"
                     sname fname)
            | Some (_, fty, off) ->
                (* A field write through a Vec index bounds-
                   checks as a write (miss panics 87), so the
                   element address comes from [vec_index_addr]
                   with its miss label, not the read-flavoured
                   [vec_elem_home]. *)
                (match base.edesc with
                 | Index (target, idx) ->
                     (match static_ty ctx env target with
                      | Some (Vec_ty elem) ->
                          let (home, _e) =
                            lower_vec_value ctx env target
                          in
                          let (ptr, l_miss) =
                            vec_index_addr ~code:87 ctx env home elem idx
                          in
                          (addr_of ctx ptr off, fty, Some l_miss)
                      | Some (Array_ty _) ->
                          (* A field write through an array index
                             bounds-checks as a write (miss panics
                             87), so the element address comes from
                             [index_addr] with its miss label, not
                             the read-flavoured [array_elem_home]. *)
                          let (home, elem, n) =
                            lower_array_value ctx env target
                          in
                          let (ptr, l_miss) =
                            index_addr ctx env e home elem n idx
                          in
                          (addr_of ctx ptr off, fty, Some l_miss)
                      | Some (Slice_ty elem) ->
                          let (ptr_text, len_text, _e) =
                            slice_pair ctx env target
                          in
                          let (ptr, l_miss) =
                            slice_index_addr ctx env ptr_text len_text
                              elem idx
                          in
                          (addr_of ctx ptr off, fty, Some l_miss)
                      | _ ->
                          let (home, _) = aggregate_home ctx env base in
                          (addr_of ctx home off, fty, None))
                 | _ ->
                     let (home, _) = aggregate_home ctx env base in
                     (addr_of ctx home off, fty, None)))
       | Some (Enum_ty ename) ->
           err e.espan
             (Printf.sprintf
                "enum '%s' values have no fields to assign; use \
                 match to inspect them"
                ename)
       | Some ty ->
           err e.espan
             (Printf.sprintf
                "field assignment on a value of type %s; only \
                 structs have fields in sla unit 7"
                (ty_name ty))
       | None ->
           let (_home, bty) = aggregate_home ctx env base in
           err e.espan
             (Printf.sprintf
                "field assignment on a value of type %s; only \
                 structs have fields in sla unit 7"
                (ty_name bty)))
  | Index (target, idx) ->
      (match static_ty ctx env target with
       | Some (Vec_ty elem) ->
           let (home, _e) = lower_vec_value ctx env target in
           let (ptr, l_miss) = vec_index_addr ~code:87 ctx env home elem idx in
           (ptr, elem, Some l_miss)
       | Some (Slice_ty elem) ->
           (* A slice element write bounds-checks as a write
              (miss panics 87 via the caller's miss handling),
              like a Vec element write. *)
           let (ptr_text, len_text, _e) = slice_pair ctx env target in
           let (ptr, l_miss) =
             slice_index_addr ctx env ptr_text len_text elem idx
           in
           (ptr, elem, Some l_miss)
       | _ ->
           let (home, elem, n) = lower_array_value ctx env target in
           let (ptr, l_miss) = index_addr ctx env e home elem n idx in
           (ptr, elem, Some l_miss))
  | Deref inner ->
      (* Assignment/address through a dereference (unit 21
         S3a L5): the pointee address from [deref_pointer]. *)
      (match deref_pointer ctx env inner with
       | (addr, Some pointee) -> (addr, pointee, None)
       | (_, None) ->
           err e.espan
             "assignment through a raw pointer dereference is \
              not in the sla unit 21 subset (the pointee type \
              is unknown)")
  | _ ->
      err e.espan
        "assignment target must be a variable, a field path, \
         an array index, or a dereference in sla unit 21"

and lower_stmts ctx env stmts =
  (* unit 21 S3a: local borrows are scoped to this block and
     the block's written-through map is live while it lowers *)
  let saved_borrows = ctx.active_borrows in
  let saved_views = ctx.view_origins in
  ctx.borrow_write_stack <-
    compute_borrow_writes ctx stmts None :: ctx.borrow_write_stack;
  let finish result =
    ctx.borrow_write_stack <- List.tl ctx.borrow_write_stack;
    ctx.active_borrows <- saved_borrows;
    ctx.view_origins <- saved_views;
    result
  in
  finish
    (let () = () in
     lower_stmts_body ctx env stmts)

and lower_stmts_body ctx env stmts =
  (* Redeclaration (unit 18): each [lower_stmts] call lowers one
     lexical block, so a second [let] of a name already declared
     by an earlier statement of this same block rejects loudly.
     Bindings arriving in [env] (parameters, the [for] variable,
     match payloads, outer-block [let]s) belong to outer scopes:
     shadowing them from this block stays legal, as the corpus
     relies on nested-scope shadowing. *)
  let rec go env declared = function
    | [] -> (env, false)
    | s :: rest ->
        (match s.sdesc with
         | Let (name, _, _) ->
             if List.mem name declared then
               err s.sspan
                 (Printf.sprintf
                    "redeclaration of '%s' in the same scope in \
                     sla unit 18 (a second let of the same name in \
                     one block is rejected; shadow it in a nested \
                     block or rename one binding)"
                    name)
         | _ -> ());
        let declared' =
          match s.sdesc with
          | Let (name, _, _) -> name :: declared
          | _ -> declared
        in
        let (env', diverged) = lower_stmt ctx env s in
        if diverged then (env', true) else go env' declared' rest
  in
  go env [] stmts

(* Return a string value through the caller-allocated (ptr,
   len) pair home ([__sla_str_out]).  Durable bytes ([&const]
   blobs, string parameters, heap copies) pass by pointer;
   frame-local buffers (computed strings, [if]/[match] copy
   buffers, field loads) are copied to a heap [alloc] first so
   the returned pointer outlives this frame. *)
and lower_string_return ctx env (e : expr) =
  let out =
    match ctx.cur_out with
    | Some o -> o
    | None ->
        err e.espan
          "internal: string return without an out-parameter home"
  in
  let (text, len_text) = string_operand ctx env e in
  let text =
    if Hashtbl.find_opt ctx.str_durable text = Some true then text
    else begin
      let hb = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = alloc %s" hb len_text);
      copy_string_into ctx hb (text, len_text);
      Hashtbl.replace ctx.str_durable hb true;
      hb
    end
  in
  emit ctx (Printf.sprintf "store %s+0, %s as ptr" out text);
  emit ctx (Printf.sprintf "store %s+8, %s as u64" out len_text);
  release_for_return ctx env (Some e);
  emit_terminator ctx "return"

and lower_stmt ctx env (s : stmt) : env * bool =
  match s.sdesc with
  | Let (name, ann, value)
    when (match value.edesc with
          | Closure _ -> true
          | Borrow { edesc = Closure _; _ } -> true
          | Ident src ->
              (match List.assoc_opt src env with
               | Some (_, Closure_ty _, _) -> true
               | _ -> false)
          | _ -> false) ->
      (* Closure binding (unit 12): no SA instruction; the
         literal and its definition-point environment are
         recorded under a fresh binding register, with
         scalar captures pinned so later assignments write
         through.  A plain [let g = f] alias shares the
         same literal; a [^] move marker on the literal is
         accepted as in the referee. *)
      (match ann with
       | Some _ ->
           err s.sspan
             "closure bindings cannot carry a type \
              annotation in sla unit 12"
       | None -> ());
      (match value.edesc with
       | Ident src ->
           let (reg, ty, _pinned) = lookup_env s.sspan env src in
           ((name, (reg, ty, false)) :: env, false)
       | Closure (params, body)
       | Borrow { edesc = Closure (params, body); _ } ->
           validate_closure_params s.sspan params;
           let captured = free_scalar_captures env params body in
           let denv = pin_env env captured in
           ctx.reg_counter <- ctx.reg_counter + 1;
           let reg =
             Printf.sprintf "closure_%s_%d" name ctx.reg_counter
           in
           let ty = closure_static_ty ctx denv params None body in
           Hashtbl.replace ctx.closure_lits reg (params, body, denv);
           ((name, (reg, ty, false)) :: denv, false)
       | _ -> err s.sspan "internal: closure binding shape")
  | Let (name, ann, value) ->
      let (opnd, ty) = lower_expr ctx env ~expected:ann value in
      (* unit 21 S3a (muse 65086): register a local borrow
         ([&place] binding, a RefCell borrow handle, or a
         plain alias of a borrow) and reject it when it
         overlaps a live borrow with a write on either side *)
      let register_new_borrow (place_expr : expr) =
        match place_of_expr place_expr with
        | Some place ->
            let parent_group = borrow_group_of ctx (place_root place) in
            let origin = resolve_borrow_place ctx place in
            check_new_local_borrow ctx s.sspan name origin parent_group;
            ctx.borrow_group_counter <- ctx.borrow_group_counter + 1;
            ctx.active_borrows <-
              (name, origin, ctx.borrow_group_counter)
              :: ctx.active_borrows
        | None -> ()
      in
      (match value.edesc with
       | Ref inner -> register_new_borrow inner
       | Method_call (recv, ("borrow" | "borrow_mut"), []) -> (
           match ty with
           | Ref_ty _ -> register_new_borrow recv
           | _ -> ())
       | Ident src -> (
           match borrow_group_of ctx src with
           | Some g ->
               let origin = resolve_borrow_place ctx src in
               ctx.active_borrows <- (name, origin, g) :: ctx.active_borrows
           | None -> ())
       | _ -> ());
      (* unit 21 S4b-2: a binding initialized from a view
         production (or from another view binding) is itself
         a view of the same origin; a plain let from a
         handle-newtype binding moves the handle (the source
         is dead afterwards) and kills its live views *)
      (match view_origin_of_expr ctx value with
       | Some origin -> ctx.view_origins <- (name, origin) :: ctx.view_origins
       | None -> ());
      (match value.edesc with
       | Ident src when is_handle_newtype_ty ctx s.sspan ty ->
           mark_place_moved ctx env s.sspan src
             (Printf.sprintf "by the let-binding of '%s'" name);
           invalidate_view_origin ctx src
       | _ -> ());
      (* unit 19: a let-binding extraction copies (clone on
         extract), so the source place stays live; storing uses
         inside the value (field fills) already consumed their
         places at the fill site. The new binding starts with a
         clean place state. *)
      clear_place ctx name;
      let (opnd, ty) =
        match ann with
        | Some (Prim pt) when ty <> Prim pt ->
            (match ty with
             | Prim pf when is_integer_ty pf && is_integer_ty pt ->
                 (convert ctx s.sspan opnd pf pt, Prim pt)
             | _ ->
                 err s.sspan
                   (Printf.sprintf
                      "let '%s' annotated %s but value has type %s" name
                      (ty_name (Prim pt)) (ty_name ty)))
        | Some Raw_ptr when ty = Prim Sa_types.Ptr ->
            (* A string value bound to a raw ptr annotation
               keeps its known length for later C-string
               reads (unit 20). *)
            let (text, len_text) = string_operand ctx env value in
            Hashtbl.replace ctx.str_lens text len_text;
            let opnd =
              if String.length text > 0 && text.[0] = '&' then
                Imm text
              else Reg text
            in
            (opnd, Raw_ptr)
        | Some t when t <> ty ->
            err s.sspan
              (Printf.sprintf "let '%s' annotated %s but value has type %s"
                 name (ty_name t) (ty_name ty))
        | _ -> (opnd, ty)
      in
      (match ty with
       | Ty_var _ | Generic_ty _ -> err s.sspan "internal: generic type was not monomorphized"
       | Closure_ty _ ->
           err s.sspan
             "a closure value in sla unit 12 may only be \
              bound directly from a closure literal or a \
              plain let alias"
       | Prim Sa_types.Void -> err s.sspan "cannot bind a void value"
       | Prim Sa_types.Ptr ->
           (* String binding: the env reg is the string ptr operand
              text itself (a [&SLA_STR_n] const, an if-expression
              ptr register, or a computed-string buffer); no SA
              instruction materialises it.  The value was already
              lowered above: when that lowering registered a
              length for the operand (literals, variables, fields,
              if/match buffers, computed strings, string calls),
              reuse the operand instead of lowering the value a
              second time (which would re-evaluate its arguments). *)
           let text =
             let t = operand_text opnd in
             if Hashtbl.mem ctx.str_lens t then t
             else begin
               let (text, _len) = string_operand ctx env value in
               text
             end
           in
           (* Unit 18: a plain let from a String variable moves
              it (the Vec/GrowVec exemption is Vec-only). *)
           (match value.edesc with
            | Ident src ->
                mark_string_moved ctx src text
                  (Printf.sprintf "by the let-binding of '%s'" name)
            | _ -> ());
           ((name, (text, ty, false)) :: env, false)
       | Array_ty (elem, n) ->
           (match value.edesc with
            | Array_lit _ | Array_repeat _ | If_expr _ | Match_expr _ ->
                (* Fresh home from the literal / branch
                   expression: bind it directly. *)
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh home with the source
                   elements copied in. *)
                let home = array_home ctx s.sspan elem n in
                array_copy ctx s.sspan home (operand_text opnd) elem n;
                ((name, (home, ty, true)) :: env, false))
       | Struct_ty _ | Enum_ty _ ->
           (match value.edesc with
            | Struct_lit _ | Enum_lit _ | Call _ | Method_call _
            | Assoc_call _ | If_expr _ | Match_expr _ ->
                (* Fresh home from the literal / call / branch
                   expression: bind it directly. *)
                Hashtbl.replace owned_homes (operand_text opnd) ();
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh home with the source
                   aggregate copied in. *)
                let home =
                  aggregate_alloc ctx (aggregate_size ctx s.sspan ty)
                in
                copy_aggregate ctx s.sspan home (operand_text opnd) ty;
                Hashtbl.replace owned_homes home ();
                ((name, (home, ty, true)) :: env, false))
       | Vec_ty elem ->
           (match value.edesc with
            | Assoc_call _ | Call _ | Method_call _ | If_expr _
            | Match_expr _ ->
                (* Fresh home from Vec::new() / call / branch
                   expression: bind it directly. *)
                Hashtbl.replace owned_homes (operand_text opnd) ();
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh home with the source
                   Vec deep-copied in. *)
                let home = vec_home_alloc ctx in
                vec_copy_into ctx s.sspan home (operand_text opnd) elem;
                Hashtbl.replace owned_homes home ();
                ((name, (home, ty, true)) :: env, false))
       | Box_ty elem ->
           (* Box binding (unit 21 S2a2): the env reg is the
              alloc base itself.  A fresh [Box::new] / call
              result binds directly; a plain let from a Box
              binding moves it (no copy can alias the block). *)
           box_check_elem s.sspan elem;
           let reg =
             match value.edesc with
             | Ident src ->
                 mark_place_moved ctx env s.sspan src
                   (Printf.sprintf "by the let-binding of '%s'" name);
                 operand_text opnd
             | Field _ ->
                 (* Clone on extract (unit 19): the field place
                    stays live, so the binding takes a fresh
                    block holding a copy of the payload word. *)
                 let (base, mat) = ptr_reg_of ctx opnd in
                 let nb = fresh_reg ctx in
                 emit ctx (Printf.sprintf "%s = alloc 8" nb);
                 let w = fresh_reg ctx in
                 emit ctx
                   (Printf.sprintf "%s = load %s+0 as u64" w base);
                 emit ctx (Printf.sprintf "store %s+0, %s as u64" nb w);
                 if mat then emit ctx (Printf.sprintf "!%s" base);
                 nb
             | _ -> operand_text opnd
           in
           ((name, (reg, ty, true)) :: env, false)
       | Refcell_ty elem ->
           (* RefCell binding (unit 21 S3a L5): like Box, the
              env reg is the alloc base; a plain let from a
              RefCell binding moves it, a field extract
              clones the payload block. *)
           let reg =
             match value.edesc with
             | Ident src ->
                 mark_place_moved ctx env s.sspan src
                   (Printf.sprintf "by the let-binding of '%s'" name);
                 operand_text opnd
             | Field _ -> refcell_clone ctx s.sspan opnd elem
             | _ -> operand_text opnd
           in
           ((name, (reg, ty, true)) :: env, false)
       | Iter_ty _elem ->
           (match value.edesc with
            | Method_call _ | Call _ | If_expr _ | Match_expr _ ->
                (* Fresh descriptor from iter()/an adapter: bind
                   it directly.  The descriptor is non-owning,
                   so the binding needs no release. *)
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh descriptor with the
                   source descriptor copied in. *)
                let home = iter_desc_copy ctx (operand_text opnd) in
                ((name, (home, ty, true)) :: env, false))
       | Slice_ty elem ->
           (* Slice binding: the env reg is the view's ptr
              text with its length registered, like a string
              binding; the view is non-owning, so no move
              tracking and no copy.  A branch-result pair home
              loads through to its ptr first. *)
           let text = operand_text opnd in
           let text =
             if Hashtbl.mem ctx.slice_homes text then begin
               let (p, _l) = slice_pair_load ctx text in
               p
             end else if Hashtbl.mem ctx.str_lens text then text
             else begin
               let (ptr, _len, eelem) = slice_pair ctx env value in
               if eelem <> elem then
                 err s.sspan
                   (Printf.sprintf
                      "let '%s' value has type %s, expected %s" name
                      (ty_name (Slice_ty eelem)) (ty_name ty));
               ptr
             end
           in
           ((name, (text, ty, false)) :: env, false)
       | Ref_ty elem ->
           (* Reference binding (unit 21 S3a L5): the binding
              aliases the pointee storage exactly like a [&]
              parameter — scalar/string/slice/Box/RefCell
              pointees read and write through the slot
              ([ref_slots]), aggregate/Vec/array pointees
              bind the home directly.  The alias is
              non-owning: the pointee's owner keeps it. *)
           let reg = operand_text opnd in
           Hashtbl.replace ctx.ref_params name ();
           (match elem with
            | Prim _ | Raw_ptr | Slice_ty _ | Box_ty _
            | Refcell_ty _ ->
                Hashtbl.replace ctx.ref_slots reg elem
            | _ -> ());
           ((name, (reg, elem, true)) :: env, false)
       | Map_ty _ | Set_ty _ ->
           (match value.edesc with
            | Assoc_call _ | Call _ | Method_call _ | If_expr _
            | Match_expr _ ->
                (* Fresh home from HashMap::new() / call / branch
                   expression: bind it directly. *)
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh home with the source
                   collection deep-copied in. *)
                let home = vec_home_alloc ctx in
                coll_copy_into ctx s.sspan home (operand_text opnd) ty;
                ((name, (home, ty, true)) :: env, false))
       | Raw_ptr ->
           (* Raw ptr binding: the env reg is the ptr operand
              text itself (a const, a ptr_add result, a field
              load); views are non-owning, but a binding fed
              a fresh [RAW_ALLOC] block owns it (unit 21
              S3b L2b) and releases it when it dies. *)
           if raw_ptr_alloc_derived ctx value opnd then
             Hashtbl.replace ctx.raw_ptr_owned name ();
           ((name, (operand_text opnd, ty, false)) :: env, false)
       | Prim t ->
           ctx.reg_counter <- ctx.reg_counter + 1;
           let reg = Printf.sprintf "%s_%d" name ctx.reg_counter in
           let v = copy_operand ctx s.sspan opnd t in
           (match v with
            | Imm txt ->
                emit ctx (Printf.sprintf "%s = %s as %s" reg txt (prim_name t))
            | Reg r ->
                if r <> reg then emit ctx (Printf.sprintf "%s = %s" reg r));
           (* Modelled JSON handle provenance follows the
              copy (unit 21 S3b L3b1). *)
           (match opnd with
            | Reg r when Hashtbl.mem ctx.handle_regs r ->
                Hashtbl.replace ctx.handle_regs reg ()
            | _ -> ());
           (* Unit 21 S3b L4: an unannotated, unsuffixed
              integer-literal binding took the i32 default;
              mark its slot so a wider [&] parameter can
              widen it at the call site. *)
           (match (ann, value.edesc) with
            | None, Int_lit (_, None)
            | None, Unary (Neg, { edesc = Int_lit (_, None); _ }) ->
                Hashtbl.replace ctx.lit_slots reg ()
            | _ -> ());
           ((name, (reg, ty, false)) :: env, false))
  | Place_assign (place, compound, value) ->
      (* unit 21 S4b-2: storing a view into a field or
         element escapes it; rebinding a view binding to a
         view of a different origin merges two origins,
         which v1 forbids (referee BorrowEscape /
         BorrowOriginMerge).  A plain rebind of a view
         binding to a view of the same origin stays legal;
         binding a fresh name to a view makes it a view. *)
      (match compound with
       | None -> (
           (match value.edesc with
            | Ident n -> check_view_read ctx value.espan n
            | _ -> ());
           match view_origin_of_expr ctx value with
           | None -> ()
           | Some vorigin -> (
               match place.edesc with
               | Ident name -> (
                   match List.assoc_opt name ctx.view_origins with
                   | Some existing when existing <> vorigin ->
                       err s.sspan
                         (Printf.sprintf
                            "borrow view origins merge in sla \
                             unit 21 (error.BorrowOriginMerge: \
                             '%s' already holds a view of '%s' \
                             and may not be rebound to a view \
                             of '%s' — views of different \
                             origins may not merge)"
                            name existing vorigin)
                   | Some _ -> ()
                   | None ->
                       ctx.view_origins <-
                         (name, vorigin) :: ctx.view_origins)
               | _ ->
                   err s.sspan
                     "borrow view escapes in sla unit 21 \
                      (error.BorrowEscape: a borrow view may \
                      not be stored into a field or element — \
                      v1 borrows are non-escaping)"))
       | Some _ -> ());
      (* unit 21 S3a (muse 65086): a write to a place that
         overlaps a live local borrow rejects, unless the
         write goes through that borrow itself.  Reassigning
         a borrow binding from a fresh [&place] ends the old
         borrow and registers the new one. *)
      (match (place.edesc, value.edesc) with
       | Ident name, Ref inner
         when borrow_group_of ctx name <> None && compound = None ->
           ctx.active_borrows <-
             List.filter (fun (v, _, _) -> v <> name) ctx.active_borrows;
           (match place_of_expr inner with
            | Some p ->
                let parent_group = borrow_group_of ctx (place_root p) in
                let origin = resolve_borrow_place ctx p in
                check_new_local_borrow ctx s.sspan name origin parent_group;
                ctx.borrow_group_counter <- ctx.borrow_group_counter + 1;
                ctx.active_borrows <-
                  (name, origin, ctx.borrow_group_counter)
                  :: ctx.active_borrows
            | None -> ())
       | _ -> (
           match place_of_expr place with
           | Some p ->
               let through = borrow_group_of ctx (place_root p) in
               check_write_against_borrows ctx s.sspan
                 (resolve_borrow_place ctx p) through
           | None -> ()));
      (match place.edesc with
       | Ident name ->
           (match List.assoc_opt name env with
            | None ->
                if Hashtbl.mem ctx.const_values name then
                  err s.sspan
                    (Printf.sprintf
                       "cannot assign to const '%s' (top-level \
                        consts are immutable)"
                       name)
            | Some _ -> ());
           let (old_reg, ty, pinned) = lookup_env s.sspan env name in
           (match ty with
            | Closure_ty _ ->
                err s.sspan
                  (Printf.sprintf
                     "cannot assign to closure binding '%s' \
                      in sla unit 12 (bind a new closure \
                      with let instead)"
                     name)
            | _ -> ());
           let assign_result =
           (match Hashtbl.find_opt ctx.ref_slots old_reg with
            | Some _slot_ty ->
                (* Assignment to a [&] parameter writes through
                   the caller's slot (unit 21 slice S2), so the
                   caller observes the new value. *)
                (match compound with
                 | Some op ->
                     (match ty with
                      | Prim t when is_integer_ty t || is_float_ty t ->
                          let bin =
                            { edesc =
                                Binary
                                  (op,
                                   { edesc = Ident name; espan = s.sspan },
                                   value);
                              espan = s.sspan }
                          in
                          let (opnd, vty) =
                            lower_expr ctx env ~expected:(Some ty) bin
                          in
                          let opnd = coerce ctx s.sspan opnd vty ty in
                          let v = wrap ctx s.sspan opnd t in
                          emit ctx
                            (Printf.sprintf "store %s+0, %s as %s" old_reg
                               (operand_text v) (prim_name t));
                          (env, false)
                      | _ ->
                          err s.sspan
                            (Printf.sprintf
                               "compound assignment to '%s' of type \
                                %s is not in the sla unit 21 subset"
                               name (ty_name ty)))
                 | None ->
                     (match ty with
                      | Prim Sa_types.Ptr ->
                          let (text, len_text) =
                            string_operand ctx env value
                          in
                          let text =
                            slice_heap_copy ctx s.sspan text len_text
                              (Prim Sa_types.U8)
                          in
                          emit ctx
                            (Printf.sprintf "store %s+0, %s as ptr"
                               old_reg text);
                          emit ctx
                            (Printf.sprintf "store %s+8, %s as u64"
                               old_reg len_text);
                          (env, false)
                      | Slice_ty elem ->
                          let (ptr, len, eelem) =
                            slice_pair ctx env value
                          in
                          if eelem <> elem then
                            err s.sspan
                              (Printf.sprintf
                                 "assignment to '%s' has type %s, \
                                  expected %s"
                                 name (ty_name (Slice_ty eelem))
                                 (ty_name ty));
                          let ptr =
                            slice_heap_copy ctx s.sspan ptr len elem
                          in
                          emit ctx
                            (Printf.sprintf "store %s+0, %s as ptr"
                               old_reg ptr);
                          emit ctx
                            (Printf.sprintf "store %s+8, %s as u64"
                               old_reg len);
                          (env, false)
                      | Raw_ptr ->
                          let opnd = lower_raw_ptr_arg ctx env value in
                          emit ctx
                            (Printf.sprintf "store %s+0, %s as ptr"
                               old_reg (operand_text opnd));
                          (env, false)
                      | Box_ty _ | Refcell_ty _ ->
                          let (opnd, vty) =
                            lower_expr ctx env ~expected:(Some ty) value
                          in
                          if vty <> ty then
                            err s.sspan
                              (Printf.sprintf
                                 "assignment to '%s' has type %s, \
                                  expected %s"
                                 name (ty_name vty) (ty_name ty));
                          emit ctx
                            (Printf.sprintf "store %s+0, %s as ptr"
                               old_reg (operand_text opnd));
                          (env, false)
                      | Prim t ->
                          let (opnd, vty) =
                            lower_expr ctx env ~expected:(Some ty) value
                          in
                          let opnd = coerce ctx s.sspan opnd vty ty in
                          let v = wrap ctx s.sspan opnd t in
                          emit ctx
                            (Printf.sprintf "store %s+0, %s as %s"
                               old_reg (operand_text v) (prim_name t));
                          (env, false)
                      | _ ->
                          err s.sspan
                            (Printf.sprintf
                               "assignment to & parameter '%s' of \
                                type %s is not in the sla unit 21 \
                                subset"
                               name (ty_name ty))))
            | None ->
           (match compound with
            | Some op ->
                (match ty with
                 | Prim t when is_integer_ty t || is_float_ty t ->
                     let bin =
                       { edesc =
                           Binary
                             (op,
                              { edesc = Ident name; espan = s.sspan },
                              value);
                         espan = s.sspan }
                     in
                     let (opnd, vty) =
                       lower_expr ctx env ~expected:(Some ty) bin
                     in
                     let opnd = coerce ctx s.sspan opnd vty ty in
                     if pinned then begin
                       let v = copy_operand ctx s.sspan opnd t in
                       (match v with
                        | Imm txt ->
                            emit ctx
                              (Printf.sprintf "%s = %s as %s" old_reg txt
                                 (prim_name t))
                        | Reg r ->
                            if r <> old_reg then
                              emit ctx (Printf.sprintf "%s = %s" old_reg r));
                       (env, false)
                     end else begin
                       ctx.reg_counter <- ctx.reg_counter + 1;
                       let reg =
                         Printf.sprintf "%s_%d" name ctx.reg_counter
                       in
                       let v = copy_operand ctx s.sspan opnd t in
                       (match v with
                        | Imm txt ->
                            emit ctx
                              (Printf.sprintf "%s = %s as %s" reg txt
                                 (prim_name t))
                        | Reg r ->
                            if r <> reg then
                              emit ctx (Printf.sprintf "%s = %s" reg r));
                       ((name, (reg, ty, false)) :: env, false)
                     end
                 | _ ->
                     err s.sspan
                       (Printf.sprintf
                          "compound assignment to '%s' of type %s is \
                           not in the sla unit 9 subset (compound \
                           assignment needs an integer or float \
                           variable, field, or array element)"
                          name (ty_name ty)))
            | None ->
                (match ty with
                 | Array_ty (elem, n) ->
                     (* Whole-array assignment copies into the
                        existing home. *)
                     (match value.edesc with
                      | Array_lit elems ->
                          let elem' =
                            array_lit_elem ctx env ~expected:(Some ty)
                              value elems
                          in
                          ignore elem';
                          List.iteri
                            (fun i el ->
                               match elem with
                               | Prim p ->
                                   let (opnd, ety) =
                                     lower_expr ctx env
                                       ~expected:(Some (Prim p)) el
                                   in
                                   let opnd =
                                     coerce ctx el.espan opnd ety (Prim p)
                                   in
                                   store_elem ctx el.espan old_reg elem i
                                     opnd
                               | Struct_ty _ | Enum_ty _ ->
                                   let (src, sty) =
                                     aggregate_home ctx env el
                                   in
                                   if sty <> elem then
                                     err el.espan
                                       (Printf.sprintf
                                          "array element has type %s, \
                                           expected %s" (ty_name sty)
                                          (ty_name elem));
                                   let off =
                                     i * array_elem_stride ctx el.espan
                                           elem
                                   in
                                   let d = addr_of ctx old_reg off in
                                   copy_aggregate ctx el.espan d src elem;
                                   if off <> 0 then
                                     emit ctx (Printf.sprintf "!%s" d);
                                   consume_place_expr ctx env el
                                     "by the array assignment element fill"
                                     ~record_loop_ident:true
                               | _ -> check_array_elem_ty el.espan elem)
                            elems;
                          (env, false)
                      | Array_repeat (v, m) ->
                          if m <> n then
                            err s.sspan
                              (Printf.sprintf
                                 "repeat array has %d element(s) but \
                                  '%s' has type %s"
                                 m name (ty_name ty));
                          (match elem with
                           | Prim p ->
                               let (opnd, ety) =
                                 lower_expr ctx env
                                   ~expected:(Some (Prim p)) v
                               in
                               let opnd =
                                 coerce ctx v.espan opnd ety (Prim p)
                               in
                               for i = 0 to n - 1 do
                                 store_elem ctx v.espan old_reg elem i
                                   opnd
                               done
                           | Struct_ty _ | Enum_ty _ ->
                               let (src, sty) = aggregate_home ctx env v in
                               if sty <> elem then
                                 err v.espan
                                   (Printf.sprintf
                                      "array element has type %s, \
                                       expected %s" (ty_name sty)
                                      (ty_name elem));
                               let stride =
                                 array_elem_stride ctx v.espan elem
                               in
                               for i = 0 to n - 1 do
                                 let off = i * stride in
                                 let d = addr_of ctx old_reg off in
                                 copy_aggregate ctx v.espan d src elem;
                                 if off <> 0 then
                                   emit ctx (Printf.sprintf "!%s" d)
                               done;
                               consume_place_expr ctx env v
                                 "by the array assignment repeat fill"
                                 ~record_loop_ident:true
                           | _ -> check_array_elem_ty v.espan elem);
                          (env, false)
                      | _ ->
                          let (src, selem, sn) =
                            lower_array_value ctx env value
                          in
                          if Array_ty (selem, sn) <> Array_ty (elem, n) then
                            err s.sspan
                              (Printf.sprintf
                                 "assignment to '%s' has type %s, \
                                  expected %s"
                                 name
                                 (ty_name (Array_ty (selem, sn)))
                                 (ty_name ty));
                          array_copy ctx s.sspan old_reg src elem n;
                          (env, false))
                 | Struct_ty _ | Enum_ty _ ->
                     (* Whole-aggregate assignment copies into
                        the existing home. *)
                     let (src, sty, fresh) = aggregate_home_mv ctx env value in
                     if sty <> ty then
                       err s.sspan
                         (Printf.sprintf
                            "assignment to '%s' has type %s, \
                             expected %s"
                            name (ty_name sty) (ty_name ty));
                     if src <> old_reg then
                       release_overwritten ctx name old_reg ty;
                     copy_or_move_aggregate ctx s.sspan "assign" old_reg src ty fresh;
                     (env, false)
                 | Vec_ty elem ->
                     (* Whole-Vec assignment deep-copies into
                        the existing home; [a = Vec::new()] is
                        the referee's clear-by-rebind shape. *)
                     (match value.edesc with
                      | Assoc_call ("Vec", "new", []) ->
                          (* unit 21 S4b-3: the clear-by-rebind
                             releases the old buffer (deep)
                             before the fresh empty home is
                             stored. *)
                          release_overwritten ctx name old_reg ty;
                          let buf = fresh_reg ctx in
                          emit ctx (Printf.sprintf "%s = alloc 8" buf);
                          emit ctx
                            (Printf.sprintf "store %s+0, %s as ptr"
                               old_reg buf);
                          emit ctx
                            (Printf.sprintf "store %s+8, 0 as u64"
                               old_reg);
                          emit ctx
                            (Printf.sprintf "store %s+16, 0 as u64"
                               old_reg);
                          let idx = vec_root_add ctx old_reg buf in
                          vec_store_root_idx ctx old_reg idx;
                          (env, false)
                      | _ ->
                          let (src, selem) =
                            lower_vec_value ctx env value
                          in
                          if Vec_ty selem <> ty then
                            err s.sspan
                              (Printf.sprintf
                                 "assignment to '%s' has type %s, \
                                  expected %s"
                                 name
                                 (ty_name (Vec_ty selem))
                                 (ty_name ty));
                          (* unit 21 S4b-3: release the old
                             buffer (deep) before the copy
                             overwrites the home; a self-copy
                             is the identity and skips both. *)
                          if src <> old_reg then begin
                            release_overwritten ctx name old_reg ty;
                            vec_copy_into ctx s.sspan old_reg src elem
                          end;
                          (env, false))
                 | Map_ty (kind, keyref) | Set_ty (kind, keyref) ->
                     (* Whole-collection assignment deep-copies
                        into the existing home; [m =
                        HashMap::new()] is the clear-by-rebind
                        shape. *)
                     let is_map =
                       match ty with Map_ty _ -> true | _ -> false
                     in
                     (match value.edesc with
                      | Assoc_call (tname, "new", [])
                        when tname = coll_kind_name is_map kind ->
                          let buf = fresh_reg ctx in
                          emit ctx (Printf.sprintf "%s = alloc 8" buf);
                          emit ctx
                            (Printf.sprintf "store %s+0, %s as ptr"
                               old_reg buf);
                          emit ctx
                            (Printf.sprintf "store %s+8, 0 as u64"
                               old_reg);
                          emit ctx
                            (Printf.sprintf "store %s+16, 0 as u64"
                               old_reg);
                          (env, false)
                      | _ ->
                          let (src, sty) =
                            lower_coll_value ctx env value
                          in
                          (match sty with
                           | Map_ty (sk, skey) | Set_ty (sk, skey) ->
                               if sk <> kind
                                  || (match sty with
                                      | Map_ty _ -> not is_map
                                      | _ -> is_map)
                               then
                                 err s.sspan
                                   (Printf.sprintf
                                      "assignment to '%s' has \
                                       type %s, expected %s"
                                      name (ty_name sty) (ty_name ty));
                               (match (!keyref, !skey) with
                                | Some a, Some b when a <> b ->
                                    err s.sspan
                                      (Printf.sprintf
                                         "assignment to '%s' has \
                                          type %s, expected %s"
                                         name (ty_name sty)
                                         (ty_name ty))
                                | None, Some b -> keyref := Some b
                                | _ -> ())
                           | _ ->
                               err s.sspan
                                 (Printf.sprintf
                                    "assignment to '%s' has type \
                                     %s, expected %s"
                                    name (ty_name sty) (ty_name ty)));
                          coll_copy_into ctx s.sspan old_reg src ty;
                          (env, false))
                 | Prim Sa_types.Ptr ->
                     if ctx.loops <> [] then
                       err s.sspan
                         "assignment to a string variable inside a \
                          loop is not in the sla unit 7 subset";
                     let (text, _len) = string_operand ctx env value in
                     ((name, (text, ty, false)) :: env, false)
                 | Box_ty elem ->
                     (* Whole-Box assignment rebinds the alloc
                        base (the old block is abandoned, like a
                        Vec rebind abandons its buffer); a pinned
                        binding writes the new base through its
                        slot.  The assignment reinitialises the
                        binding below, so a moved Box can be
                        rebound. *)
                     box_check_elem s.sspan elem;
                     let (opnd, vty) =
                       lower_expr ctx env ~expected:(Some ty) value
                     in
                     if vty <> ty then
                       err s.sspan
                         (Printf.sprintf
                            "assignment to '%s' has type %s, \
                             expected %s"
                            name (ty_name vty) (ty_name ty));
                     let text =
                       match value.edesc with
                       | Ident _ | Field _ ->
                           (* Clone on assignment, like a Vec
                              deep-copy assignment: the source
                              place stays live. *)
                           let (base, mat) = ptr_reg_of ctx opnd in
                           let nb = fresh_reg ctx in
                           emit ctx (Printf.sprintf "%s = alloc 8" nb);
                           let w = fresh_reg ctx in
                           emit ctx
                             (Printf.sprintf
                                "%s = load %s+0 as u64" w base);
                           emit ctx
                             (Printf.sprintf
                                "store %s+0, %s as u64" nb w);
                           if mat then emit ctx (Printf.sprintf "!%s" base);
                           nb
                       | _ -> operand_text opnd
                     in
                     if text <> old_reg then
                       release_overwritten ctx name old_reg ty;
                     if pinned then begin
                       if text <> old_reg then
                         emit ctx
                           (Printf.sprintf "%s = %s" old_reg text);
                       (env, false)
                     end else
                       ((name, (text, ty, false)) :: env, false)
                 | Refcell_ty elem ->
                     (* Whole-RefCell assignment rebinds the
                        alloc base, like Box; an Ident/Field
                        source clones the payload block. *)
                     let (opnd, vty) =
                       lower_expr ctx env ~expected:(Some ty) value
                     in
                     if vty <> ty then
                       err s.sspan
                         (Printf.sprintf
                            "assignment to '%s' has type %s, \
                             expected %s"
                            name (ty_name vty) (ty_name ty));
                     let text =
                       match value.edesc with
                       | Ident _ | Field _ ->
                           refcell_clone ctx s.sspan opnd elem
                       | _ -> operand_text opnd
                     in
                     if text <> old_reg then
                       release_overwritten ctx name old_reg ty;
                     if pinned then begin
                       if text <> old_reg then
                         emit ctx
                           (Printf.sprintf "%s = %s" old_reg text);
                       (env, false)
                     end else
                       ((name, (text, ty, false)) :: env, false)
                 | Raw_ptr ->
                     let opnd =
                       match static_ty ctx env value with
                       | Some (Prim Sa_types.Ptr) ->
                           let (text, len_text) =
                             string_operand ctx env value
                           in
                           Hashtbl.replace ctx.str_lens text len_text;
                           if String.length text > 0 && text.[0] = '&'
                           then Imm text
                           else Reg text
                       | _ -> lower_raw_ptr_arg ctx env value
                     in
                     (* unit 21 S3b L2b: overwriting a binding
                        that owns a [RAW_ALLOC] block releases
                        the old block first, unless the new
                        value is derived from the binding
                        itself (a self ptr_add keeps the block
                        live under the new register).  A fresh
                        alloc value makes the binding the
                        owner; any other value ends ownership. *)
                     let text = operand_text opnd in
                     let self_derived =
                       expr_root_name value = [ name ]
                     in
                     if (not self_derived)
                        && Hashtbl.mem ctx.raw_ptr_owned name
                        && text <> old_reg
                     then emit ctx (Printf.sprintf "!%s" old_reg);
                     if raw_ptr_alloc_derived ctx value opnd then
                       Hashtbl.replace ctx.raw_ptr_owned name ()
                     else if not self_derived then
                       Hashtbl.remove ctx.raw_ptr_owned name;
                     if pinned then begin
                       if text <> old_reg then
                         emit ctx
                           (Printf.sprintf "%s = %s" old_reg text);
                       (env, false)
                     end else
                       ((name, (text, ty, false)) :: env, false)
                 | Prim t ->
                     let (opnd, vty) =
                       lower_expr ctx env ~expected:(Some ty) value
                     in
                     let opnd = coerce ctx s.sspan opnd vty ty in
                     if pinned then begin
                       let v = copy_operand ctx s.sspan opnd t in
                       (match v with
                        | Imm txt ->
                            emit ctx
                              (Printf.sprintf "%s = %s as %s" old_reg txt
                                 (prim_name t))
                        | Reg r ->
                            if r <> old_reg then
                              emit ctx (Printf.sprintf "%s = %s" old_reg r));
                       (env, false)
                     end else begin
                       ctx.reg_counter <- ctx.reg_counter + 1;
                       let reg =
                         Printf.sprintf "%s_%d" name ctx.reg_counter
                       in
                       let v = copy_operand ctx s.sspan opnd t in
                       (match v with
                        | Imm txt ->
                            emit ctx
                              (Printf.sprintf "%s = %s as %s" reg txt
                                 (prim_name t))
                        | Reg r ->
                            if r <> reg then
                              emit ctx (Printf.sprintf "%s = %s" reg r));
                       ((name, (reg, ty, false)) :: env, false)
                     end
                 | Iter_ty elem ->
                     (* Whole-iterator assignment copies the
                        descriptor into the existing home; the
                        descriptor is non-owning, so nothing is
                        released. *)
                     let (src, selem) =
                       lower_iter_value ctx env value
                     in
                     if selem <> elem then
                       err s.sspan
                         (Printf.sprintf
                            "assignment to '%s' has type %s, \
                             expected %s"
                            name (ty_name (Iter_ty selem))
                            (ty_name ty));
                     iter_desc_copy_into ctx old_reg src;
                     (env, false)
                 | Slice_ty elem ->
                     (* Whole-slice assignment rebinds the view
                        pair, like a string assignment; the
                        same loop restriction applies (the env
                        pair text cannot change across a back
                        edge). *)
                     if ctx.loops <> [] then
                       err s.sspan
                         "assignment to a slice variable inside a \
                          loop is not in the sla unit 21 subset";
                     let (ptr, _len, eelem) = slice_pair ctx env value in
                     if eelem <> elem then
                       err s.sspan
                         (Printf.sprintf
                            "assignment to '%s' has type %s, \
                             expected %s"
                            name (ty_name (Slice_ty eelem)) (ty_name ty));
                     ((name, (ptr, ty, false)) :: env, false)
                 | Ref_ty _ ->
                     err s.sspan
                       (Printf.sprintf
                          "cannot assign to reference binding \
                           '%s' in sla unit 21 (references cannot \
                           be stored)"
                          name)
                 | Closure_ty _ ->
                     err s.sspan
                       (Printf.sprintf
                          "cannot assign to closure binding \
                           '%s' in sla unit 12"
                          name)
                 | Ty_var _ | Generic_ty _ -> err s.sspan "internal: generic type was not monomorphized")))
           in
           (* unit 19: the right-hand side consumes an owned
              place; the assignment then reinitialises the
              binding (clearing any loop consumption of it). *)
           (match compound with
            | None ->
                consume_place_expr ctx env value "by the assignment"
                  ~record_loop_ident:true;
                (* unit 21 S4b-2: an assignment from a
                   handle-newtype binding moves the handle
                   like a let does (referee assignment move),
                   killing its live views *)
                (match value.edesc with
                 | Ident src
                   when src <> name
                        && is_handle_newtype_ty ctx s.sspan ty ->
                     mark_place_moved ctx env s.sspan src
                       (Printf.sprintf "by the assignment to '%s'"
                          name);
                     invalidate_view_origin ctx src
                 | _ -> ());
                clear_place ctx name
            | Some _ -> ());
           assign_result
       | Field _ | Index _ | Deref _ ->
           let rec rooted (p : expr) =
             match p.edesc with
             | Ident _ -> true
             | Field (b, _) -> rooted b
             | Index (t, _) -> rooted t
             | Deref _ -> true
             | _ -> false
           in
           if not (rooted place) then
             err s.sspan
               "assignment target must be rooted at a variable \
                (fields of temporaries such as call results \
                cannot be assigned) in sla unit 7";
           let (addr, fty, miss) = resolve_place ctx env place in
           (match compound with
            | None ->
                (match (place_of_expr place, expr_root_name place) with
                 | Some target, [ root ]
                   when place_of_expr value <> Some target
                        && not (Hashtbl.mem ctx.place_moved target)
                        && not (Hashtbl.mem ctx.fn_params root)
                        && not (Hashtbl.mem ctx.ref_params root) ->
                     release_at ctx addr fty
                 | _ -> ());
                store_value_at ctx env s.sspan addr 0 fty value
            | Some op ->
                (match fty with
                 | Prim t when is_integer_ty t || is_float_ty t ->
                     let old_v = fresh_reg ctx in
                     emit ctx
                       (Printf.sprintf "%s = load %s+0 as %s" old_v addr
                          (prim_name t));
                     let bin =
                       { edesc =
                           Binary
                             (op,
                              { edesc = Ident "__sla_place_old";
                                espan = s.sspan },
                              value);
                         espan = s.sspan }
                     in
                     let env' =
                       ("__sla_place_old", (old_v, Prim t, true)) :: env
                     in
                     let (opnd, vty) =
                       lower_expr ctx env' ~expected:(Some (Prim t)) bin
                     in
                     let opnd = coerce ctx s.sspan opnd vty (Prim t) in
                     let v = wrap ctx s.sspan opnd t in
                     emit ctx
                       (Printf.sprintf "store %s+0, %s as %s" addr
                          (operand_text v) (prim_name t))
                 | _ ->
                     err s.sspan
                       (Printf.sprintf
                          "compound assignment to a place of type \
                           %s is not in the sla unit 9 subset \
                           (compound assignment needs an integer \
                           or float field or array element)"
                          (ty_name fty))));
           (match (compound, place_of_expr place) with
            | None, Some target -> clear_place ctx target
            | _ -> ());
           (match miss with
            | Some l_miss ->
                let l_end = fresh_label ctx "PLACEW_END" in
                emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
                emit_label ctx l_miss;
                (* Out-of-bounds write panics with code 87, the
                   referee index-assign path's code. *)
                emit_terminator ctx "panic(87)";
                emit_label ctx l_end
            | None -> ());
           (env, false)
       | _ ->
           err s.sspan
             "assignment target must be a variable, a field path, \
              or an array index in sla unit 7")
  | Return value ->
      ctx.in_return <- true;
      (* unit 21 S4b-2: a returned view leaves only through
         a matching origin annotation; a read of an
         invalidated view rejects first (referee check
         order: the value is checked before the escape) *)
      (match value with
       | Some e ->
           (match e.edesc with
            | Ident n -> check_view_read ctx e.espan n
            | _ -> ());
           check_return_view_escape ctx e
       | None -> ());
      (match (value, ctx.cur_ret) with
       | None, Prim Sa_types.Void ->
           release_for_return ctx env None;
           emit_terminator ctx "return"
       | None, _ -> err s.sspan "return without a value in a non-void function"
       | Some _, Prim Sa_types.Void -> err s.sspan "return with a value in a void function"
       | Some e, (Struct_ty _ | Enum_ty _ as ret) ->
           let out =
             match ctx.cur_out with
             | Some o -> o
             | None ->
                 err s.sspan
                   "internal: aggregate return without an \
                    out-parameter home"
           in
           let local = owned_local_home ctx env e <> None in
           let (src, sty, fresh) = aggregate_home_mv ctx env e in
           if sty <> ret then
             err s.sspan
               (Printf.sprintf
                  "return value has type %s, expected %s"
                  (ty_name sty) (ty_name ret));
           copy_or_move_aggregate ctx s.sspan
             (if local then "ret_local" else "ret") out src ret
             (fresh || local);
           release_for_return ctx env (Some e);
           emit_terminator ctx "return"
       | Some e, Prim Sa_types.Ptr ->
           lower_string_return ctx env e;
           (* Unit 18: returning a String variable moves it. *)
           (match e.edesc with
            | Ident name ->
                let (reg, _, _) = lookup_env e.espan env name in
                mark_string_moved ctx name reg "by the return"
            | _ -> ())
       | Some e, Vec_ty elem ->
           let out =
             match ctx.cur_out with
             | Some o -> o
             | None ->
                 err s.sspan
                   "internal: Vec return without an \
                    out-parameter home"
           in
           let local = owned_local_home ctx env e <> None in
           let (src, selem, fresh) = lower_vec_value_mv ctx env ~expected:elem e in
           if Vec_ty selem <> Vec_ty elem then
             err s.sspan
               (Printf.sprintf
                  "return value has type %s, expected %s"
                  (ty_name (Vec_ty selem)) (ty_name (Vec_ty elem)));
           copy_or_move_vec ctx s.sspan
             (if local then "ret_local_vec" else "ret_vec") out src elem
             (fresh || local);
           release_for_return ctx env (Some e);
           emit_terminator ctx "return"
       | Some e, Raw_ptr ->
           let opnd = raw_ptr_return_operand ctx env e in
           release_for_return ctx env (Some e);
           emit_terminator ctx
             (Printf.sprintf "return %s" (operand_text opnd))
       | Some e, Box_ty elem ->
           (* Box return: the alloc base returns as a ptr
              register; ownership transfers to the caller. *)
           box_check_elem s.sspan elem;
           let (opnd, ty) =
             lower_expr ctx env ~expected:(Some (Box_ty elem)) e
           in
           if ty <> Box_ty elem then
             err s.sspan
               (Printf.sprintf
                  "return value has type %s, expected %s"
                  (ty_name ty) (ty_name (Box_ty elem)));
           release_for_return ctx env (Some e);
           emit_terminator ctx
             (Printf.sprintf "return %s" (operand_text opnd))
       | Some e, Prim ret ->
           let (opnd, ty) = lower_expr ctx env ~expected:(Some (Prim ret)) e in
           let opnd = coerce ctx s.sspan opnd ty (Prim ret) in
           let wrapped = wrap ctx s.sspan opnd ret in
           release_for_return ctx env (Some e);
           emit_terminator ctx (Printf.sprintf "return %s" (operand_text wrapped))
       | Some e, Array_ty (elem, n) ->
           (* Array returns copy out through the caller out-home,
              like aggregate returns (unit 11). *)
           let out =
             match ctx.cur_out with
             | Some o -> o
             | None ->
                 err s.sspan
                   "internal: array return without an \
                    out-parameter home"
           in
           let (src, selem, sn) = lower_array_value ctx env e in
           if Array_ty (selem, sn) <> Array_ty (elem, n) then
             err s.sspan
               (Printf.sprintf
                  "return value has type %s, expected %s"
                  (ty_name (Array_ty (selem, sn)))
                  (ty_name (Array_ty (elem, n))));
           array_copy ctx s.sspan out src elem n;
           release_for_return ctx env (Some e);
           emit_terminator ctx "return"
       | Some _, (Map_ty _ | Set_ty _) ->
           err s.sspan
             "map/set return values are not in the sla unit 10               subset (generic return annotations are outside               the subset)"
       | Some _, Closure_ty _ ->
           err s.sspan
             "closure return values are not in the sla unit \
              12 subset (closures cannot be returned)"
       | Some _, Iter_ty _ ->
           err s.sspan
             "iterator return values are not in the sla unit \
              20 subset (iterators cannot be returned)"
       | Some e, Slice_ty elem -> lower_slice_return ctx env e elem
       | Some _, Ref_ty _ ->
           err s.sspan
             "reference return values are not in the sla unit \
              21 subset (references cannot be returned)"
       | Some e, Refcell_ty elem ->
           (* RefCell return: the cell base returns as a ptr
              register, like Box (unit 21 S3a L5). *)
           let (opnd, ty) =
             lower_expr ctx env ~expected:(Some (Refcell_ty elem)) e
           in
           if ty <> Refcell_ty elem then
             err s.sspan
               (Printf.sprintf
                  "return value has type %s, expected %s"
                  (ty_name ty) (ty_name (Refcell_ty elem)));
           release_for_return ctx env (Some e);
           emit_terminator ctx
             (Printf.sprintf "return %s" (operand_text opnd))
       | Some _, (Ty_var _ | Generic_ty _) -> err s.sspan "internal: generic type was not monomorphized");
      (match value with
       | Some e ->
           consume_place_expr ctx env e "by the return"
             ~record_loop_ident:true
       | None -> ());
      ctx.in_return <- false;
      (env, true)
  | Expr_stmt e ->
      let (_opnd, ty) = lower_expr ctx env ~expected:None e in
      (* A discarded fallible result is a loud error (unit
         21): the error status may not be dropped silently. *)
      check_fallible_not_discarded ctx e.espan ty;
      (* [ctx.diverged] covers a macro expansion whose body
         returns or breaks (unit 21 S3a), which the static
         [stmt_diverges] walk cannot see through the call. *)
      (env, stmt_diverges ctx env s || ctx.diverged)
  | Block_stmt b ->
      (* Same write-through rule as [if] branches: assignments to
         outer bindings inside the block must reach the outer
         slot, since the block environment is discarded. *)
      let env = pin_env env (collect_carried env b) in
      let (env', _diverged) = lower_stmts ctx env b.stmts in
      (match b.tail with
       | Some t ->
           let (_opnd, _ty) = lower_expr ctx env' ~expected:None t in
           ()
       | None -> ());
      (env, block_diverges ctx env b)
  | While (cond, body) ->
      let carried = collect_carried env body in
      let env' = pin_env env carried in
      let l_cond = fresh_label ctx "WHILE_COND" in
      let l_body = fresh_label ctx "WHILE_BODY" in
      let l_end = fresh_label ctx "WHILE_END" in
      emit_label ctx l_cond;
      let (oc, tc) = lower_expr ctx env' ~expected:(Some (Prim Sa_types.I1)) cond in
      (match tc with
       | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
       | _ -> err cond.espan "while condition must be a bool");
      let cc = ensure_reg ctx oc Sa_types.I32 in
      emit_terminator ctx
        (Printf.sprintf "br %s -> %s, %s" (operand_text cc) l_body l_end);
      emit_label ctx l_body;
      ctx.loops <- (l_end, l_cond) :: ctx.loops;
      let place_pre_loop = place_snapshot ctx in
      loop_frame_push ctx env';
      let (env'', _diverged) = lower_stmts ctx env' body.stmts in
      (match body.tail with
       | Some t ->
           let (_opnd, _ty) = lower_expr ctx env'' ~expected:None t in
           ()
       | None -> ());
      (* unit 21 S4b-3: body locals die at the iteration
         edge; release them before the back edge (a diverged
         body already released on its return/break edge). *)
      if not ctx.diverged then release_loop_locals ctx env'';
      loop_frame_pop ctx;
      let place_body = place_snapshot ctx in
      place_merge ctx place_pre_loop [ (place_body, false) ];
      ctx.loops <- List.tl ctx.loops;
      if not ctx.diverged then
        emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
      emit_label ctx l_end;
      (env, false)
  | For (name, lo, hi, body) ->
      let prim_of = function Some (Prim t) -> Some t | _ -> None in
      let ty =
        match (prim_of (static_ty ctx env lo), prim_of (static_ty ctx env hi)) with
        | Some t, _ -> t
        | None, Some t -> t
        | None, None -> Sa_types.I32
      in
      if not (is_integer_ty ty) then
        err s.sspan "for range bounds must be integers";
      let (olo, tlo) = lower_expr ctx env ~expected:(Some (Prim ty)) lo in
      let (ohi, thi) = lower_expr ctx env ~expected:(Some (Prim ty)) hi in
      let olo = coerce ctx lo.espan olo tlo (Prim ty) in
      let ohi = coerce ctx hi.espan ohi thi (Prim ty) in
      ctx.reg_counter <- ctx.reg_counter + 1;
      let slot = Printf.sprintf "%s_slot_%d" name ctx.reg_counter in
      let vlo = copy_operand ctx s.sspan olo ty in
      (match vlo with
       | Imm txt ->
           emit ctx (Printf.sprintf "%s = %s as %s" slot txt (prim_name ty))
       | Reg r -> emit ctx (Printf.sprintf "%s = %s" slot r));
      let hi_reg = ensure_reg ctx ohi ty in
      let carried = collect_carried env body in
      let env' = pin_env env carried in
      let l_cond = fresh_label ctx "FOR_COND" in
      let l_body = fresh_label ctx "FOR_BODY" in
      let l_step = fresh_label ctx "FOR_STEP" in
      let l_end = fresh_label ctx "FOR_END" in
      emit_label ctx l_cond;
      let cmp = fresh_reg ctx in
      let cmp_op = if is_signed_ty ty then "slt" else "ult" in
      emit ctx
        (Printf.sprintf "%s = %s %s, %s" cmp cmp_op slot
           (operand_text hi_reg));
      emit_terminator ctx
        (Printf.sprintf "br %s -> %s, %s" cmp l_body l_end);
      emit_label ctx l_body;
      ctx.reg_counter <- ctx.reg_counter + 1;
      let var_reg = Printf.sprintf "%s_%d" name ctx.reg_counter in
      let vslot = copy_operand ctx s.sspan (Reg slot) ty in
      emit ctx (Printf.sprintf "%s = %s" var_reg (operand_text vslot));
      let body_env = (name, (var_reg, Prim ty, true)) :: env' in
      ctx.loops <- (l_end, l_step) :: ctx.loops;
      let place_pre_loop = place_snapshot ctx in
      loop_frame_push ctx env';
      let (env'', _diverged) = lower_stmts ctx body_env body.stmts in
      (match body.tail with
       | Some t ->
           let (_opnd, _ty) = lower_expr ctx env'' ~expected:None t in
           ()
       | None -> ());
      (* unit 21 S4b-3: release body locals at the iteration
         edge, before the step. *)
      if not ctx.diverged then release_loop_locals ctx env'';
      loop_frame_pop ctx;
      let place_body = place_snapshot ctx in
      place_merge ctx place_pre_loop [ (place_body, false) ];
      ctx.loops <- List.tl ctx.loops;
      let step_reachable = (not ctx.diverged) || body_has_continue body in
      if not ctx.diverged then
        emit_terminator ctx (Printf.sprintf "jmp %s" l_step);
      if step_reachable then begin
        emit_label ctx l_step;
        let nxt = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = add %s, 1" nxt slot);
        let v = copy_operand ctx s.sspan (Reg nxt) ty in
        emit ctx (Printf.sprintf "%s = %s" slot (operand_text v));
        emit_terminator ctx (Printf.sprintf "jmp %s" l_cond)
      end;
      emit_label ctx l_end;
      (env, false)
  | Break ->
      (match ctx.loops with
       | (l_break, _) :: _ ->
           (* unit 21 S4b-3: body locals die on the break
              edge too. *)
           release_loop_locals ctx env;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_break);
           (env, true)
       | [] -> err s.sspan "break outside a loop")
  | Continue ->
      (match ctx.loops with
       | (_, l_cont) :: _ ->
           release_loop_locals ctx env;
           emit_terminator ctx (Printf.sprintf "jmp %s" l_cont);
           (env, true)
       | [] -> err s.sspan "continue outside a loop")

(* Unit 21 d23 (DEF-D23): Vec element inference for
   unannotated [Vec::new()] bindings.

   The referee checker binds [Vec::new()] at [Vec<infer>],
   refines the element type at the first [push] (or an
   expected-type flow), and re-checks the pure place
   expressions recorded before the refinement
   ([refreshInferredPlaceTypes]), so [v[0].len] written
   before [v.push(x)] still compiles.  This lowering is a
   single pass that emits stride-dependent code as it
   walks, so the same outcome is reached by resolving
   every refinement BEFORE the body lowers: this pre-pass
   walks the function body flow-insensitively, records
   each unannotated [let v = Vec::new()] binding, and
   refines its element type from

   - [v.push(arg)]: the argument's static type (a bare
     integer literal concretizes to [i64], the referee's
     first-push rule);
   - an expected-type flow of the binding itself: an
     annotated let alias, a by-value call argument against
     a [Vec<T>] parameter, a struct/enum literal field of
     [Vec<T>] type, a [return] / function tail against a
     [Vec<T>] result, an assignment into a [Vec<T>] place,
     or a [push] into a [Vec<Vec<T>>].

   A borrow flow ([&v] / [^v] against a borrow parameter)
   does NOT refine: the referee rejects a read of a
   binding that is still [Vec<infer>] after such a borrow
   (DEF-VECNEW-EMPTY), and only the binding's own later
   [push] concretizes it (DEF-VECNEW-EMPTY-REOPEN).  A
   binding with no refinement keeps the loud unit 8
   rejection at its [Vec::new()] site.  A push whose
   argument type conflicts with the concretized element
   type is rejected here at the push site (the main pass
   coerces integer arguments silently, so it cannot see
   the conflict); other conflicting flows (call argument,
   return) are still rejected by the main pass at their
   own sites, as for annotated bindings. *)

type vec_infer_rec = { vi_key : string; vi_elem : ty option ref }

let vec_infer_key fname (span : Sla_error.span) =
  Printf.sprintf "%s:%d:%d" fname span.start span.stop

let vec_push_arg_ty ctx tenv (arg : expr) : ty option =
  match static_ty ctx tenv arg with
  | Some t -> Some t
  | None ->
      (match arg.edesc with
       | Int_lit (_, None) -> Some (Prim Sa_types.I64)
       | Unary (Neg, { edesc = Int_lit (_, None); _ }) ->
           Some (Prim Sa_types.I64)
       | _ -> None)

(* Static type for the scan's type environment: like
   [vec_push_arg_ty], a bare integer literal binding
   anchors as [i64] so later push arguments mentioning
   the binding resolve. *)
let vec_scan_value_ty ctx tenv (e : expr) : ty option =
  vec_push_arg_ty ctx tenv e

(* A bare (unsuffixed) integer literal argument adapts to
   the element type at lowering; only a typed argument
   (suffixed literal, variable, computed value) can
   conflict with a refined element type. *)
let vec_arg_is_bare_int_lit (arg : expr) =
  match arg.edesc with
  | Int_lit (_, None) -> true
  | Unary (Neg, { edesc = Int_lit (_, None); _ }) -> true
  | _ -> false

let rec vec_ty_has_var = function
  | Ty_var _ | Generic_ty _ -> true
  | Vec_ty t | Slice_ty t | Iter_ty t | Box_ty t | Refcell_ty t
  | Ref_ty t | Array_ty (t, _) -> vec_ty_has_var t
  | Closure_ty (ps, r) ->
      List.exists vec_ty_has_var ps || vec_ty_has_var r
  | _ -> false

let vec_infer_scan ctx fname ret_ty (params : param list) (body : block) =
  let recs_by_key : (string, vec_infer_rec) Hashtbl.t =
    Hashtbl.create 8
  in
  let refined_count () =
    Hashtbl.fold
      (fun _ r acc -> if !(r.vi_elem) <> None then acc + 1 else acc)
      recs_by_key 0
  in
  let run_pass () =
    let tenv : env ref =
      ref
        (List.map
           (fun (p0 : param) ->
              let p = norm_param p0 in
              (p.pname, ("", p.pty, false)))
           params)
    in
    let records : (string * vec_infer_rec) list ref = ref [] in
    let tenv_add name ty =
      tenv := (name, ("", ty, false)) :: List.remove_assoc name !tenv
    in
    let refine r elem =
      match !(r.vi_elem) with
      | Some _ -> ()
      | None ->
          r.vi_elem := Some elem;
          List.iter
            (fun (name, r') ->
               if r' == r then tenv_add name (Vec_ty elem))
            !records
    in
    let record_of name = List.assoc_opt name !records in
    let rec_for_span (span : Sla_error.span) =
      let key = vec_infer_key fname span in
      match Hashtbl.find_opt recs_by_key key with
      | Some r -> r
      | None ->
          let r = { vi_key = key; vi_elem = ref None } in
          Hashtbl.add recs_by_key key r;
          r
    in
    (* Refine the binding(s) whose value flows into a
       [Vec<T>] expected slot: a plain identifier, a bare
       [Vec::new()] in that slot (an if/match branch tail
       whose sibling tail fixed the element type), the
       tails of an if/match producing the value, or a
       [.clone()] of one. *)
    let rec refine_from_expected expected (e : expr) =
      match expected with
      | Vec_ty elem ->
          (match e.edesc with
           | Ident name ->
               (match record_of name with
                | Some r -> refine r elem
                | None -> ())
           | Assoc_call ("Vec", "new", []) ->
               refine (rec_for_span e.espan) elem
           | Method_call (recv, "clone", []) ->
               refine_from_expected expected recv
           | If_expr (_, then_b, else_b) ->
               (match then_b.tail with
                | Some t -> refine_from_expected expected t
                | None -> ());
               (match else_b with
                | Some b ->
                    (match b.tail with
                     | Some t -> refine_from_expected expected t
                     | None -> ())
                | None -> ())
           | Match_expr (_, arms) ->
               List.iter
                 (fun (arm : match_arm) ->
                    match arm.body.tail with
                    | Some t -> refine_from_expected expected t
                    | None -> ())
                 arms
           | _ -> ())
      | _ -> ()
    in
    (* Branch-tail unification for match/switch: the first
       [Vec<T>] tail type refines every other tail. *)
    let cross_refine_tails (tails : (expr option * ty option) list) =
      match
        List.find_map
          (fun (_, t) ->
             match t with Some (Vec_ty _ as v) -> Some v | _ -> None)
          tails
      with
      | Some v ->
          List.iter
            (fun (tail, _) ->
               match tail with
               | Some t -> refine_from_expected v t
               | None -> ())
            tails
      | None -> ()
    in
    let rec walk_expr (e : expr) =
      match e.edesc with
      | Method_call (recv, "push", [ arg ]) ->
          (match recv.edesc with
           | Ident name ->
               (match record_of name with
                | Some r ->
                    (match vec_push_arg_ty ctx !tenv arg with
                     | Some t ->
                         (* The first refinement concretizes
                            the element type; a later push of
                            a differently-typed value is the
                            referee's [TypeMismatch] at the
                            push site (DEF-VECNEW).  The main
                            pass would silently coerce an
                            integer argument, so the conflict
                            is rejected here; a bare integer
                            literal adapts and never conflicts. *)
                         (match !(r.vi_elem) with
                          | Some elem
                            when elem <> t
                                 && not (vec_ty_has_var elem)
                                 && not (vec_ty_has_var t)
                                 && not (vec_arg_is_bare_int_lit arg) ->
                              err arg.espan
                                (Printf.sprintf
                                   "type mismatch: %s where %s \
                                    was expected"
                                   (ty_name t) (ty_name elem))
                          | _ -> refine r t)
                     | None -> ())
                | None ->
                    (* [outer.push(inner)]: an infer binding
                       pushed into a known [Vec<Vec<T>>]
                       refines from the outer element. *)
                    (match static_ty ctx !tenv recv with
                     | Some (Vec_ty elem) ->
                         refine_from_expected elem arg
                     | _ -> ()))
           | _ -> walk_expr recv);
          walk_expr arg
      | Method_call (recv, mname, args) ->
          walk_expr recv;
          (* A by-value [Vec<T>] method parameter refines an
             infer argument binding, like a plain call. *)
          (match static_ty ctx !tenv recv with
           | Some (Struct_ty tname) | Some (Enum_ty tname)
           | Some (Ref_ty (Struct_ty tname))
           | Some (Ref_ty (Enum_ty tname)) ->
               (match Hashtbl.find_opt ctx.methods (tname, mname) with
                | Some (f, has_self) ->
                    let off = if has_self then 1 else 0 in
                    List.iteri
                      (fun i arg ->
                         match List.nth_opt f.params (i + off) with
                         | Some p0 ->
                             let p = norm_param p0 in
                             if not (p.pborrow || p.pref) then
                               refine_from_expected p.pty arg
                         | None -> ())
                      args
                | None -> ())
           | _ -> ());
          List.iter walk_expr args
      | Call (name, args) ->
          (match Hashtbl.find_opt ctx.sigs name with
           | Some f ->
               List.iteri
                 (fun i arg ->
                    match List.nth_opt f.params i with
                    | Some p0 ->
                        let p = norm_param p0 in
                        if not (p.pborrow || p.pref) then
                          refine_from_expected p.pty arg
                    | None -> ())
                 args
           | None -> ());
          List.iter walk_expr args
      | Struct_lit (name, fields, base) ->
          (match Hashtbl.find_opt ctx.structs name with
           | Some sl ->
               List.iter
                 (fun (fname', fexpr) ->
                    match
                      List.find_opt
                        (fun (n, _, _) -> n = fname')
                        sl.sl_fields
                    with
                    | Some (_, fty, _) ->
                        refine_from_expected fty fexpr
                    | None -> ())
                 fields
           | None -> ());
          List.iter (fun (_, fexpr) -> walk_expr fexpr) fields;
          (match base with Some b -> walk_expr b | None -> ())
      | Enum_lit (name, vname, fields) ->
          (match Hashtbl.find_opt ctx.enums name with
           | Some el ->
               (match
                  List.find_opt
                    (fun (n, _, _, _) -> n = vname)
                    el.el_variants
                with
                | Some (_, _, vfields, _) ->
                    List.iter
                      (fun (fname', fexpr) ->
                         match
                           List.find_opt
                             (fun (n, _, _) -> n = fname')
                             vfields
                         with
                         | Some (_, fty, _) ->
                             refine_from_expected fty fexpr
                         | None -> ())
                      fields
                | None -> ())
           | None -> ());
          List.iter (fun (_, fexpr) -> walk_expr fexpr) fields
      | Closure (cparams, cbody) ->
          let saved = !tenv in
          List.iter
            (fun (cp : closure_param) ->
               match cp.cpty with
               | Some t -> tenv_add cp.cpname t
               | None -> ())
            cparams;
          walk_expr cbody;
          tenv := saved
      | If_expr (cond, then_b, else_b) ->
          walk_expr cond;
          let then_ty = walk_block_ty then_b in
          let else_ty =
            match else_b with
            | Some b -> walk_block_ty b
            | None -> None
          in
          (* Branch tails unify: a [Vec<T>] tail on one side
             refines an infer binding / bare [Vec::new()] on
             the other. *)
          (match (then_ty, else_b) with
           | Some (Vec_ty _ as t), Some b ->
               (match b.tail with
                | Some tail -> refine_from_expected t tail
                | None -> ())
           | _ -> ());
          (match else_ty with
           | Some (Vec_ty _ as t) ->
               (match then_b.tail with
                | Some tail -> refine_from_expected t tail
                | None -> ())
           | _ -> ())
      | Match_expr (scrut, arms) ->
          walk_expr scrut;
          let arm_tys =
            List.map
              (fun (arm : match_arm) ->
                 (match arm.guard with
                  | Some g -> walk_expr g
                  | None -> ());
                 (arm, walk_block_ty arm.body))
              arms
          in
          cross_refine_tails
            (List.map
               (fun ((arm : match_arm), t) -> (arm.body.tail, t))
               arm_tys)
      | Switch_expr (scrut, cases) ->
          walk_expr scrut;
          let case_tys =
            List.map
              (fun (c : switch_case) -> (c, walk_block_ty c.sbody))
              cases
          in
          cross_refine_tails
            (List.map
               (fun ((c : switch_case), t) -> (c.sbody.tail, t))
               case_tys)
      | Binary (_, a, b) -> walk_expr a; walk_expr b
      | Unary (_, e') -> walk_expr e'
      | Index (t, i) -> walk_expr t; walk_expr i
      | Field (b, _) -> walk_expr b
      | Cast (e', _) -> walk_expr e'
      | Ref e' -> walk_expr e'
      | Borrow e' -> walk_expr e'
      | Deref e' -> walk_expr e'
      | Try e' -> walk_expr e'
      | Apply (callee, args) ->
          walk_expr callee;
          List.iter walk_expr args
      | Array_lit elems -> List.iter walk_expr elems
      | Array_repeat (v, _) -> walk_expr v
      | Assoc_call (_, _, args) -> List.iter walk_expr args
      | Generic_call (_, _, args) -> List.iter walk_expr args
      | Generic_struct_lit (_, _, fields, base) ->
          List.iter (fun (_, fexpr) -> walk_expr fexpr) fields;
          (match base with Some b -> walk_expr b | None -> ())
      | Some_ctor e' -> walk_expr e'
      | Ok_ctor e' -> walk_expr e'
      | Err_ctor e' -> walk_expr e'
      | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _
      | Ident _ | None_ctor -> ()
    and walk_block_ty (b : block) : ty option =
      let saved_tenv = !tenv in
      let saved_records = !records in
      List.iter walk_stmt b.stmts;
      let tail_ty =
        match b.tail with
        | Some t ->
            walk_expr t;
            static_ty ctx !tenv t
        | None -> None
      in
      tenv := saved_tenv;
      records := saved_records;
      tail_ty
    and walk_block (b : block) = ignore (walk_block_ty b)
    and walk_stmt (s : stmt) =
      match s.sdesc with
      | Let (name, ann, value) ->
          (match (ann, value.edesc) with
           | None, Assoc_call ("Vec", "new", []) ->
               let r = rec_for_span value.espan in
               records := (name, r) :: !records;
               (match !(r.vi_elem) with
                | Some elem -> tenv_add name (Vec_ty elem)
                | None -> ())
           | _ ->
               walk_expr value;
               (match ann with
                | Some t -> refine_from_expected t value
                | None ->
                    (match value.edesc with
                     | Ident src ->
                         (match record_of src with
                          | Some r ->
                              records := (name, r) :: !records;
                              (match !(r.vi_elem) with
                               | Some elem ->
                                   tenv_add name (Vec_ty elem)
                               | None -> ())
                          | None ->
                              (match vec_scan_value_ty ctx !tenv value with
                               | Some t -> tenv_add name t
                               | None -> ()))
                     | _ ->
                         (match vec_scan_value_ty ctx !tenv value with
                          | Some t -> tenv_add name t
                          | None -> ()))));
          (match ann with
           | Some t -> tenv_add name t
           | None -> ())
      | Place_assign (place, _, value) ->
          walk_expr value;
          (match place.edesc with
           | Index (t, i) -> walk_expr t; walk_expr i
           | Field (b, _) -> walk_expr b
           | _ -> ());
          (match static_ty ctx !tenv place with
           | Some t -> refine_from_expected t value
           | None -> ())
      | Return (Some e) ->
          walk_expr e;
          refine_from_expected ret_ty e
      | Return None -> ()
      | Expr_stmt e -> walk_expr e
      | Block_stmt b -> walk_block b
      | While (cond, b) ->
          walk_expr cond;
          walk_block b
      | For (var, lo, hi, b) ->
          walk_expr lo;
          walk_expr hi;
          let saved_tenv = !tenv in
          let saved_records = !records in
          tenv_add var
            (match static_ty ctx !tenv lo with
             | Some t -> t
             | None -> Prim Sa_types.I64);
          List.iter walk_stmt b.stmts;
          (match b.tail with Some t -> walk_expr t | None -> ());
          tenv := saved_tenv;
          records := saved_records
      | Break | Continue -> ()
    in
    List.iter walk_stmt body.stmts;
    (match body.tail with
     | Some t ->
         walk_expr t;
         refine_from_expected ret_ty t
     | None -> ())
  in
  (* Iterate to a fixpoint: a refinement learned late in
     one pass (e.g. [b.push(1)] after [a.push(b[0])])
     feeds the static types of the next. *)
  let rec fixpoint n =
    let before = refined_count () in
    run_pass ();
    if refined_count () <> before && n < 4 then fixpoint (n + 1)
  in
  fixpoint 0;
  Hashtbl.iter
    (fun _ r ->
       match !(r.vi_elem) with
       | Some elem -> Hashtbl.replace ctx.vec_infer r.vi_key elem
       | None -> ())
    recs_by_key

let lower_func ctx (f : func_decl) =
  (* Unit 18: String move state is per function. *)
  Hashtbl.clear ctx.str_moved;
  (* Unit 19: field-place move and loop state are per function. *)
  Hashtbl.clear ctx.place_moved;
  (* Unit 21 S3b L2b: raw-ptr alloc ownership is per function. *)
  Hashtbl.clear ctx.raw_ptr_alloc_regs;
  Hashtbl.clear ctx.raw_ptr_owned;
  Hashtbl.clear ctx.handle_regs;
  (* Unit 21 S4b-3 route A: Vec buffer roots are per function. *)
  Hashtbl.clear ctx.vec_roots;
  Hashtbl.clear ctx.addr_canon;
  (* Unit 21 S4b-2: view bookkeeping is per function body. *)
  ctx.view_origins <- [];
  Hashtbl.clear ctx.view_invalidated;
  ctx.cur_ret_origin <- f.ret_borrow_origin;
  ctx.in_return <- false;
  ctx.loop_frames <- [];
  (* Redeclaration (unit 18): a parameter name may occur only
     once in one parameter list. *)
  let seen_params = Hashtbl.create 8 in
  List.iter
    (fun (p : param) ->
       if Hashtbl.mem seen_params p.pname then
         err f.fspan
           (Printf.sprintf
              "duplicate parameter '%s' in function '%s' in sla \
               unit 18 (each parameter name may be declared only \
               once)"
              p.pname f.fname);
       Hashtbl.add seen_params p.pname ())
    f.params;
  (* unit 21 S4b-2: borrow-return annotation contract
     (referee validateBorrowAnnotation): the annotation
     must name one of the function's own parameters, and
     the return type must be the slice form [&[u8]] (the
     bare [&ptr] form is outside this subset: reference
     returns reject below). *)
  (match f.ret_borrow_origin with
   | None -> ()
   | Some origin ->
       if not (List.exists (fun (p : param) -> p.pname = origin) f.params)
       then
         err f.fspan
           (Printf.sprintf
              "borrow annotation invalid in sla unit 21 \
               (error.BorrowAnnotationInvalid: '%s' annotates \
               its borrow return with [%s], which is not one \
               of its parameters)"
              (display_fname f.fname) origin);
       (match f.ret_ty with
        | Slice_ty (Prim Sa_types.U8) -> ()
        | _ ->
            err f.fspan
              (Printf.sprintf
                 "borrow annotation invalid in sla unit 21 \
                  (error.BorrowAnnotationInvalid: '%s' must \
                  return &[u8][%s] in v1, not a borrow of \
                  another type)"
                 (display_fname f.fname) origin)));
  (match f.ret_ty with
   | Prim t -> check_lowerable_ty f.fspan t
   | Raw_ptr -> ()
   | Array_ty (elem, _) -> check_array_elem_ty f.fspan elem
   | Struct_ty _ | Enum_ty _ -> ()
   | Vec_ty elem -> vec_check_elem ctx f.fspan elem
   | Map_ty _ | Set_ty _ ->
       err f.fspan
         "map/set return values are not in the sla unit 10 subset"
   | Closure_ty _ ->
       err f.fspan
         "closure return values are not in the sla unit 12 \
          subset (closures cannot be returned)"
   | Iter_ty _ ->
       err f.fspan
         "iterator return values are not in the sla unit 20 \
          subset (iterators cannot be returned)"
   | Slice_ty elem -> check_slice_elem ctx f.fspan elem
   | Box_ty elem -> box_check_elem f.fspan elem
   | Refcell_ty elem -> ignore (refcell_payload_size ctx f.fspan elem)
   | Ref_ty _ ->
       err f.fspan
         "reference return values are not in the sla unit 21 \
          subset (references cannot be returned)"
   | Ty_var _ | Generic_ty _ -> err f.fspan "internal: generic type was not monomorphized");
  List.iter
    (fun (p0 : param) ->
       let p = norm_param p0 in
       (match p.pty with
        | Prim t -> check_lowerable_ty f.fspan t
        | Raw_ptr -> ()
        | Array_ty (elem, _) -> check_array_elem_ty f.fspan elem
        | Struct_ty _ | Enum_ty _ -> ()
        | Vec_ty elem -> vec_check_elem ctx f.fspan elem
        | Box_ty elem -> box_check_elem f.fspan elem
        | Refcell_ty elem -> ignore (refcell_payload_size ctx f.fspan elem)
        | Slice_ty elem -> check_slice_elem ctx f.fspan elem
        | Ref_ty _ -> err f.fspan "internal: ref type was not normalised"
        | Map_ty _ | Set_ty _ ->
            err f.fspan
              "map/set parameters are not in the sla unit 10 subset"
        | Closure_ty _ ->
            err f.fspan
              "closure parameters are not in the sla unit 12 \
               subset (closures cannot be passed)"
        | Iter_ty _ ->
            err f.fspan
              "iterator parameters are not in the sla unit 20 \
               subset (iterators cannot be passed)"
        | Ty_var _ | Generic_ty _ -> err f.fspan "internal: generic type was not monomorphized");
       if p.pborrow then
         match p.pty with
         | Prim _ | Raw_ptr | Array_ty _ | Struct_ty _ | Enum_ty _
         | Vec_ty _ | Box_ty _ | Refcell_ty _ -> ()
         | _ ->
             err f.fspan
               (Printf.sprintf
                  "borrow parameters of type %s are not in the \
                   sla unit 11 subset (borrow parameters cover \
                   arrays, structs, enums, Vec and strings)"
                  (ty_name p.pty)))
    f.params;
  (if f.fname = "main" && f.ret_ty = Prim Sa_types.Ptr then
     err f.fspan
       "main must return an integer in sla unit 7 \
        (a string-returning main is outside the subset)");
  (if f.fname = "main" && is_vec_ty f.ret_ty then
     err f.fspan
       "main must return an integer in sla unit 8 \
        (a Vec-returning main is outside the subset)");
  (if f.fname = "main" && f.ret_ty = Prim Sa_types.F64 then
     err f.fspan
       "main must return an integer in sla unit 9 \
        (a float-returning main is outside the subset)");
  (if f.fname = "main" && is_array_ty f.ret_ty then
     err f.fspan
       "main must return an integer in sla unit 11 \
        (an array-returning main is outside the subset)");
  ctx.cur_ret <- f.ret_ty;
  ctx.cur_fname <- f.fname;
  (* unit 21 d23: resolve unannotated [Vec::new()] element
     types before the body lowers. *)
  vec_infer_scan ctx f.fname f.ret_ty f.params f.body;
  Hashtbl.clear ctx.borrow_params;
  List.iter
    (fun (p : param) ->
       if p.pborrow then Hashtbl.replace ctx.borrow_params p.pname ())
    f.params;
  Hashtbl.clear ctx.ref_params;
  Hashtbl.clear ctx.fn_params;
  Hashtbl.clear owned_homes;
  List.iter
    (fun (p : param) -> Hashtbl.replace ctx.fn_params p.pname ())
    f.params;
  Hashtbl.clear ctx.ref_slots;
  Hashtbl.clear ctx.pair_writeback;
  ctx.pending_writebacks <- [];
  ctx.pending_miss <- [];
  List.iter
    (fun (p0 : param) ->
       let p = norm_param p0 in
       if p.pref then begin
         Hashtbl.replace ctx.ref_params p.pname ();
         (match p.pty with
          | Box_ty _ ->
              err f.fspan
                "Box & parameters are not in the sla unit 21 \
                 subset (Box ref parameters are a later slice)"
          | Prim _ | Raw_ptr | Slice_ty _ ->
              Hashtbl.replace ctx.ref_slots p.pname p.pty
          | _ -> ())
       end)
    f.params;
  let agg_ret =
    is_aggregate_ty f.ret_ty || is_vec_ty f.ret_ty
    || is_array_ty f.ret_ty
  in
  let str_ret = f.ret_ty = Prim Sa_types.Ptr in
  let slice_ret = is_slice_ty f.ret_ty in
  ctx.cur_out <-
    (if agg_ret then Some "__sla_out"
     else if str_ret || slice_ret then Some "__sla_str_out"
     else None);
  let sa_ret_name =
    match f.ret_ty with
    | Prim Sa_types.Ptr -> "void"
    | Raw_ptr -> "ptr"
    | Box_ty _ -> "ptr"
    | Prim t -> prim_name t
    | Enum_ty n when f.is_extern && res_payloads_ty ctx n <> None ->
        (* A fallible extern prototype declares its [T!]
           container return so the SA backend applies the
           fallible ABI. *)
        (match Option.get (res_payloads_ty ctx n) with
         | Prim t, _ -> prim_name t ^ "!"
         | Raw_ptr, _ -> "ptr!"
         | _ -> "void")
    | _ -> "void"
  in
  let ext_fallible =
    f.is_extern
    && (match f.ret_ty with
        | Enum_ty n -> res_payloads_ty ctx n <> None
        | _ -> false)
  in
  let param_text =
    String.concat ", "
      ((if agg_ret && not ext_fallible then [ "__sla_out: ptr" ]
        else if str_ret || slice_ret then [ "__sla_str_out: ptr" ]
        else [])
       @ List.concat_map
           (fun (p0 : param) ->
              let p = norm_param p0 in
              if p.pref then
                (* A [&] parameter travels as one address: the
                   caller's home for aggregates/Vecs/arrays, a
                   caller slot pointer for scalars, strings
                   and slices. *)
                [ Printf.sprintf "%s: ptr" p.pname ]
              else
              match p.pty with
              | Prim Sa_types.Ptr ->
                  [ Printf.sprintf "&%s: ptr" p.pname;
                    Printf.sprintf "%s__sla_len: u64" p.pname ]
              | Slice_ty _ ->
                  [ Printf.sprintf "&%s: ptr" p.pname;
                    Printf.sprintf "%s__sla_len: u64" p.pname ]
              | Ref_ty _ ->
                  err f.fspan "internal: ref type was not normalised"
              | Prim t -> [ Printf.sprintf "%s: %s" p.pname (prim_name t) ]
              | Raw_ptr -> [ Printf.sprintf "%s: ptr" p.pname ]
              | Box_ty _ -> [ Printf.sprintf "%s: ptr" p.pname ]
              | Refcell_ty _ -> [ Printf.sprintf "%s: ptr" p.pname ]
              | Array_ty _ | Struct_ty _ | Enum_ty _ | Vec_ty _ ->
                  [ Printf.sprintf "%s: ptr" p.pname ]
              | Map_ty _ | Set_ty _ ->
                  err f.fspan
                    "map/set parameters are not in the sla unit                      10 subset"
              | Closure_ty _ ->
                  err f.fspan
                    "closure parameters are not in the sla \
                     unit 12 subset (closures cannot be \
                     passed)"
              | Iter_ty _ ->
                  err f.fspan
                    "iterator parameters are not in the sla \
                     unit 20 subset (iterators cannot be \
                     passed)"
              | Ty_var _ | Generic_ty _ -> err f.fspan "internal: generic type was not monomorphized")
           f.params
       @ (if f.is_variadic then [ "__sla_va: ptr" ] else []))
  in
  if f.is_extern then begin
    (match f.ret_ty with
     | Array_ty _ ->
         err f.fspan
           "extern fn array return values are not in the sla \
            unit 11 subset"
     | Struct_ty _ ->
         err f.fspan
           "extern fn struct/enum return values are not in the \
            sla unit 7 subset"
     | Enum_ty n when res_payloads_ty ctx n <> None ->
         (match Option.get (res_payloads_ty ctx n) with
          | Prim Sa_types.Ptr, _ ->
              err f.fspan
                "fallible extern string payloads are not in \
                 the sla unit 21 subset"
          | Prim _, _ | Raw_ptr, _ -> ()
          | ok_ty, _ ->
              err f.fspan
                (Printf.sprintf
                   "fallible extern payload of type %s is not \
                    in the sla unit 21 subset (scalar and ptr \
                    payloads only)"
                   (ty_name ok_ty)))
     | Enum_ty _ ->
         err f.fspan
           "extern fn struct/enum return values are not in the \
            sla unit 7 subset"
     | Vec_ty _ ->
         err f.fspan
           "extern fn Vec return values are not in the sla \
            unit 8 subset"
     | Prim Sa_types.Ptr ->
         err f.fspan
           "extern fn string return values are not in the sla \
            unit 7 subset (the ptr+len pair has no extern surface)"
     | Iter_ty _ ->
         err f.fspan
           "extern fn iterator return values are not in the \
            sla unit 20 subset"
     | Box_ty _ ->
         err f.fspan
           "extern fn Box return values are not in the sla \
            unit 21 subset"
     | _ -> ());
    List.iter
      (fun (p0 : param) ->
         let p = norm_param p0 in
         if p.pborrow then
           err f.fspan
             "extern fn borrow parameters are not in the sla \
              unit 11 subset";
         match p.pty with
         | Prim _ | Raw_ptr | Slice_ty _ when p.pref ->
             (* A [&] extern parameter travels as the address
                of the caller's slot (an out-parameter); the
                extern surface is that one pointer. *)
             ()
         | Slice_ty _ ->
             err f.fspan
               "extern fn slice parameters are not in the sla \
                unit 21 subset (the ptr+len pair has no extern \
                surface)"
         | Ref_ty _ ->
             err f.fspan "internal: ref type was not normalised"
         | Array_ty _ ->
             err f.fspan
               "extern fn array parameters are not in the sla \
                unit 7 subset"
         | Struct_ty _ | Enum_ty _ ->
             err f.fspan
               "extern fn struct/enum parameters are not in the \
                sla unit 7 subset"
         | Vec_ty _ ->
             err f.fspan
               "extern fn Vec parameters are not in the sla \
                unit 8 subset"
         | Map_ty _ | Set_ty _ ->
             err f.fspan
               "extern fn map/set parameters are not in the sla \
                unit 10 subset"
         | Closure_ty _ ->
             err f.fspan
               "extern fn closure parameters are not in the \
                sla unit 12 subset"
         | Iter_ty _ ->
             err f.fspan
               "extern fn iterator parameters are not in the \
                sla unit 20 subset"
         | Prim Sa_types.Ptr ->
             err f.fspan
               "extern fn string parameters are not in the sla \
                unit 7 subset (the ptr+len pair has no extern \
                surface)"
         | Raw_ptr -> ()
         | Prim _ -> ()
         | Box_ty _ ->
             err f.fspan
               "extern fn Box parameters are not in the sla \
                unit 21 subset"
         | Refcell_ty _ ->
             err f.fspan
               "extern fn RefCell parameters are not in the sla \
                unit 21 subset"
         | Ty_var _ | Generic_ty _ -> err f.fspan "internal: generic type was not monomorphized")
      f.params;
  end;
  if f.is_proto then begin
    Buffer.add_string ctx.out
      (Printf.sprintf "@extern %s(%s) -> %s\n\n" f.fname param_text
         sa_ret_name)
  end else begin
    Buffer.add_string ctx.out
      (Printf.sprintf "@%s(%s) -> %s:\n" f.fname param_text sa_ret_name);
    emit_label ctx "L_ENTRY";
    (* Aggregate parameters arrive as caller home pointers and
       copy into fresh local homes at entry (value semantics,
       referee demo 182); array parameters stay caller-visible
       references (demo 127).  Borrow ([^]) parameters (unit
       11) skip the entry copy and bind the caller's home
       directly, so writes through them are caller-visible. *)
    let env =
      List.map
        (fun (p0 : param) ->
           let p = norm_param p0 in
           match p.pty with
           | Struct_ty _ | Enum_ty _ ->
               if p.pborrow || p.pref then (p.pname, (p.pname, p.pty, true))
               else begin
                 let home =
                   aggregate_alloc ctx (aggregate_size ctx f.fspan p.pty)
                 in
                 copy_aggregate ctx f.fspan home p.pname p.pty;
                 Hashtbl.replace owned_homes home ();
                 (p.pname, (home, p.pty, true))
               end
           | Vec_ty elem ->
               if p.pborrow || p.pref then (p.pname, (p.pname, p.pty, true))
               else begin
                 (* Vec parameters copy at entry (value
                    semantics, like aggregates): the callee's
                    pushes never reach the caller's Vec. *)
                 let home = vec_home_alloc ctx in
                 vec_copy_into ctx f.fspan home p.pname elem;
                 Hashtbl.replace owned_homes home ();
                 (p.pname, (home, p.pty, true))
               end
           | Prim Sa_types.Ptr when p.pref ->
               (* String [&] parameter: the SA register is the
                  caller's pair-slot pointer; reads and writes
                  go through [ref_slots]. *)
               (p.pname, (p.pname, p.pty, true))
           | Prim Sa_types.Ptr ->
               (* String parameter: the borrowed ptr plus its
                  hidden length parameter.  The bytes belong to
                  the caller and outlive this frame, so the
                  pointer is durable (returnable as-is). *)
               Hashtbl.replace ctx.str_lens p.pname
                 (p.pname ^ "__sla_len");
               Hashtbl.replace ctx.str_durable p.pname true;
               (p.pname, (p.pname, p.pty, false))
           | Slice_ty _ when p.pref ->
               (* Slice [&] parameter: pair-slot pointer, like
                  the string [&] parameter. *)
               (p.pname, (p.pname, p.pty, true))
           | Slice_ty _ ->
               (* Slice parameter: borrowed ptr plus hidden
                  length, like a string parameter; the viewed
                  bytes belong to the caller. *)
               Hashtbl.replace ctx.str_lens p.pname
                 (p.pname ^ "__sla_len");
               Hashtbl.replace ctx.str_durable p.pname true;
               (p.pname, (p.pname, p.pty, false))
           | Raw_ptr ->
               (* Raw ptr parameter: a plain address with no
                  hidden length.  Clear any string side-table
                  entries a same-named String parameter of an
                  earlier function registered (the tables are
                  keyed by register name across functions), so
                  C-string reads scan instead of reading a
                  stale length register. *)
               Hashtbl.remove ctx.str_lens p.pname;
               Hashtbl.remove ctx.str_maxlen p.pname;
               Hashtbl.remove ctx.str_info p.pname;
               (p.pname, (p.pname, p.pty, false))
           | _ -> (p.pname, (p.pname, p.pty, false)))
        f.params
    in
    (* Variadic definition (unit 21 S1c2): bind the VaList
       name to a cursor home over the hidden [__sla_va]
       buffer; [va_next_*] advances it. *)
    (match (f.is_variadic, f.va_name) with
     | true, Some vname ->
         let cursor = fresh_reg ctx in
         emit ctx (Printf.sprintf "%s = stack_alloc 8" cursor);
         emit ctx
           (Printf.sprintf "store %s+0, __sla_va as ptr" cursor);
         Hashtbl.replace ctx.va_cursors vname cursor
     | _ -> ());
    (* A trailing match/switch/if statement whose arms
       produce values is the function's return value in the
       referee (tests/test_unit_enum_match.sla pick_value);
       treat it as the block tail.  A trailing statement
       that diverges on its own (all arms return) keeps the
       statement path. *)
    let (body_stmts, body_tail) =
      match f.body.tail with
      | Some _ -> (f.body.stmts, f.body.tail)
      | None ->
          (match List.rev f.body.stmts with
           | ({ sdesc = Expr_stmt e; _ } as last) :: rest
             when f.ret_ty <> Prim Sa_types.Void
                  && (match e.edesc with
                      | Match_expr _ | Switch_expr _ | If_expr _ ->
                          true
                      | _ -> false)
                  && not
                       (stmt_diverges ctx
                          (* The divergence check needs the
                             scrutinee's type, which for a
                             let-bound scrutinee lives in the
                             preceding statements' bindings,
                             not the parameter env (unit 21
                             S4b-1 G3: a let-bound fallible
                             result matched with returning
                             arms was promoted to a value tail
                             and rejected as void). *)
                          (List.fold_left
                             (fun env (s : stmt) ->
                                match s.sdesc with
                                | Let (name, ann, value) ->
                                    let ty =
                                      match ann with
                                      | Some t -> Some t
                                      | None ->
                                          static_ty ctx env value
                                    in
                                    (match ty with
                                     | Some t ->
                                         (name, ("", t, true)) :: env
                                     | None -> env)
                                | _ -> env)
                             env (List.rev rest))
                          last) ->
               (List.rev rest, Some e)
           | _ -> (f.body.stmts, None))
    in
    let (env', diverged) = lower_stmts ctx env body_stmts in
    if not diverged then begin
      (* unit 21 S4b-2: the tail value is a return value,
         so the view-escape check applies to it too *)
      (match body_tail with
       | Some t ->
           (match t.edesc with
            | Ident n -> check_view_read ctx t.espan n
            | _ -> ());
           check_return_view_escape ctx t
       | None -> ());
      match (body_tail, f.ret_ty) with
      | Some t, (Struct_ty _ | Enum_ty _ as ret) ->
          let out =
            match ctx.cur_out with
            | Some o -> o
            | None ->
                err t.espan
                  "internal: aggregate return without an \
                   out-parameter home"
          in
          let local = owned_local_home ctx env' t <> None in
          let (src, sty, fresh) = aggregate_home_mv ctx env' t in
          if sty <> ret then
            err t.espan
              (Printf.sprintf
                 "function tail has type %s, expected %s"
                 (ty_name sty) (ty_name ret));
          copy_or_move_aggregate ctx t.espan
            (if local then "ret_local" else "ret") out src ret
            (fresh || local);
          release_for_return ctx env' (Some t);
          emit_terminator ctx "return"
      | Some t, Prim Sa_types.Ptr -> lower_string_return ctx env' t
      | Some t, _
        when stmt_diverges ctx env'
               { sdesc = Expr_stmt t; sspan = t.espan } ->
          (* A diverging tail (a switch/match/if whose arms
             all return, referee demo 88_grade) needs no
             return value. *)
          let (_opnd, _ty) = lower_expr ctx env' ~expected:None t in
          if not ctx.diverged then
            err f.fspan
              (Printf.sprintf
                 "function '%s' may reach its end without returning a value"
                 (display_fname f.fname))
      | Some t, Vec_ty elem ->
          let out =
            match ctx.cur_out with
            | Some o -> o
            | None ->
                err t.espan
                  "internal: Vec return without an \
                   out-parameter home"
          in
          let (src, selem) = lower_vec_value ctx env' ~expected:elem t in
          if Vec_ty selem <> Vec_ty elem then
            err t.espan
              (Printf.sprintf
                 "function tail has type %s, expected %s"
                 (ty_name (Vec_ty selem)) (ty_name (Vec_ty elem)));
          vec_copy_into ctx t.espan out src elem;
          release_for_return ctx env' (Some t);
          emit_terminator ctx "return"
      | Some t, Array_ty (elem, n) ->
          let out =
            match ctx.cur_out with
            | Some o -> o
            | None ->
                err t.espan
                  "internal: array return without an \
                   out-parameter home"
          in
          let (src, selem, sn) = lower_array_value ctx env' t in
          if Array_ty (selem, sn) <> Array_ty (elem, n) then
            err t.espan
              (Printf.sprintf
                 "function tail has type %s, expected %s"
                 (ty_name (Array_ty (selem, sn)))
                 (ty_name (Array_ty (elem, n))));
          array_copy ctx t.espan out src elem n;
          release_for_return ctx env' (Some t);
          emit_terminator ctx "return"
      | Some t, Slice_ty elem -> lower_slice_return ctx env' t elem
      | Some t, Raw_ptr ->
          let opnd = raw_ptr_return_operand ctx env' t in
          release_for_return ctx env' (Some t);
          emit_terminator ctx
            (Printf.sprintf "return %s" (operand_text opnd))
      | Some t, Box_ty elem ->
          box_check_elem t.espan elem;
          let (opnd, ty) =
            lower_expr ctx env' ~expected:(Some (Box_ty elem)) t
          in
          if ty <> Box_ty elem then
            err t.espan
              (Printf.sprintf
                 "function tail has type %s, expected %s"
                 (ty_name ty) (ty_name (Box_ty elem)));
          release_for_return ctx env' (Some t);
          emit_terminator ctx
            (Printf.sprintf "return %s" (operand_text opnd))
      | Some t, Prim ret when ret <> Sa_types.Void ->
          let (opnd, ty) = lower_expr ctx env' ~expected:(Some (Prim ret)) t in
          let opnd = coerce ctx t.espan opnd ty (Prim ret) in
          let wrapped = wrap ctx t.espan opnd ret in
          release_for_return ctx env' (Some t);
          emit_terminator ctx (Printf.sprintf "return %s" (operand_text wrapped))
      | Some t, _ ->
          let (_opnd, _ty) = lower_expr ctx env' ~expected:None t in
          release_for_return ctx env' (Some t);
          emit_terminator ctx "return"
      | None, Prim Sa_types.Void ->
          release_for_return ctx env' None;
          emit_terminator ctx "return"
      | None, _ ->
          err f.fspan
            (Printf.sprintf
               "function '%s' may reach its end without returning a value"
               (display_fname f.fname))
    end;
    Hashtbl.clear ctx.va_cursors;
    Buffer.add_char ctx.out '\n'
  end

let lower_test ctx (t : test_decl) =
  (* A test body is a fresh function scope with no
     parameters: mirror [lower_func]'s per-function resets
     so name-keyed state (ref/borrow params and slots, move
     state) cannot leak in from a previously lowered
     function or test (unit 21 S3a fix2: a leaked
     [ref_params] entry for a helper's [&RefCell] parameter
     made a local cell's [borrow()] load its payload word
     as a pointer). *)
  Hashtbl.clear ctx.str_moved;
  Hashtbl.clear ctx.place_moved;
  Hashtbl.clear ctx.raw_ptr_alloc_regs;
  Hashtbl.clear ctx.raw_ptr_owned;
  Hashtbl.clear ctx.handle_regs;
  Hashtbl.clear ctx.vec_roots;
  Hashtbl.clear ctx.addr_canon;
  ctx.view_origins <- [];
  Hashtbl.clear ctx.view_invalidated;
  ctx.cur_ret_origin <- None;
  ctx.in_return <- false;
  ctx.loop_frames <- [];
  Hashtbl.clear ctx.borrow_params;
  Hashtbl.clear ctx.ref_params;
  Hashtbl.clear ctx.fn_params;
  Hashtbl.clear owned_homes;
  Hashtbl.clear ctx.ref_slots;
  Hashtbl.clear ctx.pair_writeback;
  ctx.pending_writebacks <- [];
  ctx.pending_miss <- [];
  ctx.active_borrows <- [];
  ctx.borrow_write_stack <- [];
  ctx.cur_ret <- Prim Sa_types.Void;
  ctx.cur_out <- None;
  ctx.cur_fname <- t.tname;
  vec_infer_scan ctx t.tname (Prim Sa_types.Void) [] t.tbody;
  let escaped =
    let b = Buffer.create (String.length t.tname) in
    String.iter
      (fun c ->
         match c with
         | '"' -> Buffer.add_string b "\\\""
         | '\\' -> Buffer.add_string b "\\\\"
         | c -> Buffer.add_char b c)
      t.tname;
    Buffer.contents b
  in
  Buffer.add_string ctx.out
    (Printf.sprintf "@test \"%s\"() -> void:\n" escaped);
  emit_label ctx "L_ENTRY";
  let (env', diverged) = lower_stmts ctx [] t.tbody.stmts in
  (match t.tbody.tail with
   | Some e ->
       let (_opnd, _ty) = lower_expr ctx env' ~expected:None e in
       ()
   | None -> ());
  if not diverged then begin
    release_owned_locals ctx env' ~except:[];
    emit_terminator ctx "return"
  end;
  Buffer.add_char ctx.out '\n'

(* Referee stdlib import surfaces the subset implements:
   [fmt.sai] and [string_format.sa] (the [format] surface, as
   [println] argument and as a computed-string value),
   [io/print.sai] (println surface), [string.sa] (string
   surface; the subset's string builtins are [str_eq] and
   string [println]) and [core/slice.sa] (the [len] surface
   over strings and arrays).  Symbols beyond the subset still
   reject loudly at their use site.  Any other [@import] path
   is unresolved and rejected loudly, naming the path. *)
let resolved_imports =
  [ "sa_std/fmt.sai"; "sa_std/io/print.sai"; "sa_std/string.sa";
    "sa_std/math.sai"; "sa_std/num.sai"; "sa_std/modstate.sai";
    "sa_std/ts_host.sai";
    "sa_std/env.sai"; "sa_std/io.sai"; "sa_std/text/regex.sai";
    "sa_std/thread.sai"; "sa_std/testing/assert.sai";
    "sa_std/string_format.sa"; "sa_std/core/slice.sa";
    "sa_std/vec.sa"; "sa_std/hashmap.sa"; "sa_std/btree_map.sa";
    "sa_std/hashset.sa"; "sa_std/btree_set.sa";
    "sa_std/core/option.sa"; "sa_std/core/result.sa";
    "sa_std/ptr.sa"; "sa_std/core/box.sa";
    "sa_std/core/refcell.sa" ]

let lower_program (prog : program) : string =
  let prog = Sla_mono.monomorphize prog in
  let (structs, enums) = build_layouts prog in
  let sigs = Hashtbl.create 16 in
  let methods = Hashtbl.create 16 in
  List.iter
    (fun d ->
       match d with
       | Func f ->
           if Hashtbl.mem sigs f.fname then
             err f.fspan (Printf.sprintf "duplicate function '%s'" f.fname);
           Hashtbl.add sigs f.fname f
       | Impl im ->
           let self_ty =
             if Hashtbl.mem structs im.itype then Struct_ty im.itype
             else if Hashtbl.mem enums im.itype then Enum_ty im.itype
             else
               err im.ispan
                 (Printf.sprintf
                    "impl target '%s' is not a struct/enum declared \
                     in this program"
                    im.itype)
           in
           List.iter
             (fun ((m : func_decl), has_self) ->
                if Hashtbl.mem methods (im.itype, m.fname) then
                  err m.fspan
                    (Printf.sprintf
                       "duplicate method '%s::%s'" im.itype m.fname);
                let mangled =
                  Printf.sprintf "__sla_m_%s_%s" im.itype m.fname
                in
                if Hashtbl.mem sigs mangled then
                  err m.fspan
                    (Printf.sprintf
                       "method '%s::%s' collides with function '%s'"
                       im.itype m.fname mangled);
                let full =
                  { m with
                    fname = mangled;
                    params =
                      (if has_self then
                         { pname = "self"; pty = self_ty; pborrow = false;
                           pref = false } :: m.params
                       else m.params) }
                in
                Hashtbl.add sigs mangled full;
                Hashtbl.add methods (im.itype, m.fname)
                  (full, has_self))
             im.imethods
       | _ -> ())
    prog.decls;
  (* User macro registry (unit 21 S3a).  The parser already
     rejects a repeated macro name inside one file; imports
     splice several files into one program, so the registry
     build repeats the check across files, and a macro may
     not reuse a function name (the top-level value namespace
     is shared, as for consts). *)
  let macros = Hashtbl.create 8 in
  List.iter
    (fun d ->
       match d with
       | Macro m ->
           if Hashtbl.mem macros m.mname then
             err m.mspan
               (Printf.sprintf
                  "Redeclaration: macro `%s` is already defined \
                   in sla unit 21 (a macro name may be declared \
                   only once)"
                  m.mname);
           if Hashtbl.mem sigs m.mname then
             err m.mspan
               (Printf.sprintf
                  "Redeclaration: macro `%s` redeclares function \
                   `%s` in sla unit 21 (a macro and a function \
                   may not share a name)"
                  m.mname m.mname);
           Hashtbl.add macros m.mname m
       | _ -> ())
    prog.decls;
  List.iter
    (fun d ->
       match d with
       | Import (path, span) ->
           if not (List.mem path resolved_imports) then
             err span
               (Printf.sprintf
                  "import \"%s\" is not resolved in sla unit 7 \
                   (resolved imports: %s); symbols from unresolved \
                   imports are outside the subset"
                  path (String.concat ", " resolved_imports))
       | _ -> ())
    prog.decls;
  let ctx =
    { sigs; structs; enums; methods;
      const_values = Hashtbl.create 16;
      out = Buffer.create 4096; reg_counter = 0; label_counter = 0;
      cur_ret = Prim Sa_types.Void; cur_out = None;
      cur_fname = ""; diverged = false;
      consts = Hashtbl.create 16; const_order = [];
      str_info = Hashtbl.create 16;
    str_lens = Hashtbl.create 16;
    str_maxlen = Hashtbl.create 16;
    str_durable = Hashtbl.create 16;
    str_moved = Hashtbl.create 16;
    place_moved = Hashtbl.create 16;
    in_return = false; loop_frames = [];
      need_print_extern = false; need_str_eq_helper = false;
      need_str_cmp_helper = false;
      need_cstr_len_helper = false;
      raw_ptr_add_regs = Hashtbl.create 16;
      raw_ptr_alloc_regs = Hashtbl.create 16;
      handle_regs = Hashtbl.create 16;
      raw_ptr_owned = Hashtbl.create 16;
      vec_roots = Hashtbl.create 16;
      vec_infer = Hashtbl.create 16;
      addr_canon = Hashtbl.create 16;
      need_print_i64 = false; need_print_u64 = false;
      need_print_bool = false; need_str_build = false;
      need_fmt_f64 = false; loops = [];
      borrow_params = Hashtbl.create 8;
      ref_params = Hashtbl.create 8;
      may_write = Hashtbl.create 64; may_write_ready = false;
      active_borrows = []; borrow_group_counter = 0;
      view_origins = []; view_invalidated = Hashtbl.create 8;
      cur_ret_origin = None;
      borrow_write_stack = [];
      fn_params = Hashtbl.create 8;
      ref_slots = Hashtbl.create 8;
      lit_slots = Hashtbl.create 16;
      pair_writeback = Hashtbl.create 8;
      slice_homes = Hashtbl.create 8;
      pending_writebacks = []; pending_miss = [];
      va_cursors = Hashtbl.create 4;
      closure_lits = Hashtbl.create 16;
      closure_depth = 0;
      copy_expanding = [];
      copy_helpers = Hashtbl.create 4;
      dc_heavy_cache = Hashtbl.create 64;
      copy_helper_order = [];
      release_expanding = [];
      release_helpers = Hashtbl.create 4;
      release_helper_order = [];
      reldup_expanding = [];
      reldup_helpers = Hashtbl.create 4;
      reldup_helper_order = [];
      macros; macro_depth = 0; macro_counter = 0 }
  in
  build_consts ctx prog;
  List.iter
    (fun d ->
       match d with
       | Func f -> lower_func ctx f
       | Impl im ->
           List.iter
             (fun ((m : func_decl), _has_self) ->
                let (full, _) =
                  Hashtbl.find methods (im.itype, m.fname)
                in
                lower_func ctx full)
             im.imethods
       | Test t -> lower_test ctx t
       | Import _ | Struct _ | Enum _ | Const _ | Macro _ -> ())
    prog.decls;
  (* Unit 19 fix4: emit the generated deep-copy helpers for
     recursive aggregate types.  Each body is the same byte copy
     plus deep fixup the inline expansion performs, with the
     type pre-seeded on the expansion stack so its recursive
     inner copies are calls back into the helper.  Emitting one
     helper can register another (mutually recursive types), so
     walk the order list by index until it stops growing. *)
  let rec emit_copy_helpers idx =
    if idx < List.length ctx.copy_helper_order then begin
      let name = List.nth ctx.copy_helper_order idx in
      let ty = Hashtbl.find ctx.copy_helpers name in
      Buffer.add_string ctx.out
        (Printf.sprintf "@%s(sla_cpy_dst: ptr, sla_cpy_src: ptr) -> void:\n"
           (deepcopy_helper_name name));
      emit_label ctx "L_ENTRY";
      ctx.copy_expanding <- [ name ];
      copy_bytes ctx "sla_cpy_dst" "sla_cpy_src"
        (aggregate_size ctx Sla_error.dummy_span ty);
      deep_fixup ctx Sla_error.dummy_span "sla_cpy_dst" "sla_cpy_src" ty;
      ctx.copy_expanding <- [];
      if not ctx.diverged then emit_terminator ctx "return";
      Buffer.add_char ctx.out '\n';
      emit_copy_helpers (idx + 1)
    end
  in
  (* hark sla-size: copy helpers and vcopy helpers can register
     each other, so alternate until neither list grows. *)
  let rec emit_vcopy_helpers idx =
    if idx < List.length !vcopy_helper_order then begin
      let hname = List.nth !vcopy_helper_order idx in
      let elem = Hashtbl.find vcopy_helpers hname in
      Buffer.add_string ctx.out
        (Printf.sprintf "@%s(sla_cpy_dst: ptr, sla_cpy_src: ptr) -> void:\n"
           hname);
      emit_label ctx "L_ENTRY";
      ctx.copy_expanding <- [];
      Hashtbl.clear ctx.vec_roots;
      vec_copy_into_raw ctx Sla_error.dummy_span "sla_cpy_dst" "sla_cpy_src" elem;
      if not ctx.diverged then emit_terminator ctx "return";
      Buffer.add_char ctx.out '\n';
      emit_vcopy_helpers (idx + 1)
    end
  in
  let rec helpers_fix nc nv =
    emit_copy_helpers nc;
    let nc' = List.length ctx.copy_helper_order in
    emit_vcopy_helpers nv;
    let nv' = List.length !vcopy_helper_order in
    if List.length ctx.copy_helper_order > nc' then helpers_fix nc' nv'
  in
  helpers_fix 0 0;
  (* hark sla-size phase 2: shared byte-move helpers, one per
     moved size (registration never recurses). *)
  List.iter
    (fun size ->
       Buffer.add_string ctx.out
         (Printf.sprintf "@__sla_move_%d(sla_mv_dst: ptr, sla_mv_src: ptr) -> void:\n" size);
       emit_label ctx "L_ENTRY";
       copy_bytes ctx "sla_mv_dst" "sla_mv_src" size;
       emit_terminator ctx "return";
       Buffer.add_char ctx.out '\n')
    !move_helper_order;
  List.iter
    (fun st ->
       Buffer.add_string ctx.out
         (Printf.sprintf "@__sla_vpush_%d(sla_vp_h: ptr) -> ptr:\nL_ENTRY:\n    sla_vp_len = load sla_vp_h+8 as u64\n    sla_vp_cap = load sla_vp_h+16 as u64\n    sla_vp_full = eq sla_vp_len, sla_vp_cap\n    br sla_vp_full -> L_VP_GROW, L_VP_STORE\nL_VP_GROW:\n    call @__sla_vgrow(sla_vp_h, %d)\n    jmp L_VP_STORE\nL_VP_STORE:\n    sla_vp_buf = load sla_vp_h+0 as ptr\n    sla_vp_off = mul sla_vp_len, %d\n    sla_vp_p = ptr_add sla_vp_buf, sla_vp_off\n    sla_vp_nl = add sla_vp_len, 1\n    store sla_vp_h+8, sla_vp_nl as u64\n    return sla_vp_p\n\n" st st st))
    (List.rev !vpush_order);
  List.iter
    (fun (code, st) ->
       Buffer.add_string ctx.out
         (Printf.sprintf "@__sla_vidx%d_%d(sla_vi_h: ptr, sla_vi_ix: i64) -> ptr:\nL_ENTRY:\n    sla_vi_len = load sla_vi_h+8 as u64\n    sla_vi_in = ult sla_vi_ix, sla_vi_len\n    br sla_vi_in -> L_VI_HIT, L_VI_MISS\nL_VI_HIT:\n    sla_vi_buf = load sla_vi_h+0 as ptr\n    sla_vi_off = mul sla_vi_ix, %d\n    sla_vi_p = ptr_add sla_vi_buf, sla_vi_off\n    return sla_vi_p\nL_VI_MISS:\n    panic(%d)\n\n" code st st code))
    (List.rev !vidx_order);
  if !vgrow_used then Buffer.add_string ctx.out "@__sla_vgrow(sla_vg_h: ptr, sla_vg_stride: u64) -> void:\nL_ENTRY:\n    sla_vg_len = load sla_vg_h+8 as u64\n    sla_vg_cap = load sla_vg_h+16 as u64\n    sla_vg_nc = 4 as u64\n    sla_vg_z = eq sla_vg_cap, 0\n    br sla_vg_z -> L_VG_DONE, L_VG_DBL\nL_VG_DBL:\n    sla_vg_nc = mul sla_vg_cap, 2\n    jmp L_VG_DONE\nL_VG_DONE:\n    sla_vg_bytes = mul sla_vg_nc, sla_vg_stride\n    sla_vg_nb = alloc sla_vg_bytes\n    sla_vg_old = load sla_vg_h+0 as ptr\n    sla_vg_n = mul sla_vg_len, sla_vg_stride\n    memcpy sla_vg_nb, sla_vg_old, sla_vg_n\n    sla_vg_fr = load sla_vg_h+0 as ptr\n    !sla_vg_fr\n    store sla_vg_h+0, sla_vg_nb as ptr\n    store sla_vg_h+16, sla_vg_nc as u64\n    store sla_vg_h+24, 0 as u64\n    return\n\n";
  (* Unit 21 S4b-3: emit the generated deep-release helpers
     for recursive aggregate types, mirroring the copy
     helpers: each body is the same field-wise release the
     inline expansion performs, with the type pre-seeded on
     the expansion stack so recursive inner releases are
     calls back into the helper. *)
  let rec emit_release_helpers idx =
    if idx < List.length ctx.release_helper_order then begin
      let name = List.nth ctx.release_helper_order idx in
      let ty = Hashtbl.find ctx.release_helpers name in
      Buffer.add_string ctx.out
        (Printf.sprintf "@%s(sla_rel_addr: ptr) -> void:\n"
           (release_helper_name "__sla_release_" name));
      emit_label ctx "L_ENTRY";
      ctx.release_expanding <- [ name ];
      (match ty with
       | Struct_ty sname ->
           let sl = struct_layout ctx Sla_error.dummy_span sname in
           List.iter
             (fun (_, fty, off) ->
                release_at ctx (addr_of ctx "sla_rel_addr" off) fty)
             sl.sl_fields
       | _ -> release_at ctx "sla_rel_addr" ty);
      ctx.release_expanding <- [];
      if not ctx.diverged then emit_terminator ctx "return";
      Buffer.add_char ctx.out '\n';
      emit_release_helpers (idx + 1)
    end
  in
  let rec emit_relelems_helpers idx =
    if idx < List.length !relelems_helper_order then begin
      let hname = List.nth !relelems_helper_order idx in
      let elem = Hashtbl.find relelems_helpers hname in
      Buffer.add_string ctx.out
        (Printf.sprintf "@%s(sla_rel_buf: ptr, sla_rel_len: u64) -> void:\n"
           hname);
      emit_label ctx "L_ENTRY";
      ctx.release_expanding <- [];
      release_elems_loop ctx "sla_rel_buf" "sla_rel_len" elem;
      if not ctx.diverged then emit_terminator ctx "return";
      Buffer.add_char ctx.out '\n';
      emit_relelems_helpers (idx + 1)
    end
  in
  let rec rel_fix nr ne =
    emit_release_helpers nr;
    let nr' = List.length ctx.release_helper_order in
    emit_relelems_helpers ne;
    let ne' = List.length !relelems_helper_order in
    if List.length ctx.release_helper_order > nr' then rel_fix nr' ne'
  in
  rel_fix 0 0;
  let rec emit_reldup_helpers idx =
    if idx < List.length ctx.reldup_helper_order then begin
      let name = List.nth ctx.reldup_helper_order idx in
      let ty = Hashtbl.find ctx.reldup_helpers name in
      Buffer.add_string ctx.out
        (Printf.sprintf "@%s(sla_rel_addr: ptr) -> void:\n"
           (release_helper_name "__sla_reldup_" name));
      emit_label ctx "L_ENTRY";
      ctx.reldup_expanding <- [ name ];
      (match ty with
       | Struct_ty sname ->
           let sl = struct_layout ctx Sla_error.dummy_span sname in
           List.iter
             (fun (_, fty, off) ->
                release_dup_at ctx (addr_of ctx "sla_rel_addr" off) fty)
             sl.sl_fields
       | _ -> release_dup_at ctx "sla_rel_addr" ty);
      ctx.reldup_expanding <- [];
      if not ctx.diverged then emit_terminator ctx "return";
      Buffer.add_char ctx.out '\n';
      emit_reldup_helpers (idx + 1)
    end
  in
  emit_reldup_helpers 0;
  (* Register the constants the format-print helpers reference so
     they join the [@const] block below. *)
  let digits_const =
    if ctx.need_print_i64 || ctx.need_print_u64 then
      string_const ctx "0123456789"
    else ""
  in
  let minus_const =
    if ctx.need_print_i64 then string_const ctx "-" else ""
  in
  let true_const =
    if ctx.need_print_bool || ctx.need_str_build then string_const ctx "true"
    else ""
  in
  let false_const =
    if ctx.need_print_bool || ctx.need_str_build then
      string_const ctx "false"
    else ""
  in
  let head = Buffer.create 1024 in
  Buffer.add_string head
    "// generated by ocaml-sci sla frontend unit 7 (sla -> sa)\n";
  if ctx.need_print_extern && not (Hashtbl.mem ctx.sigs "sa_print_bytes")
  then
    Buffer.add_string head
      "@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n\n";
  if ctx.need_fmt_f64 then
    Buffer.add_string head
      "@extern sa_fmt_f64_shortest_into(v: f64, out: ptr, cap: u64, \
       len: ptr) -> i32\n\n";
  List.iter
    (fun name ->
       let content =
         Hashtbl.fold
           (fun c n acc -> if n = name then c else acc)
           ctx.consts ""
       in
       Buffer.add_string head
         (Printf.sprintf "@const %s = utf8:\"%s\"\n" name
            (escape_utf8 content)))
    (List.rev ctx.const_order);
  if ctx.const_order <> [] then Buffer.add_char head '\n';
  if ctx.need_str_eq_helper then
    Buffer.add_string head
      "@__sla_str_eq(&a: ptr, alen: u64, &b: ptr, blen: u64) -> i32:\n\
       L_ENTRY:\n\
      \    i = 0 as u64\n\
      \    len_ne = ne alen, blen\n\
      \    br len_ne -> L_SEQ_NO, L_SEQ_HEAD\n\
       L_SEQ_HEAD:\n\
      \    done = eq i, alen\n\
      \    br done -> L_SEQ_YES, L_SEQ_BODY\n\
       L_SEQ_BODY:\n\
      \    pa = ptr_add a, i\n\
      \    ba = load pa+0 as u8\n\
      \    !pa\n\
      \    pb = ptr_add b, i\n\
      \    bb = load pb+0 as u8\n\
      \    !pb\n\
      \    diff = ne ba, bb\n\
      \    i = add i, 1\n\
      \    br diff -> L_SEQ_NO, L_SEQ_HEAD\n\
       L_SEQ_YES:\n\
      \    return 1\n\
       L_SEQ_NO:\n\
      \    return 0\n\n";
  if ctx.need_cstr_len_helper then
    Buffer.add_string head
      "@__sla_cstr_len(&p: ptr) -> u64:\n\
       L_ENTRY:\n\
      \    i = 0 as u64\n\
       L_CLEN_HEAD:\n\
      \    pa = ptr_add p, i\n\
      \    b = load pa+0 as u8\n\
      \    !pa\n\
      \    z = eq b, 0\n\
      \    br z -> L_CLEN_DONE, L_CLEN_BODY\n\
       L_CLEN_BODY:\n\
      \    i = add i, 1\n\
      \    jmp L_CLEN_HEAD\n\
       L_CLEN_DONE:\n\
      \    return i\n\n";
  if ctx.need_str_cmp_helper then
    Buffer.add_string head
      "@__sla_str_cmp(&a: ptr, alen: u64, &b: ptr, blen: u64) -> i32:\n\
       L_ENTRY:\n\
      \    i = 0 as u64\n\
       L_SCMP_HEAD:\n\
      \    a_done = eq i, alen\n\
      \    br a_done -> L_SCMP_AEND, L_SCMP_BCHK\n\
       L_SCMP_BCHK:\n\
      \    b_done = eq i, blen\n\
      \    br b_done -> L_SCMP_GT, L_SCMP_BODY\n\
       L_SCMP_AEND:\n\
      \    b_done2 = eq i, blen\n\
      \    br b_done2 -> L_SCMP_EQ, L_SCMP_LT\n\
       L_SCMP_BODY:\n\
      \    pa = ptr_add a, i\n\
      \    ba = load pa+0 as u8\n\
      \    !pa\n\
      \    pb = ptr_add b, i\n\
      \    bb = load pb+0 as u8\n\
      \    !pb\n\
      \    lt = ult ba, bb\n\
      \    br lt -> L_SCMP_LT, L_SCMP_GCHK\n\
       L_SCMP_GCHK:\n\
      \    gt = ugt ba, bb\n\
      \    i = add i, 1\n\
      \    br gt -> L_SCMP_GT, L_SCMP_HEAD\n\
       L_SCMP_LT:\n\
      \    return -1\n\
       L_SCMP_EQ:\n\
      \    return 0\n\
       L_SCMP_GT:\n\
      \    return 1\n\n";
  if ctx.need_print_u64 then
    Buffer.add_string head
      (Printf.sprintf
         "@__sla_print_u64(v: u64) -> void:\n\
          L_ENTRY:\n\
         \    q = udiv v, 10\n\
         \    r = urem v, 10\n\
         \    more = ne q, 0\n\
         \    br more -> L_PU_REC, L_PU_EMIT\n\
          L_PU_REC:\n\
         \    call @__sla_print_u64(q)\n\
         \    jmp L_PU_EMIT\n\
          L_PU_EMIT:\n\
         \    dp = %s\n\
         \    p = ptr_add dp, r\n\
         \    call @sa_print_bytes(&p, 1)\n\
         \    !p\n\
         \    return\n\n"
         digits_const);
  if ctx.need_print_i64 then
    Buffer.add_string head
      (Printf.sprintf
         "@__sla_print_i64(v: i64) -> void:\n\
          L_ENTRY:\n\
         \    neg = slt v, 0\n\
         \    br neg -> L_PI_NEG, L_PI_MAG\n\
          L_PI_NEG:\n\
         \    call @sa_print_bytes(%s, 1)\n\
         \    v = neg v\n\
         \    jmp L_PI_MAG\n\
          L_PI_MAG:\n\
         \    q = udiv v, 10\n\
         \    r = urem v, 10\n\
         \    more = ne q, 0\n\
         \    br more -> L_PI_REC, L_PI_EMIT\n\
          L_PI_REC:\n\
         \    call @__sla_print_i64_mag(q)\n\
         \    jmp L_PI_EMIT\n\
          L_PI_EMIT:\n\
         \    dp = %s\n\
         \    p = ptr_add dp, r\n\
         \    call @sa_print_bytes(&p, 1)\n\
         \    !p\n\
         \    return\n\n\
          @__sla_print_i64_mag(v: i64) -> void:\n\
          L_ENTRY:\n\
         \    q = udiv v, 10\n\
         \    r = urem v, 10\n\
         \    more = ne q, 0\n\
         \    br more -> L_PM_REC, L_PM_EMIT\n\
          L_PM_REC:\n\
         \    call @__sla_print_i64_mag(q)\n\
         \    jmp L_PM_EMIT\n\
          L_PM_EMIT:\n\
         \    dp = %s\n\
         \    p = ptr_add dp, r\n\
         \    call @sa_print_bytes(&p, 1)\n\
         \    !p\n\
         \    return\n\n"
         minus_const digits_const digits_const);
  if ctx.need_print_bool then
    Buffer.add_string head
      (Printf.sprintf
         "@__sla_print_bool(v: i1) -> void:\n\
          L_ENTRY:\n\
         \    br v -> L_PB_T, L_PB_F\n\
          L_PB_T:\n\
         \    call @sa_print_bytes(%s, 4)\n\
         \    return\n\
          L_PB_F:\n\
         \    call @sa_print_bytes(%s, 5)\n\
         \    return\n\n"
         true_const false_const);
  if ctx.need_str_build then
    Buffer.add_string head
      (Printf.sprintf
         "@__sla_copy_bytes(dst: ptr, &src: ptr, len: u64) -> void:\n\
          L_ENTRY:\n\
         \    i = 0 as u64\n\
         \    jmp L_CB_COND\n\
          L_CB_COND:\n\
         \    done = eq i, len\n\
         \    br done -> L_CB_END, L_CB_BODY\n\
          L_CB_BODY:\n\
         \    ps = ptr_add src, i\n\
         \    b = load ps+0 as u8\n\
         \    !ps\n\
         \    pd = ptr_add dst, i\n\
         \    store pd+0, b as u8\n\
         \    !pd\n\
         \    i = add i, 1\n\
         \    jmp L_CB_COND\n\
          L_CB_END:\n\
         \    return\n\n\
          @__sla_u64_len(v: u64) -> u64:\n\
          L_ENTRY:\n\
         \    q = udiv v, 10\n\
         \    more = ne q, 0\n\
         \    br more -> L_UL_REC, L_UL_ONE\n\
          L_UL_REC:\n\
         \    n = call @__sla_u64_len(q)\n\
         \    n2 = add n, 1\n\
         \    return n2\n\
          L_UL_ONE:\n\
         \    return 1\n\n\
          @__sla_i64_len(v: i64) -> u64:\n\
          L_ENTRY:\n\
         \    neg = slt v, 0\n\
         \    br neg -> L_IL_NEG, L_IL_MAG\n\
          L_IL_NEG:\n\
         \    v = neg v\n\
         \    m = v as u64\n\
         \    n = call @__sla_u64_len(m)\n\
         \    n2 = add n, 1\n\
         \    return n2\n\
          L_IL_MAG:\n\
         \    m = v as u64\n\
         \    n = call @__sla_u64_len(m)\n\
         \    return n\n\n\
          @__sla_write_u64(dst: ptr, off: u64, v: u64) -> u64:\n\
          L_ENTRY:\n\
         \    q = udiv v, 10\n\
         \    r = urem v, 10\n\
         \    more = ne q, 0\n\
         \    br more -> L_WU_REC, L_WU_EMIT\n\
          L_WU_REC:\n\
         \    o2 = call @__sla_write_u64(dst, off, q)\n\
         \    off = add o2, 0\n\
         \    jmp L_WU_EMIT\n\
          L_WU_EMIT:\n\
         \    p = ptr_add dst, off\n\
         \    d = add r, 48\n\
         \    store p+0, d as u8\n\
         \    !p\n\
         \    o3 = add off, 1\n\
         \    return o3\n\n\
          @__sla_write_i64(dst: ptr, off: u64, v: i64) -> u64:\n\
          L_ENTRY:\n\
         \    neg = slt v, 0\n\
         \    br neg -> L_WI_NEG, L_WI_MAG\n\
          L_WI_NEG:\n\
         \    p = ptr_add dst, off\n\
         \    store p+0, 45 as u8\n\
         \    !p\n\
         \    off = add off, 1\n\
         \    v = neg v\n\
         \    jmp L_WI_MAG\n\
          L_WI_MAG:\n\
         \    m = v as u64\n\
         \    o2 = call @__sla_write_u64(dst, off, m)\n\
         \    return o2\n\n\
          @__sla_write_bool(dst: ptr, off: u64, v: i1) -> u64:\n\
          L_ENTRY:\n\
         \    br v -> L_WB_T, L_WB_F\n\
          L_WB_T:\n\
         \    p = ptr_add dst, off\n\
         \    call @__sla_copy_bytes(p, %s, 4)\n\
         \    o2 = add off, 4\n\
         \    return o2\n\
          L_WB_F:\n\
         \    p = ptr_add dst, off\n\
         \    call @__sla_copy_bytes(p, %s, 5)\n\
         \    o2 = add off, 5\n\
         \    return o2\n\n"
         true_const false_const);
  Buffer.contents head ^ Buffer.contents ctx.out
