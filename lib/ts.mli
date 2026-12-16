(** sa_ts_* interpreter surface, batch A: core parse/node externs (22
    of 34; query 10 + incremental 2 are batch B).

    Mirrors sci [src/runtime/sa_tree_sitter.zig]; declarations in
    [sa_std/tree_sitter/tree_sitter.sai].  The C stub
    ([ts_stubs.c], dlopen libtree-sitter + grammars) owns the handle
    registries exactly as sci does: parsers, trees and nodes are
    opaque [int64] handles from one shared counter starting at 1,
    never reused, checked per type.  A tree owns a copy of its source
    (node text slices it); freeing a tree drops its node handles.
    Parser/tree/node lifetimes are otherwise independent.

    Every function returns the sci status code as (part of) its
    result: [0] OK, [1] ERR_INVALID, [2] ERR_HANDLE, [3]
    ERR_NOT_FOUND, [5] ERR_NOMEM, [6] ERR_IO, [8] ERR_UNSUPPORTED,
    [9] ERR_TRUNCATED.  No exceptions cross this interface.

    Argument validation and out-slot clearing are NOT done here:
    they stay in [interp.ml], in sci's per-function order (see
    INTERP_WIRING.md).  This module is the thin typed skin over the
    C stub plus the two shared helpers ([valid_name], [copy_out])
    whose semantics must match sci byte for byte. *)

(** [1] iff the core library loaded (all batch-A symbols resolved);
    [0] when absent.  Grammar presence is not implied: a missing
    grammar surfaces later as ERR_NOT_FOUND from
    [parser_set_language]. *)
val available : unit -> int

(** [(status, handle)]; handle [0] on error.  No core ->
    ERR_UNSUPPORTED; core allocation failure -> ERR_IO. *)
val parser_new : unit -> int * int64

(** Unknown/stale/wrong-type handle -> ERR_HANDLE, even with no core
    loaded (registry-only check, as in sci). *)
val parser_free : int64 -> int

(** [parser_set_language parser name]: [name] must already satisfy
    [valid_name] (interp checks first; ERR_INVALID precedes
    ERR_UNSUPPORTED in sci).  Then, in order: no core ->
    ERR_UNSUPPORTED, bad parser -> ERR_HANDLE, grammar .so or
    [tree_sitter_<name>] symbol missing -> ERR_NOT_FOUND, grammar
    ABI outside 13..15 or core refusing the language ->
    ERR_UNSUPPORTED. *)
val parser_set_language : int64 -> string -> int

(** [(status, tree)]; tree [0] on error.  Source length must be
    <= 0xFFFFFFFF (interp checks).  No core -> ERR_UNSUPPORTED, bad
    parser -> ERR_HANDLE, core returning NULL (no language set,
    timeout, cancellation) -> ERR_INVALID.  The tree keeps its own
    copy of [src]; the caller may reuse its buffer immediately. *)
val parse : int64 -> string -> int * int64

(** Drops every node handle of this tree, then the tree and its
    source copy.  Unknown handle -> ERR_HANDLE. *)
val tree_free : int64 -> int

(** [(status, root_node)]; fresh node handle on each call (free it
    with [node_free], or let [tree_free] drop it). *)
val tree_root : int64 -> int * int64

(** [(status, sexp)]; [sexp] is [""] on error.  Handle is checked
    before any buffer validation: interp runs [copy_out] only on
    status OK, so a bad handle leaves the SA out_len slot untouched,
    exactly as sci. *)
val tree_sexp : int64 -> int * string

val node_free : int64 -> int

(** [(status, type_name)]; [""] on error.  Same copyOut contract as
    [tree_sexp]. *)
val node_type : int64 -> int * string

(** [(status, text)] sliced from the tree's source copy by the
    node's byte range.  Range outside the source -> ERR_IO. *)
val node_text : int64 -> int * string

(** [(status, start_byte, end_byte)]; zeros on error. *)
val node_byte_range : int64 -> int * int * int

(** [(status, count)]; [0] on error. *)
val node_child_count : int64 -> int * int

val node_named_child_count : int64 -> int * int

(** [node_child node index named]: absent child is [(0, 0L)], not an
    error.  [index] is the low 32 bits of the SA argument (u32 in
    sci); [named <> 0] selects named children only. *)
val node_child : int64 -> int -> int -> int * int64

(** Absent field is [(0, 0L)].  Field length 1..64 is validated by
    interp after out-slot clearing, before handle lookup (sci
    order); there is no charset restriction on field names. *)
val node_child_by_field : int64 -> string -> int * int64

(** Root's parent is [(0, 0L)]. *)
val node_parent : int64 -> int * int64

(** [(status, flag)] with flag [0]/[1]. *)
val node_is_named : int64 -> int * int

val node_is_missing : int64 -> int * int

val node_has_error : int64 -> int * int

(** [(status, row, column_bytes)]; both zero-based, column in
    bytes, as in sci. *)
val node_start_point : int64 -> int * int * int

val node_end_point : int64 -> int * int * int

(** Grammar/language name rule from sci: 1..64 chars, each
    [\[a-z0-9_\]].  Used for [parser_set_language] (batch A) and
    [query_new] (batch B).  Anything else is ERR_INVALID before the
    library is even probed -- this is also what keeps the name safe
    to splice into a .so path and symbol name. *)
val valid_name : string -> bool

(** sci [copyOut], split at the stub boundary: given the full [text]
    and the SA call's [(buf_ptr_is_null, cap)] plus a [write] thunk
    and the out_len slot, returns [(status, out_len_to_store)] where
    [out_len_to_store] is [None] when sci would not have written the
    slot.  Semantics, in sci's order:
    - out_len slot null -> ERR_INVALID, slot untouched (interp
      checks the slot pointer before calling; see wiring doc);
    - otherwise out_len := length text, always, even on failure
      below;
    - length > cap -> ERR_TRUNCATED (9), buffer untouched (even if
      the buffer pointer is null);
    - length > 0 and buffer null -> ERR_INVALID, out_len already
      stored;
    - else write the bytes, OK.  Empty text with null buffer and
      cap 0 is OK. *)
val copy_out :
  text:string ->
  buf_is_null:bool ->
  cap:int64 ->
  write:(string -> unit) ->
  int * int64 option
