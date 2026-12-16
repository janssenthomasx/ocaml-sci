(* sa_ts_* batches A+B: thin typed skin over ts_stubs.c (dlopen
   libtree-sitter + grammars), mirroring sci sa_tree_sitter.zig.
   See ts.mli for the contract and INTERP_WIRING.md for how interp
   validates arguments / clears out slots in sci's order before
   calling in here. *)

external available : unit -> int = "sa_ts_available_c"
external parser_new : unit -> int * int64 = "sa_ts_parser_new_c"
external parser_free : int64 -> int = "sa_ts_parser_free_c"

external parser_set_language : int64 -> string -> int
  = "sa_ts_parser_set_language_c"

external parse : int64 -> string -> int * int64 = "sa_ts_parse_c"
external tree_free : int64 -> int = "sa_ts_tree_free_c"
external tree_root : int64 -> int * int64 = "sa_ts_tree_root_c"
external tree_sexp : int64 -> int * string = "sa_ts_tree_sexp_c"
external node_free : int64 -> int = "sa_ts_node_free_c"
external node_type : int64 -> int * string = "sa_ts_node_type_c"
external node_text : int64 -> int * string = "sa_ts_node_text_c"

external node_byte_range : int64 -> int * int * int
  = "sa_ts_node_byte_range_c"

external node_child_count : int64 -> int * int
  = "sa_ts_node_child_count_c"

external node_named_child_count : int64 -> int * int
  = "sa_ts_node_named_child_count_c"

external node_child : int64 -> int -> int -> int * int64
  = "sa_ts_node_child_c"

external node_child_by_field : int64 -> string -> int * int64
  = "sa_ts_node_child_by_field_c"

external node_parent : int64 -> int * int64 = "sa_ts_node_parent_c"
external node_is_named : int64 -> int * int = "sa_ts_node_is_named_c"

external node_is_missing : int64 -> int * int
  = "sa_ts_node_is_missing_c"

external node_has_error : int64 -> int * int = "sa_ts_node_has_error_c"

external node_start_point : int64 -> int * int * int
  = "sa_ts_node_start_point_c"

external node_end_point : int64 -> int * int * int
  = "sa_ts_node_end_point_c"

(* Batch B: query ten + incremental two.  u32 results (counts,
   err offset/kind, pattern/capture indices) ride in OCaml ints as
   their signed reinterpretation, like batch A's counts; interp
   stores them back with U32 mem_stores, restoring the exact bits.
   u32 arguments (capture index, edit fields) are the low 32 bits
   of the SA argument, like node_child's index. *)

external query_new : string -> string -> int * int64 * int * int
  = "sa_ts_query_new_c"

external query_free : int64 -> int = "sa_ts_query_free_c"

external query_pattern_count : int64 -> int * int
  = "sa_ts_query_pattern_count_c"

external query_capture_count : int64 -> int * int
  = "sa_ts_query_capture_count_c"

external query_capture_name : int64 -> int -> int * string
  = "sa_ts_query_capture_name_c"

external query_cursor_new : unit -> int * int64
  = "sa_ts_query_cursor_new_c"

external query_cursor_free : int64 -> int = "sa_ts_query_cursor_free_c"

external query_exec : int64 -> int64 -> int64 -> int
  = "sa_ts_query_exec_c"

external query_next_match : int64 -> int * int * int * int
  = "sa_ts_query_next_match_c"

external query_match_capture : int64 -> int -> int * int64 * int
  = "sa_ts_query_match_capture_c"

(* Ten arguments: bytecode + native entry points, in that order. *)
external tree_edit :
  int64 -> int -> int -> int -> int -> int -> int -> int -> int -> int
  -> int = "sa_ts_tree_edit_bytecode" "sa_ts_tree_edit_c"

external parse_incremental : int64 -> int64 -> string -> int * int64
  = "sa_ts_parse_incremental_c"

let valid_name s =
  let n = String.length s in
  n >= 1 && n <= 64
  && String.for_all
       (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '_')
       s

(* sci copyOut (see ts.mli).  cap is the raw SA u64: compare
   unsigned so a huge cap does not wrap negative. *)
let copy_out ~text ~buf_is_null ~cap ~write =
  let len = String.length text in
  let len64 = Int64.of_int len in
  if Int64.unsigned_compare len64 cap > 0 then (9, Some len64)
  else if len > 0 && buf_is_null then (1, Some len64)
  else begin
    if len > 0 then write text;
    (0, Some len64)
  end
