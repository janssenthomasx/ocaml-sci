(** Stable public trap taxonomy for SA.

    Mirrors [sci/src/common/trap.zig]: trap names are the public
    identifiers, and the numeric codes come from the explicit
    [code] table below (1001..1063), never from enum ordinals.
    See [sci/docs/errorcode.md] and sala chapter 03_sa_asm/05. *)

type t =
  | Forbidden_syntax
  | Duplicate_def
  | Duplicate_label
  | Unsupported_type
  | Import_resolution_failed
  | Macro_recursion_limit
  | Fn_size_limit_exceeded
  | Register_redefinition
  | Unknown_register
  | Borrow_conflict
  | Use_after_move
  | Double_mutable_borrow
  | Read_write_conflict
  | Memory_leak
  | Capability_mismatch
  | Fallthrough_forbidden
  | Phi_state_conflict
  | Gas_exceeded
  | Arena_oom
  | Snapshot_version_mismatch
  | Illegal_unsafe_context
  | Ffi_ownership_violation
  | Unsupported_sys_intrinsic
  | Interior_ptr_escape
  | Const_mutation
  | Vtable_signature_mismatch
  | Stack_escape
  | Unauthorized_primitive
  | Upstream_sha_mismatch
  | Early_return_leak
  | Fallible_contract_mismatch
  | Invalid_atomic_ordering
  | Atomic_ordering_mismatch
  | Test_func_signature_mismatch
  | Db_capability_escalation
  | Db_memory_guard_violation
  | Db_blob_arena_oom
  | Db_concurrency_conflict
  | Db_schema_mismatch
  | Db_cursor_overflow
  | Db_column_type_mismatch
  | Db_query_hash_unknown
  | Db_blob_handle_invalid
  | Db_snapshot_corrupted
  | Db_duplicate_register
  | Db_forbidden_sql_string
  | Sax_state_leak
  | Sax_event_escape
  | Sax_render_outside_handler
  | Sax_invalid_interpolation
  | Sax_state_write_from_outside
  | Sax_unknown_tag
  | Sax_unknown_event
  | Machine_code_hash_mismatch
  | Blocked_risk_unconfirmed
  | Missing_tty_for_confirmation
  | Forbidden_global_config
  | Sum_hash_mismatch
  | Corrupted_signature
  | Gpu_subset_violation
  | Undefined_macro
  | Transfer_into_borrow
  | Transfer_into_immutable

val all : t list
val name : t -> string
val code : t -> int
val of_name : string -> t option
val explain : t -> string
(** One-paragraph explanation, used by [sa explain <code>]. *)

(** Structured diagnostic, mirroring the TrapReport schema of
    sci/docs/design.md section 4.4. *)
type report = {
  trap : t;
  file : string option;
  line : int;            (** expanded line *)
  source_line : int;     (** original .sa line *)
  upstream_file : string option;
  upstream_line : int;
  upstream_col : int;
  register : string option;
  registers : string list;
  func : string option;
  is_ffi_wrapper : bool option;
  expected_mask : int option;
  actual_mask : int option;
  message : string;
  hint : string option;
}

val make : t -> message:string -> ?file:string -> ?line:int ->
  ?source_line:int -> ?register:string -> ?registers:string list ->
  ?func:string -> ?is_ffi_wrapper:bool -> ?expected_mask:int ->
  ?actual_mask:int -> ?hint:string -> ?upstream_file:string ->
  ?upstream_line:int -> ?upstream_col:int -> unit -> report

val json_escape : string -> string

exception Trap_exn of report

val raise_report : report -> 'a
val trap_json : report -> string
val trap_human : report -> string
