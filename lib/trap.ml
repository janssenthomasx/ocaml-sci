(* Trap taxonomy: names and numeric codes are copied 1:1 from
   sci/src/common/trap.zig (trapName / trapCode).  Keep this table in
   sync with that file; tests assert the well-known anchors. *)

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

let all =
  [ Forbidden_syntax; Duplicate_def; Duplicate_label; Unsupported_type;
    Import_resolution_failed; Macro_recursion_limit; Fn_size_limit_exceeded;
    Register_redefinition; Unknown_register; Borrow_conflict; Use_after_move;
    Double_mutable_borrow; Read_write_conflict; Memory_leak;
    Capability_mismatch; Fallthrough_forbidden; Phi_state_conflict;
    Gas_exceeded; Arena_oom; Snapshot_version_mismatch;
    Illegal_unsafe_context; Ffi_ownership_violation;
    Unsupported_sys_intrinsic; Interior_ptr_escape; Const_mutation;
    Vtable_signature_mismatch; Stack_escape; Unauthorized_primitive;
    Upstream_sha_mismatch; Early_return_leak; Fallible_contract_mismatch;
    Invalid_atomic_ordering; Atomic_ordering_mismatch;
    Test_func_signature_mismatch; Db_capability_escalation;
    Db_memory_guard_violation; Db_blob_arena_oom; Db_concurrency_conflict;
    Db_schema_mismatch; Db_cursor_overflow; Db_column_type_mismatch;
    Db_query_hash_unknown; Db_blob_handle_invalid; Db_snapshot_corrupted;
    Db_duplicate_register; Db_forbidden_sql_string; Sax_state_leak;
    Sax_event_escape; Sax_render_outside_handler; Sax_invalid_interpolation;
    Sax_state_write_from_outside; Sax_unknown_tag; Sax_unknown_event;
    Machine_code_hash_mismatch; Blocked_risk_unconfirmed;
    Missing_tty_for_confirmation; Forbidden_global_config; Sum_hash_mismatch;
    Corrupted_signature; Gpu_subset_violation; Undefined_macro;
    Transfer_into_borrow; Transfer_into_immutable ]

let name = function
  | Forbidden_syntax -> "ForbiddenSyntax"
  | Duplicate_def -> "DuplicateDef"
  | Duplicate_label -> "DuplicateLabel"
  | Unsupported_type -> "UnsupportedType"
  | Import_resolution_failed -> "ImportResolutionFailed"
  | Macro_recursion_limit -> "MacroRecursionLimit"
  | Fn_size_limit_exceeded -> "FnSizeLimitExceeded"
  | Register_redefinition -> "RegisterRedefinition"
  | Unknown_register -> "UnknownRegister"
  | Borrow_conflict -> "BorrowConflict"
  | Use_after_move -> "UseAfterMove"
  | Double_mutable_borrow -> "DoubleMutableBorrow"
  | Read_write_conflict -> "ReadWriteConflict"
  | Memory_leak -> "MemoryLeak"
  | Capability_mismatch -> "CapabilityMismatch"
  | Fallthrough_forbidden -> "FallthroughForbidden"
  | Phi_state_conflict -> "PhiStateConflict"
  | Gas_exceeded -> "GasExceeded"
  | Arena_oom -> "ArenaOOM"
  | Snapshot_version_mismatch -> "SnapshotVersionMismatch"
  | Illegal_unsafe_context -> "IllegalUnsafeContext"
  | Ffi_ownership_violation -> "FfiOwnershipViolation"
  | Unsupported_sys_intrinsic -> "UnsupportedSysIntrinsic"
  | Interior_ptr_escape -> "InteriorPtrEscape"
  | Const_mutation -> "ConstMutation"
  | Vtable_signature_mismatch -> "VTableSignatureMismatch"
  | Stack_escape -> "StackEscape"
  | Unauthorized_primitive -> "UnauthorizedPrimitive"
  | Upstream_sha_mismatch -> "UpstreamShaMismatch"
  | Early_return_leak -> "EarlyReturnLeak"
  | Fallible_contract_mismatch -> "FallibleContractMismatch"
  | Invalid_atomic_ordering -> "InvalidAtomicOrdering"
  | Atomic_ordering_mismatch -> "AtomicOrderingMismatch"
  | Test_func_signature_mismatch -> "TestFuncSignatureMismatch"
  | Db_capability_escalation -> "DbCapabilityEscalation"
  | Db_memory_guard_violation -> "DbMemoryGuardViolation"
  | Db_blob_arena_oom -> "DbBlobArenaOOM"
  | Db_concurrency_conflict -> "DbConcurrencyConflict"
  | Db_schema_mismatch -> "DbSchemaMismatch"
  | Db_cursor_overflow -> "DbCursorOverflow"
  | Db_column_type_mismatch -> "DbColumnTypeMismatch"
  | Db_query_hash_unknown -> "DbQueryHashUnknown"
  | Db_blob_handle_invalid -> "DbBlobHandleInvalid"
  | Db_snapshot_corrupted -> "DbSnapshotCorrupted"
  | Db_duplicate_register -> "DbDuplicateRegister"
  | Db_forbidden_sql_string -> "DbForbiddenSqlString"
  | Sax_state_leak -> "SaxStateLeak"
  | Sax_event_escape -> "SaxEventEscape"
  | Sax_render_outside_handler -> "SaxRenderOutsideHandler"
  | Sax_invalid_interpolation -> "SaxInvalidInterpolation"
  | Sax_state_write_from_outside -> "SaxStateWriteFromOutside"
  | Sax_unknown_tag -> "SaxUnknownTag"
  | Sax_unknown_event -> "SaxUnknownEvent"
  | Machine_code_hash_mismatch -> "MachineCodeHashMismatch"
  | Blocked_risk_unconfirmed -> "BlockedRiskUnconfirmed"
  | Missing_tty_for_confirmation -> "MissingTtyForConfirmation"
  | Forbidden_global_config -> "ForbiddenGlobalConfig"
  | Sum_hash_mismatch -> "SumHashMismatch"
  | Corrupted_signature -> "CorruptedSignature"
  | Gpu_subset_violation -> "GpuSubsetViolation"
  | Undefined_macro -> "UndefinedMacro"
  | Transfer_into_borrow -> "TransferIntoBorrow"
  | Transfer_into_immutable -> "TransferIntoImmutable"

let code = function
  | Forbidden_syntax -> 1001
  | Duplicate_def -> 1002
  | Duplicate_label -> 1003
  | Unsupported_type -> 1004
  | Macro_recursion_limit -> 1005
  | Register_redefinition -> 1006
  | Unknown_register -> 1007
  | Borrow_conflict -> 1008
  | Use_after_move -> 1009
  | Double_mutable_borrow -> 1010
  | Read_write_conflict -> 1011
  | Memory_leak -> 1012
  | Capability_mismatch -> 1013
  | Fallthrough_forbidden -> 1014
  | Phi_state_conflict -> 1015
  | Gas_exceeded -> 1016
  | Arena_oom -> 1017
  | Snapshot_version_mismatch -> 1018
  | Illegal_unsafe_context -> 1019
  | Ffi_ownership_violation -> 1020
  | Unsupported_sys_intrinsic -> 1021
  | Interior_ptr_escape -> 1022
  | Const_mutation -> 1023
  | Vtable_signature_mismatch -> 1024
  | Stack_escape -> 1025
  | Early_return_leak -> 1026
  | Fallible_contract_mismatch -> 1027
  | Invalid_atomic_ordering -> 1028
  | Atomic_ordering_mismatch -> 1029
  | Test_func_signature_mismatch -> 1030
  | Db_capability_escalation -> 1031
  | Db_memory_guard_violation -> 1032
  | Db_blob_arena_oom -> 1033
  | Db_concurrency_conflict -> 1034
  | Db_schema_mismatch -> 1035
  | Db_cursor_overflow -> 1036
  | Db_column_type_mismatch -> 1037
  | Db_query_hash_unknown -> 1038
  | Db_blob_handle_invalid -> 1039
  | Db_snapshot_corrupted -> 1040
  | Db_duplicate_register -> 1041
  | Db_forbidden_sql_string -> 1042
  | Unauthorized_primitive -> 1043
  | Upstream_sha_mismatch -> 1044
  | Sax_state_leak -> 1045
  | Sax_event_escape -> 1046
  | Sax_render_outside_handler -> 1047
  | Sax_invalid_interpolation -> 1048
  | Sax_state_write_from_outside -> 1049
  | Import_resolution_failed -> 1050
  | Sax_unknown_tag -> 1051
  | Sax_unknown_event -> 1052
  | Machine_code_hash_mismatch -> 1053
  | Blocked_risk_unconfirmed -> 1054
  | Missing_tty_for_confirmation -> 1055
  | Forbidden_global_config -> 1056
  | Sum_hash_mismatch -> 1057
  | Corrupted_signature -> 1058
  | Gpu_subset_violation -> 1059
  | Undefined_macro -> 1060
  | Transfer_into_borrow -> 1061
  | Transfer_into_immutable -> 1062
  | Fn_size_limit_exceeded -> 1063

let of_name n =
  let rec go = function
    | [] -> None
    | t :: rest -> if name t = n then Some t else go rest
  in
  go all

let explain t =
  let n = name t in
  let body =
    match t with
    | Forbidden_syntax ->
        "SA is a flat language: blocks, if/else/while/for keywords, braces \
         and property chains (a.b.c) are forbidden. Express control flow \
         with labels plus jmp/br/br_null, and structs with #def offsets."
    | Duplicate_def -> "A #def constant was defined twice with different values."
    | Duplicate_label -> "A label name is defined twice in the same function."
    | Unsupported_type ->
        "A type name is not one of the 15 primitive SA types \
         (void i1 i8 i16 i32 i64 u8 u16 u32 u64 f32 f64 ptr blob_handle v128)."
    | Import_resolution_failed ->
        "An @import path could not be resolved relative to the importing \
         file, SA_PATH entries, or the sa_std search path."
    | Macro_recursion_limit ->
        "Macro expansion exceeded the recursion limit (a macro expanding \
         itself, directly or indirectly)."
    | Fn_size_limit_exceeded -> "A function body exceeds the fn-size guard limit."
    | Register_redefinition ->
        "A register name was bound again while its previous value is still \
         live. Release (!r) or move (^r) it first, or pick a fresh name."
    | Unknown_register ->
        "A register is used that was never defined in this function \
         (check for typos, and remember param names are registers)."
    | Borrow_conflict ->
        "The register is borrowed (locked) and cannot be moved, freed, or \
         mutably borrowed in this state. Release the live borrow first (!view)."
    | Use_after_move ->
        "The register was already moved (^), released (!), or consumed; it \
         no longer holds a live value. This is also the double-free trap."
    | Double_mutable_borrow ->
        "Two mutable (&mut) borrows of the same register overlap. Release \
         the first borrow before taking the next."
    | Read_write_conflict ->
        "A mutable (&mut) borrow was taken while a shared borrow is live, \
         or a store goes through a shared borrow. Release the shared borrow first."
    | Memory_leak ->
        "A register is still Active/BorrowView at return. SA never inserts \
         implicit drops: release every owned register with !r before return \
         (and return owned-heap pointers with a ^ return type)."
    | Capability_mismatch ->
        "A call argument's capability prefix does not match the callee \
         parameter: plain = by-value, &r = borrow, ^r = move, *r = raw \
         (ffi_wrapper only). Also fired for arg-count / type mismatches."
    | Fallthrough_forbidden ->
        "Every basic block must end with jmp, br, br_null, return, panic or \
         another terminator; falling through into the next label is forbidden."
    | Phi_state_conflict ->
        "All edges into a label must arrive with identical ownership masks \
         for every register. Release/move the differing registers on each \
         incoming path so the join states agree."
    | Gas_exceeded -> "Execution exceeded the configured gas budget."
    | Arena_oom -> "The compiler ran out of memory while flattening/verifying."
    | Snapshot_version_mismatch -> "A persisted snapshot has an incompatible version."
    | Illegal_unsafe_context ->
        "Raw pointer operations (*r raw cast, assume_safe, assume_borrow) \
         are only legal inside @ffi_wrapper functions (the airlock)."
    | Ffi_ownership_violation ->
        "An FFI borrow was moved (^) or freed (!). FFI borrows are views \
         into foreign memory; the owner elsewhere is responsible for freeing."
    | Unsupported_sys_intrinsic ->
        "The @sys_* intrinsic is not implemented by this backend/runtime."
    | Interior_ptr_escape ->
        "An interior pointer (ptr_add result) escaped its owner's lifetime."
    | Const_mutation ->
        "A store (or take) goes through a borrow of an @const global, which \
         is immutable. @const values are read-only."
    | Vtable_signature_mismatch -> "A vtable slot signature does not match its declaration."
    | Stack_escape ->
        "A stack_alloc address escapes the function (returned, stored into \
         heap memory, or moved out). Stack slots die at return."
    | Unauthorized_primitive ->
        "A @sys_* primitive is used without a matching grant in sa.mod / permissions."
    | Upstream_sha_mismatch -> "The upstream source hash does not match the pinned hash."
    | Early_return_leak ->
        "The ? operator early-returns on error, but other owned registers \
         are still live at that point and would leak. Release them (or \
         handle the error manually) before using ?."
    | Fallible_contract_mismatch ->
        "The ? operator was applied to a non-fallible value, or a fallible \
         function is called/used without ?. Fallible returns have type T!."
    | Invalid_atomic_ordering ->
        "Unknown atomic ordering word; expected relaxed|acquire|release|acq_rel|seq_cst."
    | Atomic_ordering_mismatch ->
        "Conflicting atomic orderings for the same address (e.g. cmpxchg \
         success/failure ordering pair that cannot happen-before)."
    | Test_func_signature_mismatch -> "An @test function has an invalid signature."
    | Undefined_macro -> "EXPAND names a macro that was never defined with [MACRO]."
    | Transfer_into_borrow -> "transfer target is a borrow view, not a live owned container."
    | Transfer_into_immutable -> "transfer target is an immutable binding."
    | _ -> "See sci/docs/errorcode.md for the full trap catalog."
  in
  Printf.sprintf "%s (SA-%d): %s" n (code t) body

type report = {
  trap : t;
  file : string option;
  line : int;
  source_line : int;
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

let make trap ~message ?file ?(line = 0) ?(source_line = 0) ?register
    ?(registers = []) ?func ?is_ffi_wrapper ?expected_mask ?actual_mask ?hint
    ?upstream_file ?(upstream_line = 0) ?(upstream_col = 0) () =
  { trap; file; line; source_line; upstream_file; upstream_line; upstream_col;
    register; registers; func; is_ffi_wrapper; expected_mask; actual_mask;
    message; hint }

exception Trap_exn of report

let raise_report r = raise (Trap_exn r)

let json_escape s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
       match c with
       | '"' -> Buffer.add_string b "\\\""
       | '\\' -> Buffer.add_string b "\\\\"
       | '\n' -> Buffer.add_string b "\\n"
       | '\r' -> Buffer.add_string b "\\r"
       | '\t' -> Buffer.add_string b "\\t"
       | c when Char.code c < 0x20 ->
           Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
       | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let opt_str = function None -> "null" | Some s -> "\"" ^ json_escape s ^ "\""
let opt_int = function None -> "null" | Some n -> string_of_int n
let opt_bool = function None -> "null" | Some b -> if b then "true" else "false"

let trap_json r =
  let regs =
    match r.registers with
    | [] -> (match r.register with None -> "[]" | Some x -> "[\"" ^ json_escape x ^ "\"]")
    | xs ->
        "[" ^ String.concat ", " (List.map (fun x -> "\"" ^ json_escape x ^ "\"") xs) ^ "]"
  in
  let upstream =
    match r.upstream_file with
    | None -> "null"
    | Some f ->
        Printf.sprintf "{\"file\":%s,\"line\":%d,\"col\":%d}"
          (opt_str (Some f)) r.upstream_line r.upstream_col
  in
  Printf.sprintf
    "{\"trap\":\"%s\",\"code\":%d,\"trap_code\":%d,\"file\":%s,\"line\":%d,\"source_line\":%d,\
     \"upstream_loc\":%s,\"register\":%s,\"registers\":%s,\"function\":%s,\
     \"is_ffi_wrapper\":%s,\"expected_mask\":%s,\"actual_mask\":%s,\
     \"message\":\"%s\",\"hint\":%s}"
    (name r.trap) (code r.trap) (code r.trap) (opt_str r.file) r.line r.source_line upstream
    (opt_str r.register) regs (opt_str r.func) (opt_bool r.is_ffi_wrapper)
    (opt_int r.expected_mask) (opt_int r.actual_mask)
    (json_escape r.message) (opt_str r.hint)

let trap_human r =
  let loc =
    match r.file with
    | Some f when r.source_line > 0 -> Printf.sprintf "%s:%d" f r.source_line
    | Some f -> f
    | None -> Printf.sprintf "<line %d>" r.source_line
  in
  let reg =
    match r.register with Some x -> Printf.sprintf " [%s]" x | None -> ""
  in
  let hint = match r.hint with Some h -> "\n  hint: " ^ h | None -> "" in
  Printf.sprintf "error[%s-%d]: %s: %s%s%s" (name r.trap) (code r.trap) loc
    r.message reg hint
