(** The flat IR of SA ("zero AST").

    Where sci stores every instruction as a kind byte plus four
    loosely-typed operand slots ([src/common/instruction.zig]), the
    OCaml refactor uses one sum type per syntactic form.  The SAB
    layer is the single place that translates between the two
    representations (see [docs/SAB_LAYOUT.md] in the repo).

    Invariants of a well-formed [module]:
    - [insts] is the flat instruction stream; declaration markers
      are NOT instructions, function signatures live in [sigs];
    - each sig's [entry] is the index of its first body instruction;
      function bodies run from [entry] to the next sig's entry
      (externs have empty bodies);
    - labels are [Label] instructions inside the stream. *)

open Sa_types

type param = {
  pname : string;
  pty : prim_type;
  pcap : cap;
  pnominal : string option;
}

type func_sig = {
  fid : int;
  fname : string;
  params : param list;
  fkind : func_kind;
  return_cap : cap option;
  return_ty : prim_type;
  return_nominal : string option;
  return_fallible : bool;
  fails_declared : int option;
  entry : int;
  is_variadic : bool;
  ignored : bool;
  should_panic : bool;
}

val fails_io_bit : int
val fails_net_bit : int
val fails_oom_bit : int
val fails_parse_bit : int
val fails_arith_bit : int
val fails_unknown_bit : int
val fails_all : int
val fails_kind_bits : (string * int) list
val fails_mask_names : int -> string
val fails_mask_csv : int -> string

val is_ffi_wrapper : func_sig -> bool
val is_extern : func_sig -> bool
val is_export_decl : func_sig -> bool
val is_test : func_sig -> bool
val has_body : func_sig -> bool
val write_header : func_sig -> string
(** Render the canonical SA header line for a signature. *)

(** Right-hand operand values.  [Const_ref] is a borrow/read of an
    [@const] global by name; in text it appears as [&NAME] or bare
    [NAME] in call-argument position. *)
type value =
  | Reg of string
  | Const_ref of string
  | Imm of int64
  | Imm_u of int64
  | Float_lit of float
  | Text_lit of string

type call_arg = { acap : cap; aval : value }

type inst_kind_tag =
  | Alloc | Stack_alloc | Load | Store | Atomic_load | Atomic_store
  | Cmpxchg | Atomic_rmw | Fence | Borrow | Move_ | Release | Assign
  | Op | Ptr_add | Jmp | Br | Br_null | Call | Call_indirect | Try_
  | Early_return | Panic | Panic_msg | Return | Take | Func_decl
  | Ffi_wrapper_decl | Extern_decl | Export_decl | Test_decl | Label
  | Raw_cast | Assume_safe | Assume_borrow | Native | Va_start | Va_arg
  | Va_end | Gpu_decl | Transfer | Memcpy | Memset | Memmove | Arena_alloc

val inst_kind_tag : inst_kind_tag -> int
val inst_kind_of_tag : int -> inst_kind_tag option
val inst_kind_name : inst_kind_tag -> string

(** Integer/float/SIMD operator kinds.  Order matches OpKind in
    instruction.zig (the SAB op_kind byte); aliases div/rem/gt/lt/shr
    are kept for compatibility with existing demos. *)
type op_kind =
  | Op_add | Op_sub | Op_mul | Op_sdiv | Op_udiv | Op_srem | Op_urem
  | Op_neg | Op_and | Op_or | Op_xor | Op_shl | Op_lshr | Op_ashr | Op_not
  | Op_eq | Op_ne | Op_slt | Op_sle | Op_sgt | Op_sge | Op_ult | Op_ule
  | Op_ugt | Op_uge | Op_div | Op_rem | Op_gt | Op_lt | Op_shr
  | Op_fadd | Op_fsub | Op_fmul | Op_fdiv | Op_fneg | Op_fcmp_eq
  | Op_fcmp_ne | Op_fcmp_lt | Op_fcmp_le | Op_fcmp_gt | Op_fcmp_ge
  | Op_trunc | Op_zext | Op_sext | Op_fptosi | Op_sitofp | Op_uitofp
  | Op_fptrunc | Op_fpext | Op_bitcast | Op_add_v128 | Op_sub_v128
  | Op_mul_v128 | Op_shuffle_v128 | Op_extract_lane | Op_insert_lane
  | Op_ctsel | Op_ctsel_mask

val op_kind_tag : op_kind -> int
val op_kind_of_tag : int -> op_kind option
val op_kind_name : op_kind -> string
val parse_op_kind : string -> op_kind option
val op_is_unary : op_kind -> bool
val op_is_binary : op_kind -> bool
val op_is_ternary : op_kind -> bool
val op_is_float : op_kind -> bool
val op_is_compare : op_kind -> bool
val op_is_conversion : op_kind -> bool

type body =
  | Alloc of { dst : string; size : value; stack : bool; arena : bool; nozero : bool }
  | Load of { dst : string; base : string; offset : int64; ty : prim_type; is_take : bool }
  | Store of { base : string; offset : int64; value : value; ty : prim_type option ; move : bool }
  | Atomic_load of { dst : string; base : string; offset : int64; ty : prim_type; ordering : atomic_ordering }
  | Atomic_store of { base : string; offset : int64; value : value; ordering : atomic_ordering; ty : prim_type option; move : bool }
  | Cmpxchg of { dst : string; ok : string option; base : string; offset : int64;
                 expected : value; new_value : value; ty : prim_type option;
                 succ_ordering : atomic_ordering option; fail_ordering : atomic_ordering option }
  | Atomic_rmw of { dst : string; base : string; offset : int64; value : value;
                    rmw_op : atomic_rmw_op; ordering : atomic_ordering; ty : prim_type option }
  | Fence of atomic_ordering option
  | Borrow of { dst : string; src : string; mut : bool }
  | Move_inst of string
  | Release of string
  | Assign of { dst : string; src : value }
  | Op of { dst : string; op : op_kind; a : value; b : value option;
            c : value option; target_ty : prim_type option }
  | Ptr_add of { dst : string; base : string; off : value }
  | Jmp of string
  | Br of { cond : string; then_label : string; else_label : string }
  | Br_null of { reg : string; null_label : string; notnull_label : string }
  | Call of { dst : string option; func : string; args : call_arg list }
  | Call_indirect of { dst : string option; fn : value; args : call_arg list; carried_sig : string option }
  | Try_op of { dst : string; src : string }
  | Try_bare of string
  | Early_return
  | Panic of value
  | Panic_msg of { code : value; msg : value option; len : value option }
  | Return of value option
  | Raw_cast of { dst : string; src : string }
  | Assume_safe of { dst : string; src : string }
  | Assume_borrow of { dst : string; src : string; mut : bool }
  | Assume_cap of { cap : string; source : string }
  | Assert_cap of { cap : string }
  | Register_contract of { id : string; kind : string; line : int }
  | Assume_pred of { reg : string; op : string; bound : value; source : string }
  | Assert_pred of { reg : string; op : string; bound : value }
  | Handle_fails of { mask : int; source : string }
  | Transfer of { container : string; value_reg : string }
  | Memcpy of { dst : value; src : value; n : value }
  | Memset of { dst : value; val_byte : value; n : value }
  | Memmove of { dst : value; src : value; n : value }
  | Va_op of { what : string; operands : string list }
  | Rdtsc of string
  | Label of string
  | Native of string

val kind_tag : body -> inst_kind_tag

type upstream_loc = { ufile : string; uline : int; ucol : int }

type instruction = {
  body : body;
  source_line : int;
  expanded_line : int;
  upstream : upstream_loc option;
  origin_file : string;
  raw_text : string;
  from_macro : bool;
}

type const_kind = Utf8 | Hex | Repeat | VTable | Struct_

type const_decl = {
  cname : string;
  literal_text : string;
  ckind : const_kind;
  cbytes : string;              (* raw bytes, escapes decoded *)
  crepeat_count : int option;
  crepeat_byte : int option;
  vtable_slots : (string * string) list;  (* (slot name, function name) *)
  const_source_line : int;
  const_expanded_line : int;
}

type module_ = {
  sigs : func_sig list;
  consts : const_decl list;
  insts : instruction array;
}

val find_sig : module_ -> string -> func_sig option
val find_const : module_ -> string -> const_decl option
val func_range : module_ -> func_sig -> int * int
(** [entry, end) instruction index range of a function body. *)

val value_text : value -> string
val is_terminator : body -> bool
