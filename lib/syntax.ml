type param = { pname : string; pty : Sa_types.prim_type; pcap : Sa_types.cap; pnominal : string option }

(* fails effect kinds (cap-contract unit 3, muse 84953): closed set,
   bitmask like cap_fs/cap_net.  Signature spelling [fails io,net],
   empty set [fails none]. *)
let fails_io_bit = 1
let fails_net_bit = 2
let fails_oom_bit = 4
let fails_parse_bit = 8
let fails_arith_bit = 16
let fails_unknown_bit = 32
let fails_all =
  fails_io_bit lor fails_net_bit lor fails_oom_bit lor fails_parse_bit
  lor fails_arith_bit lor fails_unknown_bit

let fails_kind_bits =
  [ ("io", fails_io_bit); ("net", fails_net_bit); ("oom", fails_oom_bit);
    ("parse", fails_parse_bit); ("arith", fails_arith_bit);
    ("unknown", fails_unknown_bit) ]

let fails_mask_names mask =
  let parts =
    List.filter_map
      (fun (n, b) -> if mask land b <> 0 then Some n else None)
      fails_kind_bits
  in
  match parts with [] -> "none" | _ -> String.concat "+" parts

let fails_mask_csv mask =
  let parts =
    List.filter_map
      (fun (n, b) -> if mask land b <> 0 then Some n else None)
      fails_kind_bits
  in
  match parts with [] -> "none" | _ -> String.concat "," parts

type func_sig = {
  fid : int;
  fname : string;
  params : param list;
  fkind : Sa_types.func_kind;
  return_cap : Sa_types.cap option;
  return_ty : Sa_types.prim_type;
  return_nominal : string option;
  return_fallible : bool;
  fails_declared : int option; (* [fails io,net] clause; None = legacy *)
  entry : int;
  is_variadic : bool;
  ignored : bool;
  should_panic : bool;
}

open Sa_types

let is_ffi_wrapper s = s.fkind = Ffi_wrapper
let is_extern s = s.fkind = External
let is_export_decl s = s.fkind = Exported_decl
let is_test s = s.fkind = Test_func
(* bodiless declarations: @extern (bare) and colon-less @export
   (cross-unit, sa_f_ references) *)
let has_body s = s.fkind <> External && s.fkind <> Exported_decl

let write_header s =
  let b = Buffer.create 64 in
  Buffer.add_string b (func_kind_prefix s.fkind);
  (if s.fkind = Test_func then begin
     if s.ignored then Buffer.add_string b "ignored ";
     if s.should_panic then Buffer.add_string b "should_panic "
   end);
  Buffer.add_string b s.fname;
  Buffer.add_char b '(';
  let first = ref true in
  List.iter
    (fun p ->
       if not !first then Buffer.add_string b ", ";
       first := false;
       Buffer.add_string b (cap_text p.pcap);
       Buffer.add_string b p.pname;
       Buffer.add_string b ": ";
       (match p.pnominal with
        | Some nm ->
            Buffer.add_string b nm;
            Buffer.add_char b '(';
            Buffer.add_string b (prim_type_name p.pty);
            Buffer.add_char b ')'
        | None -> Buffer.add_string b (prim_type_name p.pty)))
    s.params;
  if s.is_variadic then begin
    if s.params <> [] then Buffer.add_string b ", ";
    Buffer.add_string b "..."
  end;
  Buffer.add_char b ')';
  if s.return_ty <> Void || s.return_cap <> None then begin
    Buffer.add_string b " -> ";
    (match s.return_cap with Some c -> Buffer.add_string b (cap_text c) | None -> ());
    (match s.return_nominal with
     | Some nm ->
         Buffer.add_string b nm;
         Buffer.add_char b '(';
         Buffer.add_string b (prim_type_name s.return_ty);
         Buffer.add_char b ')'
     | None -> Buffer.add_string b (prim_type_name s.return_ty));
    if s.return_fallible then Buffer.add_char b '!'
  end;
  (match s.fails_declared with
   | Some mask ->
       Buffer.add_string b " fails ";
       Buffer.add_string b (fails_mask_csv mask)
   | None -> ());
  if has_body s then Buffer.add_char b ':';
  Buffer.contents b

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

let inst_kind_list =
  [ Alloc; Stack_alloc; Load; Store; Atomic_load; Atomic_store; Cmpxchg;
    Atomic_rmw; Fence; Borrow; Move_; Release; Assign; Op; Ptr_add; Jmp; Br;
    Br_null; Call; Call_indirect; Try_; Early_return; Panic; Panic_msg;
    Return; Take; Func_decl; Ffi_wrapper_decl; Extern_decl; Export_decl;
    Test_decl; Label; Raw_cast; Assume_safe; Assume_borrow; Native;
    Va_start; Va_arg; Va_end; Gpu_decl; Transfer; Memcpy; Memset; Memmove;
    Arena_alloc ]

let inst_kind_tag k =
  let rec go i = function
    | [] -> failwith "inst_kind_tag"
    | x :: r -> if x = k then i else go (i + 1) r
  in
  go 0 inst_kind_list

let inst_kind_of_tag n =
  if n < 0 || n >= List.length inst_kind_list then None
  else Some (List.nth inst_kind_list n)

let inst_kind_name = function
  | Alloc -> "alloc" | Stack_alloc -> "stack_alloc" | Load -> "load"
  | Store -> "store" | Atomic_load -> "atomic_load"
  | Atomic_store -> "atomic_store" | Cmpxchg -> "cmpxchg"
  | Atomic_rmw -> "atomic_rmw" | Fence -> "fence" | Borrow -> "borrow"
  | Move_ -> "move" | Release -> "release" | Assign -> "assign" | Op -> "op"
  | Ptr_add -> "ptr_add" | Jmp -> "jmp" | Br -> "br" | Br_null -> "br_null"
  | Call -> "call" | Call_indirect -> "call_indirect" | Try_ -> "try"
  | Early_return -> "early_return" | Panic -> "panic"
  | Panic_msg -> "panic_msg" | Return -> "return" | Take -> "take"
  | Func_decl -> "func_decl" | Ffi_wrapper_decl -> "ffi_wrapper_decl"
  | Extern_decl -> "extern_decl" | Export_decl -> "export_decl"
  | Test_decl -> "test_decl" | Label -> "label" | Raw_cast -> "raw_cast"
  | Assume_safe -> "assume_safe" | Assume_borrow -> "assume_borrow"
  | Native -> "native" | Va_start -> "va_start" | Va_arg -> "va_arg"
  | Va_end -> "va_end" | Gpu_decl -> "gpu_decl" | Transfer -> "transfer"
  | Memcpy -> "memcpy" | Memset -> "memset" | Memmove -> "memmove"
  | Arena_alloc -> "arena_alloc"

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

let op_kind_list =
  [ Op_add; Op_sub; Op_mul; Op_sdiv; Op_udiv; Op_srem; Op_urem; Op_neg;
    Op_and; Op_or; Op_xor; Op_shl; Op_lshr; Op_ashr; Op_not; Op_eq; Op_ne;
    Op_slt; Op_sle; Op_sgt; Op_sge; Op_ult; Op_ule; Op_ugt; Op_uge; Op_div;
    Op_rem; Op_gt; Op_lt; Op_shr; Op_fadd; Op_fsub; Op_fmul; Op_fdiv;
    Op_fneg; Op_fcmp_eq; Op_fcmp_ne; Op_fcmp_lt; Op_fcmp_le; Op_fcmp_gt;
    Op_fcmp_ge; Op_trunc; Op_zext; Op_sext; Op_fptosi; Op_sitofp; Op_uitofp;
    Op_fptrunc; Op_fpext; Op_bitcast; Op_add_v128; Op_sub_v128; Op_mul_v128;
    Op_shuffle_v128; Op_extract_lane; Op_insert_lane; Op_ctsel; Op_ctsel_mask ]

let op_kind_tag k =
  let rec go i = function
    | [] -> failwith "op_kind_tag"
    | x :: r -> if x = k then i else go (i + 1) r
  in
  go 0 op_kind_list

let op_kind_of_tag n =
  if n < 0 || n >= List.length op_kind_list then None
  else Some (List.nth op_kind_list n)

let op_kind_name = function
  | Op_add -> "add" | Op_sub -> "sub" | Op_mul -> "mul" | Op_sdiv -> "sdiv"
  | Op_udiv -> "udiv" | Op_srem -> "srem" | Op_urem -> "urem" | Op_neg -> "neg"
  | Op_and -> "and" | Op_or -> "or" | Op_xor -> "xor" | Op_shl -> "shl"
  | Op_lshr -> "lshr" | Op_ashr -> "ashr" | Op_not -> "not" | Op_eq -> "eq"
  | Op_ne -> "ne" | Op_slt -> "slt" | Op_sle -> "sle" | Op_sgt -> "sgt"
  | Op_sge -> "sge" | Op_ult -> "ult" | Op_ule -> "ule" | Op_ugt -> "ugt"
  | Op_uge -> "uge" | Op_div -> "div" | Op_rem -> "rem" | Op_gt -> "gt"
  | Op_lt -> "lt" | Op_shr -> "shr" | Op_fadd -> "fadd" | Op_fsub -> "fsub"
  | Op_fmul -> "fmul" | Op_fdiv -> "fdiv" | Op_fneg -> "fneg"
  | Op_fcmp_eq -> "fcmp_eq" | Op_fcmp_ne -> "fcmp_ne"
  | Op_fcmp_lt -> "fcmp_lt" | Op_fcmp_le -> "fcmp_le"
  | Op_fcmp_gt -> "fcmp_gt" | Op_fcmp_ge -> "fcmp_ge" | Op_trunc -> "trunc"
  | Op_zext -> "zext" | Op_sext -> "sext" | Op_fptosi -> "fptosi"
  | Op_sitofp -> "sitofp" | Op_uitofp -> "uitofp" | Op_fptrunc -> "fptrunc"
  | Op_fpext -> "fpext" | Op_bitcast -> "bitcast" | Op_add_v128 -> "add_v128"
  | Op_sub_v128 -> "sub_v128" | Op_mul_v128 -> "mul_v128"
  | Op_shuffle_v128 -> "shuffle_v128" | Op_extract_lane -> "extract_lane"
  | Op_insert_lane -> "insert_lane"
  | Op_ctsel -> "ctsel"
  | Op_ctsel_mask -> "ctsel_mask"

let op_kind_tbl : (string, op_kind) Hashtbl.t =
  let t = Hashtbl.create 64 in
  List.iter (fun k -> Hashtbl.replace t (op_kind_name k) k) op_kind_list;
  t

let parse_op_kind s = Hashtbl.find_opt op_kind_tbl s

let op_is_unary = function
  | Op_neg | Op_not | Op_fneg | Op_zext | Op_sext | Op_trunc | Op_fptosi
  | Op_sitofp | Op_uitofp | Op_fptrunc | Op_fpext | Op_bitcast -> true
  | _ -> false

let op_is_ternary = function
  | Op_shuffle_v128 | Op_insert_lane | Op_ctsel | Op_ctsel_mask -> true
  | _ -> false

let op_is_binary k = not (op_is_unary k || op_is_ternary k)

let op_is_float = function
  | Op_fadd | Op_fsub | Op_fmul | Op_fdiv | Op_fneg | Op_fcmp_eq
  | Op_fcmp_ne | Op_fcmp_lt | Op_fcmp_le | Op_fcmp_gt | Op_fcmp_ge
  | Op_fptosi | Op_sitofp | Op_uitofp | Op_fptrunc | Op_fpext -> true
  | _ -> false

let op_is_compare = function
  | Op_eq | Op_ne | Op_slt | Op_sle | Op_sgt | Op_sge | Op_ult | Op_ule
  | Op_ugt | Op_uge | Op_gt | Op_lt | Op_fcmp_eq | Op_fcmp_ne | Op_fcmp_lt
  | Op_fcmp_le | Op_fcmp_gt | Op_fcmp_ge -> true
  | _ -> false

let op_is_conversion = function
  | Op_trunc | Op_zext | Op_sext | Op_fptosi | Op_sitofp | Op_uitofp
  | Op_fptrunc | Op_fpext | Op_bitcast -> true
  | _ -> false

type body =
  | Alloc of { dst : string; size : value; stack : bool; arena : bool; nozero : bool }
  | Load of { dst : string; base : string; offset : int64; ty : prim_type; is_take : bool }
  | Store of { base : string; offset : int64; value : value; ty : prim_type option; move : bool }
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

let kind_tag (b : body) : inst_kind_tag =
  match b with
  | Alloc { arena = true; _ } -> Arena_alloc
  | Alloc { stack = false; _ } -> Alloc
  | Alloc { stack = true; _ } -> Stack_alloc
  | Load { is_take = false; dst = _; base = _; offset = _; ty = _ } -> Load
  | Load { is_take = true; dst = _; base = _; offset = _; ty = _ } -> Take
  | Store _ -> Store
  | Atomic_load _ -> Atomic_load
  | Atomic_store _ -> Atomic_store
  | Cmpxchg _ -> Cmpxchg
  | Atomic_rmw _ -> Atomic_rmw
  | Fence _ -> Fence
  | Borrow _ -> Borrow
  | Move_inst _ -> Move_
  | Release _ -> Release
  | Assign _ -> Assign
  | Op _ -> Op
  | Ptr_add _ -> Ptr_add
  | Jmp _ -> Jmp
  | Br _ -> Br
  | Br_null _ -> Br_null
  | Call _ -> Call
  | Call_indirect _ -> Call_indirect
  | Try_op _ -> Try_
  | Try_bare _ -> Try_
  | Early_return -> Early_return
  | Panic _ -> Panic
  | Panic_msg _ -> Panic_msg
  | Return _ -> Return
  | Raw_cast _ -> Raw_cast
  | Assume_safe _ -> Assume_safe
  | Assume_borrow _ -> Assume_borrow
  | Assume_cap _ -> Assume_safe
  | Assert_cap _ -> Assume_safe
  | Register_contract _ -> Assume_safe
  | Assume_pred _ -> Assume_safe
  | Assert_pred _ -> Assume_safe
  | Handle_fails _ -> Assume_safe
  | Transfer _ -> Transfer
  | Memcpy _ -> Memcpy
  | Memset _ -> Memset
  | Memmove _ -> Memmove
  | Rdtsc _ -> Native
  | Va_op { what; operands = _ } ->
      (match what with "va_start" -> Va_start | "va_arg" -> Va_arg | _ -> Va_end)
  | Label _ -> Label
  | Native _ -> Native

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
  cbytes : string;
  crepeat_count : int option;
  crepeat_byte : int option;
  vtable_slots : (string * string) list;
  const_source_line : int;
  const_expanded_line : int;
}

type module_ = { sigs : func_sig list; consts : const_decl list; insts : instruction array }

(* Name indexes for the most recent module (modules are immutable;
   referee/emit/interp all query the same module in sequence).
   First definition wins, matching the old linear scan. *)
let sig_index_cache :
    (module_ * (string, func_sig) Hashtbl.t * (string, const_decl) Hashtbl.t
     * int array)
    option ref =
  ref None

let module_indexes m =
  match !sig_index_cache with
  | Some (m', sigs, consts, entries) when m' == m -> (sigs, consts, entries)
  | _ ->
      let sigs = Hashtbl.create 64 in
      List.iter
        (fun s -> if not (Hashtbl.mem sigs s.fname) then Hashtbl.add sigs s.fname s)
        m.sigs;
      let consts = Hashtbl.create 64 in
      List.iter
        (fun c -> if not (Hashtbl.mem consts c.cname) then Hashtbl.add consts c.cname c)
        m.consts;
      (* sorted entry points for func_range binary search: the old
         per-call linear fold over all sigs was O(sigs) and is hit
         per function in verify/emit and twice per inline site, so
         chunks with a large prelude signature table paid
         O(functions * sigs) (komodo backend profile, 64479) *)
      let entries = Array.of_list (List.map (fun s -> s.entry) m.sigs) in
      Array.sort compare entries;
      sig_index_cache := Some (m, sigs, consts, entries);
      (sigs, consts, entries)

let find_sig m name =
  let (sigs, _, _) = module_indexes m in
  Hashtbl.find_opt sigs name

let find_const m name =
  let (_, consts, _) = module_indexes m in
  Hashtbl.find_opt consts name

let func_range m s =
  if not (has_body s) then (s.entry, s.entry)
  else begin
    let (_, _, entries) = module_indexes m in
    (* first entry strictly greater than s.entry (upper bound) *)
    let lo = ref 0 and hi = ref (Array.length entries) in
    while !lo < !hi do
      let mid = (!lo + !hi) / 2 in
      if entries.(mid) <= s.entry then lo := mid + 1 else hi := mid
    done;
    let next =
      if !lo < Array.length entries then min entries.(!lo) (Array.length m.insts)
      else Array.length m.insts
    in
    (s.entry, next)
  end

let value_text = function
  | Reg r -> r
  | Const_ref r -> "&" ^ r
  | Imm n -> Int64.to_string n
  | Imm_u n -> Int64.to_string n
  | Float_lit f -> string_of_float f
  | Text_lit t -> t

let is_terminator = function
  | Jmp _ | Br _ | Br_null _ | Return _ | Panic _ | Panic_msg _ | Early_return
  -> true
  | _ -> false
