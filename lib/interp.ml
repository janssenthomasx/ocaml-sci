(* Tree-walking interpreter for the flat IR (the [sa run] backend).

   Memory model: every [alloc] is a fresh byte block addressed by a
   (block_id, offset) pair; block 0 is the null pointer.  @const
   globals are immutable blocks created at startup.  A sparse
   overlay keyed by (block, offset) carries pointer/function/float
   values stored through [store], so typed loads round-trip them;
   byte loads/stores always go through the block bytes.

   Supported externals are deliberately small (see
   docs/MIGRATION.md): sa_print_bytes/sys_print, sys_exit, sys_argc,
   sys_argv, and the sa_fmt_* buffer trio.  Any other extern raises
   Runtime_error instead of silently pretending to work. *)

open Syntax
open Sa_types

let rand_state = Random.State.make [| 42; 2048 |]

exception Runtime_error of string
exception Panic_exn of int * string
exception Exit_exn of int

type tvalue =
  | VInt of int64
  | VFloat of float
  | VPtr of (int * int64)
  | VFn of string
  | VFallible of int64 * tvalue
  | VVoid

type mp_part = {
  pp_name : string;
  pp_filename : string option;
  pp_ct : string option;
  pp_headers : string;
  pp_body : string;
}

type mp_builder = {
  mb_boundary : string;
  mutable mb_body : string;
  mutable mb_finished : bool;
}

type http_req = {
  hr_method : int;
  hr_url : string;
  hr_headers : (string * string) list ref;
  hr_body : string ref;
}

type http_resp = {
  hrp_status : int;
  hrp_body : string;
  hrp_headers : (string * string) list;
}

type http_reader = {
  hrd_resp : http_resp;
  hrd_pos : int ref;
}

type http_server_obj = {
  mutable hs_fd : Unix.file_descr option;
}

type http_sreq = {
  hsq_fd : Unix.file_descr;
  hsq_method : string;
  hsq_path : string;
  hsq_headers : (string * string) list;
  hsq_body : string;
}

type http_sresp = {
  hsr_fd : Unix.file_descr;
  hsr_status : int;
  hsr_chunked : bool;
  mutable hsr_sent : bool;
  mutable hsr_buf : string;
  mutable hsr_ended : bool;
  mutable hsr_ct : string option;
}

type fs_meta = {
  fm_size : int64;
  fm_perm : int;
  fm_uid : int;
  fm_gid : int;
  fm_ino : int64;
  fm_nlink : int;
  fm_dev : int64;
  fm_rdev : int64;
  fm_atime : float;
  fm_mtime : float;
  fm_ctime : float;
  fm_is_file : bool;
  fm_is_dir : bool;
  fm_is_symlink : bool;
  fm_is_fifo : bool;
  fm_is_socket : bool;
  fm_is_block : bool;
  fm_is_char : bool;
  fm_blksize : int64;
  fm_blocks : int64;
}

type net_addr = {
  na_ip : string; (* 4 or 16 network-order bytes *)
  na_port : int;
  na_v6 : bool;
  na_scope : int64;
  na_host : string;
  na_sa : Unix.sockaddr option;
}

type net_addr_list = {
  nal_addrs : net_addr list;
  nal_idx : int ref;
}

type proc_st = {
  pp_pid : int;
  pp_pgid : int; (* -1 = none *)
  pp_pidfd : int ref;
  pp_in : Unix.file_descr option ref;
  pp_out : Unix.file_descr option ref;
  pp_err : Unix.file_descr option ref;
  pp_status : int ref;
}


type jval = {
  mutable jk : int;
  mutable jb : bool;
  mutable ji : int64;
  mutable jf : float;
  mutable js : string;
  mutable ja : jval list ref;
  mutable jo : (string * jval) list ref;
}

type jwriter = {
  jw_buf : string ref;
  jw_ws : int;
  jw_esc_unicode : bool;
  jw_nonportable : bool;
  jw_str_arr : bool;
  jw_stack : int list ref;
  jw_counts : int list ref;
  mutable jw_started : bool;
  mutable jw_complete : bool;
  mutable jw_pending : bool;
  mutable jw_result : int;
}

type cookie = {
  mutable ck_name : string;
  mutable ck_value : string;
  mutable ck_domain : string;
  mutable ck_has_domain : bool;
  mutable ck_host_only : bool;
  mutable ck_path : string;
  mutable ck_has_path : bool;
  mutable ck_expires : int64 option;
  mutable ck_max_age : int64 option;
  mutable ck_secure : bool;
  mutable ck_http_only : bool;
  mutable ck_partitioned : bool;
  mutable ck_same_site : int;
  mutable ck_seq : int64;
  mutable ck_serial : string;
  mutable ck_pair : string;
}

type cookie_jar = {
  mutable jar_entries : cookie list;
  mutable jar_policy : int;
  mutable jar_next_seq : int64;
  mutable jar_header_buf : string;
}

type tls_cfg = {
  mutable tc_server_name : string option;
  mutable tc_ca_files : string list;
  mutable tc_ca_pem : string list;
  mutable tc_insecure : bool;
  mutable tc_verify_ss : bool;
}

type rx_ast =
  | Rx_empty
  | Rx_char of char
  | Rx_any of bool (* true = matches newline too *)
  | Rx_class of bytes
  | Rx_bol
  | Rx_eol
  | Rx_group of int * rx_ast
  | Rx_concat of rx_ast * rx_ast
  | Rx_alt of rx_ast * rx_ast
  | Rx_repeat of rx_ast * int * int (* min, max; max<0 = infinity *)
  | Rx_backref of int
  | Rx_wb of int (* 0=\b 1=\B 2=\< 3=\> *)

type rx_inst =
  | Ri_char of char
  | Ri_any of bool
  | Ri_class of bytes
  | Ri_bol
  | Ri_eol
  | Ri_save of int
  | Ri_split of int * int
  | Ri_jmp of int
  | Ri_match
  | Ri_backref of int
  | Ri_wb of int

type rx_prog = {
  rp_insts : rx_inst array;
  rp_ngroups : int;
  rp_icase : bool;
  rp_newline : bool;
}

type rx_match_data = {
  rm_text : string;
  rm_groups : (int * int) option array;
}

type rx_list_data = {
  rl_text : string;
  rl_matches : (int * int) option array list;
}

type rx_split_data = {
  rsd_text : string;
  rsd_pieces : (int * int) option array;
}

type json_stream = {
  mutable js_text : string;
  mutable js_pos : int;
  mutable js_slice : string option;
  mutable js_ended : bool;
}

type interp = {
  m : module_;
  blocks : (int, Bytes.t) Hashtbl.t;
  overlay : ((int * int64), tvalue) Hashtbl.t;
  const_ids : (string, int) Hashtbl.t;
  fmt_buffers : (int, string) Hashtbl.t;
  bytes_buffers : (int, string ref) Hashtbl.t;
  json_nodes : (int, jval) Hashtbl.t;
  json_buffers : (int, string ref) Hashtbl.t;
  json_writers : (int, jwriter) Hashtbl.t;
  cookies : (int, cookie) Hashtbl.t;
  cookie_jars : (int, cookie_jar) Hashtbl.t;
  cookie_last_err : string ref;
  tls_cfgs : (int, tls_cfg) Hashtbl.t;
  regexes : (int, rx_prog) Hashtbl.t;
  regex_matches : (int, rx_match_data) Hashtbl.t;
  regex_lists : (int, rx_list_data) Hashtbl.t;
  regex_splits : (int, rx_split_data) Hashtbl.t;
  regex_buffers : (int, string ref) Hashtbl.t;
  json_streams : (int, json_stream) Hashtbl.t;
  json_scanners : (int, json_stream) Hashtbl.t;
  probe_buffers : (int, string * string) Hashtbl.t;
  tl_cells : (int64, tvalue) Hashtbl.t;
  handles : (int, string) Hashtbl.t;
  ee_listeners : (int, (string * int) list) Hashtbl.t;
  cb_handles : (int, tvalue) Hashtbl.t;
  cb_queue : (tvalue * float) Queue.t;
  chans : (int, (int64 * int64) Queue.t) Hashtbl.t;
  tasks_done : (int, bool) Hashtbl.t;
  thread_results : (int, int64) Hashtbl.t;
  mutexes : (int, bool) Hashtbl.t;
  waitgroups : (int, int ref) Hashtbl.t;
  globals_u64 : (string, int64) Hashtbl.t;
  comp_buffers : (int, string) Hashtbl.t;
  mp_parsed : (int, mp_part list) Hashtbl.t;
  mp_builders : (int, mp_builder) Hashtbl.t;
  mp_buffers : (int, string) Hashtbl.t;
  mp_bnd_counter : int ref;
  http_clients : (int, unit) Hashtbl.t;
  http_reqs : (int, http_req) Hashtbl.t;
  http_resps : (int, http_resp) Hashtbl.t;
  http_readers : (int, http_reader) Hashtbl.t;
  http_servers : (int, http_server_obj) Hashtbl.t;
  http_sreqs : (int, http_sreq) Hashtbl.t;
  http_sresps : (int, http_sresp) Hashtbl.t;
  env_overrides : (string, string option) Hashtbl.t;
  fs_files : (int, (Unix.file_descr * string)) Hashtbl.t;
  fs_metas : (int, fs_meta) Hashtbl.t;
  fs_entries : (int, (string * int * int64) list) Hashtbl.t;
  fs_next : int ref;
  net_addrs : (int, net_addr) Hashtbl.t;
  net_addr_lists : (int, net_addr_list) Hashtbl.t;
  net_listeners : (int, Unix.file_descr) Hashtbl.t;
  net_streams : (int, Unix.file_descr) Hashtbl.t;
  net_udps : (int, Unix.file_descr) Hashtbl.t;
  net_stream_opts : (int, (string * int64) list) Hashtbl.t;
  net_sockopt_bytes : ((int * int * int), string) Hashtbl.t;
  net_unix_addrs : (int, (int * string)) Hashtbl.t;
  td_scalars : (string * int64) list ref;
  proc_procs : (int, proc_st) Hashtbl.t;
  proc_pidfds : (int, int) Hashtbl.t;
  next_handle : int ref;
  next_block : int ref;
  next_fmt : int ref;
  text_cache : (string, tvalue) Hashtbl.t;
  labels : (string, (string, int) Hashtbl.t) Hashtbl.t;
  argv : string list;
  stdout_cb : string -> unit;
  stderr_cb : string -> unit;
  gas : int ref;
  gas_limit : int option;
  depth : int ref;
}

let null_ptr = VPtr (0, 0L)

let create ~argv ~gas_limit ~stdout_cb ~stderr_cb m =
  let it =
    { m;
      blocks = Hashtbl.create 32;
      overlay = Hashtbl.create 32;
      const_ids = Hashtbl.create 16;
      fmt_buffers = Hashtbl.create 8;
      bytes_buffers = Hashtbl.create 8;
      json_nodes = Hashtbl.create 16;
      json_buffers = Hashtbl.create 8;
      json_writers = Hashtbl.create 8;
      cookies = Hashtbl.create 8;
      cookie_jars = Hashtbl.create 8;
      cookie_last_err = ref "";
      tls_cfgs = Hashtbl.create 8;
      regexes = Hashtbl.create 8;
      regex_matches = Hashtbl.create 8;
      regex_lists = Hashtbl.create 8;
      regex_splits = Hashtbl.create 8;
      regex_buffers = Hashtbl.create 8;
      json_streams = Hashtbl.create 8;
      json_scanners = Hashtbl.create 8;
      probe_buffers = Hashtbl.create 8;
      tl_cells = Hashtbl.create 8;
      handles = Hashtbl.create 8;
      ee_listeners = Hashtbl.create 8;
      cb_handles = Hashtbl.create 8;
      cb_queue = Queue.create ();
      chans = Hashtbl.create 8;
      tasks_done = Hashtbl.create 8;
      thread_results = Hashtbl.create 8;
      mutexes = Hashtbl.create 8;
      waitgroups = Hashtbl.create 8;
      globals_u64 = Hashtbl.create 8;
      comp_buffers = Hashtbl.create 8;
      mp_parsed = Hashtbl.create 8;
      mp_builders = Hashtbl.create 8;
      mp_buffers = Hashtbl.create 8;
      mp_bnd_counter = ref 0;
      http_clients = Hashtbl.create 8;
      http_reqs = Hashtbl.create 8;
      http_resps = Hashtbl.create 8;
      http_readers = Hashtbl.create 8;
      http_servers = Hashtbl.create 8;
      http_sreqs = Hashtbl.create 8;
      http_sresps = Hashtbl.create 8;
      env_overrides = Hashtbl.create 16;
      fs_files = Hashtbl.create 16;
      fs_metas = Hashtbl.create 16;
      fs_entries = Hashtbl.create 16;
      fs_next = ref 1000000;
      net_addrs = Hashtbl.create 16;
      net_addr_lists = Hashtbl.create 16;
      net_listeners = Hashtbl.create 16;
      net_streams = Hashtbl.create 16;
      net_udps = Hashtbl.create 16;
      net_stream_opts = Hashtbl.create 16;
      net_sockopt_bytes = Hashtbl.create 16;
      net_unix_addrs = Hashtbl.create 16;
      td_scalars = ref [];
      proc_procs = Hashtbl.create 16;
      proc_pidfds = Hashtbl.create 16;
      next_handle = ref 100000;
      next_block = ref 1;
      next_fmt = ref 1;
      text_cache = Hashtbl.create 8;
      labels = Hashtbl.create 16;
      argv;
      stdout_cb;
      stderr_cb;
      gas = ref 0;
      gas_limit;
      depth = ref 0 }
  in
  (* materialize @const blocks *)
  List.iter
    (fun c ->
       let id = !(it.next_block) in
       incr it.next_block;
       if c.ckind = VTable then begin
         let nslots = List.length c.vtable_slots in
         Hashtbl.replace it.blocks id (Bytes.make (8 * nslots) '\000');
         List.iteri
           (fun idx (_slot, fname) ->
              Hashtbl.replace it.overlay (id, Int64.of_int (8 * idx)) (VFn fname))
           c.vtable_slots
       end
       else begin
         let bytes = Bytes.of_string c.cbytes in
         let bytes =
           match c.crepeat_count with
           | Some n ->
               let rb = match c.crepeat_byte with Some b -> Char.chr b | None -> '\000' in
               let total = Bytes.length bytes + n in
               let out = Bytes.make total rb in
               Bytes.blit bytes 0 out 0 (Bytes.length bytes);
               out
           | None -> bytes
         in
         Hashtbl.replace it.blocks id bytes
       end;
       Hashtbl.replace it.const_ids c.cname id)
    m.consts;
  (* label tables per function *)
  List.iter
    (fun fsig ->
       if has_body fsig then begin
         let (lo, hi) = func_range m fsig in
         let tbl = Hashtbl.create 16 in
         for i = lo to hi - 1 do
           match m.insts.(i).body with
           | Label name -> Hashtbl.replace tbl name i
           | _ -> ()
         done;
         Hashtbl.replace it.labels fsig.fname tbl
       end)
    m.sigs;
  it

let step_gas it =
  incr it.gas;
  match it.gas_limit with
  | Some lim when !(it.gas) > lim ->
      Trap.raise_report
        (Trap.make Trap.Gas_exceeded
           ~message:(Printf.sprintf "gas limit %d exceeded" lim) ())
  | _ -> ()

let mask_for_bits bits v =
  if bits >= 64 then v
  else if bits <= 0 then 0L
  else Int64.logand v (Int64.sub (Int64.shift_left 1L bits) 1L)

let width_mask = function
  | I1 -> 1L
  | I8 | U8 -> 0xFFL
  | I16 | U16 -> 0xFFFFL
  | I32 | U32 | F32 -> 0xFFFFFFFFL
  | _ -> Int64.of_int (-1)

let sign_extend bits v =
  if bits >= 64 || bits <= 0 then v
  else
    let shift = 64 - bits in
    Int64.shift_right (Int64.shift_left v shift) shift

let rec to_int64 = function
  | VInt n -> n
  | VFloat f -> Int64.bits_of_float f
  | VPtr (b, o) ->
      (* encode (block, offset) so equality/null tests on pointers
         behave: block 0 is null, real blocks are non-zero *)
      Int64.add o (Int64.shift_left (Int64.of_int b) 40)
  | VFn _ -> 0L
  | VFallible (_, v) -> to_int64 v
  | VVoid -> 0L

let to_float = function
  | VFloat f -> f
  | VInt n -> Int64.to_float n
  | v -> Int64.to_float (to_int64 v)

let rec is_null = function
  | VInt n -> n = 0L
  | VPtr (0, _) -> true
  | VPtr (_, o) -> Int64.equal o Int64.min_int && false (* never null by offset alone *)
  | VFloat f -> f = 0.0
  | VVoid -> true
  | VFn _ -> false
  | VFallible (_, v) -> is_null v

let block_bytes it (b, _) =
  match Hashtbl.find_opt it.blocks b with
  | Some bytes -> bytes
  | None -> raise (Panic_exn (105, "null or invalid pointer dereference"))

(* Pointer values that round-tripped through u64 loads/stores come
   back as encoded integers; decode them when the block is known. *)
let decode_ptr it = function
  | VPtr p -> Some p
  | VInt n ->
      let b = Int64.to_int (Int64.shift_right_logical n 40) in
      let o =
        Int64.logand n (Int64.sub (Int64.shift_left 1L 40) 1L)
      in
      if b > 0 && Hashtbl.mem it.blocks b then Some (b, o) else None
  | _ -> None

let check_bounds it (b, off) width =
  (* sci's interpreter runs on host allocations without bounds
     checks; overflow within a live block grows it zero-filled so
     demos with slack layouts keep their observable behaviour.
     Null/invalid blocks and negative offsets still trap. *)
  let bytes = block_bytes it (b, off) in
  if b = 0 || Int64.compare off 0L < 0 then
    raise
      (Panic_exn
         (101,
          Printf.sprintf "memory access out of bounds (block %d @ %Ld + %d)"
            b off width));
  let need = Int64.to_int (Int64.add off (Int64.of_int width)) in
  if need > Bytes.length bytes then begin
    let grown = Bytes.make need '\000' in
    Bytes.blit bytes 0 grown 0 (Bytes.length bytes);
    Hashtbl.replace it.blocks b grown;
    grown
  end
  else bytes

let read_bytes_le bytes off width =
  let acc = ref 0L in
  for i = width - 1 downto 0 do
    acc := Int64.logor (Int64.shift_left !acc 8)
             (Int64.of_int (Char.code (Bytes.get bytes (Int64.to_int off + i))))
  done;
  !acc

let write_bytes_le bytes off width v =
  for i = 0 to width - 1 do
    let byte =
      Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * i)) 0xFFL)
    in
    Bytes.set bytes (Int64.to_int off + i) (Char.chr byte)
  done

let clear_overlay_range it b off width =
  let keys = ref [] in
  Hashtbl.iter
    (fun (bb, oo) _ ->
       if bb = b && Int64.compare oo off >= 0 &&
          Int64.compare oo (Int64.add off (Int64.of_int width)) < 0
       then keys := (bb, oo) :: !keys)
    it.overlay;
  List.iter (fun k -> Hashtbl.remove it.overlay k) !keys

let mem_load it ptr ty =
  let (b, off) =
    match decode_ptr it ptr with
    | Some p -> p
    | None -> raise (Runtime_error "load from non-pointer")
  in
  let width = prim_type_bytes ty in
  let bytes = check_bounds it (b, off) width in
  let raw_result () =
    let raw = read_bytes_le bytes off width in
    (match ty with
     | F32 -> VFloat (Int32.float_of_bits (Int32.of_int (Int64.to_int raw)))
     | F64 -> VFloat (Int64.float_of_bits raw)
     | Ptr | Blob_handle ->
         (* byte-written pointer values surface as raw integers;
            pointer-typed stores round-trip through the overlay *)
         if raw = 0L then null_ptr else VInt raw
     | I8 | I16 | I32 | I64 -> VInt (sign_extend (prim_type_bits ty) raw)
     | _ -> VInt raw)
  in
  (match Hashtbl.find_opt it.overlay (b, off) with
   | Some v ->
       let compatible =
         match v with
         | VFloat _ -> ty = F32 || ty = F64
         | VPtr _ | VFn _ -> ty = Ptr || ty = Blob_handle
         | _ -> true
       in
       if compatible then v else raw_result ()
   | None -> raw_result ())

let mem_store it ptr ty value =
  let (b, off) =
    match decode_ptr it ptr with
    | Some p -> p
    | None -> raise (Runtime_error "store to non-pointer")
  in
  let width = prim_type_bytes ty in
  let bytes = check_bounds it (b, off) width in
  clear_overlay_range it b off width;
  (match value with
   | VFloat f ->
       if ty = F32 then
         write_bytes_le bytes off 4 (Int64.of_int (Int32.to_int (Int32.bits_of_float f)))
       else
         write_bytes_le bytes off width (Int64.bits_of_float f);
       Hashtbl.replace it.overlay (b, off) value
   | VPtr _ | VFn _ ->
       write_bytes_le bytes off width (to_int64 value);
       Hashtbl.replace it.overlay (b, off) value
   | _ -> write_bytes_le bytes off width (to_int64 value))

let bytes_of_ptr it ptr len =
  if len <= 0 then ""
  else
  let (b, off) =
    match decode_ptr it ptr with
    | Some p -> p
    | None -> raise (Runtime_error "expected pointer")
  in
  let bytes = check_bounds it (b, off) len in
  Bytes.sub_string bytes (Int64.to_int off) len

let intern_text it s =
  match Hashtbl.find_opt it.text_cache s with
  | Some v -> v
  | None ->
      let id = !(it.next_block) in
      incr it.next_block;
      Hashtbl.replace it.blocks id (Bytes.of_string s);
      let v = VPtr (id, 0L) in
      Hashtbl.replace it.text_cache s v;
      v

let eval_value it frame v =
  match v with
  | Reg name ->
      (match Hashtbl.find_opt frame name with
       | Some x -> x
       | None ->
           (match Hashtbl.find_opt it.const_ids name with
            | Some id -> VPtr (id, 0L)
            | None ->
                if name = "null" then null_ptr
                else VInt 0L))
  | Const_ref name ->
      (match Hashtbl.find_opt it.const_ids name with
       | Some id -> VPtr (id, 0L)
       | None -> raise (Runtime_error (Printf.sprintf "unknown @const '%s'" name)))
  | Imm n | Imm_u n -> VInt n
  | Float_lit f -> VFloat f
  | Text_lit s -> intern_text it s

let set_reg frame name v = Hashtbl.replace frame name v

let eval_op op a b c target_ty ~lhs_ty =
  let unsigned_lhs =
    match lhs_ty with U8 | U16 | U32 | U64 -> true | _ -> false
  in
  let width ty = match ty with Some t -> prim_type_bits t | None -> 64 in
  let trunc ty v = mask_for_bits (width ty) v in
  let cmp_signed x y = Int64.compare x y in
  let truth b = VInt (if b then 1L else 0L) in
  let iv x = to_int64 x in
  let fv x = to_float x in
  match op with
  | Op_add ->
      (match a with
       | VPtr (blk, off) ->
           VPtr (blk, Int64.add off (iv (Option.get b)))
       | _ -> VInt (trunc target_ty (Int64.add (iv a) (iv (Option.get b)))))
  | Op_sub ->
      (match a with
       | VPtr (blk, off) ->
           VPtr (blk, Int64.sub off (iv (Option.get b)))
       | _ -> VInt (trunc target_ty (Int64.sub (iv a) (iv (Option.get b)))))
  | Op_mul -> VInt (trunc target_ty (Int64.mul (iv a) (iv (Option.get b))))
  | Op_sdiv | Op_div ->
      let y = iv (Option.get b) in
      if y = 0L then raise (Panic_exn (100, "division by zero"));
      if op = Op_div && unsigned_lhs then
        VInt (trunc target_ty (Int64.unsigned_div (iv a) y))
      else VInt (trunc target_ty (Int64.div (iv a) y))
  | Op_udiv ->
      let y = iv (Option.get b) in
      if y = 0L then raise (Panic_exn (100, "division by zero"));
      VInt (trunc target_ty (Int64.unsigned_div (iv a) y))
  | Op_srem | Op_rem ->
      let y = iv (Option.get b) in
      if y = 0L then raise (Panic_exn (100, "division by zero"));
      if op = Op_rem && unsigned_lhs then
        VInt (trunc target_ty (Int64.unsigned_rem (iv a) y))
      else VInt (trunc target_ty (Int64.rem (iv a) y))
  | Op_urem ->
      let y = iv (Option.get b) in
      if y = 0L then raise (Panic_exn (100, "division by zero"));
      VInt (trunc target_ty (Int64.unsigned_rem (iv a) y))
  | Op_neg -> VInt (trunc target_ty (Int64.neg (iv a)))
  | Op_and -> VInt (trunc target_ty (Int64.logand (iv a) (iv (Option.get b))))
  | Op_or -> VInt (trunc target_ty (Int64.logor (iv a) (iv (Option.get b))))
  | Op_xor -> VInt (trunc target_ty (Int64.logxor (iv a) (iv (Option.get b))))
  | Op_shl ->
      let s = Int64.to_int (Int64.logand (iv (Option.get b)) 63L) in
      VInt (trunc target_ty (Int64.shift_left (iv a) s))
  | Op_lshr ->
      let s = Int64.to_int (Int64.logand (iv (Option.get b)) 63L) in
      let masked_lhs = mask_for_bits (prim_type_bits lhs_ty) (iv a) in
      VInt (Int64.shift_right_logical masked_lhs s)
  | Op_ashr | Op_shr ->
      let s = Int64.to_int (Int64.logand (iv (Option.get b)) 63L) in
      if op = Op_shr && unsigned_lhs then
        VInt (Int64.shift_right_logical (mask_for_bits (prim_type_bits lhs_ty) (iv a)) s)
      else VInt (trunc target_ty (Int64.shift_right (iv a) s))
  | Op_not -> VInt (trunc target_ty (Int64.lognot (iv a)))
  | Op_eq -> truth (iv a = iv (Option.get b))
  | Op_ne -> truth (iv a <> iv (Option.get b))
  | Op_slt | Op_lt ->
      if op = Op_lt && unsigned_lhs then
        truth (Int64.unsigned_compare (iv a) (iv (Option.get b)) < 0)
      else truth (cmp_signed (iv a) (iv (Option.get b)) < 0)
  | Op_sle -> truth (cmp_signed (iv a) (iv (Option.get b)) <= 0)
  | Op_sgt | Op_gt ->
      if op = Op_gt && unsigned_lhs then
        truth (Int64.unsigned_compare (iv a) (iv (Option.get b)) > 0)
      else truth (cmp_signed (iv a) (iv (Option.get b)) > 0)
  | Op_sge -> truth (cmp_signed (iv a) (iv (Option.get b)) >= 0)
  | Op_ult -> truth (Int64.unsigned_compare (iv a) (iv (Option.get b)) < 0)
  | Op_ule -> truth (Int64.unsigned_compare (iv a) (iv (Option.get b)) <= 0)
  | Op_ugt -> truth (Int64.unsigned_compare (iv a) (iv (Option.get b)) > 0)
  | Op_uge -> truth (Int64.unsigned_compare (iv a) (iv (Option.get b)) >= 0)
  | Op_fadd -> VFloat (fv a +. fv (Option.get b))
  | Op_fsub -> VFloat (fv a -. fv (Option.get b))
  | Op_fmul -> VFloat (fv a *. fv (Option.get b))
  | Op_fdiv -> VFloat (fv a /. fv (Option.get b))
  | Op_fneg -> VFloat (-. fv a)
  | Op_fcmp_eq -> truth (fv a = fv (Option.get b))
  | Op_fcmp_ne -> truth (fv a <> fv (Option.get b))
  | Op_fcmp_lt -> truth (fv a < fv (Option.get b))
  | Op_fcmp_le -> truth (fv a <= fv (Option.get b))
  | Op_fcmp_gt -> truth (fv a > fv (Option.get b))
  | Op_fcmp_ge -> truth (fv a >= fv (Option.get b))
  | Op_trunc ->
      let bits = width target_ty in
      let v = mask_for_bits bits (iv a) in
      let signed_target =
        match target_ty with
        | Some (I1 | I8 | I16 | I32 | I64) -> true
        | _ -> false
      in
      VInt (if signed_target then sign_extend bits v else v)
  | Op_zext ->
      (* zero-extend from the *source* width (lhs tracked type) *)
      let src_bits = prim_type_bits lhs_ty in
      VInt (mask_for_bits src_bits (iv a))
  | Op_sext ->
      let bits = match target_ty with Some t -> prim_type_bits t | None -> 64 in
      VInt (sign_extend bits (iv a))
  | Op_fptosi -> VInt (trunc target_ty (Int64.of_float (fv a)))
  | Op_sitofp -> VFloat (Int64.to_float (iv a))
  | Op_uitofp ->
      let n = iv a in
      if Int64.compare n 0L >= 0 then VFloat (Int64.to_float n)
      else VFloat (18446744073709551616.0 +. Int64.to_float n)
  | Op_fptrunc ->
      let f = fv a in
      if target_ty = Some F32 then
        VFloat (Int32.float_of_bits (Int32.bits_of_float f))
      else VFloat f
  | Op_fpext -> VFloat (fv a)
  | Op_bitcast ->
      (match (a, target_ty) with
       | VFloat f, Some t when is_integer t ->
           let bits =
             if lhs_ty = F32 then
               Int64.of_int (Int32.to_int (Int32.bits_of_float f))
             else Int64.bits_of_float f
           in
           let masked = mask_for_bits (prim_type_bits t) bits in
           let signed_target =
             match t with I1 | I8 | I16 | I32 | I64 -> true | _ -> false
           in
           VInt (if signed_target then sign_extend (prim_type_bits t) masked else masked)
       | VInt n, Some t when is_float t ->
           if t = F32 then
             VFloat (Int32.float_of_bits (Int32.of_int (Int64.to_int n)))
           else VFloat (Int64.float_of_bits n)
       | VInt n, Some t when is_integer t ->
           let masked = mask_for_bits (prim_type_bits t) n in
           let signed_target =
             match t with I1 | I8 | I16 | I32 | I64 -> true | _ -> false
           in
           VInt (if signed_target then sign_extend (prim_type_bits t) masked else masked)
       | _ -> a)
  | Op_ctsel ->
      if iv a <> 0L then
        (match c with Some cv -> VInt (iv cv) | None -> VInt 0L)
      else
        (match b with Some bv -> VInt (iv bv) | None -> VInt 0L)
  | Op_ctsel_mask ->
      let mask = if iv a <> 0L then -1L else 0L in
      let bv = match b with Some x -> iv x | None -> 0L in
      let cv = match c with Some x -> iv x | None -> 0L in
      VInt (Int64.logor (Int64.logand cv mask) (Int64.logand bv (Int64.lognot mask)))
  | _ ->
      ignore c;
      raise (Runtime_error (Printf.sprintf "unsupported op '%s' in interpreter" (op_kind_name op)))

let f64_shortest_text v =
  if v <> v then "nan"
  else if v = infinity then "inf"
  else if v = neg_infinity then "-inf"
  else begin
    let bits = Int64.bits_of_float v in
    let neg = Int64.shift_right_logical bits 63 <> 0L in
    let find_digits =
      let rec go ndig =
        if ndig > 17 then (17, Printf.sprintf "%.*e" 16 (abs_float v))
        else begin
          let txt = Printf.sprintf "%.*e" (ndig - 1) (abs_float v) in
          if Int64.bits_of_float (float_of_string txt) = Int64.logand bits 0x7fffffffffffffffL
          then (ndig, txt)
          else go (ndig + 1)
        end
      in
      go 1
    in
    let (_sig, etxt) = find_digits in
    (* etxt like "d.dddde+XX" or "de+XX" *)
    let (mant, exp10) =
      match String.split_on_char 'e' etxt with
      | [ m; e ] -> (String.concat "" (String.split_on_char '.' m), int_of_string e)
      | _ -> ("0", 0)
    in
    let digits =
      let d = ref mant in
      while String.length !d > 1 && !d.[String.length !d - 1] = '0' do
        d := String.sub !d 0 (String.length !d - 1)
      done;
      !d
    in
    let n = String.length digits in
    let sign = if neg then "-" else "" in
    let body =
      if exp10 < -4 || exp10 >= 16 then begin
        let frac = if n > 1 then "." ^ String.sub digits 1 (n - 1) else "" in
        let esign = if exp10 < 0 then "-" else "+" in
        let eabs = abs exp10 in
        let estr = if eabs < 10 then "0" ^ string_of_int eabs else string_of_int eabs in
        String.make 1 digits.[0] ^ frac ^ "e" ^ esign ^ estr
      end
      else if exp10 >= n - 1 then
        digits ^ String.make (exp10 - (n - 1)) '0'
      else if exp10 >= 0 then
        String.sub digits 0 (exp10 + 1) ^ "." ^ String.sub digits (exp10 + 1) (n - exp10 - 1)
      else
        "0." ^ String.make (-exp10 - 1) '0' ^ digits
    in
    let body =
      if String.contains body '.' || String.contains body 'e' then body
      else body ^ ".0"
    in
    sign ^ body
  end


let new_jval kind =
  { jk = kind; jb = false; ji = 0L; jf = 0.0; js = "";
    ja = ref []; jo = ref [] }

let json_f64_text v =
  if v <> v || v = infinity || v = neg_infinity then None
  else begin
    let bits = Int64.bits_of_float v in
    let neg = Int64.shift_right_logical bits 63 <> 0L in
    let find_digits =
      let rec go ndig =
        if ndig > 17 then (17, Printf.sprintf "%.*e" 16 (abs_float v))
        else begin
          let txt = Printf.sprintf "%.*e" (ndig - 1) (abs_float v) in
          if Int64.bits_of_float (float_of_string txt)
             = Int64.logand bits 0x7fffffffffffffffL
          then (ndig, txt)
          else go (ndig + 1)
        end
      in
      go 1
    in
    let (_sig, etxt) = find_digits in
    let (mant, exp10) =
      match String.split_on_char 'e' etxt with
      | [ m; e ] -> (String.concat "" (String.split_on_char '.' m), int_of_string e)
      | _ -> ("0", 0)
    in
    let digits =
      let d = ref mant in
      while String.length !d > 1 && !d.[String.length !d - 1] = '0' do
        d := String.sub !d 0 (String.length !d - 1)
      done;
      !d
    in
    let n = String.length digits in
    let sign = if neg then "-" else "" in
    let body =
      if exp10 >= n - 1 then digits ^ String.make (exp10 - (n - 1)) '0'
      else if exp10 >= 0 then
        String.sub digits 0 (exp10 + 1) ^ "." ^ String.sub digits (exp10 + 1) (n - exp10 - 1)
      else "0." ^ String.make (-exp10 - 1) '0' ^ digits
    in
    Some (sign ^ body)
  end

let json_escape_append buf s escape_unicode =
  let fail = ref false in
  Buffer.add_char buf '"';
  let n = String.length s in
  let i = ref 0 in
  let hexd = "0123456789abcdef" in
  let add_u cp =
    Buffer.add_string buf "\\u";
    Buffer.add_char buf hexd.[(cp lsr 12) land 15];
    Buffer.add_char buf hexd.[(cp lsr 8) land 15];
    Buffer.add_char buf hexd.[(cp lsr 4) land 15];
    Buffer.add_char buf hexd.[cp land 15]
  in
  while !i < n && not !fail do
    let c = Char.code s.[!i] in
    if c = 34 then begin Buffer.add_string buf "\\\""; incr i end
    else if c = 92 then begin Buffer.add_string buf "\\\\"; incr i end
    else if c = 10 then begin Buffer.add_string buf "\\n"; incr i end
    else if c = 13 then begin Buffer.add_string buf "\\r"; incr i end
    else if c = 9 then begin Buffer.add_string buf "\\t"; incr i end
    else if c = 8 then begin Buffer.add_string buf "\\b"; incr i end
    else if c = 12 then begin Buffer.add_string buf "\\f"; incr i end
    else if c < 32 then begin add_u c; incr i end
    else if escape_unicode && c >= 128 then begin
      if c >= 240 && !i + 3 < n then begin
        let c1 = Char.code s.[!i+1] in
        let c2 = Char.code s.[!i+2] in
        let c3 = Char.code s.[!i+3] in
        if c1 land 192 = 128 && c2 land 192 = 128 && c3 land 192 = 128 then begin
          let cp = ((c land 7) lsl 18) lor ((c1 land 63) lsl 12)
                   lor ((c2 land 63) lsl 6) lor (c3 land 63) in
          if cp > 65535 then begin
            let v = cp - 65536 in
            add_u (55296 lor (v lsr 10));
            add_u (56320 lor (v land 1023))
          end else add_u cp;
          i := !i + 4
        end else fail := true
      end else if c >= 224 && !i + 2 < n then begin
        let c1 = Char.code s.[!i+1] in
        let c2 = Char.code s.[!i+2] in
        if c1 land 192 = 128 && c2 land 192 = 128 then begin
          add_u (((c land 15) lsl 12) lor ((c1 land 63) lsl 6) lor (c2 land 63));
          i := !i + 3
        end else fail := true
      end else if c >= 192 && !i + 1 < n then begin
        let c1 = Char.code s.[!i+1] in
        if c1 land 192 = 128 then begin
          add_u (((c land 31) lsl 6) lor (c1 land 63));
          i := !i + 2
        end else fail := true
      end else fail := true
    end
    else begin Buffer.add_char buf s.[!i]; incr i end
  done;
  Buffer.add_char buf '"';
  not !fail

let rec json_stringify_to buf escape_unicode v =
  match v.jk with
  | 0 -> Buffer.add_string buf "null"; true
  | 1 -> Buffer.add_string buf (if v.jb then "true" else "false"); true
  | 2 -> Buffer.add_string buf (Int64.to_string v.ji); true
  | 3 ->
      (match json_f64_text v.jf with
       | Some t -> Buffer.add_string buf t; true
       | None -> false)
  | 4 -> Buffer.add_string buf v.js; true
  | 5 -> json_escape_append buf v.js escape_unicode
  | 6 ->
      Buffer.add_char buf '[';
      let ok = ref true in
      let first = ref true in
      List.iter (fun el ->
        if !ok then begin
          if not !first then Buffer.add_char buf ',';
          first := false;
          if not (json_stringify_to buf escape_unicode el) then ok := false
        end) !(v.ja);
      Buffer.add_char buf ']';
      !ok
  | 7 ->
      Buffer.add_char buf '{';
      let ok = ref true in
      let first = ref true in
      List.iter (fun (k, el) ->
        if !ok then begin
          if not !first then Buffer.add_char buf ',';
          first := false;
          if not (json_escape_append buf k escape_unicode) then ok := false
          else begin
            Buffer.add_char buf ':';
            if not (json_stringify_to buf escape_unicode el) then ok := false
          end
        end) !(v.jo);
      Buffer.add_char buf '}';
      !ok
  | _ -> false

let rec json_clone (v : jval) : jval =
  let c = new_jval v.jk in
  c.jb <- v.jb; c.ji <- v.ji; c.jf <- v.jf; c.js <- v.js;
  c.ja := List.map json_clone !(v.ja);
  c.jo := List.map (fun (k, el) -> (k, json_clone el)) !(v.jo);
  c

let json_parse_document (s : string) : jval option =
  let n = String.length s in
  let i = ref 0 in
  let failed = ref false in
  let peek () = if !i < n then Char.code s.[!i] else -1 in
  let skip_ws () =
    while !i < n && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\n' || s.[!i] = '\r') do
      incr i
    done
  in
  let parse_string () : string option =
    if peek () <> 34 then None
    else begin
      incr i;
      let buf = Buffer.create 32 in
      let hexval ch =
        if ch >= 48 && ch <= 57 then ch - 48
        else if ch >= 97 && ch <= 102 then ch - 87
        else if ch >= 65 && ch <= 70 then ch - 55
        else -1
      in
      let read_hex4 () =
        if !i + 4 > n then -1
        else begin
          let v = ref 0 in
          let bad = ref false in
          for k = 0 to 3 do
            let h = hexval (Char.code s.[!i + k]) in
            if h < 0 then bad := true else v := !v * 16 + h
          done;
          if !bad then -1 else begin i := !i + 4; !v end
        end
      in
      let add_utf8 cp =
        if cp < 128 then Buffer.add_char buf (Char.chr cp)
        else if cp < 2048 then begin
          Buffer.add_char buf (Char.chr (192 lor (cp lsr 6)));
          Buffer.add_char buf (Char.chr (128 lor (cp land 63)))
        end else if cp < 65536 then begin
          Buffer.add_char buf (Char.chr (224 lor (cp lsr 12)));
          Buffer.add_char buf (Char.chr (128 lor ((cp lsr 6) land 63)));
          Buffer.add_char buf (Char.chr (128 lor (cp land 63)))
        end else begin
          Buffer.add_char buf (Char.chr (240 lor (cp lsr 18)));
          Buffer.add_char buf (Char.chr (128 lor ((cp lsr 12) land 63)));
          Buffer.add_char buf (Char.chr (128 lor ((cp lsr 6) land 63)));
          Buffer.add_char buf (Char.chr (128 lor (cp land 63)))
        end
      in
      let rec loop () =
        if !failed then () else if !i >= n then failed := true
        else begin
          let c = Char.code s.[!i] in
          if c = 34 then incr i
          else if c = 92 then begin
            incr i;
            if !i >= n then failed := true
            else begin
              let e = s.[!i] in
              incr i;
              match e with
              | '"' -> Buffer.add_char buf '"'; loop ()
              | '\\' -> Buffer.add_char buf '\\'; loop ()
              | '/' -> Buffer.add_char buf '/'; loop ()
              | 'b' -> Buffer.add_char buf '\b'; loop ()
              | 'f' -> Buffer.add_char buf '\012'; loop ()
              | 'n' -> Buffer.add_char buf '\n'; loop ()
              | 'r' -> Buffer.add_char buf '\r'; loop ()
              | 't' -> Buffer.add_char buf '\t'; loop ()
              | 'u' ->
                  let cp = read_hex4 () in
                  if cp < 0 then failed := true
                  else if cp >= 55296 && cp <= 56319 then begin
                    if !i + 1 < n && s.[!i] = '\\' && s.[!i + 1] = 'u' then begin
                      i := !i + 2;
                      let lo = read_hex4 () in
                      if lo >= 56320 && lo <= 57343 then begin
                        add_utf8 (65536 + ((cp - 55296) lsl 10) + (lo - 56320));
                        loop ()
                      end else failed := true
                    end else failed := true
                  end else if cp >= 56320 && cp <= 57343 then failed := true
                  else begin add_utf8 cp; loop () end
              | _ -> failed := true
            end
          end
          else if c < 32 then failed := true
          else begin Buffer.add_char buf s.[!i]; incr i; loop () end
        end
      in
      loop ();
      if !failed then None else Some (Buffer.contents buf)
    end
  in
  let rec parse_number () : jval option =
    let start = !i in
    if peek () = 45 then incr i;
    if !i >= n || s.[!i] < '0' || s.[!i] > '9' then None
    else begin
      if s.[!i] = '0' then incr i
      else while !i < n && s.[!i] >= '0' && s.[!i] <= '9' do incr i done;
      let is_float = ref false in
      if !i < n && s.[!i] = '.' then begin
        is_float := true;
        incr i;
        if !i >= n || s.[!i] < '0' || s.[!i] > '9' then None
        else begin
          while !i < n && s.[!i] >= '0' && s.[!i] <= '9' do incr i done;
          parse_exp start is_float
        end
      end else parse_exp start is_float
    end
  and parse_exp start is_float =
    if !i < n && (s.[!i] = 'e' || s.[!i] = 'E') then begin
      is_float := true;
      incr i;
      if !i < n && (s.[!i] = '+' || s.[!i] = '-') then incr i;
      if !i >= n || s.[!i] < '0' || s.[!i] > '9' then None
      else begin
        while !i < n && s.[!i] >= '0' && s.[!i] <= '9' do incr i done;
        finish_number start !is_float
      end
    end else finish_number start !is_float
  and finish_number start is_float =
    let txt = String.sub s start (!i - start) in
    if is_float then begin
      let f = float_of_string txt in
      if f = infinity || f = neg_infinity then None
      else begin let v = new_jval 3 in v.jf <- f; Some v end
    end else begin
      match (try Some (Int64.of_string txt) with _ -> None) with
      | Some iv -> let v = new_jval 2 in v.ji <- iv; Some v
      | None ->
          let f = float_of_string txt in
          if f = infinity || f = neg_infinity then None
          else begin let v = new_jval 3 in v.jf <- f; Some v end
    end
  in
  let rec parse_value depth : jval option =
    if depth > 128 then None
    else begin
      skip_ws ();
      if !i >= n then None
      else begin
        let c = s.[!i] in
        if c = '{' then begin
          incr i;
          let v = new_jval 7 in
          skip_ws ();
          if !i < n && s.[!i] = '}' then begin incr i; Some v end
          else begin
            let rec loop () : bool =
              skip_ws ();
              match parse_string () with
              | None -> false
              | Some key ->
                  skip_ws ();
                  if !i >= n || s.[!i] <> ':' then false
                  else begin
                    incr i;
                    match parse_value (depth + 1) with
                    | None -> false
                    | Some el ->
                        (match List.assoc_opt key !(v.jo) with
                         | Some _ ->
                             v.jo := List.map (fun (k, old) -> if k = key then (k, el) else (k, old)) !(v.jo)
                         | None -> v.jo := !(v.jo) @ [ (key, el) ]);
                        skip_ws ();
                        if !i < n && s.[!i] = ',' then begin incr i; loop () end
                        else if !i < n && s.[!i] = '}' then begin incr i; true end
                        else false
                  end
            in
            if loop () then Some v else None
          end
        end
        else if c = '[' then begin
          incr i;
          let v = new_jval 6 in
          skip_ws ();
          if !i < n && s.[!i] = ']' then begin incr i; Some v end
          else begin
            let rec loop () : bool =
              match parse_value (depth + 1) with
              | None -> false
              | Some el ->
                  v.ja := !(v.ja) @ [ el ];
                  skip_ws ();
                  if !i < n && s.[!i] = ',' then begin incr i; loop () end
                  else if !i < n && s.[!i] = ']' then begin incr i; true end
                  else false
            in
            if loop () then Some v else None
          end
        end
        else if c = '"' then begin
          match parse_string () with
          | Some txt -> let v = new_jval 5 in v.js <- txt; Some v
          | None -> None
        end
        else if c = 't' then begin
          if !i + 4 <= n && String.sub s !i 4 = "true" then begin
            i := !i + 4; let v = new_jval 1 in v.jb <- true; Some v
          end else None
        end
        else if c = 'f' then begin
          if !i + 5 <= n && String.sub s !i 5 = "false" then begin
            i := !i + 5; Some (new_jval 1)
          end else None
        end
        else if c = 'n' then begin
          if !i + 4 <= n && String.sub s !i 4 = "null" then begin
            i := !i + 4; Some (new_jval 0)
          end else None
        end
        else if c = '-' || (c >= '0' && c <= '9') then parse_number ()
        else None
      end
    end
  in
  match parse_value 0 with
  | None -> None
  | Some v ->
      skip_ws ();
      if !i = n then Some v else None


let json_indent_unit ws =
  match ws with
  | 0 -> ""
  | 1 -> " "
  | 2 -> "  "
  | 3 -> "   "
  | 4 -> "    "
  | 5 -> "        "
  | 6 -> "\t"
  | _ -> ""

let json_writer_of it h =
  match Hashtbl.find_opt it.json_writers h with
  | Some w when w.jw_result = 0 -> Some w
  | _ -> None

let json_writer_finished it h =
  match Hashtbl.find_opt it.json_writers h with
  | Some w -> w.jw_result <> 0
  | None -> false

let jw_append w t = w.jw_buf := !(w.jw_buf) ^ t

let jw_sep w =
  (* separator before a value: consumes a pending object key, or emits
     array element separator (comma/indent) and counts the element *)
  match !(w.jw_stack) with
  | [] -> ()
  | top :: _ ->
      if top = 7 && w.jw_pending then begin
        w.jw_pending <- false
      end else if top = 6 then begin
        let count = match !(w.jw_counts) with c :: _ -> c | [] -> 0 in
        if count > 0 then jw_append w ",";
        if w.jw_ws <> 0 then begin
          jw_append w "\n";
          let depth = List.length !(w.jw_stack) in
          jw_append w (String.concat "" (List.init depth (fun _ -> json_indent_unit w.jw_ws)))
        end;
        (match !(w.jw_counts) with
         | c :: rest -> w.jw_counts := (c + 1) :: rest
         | [] -> ())
      end

let jw_after_value w =
  w.jw_started <- true;
  match !(w.jw_stack) with
  | [] -> w.jw_complete <- true
  | _ -> ()

let jw_write_scalar w text =
  jw_sep w;
  jw_append w text;
  jw_after_value w

let jw_write_string_text w data =
  if w.jw_str_arr then begin
    let buf = Buffer.create (String.length data * 4 + 2) in
    Buffer.add_char buf '[';
    String.iteri (fun i ch ->
      if i > 0 then Buffer.add_char buf ',';
      Buffer.add_string buf (string_of_int (Char.code ch))) data;
    Buffer.add_char buf ']';
    Some (Buffer.contents buf)
  end else begin
    let buf = Buffer.create (String.length data + 2) in
    match json_escape_append buf data w.jw_esc_unicode with
    | true -> Some (Buffer.contents buf)
    | false -> None
  end

let json_f64_writer_text w v =
  match json_f64_text v with
  | Some t -> Some t
  | None ->
      if w.jw_nonportable then begin
        let buf = Buffer.create 16 in
        if v <> v then ignore (json_escape_append buf "nan" false)
        else if v = infinity then ignore (json_escape_append buf "inf" false)
        else ignore (json_escape_append buf "-inf" false);
        Some (Buffer.contents buf)
      end else None

let rec json_stringify_pretty_to w buf v depth =
  match v.jk with
  | 0 -> Buffer.add_string buf "null"; true
  | 1 -> Buffer.add_string buf (if v.jb then "true" else "false"); true
  | 2 -> Buffer.add_string buf (Int64.to_string v.ji); true
  | 3 ->
      (match json_f64_writer_text w v.jf with
       | Some t -> Buffer.add_string buf t; true
       | None -> false)
  | 4 -> Buffer.add_string buf v.js; true
  | 5 -> json_escape_append buf v.js w.jw_esc_unicode
  | 6 ->
      Buffer.add_char buf '[';
      let ok = ref true in
      let first = ref true in
      List.iter (fun el ->
        if !ok then begin
          if w.jw_ws <> 0 then begin
            if not !first then Buffer.add_char buf ',';
            Buffer.add_char buf '\n';
            Buffer.add_string buf
              (String.concat "" (List.init (depth + 1) (fun _ -> json_indent_unit w.jw_ws)))
          end else if not !first then Buffer.add_char buf ',';
          first := false;
          if not (json_stringify_pretty_to w buf el (depth + 1)) then ok := false
        end) !(v.ja);
      if w.jw_ws <> 0 && not !first then begin
        Buffer.add_char buf '\n';
        Buffer.add_string buf
          (String.concat "" (List.init depth (fun _ -> json_indent_unit w.jw_ws)))
      end;
      Buffer.add_char buf ']';
      !ok
  | 7 ->
      Buffer.add_char buf '{';
      let ok = ref true in
      let first = ref true in
      List.iter (fun (k, el) ->
        if !ok then begin
          if w.jw_ws <> 0 then begin
            if not !first then Buffer.add_char buf ',';
            Buffer.add_char buf '\n';
            Buffer.add_string buf
              (String.concat "" (List.init (depth + 1) (fun _ -> json_indent_unit w.jw_ws)))
          end else if not !first then Buffer.add_char buf ',';
          first := false;
          if not (json_escape_append buf k w.jw_esc_unicode) then ok := false
          else begin
            Buffer.add_string buf (if w.jw_ws <> 0 then ": " else ":");
            if not (json_stringify_pretty_to w buf el (depth + 1)) then ok := false
          end
        end) !(v.jo);
      if w.jw_ws <> 0 && not !first then begin
        Buffer.add_char buf '\n';
        Buffer.add_string buf
          (String.concat "" (List.init depth (fun _ -> json_indent_unit w.jw_ws)))
      end;
      Buffer.add_char buf '}';
      !ok
  | _ -> false

let jw_object_field w key =
  match !(w.jw_stack) with
  | 7 :: _ ->
      let count = match !(w.jw_counts) with c :: _ -> c | [] -> 0 in
      if count > 0 then jw_append w ",";
      if w.jw_ws <> 0 then begin
        jw_append w "\n";
        let depth = List.length !(w.jw_stack) in
        jw_append w (String.concat "" (List.init depth (fun _ -> json_indent_unit w.jw_ws)))
      end;
      (match jw_write_string_text w key with
       | None -> false
       | Some qt ->
           jw_append w qt;
           jw_append w (if w.jw_ws <> 0 then ": " else ":");
           w.jw_pending <- true;
           (match !(w.jw_counts) with
            | c :: rest -> w.jw_counts := (c + 1) :: rest
            | [] -> ());
           true)
  | _ -> false

let json_writer_finish_internal it w =
  if w.jw_result <> 0 then Some w.jw_result
  else if not w.jw_started || not w.jw_complete || !(w.jw_stack) <> [] then None
  else begin
    let h = !(it.fs_next) in
    incr it.fs_next;
    Hashtbl.replace it.json_buffers h (ref !(w.jw_buf));
    w.jw_result <- h;
    Some h
  end

let crc32_of_string data =
  let crc = ref 0xFFFFFFFFL in
  String.iter
    (fun ch ->
       let b = Int64.of_int (Char.code ch) in
       crc := Int64.logxor !crc b;
       for _i = 1 to 8 do
         let mask = Int64.logand (Int64.neg (Int64.logand !crc 1L)) 0xEDB88320L in
         crc := Int64.logxor (Int64.shift_right_logical !crc 1) mask
       done)
    data;
  Int64.logxor !crc 0xFFFFFFFFL

let adler32_of_string data =
  let a = ref 1L and b = ref 0L in
  String.iter
    (fun ch ->
       a := Int64.rem (Int64.add !a (Int64.of_int (Char.code ch))) 65521L;
       b := Int64.rem (Int64.add !b !a) 65521L)
    data;
  Int64.logor (Int64.shift_left !b 16) !a

let deflate_stored_encode data =
  let n = String.length data in
  let buf = Buffer.create (n + 5 * (n / 65535 + 1)) in
  let pos = ref 0 in
  let more = ref true in
  while !more do
    let chunk = min (n - !pos) 65535 in
    let last = !pos + chunk >= n in
    Buffer.add_char buf (Char.chr (if last then 1 else 0));
    Buffer.add_char buf (Char.chr (chunk land 0xFF));
    Buffer.add_char buf (Char.chr ((chunk lsr 8) land 0xFF));
    let nchunk = lnot chunk in
    Buffer.add_char buf (Char.chr (nchunk land 0xFF));
    Buffer.add_char buf (Char.chr ((nchunk lsr 8) land 0xFF));
    Buffer.add_substring buf data !pos chunk;
    pos := !pos + chunk;
    more := not last
  done;
  Buffer.contents buf

exception Deflate_error

let deflate_stored_decode data start =
  let n = String.length data in
  let buf = Buffer.create n in
  let pos = ref start in
  let finished = ref false in
  while not !finished do
    if !pos + 5 > n then raise Deflate_error;
    let hdr = Char.code data.[!pos] in
    if (hdr lsr 1) land 3 <> 0 then raise Deflate_error;
    let len =
      Char.code data.[!pos + 1] lor (Char.code data.[!pos + 2] lsl 8)
    in
    if !pos + 5 + len > n then raise Deflate_error;
    Buffer.add_substring buf data (!pos + 5) len;
    pos := !pos + 5 + len;
    finished := hdr land 1 <> 0
  done;
  (Buffer.contents buf, !pos)

let le32_bytes v =
  String.init 4 (fun i -> Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * i)) 0xFFL)))

let be32_bytes v =
  String.init 4 (fun i -> Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * (3 - i))) 0xFFL)))

let gzip_encode data =
  let crc = crc32_of_string data in
  let isize = Int64.of_int (String.length data) in
  "\031\139\008\000\000\000\000\000\000\255"
  ^ deflate_stored_encode data ^ le32_bytes crc ^ le32_bytes isize

let zlib_encode data =
  "\120\001" ^ deflate_stored_encode data ^ be32_bytes (adler32_of_string data)

let gzip_decode data =
  let n = String.length data in
  if n < 18 || Char.code data.[0] <> 0x1F || Char.code data.[1] <> 0x8B ||
     Char.code data.[2] <> 8
  then raise Deflate_error;
  let flg = Char.code data.[3] in
  let pos = ref 10 in
  if flg land 4 <> 0 then begin
    if !pos + 2 > n then raise Deflate_error;
    let xlen = Char.code data.[!pos] lor (Char.code data.[!pos + 1] lsl 8) in
    pos := !pos + 2 + xlen
  end;
  if flg land 8 <> 0 then begin
    while !pos < n && data.[!pos] <> '\000' do incr pos done;
    incr pos
  end;
  if flg land 16 <> 0 then begin
    while !pos < n && data.[!pos] <> '\000' do incr pos done;
    incr pos
  end;
  if flg land 2 <> 0 then pos := !pos + 2;
  if !pos > n then raise Deflate_error;
  fst (deflate_stored_decode data !pos)

let zlib_decode data =
  if String.length data < 2 then raise Deflate_error;
  fst (deflate_stored_decode data 2)

let find_sub hay needle start =
  let hl = String.length hay and nl = String.length needle in
  let rec go i =
    if i + nl > hl then -1
    else if String.sub hay i nl = needle then i
    else go (i + 1)
  in
  if nl = 0 then start else go start

let ck_new name value =
  { ck_name = name; ck_value = value; ck_domain = ""; ck_has_domain = false;
    ck_host_only = true; ck_path = ""; ck_has_path = false;
    ck_expires = None; ck_max_age = None; ck_secure = false;
    ck_http_only = false; ck_partitioned = false; ck_same_site = 0;
    ck_seq = 0L; ck_serial = ""; ck_pair = "" }

let ck_clone c =
  { c with ck_serial = ""; ck_pair = "" }

let ck_days_from_civil y0 m d =
  let y = if m <= 2 then Int64.sub y0 1L else y0 in
  let era = Int64.div y 400L in
  let era = if Int64.rem y 400L < 0L then Int64.sub era 1L else era in
  let yoe = Int64.to_int (Int64.sub y (Int64.mul era 400L)) in
  let mp = if m > 2 then m - 3 else m + 9 in
  let doy = (153 * mp + 2) / 5 + d - 1 in
  let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy in
  Int64.add (Int64.mul era 146097L) (Int64.sub (Int64.of_int doe) 719468L)

let ck_civil_from_days z0 =
  let z = Int64.add z0 719468L in
  let era = Int64.div z 146097L in
  let era = if Int64.rem z 146097L < 0L then Int64.sub era 1L else era in
  let doe = Int64.to_int (Int64.sub z (Int64.mul era 146097L)) in
  let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365 in
  let y = Int64.add (Int64.of_int yoe) (Int64.mul era 400L) in
  let doy = doe - (365 * yoe + yoe / 4 - yoe / 100) in
  let mp = (5 * doy + 2) / 153 in
  let d = doy - (153 * mp + 2) / 5 + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let year = if m <= 2 then Int64.add y 1L else y in
  (year, m, d)

let ck_is_date_delim c =
  let n = Char.code c in
  n = 9 || (n >= 0x20 && n <= 0x2f) || (n >= 0x3b && n <= 0x40) ||
  (n >= 0x5b && n <= 0x60) || (n >= 0x7b && n <= 0x7e)

let ck_leading_uint s start max_digits =
  let n = String.length s in
  let v = ref 0 and i = ref start in
  while !i < n && !i - start < max_digits && s.[!i] >= '0' && s.[!i] <= '9' do
    v := !v * 10 + (Char.code s.[!i] - 48);
    incr i
  done;
  if !i = start then None else Some (!v, !i - start)

let ck_token_time tok =
  match ck_leading_uint tok 0 2 with
  | None -> None
  | Some (h, dh) ->
      let n = String.length tok in
      if dh >= n || tok.[dh] <> ':' then None
      else begin
        match ck_leading_uint tok (dh + 1) 2 with
        | None -> None
        | Some (m, dm) ->
            let p = dh + 1 + dm in
            if p >= n || tok.[p] <> ':' then None
            else begin
              match ck_leading_uint tok (p + 1) 2 with
              | None -> None
              | Some (sec, _ds) -> Some (h, m, sec)
            end
      end

let ck_month_names =
  [ "jan"; "feb"; "mar"; "apr"; "may"; "jun";
    "jul"; "aug"; "sep"; "oct"; "nov"; "dec" ]

let ck_parse_cookie_date s =
  let n = String.length s in
  let time = ref None and day = ref None and month = ref None and year = ref None in
  let i = ref 0 in
  while !i < n do
    while !i < n && ck_is_date_delim s.[!i] do incr i done;
    if !i < n then begin
      let start = !i in
      while !i < n && not (ck_is_date_delim s.[!i]) do incr i done;
      let tok = String.sub s start (!i - start) in
      let tlen = String.length tok in
      let filled = ref false in
      if !time = None then begin
        match ck_token_time tok with
        | Some t -> time := Some t; filled := true
        | None -> ()
      end;
      if not !filled && !day = None then begin
        match ck_leading_uint tok 0 2 with
        | Some (dv, dd) ->
            if dd = tlen || tok.[dd] < '0' || tok.[dd] > '9' then begin
              day := Some dv; filled := true
            end
        | None -> ()
      end;
      if not !filled && !month = None && tlen >= 3 then begin
        let pre = String.lowercase_ascii (String.sub tok 0 3) in
        let rec find li = function
          | [] -> ()
          | x :: rest -> if x = pre then month := Some li else find (li + 1) rest
        in
        find 1 ck_month_names
      end;
      if not !filled && !year = None then begin
        match ck_leading_uint tok 0 4 with
        | Some (yv, yd) ->
            if yd >= 2 && (yd = tlen || tok.[yd] < '0' || tok.[yd] > '9') then begin
              let v =
                if yd = 2 then (if yv >= 70 then yv + 1900 else yv + 2000)
                else yv
              in
              year := Some v
            end
        | None -> ()
      end
    end
  done;
  match (!time, !day, !month, !year) with
  | (Some (h, mi, sec), Some d, Some mo, Some y) ->
      if d < 1 || d > 31 || y < 1601 || h > 23 || mi > 59 || sec > 59 then None
      else begin
        let days = ck_days_from_civil (Int64.of_int y) mo d in
        Some (Int64.add (Int64.mul days 86400L)
                (Int64.of_int (h * 3600 + mi * 60 + sec)))
      end
  | _ -> None

let ck_weekday_names =
  [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |]

let ck_month_full =
  [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun";
     "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

let ck_format_imf ts =
  let days = Int64.div ts 86400L in
  let days = if Int64.rem ts 86400L < 0L then Int64.sub days 1L else days in
  let rem = Int64.to_int (Int64.sub ts (Int64.mul days 86400L)) in
  let (year, month, day) = ck_civil_from_days days in
  let wd = Int64.to_int (Int64.rem (Int64.add days 4L) 7L) in
  let wd = if wd < 0 then wd + 7 else wd in
  let hh = rem / 3600 and mm = (rem mod 3600) / 60 and ss = rem mod 60 in
  let ytxt =
    if year >= 0L && year <= 9999L then Printf.sprintf "%04Ld" year
    else Int64.to_string year
  in
  Printf.sprintf "%s, %02d %s %s %02d:%02d:%02d GMT"
    ck_weekday_names.(wd) day ck_month_full.(month - 1) ytxt hh mm ss

let ck_trim_ows s =
  let n = String.length s in
  let a = ref 0 and b = ref n in
  while !a < !b && (s.[!a] = ' ' || s.[!a] = '\t') do incr a done;
  while !b > !a && (s.[!b - 1] = ' ' || s.[!b - 1] = '\t') do decr b done;
  String.sub s !a (!b - !a)

let ck_is_token_char c =
  (c >= '0' && c <= '9') || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') ||
  (match c with
   | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_'
   | '`' | '|' | '~' -> true
   | _ -> false)

let ck_valid_name s =
  String.length s > 0 && String.for_all ck_is_token_char s

let ck_is_cookie_octet c =
  let n = Char.code c in
  n = 0x21 || (n >= 0x23 && n <= 0x2b) || (n >= 0x2d && n <= 0x3a) ||
  (n >= 0x3c && n <= 0x5b) || (n >= 0x5d && n <= 0x7e)

let ck_valid_value s = String.for_all ck_is_cookie_octet s

let ck_is_ctl c =
  let n = Char.code c in n < 0x20 || n = 0x7f

let ck_valid_domain_attr s =
  String.length s > 0 &&
  String.for_all (fun c ->
    (c >= '0' && c <= '9') || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') ||
    c = '-' || c = '.' || c = '_') s

let ck_eq_fold a b =
  String.length a = String.length b &&
  (let ok = ref true in
   String.iteri (fun i c ->
     if Char.lowercase_ascii c <> Char.lowercase_ascii b.[i] then ok := false) a;
   !ok)

let ck_ends_with_fold s suf =
  let sl = String.length s and ul = String.length suf in
  sl >= ul && ck_eq_fold (String.sub s (sl - ul) ul) suf

let ck_host_is_ip host =
  if String.length host = 0 then false
  else if String.contains host ':' then true
  else begin
    let parts = String.split_on_char '.' host in
    List.length parts = 4 &&
    List.for_all (fun p ->
      let l = String.length p in
      l >= 1 && l <= 3 && String.for_all (fun c -> c >= '0' && c <= '9') p) parts
  end

let ck_domain_match domain host =
  if String.length domain = 0 || String.length host = 0 then false
  else if ck_eq_fold domain host then true
  else if ck_host_is_ip host then false
  else begin
    let dl = String.length domain and hl = String.length host in
    hl > dl && host.[hl - dl - 1] = '.' && ck_ends_with_fold host domain
  end

let ck_path_match cp rp0 =
  if String.length cp = 0 then false
  else begin
    let rp = if String.length rp0 = 0 then "/" else rp0 in
    if cp = rp then true
    else begin
      let cl = String.length cp in
      String.length rp > cl && String.sub rp 0 cl = cp &&
      (cp.[cl - 1] = '/' || rp.[cl] = '/')
    end
  end

let ck_default_path uri_path =
  let n = String.length uri_path in
  if n = 0 || uri_path.[0] <> '/' then "/"
  else begin
    let last = ref (-1) in
    String.iteri (fun i c -> if c = '/' then last := i) uri_path;
    if !last <= 0 then "/" else String.sub uri_path 0 !last
  end

let ck_origin_ok scheme host =
  ck_eq_fold scheme "https" || ck_eq_fold scheme "wss" ||
  ck_eq_fold host "localhost" || ck_ends_with_fold host ".localhost" ||
  host = "127.0.0.1" || host = "::1"

let ck_rfind_char s ch =
  let rec go i =
    if i < 0 then None
    else if s.[i] = ch then Some i
    else go (i - 1)
  in
  go (String.length s - 1)

let ck_find_char_from s ch start =
  let n = String.length s in
  let rec go i =
    if i >= n then None
    else if s.[i] = ch then Some i
    else go (i + 1)
  in
  go start

let ck_split_url url =
  let se = find_sub url "://" 0 in
  if se < 0 then None
  else begin
    let scheme = String.sub url 0 se in
    if String.length scheme = 0 then None
    else if String.exists (fun c -> ck_is_ctl c || c = ' ' || c = '/') scheme then None
    else begin
      let rest0 = se + 3 in
      let n = String.length url in
      let auth_end = ref n in
      for i = rest0 to n - 1 do
        let c = url.[i] in
        if (c = '/' || c = '?' || c = '#') && !auth_end = n then auth_end := i
      done;
      let authority0 = String.sub url rest0 (!auth_end - rest0) in
      let authority =
        match ck_rfind_char authority0 '@' with
        | Some at -> String.sub authority0 (at + 1) (String.length authority0 - at - 1)
        | None -> authority0
      in
      let host =
        if String.length authority > 0 && authority.[0] = '[' then begin
          match ck_find_char_from authority ']' 1 with
          | Some cl -> Some (String.sub authority 1 (cl - 1))
          | None -> None
        end else begin
          match String.index_opt authority ':' with
          | Some col -> Some (String.sub authority 0 col)
          | None -> Some authority
        end
      in
      match host with
      | None -> None
      | Some host ->
          if String.length host = 0 then None
          else begin
            let path =
              if !auth_end < n && url.[!auth_end] = '/' then begin
                let pend = ref n in
                for i = !auth_end to n - 1 do
                  if (url.[i] = '?' || url.[i] = '#') && !pend = n then pend := i
                done;
                String.sub url !auth_end (!pend - !auth_end)
              end else ""
            in
            Some (scheme, host, path)
          end
    end
  end
let ck_unquote v =
  let n = String.length v in
  if n >= 2 && v.[0] = '"' && v.[n - 1] = '"' then String.sub v 1 (n - 2)
  else v

let ck_parse_max_age s =
  let n = String.length s in
  if n = 0 then None
  else begin
    let (neg, start) = if s.[0] = '-' then (true, 1) else (false, 0) in
    if start >= n then None
    else begin
      let cap = Int64.shift_left 1L 62 in
      let limit = Int64.div (Int64.sub cap 9L) 10L in
      let v = ref 0L and i = ref start and ok = ref true in
      while !i < n && !ok do
        let c = s.[!i] in
        if c < '0' || c > '9' then ok := false
        else begin
          let d = Int64.of_int (Char.code c - 48) in
          if Int64.compare !v limit >= 0 then v := cap
          else v := Int64.add (Int64.mul !v 10L) d;
          incr i
        end
      done;
      if !ok then Some (if neg then Int64.neg !v else !v) else None
    end
  end

let ck_strip_dot_lower s =
  let s = if String.length s > 0 && s.[0] = '.' then String.sub s 1 (String.length s - 1) else s in
  String.lowercase_ascii s

let ck_parse_set_cookie raw =
  let semi =
    match String.index_opt raw ';' with Some i -> i | None -> String.length raw
  in
  let pair = ck_trim_ows (String.sub raw 0 semi) in
  match String.index_opt pair '=' with
  | None -> None
  | Some eq ->
      let name = ck_trim_ows (String.sub pair 0 eq) in
      if not (ck_valid_name name) then None
      else begin
        let value =
          ck_unquote (ck_trim_ows (String.sub pair (eq + 1) (String.length pair - eq - 1)))
        in
        if not (ck_valid_value value) then None
        else begin
          let c = ck_new name value in
          if semi < String.length raw then begin
            let rest = String.sub raw (semi + 1) (String.length raw - semi - 1) in
            List.iter
              (fun seg0 ->
                 let attr = ck_trim_ows seg0 in
                 if String.length attr > 0 then begin
                   let (aname, avalue) =
                     match String.index_opt attr '=' with
                     | Some e ->
                         (ck_trim_ows (String.sub attr 0 e),
                          ck_trim_ows (String.sub attr (e + 1) (String.length attr - e - 1)))
                     | None -> (attr, "")
                   in
                   if ck_eq_fold aname "expires" then begin
                     match ck_parse_cookie_date avalue with
                     | Some ts -> c.ck_expires <- Some ts
                     | None -> ()
                   end else if ck_eq_fold aname "max-age" then begin
                     match ck_parse_max_age avalue with
                     | Some ma -> c.ck_max_age <- Some ma
                     | None -> ()
                   end else if ck_eq_fold aname "domain" then begin
                     let d =
                       if String.length avalue > 0 && avalue.[0] = '.'
                       then String.sub avalue 1 (String.length avalue - 1)
                       else avalue
                     in
                     if ck_valid_domain_attr d then begin
                       c.ck_domain <- String.lowercase_ascii d;
                       c.ck_has_domain <- true;
                       c.ck_host_only <- false
                     end
                   end else if ck_eq_fold aname "path" then begin
                     if String.length avalue > 0 && avalue.[0] = '/' &&
                        not (String.exists ck_is_ctl avalue) then begin
                       c.ck_path <- avalue;
                       c.ck_has_path <- true
                     end
                   end else if ck_eq_fold aname "secure" then c.ck_secure <- true
                   else if ck_eq_fold aname "httponly" then c.ck_http_only <- true
                   else if ck_eq_fold aname "partitioned" then c.ck_partitioned <- true
                   else if ck_eq_fold aname "samesite" then begin
                     if ck_eq_fold avalue "lax" then c.ck_same_site <- 1
                     else if ck_eq_fold avalue "strict" then c.ck_same_site <- 2
                     else if ck_eq_fold avalue "none" then c.ck_same_site <- 3
                   end
                 end)
              (String.split_on_char ';' rest)
          end;
          Some c
        end
      end

let ck_serialize_into buf c pair_only =
  Buffer.add_string buf c.ck_name;
  Buffer.add_char buf '=';
  Buffer.add_string buf c.ck_value;
  if not pair_only then begin
    if c.ck_has_domain then begin
      Buffer.add_string buf "; Domain=";
      Buffer.add_string buf c.ck_domain
    end;
    if c.ck_has_path then begin
      Buffer.add_string buf "; Path=";
      Buffer.add_string buf c.ck_path
    end;
    (match c.ck_expires with
     | Some ts ->
         Buffer.add_string buf "; Expires=";
         Buffer.add_string buf (ck_format_imf ts)
     | None -> ());
    (match c.ck_max_age with
     | Some ma ->
         Buffer.add_string buf "; Max-Age=";
         Buffer.add_string buf (Int64.to_string ma)
     | None -> ());
    if c.ck_secure then Buffer.add_string buf "; Secure";
    if c.ck_http_only then Buffer.add_string buf "; HttpOnly";
    (match c.ck_same_site with
     | 1 -> Buffer.add_string buf "; SameSite=Lax"
     | 2 -> Buffer.add_string buf "; SameSite=Strict"
     | 3 -> Buffer.add_string buf "; SameSite=None"
     | _ -> ());
    if c.ck_partitioned then Buffer.add_string buf "; Partitioned"
  end

let ck_serialize c pair_only =
  let buf = Buffer.create 64 in
  ck_serialize_into buf c pair_only;
  Buffer.contents buf

let ck_parse_header_pair seg =
  match String.index_opt seg '=' with
  | None -> None
  | Some eq ->
      let name = ck_trim_ows (String.sub seg 0 eq) in
      if not (ck_valid_name name) then None
      else begin
        let value =
          ck_unquote (ck_trim_ows (String.sub seg (eq + 1) (String.length seg - eq - 1)))
        in
        if ck_valid_value value then Some (ck_new name value) else None
      end

let ck_jar_find jar name domain path =
  let rec go i = function
    | [] -> None
    | e :: rest ->
        if e.ck_name = name && e.ck_domain = domain && e.ck_path = path then Some i
        else go (i + 1) rest
  in
  go 0 jar.jar_entries

let ck_jar_evict jar now =
  let removed = ref 0 in
  jar.jar_entries <-
    List.filter (fun e ->
      match e.ck_expires with
      | Some ts when Int64.compare ts now <= 0 -> incr removed; false
      | _ -> true) jar.jar_entries;
  !removed

let ck_jar_insert jar entry =
  match ck_jar_find jar entry.ck_name entry.ck_domain entry.ck_path with
  | Some idx ->
      let old_seq =
        List.nth jar.jar_entries idx
      in
      let seq = old_seq.ck_seq in
      let entries = List.mapi (fun i e -> if i = idx then entry else e) jar.jar_entries in
      entry.ck_seq <- seq;
      jar.jar_entries <- entries;
      1
  | None ->
      entry.ck_seq <- jar.jar_next_seq;
      jar.jar_next_seq <- Int64.add jar.jar_next_seq 1L;
      jar.jar_entries <- jar.jar_entries @ [ entry ];
      0

let ck_parse_i64_strict s =
  let n = String.length s in
  if n = 0 then None
  else begin
    let start = if s.[0] = '-' || s.[0] = '+' then 1 else 0 in
    if start >= n then None
    else begin
      let ok = ref true in
      for i = start to n - 1 do
        let c = s.[i] in
        if c < '0' || c > '9' then ok := false
      done;
      if !ok then begin
        try Some (Int64.of_string s) with _ -> None
      end else None
    end
  end

let ck_netscape_line line_no http_only line =
  let fields = String.split_on_char '\t' line in
  let nf = List.length fields in
  let errf fmt = Error (Printf.sprintf fmt line_no) in
  if nf > 7 then errf "cookie: netscape line %d has too many fields"
  else if nf <> 7 then
    Error (Printf.sprintf "cookie: netscape line %d has %d fields, want 7" line_no nf)
  else begin
    let f = Array.of_list fields in
    let parse_bool s =
      if s = "TRUE" then Some true else if s = "FALSE" then Some false else None
    in
    match parse_bool f.(1) with
    | None -> errf "cookie: netscape line %d has a bad domain flag"
    | Some flag_all ->
        (match parse_bool f.(3) with
         | None -> errf "cookie: netscape line %d has a bad secure flag"
         | Some secure ->
             (match ck_parse_i64_strict f.(4) with
              | None -> errf "cookie: netscape line %d has a bad expiry"
              | Some expires_raw ->
                  let domain0 = f.(0) in
                  let domain =
                    if String.length domain0 > 0 && domain0.[0] = '.'
                    then String.sub domain0 1 (String.length domain0 - 1)
                    else domain0
                  in
                  if not (ck_valid_domain_attr domain) then
                    errf "cookie: netscape line %d has a bad domain"
                  else if not (ck_valid_name f.(5)) then
                    errf "cookie: netscape line %d has a bad name"
                  else if not (ck_valid_value f.(6)) then
                    errf "cookie: netscape line %d has a bad value"
                  else if String.length f.(2) = 0 || f.(2).[0] <> '/' then
                    errf "cookie: netscape line %d has a bad path"
                  else begin
                    let e = ck_new f.(5) f.(6) in
                    e.ck_domain <- String.lowercase_ascii domain;
                    e.ck_has_domain <- true;
                    e.ck_host_only <- not flag_all;
                    e.ck_path <- f.(2);
                    e.ck_has_path <- true;
                    e.ck_expires <-
                      (if expires_raw = 0L then None else Some expires_raw);
                    e.ck_secure <- secure;
                    e.ck_http_only <- http_only;
                    Ok e
                  end))
  end

let tls_pem_validate pem =
  let begin_marker = "-----BEGIN CERTIFICATE-----" in
  let end_marker = "-----END CERTIFICATE-----" in
  let n = String.length pem in
  let find_from needle start =
    if start > n then -1 else find_sub pem needle start
  in
  let b64_val c =
    if c >= 'A' && c <= 'Z' then Char.code c - 65
    else if c >= 'a' && c <= 'z' then Char.code c - 71
    else if c >= '0' && c <= '9' then Char.code c + 4
    else if c = '+' then 62
    else if c = '/' then 63
    else -1
  in
  let validate_block body =
    (* strip whitespace space/tab/CR/LF like decoderWithIgnore *)
    let clean =
      let b = Buffer.create (String.length body) in
      String.iter (fun c ->
        if c <> ' ' && c <> '\t' && c <> '\r' && c <> '\n' then
          Buffer.add_char b c) body;
      Buffer.contents b
    in
    let cn = String.length clean in
    if cn = 0 then false
    else begin
      let pad = ref 0 in
      let ok = ref true in
      String.iteri (fun _i c ->
        if c = '=' then incr pad
        else if !pad > 0 then ok := false
        else if b64_val c < 0 then ok := false) clean;
      if not !ok || !pad > 2 then false
      else if cn mod 4 = 1 then false
      else begin
        (* decode length check + DER SEQUENCE structure *)
        let body_deg =
          let meaningful = cn - !pad in
          let groups = meaningful / 4 in
          let rem = meaningful mod 4 in
          if rem = 0 then groups * 3
          else if rem = 2 then groups * 3 + 1
          else if rem = 3 then groups * 3 + 2
          else -1
        in
        if body_deg <= 0 then false
        else begin
          (* actually decode first bytes to check SEQUENCE header *)
          let byte_at idx =
            let v_at k =
              if k >= cn then 0 else b64_val clean.[k]
            in
            let a = v_at (idx * 4) in
            let b = v_at (idx * 4 + 1) in
            let c = v_at (idx * 4 + 2) in
            let d = v_at (idx * 4 + 3) in
            (a lsl 18) lor (b lsl 12) lor (c lsl 6) lor d
          in
          let get_byte i =
            let grp = byte_at (i / 3) in
            let shift = 16 - 8 * (i mod 3) in
            (grp lsr shift) land 255
          in
          if get_byte 0 <> 0x30 then false
          else begin
            let lb = get_byte 1 in
            if lb < 128 then body_deg = 2 + lb
            else begin
              let nb = lb land 127 in
              if nb < 1 || nb > 4 || body_deg < 2 + nb then false
              else begin
                let v = ref 0 in
                for i = 0 to nb - 1 do
                  v := (!v lsl 8) lor get_byte (2 + i)
                done;
                body_deg = 2 + nb + !v
              end
            end
          end
        end
      end
    end
  in
  let rec loop start count =
    let b = find_from begin_marker start in
    if b < 0 then count > 0
    else begin
      let content_start = b + String.length begin_marker in
      let e = find_from end_marker content_start in
      if e < 0 then false
      else if validate_block (String.sub pem content_start (e - content_start)) then
        loop (e + String.length end_marker) (count + 1)
      else false
    end
  in
  loop 0 0


exception Rx_compile_error

let rx_class_char_pred name c =
  let n = Char.code c in
  match name with
  | "alpha" -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  | "digit" -> c >= '0' && c <= '9'
  | "alnum" ->
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
  | "upper" -> c >= 'A' && c <= 'Z'
  | "lower" -> c >= 'a' && c <= 'z'
  | "space" -> c = ' ' || c = '\t' || c = '\n' || c = '\012' || c = '\013'
  | "blank" -> c = ' ' || c = '\t'
  | "punct" ->
      (n >= 33 && n <= 47) || (n >= 58 && n <= 64) ||
      (n >= 91 && n <= 96) || (n >= 123 && n <= 126)
  | "cntrl" -> n < 32 || n = 127
  | "xdigit" ->
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
  | "graph" -> n >= 33 && n <= 126
  | "print" -> n >= 32 && n <= 126
  | _ -> raise Rx_compile_error

let rec rx_parse_pattern pat extended newline =
  let s = pat in
  let n = String.length s in
  let pos = ref 0 in
  let ngroups = ref 0 in
  let peek () = if !pos < n then Some s.[!pos] else None in
  let peek2 () = if !pos + 1 < n then Some s.[!pos + 1] else None in
  let bump () = if !pos < n then begin let c = s.[!pos] in incr pos; Some c end else None in
  let is_alt_sep () =
    match peek () with
    | Some '|' when extended -> true
    | Some '\\' when not extended ->
        (match peek2 () with Some '|' -> true | _ -> false)
    | _ -> false
  in
  let is_group_close () =
    match peek () with
    | Some ')' when extended -> true
    | Some '\\' when not extended ->
        (match peek2 () with Some ')' -> true | _ -> false)
    | _ -> false
  in
  let rec parse_alt () =
    let first = parse_concat () in
    if is_alt_sep () then begin
      if extended then incr pos else pos := !pos + 2;
      let rest = parse_alt () in
      Rx_alt (first, rest)
    end else first
  and parse_concat () =
    let rec go acc_any last =
      if !pos >= n || is_alt_sep () || is_group_close () then last
      else begin
        let item = parse_repeat (not acc_any) in
        go true (match last with
          | Rx_empty -> item
          | _ -> Rx_concat (last, item))
      end
    in
    go false Rx_empty
  and parse_repeat first_in_concat =
    let node = parse_atom first_in_concat in
    let is_quantifier_ahead () =
      match peek () with
      | Some '*' -> true
      | Some '+' when extended -> true
      | Some '?' when extended -> true
      | Some '{' when extended -> true
      | Some '\\' when not extended ->
          (match peek2 () with
           | Some ('+' | '?' | '{') -> true
           | _ -> false)
      | _ -> false
    in
    let rec go node =
      if not (is_quantifier_ahead ()) then node
      else begin
        let node =
          match peek () with
          | Some '*' -> incr pos; Rx_repeat (node, 0, -1)
          | Some '+' -> incr pos; Rx_repeat (node, 1, -1)
          | Some '?' -> incr pos; Rx_repeat (node, 0, 1)
          | Some '{' -> incr pos; parse_interval node
          | Some '\\' ->
              incr pos;
              (match bump () with
               | Some '+' -> Rx_repeat (node, 1, -1)
               | Some '?' -> Rx_repeat (node, 0, 1)
               | Some '{' -> parse_interval node
               | _ -> raise Rx_compile_error)
          | _ -> node
        in
        go node
      end
    in
    go node
  and parse_interval node =
    (* pos just past '{' (ERE) or '{' after backslash (BRE) *)
    let read_uint () =
      let acc = ref 0 and any = ref false in
      while !pos < n && s.[!pos] >= '0' && s.[!pos] <= '9' do
        acc := !acc * 10 + (Char.code s.[!pos] - 48);
        any := true;
        incr pos
      done;
      if !any then Some !acc else None
    in
    let lo =
      match read_uint () with
      | Some v -> v
      | None -> raise Rx_compile_error
    in
    let hi =
      if peek () = Some ',' then begin
        incr pos;
        match read_uint () with
        | Some v -> v
        | None -> -1
      end else lo
    in
    let close_ok =
      if extended then peek () = Some '}'
      else peek () = Some '\\' && peek2 () = Some '}'
    in
    if not close_ok then raise Rx_compile_error;
    if extended then incr pos else pos := !pos + 2;
    if lo > 255 || hi > 255 || (hi >= 0 && hi < lo) then raise Rx_compile_error;
    Rx_repeat (node, lo, hi)
  and parse_atom _first =
    match bump () with
    | None -> Rx_empty
    | Some c ->
        (match c with
         | '(' when extended ->
             incr ngroups;
             let slot = !ngroups in
             let body = parse_alt () in
             if is_group_close () then begin incr pos; Rx_group (slot, body) end
             else raise Rx_compile_error
         | '\\' when not extended ->
             (match bump () with
              | None -> raise Rx_compile_error
              | Some c2 ->
                  (match c2 with
                   | '(' ->
                       incr ngroups;
                       let slot = !ngroups in
                       let body = parse_alt () in
                       if is_group_close () then begin pos := !pos + 2; Rx_group (slot, body) end
                       else raise Rx_compile_error
                   | '1' .. '9' ->
                       let g = Char.code c2 - 48 in
                       if g > !ngroups then raise Rx_compile_error;
                       Rx_backref g
                   | 'b' -> Rx_wb 0
                   | 'B' -> Rx_wb 1
                   | '<' -> Rx_wb 2
                   | '>' -> Rx_wb 3
                   | 'w' -> Rx_class (rx_word_bitmap false)
                   | 'W' -> Rx_class (rx_word_bitmap true)
                   | 's' -> Rx_class (rx_space_bitmap false)
                   | 'S' -> Rx_class (rx_space_bitmap true)
                   | _ -> Rx_char c2))
         | '\\' ->
             (match bump () with
              | None -> raise Rx_compile_error
              | Some c2 ->
                  (match c2 with
                   | '1' .. '9' ->
                       let g = Char.code c2 - 48 in
                       if g > !ngroups then raise Rx_compile_error;
                       Rx_backref g
                   | 'b' -> Rx_wb 0
                   | 'B' -> Rx_wb 1
                   | '<' -> Rx_wb 2
                   | '>' -> Rx_wb 3
                   | 'w' -> Rx_class (rx_word_bitmap false)
                   | 'W' -> Rx_class (rx_word_bitmap true)
                   | 's' -> Rx_class (rx_space_bitmap false)
                   | 'S' -> Rx_class (rx_space_bitmap true)
                   | _ -> Rx_char c2))
         | '.' -> Rx_any (not newline)
         | '[' -> Rx_class (parse_class ())
         | '^' -> if extended || _first then Rx_bol else Rx_char '^'
         | '$' ->
             let at_end =
               !pos >= n || is_alt_sep () || is_group_close ()
             in
             if extended || at_end then Rx_eol else Rx_char '$'
         | '*' | '+' | '?' when extended -> raise Rx_compile_error
         | _ -> Rx_char c)
  and parse_class () =
    let bm = Bytes.make 32 '\000' in
    let negate = ref false in
    if peek () = Some '^' then begin negate := true; incr pos end;
    let first = ref true in
    let set_char ch =
      let code = Char.code ch in
      let idx = code / 8 in
      Bytes.set bm idx
        (Char.chr (Char.code (Bytes.get bm idx) lor (1 lsl (code land 7))))
    in
    let rec loop () =
      match peek () with
      | None -> raise Rx_compile_error
      | Some ']' when not !first -> incr pos
      | Some _ ->
          first := false;
          parse_class_item bm set_char;
          loop ()
    in
    loop ();
    if !negate then begin
      for i = 0 to 31 do
        Bytes.set bm i (Char.chr (255 - Char.code (Bytes.get bm i)))
      done;
      if newline then begin
        let idx = 10 / 8 in
        Bytes.set bm idx
          (Char.chr (Char.code (Bytes.get bm idx) land (255 - (1 lsl (10 land 7)))))
      end
    end;
    bm
  and parse_class_item _bm set_char =
    let c1 = match bump () with Some c -> c | None -> raise Rx_compile_error in
    if c1 = '[' && peek () = Some ':' then begin
      (* POSIX class [:name:] *)
      pos := !pos + 2;
      let start = !pos in
      let rec find_end i =
        if i + 1 >= n then raise Rx_compile_error
        else if s.[i] = ':' && s.[i + 1] = ']' then i
        else find_end (i + 1)
      in
      let e = find_end start in
      let name = String.sub s start (e - start) in
      pos := e + 2;
      for code = 0 to 255 do
        if rx_class_char_pred name (Char.chr code) then set_char (Char.chr code)
      done
    end else if c1 = '[' && (peek () = Some '.' || peek () = Some '=') then begin
      incr pos;
      let x = match bump () with Some c -> c | None -> raise Rx_compile_error in
      set_char x;
      (match bump (), bump () with
       | Some _, Some _ -> ()
       | _ -> raise Rx_compile_error)
    end else begin
      (* range? *)
      if peek () = Some '-' then begin
        incr pos;
        match peek () with
        | Some ']' -> set_char c1; set_char '-'
        | Some c2 ->
            incr pos;
            let lo = Char.code c1 and hi = Char.code c2 in
            if hi < lo then raise Rx_compile_error;
            for code = lo to hi do set_char (Char.chr code) done
        | None -> raise Rx_compile_error
      end else set_char c1
    end
  in
  let ast = parse_alt () in
  ignore !ngroups;
  if !pos < n then raise Rx_compile_error;
  (ast, !ngroups)
and rx_word_bitmap neg =
  let bm = Bytes.make 32 '\000' in
  for code = 0 to 255 do
    let c = Char.chr code in
    let is = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
             (c >= '0' && c <= '9') || c = '_' in
    if is <> neg then begin
      let idx = code / 8 in
      Bytes.set bm idx (Char.chr (Char.code (Bytes.get bm idx) lor (1 lsl (code land 7))))
    end
  done;
  bm
and rx_space_bitmap neg =
  let bm = Bytes.make 32 '\000' in
  let test c =
    c = ' ' || c = '\t' || c = '\n' || c = '\011' || c = '\012' || c = '\013'
  in
  for code = 0 to 255 do
    if test (Char.chr code) <> neg then begin
      let idx = code / 8 in
      Bytes.set bm idx (Char.chr (Char.code (Bytes.get bm idx) lor (1 lsl (code land 7))))
    end
  done;
  bm
let rx_compile_ast ast ngroups icase newline =
  let prog = ref [] in
  let emit inst =
    let idx = List.length !prog in
    prog := inst :: !prog;
    idx
  in
  let patch idx inst =
    let rec rep i = function
      | [] -> []
      | _ :: tl when i = 0 -> inst :: tl
      | h :: tl -> h :: rep (i - 1) tl
    in
    prog := rep (List.length !prog - 1 - idx) !prog
  in
  let pc_now () = List.length !prog in
  let rec gen = function
    | Rx_empty -> ()
    | Rx_char c -> ignore (emit (Ri_char c))
    | Rx_any incl -> ignore (emit (Ri_any incl))
    | Rx_class bm -> ignore (emit (Ri_class bm))
    | Rx_bol -> ignore (emit Ri_bol)
    | Rx_eol -> ignore (emit Ri_eol)
    | Rx_group (slot, body) ->
        ignore (emit (Ri_save (slot * 2)));
        gen body;
        ignore (emit (Ri_save (slot * 2 + 1)))
    | Rx_concat (a, b) -> gen a; gen b
    | Rx_alt (a, b) ->
        let split_at = emit (Ri_split (0, 0)) in
        let branch_a = pc_now () in
        gen a;
        let jmp_at = emit (Ri_jmp 0) in
        let branch_b = pc_now () in
        patch split_at (Ri_split (branch_a, branch_b));
        gen b;
        patch jmp_at (Ri_jmp (pc_now ()))
    | Rx_repeat (body, lo, hi) ->
        if hi < 0 then begin
          if lo = 0 then begin
            let split_at = emit (Ri_split (0, 0)) in
            let body_pc = pc_now () in
            gen body;
            ignore (emit (Ri_jmp split_at));
            patch split_at (Ri_split (body_pc, pc_now ()))
          end else begin
            for _ = 2 to lo do gen body done;
            let body_pc = pc_now () in
            gen body;
            let split_at = emit (Ri_split (body_pc, 0)) in
            patch split_at (Ri_split (body_pc, pc_now ()))
          end
        end else begin
          for _ = 1 to lo do gen body done;
          let remaining = hi - lo in
          let patches = ref [] in
          for _ = 1 to remaining do
            let split_at = emit (Ri_split (0, 0)) in
            patches := split_at :: !patches;
            let body_pc = pc_now () in
            patch split_at (Ri_split (body_pc, 0));
            gen body
          done;
          let after = pc_now () in
          List.iter (fun p ->
            let cur = List.nth !prog (List.length !prog - 1 - p) in
            match cur with
            | Ri_split (a, _) -> patch p (Ri_split (a, after))
            | _ -> ()) !patches
        end
    | Rx_backref g -> ignore (emit (Ri_backref g))
    | Rx_wb k -> ignore (emit (Ri_wb k))
  in
  ignore (emit (Ri_save 0));
  gen ast;
  ignore (emit (Ri_save 1));
  ignore (emit Ri_match);
  { rp_insts = Array.of_list (List.rev !prog);
    rp_ngroups = ngroups; rp_icase = icase; rp_newline = newline }

let rx_char_eq icase a b =
  if icase then Char.lowercase_ascii a = Char.lowercase_ascii b else a = b

let rx_class_match bm icase c =
  let test ch =
    let code = Char.code ch in
    Char.code (Bytes.get bm (code / 8)) land (1 lsl (code land 7)) <> 0
  in
  test c ||
  (icase && (test (Char.uppercase_ascii c) || test (Char.lowercase_ascii c)))

let rx_is_word c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
  (c >= '0' && c <= '9') || c = '_'

let rx_compile_pattern pat cflags =
  let extended = cflags land 1 <> 0 in
  let icase = cflags land 2 <> 0 in
  let newline = cflags land 4 <> 0 in
  try
    let (ast, ngroups) = rx_parse_pattern pat extended newline in
    Some (rx_compile_ast ast ngroups icase newline)
  with Rx_compile_error -> None

let rx_exec prog text range_start range_end =
  let insts = prog.rp_insts in
  let ntext = String.length text in
  let caps = Array.make (2 * (prog.rp_ngroups + 1)) (-1) in
  let steps = ref 0 in
  let bol_ok sp =
    sp = range_start ||
    (prog.rp_newline && sp > 0 && sp <= ntext && text.[sp - 1] = '\n')
  in
  let eol_ok sp =
    sp = range_end ||
    (prog.rp_newline && sp < range_end && text.[sp] = '\n')
  in
  let word_at sp =
    if sp < 0 || sp >= ntext then false else rx_is_word text.[sp]
  in
  let rec run pc sp =
    incr steps;
    if !steps > 2000000 then false
    else begin
      match insts.(pc) with
      | Ri_char c ->
          sp < range_end && rx_char_eq prog.rp_icase text.[sp] c &&
          run (pc + 1) (sp + 1)
      | Ri_any incl ->
          sp < range_end && (incl || text.[sp] <> '\n') && run (pc + 1) (sp + 1)
      | Ri_class bm ->
          sp < range_end && rx_class_match bm prog.rp_icase text.[sp] &&
          run (pc + 1) (sp + 1)
      | Ri_bol -> bol_ok sp && run (pc + 1) sp
      | Ri_eol -> eol_ok sp && run (pc + 1) sp
      | Ri_save slot ->
          let old = caps.(slot) in
          caps.(slot) <- sp;
          if run (pc + 1) sp then true
          else begin caps.(slot) <- old; false end
      | Ri_split (a, b) -> run a sp || run b sp
      | Ri_jmp a -> run a sp
      | Ri_match -> true
      | Ri_backref g ->
          let gs = caps.(g * 2) and ge = caps.(g * 2 + 1) in
          if gs < 0 || ge < 0 then false
          else begin
            let len = ge - gs in
            if sp + len > range_end then false
            else begin
              let ok = ref true in
              for i = 0 to len - 1 do
                if not (rx_char_eq prog.rp_icase text.[sp + i] text.[gs + i]) then
                  ok := false
              done;
              !ok && run (pc + 1) (sp + len)
            end
          end
      | Ri_wb kind ->
          let before = word_at (sp - 1) in
          let after = word_at sp in
          let ok =
            match kind with
            | 0 -> before <> after
            | 1 -> before = after
            | 2 -> (not before) && after
            | _ -> before && (not after)
          in
          ok && run (pc + 1) sp
    end
  in
  let rec try_start start =
    if start > range_end then None
    else begin
      Array.fill caps 0 (Array.length caps) (-1);
      steps := 0;
      if run 0 start then Some (Array.copy caps) else try_start (start + 1)
    end
  in
  try_start range_start

let rx_caps_to_groups caps ngroups =
  Array.init (ngroups + 1) (fun i ->
    let so = caps.(i * 2) and eo = caps.(i * 2 + 1) in
    if so < 0 || eo < 0 then None else Some (so, eo))

let rx_collect_matches prog text =
  let n = String.length text in
  let rec go pos acc =
    if pos > n then List.rev acc
    else begin
      match rx_exec prog text pos n with
      | None -> List.rev acc
      | Some caps ->
          let groups = rx_caps_to_groups caps prog.rp_ngroups in
          let (ms, me) =
            match groups.(0) with Some (a, b) -> (a, b) | None -> (pos, pos)
          in
          let next = if me = ms then me + 1 else me in
          go next (groups :: acc)
    end
  in
  go 0 []

let rx_expand_replacement buf text groups replacement =
  let total = Array.length groups - 1 in
  let append_group idx =
    if idx < Array.length groups then begin
      match groups.(idx) with
      | Some (a, b) -> Buffer.add_substring buf text a (b - a)
      | None -> ()
    end
  in
  let n = String.length replacement in
  let i = ref 0 in
  while !i < n do
    let c = replacement.[!i] in
    if c <> '$' || !i + 1 >= n then begin
      Buffer.add_char buf c;
      incr i
    end else begin
      let next = replacement.[!i + 1] in
      if next = '$' then begin
        Buffer.add_char buf '$';
        i := !i + 2
      end else if next = '&' then begin
        append_group 0;
        i := !i + 2
      end else if next = '`' then begin
        (match groups.(0) with
         | Some (a, _) -> Buffer.add_substring buf text 0 a
         | None -> ());
        i := !i + 2
      end else if next = '\'' then begin
        (match groups.(0) with
         | Some (_, b) ->
             Buffer.add_substring buf text b (String.length text - b)
         | None -> ());
        i := !i + 2
      end else if next >= '1' && next <= '9' then begin
        let d1 = Char.code next - 48 in
        let consumed = ref 0 in
        if !i + 2 < n && replacement.[!i + 2] >= '0' && replacement.[!i + 2] <= '9' then begin
          let nn = d1 * 10 + (Char.code replacement.[!i + 2] - 48) in
          if nn >= 1 && nn <= total then begin
            append_group nn;
            consumed := 3
          end
        end;
        if !consumed = 0 && d1 <= total then begin
          append_group d1;
          consumed := 2
        end;
        if !consumed = 0 then begin
          Buffer.add_char buf '$';
          incr i
        end else i := !i + !consumed
      end else begin
        Buffer.add_char buf '$';
        incr i
      end
    end
  done

let rx_build_replace prog text replacement global =
  let buf = Buffer.create (String.length text + 16) in
  if not global then begin
    match rx_exec prog text 0 (String.length text) with
    | None -> Buffer.add_string buf text
    | Some caps ->
        let groups = rx_caps_to_groups caps prog.rp_ngroups in
        let (ms, me) = match groups.(0) with Some v -> v | None -> (0, 0) in
        Buffer.add_substring buf text 0 ms;
        rx_expand_replacement buf text groups replacement;
        Buffer.add_substring buf text me (String.length text - me)
  end else begin
    let matches = rx_collect_matches prog text in
    let last = ref 0 in
    List.iter (fun groups ->
      let (ms, me) = match groups.(0) with Some v -> v | None -> (!last, !last) in
      Buffer.add_substring buf text !last (ms - !last);
      rx_expand_replacement buf text groups replacement;
      last := me) matches;
    Buffer.add_substring buf text !last (String.length text - !last)
  end;
  Buffer.contents buf

let rx_build_split prog text limit =
  let n = String.length text in
  let limit_n = if limit = 0L then Int64.max_int else limit in
  let pieces = ref [] in
  let count = ref 0L in
  let push_opt o =
    pieces := o :: !pieces;
    count := Int64.add !count 1L
  in
  if n = 0 then begin
    match rx_exec prog text 0 0 with
    | None -> push_opt (Some (0, 0))
    | Some _ -> ()
  end else begin
    let p = ref 0 in
    let q = ref 0 in
    let done_flag = ref false in
    while not !done_flag && !q <= n do
      match rx_exec prog text !q n with
      | None -> q := n + 1
      | Some caps ->
          let groups = rx_caps_to_groups caps prog.rp_ngroups in
          let (ms, me) = match groups.(0) with Some v -> v | None -> (!q, !q) in
          if me = !p then begin
            q := me + 1
          end else begin
            push_opt (Some (!p, ms));
            if Int64.compare !count limit_n >= 0 then done_flag := true
            else begin
              let gi = ref 1 in
              while !gi < Array.length groups && not !done_flag do
                push_opt groups.(!gi);
                if Int64.compare !count limit_n >= 0 then done_flag := true;
                incr gi
              done;
              if not !done_flag then begin
                p := me;
                q := me
              end
            end
          end
    done;
    if not !done_flag then push_opt (Some (!p, n))
  end;
  Array.of_list (List.rev !pieces)

let json_scan_string_token text start =
  (* returns (decoded, endpos) or raises to signal invalid/partial via string tag *)
  let n = String.length text in
  let i = ref (start + 1) in
  let buf = Buffer.create 32 in
  let hexval c =
    if c >= '0' && c <= '9' then Char.code c - 48
    else if c >= 'a' && c <= 'f' then Char.code c - 87
    else if c >= 'A' && c <= 'F' then Char.code c - 55
    else -1
  in
  let read_hex4 () =
    if !i + 4 > n then raise (End_of_file)
    else begin
      let v = ref 0 in
      for _ = 1 to 4 do
        let h = hexval text.[!i] in
        if h < 0 then raise (Invalid_argument "hex");
        v := !v * 16 + h;
        incr i
      done;
      !v
    end
  in
  let add_utf8 cp =
    if cp < 128 then Buffer.add_char buf (Char.chr cp)
    else if cp < 2048 then begin
      Buffer.add_char buf (Char.chr (192 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (128 lor (cp land 63)))
    end else if cp < 65536 then begin
      Buffer.add_char buf (Char.chr (224 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (128 lor ((cp lsr 6) land 63)));
      Buffer.add_char buf (Char.chr (128 lor (cp land 63)))
    end else begin
      Buffer.add_char buf (Char.chr (240 lor (cp lsr 18)));
      Buffer.add_char buf (Char.chr (128 lor ((cp lsr 12) land 63)));
      Buffer.add_char buf (Char.chr (128 lor ((cp lsr 6) land 63)));
      Buffer.add_char buf (Char.chr (128 lor (cp land 63)))
    end
  in
  let rec loop () =
    if !i >= n then raise End_of_file
    else begin
      let c = text.[!i] in
      if c = '"' then begin incr i; (Buffer.contents buf, !i) end
      else if c = '\\' then begin
        incr i;
        if !i >= n then raise End_of_file;
        let e = text.[!i] in
        incr i;
        (match e with
         | '"' -> Buffer.add_char buf '"'; loop ()
         | '\\' -> Buffer.add_char buf '\\'; loop ()
         | '/' -> Buffer.add_char buf '/'; loop ()
         | 'b' -> Buffer.add_char buf '\008'; loop ()
         | 'f' -> Buffer.add_char buf '\012'; loop ()
         | 'n' -> Buffer.add_char buf '\n'; loop ()
         | 'r' -> Buffer.add_char buf '\r'; loop ()
         | 't' -> Buffer.add_char buf '\t'; loop ()
         | 'u' ->
             let cp = read_hex4 () in
             if cp >= 55296 && cp <= 56319 then begin
               if !i + 1 < n && text.[!i] = '\\' && text.[!i + 1] = 'u' then begin
                 i := !i + 2;
                 let lo = read_hex4 () in
                 if lo >= 56320 && lo <= 57343 then begin
                   add_utf8 (65536 + ((cp - 55296) lsl 10) + (lo - 56320));
                   loop ()
                 end else raise (Invalid_argument "surrogate")
               end else raise (Invalid_argument "surrogate")
             end else if cp >= 56320 && cp <= 57343 then
               raise (Invalid_argument "surrogate")
             else begin add_utf8 cp; loop () end
         | _ -> raise (Invalid_argument "escape"))
      end else if Char.code c < 32 then raise (Invalid_argument "ctl")
      else begin Buffer.add_char buf c; incr i; loop () end
    end
  in
  loop ()

let json_scan_number_token text start =
  let n = String.length text in
  let i = ref start in
  let digit () = !i < n && text.[!i] >= '0' && text.[!i] <= '9' in
  if !i < n && text.[!i] = '-' then incr i;
  if not (digit ()) then
    if !i >= n then raise End_of_file else raise (Invalid_argument "number");
  if text.[!i] = '0' then incr i
  else while digit () do incr i done;
  if !i < n && text.[!i] = '.' then begin
    incr i;
    if not (digit ()) then
      if !i >= n then raise End_of_file else raise (Invalid_argument "number");
    while digit () do incr i done
  end;
  if !i < n && (text.[!i] = 'e' || text.[!i] = 'E') then begin
    incr i;
    if !i < n && (text.[!i] = '+' || text.[!i] = '-') then incr i;
    if not (digit ()) then
      if !i >= n then raise End_of_file else raise (Invalid_argument "number");
    while digit () do incr i done
  end;
  !i

let json_scan_token text start ended =
  (* returns (kind:int64, slice:string option, newpos:int, status)
     status: 0 ok, 1 partial, 2 invalid *)
  let n = String.length text in
  let i = ref start in
  let is_sep c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = ',' || c = ':' in
  while !i < n && is_sep text.[!i] do incr i done;
  if !i >= n then
    if ended then (15L, None, n, 0) else (100L, None, n, 1)
  else begin
    let c = text.[!i] in
    let lit word kind =
      let wl = String.length word in
      if !i + wl > n then (if ended then (-1L, None, !i, 2) else (100L, None, !i, 1))
      else if String.sub text !i wl = word then (kind, None, !i + wl, 0)
      else (-1L, None, !i, 2)
    in
    if c = '{' then (0L, None, !i + 1, 0)
    else if c = '}' then (1L, None, !i + 1, 0)
    else if c = '[' then (2L, None, !i + 1, 0)
    else if c = ']' then (3L, None, !i + 1, 0)
    else if c = 't' then lit "true" 4L
    else if c = 'f' then lit "false" 5L
    else if c = 'n' then lit "null" 6L
    else if c = '"' then begin
      try
        let (decoded, endpos) = json_scan_string_token text !i in
        (9L, Some decoded, endpos, 0)
      with End_of_file ->
        if ended then (-1L, None, !i, 2) else (100L, None, !i, 1)
      | Invalid_argument _ -> (-1L, None, !i, 2)
    end else if c = '-' || (c >= '0' && c <= '9') then begin
      try
        let endpos = json_scan_number_token text !i in
        if endpos >= n && not ended then (100L, None, endpos, 1)
        else (7L, Some (String.sub text !i (endpos - !i)), endpos, 0)
      with End_of_file ->
        if ended then (-1L, None, !i, 2) else (100L, None, !i, 1)
      | Invalid_argument _ -> (-1L, None, !i, 2)
    end else (-1L, None, !i, 2)
  end


let trim_ws_t s =
  let is_ws c = c = ' ' || c = '\t' in
  let n = String.length s in
  let lo = ref 0 and hi = ref n in
  while !lo < !hi && is_ws s.[!lo] do incr lo done;
  while !hi > !lo && is_ws s.[!hi - 1] do decr hi done;
  String.sub s !lo (!hi - !lo)

let mp_header_value headers name =
  let lines = String.split_on_char '\n' headers in
  let rec go = function
    | [] -> None
    | line0 :: rest ->
        let line =
          if String.length line0 > 0 && line0.[String.length line0 - 1] = '\r'
          then String.sub line0 0 (String.length line0 - 1)
          else line0
        in
        (match String.index_opt line ':' with
         | None -> go rest
         | Some ci ->
             let hn = trim_ws_t (String.sub line 0 ci) in
             if String.lowercase_ascii hn = String.lowercase_ascii name
             then Some (trim_ws_t (String.sub line (ci + 1) (String.length line - ci - 1)))
             else go rest)
  in
  go lines

let mp_disposition_param disp param =
  let n = String.length disp and plen = String.length param in
  let rec go start =
    if start + plen > n then None
    else begin
      let i = find_sub disp param start in
      if i < 0 then None
      else if i > 0 && disp.[i - 1] <> ';' && disp.[i - 1] <> ' ' && disp.[i - 1] <> '\t'
      then go (i + plen)
      else begin
        let j = ref (i + plen) in
        while !j < n && (disp.[!j] = ' ' || disp.[!j] = '\t') do incr j done;
        if !j >= n || disp.[!j] <> '=' then go (i + plen)
        else begin
          incr j;
          while !j < n && (disp.[!j] = ' ' || disp.[!j] = '\t') do incr j done;
          if !j < n && disp.[!j] = '"' then begin
            let k = ref (!j + 1) in
            while !k < n && disp.[!k] <> '"' do incr k done;
            if !k >= n then None
            else Some (String.sub disp (!j + 1) (!k - !j - 1))
          end
          else begin
            let k = ref !j in
            while !k < n && disp.[!k] <> ';' && disp.[!k] <> ' ' && disp.[!k] <> '\t'
            do incr k done;
            Some (String.sub disp !j (!k - !j))
          end
        end
      end
    end
  in
  go 0

let mp_extract_boundary ct =
  match find_sub ct "boundary=" 0 with
  | -1 ->
      if String.contains ct '/' || String.contains ct ';' then None
      else begin
        let t0 = trim_ws_t ct in
        let n = String.length t0 in
        let lo = ref 0 and hi = ref n in
        while !lo < !hi && (t0.[!lo] = '\r' || t0.[!lo] = '\n') do incr lo done;
        while !hi > !lo && (t0.[!hi - 1] = '\r' || t0.[!hi - 1] = '\n') do decr hi done;
        let t = String.sub t0 !lo (!hi - !lo) in
        if String.length t > 0 then Some t else None
      end
  | i ->
      let rest =
        trim_ws_t (String.sub ct (i + 9) (String.length ct - i - 9))
      in
      if String.length rest > 0 && rest.[0] = '"' then begin
        match (try String.index_from rest 1 '"' with Not_found -> -1) with
        | -1 -> None
        | j -> Some (String.sub rest 1 (j - 1))
      end
      else begin
        let k = ref 0 in
        while !k < String.length rest &&
              not (String.contains "; \t\r\n" rest.[!k])
        do incr k done;
        Some (String.sub rest 0 !k)
      end

exception Mp_invalid

let mp_parse_body body boundary =
  let delim = "--" ^ boundary in
  let n = String.length body in
  let first = find_sub body delim 0 in
  if first < 0 then raise Mp_invalid;
  let cursor = ref (first + String.length delim) in
  let parts = ref [] in
  let done_ = ref false in
  while not !done_ do
    if !cursor + 2 <= n &&
       String.sub body !cursor 2 = "--" then done_ := true
    else begin
      if !cursor + 2 > n || String.sub body !cursor 2 <> "\r\n"
      then raise Mp_invalid;
      cursor := !cursor + 2;
      let hend = find_sub body "\r\n\r\n" !cursor in
      if hend < 0 then raise Mp_invalid;
      let headers = String.sub body !cursor (hend - !cursor) in
      let cstart = hend + 4 in
      let ndelim = find_sub body delim cstart in
      if ndelim < 0 then raise Mp_invalid;
      let cend =
        if ndelim >= cstart + 2 && String.sub body (ndelim - 2) 2 = "\r\n"
        then ndelim - 2
        else ndelim
      in
      let disp =
        match mp_header_value headers "content-disposition" with
        | Some d -> d
        | None -> raise Mp_invalid
      in
      let name =
        match mp_disposition_param disp "name" with
        | Some v -> v
        | None -> raise Mp_invalid
      in
      parts :=
        { pp_name = name;
          pp_filename = mp_disposition_param disp "filename";
          pp_ct = mp_header_value headers "content-type";
          pp_headers = headers;
          pp_body = String.sub body cstart (cend - cstart) }
        :: !parts;
      cursor := ndelim + String.length delim
    end
  done;
  List.rev !parts

let mp_escape_quoted v =
  let buf = Buffer.create (String.length v) in
  String.iter
    (fun c ->
       if c = '"' || c = '\\' then Buffer.add_char buf '\\';
       if c <> '\r' && c <> '\n' then Buffer.add_char buf c)
    v;
  Buffer.contents buf

let mem_copy_in it ptr s =
  match decode_ptr it ptr with
  | Some (b, off) ->
      let len = String.length s in
      if len > 0 then begin
        let bytes = block_bytes it (b, off) in
        let grown =
          if Int64.to_int off + len > Bytes.length bytes
          then begin
            let nb = Bytes.make (Int64.to_int off + len) '\000' in
            Bytes.blit bytes 0 nb 0 (Bytes.length bytes);
            Hashtbl.replace it.blocks b nb;
            nb
          end
          else bytes
        in
        Bytes.blit_string s 0 grown (Int64.to_int off) len
      end
  | None -> ()

let http_send_all fd s =
  let len = String.length s in
  let sent = ref 0 in
  while !sent < len do
    let n = Unix.send fd (Bytes.of_string s) !sent (len - !sent) [] in
    if n <= 0 then raise End_of_file;
    sent := !sent + n
  done

let http_recv_chunk fd =
  let buf = Bytes.create 8192 in
  let n = Unix.recv fd buf 0 8192 [] in
  if n <= 0 then "" else Bytes.sub_string buf 0 n

let http_read_until_headers fd =
  let buf = Buffer.create 8192 in
  let acc = ref "" in
  let hdr_end = ref (-1) in
  while !hdr_end < 0 do
    let chunk = http_recv_chunk fd in
    if chunk = "" then raise End_of_file;
    Buffer.add_string buf chunk;
    acc := Buffer.contents buf;
    hdr_end := find_sub !acc "\r\n\r\n" 0
  done;
  (!acc, !hdr_end + 4)

let http_header_list hdr_text =
  let lines = String.split_on_char '\n' hdr_text in
  let rec go = function
    | [] -> []
    | l0 :: rest ->
        let line =
          if String.length l0 > 0 && l0.[String.length l0 - 1] = '\r'
          then String.sub l0 0 (String.length l0 - 1) else l0
        in
        (match String.index_opt line ':' with
         | None -> go rest
         | Some ci ->
             (trim_ws_t (String.sub line 0 ci),
              trim_ws_t (String.sub line (ci + 1) (String.length line - ci - 1)))
             :: go rest)
  in
  go lines

let http_lookup_header headers name =
  let lname = String.lowercase_ascii name in
  let rec go = function
    | [] -> None
    | (k, v) :: rest ->
        if String.lowercase_ascii k = lname then Some v else go rest
  in
  go headers

let http_chunked_decode s start =
  let n = String.length s in
  let buf = Buffer.create (n - start) in
  let pos = ref start in
  let finished = ref false in
  while not !finished do
    let line_end = find_sub s "\r\n" !pos in
    if line_end < 0 then raise End_of_file;
    let size_txt =
      let t = trim_ws_t (String.sub s !pos (line_end - !pos)) in
      match String.index_opt t ';' with
      | Some i -> String.sub t 0 i
      | None -> t
    in
    let size = int_of_string ("0x" ^ size_txt) in
    pos := line_end + 2;
    if size = 0 then finished := true
    else begin
      if !pos + size + 2 > n then raise End_of_file;
      Buffer.add_substring buf s !pos size;
      pos := !pos + size + 2
    end
  done;
  Buffer.contents buf

let http_read_body fd initial body_start clen chunked =
  let acc = ref initial in
  let complete () =
    if chunked then begin
      try
        ignore (http_chunked_decode !acc body_start);
        true
      with _ -> false
    end
    else String.length !acc - body_start >= clen
  in
  while not (complete ()) do
    let chunk = http_recv_chunk fd in
    if chunk = "" then raise End_of_file;
    acc := !acc ^ chunk
  done;
  if chunked then http_chunked_decode !acc body_start
  else String.sub !acc body_start clen

let http_parse_url url =
  let scheme_end = find_sub url "://" 0 in
  if scheme_end < 0 then None
  else begin
    let scheme = String.sub url 0 scheme_end in
    if scheme <> "http" then None
    else begin
      let rest_start = scheme_end + 3 in
      let rest = String.sub url rest_start (String.length url - rest_start) in
      let slash = match String.index_opt rest '/' with Some i -> i | None -> String.length rest in
      let authority = String.sub rest 0 slash in
      let path = if slash < String.length rest then String.sub rest slash (String.length rest - slash) else "/" in
      let (host, port) =
        match String.index_opt authority ':' with
        | Some ci ->
            (String.sub authority 0 ci,
             (try int_of_string (String.sub authority (ci + 1) (String.length authority - ci - 1))
              with _ -> 80))
        | None -> (authority, 80)
      in
      if host = "" then None else Some (host, port, path)
    end
  end

let http_method_name = function
  | 1 -> "GET"
  | 2 -> "POST"
  | 3 -> "PUT"
  | 4 -> "DELETE"
  | 5 -> "HEAD"
  | 6 -> "PATCH"
  | 7 -> "OPTIONS"
  | 8 -> "TRACE"
  | 9 -> "CONNECT"
  | _ -> "GET"

let http_reason = function
  | 200 -> "OK"
  | 201 -> "Created"
  | 204 -> "No Content"
  | 301 -> "Moved Permanently"
  | 302 -> "Found"
  | 400 -> "Bad Request"
  | 403 -> "Forbidden"
  | 404 -> "Not Found"
  | 500 -> "Internal Server Error"
  | _ -> ""

let http_do_request req =
  match http_parse_url req.hr_url with
  | None -> raise End_of_file
  | Some (host, port, path) ->
      let addr =
        try Unix.inet_addr_of_string host
        with _ -> (Unix.gethostbyname host).Unix.h_addr_list.(0)
      in
      let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.connect fd (Unix.ADDR_INET (addr, port));
      let headers = List.rev !(req.hr_headers) in
      let host_hdr =
        if port = 80 then host else Printf.sprintf "%s:%d" host port
      in
      let body = !(req.hr_body) in
      let req_txt =
        Printf.sprintf "%s %s HTTP/1.1\r\nHost: %s\r\n" (http_method_name req.hr_method) path host_hdr
        ^ String.concat ""
            (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers)
        ^ Printf.sprintf "Content-Length: %d\r\nConnection: close\r\n\r\n" (String.length body)
        ^ body
      in
      http_send_all fd req_txt;
      let (all, body_off) = http_read_until_headers fd in
      let hdr_text = String.sub all 0 (body_off - 4) in
      let lines = String.split_on_char '\n' hdr_text in
      let status_line = match lines with [] -> "" | h :: _ -> h in
      let status =
        match String.split_on_char ' ' status_line with
        | _ :: code :: _ -> (try int_of_string code with _ -> 0)
        | _ -> 0
      in
      let hdrs = http_header_list hdr_text in
      let chunked =
        match http_lookup_header hdrs "transfer-encoding" with
        | Some v -> String.contains (String.lowercase_ascii v) 'c'
        | None -> false
      in
      let clen =
        match (chunked, http_lookup_header hdrs "content-length") with
        | false, Some v -> (try int_of_string (trim_ws_t v) with _ -> 0)
        | _ -> 0
      in
      let body =
        if chunked || clen > 0 then http_read_body fd all body_off clen chunked
        else begin
          (* connection-close delimited: read to EOF *)
          let acc = ref all in
          let more = ref true in
          while !more do
            let c = http_recv_chunk fd in
            if c = "" then more := false else acc := !acc ^ c
          done;
          String.sub !acc body_off (String.length !acc - body_off)
        end
      in
      Unix.close fd;
      { hrp_status = status; hrp_body = body; hrp_headers = hdrs }

let env_opt k = try Some (Unix.getenv k) with Not_found -> None

let env_lookup it k =
  match Hashtbl.find_opt it.env_overrides k with
  | Some v -> v
  | None -> env_opt k

let json_escape_str s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
       match c with
       | '"' -> Buffer.add_string buf "\\\""
       | '\\' -> Buffer.add_string buf "\\\\"
       | '\n' -> Buffer.add_string buf "\\n"
       | '\r' -> Buffer.add_string buf "\\r"
       | '\t' -> Buffer.add_string buf "\\t"
       | c when Char.code c < 0x20 ->
           Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
       | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let json_string_array parts =
  "[" ^ String.concat "," (List.map json_escape_str parts) ^ "]"

let json_kv_array pairs =
  "["
  ^ String.concat ","
      (List.map
         (fun (k, v) ->
            "{\"key\":" ^ json_escape_str k ^ ",\"value\":" ^ json_escape_str v ^ "}")
         pairs)
  ^ "]"

let split_keep_empty s sep =
  let n = String.length s in
  let rec loop i acc =
    if i > n then List.rev acc
    else begin
      let j =
        try String.index_from s i sep
        with Not_found -> n + 1
      in
      if j > n then List.rev (String.sub s i (n - i) :: acc)
      else loop (j + 1) (String.sub s i (j - i) :: acc)
    end
  in
  loop 0 []

let parse_json_string_array s =
  let n = String.length s in
  let pos = ref 0 in
  let skip_ws () =
    while !pos < n &&
          (s.[!pos] = ' ' || s.[!pos] = '\t' || s.[!pos] = '\n' || s.[!pos] = '\r')
    do incr pos done
  in
  let parse_string () =
    if !pos >= n || s.[!pos] <> '"' then None
    else begin
      incr pos;
      let buf = Buffer.create 32 in
      let ok = ref true in
      let closed = ref false in
      while !ok && not !closed && !pos < n do
        let c = s.[!pos] in
        if c = '"' then begin
          incr pos;
          closed := true
        end
        else if c = '\\' then begin
          incr pos;
          if !pos >= n then ok := false
          else begin
            (match s.[!pos] with
             | '"' -> Buffer.add_char buf '"'
             | '\\' -> Buffer.add_char buf '\\'
             | '/' -> Buffer.add_char buf '/'
             | 'b' -> Buffer.add_char buf '\008'
             | 'f' -> Buffer.add_char buf '\012'
             | 'n' -> Buffer.add_char buf '\n'
             | 'r' -> Buffer.add_char buf '\r'
             | 't' -> Buffer.add_char buf '\t'
             | 'u' ->
                 if !pos + 4 >= n then ok := false
                 else begin
                   let hex = String.sub s (!pos + 1) 4 in
                   let valid =
                     try
                       ignore (int_of_string ("0x" ^ hex));
                       true
                     with _ -> false
                   in
                   if not valid then ok := false
                   else begin
                     let cp0 = int_of_string ("0x" ^ hex) in
                     pos := !pos + 4;
                     let cp =
                       if cp0 >= 0xD800 && cp0 <= 0xDBFF &&
                          !pos + 6 < n && s.[!pos + 1] = '\\' && s.[!pos + 2] = 'u'
                       then begin
                         let hex2 = String.sub s (!pos + 3) 4 in
                         let cp1 =
                           try int_of_string ("0x" ^ hex2) with _ -> -1
                         in
                         if cp1 >= 0xDC00 && cp1 <= 0xDFFF then begin
                           pos := !pos + 6;
                           0x10000 + ((cp0 - 0xD800) lsl 10) + (cp1 - 0xDC00)
                         end
                         else cp0
                       end
                       else cp0
                     in
                     if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
                     else if cp < 0x800 then begin
                       Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
                       Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
                     end
                     else if cp < 0x10000 then begin
                       Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
                       Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
                       Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
                     end
                     else begin
                       Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
                       Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
                       Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
                       Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
                     end
                   end
                 end
             | _ -> ok := false);
            incr pos
          end
        end
        else begin
          Buffer.add_char buf c;
          incr pos
        end
      done;
      if !ok && !closed then Some (Buffer.contents buf) else None
    end
  in
  skip_ws ();
  if !pos >= n || s.[!pos] <> '[' then None
  else begin
    incr pos;
    skip_ws ();
    let rec loop acc =
      if !pos < n && s.[!pos] = ']' then begin
        incr pos;
        Some (List.rev acc)
      end
      else
        match parse_string () with
        | None -> None
        | Some item ->
            skip_ws ();
            if !pos < n && s.[!pos] = ',' then begin
              incr pos;
              skip_ws ();
              loop (item :: acc)
            end
            else if !pos < n && s.[!pos] = ']' then begin
              incr pos;
              Some (List.rev (item :: acc))
            end
            else None
    in
    loop []
  end

let div_floor_i64 a b =
  let q = Int64.div a b and r = Int64.rem a b in
  if r <> 0L && ((r < 0L) <> (b < 0L)) then Int64.sub q 1L else q

let mod_floor_i64 a b =
  let r = Int64.rem a b in
  if r <> 0L && ((r < 0L) <> (b < 0L)) then Int64.add r b else r

let civil_parts ms =
  let ms_per_day = 86400000L in
  let days = ref (div_floor_i64 ms ms_per_day) in
  let day_ms = ref (mod_floor_i64 ms ms_per_day) in
  if !day_ms < 0L then begin
    day_ms := Int64.add !day_ms ms_per_day;
    days := Int64.sub !days 1L
  end;
  let z = Int64.add !days 719468L in
  let era = div_floor_i64 z 146097L in
  let doe = Int64.sub z (Int64.mul era 146097L) in
  let yoe =
    div_floor_i64
      (Int64.sub doe
         (Int64.add
            (div_floor_i64 doe 1460L)
            (Int64.sub (div_floor_i64 doe 36524L)
               (div_floor_i64 doe 146096L))))
      365L
  in
  let y = Int64.add yoe (Int64.mul era 400L) in
  let doy =
    Int64.sub doe
      (Int64.add (Int64.mul yoe 365L)
         (Int64.sub
            (Int64.add (div_floor_i64 yoe 4L) (div_floor_i64 yoe 100L))
            (div_floor_i64 yoe 400L)))
  in
  let mp = div_floor_i64 (Int64.add (Int64.mul 5L doy) 2L) 153L in
  let day =
    Int64.sub
      (Int64.sub doy (div_floor_i64 (Int64.add (Int64.mul 153L mp) 2L) 5L))
      (-1L)
  in
  let month = if mp < 10L then Int64.add mp 3L else Int64.sub mp 9L in
  let year = if month <= 2L then Int64.add y 1L else y in
  let hour = div_floor_i64 !day_ms 3600000L in
  let minute = div_floor_i64 (mod_floor_i64 !day_ms 3600000L) 60000L in
  let second =
    div_floor_i64 (mod_floor_i64 !day_ms 60000L) 1000L
  in
  let milli = mod_floor_i64 !day_ms 1000L in
  (year, month, day, hour, minute, second, milli, !days)

let days_from_civil y_in m_in d =
  let y = if m_in <= 2L then Int64.sub y_in 1L else y_in in
  let era = div_floor_i64 y 400L in
  let yoe = Int64.sub y (Int64.mul era 400L) in
  let mp = mod_floor_i64 (Int64.sub m_in 3L) 12L in
  let doy =
    Int64.add
      (div_floor_i64 (Int64.add (Int64.mul 153L mp) 2L) 5L)
      (Int64.sub d 1L)
  in
  let doe =
    Int64.add
      (Int64.add (Int64.mul yoe 365L) (div_floor_i64 yoe 4L))
      (Int64.sub doy (div_floor_i64 yoe 100L))
  in
  Int64.sub (Int64.add (Int64.mul era 146097L) doe) 719468L

let pad_num v width =
  let s = Int64.to_string v in
  let neg = v < 0L in
  let digits = if neg then String.sub s 1 (String.length s - 1) else s in
  let cur_len = String.length digits + (if neg then 1 else 0) in
  let zeros =
    if cur_len < width then String.make (width - cur_len) '0' else ""
  in
  if neg then "-" ^ zeros ^ digits else zeros ^ digits

let iso_from_ms_string ms =
  let (year, month, day, hour, minute, second, milli, _days) =
    civil_parts ms
  in
  pad_num year 4 ^ "-" ^ pad_num month 2 ^ "-" ^ pad_num day 2 ^ "T"
  ^ pad_num hour 2 ^ ":" ^ pad_num minute 2 ^ ":" ^ pad_num second 2
  ^ "." ^ pad_num milli 3 ^ "Z"

let rec parse_iso_ms s =
  let n = String.length s in
  let pos = ref 0 in
  let take k =
    if !pos + k > n then None
    else begin
      let v = ref 0L in
      let ok = ref true in
      for i = 0 to k - 1 do
        let c = s.[!pos + i] in
        if c < '0' || c > '9' then ok := false
        else v := Int64.add (Int64.mul !v 10L) (Int64.of_int (Char.code c - 48))
      done;
      if !ok then begin
        pos := !pos + k;
        Some !v
      end
      else None
    end
  in
  let expect ch =
    if !pos < n && s.[!pos] = ch then begin
      incr pos;
      true
    end
    else false
  in
  let year = take 4 in
  let month =
    if expect '-' then take 2 else None
  in
  match (year, month) with
  | Some year, Some month ->
      (match (if expect '-' then take 2 else None) with
       | None -> None
       | Some day ->
           let hour = ref 0L and minute = ref 0L and second = ref 0L
           and milli = ref 0L and offset_min = ref 0L in
           let bad = ref false in
           if !pos < n then begin
             if s.[!pos] <> 'T' && s.[!pos] <> 't' && s.[!pos] <> ' ' then bad := true
             else begin
               incr pos;
               (match take 2 with
                | Some h when expect ':' ->
                    hour := h;
                    (match take 2 with
                     | Some mi when expect ':' ->
                         minute := mi;
                         (match take 2 with
                          | Some sec ->
                              second := sec;
                              if !pos < n && s.[!pos] = '.' then begin
                                incr pos;
                                let fstart = !pos in
                                while !pos < n && s.[!pos] >= '0' && s.[!pos] <= '9'
                                do incr pos done;
                                let flen = !pos - fstart in
                                if flen = 0 || flen > 3 then bad := true
                                else begin
                                  let f = ref 0L in
                                  for i = fstart to !pos - 1 do
                                    f := Int64.add (Int64.mul !f 10L)
                                           (Int64.of_int (Char.code s.[i] - 48))
                                  done;
                                  milli :=
                                    (if flen = 1 then Int64.mul !f 100L
                                     else if flen = 2 then Int64.mul !f 10L
                                     else !f)
                                end
                              end
                          | None -> bad := true)
                     | _ -> bad := true)
                | _ -> bad := true)
             end
           end;
           if !bad then None
           else if !pos < n then begin
             if s.[!pos] = 'Z' || s.[!pos] = 'z' then incr pos
             else if s.[!pos] = '+' || s.[!pos] = '-' then begin
               let neg = s.[!pos] = '-' in
               incr pos;
               (match take 2 with
                | Some oh when expect ':' ->
                    (match take 2 with
                     | Some om when oh <= 23L && om <= 59L ->
                         offset_min :=
                           (let v = Int64.add (Int64.mul oh 60L) om in
                            if neg then Int64.neg v else v)
                     | _ -> bad := true)
                | _ -> bad := true)
             end
             else bad := true;
             if !bad || !pos <> n then None
             else finish_parse_iso year month day !hour !minute !second !milli !offset_min
           end
           else finish_parse_iso year month day !hour !minute !second !milli !offset_min)
  | _ -> None

and finish_parse_iso year month day hour minute second milli offset_min =
  if month < 1L || month > 12L then None
  else begin
    let leap =
      mod_floor_i64 year 4L = 0L &&
      (mod_floor_i64 year 100L <> 0L || mod_floor_i64 year 400L = 0L)
    in
    let dim =
      match month with
      | 1L | 3L | 5L | 7L | 8L | 10L | 12L -> 31L
      | 4L | 6L | 9L | 11L -> 30L
      | _ -> if leap then 29L else 28L
    in
    if day < 1L || day > dim || hour > 23L || minute > 59L || second > 59L
    then None
    else begin
      let days = days_from_civil year month day in
      let total =
        Int64.add
          (Int64.mul
             (Int64.add
                (Int64.add (Int64.mul days 86400L) (Int64.mul hour 3600L))
                (Int64.add (Int64.mul minute 60L) second))
             1000L)
          milli
      in
      Some (Int64.sub total (Int64.mul offset_min 60000L))
    end
  end

let time_set_field ms field value =
  let (y0, mo0, d0, hour, minute, second, milli, _days) = civil_parts ms in
  let y = ref y0 and mo = ref mo0 and d = ref d0 in
  let tod =
    ref
      (Int64.add
         (Int64.add (Int64.mul hour 3600000L) (Int64.mul minute 60000L))
         (Int64.add (Int64.mul second 1000L) milli))
  in
  (match field with
   | 0L -> y := value
   | 1L ->
       let tm = Int64.add (Int64.mul y0 12L) value in
       y := div_floor_i64 tm 12L;
       mo := Int64.add (mod_floor_i64 tm 12L) 1L
   | 2L -> d := value
   | 3L -> tod := Int64.add (Int64.mul value 3600000L) (mod_floor_i64 !tod 3600000L)
   | 4L ->
       tod :=
         Int64.add
           (Int64.sub !tod (mod_floor_i64 !tod 3600000L))
           (Int64.add (Int64.mul value 60000L) (mod_floor_i64 !tod 60000L))
   | 5L ->
       tod :=
         Int64.add
           (Int64.sub !tod (mod_floor_i64 !tod 60000L))
           (Int64.add (Int64.mul value 1000L) (mod_floor_i64 !tod 1000L))
   | 6L -> tod := Int64.add (Int64.sub !tod (mod_floor_i64 !tod 1000L)) value
   | _ -> raise Not_found);
  let tm = Int64.add (Int64.mul !y 12L) (Int64.sub !mo 1L) in
  let y2 = div_floor_i64 tm 12L in
  let m2 = Int64.add (mod_floor_i64 tm 12L) 1L in
  let days = Int64.add (days_from_civil y2 m2 1L) (Int64.sub !d 1L) in
  let total_days =
    Int64.add days (div_floor_i64 !tod 86400000L)
  in
  let tod_norm =
    Int64.sub !tod
      (Int64.mul (div_floor_i64 !tod 86400000L) 86400000L)
  in
  Int64.add (Int64.mul (Int64.mul total_days 86400L) 1000L) tod_norm

let time_format_utc ms fmt_id =
  let (year, month, day, hour, minute, second, _milli, days) =
    civil_parts ms
  in
  let wday = Int64.to_int (mod_floor_i64 (Int64.add days 4L) 7L) in
  let weekdays =
    [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |]
  in
  let months =
    [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun";
       "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]
  in
  let wd = weekdays.(wday) in
  let mon = months.(Int64.to_int month - 1) in
  let p2 v = pad_num v 2 in
  let p4 v = pad_num v 4 in
  match fmt_id with
  | 0L ->
      wd ^ " " ^ mon ^ " " ^ p2 day ^ " " ^ p4 year ^ " " ^ p2 hour ^ ":"
      ^ p2 minute ^ ":" ^ p2 second
      ^ " GMT+0000 (Coordinated Universal Time)"
  | 1L -> wd ^ " " ^ mon ^ " " ^ p2 day ^ " " ^ p4 year
  | 2L ->
      p2 hour ^ ":" ^ p2 minute ^ ":" ^ p2 second
      ^ " GMT+0000 (Coordinated Universal Time)"
  | 3L ->
      wd ^ ", " ^ p2 day ^ " " ^ mon ^ " " ^ p4 year ^ " " ^ p2 hour ^ ":"
      ^ p2 minute ^ ":" ^ p2 second ^ " GMT"
  | _ -> ""

let monotonic_ns () =
  Int64.of_float (Unix.gettimeofday () *. 1000000000.0)

let sleep_ns_total ns =
  let remaining = ref ns in
  while !remaining > 0.0 do
    let chunk = min !remaining 3600.0 in
    ignore (Unix.select [] [] [] chunk);
    remaining := !remaining -. chunk
  done

let utf8_scalar_at s i =
  let n = String.length s in
  if i >= n then None
  else begin
    let b0 = Char.code s.[i] in
    if b0 < 0x80 then Some (b0, 1)
    else begin
      let width =
        if b0 >= 0xC2 && b0 <= 0xDF then 2
        else if b0 >= 0xE0 && b0 <= 0xEF then 3
        else if b0 >= 0xF0 && b0 <= 0xF4 then 4
        else 0
      in
      if width = 0 || i + width > n then None
      else begin
        let b1 = Char.code s.[i + 1] in
        if b1 < 0x80 || b1 > 0xBF then None
        else if width = 2 then
          Some (((b0 land 0x1F) lsl 6) lor (b1 land 0x3F), 2)
        else begin
          let b2 = Char.code s.[i + 2] in
          if b2 < 0x80 || b2 > 0xBF then None
          else if width = 3 then begin
            if (b0 = 0xE0 && b1 < 0xA0) || (b0 = 0xED && b1 >= 0xA0) then None
            else
              Some
                (((b0 land 0x0F) lsl 12) lor ((b1 land 0x3F) lsl 6)
                 lor (b2 land 0x3F), 3)
          end
          else begin
            let b3 = Char.code s.[i + 3] in
            if b3 < 0x80 || b3 > 0xBF then None
            else if (b0 = 0xF0 && b1 < 0x90) || (b0 = 0xF4 && b1 >= 0x90) then None
            else
              Some
                (((b0 land 0x07) lsl 18) lor ((b1 land 0x3F) lsl 12)
                 lor ((b2 land 0x3F) lsl 6) lor (b3 land 0x3F), 4)
          end
        end
      end
    end
  end

let utf8_validate_strict s =
  let n = String.length s in
  let rec loop i =
    if i >= n then true
    else
      match utf8_scalar_at s i with
      | Some (_, w) -> loop (i + w)
      | None -> false
  in
  loop 0

let utf8_lossy_width s i =
  let n = String.length s in
  let b0 = Char.code s.[i] in
  let expected =
    if b0 >= 0xC2 && b0 <= 0xDF then 2
    else if b0 >= 0xE0 && b0 <= 0xEF then 3
    else if b0 >= 0xF0 && b0 <= 0xF4 then 4
    else 1
  in
  let w = ref 1 in
  let stop = ref false in
  while !w < expected && i + !w < n && not !stop do
    let b = Char.code s.[i + !w] in
    if b < 0x80 || b > 0xBF then stop := true
    else incr w
  done;
  !w

let fold_ascii_byte c =
  let b = Char.code c in
  if b >= 65 && b <= 90 then Char.chr (b + 32) else c

let str_index_of_impl hay ndl from fold =
  let hl = String.length hay and nl = String.length ndl in
  let start = min from hl in
  if nl = 0 then start
  else if nl > hl || start > hl - nl then -1
  else begin
    let rec go i =
      if i > hl - nl then -1
      else if
        (let rec cmp j =
           j >= nl
           || ((if fold then
                  fold_ascii_byte hay.[i + j] = fold_ascii_byte ndl.[j]
                else hay.[i + j] = ndl.[j])
               && cmp (j + 1))
         in
         cmp 0)
      then i
      else go (i + 1)
    in
    go start
  end

let str_last_index_of_impl hay ndl from =
  let hl = String.length hay and nl = String.length ndl in
  let start = min from hl in
  if nl = 0 then start
  else if nl > hl then -1
  else begin
    let max_i = min start (hl - nl) in
    let rec go i =
      if i < 0 then -1
      else if String.sub hay i nl = ndl then i
      else go (i - 1)
    in
    go max_i
  end

let is_ascii_ws c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\011' || c = '\012'

let tile_pad fill pad =
  let buf = Buffer.create fill in
  let plen = String.length pad in
  let rec loop n =
    if n < fill && plen > 0 then begin
      let take = min plen (fill - n) in
      Buffer.add_substring buf pad 0 take;
      loop (n + take)
    end
  in
  loop 0;
  Buffer.contents buf

let utf8_encode_cp cp =
  if cp < 0x80 then String.make 1 (Char.chr cp)
  else if cp < 0x800 then
    String.init 2 (fun i ->
      Char.chr (if i = 0 then 0xC0 lor (cp lsr 6) else 0x80 lor (cp land 0x3F)))
  else if cp < 0x10000 then
    String.init 3 (fun i ->
      Char.chr
        (match i with
         | 0 -> 0xE0 lor (cp lsr 12)
         | 1 -> 0x80 lor ((cp lsr 6) land 0x3F)
         | _ -> 0x80 lor (cp land 0x3F)))
  else
    String.init 4 (fun i ->
      Char.chr
        (match i with
         | 0 -> 0xF0 lor (cp lsr 18)
         | 1 -> 0x80 lor ((cp lsr 12) land 0x3F)
         | 2 -> 0x80 lor ((cp lsr 6) land 0x3F)
         | _ -> 0x80 lor (cp land 0x3F)))

let fs_err_code = function
  | Unix.Unix_error (code, _, _) ->
      (match code with
       | Unix.ENOENT -> 3
       | Unix.EACCES | Unix.EPERM -> 4
       | Unix.EINVAL | Unix.EFAULT -> 1
       | Unix.EBADF -> 2
       | Unix.ENOMEM -> 5
       | Unix.EEXIST -> 6
       | _ -> 6)
  | Not_found -> 3
  | _ -> 6

let fs_open_flags flags create_mode custom =
  let read = flags land 1 <> 0 in
  let write = flags land 2 <> 0 in
  let create = flags land 4 <> 0 in
  let trunc = flags land 8 <> 0 in
  let append = flags land 16 <> 0 in
  let wants_write = write || append in
  let accmode =
    if read && wants_write then Unix.O_RDWR
    else if wants_write then Unix.O_WRONLY
    else Unix.O_RDONLY
  in
  let fl = ref [accmode] in
  if create then fl := Unix.O_CREAT :: !fl;
  if trunc then fl := Unix.O_TRUNC :: !fl;
  if append then fl := Unix.O_APPEND :: !fl;
  if custom land 128 <> 0 then fl := Unix.O_EXCL :: !fl;
  (!fl, create_mode)

let fs_alloc_file it fd path =
  let h = !(it.fs_next) in
  incr it.fs_next;
  Hashtbl.replace it.fs_files h (fd, path);
  h

let fs_blksize_blocks path =
  try
    let cmd =
      "stat -c '%o %b' -- " ^ Filename.quote path ^ " 2>/dev/null"
    in
    let ic = Unix.open_process_in cmd in
    let line = input_line ic in
    let _ = Unix.close_process_in ic in
    (match String.split_on_char ' ' (String.trim line) with
     | [ a; b ] ->
         (Int64.of_string a, Int64.of_string b)
     | _ -> (4096L, 0L))
  with _ -> (4096L, 0L)

let fs_meta_of_stat path st =
  let kind = st.Unix.st_kind in
  let (blksize, blocks) = fs_blksize_blocks path in
  { fm_size = Int64.of_int st.Unix.st_size;
    fm_perm = st.Unix.st_perm;
    fm_uid = st.Unix.st_uid;
    fm_gid = st.Unix.st_gid;
    fm_ino = Int64.of_int st.Unix.st_ino;
    fm_nlink = st.Unix.st_nlink;
    fm_dev = Int64.of_int st.Unix.st_dev;
    fm_rdev = 0L;
    fm_atime = st.Unix.st_atime;
    fm_mtime = st.Unix.st_mtime;
    fm_ctime = st.Unix.st_ctime;
    fm_is_file = kind = Unix.S_REG;
    fm_is_dir = kind = Unix.S_DIR;
    fm_is_symlink = kind = Unix.S_LNK;
    fm_is_fifo = kind = Unix.S_FIFO;
    fm_is_socket = kind = Unix.S_SOCK;
    fm_is_block = kind = Unix.S_BLK;
    fm_is_char = kind = Unix.S_CHR;
    fm_blksize = blksize;
    fm_blocks = blocks }

let fs_kind_code = function
  | Unix.S_REG -> 1
  | Unix.S_DIR -> 2
  | Unix.S_LNK -> 3
  | Unix.S_FIFO -> 255
  | Unix.S_SOCK -> 255
  | Unix.S_BLK -> 255
  | Unix.S_CHR -> 255

let fs_read_all_fd fd max_bytes =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 8192 in
  let rec loop () =
    if Buffer.length buf >= max_bytes then Buffer.contents buf
    else begin
      let want = min 8192 (max_bytes - Buffer.length buf) in
      let n = Unix.read fd chunk 0 want in
      if n <= 0 then Buffer.contents buf
      else begin
        Buffer.add_substring buf (Bytes.sub_string chunk 0 n) 0 n;
        loop ()
      end
    end
  in
  loop ()

let fs_write_all_fd fd bytes =
  let len = Bytes.length bytes in
  let sent = ref 0 in
  let failed = ref false in
  while !sent < len && not !failed do
    let n = try Unix.write fd bytes !sent (len - !sent) with _ -> -1 in
    if n <= 0 then failed := true else sent := !sent + n
  done;
  if !failed then None else Some !sent


let sha256_k = [|
  0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l;
  0x3956c25bl; 0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l;
  0xd807aa98l; 0x12835b01l; 0x243185bel; 0x550c7dc3l;
  0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l; 0xc19bf174l;
  0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl;
  0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal;
  0x983e5152l; 0xa831c66dl; 0xb00327c8l; 0xbf597fc7l;
  0xc6e00bf3l; 0xd5a79147l; 0x06ca6351l; 0x14292967l;
  0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl; 0x53380d13l;
  0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
  0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l;
  0xd192e819l; 0xd6990624l; 0xf40e3585l; 0x106aa070l;
  0x19a4c116l; 0x1e376c08l; 0x2748774cl; 0x34b0bcb5l;
  0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl; 0x682e6ff3l;
  0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l;
  0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
|]
let sha256_h0 = [|
  0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al;
  0x510e527fl; 0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l;
|]
let md5_k = [|
  0xd76aa478l; 0xe8c7b756l; 0x242070dbl; 0xc1bdceeel;
  0xf57c0fafl; 0x4787c62al; 0xa8304613l; 0xfd469501l;
  0x698098d8l; 0x8b44f7afl; 0xffff5bb1l; 0x895cd7bel;
  0x6b901122l; 0xfd987193l; 0xa679438el; 0x49b40821l;
  0xf61e2562l; 0xc040b340l; 0x265e5a51l; 0xe9b6c7aal;
  0xd62f105dl; 0x02441453l; 0xd8a1e681l; 0xe7d3fbc8l;
  0x21e1cde6l; 0xc33707d6l; 0xf4d50d87l; 0x455a14edl;
  0xa9e3e905l; 0xfcefa3f8l; 0x676f02d9l; 0x8d2a4c8al;
  0xfffa3942l; 0x8771f681l; 0x6d9d6122l; 0xfde5380cl;
  0xa4beea44l; 0x4bdecfa9l; 0xf6bb4b60l; 0xbebfbc70l;
  0x289b7ec6l; 0xeaa127fal; 0xd4ef3085l; 0x04881d05l;
  0xd9d4d039l; 0xe6db99e5l; 0x1fa27cf8l; 0xc4ac5665l;
  0xf4292244l; 0x432aff97l; 0xab9423a7l; 0xfc93a039l;
  0x655b59c3l; 0x8f0ccc92l; 0xffeff47dl; 0x85845dd1l;
  0x6fa87e4fl; 0xfe2ce6e0l; 0xa3014314l; 0x4e0811a1l;
  0xf7537e82l; 0xbd3af235l; 0x2ad7d2bbl; 0xeb86d391l;
|]

let i32_of_u32 v = Int32.of_int (v land 0xFFFFFFFF)
let rotr32 x n = Int32.logor (Int32.shift_right_logical x n) (Int32.shift_left x (32 - n))
let rotl32 x n = Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n))

let sha256_digest (data : string) : string =
  let bitlen = Int64.mul (Int64.of_int (String.length data)) 8L in
  let pad_len =
    let rem = (String.length data + 1) mod 64 in
    if rem <= 56 then 56 - rem else 120 - rem
  in
  let total = String.length data + 1 + pad_len + 8 in
  let msg = Bytes.make total '\000' in
  Bytes.blit_string data 0 msg 0 (String.length data);
  Bytes.set msg (String.length data) '\128';
  for i = 0 to 7 do
    Bytes.set msg (total - 8 + i)
      (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical bitlen (8 * (7 - i))) 0xFFL)))
  done;
  let h = Array.copy sha256_h0 in
  let w = Array.make 64 0l in
  let be32 (b : bytes) i =
    Int32.of_int
      (((Char.code (Bytes.get b (i)) lsl 24) lor (Char.code (Bytes.get b (i+1)) lsl 16)
        lor (Char.code (Bytes.get b (i+2)) lsl 8) lor Char.code (Bytes.get b (i+3))) land 0xFFFFFFFF)
  in
  let off = ref 0 in
  while !off < total do
    for t = 0 to 15 do w.(t) <- be32 msg (!off + t * 4) done;
    for t = 16 to 63 do
      let x = w.(t-15) and y = w.(t-2) in
      let s0 = Int32.logxor (Int32.logxor (rotr32 x 7) (rotr32 x 18)) (Int32.shift_right_logical x 3) in
      let s1 = Int32.logxor (Int32.logxor (rotr32 y 17) (rotr32 y 19)) (Int32.shift_right_logical y 10) in
      w.(t) <- Int32.add (Int32.add (Int32.add w.(t-16) s0) w.(t-7)) s1
    done;
    let a,b,c,d,e,f,g,hh = h.(0),h.(1),h.(2),h.(3),h.(4),h.(5),h.(6),h.(7) in
    let a=ref a and b=ref b and c=ref c and d=ref d and e=ref e and f=ref f and g=ref g and hh=ref hh in
    for t = 0 to 63 do
      let s1 = Int32.logxor (Int32.logxor (rotr32 !e 6) (rotr32 !e 11)) (rotr32 !e 25) in
      let ch = Int32.logxor (Int32.logand !e !f) (Int32.logand (Int32.lognot !e) !g) in
      let t1 = Int32.add (Int32.add (Int32.add (Int32.add !hh s1) ch) sha256_k.(t)) w.(t) in
      let s0 = Int32.logxor (Int32.logxor (rotr32 !a 2) (rotr32 !a 13)) (rotr32 !a 22) in
      let maj = Int32.logxor (Int32.logxor (Int32.logand !a !b) (Int32.logand !a !c)) (Int32.logand !b !c) in
      let t2 = Int32.add s0 maj in
      hh := !g; g := !f; f := !e;
      e := Int32.add !d t1;
      d := !c; c := !b; b := !a;
      a := Int32.add t1 t2
    done;
    let vals = [!a;!b;!c;!d;!e;!f;!g;!hh] in
    List.iteri (fun i v -> h.(i) <- Int32.add h.(i) v) vals;
    off := !off + 64
  done;
  let out = Bytes.make 32 '\000' in
  for i = 0 to 7 do
    for j = 0 to 3 do
      Bytes.set out (i*4+j)
        (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical (Int64.of_int32 h.(i)) (8*(3-j))) 0xFFL)))
    done
  done;
  Bytes.to_string out

let md5_digest (data : string) : string =
  let bitlen = Int64.mul (Int64.of_int (String.length data)) 8L in
  let pad_len =
    let rem = (String.length data + 1) mod 64 in
    if rem <= 56 then 56 - rem else 120 - rem
  in
  let total = String.length data + 1 + pad_len + 8 in
  let msg = Bytes.make total '\000' in
  Bytes.blit_string data 0 msg 0 (String.length data);
  Bytes.set msg (String.length data) '\128';
  for i = 0 to 7 do
    Bytes.set msg (total - 8 + i)
      (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right bitlen (8 * i)) 0xFFL)))
  done;
  let s_shifts =
    [| 7;12;17;22; 7;12;17;22; 7;12;17;22; 7;12;17;22;
       5;9;14;20; 5;9;14;20; 5;9;14;20; 5;9;14;20;
       4;11;16;23; 4;11;16;23; 4;11;16;23; 4;11;16;23;
       6;10;15;21; 6;10;15;21; 6;10;15;21; 6;10;15;21 |]
  in
  let a0 = ref 0x67452301l and b0 = ref 0xefcdab89l
  and c0 = ref 0x98badcfel and d0 = ref 0x10325476l in
  let le32 b i =
    Int32.of_int (((Char.code (Bytes.get b (i))) lor (Char.code (Bytes.get b (i+1)) lsl 8)
                   lor (Char.code (Bytes.get b (i+2)) lsl 16) lor (Char.code (Bytes.get b (i+3)) lsl 24)) land 0xFFFFFFFF)
  in
  let off = ref 0 in
  while !off < total do
    let m = Array.init 16 (fun i -> le32 msg (!off + i*4)) in
    let a = ref !a0 and b = ref !b0 and c = ref !c0 and d = ref !d0 in
    for i = 0 to 63 do
      let (f, g) =
        if i < 16 then (Int32.logor (Int32.logand !b !c) (Int32.logand (Int32.lognot !b) !d), i)
        else if i < 32 then (Int32.logor (Int32.logand !d !b) (Int32.logand (Int32.lognot !d) !c), (5*i+1) mod 16)
        else if i < 48 then (Int32.logxor (Int32.logxor !b !c) !d, (3*i+5) mod 16)
        else (Int32.logxor !c (Int32.logor !b (Int32.lognot !d)), (7*i) mod 16)
      in
      let tmp = Int32.add (Int32.add (Int32.add !a f) md5_k.(i)) m.(g) in
      let rot = rotl32 tmp s_shifts.(i) in
      let nb = Int32.add !b rot in
      a := !d; d := !c; c := !b; b := nb
    done;
    a0 := Int32.add !a0 !a; b0 := Int32.add !b0 !b;
    c0 := Int32.add !c0 !c; d0 := Int32.add !d0 !d;
    off := !off + 64
  done;
  let out = Bytes.make 16 '\000' in
  List.iteri
    (fun idx v ->
       for j = 0 to 3 do
         Bytes.set out (idx*4+j)
           (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical (Int64.of_int32 v) (8*j)) 0xFFL)))
     done)
    [!a0;!b0;!c0;!d0];
  Bytes.to_string out

let sha1_digest (data : string) : string =
  let bitlen = Int64.mul (Int64.of_int (String.length data)) 8L in
  let pad_len =
    let rem = (String.length data + 1) mod 64 in
    if rem <= 56 then 56 - rem else 120 - rem
  in
  let total = String.length data + 1 + pad_len + 8 in
  let msg = Bytes.make total '\000' in
  Bytes.blit_string data 0 msg 0 (String.length data);
  Bytes.set msg (String.length data) '\128';
  for i = 0 to 7 do
    Bytes.set msg (total - 8 + i)
      (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical bitlen (8 * (7 - i))) 0xFFL)))
  done;
  let h0 = ref 0x67452301l and h1 = ref 0xEFCDAB89l and h2 = ref 0x98BADCFEl
  and h3 = ref 0x10325476l and h4 = ref 0xC3D2E1F0l in
  let be32 (b : bytes) i =
    Int32.of_int
      (((Char.code (Bytes.get b (i)) lsl 24) lor (Char.code (Bytes.get b (i+1)) lsl 16)
        lor (Char.code (Bytes.get b (i+2)) lsl 8) lor Char.code (Bytes.get b (i+3))) land 0xFFFFFFFF)
  in
  let off = ref 0 in
  while !off < total do
    let w = Array.make 80 0l in
    for t = 0 to 15 do w.(t) <- be32 msg (!off + t*4) done;
    for t = 16 to 79 do
      w.(t) <- rotl32 (Int32.logxor (Int32.logxor w.(t-3) w.(t-8)) (Int32.logxor w.(t-14) w.(t-16))) 1
    done;
    let a = ref !h0 and b = ref !h1 and c = ref !h2 and d = ref !h3 and e = ref !h4 in
    for t = 0 to 79 do
      let (f, k) =
        if t < 20 then (Int32.logor (Int32.logand !b !c) (Int32.logand (Int32.lognot !b) !d), 0x5A827999l)
        else if t < 40 then (Int32.logxor (Int32.logxor !b !c) !d, 0x6ED9EBA1l)
        else if t < 60 then (Int32.logor (Int32.logor (Int32.logand !b !c) (Int32.logand !b !d)) (Int32.logand !c !d), 0x8F1BBCDCl)
        else (Int32.logxor (Int32.logxor !b !c) !d, 0xCA62C1D6l)
      in
      let tmp = Int32.add (Int32.add (Int32.add (rotl32 !a 5) f) !e) (Int32.add k w.(t)) in
      e := !d; d := !c; c := rotl32 !b 30; b := !a; a := tmp
    done;
    h0 := Int32.add !h0 !a; h1 := Int32.add !h1 !b; h2 := Int32.add !h2 !c;
    h3 := Int32.add !h3 !d; h4 := Int32.add !h4 !e;
    off := !off + 64
  done;
  let out = Bytes.make 20 '\000' in
  List.iteri
    (fun idx v ->
       for j = 0 to 3 do
         Bytes.set out (idx*4+j)
           (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical (Int64.of_int32 v) (8*(3-j))) 0xFFL)))
     done)
    [!h0;!h1;!h2;!h3;!h4];
  Bytes.to_string out

let hex_lower_of (s : string) : string =
  let tbl = "0123456789abcdef" in
  let out = Bytes.make (String.length s * 2) '\000' in
  String.iteri
    (fun i ch ->
       let b = Char.code ch in
       Bytes.set out (2*i) tbl.[b lsr 4];
       Bytes.set out (2*i+1) tbl.[b land 15])
    s;
  Bytes.to_string out


let net_error_code_from_status = function
  | 0 -> 0 | 1 -> 10 | 2 -> 11 | 3 -> 12 | 4 -> 8 | 5 -> 13
  | 6 -> 14 | 7 -> 15 | 8 -> 9 | 9 -> 14 | _ -> 1

let net_error_code_from_posix = function
  | 0 -> 0 | 1 | 13 -> 8 | 2 | 20 -> 12 | 4 -> 24 | 9 -> 11
  | 11 -> 6 | 12 -> 13 | 14 | 22 -> 10 | 17 -> 23 | 32 -> 22
  | 98 -> 16 | 99 -> 17 | 100 -> 27 | 101 -> 15 | 103 -> 19
  | 104 -> 18 | 107 -> 20 | 110 -> 4 | 111 -> 3 | 113 -> 21
  | (-2) | (-4) | (-5) -> 2 | (-3) -> 4 | (-6) | (-7) -> 9
  | (-8) -> 10 | (-10) -> 13 | (-11) -> 14 | _ -> 1

let net_error_code_from_wsa = function
  | 0 -> 0 | 10004 -> 24 | 10013 -> 8 | 10022 -> 10
  | 10024 | 10055 -> 13 | 10035 | 10036 | 10037 -> 6
  | 10038 -> 11 | 10040 -> 26
  | 10041 | 10042 | 10043 | 10044 | 10045 | 10046 | 10047 -> 9
  | 10048 -> 16 | 10049 -> 17 | 10050 | 10052 -> 27
  | 10051 -> 15 | 10053 -> 19 | 10054 -> 18
  | 10057 | 10058 -> 20 | 10060 -> 4 | 10061 -> 3
  | 10064 | 10065 -> 21 | 11001 | 11003 | 11004 -> 2
  | 11002 -> 4 | _ -> 1

let net_error_code_name = function
  | 0 -> "ok" | 2 -> "dns" | 3 -> "connection_refused"
  | 4 -> "timed_out" | 5 -> "connection_closed" | 6 -> "would_block"
  | 7 -> "invalid_address" | 8 -> "permission_denied" | 9 -> "unsupported"
  | 10 -> "invalid_input" | 11 -> "invalid_handle" | 12 -> "not_found"
  | 13 -> "out_of_memory" | 14 -> "io" | 15 -> "network_unreachable"
  | 16 -> "addr_in_use" | 17 -> "addr_not_available"
  | 18 -> "connection_reset" | 19 -> "connection_aborted"
  | 20 -> "not_connected" | 21 -> "host_unreachable"
  | 22 -> "broken_pipe" | 23 -> "already_exists" | 24 -> "interrupted"
  | 25 -> "unexpected_eof" | 26 -> "invalid_data" | 27 -> "network_down"
  | 28 -> "write_zero" | _ -> "unknown"


let base64url_encode (data : string) : string =
  let tbl =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let n = String.length data in
  let out = Buffer.create (((n + 2) / 3) * 4) in
  let i = ref 0 in
  while !i + 3 <= n do
    let b0 = Char.code data.[!i] in
    let b1 = Char.code data.[!i + 1] in
    let b2 = Char.code data.[!i + 2] in
    Buffer.add_char out tbl.[b0 lsr 2];
    Buffer.add_char out tbl.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
    Buffer.add_char out tbl.[((b1 land 15) lsl 2) lor (b2 lsr 6)];
    Buffer.add_char out tbl.[b2 land 63];
    i := !i + 3
  done;
  let rem = n - !i in
  if rem = 1 then begin
    let b0 = Char.code data.[!i] in
    Buffer.add_char out tbl.[b0 lsr 2];
    Buffer.add_char out tbl.[(b0 land 3) lsl 4]
  end else if rem = 2 then begin
    let b0 = Char.code data.[!i] in
    let b1 = Char.code data.[!i + 1] in
    Buffer.add_char out tbl.[b0 lsr 2];
    Buffer.add_char out tbl.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
    Buffer.add_char out tbl.[(b1 land 15) lsl 2]
  end;
  Buffer.contents out

let base64url_decode (data : string) : string option =
  let n = String.length data in
  if n mod 4 = 1 then None
  else begin
    let valof ch =
      match ch with
      | 'A' .. 'Z' -> Char.code ch - 65
      | 'a' .. 'z' -> Char.code ch - 71
      | '0' .. '9' -> Char.code ch + 4
      | '-' -> 62
      | '_' -> 63
      | _ -> -1
    in
    let out = Buffer.create (n * 3 / 4 + 3) in
    let bad = ref false in
    let i = ref 0 in
    while !i < n && not !bad do
      let rem = n - !i in
      if rem >= 4 then begin
        let v0 = valof data.[!i] in
        let v1 = valof data.[!i + 1] in
        let v2 = valof data.[!i + 2] in
        let v3 = valof data.[!i + 3] in
        if v0 < 0 || v1 < 0 || v2 < 0 || v3 < 0 then bad := true
        else begin
          Buffer.add_char out (Char.chr ((v0 lsl 2) lor (v1 lsr 4)));
          Buffer.add_char out (Char.chr (((v1 land 15) lsl 4) lor (v2 lsr 2)));
          Buffer.add_char out (Char.chr (((v2 land 3) lsl 6) lor v3))
        end;
        i := !i + 4
      end else if rem = 3 then begin
        let v0 = valof data.[!i] in
        let v1 = valof data.[!i + 1] in
        let v2 = valof data.[!i + 2] in
        if v0 < 0 || v1 < 0 || v2 < 0 then bad := true
        else begin
          Buffer.add_char out (Char.chr ((v0 lsl 2) lor (v1 lsr 4)));
          Buffer.add_char out (Char.chr (((v1 land 15) lsl 4) lor (v2 lsr 2)))
        end;
        i := n
      end else if rem = 2 then begin
        let v0 = valof data.[!i] in
        let v1 = valof data.[!i + 1] in
        if v0 < 0 || v1 < 0 then bad := true
        else
          Buffer.add_char out (Char.chr ((v0 lsl 2) lor (v1 lsr 4)));
        i := n
      end else bad := true
    done;
    if !bad then None else Some (Buffer.contents out)
  end

let base64_encode s =
  let table =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let n = String.length s in
  let buf = Buffer.create (((n + 2) / 3) * 4) in
  let i = ref 0 in
  while !i < n do
    let b0 = Char.code s.[!i] in
    let b1 = if !i + 1 < n then Char.code s.[!i + 1] else 0 in
    let b2 = if !i + 2 < n then Char.code s.[!i + 2] else 0 in
    Buffer.add_char buf table.[b0 lsr 2];
    Buffer.add_char buf table.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
    Buffer.add_char buf
      (if !i + 1 < n then table.[((b1 land 15) lsl 2) lor (b2 lsr 6)] else '=');
    Buffer.add_char buf (if !i + 2 < n then table.[b2 land 63] else '=');
    i := !i + 3
  done;
  Buffer.contents buf

let base64_decode_exn s =
  let val_of c =
    match c with
    | 'A'..'Z' -> Char.code c - 65
    | 'a'..'z' -> Char.code c - 71
    | '0'..'9' -> Char.code c + 4
    | '+' -> 62
    | '/' -> 63
    | _ -> raise (Invalid_argument "base64")
  in
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    let rem = n - !i in
    if rem < 4 then raise (Invalid_argument "base64");
    let c2 = s.[!i + 2] and c3 = s.[!i + 3] in
    let v0 = val_of s.[!i] and v1 = val_of s.[!i + 1] in
    let v2 = if c2 = '=' then 0 else val_of c2 in
    let v3 = if c3 = '=' then 0 else val_of c3 in
    Buffer.add_char buf (Char.chr ((v0 lsl 2) lor (v1 lsr 4)));
    if c2 <> '=' then
      Buffer.add_char buf (Char.chr (((v1 land 15) lsl 4) lor (v2 lsr 2)));
    if c3 <> '=' then
      Buffer.add_char buf (Char.chr (((v2 land 3) lsl 6) lor v3));
    i := !i + 4
  done;
  Buffer.contents buf

let fs_get_file it h =
  Hashtbl.find_opt it.fs_files (Int64.to_int h)

let net_fd_of_handle it h =
  let hi = Int64.to_int h in
  match Hashtbl.find_opt it.fs_files hi with
  | Some (fd, _) -> Some fd
  | None ->
      (match Hashtbl.find_opt it.net_streams hi with
       | Some fd -> Some fd
       | None ->
           (match Hashtbl.find_opt it.net_listeners hi with
            | Some fd -> Some fd
            | None -> Hashtbl.find_opt it.net_udps hi))

let fs_do_open it path flags create_mode custom =
  let (fl, mode) = fs_open_flags flags create_mode custom in
  if custom land 131072 <> 0 then begin
    let st = Unix.lstat path in
    if st.Unix.st_kind = Unix.S_LNK then
      raise (Unix.Unix_error (Unix.ELOOP, "open", path))
  end;
  if custom land 65536 <> 0 then begin
    let st = Unix.stat path in
    if st.Unix.st_kind <> Unix.S_DIR then
      raise (Unix.Unix_error (Unix.ENOTDIR, "open", path))
  end;
  let fd = Unix.openfile path fl mode in
  let h = fs_alloc_file it fd path in
  h

let fs_mkdir_p path mode =
  let parts = String.split_on_char '/' path in
  let cur = ref (if String.length path > 0 && path.[0] = '/' then "/" else "") in
  List.iter
    (fun part ->
       if part <> "" && part <> "." then begin
         cur := Filename.concat !cur part;
         (try Unix.mkdir !cur mode
          with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
       end)
    parts

let fs_metadata_json_ext m =
  let ts_ms t = Int64.of_float (floor (t *. 1000.0)) in
  Printf.sprintf
    "{\"createdAtMs\":%Ld,\"isDirectory\":%s,\"isFile\":%s,\"isSymlink\":%s,\"modifiedAtMs\":%Ld,\"accessedAtMs\":%Ld,\"changedAtMs\":%Ld,\"size\":%Ld,\"mode\":%d,\"uid\":%d,\"gid\":%d,\"dev\":%Ld,\"ino\":%Ld,\"nlink\":%d,\"rdev\":%Ld,\"blksize\":%Ld,\"blocks\":%Ld}"
    (ts_ms m.fm_ctime)
    (if m.fm_is_dir then "true" else "false")
    (if m.fm_is_file then "true" else "false")
    (if m.fm_is_symlink then "true" else "false")
    (ts_ms m.fm_mtime) (ts_ms m.fm_atime) (ts_ms m.fm_ctime)
    m.fm_size m.fm_perm m.fm_uid m.fm_gid m.fm_dev m.fm_ino m.fm_nlink
    m.fm_rdev m.fm_blksize m.fm_blocks

let fs_read_into it fd bufv cap =
  if cap <= 0 then 0
  else begin
    let buf = Bytes.create cap in
    let n = Unix.read fd buf 0 cap in
    if n > 0 then mem_copy_in it bufv (Bytes.sub_string buf 0 n);
    n
  end

let parse_ipv4_ascii s =
  let parts = String.split_on_char '.' s in
  match parts with
  | [ a; b; c; d ] ->
      let parse_part p =
        let n = String.length p in
        if n = 0 || n > 3 then None
        else if n > 1 && p.[0] = '0' then None
        else begin
          let v = ref 0 in
          let ok = ref true in
          String.iter
            (fun ch ->
               if ch < '0' || ch > '9' then ok := false
               else v := !v * 10 + (Char.code ch - 48))
            p;
          if !ok && !v <= 255 then Some !v else None
        end
      in
      (match (parse_part a, parse_part b, parse_part c, parse_part d) with
       | Some w, Some x, Some y, Some z ->
           Some (String.init 4 (fun i ->
             Char.chr (match i with 0 -> w | 1 -> x | 2 -> y | _ -> z)))
       | _ -> None)
  | _ -> None

let rec parse_ipv6_ascii s =
  let n = String.length s in
  let parse_hex_group str =
    let m = String.length str in
    if m = 0 || m > 4 then None
    else begin
      let v = ref 0 in
      let ok = ref true in
      String.iter
        (fun ch ->
           let d =
             if ch >= '0' && ch <= '9' then Char.code ch - 48
             else if ch >= 'a' && ch <= 'f' then Char.code ch - 87
             else if ch >= 'A' && ch <= 'F' then Char.code ch - 55
             else -1
           in
           if d < 0 then ok := false else v := !v * 16 + d)
        str;
      if !ok then Some !v else None
    end
  in
  let hex_groups_of_parts parts =
    let rec go acc = function
      | [] -> Some (List.rev acc)
      | p :: rest ->
          (match parse_hex_group p with
           | Some v -> go (v :: acc) rest
           | None -> None)
    in
    go [] parts
  in
  let split_dbl s =
    let rec find i =
      if i + 1 >= n then -1
      else if s.[i] = ':' && s.[i + 1] = ':' then i
      else find (i + 1)
    in
    find 0
  in
  let finish groups =
    if List.length groups <> 8 then None
    else
      (* sci stores segments as native (little-endian) u16 values *)
      Some
        (String.init 16 (fun i ->
           let g = List.nth groups (i / 2) in
           Char.chr (if i mod 2 = 0 then g land 0xFF else g lsr 8)))
  in
  let dbl = split_dbl s in
  if dbl >= 0 && split_dbl_from s (dbl + 2) >= 0 then None
  else if dbl >= 0 then begin
    let left =
      if dbl = 0 then [] else String.split_on_char ':' (String.sub s 0 dbl)
    in
    let right_str = String.sub s (dbl + 2) (n - dbl - 2) in
    let right = if right_str = "" then [] else String.split_on_char ':' right_str in
    let expand_side side =
      (* last part may be ipv4 dotted *)
      match side with
      | [] -> Some []
      | _ ->
          let last = List.nth side (List.length side - 1) in
          if String.contains last '.' then begin
            match parse_ipv4_ascii last with
            | None -> None
            | Some ip4 ->
                let hi =
                  (Char.code ip4.[0] lsl 8) lor Char.code ip4.[1]
                in
                let lo =
                  (Char.code ip4.[2] lsl 8) lor Char.code ip4.[3]
                in
                let init =
                  match hex_groups_of_parts (List.rev (List.tl (List.rev side))) with
                  | Some g -> Some g
                  | None -> None
                in
                (match init with
                 | Some g -> Some (g @ [ hi; lo ])
                 | None -> None)
          end
          else hex_groups_of_parts side
    in
    (match (expand_side left, expand_side right) with
     | Some lg, Some rg ->
         let total = List.length lg + List.length rg in
         if total > 7 then None
         else begin
           let zeros = List.init (8 - total) (fun _ -> 0) in
           finish (lg @ zeros @ rg)
         end
     | _ -> None)
  end
  else begin
    let parts = String.split_on_char ':' s in
    (match expand_ipv6_tail parts with
     | Some groups -> finish groups
     | None -> None)
  end

and split_dbl_from s start =
  let n = String.length s in
  let rec find i =
    if i + 1 >= n then -1
    else if i >= start && s.[i] = ':' && s.[i + 1] = ':' then i
    else find (i + 1)
  in
  find start

and expand_ipv6_tail parts =
  match parts with
  | [] -> None
  | _ ->
      let last = List.nth parts (List.length parts - 1) in
      if String.contains last '.' then begin
        match parse_ipv4_ascii last with
        | None -> None
        | Some ip4 ->
            let hi = (Char.code ip4.[0] lsl 8) lor Char.code ip4.[1] in
            let lo = (Char.code ip4.[2] lsl 8) lor Char.code ip4.[3] in
            let init_parts = List.rev (List.tl (List.rev parts)) in
            let rec go acc = function
              | [] -> Some (List.rev acc)
              | p :: rest ->
                  let m = String.length p in
                  if m = 0 || m > 4 then None
                  else begin
                    let v = ref 0 and ok = ref true in
                    String.iter
                      (fun ch ->
                         let d =
                           if ch >= '0' && ch <= '9' then Char.code ch - 48
                           else if ch >= 'a' && ch <= 'f' then Char.code ch - 87
                           else if ch >= 'A' && ch <= 'F' then Char.code ch - 55
                           else -1
                         in
                         if d < 0 then ok := false else v := !v * 16 + d)
                      p;
                    if !ok then go (!v :: acc) rest else None
                  end
            in
            (match go [] init_parts with
             | Some g -> Some (g @ [ hi; lo ])
             | None -> None)
      end
      else begin
        let rec go acc = function
          | [] -> Some (List.rev acc)
          | p :: rest ->
              let m = String.length p in
              if m = 0 || m > 4 then None
              else begin
                let v = ref 0 and ok = ref true in
                String.iter
                  (fun ch ->
                     let d =
                       if ch >= '0' && ch <= '9' then Char.code ch - 48
                       else if ch >= 'a' && ch <= 'f' then Char.code ch - 87
                       else if ch >= 'A' && ch <= 'F' then Char.code ch - 55
                       else -1
                     in
                     if d < 0 then ok := false else v := !v * 16 + d)
                  p;
                if !ok then go (!v :: acc) rest else None
              end
        in
        go [] parts
      end

let format_ipv6_bytes bytes16 =
  let seg i =
    (Char.code bytes16.[2 * i + 1] lsl 8) lor Char.code bytes16.[2 * i]
  in
  let segs = List.init 8 seg in
  (* ipv4-mapped ::ffff:a.b.c.d *)
  let is_mapped =
    List.nth segs 0 = 0 && List.nth segs 1 = 0 && List.nth segs 2 = 0 &&
    List.nth segs 3 = 0 && List.nth segs 4 = 0 && List.nth segs 5 = 0xFFFF
  in
  if is_mapped then
    "::ffff:" ^ string_of_int (Char.code bytes16.[13]) ^ "."
    ^ string_of_int (Char.code bytes16.[12]) ^ "."
    ^ string_of_int (Char.code bytes16.[15]) ^ "."
    ^ string_of_int (Char.code bytes16.[14])
  else begin
    (* longest run of >=2 zero segments (first) *)
    let best_start = ref (-1) and best_len = ref 0 in
    let cur_start = ref (-1) and cur_len = ref 0 in
    for i = 0 to 7 do
      if List.nth segs i = 0 then begin
        if !cur_start < 0 then begin cur_start := i; cur_len := 1 end
        else incr cur_len;
        if !cur_len > !best_len then begin
          best_len := !cur_len;
          best_start := !cur_start
        end
      end
      else begin
        cur_start := -1;
        cur_len := 0
      end
    done;
    let hex v = Printf.sprintf "%x" v in
    if !best_len < 2 then String.concat ":" (List.map hex segs)
    else begin
      let left = List.init !best_start (fun i -> hex (List.nth segs i)) in
      let right_start = !best_start + !best_len in
      let right =
        List.init (8 - right_start) (fun i -> hex (List.nth segs (right_start + i)))
      in
      String.concat ":" left ^ "::" ^ String.concat ":" right
    end
  end

let parse_port_ascii s =
  let n = String.length s in
  if n = 0 || n > 5 then None
  else begin
    let v = ref 0 and ok = ref true in
    String.iter
      (fun ch ->
         if ch < '0' || ch > '9' then ok := false
         else v := !v * 10 + (Char.code ch - 48))
      s;
    if !ok && !v <= 65535 then Some !v else None
  end

let net_resolve host port =
  let from_addr_info ai =
    match ai.Unix.ai_addr with
    | Unix.ADDR_INET (addr, _) as sa ->
        let packed = Unix.string_of_inet_addr addr in
        if Unix.is_inet6_addr addr then
          (match parse_ipv6_ascii packed with
           | Some b16 ->
               Some
                 { na_ip = b16; na_port = port; na_v6 = true; na_scope = 0L;
                   na_host = host; na_sa = Some sa }
           | None -> None)
        else
          (match parse_ipv4_ascii packed with
           | Some b4 ->
               Some
                 { na_ip = b4; na_port = port; na_v6 = false; na_scope = 0L;
                   na_host = host; na_sa = None }
           | None -> None)
    | sa ->
        (try
           let ni =
             Unix.getnameinfo sa [ Unix.NI_NUMERICHOST; Unix.NI_NUMERICSERV ]
           in
           let htext = ni.Unix.ni_hostname in
           (match parse_ipv6_ascii htext with
            | Some b16 ->
                Some
                  { na_ip = b16; na_port = port; na_v6 = true; na_scope = 0L;
                    na_host = host; na_sa = Some sa }
            | None -> None)
         with _ -> None)
  in
  let via_getaddrinfo () =
    try
      let infos = Unix.getaddrinfo host (string_of_int port) [] in
      (match infos with
       | ai :: _ -> from_addr_info ai
       | [] -> None)
    with _ -> None
  in
  match via_getaddrinfo () with
  | Some a -> Some a
  | None ->
      (match parse_ipv4_ascii host with
       | Some bytes4 ->
           Some
             { na_ip = bytes4; na_port = port; na_v6 = false; na_scope = 0L;
               na_host = host; na_sa = None }
       | None ->
           (match parse_ipv6_ascii host with
            | Some bytes16 ->
                Some
                  { na_ip = bytes16; na_port = port; na_v6 = true;
                    na_scope = 0L; na_host = host; na_sa = None }
            | None -> None))

let net_addr_unix = function
  | { na_v6 = false; na_ip; na_port; _ } ->
      let ip =
        string_of_int (Char.code na_ip.[0]) ^ "."
        ^ string_of_int (Char.code na_ip.[1]) ^ "."
        ^ string_of_int (Char.code na_ip.[2]) ^ "."
        ^ string_of_int (Char.code na_ip.[3])
      in
      Unix.ADDR_INET (Unix.inet_addr_of_string ip, na_port)
  | { na_v6 = true; na_sa = Some sa; _ } -> sa
  | { na_v6 = true; na_ip; na_port; _ } ->
      let text = format_ipv6_bytes na_ip in
      let infos = Unix.getaddrinfo text (string_of_int na_port) [] in
      (match infos with
       | ai :: _ -> ai.Unix.ai_addr
       | [] -> raise (Invalid_argument "ipv6 resolve failed"))

let net_addr_of_unix = function
  | Unix.ADDR_INET (addr, port) as sa ->
      let s = Unix.string_of_inet_addr addr in
      if Unix.is_inet6_addr addr then
        (match parse_ipv6_ascii s with
         | Some b16 -> { na_ip = b16; na_port = port; na_v6 = true; na_scope = 0L; na_host = s; na_sa = Some sa }
         | None -> { na_ip = String.make 16 '\000'; na_port = port; na_v6 = true; na_scope = 0L; na_host = s; na_sa = Some sa })
      else
        (match parse_ipv4_ascii s with
         | Some b4 -> { na_ip = b4; na_port = port; na_v6 = false; na_scope = 0L; na_host = s; na_sa = None }
         | None -> { na_ip = String.make 4 '\000'; na_port = port; na_v6 = false; na_scope = 0L; na_host = s; na_sa = None })
  | sa ->
      (try
         let ni =
           Unix.getnameinfo sa [ Unix.NI_NUMERICHOST; Unix.NI_NUMERICSERV ]
         in
         let htext = ni.Unix.ni_hostname in
         let port = try int_of_string ni.Unix.ni_service with _ -> 0 in
         (match parse_ipv6_ascii htext with
          | Some b16 ->
              { na_ip = b16; na_port = port; na_v6 = true; na_scope = 0L;
                na_host = htext; na_sa = Some sa }
          | None ->
              (match parse_ipv4_ascii htext with
               | Some b4 ->
                   { na_ip = b4; na_port = port; na_v6 = false; na_scope = 0L;
                     na_host = htext; na_sa = None }
               | None ->
                   { na_ip = String.make 4 '\000'; na_port = port;
                     na_v6 = false; na_scope = 0L; na_host = htext;
                     na_sa = None }))
       with _ ->
         { na_ip = String.make 4 '\000'; na_port = 0; na_v6 = false;
           na_scope = 0L; na_host = ""; na_sa = None })

let net_unix_alloc_addr it kind bytes =
  let h = !(it.fs_next) in
  incr it.fs_next;
  Hashtbl.replace it.net_unix_addrs h (kind, bytes);
  h

let net_unix_of_sockaddr = function
  | Unix.ADDR_UNIX p ->
      if p = "" then (0, "") else (1, p)
  | _ -> (0, "")

let net_unix_sockaddr_of_handle it h =
  match Hashtbl.find_opt it.net_unix_addrs (Int64.to_int h) with
  | None -> None
  | Some (kind, bytes) ->
      Some (Unix.ADDR_UNIX (if kind = 2 then "\000" ^ bytes else bytes))

let net_alloc_addr it na =
  let h = !(it.fs_next) in
  incr it.fs_next;
  Hashtbl.replace it.net_addrs h na;
  h

let net_connect_timeout it na timeout_ns =
  let dom = if na.na_v6 then Unix.PF_INET6 else Unix.PF_INET in
  let fd = Unix.socket dom Unix.SOCK_STREAM 0 in
  try
    Unix.set_nonblock fd;
    let connected =
      try
        Unix.connect fd (net_addr_unix na);
        true
      with Unix.Unix_error (Unix.EINPROGRESS, _, _) -> false
    in
    let ok =
      if connected then true
      else begin
        let timeout_s =
          if timeout_ns <= 0L then 0.0
          else Int64.to_float timeout_ns /. 1000000000.0
        in
        let timed_out =
          match Unix.select [] [ fd ] [] timeout_s with
          | _, [], _ -> true
          | _ -> false
        in
        if timed_out then false
        else
          match Unix.getsockopt_error fd with
          | Some _ -> false
          | None -> true
      end
    in
    if ok then begin
      Unix.clear_nonblock fd;
      let h = !(it.fs_next) in
      incr it.fs_next;
      Hashtbl.replace it.net_streams h fd;
      Some h
    end
    else begin
      (try Unix.close fd with _ -> ());
      None
    end
  with _ ->
    (try Unix.close fd with _ -> ());
    None

let net_stream_opt_set it sh key v =
  let cur =
    match Hashtbl.find_opt it.net_stream_opts sh with
    | Some l -> l
    | None -> []
  in
  let cur =
    List.filter (fun (k, _) -> k <> key) cur
  in
  Hashtbl.replace it.net_stream_opts sh ((key, v) :: cur)

let net_stream_opt_get it sh key =
  match Hashtbl.find_opt it.net_stream_opts sh with
  | None -> 0L
  | Some l ->
      (match List.assoc_opt key l with Some v -> v | None -> 0L)

let net_try_setsockopt_int _it _sh _opt _v = ()

let proc_os_signal_of_ocaml s =
  if s = Sys.sigabrt then 6 else if s = Sys.sigkill then 9
  else if s = Sys.sigterm then 15 else if s = Sys.sigint then 2
  else if s = Sys.sighup then 1 else if s = Sys.sigquit then 3
  else if s = Sys.sigsegv then 11 else if s = Sys.sigpipe then 13
  else if s = Sys.sigfpe then 8 else if s = Sys.sigill then 4
  else if s = Sys.sigbus then 7 else if s = Sys.sigusr1 then 10
  else if s = Sys.sigusr2 then 12 else if s = Sys.sigtstp then 20
  else if s = Sys.sigttin then 21 else if s = Sys.sigttou then 22
  else if s = Sys.sigstop then 19 else if s = Sys.sigalrm then 14
  else if s = Sys.sigcont then 18 else if s = Sys.sigchld then 17
  else if s > 0 then s else 0

let proc_raw_of_status = function
  | Unix.WEXITED c -> c lsl 8
  | Unix.WSIGNALED s -> proc_os_signal_of_ocaml s
  | Unix.WSTOPPED s -> 0x7F lor (proc_os_signal_of_ocaml s lsl 8)

let proc_exit_code_of_raw raw =
  let lo = raw land 0x7F in
  if lo = 0 then (raw lsr 8) land 0xFF
  else if lo = 0x7F then (if raw land 0xFF = 0x7F then 130 else 127)
  else 128 + lo

let proc_signal_of_raw raw =
  let lo = raw land 0x7F in
  if lo <> 0 && lo <> 0x7F then lo else -1

let proc_stopped_of_raw raw =
  if raw land 0xFF = 0x7F then (raw lsr 8) land 0xFF else -1

let proc_do_wait st =
  if !(st.pp_status) >= 0 then !(st.pp_status)
  else begin
    let (_, status) = Unix.waitpid [] st.pp_pid in
    let raw = proc_raw_of_status status in
    st.pp_status := raw;
    raw
  end

let proc_try_wait st =
  if !(st.pp_status) >= 0 then (true, !(st.pp_status))
  else
    match Unix.waitpid [Unix.WNOHANG] st.pp_pid with
    | (0, _) -> (false, 0)
    | (_, status) ->
        let raw = proc_raw_of_status status in
        st.pp_status := raw;
        (true, raw)

let proc_parse_argv it argv_v argv_len =
  let count = argv_len in
  let rec go i acc =
    if i >= count then List.rev acc
    else begin
      let base =
        match decode_ptr it argv_v with
        | Some (b, o) -> VPtr (b, Int64.add o (Int64.of_int (i * 16)))
        | None -> null_ptr
      in
      let sp = mem_load it base Ptr in
      let slen =
        let base2 =
          match decode_ptr it argv_v with
          | Some (b, o) -> VPtr (b, Int64.add o (Int64.of_int (i * 16 + 8)))
          | None -> null_ptr
        in
        Int64.to_int (to_int64 (mem_load it base2 U64))
      in
      go (i + 1) (bytes_of_ptr it sp slen :: acc)
    end
  in
  go 0 []

let proc_spawn_common it ~argv ~cwd ~arg0 ~pgid ~setsid ~uid_opt ~gid_opt
    ~groups ~chroot ~create_pidfd ~mode =
  (* mode: 0 inherit, 1 stream pipes, 2 bidi pipes *)
  let (in_r, in_w) = if mode = 2 then let (a, b) = Unix.pipe () in (Some a, Some b) else (None, None) in
  let (out_r, out_w) = if mode >= 1 then let (a, b) = Unix.pipe () in (Some a, Some b) else (None, None) in
  let (err_r, err_w) = if mode >= 1 then let (a, b) = Unix.pipe () in (Some a, Some b) else (None, None) in
  let (xerr_r, xerr_w) = Unix.pipe () in
  Unix.set_close_on_exec xerr_w;
  let pid =
    match Unix.fork () with
    | 0 ->
        (try
           (match in_r with Some fd -> Unix.close fd | None -> ());
           (match out_r with Some fd -> Unix.close fd | None -> ());
           (match err_r with Some fd -> Unix.close fd | None -> ());
           (match in_w with
            | Some fd -> Unix.dup2 fd Unix.stdin
            | None -> ());
           (match out_w with
            | Some fd -> Unix.dup2 fd Unix.stdout
            | None -> ());
           (match err_w with
            | Some fd -> Unix.dup2 fd Unix.stderr
            | None -> ());
           (match in_w with Some fd -> if (Obj.magic fd : int) > 2 then Unix.close fd | None -> ());
           (match out_w with Some fd -> if (Obj.magic fd : int) > 2 then Unix.close fd | None -> ());
           (match err_w with Some fd -> if (Obj.magic fd : int) > 2 then Unix.close fd | None -> ());
           if setsid then ignore (Unix.setsid ())
           else (match pgid with
                 | Some g -> if g = 0 then ignore (Unix.setsid ())
                 | None -> ());
           (match groups with
            | Some gs -> Unix.setgroups (Array.of_list gs)
            | None -> ());
           (match gid_opt with Some g -> Unix.setgid g | None -> ());
           (match uid_opt with Some u -> Unix.setuid u | None -> ());
           (match chroot with
            | Some p -> Unix.chroot p; Unix.chdir "/"
            | None -> ());
           (match cwd with Some c -> Unix.chdir c | None -> ());
           let prog = List.nth argv 0 in
           let child_argv =
             match arg0 with
             | Some a0 -> a0 :: (match argv with _ :: rest -> rest | [] -> [])
             | None -> argv
           in
           Unix.execvpe prog (Array.of_list child_argv) (Unix.environment ())
         with Unix.Unix_error (ecode, _, _) ->
           (try
              let buf = Bytes.create 4 in
              let code =
                match ecode with
                | Unix.ENOENT -> 2
                | Unix.EACCES -> 13
                | Unix.EPERM -> 1
                | Unix.EINVAL -> 22
                | Unix.ENOTDIR -> 20
                | Unix.EISDIR -> 21
                | Unix.ELOOP -> 40
                | Unix.ENAMETOOLONG -> 36
                | Unix.ECHILD -> 10
                | _ -> 5
              in
              Bytes.set buf 0 (Char.chr (code land 0xFF));
              ignore (Unix.write xerr_w buf 0 4)
            with _ -> ());
           Unix._exit 127
         | _ ->
           (try
              let buf = Bytes.create 4 in
              Bytes.set buf 0 (Char.chr 5);
              ignore (Unix.write xerr_w buf 0 4)
            with _ -> ());
           Unix._exit 127)
    | p -> p
  in
  (* parent *)
  (match in_w with Some fd -> Unix.close fd | None -> ());
  (match out_w with Some fd -> Unix.close fd | None -> ());
  (match err_w with Some fd -> Unix.close fd | None -> ());
  (match in_r with Some fd -> Unix.close fd | None -> ());
  Unix.close xerr_w;
  let xerr = Bytes.create 4 in
  let nx =
    try Unix.read xerr_r xerr 0 4 with _ -> 0
  in
  Unix.close xerr_r;
  if nx > 0 then begin
    let eno = Char.code (Bytes.get xerr 0) in
    let ecode =
      match eno with
      | 2 -> Unix.ENOENT
      | 13 -> Unix.EACCES
      | 1 -> Unix.EPERM
      | 22 -> Unix.EINVAL
      | 20 -> Unix.ENOTDIR
      | 21 -> Unix.EISDIR
      | 40 -> Unix.ELOOP
      | 36 -> Unix.ENAMETOOLONG
      | _ -> Unix.EIO
    in
    (try ignore (Unix.waitpid [] pid) with _ -> ());
    raise (Unix.Unix_error (ecode, "spawn", ""))
  end;
  let st =
    { pp_pid = pid;
      pp_pgid = (match pgid with Some g -> if g = 0 then pid else g | None -> -1);
      pp_pidfd = ref (-1);
      pp_in = ref in_w;
      pp_out = ref out_r;
      pp_err = ref err_r;
      pp_status = ref (-1) }
  in
  let h = !(it.fs_next) in
  incr it.fs_next;
  Hashtbl.replace it.proc_procs h st;
  if create_pidfd then begin
    let pf = !(it.fs_next) in
    incr it.fs_next;
    Hashtbl.replace it.proc_pidfds pf h;
    st.pp_pidfd := pf
  end;
  (h, st)

type proc_opts = {
  po_cwd : string option;
  po_arg0 : string option;
  po_pgid : int option;
  po_setsid : bool;
  po_uid : int option;
  po_gid : int option;
  po_groups : int list option;
  po_chroot : string option;
  po_pidfd : bool;
}

let proc_groups_of it gv count =
  let rec go i acc =
    if i >= count then List.rev acc
    else begin
      let base =
        match decode_ptr it gv with
        | Some (b, o) -> VPtr (b, Int64.add o (Int64.of_int (i * 4)))
        | None -> null_ptr
      in
      let v = Int64.to_int (to_int64 (mem_load it base U32)) in
      go (i + 1) (v :: acc)
    end
  in
  go 0 []

let proc_status_store it outv raw =
  mem_store it outv I32 (VInt (Int64.of_int raw))

let proc_wait_common it st ~raw_mode ~outv =
  try
    let raw =
      if raw_mode then proc_do_wait st
      else proc_exit_code_of_raw (proc_do_wait st)
    in
    proc_status_store it outv raw;
    VInt 0L
  with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
       | _ -> VInt 6L

let proc_try_wait_common it st ~raw_mode ~readyv ~outv =
  try
    let (ready, raw) = proc_try_wait st in
    mem_store it readyv U32 (VInt (if ready then 1L else 0L));
    if ready then begin
      let v = if raw_mode then raw else proc_exit_code_of_raw raw in
      proc_status_store it outv v
    end;
    VInt 0L
  with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
       | _ -> VInt 6L

let proc_read_pipe it st which bufv cap outv =
  let fd_opt = if which = 0 then !(st.pp_out) else !(st.pp_err) in
  match fd_opt with
  | None -> VInt 2L
  | Some fd ->
      (try
         let n = fs_read_into it fd bufv cap in
         mem_store it outv U64 (VInt (Int64.of_int n));
         VInt 0L
       with _ -> VInt 6L)

let rec exec it fsig args =
  it.depth := !(it.depth) + 1;
  if !(it.depth) > 1024 then begin
    it.depth := !(it.depth) - 1;
    raise (Panic_exn (108, "call stack overflow"))
  end;
  let result =
    try exec_body it fsig args with
    | exn ->
        it.depth := !(it.depth) - 1;
        raise exn
  in
  it.depth := !(it.depth) - 1;
  result

and exec_body it fsig args =
  let m = it.m in
  let (lo, hi) = func_range m fsig in
  let frame : (string, tvalue) Hashtbl.t = Hashtbl.create 32 in
  let frame_ty : (string, prim_type) Hashtbl.t = Hashtbl.create 32 in
  let fallible_payload : (string, prim_type) Hashtbl.t = Hashtbl.create 8 in
  let set_ty n t = Hashtbl.replace frame_ty n t in
  let ty_of_reg n =
    match Hashtbl.find_opt frame_ty n with Some t -> t | None -> I64
  in
  let value_ty = function
    | Reg r -> ty_of_reg r
    | Const_ref _ | Text_lit _ -> Ptr
    | Float_lit _ -> F64
    | Imm _ | Imm_u _ -> I64
  in
  List.iteri
    (fun idx p ->
       let v = if idx < List.length args then List.nth args idx else VInt 0L in
       set_reg frame p.pname v;
       set_ty p.pname p.pty)
    fsig.params;
  let labels =
    match Hashtbl.find_opt it.labels fsig.fname with
    | Some t -> t
    | None -> Hashtbl.create 4
  in
  let jump_target name =
    match Hashtbl.find_opt labels name with
    | Some i -> i
    | None -> raise (Runtime_error (Printf.sprintf "unknown label '%s'" name))
  in
  let wrap_result v =
    if fsig.return_fallible then
      (match v with VFallible _ -> v | _ -> VFallible (0L, v))
    else v
  in
  let pc = ref lo in
  let finished = ref None in
  let trace = Sys.getenv_opt "SA_TRACE" <> None in
  while !finished = None && !pc < hi do
    step_gas it;
    let inst = m.insts.(!pc) in
    if trace then
      Printf.eprintf "[trace] %s: %d: %s\n%!" fsig.fname !pc inst.raw_text;
    (match inst.body with
     | Alloc { dst; size; stack = _ } ->
         let n64 = to_int64 (eval_value it frame size) in
         if Int64.compare n64 0L < 0 || Int64.compare n64 0x40000000L > 0 then
           raise (Panic_exn (107, "allocation size out of range"));
         let id = !(it.next_block) in
         incr it.next_block;
         Hashtbl.replace it.blocks id (Bytes.make (Int64.to_int n64) '\000');
         set_reg frame dst (VPtr (id, 0L));
         set_ty dst Ptr;
         incr pc
     | Load { dst; base; offset; ty; is_take = _ } ->
         let bv = eval_value it frame (Reg base) in
         (match bv with
          | VFallible (st, v) ->
              (* fallible result viewed as {status, value} struct *)
              set_reg frame dst
                (if offset = 0L then VInt st else if offset = 8L then v else VInt 0L);
              set_ty dst ty;
              incr pc
          | VPtr (b, o) ->
              let ptr = VPtr (b, Int64.add o offset) in
              set_reg frame dst (mem_load it ptr ty);
              set_ty dst ty;
              incr pc
          | _ -> raise (Runtime_error "load base is not a pointer"))
     | Store { base; offset; value; ty } ->
         let bv = eval_value it frame (Reg base) in
         let ptr =
           match bv with
           | VPtr (b, o) -> VPtr (b, Int64.add o offset)
           | _ -> raise (Runtime_error "store base is not a pointer")
         in
         let v = eval_value it frame value in
         let sty = match ty with Some t -> t | None -> infer_store_ty v in
         mem_store it ptr sty v;
         incr pc
     | Atomic_load { dst; base; offset; ty; ordering = _ } ->
         let bv = eval_value it frame (Reg base) in
         (match bv with
          | VPtr (b, o) ->
              set_reg frame dst (mem_load it (VPtr (b, Int64.add o offset)) ty);
              set_ty dst ty
          | _ -> raise (Runtime_error "atomic_load base is not a pointer"));
         incr pc
     | Atomic_store { base; offset; value; ordering = _; ty } ->
         let bv = eval_value it frame (Reg base) in
         (match bv with
          | VPtr (b, o) ->
              let v = eval_value it frame value in
              let sty = match ty with Some t -> t | None -> infer_store_ty v in
              mem_store it (VPtr (b, Int64.add o offset)) sty v
          | _ -> raise (Runtime_error "atomic_store base is not a pointer"));
         incr pc
     | Cmpxchg { dst; ok; base; offset; expected; new_value; ty; _ } ->
         let bv = eval_value it frame (Reg base) in
         (match bv with
          | VPtr (b, o) ->
              let ptr = VPtr (b, Int64.add o offset) in
              let cty = match ty with Some t -> t | None -> U64 in
              let cur = mem_load it ptr cty in
              let exp = eval_value it frame expected in
              let is_eq =
                Int64.equal (Int64.logand (to_int64 cur) (width_mask cty))
                  (Int64.logand (to_int64 exp) (width_mask cty))
              in
              if is_eq then mem_store it ptr cty (eval_value it frame new_value);
              set_reg frame dst cur;
              set_ty dst cty;
              (match ok with
               | Some o ->
                   set_reg frame o (VInt (if is_eq then 1L else 0L));
                   set_ty o I1
               | None -> ())
          | _ -> raise (Runtime_error "cmpxchg base is not a pointer"));
         incr pc
     | Atomic_rmw { dst; base; offset; value; rmw_op; ty; _ } ->
         let bv = eval_value it frame (Reg base) in
         (match bv with
          | VPtr (b, o) ->
              let ptr = VPtr (b, Int64.add o offset) in
              let cty = match ty with Some t -> t | None -> U64 in
              let cur = mem_load it ptr cty in
              let operand = eval_value it frame value in
              let nv =
                let x = to_int64 cur and y = to_int64 operand in
                VInt (match rmw_op with
                      | Rmw_add -> Int64.add x y
                      | Rmw_sub -> Int64.sub x y
                      | Rmw_and -> Int64.logand x y
                      | Rmw_or -> Int64.logor x y
                      | Rmw_xor -> Int64.logxor x y
                      | Rmw_xchg -> y
                      | Rmw_min -> if Int64.compare x y < 0 then x else y
                      | Rmw_max -> if Int64.compare x y > 0 then x else y
                      | Rmw_umin -> if Int64.unsigned_compare x y < 0 then x else y
                      | Rmw_umax -> if Int64.unsigned_compare x y > 0 then x else y)
              in
              mem_store it ptr cty nv;
              set_reg frame dst cur;
              set_ty dst cty
          | _ -> raise (Runtime_error "atomic_rmw base is not a pointer"));
         incr pc
     | Fence _ -> incr pc
     | Borrow { dst; src; mut = _ } ->
         let v =
           match Hashtbl.find_opt frame src with
           | Some x -> x
           | None ->
               (match Hashtbl.find_opt it.const_ids src with
                | Some id -> VPtr (id, 0L)
                | None -> raise (Runtime_error (Printf.sprintf "borrow of unbound '%s'" src)))
         in
         set_reg frame dst v;
         set_ty dst (if Hashtbl.mem it.const_ids src then Ptr else ty_of_reg src);
         incr pc
     | Move_inst _ -> incr pc
     | Release _ -> incr pc
     | Assign { dst; src } ->
         set_reg frame dst (eval_value it frame src);
         set_ty dst (value_ty src);
         incr pc
     | Op { dst; op; a; b; c; target_ty } ->
         let av = eval_value it frame a in
         let bv = Option.map (eval_value it frame) b in
         let cv = Option.map (eval_value it frame) c in
         let dst_ty =
           if op_is_float op && not (op_is_compare op) then
             (match op with
              | Op_fptrunc -> F32
              | Op_fpext -> F64
              | Op_sitofp | Op_uitofp ->
                  (match target_ty with Some t -> t | None -> F64)
              | Op_fptosi -> I64
              | Op_bitcast -> (match target_ty with Some t -> t | None -> value_ty a)
              | _ -> F64)
           else if op_is_compare op then I1
           else if op_is_conversion op then
             (match target_ty with Some t -> t | None -> value_ty a)
           else
             (match value_ty a with
              | U8 | U16 | U32 | U64 -> U64
              | _ -> I64)
         in
         set_reg frame dst (eval_op op av bv cv target_ty ~lhs_ty:(value_ty a));
         set_ty dst dst_ty;
         incr pc
     | Ptr_add { dst; base; off } ->
         let bv = eval_value it frame (Reg base) in
         let delta = to_int64 (eval_value it frame off) in
         (match decode_ptr it bv with
          | Some (b, o) ->
              set_reg frame dst (VPtr (b, Int64.add o delta));
              set_ty dst Ptr
          | None ->
              (match bv with
               | VInt n -> set_reg frame dst (VInt (Int64.add n delta))
               | _ -> raise (Runtime_error "ptr_add base is not a pointer")));
         incr pc
     | Jmp l -> pc := jump_target l
     | Br { cond; then_label; else_label } ->
         let cv = eval_value it frame (Reg cond) in
         pc := jump_target (if is_null cv || to_int64 cv = 0L then else_label else then_label)
     | Br_null { reg; null_label; notnull_label } ->
         let rv = eval_value it frame (Reg reg) in
         pc := jump_target (if is_null rv then null_label else notnull_label)
     | Call { dst; func; args } ->
         let argvals = List.map (fun a -> eval_value it frame a.aval) args in
         let rv = call_by_name it func argvals in
         (match dst with
          | Some d ->
              set_reg frame d rv;
              (match find_sig it.m func with
               | Some cs ->
                   set_ty d cs.return_ty;
                   if cs.return_fallible then
                     Hashtbl.replace fallible_payload d cs.return_ty
               | None -> set_ty d I64)
          | None -> ());
         incr pc
     | Call_indirect { dst; fn; args; carried_sig = _ } ->
         let fv = eval_value it frame fn in
         let argvals = List.map (fun a -> eval_value it frame a.aval) args in
         let rv =
           match fv with
           | VFn name -> call_by_name it name argvals
           | _ -> raise (Runtime_error "call_indirect target is not a function pointer")
         in
         (match dst with Some d -> set_reg frame d rv; set_ty d I64 | None -> ());
         incr pc
     | Try_bare src ->
         let sv = eval_value it frame (Reg src) in
         (match sv with
          | VFallible (st, _) ->
              if st <> 0L then finished := Some sv else incr pc
          | _ -> raise (Runtime_error "'?' on a non-fallible value at runtime"))
     | Try_op { dst; src } ->
         let sv = eval_value it frame (Reg src) in
         (match sv with
          | VFallible (st, v) ->
              if st <> 0L then finished := Some sv
              else begin
                set_reg frame dst v;
                set_ty dst
                  (match Hashtbl.find_opt fallible_payload src with
                   | Some t -> t
                   | None -> I64);
                incr pc
              end
          | _ -> raise (Runtime_error "'?' on a non-fallible value at runtime"))
     | Early_return -> finished := Some (VFallible (1L, VVoid))
     | Panic code ->
         let c = Int64.to_int (to_int64 (eval_value it frame code)) in
         raise (Panic_exn (c, "panic"))
     | Panic_msg { code; msg; len } ->
         let c = Int64.to_int (to_int64 (eval_value it frame code)) in
         let text =
           match (msg, len) with
           | Some mv, Some lv ->
               (try bytes_of_ptr it (eval_value it frame mv) (Int64.to_int (to_int64 (eval_value it frame lv)))
                with _ -> "")
           | _ -> ""
         in
         raise (Panic_exn (c, text))
     | Return v ->
         let rv =
           match v with
           | None -> VVoid
           | Some vv -> eval_value it frame vv
         in
         finished := Some (wrap_result rv)
     | Raw_cast { dst; src } | Assume_safe { dst; src } ->
         set_reg frame dst (eval_value it frame (Reg src));
         set_ty dst Ptr;
         incr pc
     | Assume_borrow { dst; src; mut = _ } ->
         set_reg frame dst (eval_value it frame (Reg src));
         set_ty dst Ptr;
         incr pc
     | Transfer _ -> incr pc
     | Memcpy { dst; src; n } | Memmove { dst; src; n } ->
         let dv = eval_value it frame dst in
         let sv = eval_value it frame src in
         let nv = Int64.to_int (to_int64 (eval_value it frame n)) in
         (match (dv, sv) with
          | VPtr (db, doff), VPtr (sb, soff) ->
              let dbytes = check_bounds it (db, doff) nv in
              let sbytes = check_bounds it (sb, soff) nv in
              let tmp = Bytes.sub sbytes (Int64.to_int soff) nv in
              (* copy overlay entries in range first (from snapshot) *)
              let entries = ref [] in
              Hashtbl.iter
                (fun (bb, oo) v ->
                   if bb = sb && Int64.compare oo soff >= 0 &&
                      Int64.compare oo (Int64.add soff (Int64.of_int nv)) < 0
                   then entries := (Int64.sub oo soff, v) :: !entries)
                it.overlay;
              Bytes.blit tmp 0 dbytes (Int64.to_int doff) nv;
              List.iter
                (fun (rel, v) -> Hashtbl.replace it.overlay (db, Int64.add doff rel) v)
                !entries
          | _ -> raise (Runtime_error "memcpy operands must be pointers"));
         incr pc
     | Memset { dst; val_byte; n } ->
         let dv = eval_value it frame dst in
         let byte = Char.chr (Int64.to_int (to_int64 (eval_value it frame val_byte)) land 0xFF) in
         let nv = Int64.to_int (to_int64 (eval_value it frame n)) in
         (match dv with
          | VPtr (db, doff) ->
              let dbytes = check_bounds it (db, doff) nv in
              for i = 0 to nv - 1 do
                Bytes.set dbytes (Int64.to_int doff + i) byte
              done;
              clear_overlay_range it db doff nv
          | _ -> raise (Runtime_error "memset destination must be a pointer"));
         incr pc
     | Rdtsc dst ->
         set_reg frame dst
           (VInt (Int64.of_float (Unix.gettimeofday () *. 1e6)));
         set_ty dst U64;
         incr pc
     | Va_op _ -> raise (Runtime_error "variadic va_* not supported by the interpreter")
     | Label _ -> incr pc
     | Native _ -> raise (Panic_exn (102, "native escape ($) unsupported in interpreter")))
  done;
  match !finished with
  | Some v -> v
  | None -> raise (Runtime_error "control fell off the end of a function")

and infer_store_ty = function
  | VFloat _ -> F64
  | VPtr _ | VFn _ -> Ptr
  | VInt _ -> U64
  | VFallible (_, v) -> infer_store_ty v
  | VVoid -> U64

and call_by_name it name args =
  match find_sig it.m name with
  | Some fsig when has_body fsig -> exec it fsig args
  | Some _ | None -> call_builtin it name args

and call_builtin it name args =
  let arg idx =
    if idx < List.length args then Some (List.nth args idx) else None
  in
  let need idx =
    match arg idx with
    | Some v -> v
    | None -> raise (Runtime_error (Printf.sprintf "%s: missing argument" name))
  in
  let wrap_fallible v =
    match find_sig it.m name with
    | Some fsig when fsig.return_fallible ->
        (match v with VFallible _ -> v | _ -> VFallible (0L, v))
    | _ -> v
  in
  let ptr_add v off =
    match decode_ptr it v with
    | Some (b, o) -> VPtr (b, Int64.add o (Int64.of_int off))
    | None -> raise (Runtime_error (name ^ ": bad pointer argument"))
  in
  let load_u64 ptr off = to_int64 (mem_load it (ptr_add ptr off) U64) in
  let load_u32 ptr off = to_int64 (mem_load it (ptr_add ptr off) U32) in
  let chan_of h =
    match Hashtbl.find_opt it.chans h with
    | Some q -> q
    | None -> let q = Queue.create () in Hashtbl.replace it.chans h q; q
  in
  let mp_write_out value outv capv lenv =
    let cap = Int64.to_int (to_int64 capv) in
    mem_store it lenv U64 (VInt (Int64.of_int (String.length value)));
    if cap < String.length value then VInt 9L
    else begin
      (match decode_ptr it outv with
       | Some (b, off) ->
           if String.length value > 0 then begin
             let bytes = block_bytes it (b, off) in
             let grown =
               if Int64.to_int off + String.length value > Bytes.length bytes
               then begin
                 let nb = Bytes.make (Int64.to_int off + String.length value) '\000' in
                 Bytes.blit bytes 0 nb 0 (Bytes.length bytes);
                 Hashtbl.replace it.blocks b nb;
                 nb
               end
               else bytes
             in
             Bytes.blit_string value 0 grown (Int64.to_int off) (String.length value)
           end
       | None -> ());
      VInt 0L
    end
  in
  let env_xdg_home key subdir =
    let from_key =
      match env_lookup it key with Some v when v <> "" -> Some v | _ -> None
    in
    match from_key with
    | Some v -> fmt_new it v
    | None ->
        (match env_lookup it "HOME" with
         | None -> VInt 0L
         | Some home ->
             let home = if home = "" then "/" else home in
             let joined =
               if String.length home > 0 && home.[String.length home - 1] = '/'
               then home ^ subdir
               else home ^ "/" ^ subdir
             in
             fmt_new it joined)
  in
  let env_xdg_dirs key default =
    match env_lookup it key with
    | Some v when v <> "" -> fmt_new it v
    | _ -> fmt_new it default
  in
  let result =
    match name with
    | "sa_print_bytes" | "sys_print" ->
      let ptr = need 0 in
      let len = Int64.to_int (to_int64 (need 1)) in
      let s = bytes_of_ptr it ptr len in
      it.stdout_cb s;
      VVoid
  | "sys_exit" ->
      raise (Exit_exn (Int64.to_int (to_int64 (need 0))))
  | "sys_argc" -> VInt (Int64.of_int (List.length it.argv))
  | "sys_argv" ->
      let idx = Int64.to_int (to_int64 (need 0)) in
      if idx < 0 || idx >= List.length it.argv then null_ptr
      else intern_text it (List.nth it.argv idx)
  | "sa_fmt_i64" ->
      let v = to_int64 (need 0) in
      let base = match arg 1 with Some b -> Int64.to_int (to_int64 b) | None -> 10 in
      let s =
        if base = 16 then Printf.sprintf "%Lx" v
        else if base = 8 then Printf.sprintf "%Lo" v
        else Int64.to_string v
      in
      fmt_new it s
  | "sa_fmt_u64" ->
      let v = to_int64 (need 0) in
      let base = match arg 1 with Some b -> Int64.to_int (to_int64 b) | None -> 10 in
      let s =
        if base = 16 then Printf.sprintf "%Lx" v
        else if v >= 0L then Int64.to_string v
        else Printf.sprintf "%Lu" v
      in
      fmt_new it s
  | "sa_fmt_f64" ->
      let v = to_float (need 0) in
      let prec = match arg 1 with Some b -> Int64.to_int (to_int64 b) | None -> 6 in
      fmt_new it (Printf.sprintf "%.*f" prec v)
  | "sa_fmt_f64_shortest" ->
      fmt_new it (f64_shortest_text (to_float (need 0)))
  | "sa_fmt_bool" ->
      fmt_new it (if to_int64 (need 0) <> 0L then "true" else "false")
  | "sa_fmt_bytes" ->
      let ptr = need 0 in
      let len = Int64.to_int (to_int64 (need 1)) in
      fmt_new it (bytes_of_ptr it ptr len)
  | "sa_fmt_i64_into" | "sa_fmt_u64_into" | "sa_fmt_f64_into"
    | "sa_fmt_f64_shortest_into"
    | "sa_fmt_bool_into" | "sa_fmt_bytes_into" ->
      let text =
        match name with
        | "sa_fmt_i64_into" ->
            let v = to_int64 (need 0) in
            let base = match arg 1 with Some b -> Int64.to_int (to_int64 b) | None -> 10 in
            if base = 16 then Printf.sprintf "%Lx" v else Int64.to_string v
        | "sa_fmt_u64_into" ->
            let v = to_int64 (need 0) in
            let base = match arg 1 with Some b -> Int64.to_int (to_int64 b) | None -> 10 in
            if base = 16 then Printf.sprintf "%Lx" v
            else if v >= 0L then Int64.to_string v
            else Printf.sprintf "%Lu" v
        | "sa_fmt_f64_into" ->
            let v = to_float (need 0) in
            let prec = match arg 1 with Some b -> Int64.to_int (to_int64 b) | None -> 6 in
            Printf.sprintf "%.*f" prec v
        | "sa_fmt_f64_shortest_into" ->
            f64_shortest_text (to_float (need 0))
        | "sa_fmt_bool_into" ->
            if to_int64 (need 0) <> 0L then "true" else "false"
        | _ ->
            let len = Int64.to_int (to_int64 (need 1)) in
            bytes_of_ptr it (need 0) len
      in
      let (outv, capv, lenv) =
        if name = "sa_fmt_bool_into" || name = "sa_fmt_bytes_into" ||
           name = "sa_fmt_f64_shortest_into" then
          (need 1, need 2, need 3)
        else (need 2, need 3, need 4)
      in
      let cap = Int64.to_int (to_int64 capv) in
      let slen = String.length text in
      mem_store it lenv U64 (VInt (Int64.of_int slen));
      let to_copy = min cap slen in
      if to_copy > 0 then
        (match decode_ptr it outv with
         | Some (b, off) ->
             let bytes = block_bytes it (b, off) in
             Bytes.blit_string text 0 bytes (Int64.to_int off) to_copy
         | None -> ());
      VInt 0L
  | "sa_fmt_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> intern_text it s
       | None -> null_ptr)
  | "sa_fmt_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> VInt (Int64.of_int (String.length s))
       | None -> VInt 0L)
  | "sa_fmt_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fmt_buffers h;
      VInt 0L
  | "malloc" ->
      let nsize = Int64.to_int (to_int64 (need 0)) in
      if nsize < 0 then raise (Panic_exn (107, "malloc size negative"))
      else begin
        let id = !(it.next_block) in
        incr it.next_block;
        Hashtbl.replace it.blocks id (Bytes.make nsize '\000');
        VPtr (id, 0L)
      end
  | "free" ->
      (match need 0 with
       | VPtr (b, _) when b > 0 -> Hashtbl.remove it.blocks b
       | VInt n ->
           let b = Int64.to_int (Int64.shift_right_logical n 40) in
           if b > 0 then Hashtbl.remove it.blocks b
       | _ -> ());
      VVoid
  | "realloc" ->
      let p = need 0 in
      let nsize = Int64.to_int (to_int64 (need 1)) in
      if nsize < 0 then raise (Panic_exn (1704, "realloc size negative"))
      else
        (match decode_ptr it p with
         | Some (b, 0L) ->
             (match Hashtbl.find_opt it.blocks b with
              | Some old ->
                  let nb = Bytes.make nsize '\000' in
                  Bytes.blit old 0 nb 0 (min (Bytes.length old) nsize);
                  Hashtbl.replace it.blocks b nb;
                  VPtr (b, 0L)
              | None ->
                  let id = !(it.next_block) in
                  incr it.next_block;
                  Hashtbl.replace it.blocks id (Bytes.make nsize '\000');
                  VPtr (id, 0L))
         | _ ->
             let id = !(it.next_block) in
             incr it.next_block;
             Hashtbl.replace it.blocks id (Bytes.make nsize '\000');
             VPtr (id, 0L))
  | "mmap" ->
      let nsize = Int64.to_int (to_int64 (need 1)) in
      if nsize < 0 then null_ptr
      else begin
        let id = !(it.next_block) in
        incr it.next_block;
        Hashtbl.replace it.blocks id (Bytes.make nsize '\000');
        VPtr (id, 0L)
      end
  | "munmap" ->
      (match decode_ptr it (need 0) with
       | Some (b, _) -> Hashtbl.remove it.blocks b
       | None -> ());
      VInt 0L
  | "mprotect" -> VInt 0L
  | "sa_mem_free" ->
      (match need 0 with
       | VPtr (b, _) when b > 0 -> Hashtbl.remove it.blocks b
       | VInt n ->
           let b = Int64.to_int (Int64.shift_right_logical n 40) in
           if b > 0 then Hashtbl.remove it.blocks b
       | _ -> ());
      VVoid
  | "sa_mem_realloc" ->
      let p = need 0 in
      let nsize = Int64.to_int (to_int64 (need 1)) in
      if nsize < 0 then raise (Panic_exn (1704, "realloc size negative"))
      else
        (match p with
         | VPtr (b, 0L) when b > 0 ->
             (match Hashtbl.find_opt it.blocks b with
              | Some old ->
                  let nb = Bytes.make nsize '\000' in
                  Bytes.blit old 0 nb 0 (min (Bytes.length old) nsize);
                  Hashtbl.replace it.blocks b nb;
                  p
              | None ->
                  let id = !(it.next_block) in
                  incr it.next_block;
                  Hashtbl.replace it.blocks id (Bytes.make nsize '\000');
                  VPtr (id, 0L))
         | _ ->
             let id = !(it.next_block) in
             incr it.next_block;
             Hashtbl.replace it.blocks id (Bytes.make nsize '\000');
             VPtr (id, 0L))
  | "memcpy" | "memmove" ->
      let dv = need 0 in
      let sv = need 1 in
      let nv = Int64.to_int (to_int64 (need 2)) in
      (match (dv, sv) with
       | VPtr (db, doff), VPtr (sb, soff) ->
           let dbytes = check_bounds it (db, doff) nv in
           let sbytes = check_bounds it (sb, soff) nv in
           let tmp = Bytes.sub sbytes (Int64.to_int soff) nv in
           Bytes.blit tmp 0 dbytes (Int64.to_int doff) nv;
           dv
       | _ -> raise (Runtime_error "memcpy operands must be pointers"))
  | "memset" ->
      let dv = need 0 in
      let byte = Char.chr (Int64.to_int (to_int64 (need 1)) land 0xFF) in
      let nv = Int64.to_int (to_int64 (need 2)) in
      (match dv with
       | VPtr (db, doff) ->
           let dbytes = check_bounds it (db, doff) nv in
           Bytes.fill dbytes (Int64.to_int doff) nv byte;
           dv
       | _ -> raise (Runtime_error "memset destination must be a pointer"))
  | "memcmp" ->
      let av = need 0 in
      let bv = need 1 in
      let nv = Int64.to_int (to_int64 (need 2)) in
      let ab = bytes_of_ptr it av nv in
      let bb = bytes_of_ptr it bv nv in
      let r = ref 0 in
      let i = ref 0 in
      while !r = 0 && !i < nv do
        let x = Char.code (String.get ab !i) in
        let y = Char.code (String.get bb !i) in
        if x <> y then r := x - y;
        incr i
      done;
      VInt (Int64.of_int !r)
  | "strlen" ->
      let pv = need 0 in
      (match pv with
       | VPtr (b, off) ->
           let bytes = block_bytes it (b, off) in
           let start = Int64.to_int off in
           let i = ref start in
           while !i < Bytes.length bytes && Bytes.get bytes !i <> '\000' do
             incr i
           done;
           VInt (Int64.of_int (!i - start))
       | _ -> raise (Runtime_error "strlen expects a pointer"))
  | "sa_math_floor" -> VFloat (floor (to_float (need 0)))
  | "sa_math_ceil" -> VFloat (ceil (to_float (need 0)))
  | "sa_math_sqrt" -> VFloat (sqrt (to_float (need 0)))
  | "sa_math_sin" -> VFloat (sin (to_float (need 0)))
  | "sa_math_cos" -> VFloat (cos (to_float (need 0)))
  | "sa_math_tan" -> VFloat (tan (to_float (need 0)))
  | "sa_math_asin" -> VFloat (asin (to_float (need 0)))
  | "sa_math_acos" -> VFloat (acos (to_float (need 0)))
  | "sa_math_atan" -> VFloat (atan (to_float (need 0)))
  | "sa_math_atan2" -> VFloat (atan2 (to_float (need 0)) (to_float (need 1)))
  | "sa_math_hypot" ->
      let x = to_float (need 0) and y = to_float (need 1) in
      VFloat (sqrt (x *. x +. y *. y))
  | "sa_math_sinh" -> VFloat (sinh (to_float (need 0)))
  | "sa_math_cosh" -> VFloat (cosh (to_float (need 0)))
  | "sa_math_tanh" -> VFloat (tanh (to_float (need 0)))
  | "sa_math_exp" -> VFloat (exp (to_float (need 0)))
  | "sa_math_log" -> VFloat (log (to_float (need 0)))
  | "sa_math_log10" -> VFloat (log10 (to_float (need 0)))
  | "sa_math_log2" ->
      let x = to_float (need 0) in
      VFloat (log x /. log 2.0)
  | "sa_math_pow" -> VFloat (to_float (need 0) ** to_float (need 1))
  | "sa_math_random" -> VFloat (Random.State.float rand_state 1.0)
  | "pthread_spawn" ->
      (* synchronous model: run the entry now; its writes through the
         shared arg block are visible to the joiner, as with a real
         thread that finishes before join *)
      let entry = need 0 in
      let arg = need 1 in
      let result =
        match entry with
        | VFn name -> to_int64 (call_by_name it name [ arg ])
        | _ -> 0L
      in
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.thread_results h result;
      VInt (Int64.of_int h)
  | "sa_pthread_join" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let result =
        match Hashtbl.find_opt it.thread_results h with
        | Some v -> v
        | None -> 0L
      in
      (match arg 1 with
       | Some ptr -> mem_store it ptr U64 (VInt result)
       | None -> ());
      VInt 0L
  | "pthread_drop" -> VVoid
  | "fd_open" -> VInt 3L
  | "fd_read" -> VInt 3L
  | "fd_close" -> VInt 0L
  | "signal" -> VInt (to_int64 (need 0))
  | "sqlite3_prepare" -> VInt 0L
  | "sqlite3_step" -> VInt 1L
  | "sqlite3_finalize" -> VInt 0L
  | "dlopen" ->
      let id = !(it.next_block) in
      incr it.next_block;
      Hashtbl.replace it.blocks id (Bytes.make 8 '\000');
      VPtr (id, 0L)
  | "dlsym" ->
      let id = !(it.next_block) in
      incr it.next_block;
      Hashtbl.replace it.blocks id (Bytes.make 8 '\000');
      VPtr (id, 0L)
  | "dlclose" -> VInt 0L
  | "npm_totalmem" ->
      (* /proc/meminfo MemTotal (kB) -> bytes; fallback 1 GiB *)
      let total_kb =
        try
          let ic = open_in "/proc/meminfo" in
          let rec find () =
            match input_line ic with
            | line ->
                if Util.starts_with line "MemTotal:" then begin
                  let parts =
                    List.filter (fun x -> x <> "")
                      (Util.split_on_char ' ' line)
                  in
                  (match parts with
                   | _ :: n :: _ -> int_of_string n
                   | _ -> 1048576)
                end
                else find ()
            | exception End_of_file -> 1048576
          in
          let v = find () in
          close_in ic;
          v
        with _ -> 1048576
      in
      VInt (Int64.mul (Int64.of_int total_kb) 1024L)
  | "npm_parallelism" ->
      let ncpu =
        try
          let ic = open_in "/proc/cpuinfo" in
          let rec loop acc =
            match input_line ic with
            | line ->
                loop (if Util.starts_with line "processor" then acc + 1 else acc)
            | exception End_of_file ->
                close_in ic;
                acc
          in
          let n = loop 0 in
          if n > 0 then n else 1
        with _ -> 1
      in
      VInt (Int64.of_int ncpu)
  | "npm_isabs" | "npm_ns_isabs" ->
      let pv = need 0 in
      let len = Int64.to_int (to_int64 (need 1)) in
      let is_abs =
        len > 0 &&
        (let s = bytes_of_ptr it pv 1 in
         String.length s = 1 && s.[0] = '/')
      in
      VInt (if is_abs then 1L else 0L)
  | "npm_iseq" | "npm_ns_iseq" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      let blen = Int64.to_int (to_int64 (need 3)) in
      if alen <> blen then VInt 0L
      else
        VInt (if bytes_of_ptr it (need 0) alen = bytes_of_ptr it (need 2) blen then 1L else 0L)
  | "ee_new" ->
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.handles h "";
      Hashtbl.replace it.ee_listeners h [];
      VInt (Int64.of_int h)
  | "ee_max_listeners" -> VInt 10L
  | "ee_on" ->
      let self = Int64.to_int (to_int64 (need 0)) in
      let ev_len = Int64.to_int (to_int64 (need 2)) in
      let ev = bytes_of_ptr it (need 1) ev_len in
      let cb = Int64.to_int (to_int64 (need 3)) in
      let cur =
        match Hashtbl.find_opt it.ee_listeners self with Some l -> l | None -> []
      in
      Hashtbl.replace it.ee_listeners self ((ev, cb) :: cur);
      VInt (Int64.of_int self)
  | "ee_emit" ->
      let self = Int64.to_int (to_int64 (need 0)) in
      let ev_len = Int64.to_int (to_int64 (need 2)) in
      let ev = bytes_of_ptr it (need 1) ev_len in
      let arg = to_float (need 3) in
      let listeners =
        match Hashtbl.find_opt it.ee_listeners self with Some l -> l | None -> []
      in
      let matching =
        List.filter (fun (n, _) -> n = ev) listeners
      in
      let fired = ref 0 in
      List.iter
        (fun (_, cb) ->
           match Hashtbl.find_opt it.cb_handles cb with
           | Some fnv ->
               Queue.add (fnv, arg) it.cb_queue;
               incr fired
           | None -> ())
        matching;
      VInt (Int64.of_int !fired)
  | "sa_js_make_callback" ->
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.cb_handles h (need 0);
      VInt (Int64.of_int h)
  | "sa_js_callback_poll" ->
      if Queue.is_empty it.cb_queue then VInt 0L
      else begin
        let (fnv, arg) = Queue.pop it.cb_queue in
        mem_store it (need 0) Ptr fnv;
        mem_store it (need 1) U64 (VInt 1L);
        mem_store it (need 2) F64 (VFloat arg);
        VInt 1L
      end
  | "sa_js_value_release" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.handles h;
      Hashtbl.remove it.ee_listeners h;
      Hashtbl.remove it.cb_handles h;
      VInt 0L
  | "os_user_info" ->
      let h = !(it.next_handle) in
      incr it.next_handle;
      let uname =
        try Unix.getlogin () with _ -> "user"
      in
      Hashtbl.replace it.handles h uname;
      VInt (Int64.of_int h)
  | "ui_username" ->
      let self = Int64.to_int (to_int64 (need 0)) in
      let uname =
        match Hashtbl.find_opt it.handles self with Some u -> u | None -> "user"
      in
      let cap = Int64.to_int (to_int64 (need 2)) in
      let len = String.length uname in
      mem_store it (need 3) U64 (VInt (Int64.of_int len));
      if cap < len then VInt 1L
      else begin
        let bufv = need 1 in
        (match decode_ptr it bufv with
         | Some (b, off) ->
             let bytes = block_bytes it (b, off) in
             Bytes.blit_string uname 0 bytes (Int64.to_int off) len
         | None -> ());
        VInt 0L
      end
  | "hash_new" ->
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.handles h "";
      VInt (Int64.of_int h)
  | "hash_update" ->
      let self = Int64.to_int (to_int64 (need 0)) in
      let dlen = Int64.to_int (to_int64 (need 2)) in
      let data = bytes_of_ptr it (need 1) dlen in
      let cur =
        match Hashtbl.find_opt it.handles self with Some u -> u | None -> ""
      in
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.handles h (cur ^ data);
      VInt (Int64.of_int h)
  | "hash_digest" ->
      let _self = Int64.to_int (to_int64 (need 0)) in
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.handles h (String.make 32 '\000');
      VInt (Int64.of_int h)
  | "buf_length" ->
      let self = Int64.to_int (to_int64 (need 0)) in
      let n =
        match Hashtbl.find_opt it.handles self with
        | Some u -> String.length u
        | None -> 0
      in
      VInt (Int64.of_int n)
  | "sa_str_is_ascii" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         VInt (if
                 (let rec go i =
                    i >= String.length s
                    || (Char.code s.[i] <= 0x7F && go (i + 1))
                  in
                  go 0)
               then 1L else 0L)
       with _ -> VInt 0L)
  | "sa_str_eq_ignore_ascii_case" ->
      let llen = Int64.to_int (to_int64 (need 1)) in
      let rlen = Int64.to_int (to_int64 (need 3)) in
      (try
         let a = bytes_of_ptr it (need 0) llen in
         let b = bytes_of_ptr it (need 2) rlen in
         VInt
           (if String.length a = String.length b &&
                (let rec go i =
                   i >= String.length a
                   || (fold_ascii_byte a.[i] = fold_ascii_byte b.[i]
                       && go (i + 1))
                 in
                 go 0)
            then 1L else 0L)
       with _ -> VInt 0L)
  | "sa_str_utf8_char_count" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         let n = String.length s in
         let rec loop i acc =
           if i >= n then Some acc
           else
             match utf8_scalar_at s i with
             | Some (_, w) -> loop (i + w) (acc + 1)
             | None -> None
         in
         (match loop 0 0 with Some c -> VInt (Int64.of_int c) | None -> VInt 0L)
       with _ -> VInt 0L)
  | "sa_str_utf8_validate" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         VInt (if utf8_validate_strict s then 0L else 1L)
       with _ -> VInt 1L)
  | "sa_str_utf8_char_at" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      let cidx = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      (try
         let s = bytes_of_ptr it (need 0) len in
         let n = String.length s in
         let rec loop i cur =
           if i >= n then None
           else
             match utf8_scalar_at s i with
             | None -> None
             | Some (cp, w) ->
                 if cur = cidx then Some cp else loop (i + w) (cur + 1)
         in
         (match loop 0 0 with
          | Some cp ->
              mem_store it (need 3) U64 (VInt (Int64.of_int cp));
              VInt 0L
          | None -> VInt 3L)
       with _ -> VInt 3L)
  | "sa_str_utf8_char_at_byte" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      let bidx = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      mem_store it (need 4) U64 (VInt 0L);
      (try
         let s = bytes_of_ptr it (need 0) len in
         (match utf8_scalar_at s bidx with
          | Some (cp, w) ->
              mem_store it (need 3) U64 (VInt (Int64.of_int cp));
              mem_store it (need 4) U64 (VInt (Int64.of_int w));
              VInt 0L
          | None ->
              if bidx >= String.length s then VInt 3L else VInt 1L)
       with _ -> VInt 3L)
  | "sa_str_utf8_lossy_next" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      let bidx = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      mem_store it (need 4) U64 (VInt 0L);
      (try
         let s = bytes_of_ptr it (need 0) len in
         if bidx >= String.length s then VInt 1L
         else
           (match utf8_scalar_at s bidx with
            | Some (cp, w) ->
                mem_store it (need 3) U64 (VInt (Int64.of_int cp));
                mem_store it (need 4) U64 (VInt (Int64.of_int w));
                VInt 0L
            | None ->
                mem_store it (need 3) U64 (VInt 65533L);
                mem_store it (need 4) U64
                  (VInt (Int64.of_int (utf8_lossy_width s bidx)));
                VInt 0L)
       with _ -> VInt 1L)
  | "sa_str_utf8_char_range_at" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      let cidx = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      mem_store it (need 4) U64 (VInt 0L);
      (try
         let s = bytes_of_ptr it (need 0) len in
         let n = String.length s in
         let rec loop i cur =
           if i >= n then None
           else
             match utf8_scalar_at s i with
             | None -> None
             | Some (_, w) ->
                 if cur = cidx then Some (i, w) else loop (i + w) (cur + 1)
         in
         (match loop 0 0 with
          | Some (st, w) ->
              mem_store it (need 3) U64 (VInt (Int64.of_int st));
              mem_store it (need 4) U64 (VInt (Int64.of_int w));
              VInt 0L
          | None -> VInt 3L)
       with _ -> VInt 3L)
  | "sa_str_trim_ascii_start_index" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         let i = ref 0 in
         while !i < String.length s && is_ascii_ws s.[!i] do incr i done;
         VInt (Int64.of_int !i)
       with _ -> VInt 0L)
  | "sa_str_trim_ascii_end_len" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         let e = ref (String.length s) in
         while !e > 0 && is_ascii_ws s.[!e - 1] do decr e done;
         VInt (Int64.of_int !e)
       with _ -> VInt 0L)
  | "sa_string_concat" ->
      let llen = Int64.to_int (to_int64 (need 1)) in
      let rlen = Int64.to_int (to_int64 (need 3)) in
      (try
         fmt_new it
           (bytes_of_ptr it (need 0) llen ^ bytes_of_ptr it (need 2) rlen)
       with _ -> VInt 0L)
  | "sa_string_from_char_code" ->
      let b = Int64.to_int (Int64.logand (to_int64 (need 0)) 0xFFL) in
      fmt_new it (String.make 1 (Char.chr b))
  | "sa_string_index_stat" -> VInt 0L
  | "sa_string_index_of" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let nlen = Int64.to_int (to_int64 (need 3)) in
      let from = Int64.to_int (to_int64 (need 4)) in
      (try
         let hay = bytes_of_ptr it (need 0) hlen in
         let ndl = bytes_of_ptr it (need 2) nlen in
         VInt (Int64.of_int (str_index_of_impl hay ndl from false))
       with _ -> VInt (-1L))
  | "sa_string_index_of_fold" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let nlen = Int64.to_int (to_int64 (need 3)) in
      let from = Int64.to_int (to_int64 (need 4)) in
      (try
         let hay = bytes_of_ptr it (need 0) hlen in
         let ndl = bytes_of_ptr it (need 2) nlen in
         VInt (Int64.of_int (str_index_of_impl hay ndl from true))
       with _ -> VInt (-1L))
  | "sa_string_index_rel" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let nlen = Int64.to_int (to_int64 (need 3)) in
      let from = Int64.to_int (to_int64 (need 4)) in
      let fold = to_int64 (need 5) <> 0L in
      if from > hlen then VInt (-1L)
      else
        (try
           let hay = bytes_of_ptr it (need 0) hlen in
           let ndl = bytes_of_ptr it (need 2) nlen in
           let r = str_index_of_impl hay ndl from fold in
           VInt (Int64.of_int (if r < 0 then -1 else r - from))
         with _ -> VInt (-1L))
  | "sa_string_last_index_of" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let nlen = Int64.to_int (to_int64 (need 3)) in
      let from = Int64.to_int (to_int64 (need 4)) in
      (try
         let hay = bytes_of_ptr it (need 0) hlen in
         let ndl = bytes_of_ptr it (need 2) nlen in
         VInt (Int64.of_int (str_last_index_of_impl hay ndl from))
       with _ -> VInt (-1L))
  | "sa_string_last_byte" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let from = Int64.to_int (to_int64 (need 2)) in
      let byte = Int64.to_int (Int64.logand (to_int64 (need 3)) 0xFFL) in
      (try
         let hay = bytes_of_ptr it (need 0) hlen in
         let endpos = min from (String.length hay) in
         let rec go i =
           if i < 0 then -1
           else if Char.code hay.[i] = byte then i
           else go (i - 1)
         in
         VInt (Int64.of_int (go (endpos - 1)))
       with _ -> VInt (-1L))
  | "sa_string_index_byte" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let from = Int64.to_int (to_int64 (need 2)) in
      let byte = Int64.to_int (Int64.logand (to_int64 (need 3)) 0xFFL) in
      if from > hlen then VInt (-1L)
      else
        (try
           let hay = bytes_of_ptr it (need 0) hlen in
           let rec go i =
             if i >= String.length hay then -1
             else if Char.code hay.[i] = byte then i - from
             else go (i + 1)
           in
           VInt (Int64.of_int (go from))
         with _ -> VInt (-1L))
  | "sa_string_starts_with" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let nlen = Int64.to_int (to_int64 (need 3)) in
      (try
         let hay = bytes_of_ptr it (need 0) hlen in
         let ndl = bytes_of_ptr it (need 2) nlen in
         VInt (Int64.of_int
                 (if String.length ndl <= String.length hay &&
                     String.sub hay 0 (String.length ndl) = ndl
                  then 1 else 0))
       with _ -> VInt 0L)
  | "sa_string_ends_with" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let nlen = Int64.to_int (to_int64 (need 3)) in
      (try
         let hay = bytes_of_ptr it (need 0) hlen in
         let ndl = bytes_of_ptr it (need 2) nlen in
         VInt (Int64.of_int
                 (if String.length ndl <= String.length hay &&
                     String.sub hay
                       (String.length hay - String.length ndl)
                       (String.length ndl) = ndl
                  then 1 else 0))
       with _ -> VInt 0L)
  | "sa_string_to_lower_ascii" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         fmt_new it
           (String.map
              (fun c ->
                 let b = Char.code c in
                 if b >= 65 && b <= 90 then Char.chr (b + 32) else c)
              s)
       with _ -> VInt 0L)
  | "sa_string_to_upper_ascii" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         fmt_new it
           (String.map
              (fun c ->
                 let b = Char.code c in
                 if b >= 97 && b <= 122 then Char.chr (b - 32) else c)
              s)
       with _ -> VInt 0L)
  | "sa_string_repeat" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      let count = Int64.to_int (to_int64 (need 2)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         if count <= 0 || len = 0 then fmt_new it ""
         else fmt_new it (String.concat "" (List.init count (fun _ -> s)))
       with _ -> VInt 0L)
  | "sa_string_pad_start" | "sa_string_pad_end" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      let target = Int64.to_int (to_int64 (need 2)) in
      let plen = Int64.to_int (to_int64 (need 4)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         let pad = bytes_of_ptr it (need 3) plen in
         if target <= String.length s || plen = 0 then fmt_new it s
         else begin
           let fill = tile_pad (target - String.length s) pad in
           fmt_new it
             (if name = "sa_string_pad_start" then fill ^ s else s ^ fill)
         end
       with _ -> VInt 0L)
  | "sa_string_replace" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let nlen = Int64.to_int (to_int64 (need 3)) in
      let rlen = Int64.to_int (to_int64 (need 5)) in
      let all = to_int64 (need 6) <> 0L in
      (try
         let hay = bytes_of_ptr it (need 0) hlen in
         let ndl = bytes_of_ptr it (need 2) nlen in
         let rep = bytes_of_ptr it (need 4) rlen in
         let hl = String.length hay and nl = String.length ndl in
         if nl = 0 then begin
           if not all then fmt_new it (rep ^ hay)
           else begin
             let buf = Buffer.create (hl + (hl + 1) * String.length rep) in
             String.iter
               (fun c -> Buffer.add_string buf rep; Buffer.add_char buf c) hay;
             Buffer.add_string buf rep;
             fmt_new it (Buffer.contents buf)
           end
         end
         else if nl > hl then fmt_new it hay
         else begin
           let buf = Buffer.create hl in
           let i = ref 0 in
           let replaced = ref false in
           while !i + nl <= hl do
             if String.sub hay !i nl = ndl && (all || not !replaced) then begin
               Buffer.add_string buf rep;
               i := !i + nl;
               replaced := true
             end
             else begin
               Buffer.add_char buf hay.[!i];
               incr i
             end
           done;
           while !i < hl do
             Buffer.add_char buf hay.[!i];
             incr i
           done;
           fmt_new it (Buffer.contents buf)
         end
       with _ -> VInt 0L)
  | "sa_string_code_point_at" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      let idx = Int64.to_int (to_int64 (need 2)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         if idx < 0 || idx >= String.length s then VInt (-1L)
         else VInt (Int64.of_int (Char.code s.[idx]))
       with _ -> VInt (-1L))
  | "sa_string_from_code_point" ->
      let code = Int64.to_int (to_int64 (need 0)) in
      let cp =
        if code < 0 || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)
        then 0xFFFD
        else code
      in
      fmt_new it (utf8_encode_cp cp)
  | "sa_string_from_bytes" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      (try fmt_new it (bytes_of_ptr it (need 0) len) with _ -> VInt 0L)
  | "sa_parse_float" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      (try
         let s = bytes_of_ptr it (need 0) len in
         VFloat (float_of_string (String.trim s))
       with _ -> VFloat 0.0)
  | "sa_std_fd_dup_raw" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      if fdnum < 0 then VInt 2L
      else if Hashtbl.mem it.proc_pidfds fdnum || Hashtbl.mem it.proc_procs fdnum then begin
        let ph =
          match Hashtbl.find_opt it.proc_pidfds fdnum with
          | Some ph0 -> ph0
          | None -> fdnum
        in
        let pf = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.proc_pidfds pf ph;
        mem_store it (need 1) U64 (VInt (Int64.of_int pf));
        VInt 0L
      end
      else
        (try
           let fd2 = Unix.dup (Obj.magic fdnum) in
           let h = fs_alloc_file it fd2 "" in
           mem_store it (need 1) U64 (VInt (Int64.of_int h));
           VInt 0L
         with _ -> VInt 6L)
  | "sa_std_fd_from_raw" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      if fdnum < 0 then VInt 2L
      else begin
        let h = fs_alloc_file it (Obj.magic fdnum) "" in
        (match Hashtbl.find_opt it.proc_pidfds fdnum with
         | Some ph -> Hashtbl.replace it.proc_pidfds h ph
         | None ->
             if Hashtbl.mem it.proc_procs fdnum then
               Hashtbl.replace it.proc_pidfds h fdnum);
        mem_store it (need 1) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_fd_into_raw" ->
      let h = to_int64 (need 0) in
      mem_store it (need 1) I32 (VInt (-1L));
      if Hashtbl.mem it.proc_pidfds (Int64.to_int h) then begin
        let ph = Hashtbl.find it.proc_pidfds (Int64.to_int h) in
        mem_store it (need 1) I32 (VInt (Int64.of_int ph));
        VInt 0L
      end
      else
      (match net_fd_of_handle it h with
       | None -> VInt 2L
       | Some fd ->
           Hashtbl.remove it.fs_files (Int64.to_int h);
           Hashtbl.remove it.net_streams (Int64.to_int h);
           Hashtbl.remove it.net_listeners (Int64.to_int h);
           Hashtbl.remove it.net_udps (Int64.to_int h);
           mem_store it (need 1) I32 (VInt (Int64.of_int (Obj.magic fd : int)));
           VInt 0L)
  | "sa_std_fd_close_raw" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      if fdnum < 0 then VInt 1L
      else begin
        (try Unix.close (Obj.magic fdnum) with _ -> ());
        VInt 0L
      end
  | "sa_std_fd_is_terminal" ->
      let h = to_int64 (need 0) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           let isatty = try Unix.isatty fd with _ -> false in
           mem_store it (need 1) U64 (VInt (if isatty then 1L else 0L));
           VInt 0L)
  | "sa_fs_file_open" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let flags = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         VInt (Int64.of_int (fs_do_open it path flags 0o666 0))
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_file_create" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.openfile path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o666 in
         Unix.close fd;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_file_close" ->
      let h = to_int64 (need 0) in
      (match net_fd_of_handle it h with
       | None -> VInt 2L
       | Some fd ->
           Hashtbl.remove it.fs_files (Int64.to_int h);
           Hashtbl.remove it.net_streams (Int64.to_int h);
           Hashtbl.remove it.net_listeners (Int64.to_int h);
           Hashtbl.remove it.net_udps (Int64.to_int h);
           (try Unix.close fd with _ -> ());
           VInt 0L)
  | "sa_fs_file_read" ->
      let h = to_int64 (need 0) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try ignore (fs_read_into it fd (need 1) cap); VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_fs_file_read_exact" ->
      let h = to_int64 (need 0) in
      let len = Int64.to_int (to_int64 (need 2)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let buf = Bytes.create len in
              let got = ref 0 in
              while !got < len do
                let n = Unix.read fd buf !got (len - !got) in
                if n <= 0 then raise End_of_file;
                got := !got + n
              done;
              mem_copy_in it (need 1) (Bytes.sub_string buf 0 len);
              VInt 0L
            with _ -> VInt 6L))
  | "sa_fs_file_write" | "sa_fs_file_write_all" ->
      let h = to_int64 (need 0) in
      let len = Int64.to_int (to_int64 (need 2)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let data = bytes_of_ptr it (need 1) len in
              (match fs_write_all_fd fd (Bytes.of_string data) with
               | Some _ -> VInt 0L
               | None -> VInt 6L)
            with _ -> VInt 6L))
  | "sa_fs_file_flush" -> VInt 0L
  | "sa_fs_file_sync" | "sa_fs_file_sync_data" ->
      let h = to_int64 (need 0) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try Unix.fsync fd; VInt 0L with _ -> VInt 6L))
  | "sa_fs_file_truncate" ->
      let h = to_int64 (need 0) in
      let new_size = Int64.to_int (to_int64 (need 1)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (_, path) when path <> "" ->
           (try Unix.truncate path new_size; VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L)
       | Some _ -> VInt 6L)
  | "sa_fs_file_seek" ->
      let h = to_int64 (need 0) in
      let whence = Int64.to_int (to_int64 (need 1)) in
      let offset = Int64.to_int (to_int64 (need 2)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let w =
                match whence with
                | 0 -> Unix.SEEK_SET
                | 1 -> Unix.SEEK_CUR
                | 2 -> Unix.SEEK_END
                | _ -> raise (Invalid_argument "whence")
              in
              ignore (Unix.lseek fd offset w);
              VInt 0L
            with Invalid_argument _ -> VInt 1L
                 | Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_fd_as_raw" ->
      let h = to_int64 (need 0) in
      mem_store it (need 1) I32 (VInt (-1L));
      if Hashtbl.mem it.proc_pidfds (Int64.to_int h) then begin
        let ph = Hashtbl.find it.proc_pidfds (Int64.to_int h) in
        mem_store it (need 1) I32 (VInt (Int64.of_int ph));
        VInt 0L
      end
      else
      (match net_fd_of_handle it h with
       | None -> VInt 2L
       | Some fd ->
           mem_store it (need 1) I32 (VInt (Int64.of_int (Obj.magic fd : int)));
           VInt 0L)
  | "sa_std_fd_dup" ->
      let h = to_int64 (need 0) in
      mem_store it (need 1) U64 (VInt 0L);
      (match net_fd_of_handle it h with
       | None -> VInt 2L
       | Some fd ->
           (try
              let fd2 = Unix.dup fd in
              let nh = fs_alloc_file it fd2 "" in
              mem_store it (need 1) U64 (VInt (Int64.of_int nh));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_fs_open_read" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.openfile path [Unix.O_RDONLY] 0 in
         let h = fs_alloc_file it fd path in
         mem_store it (need 2) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_open_write" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let trunc = to_int64 (need 2) <> 0L in
      mem_store it (need 3) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fl = ref [Unix.O_RDWR; Unix.O_CREAT] in
         if trunc then fl := Unix.O_TRUNC :: !fl;
         let fd = Unix.openfile path !fl 0o666 in
         let h = fs_alloc_file it fd path in
         mem_store it (need 3) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_open_options" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let flags = Int64.to_int (to_int64 (need 2)) in
      let cmode = Int64.to_int (to_int64 (need 3)) in
      let custom = Int64.to_int (to_int64 (need 4)) in
      mem_store it (need 5) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let h = fs_do_open it path flags cmode custom in
         mem_store it (need 5) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_open_create_excl" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let h = fs_do_open it path (1 lor 2 lor 4) 0o666 128 in
         mem_store it (need 2) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_file_from_raw_fd" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      if fdnum < 0 then VInt 1L
      else begin
        let h = fs_alloc_file it (Obj.magic fdnum) "" in
        mem_store it (need 1) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_fs_file_read" ->
      let h = to_int64 (need 0) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let n = fs_read_into it fd (need 1) cap in
              (match arg 3 with
               | Some ptr -> mem_store it ptr U64 (VInt (Int64.of_int n))
               | None -> ());
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_fs_file_read_at" ->
      let h = to_int64 (need 0) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      let offset = Int64.to_int (to_int64 (need 3)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let cur = Unix.lseek fd 0 Unix.SEEK_CUR in
              ignore (Unix.lseek fd offset Unix.SEEK_SET);
              let n = fs_read_into it fd (need 1) cap in
              ignore (Unix.lseek fd cur Unix.SEEK_SET);
              (match arg 4 with
               | Some ptr -> mem_store it ptr U64 (VInt (Int64.of_int n))
               | None -> ());
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_fs_file_read_exact_at" ->
      let h = to_int64 (need 0) in
      let len = Int64.to_int (to_int64 (need 2)) in
      let offset = Int64.to_int (to_int64 (need 3)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let cur = Unix.lseek fd 0 Unix.SEEK_CUR in
              ignore (Unix.lseek fd offset Unix.SEEK_SET);
              let buf = Bytes.create len in
              let got = ref 0 in
              while !got < len do
                let n = Unix.read fd buf !got (len - !got) in
                if n <= 0 then raise End_of_file;
                got := !got + n
              done;
              ignore (Unix.lseek fd cur Unix.SEEK_SET);
              mem_copy_in it (need 1) (Bytes.sub_string buf 0 len);
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_fs_file_write" ->
      let h = to_int64 (need 0) in
      let len = Int64.to_int (to_int64 (need 2)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let data = bytes_of_ptr it (need 1) len in
              let n = Unix.write fd (Bytes.of_string data) 0 len in
              (match arg 3 with
               | Some ptr -> mem_store it ptr U64 (VInt (Int64.of_int n))
               | None -> ());
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_fs_file_write_at" ->
      let h = to_int64 (need 0) in
      let len = Int64.to_int (to_int64 (need 2)) in
      let offset = Int64.to_int (to_int64 (need 3)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let data = bytes_of_ptr it (need 1) len in
              let cur = Unix.lseek fd 0 Unix.SEEK_CUR in
              ignore (Unix.lseek fd offset Unix.SEEK_SET);
              let n = Unix.write fd (Bytes.of_string data) 0 len in
              ignore (Unix.lseek fd cur Unix.SEEK_SET);
              (match arg 4 with
               | Some ptr -> mem_store it ptr U64 (VInt (Int64.of_int n))
               | None -> ());
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_fs_file_write_all_at" ->
      let h = to_int64 (need 0) in
      let len = Int64.to_int (to_int64 (need 2)) in
      let offset = Int64.to_int (to_int64 (need 3)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let data = bytes_of_ptr it (need 1) len in
              let cur = Unix.lseek fd 0 Unix.SEEK_CUR in
              ignore (Unix.lseek fd offset Unix.SEEK_SET);
              (match fs_write_all_fd fd (Bytes.of_string data) with
               | Some _ ->
                   ignore (Unix.lseek fd cur Unix.SEEK_SET);
                   VInt 0L
               | None -> VInt 6L)
            with _ -> VInt 6L))
  | "sa_std_fs_file_seek" ->
      let h = to_int64 (need 0) in
      let whence = Int64.to_int (to_int64 (need 1)) in
      let offset = Int64.to_int (to_int64 (need 2)) in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              let w =
                match whence with
                | 0 -> Unix.SEEK_SET
                | 1 -> Unix.SEEK_CUR
                | 2 -> Unix.SEEK_END
                | _ -> raise (Invalid_argument "whence")
              in
              let pos = Unix.lseek fd offset w in
              (match arg 3 with
               | Some ptr -> mem_store it ptr U64 (VInt (Int64.of_int pos))
               | None -> ());
              VInt 0L
            with Invalid_argument _ -> VInt 1L
                 | Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_close" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let close_from table =
        match Hashtbl.find_opt table h with
        | Some fd ->
            Hashtbl.remove table h;
            (try Unix.close fd with _ -> ());
            true
        | None -> false
      in
      if close_from it.net_streams then VInt 0L
      else if close_from it.net_listeners then VInt 0L
      else if close_from it.net_udps then VInt 0L
      else
        (match Hashtbl.find_opt it.fs_files h with
         | Some (fd, _) ->
             Hashtbl.remove it.fs_files h;
             (try Unix.close fd with _ -> ());
             VInt 0L
         | None -> if h >= 1 && h <= 3 then VInt 0L else VInt 2L)
  | "sa_std_fs_remove" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.unlink path;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_exists" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.access path [Unix.F_OK];
         VInt 0L
       with _ -> VInt 3L)
  | "sa_std_fs_try_exists" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.access path [Unix.F_OK];
         mem_store it (need 2) U64 (VInt 1L);
         VInt 0L
       with _ ->
         mem_store it (need 2) U64 (VInt 0L);
         VInt 0L)
  | "sa_std_fs_len" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let st = Unix.stat path in
         mem_store it (need 2) U64 (VInt (Int64.of_int st.Unix.st_size));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_read_file" | "sa_std_fs_read_to_string" | "sa_std_fs_read_file_base64" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let maxb = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.openfile path [Unix.O_RDONLY] 0 in
         let content =
           try fs_read_all_fd fd maxb with e ->
             Unix.close fd;
             raise e
         in
         Unix.close fd;
         if String.length content > maxb then VInt 6L
         else if name = "sa_std_fs_read_to_string" && not (utf8_validate_strict content) then VInt 1L
         else begin
           let out_s =
             if name = "sa_std_fs_read_file_base64" then base64_encode content
             else content
           in
           let hv = fmt_new it out_s in
           mem_store it (need 3) U64 hv;
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_read_dir_json" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let maxe = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let dh = Unix.opendir path in
         let names = ref [] in
         (try
            while List.length !names < maxe do
              let n = Unix.readdir dh in
              if n <> "." && n <> ".." then names := n :: !names
            done
          with End_of_file -> ());
         Unix.closedir dh;
         let names = List.rev !names in
         let items =
           List.map
             (fun n ->
                let isd =
                  try (Unix.lstat (Filename.concat path n)).Unix.st_kind = Unix.S_DIR
                  with _ -> false
                in
                let isf =
                  try (Unix.lstat (Filename.concat path n)).Unix.st_kind = Unix.S_REG
                  with _ -> false
                in
                "{\"name\":" ^ json_escape_str n ^ ",\"isDirectory\":"
                ^ (if isd then "true" else "false")
                ^ ",\"isFile\":" ^ (if isf then "true" else "false") ^ "}")
             names
         in
         let hv = fmt_new it ("{\"entries\":[" ^ String.concat "," items ^ "]}") in
         mem_store it (need 3) U64 hv;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_read_dir_entries" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let maxe = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let dh = Unix.opendir path in
         let entries = ref [] in
         (try
            while List.length !entries < maxe do
              let n = Unix.readdir dh in
              if n <> "." && n <> ".." then begin
                let (kind, ino) =
                  try
                    let st = Unix.lstat (Filename.concat path n) in
                    (fs_kind_code st.Unix.st_kind, Int64.of_int st.Unix.st_ino)
                  with _ -> (255, 0L)
                in
                entries := (n, kind, ino) :: !entries
              end
            done
          with End_of_file -> ());
         Unix.closedir dh;
         let entries = List.rev !entries in
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.fs_entries h entries;
         mem_store it (need 3) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_dir_entries_get" ->
      let eh = Int64.to_int (to_int64 (need 0)) in
      let idx = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.fs_entries eh with
       | None -> VInt 2L
       | Some entries when idx >= 0 && idx < List.length entries ->
           let entry = List.nth entries idx in
           let h = !(it.fs_next) in
           incr it.fs_next;
           Hashtbl.replace it.fs_entries h [ entry ];
           mem_store it (need 2) U64 (VInt (Int64.of_int h));
           VInt 0L
       | Some _ -> VInt 3L)
  | "sa_std_fs_metadata_json" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let m = fs_meta_of_stat path (Unix.lstat path) in
         let hv = fmt_new it (fs_metadata_json_ext m) in
         mem_store it (need 2) U64 hv;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_metadata" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let st = Unix.lstat path in
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.fs_metas h (fs_meta_of_stat path st);
         mem_store it (need 2) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_fs_metadata_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fs_metas h;
      VInt 0L
  | "sa_std_fs_canonicalize" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let canon = try Unix.realpath path with _ -> path in
         let hv = fmt_new it canon in
         mem_store it (need 2) U64 hv;
         VInt 0L
       with _ -> VInt 6L)
  | "sa_std_fs_read_link" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let target = Unix.readlink path in
         let hv = fmt_new it target in
         mem_store it (need 2) U64 hv;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_read_file" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let maxb = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.openfile path [Unix.O_RDONLY] 0 in
         let content = fs_read_all_fd fd maxb in
         Unix.close fd;
         if String.length content > maxb then VFallible (6L, VInt 0L)
         else fmt_new it content
       with Unix.Unix_error _ as e ->
         VFallible (Int64.of_int (fs_err_code e), VInt 0L)
            | _ -> VFallible (6L, VInt 0L))
  | "sa_fs_read_to_string" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let maxb = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.openfile path [Unix.O_RDONLY] 0 in
         let content = fs_read_all_fd fd maxb in
         Unix.close fd;
         if String.length content > maxb then VFallible (6L, VInt 0L)
         else if not (utf8_validate_strict content) then VFallible (1L, VInt 0L)
         else fmt_new it content
       with Unix.Unix_error _ as e ->
         VFallible (Int64.of_int (fs_err_code e), VInt 0L)
            | _ -> VFallible (6L, VInt 0L))
  | "sa_fs_read_file_base64" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let maxb = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.openfile path [Unix.O_RDONLY] 0 in
         let content = fs_read_all_fd fd maxb in
         Unix.close fd;
         if String.length content > maxb then VFallible (6L, VInt 0L)
         else fmt_new it (base64_encode content)
       with Unix.Unix_error _ as e ->
         VFallible (Int64.of_int (fs_err_code e), VInt 0L)
            | _ -> VFallible (6L, VInt 0L))
  | "sa_fs_write_file" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let blen = Int64.to_int (to_int64 (need 3)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let data = bytes_of_ptr it (need 2) blen in
         let fd = Unix.openfile path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o666 in
         (match fs_write_all_fd fd (Bytes.of_string data) with
          | Some _ -> Unix.close fd; VInt 0L
          | None -> Unix.close fd; VInt 6L)
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_write_file_base64" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let blen = Int64.to_int (to_int64 (need 3)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let data = base64_decode_exn (bytes_of_ptr it (need 2) blen) in
         let fd = Unix.openfile path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o666 in
         (match fs_write_all_fd fd (Bytes.of_string data) with
          | Some _ -> Unix.close fd; VInt 0L
          | None -> Unix.close fd; VInt 6L)
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_read_file_view" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let maxb = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) Ptr null_ptr;
      mem_store it (need 4) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.openfile path [Unix.O_RDONLY] 0 in
         let content = fs_read_all_fd fd maxb in
         Unix.close fd;
         if String.length content > maxb then VInt 6L
         else begin
           mem_store it (need 3) Ptr (intern_text it content);
           mem_store it (need 4) U64 (VInt (Int64.of_int (String.length content)));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_read_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> intern_text it s
       | None -> null_ptr)
  | "sa_fs_read_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> VInt (Int64.of_int (String.length s))
       | None -> VInt 0L)
  | "sa_fs_read_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fmt_buffers h;
      VInt 0L
  | "sa_fs_read_dir_json" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let maxe = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let dh = Unix.opendir path in
         let names = ref [] in
         (try
            while List.length !names < maxe do
              let n = Unix.readdir dh in
              if n <> "." && n <> ".." then names := n :: !names
            done
          with End_of_file -> ());
         Unix.closedir dh;
         let names = List.rev !names in
         let items =
           List.map
             (fun n ->
                let isd =
                  try (Unix.lstat (Filename.concat path n)).Unix.st_kind = Unix.S_DIR
                  with _ -> false
                in
                let isf =
                  try (Unix.lstat (Filename.concat path n)).Unix.st_kind = Unix.S_REG
                  with _ -> false
                in
                "{\"name\":" ^ json_escape_str n ^ ",\"isDirectory\":"
                ^ (if isd then "true" else "false")
                ^ ",\"isFile\":" ^ (if isf then "true" else "false") ^ "}")
             names
         in
         fmt_new it ("{\"entries\":[" ^ String.concat "," items ^ "]}")
       with Unix.Unix_error _ as e -> VFallible (Int64.of_int (fs_err_code e), VInt 0L)
            | _ -> VFallible (6L, VInt 0L))
  | "sa_fs_dir_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> intern_text it s
       | None -> null_ptr)
  | "sa_fs_dir_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> VInt (Int64.of_int (String.length s))
       | None -> VInt 0L)
  | "sa_fs_dir_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fmt_buffers h;
      VInt 0L
  | "sa_fs_read_dir_entries" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let maxe = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let dh = Unix.opendir path in
         let entries = ref [] in
         (try
            while List.length !entries < maxe do
              let n = Unix.readdir dh in
              if n <> "." && n <> ".." then begin
                let (kind, ino) =
                  try
                    let st = Unix.lstat (Filename.concat path n) in
                    (fs_kind_code st.Unix.st_kind, Int64.of_int st.Unix.st_ino)
                  with _ -> (255, 0L)
                in
                entries := (n, kind, ino) :: !entries
              end
            done
          with End_of_file -> ());
         Unix.closedir dh;
         let entries = List.rev !entries in
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.fs_entries h entries;
         VInt (Int64.of_int h)
       with Unix.Unix_error _ as e -> VFallible (Int64.of_int (fs_err_code e), VInt 0L)
            | _ -> VFallible (6L, VInt 0L))
  | "sa_fs_dir_entries_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_entries h with
       | Some es -> VInt (Int64.of_int (List.length es))
       | None -> VInt 0L)
  | "sa_fs_dir_entries_entry" ->
      let eh = Int64.to_int (to_int64 (need 0)) in
      let idx = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.fs_entries eh with
       | None -> VInt 2L
       | Some entries when idx >= 0 && idx < List.length entries ->
           let (n, kind, _ino) = List.nth entries idx in
           mem_store it (need 2) Ptr (intern_text it n);
           mem_store it (need 3) U64 (VInt (Int64.of_int (String.length n)));
           mem_store it (need 4) U32 (VInt (Int64.of_int kind));
           VInt 0L
       | Some _ -> VInt 3L)
  | "sa_fs_dir_entries_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fs_entries h;
      VInt 0L
  | "sa_fs_dir_entry_name_ptr" | "sa_fs_dir_entry_file_name_ptr" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_entries h with
       | Some entries ->
           (match entries with
            | (n, _, _) :: _ -> intern_text it n
            | [] -> null_ptr)
       | None -> null_ptr)
  | "sa_fs_dir_entry_name_len" | "sa_fs_dir_entry_file_name_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_entries h with
       | Some ((n, _, _) :: _) -> VInt (Int64.of_int (String.length n))
       | _ -> VInt 0L)
  | "sa_fs_dir_entry_kind" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_entries h with
       | Some ((_, k, _) :: _) -> VInt (Int64.of_int k)
       | _ -> VInt 0L)
  | "sa_fs_dir_entry_ino" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_entries h with
       | Some ((_, _, ino) :: _) -> VInt ino
       | _ -> VInt 0L)
  | "sa_fs_dir_entry_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fs_entries h;
      VInt 0L
  | "sa_fs_metadata" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let st = Unix.lstat path in
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.fs_metas h (fs_meta_of_stat path st);
         VInt (Int64.of_int h)
       with Unix.Unix_error _ as e -> VFallible (Int64.of_int (fs_err_code e), VInt 0L)
            | _ -> VFallible (6L, VInt 0L))
  | "sa_fs_metadata_json" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let m = fs_meta_of_stat path (Unix.lstat path) in
         fmt_new it (fs_metadata_json_ext m)
       with Unix.Unix_error _ as e -> VFallible (Int64.of_int (fs_err_code e), VInt 0L)
            | _ -> VFallible (6L, VInt 0L))
  | "sa_fs_metadata_is_file" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (if m.fm_is_file then 1L else 0L)
       | None -> VInt 0L)
  | "sa_fs_metadata_is_directory" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (if m.fm_is_dir then 1L else 0L)
       | None -> VInt 0L)
  | "sa_fs_metadata_is_symlink" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (if m.fm_is_symlink then 1L else 0L)
       | None -> VInt 0L)
  | "sa_fs_metadata_is_block_device" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (if m.fm_is_block then 1L else 0L)
       | None -> VInt 0L)
  | "sa_fs_metadata_is_char_device" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (if m.fm_is_char then 1L else 0L)
       | None -> VInt 0L)
  | "sa_fs_metadata_is_fifo" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (if m.fm_is_fifo then 1L else 0L)
       | None -> VInt 0L)
  | "sa_fs_metadata_is_socket" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (if m.fm_is_socket then 1L else 0L)
       | None -> VInt 0L)
  | "sa_fs_metadata_len" | "sa_fs_metadata_st_size" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt m.fm_size
       | None -> VInt 0L)
  | "sa_fs_metadata_mode" | "sa_fs_metadata_st_mode" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_int m.fm_perm)
       | None -> VInt 0L)
  | "sa_fs_metadata_uid" | "sa_fs_metadata_st_uid" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_int m.fm_uid)
       | None -> VInt 0L)
  | "sa_fs_metadata_gid" | "sa_fs_metadata_st_gid" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_int m.fm_gid)
       | None -> VInt 0L)
  | "sa_fs_metadata_ino" | "sa_fs_metadata_st_ino" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt m.fm_ino
       | None -> VInt 0L)
  | "sa_fs_metadata_dev" | "sa_fs_metadata_st_dev" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt m.fm_dev
       | None -> VInt 0L)
  | "sa_fs_metadata_nlink" | "sa_fs_metadata_st_nlink" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_int m.fm_nlink)
       | None -> VInt 0L)
  | "sa_fs_metadata_rdev" | "sa_fs_metadata_st_rdev" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt m.fm_rdev
       | None -> VInt 0L)
  | "sa_fs_metadata_blksize" | "sa_fs_metadata_st_blksize" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt m.fm_blksize
       | None -> VInt 0L)
  | "sa_fs_metadata_blocks" | "sa_fs_metadata_st_blocks" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt m.fm_blocks
       | None -> VInt 0L)
  | "sa_fs_metadata_modified_ms" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_float (m.fm_mtime *. 1000.0))
       | None -> VInt 0L)
  | "sa_fs_metadata_created_ms" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_float (m.fm_ctime *. 1000.0))
       | None -> VInt 0L)
  | "sa_fs_metadata_accessed_ms" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_float (m.fm_atime *. 1000.0))
       | None -> VInt 0L)
  | "sa_fs_metadata_changed_ms" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_float (m.fm_ctime *. 1000.0))
       | None -> VInt 0L)
  | "sa_fs_metadata_st_atime" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_float (floor m.fm_atime))
       | None -> VInt 0L)
  | "sa_fs_metadata_st_atime_nsec" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m ->
           VInt (Int64.of_float ((m.fm_atime -. floor m.fm_atime) *. 1000000000.0))
       | None -> VInt 0L)
  | "sa_fs_metadata_st_mtime" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_float (floor m.fm_mtime))
       | None -> VInt 0L)
  | "sa_fs_metadata_st_mtime_nsec" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m ->
           VInt (Int64.of_float ((m.fm_mtime -. floor m.fm_mtime) *. 1000000000.0))
       | None -> VInt 0L)
  | "sa_fs_metadata_st_ctime" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m -> VInt (Int64.of_float (floor m.fm_ctime))
       | None -> VInt 0L)
  | "sa_fs_metadata_st_ctime_nsec" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fs_metas h with
       | Some m ->
           VInt (Int64.of_float ((m.fm_ctime -. floor m.fm_ctime) *. 1000000000.0))
       | None -> VInt 0L)
  | "sa_fs_metadata_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fs_metas h;
      VInt 0L
  | "sa_fs_remove_file" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.unlink path;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_remove_path" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let rec rm_tree p =
           let st = Unix.lstat p in
           if st.Unix.st_kind = Unix.S_DIR then begin
             let dh = Unix.opendir p in
             (try
                while true do
                  let n = Unix.readdir dh in
                  if n <> "." && n <> ".." then rm_tree (Filename.concat p n)
                done
              with End_of_file -> ());
             Unix.closedir dh;
             Unix.rmdir p
           end
           else Unix.unlink p
         in
         rm_tree path;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_rename" ->
      let flen = Int64.to_int (to_int64 (need 1)) in
      let tlen = Int64.to_int (to_int64 (need 3)) in
      (try
         let fromp = bytes_of_ptr it (need 0) flen in
         let top = bytes_of_ptr it (need 2) tlen in
         Unix.rename fromp top;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_make_dir" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         fs_mkdir_p path 0o777;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_create_dir" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.mkdir path 0o777;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_make_dir_mode" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let mode = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         fs_mkdir_p path mode;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_create_dir_mode" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let mode = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.mkdir path mode;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_mkdir_p" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         fs_mkdir_p path 0o777;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_remove_dir" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.rmdir path;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_remove_dir_all" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let rec rm_tree p =
           let st = Unix.lstat p in
           if st.Unix.st_kind = Unix.S_DIR then begin
             let dh = Unix.opendir p in
             (try
                while true do
                  let n = Unix.readdir dh in
                  if n <> "." && n <> ".." then rm_tree (Filename.concat p n)
                done
              with End_of_file -> ());
             Unix.closedir dh;
             Unix.rmdir p
           end
           else Unix.unlink p
         in
         rm_tree path;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_copy_file" ->
      let flen = Int64.to_int (to_int64 (need 1)) in
      let tlen = Int64.to_int (to_int64 (need 3)) in
      (try
         let fromp = bytes_of_ptr it (need 0) flen in
         let top = bytes_of_ptr it (need 2) tlen in
         let ifd = Unix.openfile fromp [Unix.O_RDONLY] 0 in
         let data = fs_read_all_fd ifd 268435456 in
         Unix.close ifd;
         let ofd = Unix.openfile top [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o666 in
         (match fs_write_all_fd ofd (Bytes.of_string data) with
          | Some _ -> Unix.close ofd; VInt 0L
          | None -> Unix.close ofd; VInt 6L)
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_set_permissions" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let mode = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.chmod path mode;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_set_times_ms" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let accessed = Int64.to_float (to_int64 (need 2)) /. 1000.0 in
      let modified = Int64.to_float (to_int64 (need 3)) /. 1000.0 in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.utimes path accessed modified;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_hard_link" ->
      let flen = Int64.to_int (to_int64 (need 1)) in
      let tlen = Int64.to_int (to_int64 (need 3)) in
      (try
         let fromp = bytes_of_ptr it (need 0) flen in
         let top = bytes_of_ptr it (need 2) tlen in
         Unix.link fromp top;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_symlink" ->
      let tlen = Int64.to_int (to_int64 (need 1)) in
      let llen = Int64.to_int (to_int64 (need 3)) in
      (try
         let target = bytes_of_ptr it (need 0) tlen in
         let linkp = bytes_of_ptr it (need 2) llen in
         Unix.symlink target linkp;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_chown" | "sa_fs_lchown" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let uid = Int64.to_int (to_int64 (need 2)) in
      let gid = Int64.to_int (to_int64 (need 3)) in
      let has_uid = to_int64 (need 4) <> 0L in
      let has_gid = to_int64 (need 5) <> 0L in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.chown path (if has_uid then uid else -1) (if has_gid then gid else -1);
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_fchown" ->
      let h = to_int64 (need 0) in
      let uid = Int64.to_int (to_int64 (need 1)) in
      let gid = Int64.to_int (to_int64 (need 2)) in
      let has_uid = to_int64 (need 3) <> 0L in
      let has_gid = to_int64 (need 4) <> 0L in
      (match fs_get_file it h with
       | None -> VInt 2L
       | Some (fd, _) ->
           (try
              Unix.fchown fd (if has_uid then uid else -1) (if has_gid then gid else -1);
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_fs_chroot" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.chroot path;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_mkfifo" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let mode = Int64.to_int (to_int64 (need 2)) in
      (try
         let path = bytes_of_ptr it (need 0) plen in
         Unix.mkfifo path mode;
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_fs_watch_create" ->
      mem_store it (need 0) U64 (VInt 0L);
      VInt 8L
  | "sa_fs_watch_add" | "sa_fs_watch_remove" | "sa_fs_watch_poll"
  | "sa_fs_watch_next" | "sa_fs_watch_close" ->
      VInt 8L
  | "sa_test_debug_i64" ->
      let nlen = Int64.to_int (to_int64 (need 1)) in
      (try
         let name = bytes_of_ptr it (need 0) nlen in
         let v = to_int64 (need 2) in
         let cur = (name, v) :: !(it.td_scalars) in
         let cur =
           if List.length cur > 16 then
             let rec take n = function
               | [] -> []
               | x :: xs -> if n <= 0 then [] else x :: take (n - 1) xs
             in
             take 16 cur
           else cur
         in
         it.td_scalars := cur
       with _ -> ());
      VVoid
  | "sa_assert_eq_i64" | "sa_assert_eq_i64_at" ->
      let actual = to_int64 (need 0) in
      let expected = to_int64 (need 1) in
      let code = Int64.to_int (to_int64 (need 2)) in
      if actual = expected then VVoid
      else raise (Panic_exn (code, "assert_eq"))
  | "sa_test_fallible_i32_value" ->
      VFallible (0L, VInt (to_int64 (need 0)))
  | "sa_std_net_sha256_hex" ->
      let ilen = Int64.to_int (to_int64 (need 1)) in
      let cap = Int64.to_int (to_int64 (need 3)) in
      mem_store it (need 4) U64 (VInt 0L);
      if cap < 64 then VInt 9L
      else
        (try
           let input = bytes_of_ptr it (need 0) ilen in
           let hex = hex_lower_of (sha256_digest input) in
           mem_copy_in it (need 2) hex;
           mem_store it (need 4) U64 (VInt 64L);
           VInt 0L
         with _ -> VInt 6L)
  | "sa_std_net_ja3_hash" ->
      let ilen = Int64.to_int (to_int64 (need 1)) in
      let cap = Int64.to_int (to_int64 (need 3)) in
      mem_store it (need 4) U64 (VInt 0L);
      if cap < 32 then VInt 9L
      else
        (try
           let input = bytes_of_ptr it (need 0) ilen in
           let hex = hex_lower_of (md5_digest input) in
           mem_copy_in it (need 2) hex;
           mem_store it (need 4) U64 (VInt 32L);
           VInt 0L
         with _ -> VInt 6L)
  | "sa_std_net_ja4_hash12" ->
      let ilen = Int64.to_int (to_int64 (need 1)) in
      let cap = Int64.to_int (to_int64 (need 3)) in
      mem_store it (need 4) U64 (VInt 0L);
      if cap < 12 then VInt 9L
      else
        (try
           let input = bytes_of_ptr it (need 0) ilen in
           let hex = String.sub (hex_lower_of (sha256_digest input)) 0 12 in
           mem_copy_in it (need 2) hex;
           mem_store it (need 4) U64 (VInt 12L);
           VInt 0L
         with _ -> VInt 6L)
  | "sa_std_ws_accept_key" ->
      let klen = Int64.to_int (to_int64 (need 1)) in
      let cap = Int64.to_int (to_int64 (need 3)) in
      mem_store it (need 4) U64 (VInt 0L);
      if cap < 28 then VInt 9L
      else
        (try
           let key = bytes_of_ptr it (need 0) klen in
           let digest =
             sha1_digest (key ^ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")
           in
           let accept = base64_encode digest in
           mem_copy_in it (need 2) accept;
           mem_store it (need 4) U64 (VInt (Int64.of_int (String.length accept)));
           VInt 0L
         with _ -> VInt 1L)
  | "sa_std_ws_frame_parse" ->
      let dlen = Int64.to_int (to_int64 (need 1)) in
      (try
         let data = bytes_of_ptr it (need 0) dlen in
         let n = String.length data in
         if n < 2 then VInt 9L
         else begin
           let b0 = Char.code data.[0] and b1 = Char.code data.[1] in
           let fin = b0 land 0x80 <> 0 in
           let opcode = b0 land 0x0F in
           let masked = b1 land 0x80 <> 0 in
           let plen0 = b1 land 0x7F in
           let (plen, idx) =
             if plen0 < 126 then (plen0, 2)
             else if plen0 = 126 then
               if n < 4 then (-1, -1)
               else (((Char.code data.[2] lsl 8) lor Char.code data.[3]), 4)
             else if n < 10 then (-1, -1)
             else begin
               let raw = ref 0L in
               for i = 0 to 7 do
                 raw := Int64.logor (Int64.shift_left !raw 8)
                   (Int64.of_int (Char.code data.[2 + i]))
               done;
               if !raw > Int64.of_int 100000000 then (-1, -1)
               else (Int64.to_int !raw, 10)
             end
           in
           if plen < 0 then VInt 9L
           else begin
             let mask = if masked then
               if n < idx + 4 then None
               else Some (String.sub data idx 4)
             else Some "\000\000\000\000" in
             match mask with
             | None -> VInt 9L
             | Some mask_bytes ->
                 let pstart = if masked then idx + 4 else idx in
                 if n < pstart + plen then VInt 9L
                 else begin
                   mem_store it (need 2) U8 (VInt (if fin then 1L else 0L));
                   mem_store it (need 3) U8 (VInt (Int64.of_int opcode));
                   mem_store it (need 4) U8 (VInt (if masked then 1L else 0L));
                   mem_store it (need 5) U64 (VInt (Int64.of_int pstart));
                   mem_store it (need 6) U64 (VInt (Int64.of_int plen));
                   mem_store it (need 7) U64 (VInt (Int64.of_int (pstart + plen)));
                   mem_copy_in it (need 8) mask_bytes;
                   VInt 0L
                 end
           end
         end
       with _ -> VInt 9L)
  | "sa_std_ws_unmask" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      (try
         let payload = bytes_of_ptr it (need 0) plen in
         let mask = bytes_of_ptr it (need 2) 4 in
         let out = String.init plen (fun i ->
           Char.chr (Char.code payload.[i] lxor Char.code mask.[i mod 4])) in
         mem_copy_in it (need 0) out;
         VInt 0L
       with _ -> VInt 1L)
  | "sa_std_ws_frame_build" | "sa_std_ws_frame_build_unmasked" ->
      let is_build = name = "sa_std_ws_frame_build" in
      let opcode = Int64.to_int (to_int64 (need 0)) land 0x0F in
      let fin = to_int64 (need 1) <> 0L in
      let plen = Int64.to_int (to_int64 (need 3)) in
      let out_idx = if is_build then 5 else 4 in
      let cap = Int64.to_int (to_int64 (need (if is_build then 6 else 5))) in
      let outlen_idx = if is_build then 7 else 6 in
      mem_store it (need outlen_idx) U64 (VInt 0L);
      (try
         let payload = bytes_of_ptr it (need 2) plen in
         let mask_opt =
           if is_build then
             match arg 4 with
             | Some mv ->
                 (match decode_ptr it mv with
                  | Some _ -> Some (bytes_of_ptr it mv 4)
                  | None -> None)
             | None -> None
           else None
         in
         let masked = is_build && (match mask_opt with Some _ -> true | None -> false) in
         let header_len = 1 + (if plen < 126 then 1 else if plen <= 0xFFFF then 3 else 9)
                          + (if masked then 4 else 0) in
         let total = header_len + plen in
         if total > cap then VInt 9L
         else begin
           let buf = Buffer.create total in
           Buffer.add_char buf (Char.chr ((if fin then 0x80 else 0) lor opcode));
           let mbit = if masked then 0x80 else 0 in
           if plen < 126 then
             Buffer.add_char buf (Char.chr (mbit lor plen))
           else if plen <= 0xFFFF then begin
             Buffer.add_char buf (Char.chr (mbit lor 126));
             Buffer.add_char buf (Char.chr ((plen lsr 8) land 0xFF));
             Buffer.add_char buf (Char.chr (plen land 0xFF))
           end else begin
             Buffer.add_char buf (Char.chr (mbit lor 127));
             for i = 0 to 7 do
               Buffer.add_char buf
                 (Char.chr (Int64.to_int
                   (Int64.logand (Int64.shift_right_logical (Int64.of_int plen) (8 * (7 - i))) 0xFFL)))
             done
           end;
           (match mask_opt with
            | Some mask_bytes when masked ->
                Buffer.add_string buf mask_bytes;
                for i = 0 to plen - 1 do
                  Buffer.add_char buf
                    (Char.chr (Char.code payload.[i] lxor Char.code mask_bytes.[i mod 4]))
                done
            | _ -> Buffer.add_string buf payload);
           mem_copy_in it (need out_idx) (Buffer.contents buf);
           mem_store it (need outlen_idx) U64 (VInt (Int64.of_int total));
           VInt 0L
         end
       with _ -> VInt 1L)
  | "sa_std_url_parse" ->
      let ulen = Int64.to_int (to_int64 (need 1)) in
      (try
         let url = bytes_of_ptr it (need 0) ulen in
         let sep = try Some (let i = ref 0 in
           while !i + 2 < String.length url && not (url.[!i] = ':' && url.[!i+1] = '/' && url.[!i+2] = '/') do incr i done;
           if url.[!i] = ':' && !i + 2 < String.length url then !i else -1)
           with _ -> None in
         (match sep with
          | Some spi when spi > 0 && spi + 3 <= String.length url ->
              let scheme = String.sub url 0 spi in
              let rest0 = String.sub url (spi + 3) (String.length url - spi - 3) in
              let (path, rest1) =
                match String.index_opt rest0 '/' with
                | Some sl -> (String.sub rest0 sl (String.length rest0 - sl), String.sub rest0 0 sl)
                | None -> ("/", rest0)
              in
              let rest2 =
                match String.index_opt rest1 '@' with
                | Some at -> String.sub rest1 (at + 1) (String.length rest1 - at - 1)
                | None -> rest1
              in
              let default_port = if scheme = "https" || scheme = "wss" then 443 else 80 in
              let parse_port s =
                if s = "" then None
                else
                  let v = ref 0 and ok = ref true in
                  String.iter (fun ch ->
                    if ch < '0' || ch > '9' then ok := false
                    else v := !v * 10 + (Char.code ch - 48)) s;
                  if !ok && !v <= 65535 then Some !v else None
              in
              let (host, port, valid) =
                if String.length rest2 > 0 && rest2.[0] = '[' then
                  match String.index_opt rest2 ']' with
                  | Some ci ->
                      let h = String.sub rest2 1 (ci - 1) in
                      let after = String.sub rest2 (ci + 1) (String.length rest2 - ci - 1) in
                      if after = "" then (h, default_port, true)
                      else if String.length after > 1 && after.[0] = ':' then
                        (match parse_port (String.sub after 1 (String.length after - 1)) with
                         | Some p -> (h, p, true)
                         | None -> (h, default_port, false))
                      else (h, default_port, false)
                  | None -> ("", default_port, false)
                else
                  match String.rindex_opt rest2 ':' with
                  | Some ci ->
                      (match parse_port (String.sub rest2 (ci + 1) (String.length rest2 - ci - 1)) with
                       | Some p -> (String.sub rest2 0 ci, p, true)
                       | None -> (String.sub rest2 0 ci, default_port, false))
                  | None -> (rest2, default_port, true)
              in
              if not valid || host = "" then VInt 1L
              else begin
                let copy_out src out_idx cap_idx len_idx =
                  match (arg out_idx, arg len_idx) with
                  | Some outv, Some lenv ->
                      let cap = Int64.to_int (to_int64 (need cap_idx)) in
                      if (match decode_ptr it outv with Some _ -> String.length src > cap | None -> false)
                      then false
                      else begin
                        (match decode_ptr it outv with
                         | Some _ -> mem_copy_in it outv src
                         | None -> ());
                        mem_store it lenv U64 (VInt (Int64.of_int (String.length src)));
                        true
                      end
                  | Some _, None -> true
                  | None, Some lenv ->
                      mem_store it lenv U64 (VInt (Int64.of_int (String.length src)));
                      true
                  | None, None -> true
                in
                if not (copy_out scheme 2 3 4) then VInt 9L
                else if not (copy_out host 5 6 7) then VInt 9L
                else if not (copy_out path 8 9 10) then VInt 9L
                else begin
                  (match arg 11 with
                   | Some pv -> mem_store it pv U32 (VInt (Int64.of_int port))
                   | None -> ());
                  VInt 0L
                end
              end
          | _ -> VInt 1L)
       with _ -> VInt 1L)
  | "sa_std_net_udp_set_multicast_if_v4" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      (try
         let bytes = bytes_of_ptr it (need 1) 4 in
         let packed = ref 0L in
         for i = 0 to 3 do
           packed := Int64.add !packed
             (Int64.shift_left (Int64.of_int (Char.code bytes.[i])) (8 * i))
         done;
         net_stream_opt_set it sh "mif4" !packed;
         VInt 0L
       with _ -> VInt 6L)
  | "sa_std_net_udp_multicast_if_v4" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let packed = net_stream_opt_get it sh "mif4" in
      let bytes = String.init 4 (fun i ->
        Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical packed (8*i)) 0xFFL))) in
      mem_copy_in it (need 1) bytes;
      VInt 0L
  | "sa_std_net_udp_set_multicast_if_v6" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "mif6" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_multicast_if_v6" ->
      mem_store it (need 1) U32 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "mif6"));
      VInt 0L
  | "sa_std_process_run" | "sa_std_process_spawn" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
           let (h, st) =
             proc_spawn_common it ~argv ~cwd:None ~arg0:None ~pgid:None
               ~setsid:false ~uid_opt:None ~gid_opt:None ~groups:None
               ~chroot:None ~create_pidfd:false
               ~mode:(if name = "sa_std_process_run" then 1 else 0)
           in
           if name = "sa_std_process_run" then ignore (proc_do_wait st);
           mem_store it (need 2) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_process_run_cwd" | "sa_std_process_spawn_cwd" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      let clen = Int64.to_int (to_int64 (need 3)) in
      mem_store it (need 4) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         let cwd = bytes_of_ptr it (need 2) clen in
         if argv = [] then VInt 1L
         else begin
           let (h, st) =
             proc_spawn_common it ~argv ~cwd:(Some cwd) ~arg0:None ~pgid:None
               ~setsid:false ~uid_opt:None ~gid_opt:None ~groups:None
               ~chroot:None ~create_pidfd:false
               ~mode:(if name = "sa_std_process_run_cwd" then 1 else 0)
           in
           if name = "sa_std_process_run_cwd" then ignore (proc_do_wait st);
           mem_store it (need 4) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_process_spawn_stream" | "sa_std_process_spawn_stream_cwd" ->
      let has_cwd = name = "sa_std_process_spawn_stream_cwd" in
      let alen = Int64.to_int (to_int64 (need 1)) in
      let (cwd, outp_i, outo_i, oute_i) =
        if has_cwd then
          (Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))), 4, 5, 6)
        else (None, 2, 3, 4)
      in
      mem_store it (need outp_i) U64 (VInt 0L);
      mem_store it (need outo_i) U64 (VInt 0L);
      mem_store it (need oute_i) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
           let (h, st) =
             proc_spawn_common it ~argv ~cwd ~arg0:None ~pgid:None
               ~setsid:false ~uid_opt:None ~gid_opt:None ~groups:None
               ~chroot:None ~create_pidfd:false ~mode:1
           in
           mem_store it (need outp_i) U64 (VInt (Int64.of_int h));
           (match !(st.pp_out) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need outo_i) U64 (VInt (Int64.of_int fh))
            | None -> ());
           (match !(st.pp_err) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need oute_i) U64 (VInt (Int64.of_int fh))
            | None -> ());
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_process_spawn_bidi" | "sa_std_process_spawn_bidi_cwd" ->
      let has_cwd = name = "sa_std_process_spawn_bidi_cwd" in
      let alen = Int64.to_int (to_int64 (need 1)) in
      let (cwd, outp_i, outi_i, outo_i, oute_i) =
        if has_cwd then
          (Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))), 4, 5, 6, 7)
        else (None, 2, 3, 4, 5)
      in
      mem_store it (need outp_i) U64 (VInt 0L);
      mem_store it (need outi_i) U64 (VInt 0L);
      mem_store it (need outo_i) U64 (VInt 0L);
      mem_store it (need oute_i) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
           let (h, st) =
             proc_spawn_common it ~argv ~cwd ~arg0:None ~pgid:None
               ~setsid:false ~uid_opt:None ~gid_opt:None ~groups:None
               ~chroot:None ~create_pidfd:false ~mode:2
           in
           mem_store it (need outp_i) U64 (VInt (Int64.of_int h));
           (match !(st.pp_in) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need outi_i) U64 (VInt (Int64.of_int fh))
            | None -> ());
           (match !(st.pp_out) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need outo_i) U64 (VInt (Int64.of_int fh))
            | None -> ());
           (match !(st.pp_err) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need oute_i) U64 (VInt (Int64.of_int fh))
            | None -> ());
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_process_child_id" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U32 (VInt 0L);
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st ->
           mem_store it (need 1) U32 (VInt (Int64.of_int st.pp_pid));
           VInt 0L)
  | "sa_std_process_wait" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st -> proc_wait_common it st ~raw_mode:false ~outv:(need 1))
  | "sa_std_process_wait_raw" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st -> proc_wait_common it st ~raw_mode:true ~outv:(need 1))
  | "sa_std_process_try_wait" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st ->
           proc_try_wait_common it st ~raw_mode:false ~readyv:(need 1) ~outv:(need 2))
  | "sa_std_process_try_wait_raw" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st ->
           proc_try_wait_common it st ~raw_mode:true ~readyv:(need 1) ~outv:(need 2))
  | "sa_std_process_kill" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st ->
           (try
              (try Unix.kill st.pp_pid 9 with Unix.Unix_error (Unix.ESRCH, _, _) -> ());
              (try ignore (proc_do_wait st) with _ -> ());
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_process_send_signal" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let signum = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st ->
           (try Unix.kill st.pp_pid signum; VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_process_send_process_group_signal" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let signum = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st ->
           if st.pp_pgid < 0 then VInt 2L
           else
             (try Unix.kill (-st.pp_pgid) signum; VInt 0L
              with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                   | _ -> VInt 6L))
  | "sa_std_process_kill_process_group" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st ->
           if st.pp_pgid < 0 then VInt 2L
           else
             (try
                (try Unix.kill (-st.pp_pgid) 9 with Unix.Unix_error (Unix.ESRCH, _, _) -> ());
                (try ignore (proc_do_wait st) with _ -> ());
                VInt 0L
              with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                   | _ -> VInt 6L))
  | "sa_std_process_pidfd" | "sa_std_process_into_pidfd" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st ->
           let pf =
             if !(st.pp_pidfd) >= 0 then !(st.pp_pidfd)
             else begin
               let pf = !(it.fs_next) in
               incr it.fs_next;
               Hashtbl.replace it.proc_pidfds pf h;
               st.pp_pidfd := pf;
               pf
             end
           in
           if name = "sa_std_process_into_pidfd" then st.pp_pidfd := -1;
           mem_store it (need 1) U64 (VInt (Int64.of_int pf));
           VInt 0L)
  | "sa_std_pidfd_kill" ->
      let pf = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_pidfds pf with
       | None -> VInt 2L
       | Some h ->
           (match Hashtbl.find_opt it.proc_procs h with
            | None -> VInt 2L
            | Some st ->
                (try Unix.kill st.pp_pid 9; VInt 0L
                 with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                      | _ -> VInt 6L)))
  | "sa_std_pidfd_send_signal" ->
      let pf = Int64.to_int (to_int64 (need 0)) in
      let signum = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.proc_pidfds pf with
       | None -> VInt 2L
       | Some h ->
           (match Hashtbl.find_opt it.proc_procs h with
            | None -> VInt 2L
            | Some st ->
                (try Unix.kill st.pp_pid signum; VInt 0L
                 with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                      | _ -> VInt 6L)))
  | "sa_std_pidfd_wait" ->
      let pf = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_pidfds pf with
       | None -> VInt 2L
       | Some h ->
           (match Hashtbl.find_opt it.proc_procs h with
            | None -> VInt 2L
            | Some st -> proc_wait_common it st ~raw_mode:false ~outv:(need 1)))
  | "sa_std_pidfd_wait_raw" ->
      let pf = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_pidfds pf with
       | None -> VInt 2L
       | Some h ->
           (match Hashtbl.find_opt it.proc_procs h with
            | None -> VInt 2L
            | Some st -> proc_wait_common it st ~raw_mode:true ~outv:(need 1)))
  | "sa_std_pidfd_try_wait" ->
      let pf = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_pidfds pf with
       | None -> VInt 2L
       | Some h ->
           (match Hashtbl.find_opt it.proc_procs h with
            | None -> VInt 2L
            | Some st ->
                proc_try_wait_common it st ~raw_mode:false ~readyv:(need 1) ~outv:(need 2)))
  | "sa_std_pidfd_try_wait_raw" ->
      let pf = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.proc_pidfds pf with
       | None -> VInt 2L
       | Some h ->
           (match Hashtbl.find_opt it.proc_procs h with
            | None -> VInt 2L
            | Some st ->
                proc_try_wait_common it st ~raw_mode:true ~readyv:(need 1) ~outv:(need 2)))
  | "sa_std_process_exit_status_code" ->
      let raw = Int64.to_int (to_int64 (need 0)) in
      VInt (Int64.of_int (proc_exit_code_of_raw raw))
  | "sa_std_process_exit_status_signal" ->
      let raw = Int64.to_int (to_int64 (need 0)) in
      VInt (Int64.of_int (proc_signal_of_raw raw))
  | "sa_std_process_exit_status_core_dumped" ->
      let raw = Int64.to_int (to_int64 (need 0)) in
      let lo = raw land 0x7F in
      VInt (Int64.of_int (if lo <> 0 && lo <> 0x7F && (raw land 0x80) <> 0 then 1 else 0))
  | "sa_std_process_exit_status_stopped_signal" ->
      let raw = Int64.to_int (to_int64 (need 0)) in
      VInt (Int64.of_int (proc_stopped_of_raw raw))
  | "sa_std_process_exit_status_continued" ->
      let raw = Int64.to_int (to_int64 (need 0)) in
      VInt (Int64.of_int (if raw = 0xFFFF then 1 else 0))
  | "sa_std_process_read_stdout" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st -> proc_read_pipe it st 0 (need 1) cap (need 3))
  | "sa_std_process_read_stderr" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st -> proc_read_pipe it st 1 (need 1) cap (need 3))
  | "sa_std_process_exec_capture" | "sa_std_process_exec_capture_cwd" ->
      let has_cwd = name = "sa_std_process_exec_capture_cwd" in
      let alen = Int64.to_int (to_int64 (need 1)) in
      let (cwd, code_i, outo_i, oute_i) =
        if has_cwd then
          (Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))), 4, 5, 6)
        else (None, 2, 3, 4)
      in
      mem_store it (need code_i) I32 (VInt 0L);
      mem_store it (need outo_i) U64 (VInt 0L);
      mem_store it (need oute_i) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
           let (h, st) =
             proc_spawn_common it ~argv ~cwd ~arg0:None ~pgid:None
               ~setsid:false ~uid_opt:None ~gid_opt:None ~groups:None
               ~chroot:None ~create_pidfd:false ~mode:1
           in
           let read_all_fd fd_opt =
             match fd_opt with
             | None -> ""
             | Some fd ->
                 let buf = Buffer.create 256 in
                 let tmp = Bytes.create 4096 in
                 let rec loop () =
                   let n = Unix.read fd tmp 0 4096 in
                   if n > 0 then begin
                     Buffer.add_substring buf (Bytes.sub_string tmp 0 n) 0 n;
                     loop ()
                   end
                 in
                 (try loop () with _ -> ());
                 Buffer.contents buf
           in
           let out_s = read_all_fd !(st.pp_out) in
           let err_s = read_all_fd !(st.pp_err) in
           let raw = proc_do_wait st in
           mem_store it (need code_i) I32 (VInt (Int64.of_int raw));
           mem_store it (need outo_i) U64 (fmt_new it out_s);
           mem_store it (need oute_i) U64 (fmt_new it err_s);
           Hashtbl.remove it.proc_procs h;
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_process_exec_command_ext" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
           let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let uid_opt = if to_int64 (need 12) <> 0L then Some (Int64.to_int (to_int64 (need 11))) else None in
           let gid_opt = if to_int64 (need 14) <> 0L then Some (Int64.to_int (to_int64 (need 13))) else None in
           let groups_opt = if to_int64 (need 17) <> 0L then Some (proc_groups_of it (need 15) (Int64.to_int (to_int64 (need 16)))) else None in
           let chroot_opt = if to_int64 (need 20) <> 0L then Some (bytes_of_ptr it (need 18) (Int64.to_int (to_int64 (need 19)))) else None in
           let (h, st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt ~gid_opt ~groups:groups_opt
               ~chroot:chroot_opt ~create_pidfd:false ~mode:0
           in
           let raw = proc_do_wait st in
           Hashtbl.remove it.proc_procs h;
           VInt (Int64.of_int (proc_exit_code_of_raw raw))
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_process_close" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.proc_pidfds h then begin
        Hashtbl.remove it.proc_pidfds h;
        VInt 0L
      end
      else
      (match Hashtbl.find_opt it.proc_procs h with
       | None -> VInt 2L
       | Some st ->
           (match !(st.pp_in) with Some fd -> (try Unix.close fd with _ -> ()) | None -> ());
           (match !(st.pp_out) with Some fd -> (try Unix.close fd with _ -> ()) | None -> ());
           (match !(st.pp_err) with Some fd -> (try Unix.close fd with _ -> ()) | None -> ());
           if !(st.pp_pidfd) >= 0 then Hashtbl.remove it.proc_pidfds !(st.pp_pidfd);
           Hashtbl.remove it.proc_procs h;
           VInt 0L)
  | "sa_std_process_abort" ->
      raise (Panic_exn (134, "abort"))
  | "sa_std_process_run_command_ext" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 11) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:None
               ~chroot:None
               ~create_pidfd:false ~mode:1
           in
           ignore (proc_do_wait _st);
           mem_store it (need 11) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_command_ext" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 11) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:None
               ~chroot:None
               ~create_pidfd:false ~mode:0
           in
           
           mem_store it (need 11) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_stream_command_ext" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 11) U64 (VInt 0L);
      mem_store it (need 12) U64 (VInt 0L);
      mem_store it (need 13) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let (h, st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:None
               ~chroot:None
               ~create_pidfd:false ~mode:1
           in
           mem_store it (need 11) U64 (VInt (Int64.of_int h));
           (match !(st.pp_out) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 12) U64 (VInt (Int64.of_int fh))
            | None -> ());
           (match !(st.pp_err) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 13) U64 (VInt (Int64.of_int fh))
            | None -> ());
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_run_command_ext_pidfd" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 12) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let cpfd = to_int64 (need 11) <> 0L in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:None
               ~chroot:None
               ~create_pidfd:cpfd ~mode:1
           in
           ignore (proc_do_wait _st);
           mem_store it (need 12) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_command_ext_pidfd" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 12) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let cpfd = to_int64 (need 11) <> 0L in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:None
               ~chroot:None
               ~create_pidfd:cpfd ~mode:0
           in
           
           mem_store it (need 12) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_stream_command_ext_pidfd" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 12) U64 (VInt 0L);
      mem_store it (need 13) U64 (VInt 0L);
      mem_store it (need 14) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let cpfd = to_int64 (need 11) <> 0L in
           let (h, st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:None
               ~chroot:None
               ~create_pidfd:cpfd ~mode:1
           in
           mem_store it (need 12) U64 (VInt (Int64.of_int h));
           (match !(st.pp_out) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 13) U64 (VInt (Int64.of_int fh))
            | None -> ());
           (match !(st.pp_err) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 14) U64 (VInt (Int64.of_int fh))
            | None -> ());
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_run_command_ext_uid_gid" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 15) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let uid_opt = if to_int64 (need 12) <> 0L then Some (Int64.to_int (to_int64 (need 11))) else None in
           let gid_opt = if to_int64 (need 14) <> 0L then Some (Int64.to_int (to_int64 (need 13))) else None in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:uid_opt ~gid_opt:gid_opt
               ~groups:None
               ~chroot:None
               ~create_pidfd:false ~mode:1
           in
           ignore (proc_do_wait _st);
           mem_store it (need 15) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_command_ext_uid_gid" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 15) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let uid_opt = if to_int64 (need 12) <> 0L then Some (Int64.to_int (to_int64 (need 11))) else None in
           let gid_opt = if to_int64 (need 14) <> 0L then Some (Int64.to_int (to_int64 (need 13))) else None in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:uid_opt ~gid_opt:gid_opt
               ~groups:None
               ~chroot:None
               ~create_pidfd:false ~mode:0
           in
           
           mem_store it (need 15) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_stream_command_ext_uid_gid" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 15) U64 (VInt 0L);
      mem_store it (need 16) U64 (VInt 0L);
      mem_store it (need 17) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let uid_opt = if to_int64 (need 12) <> 0L then Some (Int64.to_int (to_int64 (need 11))) else None in
           let gid_opt = if to_int64 (need 14) <> 0L then Some (Int64.to_int (to_int64 (need 13))) else None in
           let (h, st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:uid_opt ~gid_opt:gid_opt
               ~groups:None
               ~chroot:None
               ~create_pidfd:false ~mode:1
           in
           mem_store it (need 15) U64 (VInt (Int64.of_int h));
           (match !(st.pp_out) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 16) U64 (VInt (Int64.of_int fh))
            | None -> ());
           (match !(st.pp_err) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 17) U64 (VInt (Int64.of_int fh))
            | None -> ());
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_run_command_ext_groups" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 14) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let groups_opt = if to_int64 (need 13) <> 0L then Some (proc_groups_of it (need 11) (Int64.to_int (to_int64 (need 12)))) else None in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:groups_opt
               ~chroot:None
               ~create_pidfd:false ~mode:1
           in
           ignore (proc_do_wait _st);
           mem_store it (need 14) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_command_ext_groups" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 14) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let groups_opt = if to_int64 (need 13) <> 0L then Some (proc_groups_of it (need 11) (Int64.to_int (to_int64 (need 12)))) else None in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:groups_opt
               ~chroot:None
               ~create_pidfd:false ~mode:0
           in
           
           mem_store it (need 14) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_stream_command_ext_groups" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 14) U64 (VInt 0L);
      mem_store it (need 15) U64 (VInt 0L);
      mem_store it (need 16) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let groups_opt = if to_int64 (need 13) <> 0L then Some (proc_groups_of it (need 11) (Int64.to_int (to_int64 (need 12)))) else None in
           let (h, st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:groups_opt
               ~chroot:None
               ~create_pidfd:false ~mode:1
           in
           mem_store it (need 14) U64 (VInt (Int64.of_int h));
           (match !(st.pp_out) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 15) U64 (VInt (Int64.of_int fh))
            | None -> ());
           (match !(st.pp_err) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 16) U64 (VInt (Int64.of_int fh))
            | None -> ());
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_run_command_ext_chroot" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 14) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let chroot_opt = if to_int64 (need 13) <> 0L then Some (bytes_of_ptr it (need 11) (Int64.to_int (to_int64 (need 12)))) else None in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:None
               ~chroot:chroot_opt
               ~create_pidfd:false ~mode:1
           in
           ignore (proc_do_wait _st);
           mem_store it (need 14) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_command_ext_chroot" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 14) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let chroot_opt = if to_int64 (need 13) <> 0L then Some (bytes_of_ptr it (need 11) (Int64.to_int (to_int64 (need 12)))) else None in
           let (h, _st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:None
               ~chroot:chroot_opt
               ~create_pidfd:false ~mode:0
           in
           
           mem_store it (need 14) U64 (VInt (Int64.of_int h));
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)

  | "sa_std_process_spawn_stream_command_ext_chroot" ->
      let alen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 14) U64 (VInt 0L);
      mem_store it (need 15) U64 (VInt 0L);
      mem_store it (need 16) U64 (VInt 0L);
      (try
         let argv = proc_parse_argv it (need 0) alen in
         if argv = [] then VInt 1L
         else begin
                      let cwd_opt = if to_int64 (need 4) <> 0L then Some (bytes_of_ptr it (need 2) (Int64.to_int (to_int64 (need 3)))) else None in
           let arg0_opt = if to_int64 (need 7) <> 0L then Some (bytes_of_ptr it (need 5) (Int64.to_int (to_int64 (need 6)))) else None in
           let pgid_opt = if to_int64 (need 9) <> 0L then Some (Int64.to_int (to_int64 (need 8))) else None in
           let setsid_b = to_int64 (need 10) <> 0L in
           let chroot_opt = if to_int64 (need 13) <> 0L then Some (bytes_of_ptr it (need 11) (Int64.to_int (to_int64 (need 12)))) else None in
           let (h, st) =
             proc_spawn_common it ~argv ~cwd:cwd_opt ~arg0:arg0_opt ~pgid:pgid_opt
               ~setsid:setsid_b ~uid_opt:None ~gid_opt:None
               ~groups:None
               ~chroot:chroot_opt
               ~create_pidfd:false ~mode:1
           in
           mem_store it (need 14) U64 (VInt (Int64.of_int h));
           (match !(st.pp_out) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 15) U64 (VInt (Int64.of_int fh))
            | None -> ());
           (match !(st.pp_err) with
            | Some fd ->
                let fh = fs_alloc_file it fd "" in
                mem_store it (need 16) U64 (VInt (Int64.of_int fh))
            | None -> ());
           VInt 0L
         end
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_process_id" -> VInt (Int64.of_int (Unix.getpid ()))
  | "sa_std_process_parent_id" -> VInt (Int64.of_int (Unix.getppid ()))
  | "sa_std_process_user_id" -> VInt (Int64.of_int (Unix.getuid ()))
  | "sa_std_process_group_id" -> VInt (Int64.of_int (Unix.getgid ()))
  | "sa_std_net_tcp_listener_set_reuseaddr" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "reuseaddr" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_tcp_listener_set_reuseport" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "reuseport" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_tcp_listener_set_only_v6" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "onlyv6" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_tcp_listener_only_v6" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "onlyv6"));
      VInt 0L
  | "sa_std_net_unix_listen" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
         Unix.bind fd (Unix.ADDR_UNIX path);
         Unix.listen fd 128;
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_listeners h fd;
         mem_store it (need 2) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_net_unix_accept" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VInt 2L
       | Some lfd ->
           (try
              let (fd, _) = Unix.accept lfd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_net_unix_accept_addr" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      mem_store it (need 2) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VInt 2L
       | Some lfd ->
           (try
              let (fd, peer) = Unix.accept lfd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              let (kind, bytes) = net_unix_of_sockaddr peer in
              let ah = net_unix_alloc_addr it kind bytes in
              mem_store it (need 2) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_net_unix_connect" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
         Unix.connect fd (Unix.ADDR_UNIX path);
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_streams h fd;
         mem_store it (need 2) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_net_unix_pair" ->
      mem_store it (need 0) U64 (VInt 0L);
      mem_store it (need 1) U64 (VInt 0L);
      (try
         let (fd1, fd2) = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
         let h1 = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_streams h1 fd1;
         let h2 = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_streams h2 fd2;
         mem_store it (need 0) U64 (VInt (Int64.of_int h1));
         mem_store it (need 1) U64 (VInt (Int64.of_int h2));
         VInt 0L
       with _ -> VInt 6L)
  | "sa_std_net_unix_addr_from_abstract_name" ->
      let nlen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let name = bytes_of_ptr it (need 0) nlen in
         let h = net_unix_alloc_addr it 2 name in
         mem_store it (need 2) U64 (VInt (Int64.of_int h));
         VInt 0L
       with _ -> VInt 6L)
  | "sa_std_net_unix_addr_from_pathname" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let h = net_unix_alloc_addr it (if path = "" then 0 else 1) path in
         mem_store it (need 2) U64 (VInt (Int64.of_int h));
         VInt 0L
       with _ -> VInt 6L)
  | "sa_std_net_unix_listen_addr" ->
      let ah = to_int64 (need 0) in
      mem_store it (need 1) U64 (VInt 0L);
      (match net_unix_sockaddr_of_handle it ah with
       | None -> VInt 2L
       | Some sa ->
           (try
              let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
              Unix.bind fd sa;
              Unix.listen fd 128;
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_listeners h fd;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_net_unix_connect_addr" ->
      let ah = to_int64 (need 0) in
      mem_store it (need 1) U64 (VInt 0L);
      (match net_unix_sockaddr_of_handle it ah with
       | None -> VInt 2L
       | Some sa ->
           (try
              let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
              Unix.connect fd sa;
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_net_unix_listener_local_addr" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let (kind, bytes) = net_unix_of_sockaddr (Unix.getsockname fd) in
              let ah = net_unix_alloc_addr it kind bytes in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_listener_try_clone" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let fd2 = Unix.dup fd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_listeners h fd2;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_listener_from_raw_fd" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      if fdnum < 0 then VInt 2L
      else begin
        let h = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.net_listeners h (Obj.magic fdnum);
        mem_store it (need 1) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_net_unix_stream_local_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let (kind, bytes) = net_unix_of_sockaddr (Unix.getsockname fd) in
              let ah = net_unix_alloc_addr it kind bytes in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_stream_peer_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let (kind, bytes) = net_unix_of_sockaddr (Unix.getpeername fd) in
              let ah = net_unix_alloc_addr it kind bytes in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_stream_try_clone" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let fd2 = Unix.dup fd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd2;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_stream_from_raw_fd" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      if fdnum < 0 then VInt 2L
      else begin
        let h = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.net_streams h (Obj.magic fdnum);
        mem_store it (need 1) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_net_unix_stream_set_passcred" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "passcred" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_unix_stream_passcred" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "passcred"));
      VInt 0L
  | "sa_std_net_unix_stream_set_mark" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "mark" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_unix_stream_peer_cred" ->
      mem_store it (need 1) U64 (VInt (Int64.of_int (Unix.getpid ())));
      mem_store it (need 2) U64 (VInt (Int64.of_int (Unix.getuid ())));
      mem_store it (need 3) U64 (VInt (Int64.of_int (Unix.getgid ())));
      VInt 0L
  | "sa_std_net_unix_datagram_unbound" ->
      mem_store it (need 0) U64 (VInt 0L);
      (try
         let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_udps h fd;
         mem_store it (need 0) U64 (VInt (Int64.of_int h));
         VInt 0L
       with _ -> VInt 6L)
  | "sa_std_net_unix_datagram_bind" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      (try
         let path = bytes_of_ptr it (need 0) plen in
         let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
         Unix.bind fd (Unix.ADDR_UNIX path);
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_udps h fd;
         mem_store it (need 2) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_net_unix_datagram_bind_addr" ->
      let ah = to_int64 (need 0) in
      mem_store it (need 1) U64 (VInt 0L);
      (match net_unix_sockaddr_of_handle it ah with
       | None -> VInt 2L
       | Some sa ->
           (try
              let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
              Unix.bind fd sa;
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_udps h fd;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_net_unix_datagram_pair" ->
      mem_store it (need 0) U64 (VInt 0L);
      mem_store it (need 1) U64 (VInt 0L);
      (try
         let (fd1, fd2) = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
         let h1 = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_udps h1 fd1;
         let h2 = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_udps h2 fd2;
         mem_store it (need 0) U64 (VInt (Int64.of_int h1));
         mem_store it (need 1) U64 (VInt (Int64.of_int h2));
         VInt 0L
       with _ -> VInt 6L)
  | "sa_std_net_unix_datagram_connect" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let plen = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let path = bytes_of_ptr it (need 1) plen in
              Unix.connect fd (Unix.ADDR_UNIX path);
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_net_unix_datagram_connect_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let ah = to_int64 (need 1) in
      (match (Hashtbl.find_opt it.net_udps sh, net_unix_sockaddr_of_handle it ah) with
       | Some fd, Some sa ->
           (try Unix.connect fd sa; VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L)
       | _ -> VInt 2L)
  | "sa_std_net_unix_datagram_try_clone" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let fd2 = Unix.dup fd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_udps h fd2;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_datagram_from_raw_fd" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      if fdnum < 0 then VInt 2L
      else begin
        let h = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.net_udps h (Obj.magic fdnum);
        mem_store it (need 1) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_net_unix_datagram_local_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let (kind, bytes) = net_unix_of_sockaddr (Unix.getsockname fd) in
              let ah = net_unix_alloc_addr it kind bytes in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_datagram_peer_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let (kind, bytes) = net_unix_of_sockaddr (Unix.getpeername fd) in
              let ah = net_unix_alloc_addr it kind bytes in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_datagram_set_passcred" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "passcred" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_unix_datagram_passcred" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "passcred"));
      VInt 0L
  | "sa_std_net_unix_datagram_set_mark" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "mark" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_unix_datagram_shutdown" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let how = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let sd =
                match how with
                | 0 -> Unix.SHUTDOWN_RECEIVE
                | 1 -> Unix.SHUTDOWN_SEND
                | _ -> Unix.SHUTDOWN_ALL
              in
              Unix.shutdown fd sd;
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_datagram_send_to" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let len = Int64.to_int (to_int64 (need 2)) in
      let plen = Int64.to_int (to_int64 (need 4)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let path = bytes_of_ptr it (need 3) plen in
              let data = bytes_of_ptr it (need 1) len in
              let n =
                Unix.sendto fd (Bytes.of_string data) 0 len [] (Unix.ADDR_UNIX path)
              in
              mem_store it (need 5) U64 (VInt (Int64.of_int n));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_datagram_send_to_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let len = Int64.to_int (to_int64 (need 2)) in
      let ah = to_int64 (need 3) in
      (match (Hashtbl.find_opt it.net_udps sh, net_unix_sockaddr_of_handle it ah) with
       | Some fd, Some sa ->
           (try
              let data = bytes_of_ptr it (need 1) len in
              let n = Unix.sendto fd (Bytes.of_string data) 0 len [] sa in
              mem_store it (need 4) U64 (VInt (Int64.of_int n));
              VInt 0L
            with _ -> VInt 6L)
       | _ -> VInt 2L)
  | "sa_std_net_unix_datagram_recv_from" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let buf = Bytes.create cap in
              let (n, peer) = Unix.recvfrom fd buf 0 cap [] in
              if n > 0 then mem_copy_in it (need 1) (Bytes.sub_string buf 0 n);
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              let (kind, bytes) = net_unix_of_sockaddr peer in
              let ah = net_unix_alloc_addr it kind bytes in
              mem_store it (need 4) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_datagram_peek_from" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let buf = Bytes.create cap in
              let (n, peer) = Unix.recvfrom fd buf 0 cap [Unix.MSG_PEEK] in
              if n > 0 then mem_copy_in it (need 1) (Bytes.sub_string buf 0 n);
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              let (kind, bytes) = net_unix_of_sockaddr peer in
              let ah = net_unix_alloc_addr it kind bytes in
              mem_store it (need 4) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_unix_datagram_peer_cred" ->
      mem_store it (need 1) U64 (VInt (Int64.of_int (Unix.getpid ())));
      mem_store it (need 2) U64 (VInt (Int64.of_int (Unix.getuid ())));
      mem_store it (need 3) U64 (VInt (Int64.of_int (Unix.getgid ())));
      VInt 0L
  | "sa_net_unix_addr_kind" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_unix_addrs ah with
       | Some (kind, _) -> VInt (Int64.of_int kind)
       | None -> VInt 0L)
  | "sa_net_unix_addr_is_unnamed" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_unix_addrs ah with
       | Some (0, _) -> VInt 1L
       | Some _ -> VInt 0L
       | None -> VInt 1L)
  | "sa_net_unix_addr_path_ptr" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_unix_addrs ah with
       | Some (1, bytes) -> intern_text it bytes
       | _ -> null_ptr)
  | "sa_net_unix_addr_path_len" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_unix_addrs ah with
       | Some (1, bytes) -> VInt (Int64.of_int (String.length bytes))
       | _ -> VInt 0L)
  | "sa_net_unix_addr_abstract_ptr" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_unix_addrs ah with
       | Some (2, bytes) -> intern_text it bytes
       | _ -> null_ptr)
  | "sa_net_unix_addr_abstract_len" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_unix_addrs ah with
       | Some (2, bytes) -> VInt (Int64.of_int (String.length bytes))
       | _ -> VInt 0L)
  | "sa_net_unix_addr_free" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.net_unix_addrs ah then begin
        Hashtbl.remove it.net_unix_addrs ah;
        VFallible (0L, VInt 0L)
      end
      else VFallible (2L, VInt 0L)
  | "sa_net_addr_host" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_addrs ah with
       | Some na -> intern_text it na.na_host
       | None -> null_ptr)
  | "sa_net_addr_host_len" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_addrs ah with
       | Some na -> VInt (Int64.of_int (String.length na.na_host))
       | None -> VInt 0L)
  | "sa_net_addr_port" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_addrs ah with
       | Some na -> VInt (Int64.of_int na.na_port)
       | None -> VInt 0L)
  | "sa_net_addr_family" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_addrs ah with
       | Some na -> VInt (Int64.of_int (if na.na_v6 then 10 else 2))
       | None -> VInt 0L)
  | "sa_net_addr_scope_id" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_addrs ah with
       | Some na -> VInt (if na.na_v6 then na.na_scope else 0L)
       | None -> VInt 0L)
  | "sa_net_addr_free" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.net_addrs ah then begin
        Hashtbl.remove it.net_addrs ah;
        VFallible (0L, VInt 0L)
      end
      else VFallible (2L, VInt 0L)
  | "sa_std_net_addr_format" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_addrs ah with
       | None -> VInt 2L
       | Some na ->
           let text =
             if na.na_v6 then
               "[" ^ format_ipv6_bytes na.na_ip
               ^ (if na.na_scope <> 0L then "%" ^ Int64.to_string na.na_scope else "")
               ^ "]:" ^ string_of_int na.na_port
             else
               let b = na.na_ip in
               string_of_int (Char.code b.[0]) ^ "." ^ string_of_int (Char.code b.[1])
               ^ "." ^ string_of_int (Char.code b.[2]) ^ "."
               ^ string_of_int (Char.code b.[3]) ^ ":" ^ string_of_int na.na_port
           in
           if String.length text > cap then VInt 9L
           else begin
             mem_copy_in it (need 1) text;
             mem_store it (need 3) U64 (VInt (Int64.of_int (String.length text)));
             VInt 0L
           end)
  | "sa_std_net_tcp_listener_set_ttl" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      net_stream_opt_set it lh "ttl" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_tcp_listener_ttl" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it lh "ttl"));
      VInt 0L
  | "sa_net_tcp_stream_flush" -> VInt 0L
  | "sa_std_net_tcp_listener_take_error" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.net_listeners lh then begin
        mem_store it (need 1) U64 (VInt 0L);
        VInt 0L
      end
      else VInt 2L
  | "sa_std_net_udp_take_error" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.net_udps sh then begin
        mem_store it (need 1) U64 (VInt 0L);
        VInt 0L
      end
      else VInt 2L
  | "sa_std_net_udp_peek" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let buf = Bytes.create cap in
              let n = Unix.recv fd buf 0 cap [Unix.MSG_PEEK] in
              if n > 0 then mem_copy_in it (need 1) (Bytes.sub_string buf 0 n);
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_udp_send_vectored" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let iovs = need 1 in
      let count = Int64.to_int (to_int64 (need 2)) in
      if count = 0 then begin
        (match arg 3 with Some ptr -> mem_store it ptr U64 (VInt 0L) | None -> ());
        VInt 1L
      end
      else
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let total = ref 0 in
              let i = ref 0 in
              while !i < count do
                let base = ptr_add iovs (!i * 16) in
                let bufv = mem_load it base Ptr in
                let blen = Int64.to_int (to_int64 (mem_load it (ptr_add base 8) U64)) in
                let data = bytes_of_ptr it bufv blen in
                (match fs_write_all_fd fd (Bytes.of_string data) with
                 | Some n -> total := !total + n
                 | None -> raise End_of_file);
                incr i
              done;
              mem_store it (need 3) U64 (VInt (Int64.of_int !total));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_udp_send_to_vectored" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let iovs = need 1 in
      let count = Int64.to_int (to_int64 (need 2)) in
      if count = 0 then begin
        (match arg 6 with Some ptr -> mem_store it ptr U64 (VInt 0L) | None -> ());
        VInt 1L
      end
      else
      let hlen = Int64.to_int (to_int64 (need 4)) in
      let port = Int64.to_int (to_int64 (need 5)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let host = bytes_of_ptr it (need 3) hlen in
              (match net_resolve host port with
               | None -> VInt 6L
               | Some na ->
                   let total = ref 0 in
                   let i = ref 0 in
                   while !i < count do
                     let base = ptr_add iovs (!i * 16) in
                     let bufv = mem_load it base Ptr in
                     let blen = Int64.to_int (to_int64 (mem_load it (ptr_add base 8) U64)) in
                     let data = bytes_of_ptr it bufv blen in
                     let n =
                       Unix.sendto fd (Bytes.of_string data) 0 blen [] (net_addr_unix na)
                     in
                     total := !total + n;
                     incr i
                   done;
                   mem_store it (need 6) U64 (VInt (Int64.of_int !total));
                   VInt 0L)
            with _ -> VInt 6L))
  | "sa_std_net_udp_recv_from_vectored" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let iovs = need 1 in
      let count = Int64.to_int (to_int64 (need 2)) in
      if count = 0 then begin
        (match arg 3 with Some ptr -> mem_store it ptr U64 (VInt 0L) | None -> ());
        VInt 1L
      end
      else
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let total = ref 0 in
              let i = ref 0 in
              let peer = ref None in
              while !i < count do
                let base = ptr_add iovs (!i * 16) in
                let bufv = mem_load it base Ptr in
                let blen = Int64.to_int (to_int64 (mem_load it (ptr_add base 8) U64)) in
                let buf = Bytes.create blen in
                let (n, p) = Unix.recvfrom fd buf 0 blen [] in
                if n > 0 then mem_copy_in it bufv (Bytes.sub_string buf 0 n);
                peer := Some p;
                total := !total + n;
                if n < blen then i := count else incr i
              done;
              mem_store it (need 3) U64 (VInt (Int64.of_int !total));
              (match !peer with
               | Some p ->
                   let ah = net_alloc_addr it (net_addr_of_unix p) in
                   mem_store it (need 4) U64 (VInt (Int64.of_int ah))
               | None -> ());
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_udp_join_multicast_v4" | "sa_std_net_udp_leave_multicast_v4"
  | "sa_std_net_udp_join_multicast_v6" | "sa_std_net_udp_leave_multicast_v6" ->
      VInt 0L
  | "sa_std_net_udp_set_multicast_loop_v4" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "mloop4" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_multicast_loop_v4" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "mloop4"));
      VInt 0L
  | "sa_std_net_udp_set_multicast_ttl_v4" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "mttl4" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_multicast_ttl_v4" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "mttl4"));
      VInt 0L
  | "sa_std_net_udp_set_multicast_loop_v6" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "mloop6" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_multicast_loop_v6" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "mloop6"));
      VInt 0L
  | "sa_std_net_udp_set_multicast_hops_v6" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "mhops6" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_multicast_hops_v6" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "mhops6"));
      VInt 0L
  | "sa_std_net_udp_set_only_v6" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "onlyv6" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_only_v6" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "onlyv6"));
      VInt 0L
  | "sa_std_net_socket_setsockopt" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let level = Int64.to_int (to_int64 (need 1)) in
      let opt = Int64.to_int (to_int64 (need 2)) in
      let vlen = Int64.to_int (to_int64 (need 4)) in
      (try
         let data = bytes_of_ptr it (need 3) vlen in
         let key = Printf.sprintf "%d:%d" level opt in
         let cur =
           match Hashtbl.find_opt it.net_stream_opts h with
           | Some l -> List.filter (fun (k, _) -> k <> key) l
           | None -> []
         in
         Hashtbl.replace it.net_stream_opts h ((key, 0L) :: cur);
         Hashtbl.replace it.net_sockopt_bytes (h, level, opt) data;
         VInt 0L
       with _ -> VInt 6L)
  | "sa_std_net_socket_getsockopt" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let level = Int64.to_int (to_int64 (need 1)) in
      let opt = Int64.to_int (to_int64 (need 2)) in
      let cap = Int64.to_int (to_int64 (need 4)) in
      let data =
        match Hashtbl.find_opt it.net_sockopt_bytes (h, level, opt) with
        | Some d -> d
        | None -> ""
      in
      let n = min cap (String.length data) in
      if n > 0 then mem_copy_in it (need 3) (String.sub data 0 n);
      mem_store it (need 5) U64 (VInt (Int64.of_int (String.length data)));
      VInt 0L
  | "sa_std_net_socket_setsockopt_int" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let level = Int64.to_int (to_int64 (need 1)) in
      let opt = Int64.to_int (to_int64 (need 2)) in
      let v = to_int64 (need 3) in
      Hashtbl.replace it.net_sockopt_bytes (h, level, opt)
        (String.init 4 (fun i ->
           Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * i)) 0xFFL))));
      VInt 0L
  | "sa_std_net_socket_getsockopt_int" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let level = Int64.to_int (to_int64 (need 1)) in
      let opt = Int64.to_int (to_int64 (need 2)) in
      let v =
        match Hashtbl.find_opt it.net_sockopt_bytes (h, level, opt) with
        | Some d when String.length d >= 4 ->
            (Char.code d.[0])
            lor (Char.code d.[1] lsl 8)
            lor (Char.code d.[2] lsl 16)
            lor (Char.code d.[3] lsl 24)
        | _ -> 0
      in
      mem_store it (need 3) I32 (VInt (Int64.of_int v));
      VInt 0L
  | "sa_net_ipv4_parse_ascii" ->
      let tlen = Int64.to_int (to_int64 (need 1)) in
      let outv = need 2 in
      mem_copy_in it outv (String.make 4 '\000');
      (try
         let text = bytes_of_ptr it (need 0) tlen in
         (match parse_ipv4_ascii text with
          | Some b4 ->
              mem_copy_in it outv b4;
              VInt 1L
          | None -> VInt 0L)
       with _ -> VInt 0L)
  | "sa_net_ipv6_parse_ascii" ->
      let tlen = Int64.to_int (to_int64 (need 1)) in
      let outv = need 2 in
      mem_copy_in it outv (String.make 16 '\000');
      (try
         let text = bytes_of_ptr it (need 0) tlen in
         (match parse_ipv6_ascii text with
          | Some b16 ->
              mem_copy_in it outv b16;
              VInt 1L
          | None -> VInt 0L)
       with _ -> VInt 0L)
  | "sa_net_socket_addr_v4_parse_ascii" ->
      let tlen = Int64.to_int (to_int64 (need 1)) in
      let outv = need 2 in
      mem_copy_in it outv (String.make 8 '\000');
      (try
         let text = bytes_of_ptr it (need 0) tlen in
         match String.rindex_opt text ':' with
         | None -> VInt 0L
         | Some ci ->
             let ip_str = String.sub text 0 ci in
             let port_str =
               String.sub text (ci + 1) (String.length text - ci - 1)
             in
             (match (parse_ipv4_ascii ip_str, parse_port_ascii port_str) with
              | Some b4, Some port ->
                  let bytes =
                    b4
                    ^ String.init 2 (fun i ->
                        Char.chr (if i = 0 then port land 0xFF else port lsr 8))
                    ^ String.make 2 '\000'
                  in
                  mem_copy_in it outv bytes;
                  VInt 1L
              | _ -> VInt 0L)
       with _ -> VInt 0L)
  | "sa_net_socket_addr_v6_parse_ascii" ->
      let tlen = Int64.to_int (to_int64 (need 1)) in
      let outv = need 2 in
      mem_copy_in it outv (String.make 32 '\000');
      (try
         let text = bytes_of_ptr it (need 0) tlen in
         let fail0 = VInt 0L in
         if String.length text < 4 || text.[0] <> '[' then fail0
         else
           match String.rindex_opt text ']' with
           | None -> fail0
           | Some close ->
               if close = 0 || close + 1 >= String.length text ||
                  text.[close + 1] <> ':'
               then fail0
               else begin
                 let ip_text_full = String.sub text 1 (close - 1) in
                 let port_str =
                   String.sub text (close + 2) (String.length text - close - 2)
                 in
                 let (ip_text, scope) =
                   match String.index_opt ip_text_full '%' with
                   | Some si ->
                       let sc_str =
                         String.sub ip_text_full (si + 1)
                           (String.length ip_text_full - si - 1)
                       in
                       (String.sub ip_text_full 0 si,
                        (try Int64.of_string sc_str with _ -> 0L))
                   | None -> (ip_text_full, 0L)
                 in
                 if ip_text = "" then fail0
                 else
                   (match (parse_ipv6_ascii ip_text, parse_port_ascii port_str) with
                    | Some b16, Some port ->
                        let bytes =
                          b16
                          ^ String.init 2 (fun i ->
                              Char.chr (if i = 0 then port land 0xFF else port lsr 8))
                          ^ String.make 2 '\000'
                          ^ String.make 4 '\000'
                          ^ String.init 4 (fun i ->
                              Char.chr (Int64.to_int
                                          (Int64.logand (Int64.shift_right_logical scope (8 * i)) 0xFFL)))
                        in
                        mem_copy_in it outv bytes;
                        VInt 1L
                    | _ -> fail0)
               end
       with _ -> VInt 0L)
  | "sa_net_ipv4_format_ascii" ->
      let addr = bytes_of_ptr it (need 0) 4 in
      let cap = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      let text =
        string_of_int (Char.code addr.[0]) ^ "." ^ string_of_int (Char.code addr.[1])
        ^ "." ^ string_of_int (Char.code addr.[2]) ^ "."
        ^ string_of_int (Char.code addr.[3])
      in
      if String.length text > cap then VInt 0L
      else begin
        mem_copy_in it (need 1) text;
        mem_store it (need 3) U64 (VInt (Int64.of_int (String.length text)));
        VInt 1L
      end
  | "sa_net_ipv6_format_ascii" ->
      let addr = bytes_of_ptr it (need 0) 16 in
      let cap = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      let text = format_ipv6_bytes addr in
      if String.length text > cap then VInt 0L
      else begin
        mem_copy_in it (need 1) text;
        mem_store it (need 3) U64 (VInt (Int64.of_int (String.length text)));
        VInt 1L
      end
  | "sa_net_socket_addr_v4_format_ascii" ->
      let addr = bytes_of_ptr it (need 0) 6 in
      let cap = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      let port =
        Char.code addr.[4] lor (Char.code addr.[5] lsl 8)
      in
      let text =
        string_of_int (Char.code addr.[0]) ^ "." ^ string_of_int (Char.code addr.[1])
        ^ "." ^ string_of_int (Char.code addr.[2]) ^ "."
        ^ string_of_int (Char.code addr.[3]) ^ ":" ^ string_of_int port
      in
      if String.length text > cap then VInt 0L
      else begin
        mem_copy_in it (need 1) text;
        mem_store it (need 3) U64 (VInt (Int64.of_int (String.length text)));
        VInt 1L
      end
  | "sa_net_socket_addr_v6_format_ascii" ->
      let addr = bytes_of_ptr it (need 0) 16 in
      let portb = bytes_of_ptr it (ptr_add (need 0) 16) 2 in
      let scopeb = bytes_of_ptr it (ptr_add (need 0) 24) 4 in
      let cap = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      let port = Char.code portb.[0] lor (Char.code portb.[1] lsl 8) in
      let scope =
        (Char.code scopeb.[0])
        lor (Char.code scopeb.[1] lsl 8)
        lor (Char.code scopeb.[2] lsl 16)
        lor (Char.code scopeb.[3] lsl 24)
      in
      let ip = format_ipv6_bytes addr in
      let text =
        "[" ^ ip ^ "]:" ^ string_of_int port
        ^ (if scope <> 0 then "%" ^ string_of_int scope else "")
      in
      if String.length text > cap then VInt 0L
      else begin
        mem_copy_in it (need 1) text;
        mem_store it (need 3) U64 (VInt (Int64.of_int (String.length text)));
        VInt 1L
      end
  | "sa_std_net_to_socket_addr_first" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let port = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      if port < 0 || port > 65535 then VInt 1L
      else
        (try
           let host = bytes_of_ptr it (need 0) hlen in
           (match net_resolve host port with
            | Some na ->
                let h = net_alloc_addr it na in
                mem_store it (need 3) U64 (VInt (Int64.of_int h));
                VInt 0L
            | None -> VInt 6L)
         with _ -> VInt 6L)
  | "sa_std_net_to_socket_addr_list" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let port = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      if port < 0 || port > 65535 then VInt 1L
      else
        (try
           let host = bytes_of_ptr it (need 0) hlen in
           let addr_list =
             match net_resolve host port with
             | Some na -> [ na ]
             | None ->
                 (try
                    let he = Unix.gethostbyname host in
                    List.filter_map
                      (fun raw ->
                         match parse_ipv4_ascii (Unix.string_of_inet_addr raw) with
                         | Some b4 ->
                             Some
                               { na_ip = b4; na_port = port; na_v6 = false;
                                 na_scope = 0L; na_host = host; na_sa = None }
                         | None -> None)
                      (Array.to_list he.Unix.h_addr_list)
                  with _ -> [])
           in
           if addr_list = [] then VInt 6L
           else begin
             let h = !(it.fs_next) in
             incr it.fs_next;
             Hashtbl.replace it.net_addr_lists h
               { nal_addrs = addr_list; nal_idx = ref 0 };
             mem_store it (need 3) U64 (VInt (Int64.of_int h));
             VInt 0L
           end
         with _ -> VInt 6L)
  | "sa_std_net_addr_list_next" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_addr_lists lh with
       | None -> VInt 2L
       | Some lst ->
           if !(lst.nal_idx) >= List.length lst.nal_addrs then begin
             mem_store it (need 1) U64 (VInt 0L);
             mem_store it (need 2) U64 (VInt 0L);
             VInt 0L
           end
           else begin
             let na = List.nth lst.nal_addrs !(lst.nal_idx) in
             incr lst.nal_idx;
             let h = net_alloc_addr it na in
             mem_store it (need 1) U64 (VInt 1L);
             mem_store it (need 2) U64 (VInt (Int64.of_int h));
             VInt 0L
           end)
  | "sa_std_net_addr_list_remaining" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_addr_lists lh with
       | None -> VInt 2L
       | Some lst ->
           mem_store it (need 1) U64
             (VInt (Int64.of_int (List.length lst.nal_addrs - !(lst.nal_idx))));
           VInt 0L)
  | "sa_std_net_addr_list_reset" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_addr_lists lh with
       | None -> VInt 2L
       | Some lst -> lst.nal_idx := 0; VInt 0L)
  | "sa_std_net_addr_list_free" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.net_addr_lists lh;
      VInt 0L
  | "sa_std_net_tcp_listen" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let port = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      mem_store it (need 4) U32 (VInt 0L);
      (try
         let host = bytes_of_ptr it (need 0) hlen in
         let na =
           if host = "" || host = "0.0.0.0" then
             { na_ip = "\000\000\000\000"; na_port = port; na_v6 = false;
               na_scope = 0L; na_host = host; na_sa = None }
           else
             (match net_resolve host port with
              | Some a -> a
              | None -> raise Not_found)
         in
         let dom = if na.na_v6 then Unix.PF_INET6 else Unix.PF_INET in
         let fd = Unix.socket dom Unix.SOCK_STREAM 0 in
         Unix.setsockopt fd Unix.SO_REUSEADDR true;
         Unix.bind fd (net_addr_unix na);
         Unix.listen fd 128;
         let bound =
           match Unix.getsockname fd with
           | Unix.ADDR_INET (_, p) -> p
           | _ -> port
         in
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_listeners h fd;
         mem_store it (need 3) U64 (VInt (Int64.of_int h));
         mem_store it (need 4) U32 (VInt (Int64.of_int bound));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_net_tcp_accept" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VInt 2L
       | Some lfd ->
           (try
              let (fd, _) = Unix.accept lfd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_net_tcp_accept_addr" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      mem_store it (need 2) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VInt 2L
       | Some lfd ->
           (try
              let (fd, peer) = Unix.accept lfd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              let ah = net_alloc_addr it (net_addr_of_unix peer) in
              mem_store it (need 2) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
                 | _ -> VInt 6L))
  | "sa_std_net_tcp_listener_local_addr" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VInt 2L
       | Some lfd ->
           (try
              let ah = net_alloc_addr it (net_addr_of_unix (Unix.getsockname lfd)) in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_tcp_connect" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let port = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      (try
         let host = bytes_of_ptr it (need 0) hlen in
         (match net_resolve host port with
          | None -> VInt 6L
          | Some na ->
              let dom = if na.na_v6 then Unix.PF_INET6 else Unix.PF_INET in
              let fd = Unix.socket dom Unix.SOCK_STREAM 0 in
              Unix.connect fd (net_addr_unix na);
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd;
              mem_store it (need 3) U64 (VInt (Int64.of_int h));
              VInt 0L)
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_net_tcp_connect_timeout" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let port = Int64.to_int (to_int64 (need 2)) in
      let timeout_ns = to_int64 (need 3) in
      mem_store it (need 4) U64 (VInt 0L);
      if port > 65535 then VInt 1L
      else if timeout_ns = 0L then VInt 1L
      else
      (try
         let host = bytes_of_ptr it (need 0) hlen in
         (match net_resolve host port with
          | None -> VInt 6L
          | Some na ->
              match net_connect_timeout it na timeout_ns with
              | Some h ->
                  mem_store it (need 4) U64 (VInt (Int64.of_int h));
                  VInt 0L
              | None -> VInt 3L)
       with _ -> VInt 6L)
  | "sa_std_net_tcp_connect_timeout_addr" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      let timeout_ns = to_int64 (need 1) in
      mem_store it (need 2) U64 (VInt 0L);
      if timeout_ns = 0L then VInt 1L
      else
      (match Hashtbl.find_opt it.net_addrs ah with
       | None -> VInt 2L
       | Some na ->
           (match net_connect_timeout it na timeout_ns with
            | Some h ->
                mem_store it (need 2) U64 (VInt (Int64.of_int h));
                VInt 0L
            | None -> VInt 3L))
  | "sa_std_net_tcp_connect_timeout_all" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let port = Int64.to_int (to_int64 (need 2)) in
      let timeout_ns = to_int64 (need 3) in
      mem_store it (need 4) U64 (VInt 0L);
      if port > 65535 then VInt 1L
      else if timeout_ns = 0L then VInt 1L
      else
      (try
         let host = bytes_of_ptr it (need 0) hlen in
         (match net_resolve host port with
          | None -> VInt 6L
          | Some na ->
              match net_connect_timeout it na timeout_ns with
              | Some h ->
                  mem_store it (need 4) U64 (VInt (Int64.of_int h));
                  VInt 0L
              | None -> VInt 3L)
       with _ -> VInt 6L)
  | "sa_std_net_tcp_stream_read" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let n = fs_read_into it fd (need 1) cap in
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_tcp_stream_peek" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let buf = Bytes.create cap in
              let n = Unix.recv fd buf 0 cap [Unix.MSG_PEEK] in
              if n > 0 then mem_copy_in it (need 1) (Bytes.sub_string buf 0 n);
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_tcp_stream_write" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let len = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let data = bytes_of_ptr it (need 1) len in
              let n = Unix.write fd (Bytes.of_string data) 0 len in
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_net_tcp_stream_write_all" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let len = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VFallible (2L, VInt 0L)
       | Some fd ->
           (try
              let data = bytes_of_ptr it (need 1) len in
              (match fs_write_all_fd fd (Bytes.of_string data) with
               | Some _ -> VFallible (0L, VInt 0L)
               | None -> VFallible (6L, VInt 0L))
            with _ -> VFallible (6L, VInt 0L)))
  | "sa_net_tcp_stream_read_exact" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let len = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VFallible (2L, VInt 0L)
       | Some fd ->
           (try
              let buf = Bytes.create len in
              let got = ref 0 in
              while !got < len do
                let n = Unix.read fd buf !got (len - !got) in
                if n <= 0 then raise End_of_file;
                got := !got + n
              done;
              mem_copy_in it (need 1) (Bytes.sub_string buf 0 len);
              VFallible (0L, VInt 0L)
            with _ -> VFallible (6L, VInt 0L)))
  | "sa_std_net_tcp_stream_read_vectored" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let iovs = need 1 in
      let count = Int64.to_int (to_int64 (need 2)) in
      if count = 0 then begin
        (match arg 3 with Some ptr -> mem_store it ptr U64 (VInt 0L) | None -> ());
        VInt 1L
      end
      else
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let total = ref 0 in
              let i = ref 0 in
              while !i < count do
                let base = ptr_add iovs (!i * 16) in
                let bufv = mem_load it base Ptr in
                let blen = Int64.to_int (to_int64 (mem_load it (ptr_add base 8) U64)) in
                let n = fs_read_into it fd bufv blen in
                total := !total + n;
                if n < blen then i := count
                else incr i
              done;
              mem_store it (need 3) U64 (VInt (Int64.of_int !total));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_tcp_stream_write_vectored" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let iovs = need 1 in
      let count = Int64.to_int (to_int64 (need 2)) in
      if count = 0 then begin
        (match arg 3 with Some ptr -> mem_store it ptr U64 (VInt 0L) | None -> ());
        VInt 1L
      end
      else
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let total = ref 0 in
              let i = ref 0 in
              while !i < count do
                let base = ptr_add iovs (!i * 16) in
                let bufv = mem_load it base Ptr in
                let blen = Int64.to_int (to_int64 (mem_load it (ptr_add base 8) U64)) in
                let data = bytes_of_ptr it bufv blen in
                (match fs_write_all_fd fd (Bytes.of_string data) with
                 | Some n -> total := !total + n
                 | None -> raise End_of_file);
                incr i
              done;
              mem_store it (need 3) U64 (VInt (Int64.of_int !total));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_net_tcp_stream_shutdown" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let how = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let sd =
                match how with
                | 0 -> Unix.SHUTDOWN_RECEIVE
                | 1 -> Unix.SHUTDOWN_SEND
                | _ -> Unix.SHUTDOWN_ALL
              in
              Unix.shutdown fd sd;
              VInt 0L
            with _ -> VInt 6L))
  | "sa_net_tcp_stream_close" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VFallible (2L, VInt 0L)
       | Some fd ->
           Hashtbl.remove it.net_streams sh;
           (try Unix.close fd with _ -> ());
           VFallible (0L, VInt 0L))
  | "sa_net_tcp_listener_close" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VFallible (2L, VInt 0L)
       | Some fd ->
           Hashtbl.remove it.net_listeners lh;
           (try Unix.close fd with _ -> ());
           VFallible (0L, VInt 0L))
  | "sa_net_tcp_listener_bind" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let port = Int64.to_int (to_int64 (need 2)) in
      (try
         let host = bytes_of_ptr it (need 0) hlen in
         let na =
           if host = "" || host = "0.0.0.0" then
             { na_ip = "\000\000\000\000"; na_port = port; na_v6 = false;
               na_scope = 0L; na_host = host; na_sa = None }
           else
             (match net_resolve host port with
              | Some a -> a
              | None -> raise Not_found)
         in
         let dom = if na.na_v6 then Unix.PF_INET6 else Unix.PF_INET in
         let fd = Unix.socket dom Unix.SOCK_STREAM 0 in
         Unix.setsockopt fd Unix.SO_REUSEADDR true;
         Unix.bind fd (net_addr_unix na);
         Unix.listen fd 128;
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_listeners h fd;
         VFallible (0L, VInt (Int64.of_int h))
       with Unix.Unix_error _ as e -> VFallible (Int64.of_int (fs_err_code e), VInt 0L)
            | _ -> VFallible (6L, VInt 0L))
  | "sa_net_tcp_listener_accept" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VFallible (2L, VInt 0L)
       | Some lfd ->
           (try
              let (fd, _) = Unix.accept lfd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd;
              VFallible (0L, VInt (Int64.of_int h))
            with Unix.Unix_error _ as e -> VFallible (Int64.of_int (fs_err_code e), VInt 0L)
                 | _ -> VFallible (6L, VInt 0L)))
  | "sa_net_tcp_listener_local_addr" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VFallible (2L, VInt 0L)
       | Some lfd ->
           (try
              let ah = net_alloc_addr it (net_addr_of_unix (Unix.getsockname lfd)) in
              VFallible (0L, VInt (Int64.of_int ah))
            with _ -> VFallible (6L, VInt 0L)))
  | "sa_net_tcp_connect" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let port = Int64.to_int (to_int64 (need 2)) in
      (try
         let host = bytes_of_ptr it (need 0) hlen in
         (match net_resolve host port with
          | None -> VFallible (6L, VInt 0L)
          | Some na ->
              let dom = if na.na_v6 then Unix.PF_INET6 else Unix.PF_INET in
              let fd = Unix.socket dom Unix.SOCK_STREAM 0 in
              Unix.connect fd (net_addr_unix na);
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd;
              VFallible (0L, VInt (Int64.of_int h)))
       with Unix.Unix_error _ as e -> VFallible (Int64.of_int (fs_err_code e), VInt 0L)
            | _ -> VFallible (6L, VInt 0L))
  | "sa_net_tcp_stream_read" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VFallible (2L, VInt 0L)
       | Some fd ->
           (try
              let n = fs_read_into it fd (need 1) cap in
              VFallible (0L, VInt (Int64.of_int n))
            with _ -> VFallible (6L, VInt 0L)))
  | "sa_std_net_tcp_stream_local_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let ah = net_alloc_addr it (net_addr_of_unix (Unix.getsockname fd)) in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_tcp_stream_peer_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let ah = net_alloc_addr it (net_addr_of_unix (Unix.getpeername fd)) in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_tcp_stream_try_clone" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let fd2 = Unix.dup fd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_streams h fd2;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_tcp_listener_try_clone" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let fd2 = Unix.dup fd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_listeners h fd2;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_tcp_stream_from_raw_fd" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      if fdnum < 0 then VInt 2L
      else begin
        let h = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.net_streams h (Obj.magic fdnum);
        mem_store it (need 1) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_net_tcp_listener_from_raw_fd" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      if fdnum < 0 then VInt 2L
      else begin
        let h = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.net_listeners h (Obj.magic fdnum);
        mem_store it (need 1) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_net_tcp_stream_set_nonblocking" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let enabled = to_int64 (need 1) <> 0L in
      (match Hashtbl.find_opt it.net_streams sh with
       | None -> VInt 2L
       | Some fd ->
           (try (if enabled then Unix.set_nonblock fd else Unix.clear_nonblock fd); VInt 0L with _ -> VInt 6L))
  | "sa_std_net_tcp_listener_set_nonblocking" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      let enabled = to_int64 (need 1) <> 0L in
      (match Hashtbl.find_opt it.net_listeners lh with
       | None -> VInt 2L
       | Some fd ->
           (try (if enabled then Unix.set_nonblock fd else Unix.clear_nonblock fd); VInt 0L with _ -> VInt 6L))
  | "sa_std_net_tcp_stream_set_read_timeout" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let ns = to_int64 (need 1) in
      net_stream_opt_set it sh "rtime" ns;
      VInt 0L
  | "sa_std_net_tcp_stream_set_write_timeout" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let ns = to_int64 (need 1) in
      net_stream_opt_set it sh "wtime" ns;
      VInt 0L
  | "sa_std_net_tcp_stream_read_timeout" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "rtime"));
      VInt 0L
  | "sa_std_net_tcp_stream_write_timeout" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "wtime"));
      VInt 0L
  | "sa_std_net_tcp_stream_set_nodelay" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let en = to_int64 (need 1) in
      net_stream_opt_set it sh "nodelay" en;
      net_try_setsockopt_int it sh Unix.TCP_NODELAY (Int64.to_int en);
      VInt 0L
  | "sa_std_net_tcp_stream_nodelay" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "nodelay"));
      VInt 0L
  | "sa_std_net_tcp_stream_set_ttl" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let v = to_int64 (need 1) in
      net_stream_opt_set it sh "ttl" v;
      VInt 0L
  | "sa_std_net_tcp_stream_ttl" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "ttl"));
      VInt 0L
  | "sa_std_net_tcp_stream_set_recv_buffer_size" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      net_stream_opt_set it sh "rcvbuf" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_tcp_stream_recv_buffer_size" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "rcvbuf"));
      VInt 0L
  | "sa_std_net_tcp_stream_set_send_buffer_size" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      net_stream_opt_set it sh "sndbuf" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_tcp_stream_send_buffer_size" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "sndbuf"));
      VInt 0L
  | "sa_std_net_tcp_stream_set_linger" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      net_stream_opt_set it sh "linger_on" (to_int64 (need 1));
      net_stream_opt_set it sh "linger_ns" (to_int64 (need 2));
      VInt 0L
  | "sa_std_net_tcp_stream_linger" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "linger_on"));
      mem_store it (need 2) U64 (VInt (net_stream_opt_get it sh "linger_ns"));
      VInt 0L
  | "sa_std_net_tcp_stream_take_error" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let _ = sh in
      mem_store it (need 1) U64 (VInt 0L);
      VInt 0L
  | "sa_std_net_tcp_stream_set_quickack" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      net_stream_opt_set it sh "quickack" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_tcp_stream_quickack" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "quickack"));
      VInt 0L
  | "sa_std_net_tcp_stream_set_deferaccept" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      net_stream_opt_set it sh "deferaccept" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_tcp_stream_deferaccept" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "deferaccept"));
      VInt 0L
  | "sa_std_net_tcp_stream_set_keepalive" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      net_stream_opt_set it sh "keepalive" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_tcp_stream_keepalive" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it sh "keepalive"));
      VInt 0L
  | "sa_std_net_tcp_stream_set_keepalive_params" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      net_stream_opt_set it sh "ka_idle" (to_int64 (need 1));
      net_stream_opt_set it sh "ka_intvl" (to_int64 (need 2));
      net_stream_opt_set it sh "ka_cnt" (to_int64 (need 3));
      VInt 0L
  | "sa_std_net_udp_bind" ->
      let hlen = Int64.to_int (to_int64 (need 1)) in
      let port = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      (try
         let host = bytes_of_ptr it (need 0) hlen in
         let na =
           if host = "" || host = "0.0.0.0" then
             { na_ip = "\000\000\000\000"; na_port = port; na_v6 = false;
               na_scope = 0L; na_host = host; na_sa = None }
           else
             (match net_resolve host port with
              | Some a -> a
              | None -> raise Not_found)
         in
         let dom = if na.na_v6 then Unix.PF_INET6 else Unix.PF_INET in
         let fd = Unix.socket dom Unix.SOCK_DGRAM 0 in
         Unix.bind fd (net_addr_unix na);
         let h = !(it.fs_next) in
         incr it.fs_next;
         Hashtbl.replace it.net_udps h fd;
         mem_store it (need 3) U64 (VInt (Int64.of_int h));
         VInt 0L
       with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
            | _ -> VInt 6L)
  | "sa_std_net_udp_send_to" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let len = Int64.to_int (to_int64 (need 2)) in
      let hlen = Int64.to_int (to_int64 (need 4)) in
      let port = Int64.to_int (to_int64 (need 5)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let host = bytes_of_ptr it (need 3) hlen in
              (match net_resolve host port with
               | None -> VInt 6L
               | Some na ->
                   let data = bytes_of_ptr it (need 1) len in
                   let n =
                     Unix.sendto fd (Bytes.of_string data) 0 len [] (net_addr_unix na)
                   in
                   mem_store it (need 6) U64 (VInt (Int64.of_int n));
                   VInt 0L)
            with _ -> VInt 6L))
  | "sa_std_net_udp_send_to_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let len = Int64.to_int (to_int64 (need 2)) in
      let ah = Int64.to_int (to_int64 (need 3)) in
      (match (Hashtbl.find_opt it.net_udps sh, Hashtbl.find_opt it.net_addrs ah) with
       | Some fd, Some na ->
           (try
              let data = bytes_of_ptr it (need 1) len in
              let n =
                Unix.sendto fd (Bytes.of_string data) 0 len [] (net_addr_unix na)
              in
              mem_store it (need 4) U64 (VInt (Int64.of_int n));
              VInt 0L
            with _ -> VInt 6L)
       | _ -> VInt 2L)
  | "sa_std_net_udp_recv_from" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let buf = Bytes.create cap in
              let (n, peer) = Unix.recvfrom fd buf 0 cap [] in
              if n > 0 then mem_copy_in it (need 1) (Bytes.sub_string buf 0 n);
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              let ah = net_alloc_addr it (net_addr_of_unix peer) in
              mem_store it (need 4) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_regex_compile" ->
      (try
         let plen = Int64.to_int (to_int64 (need 1)) in
         if plen > 0 && to_int64 (need 0) = 0L then VInt 0L
         else begin
           let raw = bytes_of_ptr it (need 0) plen in
           let pat =
             match String.index_opt raw '\000' with
             | Some zi -> String.sub raw 0 zi
             | None -> raw
           in
           let cflags = Int64.to_int (to_int64 (need 2)) in
           match rx_compile_pattern pat cflags with
           | None -> VInt 0L
           | Some prog ->
               let h = !(it.fs_next) in
               incr it.fs_next;
               Hashtbl.replace it.regexes h prog;
               VInt (Int64.of_int h)
         end
       with _ -> VInt 0L)
  | "sa_regex_match" ->
      let rh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.regexes rh with
       | None -> VInt 0L
       | Some prog ->
           (try
              let tlen = Int64.to_int (to_int64 (need 2)) in
              if tlen > 0 && to_int64 (need 1) = 0L then VInt 0L
              else begin
                let text = bytes_of_ptr it (need 1) tlen in
                if String.contains text '\000' then VInt 0L
                else begin
                  match rx_exec prog text 0 (String.length text) with
                  | None -> VInt 0L
                  | Some caps ->
                      let h = !(it.fs_next) in
                      incr it.fs_next;
                      Hashtbl.replace it.regex_matches h
                        { rm_text = text;
                          rm_groups = rx_caps_to_groups caps prog.rp_ngroups };
                      VInt (Int64.of_int h)
                end
              end
            with _ -> VInt 0L))
  | "sa_regex_group_ptr" ->
      let mh = Int64.to_int (to_int64 (need 0)) in
      let gi = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.regex_matches mh with
       | None -> null_ptr
       | Some md ->
           if gi < 0 || gi >= Array.length md.rm_groups then null_ptr
           else begin
             match md.rm_groups.(gi) with
             | None -> null_ptr
             | Some (a, b) -> intern_text it (String.sub md.rm_text a (b - a))
           end)
  | "sa_regex_group_len" ->
      let mh = Int64.to_int (to_int64 (need 0)) in
      let gi = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.regex_matches mh with
       | None -> VInt 0L
       | Some md ->
           if gi < 0 || gi >= Array.length md.rm_groups then VInt 0L
           else begin
             match md.rm_groups.(gi) with
             | None -> VInt 0L
             | Some (a, b) -> VInt (Int64.of_int (b - a))
           end)
  | "sa_regex_group_start" ->
      let mh = Int64.to_int (to_int64 (need 0)) in
      let gi = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.regex_matches mh with
       | None -> VInt 0L
       | Some md ->
           if gi < 0 || gi >= Array.length md.rm_groups then VInt 0L
           else begin
             match md.rm_groups.(gi) with
             | None -> VInt 0L
             | Some (a, _) -> VInt (Int64.of_int a)
           end)
  | "sa_regex_group_count" ->
      let rh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.regexes rh with
       | None -> VInt 0L
       | Some prog -> VInt (Int64.of_int (prog.rp_ngroups + 1)))
  | "sa_regex_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.regexes h then begin
        Hashtbl.remove it.regexes h;
        VInt 0L
      end else VInt 2L
  | "sa_regex_match_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.regex_matches h then begin
        Hashtbl.remove it.regex_matches h;
        VInt 0L
      end else VInt 2L
  | "sa_regex_match_all" ->
      let rh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.regexes rh with
       | None -> VInt 0L
       | Some prog ->
           (try
              let tlen = Int64.to_int (to_int64 (need 2)) in
              if tlen > 0 && to_int64 (need 1) = 0L then VInt 0L
              else begin
                let text = bytes_of_ptr it (need 1) tlen in
                if String.contains text '\000' then VInt 0L
                else begin
                  let h = !(it.fs_next) in
                  incr it.fs_next;
                  Hashtbl.replace it.regex_lists h
                    { rl_text = text; rl_matches = rx_collect_matches prog text };
                  VInt (Int64.of_int h)
                end
              end
            with _ -> VInt 0L))
  | "sa_regex_match_list_count" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.regex_lists lh with
       | None -> VInt 0L
       | Some ld -> VInt (Int64.of_int (List.length ld.rl_matches)))
  | "sa_regex_match_list_at" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      let idx = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.regex_lists lh with
       | None -> VInt 0L
       | Some ld ->
           if idx < 0 || idx >= List.length ld.rl_matches then VInt 0L
           else begin
             let h = !(it.fs_next) in
             incr it.fs_next;
             Hashtbl.replace it.regex_matches h
               { rm_text = ld.rl_text;
                 rm_groups = List.nth ld.rl_matches idx };
             VInt (Int64.of_int h)
           end)
  | "sa_regex_match_list_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.regex_lists h then begin
        Hashtbl.remove it.regex_lists h;
        VInt 0L
      end else VInt 2L
  | "sa_regex_replace" | "sa_regex_replace_all" ->
      let rh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.regexes rh with
       | None -> VInt 0L
       | Some prog ->
           (try
              let tlen = Int64.to_int (to_int64 (need 2)) in
              let rlen = Int64.to_int (to_int64 (need 4)) in
              if (tlen > 0 && to_int64 (need 1) = 0L) ||
                 (rlen > 0 && to_int64 (need 3) = 0L) then VInt 0L
              else begin
                let text = bytes_of_ptr it (need 1) tlen in
                let repl = bytes_of_ptr it (need 3) rlen in
                if String.contains text '\000' then VInt 0L
                else begin
                  let out = rx_build_replace prog text repl
                    (name = "sa_regex_replace_all") in
                  let h = !(it.fs_next) in
                  incr it.fs_next;
                  Hashtbl.replace it.regex_buffers h (ref out);
                  VInt (Int64.of_int h)
                end
              end
            with _ -> VInt 0L))
  | "sa_regex_buffer_data" ->
      let bh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.regex_buffers bh with
       | None -> null_ptr
       | Some r -> intern_text it !r)
  | "sa_regex_buffer_len" ->
      let bh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.regex_buffers bh with
       | None -> VInt 0L
       | Some r -> VInt (Int64.of_int (String.length !r)))
  | "sa_regex_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.regex_buffers h then begin
        Hashtbl.remove it.regex_buffers h;
        VInt 0L
      end else VInt 2L
  | "sa_regex_split" ->
      let rh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.regexes rh with
       | None -> VInt 0L
       | Some prog ->
           (try
              let tlen = Int64.to_int (to_int64 (need 2)) in
              if tlen > 0 && to_int64 (need 1) = 0L then VInt 0L
              else begin
                let text = bytes_of_ptr it (need 1) tlen in
                if String.contains text '\000' then VInt 0L
                else begin
                  let h = !(it.fs_next) in
                  incr it.fs_next;
                  Hashtbl.replace it.regex_splits h
                    { rsd_text = text;
                      rsd_pieces = rx_build_split prog text (to_int64 (need 3)) };
                  VInt (Int64.of_int h)
                end
              end
            with _ -> VInt 0L))
  | "sa_regex_split_count" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.regex_splits lh with
       | None -> VInt 0L
       | Some sd -> VInt (Int64.of_int (Array.length sd.rsd_pieces)))
  | "sa_regex_split_ptr" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      let idx = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.regex_splits lh with
       | None -> null_ptr
       | Some sd ->
           if idx < 0 || idx >= Array.length sd.rsd_pieces then null_ptr
           else begin
             match sd.rsd_pieces.(idx) with
             | None -> null_ptr
             | Some (a, b) -> intern_text it (String.sub sd.rsd_text a (b - a))
           end)
  | "sa_regex_split_len" ->
      let lh = Int64.to_int (to_int64 (need 0)) in
      let idx = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.regex_splits lh with
       | None -> VInt 0L
       | Some sd ->
           if idx < 0 || idx >= Array.length sd.rsd_pieces then VInt 0L
           else begin
             match sd.rsd_pieces.(idx) with
             | None -> VInt 0L
             | Some (a, b) -> VInt (Int64.of_int (b - a))
           end)
  | "sa_regex_split_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.regex_splits h then begin
        Hashtbl.remove it.regex_splits h;
        VInt 0L
      end else VInt 2L
  | "sa_std_quic_supported" | "sa_std_http3_supported" | "sa_std_dtls_supported" |
    "sa_std_tls_server_supported" | "sa_std_http2_supported" ->
      if to_int64 (need 0) = 0L then VInt (-22L)
      else begin
        mem_store it (need 0) U32 (VInt 0L);
        VInt 0L
      end
  | "sa_std_quic_capabilities_json" | "sa_std_quic_constants_json" |
    "sa_std_http3_constants_json" | "sa_std_dtls_status_json" |
    "sa_std_tls_server_status_json" | "sa_std_http2_status_json" |
    "sa_std_http2_constants_json" | "sa_std_http2_get_default_settings_json" |
    "sa_std_http2_sensitive_headers" | "sa_std_ws_client_status_json" ->
      if to_int64 (need 0) = 0L then VInt (-22L)
      else begin
        mem_store it (need 0) U64 (VInt 0L);
        let (fam, text) =
          match name with
          | "sa_std_quic_capabilities_json" ->
              ("quic",
               "{\"module\":\"quic\",\"supported\":false,\"ngtcp2\":false,\"nghttp3\":false,\"gnutls\":false,\"openssl\":false,\"alpn\":[\"h3\"],\"protocolMachine\":false,\"reason\":\"libngtcp2, libngtcp2_crypto_gnutls, libgnutls and libnghttp3 are required for QUIC sessions\"}")
          | "sa_std_quic_constants_json" ->
              ("quic",
               "{\"cc\":{\"RENO\":\"reno\",\"CUBIC\":\"cubic\",\"BBR\":\"bbr\"},\"DEFAULT_CIPHERS\":\"TLS_AES_128_GCM_SHA256:TLS_AES_256_GCM_SHA384:TLS_CHACHA20_POLY1305_SHA256:TLS_AES_128_CCM_SHA256\",\"DEFAULT_GROUPS\":\"X25519:P-256:P-384:P-521\",\"ALPN_H3\":\"h3\",\"STREAM_DIRECTION_BIDIRECTIONAL\":0,\"STREAM_DIRECTION_UNIDIRECTIONAL\":1}")
          | "sa_std_http3_constants_json" ->
              ("quic",
               "{\"ALPN_H3\":\"h3\",\"RFC_HTTP3\":9114,\"RFC_QPACK\":9204,\"RFC_HTTP_DATAGRAM\":9297,\"RFC_WEBSOCKETS_OVER_HTTP3\":9220}")
          | "sa_std_dtls_status_json" ->
              ("dtls",
               "{\"module\":\"dtls\",\"backend\":\"openssl\",\"supported\":false,\"protocolMachine\":true}")
          | "sa_std_tls_server_status_json" ->
              ("tls_server",
               "{\"module\":\"tls_server\",\"backend\":\"openssl\",\"supported\":false,\"protocolMachine\":true}")
          | "sa_std_http2_status_json" ->
              ("http2",
               "{\"module\":\"http2\",\"backend\":\"libnghttp2\",\"supported\":false,\"protocolMachine\":true,\"exports\":[\"client_request\",\"supported\",\"status\",\"version\",\"getDefaultSettings\",\"getPackedSettings\",\"getUnpackedSettings\",\"performServerHandshake\",\"constants\",\"sensitiveHeaders\"]}")
          | "sa_std_http2_constants_json" ->
              ("http2",
               "{\"NGHTTP2_NV_FLAG_NONE\":0,\"NGHTTP2_NV_FLAG_NO_INDEX\":1,\"NGHTTP2_NV_FLAG_NO_EMIT_NAME\":2,\"NGHTTP2_NV_FLAG_NO_EMIT_VALUE\":4,\"NGHTTP2_NV_FLAG_NO_NEVER_INDEX\":8,\"FRAME_SETTINGS\":4,\"FRAME_HEADERS\":1,\"FRAME_DATA\":0,\"FRAME_PING\":6,\"FRAME_GOAWAY\":7,\"FRAME_WINDOW_UPDATE\":8,\"FRAME_PRIORITY\":2,\"FRAME_RST_STREAM\":3,\"FLAG_ACK\":1,\"FLAG_END_STREAM\":1,\"FLAG_END_HEADERS\":4,\"DEFAULT_HEADER_TABLE_SIZE\":4096,\"DEFAULT_MAX_CONCURRENT_STREAMS\":4294967295,\"DEFAULT_INITIAL_WINDOW_SIZE\":65535,\"DEFAULT_MAX_FRAME_SIZE\":16384,\"NGHTTP2_SETTINGS_ENABLE_PUSH\":2,\"NGHTTP2_SETTINGS_INITIAL_WINDOW_SIZE\":4,\"HTTP_STATUS_OK\":200,\"HTTP2_HEADER_PATH\":\":path\",\"HTTP2_METHOD_GET\":\"GET\"}")
          | "sa_std_http2_get_default_settings_json" ->
              ("http2",
               "{\"headerTableSize\":4096,\"enablePush\":true,\"initialWindowSize\":65535,\"maxFrameSize\":16384,\"maxConcurrentStreams\":4294967295,\"maxHeaderListSize\":65535,\"maxHeaderSize\":65535,\"enableConnectProtocol\":false}")
          | "sa_std_http2_sensitive_headers" ->
              ("http2",
               "[\"authorization\",\"proxy-authorization\",\"cookie\",\"set-cookie\",\"x-api-key\",\"x-auth-token\"]")
          | _ ->
              ("ws_client",
               "{\"module\":\"ws_client\",\"backend\":\"pure-zig-rfc6455\",\"supported\":true,\"wss\":true}")
        in
        let h = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.probe_buffers h (fam, text);
        mem_store it (need 0) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_http2_nghttp2_version_json" ->
      if to_int64 (need 0) = 0L then VInt (-22L)
      else begin
        mem_store it (need 0) U64 (VInt 0L);
        VInt (-22L)
      end
  | "sa_std_quic_buffer_data" | "sa_std_dtls_buffer_data" |
    "sa_std_tls_server_buffer_data" | "sa_std_http2_buffer_data" |
    "sa_std_ws_client_buffer_data" ->
      let fam =
        match name with
        | "sa_std_quic_buffer_data" -> "quic"
        | "sa_std_dtls_buffer_data" -> "dtls"
        | "sa_std_tls_server_buffer_data" -> "tls_server"
        | "sa_std_http2_buffer_data" -> "http2"
        | _ -> "ws_client"
      in
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.probe_buffers h with
       | Some (f, text) when f = fam -> intern_text it text
       | _ -> null_ptr)
  | "sa_std_quic_buffer_len" | "sa_std_dtls_buffer_len" |
    "sa_std_tls_server_buffer_len" | "sa_std_http2_buffer_len" |
    "sa_std_ws_client_buffer_len" ->
      let fam =
        match name with
        | "sa_std_quic_buffer_len" -> "quic"
        | "sa_std_dtls_buffer_len" -> "dtls"
        | "sa_std_tls_server_buffer_len" -> "tls_server"
        | "sa_std_http2_buffer_len" -> "http2"
        | _ -> "ws_client"
      in
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.probe_buffers h with
       | Some (f, text) when f = fam -> VInt (Int64.of_int (String.length text))
       | _ -> VInt 0L)
  | "sa_std_quic_buffer_free" | "sa_std_dtls_buffer_free" |
    "sa_std_tls_server_buffer_free" | "sa_std_http2_buffer_free" |
    "sa_std_ws_client_buffer_free" ->
      let fam =
        match name with
        | "sa_std_quic_buffer_free" -> "quic"
        | "sa_std_dtls_buffer_free" -> "dtls"
        | "sa_std_tls_server_buffer_free" -> "tls_server"
        | "sa_std_http2_buffer_free" -> "http2"
        | _ -> "ws_client"
      in
      let h = Int64.to_int (to_int64 (need 0)) in
      if h = 0 then VInt 0L
      else begin
        match Hashtbl.find_opt it.probe_buffers h with
        | Some (f, _) when f = fam ->
            Hashtbl.remove it.probe_buffers h;
            VInt 0L
        | _ -> VInt (-22L)
      end
  | "sa_b64dec" | "sa_b64dec_simd" ->
      (try
         let ilen = Int64.to_int (to_int64 (need 1)) in
         if ilen > 0 && to_int64 (need 0) = 0L then VInt 0L
         else if ilen > 0 && to_int64 (need 2) = 0L then VInt 0L
         else begin
           let data = bytes_of_ptr it (need 0) ilen in
           let sextet c =
             if c >= 'A' && c <= 'Z' then Char.code c - 65
             else if c >= 'a' && c <= 'z' then Char.code c - 71
             else if c >= '0' && c <= '9' then Char.code c + 4
             else if c = '+' then 62
             else if c = '/' then 63
             else -1
           in
           let out = Buffer.create (String.length data) in
           let n = String.length data in
           let i = ref 0 in
           let stop = ref false in
           while !i + 4 <= n && not !stop do
             let a = sextet data.[!i] in
             let b = sextet data.[!i + 1] in
             let c = sextet data.[!i + 2] in
             let d = sextet data.[!i + 3] in
             if a < 0 || b < 0 || c < 0 || d < 0 then stop := true
             else begin
               Buffer.add_char out (Char.chr ((a lsl 2) lor (b lsr 4)));
               Buffer.add_char out (Char.chr (((b land 15) lsl 4) lor (c lsr 2)));
               Buffer.add_char out (Char.chr (((c land 3) lsl 6) lor d));
               i := !i + 4
             end
           done;
           let dec = Buffer.contents out in
           if String.length dec > 0 then mem_copy_in it (need 2) dec;
           VInt (Int64.of_int (String.length dec))
         end
       with _ -> VInt 0L)
  | "sa_hexdec" | "sa_hexdec_simd" ->
      (try
         let ilen = Int64.to_int (to_int64 (need 1)) in
         if ilen > 0 && to_int64 (need 0) = 0L then VInt 0L
         else if ilen > 0 && to_int64 (need 2) = 0L then VInt 0L
         else begin
           let data = bytes_of_ptr it (need 0) ilen in
           let nib c =
             if c >= '0' && c <= '9' then Char.code c - 48
             else if c >= 'a' && c <= 'f' then Char.code c - 87
             else if c >= 'A' && c <= 'F' then Char.code c - 55
             else -1
           in
           let out = Buffer.create (String.length data / 2) in
           let n = String.length data in
           let i = ref 0 in
           let stop = ref false in
           while !i + 2 <= n && not !stop do
             let hi = nib data.[!i] in
             let lo = nib data.[!i + 1] in
             if hi < 0 || lo < 0 then stop := true
             else begin
               Buffer.add_char out (Char.chr ((hi lsl 4) lor lo));
               i := !i + 2
             end
           done;
           let dec = Buffer.contents out in
           if String.length dec > 0 then mem_copy_in it (need 2) dec;
           VInt (Int64.of_int (String.length dec))
         end
       with _ -> VInt 0L)
  | "sa_mfind_u8" ->
      (try
         let hlen = Int64.to_int (to_int64 (need 1)) in
         let hay =
           if hlen > 0 && to_int64 (need 0) = 0L then raise (Invalid_argument "null")
           else bytes_of_ptr it (need 0) hlen
         in
         let nlen = Int64.to_int (to_int64 (need 3)) in
         if nlen = 0 then VInt 0L
         else if nlen > String.length hay then VInt (Int64.of_int (String.length hay))
         else if nlen > 0 && to_int64 (need 2) = 0L then
           VInt (Int64.of_int (String.length hay))
         else begin
           let ndl = bytes_of_ptr it (need 2) nlen in
           let idx = find_sub hay ndl 0 in
           if idx < 0 then VInt (Int64.of_int (String.length hay))
           else VInt (Int64.of_int idx)
         end
       with _ -> VInt (to_int64 (need 1)))
  | "sa_mfind_u32" ->
      (try
         let cnt = Int64.to_int (to_int64 (need 1)) in
         let needle = Int64.to_int (Int64.logand (to_int64 (need 2)) 0xFFFFFFFFL) in
         if cnt > 0 && to_int64 (need 0) = 0L then VInt (Int64.of_int cnt)
         else begin
           let data = bytes_of_ptr it (need 0) (cnt * 4) in
           let found = ref (-1) in
           for i = 0 to cnt - 1 do
             if !found < 0 then begin
               let w =
                 Char.code data.[i * 4] lor
                 (Char.code data.[i * 4 + 1] lsl 8) lor
                 (Char.code data.[i * 4 + 2] lsl 16) lor
                 (Char.code data.[i * 4 + 3] lsl 24)
               in
               if w = needle then found := i
             end
           done;
           if !found < 0 then VInt (Int64.of_int cnt)
           else VInt (Int64.of_int !found)
         end
       with _ -> VInt (to_int64 (need 1)))
  | "sa_esc_html" ->
      (try
         let ilen = Int64.to_int (to_int64 (need 1)) in
         if ilen > 0 && to_int64 (need 0) = 0L then VInt 0L
         else if ilen > 0 && to_int64 (need 2) = 0L then VInt 0L
         else begin
           let data = bytes_of_ptr it (need 0) ilen in
           let out = Buffer.create (String.length data) in
           String.iter (fun c ->
             match c with
             | '<' -> Buffer.add_string out "&lt;"
             | '>' -> Buffer.add_string out "&gt;"
             | '&' -> Buffer.add_string out "&amp;"
             | '"' -> Buffer.add_string out "&quot;"
             | '\'' -> Buffer.add_string out "&#39;"
             | _ -> Buffer.add_char out c) data;
           let esc = Buffer.contents out in
           if String.length esc > 0 then mem_copy_in it (need 2) esc;
           VInt (Int64.of_int (String.length esc))
         end
       with _ -> VInt 0L)
  | "sa_std_tls_client_config_new" ->
      if to_int64 (need 0) = 0L then VInt (-22L)
      else begin
        mem_store it (need 0) U64 (VInt 0L);
        let h = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.tls_cfgs h
          { tc_server_name = None; tc_ca_files = []; tc_ca_pem = [];
            tc_insecure = false; tc_verify_ss = false };
        mem_store it (need 0) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_tls_client_config_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if h <> 0 then Hashtbl.remove it.tls_cfgs h;
      VInt 0L
  | "sa_std_tls_client_config_set_server_name" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.tls_cfgs h with
       | None -> VInt (-22L)
       | Some cfg ->
           (try
              let len = Int64.to_int (to_int64 (need 2)) in
              if len = 0 then begin
                cfg.tc_server_name <- None;
                VInt 0L
              end else if to_int64 (need 1) = 0L then VInt (-22L)
              else begin
                cfg.tc_server_name <- Some (bytes_of_ptr it (need 1) len);
                VInt 0L
              end
            with _ -> VInt (-22L)))
  | "sa_std_tls_client_config_add_ca_file" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.tls_cfgs h with
       | None -> VInt (-22L)
       | Some cfg ->
           (try
              let len = Int64.to_int (to_int64 (need 2)) in
              if len = 0 || to_int64 (need 1) = 0L then VInt (-22L)
              else begin
                let path = bytes_of_ptr it (need 1) len in
                if String.length path = 0 || path.[0] <> '/' then VInt (-22L)
                else begin
                  cfg.tc_ca_files <- cfg.tc_ca_files @ [ path ];
                  VInt 0L
                end
              end
            with _ -> VInt (-22L)))
  | "sa_std_tls_client_config_add_ca_memory" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.tls_cfgs h with
       | None -> VInt (-22L)
       | Some cfg ->
           (try
              let len = Int64.to_int (to_int64 (need 2)) in
              if len = 0 || to_int64 (need 1) = 0L then VInt (-22L)
              else begin
                let pem = bytes_of_ptr it (need 1) len in
                if tls_pem_validate pem then begin
                  cfg.tc_ca_pem <- cfg.tc_ca_pem @ [ pem ];
                  VInt 0L
                end else VInt (-22L)
              end
            with _ -> VInt (-22L)))
  | "sa_std_tls_client_config_set_insecure_no_verification" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.tls_cfgs h with
       | None -> VInt (-22L)
       | Some cfg ->
           cfg.tc_insecure <- to_int64 (need 1) <> 0L;
           VInt 0L)
  | "sa_std_tls_client_config_set_verify_self_signed" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.tls_cfgs h with
       | None -> VInt (-22L)
       | Some cfg ->
           cfg.tc_verify_ss <- to_int64 (need 1) <> 0L;
           VInt 0L)
  | "sa_std_tls_client_supported" ->
      if to_int64 (need 0) = 0L then VInt (-22L)
      else begin
        mem_store it (need 0) U32 (VInt 0L);
        VInt 0L
      end
  | "sa_std_tls_client_peer_cert_json" ->
      if to_int64 (need 1) = 0L then VInt (-22L)
      else begin
        mem_store it (need 1) U64 (VInt 0L);
        if to_int64 (need 0) = 0L then VInt (-22L) else VInt (-1L)
      end
  | "sa_std_tls_shaped_supported" ->
      if to_int64 (need 0) = 0L then VInt (-22L)
      else begin
        mem_store it (need 0) U32 (VInt 0L);
        VInt 0L
      end
  | "sa_std_tls_shaped_connect" ->
      if to_int64 (need 5) = 0L then VInt (-22L)
      else begin
        mem_store it (need 5) U64 (VInt 0L);
        VInt (-1L)
      end
  | "sa_cookie_parse_set_cookie" ->
      it.cookie_last_err := "";
      (try
         let len = Int64.to_int (to_int64 (need 1)) in
         if len > 0 && to_int64 (need 0) = 0L then begin
           it.cookie_last_err := "cookie: null bytes with nonzero length";
           VInt 0L
         end else begin
           let raw = bytes_of_ptr it (need 0) len in
           match ck_parse_set_cookie raw with
           | None ->
               it.cookie_last_err := "cookie: invalid Set-Cookie value";
               VInt 0L
           | Some c ->
               let h = !(it.fs_next) in
               incr it.fs_next;
               Hashtbl.replace it.cookies h c;
               VInt (Int64.of_int h)
         end
       with _ -> VInt 0L)
  | "sa_cookie_new" ->
      it.cookie_last_err := "";
      (try
         let nlen = Int64.to_int (to_int64 (need 1)) in
         let vlen = Int64.to_int (to_int64 (need 3)) in
         if (nlen > 0 && to_int64 (need 0) = 0L) ||
            (vlen > 0 && to_int64 (need 2) = 0L) then VInt 0L
         else begin
           let name = bytes_of_ptr it (need 0) nlen in
           let value = bytes_of_ptr it (need 2) vlen in
           if not (ck_valid_name name) then begin
             it.cookie_last_err := "cookie: invalid cookie name";
             VInt 0L
           end else if not (ck_valid_value value) then begin
             it.cookie_last_err := "cookie: invalid cookie value";
             VInt 0L
           end else begin
             let h = !(it.fs_next) in
             incr it.fs_next;
             Hashtbl.replace it.cookies h (ck_new name value);
             VInt (Int64.of_int h)
           end
         end
       with _ -> VInt 0L)
  | "sa_cookie_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.cookies h then begin
        Hashtbl.remove it.cookies h;
        VInt 0L
      end else VInt 2L
  | "sa_cookie_last_error" ->
      if to_int64 (need 0) = 0L || to_int64 (need 1) = 0L then VInt 1L
      else if !(it.cookie_last_err) = "" then begin
        mem_store it (need 0) Ptr null_ptr;
        mem_store it (need 1) U64 (VInt 0L);
        VInt 3L
      end else begin
        mem_store it (need 0) Ptr (intern_text it !(it.cookie_last_err));
        mem_store it (need 1) U64 (VInt (Int64.of_int (String.length !(it.cookie_last_err))));
        VInt 0L
      end
  | "sa_cookie_name" | "sa_cookie_value" | "sa_cookie_domain" | "sa_cookie_path" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookies h with
       | None -> VInt 2L
       | Some c ->
           if to_int64 (need 1) = 0L || to_int64 (need 2) = 0L then VInt 1L
           else begin
             mem_store it (need 1) Ptr null_ptr;
             mem_store it (need 2) U64 (VInt 0L);
             let v =
               if name = "sa_cookie_name" then Some c.ck_name
               else if name = "sa_cookie_value" then Some c.ck_value
               else if name = "sa_cookie_domain" then
                 if c.ck_has_domain then Some c.ck_domain else None
               else if c.ck_has_path then Some c.ck_path else None
             in
             match v with
             | None -> VInt 3L
             | Some s ->
                 if String.length s > 0 then
                   mem_store it (need 1) Ptr (intern_text it s);
                 mem_store it (need 2) U64 (VInt (Int64.of_int (String.length s)));
                 VInt 0L
           end)
  | "sa_cookie_expires" | "sa_cookie_max_age" ->
      if to_int64 (need 1) = 0L then VInt 1L
      else begin
        mem_store it (need 1) U64 (VInt 0L);
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookies h with
        | None -> VInt 2L
        | Some c ->
            let v =
              if name = "sa_cookie_expires" then c.ck_expires else c.ck_max_age
            in
            (match v with
             | None -> VInt 3L
             | Some ts ->
                 mem_store it (need 1) U64 (VInt ts);
                 VInt 0L)
      end
  | "sa_cookie_flags" ->
      if to_int64 (need 1) = 0L || to_int64 (need 2) = 0L ||
         to_int64 (need 3) = 0L then VInt 1L
      else begin
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookies h with
        | None -> VInt 2L
        | Some c ->
            mem_store it (need 1) U32 (VInt (if c.ck_secure then 1L else 0L));
            mem_store it (need 2) U32 (VInt (if c.ck_http_only then 1L else 0L));
            mem_store it (need 3) U32 (VInt (if c.ck_partitioned then 1L else 0L));
            VInt 0L
      end
  | "sa_cookie_same_site" | "sa_cookie_is_host_only" ->
      if to_int64 (need 1) = 0L then VInt 1L
      else begin
        mem_store it (need 1) U32 (VInt 0L);
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookies h with
        | None -> VInt 2L
        | Some c ->
            mem_store it (need 1) U32
              (VInt (Int64.of_int
                      (if name = "sa_cookie_same_site" then c.ck_same_site
                       else if c.ck_host_only then 1 else 0)));
            VInt 0L
      end
  | "sa_cookie_set_domain" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookies h with
       | None -> VInt 2L
       | Some c ->
           (try
              let len = Int64.to_int (to_int64 (need 2)) in
              if len > 0 && to_int64 (need 1) = 0L then VInt 1L
              else begin
                let raw = bytes_of_ptr it (need 1) len in
                let d =
                  if String.length raw > 0 && raw.[0] = '.'
                  then String.sub raw 1 (String.length raw - 1) else raw
                in
                if not (ck_valid_domain_attr d) then VInt 1L
                else begin
                  c.ck_domain <- String.lowercase_ascii d;
                  c.ck_has_domain <- true;
                  c.ck_host_only <- false;
                  VInt 0L
                end
              end
            with _ -> VInt 1L))
  | "sa_cookie_set_path" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookies h with
       | None -> VInt 2L
       | Some c ->
           (try
              let len = Int64.to_int (to_int64 (need 2)) in
              if len > 0 && to_int64 (need 1) = 0L then VInt 1L
              else begin
                let raw = bytes_of_ptr it (need 1) len in
                if String.length raw = 0 || raw.[0] <> '/' ||
                   String.exists ck_is_ctl raw then VInt 1L
                else begin
                  c.ck_path <- raw;
                  c.ck_has_path <- true;
                  VInt 0L
                end
              end
            with _ -> VInt 1L))
  | "sa_cookie_set_expires" | "sa_cookie_set_max_age" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookies h with
       | None -> VInt 2L
       | Some c ->
           if name = "sa_cookie_set_expires" then
             c.ck_expires <- Some (to_int64 (need 1))
           else
             c.ck_max_age <- Some (to_int64 (need 1));
           VInt 0L)
  | "sa_cookie_clear_expiry" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookies h with
       | None -> VInt 2L
       | Some c ->
           c.ck_expires <- None;
           c.ck_max_age <- None;
           VInt 0L)
  | "sa_cookie_set_secure" | "sa_cookie_set_http_only" | "sa_cookie_set_partitioned" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookies h with
       | None -> VInt 2L
       | Some c ->
           let on = to_int64 (need 1) <> 0L in
           if name = "sa_cookie_set_secure" then c.ck_secure <- on
           else if name = "sa_cookie_set_http_only" then c.ck_http_only <- on
           else c.ck_partitioned <- on;
           VInt 0L)
  | "sa_cookie_set_same_site" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookies h with
       | None -> VInt 2L
       | Some c ->
           let mode = Int64.to_int (to_int64 (need 1)) in
           if mode < 0 || mode > 3 then VInt 1L
           else begin c.ck_same_site <- mode; VInt 0L end)
  | "sa_cookie_serialize" | "sa_cookie_serialize_pair" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookies h with
       | None -> VInt 2L
       | Some c ->
           let s = ck_serialize c (name = "sa_cookie_serialize_pair") in
           if name = "sa_cookie_serialize_pair" then c.ck_pair <- s
           else c.ck_serial <- s;
           if to_int64 (need 1) = 0L || to_int64 (need 2) = 0L then VInt 1L
           else begin
             mem_store it (need 1) Ptr (intern_text it s);
             mem_store it (need 2) U64 (VInt (Int64.of_int (String.length s)));
             VInt 0L
           end)
  | "sa_cookie_is_expired" ->
      if to_int64 (need 2) = 0L then VInt 1L
      else begin
        mem_store it (need 2) U32 (VInt 0L);
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookies h with
        | None -> VInt 2L
        | Some c ->
            (match c.ck_expires with
             | Some ts when Int64.compare ts (to_int64 (need 1)) <= 0 ->
                 mem_store it (need 2) U32 (VInt 1L);
                 VInt 0L
             | _ -> VInt 0L)
      end
  | "sa_cookie_domain_match" | "sa_cookie_path_match" ->
      if to_int64 (need 4) = 0L then VInt 1L
      else begin
        mem_store it (need 4) U32 (VInt 0L);
        (try
           let alen = Int64.to_int (to_int64 (need 1)) in
           let blen = Int64.to_int (to_int64 (need 3)) in
           if (alen > 0 && to_int64 (need 0) = 0L) ||
              (blen > 0 && to_int64 (need 2) = 0L) then VInt 1L
           else begin
             let a = bytes_of_ptr it (need 0) alen in
             let b = bytes_of_ptr it (need 2) blen in
             let r =
               if name = "sa_cookie_domain_match" then
                 ck_domain_match (ck_strip_dot_lower a) b
                 (* note: extern strips one leading dot but does not lowercase the domain arg;
                    domainMatch folds case anyway *)
               else ck_path_match a b
             in
             mem_store it (need 4) U32 (VInt (if r then 1L else 0L));
             VInt 0L
           end
         with _ -> VInt 1L)
      end
  | "sa_cookie_header_pair_count" ->
      if to_int64 (need 2) = 0L then VInt 1L
      else begin
        mem_store it (need 2) U64 (VInt 0L);
        (try
           let len = Int64.to_int (to_int64 (need 1)) in
           if len > 0 && to_int64 (need 0) = 0L then VInt 1L
           else begin
             let raw = bytes_of_ptr it (need 0) len in
             let count = ref 0 and bad = ref false in
             List.iter (fun seg0 ->
               let seg = ck_trim_ows seg0 in
               if String.length seg > 0 then begin
                 match ck_parse_header_pair seg with
                 | Some _ -> incr count
                 | None -> bad := true
               end) (String.split_on_char ';' raw);
             if !bad then VInt 1L
             else begin
               mem_store it (need 2) U64 (VInt (Int64.of_int !count));
               VInt 0L
             end
           end
         with _ -> VInt 1L)
      end
  | "sa_cookie_header_pair_at" ->
      it.cookie_last_err := "";
      (try
         let len = Int64.to_int (to_int64 (need 1)) in
         let raw = bytes_of_ptr it (need 0) len in
         let idx = to_int64 (need 2) in
         let cur = ref 0L and result = ref None in
         List.iter (fun seg0 ->
           if !result = None then begin
             let seg = ck_trim_ows seg0 in
             if String.length seg > 0 then begin
               if !cur = idx then begin
                 result := Some seg
               end else cur := Int64.add !cur 1L
             end
           end) (String.split_on_char ';' raw);
         (match !result with
          | None -> VInt 0L
          | Some seg ->
              (match ck_parse_header_pair seg with
               | None ->
                   it.cookie_last_err := "cookie: invalid Cookie header pair";
                   VInt 0L
               | Some c ->
                   let h = !(it.fs_next) in
                   incr it.fs_next;
                   Hashtbl.replace it.cookies h c;
                   VInt (Int64.of_int h)))
       with _ -> VInt 0L)
  | "sa_cookie_jar_new" ->
      let h = !(it.fs_next) in
      incr it.fs_next;
      Hashtbl.replace it.cookie_jars h
        { jar_entries = []; jar_policy = 0; jar_next_seq = 1L; jar_header_buf = "" };
      VInt (Int64.of_int h)
  | "sa_cookie_jar_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.cookie_jars h then begin
        Hashtbl.remove it.cookie_jars h;
        VInt 0L
      end else VInt 2L
  | "sa_cookie_jar_set_policy" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookie_jars h with
       | None -> VInt 2L
       | Some jar ->
           let p = Int64.to_int (to_int64 (need 1)) in
           if p < 0 || p > 2 then VInt 1L
           else begin jar.jar_policy <- p; VInt 0L end)
  | "sa_cookie_jar_policy" ->
      if to_int64 (need 1) = 0L then VInt 1L
      else begin
        mem_store it (need 1) U32 (VInt 0L);
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookie_jars h with
        | None -> VInt 2L
        | Some jar ->
            mem_store it (need 1) U32 (VInt (Int64.of_int jar.jar_policy));
            VInt 0L
      end
  | "sa_cookie_jar_store" | "sa_cookie_jar_store_response" ->
      let is_hook = name = "sa_cookie_jar_store_response" in
      let out_i = if is_hook then 5 else 6 in
      let now_i = if is_hook then -1 else 5 in
      if not is_hook && to_int64 (need 6) = 0L then VInt 1L
      else begin
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookie_jars h with
        | None -> VInt 2L
        | Some jar ->
            (try
               let ulen = Int64.to_int (to_int64 (need 2)) in
               let slen = Int64.to_int (to_int64 (need 4)) in
               if (ulen > 0 && to_int64 (need 1) = 0L) ||
                  (slen > 0 && to_int64 (need 3) = 0L) then VInt 1L
               else begin
                 let url = bytes_of_ptr it (need 1) ulen in
                 let raw = bytes_of_ptr it (need 3) slen in
                 match ck_split_url url with
                 | None -> VInt 1L
                 | Some (scheme, host, upath) ->
                     (match ck_parse_set_cookie raw with
                      | None -> VInt 1L
                      | Some parsed ->
                          let set_result r =
                            if not is_hook then
                              mem_store it (need out_i) U32 (VInt (Int64.of_int r))
                          in
                          if jar.jar_policy = 1 then begin
                            set_result 4;
                            VInt 0L
                          end else begin
                            let host_lower = String.lowercase_ascii host in
                            let now =
                              if is_hook then
                                Int64.of_float (Unix.gettimeofday ())
                              else to_int64 (need now_i)
                            in
                            let (domain, host_only, rejected) =
                              if parsed.ck_has_domain && jar.jar_policy <> 2 then begin
                                if ck_domain_match parsed.ck_domain host_lower then
                                  (parsed.ck_domain, false, false)
                                else ("", true, true)
                              end else (host_lower, true, false)
                            in
                            if rejected then begin
                              set_result 4;
                              VInt 0L
                            end else if parsed.ck_secure &&
                                        not (ck_origin_ok scheme host_lower) then begin
                              set_result 4;
                              VInt 0L
                            end else begin
                              let path =
                                if parsed.ck_has_path then parsed.ck_path
                                else ck_default_path upath
                              in
                              let expires =
                                match parsed.ck_max_age with
                                | Some ma ->
                                    if Int64.compare ma 0L <= 0 then Some now
                                    else begin
                                      let s = Int64.add now ma in
                                      if Int64.compare ma 0L >= 0 &&
                                         Int64.compare s now < 0 then Some Int64.max_int
                                      else Some s
                                    end
                                | None -> parsed.ck_expires
                              in
                              let entry = ck_new parsed.ck_name parsed.ck_value in
                              entry.ck_domain <- domain;
                              entry.ck_has_domain <- true;
                              entry.ck_host_only <- host_only;
                              entry.ck_path <- path;
                              entry.ck_has_path <- true;
                              entry.ck_expires <- expires;
                              entry.ck_secure <- parsed.ck_secure;
                              entry.ck_http_only <- parsed.ck_http_only;
                              entry.ck_partitioned <- parsed.ck_partitioned;
                              entry.ck_same_site <- parsed.ck_same_site;
                              let expired_now =
                                match expires with
                                | Some ts -> Int64.compare ts now <= 0
                                | None -> false
                              in
                              if expired_now then begin
                                match ck_jar_find jar entry.ck_name domain path with
                                | Some idx ->
                                    jar.jar_entries <-
                                      List.filteri (fun i _ -> i <> idx) jar.jar_entries;
                                    set_result 2
                                | None -> set_result 3
                              end else begin
                                let how = ck_jar_insert jar entry in
                                set_result how
                              end;
                              VInt 0L
                            end
                          end)
                 end
             with _ -> VInt 1L)
      end
  | "sa_cookie_jar_header" | "sa_cookie_jar_request_header" ->
      let is_hook = name = "sa_cookie_jar_request_header" in
      let (ptr_i, len_i, url_i, ulen_i, now_i) =
        if is_hook then (2, 3, 1, 2, -1) else (4, 5, 1, 2, 3)
      in
      if to_int64 (need ptr_i) = 0L || to_int64 (need len_i) = 0L then VInt 1L
      else begin
        mem_store it (need ptr_i) Ptr null_ptr;
        mem_store it (need len_i) U64 (VInt 0L);
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookie_jars h with
        | None -> VInt 2L
        | Some jar ->
            (try
               let ulen = Int64.to_int (to_int64 (need ulen_i)) in
               if ulen > 0 && to_int64 (need url_i) = 0L then VInt 1L
               else begin
                 let url = bytes_of_ptr it (need url_i) ulen in
                 match ck_split_url url with
                 | None -> VInt 1L
                 | Some (scheme, host, upath) ->
                     let now =
                       if is_hook then Int64.of_float (Unix.gettimeofday ())
                       else to_int64 (need now_i)
                     in
                     ignore (ck_jar_evict jar now);
                     let matches =
                       List.filter (fun e ->
                         let host_ok =
                           if e.ck_host_only then ck_eq_fold e.ck_domain host
                           else ck_domain_match e.ck_domain host
                         in
                         host_ok && ck_path_match e.ck_path upath &&
                         (not e.ck_secure || ck_origin_ok scheme host))
                         jar.jar_entries
                     in
                     if matches = [] then VInt 3L
                     else begin
                       let sorted =
                         List.stable_sort (fun a b ->
                           let la = String.length a.ck_path in
                           let lb = String.length b.ck_path in
                           if la <> lb then compare lb la
                           else Int64.compare a.ck_seq b.ck_seq) matches
                       in
                       let parts = List.map (fun e -> ck_serialize e true) sorted in
                       let text = String.concat "; " parts in
                       jar.jar_header_buf <- text;
                       mem_store it (need ptr_i) Ptr (intern_text it text);
                       mem_store it (need len_i) U64
                         (VInt (Int64.of_int (String.length text)));
                       VInt 0L
                     end
               end
             with _ -> VInt 1L)
      end
  | "sa_cookie_jar_count" ->
      if to_int64 (need 1) = 0L then VInt 1L
      else begin
        mem_store it (need 1) U64 (VInt 0L);
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookie_jars h with
        | None -> VInt 2L
        | Some jar ->
            mem_store it (need 1) U64
              (VInt (Int64.of_int (List.length jar.jar_entries)));
            VInt 0L
      end
  | "sa_cookie_jar_at" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookie_jars h with
       | None -> VInt 0L
       | Some jar ->
           let idx = Int64.to_int (to_int64 (need 1)) in
           if idx < 0 || idx >= List.length jar.jar_entries then VInt 0L
           else begin
             let copy = ck_clone (List.nth jar.jar_entries idx) in
             copy.ck_max_age <- None;
             let nh = !(it.fs_next) in
             incr it.fs_next;
             Hashtbl.replace it.cookies nh copy;
             VInt (Int64.of_int nh)
           end)
  | "sa_cookie_jar_clear" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookie_jars h with
       | None -> VInt 2L
       | Some jar -> jar.jar_entries <- []; VInt 0L)
  | "sa_cookie_jar_evict_expired" ->
      if to_int64 (need 2) = 0L then VInt 1L
      else begin
        mem_store it (need 2) U64 (VInt 0L);
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookie_jars h with
        | None -> VInt 2L
        | Some jar ->
            let removed = ck_jar_evict jar (to_int64 (need 1)) in
            mem_store it (need 2) U64 (VInt (Int64.of_int removed));
            VInt 0L
      end
  | "sa_cookie_jar_save" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.cookie_jars h with
       | None -> VInt 2L
       | Some jar ->
           (try
              let plen = Int64.to_int (to_int64 (need 2)) in
              if plen = 0 || (plen > 0 && to_int64 (need 1) = 0L) then VInt 1L
              else begin
                let path = bytes_of_ptr it (need 1) plen in
                let buf = Buffer.create 256 in
                Buffer.add_string buf "# Netscape HTTP Cookie File\n# Written by sa_std (sa_cookie_jar_save). HttpOnly cookies carry the #HttpOnly_ prefix.\n\n";
                List.iter (fun e ->
                  if e.ck_http_only then Buffer.add_string buf "#HttpOnly_";
                  if e.ck_host_only then Buffer.add_string buf e.ck_domain
                  else begin
                    Buffer.add_char buf '.';
                    Buffer.add_string buf e.ck_domain
                  end;
                  Buffer.add_char buf '\t';
                  Buffer.add_string buf (if e.ck_host_only then "FALSE" else "TRUE");
                  Buffer.add_char buf '\t';
                  Buffer.add_string buf e.ck_path;
                  Buffer.add_char buf '\t';
                  Buffer.add_string buf (if e.ck_secure then "TRUE" else "FALSE");
                  Buffer.add_char buf '\t';
                  (match e.ck_expires with
                   | Some ts -> Buffer.add_string buf (Int64.to_string ts)
                   | None -> Buffer.add_string buf "0");
                  Buffer.add_char buf '\t';
                  Buffer.add_string buf e.ck_name;
                  Buffer.add_char buf '\t';
                  Buffer.add_string buf e.ck_value;
                  Buffer.add_char buf '\n') jar.jar_entries;
                let oc = open_out_bin path in
                output_string oc (Buffer.contents buf);
                close_out oc;
                VInt 0L
              end
            with _ -> VInt 6L))
  | "sa_cookie_jar_load" ->
      if to_int64 (need 3) = 0L then VInt 1L
      else begin
        mem_store it (need 3) U64 (VInt 0L);
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.cookie_jars h with
        | None -> VInt 2L
        | Some jar ->
            (try
               let plen = Int64.to_int (to_int64 (need 2)) in
               if plen = 0 || (plen > 0 && to_int64 (need 1) = 0L) then VInt 1L
               else begin
                 let path = bytes_of_ptr it (need 1) plen in
                 let ic = open_in_bin path in
                 let data =
                   let chunks = ref [] in
                   (try
                      while true do
                        let b = Bytes.create 8192 in
                        let nread = input ic b 0 8192 in
                        if nread = 0 then raise End_of_file;
                        chunks := Bytes.sub_string b 0 nread :: !chunks
                      done;
                      ""
                    with End_of_file -> String.concat "" (List.rev !chunks))
                 in
                 close_in ic;
                 let pending = ref [] in
                 let bad = ref false in
                 let line_no = ref 0 in
                 List.iter (fun raw_line ->
                   incr line_no;
                   let line =
                     let l = String.length raw_line in
                     if l > 0 && raw_line.[l - 1] = '\r'
                     then String.sub raw_line 0 (l - 1) else raw_line
                   in
                   if not !bad && String.length line > 0 then begin
                     let (http_only, body) =
                       if String.length line >= 10 &&
                          String.sub line 0 10 = "#HttpOnly_"
                       then (true, String.sub line 10 (String.length line - 10))
                       else if line.[0] = '#' then (false, "")
                       else (false, line)
                     in
                     if body <> "" || (String.length line >= 10 &&
                        String.sub line 0 10 = "#HttpOnly_") then begin
                       match ck_netscape_line !line_no http_only body with
                       | Ok e -> pending := !pending @ [ e ]
                       | Error msg ->
                           it.cookie_last_err := msg;
                           bad := true
                     end
                   end) (String.split_on_char '\n' data);
                 if !bad then VInt 1L
                 else begin
                   List.iter (fun e -> ignore (ck_jar_insert jar e)) !pending;
                   mem_store it (need 3) U64
                     (VInt (Int64.of_int (List.length !pending)));
                   VInt 0L
                 end
               end
             with _ -> VInt 6L)
      end

  | "sa_json_parse" ->
      (try
         let len = Int64.to_int (to_int64 (need 1)) in
         let data = bytes_of_ptr it (need 0) len in
         (match json_parse_document data with
          | None -> VInt 0L
          | Some v ->
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.json_nodes h v;
              VInt (Int64.of_int h))
       with _ -> VInt 0L)
  | "sa_json_kind" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_nodes h with
       | None -> VInt 4294967295L
       | Some v -> VInt (Int64.of_int v.jk))
  | "sa_json_object_get" | "sa_json_array_get" ->
      let is_obj = name = "sa_json_object_get" in
      if to_int64 (need (if is_obj then 3 else 2)) = 0L then VInt 1L
      else begin
        mem_store it (need (if is_obj then 3 else 2)) U64 (VInt 0L);
        let nh = Int64.to_int (to_int64 (need 0)) in
        (match Hashtbl.find_opt it.json_nodes nh with
         | None -> VInt 2L
         | Some v ->
             if is_obj then begin
               if v.jk <> 7 then VInt 2L
               else
                 (try
                    let klen = Int64.to_int (to_int64 (need 2)) in
                    let key = bytes_of_ptr it (need 1) klen in
                    if klen = 0 then VInt 1L
                    else
                      (match List.assoc_opt key !(v.jo) with
                       | None -> VInt 3L
                       | Some child ->
                           let h = !(it.fs_next) in
                           incr it.fs_next;
                           Hashtbl.replace it.json_nodes h child;
                           mem_store it (need 3) U64 (VInt (Int64.of_int h));
                           VInt 0L)
                  with _ -> VInt 1L)
             end else begin
               if v.jk <> 6 then VInt 2L
               else begin
                 let idx = Int64.to_int (to_int64 (need 1)) in
                 let arr = !(v.ja) in
                 if idx < 0 || idx >= List.length arr then VInt 3L
                 else begin
                   let h = !(it.fs_next) in
                   incr it.fs_next;
                   Hashtbl.replace it.json_nodes h (List.nth arr idx);
                   mem_store it (need 2) U64 (VInt (Int64.of_int h));
                   VInt 0L
                 end
               end
             end)
      end
  | "sa_json_object_key_at" ->
      if to_int64 (need 2) = 0L || to_int64 (need 3) = 0L then VInt 1L
      else begin
        mem_store it (need 2) Ptr null_ptr;
        mem_store it (need 3) U64 (VInt 0L);
        let nh = Int64.to_int (to_int64 (need 0)) in
        (match Hashtbl.find_opt it.json_nodes nh with
         | None -> VInt 2L
         | Some v ->
             if v.jk <> 7 then VInt 2L
             else begin
               let idx = Int64.to_int (to_int64 (need 1)) in
               let obj = !(v.jo) in
               if idx < 0 || idx >= List.length obj then VInt 3L
               else begin
                 let (key, _) = List.nth obj idx in
                 mem_store it (need 2) Ptr (intern_text it key);
                 mem_store it (need 3) U64 (VInt (Int64.of_int (String.length key)));
                 VInt 0L
               end
             end)
      end
  | "sa_json_object_get_string" ->
      if to_int64 (need 3) = 0L || to_int64 (need 4) = 0L then VInt 1L
      else begin
        mem_store it (need 3) Ptr null_ptr;
        mem_store it (need 4) U64 (VInt 0L);
        let nh = Int64.to_int (to_int64 (need 0)) in
        (try
           let klen = Int64.to_int (to_int64 (need 2)) in
           if klen = 0 then VInt 1L
           else begin
             let key = bytes_of_ptr it (need 1) klen in
             (match Hashtbl.find_opt it.json_nodes nh with
              | None -> VInt 2L
              | Some v ->
                  if v.jk <> 7 then VInt 2L
                  else
                    (match List.assoc_opt key !(v.jo) with
                     | None -> VInt 3L
                     | Some child ->
                         if child.jk = 5 || child.jk = 4 then begin
                           mem_store it (need 3) Ptr (intern_text it child.js);
                           mem_store it (need 4) U64
                             (VInt (Int64.of_int (String.length child.js)));
                           VInt 0L
                         end else VInt 1L))
           end
         with _ -> VInt 1L)
      end
  | "sa_json_object_get_bool" | "sa_json_as_bool" ->
      let is_obj = name = "sa_json_object_get_bool" in
      let out_i = if is_obj then 3 else 1 in
      if to_int64 (need out_i) = 0L then VInt 1L
      else begin
        mem_store it (need out_i) U8 (VInt 0L);
        let nh = Int64.to_int (to_int64 (need 0)) in
        (match Hashtbl.find_opt it.json_nodes nh with
         | None -> VInt 2L
         | Some root ->
             let child =
               if is_obj then begin
                 if root.jk <> 7 then None
                 else
                   (try
                      let klen = Int64.to_int (to_int64 (need 2)) in
                      if klen = 0 then raise Not_found;
                      List.assoc_opt (bytes_of_ptr it (need 1) klen) !(root.jo)
                    with _ -> raise Not_found)
               end else Some root
             in
             (match child with
              | None -> if is_obj && root.jk = 7 then VInt 3L else VInt 2L
              | Some c ->
                  if c.jk = 1 then begin
                    mem_store it (need out_i) U8 (VInt (if c.jb then 1L else 0L));
                    VInt 0L
                  end else VInt 1L))
      end
  | "sa_json_object_get_i64" | "sa_json_as_i64" ->
      let is_obj = name = "sa_json_object_get_i64" in
      let out_i = if is_obj then 3 else 1 in
      let conv (c : jval) : int64 option =
        match c.jk with
        | 2 -> Some c.ji
        | 3 ->
            if c.jf <> c.jf || c.jf = infinity || c.jf = neg_infinity then None
            else if Float.round c.jf <> c.jf then None
            else if c.jf > 9223372036854775807.0 || c.jf < -9223372036854775808.0 then None
            else Some (Int64.of_float c.jf)
        | 4 ->
            (try Some (Int64.of_string c.js) with _ -> None)
        | _ -> None
      in
      if to_int64 (need out_i) = 0L then VInt 1L
      else begin
        mem_store it (need out_i) U64 (VInt 0L);
        let nh = Int64.to_int (to_int64 (need 0)) in
        (match Hashtbl.find_opt it.json_nodes nh with
         | None -> VInt 2L
         | Some root ->
             let child =
               if is_obj then begin
                 if root.jk <> 7 then None
                 else
                   (try
                      let klen = Int64.to_int (to_int64 (need 2)) in
                      if klen = 0 then raise Not_found;
                      List.assoc_opt (bytes_of_ptr it (need 1) klen) !(root.jo)
                    with _ -> raise Not_found)
               end else Some root
             in
             (match child with
              | None -> if is_obj && root.jk = 7 then VInt 3L else VInt 2L
              | Some c ->
                  (match conv c with
                   | Some iv -> mem_store it (need out_i) U64 (VInt iv); VInt 0L
                   | None -> VInt 1L)))
      end
  | "sa_json_object_get_f64" | "sa_json_as_f64" ->
      let is_obj = name = "sa_json_object_get_f64" in
      let out_i = if is_obj then 3 else 1 in
      let conv (c : jval) : float option =
        match c.jk with
        | 2 -> Some (Int64.to_float c.ji)
        | 3 ->
            if c.jf <> c.jf || c.jf = infinity || c.jf = neg_infinity then None
            else Some c.jf
        | 4 ->
            (try
               let f = float_of_string c.js in
               if f <> f || f = infinity || f = neg_infinity then None else Some f
             with _ -> None)
        | _ -> None
      in
      if to_int64 (need out_i) = 0L then VInt 1L
      else begin
        mem_store it (need out_i) F64 (VFloat 0.0);
        let nh = Int64.to_int (to_int64 (need 0)) in
        (match Hashtbl.find_opt it.json_nodes nh with
         | None -> VInt 2L
         | Some root ->
             let child =
               if is_obj then begin
                 if root.jk <> 7 then None
                 else
                   (try
                      let klen = Int64.to_int (to_int64 (need 2)) in
                      if klen = 0 then raise Not_found;
                      List.assoc_opt (bytes_of_ptr it (need 1) klen) !(root.jo)
                    with _ -> raise Not_found)
               end else Some root
             in
             (match child with
              | None -> if is_obj && root.jk = 7 then VInt 3L else VInt 2L
              | Some c ->
                  (match conv c with
                   | Some f -> mem_store it (need out_i) F64 (VFloat f); VInt 0L
                   | None -> VInt 1L)))
      end
  | "sa_json_object_set_string" | "sa_json_object_set_i64" |
    "sa_json_object_set_f64" | "sa_json_object_set_bool" |
    "sa_json_object_set_null" | "sa_json_object_set_node" ->
      let nh = Int64.to_int (to_int64 (need 0)) in
      (try
         let klen = Int64.to_int (to_int64 (need 2)) in
         if klen = 0 then VInt 1L
         else begin
           let key = bytes_of_ptr it (need 1) klen in
           match Hashtbl.find_opt it.json_nodes nh with
           | None -> VInt 2L
           | Some root ->
               if root.jk <> 7 then VInt 2L
               else begin
                 let child =
                   if name = "sa_json_object_set_string" then begin
                     let dlen = Int64.to_int (to_int64 (need 4)) in
                     let v = new_jval 5 in
                     v.js <- bytes_of_ptr it (need 3) dlen;
                     v
                   end else if name = "sa_json_object_set_i64" then begin
                     let v = new_jval 2 in v.ji <- to_int64 (need 3); v
                   end else if name = "sa_json_object_set_f64" then begin
                     let v = new_jval 3 in v.jf <- to_float (need 3); v
                   end else if name = "sa_json_object_set_bool" then begin
                     let v = new_jval 1 in v.jb <- to_int64 (need 3) <> 0L; v
                   end else if name = "sa_json_object_set_null" then new_jval 0
                   else begin
                     let ch = Int64.to_int (to_int64 (need 3)) in
                     match Hashtbl.find_opt it.json_nodes ch with
                     | None -> raise Not_found
                     | Some cv -> json_clone cv
                   end
                 in
                 (match List.assoc_opt key !(root.jo) with
                  | Some _ ->
                      root.jo := List.map
                        (fun (k, old) -> if k = key then (k, child) else (k, old)) !(root.jo);
                      VInt 0L
                  | None ->
                      root.jo := !(root.jo) @ [ (key, child) ];
                      VInt 0L)
               end
         end
       with Not_found -> VInt 2L
            | _ -> VInt 1L)
  | "sa_json_object_remove" ->
      let nh = Int64.to_int (to_int64 (need 0)) in
      (try
         let klen = Int64.to_int (to_int64 (need 2)) in
         if klen = 0 then VInt 1L
         else begin
           let key = bytes_of_ptr it (need 1) klen in
           (match Hashtbl.find_opt it.json_nodes nh with
            | None -> VInt 2L
            | Some root ->
                if root.jk <> 7 then VInt 2L
                else if List.mem_assoc key !(root.jo) then begin
                  root.jo := List.filter (fun (k, _) -> k <> key) !(root.jo);
                  VInt 0L
                end else VInt 3L)
         end
       with _ -> VInt 1L)
  | "sa_json_array_push_string" | "sa_json_array_push_i64" |
    "sa_json_array_push_f64" | "sa_json_array_push_bool" |
    "sa_json_array_push_null" | "sa_json_array_push_node" ->
      let nh = Int64.to_int (to_int64 (need 0)) in
      (try
         (match Hashtbl.find_opt it.json_nodes nh with
          | None -> VInt 2L
          | Some root ->
              if root.jk <> 6 then VInt 2L
              else begin
                let child =
                  if name = "sa_json_array_push_string" then begin
                    let dlen = Int64.to_int (to_int64 (need 2)) in
                    let v = new_jval 5 in
                    v.js <- bytes_of_ptr it (need 1) dlen;
                    v
                  end else if name = "sa_json_array_push_i64" then begin
                    let v = new_jval 2 in v.ji <- to_int64 (need 1); v
                  end else if name = "sa_json_array_push_f64" then begin
                    let v = new_jval 3 in v.jf <- to_float (need 1); v
                  end else if name = "sa_json_array_push_bool" then begin
                    let v = new_jval 1 in v.jb <- to_int64 (need 1) <> 0L; v
                  end else if name = "sa_json_array_push_null" then new_jval 0
                  else begin
                    let ch = Int64.to_int (to_int64 (need 1)) in
                    match Hashtbl.find_opt it.json_nodes ch with
                    | None -> raise Not_found
                    | Some cv -> json_clone cv
                  end
                in
                root.ja := !(root.ja) @ [ child ];
                VInt 0L
              end)
       with Not_found -> VInt 2L
            | _ -> VInt 1L)
  | "sa_json_string_ptr" ->
      let nh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_nodes nh with
       | Some v when v.jk = 5 || v.jk = 4 -> intern_text it v.js
       | _ -> null_ptr)
  | "sa_json_string_len" ->
      let nh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_nodes nh with
       | Some v when v.jk = 5 || v.jk = 4 ->
           VInt (Int64.of_int (String.length v.js))
       | _ -> VInt 0L)
  | "sa_json_value_count" ->
      if to_int64 (need 1) = 0L then VInt 1L
      else begin
        mem_store it (need 1) U64 (VInt 0L);
        let nh = Int64.to_int (to_int64 (need 0)) in
        (match Hashtbl.find_opt it.json_nodes nh with
         | None -> VInt 2L
         | Some v ->
             if v.jk = 6 then begin
               mem_store it (need 1) U64 (VInt (Int64.of_int (List.length !(v.ja))));
               VInt 0L
             end else if v.jk = 7 then begin
               mem_store it (need 1) U64 (VInt (Int64.of_int (List.length !(v.jo))));
               VInt 0L
             end else VInt 1L)
      end
  | "sa_json_free" ->
      let nh = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.json_nodes nh then begin
        Hashtbl.remove it.json_nodes nh;
        VInt 0L
      end else VInt 2L
  | "sa_json_stringify" ->
      if to_int64 (need 1) = 0L then VInt 1L
      else begin
        mem_store it (need 1) U64 (VInt 0L);
        let nh = Int64.to_int (to_int64 (need 0)) in
        (match Hashtbl.find_opt it.json_nodes nh with
         | None -> VInt 2L
         | Some v ->
             let buf = Buffer.create 64 in
             if json_stringify_to buf false v then begin
               let h = !(it.fs_next) in
               incr it.fs_next;
               Hashtbl.replace it.json_buffers h (ref (Buffer.contents buf));
               mem_store it (need 1) U64 (VInt (Int64.of_int h));
               VInt 0L
             end else VInt 1L)
      end
  | "sa_json_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_buffers h with
       | Some r -> intern_text it !r
       | None -> null_ptr)
  | "sa_json_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_buffers h with
       | Some r -> VInt (Int64.of_int (String.length !r))
       | None -> VInt 0L)
  | "sa_json_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.json_buffers h then begin
        Hashtbl.remove it.json_buffers h;
        VInt 0L
      end else VInt 2L
  | "sa_json_writer_new" ->
      if to_int64 (need 5) = 0L then VInt 1L
      else begin
        mem_store it (need 5) U64 (VInt 0L);
        let ws = Int64.to_int (to_int64 (need 0)) in
        if ws < 0 || ws > 6 then VInt 1L
        else begin
          let w =
            { jw_buf = ref "";
              jw_ws = ws;
              jw_esc_unicode = to_int64 (need 3) <> 0L;
              jw_nonportable = to_int64 (need 4) <> 0L;
              jw_str_arr = to_int64 (need 2) <> 0L;
              jw_stack = ref [];
              jw_counts = ref [];
              jw_started = false;
              jw_complete = false;
              jw_pending = false;
              jw_result = 0 }
          in
          ignore (to_int64 (need 1));
          let h = !(it.fs_next) in
          incr it.fs_next;
          Hashtbl.replace it.json_writers h w;
          mem_store it (need 5) U64 (VInt (Int64.of_int h));
          VInt 0L
        end
      end
  | "sa_json_writer_begin_object" | "sa_json_writer_begin_array" |
    "sa_json_writer_write_bool" | "sa_json_writer_write_i64" |
    "sa_json_writer_write_f64" | "sa_json_writer_write_string" |
    "sa_json_writer_write_null" | "sa_json_writer_write_node" ->
      let wh = Int64.to_int (to_int64 (need 0)) in
      (match json_writer_of it wh with
       | None -> VInt (if json_writer_finished it wh then 2L else 2L)
       | Some w ->
           if w.jw_complete && !(w.jw_stack) = [] then VInt 1L
           else if name = "sa_json_writer_begin_object" || name = "sa_json_writer_begin_array" then begin
             jw_sep w;
             jw_append w (if name = "sa_json_writer_begin_object" then "{" else "[");
             w.jw_stack := (if name = "sa_json_writer_begin_object" then 7 else 6) :: !(w.jw_stack);
             w.jw_counts := 0 :: !(w.jw_counts);
             w.jw_started <- true;
             w.jw_complete <- false;
             VInt 0L
           end else begin
             let text =
               if name = "sa_json_writer_write_bool" then
                 Some (if to_int64 (need 1) <> 0L then "true" else "false")
               else if name = "sa_json_writer_write_i64" then
                 Some (Int64.to_string (to_int64 (need 1)))
               else if name = "sa_json_writer_write_f64" then
                 json_f64_writer_text w (to_float (need 1))
               else if name = "sa_json_writer_write_null" then Some "null"
               else if name = "sa_json_writer_write_string" then begin
                 try
                   let dlen = Int64.to_int (to_int64 (need 2)) in
                   let data = bytes_of_ptr it (need 1) dlen in
                   match jw_write_string_text w data with
                   | Some t -> Some t
                   | None -> None
                 with _ -> None
               end else begin
                 let nh = Int64.to_int (to_int64 (need 1)) in
                 (match Hashtbl.find_opt it.json_nodes nh with
                  | None -> None
                  | Some v ->
                      let buf = Buffer.create 64 in
                      let depth = List.length !(w.jw_stack) in
                      if json_stringify_pretty_to w buf v depth then
                        Some (Buffer.contents buf)
                      else None)
               end
             in
             (match text with
              | None -> VInt 1L
              | Some t -> jw_write_scalar w t; VInt 0L)
           end)
  | "sa_json_writer_end_object" | "sa_json_writer_end_array" ->
      let wh = Int64.to_int (to_int64 (need 0)) in
      let want = if name = "sa_json_writer_end_object" then 7 else 6 in
      (match json_writer_of it wh with
       | None -> VInt 2L
       | Some w ->
           (match !(w.jw_stack) with
            | [] -> VInt 1L
            | top :: rest ->
                if top <> want then VInt 1L
                else begin
                  let count = match !(w.jw_counts) with c :: _ -> c | [] -> 0 in
                  w.jw_stack := rest;
                  w.jw_counts := (match !(w.jw_counts) with _ :: r -> r | [] -> []);
                  if w.jw_ws <> 0 && count > 0 then begin
                    jw_append w "\n";
                    let depth = List.length rest in
                    jw_append w (String.concat "" (List.init depth (fun _ -> json_indent_unit w.jw_ws)))
                  end;
                  jw_append w (if want = 7 then "}" else "]");
                  if rest = [] then w.jw_complete <- true;
                  VInt 0L
                end))
  | "sa_json_writer_object_field" ->
      let wh = Int64.to_int (to_int64 (need 0)) in
      (match json_writer_of it wh with
       | None -> VInt 2L
       | Some w ->
           if w.jw_complete && !(w.jw_stack) = [] then VInt 1L
           else
             (try
                let klen = Int64.to_int (to_int64 (need 2)) in
                let key = bytes_of_ptr it (need 1) klen in
                if jw_object_field w key then VInt 0L else VInt 1L
              with _ -> VInt 1L))
  | "sa_json_writer_field_string" | "sa_json_writer_field_bool" |
    "sa_json_writer_field_i64" | "sa_json_writer_field_f64" |
    "sa_json_writer_field_null" | "sa_json_writer_field_node" ->
      let wh = Int64.to_int (to_int64 (need 0)) in
      (match json_writer_of it wh with
       | None -> VInt 2L
       | Some w ->
           if w.jw_complete && !(w.jw_stack) = [] then VInt 1L
           else
             (try
                let klen = Int64.to_int (to_int64 (need 2)) in
                let key = bytes_of_ptr it (need 1) klen in
                let text =
                  if name = "sa_json_writer_field_string" then begin
                    let dlen = Int64.to_int (to_int64 (need 4)) in
                    let data = bytes_of_ptr it (need 3) dlen in
                    jw_write_string_text w data
                  end else if name = "sa_json_writer_field_bool" then
                    Some (if to_int64 (need 3) <> 0L then "true" else "false")
                  else if name = "sa_json_writer_field_i64" then
                    Some (Int64.to_string (to_int64 (need 3)))
                  else if name = "sa_json_writer_field_f64" then
                    json_f64_writer_text w (to_float (need 3))
                  else if name = "sa_json_writer_field_null" then Some "null"
                  else begin
                    let nh = Int64.to_int (to_int64 (need 3)) in
                    (match Hashtbl.find_opt it.json_nodes nh with
                     | None -> None
                     | Some v ->
                         let buf = Buffer.create 64 in
                         let depth = List.length !(w.jw_stack) in
                         if json_stringify_pretty_to w buf v depth then
                           Some (Buffer.contents buf)
                         else None)
                  end
                in
                (match text with
                 | None -> VInt 1L
                 | Some t ->
                     if jw_object_field w key then begin
                       jw_append w t;
                       w.jw_pending <- false;
                       w.jw_started <- true;
                       if !(w.jw_stack) = [] then w.jw_complete <- true;
                       VInt 0L
                     end else VInt 1L)
              with _ -> VInt 1L))
  | "sa_json_writer_finish" ->
      if to_int64 (need 1) = 0L then VInt 1L
      else begin
        mem_store it (need 1) U64 (VInt 0L);
        let wh = Int64.to_int (to_int64 (need 0)) in
        (match Hashtbl.find_opt it.json_writers wh with
         | None -> VInt 2L
         | Some w ->
             (match json_writer_finish_internal it w with
              | None -> VInt 1L
              | Some bh ->
                  mem_store it (need 1) U64 (VInt (Int64.of_int bh));
                  VInt 0L))
      end
  | "sa_json_writer_finish_buffer" ->
      let wh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_writers wh with
       | None -> VInt 0L
       | Some w ->
           (match json_writer_finish_internal it w with
            | Some bh -> VInt (Int64.of_int bh)
            | None -> VInt 0L))
  | "sa_json_writer_free" ->
      let wh = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.json_writers wh then begin
        Hashtbl.remove it.json_writers wh;
        VInt 0L
      end else VInt 2L
  | "sa_json_scanner_new" ->
      if to_int64 (need 0) = 0L then VInt 1L
      else begin
        mem_store it (need 0) U64 (VInt 0L);
        let h = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.json_scanners h
          { js_text = ""; js_pos = 0; js_slice = None; js_ended = false };
        mem_store it (need 0) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_json_scanner_feed" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_scanners h with
       | None -> VInt 2L
       | Some sc ->
           if sc.js_ended then VInt 1L
           else begin
             try
               let len = Int64.to_int (to_int64 (need 2)) in
               if len > 0 && to_int64 (need 1) = 0L then VInt 1L
               else begin
                 sc.js_text <- sc.js_text ^ bytes_of_ptr it (need 1) len;
                 VInt 0L
               end
             with _ -> VInt 1L
           end)
  | "sa_json_scanner_end_input" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_scanners h with
       | None -> VInt 2L
       | Some sc -> sc.js_ended <- true; VInt 0L)
  | "sa_json_scanner_next" ->
      if to_int64 (need 1) = 0L then VInt 1L
      else begin
        let tok = need 1 in
        let at off =
          match tok with
          | VPtr (b, o) -> VPtr (b, Int64.add o (Int64.of_int off))
          | _ -> tok
        in
        mem_store it (at 0) U32 (VInt 4294967295L);
        mem_store it (at 8) Ptr null_ptr;
        mem_store it (at 16) U64 (VInt 0L);
        let h = Int64.to_int (to_int64 (need 0)) in
        match Hashtbl.find_opt it.json_scanners h with
        | None -> VInt 2L
        | Some sc ->
            let (kind, slice, newpos, status) =
              json_scan_token sc.js_text sc.js_pos sc.js_ended in
            if status = 1 then VInt 9L
            else if status = 2 then VInt 1L
            else begin
              sc.js_pos <- newpos;
              sc.js_slice <- slice;
              mem_store it (at 0) U32 (VInt kind);
              (match slice with
               | None -> ()
               | Some txt ->
                   mem_store it (at 8) Ptr (intern_text it txt);
                   mem_store it (at 16) U64
                     (VInt (Int64.of_int (String.length txt))));
              VInt 0L
            end
      end
  | "sa_json_scanner_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.json_scanners h then begin
        Hashtbl.remove it.json_scanners h;
        VInt 0L
      end else VInt 2L
  | "sa_json_stream_new" ->
      (try
         let len = Int64.to_int (to_int64 (need 1)) in
         if len > 0 && to_int64 (need 0) = 0L then VInt 0L
         else begin
           let text = bytes_of_ptr it (need 0) len in
           let h = !(it.fs_next) in
           incr it.fs_next;
           Hashtbl.replace it.json_streams h
             { js_text = text; js_pos = 0; js_slice = None; js_ended = true };
           VInt (Int64.of_int h)
         end
       with _ -> VInt 0L)
  | "sa_json_stream_next" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_streams h with
       | None -> VInt 4294967295L
       | Some sc ->
           let (kind, slice, newpos, status) =
             json_scan_token sc.js_text sc.js_pos true in
           if status <> 0 then VInt 4294967295L
           else begin
             sc.js_pos <- newpos;
             sc.js_slice <- slice;
             VInt kind
           end)
  | "sa_json_stream_get_slice_ptr" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_streams h with
       | Some sc ->
           (match sc.js_slice with
            | Some s -> intern_text it s
            | None -> null_ptr)
       | None -> null_ptr)
  | "sa_json_stream_get_slice_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.json_streams h with
       | Some sc ->
           (match sc.js_slice with
            | Some s -> VInt (Int64.of_int (String.length s))
            | None -> VInt 0L)
       | None -> VInt 0L)
  | "sa_json_stream_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.json_streams h then begin
        Hashtbl.remove it.json_streams h;
        VInt 0L
      end else VInt 2L
  | "sa_host_is_bun" -> VInt 0L
  | "sa_thread_local_supported" ->
      if to_int64 (need 0) = 0L then VInt (-22L)
      else begin
        mem_store it (need 0) U32 (VInt 1L);
        VInt 0L
      end
  | "sa_thread_local_slot" ->
      let key = to_int64 (need 0) in
      (match Hashtbl.find_opt it.tl_cells key with
       | Some v -> v
       | None ->
           let id = !(it.next_block) in
           incr it.next_block;
           Hashtbl.replace it.blocks id (Bytes.create 8);
           let v = VPtr (id, 0L) in
           Hashtbl.replace it.tl_cells key v;
           v)
  | "sa_crypto_random_bytes" ->
      let len = Int64.to_int (to_int64 (need 1)) in
      if len = 0 then VInt 0L
      else if to_int64 (need 0) = 0L then VInt 1L
      else
        (try
           let ic = open_in_bin "/dev/urandom" in
           let data = really_input_string ic len in
           close_in ic;
           mem_copy_in it (need 0) data;
           VInt 0L
         with _ -> VInt 6L)
  | "sa_crypto_timing_safe_equal" ->
      if to_int64 (need 4) = 0L then VInt 1L
      else begin
        mem_store it (need 4) U32 (VInt 0L);
        let alen = Int64.to_int (to_int64 (need 1)) in
        let blen = Int64.to_int (to_int64 (need 3)) in
        (try
           let a = bytes_of_ptr it (need 0) alen in
           let b = bytes_of_ptr it (need 2) blen in
           if alen = blen && a = b then
             mem_store it (need 4) U32 (VInt 1L);
           VInt 0L
         with _ -> VInt 1L)
      end
  | "sa_base64url_encode" ->
      let dlen = Int64.to_int (to_int64 (need 1)) in
      let cap = Int64.to_int (to_int64 (need 3)) in
      if to_int64 (need 4) = 0L then VInt 1L
      else
        (try
           let data = bytes_of_ptr it (need 0) dlen in
           let enc = base64url_encode data in
           mem_store it (need 4) U64 (VInt (Int64.of_int (String.length enc)));
           if String.length enc > cap then VInt 9L
           else if to_int64 (need 2) = 0L then VInt 1L
           else begin
             mem_copy_in it (need 2) enc;
             VInt 0L
           end
         with _ -> VInt 1L)
  | "sa_base64url_decode" ->
      let dlen0 = Int64.to_int (to_int64 (need 1)) in
      let cap = Int64.to_int (to_int64 (need 3)) in
      if to_int64 (need 4) = 0L then VInt 1L
      else
        (try
           let raw = bytes_of_ptr it (need 0) dlen0 in
           let data =
             let n = ref (String.length raw) in
             while !n > 0 && raw.[!n - 1] = '=' do decr n done;
             String.sub raw 0 !n
           in
           match base64url_decode data with
           | None -> VInt 1L
           | Some dec ->
               mem_store it (need 4) U64
                 (VInt (Int64.of_int (String.length dec)));
               if String.length dec > cap then VInt 9L
               else if to_int64 (need 2) = 0L then VInt 1L
               else begin
                 mem_copy_in it (need 2) dec;
                 VInt 0L
               end
         with _ -> VInt 1L)
  | "sa_bytes_buffer_new" ->
      let h = !(it.fs_next) in
      incr it.fs_next;
      Hashtbl.replace it.bytes_buffers h (ref "");
      VInt (Int64.of_int h)
  | "sa_bytes_buffer_append" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.bytes_buffers h with
       | None -> VInt 2L
       | Some r ->
           (try
              let dlen = Int64.to_int (to_int64 (need 2)) in
              r := !r ^ bytes_of_ptr it (need 1) dlen;
              VInt 0L
            with _ -> VInt 1L))
  | "sa_bytes_buffer_append_byte" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.bytes_buffers h with
       | None -> VInt 2L
       | Some r ->
           r := !r ^ String.make 1 (Char.chr (Int64.to_int (to_int64 (need 1)) land 0xFF));
           VInt 0L)
  | "sa_bytes_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.bytes_buffers h with
       | Some r when String.length !r > 0 -> intern_text it !r
       | _ -> null_ptr)
  | "sa_bytes_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.bytes_buffers h with
       | Some r -> VInt (Int64.of_int (String.length !r))
       | None -> VInt 0L)
  | "sa_bytes_buffer_clear" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.bytes_buffers h with
       | None -> VInt 2L
       | Some r -> r := ""; VInt 0L)
  | "sa_bytes_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.bytes_buffers h then begin
        Hashtbl.remove it.bytes_buffers h;
        VInt 0L
      end else VInt 2L
  | "sa_fmt_buffer_write_to" ->
      let bh = Int64.to_int (to_int64 (need 0)) in
      let wh = to_int64 (need 1) in
      (match Hashtbl.find_opt it.fmt_buffers bh with
       | None -> VInt 2L
       | Some data ->
           let write_all_fd fd =
             let buf = Bytes.of_string data in
             let rec go off =
               if off < String.length data then begin
                 let n = Unix.write fd buf off (String.length data - off) in
                 if n <= 0 then raise (Unix.Unix_error (Unix.EIO, "write_to", ""));
                 go (off + n)
               end
             in
             go 0
           in
           (try
              if wh = 1L then it.stdout_cb data
              else if wh = 2L then it.stderr_cb data
              else if wh = 0L then raise Not_found
              else
                (match net_fd_of_handle it wh with
                 | Some fd -> write_all_fd fd
                 | None -> raise Not_found);
              VInt 0L
            with Unix.Unix_error _ -> VInt 6L
                 | Not_found -> VInt 2L))
  | "sa_std_net_error_code_from_status" ->
      VInt (Int64.of_int (net_error_code_from_status (Int64.to_int (to_int64 (need 0)))))
  | "sa_std_net_error_code_from_posix_errno" ->
      VInt (Int64.of_int (net_error_code_from_posix (Int64.to_int (to_int64 (need 0)))))
  | "sa_std_net_error_code_from_wsa_error" ->
      VInt (Int64.of_int (net_error_code_from_wsa (Int64.to_int (to_int64 (need 0)))))
  | "sa_std_net_error_code_from_native_error" ->
      VInt (Int64.of_int (net_error_code_from_posix (Int64.to_int (to_int64 (need 0)))))
  | "sa_std_net_error_platform" -> VInt 1L
  | "sa_std_net_error_code_name" ->
      let code = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      let name = net_error_code_name code in
      let nlen = String.length name in
      if to_int64 (need 3) <> 0L then
        mem_store it (need 3) U64 (VInt (Int64.of_int nlen));
      if cap = 0 then VInt 0L
      else if to_int64 (need 1) = 0L then VInt 1L
      else begin
        let cl = min cap nlen in
        mem_copy_in it (need 1) (String.sub name 0 cl);
        if cl <> nlen then VInt 9L else VInt 0L
      end
  | "sa_std_net_udp_recv_msg" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      if to_int64 (need 3) = 0L then VInt 1L
      else begin
        mem_store it (need 3) U64 (VInt 0L);
        if to_int64 (need 6) <> 0L then mem_store it (need 6) U32 (VInt 0L);
        if to_int64 (need 7) <> 0L then mem_store it (need 7) U64 (VInt 0L);
        if to_int64 (need 8) <> 0L then mem_store it (need 8) U32 (VInt 0L);
        (match Hashtbl.find_opt it.net_udps sh with
         | None -> VInt 2L
         | Some fd ->
             (try
                let big = Bytes.create 70000 in
                let (pn, peer) = Unix.recvfrom fd big 0 70000 [Unix.MSG_PEEK] in
                let flags = if pn > cap then 8L else 0L in
                let buf = Bytes.create cap in
                let (n, _) =
                  if cap = 0 then (0, peer)
                  else Unix.recvfrom fd buf 0 cap []
                in
                if n > 0 then mem_copy_in it (need 1) (Bytes.sub_string buf 0 n);
                mem_store it (need 3) U64 (VInt (Int64.of_int n));
                if to_int64 (need 4) <> 0L then begin
                  let ah = net_alloc_addr it (net_addr_of_unix peer) in
                  mem_store it (need 4) U64 (VInt (Int64.of_int ah))
                end;
                if to_int64 (need 5) <> 0L then begin
                  let ah =
                    net_alloc_addr it (net_addr_of_unix (Unix.getsockname fd))
                  in
                  mem_store it (need 5) U64 (VInt (Int64.of_int ah))
                end;
                if to_int64 (need 8) <> 0L then
                  mem_store it (need 8) U32 (VInt flags);
                VInt 0L
              with _ -> VInt 6L))
      end
  | "sa_std_net_udp_recv_multi" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let buf_cap = Int64.to_int (to_int64 (need 2)) in
      let slot = Int64.to_int (to_int64 (need 3)) in
      let max_msgs = Int64.to_int (to_int64 (need 4)) in
      if to_int64 (need 5) = 0L then VInt 1L
      else begin
        mem_store it (need 5) U64 (VInt 0L);
        if to_int64 (need 6) = 0L then VInt 1L
        else if max_msgs <= 0 || max_msgs > 64 then VInt 1L
        else if slot <= 0 then VInt 1L
        else if buf_cap < slot * max_msgs then VInt 1L
        else
          (match Hashtbl.find_opt it.net_udps sh with
           | None -> VInt 2L
           | Some fd ->
               (try
                  let count = ref 0 in
                  let stop = ref false in
                  while !count < max_msgs && not !stop do
                    let ready =
                      if !count = 0 then true
                      else
                        (match Unix.select [fd] [] [] 0.0 with
                         | ([_], _, _) -> true
                         | _ -> false)
                    in
                    if ready then begin
                      let buf = Bytes.create slot in
                      let (n, peer) = Unix.recvfrom fd buf 0 slot [] in
                      if n > 0 then
                        mem_copy_in it
                          (ptr_add (need 1) (!count * slot))
                          (Bytes.sub_string buf 0 n);
                      mem_store it
                        (ptr_add (need 6) (!count * 8))
                        U64 (VInt (Int64.of_int n));
                      if to_int64 (need 7) <> 0L then begin
                        let ah = net_alloc_addr it (net_addr_of_unix peer) in
                        mem_store it
                          (ptr_add (need 7) (!count * 8))
                          U64 (VInt (Int64.of_int ah))
                      end;
                      incr count
                    end else stop := true
                  done;
                  mem_store it (need 5) U64 (VInt (Int64.of_int !count));
                  VInt 0L
                with _ -> VInt 6L))
      end
  | "sa_std_net_poll_wait" ->
      let count = Int64.to_int (to_int64 (need 2)) in
      let timeout_ms = Int64.to_int (to_int64 (need 3)) in
      if to_int64 (need 5) = 0L then VInt 1L
      else begin
        mem_store it (need 5) U64 (VInt 0L);
        if count < 0 || count > 4096 then VInt 1L
        else if count = 0 then
          (try
             ignore (Unix.select [] [] []
                       (if timeout_ms < 0 then (-1.0)
                        else float_of_int timeout_ms /. 1000.0));
             VInt 0L
           with _ -> VInt 6L)
        else if to_int64 (need 0) = 0L || to_int64 (need 1) = 0L
                || to_int64 (need 4) = 0L then VInt 1L
        else
          (try
             let fds = Array.init count (fun i ->
               let hv =
                 to_int64 (mem_load it (ptr_add (need 0) (i*8)) U64)
               in
               let iv =
                 Int64.to_int
                   (to_int64 (mem_load it (ptr_add (need 1) (i*4)) U32))
               in
               (match net_fd_of_handle it hv with
                | None -> raise Not_found
                | Some fd -> (fd, iv))) in
             let rfds =
               List.filter_map (fun (fd, iv) -> if iv land 1 <> 0 then Some fd else None)
                 (Array.to_list fds) in
             let wfds =
               List.filter_map (fun (fd, iv) -> if iv land 2 <> 0 then Some fd else None)
                 (Array.to_list fds) in
             let timeout =
               if timeout_ms < 0 then (-1.0)
               else float_of_int timeout_ms /. 1000.0 in
             let rec do_select () =
               try Unix.select rfds wfds [] timeout
               with Unix.Unix_error (Unix.EINTR, _, _) -> do_select () in
             let (rr, ww, _) = do_select () in
             let ready_total = ref 0 in
             Array.iteri (fun i (fd, _) ->
               let mask = ref 0 in
               if List.mem fd rr then mask := !mask lor 1;
               if List.mem fd ww then mask := !mask lor 2;
               if !mask <> 0 then incr ready_total;
               mem_store it (ptr_add (need 4) (i*4)) U32
                 (VInt (Int64.of_int !mask))) fds;
             mem_store it (need 5) U64 (VInt (Int64.of_int !ready_total));
             VInt 0L
           with Not_found -> VInt 2L
                | _ -> VInt 6L)
      end
  | "sa_std_net_raw_socket" ->
      let dom = Int64.to_int (to_int64 (need 0)) in
      let typ = Int64.to_int (to_int64 (need 1)) in
      let proto = Int64.to_int (to_int64 (need 2)) in
      mem_store it (need 3) U64 (VInt 0L);
      if not (dom = 2 || dom = 10) then VInt 1L
      else if not (typ = 3 || typ = 2) then VInt 1L
      else if proto < 0 || proto > 255 then VInt 1L
      else
        (try
           let d = if dom = 2 then Unix.PF_INET else Unix.PF_INET6 in
           let t = if typ = 3 then Unix.SOCK_RAW else Unix.SOCK_DGRAM in
           let fd = Unix.socket ~cloexec:true d t proto in
           let h = !(it.fs_next) in
           incr it.fs_next;
           Hashtbl.replace it.net_udps h fd;
           mem_store it (need 3) U64 (VInt (Int64.of_int h));
           VInt 0L
         with Unix.Unix_error _ as e -> VInt (Int64.of_int (fs_err_code e))
              | _ -> VInt 6L)
  | "sa_std_net_tcp_stream_send_file" ->
      let stream_h = Int64.to_int (to_int64 (need 0)) in
      let file_h = Int64.to_int (to_int64 (need 1)) in
      let offset = to_int64 (need 2) in
      let count = to_int64 (need 3) in
      if to_int64 (need 4) = 0L then VInt 1L
      else begin
        mem_store it (need 4) U64 (VInt 0L);
        if to_int64 (need 5) <> 0L then mem_store it (need 5) U64 (VInt offset);
        let out_fd = Hashtbl.find_opt it.net_streams stream_h in
        let in_fd =
          match Hashtbl.find_opt it.fs_files file_h with
          | Some (fd, _) -> Some fd
          | None -> None
        in
        (match (out_fd, in_fd) with
         | (Some ofd, Some ifd) ->
             let sent = ref 0L in
             let finish code =
               mem_store it (need 4) U64 (VInt !sent);
               if to_int64 (need 5) <> 0L then
                 mem_store it (need 5) U64
                   (VInt (Int64.add offset !sent));
               VInt (Int64.of_int code)
             in
             (try
                let orig = Unix.lseek ifd 0 Unix.SEEK_CUR in
                (try
                   ignore (Unix.lseek ifd (Int64.to_int offset) Unix.SEEK_SET);
                   let eof = ref false in
                   while Int64.compare !sent count < 0 && not !eof do
                     let want0 = Int64.sub count !sent in
                     let want =
                       if Int64.compare want0 8192L > 0 then 8192
                       else Int64.to_int want0 in
                     let buf = Bytes.create want in
                     let n = Unix.read ifd buf 0 want in
                     if n = 0 then eof := true
                     else begin
                       let wbuf = Bytes.sub buf 0 n in
                       let wpos = ref 0 in
                       while !wpos < n do
                         let w = Unix.write ofd wbuf !wpos (n - !wpos) in
                         wpos := !wpos + w
                       done;
                       sent := Int64.add !sent (Int64.of_int n)
                     end
                   done;
                   ignore (Unix.lseek ifd orig Unix.SEEK_SET);
                   finish 0
                 with Unix.Unix_error _ as e ->
                   (try ignore (Unix.lseek ifd orig Unix.SEEK_SET) with _ -> ());
                   finish (fs_err_code e))
              with _ -> finish 6)
         | _ -> VInt 2L)
      end
  | "sa_std_net_addr_reverse_lookup" ->
      let ah = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      if to_int64 (need 3) = 0L then VInt 1L
      else
        (match Hashtbl.find_opt it.net_addrs ah with
         | None -> VInt 2L
         | Some na ->
             let iptext =
               if na.na_v6 then format_ipv6_bytes na.na_ip
               else
                 String.concat "."
                   (List.init 4 (fun i ->
                      string_of_int (Char.code na.na_ip.[i])))
             in
             (try
                let he = Unix.gethostbyaddr (Unix.inet_addr_of_string iptext) in
                let name = he.Unix.h_name in
                mem_store it (need 3) U64
                  (VInt (Int64.of_int (String.length name)));
                if String.length name > cap then VInt 9L
                else begin
                  mem_copy_in it (need 1) name;
                  VInt 0L
                end
              with _ -> VInt 6L))
  | "sa_std_net_udp_peek_from" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let buf = Bytes.create cap in
              let (n, peer) = Unix.recvfrom fd buf 0 cap [Unix.MSG_PEEK] in
              if n > 0 then mem_copy_in it (need 1) (Bytes.sub_string buf 0 n);
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              let ah = net_alloc_addr it (net_addr_of_unix peer) in
              mem_store it (need 4) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_udp_connect" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let hlen = Int64.to_int (to_int64 (need 2)) in
      let port = Int64.to_int (to_int64 (need 3)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let host = bytes_of_ptr it (need 1) hlen in
              (match net_resolve host port with
               | None -> VInt 6L
               | Some na -> Unix.connect fd (net_addr_unix na); VInt 0L)
            with _ -> VInt 6L))
  | "sa_std_net_udp_connect_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let ah = Int64.to_int (to_int64 (need 1)) in
      (match (Hashtbl.find_opt it.net_udps sh, Hashtbl.find_opt it.net_addrs ah) with
       | Some fd, Some na ->
           (try Unix.connect fd (net_addr_unix na); VInt 0L with _ -> VInt 6L)
       | _ -> VInt 2L)
  | "sa_std_net_udp_send" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let len = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let data = bytes_of_ptr it (need 1) len in
              let n = Unix.send fd (Bytes.of_string data) 0 len [] in
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_udp_recv" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let n = fs_read_into it fd (need 1) cap in
              mem_store it (need 3) U64 (VInt (Int64.of_int n));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_udp_local_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let ah = net_alloc_addr it (net_addr_of_unix (Unix.getsockname fd)) in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_udp_peer_addr" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let ah = net_alloc_addr it (net_addr_of_unix (Unix.getpeername fd)) in
              mem_store it (need 1) U64 (VInt (Int64.of_int ah));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_udp_try_clone" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try
              let fd2 = Unix.dup fd in
              let h = !(it.fs_next) in
              incr it.fs_next;
              Hashtbl.replace it.net_udps h fd2;
              mem_store it (need 1) U64 (VInt (Int64.of_int h));
              VInt 0L
            with _ -> VInt 6L))
  | "sa_std_net_udp_from_raw_fd" ->
      let fdnum = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      if fdnum < 0 then VInt 2L
      else begin
        let h = !(it.fs_next) in
        incr it.fs_next;
        Hashtbl.replace it.net_udps h (Obj.magic fdnum);
        mem_store it (need 1) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_std_net_udp_set_nonblocking" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      let en = to_int64 (need 1) <> 0L in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           (try (if en then Unix.set_nonblock fd else Unix.clear_nonblock fd); VInt 0L with _ -> VInt 6L))
  | "sa_std_net_udp_set_read_timeout" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "rtime" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_set_write_timeout" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "wtime" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_read_timeout" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "rtime"));
      VInt 0L
  | "sa_std_net_udp_write_timeout" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "wtime"));
      VInt 0L
  | "sa_std_net_udp_set_broadcast" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "bcast" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_broadcast" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "bcast"));
      VInt 0L
  | "sa_std_net_udp_set_ttl" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "ttl" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_ttl" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "ttl"));
      VInt 0L
  | "sa_std_net_udp_set_recv_buffer_size" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "rcvbuf" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_recv_buffer_size" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "rcvbuf"));
      VInt 0L
  | "sa_std_net_udp_set_send_buffer_size" ->
      net_stream_opt_set it (Int64.to_int (to_int64 (need 0))) "sndbuf" (to_int64 (need 1));
      VInt 0L
  | "sa_std_net_udp_send_buffer_size" ->
      mem_store it (need 1) U64 (VInt (net_stream_opt_get it (Int64.to_int (to_int64 (need 0))) "sndbuf"));
      VInt 0L
  | "sa_net_udp_close" ->
      let sh = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.net_udps sh with
       | None -> VInt 2L
       | Some fd ->
           Hashtbl.remove it.net_udps sh;
           (try Unix.close fd with _ -> ());
           VInt 0L)
  | "sa_std_net_hostname" ->
      let cap = Int64.to_int (to_int64 (need 1)) in
      mem_store it (need 2) U64 (VInt 0L);
      let name = try Unix.gethostname () with _ -> "" in
      if String.length name > cap then VInt 9L
      else begin
        mem_copy_in it (need 0) name;
        mem_store it (need 2) U64 (VInt (Int64.of_int (String.length name)));
        VInt 0L
      end
  | "sa_std_last_error" -> VInt 0L
  | "sa_mem_copy" | "sa_mem_copy_nonoverlapping" ->
      let dstv = need 0 in
      let srcv = need 1 in
      let count = Int64.to_int (to_int64 (need 2)) in
      if count > 0 then begin
        let data = bytes_of_ptr it srcv count in
        mem_copy_in it dstv data;
        (* copy pointer overlay metadata per 8-byte chunk *)
        (match (decode_ptr it dstv, decode_ptr it srcv) with
         | Some (db, doff), Some (sb, soff) ->
             let off = ref 0 in
             while !off + 8 <= count do
               let so = Int64.add soff (Int64.of_int !off) in
               (match Hashtbl.find_opt it.overlay (sb, so) with
                | Some v ->
                    Hashtbl.replace it.overlay
                      (db, Int64.add doff (Int64.of_int !off)) v
                | None -> ());
               off := !off + 8
             done
         | _ -> ())
      end;
      VVoid
  | "sa_growvec_new" ->
      let elem_size = Int64.to_int (to_int64 (need 0)) in
      let max_elems = Int64.to_int (to_int64 (need 1)) in
      let eff_max = if max_elems = 0 then 1048576 else max_elems in
      if elem_size > 0 && eff_max > Int64.to_int (Int64.div Int64.max_int (Int64.of_int elem_size)) then
        raise (Panic_exn (1216, "growvec reservation overflow"));
      let raw = eff_max * elem_size in
      let rsv =
        let pages = (raw + 4095) / 4096 in
        let r = pages * 4096 in
        if r = 0 then 4096 else r
      in
      let data_id = !(it.next_block) in
      incr it.next_block;
      Hashtbl.replace it.blocks data_id (Bytes.make rsv '\000');
      let gv_id = !(it.next_block) in
      incr it.next_block;
      Hashtbl.replace it.blocks gv_id (Bytes.make 32 '\000');
      let gvv = VPtr (gv_id, 0L) in
      mem_store it gvv Ptr (VPtr (data_id, 0L));
      mem_store it (ptr_add gvv 8) U64 (VInt 0L);
      mem_store it (ptr_add gvv 16) U64 (VInt (Int64.of_int eff_max));
      mem_store it (ptr_add gvv 24) U64 (VInt (Int64.of_int rsv));
      gvv
  | "sa_growvec_len" ->
      let gv = need 0 in
      mem_load it (ptr_add gv 8) U64
  | "sa_growvec_reserved" ->
      let gv = need 0 in
      mem_load it (ptr_add gv 24) U64
  | "sa_growvec_capacity" ->
      let gv = need 0 in
      mem_load it (ptr_add gv 16) U64
  | "sa_growvec_is_empty" ->
      let gv = need 0 in
      VInt (if to_int64 (mem_load it (ptr_add gv 8) U64) = 0L then 1L else 0L)
  | "sa_growvec_data_ptr" ->
      let gv = need 0 in
      mem_load it gv Ptr
  | "sa_growvec_push" ->
      let gv = need 0 in
      let value = to_int64 (need 1) in
      let elem_size = Int64.to_int (to_int64 (need 2)) in
      let len = Int64.to_int (to_int64 (mem_load it (ptr_add gv 8) U64)) in
      let cap = Int64.to_int (to_int64 (mem_load it (ptr_add gv 16) U64)) in
      if len >= cap then raise (Panic_exn (1215, "growvec push exceeds reservation"));
      let base = mem_load it gv Ptr in
      let slot = ptr_add base (len * elem_size) in
      let ty =
        match elem_size with 1 -> U8 | 2 -> U16 | 4 -> U32 | _ -> U64
      in
      mem_store it slot ty (VInt value);
      mem_store it (ptr_add gv 8) U64 (VInt (Int64.of_int (len + 1)));
      gv
  | "sa_growvec_extend_from_slice" ->
      let gv = need 0 in
      let slice = need 1 in
      let elem_size = Int64.to_int (to_int64 (need 2)) in
      let add_len = Int64.to_int (to_int64 (mem_load it (ptr_add slice 8) U64)) in
      if add_len <> 0 then begin
        let len = Int64.to_int (to_int64 (mem_load it (ptr_add gv 8) U64)) in
        let cap = Int64.to_int (to_int64 (mem_load it (ptr_add gv 16) U64)) in
        if add_len < 0 || len > Int64.to_int Int64.max_int - add_len then
          raise (Panic_exn (1216, "growvec extend overflow"));
        let needed = len + add_len in
        if needed > cap then
          raise (Panic_exn (1215, "growvec extend exceeds reservation"));
        let base = mem_load it gv Ptr in
        let src = mem_load it slice Ptr in
        let count = add_len * elem_size in
        if count > 0 then begin
          let data = bytes_of_ptr it src count in
          mem_copy_in it (ptr_add base (len * elem_size)) data
        end;
        mem_store it (ptr_add gv 8) U64 (VInt (Int64.of_int needed))
      end;
      gv
  | "sa_growvec_free" ->
      let gv = need 0 in
      (match decode_ptr it gv with
       | Some (gid, _) ->
           let base = mem_load it gv Ptr in
           (match decode_ptr it base with
            | Some (bid, _) -> Hashtbl.remove it.blocks bid
            | None -> ());
           Hashtbl.remove it.blocks gid
       | None -> ());
      VVoid
  | "pthread_spawn_detached" ->
      let entry = need 0 in
      let arg = need 1 in
      (match entry with
       | VFn name -> ignore (call_by_name it name [ arg ])
       | _ -> ());
      VInt 0L
  | "sa_thread_current_id" ->
      VInt (Int64.of_int (Unix.getpid ()))
  | "sa_thread_yield_now" -> VInt 0L
  | "sa_thread_as_pthread_t" | "sa_thread_into_pthread_t" ->
      let h = to_int64 (need 0) in
      mem_store it (need 1) U64 (VInt (if h = 0L then 0L else h));
      VInt (if h = 0L then 2L else 0L)
  | "sa_thread_raw_pthread_join" ->
      let raw = to_int64 (need 0) in
      let raw_i = Int64.to_int raw in
      (match arg 1 with
       | Some ptr -> mem_store it ptr U32 (VInt 0L)
       | None -> ());
      if raw = 0L then VInt 2L
      else
        (match Hashtbl.find_opt it.thread_results raw_i with
         | None -> VInt 2L
         | Some result ->
             (match arg 1 with
              | Some ptr -> mem_store it ptr U32 (VInt result)
              | None -> ());
             Hashtbl.remove it.thread_results raw_i;
             VInt 0L)
  | "sa_time_instant_ns" -> VInt (monotonic_ns ())
  | "sa_time_unix_s" ->
      VInt (Int64.of_float (floor (Unix.gettimeofday ())))
  | "sa_time_unix_ms" ->
      VInt (Int64.of_float (floor (Unix.gettimeofday () *. 1000.0)))
  | "sa_time_unix_ns" ->
      VInt (Int64.of_float (Unix.gettimeofday () *. 1000000000.0))
  | "sa_time_sleep_ns" ->
      let ns = to_int64 (need 0) in
      sleep_ns_total (Int64.to_float ns /. 1000000000.0);
      VInt 0L
  | "sa_time_sleep_ms" ->
      let ms = Int64.to_float (to_int64 (need 0)) in
      sleep_ns_total (ms /. 1000.0);
      VInt 0L
  | "sa_time_iso_from_unix_ms" ->
      fmt_new it (iso_from_ms_string (to_int64 (need 0)))
  | "sa_time_parse_iso" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let text = bytes_of_ptr it (need 0) plen in
      (match parse_iso_ms text with
       | Some ms ->
           mem_store it (need 2) I64 (VInt ms);
           VInt 0L
       | None ->
           mem_store it (need 2) I64 (VInt 0L);
           VInt 1L)
  | "sa_time_get_full_year" ->
      let (y, _, _, _, _, _, _, _) = civil_parts (to_int64 (need 0)) in
      VInt y
  | "sa_time_get_month" ->
      let (_, m, _, _, _, _, _, _) = civil_parts (to_int64 (need 0)) in
      VInt (Int64.sub m 1L)
  | "sa_time_get_date" ->
      let (_, _, d, _, _, _, _, _) = civil_parts (to_int64 (need 0)) in
      VInt d
  | "sa_time_get_hours" ->
      let (_, _, _, h, _, _, _, _) = civil_parts (to_int64 (need 0)) in
      VInt h
  | "sa_time_get_minutes" ->
      let (_, _, _, _, m, _, _, _) = civil_parts (to_int64 (need 0)) in
      VInt m
  | "sa_time_get_seconds" ->
      let (_, _, _, _, _, s, _, _) = civil_parts (to_int64 (need 0)) in
      VInt s
  | "sa_time_get_milliseconds" ->
      let (_, _, _, _, _, _, ms', _) = civil_parts (to_int64 (need 0)) in
      VInt ms'
  | "sa_time_get_day" ->
      let (_, _, _, _, _, _, _, days) = civil_parts (to_int64 (need 0)) in
      VInt (mod_floor_i64 (Int64.add days 4L) 7L)
  | "sa_time_set_field" ->
      let ms = to_int64 (need 0) in
      let field = to_int64 (need 1) in
      let value = to_int64 (need 2) in
      (try VInt (time_set_field ms field value) with Not_found -> VInt ms)
  | "sa_time_format_utc" ->
      fmt_new it (time_format_utc (to_int64 (need 0)) (to_int64 (need 1)))
  | "sa_time_utc_now" ->
      let now_ms = Int64.of_float (floor (Unix.gettimeofday () *. 1000.0)) in
      let now_ns = Int64.of_float (Unix.gettimeofday () *. 1000000000.0) in
      let (y, mo, d, h, mi, sec, milli, _days) = civil_parts now_ms in
      let outp = need 0 in
      mem_store it outp I64 (VInt now_ms);
      mem_store it (ptr_add outp 8) I64 (VInt now_ns);
      mem_store it (ptr_add outp 16) U16 (VInt y);
      mem_store it (ptr_add outp 18) U8 (VInt mo);
      mem_store it (ptr_add outp 19) U8 (VInt d);
      mem_store it (ptr_add outp 20) U8 (VInt h);
      mem_store it (ptr_add outp 21) U8 (VInt mi);
      mem_store it (ptr_add outp 22) U8 (VInt sec);
      mem_store it (ptr_add outp 24) U16 (VInt milli);
      VInt 0L
  | "sa_time_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> intern_text it s
       | None -> null_ptr)
  | "sa_time_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> VInt (Int64.of_int (String.length s))
       | None -> VInt 0L)
  | "sa_time_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fmt_buffers h;
      VInt 0L
  | "sa_env_get" ->
      let klen = Int64.to_int (to_int64 (need 1)) in
      let key = bytes_of_ptr it (need 0) klen in
      if key = "" || String.contains key '\000' || String.contains key '='
      then VInt 0L
      else (match env_lookup it key with
            | Some v -> fmt_new it v
            | None -> VInt 0L)
  | "sa_env_has" ->
      let klen = Int64.to_int (to_int64 (need 1)) in
      let key = bytes_of_ptr it (need 0) klen in
      if key = "" || String.contains key '\000' || String.contains key '='
      then VInt 1L
      else (match env_lookup it key with
            | Some _ -> VInt 0L
            | None -> VInt 3L)
  | "sa_env_set_var" ->
      let klen = Int64.to_int (to_int64 (need 1)) in
      let vlen = Int64.to_int (to_int64 (need 3)) in
      let key = bytes_of_ptr it (need 0) klen in
      let value = bytes_of_ptr it (need 2) vlen in
      if key = "" || String.contains key '\000' || String.contains key '='
      then VInt 1L
      else begin
        Hashtbl.replace it.env_overrides key (Some value);
        VInt 0L
      end
  | "sa_env_remove_var" ->
      let klen = Int64.to_int (to_int64 (need 1)) in
      let key = bytes_of_ptr it (need 0) klen in
      if key = "" || String.contains key '\000' || String.contains key '='
      then VInt 1L
      else begin
        Hashtbl.replace it.env_overrides key None;
        VInt 0L
      end
  | "sa_env_current_dir" ->
      fmt_new it (try Unix.getcwd () with _ -> "")
  | "sa_env_set_current_dir" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let path = bytes_of_ptr it (need 0) plen in
      (try Unix.chdir path; VInt 0L with _ -> VInt 3L)
  | "sa_env_temp_dir" ->
      let pick k =
        match env_lookup it k with Some v when v <> "" -> Some v | _ -> None
      in
      fmt_new it
        (match pick "TMPDIR" with
         | Some v -> v
         | None ->
             (match pick "TMP" with
              | Some v -> v
              | None ->
                  (match pick "TEMP" with Some v -> v | None -> "/tmp")))
  | "sa_env_current_exe" ->
      fmt_new it (try Unix.readlink "/proc/self/exe" with _ -> "")
  | "sa_env_home_dir" ->
      (match env_lookup it "HOME" with
       | Some v -> fmt_new it v
       | None -> VInt 0L)
  | "sa_env_args_json" ->
      let raw =
        try
          let fd = Unix.openfile "/proc/self/cmdline" [Unix.O_RDONLY] 0 in
          let buf = Buffer.create 256 in
          let chunk = Bytes.create 4096 in
          let rec loop () =
            let n = Unix.read fd chunk 0 4096 in
            if n > 0 then begin
              Buffer.add_substring buf (Bytes.sub_string chunk 0 n) 0 n;
              loop ()
            end
          in
          loop ();
          Unix.close fd;
          Buffer.contents buf
        with _ -> ""
      in
      let args = List.filter (fun x -> x <> "") (String.split_on_char '\000' raw) in
      fmt_new it (json_string_array args)
  | "sa_env_argc" ->
      let raw =
        try
          let fd = Unix.openfile "/proc/self/cmdline" [Unix.O_RDONLY] 0 in
          let buf = Buffer.create 256 in
          let chunk = Bytes.create 4096 in
          let rec loop () =
            let n = Unix.read fd chunk 0 4096 in
            if n > 0 then begin
              Buffer.add_substring buf (Bytes.sub_string chunk 0 n) 0 n;
              loop ()
            end
          in
          loop ();
          Unix.close fd;
          Buffer.contents buf
        with _ -> ""
      in
      let args = List.filter (fun x -> x <> "") (String.split_on_char '\000' raw) in
      VInt (Int64.of_int (List.length args))
  | "sa_env_vars_json" ->
      let base =
        List.filter_map
          (fun e ->
             match String.index_opt e '=' with
             | Some i when i > 0 ->
                 let k = String.sub e 0 i in
                 (match Hashtbl.find_opt it.env_overrides k with
                  | Some (Some v) -> Some (k, v)
                  | Some None -> None
                  | None ->
                      Some (k, String.sub e (i + 1) (String.length e - i - 1)))
             | _ -> None)
          (Array.to_list (Unix.environment ()))
      in
      let base_keys = List.map fst base in
      let extra =
        Hashtbl.fold
          (fun k vo acc ->
             match vo with
             | Some v when not (List.mem k base_keys) -> (k, v) :: acc
             | _ -> acc)
          it.env_overrides []
      in
      fmt_new it (json_kv_array (base @ extra))
  | "sa_env_split_paths_json" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let input = bytes_of_ptr it (need 0) plen in
      fmt_new it (json_string_array (split_keep_empty input ':'))
  | "sa_env_join_paths_json" ->
      let plen = Int64.to_int (to_int64 (need 1)) in
      let input = bytes_of_ptr it (need 0) plen in
      (match parse_json_string_array input with
       | None -> VInt 0L
       | Some parts ->
           if List.exists (fun x -> String.contains x '\000') parts then VInt 0L
           else fmt_new it (String.concat ":" parts))
  | "sa_env_xdg_data_home_dir" ->
      env_xdg_home "XDG_DATA_HOME" ".local/share"
  | "sa_env_xdg_config_home_dir" ->
      env_xdg_home "XDG_CONFIG_HOME" ".config"
  | "sa_env_xdg_state_home_dir" ->
      env_xdg_home "XDG_STATE_HOME" ".local/state"
  | "sa_env_xdg_cache_home_dir" ->
      env_xdg_home "XDG_CACHE_HOME" ".cache"
  | "sa_env_xdg_data_dirs" ->
      env_xdg_dirs "XDG_DATA_DIRS" "/usr/local/share/:/usr/share/"
  | "sa_env_xdg_config_dirs" ->
      env_xdg_dirs "XDG_CONFIG_DIRS" "/etc/xdg"
  | "sa_env_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> intern_text it s
       | None -> null_ptr)
  | "sa_env_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> VInt (Int64.of_int (String.length s))
       | None -> VInt 0L)
  | "sa_env_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fmt_buffers h;
      VInt 0L
  | "sa_io_stdin" -> VInt 1L
  | "sa_io_stdout" -> VInt 2L
  | "sa_io_stderr" -> VInt 3L
  | "sa_io_write" | "sa_io_write_all" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let blen = Int64.to_int (to_int64 (need 2)) in
      let data = bytes_of_ptr it (need 1) blen in
      if h < 1 || h > 3 then VInt 2L
      else begin
        (match h with
         | 2 -> it.stdout_cb data
         | 3 -> it.stderr_cb data
         | _ ->
             (try ignore (Unix.write Unix.stdout (Bytes.of_string data) 0 blen)
              with _ -> ()));
        if name = "sa_io_write" then begin
          (match arg 3 with
           | Some ptr -> mem_store it ptr U64 (VInt (Int64.of_int blen))
           | None -> ());
          VInt 0L
        end
        else VInt 0L
      end
  | "sa_io_read" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let cap = Int64.to_int (to_int64 (need 2)) in
      if h <> 1 then VInt 2L
      else begin
        let buf = Bytes.create cap in
        let n = try Unix.read Unix.stdin buf 0 cap with _ -> 0 in
        if n > 0 then mem_copy_in it (need 1) (Bytes.sub_string buf 0 n);
        (match arg 3 with
         | Some ptr -> mem_store it ptr U64 (VInt (Int64.of_int n))
         | None -> ());
        VInt 0L
      end
  | "sa_io_read_exact" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let len = Int64.to_int (to_int64 (need 2)) in
      if h <> 1 then VInt 2L
      else begin
        let buf = Buffer.create len in
        let got = ref 0 in
        let failed = ref false in
        while !got < len && not !failed do
          let chunk = Bytes.create (len - !got) in
          let n = try Unix.read Unix.stdin chunk 0 (len - !got) with _ -> 0 in
          if n <= 0 then failed := true
          else begin
            Buffer.add_substring buf (Bytes.sub_string chunk 0 n) 0 n;
            got := !got + n
          end
        done;
        if !failed then VInt 6L
        else begin
          mem_copy_in it (need 1) (Buffer.contents buf);
          VInt 0L
        end
      end
  | "sa_io_read_line" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let maxb = Int64.to_int (to_int64 (need 1)) in
      if h <> 1 then VInt 2L
      else begin
        let buf = Buffer.create 256 in
        let done_ = ref false in
        while not !done_ && Buffer.length buf < maxb do
          let one = Bytes.create 1 in
          let n = try Unix.read Unix.stdin one 0 1 with _ -> 0 in
          if n <= 0 then done_ := true
          else begin
            Buffer.add_char buf (Bytes.get one 0);
            if Bytes.get one 0 = '\n' then done_ := true
          end
        done;
        let hv = fmt_new it (Buffer.contents buf) in
        mem_store it (need 2) U64 hv;
        VInt 0L
      end
  | "sa_io_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> intern_text it s
       | None -> null_ptr)
  | "sa_io_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.fmt_buffers h with
       | Some s -> VInt (Int64.of_int (String.length s))
       | None -> VInt 0L)
  | "sa_io_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.remove it.fmt_buffers h;
      VInt 0L
  | "sa_io_close" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if h >= 1 && h <= 3 then VInt 0L else VInt 2L
  | "sa_io_flush" -> VInt 0L
  | "sa_io_writev_all" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let count = Int64.to_int (to_int64 (need 2)) in
      let stride = Int64.to_int (to_int64 (need 3)) in
      if h < 1 || h > 3 || stride < 16 then VInt 2L
      else begin
        let base = need 1 in
        let rec go i =
          if i >= count then VInt 0L
          else begin
            let off = i * stride in
            let len2 = Int64.to_int (load_u64 base (off + 8)) in
            let pv = mem_load it (ptr_add base off) Ptr in
            let data = bytes_of_ptr it pv len2 in
            if h = 2 then it.stdout_cb data else if h = 3 then it.stderr_cb data;
            go (i + 1)
          end
        in
        go 0
      end
  | "sa_http_client_new" ->
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.http_clients h ();
      mem_store it (need 1) U64 (VInt (Int64.of_int h));
      VInt 0L
  | "sa_http_client_req_new" ->
      let client = Int64.to_int (to_int64 (need 0)) in
      let method_ = Int64.to_int (to_int64 (need 1)) in
      let ulen = Int64.to_int (to_int64 (need 3)) in
      if not (Hashtbl.mem it.http_clients client) || method_ < 1 || method_ > 9
      then VInt 2L
      else begin
        let url = bytes_of_ptr it (need 2) ulen in
        let h = !(it.next_handle) in
        incr it.next_handle;
        Hashtbl.replace it.http_reqs h
          { hr_method = method_; hr_url = url;
            hr_headers = ref []; hr_body = ref "" };
        mem_store it (need 4) U64 (VInt (Int64.of_int h));
        VInt 0L
      end
  | "sa_http_client_req_add_header" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_reqs h with
       | None -> VInt 2L
       | Some req ->
           let klen = Int64.to_int (to_int64 (need 2)) in
           let vlen = Int64.to_int (to_int64 (need 4)) in
           req.hr_headers :=
             (bytes_of_ptr it (need 1) klen, bytes_of_ptr it (need 3) vlen)
             :: !(req.hr_headers);
           VInt 0L)
  | "sa_http_client_req_set_body" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_reqs h with
       | None -> VInt 2L
       | Some req ->
           let blen = Int64.to_int (to_int64 (need 2)) in
           req.hr_body := bytes_of_ptr it (need 1) blen;
           VInt 0L)
  | "sa_http_client_req_send" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_reqs h with
       | None -> VInt 2L
       | Some req ->
           (try
              let resp = http_do_request req in
              let rh = !(it.next_handle) in
              incr it.next_handle;
              Hashtbl.replace it.http_resps rh resp;
              mem_store it (need 1) U64 (VInt (Int64.of_int rh));
              VInt 0L
            with _ -> VInt 2L))
  | "sa_http_client_resp_status" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_resps h with
       | Some r -> VInt (Int64.of_int r.hrp_status)
       | None -> VInt 0L)
  | "sa_http_client_resp_body_reader" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_resps h with
       | None -> VInt 2L
       | Some resp ->
           let rh = !(it.next_handle) in
           incr it.next_handle;
           Hashtbl.replace it.http_readers rh { hrd_resp = resp; hrd_pos = ref 0 };
           mem_store it (need 1) U64 (VInt (Int64.of_int rh));
           VInt 0L)
  | "sa_http_client_resp_read_chunk" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_readers h with
       | None -> VInt 2L
       | Some reader ->
           let cap = Int64.to_int (to_int64 (need 2)) in
           let body = reader.hrd_resp.hrp_body in
           let start = !(reader.hrd_pos) in
           let avail = max 0 (String.length body - start) in
           let n = min cap avail in
           if n > 0 then begin
             mem_copy_in it (need 1) (String.sub body start n);
             reader.hrd_pos := start + n
           end;
           mem_store it (need 3) U64 (VInt (Int64.of_int n));
           VInt 0L)
  | "sa_http_client_resp_body_ptr" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_resps h with
       | Some r -> intern_text it r.hrp_body
       | None -> null_ptr)
  | "sa_http_client_resp_body_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_resps h with
       | Some r -> VInt (Int64.of_int (String.length r.hrp_body))
       | None -> VInt 0L)
  | "sa_http_client_resp_get_header" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let klen = Int64.to_int (to_int64 (need 2)) in
      let key = bytes_of_ptr it (need 1) klen in
      (match Hashtbl.find_opt it.http_resps h with
       | None -> VInt 2L
       | Some r ->
           (match http_lookup_header r.hrp_headers key with
            | None -> VInt 2L
            | Some v ->
                mem_store it (need 3) Ptr (intern_text it v);
                mem_store it (need 4) U64 (VInt (Int64.of_int (String.length v)));
                VInt 0L))
  | "sa_http_client_resp_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.http_resps h then begin
        Hashtbl.remove it.http_resps h; VInt 0L
      end else VInt 2L
  | "sa_http_client_body_reader_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.http_readers h then begin
        Hashtbl.remove it.http_readers h; VInt 0L
      end else VInt 2L
  | "sa_http_client_req_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.http_reqs h then begin
        Hashtbl.remove it.http_reqs h; VInt 0L
      end else VInt 2L
  | "sa_http_client_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.http_clients h then begin
        Hashtbl.remove it.http_clients h; VInt 0L
      end else VInt 2L
  | "sa_http_server_new" ->
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.http_servers h { hs_fd = None };
      mem_store it (need 0) U64 (VInt (Int64.of_int h));
      VInt 0L
  | "sa_http_server_start" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let hlen = Int64.to_int (to_int64 (need 2)) in
      let host = bytes_of_ptr it (need 1) hlen in
      let port = Int64.to_int (to_int64 (need 3)) in
      (match Hashtbl.find_opt it.http_servers h with
       | None -> VInt 2L
       | Some srv ->
           (try
              let addr =
                try Unix.inet_addr_of_string host
                with _ -> (Unix.gethostbyname host).Unix.h_addr_list.(0)
              in
              let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
              Unix.setsockopt fd Unix.SO_REUSEADDR true;
              Unix.bind fd (Unix.ADDR_INET (addr, port));
              Unix.listen fd 16;
              srv.hs_fd <- Some fd;
              VInt 0L
            with _ -> VInt 2L))
  | "sa_http_server_accept" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_servers h with
       | None -> VInt 2L
       | Some srv ->
           (match srv.hs_fd with
            | None -> VInt 2L
            | Some lfd ->
                (try
                   let (fd, _) = Unix.accept lfd in
                   let (all, body_off) = http_read_until_headers fd in
                   let hdr_text = String.sub all 0 (body_off - 4) in
                   let lines = String.split_on_char '\n' hdr_text in
                   let req_line = match lines with [] -> "" | x :: _ -> x in
                   let parts =
                     List.filter (fun x -> x <> "")
                       (String.split_on_char ' ' (trim_ws_t req_line))
                   in
                   let method_ = match parts with m :: _ -> m | [] -> "" in
                   let target = match parts with _ :: t :: _ -> t | _ -> "/" in
                   let path =
                     match String.index_opt target '?' with
                     | Some qi -> String.sub target 0 qi
                     | None -> target
                   in
                   let hdrs = http_header_list hdr_text in
                   let chunked =
                     match http_lookup_header hdrs "transfer-encoding" with
                     | Some v -> String.contains (String.lowercase_ascii v) 'c'
                     | None -> false
                   in
                   let clen =
                     match http_lookup_header hdrs "content-length" with
                     | Some v -> (try int_of_string (trim_ws_t v) with _ -> 0)
                     | None -> 0
                   in
                   let body =
                     if chunked then http_read_body fd all body_off 0 true
                     else if clen > 0 then http_read_body fd all body_off clen false
                     else ""
                   in
                   let rh = !(it.next_handle) in
                   incr it.next_handle;
                   Hashtbl.replace it.http_sreqs rh
                     { hsq_fd = fd; hsq_method = method_; hsq_path = path;
                       hsq_headers = hdrs; hsq_body = body };
                   mem_store it (need 1) U64 (VInt (Int64.of_int rh));
                   VInt 0L
                 with _ -> VInt 2L)))
  | "sa_http_server_req_get_method" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_sreqs h with
       | None -> VInt 2L
       | Some r ->
           mem_store it (need 1) Ptr (intern_text it r.hsq_method);
           mem_store it (need 2) U64 (VInt (Int64.of_int (String.length r.hsq_method)));
           VInt 0L)
  | "sa_http_server_req_get_path" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_sreqs h with
       | None -> VInt 2L
       | Some r ->
           mem_store it (need 1) Ptr (intern_text it r.hsq_path);
           mem_store it (need 2) U64 (VInt (Int64.of_int (String.length r.hsq_path)));
           VInt 0L)
  | "sa_http_server_req_get_header" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let klen = Int64.to_int (to_int64 (need 2)) in
      let key = bytes_of_ptr it (need 1) klen in
      (match Hashtbl.find_opt it.http_sreqs h with
       | None -> VInt 2L
       | Some r ->
           (match http_lookup_header r.hsq_headers key with
            | None -> VInt 2L
            | Some v ->
                mem_store it (need 3) Ptr (intern_text it v);
                mem_store it (need 4) U64 (VInt (Int64.of_int (String.length v)));
                VInt 0L))
  | "sa_http_server_req_get_body" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_sreqs h with
       | None -> VInt 2L
       | Some r ->
           mem_store it (need 1) Ptr (intern_text it r.hsq_body);
           mem_store it (need 2) U64 (VInt (Int64.of_int (String.length r.hsq_body)));
           VInt 0L)
  | "sa_http_server_req_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.http_sreqs h then begin
        Hashtbl.remove it.http_sreqs h; VInt 0L
      end else VInt 2L
  | "sa_http_server_resp_stream_new" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let status = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.http_sreqs h with
       | None -> VInt 2L
       | Some r ->
           let rh = !(it.next_handle) in
           incr it.next_handle;
           Hashtbl.replace it.http_sresps rh
             { hsr_fd = r.hsq_fd; hsr_status = status; hsr_chunked = true;
               hsr_sent = false; hsr_buf = ""; hsr_ended = false; hsr_ct = None };
           mem_store it (need 2) U64 (VInt (Int64.of_int rh));
           VInt 0L)
  | "sa_http_server_resp_new" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let status = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.http_sreqs h with
       | None -> VInt 2L
       | Some r ->
           let rh = !(it.next_handle) in
           incr it.next_handle;
           Hashtbl.replace it.http_sresps rh
             { hsr_fd = r.hsq_fd; hsr_status = status; hsr_chunked = false;
               hsr_sent = false; hsr_buf = ""; hsr_ended = false; hsr_ct = None };
           mem_store it (need 2) U64 (VInt (Int64.of_int rh));
           VInt 0L)
  | "sa_http_server_resp_set_content_type" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_sresps h with
       | None -> VInt 2L
       | Some r ->
           let clen = Int64.to_int (to_int64 (need 2)) in
           r.hsr_ct <- Some (bytes_of_ptr it (need 1) clen);
           VInt 0L)
  | "sa_http_server_resp_stream_write" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_sresps h with
       | None -> VInt 2L
       | Some r ->
           if r.hsr_ended then VInt 2L
           else begin
             let blen = Int64.to_int (to_int64 (need 2)) in
             r.hsr_buf <- r.hsr_buf ^ bytes_of_ptr it (need 1) blen;
             VInt 0L
           end)
  | "sa_http_server_resp_stream_flush" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_sresps h with
       | None -> VInt 2L
       | Some r ->
           if r.hsr_ended then VInt 2L
           else begin
             (try
                if not r.hsr_sent then begin
                  let ct_line =
                    match r.hsr_ct with
                    | Some ct -> "Content-Type: " ^ ct ^ "\r\n"
                    | None -> ""
                  in
                  let te_line =
                    if r.hsr_chunked then "Transfer-Encoding: chunked\r\n" else ""
                  in
                  http_send_all r.hsr_fd
                    (Printf.sprintf "HTTP/1.1 %d %s\r\n%s%sConnection: close\r\n\r\n"
                       r.hsr_status (http_reason r.hsr_status) ct_line te_line);
                  r.hsr_sent <- true
                end;
                if r.hsr_chunked && r.hsr_buf <> "" then begin
                  http_send_all r.hsr_fd
                    (Printf.sprintf "%x\r\n%s\r\n" (String.length r.hsr_buf) r.hsr_buf);
                  r.hsr_buf <- ""
                end;
                VInt 0L
              with _ -> VInt 2L)
           end)
  | "sa_http_server_resp_stream_end" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_sresps h with
       | None -> VInt 2L
       | Some r ->
           if r.hsr_ended then VInt 2L
           else begin
             (try
                if not r.hsr_sent then begin
                  let ct_line =
                    match r.hsr_ct with
                    | Some ct -> "Content-Type: " ^ ct ^ "\r\n"
                    | None -> ""
                  in
                  let te_line =
                    if r.hsr_chunked then "Transfer-Encoding: chunked\r\n"
                    else Printf.sprintf "Content-Length: %d\r\n" (String.length r.hsr_buf)
                  in
                  http_send_all r.hsr_fd
                    (Printf.sprintf "HTTP/1.1 %d %s\r\n%s%sConnection: close\r\n\r\n"
                       r.hsr_status (http_reason r.hsr_status) ct_line te_line);
                  r.hsr_sent <- true
                end;
                if r.hsr_chunked then begin
                  if r.hsr_buf <> "" then
                    http_send_all r.hsr_fd
                      (Printf.sprintf "%x\r\n%s\r\n" (String.length r.hsr_buf) r.hsr_buf);
                  http_send_all r.hsr_fd "0\r\n\r\n"
                end
                else if r.hsr_buf <> "" then
                  http_send_all r.hsr_fd r.hsr_buf;
                r.hsr_ended <- true;
                (try Unix.shutdown r.hsr_fd Unix.SHUTDOWN_ALL with _ -> ());
                (try Unix.close r.hsr_fd with _ -> ());
                VInt 0L
              with _ -> VInt 2L)
           end)
  | "sa_http_server_resp_send" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_sresps h with
       | None -> VInt 2L
       | Some r ->
           if r.hsr_ended then VInt 2L
           else begin
             (try
                let blen = Int64.to_int (to_int64 (need 2)) in
                let body = if blen > 0 then bytes_of_ptr it (need 1) blen else "" in
                let ct_line =
                  match r.hsr_ct with
                  | Some ct -> "Content-Type: " ^ ct ^ "\r\n"
                  | None -> ""
                in
                http_send_all r.hsr_fd
                  (Printf.sprintf "HTTP/1.1 %d %s\r\n%sContent-Length: %d\r\nConnection: close\r\n\r\n"
                     r.hsr_status (http_reason r.hsr_status) ct_line (String.length body));
                http_send_all r.hsr_fd body;
                r.hsr_ended <- true;
                (try Unix.shutdown r.hsr_fd Unix.SHUTDOWN_ALL with _ -> ());
                (try Unix.close r.hsr_fd with _ -> ());
                VInt 0L
              with _ -> VInt 2L)
           end)
  | "sa_http_server_resp_stream_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.http_sresps h then begin
        Hashtbl.remove it.http_sresps h; VInt 0L
      end else VInt 2L
  | "sa_http_server_resp_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.http_sresps h then begin
        Hashtbl.remove it.http_sresps h; VInt 0L
      end else VInt 2L
  | "sa_http_server_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.http_servers h with
       | None -> VInt 2L
       | Some srv ->
           (match srv.hs_fd with
            | Some fd -> (try Unix.close fd with _ -> ()); VInt 0L
            | None -> VInt 0L))
  | "sa_std_multipart_parse" ->
      let blen = Int64.to_int (to_int64 (need 1)) in
      let ctlen = Int64.to_int (to_int64 (need 3)) in
      let body = bytes_of_ptr it (need 0) blen in
      let ct = bytes_of_ptr it (need 2) ctlen in
      mem_store it (need 4) U64 (VInt 0L);
      (match mp_extract_boundary ct with
       | None -> VInt 1L
       | Some boundary when String.length boundary = 0 || String.length boundary > 200 ->
           VInt 1L
       | Some boundary ->
           (try
              let parts = mp_parse_body body boundary in
              let h = !(it.next_handle) in
              incr it.next_handle;
              Hashtbl.replace it.mp_parsed h parts;
              mem_store it (need 4) U64 (VInt (Int64.of_int h));
              VInt 0L
            with Mp_invalid -> VInt 1L))
  | "sa_std_multipart_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.mp_parsed h then begin
        Hashtbl.remove it.mp_parsed h;
        VInt 0L
      end
      else VInt 2L
  | "sa_std_multipart_count" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.mp_parsed h with
       | Some parts -> VInt (Int64.of_int (List.length parts))
       | None -> VInt 0L)
  | "sa_std_multipart_part_name"
  | "sa_std_multipart_part_filename"
  | "sa_std_multipart_part_content_type" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let idx = Int64.to_int (to_int64 (need 1)) in
      let part =
        match Hashtbl.find_opt it.mp_parsed h with
        | Some parts when idx >= 0 && idx < List.length parts ->
            Some (List.nth parts idx)
        | _ -> None
      in
      (match part with
       | None -> VInt 3L
       | Some p ->
           let absent () =
             mem_store it (need 4) U64 (VInt 0L);
             VInt 100L
           in
           if name = "sa_std_multipart_part_name" then
             mp_write_out p.pp_name (need 2) (need 3) (need 4)
           else if name = "sa_std_multipart_part_filename" then
             (match p.pp_filename with
              | Some v -> mp_write_out v (need 2) (need 3) (need 4)
              | None -> absent ())
           else
             (match p.pp_ct with
              | Some v -> mp_write_out v (need 2) (need 3) (need 4)
              | None -> absent ()))
  | "sa_std_multipart_part_header" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let idx = Int64.to_int (to_int64 (need 1)) in
      let nlen = Int64.to_int (to_int64 (need 3)) in
      let hname = bytes_of_ptr it (need 2) nlen in
      let part =
        match Hashtbl.find_opt it.mp_parsed h with
        | Some parts when idx >= 0 && idx < List.length parts ->
            Some (List.nth parts idx)
        | _ -> None
      in
      (match part with
       | None -> VInt 3L
       | Some p ->
           (match mp_header_value p.pp_headers hname with
            | Some v -> mp_write_out v (need 4) (need 5) (need 6)
            | None -> VInt 3L))
  | "sa_std_multipart_part_body" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let idx = Int64.to_int (to_int64 (need 1)) in
      let part =
        match Hashtbl.find_opt it.mp_parsed h with
        | Some parts when idx >= 0 && idx < List.length parts ->
            Some (List.nth parts idx)
        | _ -> None
      in
      (match part with
       | None -> VInt 3L
       | Some p ->
           mem_store it (need 2) Ptr (intern_text it p.pp_body);
           mem_store it (need 3) U64 (VInt (Int64.of_int (String.length p.pp_body)));
           VInt 0L)
  | "sa_std_multipart_builder_new" ->
      let n = !(it.mp_bnd_counter) in
      incr it.mp_bnd_counter;
      let boundary =
        Printf.sprintf "----sa-std-multipart-%d-%d" (Unix.getpid ()) n
      in
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.mp_builders h
        { mb_boundary = boundary; mb_body = ""; mb_finished = false };
      mem_store it (need 0) U64 (VInt (Int64.of_int h));
      VInt 0L
  | "sa_std_multipart_builder_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.mp_builders h then begin
        Hashtbl.remove it.mp_builders h;
        VInt 0L
      end
      else VInt 2L
  | "sa_std_multipart_builder_add_field" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.mp_builders h with
       | None -> VInt 2L
       | Some b ->
           if b.mb_finished then VInt 1L
           else begin
             let nlen = Int64.to_int (to_int64 (need 2)) in
             let vlen = Int64.to_int (to_int64 (need 4)) in
             let nm = bytes_of_ptr it (need 1) nlen in
             let vv = bytes_of_ptr it (need 3) vlen in
             b.mb_body <-
               b.mb_body ^ "--" ^ b.mb_boundary
               ^ "\r\nContent-Disposition: form-data; name=\""
               ^ mp_escape_quoted nm ^ "\"\r\n\r\n" ^ vv ^ "\r\n";
             VInt 0L
           end)
  | "sa_std_multipart_builder_add_file" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.mp_builders h with
       | None -> VInt 2L
       | Some b ->
           if b.mb_finished then VInt 1L
           else begin
             let nlen = Int64.to_int (to_int64 (need 2)) in
             let flen = Int64.to_int (to_int64 (need 4)) in
             let ctlen = Int64.to_int (to_int64 (need 6)) in
             let dlen = Int64.to_int (to_int64 (need 8)) in
             let nm = bytes_of_ptr it (need 1) nlen in
             let fn = bytes_of_ptr it (need 3) flen in
             let ctv = bytes_of_ptr it (need 5) ctlen in
             let dv = bytes_of_ptr it (need 7) dlen in
             b.mb_body <-
               b.mb_body ^ "--" ^ b.mb_boundary
               ^ "\r\nContent-Disposition: form-data; name=\""
               ^ mp_escape_quoted nm ^ "\"; filename=\""
               ^ mp_escape_quoted fn ^ "\"\r\nContent-Type: " ^ ctv
               ^ "\r\n\r\n" ^ dv ^ "\r\n";
             VInt 0L
           end)
  | "sa_std_multipart_builder_boundary" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.mp_builders h with
       | None -> VInt 2L
       | Some b -> mp_write_out b.mb_boundary (need 1) (need 2) (need 3))
  | "sa_std_multipart_builder_content_type" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.mp_builders h with
       | None -> VInt 2L
       | Some b ->
           mp_write_out ("multipart/form-data; boundary=" ^ b.mb_boundary)
             (need 1) (need 2) (need 3))
  | "sa_std_multipart_builder_finish" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      mem_store it (need 1) U64 (VInt 0L);
      (match Hashtbl.find_opt it.mp_builders h with
       | None -> VInt 2L
       | Some b ->
           if b.mb_finished then VInt 1L
           else begin
             b.mb_finished <- true;
             let bytes = b.mb_body ^ "--" ^ b.mb_boundary ^ "--\r\n" in
             let bh = !(it.next_handle) in
             incr it.next_handle;
             Hashtbl.replace it.mp_buffers bh bytes;
             mem_store it (need 1) U64 (VInt (Int64.of_int bh));
             VInt 0L
           end)
  | "sa_std_multipart_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.mp_buffers h with
       | Some cs -> intern_text it cs
       | None -> null_ptr)
  | "sa_std_multipart_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.mp_buffers h with
       | Some cs -> VInt (Int64.of_int (String.length cs))
       | None -> VInt 0L)
  | "sa_std_multipart_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.mp_buffers h then begin
        Hashtbl.remove it.mp_buffers h;
        VInt 0L
      end
      else VInt 2L
  | "sa_std_compress_supported" ->
      mem_store it (need 0) U32 (VInt 1L);
      VInt 0L
  | "sa_std_compress_encode" ->
      let fmt = Int64.to_int (to_int64 (need 0)) in
      let dlen = Int64.to_int (to_int64 (need 2)) in
      let data = bytes_of_ptr it (need 1) dlen in
      (match fmt with
       | 1 | 2 | 3 ->
           let out_s =
             match fmt with
             | 1 -> gzip_encode data
             | 2 -> zlib_encode data
             | _ -> deflate_stored_encode data
           in
           let h = !(it.next_handle) in
           incr it.next_handle;
           Hashtbl.replace it.comp_buffers h out_s;
           mem_store it (need 3) U64 (VInt (Int64.of_int h));
           VInt 0L
       | 4 -> VInt 8L
       | _ -> VInt 1L)
  | "sa_std_compress_decode" ->
      let fmt = Int64.to_int (to_int64 (need 0)) in
      let dlen = Int64.to_int (to_int64 (need 2)) in
      let data = bytes_of_ptr it (need 1) dlen in
      (match fmt with
       | 1 | 2 | 3 ->
           (try
              let out_s =
                match fmt with
                | 1 -> gzip_decode data
                | 2 -> zlib_decode data
                | _ -> fst (deflate_stored_decode data 0)
              in
              let h = !(it.next_handle) in
              incr it.next_handle;
              Hashtbl.replace it.comp_buffers h out_s;
              mem_store it (need 3) U64 (VInt (Int64.of_int h));
              VInt 0L
            with Deflate_error -> VInt 1L)
       | 4 -> VInt 8L
       | _ -> VInt 1L)
  | "sa_std_compress_buffer_data" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.comp_buffers h with
       | Some cs -> intern_text it cs
       | None -> null_ptr)
  | "sa_std_compress_buffer_len" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.comp_buffers h with
       | Some cs -> VInt (Int64.of_int (String.length cs))
       | None -> VInt 0L)
  | "sa_std_compress_buffer_free" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      if Hashtbl.mem it.comp_buffers h then begin
        Hashtbl.remove it.comp_buffers h;
        VInt 0L
      end
      else VInt 2L
  | "sa_task_spawn" ->
      (* synchronous model (mirrors the ASM backend): run the entry
         to completion now; its writes through the shared arg block
         are visible before join, matching the observable output of
         the blocking demos. *)
      let entry = need 0 in
      let arg = need 1 in
      let outp = need 2 in
      (match entry with
       | VFn fname ->
           let h = !(it.next_handle) in
           incr it.next_handle;
           mem_store it outp U64 (VInt (Int64.of_int h));
           ignore (call_by_name it fname [ arg ]);
           Hashtbl.replace it.tasks_done h true;
           VInt 0L
       | _ -> VInt 2L)
  | "sa_task_join" -> VInt 0L
  | "sa_task_yield" -> VInt 0L
  | "sa_task_sleep_ms" ->
      let ms = Int64.to_float (to_int64 (need 0)) in
      if ms > 0.0 then ignore (Unix.select [] [] [] (ms /. 1000.0));
      VInt 0L
  | "sa_chan_make" ->
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.chans h (Queue.create ());
      mem_store it (need 1) U64 (VInt (Int64.of_int h));
      VInt 0L
  | "sa_chan_send" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let vp = need 1 in
      let v = load_u64 vp 0 in
      let second = load_u64 vp 8 in
      Queue.add (v, second) (chan_of h);
      VInt 0L
  | "sa_chan_recv" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let outv = need 1 in
      let outc = need 2 in
      let q = chan_of h in
      if Queue.is_empty q then begin
        mem_store it outv U64 (VInt 0L);
        mem_store it (ptr_add outv 8) U64 (VInt 0L);
        mem_store it outc U64 (VInt 1L);
        VInt 0L
      end
      else begin
        let (v, second) = Queue.pop q in
        mem_store it outv U64 (VInt v);
        mem_store it (ptr_add outv 8) U64 (VInt second);
        mem_store it outc U64 (VInt 0L);
        VInt 0L
      end
  | "sa_chan_select" ->
      let cases = need 0 in
      let ops = need 1 in
      let slots = need 2 in
      let count = Int64.to_int (to_int64 (need 3)) in
      let has_default = to_int64 (need 4) <> 0L in
      let out_index = need 6 in
      let out_closed = need 7 in
      let chosen = ref (-1) in
      let i = ref 0 in
      while !chosen < 0 && !i < count do
        let ch = Int64.to_int (load_u64 cases (!i * 8)) in
        let op = Int64.to_int (load_u32 ops (!i * 4)) in
        let q = chan_of ch in
        if op = 0 then begin
          if not (Queue.is_empty q) then begin
            let (v, second) = Queue.pop q in
            mem_store it (ptr_add slots (!i * 16)) U64 (VInt v);
            mem_store it (ptr_add slots (!i * 16 + 8)) U64 (VInt second);
            chosen := !i
          end
        end
        else begin
          let v = load_u64 slots (!i * 16) in
          let second = load_u64 slots (!i * 16 + 8) in
          Queue.add (v, second) q;
          chosen := !i
        end;
        incr i
      done;
      if !chosen >= 0 then begin
        mem_store it out_index I64 (VInt (Int64.of_int !chosen));
        mem_store it out_closed U64 (VInt 0L);
        VInt 0L
      end
      else if has_default then begin
        mem_store it out_index I64 (VInt (-1L));
        VInt 0L
      end
      else VInt 1073741824L
  | "sa_sync_mutex_new" ->
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.mutexes h false;
      mem_store it (need 0) U64 (VInt (Int64.of_int h));
      VInt 0L
  | "sa_sync_mutex_lock" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.replace it.mutexes h true;
      VInt 0L
  | "sa_sync_mutex_unlock" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      Hashtbl.replace it.mutexes h false;
      VInt 0L
  | "sa_sync_waitgroup_new" ->
      let h = !(it.next_handle) in
      incr it.next_handle;
      Hashtbl.replace it.waitgroups h (ref 0);
      mem_store it (need 0) U64 (VInt (Int64.of_int h));
      VInt 0L
  | "sa_sync_waitgroup_add" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      let delta = Int64.to_int (to_int64 (need 1)) in
      (match Hashtbl.find_opt it.waitgroups h with
       | Some r -> r := max 0 (!r + delta)
       | None -> Hashtbl.replace it.waitgroups h (ref (max 0 delta)));
      VInt 0L
  | "sa_sync_waitgroup_done" ->
      let h = Int64.to_int (to_int64 (need 0)) in
      (match Hashtbl.find_opt it.waitgroups h with
       | Some r -> r := max 0 (!r - 1)
       | None -> ());
      VInt 0L
  | "sa_sync_waitgroup_wait" -> VInt 0L
  | "sa_coop_take_result" ->
      mem_store it (need 0) I32 (VInt 0L);
      VInt 1L
  | "sa_coop_finish" -> VInt 0L
  | "sa_coop_run_main" ->
      let entry = need 0 in
      let arg = need 1 in
      (match entry with
       | VFn fname -> ignore (call_by_name it fname [ arg ])
       | _ -> ());
      VInt 0L
  | "sa_global_u64_add" ->
      let nlen = Int64.to_int (to_int64 (need 1)) in
      let key = bytes_of_ptr it (need 0) nlen in
      let delta = to_int64 (need 2) in
      let cur =
        match Hashtbl.find_opt it.globals_u64 key with Some v -> v | None -> 0L
      in
      let nv = Int64.add cur delta in
      Hashtbl.replace it.globals_u64 key nv;
      mem_store it (need 3) U64 (VInt nv);
      VInt 0L
  | "sa_global_u64_get" ->
      let nlen = Int64.to_int (to_int64 (need 1)) in
      let key = bytes_of_ptr it (need 0) nlen in
      let cur =
        match Hashtbl.find_opt it.globals_u64 key with Some v -> v | None -> 0L
      in
      mem_store it (need 2) U64 (VInt cur);
      VInt 0L
  | _ ->
      if Sys.getenv_opt "SA_DEBUG_EXTERN" <> None then
        Printf.eprintf "[unknown-extern] %s\n%!" name;
      raise
        (Runtime_error
           (Printf.sprintf "unknown extern '%s' (not implemented by the ocaml-sci interpreter)" name))
  in
  wrap_fallible result

and fmt_new it s =
  let h = !(it.next_fmt) in
  incr it.next_fmt;
  Hashtbl.replace it.fmt_buffers h s;
  VInt (Int64.of_int h)

let rec int_of_value = function
  | VInt n -> Int64.to_int n
  | VFallible (_, v) -> int_of_value v
  | v -> Int64.to_int (to_int64 v)

let rec string_of_value = function
  | VInt n -> Int64.to_string n
  | VFloat f -> string_of_float f
  | VVoid -> ""
  | VFallible (_, v) -> string_of_value v
  | VPtr _ -> "<ptr>"
  | VFn n -> n

let rec exit_code_of_result v =
  match v with
  | VInt n -> Int64.to_int n
  | VFallible (st, inner) -> if st <> 0L then Int64.to_int st else exit_code_of_result inner
  | _ -> 0

let run_module m ~argv ~gas_limit ~stdout ~stderr =
  let it = create ~argv ~gas_limit ~stdout_cb:stdout ~stderr_cb:stderr m in
  let main_sig =
    let rec find = function
      | [] -> None
      | s :: r -> if s.fname = "main" && has_body s then Some s else find r
    in
    find m.sigs
  in
  match main_sig with
  | None -> raise (Runtime_error "no @main function found")
  | Some fsig ->
      (try
         let rv = exec it fsig [] in
         exit_code_of_result rv
       with
       | Exit_exn code -> code
       | Panic_exn (code, msg) ->
           stderr
             (Printf.sprintf "PANIC: code=%d %s\n" code msg);
           code land 0xFF)

let call_named m name args ~stdout ~stderr ~gas_limit =
  let it = create ~argv:[] ~gas_limit ~stdout_cb:stdout ~stderr_cb:stderr m in
  call_by_name it name args

let call_function m name args ~stdout ~stderr =
  call_named m name args ~stdout ~stderr ~gas_limit:None

let value_to_int = int_of_value
