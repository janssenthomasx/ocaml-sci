(* Capability contract, FS/NET strict boundary (user ruling
   2026-12-23: check is default-on for every module, no opt-in
   switch; legacy SA must all pass).

   Model
   -----
   - A function declares the capabilities it holds by taking token
     parameters of nominal type [cap_fs(i64)] / [cap_net(i64)], or
     explicitly renounces one with [cap_fs_none(i64)] /
     [cap_net_none(i64)].  Any such parameter makes the function
     "annotated": it holds exactly the declared set, nothing more.
   - An annotated function may only call externs / callees whose
     required capability set is a subset of what it holds.  Calling
     an unannotated helper does not launder authority: the helper's
     inferred requirement (transitive extern usage) is charged to
     the caller.
   - An unannotated (legacy) function has its required set inferred
     from the call graph and propagated to its callers.  Roots
     (main / @export / @test / @ffi_wrapper entry points) are
     granted both capabilities by entry policy, which is how the
     legacy corpus passes with the check always on.  There is no
     other grant path:
   - [assume_cap cap_fs from <source>] is honoured only with
     provenance: source [entry_policy] in a root function, or
     [contract:<id>:<line>] matching a top-level registration
     [contract <id> cap_fs line <line>] placed before any function
     body.  A macro-generated assume or registration ([from_macro])
     is always rejected, and any source that does not trace to the
     registry is a forged assume and rejected.  User macros
     therefore cannot mint tokens, assumes or registrations.
     A grant applies only to call sites after the assume in program
     order; it never retroactively covers an earlier call, and a
     contract grant does not reduce the token set callers must pass.
   - Predicates are register linear (difference) constraints:
     [assume_pred x le 100 from contract:<id>:<line>] (registered
     with kind [pred], or [entry_policy] in a root) records a proven
     fact [x - 0 <= 100]; bounds may be registers ([x le y] is
     [x - y <= 0]).  The assumed set must stay consistent (no
     negative cycle); writing a register drops constraints on it.
     [assert_pred x lt 101] is a runtime check (interp and ASM both
     trap on failure); the checker additionally rejects an assert
     that contradicts the assumed facts.  [ne] cannot be assumed
     (not a difference constraint) but can be asserted.
   - Token parameters are linear: each may be passed on at most
     once, and may not be copied through assign/op/store/return.
   - [assert_cap cap_fs] requires the function to hold (annotated)
     or require (legacy, propagated upward) that capability.
   - Indirect calls in an annotated function that does not hold
     both capabilities are rejected: the callee's requirement
     cannot be proven.

   The check runs inside [Referee.verify], so build-asm and interp
   share it.  It is a single scan plus a worklist fixpoint over the
   call graph.

   Fails effect (unit 3, muse 84953): a sibling effect set
   io/net/oom/parse/arith/unknown (bitmask in Syntax).  A function
   may declare [fails io,net] (empty: [fails none]) in its
   signature; an extern may declare its set the same way on its
   [@extern]/cross-unit declaration, otherwise the backend table
   [extern_fails_mask] classifies it and anything unclassified is
   [unknown], never silently failure-free.  [handle fails=io,net
   from contract:<id>:<line>] (kind [fails] registration, or
   [entry_policy] in a root) subtracts those kinds from failures
   raised by call sites after the handle; macro-generated or
   untraceable handles are rejected like forged assumes.  The
   per-function required set is derived over the call graph
   (legacy helpers do not launder failures) and reported by
   dump-cap as fails_* fields.

   Entry/declared-set enforcement (unit 4, muse 88600): [check]
   now derives the same required set (valid handles subtract only
   at call sites after them, legacy helpers do not launder, an
   indirect call charges [unknown], a declared extern set wins
   over the backend table) and rejects any function whose
   derived set escapes its declared [fails] set.  A root that
   declares a narrowed set is held to it: entry policy does not
   widen an explicit declaration.  A legacy root with no
   declaration stays accepted-all by entry policy and a legacy
   helper with no declaration propagates to its callers, so the
   stock corpus passes unchanged. *)

open Syntax

let cap_fs_bit = 1
let cap_net_bit = 2
let cap_all = cap_fs_bit lor cap_net_bit

let cap_name bit = if bit = cap_fs_bit then "cap_fs" else "cap_net"

let mask_names mask =
  let parts =
    (if mask land cap_fs_bit <> 0 then [ "cap_fs" ] else [])
    @ (if mask land cap_net_bit <> 0 then [ "cap_net" ] else [])
  in
  match parts with [] -> "none" | _ -> String.concat "+" parts

let starts_with s p =
  let n = String.length p in
  String.length s >= n && String.sub s 0 n = p

(* FS/NET extern classification table (prefix rules over the sa_*
   extern surface; cross-unit sa_f_ references are unwrapped). *)
let fs_prefixes = [ "sa_fs_"; "sa_std_fs_"; "sa_fd_" ]

let net_prefixes =
  [ "sa_net_"; "sa_netx_"; "sa_http_"; "sa_std_ws_"; "sa_std_http";
    "sa_std_tls_"; "sa_std_dtls_"; "sa_std_quic_"; "sa_std_ssh_";
    "sa_std_net_"; "sa_ws_"; "sa_mysql_"; "sa_pg_" ]

let extern_cap_mask name =
  let name =
    if starts_with name "sa_f_" then
      String.sub name 5 (String.length name - 5)
    else name
  in
  let mask = ref 0 in
  if List.exists (starts_with name) fs_prefixes then
    mask := !mask lor cap_fs_bit;
  if List.exists (starts_with name) net_prefixes then
    mask := !mask lor cap_net_bit;
  !mask

let contains_sub s sub =
  let n = String.length s and m = String.length sub in
  let rec go i =
    i + m <= n && (String.sub s i m = sub || go (i + 1))
  in
  m = 0 || go 0

(* Backend extern failure table (unit 3 layer (a)).  Conservative:
   only clear families are classified; an unclassified extern is
   [unknown] (top), so a [fails none] claim over it shows up as
   unhandled in the dump instead of being silently believed.
   Pure libc memory/string primitives are the one explicit
   failure-free family. *)
let extern_fails_mask name =
  let name =
    if starts_with name "sa_f_" then
      String.sub name 5 (String.length name - 5)
    else name
  in
  if
    List.mem name
      [ "free"; "memcpy"; "memset"; "memmove"; "memcmp"; "strlen";
        "strcmp"; "strncmp" ]
  then 0
  else begin
    let mask = ref 0 in
    let add bit = mask := !mask lor bit in
    if List.exists (starts_with name) fs_prefixes
       || List.exists (starts_with name)
            [ "sa_io_"; "sa_std_io_"; "sa_print"; "sa_write"; "sa_read";
              "sa_proc_"; "sa_spawn"; "sa_exec"; "sa_pty_" ]
    then add fails_io_bit;
    if List.exists (starts_with name) net_prefixes then add fails_net_bit;
    if List.mem name [ "malloc"; "calloc"; "realloc"; "strdup" ]
       || contains_sub name "_alloc"
       || starts_with name "sa_alloc" || starts_with name "ocaml_alloc"
    then add fails_oom_bit;
    if contains_sub name "_parse" || starts_with name "sa_parse"
    then add fails_parse_bit;
    if starts_with name "sa_math_" then add fails_arith_bit;
    if !mask = 0 then fails_unknown_bit else !mask
  end

let cap_of_nominal = function
  | Some "cap_fs" -> Some (cap_fs_bit, true)
  | Some "cap_net" -> Some (cap_net_bit, true)
  | Some "cap_fs_none" -> Some (cap_fs_bit, false)
  | Some "cap_net_none" -> Some (cap_net_bit, false)
  | _ -> None

(* (annotated, declared-held mask, explicit-none mask) *)
let declared_caps (s : func_sig) =
  let annotated = ref false in
  let held = ref 0 in
  let none_ = ref 0 in
  List.iter
    (fun p ->
       match cap_of_nominal p.pnominal with
       | Some (bit, true) ->
           annotated := true;
           held := !held lor bit
       | Some (bit, false) ->
           annotated := true;
           none_ := !none_ lor bit
       | None -> ())
    s.params;
  (!annotated, !held, !none_)

let is_root (s : func_sig) =
  s.fname = "main"
  || (match s.fkind with
      | Sa_types.Exported | Sa_types.Test_func | Sa_types.Ffi_wrapper ->
          true
      | _ -> false)

let fail_at (s : func_sig) inst msg =
  Trap.raise_report
    (Trap.make Trap.Capability_mismatch ~message:msg
       ~file:inst.origin_file ~line:inst.expanded_line
       ~source_line:inst.source_line
       ~func:(write_header s) ())

let cap_bit_of_name (s : func_sig) inst = function
  | "cap_fs" -> cap_fs_bit
  | "cap_net" -> cap_net_bit
  | other ->
      fail_at s inst
        (Printf.sprintf
           "cap-contract: unknown capability '%s' in function '%s' \
            (want cap_fs or cap_net)"
           other s.fname)

let fail_inst inst msg =
  Trap.raise_report
    (Trap.make Trap.Capability_mismatch ~message:msg
       ~file:inst.origin_file ~line:inst.expanded_line
       ~source_line:inst.source_line ~func:"<contract>" ())

(* Difference constraints: edge (u, v, w) means v - u <= w; the
   empty name is the constant 0 node. *)
type pred_edge = string * string * int64

let pred_edges (reg : string) (op : string) (bound : value)
    : pred_edge list option =
  let impossible = [ (reg, reg, -1L) ] in
  match bound with
  | Reg y ->
      (match op with
       | "le" -> Some [ (y, reg, 0L) ]
       | "lt" -> Some [ (y, reg, -1L) ]
       | "ge" -> Some [ (reg, y, 0L) ]
       | "gt" -> Some [ (reg, y, -1L) ]
       | "eq" -> Some [ (y, reg, 0L); (reg, y, 0L) ]
       | _ -> None)
  | Imm c | Imm_u c ->
      (match op with
       | "le" -> Some (if c = Int64.max_int then [] else [ ("", reg, c) ])
       | "lt" ->
           Some
             (if c = Int64.min_int then impossible
              else [ ("", reg, Int64.pred c) ])
       | "ge" ->
           Some (if c = Int64.min_int then [] else [ (reg, "", Int64.neg c) ])
       | "gt" ->
           Some
             (if c = Int64.max_int then impossible
              else [ (reg, "", Int64.neg (Int64.succ c)) ])
       | "eq" ->
           Some
             (("", reg, c)
              :: (if c = Int64.min_int then []
                  else [ (reg, "", Int64.neg c) ]))
       | _ -> None)
  | _ -> None

(* All-pairs tightest bounds; [None] when inconsistent. *)
let pred_closure (edges : pred_edge list) =
  let nodes = ref [ "" ] in
  List.iter
    (fun (u, v, _) ->
       if not (List.mem u !nodes) then nodes := u :: !nodes;
       if not (List.mem v !nodes) then nodes := v :: !nodes)
    edges;
  let nodes = Array.of_list !nodes in
  let n = Array.length nodes in
  let idx = Hashtbl.create 16 in
  Array.iteri (fun i s -> Hashtbl.replace idx s i) nodes;
  let d = Array.make_matrix n n None in
  for i = 0 to n - 1 do d.(i).(i) <- Some 0L done;
  List.iter
    (fun (u, v, w) ->
       let i = Hashtbl.find idx u and j = Hashtbl.find idx v in
       match d.(i).(j) with
       | Some w0 when w0 <= w -> ()
       | _ -> d.(i).(j) <- Some w)
    edges;
  let add_sat a b =
    if a > 0L && b > Int64.sub Int64.max_int a then Int64.max_int
    else if a < 0L && b < Int64.sub Int64.min_int a then Int64.min_int
    else Int64.add a b
  in
  for k = 0 to n - 1 do
    for i = 0 to n - 1 do
      match d.(i).(k) with
      | None -> ()
      | Some dik ->
          for j = 0 to n - 1 do
            match d.(k).(j) with
            | None -> ()
            | Some dkj ->
                let via = add_sat dik dkj in
                (match d.(i).(j) with
                 | Some cur when cur <= via -> ()
                 | _ -> d.(i).(j) <- Some via)
          done
    done
  done;
  let inconsistent = ref false in
  for i = 0 to n - 1 do
    match d.(i).(i) with Some w when w < 0L -> inconsistent := true | _ -> ()
  done;
  if !inconsistent then None else Some (idx, d)

let pred_consistent edges = pred_closure edges <> None

(* Is [reg op bound] entailed by [edges]? *)
let rec pred_entailed edges reg op bound =
  match pred_edges reg op bound with
  | None ->
      (* ne: entailed when lt or gt is *)
      pred_entailed_ne edges reg bound
  | Some want ->
      (match pred_closure edges with
       | None -> true (* inconsistent assumes entail anything; the
                         assume site itself is rejected first *)
       | Some (idx, d) ->
           List.for_all
             (fun (u, v, w) ->
                match (Hashtbl.find_opt idx u, Hashtbl.find_opt idx v) with
                | Some i, Some j ->
                    (match d.(i).(j) with
                     | Some cur -> cur <= w
                     | None -> false)
                | _ -> false)
             want)

and pred_entailed_ne edges reg bound =
  let lt = pred_edges reg "lt" bound and gt = pred_edges reg "gt" bound in
  let ent = function
    | Some want ->
        (match pred_closure edges with
         | None -> true
         | Some (idx, d) ->
             List.for_all
               (fun (u, v, w) ->
                  match (Hashtbl.find_opt idx u, Hashtbl.find_opt idx v) with
                  | Some i, Some j ->
                      (match d.(i).(j) with
                       | Some cur -> cur <= w
                       | None -> false)
                  | _ -> false)
               want)
    | None -> false
  in
  ent lt || ent gt

let pred_contradicts edges reg op bound =
  if op = "ne" then pred_entailed edges reg "eq" bound
  else
    match pred_edges reg op bound with
    | Some want -> not (pred_consistent (edges @ want))
    | None -> false

let dst_of = function
  | Alloc { dst; _ } | Load { dst; _ } | Atomic_load { dst; _ }
  | Cmpxchg { dst; _ } | Atomic_rmw { dst; _ } | Borrow { dst; _ }
  | Assign { dst; _ } | Op { dst; _ } | Ptr_add { dst; _ }
  | Try_op { dst; _ } | Raw_cast { dst; _ } | Assume_safe { dst; _ }
  | Assume_borrow { dst; _ } | Rdtsc dst -> Some dst
  | Call { dst; _ } | Call_indirect { dst; _ } -> dst
  | _ -> None

type finfo = {
  sig_ : func_sig;
  annotated : bool;
  declared : int;
  mutable required : int; (* inferred requirement charged to callers *)
  mutable entry_grant : int; (* entry-policy assume grants (roots) *)
  mutable call_sites : (instruction * string * int) list;
    (* direct call sites with held mask at the site *)
  mutable callees : string list;
  (* fails effect (unit 4 enforcement, mirrors dump derivation) *)
  mutable fails_base : int;
    (* direct extern/indirect kinds minus handles at their sites *)
  mutable fails_required : int;
  mutable fails_sites : (instruction * int * int * string) list;
    (* (inst, mask, handled-at-site, source) direct failure sites *)
  mutable fails_edges : (instruction * string * int) list;
    (* (inst, callee, handled-at-site) *)
}

let check (m : module_) =
  (* first definition wins, matching Syntax.find_sig *)
  let infos : (string, finfo) Hashtbl.t = Hashtbl.create 64 in
  let order = ref [] in
  List.iter
    (fun s ->
       if has_body s && not (Hashtbl.mem infos s.fname) then begin
         let (annotated, declared, none_) = declared_caps s in
         if declared land none_ <> 0 then begin
           let (lo, _) = func_range m s in
           let inst =
             if lo < Array.length m.insts then m.insts.(lo)
             else
               { body = Label ""; source_line = 0; expanded_line = 0;
                 upstream = None; origin_file = ""; raw_text = "";
                 from_macro = false }
           in
           fail_at s inst
             (Printf.sprintf
                "cap-contract: function '%s' both holds and renounces %s"
                s.fname (mask_names (declared land none_)))
         end;
         let info =
           { sig_ = s; annotated; declared; required = 0;
             entry_grant = 0; call_sites = []; callees = [];
             fails_base = 0; fails_required = 0; fails_sites = [];
             fails_edges = [] }
         in
         Hashtbl.add infos s.fname info;
         order := info :: !order
       end)
    m.sigs;
  let infos_list = List.rev !order in
  (* contract registration provenance: top-level registrations
     before any function body, unique id, never macro-generated *)
  let registry : (string, string * int) Hashtbl.t = Hashtbl.create 16 in
  let body_ranges = List.map (fun info -> func_range m info.sig_) infos_list in
  Array.iteri
    (fun i inst ->
       match inst.body with
       | Register_contract { id; kind; line } ->
           if inst.from_macro then
             fail_inst inst
               (Printf.sprintf
                  "cap-contract: macro-generated contract registration                    '%s' is forbidden (user macros cannot register                    contracts)"
                  id)
           else if
             List.exists (fun (lo, hi) -> i >= lo && i < hi) body_ranges
           then
             fail_inst inst
               (Printf.sprintf
                  "cap-contract: contract '%s' registered inside a                    function body; registrations belong before any                    function"
                  id)
           else if Hashtbl.mem registry id then
             fail_inst inst
               (Printf.sprintf
                  "cap-contract: contract '%s' registered twice                    (provenance must be unique)"
                  id)
           else Hashtbl.add registry id (kind, line)
       | _ -> ())
    m.insts;
  let contract_source_ok source want_kind =
    match String.split_on_char ':' source with
    | [ "contract"; id; line_s ] ->
        (match (Hashtbl.find_opt registry id, int_of_string_opt line_s) with
         | Some (kind, line), Some n -> kind = want_kind && line = n
         | _ -> false)
    | _ -> false
  in
  (* extern / cross-unit declarations may register their failure
     set in the signature; that declaration wins over the backend
     classification table (same rule as dump) *)
  let extern_fails_declared : (string, int) Hashtbl.t =
    Hashtbl.create 16
  in
  List.iter
    (fun s ->
       match s.fails_declared with
       | Some mask when not (has_body s) ->
           if not (Hashtbl.mem extern_fails_declared s.fname) then
             Hashtbl.add extern_fails_declared s.fname mask
       | _ -> ())
    m.sigs;
  (* single scan per function: direct extern requirements, call
     edges, assume/assert, token linearity, indirect calls *)
  let callers_of : (string, finfo list) Hashtbl.t = Hashtbl.create 64 in
  List.iter
    (fun info ->
       let s = info.sig_ in
       let (lo, hi) = func_range m s in
       let token_params =
         List.filter_map
           (fun p ->
              match cap_of_nominal p.pnominal with
              | Some (_, true) -> Some p.pname
              | _ -> None)
           s.params
       in
       let token_uses = Hashtbl.create 4 in
       let note_token_use inst name =
         if List.mem name token_params then begin
           let n = try Hashtbl.find token_uses name with Not_found -> 0 in
           if n >= 1 then
             fail_at s inst
               (Printf.sprintf
                  "cap-contract: capability token '%s' in function '%s' \
                   used more than once (tokens are linear, move-only)"
                  name s.fname);
           Hashtbl.replace token_uses name (n + 1)
         end
       in
       let forbid_token_copy inst = function
         | Reg r when List.mem r token_params ->
             fail_at s inst
               (Printf.sprintf
                  "cap-contract: capability token '%s' in function '%s' \
                   may not be copied (tokens are linear, move-only)"
                  r s.fname)
         | _ -> ()
       in
       let defined = Hashtbl.create 64 in
       List.iter (fun p -> Hashtbl.replace defined p.pname ()) s.params;
       for i = lo to hi - 1 do
         match dst_of m.insts.(i).body with
         | Some d -> Hashtbl.replace defined d ()
         | None -> ()
       done;
       let grant = ref 0 in (* assume grants seen so far, in order *)
       let handled = ref 0 in (* valid fails handles seen so far *)
       let pred = ref ([] : pred_edge list) in
       for i = lo to hi - 1 do
         let inst = m.insts.(i) in
         (match inst.body with
         | Call { func; args; _ } ->
             info.call_sites <-
               (inst, func, info.declared lor !grant) :: info.call_sites;
             List.iter
               (fun a ->
                  match a.aval with
                  | Reg r -> note_token_use inst r
                  | _ -> ())
               args;
             (match Hashtbl.find_opt infos func with
              | Some _ ->
                  info.callees <- func :: info.callees;
                  info.fails_edges <-
                    (inst, func, !handled) :: info.fails_edges;
                  let prev =
                    try Hashtbl.find callers_of func with Not_found -> []
                  in
                  Hashtbl.replace callers_of func (info :: prev)
              | None ->
                  (* extern / cross-unit: charge its classified mask *)
                  info.required <-
                    info.required lor extern_cap_mask func;
                  let fmask =
                    match Hashtbl.find_opt extern_fails_declared func with
                    | Some mask -> mask
                    | None -> extern_fails_mask func
                  in
                  info.fails_sites <-
                    (inst, fmask, !handled, func) :: info.fails_sites;
                  info.fails_base <-
                    info.fails_base lor (fmask land lnot !handled))
         | Call_indirect _ ->
             (* unknown callee, unknown failure set: charge top *)
             info.fails_sites <-
               (inst, fails_unknown_bit, !handled, "indirect call")
               :: info.fails_sites;
             info.fails_base <-
               info.fails_base
               lor (fails_unknown_bit land lnot !handled);
             if info.annotated && info.declared lor !grant <> cap_all then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: annotated function '%s' holds %s but \
                     makes an indirect call whose FS/NET requirement \
                     cannot be proven"
                    s.fname (mask_names (info.declared lor !grant)))
         | Assume_cap { cap; source } ->
             let bit = cap_bit_of_name s inst cap in
             if inst.from_macro then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: macro-generated assume_cap %s in \
                     function '%s' is forbidden (user macros cannot \
                     mint capability assumes)"
                    cap s.fname)
             else if source = "entry_policy" && is_root s then begin
               grant := !grant lor bit;
               info.entry_grant <- info.entry_grant lor bit
             end
             else if contract_source_ok source cap then
               grant := !grant lor bit
             else
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: forged assume_cap %s from '%s' in \
                     function '%s': source does not trace to entry \
                     policy or a registered contract"
                    cap source s.fname)
         | Assert_cap { cap } ->
             let bit = cap_bit_of_name s inst cap in
             if info.annotated then begin
               if (info.declared lor !grant) land bit = 0 then
                 fail_at s inst
                   (Printf.sprintf
                      "cap-contract: assert_cap %s in function '%s' \
                       which holds %s"
                      cap s.fname (mask_names info.declared))
             end
             else info.required <- info.required lor bit
         | Handle_fails { mask; source } ->
             if inst.from_macro then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: macro-generated handle fails=%s in \
                     function '%s' is forbidden (user macros cannot \
                     mint failure handles)"
                    (fails_mask_csv mask) s.fname)
             else if
               not
                 ((source = "entry_policy" && is_root s)
                  || contract_source_ok source "fails")
             then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: forged handle fails=%s from '%s' in \
                     function '%s': source does not trace to entry \
                     policy or a registered fails contract"
                    (fails_mask_csv mask) source s.fname)
             else handled := !handled lor mask
         | Assume_pred { reg; op; bound; source } ->
             if not (Hashtbl.mem defined reg) then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: assume_pred on undefined register \
                     '%s' in function '%s'"
                    reg s.fname)
             else if List.mem reg token_params then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: assume_pred on capability token '%s' \
                     in function '%s'"
                    reg s.fname)
             else if inst.from_macro then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: macro-generated assume_pred in \
                     function '%s' is forbidden (user macros cannot \
                     mint predicate assumes)"
                    s.fname)
             else if
               not
                 ((source = "entry_policy" && is_root s)
                  || contract_source_ok source "pred")
             then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: forged assume_pred from '%s' in \
                     function '%s': source does not trace to entry \
                     policy or a registered pred contract"
                    source s.fname)
             else
               (match pred_edges reg op bound with
                | None ->
                    fail_at s inst
                      (Printf.sprintf
                         "cap-contract: assume_pred %s %s in function \
                          '%s' is not a linear constraint (ne cannot \
                          be assumed)"
                         reg op s.fname)
                | Some edges ->
                    if not (pred_consistent (!pred @ edges)) then
                      fail_at s inst
                        (Printf.sprintf
                           "cap-contract: assume_pred %s %s in function \
                            '%s' contradicts earlier assumed predicates"
                           reg op s.fname)
                    else pred := !pred @ edges)
         | Assert_pred { reg; op; bound } ->
             if not (Hashtbl.mem defined reg) then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: assert_pred on undefined register \
                     '%s' in function '%s'"
                    reg s.fname)
             else if List.mem reg token_params then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: assert_pred on capability token '%s' \
                     in function '%s'"
                    reg s.fname)
             else if pred_contradicts !pred reg op bound then
               fail_at s inst
                 (Printf.sprintf
                    "cap-contract: assert_pred %s %s in function '%s' \
                     contradicts the assumed predicates"
                    reg op s.fname)
             (* otherwise: runtime check, proven or not *)
         | Assign { src; _ } -> forbid_token_copy inst src
         | Op { a; b; c; _ } ->
             forbid_token_copy inst a;
             Option.iter (forbid_token_copy inst) b;
             Option.iter (forbid_token_copy inst) c
         | Store { value; _ } -> forbid_token_copy inst value
         | Return (Some v) -> forbid_token_copy inst v
         | _ -> ());
         (* writing a register drops predicate facts about it *)
         (match dst_of inst.body with
          | Some d when !pred <> [] ->
              pred :=
                List.filter (fun (u, v, _) -> u <> d && v <> d) !pred
          | _ -> ())
       done;
       (* annotated functions require exactly their declared set
          from callers; legacy functions require what they use *)
       if info.annotated then
         info.required <- info.declared land lnot info.entry_grant)
    infos_list;
  (* fixpoint: propagate inferred requirements to legacy callers *)
  let queue = Queue.create () in
  let in_queue = Hashtbl.create 64 in
  let enqueue info =
    if not (Hashtbl.mem in_queue info.sig_.fname) then begin
      Hashtbl.add in_queue info.sig_.fname ();
      Queue.add info queue
    end
  in
  List.iter enqueue infos_list;
  while not (Queue.is_empty queue) do
    let info = Queue.pop queue in
    Hashtbl.remove in_queue info.sig_.fname;
    if not info.annotated then begin
      let before = info.required in
      List.iter
        (fun callee ->
           match Hashtbl.find_opt infos callee with
           | Some ci -> info.required <- info.required lor ci.required
           | None -> ())
        info.callees;
      if info.required <> before then
        (match Hashtbl.find_opt callers_of info.sig_.fname with
         | Some callers -> List.iter enqueue callers
         | None -> ())
    end
  done;
  (* strict check for annotated functions, per call site, with the
     held mask as of that site (assume grants are not retroactive) *)
  List.iter
    (fun info ->
       if info.annotated then begin
         let s = info.sig_ in
         List.iter
           (fun (inst, func, held) ->
              let need =
                match Hashtbl.find_opt infos func with
                | Some ci -> ci.required
                | None -> extern_cap_mask func
              in
              if need land lnot held <> 0 then
                fail_at s inst
                  (Printf.sprintf
                     "cap-contract: function '%s' holds %s but calls \
                      '%s' which requires %s (FS/NET boundary)"
                     s.fname (mask_names held) func (mask_names need)))
           info.call_sites
       end)
    infos_list;
  (* fails fixpoint (unit 4): required = direct sites plus each
     callee's required, each minus the handles in effect at that
     call site.  Masks only grow (6 kinds), so the worklist
     settles in a few rounds even on recursive call graphs. *)
  List.iter
    (fun info -> info.fails_required <- info.fails_base)
    infos_list;
  List.iter enqueue infos_list;
  while not (Queue.is_empty queue) do
    let info = Queue.pop queue in
    Hashtbl.remove in_queue info.sig_.fname;
    let want =
      List.fold_left
        (fun acc (_, callee, handled_at) ->
           match Hashtbl.find_opt infos callee with
           | Some ci ->
               acc lor (ci.fails_required land lnot handled_at)
           | None -> acc)
        info.fails_base info.fails_edges
    in
    if want <> info.fails_required then begin
      info.fails_required <- want;
      (match Hashtbl.find_opt callers_of info.sig_.fname with
       | Some callers -> List.iter enqueue callers
       | None -> ())
    end
  done;
  (* shortest chain sourcing fails kind [bit] for [start], with
     the contributing call site in [start] for the diagnostic *)
  let fails_chain start bit =
    let queue = Queue.create () in
    let seen = Hashtbl.create 16 in
    Queue.add (start, [ start.sig_.fname ], None) queue;
    Hashtbl.add seen start.sig_.fname ();
    let found = ref None in
    while !found = None && not (Queue.is_empty queue) do
      let (info, path, first_inst) = Queue.pop queue in
      let direct =
        List.find_opt
          (fun (_, mask, handled_at, _) ->
             mask land bit <> 0 && handled_at land bit = 0)
          info.fails_sites
      in
      (match direct with
       | Some (inst, _, _, src) ->
           found :=
             Some
               ( path @ [ src ],
                 (match first_inst with
                  | Some _ -> first_inst
                  | None -> Some inst) )
       | None ->
           List.iter
             (fun (inst, callee, handled_at) ->
                match Hashtbl.find_opt infos callee with
                | Some ci
                  when (not (Hashtbl.mem seen callee))
                       && handled_at land bit = 0
                       && ci.fails_required land bit <> 0 ->
                    Hashtbl.add seen callee ();
                    Queue.add
                      ( ci, path @ [ callee ],
                        (match first_inst with
                         | Some _ -> first_inst
                         | None -> Some inst) )
                      queue
                | _ -> ())
             info.fails_edges)
    done;
    !found
  in
  (* declared-set / narrowed-entry enforcement: an explicit
     [fails] declaration is a ceiling, entry policy never widens
     it; no declaration means propagate (helper) or accept-all
     (legacy root), which keeps the stock corpus passing. *)
  List.iter
    (fun info ->
       match info.sig_.fails_declared with
       | None -> ()
       | Some accepted ->
           let unhandled =
             info.fails_required land lnot accepted
           in
           if unhandled <> 0 then begin
             let s = info.sig_ in
             let bit =
               match
                 List.find_opt
                   (fun (_, b) -> unhandled land b <> 0)
                   fails_kind_bits
               with
               | Some (_, b) -> b
               | None -> unhandled
             in
             let (chain, inst) =
               match fails_chain info bit with
               | Some (chain, Some inst) -> (chain, inst)
               | Some (chain, None) -> (chain, m.insts.(fst (func_range m s)))
               | None ->
                   ( [ s.fname ],
                     m.insts.(fst (func_range m s)) )
             in
             fail_at s inst
               (Printf.sprintf
                  "cap-contract: function '%s' declares fails %s but \
                   requires fails %s (unhandled %s; source: %s)%s"
                  s.fname (fails_mask_names accepted)
                  (fails_mask_names info.fails_required)
                  (fails_mask_names unhandled)
                  (String.concat " -> " chain)
                  (if is_root s then
                     "; entry policy does not widen a declared \
                      fails set"
                   else ""))
           end)
    infos_list

(* ------------------------------------------------------------------ *)
(* dump-cap: capability statistics (muse 84809, user request).
   Per function: declared/renounced/granted/direct/required/used
   capability sets, the shortest call chain that sources each
   required capability, and the entry-declaration coverage verdict.
   Rendered human-readable (text) and machine-readable (JSON,
   schema sa.cap-dump/1; a later fails effect can join the same
   table as a sibling field per function).

   Dump is an analysis, not the gate: it mirrors [check]'s masks
   (same classification/declared/root helpers) but reports an
   uncovered annotated function as verdict=uncovered instead of
   trapping, so the table stays printable for a failing module.
   Forged/macro assumes are not counted as grants and are listed
   in [invalid_assumes].  [check] in Referee.verify remains the
   enforcement path for build-asm/interp. *)

type dump_row = {
  d_name : string;
  d_annotated : bool;
  d_entry : bool;
  d_declared : int;
  d_renounced : int;
  d_grant : int;
  d_direct : int;
  d_required : int; (* charged to callers *)
  d_used : int; (* direct + callees' required *)
  d_missing : int;
  d_verdict : string;
  d_entry_coverage : bool option;
  d_callees : string list;
  d_sources : (string * string list) list;
  d_invalid_assumes : string list;
  (* fails effect (unit 3): declared = signature clause if any;
     direct = extern/indirect kinds at own call sites before
     handles; required = derived set charged upward after valid
     handles at each site; accepted = declared set, or all for a
     legacy root, else none; unhandled is only charged where a
     declaration or root exists (legacy helpers propagate). *)
  d_fails_declared : int option;
  d_fails_direct : int;
  d_fails_required : int;
  d_fails_handled : int;
  d_fails_accepted : int;
  d_fails_unhandled : int;
  d_fails_verdict : string;
  d_fails_sources : (string * string list) list;
}

let fails_list mask =
  List.filter_map
    (fun (kind, bit) -> if mask land bit <> 0 then Some kind else None)
    fails_kind_bits

let cap_list mask =
  (if mask land cap_fs_bit <> 0 then [ "cap_fs" ] else [])
  @ (if mask land cap_net_bit <> 0 then [ "cap_net" ] else [])

type dump_info = {
  di_sig : func_sig;
  di_annotated : bool;
  di_declared : int;
  di_renounced : int;
  mutable di_grant : int;
  mutable di_entry_grant : int;
  mutable di_direct : int;
  mutable di_asserted : int;
  mutable di_required : int;
  mutable di_callees : string list;
  mutable di_direct_sources : (int * string) list;
  mutable di_invalid : string list;
  mutable di_fails_direct : int;
  mutable di_fails_handled : int;
  mutable di_fails_required : int;
  (* (mask, handled-at-site, source) direct failure sites *)
  mutable di_fails_sites : (int * int * string) list;
  (* (callee, handled-at-site) edges *)
  mutable di_fails_edges : (string * int) list;
}

let dump_rows (m : module_) : dump_row list =
  let infos : (string, dump_info) Hashtbl.t = Hashtbl.create 64 in
  let order = ref [] in
  List.iter
    (fun s ->
       if has_body s && not (Hashtbl.mem infos s.fname) then begin
         let (annotated, declared, renounced) = declared_caps s in
         let info =
           { di_sig = s; di_annotated = annotated; di_declared = declared;
             di_renounced = renounced; di_grant = 0; di_entry_grant = 0;
             di_direct = 0; di_asserted = 0; di_required = 0;
             di_callees = []; di_direct_sources = []; di_invalid = [];
             di_fails_direct = 0; di_fails_handled = 0;
             di_fails_required = 0; di_fails_sites = [];
             di_fails_edges = [] }
         in
         Hashtbl.add infos s.fname info;
         order := info :: !order
       end)
    m.sigs;
  let infos_list = List.rev !order in
  let registry : (string, string * int) Hashtbl.t = Hashtbl.create 16 in
  let body_ranges =
    List.map (fun info -> func_range m info.di_sig) infos_list
  in
  Array.iteri
    (fun i inst ->
       match inst.body with
       | Register_contract { id; kind; line }
         when (not inst.from_macro)
              && not (List.exists (fun (lo, hi) -> i >= lo && i < hi)
                        body_ranges)
              && not (Hashtbl.mem registry id) ->
           Hashtbl.add registry id (kind, line)
       | _ -> ())
    m.insts;
  let contract_ok source want =
    match String.split_on_char ':' source with
    | [ "contract"; id; line_s ] ->
        (match (Hashtbl.find_opt registry id, int_of_string_opt line_s) with
         | Some (kind, line), Some n -> kind = want && line = n
         | _ -> false)
    | _ -> false
  in
  (* extern / cross-unit declarations may register their failure
     set in the signature (unit 3 layer (b)); that declaration
     wins over the backend classification table *)
  let extern_fails_declared : (string, int) Hashtbl.t =
    Hashtbl.create 16
  in
  List.iter
    (fun s ->
       match s.fails_declared with
       | Some mask when not (has_body s) ->
           if not (Hashtbl.mem extern_fails_declared s.fname) then
             Hashtbl.add extern_fails_declared s.fname mask
       | _ -> ())
    m.sigs;
  List.iter
    (fun info ->
       let s = info.di_sig in
       let (lo, hi) = func_range m s in
       let handled = ref 0 in (* valid handles seen so far *)
       for i = lo to hi - 1 do
         let inst = m.insts.(i) in
         match inst.body with
         | Call { func; _ } ->
             (match Hashtbl.find_opt infos func with
              | Some _ ->
                  info.di_fails_edges <-
                    info.di_fails_edges @ [ (func, !handled) ];
                  if not (List.mem func info.di_callees) then
                    info.di_callees <- info.di_callees @ [ func ]
              | None ->
                  let fmask =
                    match Hashtbl.find_opt extern_fails_declared func with
                    | Some mask -> mask
                    | None -> extern_fails_mask func
                  in
                  info.di_fails_direct <-
                    info.di_fails_direct lor fmask;
                  info.di_fails_sites <-
                    info.di_fails_sites @ [ (fmask, !handled, func) ];
                  let mask = extern_cap_mask func in
                  info.di_direct <- info.di_direct lor mask;
                  List.iter
                    (fun bit ->
                       if mask land bit <> 0 then
                         info.di_direct_sources <-
                           info.di_direct_sources @ [ (bit, func) ])
                    [ cap_fs_bit; cap_net_bit ])
         | Call_indirect _ ->
             info.di_fails_direct <-
               info.di_fails_direct lor fails_unknown_bit;
             info.di_fails_sites <-
               info.di_fails_sites
               @ [ (fails_unknown_bit, !handled, "indirect call") ]
         | Handle_fails { mask; source } ->
             if inst.from_macro then
               info.di_invalid <-
                 info.di_invalid
                 @ [ Printf.sprintf "handle fails=%s from %s"
                       (fails_mask_csv mask) source ]
             else if source = "entry_policy" && is_root s then begin
               handled := !handled lor mask;
               info.di_fails_handled <-
                 info.di_fails_handled lor mask
             end
             else if contract_ok source "fails" then begin
               handled := !handled lor mask;
               info.di_fails_handled <-
                 info.di_fails_handled lor mask
             end
             else
               info.di_invalid <-
                 info.di_invalid
                 @ [ Printf.sprintf "handle fails=%s from %s"
                       (fails_mask_csv mask) source ]
         | Assume_cap { cap; source } ->
             let bit =
               match cap with
               | "cap_fs" -> cap_fs_bit
               | "cap_net" -> cap_net_bit
               | _ -> 0
             in
             if bit = 0 || inst.from_macro then
               info.di_invalid <-
                 info.di_invalid
                 @ [ Printf.sprintf "assume_cap %s from %s" cap source ]
             else if source = "entry_policy" && is_root s then begin
               info.di_grant <- info.di_grant lor bit;
               info.di_entry_grant <- info.di_entry_grant lor bit
             end
             else if contract_ok source cap then
               info.di_grant <- info.di_grant lor bit
             else
               info.di_invalid <-
                 info.di_invalid
                 @ [ Printf.sprintf "assume_cap %s from %s" cap source ]
         | Assert_cap { cap } ->
             let bit =
               match cap with
               | "cap_fs" -> cap_fs_bit
               | "cap_net" -> cap_net_bit
               | _ -> 0
             in
             if bit <> 0 && not info.di_annotated then begin
               info.di_asserted <- info.di_asserted lor bit;
               info.di_direct_sources <-
                 info.di_direct_sources
                 @ [ (bit, "assert_cap " ^ cap) ]
             end
         | _ -> ()
       done)
    infos_list;
  (* fixpoint, same charging rule as [check] *)
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun info ->
         let want =
           if info.di_annotated then
             info.di_declared land lnot info.di_entry_grant
           else
             List.fold_left
               (fun acc callee ->
                  match Hashtbl.find_opt infos callee with
                  | Some ci -> acc lor ci.di_required
                  | None -> acc)
               (info.di_direct lor info.di_asserted)
               info.di_callees
         in
         if want <> info.di_required then begin
           info.di_required <- want;
           changed := true
         end)
      infos_list
  done;
  (* fails fixpoint: required = direct sites and callees' required,
     each minus the handles in effect at that call site *)
  let fchanged = ref true in
  while !fchanged do
    fchanged := false;
    List.iter
      (fun info ->
         let want =
           List.fold_left
             (fun acc (mask, handled_at, _) ->
                acc lor (mask land lnot handled_at))
             0 info.di_fails_sites
         in
         let want =
           List.fold_left
             (fun acc (callee, handled_at) ->
                match Hashtbl.find_opt infos callee with
                | Some ci ->
                    acc lor (ci.di_fails_required land lnot handled_at)
                | None -> acc)
             want info.di_fails_edges
         in
         if want <> info.di_fails_required then begin
           info.di_fails_required <- want;
           fchanged := true
         end)
      infos_list
  done;
  (* shortest call chain sourcing fails kind [bit] for [start] *)
  let fails_source_chain start bit =
    let queue = Queue.create () in
    let seen = Hashtbl.create 16 in
    Queue.add (start, [ start.di_sig.fname ]) queue;
    Hashtbl.add seen start.di_sig.fname ();
    let found = ref None in
    while !found = None && not (Queue.is_empty queue) do
      let (info, path) = Queue.pop queue in
      let direct =
        List.find_opt
          (fun (mask, handled_at, _) ->
             mask land bit <> 0 && handled_at land bit = 0)
          info.di_fails_sites
      in
      (match direct with
       | Some (_, _, src) -> found := Some (path @ [ src ])
       | None ->
           List.iter
             (fun (callee, handled_at) ->
                match Hashtbl.find_opt infos callee with
                | Some ci
                  when (not (Hashtbl.mem seen callee))
                       && handled_at land bit = 0
                       && ci.di_fails_required land bit <> 0 ->
                    Hashtbl.add seen callee ();
                    Queue.add (ci, path @ [ callee ]) queue
                | _ -> ())
             info.di_fails_edges)
    done;
    !found
  in
  let used_of info =
    List.fold_left
      (fun acc callee ->
         match Hashtbl.find_opt infos callee with
         | Some ci -> acc lor ci.di_required
         | None -> acc)
      (info.di_direct lor info.di_asserted)
      info.di_callees
  in
  (* shortest call chain sourcing [bit] for [start] *)
  let source_chain start bit =
    let queue = Queue.create () in
    let seen = Hashtbl.create 16 in
    Queue.add (start, [ start.di_sig.fname ]) queue;
    Hashtbl.add seen start.di_sig.fname ();
    let found = ref None in
    while !found = None && not (Queue.is_empty queue) do
      let (info, path) = Queue.pop queue in
      let direct =
        List.find_opt (fun (b, _) -> b = bit) info.di_direct_sources
      in
      (match direct with
       | Some (_, src) -> found := Some (path @ [ src ])
       | None ->
           if info != start && info.di_annotated
              && info.di_required land bit <> 0 then
             found :=
               Some (path @ [ cap_name bit ^ " token parameter" ])
           else
             List.iter
               (fun callee ->
                  match Hashtbl.find_opt infos callee with
                  | Some ci when not (Hashtbl.mem seen callee) ->
                      Hashtbl.add seen callee ();
                      Queue.add (ci, path @ [ callee ]) queue
                  | _ -> ())
               info.di_callees)
    done;
    !found
  in
  List.map
    (fun info ->
       let used = used_of info in
       let entry = is_root info.di_sig in
       let available =
         if info.di_annotated then info.di_declared lor info.di_grant
         else if entry then cap_all
         else used (* legacy non-root: requirement propagates up *)
       in
       let missing = used land lnot available in
       let verdict =
         if missing <> 0 then "uncovered"
         else if info.di_annotated then "covered"
         else if entry then "covered_entry_policy"
         else "propagated_to_caller"
       in
       let sources =
         List.filter_map
           (fun bit ->
              if info.di_required land bit = 0
                 && used land bit = 0 then None
              else
                match source_chain info bit with
                | Some chain -> Some (cap_name bit, chain)
                | None -> Some (cap_name bit, [ info.di_sig.fname ]))
           [ cap_fs_bit; cap_net_bit ]
       in
       let fails_declared = info.di_sig.fails_declared in
       let fails_accepted =
         match fails_declared with
         | Some mask -> mask
         | None -> if entry then fails_all else 0
       in
       let fails_unhandled =
         if fails_declared <> None || entry then
           info.di_fails_required land lnot fails_accepted
         else 0
       in
       let fails_verdict =
         if fails_unhandled <> 0 then "fails_unhandled"
         else if fails_declared <> None then "fails_covered"
         else if entry then "fails_covered_entry_policy"
         else "fails_propagated_to_caller"
       in
       let fails_sources =
         List.filter_map
           (fun (kind, bit) ->
              if info.di_fails_required land bit = 0 then None
              else
                match fails_source_chain info bit with
                | Some chain -> Some (kind, chain)
                | None -> Some (kind, [ info.di_sig.fname ]))
           fails_kind_bits
       in
       { d_name = info.di_sig.fname; d_annotated = info.di_annotated;
         d_entry = entry; d_declared = info.di_declared;
         d_renounced = info.di_renounced; d_grant = info.di_grant;
         d_direct = info.di_direct; d_required = info.di_required;
         d_used = used; d_missing = missing; d_verdict = verdict;
         d_entry_coverage =
           (if entry then Some (missing = 0) else None);
         d_callees = info.di_callees; d_sources = sources;
         d_invalid_assumes = info.di_invalid;
         d_fails_declared = fails_declared;
         d_fails_direct = info.di_fails_direct;
         d_fails_required = info.di_fails_required;
         d_fails_handled = info.di_fails_handled;
         d_fails_accepted = fails_accepted;
         d_fails_unhandled = fails_unhandled;
         d_fails_verdict = fails_verdict;
         d_fails_sources = fails_sources })
    infos_list

let dump_has_uncovered rows =
  List.exists
    (fun r ->
       r.d_missing <> 0 || r.d_invalid_assumes <> []
       || r.d_fails_unhandled <> 0)
    rows

let dump_text rows =
  let buf = Buffer.create 1024 in
  let uncovered =
    List.length (List.filter (fun r -> r.d_verdict = "uncovered") rows)
  in
  Printf.bprintf buf
    "cap-dump: %d functions, %d entry, %d uncovered\n"
    (List.length rows)
    (List.length (List.filter (fun r -> r.d_entry) rows))
    uncovered;
  List.iter
    (fun r ->
       Printf.bprintf buf
         "%s%s%s declared=%s renounced=%s grant=%s direct=%s \
          required=%s used=%s missing=%s verdict=%s entry_coverage=%s\n"
         r.d_name
         (if r.d_annotated then " annotated" else " legacy")
         (if r.d_entry then " entry" else "")
         (mask_names r.d_declared) (mask_names r.d_renounced)
         (mask_names r.d_grant) (mask_names r.d_direct)
         (mask_names r.d_required) (mask_names r.d_used)
         (mask_names r.d_missing) r.d_verdict
         (match r.d_entry_coverage with
          | Some true -> "covered"
          | Some false -> "uncovered"
          | None -> "-");
       (match r.d_callees with
        | [] -> ()
        | cs ->
            Printf.bprintf buf "  callees: %s\n" (String.concat ", " cs));
       List.iter
         (fun (cap, chain) ->
            Printf.bprintf buf "  %s source: %s\n" cap
              (String.concat " -> " chain))
         r.d_sources;
       Printf.bprintf buf
         "  fails_declared=%s fails_direct=%s fails_required=%s \
          fails_handled=%s fails_accepted=%s fails_unhandled=%s \
          fails_verdict=%s\n"
         (match r.d_fails_declared with
          | Some mask -> fails_mask_names mask
          | None -> "-")
         (fails_mask_names r.d_fails_direct)
         (fails_mask_names r.d_fails_required)
         (fails_mask_names r.d_fails_handled)
         (fails_mask_names r.d_fails_accepted)
         (fails_mask_names r.d_fails_unhandled)
         r.d_fails_verdict;
       List.iter
         (fun (kind, chain) ->
            Printf.bprintf buf "  fails %s source: %s\n" kind
              (String.concat " -> " chain))
         r.d_fails_sources;
       List.iter
         (fun bad ->
            Printf.bprintf buf "  invalid_assume: %s\n" bad)
         r.d_invalid_assumes)
    rows;
  Buffer.contents buf

let dump_json rows =
  let q s = "\"" ^ Trap.json_escape s ^ "\"" in
  let caps mask =
    "[" ^ String.concat "," (List.map q (cap_list mask)) ^ "]"
  in
  let fails mask =
    "[" ^ String.concat "," (List.map q (fails_list mask)) ^ "]"
  in
  let strs xs = "[" ^ String.concat "," (List.map q xs) ^ "]" in
  let row_json r =
    Printf.sprintf
      "{\"name\":%s,\"annotated\":%b,\"entry\":%b,\"declared\":%s,\
       \"renounced\":%s,\"grant\":%s,\"direct\":%s,\"required\":%s,\
       \"used\":%s,\"missing\":%s,\"verdict\":%s,\"entry_coverage\":%s,\
       \"callees\":%s,\"sources\":{%s},\"invalid_assumes\":%s,\
       \"fails_declared\":%s,\"fails_direct\":%s,\"fails_required\":%s,\
       \"fails_handled\":%s,\"fails_accepted\":%s,\
       \"fails_unhandled\":%s,\"fails_verdict\":%s,\
       \"fails_sources\":{%s}}"
      (q r.d_name) r.d_annotated r.d_entry (caps r.d_declared)
      (caps r.d_renounced) (caps r.d_grant) (caps r.d_direct)
      (caps r.d_required) (caps r.d_used) (caps r.d_missing)
      (q r.d_verdict)
      (match r.d_entry_coverage with
       | Some b -> string_of_bool b
       | None -> "null")
      (strs r.d_callees)
      (String.concat ","
         (List.map
            (fun (cap, chain) -> q cap ^ ":" ^ strs chain)
            r.d_sources))
      (strs r.d_invalid_assumes)
      (match r.d_fails_declared with
       | Some mask -> fails mask
       | None -> "null")
      (fails r.d_fails_direct) (fails r.d_fails_required)
      (fails r.d_fails_handled) (fails r.d_fails_accepted)
      (fails r.d_fails_unhandled) (q r.d_fails_verdict)
      (String.concat ","
         (List.map
            (fun (kind, chain) -> q kind ^ ":" ^ strs chain)
            r.d_fails_sources))
  in
  Printf.sprintf
    "{\"schema\":\"sa.cap-dump/1\",\"functions\":[%s],\"summary\":{\
     \"functions\":%d,\"entry\":%d,\"uncovered\":%d}}\n"
    (String.concat "," (List.map row_json rows))
    (List.length rows)
    (List.length (List.filter (fun r -> r.d_entry) rows))
    (List.length (List.filter (fun r -> r.d_verdict = "uncovered") rows))
