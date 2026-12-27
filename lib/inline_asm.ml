(* Leaf small-function inlining for the ASM backend (komodo perf
   list: small functions not inlined).  Expansion happens per caller
   inside emit_function: the caller body array is rewritten with
   callee bodies spliced in, registers/labels renamed per site, so
   every emit_function pre-scan (slots, reg_ty, alloc roots,
   cmp+br fusion) sees the expanded code.  The callee definition is
   still emitted normally; interp/referee are untouched.
   SA_NO_INLINE=1 disables (byte-identical output).

   Cold-compile budget (AQ, 2026-12-24): the historical defaults
   (body <= 128 insts, depth-2 on, +1024 added insts/caller) made
   emit_asm the joint-largest cold-build stage on SLA-frontend
   output: the frontend emits thousands of small helpers and tens
   of thousands of call sites per crate, so expansion multiplied
   the asm text (cli crate: 372k SA insts -> 95.0MB asm / 23.5MB
   .o) and every downstream stage (emit prescan, obj encode, as)
   paid for the copies, while the callee definition is emitted
   anyway.  Defaults are now body <= 16, depth-2 off, +256 added
   insts/caller -- still inlining the tiny wrappers that dominate
   call counts, without duplicating mid-size bodies per site.
   The historical expansion is one env combo away and reproduces
   the old output byte-for-byte:
     SA_INLINE_MAX_BODY=128 SA_INLINE_DEPTH2=1 SA_INLINE_MAX_ADDED=1024
   Semantics are budget-independent: every budget only chooses
   call vs splice for the same callee body (SA_NO_INLINE is the
   zero budget), which the test suite checks end-to-end. *)

open Syntax
open Sa_types

type plan = {
  m : module_;
  (* callee sig plus inner direct-call targets when the body holds
     up to max_inner_calls Calls (multi-call layer); [] = leaf.
     Second component is the first rejection reason, for the
     SA_PROFILE callsite-weighted counter.  First-cause counts are
     an upper bound on what relaxing one gate would unlock: a
     callee blocked by two gates is counted only under the first. *)
  verdict : (string, (func_sig * string list * bool) option * string option)
    Hashtbl.t;
  counting : bool;
  rejects : (string, int) Hashtbl.t;
  total_sites : int ref;
  expanded_sites : int ref;
  depth2 : bool;
  d2_expanded : int ref;
  max_body : int;
  max_added : int;
  max_inner : int;
  (* env switches read once in prepare (per module), not per
     distinct callee in check_inlineable; toggling between
     emit_asm calls still takes effect *)
  single_call : bool;
  multi_call : bool;
  fallible : bool;
  (* Exported-with-body callees inline like Normal (emit treats
     them identically; the definition and symbol stay).  A body
     holding call_indirect splices with the indirect call kept
     verbatim (apply wrappers), counted as an inner call. *)
  exported : bool;
  indirect : bool;
  (* functions in a call-graph SCC (self or mutual recursion):
     inlined registers each take a frame slot with no reuse, so
     depth-2 expansion in a recursive caller multiplies frame
     size per recursion level and deep recursion (5000 frames,
     komodo 33/55) overflows the 8MiB stack.  Recursive callers
     get no depth-2 and a small added budget. *)
  recursive : (string, unit) Hashtbl.t;
  stack_bytes : (string, int) Hashtbl.t;
  (* per-callee splice facts (body label set, inner fallible-call
     dst set), computed once per distinct callee: splice used to
     rescan the whole callee body twice per site on top of the
     renaming walk (76k sites on the cli crate).  Tables are
     read-only once stored. *)
  callee_facts :
    (string, (string, unit) Hashtbl.t * (string, unit) Hashtbl.t)
    Hashtbl.t;
  (* est_cost per callee name: site selection evaluated it up to
     three times per site (plus once per inner call), each paying
     a func_range binary search and a stack_bytes probe *)
  cost_cache : (string, int) Hashtbl.t;
}

type stats = { sites : int; expanded_insts : int }

let max_body_insts = 16
let max_sites_per_caller = 64
let max_added_per_caller = 256
let max_params = 24
let max_inner_args = 12
let max_inner_calls = 8

let env_int name default lo hi =
  match Sys.getenv_opt name with
  | Some v -> (match int_of_string_opt v with
               | Some n -> max lo (min hi n) | None -> default)
  | None -> default

(* Kosaraju SCC over defined functions, iterative (call chains in
   real modules are far deeper than the OCaml stack budget for a
   recursive Tarjan).  Returns names in a nontrivial SCC or with a
   self-edge. *)
let recursive_funcs m =
  let cap = max 64 (min 8192 (List.length m.sigs)) in
  let defined = Hashtbl.create cap in
  List.iter (fun (sg : func_sig) ->
    if has_body sg then Hashtbl.replace defined sg.fname sg) m.sigs;
  let edges = Hashtbl.create cap and redges = Hashtbl.create cap in
  let add tbl a b =
    match Hashtbl.find_opt tbl a with
    | Some l -> l := b :: !l
    | None -> Hashtbl.replace tbl a (ref [ b ]) in
  Hashtbl.iter (fun name sg ->
    let (lo, hi) = func_range m sg in
    for i = lo to hi - 1 do
      match m.insts.(i).body with
      | Call { func; _ } when Hashtbl.mem defined func ->
          add edges name func; add redges func name
      | _ -> ()
    done) defined;
  let visited = Hashtbl.create cap and order = ref [] in
  Hashtbl.iter (fun start _ ->
    if not (Hashtbl.mem visited start) then begin
      let stack = ref [ (start, false) ] in
      while !stack <> [] do
        match !stack with
        | [] -> ()
        | (n, expanded) :: rest ->
            stack := rest;
            if expanded then order := n :: !order
            else if not (Hashtbl.mem visited n) then begin
              Hashtbl.replace visited n ();
              stack := (n, true) :: !stack;
              List.iter (fun c -> stack := (c, false) :: !stack)
                (match Hashtbl.find_opt edges n with
                 | Some l -> !l | None -> [])
            end
      done
    end) defined;
  let comp = Hashtbl.create cap and recursive = Hashtbl.create 16 in
  List.iter (fun start ->
    if not (Hashtbl.mem comp start) then begin
      let members = ref [] in
      let stack = ref [ start ] in
      Hashtbl.replace comp start ();
      while !stack <> [] do
        match !stack with
        | [] -> ()
        | n :: rest ->
            stack := rest; members := n :: !members;
            List.iter (fun c ->
              if not (Hashtbl.mem comp c) then begin
                Hashtbl.replace comp c (); stack := c :: !stack
              end)
              (match Hashtbl.find_opt redges n with
               | Some l -> !l | None -> [])
      done;
      match !members with
      | [ single ] ->
          if List.mem single
               (match Hashtbl.find_opt edges single with
                | Some l -> !l | None -> [])
          then Hashtbl.replace recursive single ()
      | _ -> List.iter (fun n -> Hashtbl.replace recursive n ()) !members
    end) !order;
  recursive

let prepare m =
  let cap = max 64 (min 8192 (List.length m.sigs)) in
  { m; verdict = Hashtbl.create cap;
    counting = (match Sys.getenv_opt "SA_PROFILE" with
                  | None | Some "" -> false | Some _ -> true);
    rejects = Hashtbl.create 32; total_sites = ref 0;
    expanded_sites = ref 0;
    depth2 = (match Sys.getenv_opt "SA_INLINE_DEPTH2" with
              | Some "1" -> true | _ -> false);
    d2_expanded = ref 0;
    max_body = env_int "SA_INLINE_MAX_BODY" max_body_insts 0 512;
    max_added =
      env_int "SA_INLINE_MAX_ADDED" max_added_per_caller 0 8192;
    max_inner = env_int "SA_INLINE_MAX_INNER_CALLS" max_inner_calls 0 32;
    single_call = (match Sys.getenv_opt "SA_INLINE_SINGLE_CALL" with
                   | Some "0" -> false | _ -> true);
    multi_call = (match Sys.getenv_opt "SA_INLINE_MULTI_CALL" with
                  | Some "0" -> false | _ -> true);
    fallible = (match Sys.getenv_opt "SA_INLINE_FALLIBLE" with
                | Some "0" -> false | _ -> true);
    exported = (match Sys.getenv_opt "SA_INLINE_EXPORTED" with
                | Some "0" -> false | _ -> true);
    indirect = (match Sys.getenv_opt "SA_INLINE_INDIRECT" with
                | Some "0" -> false | _ -> true);
    recursive = recursive_funcs m; stack_bytes = Hashtbl.create cap;
    callee_facts = Hashtbl.create cap;
    cost_cache = Hashtbl.create cap }

let count_reject plan reason =
  if plan.counting then
    Hashtbl.replace plan.rejects reason
      (1 + (match Hashtbl.find_opt plan.rejects reason with
            | Some n -> n | None -> 0))

(* [inline] profile line: sites seen, sites expanded, then
   rejection reasons weighted by callsite, descending.  Empty
   when counting is off or no callsite was seen. *)
let profile_line plan =
  if not plan.counting || !(plan.total_sites) = 0 then ""
  else begin
    let rows =
      Hashtbl.fold (fun r n acc -> (r, n) :: acc) plan.rejects []
      |> List.sort (fun (_, a) (_, b) -> compare b a)
    in
    let b = Buffer.create 128 in
    Printf.bprintf b "[inline] sites=%d expanded=%d d2=%d"
      !(plan.total_sites) !(plan.expanded_sites)
      !(plan.d2_expanded);
    List.iter (fun (r, n) -> Printf.bprintf b " %s=%d" r n) rows;
    Buffer.add_char b '\n';
    Buffer.contents b
  end

let body_allowed = function
  | Op _ | Assign _ | Load _ | Store _ | Ptr_add _ | Borrow _
  | Move_inst _ | Release _ | Jmp _ | Br _ | Br_null _ | Label _
  | Return _ | Raw_cast _ | Assume_safe _ | Assume_borrow _
  | Transfer _ -> true
  (* pure-rename batch: none of these touch rsp/frame/return or
     status slots; emit-time fresh labels (memcpy overlap, rmw CAS
     loop) come from the caller ctx counter, so multiple sites
     cannot collide.  Panic exits the process, never returns. *)
  | Fence _ | Rdtsc _ | Panic _ | Panic_msg _
  | Memcpy _ | Memset _ | Memmove _
  | Atomic_load _ | Atomic_store _ | Cmpxchg _ | Atomic_rmw _ -> true
  (* heap/arena alloc, plus immediate stack_alloc: since 8811 an
     immediate stack_alloc is a frame-fixed area (zeroed per
     execution, no rsp movement), so splicing it into the caller
     just renames the dst and the caller frame gains that area;
     loop reuse re-zeroes exactly like a fresh callee frame.
     Dynamic / oversized stack_alloc still subtracts rsp and is
     reclaimed only at the epilogue, so it stays rejected.
     Total immediate stack bytes per callee are capped in
     check_inlineable, and recursive callers reject stack sites
     in expand_function (area would persist per recursion level
     instead of being transient in the callee frame). *)
  | Alloc { stack = false; _ } -> true
  | Alloc { stack = true; size = (Imm n | Imm_u n); _ }
    when n > 0L && n <= 1048576L -> true
  (* Try_op/Try_bare rewritten at the site (fallible F: caller
     dst status/payload; non-fallible F: dst=status, payload
     dropped, matching the non-inlined ASM baseline where Try
     jumps to F's ret label with rax=status and the caller only
     reads rax); spliced verbatim they would jump to the caller
     ret label and skip the rest of the caller.  Checked in
     check_inlineable. *)
  | Try_op _ | Try_bare _ -> true
  (* call_indirect kept verbatim with renamed dst/fn/args in
     splice; gated by plan.indirect in check_inlineable *)
  | Call_indirect _ -> true
  | _ -> false

(* multi-direct-Call layer: F may hold up to max_inner_calls Calls
   to G1..Gn (v1 was exactly one),
   expanded into the caller with the inner Call preserved verbatim
   (no transitive expansion).  G must have a known signature, be
   non-fallible / non-variadic / non-V128, take <=12 args (stack
   args go through the same emit_call path as a caller call), and
   not be F itself.  A Return that directly returns the inner dst
   (or a one-step Assign copy of it) requires G.return_ty =
   F.return_ty, because the caller dst type would otherwise be
   inferred from G instead of F (alias-op signedness).
   V128 params are excluded on both layers: slots are 8 bytes, so
   the param Assign copy would truncate and the type hint would
   propagate V128 into alias-op masking. *)
let max_inline_stack_bytes = 8192

(* total frame-fixed stack area a callee would add to a caller:
   per dst the max rounded immediate size, mirroring emit's
   stack_areas accounting *)
let stack_bytes_of plan (s : func_sig) =
  match Hashtbl.find_opt plan.stack_bytes s.fname with
  | Some n -> n
  | None ->
  let (lo, hi) = func_range plan.m s in
  let areas = Hashtbl.create 8 in
  for i = lo to hi - 1 do
    match plan.m.insts.(i).body with
    | Alloc { dst; size = (Imm n | Imm_u n); stack = true; _ }
      when n > 0L && n <= 1048576L ->
        let sz = ((Int64.to_int n + 15) / 16) * 16 in
        (match Hashtbl.find_opt areas dst with
         | Some old when old >= sz -> ()
         | _ -> Hashtbl.replace areas dst sz)
    | _ -> ()
  done;
  let total = Hashtbl.fold (fun _ sz acc -> acc + sz) areas 0 in
  Hashtbl.replace plan.stack_bytes s.fname total;
  total

(* hark sla-size: the SLA frontend outlines deep copies of
   large aggregates into shared helpers (__sla_deepcopy_<T>,
   __sla_vcopy_<elem>) precisely to stop per-site expansion;
   splicing them back at every call site undoes that (measured
   on runner_routing: 3.74 MB text with no inlining vs 9.15 MB
   with leaf inlining).  The frontend only outlines expansions
   of >= 64 SA lines, so the call is cheap relative to the body.
   SA_INLINE_SLA_COPY=1 restores the old behaviour. *)
let is_sla_copy_helper =
  let off = Sys.getenv_opt "SA_INLINE_SLA_COPY" <> None in
  fun n ->
    (not off)
    && (let pre p =
          String.length n > String.length p
          && String.sub n 0 (String.length p) = p
        in
        pre "__sla_deepcopy_" || pre "__sla_vcopy_"
        (* phase 2/2b: shared byte-move and release helpers *)
        || pre "__sla_move_" || pre "__sla_release_"
        || pre "__sla_reldup_" || pre "__sla_relelems_")

let rec check_inlineable plan (s : func_sig) =
  let reject r = (None, Some r) in
  (* GC intrinsics with a dedicated emit-time fast path
     (emit_asm modify/alloc_st inline): generic splicing of a
     same-unit definition would bypass that contract entirely
     (komodo 79959/80131: the alloc_st test stub was spliced
     into main, so early calls never reached the fast path).
     The plain call stays correct under SA_NO_*_INLINE=1. *)
  if s.fname = "ocaml_alloc_st" || s.fname = "ocaml_modify_st"
  then reject "gc_intrinsic"
  else if (match s.fkind with
      | Normal -> false
      | Exported -> not plan.exported
      | Ffi_wrapper | External | Exported_decl | Test_func | Gpu -> true)
  then reject
      ("sig_kind_" ^ (match s.fkind with
                      | Normal -> "normal" | Exported -> "exported"
                      | External -> "external"
                      | Exported_decl -> "export_decl"
                      | Ffi_wrapper -> "ffi" | Test_func -> "test"
                      | Gpu -> "gpu"))
  else if s.is_variadic then reject "variadic"
  else if s.ignored then reject "ignored"
  else if s.should_panic then reject "should_panic"
  else if s.return_fallible && not (plan.fallible) then
    reject "fallible"
  else if s.return_ty = V128 then reject "v128_ret"
  else if List.exists (fun p -> p.pty = V128) s.params then
    reject "v128_param"
  else if List.length s.params > max_params then reject "params_gt"
  else if is_sla_copy_helper s.fname then reject "sla_copy_helper"
  else begin
    let (lo, hi) = func_range plan.m s in
    let count = ref 0 in
    let bad = ref (if hi > lo then None else Some "empty_body") in
    let calls = ref [] in
    let indirects = ref [] in
    let returns = ref [] in
    let copies = ref [] in
    let try_srcs = ref [] in
    let call_idx = ref [] in
    for i = lo to hi - 1 do
      let b = plan.m.insts.(i).body in
      (match b with Label _ -> () | _ -> incr count);
      (match b with
       | Call { dst; func; args } ->
           calls := (dst, func, args) :: !calls;
           (match dst with
            | Some d -> call_idx := (d, i) :: !call_idx | None -> ())
       | Call_indirect { dst; args; _ } ->
           indirects := (dst, args) :: !indirects
       | Return (Some (Reg r)) -> returns := r :: !returns
       | Assign { dst; src = Reg r } -> copies := (dst, r) :: !copies
       | Try_op { src; _ } -> try_srcs := (src, i) :: !try_srcs
       | Try_bare src -> try_srcs := (src, i) :: !try_srcs
       | _ -> ());
      if !bad = None && not (body_allowed b) then
        (match b with
         | Call _ -> ()
         | _ -> bad := Some ("body:" ^ inst_kind_name (kind_tag b)));
      if !bad = None && not plan.indirect then
        (match b with
         | Call_indirect _ -> bad := Some "body:call_indirect"
         | _ -> ());
      if !bad = None then
        (match b with
         | Return (Some _) when s.return_ty = Void ->
             bad := Some "return_void_mismatch"
         | Return None when s.return_ty <> Void ->
             bad := Some "return_void_mismatch"
         | _ -> ())
    done;
    (* Try rewrite needs a src defined by an inner fallible call
       in this body, textually before the Try (the rewrite loads
       the status slot, which emit only marks once the inner call
       has been emitted); a fallible param or copy has no status
       slot here. *)
    let fallible_dsts =
      List.fold_left
        (fun acc (dst, gname, _) ->
           match (dst, find_sig plan.m gname) with
           | Some d, Some g when g.return_fallible -> d :: acc
           | _ -> acc)
        [] !calls
    in
    let bad =
      match !bad with
      | Some _ -> !bad
      | None when List.exists
                    (fun (src, _) -> not (List.mem src fallible_dsts))
                    !try_srcs ->
          Some "try_src"
      | None when List.exists
                    (fun (src, ti) ->
                       match List.assoc_opt src !call_idx with
                       | Some ci -> ci > ti | None -> true)
                    !try_srcs ->
          Some "try_order"
      | None -> None
    in
    match bad with
    | Some r -> reject r
    | None when stack_bytes_of plan s > max_inline_stack_bytes ->
        reject "stack_bytes_gt"
    | None ->
        if !count > plan.max_body then reject (if !count <= 16 then "body_1_16" else if !count <= 32 then "body_17_32" else if !count <= 64 then "body_33_64" else if !count <= 128 then "body_65_128" else if !count <= 256 then "body_129_256" else "body_gt256")
        else
          let ncalls = List.length !calls + List.length !indirects in
          if ncalls = 0 then (Some (s, [], !try_srcs <> []), None)
          else if ncalls > plan.max_inner then reject (if ncalls <= 8 then "multi_5_8" else if ncalls <= 16 then "multi_9_16" else "multi_gt16")
          else if ncalls >= 1 && not (plan.single_call) then
            reject "single_disabled"
          else if ncalls > 1 && not (plan.multi_call) then
            reject "multi_disabled"
          else begin
            (* validate every inner call with the single-call rules;
               first failure wins, in body order *)
            let rec check_all = function
              | [] -> None
              | (dst, gname, args) :: rest ->
                  (match find_sig plan.m gname with
                   | None -> Some "inner_unknown"
                   | Some g ->
                       if gname = s.fname then Some "inner_self"
                       else if g.return_fallible
                               && not (plan.fallible) then
                         Some "inner_fallible"
                       else if g.is_variadic then Some "inner_variadic"
                       else if g.return_ty = V128 then
                         Some "inner_v128_ret"
                       else if List.exists
                                 (fun p -> p.pty = V128) g.params
                       then Some "inner_v128_param"
                       else if (match g.fkind with
                                | Normal | External | Exported
                                | Exported_decl -> false
                                | Ffi_wrapper | Test_func | Gpu -> true)
                       then Some "inner_kind"
                       else if List.length args > max_inner_args then
                         Some "inner_args_gt"
                       else if List.length args
                               <> List.length g.params then
                         Some "inner_arity"
                       else if g.return_ty = Void && dst <> None then
                         Some "inner_void_dst"
                       else begin
                         let passthrough =
                           match dst with
                           | None -> false
                           | Some d ->
                               (* transitive closure: regs that flow
                                  into a Return through Assign copies;
                                  a two-step copy chain propagates
                                  G's type to the caller dst just as
                                  a direct return does *)
                               let seen = Hashtbl.create 16 in
                               let rec reach r =
                                 if Hashtbl.mem seen r then false
                                 else begin
                                   Hashtbl.replace seen r ();
                                   List.mem r !returns
                                   || List.exists
                                        (fun (cd, cr) ->
                                           cr = r && reach cd)
                                        !copies
                                 end
                               in
                               reach d
                         in
                         if passthrough
                            && g.return_ty <> s.return_ty then
                           Some "passthrough_ty"
                         else check_all rest
                       end)
            in
            let check_indirects =
              let reach_return d =
                let seen = Hashtbl.create 16 in
                let rec reach r =
                  if Hashtbl.mem seen r then false
                  else begin
                    Hashtbl.replace seen r ();
                    List.mem r !returns
                    || List.exists
                         (fun (cd, cr) -> cr = r && reach cd)
                         !copies
                  end
                in
                reach d
              in
              let rec go = function
                | [] -> None
                | (dst, args) :: rest ->
                    if List.length args > max_inner_args then
                      Some "inner_args_gt"
                    else if (match dst with
                             | Some d ->
                                 (* emit infers an indirect dst as
                                    I64; if it flows into Return the
                                    caller dst would lose F's type *)
                                 reach_return d
                                 && s.return_ty <> I64
                             | None -> false)
                    then Some "passthrough_ty"
                    else go rest
              in
              go (List.rev !indirects)
            in
            match (match check_all (List.rev !calls) with
                   | Some r -> Some r
                   | None -> check_indirects) with
            | Some r -> reject r
            | None ->
                (* If every inner callee is itself leaf-inlineable,
                   F's own expansion already splices them, so F is
                   one cheap call; splicing F into the caller would
                   resurrect ncalls real calls (measured: 4-leaf
                   wrapper 0.117s -> 0.174s).  Only multi-inline
                   when some inner call stays a real call anyway. *)
                let inner_leaf_inlineable gname =
                  match find_sig plan.m gname with
                  | None -> false
                  | Some gs ->
                      let (glo, ghi) = func_range plan.m gs in
                      let has_call = ref false in
                      for i = glo to ghi - 1 do
                        match plan.m.insts.(i).body with
                        | Call _ | Call_indirect _ -> has_call := true
                        | _ -> ()
                      done;
                      not !has_call && is_inlineable plan gname
                in
                if ncalls > 1 && not plan.depth2
                   && !indirects = []
                   && List.for_all
                        (fun (_, g, _) -> inner_leaf_inlineable g)
                        !calls
                then reject "multi_inner_leaf"
                else
                  (Some (s, List.map (fun (_, g, _) -> g) !calls,
                         !try_srcs <> []),
                   None)
          end
  end

and inlineable plan name =
  match Hashtbl.find_opt plan.verdict name with
  | Some v -> v
  | None ->
      let v =
        match find_sig plan.m name with
        | Some s -> check_inlineable plan s
        | None -> (None, Some "unknown_sig")
      in
      Hashtbl.replace plan.verdict name v;
      v

and is_inlineable plan name = fst (inlineable plan name) <> None

let expand_function plan (caller : func_sig) =
  let m = plan.m in
  let (lo, hi) = func_range m caller in
  (* range view into m.insts: no per-function Array.sub copy;
     sites = 0 returns the view, expansion materialises [out] *)
  (* caller label prefixes, to keep renamed labels collision-free.
     Lazy: most functions expand nothing (leaf helpers are the
     inline targets, not callers of inlineable code), and building
     the label tables plus consing every instruction into [out]
     only to discard it when sites = 0 was pure allocation. *)
  let caller_inl_prefixes =
    lazy
      (let prefixes = Hashtbl.create 16 in
       for i = lo to hi - 1 do
         let inst = m.insts.(i) in
         (match inst.body with
            | Label l ->
                let n = String.length l in
                if n > 4 && String.sub l 0 3 = "inl" then begin
                  let j = ref 3 in
                  while !j < n && l.[!j] >= '0' && l.[!j] <= '9' do
                    incr j
                  done;
                  if !j > 3 && !j < n && l.[!j] = '_' then
                    match int_of_string_opt (String.sub l 3 (!j - 3)) with
                    | Some id -> Hashtbl.replace prefixes id ()
                    | None -> ()
                end
            | _ -> ())
       done;
       prefixes)
  in
  let out = ref [] in
  let hints = ref [] in
  let sites = ref 0 and added = ref 0 in
  let caller_recursive = Hashtbl.mem plan.recursive caller.fname in
  let added_cap =
    if caller_recursive then min 128 plan.max_added else plan.max_added in
  let depth2_ok = plan.depth2 && not caller_recursive in
  let site_id = ref 0 in
  let push inst = out := inst :: !out in
  let est_cost (g : func_sig) =
    match Hashtbl.find_opt plan.cost_cache g.fname with
    | Some c -> c
    | None ->
        let (glo, ghi) = func_range m g in
        let c =
          (ghi - glo) + List.length g.params + 8
          + stack_bytes_of plan g / 64
        in
        Hashtbl.replace plan.cost_cache g.fname c;
        c
  in
  let rec splice ~depth ~chain inst dst callee args has_try =
           incr sites;
           (* unique site id whose label prefix cannot collide *)
           let rec fresh_id () =
             incr site_id;
             (* caller label prefixes precomputed once per caller:
                the old scan was O(sites * caller_labels) with a
                substring allocation per label per site *)
             if Hashtbl.mem (Lazy.force caller_inl_prefixes) !site_id
             then fresh_id () else !site_id
           in
           let sid = fresh_id () in
           (* Renames were Printf.sprintf per occurrence (format
              machinery + a fresh long string per use, cli emit
              minor 278M words).  Memoise per splice over a
              prebuilt prefix: one concat per distinct reg/label,
              every occurrence shares the string object. *)
           (* keep the historical renamed spelling exactly
              (callee name included): frame stack-area offsets are
              assigned in Hashtbl iteration order over renamed
              dsts, so a shorter name permutes slot layout and
              breaks asm/.o byte equivalence *)
           let rn_prefix =
             "inl" ^ string_of_int sid ^ "\000" ^ callee.fname ^ "\000"
           in
           let rn_tbl = Hashtbl.create 16 in
           let rn r =
             match Hashtbl.find_opt rn_tbl r with
             | Some v -> v
             | None ->
                 let v = rn_prefix ^ r in
                 Hashtbl.replace rn_tbl r v; v
           in
           let borrow_tbl : (string, string) Hashtbl.t option ref =
             ref None in
           let lab_prefix = "inl" ^ string_of_int sid ^ "_" in
           let lab_tbl = Hashtbl.create 8 in
           let lab l =
             match Hashtbl.find_opt lab_tbl l with
             | Some v -> v
             | None ->
                 let v = lab_prefix ^ l in
                 Hashtbl.replace lab_tbl l v; v
           in
           (* end label must not collide with a renamed body label
              (body "end:" would rename to the same name) *)
           let (body_labels, fallible_dsts) =
             match Hashtbl.find_opt plan.callee_facts callee.fname with
             | Some facts -> facts
             | None ->
                 let (clo0, chi0) = func_range m callee in
                 let labels = Hashtbl.create 16 in
                 let fallible = Hashtbl.create 8 in
                 for i = clo0 to chi0 - 1 do
                   match m.insts.(i).body with
                   | Label l -> Hashtbl.replace labels l ()
                   | Call { dst = Some d; func; _ } ->
                       (match find_sig m func with
                        | Some g when g.return_fallible ->
                            Hashtbl.replace fallible d ()
                        | _ -> ())
                   | _ -> ()
                 done;
                 let facts = (labels, fallible) in
                 Hashtbl.replace plan.callee_facts callee.fname facts;
                 facts
           in
           let fresh_lab base =
             let rec pick k =
               let cand =
                 if k = 0 then base else base ^ "_" ^ string_of_int k in
               if Hashtbl.mem body_labels cand then pick (k + 1)
               else lab cand
             in
             pick 0
           in
           let end_lab = fresh_lab "end" in
           let rv = function Reg r -> Reg (rn r) | v -> v in
           (* fallible expansion state: inner fallible call dsts
              (original names) whose status slot Return/Try reads,
              in body order like emit's fallible_regs marking *)
           let try_id = ref 0 in
           let status_name r = r ^ "\000status" in
           (* Fresh ret register for fallible F and for
              non-fallible F containing Try: Return/Try write ret
              (+ ret status), one copy at the end label writes the
              caller dst.  Hinting ret (unique renamed name) gives
              the end copy the callee return type without pinning
              the caller dst type for the whole caller (a reused
              dst redefined later must re-infer, as the baseline
              Call def would). *)
           let use_ret =
             dst <> None && (callee.return_fallible || has_try) in
           let ret_reg = rn "\000ret" in
           if use_ret then
             hints := (ret_reg, callee.return_ty) :: !hints;
           let push_assign ci dst src =
             push { ci with body = Assign { dst; src } }; incr added
           in
           (* params: Assign copies + type hints so reg_ty inference
              keeps the callee param type (u32 alias-op signedness) *)
           List.iter2
             (fun (p : param) (a : call_arg) ->
                hints := (rn p.pname, p.pty) :: !hints;
                push { inst with
                       body = Assign { dst = rn p.pname; src = a.aval } };
                incr added)
             callee.params args;
           let (clo, chi) = func_range m callee in
           for i = clo to chi - 1 do
             let ci = m.insts.(i) in
             let body =
               match ci.body with
               | Op { dst; op; a; b; c; target_ty } ->
                   Some (Op { dst = rn dst; op; a = rv a;
                              b = Option.map rv b; c = Option.map rv c;
                              target_ty })
               | Assign { dst; src } ->
                   Some (Assign { dst = rn dst; src = rv src })
               | Load { dst; base; offset; ty; is_take } ->
                   Some (Load { dst = rn dst; base = rn base; offset; ty;
                                is_take })
               | Store { base; offset; value; ty; move } ->
                   Some (Store { base = rn base; offset; value = rv value; ty; move })
               | Ptr_add { dst; base; off } ->
                   Some (Ptr_add { dst = rn dst; base = rn base; off = rv off })
               | Borrow { dst; src; mut } ->
                   (* src naming a @const is not a register;
                      memoised per splice in lab_tbl's sibling:
                      rn_tbl cannot hold it (a same-named register
                      elsewhere must still rename) *)
                   let borrow_tbl =
                     match !borrow_tbl with
                     | Some t -> t
                     | None ->
                         let t = Hashtbl.create 4 in
                         borrow_tbl := Some t; t
                   in
                   let src' =
                     match Hashtbl.find_opt borrow_tbl src with
                     | Some v -> v
                     | None ->
                         let v =
                           if find_const m src <> None then src
                           else rn src
                         in
                         Hashtbl.replace borrow_tbl src v; v
                   in
                   Some (Borrow { dst = rn dst; src = src'; mut })
               | Move_inst r -> Some (Move_inst (rn r))
               | Release r -> Some (Release (rn r))
               | Jmp l -> Some (Jmp (lab l))
               | Br { cond; then_label; else_label } ->
                   Some (Br { cond = rn cond; then_label = lab then_label;
                              else_label = lab else_label })
               | Br_null { reg; null_label; notnull_label } ->
                   Some (Br_null { reg = rn reg; null_label = lab null_label;
                                   notnull_label = lab notnull_label })
               | Label l -> Some (Label (lab l))
               | Return (Some v) ->
                   (match dst with
                    | Some d ->
                        let tgt = if use_ret then ret_reg else d in
                        push_assign ci tgt (rv v);
                        if callee.return_fallible then
                          push_assign ci (status_name tgt)
                            (match v with
                             | Reg r when Hashtbl.mem fallible_dsts r ->
                                 Reg (status_name (rn r))
                             | _ -> Imm 0L)
                    | None -> ());
                   Some (Jmp end_lab)
               | Return None ->
                   (match dst with
                    | Some d when callee.return_fallible ->
                        let tgt = if use_ret then ret_reg else d in
                        push_assign ci tgt (Imm 0L);
                        push_assign ci (status_name tgt) (Imm 0L)
                    | _ -> ());
                   Some (Jmp end_lab)
               | Try_op { dst = tdst; src } ->
                   incr try_id;
                   let streg = rn (src ^ "\000trystatus") in
                   let err_lab =
                     fresh_lab ("tryerr" ^ string_of_int !try_id) in
                   let ok_lab =
                     fresh_lab ("tryok" ^ string_of_int !try_id) in
                   push { ci with body = Load
                            { dst = streg; base = rn src;
                              offset = 0L; ty = I64;
                              is_take = false } };
                   incr added;
                   push { ci with body = Br
                            { cond = streg; then_label = err_lab;
                              else_label = ok_lab } };
                   incr added;
                   push { ci with body = Label err_lab };
                   incr added;
                   (match dst with
                    | Some d when callee.return_fallible ->
                        let tgt = if use_ret then ret_reg else d in
                        push_assign ci tgt (Reg (rn src));
                        push_assign ci (status_name tgt) (Reg streg)
                    | Some _ ->
                        (* non-fallible F: baseline dst=status,
                           payload dropped, no status slot write
                           (writing it would mark fallible_regs) *)
                        push_assign ci ret_reg (Reg streg)
                    | None -> ());
                   push { ci with body = Jmp end_lab };
                   incr added;
                   push { ci with body = Label ok_lab };
                   incr added;
                   push_assign ci (rn tdst) (Reg (rn src));
                   None
               | Try_bare src ->
                   incr try_id;
                   let streg = rn (src ^ "\000trystatus") in
                   let err_lab =
                     fresh_lab ("tryerr" ^ string_of_int !try_id) in
                   let ok_lab =
                     fresh_lab ("tryok" ^ string_of_int !try_id) in
                   push { ci with body = Load
                            { dst = streg; base = rn src;
                              offset = 0L; ty = I64;
                              is_take = false } };
                   incr added;
                   push { ci with body = Br
                            { cond = streg; then_label = err_lab;
                              else_label = ok_lab } };
                   incr added;
                   push { ci with body = Label err_lab };
                   incr added;
                   (match dst with
                    | Some d when callee.return_fallible ->
                        let tgt = if use_ret then ret_reg else d in
                        push_assign ci tgt (Reg (rn src));
                        push_assign ci (status_name tgt) (Reg streg)
                    | Some _ -> push_assign ci ret_reg (Reg streg)
                    | None -> ());
                   push { ci with body = Jmp end_lab };
                   incr added;
                   push { ci with body = Label ok_lab };
                   incr added;
                   None
               | Raw_cast { dst; src } ->
                   Some (Raw_cast { dst = rn dst; src = rn src })
               | Assume_safe { dst; src } ->
                   Some (Assume_safe { dst = rn dst; src = rn src })
               | Assume_borrow { dst; src; mut } ->
                   Some (Assume_borrow { dst = rn dst; src = rn src; mut })
               | Assume_cap _ | Assert_cap _ | Register_contract _ | Handle_fails _ as b ->
                   Some b
               | Assume_pred { reg; op; bound; source } ->
                   Some
                     (Assume_pred
                        { reg = rn reg; op; bound = rv bound; source })
               | Assert_pred { reg; op; bound } ->
                   Some (Assert_pred { reg = rn reg; op; bound = rv bound })
               | Transfer { container; value_reg } ->
                   Some (Transfer { container = rn container;
                                    value_reg = rn value_reg })
               | Alloc { dst; size; stack; arena; nozero } ->
                   Some (Alloc { dst = rn dst; size = rv size; stack; arena; nozero })
               | Call_indirect { dst; fn; args; carried_sig } ->
                   Some (Call_indirect
                           { dst = Option.map rn dst; fn = rv fn;
                             args = List.map
                                      (fun (a : call_arg) ->
                                         { a with aval = rv a.aval })
                                      args;
                             carried_sig })
               | Call { dst; func; args } ->
                   let renamed_args =
                     List.map
                       (fun (a : call_arg) ->
                          { a with aval = rv a.aval }) args in
                   let keep =
                     Some (Call { dst = Option.map rn dst; func;
                                  args = renamed_args }) in
                   if depth >= 2 || not depth2_ok then keep
                   else
                     (match inlineable plan func with
                      | (Some (g, g_inners, g_try), _)
                        when not (List.mem func (callee.fname :: chain))
                             && List.for_all
                                  (fun n ->
                                     not (List.mem n
                                            (callee.fname :: chain)))
                                  g_inners
                             && List.length args
                                = List.length g.params
                             && not (g.return_ty = Void && dst <> None)
                             && not (g.return_fallible && dst = None)
                             && not (g_try && not g.return_fallible
                                     && dst <> None
                                     && (g.return_ty = F32
                                         || g.return_ty = F64))
                             && !sites < max_sites_per_caller
                             && !added + est_cost g
                                <= added_cap ->
                          if plan.counting then incr plan.d2_expanded;
                          splice ~depth:2
                            ~chain:(callee.fname :: chain) ci
                            (Option.map rn dst) g renamed_args g_try;
                          None
                      | _ ->
                          count_reject plan "d2_keep";
                          keep)
               | Fence o -> Some (Fence o)
               | Rdtsc dst -> Some (Rdtsc (rn dst))
               | Panic v -> Some (Panic (rv v))
               | Panic_msg { code; msg; len } ->
                   Some (Panic_msg { code = rv code;
                                     msg = Option.map rv msg;
                                     len = Option.map rv len })
               | Memcpy { dst; src; n } ->
                   Some (Memcpy { dst = rv dst; src = rv src; n = rv n })
               | Memmove { dst; src; n } ->
                   Some (Memmove { dst = rv dst; src = rv src; n = rv n })
               | Memset { dst; val_byte; n } ->
                   Some (Memset { dst = rv dst; val_byte = rv val_byte;
                                  n = rv n })
               | Atomic_load { dst; base; offset; ty; ordering } ->
                   Some (Atomic_load { dst = rn dst; base = rn base;
                                       offset; ty; ordering })
               | Atomic_store { base; offset; value; ordering; ty; move } ->
                   Some (Atomic_store { base = rn base; offset;
                                        value = rv value; ordering; ty; move })
               | Cmpxchg { dst; ok; base; offset; expected; new_value;
                           ty; succ_ordering; fail_ordering } ->
                   Some (Cmpxchg { dst = rn dst; ok = Option.map rn ok;
                                   base = rn base; offset;
                                   expected = rv expected;
                                   new_value = rv new_value; ty;
                                   succ_ordering; fail_ordering })
               | Atomic_rmw { dst; base; offset; value; rmw_op;
                              ordering; ty } ->
                   Some (Atomic_rmw { dst = rn dst; base = rn base;
                                      offset; value = rv value; rmw_op;
                                      ordering; ty })
               | _ -> None (* unreachable: whitelist checked *)
             in
             match body with
             | Some b -> push { ci with body = b }; incr added
             | None -> ()
           done;
           push { inst with body = Label end_lab };
           incr added;
           (match dst with
            | Some d when use_ret ->
                push { inst with
                       body = Assign { dst = d; src = Reg ret_reg } };
                incr added;
                if callee.return_fallible then begin
                  push { inst with
                         body = Assign
                           { dst = status_name d;
                             src = Reg (status_name ret_reg) } };
                  incr added
                end
            | _ -> ())
  in
  let started = ref false in
  for idx = lo to hi - 1 do
    let inst = m.insts.(idx) in
       let expanded =
         match inst.body with
         | Call { dst; func; args } ->
             if plan.counting then incr plan.total_sites;
             if !sites >= max_sites_per_caller
                || !added >= added_cap
             then begin
               count_reject plan "site_budget"; None
             end else
               (match inlineable plan func with
                | (Some (callee, inners, has_try), _) ->
                    if func = caller.fname
                       || List.mem caller.fname inners
                    then begin
                      count_reject plan "site_self"; None
                    end else if caller_recursive
                                && stack_bytes_of plan callee > 0
                    then begin
                      count_reject plan "site_stack_recursive"; None
                    end else if List.length args
                                <> List.length callee.params
                    then begin
                      count_reject plan "site_arity"; None
                    end else if callee.return_ty = Void && dst <> None
                    then begin
                      count_reject plan "site_void"; None
                    end else if callee.return_fallible && dst = None
                    then begin
                      count_reject plan "site_fallible_void"; None
                    end else if has_try && not callee.return_fallible
                                && dst <> None
                                && (callee.return_ty = F32
                                    || callee.return_ty = F64)
                    then begin
                      (* baseline Try error returns rax=status and
                         the caller reads xmm0 residue: undefined,
                         cannot replicate with a status write *)
                      count_reject plan "site_try_float"; None
                    end else if !added + est_cost callee
                                  > added_cap
                                || est_cost callee
                                   + List.fold_left
                                       (fun acc n ->
                                          match find_sig m n with
                                          | Some g -> acc + est_cost g
                                          | None -> acc)
                                       0 inners > 384
                    then begin
                      count_reject plan "site_budget"; None
                    end else if depth2_ok
                                && List.length inners > 1
                                && List.for_all
                                     (fun n ->
                                        match inlineable plan n with
                                        | (Some (_, [], _), _) -> true
                                        | _ -> false)
                                     inners
                                && (!sites + 1 + List.length inners
                                    > max_sites_per_caller
                                    || !added + est_cost callee
                                       + List.fold_left
                                           (fun acc n ->
                                              match find_sig m n with
                                              | Some g ->
                                                  acc + est_cost g
                                              | None -> acc)
                                           0 inners
                                       > added_cap)
                    then begin
                      count_reject plan "site_budget"; None
                    end else begin
                      if plan.counting then incr plan.expanded_sites;
                      Some (dst, callee, args, has_try)
                    end
                | (None, reason) ->
                    count_reject plan
                      (match reason with
                       | Some r -> r | None -> "unknown");
                    None)
         | _ -> None
       in
       (match expanded with
       | None -> if !started then push inst
       | Some (dst, callee, args, has_try) ->
           if not !started then begin
             (* first expansion: materialize the untouched prefix *)
             for j = lo to idx - 1 do push m.insts.(j) done;
             started := true
           end;
           splice ~depth:1 ~chain:[caller.fname] inst dst callee
             args has_try)
  done;
  if !sites = 0 then
    (m.insts, lo, hi, [], { sites = 0; expanded_insts = 0 })
  else
    let a = Array.of_list (List.rev !out) in
    (a, 0, Array.length a, List.rev !hints,
     { sites = !sites; expanded_insts = !added })

