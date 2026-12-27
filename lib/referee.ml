(* Referee: linear-scan ownership verification with the O(1)
   capability bitmask (sci/src/common/capability.zig +
   sci/src/referee/table.zig semantics).

   Implementation strategy: the instruction stream of each function
   is split into basic blocks at labels; a forward dataflow pass
   propagates register-mask states from the entry block.  Join
   points merge predecessor states (see join_states for the exact
   compatibility rules).  Blocks unreachable from the entry are
   skipped, matching sci.

   Borrow mutability is inferred the sci way: [&r] creates a shared
   view; a store through the view upgrades it (and the parent) to
   Locked_Mut.  [&mut r] (accepted by sci's classifier) creates the
   exclusive view immediately.

   State representation: registers are interned to integer ids per
   function and tracked in parallel arrays, so cloning a state is a
   handful of Array.copy calls (compile-speed optimisation; the
   previous string-keyed tables cost ~8s on 21k-instruction files). *)

open Syntax
open Sa_types
module Cap = Capability

module IntMap = Map.Make (struct
  type t = int
  let compare = compare
end)

module IntSet = Set.Make (struct
  type t = int
  let compare = compare
end)

(* SA_PROFILE read once per verify (below), not per clone/join/
   block: getenv in those hot paths cost a libc env scan each.
   Toggling between verify calls still takes effect. *)
let prof_cached = ref false
let prof_on () = !prof_cached
let tm_clone = ref 0.0
let tm_join = ref 0.0
let tm_process = ref 0.0
let stat_clones = ref 0
let stat_joins = ref 0
let stat_blocks = ref 0
(* Join cost counters (SA_PROFILE): gate for any future join
   pruning work.  Recon 2026-12-18: at true-chunk scale join is
   not the bottleneck and a persistent-map rewrite would touch
   every rows access for a few ms/chunk; only revisit if
   merge_rows/joins and join time say otherwise on real units. *)
let stat_join_fast = ref 0
let stat_join_merge_rows = ref 0
let stat_join_changed = ref 0
(* rows that triggered mask_changed during join (not strictly
   merged-mask <> a-side: the locked<-active branch keeps the
   a-side row yet must re-enqueue to merge side tables, so it
   counts; flags-only / mb=0 / ephemeral-flag rows do not):
   the dirty set a future join-pruning pass would have to touch,
   vs join_merge_rows rows merely visited (SA_PROFILE gate) *)
let stat_join_diff_rows = ref 0

(* flag bits *)
let f_ephemeral = 1
let f_stack = 2
let f_view_mut = 4
let f_alloc_root = 8
let f_moved = 16
let f_arena = 32

(* origin kinds *)
let o_none = 0
let o_reg = 1
let o_const = 2
let o_param = 3

type row = {
  mask : int;
  flags : int;
  okind : int;
  oid : int;
  iparent : int;
  fty : int;
}

let zero_row () =
  { mask = 0; flags = 0; okind = o_none; oid = 0; iparent = -1; fty = -1 }

type state = {
  mutable rows : row IntMap.t;
  (* ids whose row may carry f_alloc_root: a superset maintained by
     bind (exact there) and unioned at joins, so early_leak_check
     walks only alloc roots instead of every row on each '?'.
     Candidates are re-filtered against the row flag/mask, so a
     superset is sound; missing a flagged id would not be. *)
  mutable roots : IntSet.t;
  (* side tables are copy-on-write: clone shares them and sets
     [shared] on both states; the first mutation through
     [ensure_owned] copies all three.  Most blocks never touch
     locks/atomics/children, so cloning was three empty-table
     copies per block edge. *)
  mutable shared : bool;
  mutable locks : (int, int) Hashtbl.t;
  mutable atomics : ((int * int64), atomic_ordering) Hashtbl.t;
  mutable children : (int, int list) Hashtbl.t;
  (* slots emptied by take: (canonical base id, offset).  A second
     take/load of a taken slot aliases the moved-out value
     (double-free); store/atomic_store refill clears it.  Joins take
     the union: taken on any predecessor path is taken after. *)
  mutable taken : ((int * int64), unit) Hashtbl.t;
}

let new_state () =
  { rows = IntMap.empty;
    roots = IntSet.empty;
    shared = false;
    locks = Hashtbl.create 16;
    atomics = Hashtbl.create 16;
    children = Hashtbl.create 16;
    taken = Hashtbl.create 16 }

let ensure_owned st =
  if st.shared then begin
    st.locks <- Hashtbl.copy st.locks;
    st.atomics <- Hashtbl.copy st.atomics;
    st.children <- Hashtbl.copy st.children;
    st.taken <- Hashtbl.copy st.taken;
    st.shared <- false
  end

let clone_state_go st =
  st.shared <- true;
  { rows = st.rows;
    roots = st.roots;
    shared = true;
    locks = st.locks;
    atomics = st.atomics;
    children = st.children;
    taken = st.taken }

let clone_state st =
  incr stat_clones;
  if prof_on () then begin
    let t_ = Unix.gettimeofday () in
    let r = clone_state_go st in
    tm_clone := !tm_clone +. (Unix.gettimeofday () -. t_);
    r
  end
  else clone_state_go st

let row_opt st id = IntMap.find_opt id st.rows

let row_of st id =
  match IntMap.find_opt id st.rows with
  | Some r -> r
  | None ->
      let r = zero_row () in
      st.rows <- IntMap.add id r st.rows;
      r

let set_mask st id v =
  let r =
    match IntMap.find_opt id st.rows with
    | Some r -> { r with mask = v }
    | None -> { (zero_row ()) with mask = v }
  in
  st.rows <- IntMap.add id r st.rows

let mask_of st id =
  match row_opt st id with Some r -> r.mask | None -> 0

let flags_of st id =
  match row_opt st id with Some r -> r.flags | None -> 0

let okind_of st id =
  match row_opt st id with Some r -> r.okind | None -> o_none

let oid_of st id =
  match row_opt st id with Some r -> r.oid | None -> 0

let iparent_of st id =
  match row_opt st id with Some r -> r.iparent | None -> -1

let fty_of st id =
  match row_opt st id with Some r -> r.fty | None -> -1

let has_flag st id bit = flags_of st id land bit <> 0

let set_flag st id bit =
  let r =
    match IntMap.find_opt id st.rows with
    | Some r -> { r with flags = r.flags lor bit }
    | None -> { (zero_row ()) with flags = bit }
  in
  st.rows <- IntMap.add id r st.rows

let clear_flag st id bit =
  (match IntMap.find_opt id st.rows with
   | Some r ->
       st.rows <- IntMap.add id { r with flags = r.flags land lnot bit } st.rows
   | None -> ())

(* Row-direct access: process_inst used to re-find the same row
   through mask_of/flags_of/has_flag/okind_of/oid_of/... several
   times per instruction (each an IntMap tree walk), and paired
   set_flag+set_mask updates paid two finds and two adds.
   row_or_zero reads once; update_row folds a read-modify-write
   into one find + one add.  Semantics match the accessor pairs
   exactly, including creating a zero row where set_mask/set_flag
   would have. *)
let row_or_zero st id =
  match IntMap.find_opt id st.rows with Some r -> r | None -> zero_row ()

let update_row st id f =
  let r = row_or_zero st id in
  st.rows <- IntMap.add id (f r) st.rows

let set_mask_flag st id v bit =
  update_row st id (fun r -> { r with mask = v; flags = r.flags lor bit })

let set_mask_clear_flag st id v bit =
  update_row st id
    (fun r -> { r with mask = v; flags = r.flags land lnot bit })

type fctx = {
  module_ : module_;
  sig_ : func_sig;
  lo : int;
  hi : int;
  reg_names : string array;
  reg_id : (string, int) Hashtbl.t;
  const_index : (string, int) Hashtbl.t;
  released_anywhere : bool array;
  loop_locals : bool array;
  (* per-instruction callee resolved by precheck_calls, indexed
     by absolute instruction index; None for non-Call and for
     declared sys_* calls (rechecked in do_call per visit) *)
  callees : (func_sig * int) option array;
}

let fail (fctx : fctx) inst t msg ?reg ?hint ?expected ?actual () =
  let (up_file, up_line, up_col) =
    match inst.upstream with
    | Some u -> (Some u.ufile, u.uline, u.ucol)
    | None -> (None, 0, 0)
  in
  Trap.raise_report
    (Trap.make t ~message:msg ~file:inst.origin_file ~line:inst.expanded_line
       ~source_line:inst.source_line ?register:reg
       ?func:(Some (write_header fctx.sig_))
       ?is_ffi_wrapper:(Some (is_ffi_wrapper fctx.sig_))
       ?expected_mask:expected ?actual_mask:actual ?hint
       ?upstream_file:up_file ~upstream_line:up_line ~upstream_col:up_col ())

let rid (fctx : fctx) inst name =
  match Hashtbl.find_opt fctx.reg_id name with
  | Some id -> id
  | None ->
      fail fctx inst Trap.Unknown_register
        (Printf.sprintf "unknown register '%s'" name) ~reg:name ()

let is_const_name fctx name =
  Hashtbl.mem fctx.const_index name && not (Hashtbl.mem fctx.reg_id name)

let is_consumed_mask m = m = Cap.mask_consumed
let is_live_mask m =
  m <> 0 && not (is_consumed_mask m) && m <> Cap.mask_untracked


let canon_base_id st bid =
  let r = row_or_zero st bid in
  if r.okind = o_reg then r.oid else bid

(* same, reusing a row the caller already read for [bid] *)
let canon_of_row bid r = if r.okind = o_reg then r.oid else bid

let taken_clear_base st id =
  if Hashtbl.length st.taken > 0 then begin
    let dead =
      Hashtbl.fold
        (fun ((b, _) as k) _ acc -> if b = id then k :: acc else acc)
        st.taken []
    in
    if dead <> [] then begin
      ensure_owned st;
      List.iter (Hashtbl.remove st.taken) dead
    end
  end

let bind st fctx inst id mask ?(okind = o_none) ?(oid = 0) ?(stack = false)
    ?(mut = false) ?(iparent = -1) ?(ephemeral = false) ?fallible_ty
    ?(alloc_root = false) ?(moved_in = false) ?(replace_alloc = false)
    ?(arena = false) () =
  let prev = row_or_zero st id in
  taken_clear_base st id;
  (if is_live_mask prev.mask && prev.flags land f_ephemeral = 0 &&
      not fctx.loop_locals.(id) &&
      not (replace_alloc && prev.flags land f_alloc_root <> 0)
   then
     fail fctx inst Trap.Register_redefinition
       (Printf.sprintf "register '%s' is still live" fctx.reg_names.(id))
       ~reg:fctx.reg_names.(id)
       ~hint:"release (!r) or move (^r) it first, or use a fresh name" ());
  st.rows <-
    IntMap.add id
    { mask;
      flags =
        (if ephemeral then f_ephemeral else 0) lor
        (if stack then f_stack else 0) lor
        (if mut then f_view_mut else 0) lor
        (if alloc_root then f_alloc_root else 0) lor
        (if moved_in then f_moved else 0) lor
        (if arena then f_arena else 0);
      okind; oid; iparent;
      fty = (match fallible_ty with Some t -> prim_type_tag t | None -> -1) }
    st.rows;
  (* early_leak_check exempts registers released anywhere in the
     function, so they never need to enter the candidate set *)
  st.roots <-
    (if alloc_root && not fctx.released_anywhere.(id)
     then IntSet.add id st.roots
     else IntSet.remove id st.roots);
  (if iparent >= 0 then begin
     let cur =
       match Hashtbl.find_opt st.children iparent with Some l -> l | None -> []
     in
     ensure_owned st;
     Hashtbl.replace st.children iparent (id :: cur)
   end);
  id

let unknown_or_moved_row fctx inst id m =
  let name = fctx.reg_names.(id) in
  if m = 0 then
    fail fctx inst Trap.Unknown_register
      (Printf.sprintf "unknown register '%s'" name) ~reg:name ()
  else if is_consumed_mask m then
    fail fctx inst Trap.Use_after_move
      (Printf.sprintf "register '%s' was already consumed" name) ~reg:name
      ~hint:"a moved/released register cannot be used again" ()

let unknown_or_moved st fctx inst id =
  unknown_or_moved_row fctx inst id (mask_of st id)

let read_check_row st fctx inst id =
  let r0 = row_or_zero st id in
  (if r0.flags land f_ephemeral <> 0 && is_consumed_mask r0.mask then ()
   else unknown_or_moved_row fctx inst id r0.mask);
  let m = r0.mask in
  let name = fctx.reg_names.(id) in
  (if m land Cap.mask_borrow_view <> 0 then ()
   else if m land Cap.mask_locked_mut <> 0 && m <> Cap.mask_untracked then
     fail fctx inst Trap.Borrow_conflict
       (Printf.sprintf "register '%s' is mutably borrowed" name) ~reg:name
       ~expected:Cap.mask_active ~actual:m
       ~hint:"release the live borrow first (!view)" ());
  r0

let read_check st fctx inst id = ignore (read_check_row st fctx inst id)

let is_const_origin st id = okind_of st id = o_const

let write_check_row st fctx inst id =
  let r0 = row_or_zero st id in
  unknown_or_moved_row fctx inst id r0.mask;
  let m = r0.mask in
  let name = fctx.reg_names.(id) in
  if m land Cap.mask_immutable <> 0 && m land Cap.mask_borrow_view = 0 then
    fail fctx inst Trap.Const_mutation
      (Printf.sprintf "cannot store through immutable '%s'" name) ~reg:name
      ~hint:"@const values are read-only" ();
  if m land Cap.mask_borrow_view <> 0 then begin
    if r0.okind = o_const then
      fail fctx inst Trap.Const_mutation
        (Printf.sprintf "cannot store through a borrow of @const '%s'" name)
        ~reg:name ~hint:"@const values are read-only" ();
    (* stores through FFI borrows are the airlock's business *)
    if m land Cap.mask_ffi_borrow <> 0 && r0.flags land f_view_mut = 0 then
      st.rows <-
        IntMap.add id
          { r0 with mask = m lor Cap.mask_locked_mut;
                    flags = r0.flags lor f_view_mut }
          st.rows
  end
  else if m land Cap.mask_locked_read <> 0 && m land Cap.mask_locked_mut = 0 then
    fail fctx inst Trap.Read_write_conflict
      (Printf.sprintf "register '%s' is borrowed for reading" name) ~reg:name
      ~hint:"take the borrow through a view (&r) so it can be upgraded, or release it" ()
  else if m land Cap.mask_locked_mut <> 0 then
    fail fctx inst Trap.Borrow_conflict
      (Printf.sprintf "register '%s' is mutably borrowed" name) ~reg:name
      ~hint:"store through the borrow view instead" ();
  (* current row: the FFI-borrow branch above rewrote it *)
  if m land Cap.mask_borrow_view <> 0
     && m land Cap.mask_ffi_borrow <> 0 && r0.flags land f_view_mut = 0
  then { r0 with mask = m lor Cap.mask_locked_mut;
                 flags = r0.flags lor f_view_mut }
  else r0

let write_check st fctx inst id = ignore (write_check_row st fctx inst id)

let upgrade_view_to_mut ?row st fctx inst view_id =
  let vr = match row with Some r -> r | None -> row_or_zero st view_id in
  if vr.flags land f_view_mut <> 0 then ()
  else begin
    match vr.okind with
    | k when k = o_reg ->
        let parent = vr.oid in
        let refs =
          match Hashtbl.find_opt st.locks parent with Some n -> n | None -> 0
        in
        if refs > 1 then
          fail fctx inst Trap.Read_write_conflict
            (Printf.sprintf "cannot make borrow '%s' mutable while %d borrows are live"
               fctx.reg_names.(view_id) refs)
            ~reg:fctx.reg_names.(view_id)
            ~hint:"release the other borrows first" ();
        (* parent = view_id alias: the old two-step update read the
           view mask back after writing the parent, so base the
           merged update on the parent write in that case *)
        let pr = if parent = view_id then vr else row_or_zero st parent in
        let vmask =
          if pr.mask land Cap.mask_borrow_view = 0 then begin
            st.rows <-
              IntMap.add parent { pr with mask = Cap.mask_locked_mut } st.rows;
            if parent = view_id then Cap.mask_locked_mut
            else vr.mask lor Cap.mask_locked_mut
          end
          else vr.mask lor Cap.mask_locked_mut
        in
        (* parent = view alias: base on the parent write just made *)
        let vbase = if parent = view_id then { vr with mask = vmask } else vr in
        st.rows <-
          IntMap.add view_id
            { vbase with mask = vmask; flags = vbase.flags lor f_view_mut }
            st.rows
    | _ ->
        st.rows <-
          IntMap.add view_id
            { vr with mask = vr.mask lor Cap.mask_locked_mut;
                      flags = vr.flags lor f_view_mut }
            st.rows
  end

let unlock_view st view_id =
  let vr = row_or_zero st view_id in
  (if vr.okind = o_reg then begin
     let parent = vr.oid in
     let refs =
       match Hashtbl.find_opt st.locks parent with Some n -> n | None -> 0
     in
     let refs = max 0 (refs - 1) in
     ensure_owned st;
     Hashtbl.replace st.locks parent refs;
     if refs = 0 then begin
       let pr = if parent = view_id then vr else row_or_zero st parent in
       if pr.mask land Cap.mask_borrow_view = 0 &&
          (pr.mask land (Cap.mask_locked_read lor Cap.mask_locked_mut) <> 0)
       then
         st.rows <-
           IntMap.add parent
             { pr with
               mask =
                 (pr.mask
                  land lnot (Cap.mask_locked_read lor Cap.mask_locked_mut))
                 lor Cap.mask_active }
             st.rows
     end
   end);
   (* okind survives the parent-mask write and kid detach above *)
   if vr.okind <> o_const then
     (match Hashtbl.find_opt st.children view_id with
      | Some kids ->
          (* derived addresses (ptr loads / ptr_adds from the view) outlive
             the view as raw pointers: detach instead of consuming *)
          List.iter
            (fun kid ->
               let kr = row_or_zero st kid in
               if kr.iparent = view_id then
                 update_row st kid (fun r ->
                     { r with
                       mask = r.mask land lnot Cap.mask_interior_ptr;
                       iparent = -1;
                       flags = r.flags lor f_ephemeral }))
            kids;
          ensure_owned st;
          Hashtbl.remove st.children view_id
      | None -> ());
  set_mask st view_id (0)

let move_check st fctx inst id ~escape_stack =
  let r0 = row_or_zero st id in
  unknown_or_moved_row fctx inst id r0.mask;
  let m = r0.mask in
  let name = fctx.reg_names.(id) in
  if m land Cap.mask_ffi_borrow <> 0 then
    fail fctx inst Trap.Ffi_ownership_violation
      (Printf.sprintf "cannot move FFI borrow '%s'" name) ~reg:name
      ~hint:"FFI borrows are views; the foreign owner frees the memory" ();
  if m land Cap.mask_immutable <> 0 && r0.okind <> o_const then
    fail fctx inst Trap.Const_mutation
      (Printf.sprintf "cannot move immutable '%s'" name) ~reg:name ();
  if m land Cap.mask_borrow_view <> 0 then begin
    (* sci: moving a borrow view ends the view (end_view disposition),
       equivalent to releasing it *)
    unlock_view st id;
    ()
  end
  else if m land (Cap.mask_locked_read lor Cap.mask_locked_mut) <> 0 &&
          fctx.sig_.fkind <> Test_func then
    fail fctx inst Trap.Borrow_conflict
      (Printf.sprintf "cannot move '%s' while it is borrowed" name) ~reg:name
      ~expected:Cap.mask_active ~actual:m
      ~hint:"release the live borrow first (!view)" ();
  if escape_stack && r0.flags land f_stack <> 0 then
    fail fctx inst Trap.Stack_escape
      (Printf.sprintf "stack allocation '%s' escapes the function" name) ~reg:name
      ~hint:"stack slots die at return; heap-allocate (alloc) escaping values" ();
  if m <> Cap.mask_untracked then
    if m land Cap.mask_borrow_view <> 0 then
      (* unlock_view rewrote the row; preserve its other fields *)
      set_mask st id (Cap.mask_consumed)
    else
      st.rows <- IntMap.add id { r0 with mask = Cap.mask_consumed } st.rows

let root_escapes st returned_id id =
  let rec walk cur depth =
    if depth > 32 || cur < 0 then false
    else if returned_id = Some cur then true
    else
      let r = row_or_zero st cur in
      if r.mask = Cap.mask_untracked then true
      else walk r.iparent (depth + 1)
  in
  let p = (row_or_zero st id).iparent in
  p >= 0 && walk p 0

let leak_check st fctx inst ~trap ~returned_id =
  if fctx.sig_.fkind <> Test_func then begin
    let leaked = ref [] in
    (* IntMap.iter visits ids in ascending order, the order the old
       fold+sort produced; names are consed and reversed below *)
    IntMap.iter
      (fun id row ->
      let m = row.mask in
      let exempt =
        returned_id = Some id ||
        row.flags land f_ephemeral <> 0 ||
        fctx.loop_locals.(id) ||
        m = 0 ||
        is_consumed_mask m ||
        m = Cap.mask_untracked ||
        row.flags land f_stack <> 0 ||
        row.flags land f_arena <> 0 ||
        (m land Cap.mask_immutable <> 0) ||
        (m land Cap.mask_interior_ptr <> 0 && root_escapes st returned_id id)
      in
      if not exempt && m <> 0 && not (is_consumed_mask m) &&
         m <> Cap.mask_untracked
      then leaked := fctx.reg_names.(id) :: !leaked)
      st.rows;
    (match !leaked with
     | [] -> ()
     | names ->
         fail fctx inst trap
           (Printf.sprintf "live register(s) at exit: %s"
              (String.concat ", " (List.rev names)))
           ~reg:(List.hd names)
           ~hint:"release every owned register with !r before returning (SA has no implicit drops)"
           ())
  end

let value_id fctx = function
  | Reg name ->
      (match Hashtbl.find_opt fctx.reg_id name with Some id -> Some id | None -> None)
  | _ -> None

let check_value_read st fctx inst v =
  match value_id fctx v with
  | Some id -> read_check st fctx inst id
  | None -> ()

(* returns (id, row) for a register value so Store/Atomic_store can
   reuse the row read_check just fetched instead of re-finding it *)
let check_value_read_row st fctx inst v =
  match value_id fctx v with
  | Some id -> Some (id, read_check_row st fctx inst id)
  | None -> None

let do_borrow st fctx inst dst_id src_name mut =
  if is_const_name fctx src_name then begin
    let cidx = Hashtbl.find fctx.const_index src_name in
    ignore
      (bind st fctx inst dst_id
         (Cap.mask_active lor Cap.mask_borrow_view lor Cap.mask_immutable)
         ~okind:o_const ~oid:cidx ~mut ~ephemeral:true ());
    ()
  end
  else begin
    let sid = rid fctx inst src_name in
    let sr = row_or_zero st sid in
    unknown_or_moved_row fctx inst sid sr.mask;
    let parent_mask = sr.mask in
    let src_is_view = parent_mask land Cap.mask_borrow_view <> 0 in
    if sr.okind = o_const && src_is_view then begin
      ignore
        (bind st fctx inst dst_id sr.mask
           ~okind:o_const ~oid:sr.oid ~mut:false
           ~ephemeral:(sr.flags land f_ephemeral <> 0) ())
    end
    else begin
      if not src_is_view then begin
        if parent_mask land Cap.mask_locked_mut <> 0 then begin
          if mut then
            fail fctx inst Trap.Double_mutable_borrow
              (Printf.sprintf "register '%s' is already mutably borrowed" src_name)
              ~reg:src_name ~expected:Cap.mask_active ~actual:parent_mask ();
          fail fctx inst Trap.Borrow_conflict
            (Printf.sprintf "register '%s' is mutably borrowed" src_name)
            ~reg:src_name ~expected:Cap.mask_active ~actual:parent_mask
            ~hint:"release the mutable borrow first" ();
        end;
        if parent_mask land Cap.mask_locked_read <> 0 && mut then
          fail fctx inst Trap.Read_write_conflict
            (Printf.sprintf "register '%s' has live read borrows" src_name)
            ~reg:src_name ~expected:Cap.mask_active ~actual:parent_mask
            ~hint:"release the read borrows before taking a mutable borrow" ();
        if mut then
          st.rows <-
            IntMap.add sid { sr with mask = Cap.mask_locked_mut } st.rows
        else if parent_mask land Cap.mask_locked_read = 0 &&
                parent_mask <> Cap.mask_untracked
        then
          st.rows <-
            IntMap.add sid { sr with mask = Cap.mask_locked_read } st.rows
      end;
      let view_mask =
        Cap.mask_active lor Cap.mask_borrow_view lor
        (if mut then Cap.mask_locked_mut else 0)
      in
      ignore
        (bind st fctx inst dst_id view_mask ~okind:o_reg ~oid:sid ~mut ());
      ensure_owned st;
      Hashtbl.replace st.locks sid
        ((match Hashtbl.find_opt st.locks sid with Some n -> n | None -> 0) + 1)
    end
  end

let do_release st fctx inst id =
  let name = fctx.reg_names.(id) in
  let r0 = row_or_zero st id in
  let m = r0.mask in
  if m = 0 then
    fail fctx inst Trap.Unknown_register
      (Printf.sprintf "unknown register '%s'" name) ~reg:name ();
  if is_consumed_mask m then
    fail fctx inst Trap.Use_after_move
      (Printf.sprintf "register '%s' was already released/moved (double free)" name)
      ~reg:name ();
  if m land Cap.mask_borrow_view <> 0 then unlock_view st id
  else if m land Cap.mask_immutable <> 0 then
    fail fctx inst Trap.Const_mutation
      (Printf.sprintf "cannot release immutable '%s'" name) ~reg:name ()
  else if m land (Cap.mask_locked_read lor Cap.mask_locked_mut) <> 0 &&
          m <> Cap.mask_untracked
  then
    fail fctx inst Trap.Borrow_conflict
      (Printf.sprintf "cannot release '%s' while it is borrowed" name) ~reg:name
      ~hint:"release the borrow view (!view); the owner is released separately" ()
  else st.rows <- IntMap.add id { r0 with mask = Cap.mask_consumed } st.rows

let ordering_strength = function
  | Relaxed -> 0 | Acquire -> 1 | Release -> 2 | Acq_rel -> 3 | Seq_cst -> 4

(* Precondition: verify ran precheck_calls first, which already
   trapped unknown callees, arity and capability-prefix
   mismatches for every non-sys_ call in instruction order.
   [callee_info] carries that resolution, so do_call skips the
   repeated find_sig / List.length / cap re-check per visit
   (blocks reprocess on join changes, so the multiplier is the
   visit count, not 1).  Ownership handling below is unchanged,
   including the variadic asymmetry: extra args only get
   check_value_read, never interior/ownership transfer. *)
(* Synthesized signature for an undeclared sys_* call: params
   mirror the call-site caps exactly, so the arity/cap checks
   in do_call can never fire for it -- which is why precheck
   may pre-fill the callee slot (prechecked=true) without
   changing any trap text or priority.  Per call site, never
   cached by name: caps/arity vary between sites. *)
let synth_sys_sig func args =
  let s =
    { fid = -1; fname = func; fkind = External;
      params =
        Util.map
          (fun a ->
             { pname = "arg"; pty = I64; pcap = a.acap;
               pnominal = None })
          args;
      return_cap = None; return_ty = I64;
      return_nominal = None; return_fallible = false; fails_declared = None;
      entry = 0; is_variadic = false; ignored = false;
      should_panic = false } in
  (s, List.length args)

let do_call st fctx inst ~dst ~func ~args ~callee_info =
  let (callee, nparams, prechecked) =
    match callee_info with
    | Some (s, np) -> (s, np, true)
    | None ->
        (match find_sig fctx.module_ func with
         | Some s -> (s, List.length s.params, false)
         | None when Util.starts_with func "sys_" ->
             let (s, np) = synth_sys_sig func args in
             (s, np, false)
         | None ->
             fail fctx inst Trap.Capability_mismatch
               (Printf.sprintf "call to unknown function '@%s'" func)
               ~hint:"declare it with @extern, define it, or import its .sai" ())
  in
  let params = callee.params in
  let nargs = List.length args in
  if (not prechecked) && (not callee.is_variadic) && nargs <> nparams then
    fail fctx inst Trap.Capability_mismatch
      (Printf.sprintf "call to '@%s' has %d arguments, signature declares %d"
         func nargs nparams) ();
  (* zip params/args in one pass: List.nth + List.length per arg
     made wide calls O(arity^2) in verify *)
  let boundary =
    is_extern callee || is_export_decl callee || is_ffi_wrapper callee in
  let rec go idx params args =
    match args with
    | [] -> ()
    | arg :: rest ->
        (match params with
         | [] -> check_value_read st fctx inst arg.aval
         | p :: _ -> begin
         let const_arg_ok =
           (match arg.aval with
            | Const_ref _ ->
                (arg.acap = Borrow || arg.acap = By_value) &&
                (p.pcap = Borrow || p.pcap = By_value) &&
                p.pty = Ptr
            | _ ->
                arg.acap = Borrow && p.pcap = By_value && p.pty = Ptr)
         in
         if (not prechecked) && arg.acap <> p.pcap && not const_arg_ok then
           fail fctx inst Trap.Capability_mismatch
             (Printf.sprintf "argument %d of '@%s': prefix '%s' does not match parameter '%s' (%s)"
                (idx + 1) func (cap_text arg.acap) p.pname
                (cap_text p.pcap))
             ~reg:p.pname
             ~hint:"call-site prefixes must match the signature exactly: & borrow, ^ move, * raw" ();
         (* interior pointers cannot cross the extern/ffi boundary *)
         if arg.acap <> Borrow && boundary then
           (match arg.aval with
            | Reg rname ->
                (match Hashtbl.find_opt fctx.reg_id rname with
                 | Some rid0 ->
                     let r0 = row_or_zero st rid0 in
                     (if r0.mask land Cap.mask_interior_ptr <> 0 then begin
                        let rec walk cur r depth =
                          if depth > 32 || cur < 0 then false
                          else if r.mask land Cap.mask_borrow_view <> 0 then true
                          else if r.okind = o_param then true
                          else
                            let nxt = r.iparent in
                            walk nxt (row_or_zero st nxt) (depth + 1)
                        in
                        if walk rid0 r0 0 then
                          fail fctx inst Trap.Interior_ptr_escape
                            (Printf.sprintf "interior pointer '%s' cannot cross the %s boundary"
                               rname (if is_ffi_wrapper callee then "ffi_wrapper" else "extern"))
                            ~reg:rname ()
                      end)
                 | None -> ())
            | _ -> ());
         (match (arg.acap, arg.aval) with
          | Borrow, Reg rname ->
              let id = rid fctx inst rname in
              let ir = read_check_row st fctx inst id in
              if ir.mask land Cap.mask_locked_mut <> 0 &&
                 ir.mask land Cap.mask_borrow_view = 0
              then
                fail fctx inst Trap.Borrow_conflict
                  (Printf.sprintf "cannot borrow '%s' for call while mutably borrowed" rname)
                  ~reg:rname ();
              (* handed across a call boundary: settled in caller *)
              if ir.mask land Cap.mask_borrow_view = 0 &&
                 ir.mask land Cap.mask_interior_ptr = 0 &&
                 ir.flags land f_alloc_root <> 0
              then
                st.rows <-
                  IntMap.add id { ir with mask = Cap.mask_untracked } st.rows
          | Borrow, Const_ref _ -> ()
          | Borrow, Imm _ | Borrow, Imm_u _ -> ()
          | Borrow, _ ->
              fail fctx inst Trap.Capability_mismatch
                (Printf.sprintf "borrow argument %d of '@%s' must be a register or @const" (idx + 1) func) ();
          | Move, Reg rname ->
              move_check st fctx inst (rid fctx inst rname) ~escape_stack:true
          | Move, Const_ref c ->
              fail fctx inst Trap.Const_mutation
                (Printf.sprintf "cannot move @const '%s'" c) ~reg:c ();
          | Move, _ ->
              fail fctx inst Trap.Capability_mismatch
                (Printf.sprintf "move argument %d of '@%s' must be a register" (idx + 1) func) ();
          | Raw, Reg rname ->
              read_check st fctx inst (rid fctx inst rname)
          | Raw, Const_ref _ -> ()
          | Raw, _ -> ()
          | By_value, v ->
              (match v with
               | Reg rname ->
                   (match Hashtbl.find_opt fctx.reg_id rname with
                    | Some id ->
                        let ir = read_check_row st fctx inst id in
                        if ir.mask land Cap.mask_active <> 0 &&
                           ir.mask land Cap.mask_borrow_view = 0
                        then
                          st.rows <-
                            IntMap.add id { ir with mask = Cap.mask_untracked }
                              st.rows
                    | None -> ())
               | _ -> check_value_read st fctx inst v))
         end);
        go (idx + 1) (match params with [] -> [] | _ :: t -> t) rest
  in
  go 0 params args;
  (match dst with
   | Some dname ->
       let did = rid fctx inst dname in
       if callee.return_ty = Void && callee.return_cap = None then
         fail fctx inst Trap.Capability_mismatch
           (Printf.sprintf "'@%s' returns void but a destination register was given" func) ();
       let mask =
         if is_extern callee || is_export_decl callee then begin
           let base =
             match callee.return_cap with
             | Some Move -> Cap.mask_active
             | Some Borrow -> Cap.mask_active lor Cap.mask_borrow_view
             | _ ->
                 if callee.return_ty = Ptr || callee.return_ty = Blob_handle then
                   Cap.mask_untracked
                 else Cap.mask_active
           in
           base lor (if callee.return_fallible then Cap.mask_fallible else 0)
         end
         else if callee.return_ty = Ptr && callee.return_cap <> Some Move then
           (Cap.mask_active lor Cap.mask_interior_ptr) lor
           (if callee.return_fallible then Cap.mask_fallible else 0)
         else
           Cap.mask_active lor (if callee.return_fallible then Cap.mask_fallible else 0)
       in
       ignore
         (bind st fctx inst did mask
            ~ephemeral:
              ((is_scalar callee.return_ty && not callee.return_fallible) ||
               (callee.return_ty = Ptr && callee.return_cap <> Some Move))
            ~alloc_root:
              (callee.return_cap = Some Move && callee.return_ty = Ptr)
            ?fallible_ty:(if callee.return_fallible then Some callee.return_ty else None) ());
   | None ->
       if callee.return_fallible then
         fail fctx inst Trap.Fallible_contract_mismatch
           (Printf.sprintf "fallible result of '@%s' discarded without '?'" func)
           ~hint:"bind the result and propagate it with ? or handle the status" ())

let early_leak_check st fctx inst src_id =
  if fctx.sig_.return_fallible && fctx.sig_.fkind <> Test_func then begin
    let roots = ref [] in
    IntSet.iter
      (fun id ->
         if id <> src_id && not fctx.released_anywhere.(id) then
           match row_opt st id with
           | Some row
             when row.flags land f_alloc_root <> 0
                  && is_live_mask row.mask ->
               roots := fctx.reg_names.(id) :: !roots
           | _ -> ())
      st.roots;
    (match !roots with
     | [] -> ()
     | names ->
         fail fctx inst Trap.Early_return_leak
           (Printf.sprintf "heap register(s) would leak on the '?' early-return path: %s"
              (String.concat ", " (List.rev names)))
           ~reg:(List.hd names)
           ~hint:"release heap allocations before using ?, or handle the error manually" ())
  end

let process_inst st fctx idx =
  let inst = fctx.module_.insts.(idx) in
  match inst.body with
  | Alloc { dst; stack; arena; _ } ->
      ignore
        (bind st fctx inst (rid fctx inst dst) Cap.mask_active
           ~stack ~arena
           ~alloc_root:(not stack && not arena && not inst.from_macro)
           ~ephemeral:inst.from_macro ())
  | Load { dst; base; offset; ty; is_take } ->
      if is_take && is_const_name fctx base then
        fail fctx inst Trap.Const_mutation
          (Printf.sprintf "cannot take from @const '%s'" base) ~reg:base ();
      let bid = rid fctx inst base in
      let br = read_check_row st fctx inst bid in
      let tkey = (canon_of_row bid br, offset) in
      if Hashtbl.mem st.taken tkey then
        fail fctx inst Trap.Use_after_move
          (Printf.sprintf
             "slot '%s+%Ld' was already taken; the moved-out value cannot be read again"
             base offset)
          ~reg:base
          ~hint:"store a fresh value into the slot before taking/loading it again" ();
      if is_take then begin
        ensure_owned st;
        Hashtbl.replace st.taken tkey ()
      end;
      let interior = ty = Ptr in
      let parent =
        if br.mask land Cap.mask_borrow_view <> 0 then bid
        else if br.iparent >= 0 then br.iparent
        else bid
      in
      let mask =
        if ty = Ptr && br.mask = Cap.mask_untracked then Cap.mask_untracked
        else if interior then Cap.mask_active lor Cap.mask_interior_ptr
        else Cap.mask_active
      in
      ignore
        (bind st fctx inst (rid fctx inst dst) mask
           ~iparent:(if interior then parent else -1)
           ~ephemeral:
             ((is_scalar ty && not interior) ||
              (interior && br.flags land f_ephemeral <> 0) || ty = Ptr) ())
  | Store { base; offset; value; move; _ } ->
      if is_const_name fctx base then
        fail fctx inst Trap.Const_mutation
          (Printf.sprintf "cannot store into @const '%s'" base) ~reg:base
          ~hint:"@const values are read-only" ();
      let bid = rid fctx inst base in
      let br = write_check_row st fctx inst bid in
      (let tkey = (canon_of_row bid br, offset) in
       if Hashtbl.mem st.taken tkey then begin
         ensure_owned st;
         Hashtbl.remove st.taken tkey
       end);
      if br.mask land Cap.mask_borrow_view <> 0 && br.okind <> o_const
      then upgrade_view_to_mut ~row:br st fctx inst bid;
      let value_row = check_value_read_row st fctx inst value in
      (match value with
       | Reg rname when move ->
           (* store base+off, ^reg: ownership moves into memory;
              src is consumed (stack_alloc src escapes -> trap) *)
           if is_const_name fctx rname then
             fail fctx inst Trap.Const_mutation
               (Printf.sprintf "cannot move @const '%s'" rname) ~reg:rname ();
           ignore
             (move_check st fctx inst (rid fctx inst rname)
                ~escape_stack:true)
       | Reg _ ->
           (match value_row with
            | Some (vid, vr) ->
                if vr.mask land Cap.mask_active <> 0 &&
                   (vr.mask land Cap.mask_borrow_view = 0 ||
                    vr.okind = o_none)
                then
                  st.rows <-
                    IntMap.add vid { vr with mask = Cap.mask_untracked }
                      st.rows
            | None -> ())
       | _ -> ())
  | Atomic_load { dst; base; ty; _ } ->
      let bid = rid fctx inst base in
      ignore (read_check st fctx inst bid);
      ignore
        (bind st fctx inst (rid fctx inst dst) Cap.mask_active
           ~ephemeral:(is_scalar ty) ())
  | Atomic_store { base; offset; value; move; _ } ->
      let bid = rid fctx inst base in
      let br = write_check_row st fctx inst bid in
      (let tkey = (canon_of_row bid br, offset) in
       if Hashtbl.mem st.taken tkey then begin
         ensure_owned st;
         Hashtbl.remove st.taken tkey
       end);
      let value_row = check_value_read_row st fctx inst value in
      (* ownership transfer mirrors Store: plain value downgrades
         to untracked, ^reg consumes the source *)
      (match value with
       | Reg rname when move ->
           if is_const_name fctx rname then
             fail fctx inst Trap.Const_mutation
               (Printf.sprintf "cannot move @const '%s'" rname) ~reg:rname ();
           ignore
             (move_check st fctx inst (rid fctx inst rname)
                ~escape_stack:true)
       | Reg _ ->
           (match value_row with
            | Some (vid, vr) ->
                if vr.mask land Cap.mask_active <> 0 &&
                   (vr.mask land Cap.mask_borrow_view = 0 ||
                    vr.okind = o_none)
                then
                  st.rows <-
                    IntMap.add vid { vr with mask = Cap.mask_untracked }
                      st.rows
            | None -> ())
       | _ -> ())
  | Cmpxchg { dst; ok; base; expected; new_value; ty = _; _ } ->
      let bid = rid fctx inst base in
      ignore (write_check st fctx inst bid);
      check_value_read st fctx inst expected;
      check_value_read st fctx inst new_value;
      ignore
        (bind st fctx inst (rid fctx inst dst) Cap.mask_active ~ephemeral:true ~replace_alloc:true ());
      (match ok with
       | Some o ->
           ignore
             (bind st fctx inst (rid fctx inst o) Cap.mask_active ~ephemeral:true ())
       | None -> ())
  | Atomic_rmw { dst; base; offset; value; ordering; ty; _ } ->
      let bid = rid fctx inst base in
      ignore (write_check st fctx inst bid);
      check_value_read st fctx inst value;
      let key = (bid, offset) in
      (match Hashtbl.find_opt st.atomics key with
       | Some prev
         when prev <> ordering && prev <> Seq_cst && ordering <> Seq_cst ->
           fail fctx inst Trap.Atomic_ordering_mismatch
             (Printf.sprintf "conflicting atomic orderings on the same address (%s vs %s)"
                (ordering_name prev) (ordering_name ordering))
             ~reg:base ()
       | _ -> ensure_owned st; Hashtbl.replace st.atomics key ordering);
      ignore
        (bind st fctx inst (rid fctx inst dst) Cap.mask_active ~ephemeral:true ());
      ignore ty
  | Fence _ -> ()
  | Borrow { dst; src; mut; _ } ->
      do_borrow st fctx inst (rid fctx inst dst) src mut
  | Move_inst rname ->
      if is_const_name fctx rname then
        fail fctx inst Trap.Const_mutation
          (Printf.sprintf "cannot move @const '%s'" rname) ~reg:rname ();
      ignore (move_check st fctx inst (rid fctx inst rname) ~escape_stack:true)
  | Release rname ->
      if is_const_name fctx rname then
        fail fctx inst Trap.Const_mutation
          (Printf.sprintf "cannot release @const '%s'" rname) ~reg:rname
          ~hint:"@const values are read-only" ();
      do_release st fctx inst (rid fctx inst rname)
  | Assign { dst; src } ->
      let did = rid fctx inst dst in
      (match src with
       | Reg rname ->
           let sid = rid fctx inst rname in
           let sr = row_or_zero st sid in
           unknown_or_moved_row fctx inst sid sr.mask;
           let smask = sr.mask in
           let sflags = sr.flags in
           let sok = sr.okind in
           let soid = sr.oid in
           let sip = sr.iparent in
           let sfty = sr.fty in
           (if smask land Cap.mask_borrow_view <> 0 then begin
              ignore
                (bind st fctx inst did smask ~okind:sok ~oid:soid
                   ~stack:(sflags land f_stack <> 0)
                   ~mut:(sflags land f_view_mut <> 0) ~iparent:sip
                   ~ephemeral:(sflags land f_ephemeral <> 0)
                   ?fallible_ty:(if sfty >= 0 then
                                   (match prim_type_of_tag sfty with
                                    | Some t -> Some t
                                    | None -> None)
                                 else None)
                   ~alloc_root:(sflags land f_alloc_root <> 0)
                   ~arena:(sflags land f_arena <> 0)
                   ~moved_in:true ~replace_alloc:true ());
              (* View Assign is a move, not a copy: the lock count
                 transfers with the view (no locks++), and src is
                 consumed so a second live alias cannot store
                 through the same borrow.  Consume only after bind
                 succeeds, so a redefinition error leaves src live.
                 Derived children and taken-slot keys follow the
                 view to dst.  Self-assign is a no-op. *)
              if did <> sid then begin
                ensure_owned st;
                (match Hashtbl.find_opt st.children sid with
                 | Some kids ->
                     Hashtbl.remove st.children sid;
                     let cur =
                       match Hashtbl.find_opt st.children did with
                       | Some l -> l | None -> [] in
                     Hashtbl.replace st.children did (kids @ cur);
                     List.iter
                       (fun kid ->
                          let kr = row_or_zero st kid in
                          if kr.iparent = sid then
                            update_row st kid
                              (fun r -> { r with iparent = did }))
                       kids
                 | None -> ());
                if Hashtbl.length st.taken > 0 then begin
                  let moved =
                    Hashtbl.fold
                      (fun ((b, off) as k) v acc ->
                         if b = sid then (k, off, v) :: acc else acc)
                      st.taken [] in
                  List.iter
                    (fun (k, off, v) ->
                       Hashtbl.remove st.taken k;
                       Hashtbl.replace st.taken (did, off) v)
                    moved
                end;
                set_mask st sid Cap.mask_consumed
              end
            end
            else begin
              ignore (move_check st fctx inst sid ~escape_stack:false);
              let dmask =
                if smask = Cap.mask_untracked then Cap.mask_untracked
                else if smask land Cap.mask_locked_mut <> 0 then Cap.mask_locked_mut
                else if smask land Cap.mask_locked_read <> 0 then Cap.mask_locked_read
                else
                  Cap.mask_active lor (smask land Cap.mask_interior_ptr) lor
                  (smask land Cap.mask_immutable)
              in
              ignore
                (bind st fctx inst did dmask ~okind:sok ~oid:soid
                   ~stack:(sflags land f_stack <> 0)
                   ~mut:(sflags land f_view_mut <> 0) ~iparent:sip
                   ~ephemeral:(sflags land f_ephemeral <> 0)
                   ?fallible_ty:(if sfty >= 0 then
                                   (match prim_type_of_tag sfty with
                                    | Some t -> Some t
                                    | None -> None)
                                 else None)
                   ~alloc_root:(sflags land f_alloc_root <> 0)
                   ~arena:(sflags land f_arena <> 0)
                   ~moved_in:true ~replace_alloc:true ())
            end)
       | Const_ref _ ->
           ignore
             (bind st fctx inst did (Cap.mask_active lor Cap.mask_immutable) ~replace_alloc:true ())
       | v ->
           check_value_read st fctx inst v;
           ignore
             (bind st fctx inst did Cap.mask_active ~ephemeral:true ~replace_alloc:true ()))
  | Op { dst; a; b; c; _ } ->
      check_value_read st fctx inst a;
      Option.iter (check_value_read st fctx inst) b;
      Option.iter (check_value_read st fctx inst) c;
      ignore
        (bind st fctx inst (rid fctx inst dst) Cap.mask_active ~ephemeral:true ~replace_alloc:true ())
  | Ptr_add { dst; base; off } ->
      let bid = rid fctx inst base in
      read_check st fctx inst bid;
      check_value_read st fctx inst off;
      let br = row_or_zero st bid in
      let parent =
        if br.mask land Cap.mask_borrow_view <> 0 then bid
        else br.iparent
      in
      ignore
        (bind st fctx inst (rid fctx inst dst)
           (if br.mask = Cap.mask_untracked then Cap.mask_untracked
            else Cap.mask_active lor Cap.mask_interior_ptr)
           ~iparent:parent
           ~stack:(br.flags land f_stack <> 0)
           ~arena:(br.flags land f_arena <> 0)
           ~ephemeral:(br.flags land (f_ephemeral lor f_stack lor f_arena)
                       <> 0) ())
  | Jmp _ | Br _ | Br_null _ | Label _ -> ()
  | Call { dst; func; args } ->
      do_call st fctx inst ~dst ~func ~args
        ~callee_info:fctx.callees.(idx)
  | Call_indirect { dst; fn; args; carried_sig = _ } ->
      check_value_read st fctx inst fn;
      List.iter
        (fun arg ->
           (match (arg.acap, arg.aval) with
            | Borrow, Reg rname ->
                ignore (read_check st fctx inst (rid fctx inst rname))
            | Borrow, _ -> ()
            | Move, Reg rname ->
                ignore (move_check st fctx inst (rid fctx inst rname) ~escape_stack:true)
            | Move, _ -> ()
            | Raw, Reg rname ->
                if not (is_ffi_wrapper fctx.sig_) then
                  fail fctx inst Trap.Illegal_unsafe_context
                    (Printf.sprintf "raw argument '%s' outside @ffi_wrapper" rname)
                    ~reg:rname ();
                ignore (read_check st fctx inst (rid fctx inst rname))
            | Raw, _ -> ()
            | By_value, v ->
                check_value_read st fctx inst v;
                (match v with
                 | Reg rname ->
                     (match Hashtbl.find_opt fctx.reg_id rname with
                      | Some vid ->
                          let vr = row_or_zero st vid in
                          if vr.mask land Cap.mask_active <> 0 &&
                             vr.mask land Cap.mask_borrow_view = 0
                          then set_mask st vid (Cap.mask_untracked)
                      | _ -> ())
                 | _ -> ())))
        args;
      (match dst with
       | Some d ->
           ignore
             (bind st fctx inst (rid fctx inst d) Cap.mask_active ())
       | None -> ())
  | Try_op { dst; src } ->
      let sid = rid fctx inst src in
      let payload_ty =
        let tag = fty_of st sid in
        if tag >= 0 then prim_type_of_tag tag else None
      in
      let m = mask_of st sid in
      if m land Cap.mask_fallible = 0 then
        fail fctx inst Trap.Fallible_contract_mismatch
          (Printf.sprintf "'?' applied to non-fallible register '%s'" src) ~reg:src
          ~expected:Cap.mask_fallible ~actual:m
          ~hint:"? is only for results of fallible (T!) functions" ();
      early_leak_check st fctx inst sid;
      if (match payload_ty with Some t -> is_scalar t | None -> false) then
        set_mask_flag st sid (m land lnot Cap.mask_fallible) f_ephemeral
      else set_mask st sid (m land lnot Cap.mask_fallible);
      ignore
        (bind st fctx inst (rid fctx inst dst) Cap.mask_active
           ~ephemeral:(match payload_ty with Some t -> is_scalar t | None -> false) ())
  | Try_bare src ->
      let sid = rid fctx inst src in
      let m = mask_of st sid in
      if m land Cap.mask_fallible = 0 then
        fail fctx inst Trap.Fallible_contract_mismatch
          (Printf.sprintf "'?' applied to non-fallible register '%s'" src) ~reg:src
          ~expected:Cap.mask_fallible ~actual:m ();
      early_leak_check st fctx inst sid;
      set_mask_clear_flag st sid (m land lnot Cap.mask_fallible) f_ephemeral
  | Early_return ->
      leak_check st fctx inst ~trap:Trap.Early_return_leak ~returned_id:None
  | Panic _ -> ()
  | Panic_msg _ -> ()
  | Return v ->
      (match v with
       | Some (Reg rname) ->
           (match Hashtbl.find_opt fctx.reg_id rname with
            | Some rid0 when has_flag st rid0 f_stack ->
                fail fctx inst Trap.Stack_escape
                  (Printf.sprintf "stack allocation '%s' cannot be returned" rname)
                  ~reg:rname
                  ~hint:"copy the value out or heap-allocate (alloc ^ptr)" ()
            | _ -> ())
       | _ -> ());
      let returned_id =
        match v with
        | Some (Reg rname) ->
            (match Hashtbl.find_opt fctx.reg_id rname with
             | Some id -> Some id
             | None -> None)
        | _ -> None
      in
      (match v with
       | None -> ()
       | Some (Reg rname) ->
           let id = rid fctx inst rname in
           if fctx.sig_.return_cap = Some Move then
             ignore (move_check st fctx inst id ~escape_stack:true)
           else ignore (read_check st fctx inst id)
       | Some (Const_ref _) -> ()
       | Some _ -> ());
      ignore v;
      leak_check st fctx inst ~trap:Trap.Memory_leak ~returned_id
  | Raw_cast { dst; src } ->
      if not (is_ffi_wrapper fctx.sig_) then
        fail fctx inst Trap.Illegal_unsafe_context
          (Printf.sprintf "raw cast '*%s' outside @ffi_wrapper" src) ~reg:src
          ~hint:"move unsafe pointer work into an @ffi_wrapper (airlock) function" ();
      let sid = rid fctx inst src in
      if mask_of st sid = 0 then
        fail fctx inst Trap.Unknown_register
          (Printf.sprintf "unknown register '%s'" src) ~reg:src ();
      ignore
        (bind st fctx inst (rid fctx inst dst) Cap.mask_untracked ())
  | Assume_safe { dst; src } ->
      if not (is_ffi_wrapper fctx.sig_) then
        fail fctx inst Trap.Illegal_unsafe_context
          "assume_safe outside @ffi_wrapper" ~reg:src
          ~hint:"assume_* is airlock-only" ();
      let sid = rid fctx inst src in
      if mask_of st sid = 0 then
        fail fctx inst Trap.Unknown_register
          (Printf.sprintf "unknown register '%s'" src) ~reg:src ();
      ignore
        (bind st fctx inst (rid fctx inst dst) Cap.mask_active
           ~ephemeral:(has_flag st sid f_ephemeral) ())
  | Assume_borrow { dst; src; mut } ->
      if not (is_ffi_wrapper fctx.sig_) then
        fail fctx inst Trap.Illegal_unsafe_context
          "assume_borrow outside @ffi_wrapper" ~reg:src
          ~hint:"assume_* is airlock-only" ();
      let sid = rid fctx inst src in
      if mask_of st sid = 0 then
        fail fctx inst Trap.Unknown_register
          (Printf.sprintf "unknown register '%s'" src) ~reg:src ();
      let mask =
        Cap.mask_active lor Cap.mask_borrow_view lor Cap.mask_ffi_borrow lor
        (if mut then Cap.mask_locked_mut else Cap.mask_locked_read)
      in
      ignore
        (bind st fctx inst (rid fctx inst dst) mask ~okind:o_reg ~oid:sid ~mut ());
      ensure_owned st;
      Hashtbl.replace st.locks sid
        ((match Hashtbl.find_opt st.locks sid with Some n -> n | None -> 0) + 1)
  | Transfer { container; value_reg } ->
      let cid = rid fctx inst container in
      let cm = mask_of st cid in
      if cm land Cap.mask_borrow_view <> 0 || cm land Cap.mask_interior_ptr <> 0 then
        fail fctx inst Trap.Transfer_into_borrow
          (Printf.sprintf "transfer target '%s' is not a live owned container" container)
          ~reg:container ~expected:Cap.mask_active ~actual:cm ();
      if cm land Cap.mask_immutable <> 0 then
        fail fctx inst Trap.Transfer_into_immutable
          (Printf.sprintf "transfer target '%s' is immutable" container)
          ~reg:container ~expected:Cap.mask_active ~actual:cm ();
      if cm land (Cap.mask_locked_read lor Cap.mask_locked_mut) <> 0 then
        fail fctx inst Trap.Borrow_conflict
          (Printf.sprintf "transfer target '%s' is borrowed" container) ~reg:container ();
      ignore
        (move_check st fctx inst (rid fctx inst value_reg) ~escape_stack:true);
      set_mask st cid (cm lor Cap.mask_owns_children)
  | Memcpy { dst; src; n } | Memmove { dst; src; n } ->
      check_value_read st fctx inst dst;
      check_value_read st fctx inst src;
      check_value_read st fctx inst n;
      (match dst with
       | Reg rname ->
           (match Hashtbl.find_opt fctx.reg_id rname with
            | Some id when is_const_origin st id ->
                fail fctx inst Trap.Const_mutation
                  (Printf.sprintf "memcpy into @const borrow '%s'" rname) ~reg:rname ()
            | _ -> ())
       | _ -> ())
  | Memset { dst; val_byte; n } ->
      check_value_read st fctx inst dst;
      check_value_read st fctx inst val_byte;
      check_value_read st fctx inst n
  | Va_op _ -> ()
  | Rdtsc dst ->
      ignore
        (bind st fctx inst (rid fctx inst dst) Cap.mask_active ~ephemeral:true ())
  | Native _ -> ()
  | Assume_cap _ | Assert_cap _ | Register_contract _ | Assume_pred _
  | Assert_pred _ | Handle_fails _ -> ()

(* Join of two predecessor states at a phi point. *)
type join_result =
  | Join_ok of state * bool
  | Join_conflict of int * int * int

let join_states_go a b =
  incr stat_joins;
  (* Fast path: field-equal rows can neither conflict nor change a
     mask (every merge branch with ma = mb keeps ra), and the sole
     caller discards the merged state when no mask changed, so
     returning [a] is unobservable.  IntMap.equal allocates nothing,
     unlike merge, which rebuilds the whole tree even when both
     branches wrote the same masks into fresh row records. *)
  let taken_new =
    Hashtbl.fold
      (fun k _ acc -> acc || not (Hashtbl.mem a.taken k))
      b.taken false
  in
  if (not taken_new) &&
     (a.rows == b.rows ||
      IntMap.equal (fun x y -> x == y || x = y) a.rows b.rows)
  then begin incr stat_join_fast; Join_ok (a, false) end
  else begin
    let conflict = ref None in
    let mask_changed = ref taken_new in
    let rows =
      IntMap.merge
        (fun i rao rbo ->
           incr stat_join_merge_rows;
           match (rao, rbo) with
           | Some ra, Some rb ->
               let ma = ra.mask and mb = rb.mask in
               if ma = mb then Some ra
               else if ma = 0 then begin
                 if mb <> 0 then (mask_changed := true; incr stat_join_diff_rows);
                 Some rb
               end
               else if mb = 0 then Some ra
               else if (ra.flags land f_ephemeral <> 0) ||
                       (rb.flags land f_ephemeral <> 0) then begin
                 let nm = if ma = Cap.mask_consumed then mb else ma in
                 if nm <> ma then (mask_changed := true; incr stat_join_diff_rows);
                 Some { ra with mask = nm; flags = ra.flags lor f_ephemeral }
               end
               else if ma = Cap.mask_untracked || mb = Cap.mask_untracked then begin
                 if Cap.mask_untracked <> ma then (mask_changed := true; incr stat_join_diff_rows);
                 Some { ra with mask = Cap.mask_untracked }
               end
               else if ma land Cap.mask_borrow_view <> 0 &&
                       mb land Cap.mask_borrow_view <> 0 &&
                       ma land Cap.mask_active <> 0 &&
                       mb land Cap.mask_active <> 0 then
                 begin
                   if (ma land mb) <> ma then (mask_changed := true; incr stat_join_diff_rows);
                   Some { ra with mask = ma land mb }
                 end
               else if (ma land lnot Cap.mask_immutable) = Cap.mask_active &&
                       (mb land (Cap.mask_locked_read lor Cap.mask_locked_mut)) <> 0 &&
                       (mb land Cap.mask_active) = 0 then begin
                 if mb <> ma then (mask_changed := true; incr stat_join_diff_rows);
                 Some rb
               end
               else if (mb land lnot Cap.mask_immutable) = Cap.mask_active &&
                       (ma land (Cap.mask_locked_read lor Cap.mask_locked_mut)) <> 0 &&
                       (ma land Cap.mask_active) = 0 then begin
                 if ma <> mb then (mask_changed := true; incr stat_join_diff_rows);
                 Some ra
               end
               else if (ra.flags land f_moved <> 0) ||
                       (rb.flags land f_moved <> 0) then begin
                 let nm = if ma = Cap.mask_consumed then mb else ma in
                 if nm <> ma then (mask_changed := true; incr stat_join_diff_rows);
                 Some { ra with mask = nm }
               end
               else begin
                 if !conflict = None then conflict := Some (i, ma, mb);
                 Some ra
               end
           | Some ra, None -> Some ra
           | None, Some rb ->
               if rb.mask <> 0 then (mask_changed := true; incr stat_join_diff_rows);
               Some rb
           | None, None -> None)
        a.rows b.rows
    in
    (* The merged state is only kept by the caller when a mask
       changed; on conflict or no-change it is discarded, so defer
       the clone and the side-table merges until they are needed. *)
    (match !conflict with
     | Some (reg_id, ma, mb) -> Join_conflict (reg_id, ma, mb)
     | None when not !mask_changed -> Join_ok (a, false)
     | None ->
         incr stat_join_changed;
         let merged = clone_state a in
         merged.rows <- rows;
         merged.roots <- IntSet.union a.roots b.roots;
         Hashtbl.iter
           (fun k v ->
              let cur =
                match Hashtbl.find_opt merged.locks k with
                | Some n -> n
                | None -> 0
              in
              if v > cur then begin
                ensure_owned merged; Hashtbl.replace merged.locks k v
              end)
           b.locks;
         Hashtbl.iter
           (fun k v ->
              if not (Hashtbl.mem merged.children k) then begin
                ensure_owned merged; Hashtbl.replace merged.children k v
              end)
           b.children;
         (* atomic-ordering history from either predecessor must survive
            the join, else a later conflicting ordering is missed *)
         Hashtbl.iter
           (fun k v ->
              if not (Hashtbl.mem merged.atomics k) then begin
                ensure_owned merged; Hashtbl.replace merged.atomics k v
              end)
           b.atomics;
         Hashtbl.iter
           (fun k () ->
              if not (Hashtbl.mem merged.taken k) then begin
                ensure_owned merged; Hashtbl.replace merged.taken k ()
              end)
           b.taken;
         Join_ok (merged, true))
  end

let join_states a b =
  if prof_on () then begin
    let t_ = Unix.gettimeofday () in
    let r = join_states_go a b in
    tm_join := !tm_join +. (Unix.gettimeofday () -. t_);
    r
  end
  else join_states_go a b

let successors fctx idx =
  match fctx.module_.insts.(idx).body with
  | Jmp l -> [ l ]
  | Br { then_label; else_label; _ } -> [ then_label; else_label ]
  | Br_null { null_label; notnull_label; _ } -> [ null_label; notnull_label ]
  | _ -> []

let fail_at_label module_ fsig idx t msg reg ?expected ?actual ?func_name ?is_ffi () =
  let inst = module_.insts.(idx) in
  let (up_file, up_line, up_col) =
    match inst.upstream with
    | Some u -> (Some u.ufile, u.uline, u.ucol)
    | None -> (None, 0, 0)
  in
  Trap.raise_report
    (Trap.make t ~message:msg ~file:inst.origin_file ~line:inst.expanded_line
       ~source_line:inst.source_line ?register:(if reg = "" then None else Some reg)
       ?func:(Some (match func_name with Some f -> f | None -> write_header fsig))
       ?is_ffi_wrapper:is_ffi ?expected_mask:expected ?actual_mask:actual
       ?upstream_file:up_file ~upstream_line:up_line ~upstream_col:up_col ())

(* One fused setup pass (compile perf): register collection
   (discovery order is reg_id order), released-anywhere name set,
   label table + duplicate check, loop-region inputs, leaders,
   and the first fallthrough trap candidate.  Previously register
   collection and setup were two full walks.  Trap order is
   preserved exactly: a duplicate label anywhere traps during
   this pass, before the recorded fallthrough / unknown-label
   candidate is raised after it; fallthrough vs unknown keeps
   the old per-index order, fallthrough first at the same index;
   the end-of-body terminator check still runs after both.
   Released names are resolved through reg_id by the caller, so
   names that are not registers (e.g. consts) are ignored exactly
   as before. *)
let collect_setup m fsig lo hi =
  let seen = Hashtbl.create 64 in
  let order = ref [] in
  let add name =
    if name <> "" && not (Hashtbl.mem seen name) then begin
      Hashtbl.replace seen name true;
      order := name :: !order
    end
  in
  let add_value = function Reg r -> add r | _ -> () in
  let add_base name =
    if find_const m name = None then add name
  in
  let released_names : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let set_released name = Hashtbl.replace released_names name () in
  let labels = Hashtbl.create 16 in
  let leaders = Array.make (max 0 (hi - lo)) false in
  if hi > lo then leaders.(0) <- true;
  let jump_targets = ref [] in
  let alloc_sites = ref [] in
  let first_fallthrough : int option ref = ref None in
  List.iter (fun p -> add p.pname) fsig.params;
  for i = lo to hi - 1 do
    let body = m.insts.(i).body in
    (match body with
     | Release r -> set_released r
     | Move_inst r -> set_released r
     | Return (Some (Reg r)) -> set_released r
     | Assign { src = Reg r; _ } -> set_released r
     | Transfer { value_reg; _ } -> set_released value_reg
     | Call { args; _ } | Call_indirect { args; _ } ->
         List.iter
           (fun a ->
              if a.acap = Move then
                (match a.aval with Reg r -> set_released r | _ -> ()))
           args
     | _ -> ());
    (match body with
     | Label name ->
         leaders.(i - lo) <- true;
         if Hashtbl.mem labels name then
           fail_at_label m fsig i Trap.Duplicate_label
             (Printf.sprintf "duplicate label '%s'" name) name ();
         Hashtbl.replace labels name i
     | Alloc { dst; _ } -> alloc_sites := (i, dst) :: !alloc_sites
     | Jmp l -> jump_targets := (i, l) :: !jump_targets
     | Br { then_label; else_label; _ } ->
         jump_targets := (i, else_label) :: (i, then_label) :: !jump_targets
     | Br_null { null_label; notnull_label; _ } ->
         jump_targets := (i, notnull_label) :: (i, null_label) :: !jump_targets
     | _ -> ());
    if is_terminator body && i + 1 < hi then leaders.(i + 1 - lo) <- true;
    (* fallthrough candidate (panic-exempt); falling through into
       a label is legal.  Unknown-label candidates are recorded
       after the pass, when the label table is complete, in the
       original jump order; merging the two candidate streams by
       index (fallthrough first at equal index) is done by the
       caller. *)
    (match body with
     | Label _ -> ()
     | _ ->
         if i > lo && is_terminator m.insts.(i - 1).body &&
            (match m.insts.(i - 1).body with
             | Panic _ | Panic_msg _ -> false
             | _ -> true)
         then
           if !first_fallthrough = None then
             first_fallthrough := Some i);
    match body with
    | Alloc { dst; size; _ } -> add dst; add_value size
    | Load { dst; base; _ } -> add dst; add_base base
    | Store { base; value; _ } -> add_base base; add_value value
    | Atomic_load { dst; base; _ } -> add dst; add_base base
    | Atomic_store { base; value; _ } -> add_base base; add_value value
    | Cmpxchg { dst; ok; base; expected; new_value; _ } ->
        add dst;
        (match ok with Some o -> add o | None -> ());
        add_base base; add_value expected; add_value new_value
    | Atomic_rmw { dst; base; value; _ } -> add dst; add_base base; add_value value
    | Borrow { dst; src; _ } ->
        add dst;
        if find_const m src = None then add src
    | Move_inst r -> add_base r
    | Release r -> add_base r
    | Assign { dst; src } -> add dst; add_value src
    | Op { dst; a; b; c; _ } ->
        add dst; add_value a;
        Option.iter add_value b; Option.iter add_value c
    | Ptr_add { dst; base; off } -> add dst; add_base base; add_value off
    | Br { cond; _ } -> add cond
    | Br_null { reg; _ } -> add reg
    | Call { dst; args; _ } ->
        (match dst with Some d -> add d | None -> ());
        List.iter (fun a -> add_value a.aval) args
    | Call_indirect { dst; fn; args; _ } ->
        (match dst with Some d -> add d | None -> ());
        add_value fn;
        List.iter (fun a -> add_value a.aval) args
    | Try_op { dst; src } -> add dst; add src
    | Try_bare src -> add src
    | Return (Some v) -> add_value v
    | Return None -> ()
    | Panic v -> add_value v
    | Panic_msg { code; msg; len } ->
        add_value code; Option.iter add_value msg; Option.iter add_value len
    | Raw_cast { dst; src } | Assume_safe { dst; src } | Assume_borrow { dst; src; _ } ->
        add dst; add src
    | Transfer { container; value_reg } -> add container; add value_reg
    | Memcpy { dst; src; n } | Memmove { dst; src; n } ->
        add_value dst; add_value src; add_value n
    | Memset { dst; val_byte; n } -> add_value dst; add_value val_byte; add_value n
    | Va_op { operands; _ } -> List.iter add operands
    | Rdtsc dst -> add dst
    | Fence _ | Jmp _ | Early_return | Label _ | Native _ -> ()
    | Assume_cap _ | Assert_cap _ | Register_contract _ | Assume_pred _
    | Assert_pred _ | Handle_fails _ -> ()
  done;
  let names = Array.of_list (List.rev !order) in
  let ids = Hashtbl.create 64 in
  Array.iteri (fun i n -> Hashtbl.replace ids n i) names;
  (names, ids, released_names, labels, leaders, !jump_targets,
   !alloc_sites, !first_fallthrough)

let verify_func module_ const_index callees fsig =
  let (lo, hi) = func_range module_ fsig in
  let (reg_names, reg_id, released_names, labels, leaders,
       jump_targets, alloc_sites, first_fallthrough) =
    collect_setup module_ fsig lo hi
  in
  let nregs = Array.length reg_names in
  let released_anywhere = Array.make nregs false in
  Hashtbl.iter
    (fun name () ->
       match Hashtbl.find_opt reg_id name with
       | Some id -> released_anywhere.(id) <- true
       | None -> ())
    released_names;
  let loop_locals = Array.make nregs false in
  let fctx =
    { module_; sig_ = fsig; lo; hi; reg_names; reg_id; const_index;
      released_anywhere; loop_locals; callees }
  in
  (* loop-local allocation regions (leak-check exemption) via a
     difference array over region intervals: the old per-alloc
     List.exists over regions was O(allocs * regions) *)
  (let max_back : (string, int) Hashtbl.t = Hashtbl.create 16 in
   List.iter
     (fun (i, name) ->
        match Hashtbl.find_opt labels name with
        | Some head_idx when i > head_idx ->
            let cur =
              match Hashtbl.find_opt max_back name with
              | Some mm -> max mm i
              | None -> i
            in
            Hashtbl.replace max_back name cur
        | _ -> ())
     jump_targets;
   if Hashtbl.length max_back > 0 && alloc_sites <> [] then begin
     let diff = Array.make (hi - lo + 1) 0 in
     Hashtbl.iter
       (fun name b ->
          match Hashtbl.find_opt labels name with
          | Some head_idx ->
              diff.(head_idx - lo) <- diff.(head_idx - lo) + 1;
              if b + 1 - lo < Array.length diff then
                diff.(b + 1 - lo) <- diff.(b + 1 - lo) - 1
          | None -> ())
       max_back;
     let cover = Array.make (max 0 (hi - lo)) false in
     let depth = ref 0 in
     for k = 0 to hi - lo - 1 do
       depth := !depth + diff.(k);
       cover.(k) <- !depth > 0
     done;
     List.iter
       (fun (i, dst) ->
          if cover.(i - lo) then
            (match Hashtbl.find_opt reg_id dst with
             | Some id -> loop_locals.(id) <- true
             | None -> ()))
       alloc_sites
   end);
  (* unknown-label candidates in original order, merged with the
     fallthrough candidate by index *)
  let unknown_trap =
    let rec go = function
      | [] -> None
      | (i, l) :: rest ->
          if Hashtbl.mem labels l then go rest
          else Some (i, l)
    in
    go (List.rev jump_targets)
  in
  (match (first_fallthrough, unknown_trap) with
   | Some fi, Some (ui, ul) ->
       if fi <= ui then
         fail_at_label module_ fsig fi Trap.Fallthrough_forbidden
           "instruction after terminator without an intervening label" "" ()
       else
         fail_at_label module_ fsig ui Trap.Forbidden_syntax
           (Printf.sprintf "unknown label '%s'" ul) ul ()
   | Some fi, None ->
       fail_at_label module_ fsig fi Trap.Fallthrough_forbidden
         "instruction after terminator without an intervening label" "" ()
   | None, Some (ui, ul) ->
       fail_at_label module_ fsig ui Trap.Forbidden_syntax
         (Printf.sprintf "unknown label '%s'" ul) ul ()
   | None, None -> ());
  if hi > lo && not (is_terminator module_.insts.(hi - 1).body) then
    fail_at_label module_ fsig (hi - 1) Trap.Fallthrough_forbidden
      "function body ends without a terminator (jmp/br/return/panic)" "" ();
  (* basic blocks from the leaders bool array: already sorted *)
  let block_starts =
    let acc = ref [] in
    for k = hi - lo - 1 downto 0 do
      if leaders.(k) then acc := (lo + k) :: !acc
    done;
    Array.of_list !acc
  in
  let nblocks = Array.length block_starts in
  let block_end b =
    if b + 1 < nblocks then block_starts.(b + 1) else hi
  in
  (* binary search: greatest block start <= idx (block_starts is
     sorted and starts at lo <= idx for every in-function idx);
     the old linear scan from block 0 made label-dense functions
     O(blocks^2) *)
  let block_of_idx idx =
    let lo_b = ref 0 and hi_b = ref nblocks in
    while !lo_b + 1 < !hi_b do
      let mid = (!lo_b + !hi_b) / 2 in
      if block_starts.(mid) <= idx then lo_b := mid else hi_b := mid
    done;
    !lo_b
  in
  (* entry state from params *)
  let entry_state = new_state () in
  List.iter
    (fun p ->
       let id = Hashtbl.find reg_id p.pname in
       let (mask, okind, oid) =
         match p.pcap with
         | By_value ->
             if p.pty = Ptr then (Cap.mask_untracked, o_none, 0)
             else (Cap.mask_active, o_none, 0)
         | Move -> (Cap.mask_active, o_none, 0)
         | Borrow ->
             (Cap.mask_active lor Cap.mask_borrow_view lor Cap.mask_locked_read,
              o_param, id)
         | Raw -> (Cap.mask_untracked, o_none, 0)
       in
       entry_state.rows <-
         IntMap.add id
         { mask;
           flags = (if is_scalar p.pty || p.pcap = Borrow then f_ephemeral else 0);
           okind; oid; iparent = -1; fty = -1 }
         entry_state.rows)
    fsig.params;
  let in_states : state option array = Array.make nblocks None in
  if nblocks > 0 then in_states.(0) <- Some entry_state;
  (* Predecessor counts for the straight-line chain walk below:
     a block with exactly one predecessor on a sole-successor
     edge from the entry may be processed in place on its input
     state without cloning. *)
  let pred_counts = Array.make nblocks 0 in
  let succs_of : int list array = Array.make nblocks [] in
  (* Rich successor cache (compile perf): (block, target idx,
     label) per edge, built once here; the worklist loop used to
     recompute successors + label lookup + block_of_idx on every
     block visit (join blocks are visited repeatedly).  Edge order
     is identical: jump successors in successors order, then the
     fallthrough edge. *)
  let succs_rich : (int * int * string) list array =
    Array.make nblocks [] in
  for b = 0 to nblocks - 1 do
    let start = block_starts.(b) and stop = block_end b in
    let rich =
      (if stop > start then
         Util.map
           (fun lname ->
              let target_idx = Hashtbl.find labels lname in
              (block_of_idx target_idx, target_idx, lname))
           (successors fctx (stop - 1))
       else [])
      @ (if stop > start && stop < hi &&
            not (is_terminator module_.insts.(stop - 1).body)
         then
           let lname =
             match module_.insts.(stop).body with Label n -> n | _ -> ""
           in
           [ (block_of_idx stop, stop, lname) ]
         else [])
    in
    succs_rich.(b) <- rich;
    let succ_blocks = Util.map (fun (sb, _, _) -> sb) rich in
    succs_of.(b) <- succ_blocks;
    List.iter
      (fun sb -> pred_counts.(sb) <- pred_counts.(sb) + 1)
      succ_blocks
  done;
  (* Straight-line chains from the entry block: blocks reachable by
     following sole-successor edges where every block has exactly
     one predecessor.  Their state object is uniquely owned, so
     they may be processed in place; everything else clones. *)
  let in_chain = Array.make nblocks false in
  (if nblocks > 0 && pred_counts.(0) = 0 then begin
     let rec walk b =
       if not in_chain.(b) then begin
         in_chain.(b) <- true;
         let succs = succs_of.(b) in
         if List.length succs = 1 then begin
           let nxt = List.hd succs in
           if pred_counts.(nxt) = 1 then walk nxt
         end
       end
     in
     walk 0
   end);
  (* worklist as a min-heap by block index: processing in near-topological
     order prevents join blocks from being evaluated before all forward
     predecessors have arrived (structured if/else joins) *)
  (* capacity-doubling heap buffer: the old version copied the
     whole heap array on every enqueue/dequeue, O(B^2) words per
     function.  Sift comparisons/order are unchanged, so block
     processing order is identical. *)
  let heap : int array ref = ref (Array.make 16 0) in
  let heap_size = ref 0 in
  let inqueue = Array.make nblocks false in
  let enqueue b =
    if not inqueue.(b) then begin
      inqueue.(b) <- true;
      if !heap_size = Array.length !heap then begin
        let h2 = Array.make (2 * Array.length !heap) 0 in
        Array.blit !heap 0 h2 0 !heap_size;
        heap := h2
      end;
      let h = !heap in
      let n = !heap_size in
      h.(n) <- b;
      heap_size := n + 1;
      let i = ref n in
      while !i > 0 do
        let par = (!i - 1) / 2 in
        if h.(par) <= h.(!i) then i := -1
        else begin
          let t = h.(par) in
          h.(par) <- h.(!i);
          h.(!i) <- t;
          i := par
        end
      done
    end
  in
  let dequeue () =
    let h = !heap in
    let n = !heap_size in
    let top = h.(0) in
    heap_size := n - 1;
    if n > 1 then begin
      (* replicate the old copy-based dequeue array shape exactly:
         shift left, last element to root (duplicated at the tail
         slot).  A textbook heap removal changes block processing
         order and flips order-dependent join/trap outcomes
         (lockf UseAfterMove), so order is preserved verbatim;
         the win is no allocation, memmove only. *)
      let last = h.(n - 1) in
      Array.blit h 1 h 0 (n - 1);
      h.(0) <- last;
      let rec down i =
        let l = 2 * i + 1 in
        let r = l + 1 in
        let smallest = ref i in
        if l < n - 1 && h.(l) < h.(!smallest) then smallest := l;
        if r < n - 1 && h.(r) < h.(!smallest) then smallest := r;
        if !smallest <> i then begin
          let t = h.(i) in
          h.(i) <- h.(!smallest);
          h.(!smallest) <- t;
          down !smallest
        end
      in
      down 0
    end;
    top
  in
  if nblocks > 0 then enqueue 0;
  while !heap_size > 0 do
    let b = dequeue () in
    inqueue.(b) <- false;
    incr stat_blocks;
    (match in_states.(b) with
     | None -> ()
     | Some in_st ->
         let st = if in_chain.(b) then in_st else clone_state in_st in
         let start = block_starts.(b) and stop = block_end b in
         let bi = ref start in
         let stop_processing = ref false in
         let tp_ = if prof_on () then Unix.gettimeofday () else 0.0 in
         while !bi < stop && not !stop_processing do
           process_inst st fctx !bi;
           (match module_.insts.(!bi).body with
            | Panic _ | Panic_msg _ -> stop_processing := true
            | _ -> ());
           incr bi
         done;
         if prof_on () then tm_process := !tm_process +. (Unix.gettimeofday () -. tp_);
         let propagate ~move sb target_idx lname =
           match in_states.(sb) with
           | None ->
               in_states.(sb) <- Some (if move then st else clone_state st);
               enqueue sb
           | Some existing ->
               (match join_states existing st with
                | Join_conflict (reg_id, exp_mask, act_mask) ->
                    fail_at_label module_ fsig target_idx
                      Trap.Phi_state_conflict
                      (Printf.sprintf "phi state conflict for '%s' at label '%s'"
                         reg_names.(reg_id) lname)
                      reg_names.(reg_id)
                      ~expected:exp_mask ~actual:act_mask
                      ~func_name:fsig.fname ~is_ffi:(is_ffi_wrapper fsig) ();
                | Join_ok (merged, mask_changed) ->
                    if mask_changed then begin
                      in_states.(sb) <- Some merged;
                      enqueue sb
                    end)
         in
         let succs = succs_rich.(b) in
         let single = List.length succs = 1 in
         let last_idx = List.length succs - 1 in
         List.iteri
           (fun idx (sb, target_idx, lname) ->
              propagate ~move:(single || idx = last_idx) sb target_idx lname)
           succs)
  done;
  hi - lo

let precheck_calls module_ =
  (* sci validates call shapes during metadata collection, before
     per-body ownership checks: unknown callees, arg counts and
     capability-prefix mismatches trap here first *)
  let fail_at inst msg =
    Trap.raise_report
      (Trap.make Trap.Capability_mismatch ~message:msg
         ~file:inst.origin_file ~line:inst.expanded_line
         ~source_line:inst.source_line ())
  in
  (* callee + param count cached per func name: find_sig and
     List.length params repeated at every call site *)
  let cache = Hashtbl.create 256 in
  (* synthesized sys_* sigs shared by (name, cap pattern):
     sigs are immutable, and retaining one fresh sig per site
     in the callees array costs more major-GC than the
     transient per-visit synthesis it replaces *)
  let synth_cache = Hashtbl.create 64 in
  let synth_cached func args =
    let fl = String.length func in
    let kb = Bytes.create (fl + 1 + List.length args) in
    Bytes.blit_string func 0 kb 0 fl;
    Bytes.set kb fl '\000';
    let rec fill i = function
      | [] -> ()
      | a :: rest ->
          Bytes.set kb i
            (match a.acap with
             | Borrow -> '&' | Move -> '^' | Raw -> '*'
             | By_value -> 'v');
          fill (i + 1) rest
    in
    fill (fl + 1) args;
    let key = Bytes.unsafe_to_string kb
    in
    match Hashtbl.find_opt synth_cache key with
    | Some hit -> hit
    | None ->
        let hit = synth_sys_sig func args in
        Hashtbl.replace synth_cache key hit;
        hit
  in
  (* resolved callee per instruction index, handed to do_call
     so verify-body does not redo find_sig/arity/cap per visit *)
  let callees = Array.make (Array.length module_.insts) None in
  Array.iteri
    (fun idx inst ->
       match inst.body with
       | Call { func; args; _ } ->
           (if Util.starts_with func "sys_" then
              (* undeclared sys_*: pre-synthesize the slot once
                 instead of re-synthesizing per block revisit.
                 Declared sys_* keeps None: do_call rechecks
                 arity/cap per visit, and filling Some here
                 would drop those traps or move them into
                 precheck order (unreachable blocks included). *)
              (match
                 match Hashtbl.find_opt cache func with
                 | Some hit -> hit
                 | None ->
                     let hit =
                       match find_sig module_ func with
                       | None -> None
                       | Some callee ->
                           Some (callee, List.length callee.params)
                     in
                     Hashtbl.replace cache func hit;
                     hit
               with
               | Some _ -> ()
               | None -> callees.(idx) <- Some (synth_cached func args))
            else
              (match
                 match Hashtbl.find_opt cache func with
                 | Some hit -> hit
                 | None ->
                     let hit =
                       match find_sig module_ func with
                       | None -> None
                       | Some callee ->
                           Some (callee, List.length callee.params)
                     in
                     Hashtbl.replace cache func hit;
                     hit
               with
               | None ->
                   fail_at inst
                     (Printf.sprintf "call to unknown function '@%s'" func)
               | Some (callee, nparams) ->
                   callees.(idx) <- Some (callee, nparams);
                   let nargs = List.length args in
                   if (not callee.is_variadic) && nargs <> nparams then
                     fail_at inst
                       (Printf.sprintf
                          "call to '@%s' has %d arguments, signature declares %d"
                          func nargs nparams);
                   (* one-pass zip: nth+length per arg was O(arity^2) *)
                   let rec go idx params args =
                     match (params, args) with
                     | prm :: prest, arg :: arest ->
                         let const_ok =
                           (match arg.aval with
                            | Const_ref _ ->
                                (arg.acap = Borrow || arg.acap = By_value) &&
                                (prm.pcap = Borrow || prm.pcap = By_value) &&
                                prm.pty = Ptr
                            | _ ->
                                arg.acap = Borrow && prm.pcap = By_value &&
                                prm.pty = Ptr)
                         in
                         if arg.acap <> prm.pcap && not const_ok then
                           fail_at inst
                             (Printf.sprintf
                                "argument %d of '@%s': prefix '%s' does not match parameter '%s' (%s)"
                                (idx + 1) func (cap_text arg.acap) prm.pname
                                (cap_text prm.pcap));
                         go (idx + 1) prest arest
                     | _ -> ()
                   in
                   go 0 callee.params args))
       | _ -> ())
    module_.insts;
  callees

(* Fn-size guard, calibrated to the sci policy restated by the user
   (komodo relay 60217): warn above 2_000 flattened instructions in
   one function, reject above 5_000.  The point is deliberate: a
   single function must not grow too long and has to be split, so
   there is no disable switch -- a threshold of 0 (or negative) is
   invalid, not "off".  Frontends are expected to outline/split
   generated code under the warn tier (ocaml-sa sweep max is 1704).
   The earlier 1_000_000 default with --fn-size-error 0 disabling
   is withdrawn. *)
let default_fn_size_warn = 2_000

let default_fn_size_limit = 5_000

let fn_size_warn = ref default_fn_size_warn

let fn_size_limit = ref default_fn_size_limit

let verify module_ =
  stat_clones := 0; stat_joins := 0; stat_blocks := 0;
  stat_join_fast := 0; stat_join_merge_rows := 0; stat_join_changed := 0;
  stat_join_diff_rows := 0;
  tm_clone := 0.0; tm_join := 0.0; tm_process := 0.0;
  let profile = Sys.getenv_opt "SA_PROFILE" <> None in
  prof_cached := profile;
  let t_pre = if profile then Unix.gettimeofday () else 0.0 in
  Cap_contract.check module_;
  let callees = precheck_calls module_ in
  (* verify-body clock starts after precheck: the old single t0
     counted precheck in both segments, inflating verify-body *)
  let t0 = if profile then Unix.gettimeofday () else 0.0 in
  if profile then
    Printf.eprintf "[profile] precheck %.3fs\n%!" (t0 -. t_pre);
  let total = ref 0 in
  (* const name -> index, built once per module: rebuilding it in
     every verify_func made const-heavy chunks O(functions*consts).
     Last duplicate wins, matching the old per-function build. *)
  let const_index = Hashtbl.create (max 16 (List.length module_.consts)) in
  List.iteri
    (fun i c -> Hashtbl.replace const_index c.cname i)
    module_.consts;
  List.iter
    (fun fsig ->
       if has_body fsig then begin
         let (lo, hi) = func_range module_ fsig in
         let size = hi - lo in
         if size > !fn_size_limit then begin
           let inst = module_.insts.(lo) in
           Trap.raise_report
             (Trap.make Trap.Fn_size_limit_exceeded
                ~message:
                  (Printf.sprintf
                     "fn-size-guard: error: function '%s' has %d instructions (limit %d; effective thresholds warn=%d/error=%d)"
                     fsig.fname size !fn_size_limit !fn_size_warn
                     !fn_size_limit)
                ~file:inst.origin_file ~line:inst.expanded_line
                ~source_line:inst.source_line
                ?func:(Some (write_header fsig))
                ~hint:"split the function into smaller units, or replace mechanical repetition with a loop or a shared helper" ())
         end
         else if size > !fn_size_warn then
           Printf.eprintf
             "fn-size-guard: warning: function '%s' has %d instructions (limit %d; effective thresholds warn=%d/error=%d); split the function into smaller units\n%!"
             fsig.fname size !fn_size_warn !fn_size_warn !fn_size_limit;
         total := !total + verify_func module_ const_index callees fsig
       end)
    module_.sigs;
  if profile then
    Printf.eprintf "[profile] verify-body total %.3fs clones=%d joins=%d join_fast=%d join_merge_rows=%d join_changed=%d join_diff_rows=%d blocks=%d clone=%.2fs join=%.2fs process=%.2fs\n%!"
      (Unix.gettimeofday () -. t0) !stat_clones !stat_joins !stat_join_fast
      !stat_join_merge_rows !stat_join_changed !stat_join_diff_rows !stat_blocks
      !tm_clone !tm_join !tm_process;
  !total
