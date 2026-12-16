(* Referee: linear-scan ownership verification with the O(1)
   capability bitmask (sci/src/common/capability.zig +
   sci/src/referee/table.zig semantics).

   Implementation strategy: the instruction stream of each function
   is split into basic blocks at labels; a forward dataflow pass
   propagates register-mask states from the entry block.  Join
   points require identical masks on every incoming edge
   (PhiStateConflict otherwise), which is the strict form of sci's
   "bitwise AND at phi points" rule.  Blocks unreachable from the
   entry are skipped, matching sci.

   Borrow mutability is inferred the sci way: [&r] creates a shared
   view; a store through the view upgrades it (and the parent) to
   Locked_Mut.  [&mut r] (accepted by sci's classifier) creates the
   exclusive view immediately. *)

open Syntax
open Sa_types
module Cap = Capability

type reg_info = {
  mutable mask : int;
  mutable origin : string option;
  mutable is_stack : bool;
  mutable view_mut : bool;
  mutable interior_parent : string option;
  mutable ephemeral : bool;
  mutable fallible_ty : prim_type option;
  mutable alloc_root : bool;
}

type state = {
  regs : (string, reg_info) Hashtbl.t;
  locks : (string, int) Hashtbl.t;
  atomics : ((string * int64), atomic_ordering) Hashtbl.t;
}

let new_state () =
  { regs = Hashtbl.create 32; locks = Hashtbl.create 16;
    atomics = Hashtbl.create 16 }

let clone_state st =
  let regs = Hashtbl.create 32 in
  Hashtbl.iter
    (fun k v ->
       Hashtbl.replace regs k
         { mask = v.mask; origin = v.origin; is_stack = v.is_stack;
           view_mut = v.view_mut; interior_parent = v.interior_parent;
           ephemeral = v.ephemeral; fallible_ty = v.fallible_ty;
           alloc_root = v.alloc_root })
    st.regs;
  let locks = Hashtbl.create 16 in
  Hashtbl.iter (fun k v -> Hashtbl.replace locks k v) st.locks;
  let atomics = Hashtbl.create 16 in
  Hashtbl.iter (fun k v -> Hashtbl.replace atomics k v) st.atomics;
  { regs; locks; atomics }

(* Join of two predecessor states at a phi point.
   A register that is Uninitialized (0) on one edge may be defined
   on the other (macro temporaries, branch-local values): the join
   takes the defined side's state.  Any other mask disagreement is
   a PhiStateConflict. *)
type join_result =
  | Join_ok of state
  | Join_conflict of string * int * int

let copy_info info =
  { mask = info.mask; origin = info.origin; is_stack = info.is_stack;
    view_mut = info.view_mut; interior_parent = info.interior_parent;
    ephemeral = info.ephemeral; fallible_ty = info.fallible_ty;
    alloc_root = info.alloc_root }

let join_states a b =
  let merged = clone_state a in
  let conflict = ref None in
  let keys = Hashtbl.create 32 in
  Hashtbl.iter (fun k _ -> Hashtbl.replace keys k ()) a.regs;
  Hashtbl.iter (fun k _ -> Hashtbl.replace keys k ()) b.regs;
  Hashtbl.iter
    (fun k () ->
       if !conflict = None then begin
         let ia = Hashtbl.find_opt a.regs k in
         let ib = Hashtbl.find_opt b.regs k in
         let ma = match ia with Some i -> i.mask | None -> 0 in
         let mb = match ib with Some i -> i.mask | None -> 0 in
         let eph =
           (match ia with Some i -> i.ephemeral | None -> false) ||
           (match ib with Some i -> i.ephemeral | None -> false)
         in
         if ma = mb then ()
         else if eph then
           (* ephemeral scalars may be released on only some paths;
              the join keeps a live mask when either side has one *)
           (match Hashtbl.find_opt merged.regs k with
            | Some info ->
                if info.mask = Cap.mask_consumed then
                  info.mask <- mb;
                info.ephemeral <- true
            | None ->
                (match ib with
                 | Some i2 -> Hashtbl.replace merged.regs k (copy_info i2)
                 | None -> ()))
         else if ma = 0 then
           (match ib with
            | Some info -> Hashtbl.replace merged.regs k (copy_info info)
            | None -> ())
         else if mb = 0 then ()
         else if ma = Cap.mask_untracked || mb = Cap.mask_untracked then
           (* settled on one edge (stored/passed away), live on the
              other: the join is settled *)
           (match Hashtbl.find_opt merged.regs k with
            | Some info -> info.mask <- Cap.mask_untracked
            | None ->
                (match (if ma = Cap.mask_untracked then ia else ib) with
                 | Some i2 -> Hashtbl.replace merged.regs k (copy_info i2)
                 | None -> ()))
         else if ma land Cap.mask_borrow_view <> 0 &&
                 mb land Cap.mask_borrow_view <> 0 &&
                 ma land Cap.mask_active <> 0 &&
                 mb land Cap.mask_active <> 0 then
           (* borrow-view mutability upgrade on one edge: join by AND *)
           (match Hashtbl.find_opt merged.regs k with
            | Some info -> info.mask <- info.mask land ma land mb
            | None -> ())
         else conflict := Some (k, ma, mb)
       end)
    keys;
  Hashtbl.iter
    (fun k v ->
       let cur =
         match Hashtbl.find_opt merged.locks k with Some n -> n | None -> 0
       in
       if v > cur then Hashtbl.replace merged.locks k v)
    b.locks;
  (match !conflict with
   | Some (reg, ma, mb) -> Join_conflict (reg, ma, mb)
   | None -> Join_ok merged)

let state_masks_equal a b =
  let diff = ref false in
  Hashtbl.iter
    (fun k i ->
       let mb =
         match Hashtbl.find_opt b.regs k with Some j -> j.mask | None -> 0
       in
       if i.mask <> mb then diff := true)
    a.regs;
  Hashtbl.iter
    (fun k j ->
       if not (Hashtbl.mem a.regs k) && j.mask <> 0 then diff := true)
    b.regs;
  not !diff

type fctx = {
  module_ : module_;
  sig_ : func_sig;
  lo : int;
  hi : int;
  released_anywhere : (string, bool) Hashtbl.t;
  loop_locals : (string, bool) Hashtbl.t;
}

let fail (fctx : fctx) inst t msg ?reg ?registers ?hint ?expected ?actual () =
  ignore registers;
  let (up_file, up_line, up_col) =
    match inst.upstream with
    | Some u -> (Some u.ufile, u.uline, u.ucol)
    | None -> (None, 0, 0)
  in
  let _ = fctx in
  Trap.raise_report
    (Trap.make t ~message:msg ~file:inst.origin_file ~line:inst.expanded_line
       ~source_line:inst.source_line ?register:reg
       ?func:(Some (write_header fctx.sig_))
       ?is_ffi_wrapper:(Some (is_ffi_wrapper fctx.sig_))
       ?expected_mask:expected ?actual_mask:actual ?hint
       ?upstream_file:up_file ~upstream_line:up_line ~upstream_col:up_col ())

let mask_of st r =
  match Hashtbl.find_opt st.regs r with Some info -> info.mask | None -> 0

let info_of st r = Hashtbl.find_opt st.regs r

let is_consumed_mask m = m = Cap.mask_consumed
let is_live_mask m =
  m <> 0 && not (is_consumed_mask m) && m <> Cap.mask_untracked

let bind st fctx inst dst mask ?origin ?(stack = false) ?(mut = false)
    ?interior_parent ?(ephemeral = false) ?fallible_ty ?(alloc_root = false) () =
  (match info_of st dst with
   | Some info when is_live_mask info.mask && not info.ephemeral &&
                    not (Hashtbl.mem fctx.loop_locals dst) ->
       fail fctx inst Trap.Register_redefinition
         (Printf.sprintf "register '%s' is still live" dst) ~reg:dst
         ~hint:"release (!r) or move (^r) it first, or use a fresh name" ();
   | _ -> ());
  let info =
    { mask; origin; is_stack = stack; view_mut = mut; interior_parent;
      ephemeral; fallible_ty; alloc_root }
  in
  Hashtbl.replace st.regs dst info;
  info

let unknown_or_moved st fctx inst r =
  let m = mask_of st r in
  if m = 0 then
    fail fctx inst Trap.Unknown_register
      (Printf.sprintf "unknown register '%s'" r) ~reg:r ();
  if is_consumed_mask m then
    fail fctx inst Trap.Use_after_move
      (Printf.sprintf "register '%s' was already consumed" r) ~reg:r
      ~hint:"a moved/released register cannot be used again" ()

(* Read access to a register (load base, op operand, call by-value). *)
let read_check st fctx inst r =
  (* ephemeral scalars have no ownership: reading one after a
     release reads the still-present slot value (demo 435) *)
  (match info_of st r with
   | Some info when info.ephemeral && is_consumed_mask info.mask -> ()
   | _ -> unknown_or_moved st fctx inst r);
  let info = Hashtbl.find st.regs r in
  if info.mask land Cap.mask_borrow_view <> 0 then ()
  else if info.mask land Cap.mask_locked_mut <> 0 then
    fail fctx inst Trap.Borrow_conflict
      (Printf.sprintf "register '%s' is mutably borrowed" r) ~reg:r
      ~expected:Cap.mask_active ~actual:info.mask
      ~hint:"release the live borrow first (!view)" ();
  info

let is_const_origin = function
  | Some o -> Util.starts_with o "@const:"
  | None -> false

(* Store access.  Returns the register info to let the caller apply
   the read->mut upgrade for ordinary borrow views. *)
let write_check st fctx inst r =
  unknown_or_moved st fctx inst r;
  let info = Hashtbl.find st.regs r in
  if info.mask land Cap.mask_immutable <> 0 && info.mask land Cap.mask_borrow_view = 0
  then
    fail fctx inst Trap.Const_mutation
      (Printf.sprintf "cannot store through immutable '%s'" r) ~reg:r
      ~hint:"@const values are read-only" ();
  if info.mask land Cap.mask_borrow_view <> 0 then begin
    if is_const_origin info.origin then
      fail fctx inst Trap.Const_mutation
        (Printf.sprintf "cannot store through a borrow of @const '%s'" r)
        ~reg:r ~hint:"@const values are read-only" ();
    (* stores through FFI borrows are the airlock's business:
       sci permits them in @ffi_wrapper regardless of mut *)
    if info.mask land Cap.mask_ffi_borrow <> 0 && not info.view_mut then begin
      info.view_mut <- true;
      info.mask <- info.mask lor Cap.mask_locked_mut
    end;
    info
  end
  else if info.mask land Cap.mask_locked_read <> 0 && info.mask land Cap.mask_locked_mut = 0 then begin
    fail fctx inst Trap.Read_write_conflict
      (Printf.sprintf "register '%s' is borrowed for reading" r) ~reg:r
      ~hint:"take the borrow through a view (&r) so it can be upgraded, or release it" ()
  end
  else if info.mask land Cap.mask_locked_mut <> 0 then begin
    fail fctx inst Trap.Borrow_conflict
      (Printf.sprintf "register '%s' is mutably borrowed" r) ~reg:r
      ~hint:"store through the borrow view instead" ()
  end
  else info

let upgrade_view_to_mut st fctx inst view_info view_name =
  if view_info.view_mut then ()
  else begin
    match view_info.origin with
    | Some parent when not (is_const_origin (Some parent)) ->
        let refs =
          match Hashtbl.find_opt st.locks parent with Some n -> n | None -> 0
        in
        if refs > 1 then
          fail fctx inst Trap.Read_write_conflict
            (Printf.sprintf "cannot make borrow '%s' mutable while %d borrows are live"
               view_name refs)
            ~reg:view_name
            ~hint:"release the other borrows first" ();
        (match info_of st parent with
         | Some pinfo when pinfo.mask land Cap.mask_borrow_view = 0 ->
             pinfo.mask <- Cap.mask_locked_mut;
             view_info.view_mut <- true;
             view_info.mask <- view_info.mask lor Cap.mask_locked_mut
         | _ ->
             (* borrow of a borrow, or of an untracked/raw parent:
                only the view itself becomes mut *)
             view_info.view_mut <- true;
             view_info.mask <- view_info.mask lor Cap.mask_locked_mut)
    | _ ->
        view_info.view_mut <- true;
        view_info.mask <- view_info.mask lor Cap.mask_locked_mut
  end

let unlock_view st view_name view_info =
  (match view_info.origin with
   | Some parent when not (is_const_origin (Some parent)) ->
       let refs =
         match Hashtbl.find_opt st.locks parent with Some n -> n | None -> 0
       in
       let refs = max 0 (refs - 1) in
       Hashtbl.replace st.locks parent refs;
       if refs = 0 then
         (match info_of st parent with
          | Some pinfo when pinfo.mask land Cap.mask_borrow_view = 0 &&
                            (pinfo.mask land (Cap.mask_locked_read lor Cap.mask_locked_mut) <> 0) ->
              pinfo.mask <-
                (pinfo.mask land lnot (Cap.mask_locked_read lor Cap.mask_locked_mut))
                lor Cap.mask_active
          | _ -> ())
   | _ -> ());
  (* interior pointers derived from this view die with it --
     except children of @const views (function pointers and other
     immortal values loaded from constants stay alive) *)
  if not (is_const_origin view_info.origin) then
    Hashtbl.iter
      (fun _ info ->
         if info.interior_parent = Some view_name then
           info.mask <- Cap.mask_consumed)
      st.regs;
  view_info.mask <- 0

let move_check st fctx inst r ~escape_stack =
  if find_const fctx.module_ r <> None &&
     (match info_of st r with None -> true | Some _ -> false)
  then
    fail fctx inst Trap.Const_mutation
      (Printf.sprintf "cannot move @const '%s'" r) ~reg:r ();
  unknown_or_moved st fctx inst r;
  let info = Hashtbl.find st.regs r in
  if info.mask land Cap.mask_ffi_borrow <> 0 then
    fail fctx inst Trap.Ffi_ownership_violation
      (Printf.sprintf "cannot move FFI borrow '%s'" r) ~reg:r
      ~hint:"FFI borrows are views; the foreign owner frees the memory" ();
  if info.mask land Cap.mask_immutable <> 0 then
    fail fctx inst Trap.Const_mutation
      (Printf.sprintf "cannot move immutable '%s'" r) ~reg:r ();
  if info.mask land Cap.mask_borrow_view <> 0 then
    fail fctx inst Trap.Capability_mismatch
      (Printf.sprintf "cannot move borrow view '%s'" r) ~reg:r
      ~hint:"move the owning register, or release the view with !view" ();
  if info.mask land (Cap.mask_locked_read lor Cap.mask_locked_mut) <> 0 then
    fail fctx inst Trap.Borrow_conflict
      (Printf.sprintf "cannot move '%s' while it is borrowed" r) ~reg:r
      ~expected:Cap.mask_active ~actual:info.mask
      ~hint:"release the live borrow first (!view)" ();
  if escape_stack && info.is_stack then
    fail fctx inst Trap.Stack_escape
      (Printf.sprintf "stack allocation '%s' escapes the function" r) ~reg:r
      ~hint:"stack slots die at return; heap-allocate (alloc) escaping values" ();
  if info.mask = Cap.mask_untracked then ()
  else info.mask <- Cap.mask_consumed;
  info

let leak_check st fctx inst ~trap ~returned_reg =
  (* sci's test path verifies with exit-leak checks disabled
     (check_exit_leaks=false for @test bodies) *)
  if fctx.sig_.fkind <> Test_func then begin
  let leaked = ref [] in
  Hashtbl.iter
    (fun name info ->
       let root_escapes _name info =
         let rec walk cur depth =
           if depth > 32 then false
           else
             (match info_of st cur with
              | None -> false
              | Some ci ->
                  if returned_reg = Some cur then true
                  else if ci.mask = Cap.mask_untracked then true
                  else
                    (match ci.interior_parent with
                     | Some parent -> walk parent (depth + 1)
                     | None -> false))
         in
         (match info.interior_parent with
          | Some parent -> walk parent 0
          | None -> false)
       in
       let exempt =
         returned_reg = Some name ||
         info.ephemeral ||
         Hashtbl.mem fctx.loop_locals name ||
         (info.mask land Cap.mask_interior_ptr <> 0 && root_escapes name info) ||
         info.mask = 0 ||
         is_consumed_mask info.mask ||
         info.mask = Cap.mask_untracked ||
         info.is_stack ||
         (info.mask land Cap.mask_immutable <> 0)
       in
       if not exempt then
         if info.mask <> 0 && not (is_consumed_mask info.mask) &&
            info.mask <> Cap.mask_untracked
         then leaked := name :: !leaked)
    st.regs;
  (match !leaked with
   | [] -> ()
   | names ->
       let primary = List.hd names in
       fail fctx inst trap
         (Printf.sprintf "live register(s) at exit: %s"
            (String.concat ", " (List.rev names)))
         ~reg:primary
         ~hint:"release every owned register with !r before returning (SA has no implicit drops)"
         ())
  end

let check_value_read st fctx inst = function
  | Reg r -> ignore (read_check st fctx inst r)
  | Const_ref _ -> ()
  | Imm _ | Imm_u _ | Float_lit _ | Text_lit _ -> ()

let do_borrow st fctx inst dst src mut =
  (* @const source: dst = borrow view of an immutable global *)
  if find_const fctx.module_ src <> None &&
     (match info_of st src with None -> true | Some _ -> false)
  then begin
    ignore
      (bind st fctx inst dst
         (Cap.mask_active lor Cap.mask_borrow_view lor Cap.mask_immutable)
         ?origin:(Some ("@const:" ^ src)) ~mut ~ephemeral:true ());
    ()
  end
  else begin
    unknown_or_moved st fctx inst src;
    let pre_info = Hashtbl.find st.regs src in
    if pre_info.mask land Cap.mask_borrow_view = 0 &&
       pre_info.mask land Cap.mask_locked_mut <> 0
    then begin
      if mut then
        fail fctx inst Trap.Double_mutable_borrow
          (Printf.sprintf "register '%s' is already mutably borrowed" src)
          ~reg:src ~expected:Cap.mask_active ~actual:pre_info.mask ();
      fail fctx inst Trap.Borrow_conflict
        (Printf.sprintf "register '%s' is mutably borrowed" src)
        ~reg:src ~expected:Cap.mask_active ~actual:pre_info.mask
        ~hint:"release the mutable borrow first" ();
    end;
    let src_info = read_check st fctx inst src in
    if is_const_origin src_info.origin then
      ignore
        (bind st fctx inst dst src_info.mask ?origin:src_info.origin ~mut:false ())
    else begin
      let parent_mask = src_info.mask in
      let src_is_view = parent_mask land Cap.mask_borrow_view <> 0 in
      if not src_is_view then begin
        if parent_mask land Cap.mask_locked_mut <> 0 then begin
          if mut then
            fail fctx inst Trap.Double_mutable_borrow
              (Printf.sprintf "register '%s' is already mutably borrowed" src)
              ~reg:src ~expected:Cap.mask_active ~actual:parent_mask ();
          fail fctx inst Trap.Borrow_conflict
            (Printf.sprintf "register '%s' is mutably borrowed" src)
            ~reg:src ~expected:Cap.mask_active ~actual:parent_mask
            ~hint:"release the mutable borrow first" ();
        end;
        if parent_mask land Cap.mask_locked_read <> 0 && mut then
          fail fctx inst Trap.Read_write_conflict
            (Printf.sprintf "register '%s' has live read borrows" src)
            ~reg:src ~expected:Cap.mask_active ~actual:parent_mask
            ~hint:"release the read borrows before taking a mutable borrow" ();
        if mut then src_info.mask <- Cap.mask_locked_mut
        else if parent_mask land Cap.mask_locked_read = 0 &&
                parent_mask <> Cap.mask_untracked
        then src_info.mask <- Cap.mask_locked_read
      end;
      let view_mask =
        Cap.mask_active lor Cap.mask_borrow_view lor
        (if mut then Cap.mask_locked_mut else 0)
      in
      ignore (bind st fctx inst dst view_mask ?origin:(Some src) ~mut ());
      Hashtbl.replace st.locks src
        ((match Hashtbl.find_opt st.locks src with Some n -> n | None -> 0) + 1)
    end
  end

let do_release st fctx inst r =
  if find_const fctx.module_ r <> None &&
     (match info_of st r with None -> true | Some _ -> false)
  then
    fail fctx inst Trap.Const_mutation
      (Printf.sprintf "cannot release @const '%s'" r) ~reg:r
      ~hint:"@const values are read-only" ();
  let m = mask_of st r in
  if m = 0 then
    fail fctx inst Trap.Unknown_register
      (Printf.sprintf "unknown register '%s'" r) ~reg:r ();
  if is_consumed_mask m then
    fail fctx inst Trap.Use_after_move
      (Printf.sprintf "register '%s' was already released/moved (double free)" r)
      ~reg:r ();
  (match info_of st r with
   | None -> ()
   | Some info ->
       (* releasing a fallible holder without ? is a plain drop
          in sci (releaseSourceValue has no fallible special case) *)
       if m land Cap.mask_fallible <> 0 && false then ();
       if m land Cap.mask_borrow_view <> 0 then unlock_view st r info
       else if m land Cap.mask_immutable <> 0 then
         fail fctx inst Trap.Const_mutation
           (Printf.sprintf "cannot release immutable '%s'" r) ~reg:r ()
       else if
         m land (Cap.mask_locked_read lor Cap.mask_locked_mut) <> 0 &&
         m <> Cap.mask_untracked
       then
         fail fctx inst Trap.Borrow_conflict
           (Printf.sprintf "cannot release '%s' while it is borrowed" r) ~reg:r
           ~hint:"release the borrow view (!view); the owner is released separately" ()
       else info.mask <- Cap.mask_consumed)

let do_call st fctx inst ~dst ~func ~args =
  let callee = find_sig fctx.module_ func in
  let callee =
    match callee with
    | Some s -> s
    | None when Util.starts_with func "sys_" ->
        (* compiler intrinsics (@sys_print/@sys_exit/@sys_argc/...)
           need no declaration in sci; synthesize a permissive
           signature from the call-site prefixes *)
        { fid = -1; fname = func; fkind = External;
          params =
            List.map
              (fun a ->
                 { pname = "arg"; pty = I64; pcap = a.acap; pnominal = None })
              args;
          return_cap = None; return_ty = I64; return_nominal = None;
          return_fallible = false; entry = 0; is_variadic = false;
          ignored = false; should_panic = false }
    | None ->
        fail fctx inst Trap.Capability_mismatch
          (Printf.sprintf "call to unknown function '@%s'" func)
          ~hint:"declare it with @extern, define it, or import its .sai" ()
  in
  let params = callee.params in
  if (not callee.is_variadic) && List.length args <> List.length params then
    fail fctx inst Trap.Capability_mismatch
      (Printf.sprintf "call to '@%s' has %d arguments, signature declares %d"
         func (List.length args) (List.length params)) ();
  List.iteri
    (fun idx arg ->
       if idx >= List.length params then
         (* variadic tail: plain read check *)
         check_value_read st fctx inst arg.aval
       else begin
         let p = List.nth params idx in
         let const_arg_ok =
           (match arg.aval with
            | Const_ref _ ->
                (arg.acap = Borrow || arg.acap = By_value) &&
                (p.pcap = Borrow || p.pcap = By_value) &&
                p.pty = Ptr
            | _ ->
                (* &reg passed to a by-value ptr parameter supplies
                   the pointer value (out-param convention) *)
                arg.acap = Borrow && p.pcap = By_value && p.pty = Ptr)
         in
         if arg.acap <> p.pcap && not const_arg_ok then
           fail fctx inst Trap.Capability_mismatch
             (Printf.sprintf "argument %d of '@%s': prefix '%s' does not match parameter '%s' (%s)"
                (idx + 1) func (cap_text arg.acap) p.pname
                (cap_text p.pcap))
             ~reg:p.pname
             ~hint:"call-site prefixes must match the signature exactly: & borrow, ^ move, * raw" ();
         if arg.acap <> Borrow && (is_extern callee || is_ffi_wrapper callee) then
           (match arg.aval with
            | Reg r ->
                let borrow_derived =
                  let rec walk cur depth =
                    if depth > 32 then false
                    else
                      (match info_of st cur with
                       | None -> false
                       | Some ci ->
                           if ci.mask land Cap.mask_borrow_view <> 0 then true
                           else
                             (match ci.origin with
                              | Some o when Util.starts_with o "@param:" -> true
                              | _ ->
                                  (match ci.interior_parent with
                                   | Some parent -> walk parent (depth + 1)
                                   | None -> false)))
                  in
                  (match info_of st r with
                   | Some info -> walk r 0 && info.mask land Cap.mask_interior_ptr <> 0
                   | None -> false)
                in
                if borrow_derived then
                  fail fctx inst Trap.Interior_ptr_escape
                    (Printf.sprintf "interior pointer '%s' cannot cross the %s boundary"
                       r (if is_extern callee then "extern" else "ffi_wrapper"))
                    ~reg:r ()
            | _ -> ());
         (match (arg.acap, arg.aval) with
          | Borrow, Reg r ->
              let info = read_check st fctx inst r in
              if info.mask land Cap.mask_locked_mut <> 0 &&
                 info.mask land Cap.mask_borrow_view = 0
              then
                fail fctx inst Trap.Borrow_conflict
                  (Printf.sprintf "cannot borrow '%s' for call while mutably borrowed" r)
                  ~reg:r ()
          | Borrow, Const_ref _ -> ()
          | Borrow, _ ->
              fail fctx inst Trap.Capability_mismatch
                (Printf.sprintf "borrow argument %d of '@%s' must be a register or @const" (idx + 1) func) ();
          | Move, Reg r -> ignore (move_check st fctx inst r ~escape_stack:true)
          | Move, Const_ref c ->
              fail fctx inst Trap.Const_mutation
                (Printf.sprintf "cannot move @const '%s'" c) ~reg:c ();
          | Move, _ ->
              fail fctx inst Trap.Capability_mismatch
                (Printf.sprintf "move argument %d of '@%s' must be a register" (idx + 1) func) ();
          | Raw, Reg r ->
              (* raw call arguments are governed by the callee's
                 parameter capability (prefix equality above); the
                 airlock restriction applies to */assume_* inside
                 function bodies, not to call sites *)
              ignore (read_check st fctx inst r)
          | Raw, Const_ref _ -> ()
          | Raw, _ -> ()
          | By_value, v ->
              check_value_read st fctx inst v;
              (* a plain-owned pointer passed by value may have its
                 ownership taken by the callee (stored into a
                 container); treat it as settled/untracked after
                 the call, approximating sci's evidence system *)
              (match v with
               | Reg r ->
                   (match info_of st r with
                    | Some info
                      when info.mask land Cap.mask_active <> 0 &&
                           info.mask land Cap.mask_borrow_view = 0 ->
                        info.mask <- Cap.mask_untracked
                    | _ -> ())
               | _ -> ()))
       end)
    args;
  (match dst with
   | Some d ->
       if callee.return_ty = Void && callee.return_cap = None then
         fail fctx inst Trap.Capability_mismatch
           (Printf.sprintf "'@%s' returns void but a destination register was given" func) ();
       let mask =
         if is_extern callee then begin
           (* foreign returns are not owned heap roots unless the
              signature says ^ (move) / & (borrow) *)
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
           (* defined functions returning a plain ptr hand back an
              alias into their own storage, not an owned root *)
           (Cap.mask_active lor Cap.mask_interior_ptr) lor
           (if callee.return_fallible then Cap.mask_fallible else 0)
         else
           Cap.mask_active lor (if callee.return_fallible then Cap.mask_fallible else 0)
       in
       let stack = false in
       ignore
         (bind st fctx inst d mask ~stack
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

let ordering_strength = function
  | Relaxed -> 0 | Acquire -> 1 | Release -> 2 | Acq_rel -> 3 | Seq_cst -> 4

let process_inst st fctx idx =
  let inst = fctx.module_.insts.(idx) in
  match inst.body with
  | Alloc { dst; stack; _ } ->
      ignore (bind st fctx inst dst Cap.mask_active ~stack ~alloc_root:(not stack) ())
  | Load { dst; base; ty; is_take; _ } ->
      if is_take && find_const fctx.module_ base <> None &&
         (match info_of st base with None -> true | Some _ -> false)
      then
        fail fctx inst Trap.Const_mutation
          (Printf.sprintf "cannot take from @const '%s'" base) ~reg:base ();
      let binfo = read_check st fctx inst base in
      if is_take && binfo.mask land Cap.mask_interior_ptr <> 0 then
        fail fctx inst Trap.Interior_ptr_escape
          (Printf.sprintf "take from interior pointer '%s'" base) ~reg:base ();
      let interior = ty = Ptr in
      let parent =
        (* interior children are owned by the borrow VIEW they were
           derived from: releasing the view consumes them.  Children
           of owned roots stay independent (alloc-root rule), but
           remember the root chain so a returned root settles them. *)
        if binfo.mask land Cap.mask_borrow_view <> 0 then Some base
        else
          (match binfo.interior_parent with
           | Some p -> Some p
           | None -> Some base)
      in
      let mask =
        if interior then Cap.mask_active lor Cap.mask_interior_ptr
        else Cap.mask_active
      in
      ignore
        (bind st fctx inst dst
           (if ty = Ptr && binfo.mask = Cap.mask_untracked then Cap.mask_untracked else mask)
           ?interior_parent:(if interior then parent else None)
           ~ephemeral:((is_scalar ty && not interior) || (interior && binfo.ephemeral) || ty = Ptr) ())
  | Store { base; value; _ } ->
      if find_const fctx.module_ base <> None &&
         (match info_of st base with None -> true | Some _ -> false)
      then
        fail fctx inst Trap.Const_mutation
          (Printf.sprintf "cannot store into @const '%s'" base) ~reg:base
          ~hint:"@const values are read-only" ();
      let binfo = write_check st fctx inst base in
      if binfo.mask land Cap.mask_borrow_view <> 0 &&
         not (is_const_origin binfo.origin)
      then upgrade_view_to_mut st fctx inst binfo base;
      check_value_read st fctx inst value;
      (match value with
       | Reg r ->
           (match info_of st r with
            | Some info
              when info.mask land Cap.mask_active <> 0 &&
                   (info.mask land Cap.mask_borrow_view = 0 ||
                    info.origin = None) ->
                (* storing a value transfers its ownership into the
                   container (also for handle-as-i32 slots and
                   parentless extern borrow results) *)
                info.mask <- Cap.mask_untracked
            | _ -> ())
       | _ -> ())
  | Atomic_load { dst; base; ty; _ } ->
      ignore (read_check st fctx inst base);
      ignore (bind st fctx inst dst Cap.mask_active ~ephemeral:(is_scalar ty) ())
  | Atomic_store { base; value; _ } ->
      ignore (write_check st fctx inst base);
      check_value_read st fctx inst value
  | Cmpxchg { dst; ok; base; expected; new_value; succ_ordering; fail_ordering; _ } ->
      ignore (succ_ordering, fail_ordering);
      ignore (write_check st fctx inst base);
      check_value_read st fctx inst expected;
      check_value_read st fctx inst new_value;
      ignore (bind st fctx inst dst Cap.mask_active ~ephemeral:true ());
      (match ok with Some o -> ignore (bind st fctx inst o Cap.mask_active ~ephemeral:true ()) | None -> ())
  | Atomic_rmw { dst; base; offset; value; rmw_op = _; ordering; ty = _ } ->
      ignore (write_check st fctx inst base);
      check_value_read st fctx inst value;
      let key = (base, offset) in
      (match Hashtbl.find_opt st.atomics key with
       | Some prev
         when prev <> ordering && prev <> Seq_cst && ordering <> Seq_cst ->
           fail fctx inst Trap.Atomic_ordering_mismatch
             (Printf.sprintf "conflicting atomic orderings on the same address (%s vs %s)"
                (ordering_name prev) (ordering_name ordering))
             ~reg:base ()
       | _ -> Hashtbl.replace st.atomics key ordering);
      ignore (bind st fctx inst dst Cap.mask_active ~ephemeral:true ())
  | Fence _ -> ()
  | Borrow { dst; src; mut; _ } -> do_borrow st fctx inst dst src mut
  | Move_inst r -> ignore (move_check st fctx inst r ~escape_stack:true)
  | Release r -> do_release st fctx inst r
  | Assign { dst; src; _ } ->
      (match src with
       | Reg r ->
           unknown_or_moved st fctx inst r;
           let pre = Hashtbl.find st.regs r in
           let saved =
             { mask = pre.mask; origin = pre.origin; is_stack = pre.is_stack;
               view_mut = pre.view_mut; interior_parent = pre.interior_parent;
               ephemeral = pre.ephemeral; fallible_ty = pre.fallible_ty;
               alloc_root = pre.alloc_root }
           in
           ignore (move_check st fctx inst r ~escape_stack:false);
           (* destination inherits the source's pre-move state *)
           let dmask =
             if saved.mask = Cap.mask_untracked then Cap.mask_untracked
             else if saved.mask land Cap.mask_locked_mut <> 0 then Cap.mask_locked_mut
             else if saved.mask land Cap.mask_locked_read <> 0 then Cap.mask_locked_read
             else Cap.mask_active lor (saved.mask land Cap.mask_interior_ptr) lor
                  (saved.mask land Cap.mask_immutable)
           in
           ignore
             (bind st fctx inst dst dmask ?origin:saved.origin ~stack:saved.is_stack
                ~mut:saved.view_mut ?interior_parent:saved.interior_parent
                ~ephemeral:saved.ephemeral ?fallible_ty:saved.fallible_ty
                ~alloc_root:saved.alloc_root ())
       | Const_ref _ ->
           ignore
             (bind st fctx inst dst (Cap.mask_active lor Cap.mask_immutable) ())
       | v -> check_value_read st fctx inst v; ignore (bind st fctx inst dst Cap.mask_active ~ephemeral:true ()))
  | Op { dst; a; b; c; _ } ->
      check_value_read st fctx inst a;
      Option.iter (check_value_read st fctx inst) b;
      Option.iter (check_value_read st fctx inst) c;
      ignore (bind st fctx inst dst Cap.mask_active ~ephemeral:true ())
  | Ptr_add { dst; base; off; _ } ->
      let binfo = read_check st fctx inst base in
      check_value_read st fctx inst off;
      let parent =
        if binfo.mask land Cap.mask_borrow_view <> 0 then Some base
        else binfo.interior_parent
      in
      ignore
        (bind st fctx inst dst
           (if binfo.mask = Cap.mask_untracked then Cap.mask_untracked
            else Cap.mask_active lor Cap.mask_interior_ptr)
           ?interior_parent:parent ~stack:binfo.is_stack
           ~ephemeral:binfo.ephemeral ())
  | Jmp _ | Br _ | Br_null _ | Label _ -> ()
  | Call { dst; func; args; _ } -> do_call st fctx inst ~dst ~func ~args
  | Call_indirect { dst; fn; args; _ } ->
      check_value_read st fctx inst fn;
      List.iter
        (fun arg ->
           (match (arg.acap, arg.aval) with
            | Borrow, Reg r -> ignore (read_check st fctx inst r)
            | Borrow, _ -> ()
            | Move, Reg r -> ignore (move_check st fctx inst r ~escape_stack:true)
            | Move, _ -> ()
            | Raw, Reg r ->
                if not (is_ffi_wrapper fctx.sig_) then
                  fail fctx inst Trap.Illegal_unsafe_context
                    (Printf.sprintf "raw argument '%s' outside @ffi_wrapper" r) ~reg:r ();
                ignore (read_check st fctx inst r)
            | Raw, _ -> ()
            | By_value, v ->
              check_value_read st fctx inst v;
              (match v with
               | Reg r ->
                   (match info_of st r with
                    | Some info
                      when info.mask land Cap.mask_active <> 0 &&
                           info.mask land Cap.mask_borrow_view = 0 ->
                        info.mask <- Cap.mask_untracked
                    | _ -> ())
               | _ -> ())))
        args;
      (match dst with
       | Some d -> ignore (bind st fctx inst d Cap.mask_active ())
       | None -> ())
  | Try_bare src ->
      let src_info = info_of st src in
      let m = mask_of st src in
      if m land Cap.mask_fallible = 0 then
        fail fctx inst Trap.Fallible_contract_mismatch
          (Printf.sprintf "'?' applied to non-fallible register '%s'" src) ~reg:src
          ~expected:Cap.mask_fallible ~actual:m ();
      if fctx.sig_.return_fallible && fctx.sig_.fkind <> Test_func then begin
        let roots = ref [] in
        Hashtbl.iter
          (fun name info ->
             if name <> src && info.alloc_root && is_live_mask info.mask &&
                not (is_consumed_mask info.mask) &&
                not (Hashtbl.mem fctx.released_anywhere name)
             then roots := name :: !roots)
          st.regs;
        (match !roots with
         | [] -> ()
         | names ->
             fail fctx inst Trap.Early_return_leak
               (Printf.sprintf "heap register(s) would leak on the '?' early-return path: %s"
                  (String.concat ", " (List.rev names)))
               ~reg:(List.hd names) ())
      end;
      (match src_info with
       | Some i ->
           i.mask <- i.mask land lnot Cap.mask_fallible;
           i.ephemeral <- false
       | None -> ())
  | Try_op { dst; src; _ } ->
      let src_info = info_of st src in
      let payload_ty =
        match src_info with Some i -> i.fallible_ty | None -> None
      in
      let m = mask_of st src in
      if m land Cap.mask_fallible = 0 then
        fail fctx inst Trap.Fallible_contract_mismatch
          (Printf.sprintf "'?' applied to non-fallible register '%s'" src) ~reg:src
          ~expected:Cap.mask_fallible ~actual:m
          ~hint:"? is only for results of fallible (T!) functions" ();
      (* EarlyReturnLeak (sci): only heap-owned roots abandoned by a
         fallible function's early return count; borrow views,
         interior pointers and non-fallible frames are exempt *)
      if fctx.sig_.return_fallible && fctx.sig_.fkind <> Test_func then begin
        let roots = ref [] in
        Hashtbl.iter
          (fun name info ->
             if name <> src && info.alloc_root && is_live_mask info.mask &&
                not (is_consumed_mask info.mask) &&
                not (Hashtbl.mem fctx.released_anywhere name)
             then roots := name :: !roots)
          st.regs;
        (match !roots with
         | [] -> ()
         | names ->
             fail fctx inst Trap.Early_return_leak
               (Printf.sprintf "heap register(s) would leak on the '?' early-return path: %s"
                  (String.concat ", " (List.rev names)))
               ~reg:(List.hd names)
               ~hint:"release heap allocations before using ?, or handle the error manually" ())
      end;
      (match src_info with
       | Some i ->
           (* unpack: drop only the Fallible bit; ownership class
              (owned Active vs foreign Untracked) is preserved, and
              the holder still expects an explicit ! (demo 366) *)
           i.mask <- i.mask land lnot Cap.mask_fallible;
           i.ephemeral <-
             (match payload_ty with Some t -> is_scalar t | None -> false)
       | None -> ());
      ignore
        (bind st fctx inst dst Cap.mask_active
           ~ephemeral:(match payload_ty with Some t -> is_scalar t | None -> false) ())
  | Early_return ->
      leak_check st fctx inst ~trap:Trap.Early_return_leak ~returned_reg:None
  | Panic _ -> ()
  | Panic_msg _ -> ()
  | Return v ->
      (match v with
       | Some (Reg r) ->
           (match info_of st r with
            | Some info when info.is_stack ->
                fail fctx inst Trap.Stack_escape
                  (Printf.sprintf "stack allocation '%s' cannot be returned" r)
                  ~reg:r
                  ~hint:"copy the value out or heap-allocate (alloc ^ptr)" ()
            | _ -> ())
       | _ -> ());
      let returned_reg =
        match v with
        | Some (Reg r) -> Some r
        | _ -> None
      in
      (match v with
       | None -> ()
       | Some (Reg r) ->
           if fctx.sig_.return_cap = Some Move then
             ignore (move_check st fctx inst r ~escape_stack:true)
           else ignore (read_check st fctx inst r)
       | Some (Const_ref _) -> ()
       | Some _ -> ());
      (* sci's verifier does not trap [return v] in void functions
         (test bodies return status values through ASSERT macros);
         the value is simply consumed/discarded downstream *)
      ignore v;
      leak_check st fctx inst ~trap:Trap.Memory_leak ~returned_reg
  | Raw_cast { dst; src; _ } ->
      if not (is_ffi_wrapper fctx.sig_) then
        fail fctx inst Trap.Illegal_unsafe_context
          (Printf.sprintf "raw cast '*%s' outside @ffi_wrapper" src) ~reg:src
          ~hint:"move unsafe pointer work into an @ffi_wrapper (airlock) function" ();
      let m = mask_of st src in
      if m = 0 then
        fail fctx inst Trap.Unknown_register
          (Printf.sprintf "unknown register '%s'" src) ~reg:src ();
      ignore (bind st fctx inst dst Cap.mask_untracked ())
  | Assume_safe { dst; src; _ } ->
      if not (is_ffi_wrapper fctx.sig_) then
        fail fctx inst Trap.Illegal_unsafe_context
          "assume_safe outside @ffi_wrapper" ~reg:src
          ~hint:"assume_* is airlock-only" ();
      let m = mask_of st src in
      if m = 0 then
        fail fctx inst Trap.Unknown_register
          (Printf.sprintf "unknown register '%s'" src) ~reg:src ();
      let src_eph =
        match info_of st src with Some i -> i.ephemeral | None -> false
      in
      ignore (bind st fctx inst dst Cap.mask_active ~ephemeral:src_eph ())
  | Assume_borrow { dst; src; mut; _ } ->
      if not (is_ffi_wrapper fctx.sig_) then
        fail fctx inst Trap.Illegal_unsafe_context
          "assume_borrow outside @ffi_wrapper" ~reg:src
          ~hint:"assume_* is airlock-only" ();
      let m = mask_of st src in
      if m = 0 then
        fail fctx inst Trap.Unknown_register
          (Printf.sprintf "unknown register '%s'" src) ~reg:src ();
      let mask =
        Cap.mask_active lor Cap.mask_borrow_view lor Cap.mask_ffi_borrow lor
        (if mut then Cap.mask_locked_mut else Cap.mask_locked_read)
      in
      ignore (bind st fctx inst dst mask ?origin:(Some src) ~mut ());
      Hashtbl.replace st.locks src
        ((match Hashtbl.find_opt st.locks src with Some n -> n | None -> 0) + 1)
  | Transfer { container; value_reg; _ } ->
      let cm = mask_of st container in
      if cm = 0 then
        fail fctx inst Trap.Unknown_register
          (Printf.sprintf "unknown register '%s'" container) ~reg:container ();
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
      ignore (move_check st fctx inst value_reg ~escape_stack:true);
      (match info_of st container with
       | Some i -> i.mask <- i.mask lor Cap.mask_owns_children
       | None -> ())
  | Memcpy { dst; src; n; _ } | Memmove { dst; src; n; _ } ->
      check_value_read st fctx inst dst;
      check_value_read st fctx inst src;
      check_value_read st fctx inst n;
      (match dst with
       | Reg r ->
           let info = Hashtbl.find st.regs r in
           if is_const_origin info.origin then
             fail fctx inst Trap.Const_mutation
               (Printf.sprintf "memcpy into @const borrow '%s'" r) ~reg:r ();
       | _ -> ())
  | Memset { dst; val_byte; n; _ } ->
      check_value_read st fctx inst dst;
      check_value_read st fctx inst val_byte;
      check_value_read st fctx inst n
  | Va_op _ -> ()
  | Native _ -> ()

let successors fctx idx =
  match fctx.module_.insts.(idx).body with
  | Jmp l -> [ l ]
  | Br { then_label; else_label; _ } -> [ then_label; else_label ]
  | Br_null { null_label; notnull_label; _ } -> [ null_label; notnull_label ]
  | _ -> []

let rec verify_func module_ fsig =
  let (lo, hi) = func_range module_ fsig in
  let released_anywhere : (string, bool) Hashtbl.t = Hashtbl.create 16 in
  for i = lo to hi - 1 do
    let mark r = Hashtbl.replace released_anywhere r true in
    match module_.insts.(i).body with
    | Release r -> mark r
    | Move_inst r -> mark r
    | Return (Some (Reg r)) -> mark r
    | Assign { src = Reg r; dst = _ } -> mark r
    | Transfer { value_reg; _ } -> mark value_reg
    | Call { args; dst = _; func = _ } | Call_indirect { args; _ } ->
        List.iter
          (fun a ->
             if a.acap = Move then
               (match a.aval with Reg r -> mark r | _ -> ()))
          args
    | _ -> ()
  done;
  let loop_locals : (string, bool) Hashtbl.t = Hashtbl.create 16 in
  let fctx = { module_; sig_ = fsig; lo; hi; released_anywhere; loop_locals } in
  (* label table + duplicate check *)
  let labels = Hashtbl.create 16 in
  for i = lo to hi - 1 do
    match module_.insts.(i).body with
    | Label name ->
        if Hashtbl.mem labels name then
          fail_at_label module_ fsig i Trap.Duplicate_label
            (Printf.sprintf "duplicate label '%s'" name) name ();
        Hashtbl.replace labels name i
    | _ -> ()
  done;
  (* registers allocated inside a loop body: sci's ownership
     ledger projects them across the backedge; we exempt them from
     the exit leak check (loop-carried shells) *)
  (let regions = ref [] in
   Hashtbl.iter
     (fun name head_idx ->
        let max_back = ref None in
        for i = lo to hi - 1 do
          let targets =
            match module_.insts.(i).body with
            | Jmp l -> [ l ]
            | Br { then_label; else_label; _ } -> [ then_label; else_label ]
            | Br_null { null_label; notnull_label; _ } -> [ null_label; notnull_label ]
            | _ -> []
          in
          if List.mem name targets && i > head_idx then
            max_back := Some (match !max_back with Some m -> max m i | None -> i)
        done;
        (match !max_back with
         | Some b -> regions := (head_idx, b) :: !regions
         | None -> ()))
     labels;
   for i = lo to hi - 1 do
     match module_.insts.(i).body with
     | Alloc { dst; _ } ->
         if List.exists (fun (a, b) -> i >= a && i <= b) !regions then
           Hashtbl.replace loop_locals dst true
     | _ -> ()
   done);
  (* fallthrough (sci verify_body semantics): falling through INTO a
     label is legal; what traps is a non-label instruction directly
     after a terminator, and a body that ends without a terminator *)
  for i = lo to hi - 1 do
    (match module_.insts.(i).body with
     | Label _ -> ()
     | _ ->
         if i > lo && is_terminator module_.insts.(i - 1).body &&
            (match module_.insts.(i - 1).body with Panic _ | Panic_msg _ -> false | _ -> true)
         then
           fail_at_label module_ fsig i Trap.Fallthrough_forbidden
             "instruction after terminator without an intervening label" "" ());
    (match module_.insts.(i).body with
     | Jmp l ->
         if not (Hashtbl.mem labels l) then
           fail_at_label module_ fsig i Trap.Forbidden_syntax
             (Printf.sprintf "unknown label '%s'" l) l ()
     | Br { then_label = a; else_label = b; cond = _ } ->
         List.iter
           (fun l ->
              if not (Hashtbl.mem labels l) then
                fail_at_label module_ fsig i Trap.Forbidden_syntax
                  (Printf.sprintf "unknown label '%s'" l) l ())
           [ a; b ]
     | Br_null { null_label = a; notnull_label = b; reg = _ } ->
         List.iter
           (fun l ->
              if not (Hashtbl.mem labels l) then
                fail_at_label module_ fsig i Trap.Forbidden_syntax
                  (Printf.sprintf "unknown label '%s'" l) l ())
           [ a; b ]
     | _ -> ())
  done;
  if hi > lo && not (is_terminator module_.insts.(hi - 1).body) then
    fail_at_label module_ fsig (hi - 1) Trap.Fallthrough_forbidden
      "function body ends without a terminator (jmp/br/return/panic)" "" ();
  (* basic blocks *)
  let leaders = Hashtbl.create 16 in
  Hashtbl.replace leaders lo ();
  for i = lo to hi - 1 do
    (match module_.insts.(i).body with
     | Label _ -> Hashtbl.replace leaders i ()
     | _ -> ());
    if is_terminator module_.insts.(i).body && i + 1 < hi then
      Hashtbl.replace leaders (i + 1) ()
  done;
  let block_starts =
    let acc = ref [] in
    Hashtbl.iter (fun i () -> acc := i :: !acc) leaders;
    Array.of_list (List.sort compare !acc)
  in
  let nblocks = Array.length block_starts in
  let block_end b =
    if b + 1 < nblocks then block_starts.(b + 1) else hi
  in
  let block_of_idx idx =
    let rec go b =
      if block_starts.(b) <= idx && idx < block_end b then b
      else go (b + 1)
    in
    go 0
  in
  (* entry state from params *)
  let entry_state = new_state () in
  List.iter
    (fun p ->
       let (mask, origin) =
         match p.pcap with
         | By_value ->
             (* plain ptr params are caller-owned views in practice:
                callee neither frees nor must release them *)
             if p.pty = Ptr then (Cap.mask_untracked, None)
             else (Cap.mask_active, None)
         | Move -> (Cap.mask_active, None)
         | Borrow ->
             (Cap.mask_active lor Cap.mask_borrow_view lor Cap.mask_locked_read,
              Some ("@param:" ^ p.pname))
         | Raw -> (Cap.mask_untracked, None)
       in
       Hashtbl.replace entry_state.regs p.pname
         { mask; origin; is_stack = false; view_mut = false;
           interior_parent = None;
           (* borrow parameters are caller-owned views: releasing
              them is allowed but not required at exit (demos
              46/177 rely on this) *)
           ephemeral = (is_scalar p.pty || p.pcap = Borrow);
           fallible_ty = None; alloc_root = false })
    fsig.params;
  let in_states : state option array = Array.make nblocks None in
  if nblocks > 0 then in_states.(0) <- Some entry_state;
  let queue = Queue.create () in
  if nblocks > 0 then Queue.add 0 queue;
  while not (Queue.is_empty queue) do
    let b = Queue.pop queue in
    (match in_states.(b) with
     | None -> ()
     | Some in_st ->
         let st = clone_state in_st in
         let start = block_starts.(b) and stop = block_end b in
         let bi = ref start in
         let stop_processing = ref false in
         while !bi < stop && not !stop_processing do
           process_inst st fctx !bi;
           (match module_.insts.(!bi).body with
            | Panic _ | Panic_msg _ -> stop_processing := true
            | _ -> ());
           incr bi
         done;
         let propagate sb target_idx lname =
           match in_states.(sb) with
           | None ->
               in_states.(sb) <- Some (clone_state st);
               Queue.add sb queue
           | Some existing ->
               (match join_states existing st with
                | Join_conflict (reg, exp_mask, act_mask) ->
                    fail_at_label module_ fsig target_idx
                      Trap.Phi_state_conflict
                      (Printf.sprintf "phi state conflict for '%s' at label '%s'" reg lname)
                      reg
                      ~expected:exp_mask ~actual:act_mask ~func_name:fsig.fname ~is_ffi:(is_ffi_wrapper fsig) ();
                | Join_ok merged ->
                    if not (state_masks_equal existing merged) then begin
                      in_states.(sb) <- Some merged;
                      Queue.add sb queue
                    end)
         in
         let succ_labels =
           if stop > start then successors fctx (stop - 1) else []
         in
         List.iter
           (fun lname ->
              let target_idx = Hashtbl.find labels lname in
              propagate (block_of_idx target_idx) target_idx lname)
           succ_labels;
         (* legal fallthrough into the next block (sci semantics) *)
         if stop > start && stop < hi &&
            not (is_terminator module_.insts.(stop - 1).body)
         then begin
           let lname =
             match module_.insts.(stop).body with Label n -> n | _ -> ""
           in
           propagate (block_of_idx stop) stop lname
         end)
  done;
  hi - lo

and fail_at_label module_ fsig idx t msg reg ?expected ?actual ?func_name ?is_ffi () =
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

let fn_size_limit = 10000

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
  Array.iter
    (fun inst ->
       match inst.body with
       | Call { func; args; _ } ->
           (if Util.starts_with func "sys_" then ()
            else
              (match find_sig module_ func with
               | None ->
                   fail_at inst
                     (Printf.sprintf "call to unknown function '@%s'" func)
               | Some callee ->
                   if (not callee.is_variadic) &&
                      List.length args <> List.length callee.params
                   then
                     fail_at inst
                       (Printf.sprintf
                          "call to '@%s' has %d arguments, signature declares %d"
                          func (List.length args) (List.length callee.params));
                   List.iteri
                     (fun idx arg ->
                        if idx < List.length callee.params then begin
                          let prm = List.nth callee.params idx in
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
                                 (cap_text prm.pcap))
                        end)
                     args))
       | _ -> ())
    module_.insts

let verify module_ =
  precheck_calls module_;
  let total = ref 0 in
  List.iter
    (fun fsig ->
       if has_body fsig then begin
         let (lo, hi) = func_range module_ fsig in
         (match hi - lo > fn_size_limit with
          | true ->
              let inst = module_.insts.(lo) in
              Trap.raise_report
                (Trap.make Trap.Fn_size_limit_exceeded
                   ~message:
                     (Printf.sprintf "function '%s' has %d instructions (limit %d)"
                        fsig.fname (hi - lo) fn_size_limit)
                   ~file:inst.origin_file ~line:inst.expanded_line
                   ~source_line:inst.source_line
                   ?func:(Some (write_header fsig))
                   ~hint:"split the function or raise --fn-size-error" ())
          | false -> ());
         total := !total + verify_func module_ fsig
       end)
    module_.sigs;
  !total
