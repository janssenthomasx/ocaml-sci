(* Leaf small-function inlining for the ASM backend (komodo perf
   list: small functions not inlined).  Expansion happens per caller
   inside emit_function: the caller body array is rewritten with
   callee bodies spliced in, registers/labels renamed per site, so
   every emit_function pre-scan (slots, reg_ty, alloc roots,
   cmp+br fusion) sees the expanded code.  The callee definition is
   still emitted normally; interp/referee are untouched.
   SA_NO_INLINE=1 disables (byte-identical output). *)

open Syntax
open Sa_types

type plan = {
  m : module_;
  (* callee sig plus inner direct-call target when the body holds
     exactly one Call (single-call layer); None inner = leaf *)
  verdict : (string, (func_sig * string option) option) Hashtbl.t;
}

type stats = { sites : int; expanded_insts : int }

let max_body_insts = 64
let max_sites_per_caller = 64
let max_added_per_caller = 1024

let prepare m = { m; verdict = Hashtbl.create 64 }

let body_allowed = function
  | Op _ | Assign _ | Load _ | Store _ | Ptr_add _ | Borrow _
  | Move_inst _ | Release _ | Jmp _ | Br _ | Br_null _ | Label _
  | Return _ | Raw_cast _ | Assume_safe _ | Assume_borrow _
  | Transfer _ -> true
  (* heap/arena alloc only: stack_alloc sub rsp is reclaimed at
     the callee epilogue, inlining it into a caller loop would
     drift rsp monotonically *)
  | Alloc { stack = false; _ } -> true
  | _ -> false

let single_call_enabled () =
  match Sys.getenv_opt "SA_INLINE_SINGLE_CALL" with
  | Some "0" -> false
  | _ -> true

(* v1 single-direct-Call layer: F may hold exactly one Call to G,
   expanded into the caller with the inner Call preserved verbatim
   (no transitive expansion).  G must have a known signature, be
   non-fallible / non-variadic / non-V128, take <=6 args (register
   passing only), and not be F itself.  A Return that directly
   returns the inner dst (or a one-step Assign copy of it) requires
   G.return_ty = F.return_ty, because the caller dst type would
   otherwise be inferred from G instead of F (alias-op signedness). *)
let check_inlineable plan (s : func_sig) =
  if s.fkind <> Normal || s.is_variadic || s.ignored || s.should_panic
     || s.return_fallible || s.return_ty = V128
     || List.length s.params > 12
  then None
  else begin
    let (lo, hi) = func_range plan.m s in
    let count = ref 0 and ok = ref (hi > lo) in
    let calls = ref [] in
    let returns = ref [] in
    let copies = ref [] in
    for i = lo to hi - 1 do
      let b = plan.m.insts.(i).body in
      (match b with Label _ -> () | _ -> incr count);
      (match b with
       | Call { dst; func; args } -> calls := (dst, func, args) :: !calls
       | Return (Some (Reg r)) -> returns := r :: !returns
       | Assign { dst; src = Reg r } -> copies := (dst, r) :: !copies
       | _ -> ());
      if not (body_allowed b) then
        (match b with Call _ -> () | _ -> ok := false);
      (match b with
       | Return (Some _) when s.return_ty = Void -> ok := false
       | Return None when s.return_ty <> Void -> ok := false
       | _ -> ())
    done;
    if not !ok || !count > max_body_insts then None
    else
      match !calls with
      | [] -> Some (s, None)
      | [ (dst, gname, args) ] when single_call_enabled () ->
          (match find_sig plan.m gname with
           | Some g
             when gname <> s.fname
                  && not g.return_fallible && not g.is_variadic
                  && g.return_ty <> V128
                  && (match g.fkind with
                      | Normal | External | Exported -> true
                      | Ffi_wrapper | Test_func | Gpu -> false)
                  && List.length args <= 6
                  && List.length args = List.length g.params
                  && (g.return_ty <> Void || dst = None) ->
               let passthrough =
                 match dst with
                 | None -> false
                 | Some d ->
                     List.mem d !returns
                     || List.exists
                          (fun (cd, cr) -> cr = d && List.mem cd !returns)
                          !copies
               in
               if passthrough && g.return_ty <> s.return_ty then None
               else Some (s, Some gname)
           | _ -> None)
      | _ -> None
  end

let inlineable plan name =
  match Hashtbl.find_opt plan.verdict name with
  | Some v -> v
  | None ->
      let v =
        match find_sig plan.m name with
        | Some s -> check_inlineable plan s
        | None -> None
      in
      Hashtbl.replace plan.verdict name v;
      v

let is_inlineable plan name = inlineable plan name <> None

let expand_function plan (caller : func_sig) =
  let m = plan.m in
  let (lo, hi) = func_range m caller in
  let orig = Array.sub m.insts lo (hi - lo) in
  (* caller labels, to keep renamed labels collision-free *)
  let caller_labels = Hashtbl.create 32 in
  Array.iter
    (fun inst ->
       match inst.body with
       | Label l -> Hashtbl.replace caller_labels l ()
       | _ -> ())
    orig;
  let out = ref [] in
  let hints = ref [] in
  let sites = ref 0 and added = ref 0 in
  let site_id = ref 0 in
  let push inst = out := inst :: !out in
  Array.iter
    (fun inst ->
       let expanded =
         match inst.body with
         | Call { dst; func; args }
           when !sites < max_sites_per_caller
                && !added < max_added_per_caller ->
             (match inlineable plan func with
              | Some (callee, inner)
                when List.length args = List.length callee.params
                     && (callee.return_ty <> Void || dst = None)
                     && func <> caller.fname
                     && inner <> Some caller.fname ->
                  Some (dst, callee, args)
              | _ -> None)
         | _ -> None
       in
       match expanded with
       | None -> push inst
       | Some (dst, callee, args) ->
           incr sites;
           (* unique site id whose label prefix cannot collide *)
           let rec fresh_id () =
             incr site_id;
             let pfx = Printf.sprintf "inl%d_" !site_id in
             let clash = ref false in
             Hashtbl.iter
               (fun l () ->
                  if String.length l >= String.length pfx
                     && String.sub l 0 (String.length pfx) = pfx
                  then clash := true)
               caller_labels;
             if !clash then fresh_id () else !site_id
           in
           let sid = fresh_id () in
           let rn r = Printf.sprintf "inl%d\000%s\000%s" sid callee.fname r in
           let lab l = Printf.sprintf "inl%d_%s" sid l in
           (* end label must not collide with a renamed body label
              (body "end:" would rename to the same name) *)
           let end_lab =
             let (clo0, chi0) = func_range m callee in
             let body_labels = Hashtbl.create 16 in
             for i = clo0 to chi0 - 1 do
               match m.insts.(i).body with
               | Label l -> Hashtbl.replace body_labels l ()
               | _ -> ()
             done;
             let rec pick k =
               let cand = if k = 0 then "end" else "end" ^ string_of_int k in
               if Hashtbl.mem body_labels cand then pick (k + 1) else lab cand
             in
             pick 0
           in
           let rv = function Reg r -> Reg (rn r) | v -> v in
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
               | Store { base; offset; value; ty } ->
                   Some (Store { base = rn base; offset; value = rv value; ty })
               | Ptr_add { dst; base; off } ->
                   Some (Ptr_add { dst = rn dst; base = rn base; off = rv off })
               | Borrow { dst; src; mut } ->
                   (* src naming a @const is not a register *)
                   let src' =
                     if find_const m src <> None then src else rn src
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
                        push { ci with body = Assign { dst = d; src = rv v } };
                        incr added
                    | None -> ());
                   Some (Jmp end_lab)
               | Return None -> Some (Jmp end_lab)
               | Raw_cast { dst; src } ->
                   Some (Raw_cast { dst = rn dst; src = rn src })
               | Assume_safe { dst; src } ->
                   Some (Assume_safe { dst = rn dst; src = rn src })
               | Assume_borrow { dst; src; mut } ->
                   Some (Assume_borrow { dst = rn dst; src = rn src; mut })
               | Transfer { container; value_reg } ->
                   Some (Transfer { container = rn container;
                                    value_reg = rn value_reg })
               | Alloc { dst; size; stack; arena } ->
                   Some (Alloc { dst = rn dst; size = rv size; stack; arena })
               | Call { dst; func; args } ->
                   Some (Call { dst = Option.map rn dst; func;
                                args = List.map
                                  (fun (a : call_arg) ->
                                     { a with aval = rv a.aval }) args })
               | _ -> None (* unreachable: whitelist checked *)
             in
             match body with
             | Some b -> push { ci with body = b }; incr added
             | None -> ()
           done;
           push { inst with body = Label end_lab };
           incr added)
    orig;
  if !sites = 0 then (orig, [], { sites = 0; expanded_insts = 0 })
  else
    (Array.of_list (List.rev !out), List.rev !hints,
     { sites = !sites; expanded_insts = !added })
