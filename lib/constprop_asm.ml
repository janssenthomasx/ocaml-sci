(* Scalar constant propagation subset for the ASM backend.
   Runs per function after inline expansion, before slot/alloc-root
   pre-scans.  Hard constraints that keep ownership semantics exact:
   - no instruction is deleted (Op folds to Assign Imm, Br to Jmp),
     so definition counts / alloc_roots / Release pairing are
     unchanged;
   - only registers defined exactly once (params count as a
     definition) are tracked, and only from Assign Imm/Imm_u or a
     fully-constant integer Op;
   - pointer provenance is never tracked (Alloc/Load/Call/Borrow/
     Ptr_add/Raw_cast results are unknown), string operands
     (base/src/reg) are never replaced;
   - entry-segment constants (before the first label) survive all
     labels; other constants are cleared at labels that are jump
     targets (join/loop heads).  Unreferenced labels (inline entry
     labels) do not clear, so constant inline arguments survive.
   SA_NO_CONSTPROP=1 disables (byte-identical output). *)

open Syntax
open Sa_types

type stats = { folded : int; replaced : int; branches : int }

let enabled () =
  match Sys.getenv_opt "SA_NO_CONSTPROP" with
  | Some "1" -> false
  | _ -> true

let mask_of_bits bits =
  if bits >= 64 then -1L
  else Int64.sub (Int64.shift_left 1L bits) 1L

let mask_target target_ty v =
  match target_ty with
  | Some t when prim_type_bits t < 64 ->
      Int64.logand v (mask_of_bits (prim_type_bits t))
  | _ -> v

let sign_extend bits v =
  if bits >= 64 then v
  else
    let s = 64 - bits in
    Int64.shift_right (Int64.shift_left v s) s

let is_unsigned = function U8 | U16 | U32 | U64 -> true | _ -> false

(* Evaluate a fully-constant integer Op exactly as emit_op would
   leave the destination slot.  None = do not fold. *)
let eval_op ~lhs_ty op a b c target_ty =
  let bin f =
    match b with Some y -> Some (mask_target target_ty (f a y)) | None -> None
  in
  match op with
  | Op_add -> bin Int64.add
  | Op_sub -> bin Int64.sub
  | Op_mul -> bin Int64.mul
  | Op_and -> bin Int64.logand
  | Op_or -> bin Int64.logor
  | Op_xor -> bin Int64.logxor
  | Op_neg -> Some (mask_target target_ty (Int64.neg a))
  | Op_not -> Some (mask_target target_ty (Int64.lognot a))
  | Op_shl ->
      bin (fun x y ->
        Int64.shift_left x (Int64.to_int (Int64.logand y 63L)))
  | Op_lshr | Op_ashr | Op_shr ->
      (match b with
       | None -> None
       | Some y ->
           let k = Int64.to_int (Int64.logand y 63L) in
           let logical = op = Op_lshr || (op = Op_shr && is_unsigned lhs_ty) in
           let x =
             if logical && prim_type_bits lhs_ty < 64 then
               Int64.logand a (mask_of_bits (prim_type_bits lhs_ty))
             else a
           in
           let r =
             if logical then Int64.shift_right_logical x k
             else Int64.shift_right x k
           in
           Some (mask_target target_ty r))
  | Op_sdiv | Op_div | Op_udiv | Op_srem | Op_rem | Op_urem ->
      (match b with
       | None -> None
       | Some 0L -> None (* keep the runtime trap *)
       | Some y ->
           let unsigned =
             op = Op_udiv || op = Op_urem
             || ((op = Op_div || op = Op_rem) && is_unsigned lhs_ty)
           in
           let is_rem =
             match op with Op_srem | Op_rem | Op_urem -> true | _ -> false
           in
           (* SA wrap semantics: INT64_MIN / -1 = INT64_MIN,
              INT64_MIN % -1 = 0 (interp/emit_c agree); fold it
              explicitly instead of keeping a runtime idiv trap. *)
           let r =
             if (not unsigned) && a = Int64.min_int && y = -1L then
               if is_rem then 0L else Int64.min_int
             else if unsigned then
               if is_rem then Int64.unsigned_rem a y
               else Int64.unsigned_div a y
             else if is_rem then Int64.rem a y
             else Int64.div a y
           in
           Some (mask_target target_ty r))
  | Op_eq | Op_ne | Op_slt | Op_sle | Op_sgt | Op_sge | Op_ult | Op_ule
  | Op_ugt | Op_uge | Op_gt | Op_lt ->
      (match b with
       | None -> None
       | Some y ->
           let unsigned =
             match op with
             | Op_ult | Op_ule | Op_ugt | Op_uge -> true
             | Op_gt | Op_lt -> is_unsigned lhs_ty
             | _ -> false
           in
           let cmp =
             if unsigned then Int64.unsigned_compare a y
             else Int64.compare a y
           in
           let r =
             match op with
             | Op_eq -> cmp = 0
             | Op_ne -> cmp <> 0
             | Op_slt | Op_ult | Op_lt -> cmp < 0
             | Op_sle | Op_ule -> cmp <= 0
             | Op_sgt | Op_ugt | Op_gt -> cmp > 0
             | _ -> cmp >= 0
           in
           Some (if r then 1L else 0L))
  | Op_trunc ->
      (match target_ty with
       | Some (I1 | I8 | I16 | I32) as t ->
           let bits = prim_type_bits (Option.get t) in
           Some (sign_extend bits (mask_target t a))
       | _ -> Some (mask_target target_ty a))
  | Op_zext ->
      let bits = prim_type_bits lhs_ty in
      Some (if bits < 64 then Int64.logand a (mask_of_bits bits) else a)
  | Op_sext ->
      (match target_ty with
       | Some t when prim_type_bits t < 64 ->
           Some (sign_extend (prim_type_bits t) a)
       | _ -> Some a)
  | Op_bitcast ->
      (* integer-to-integer only; float lhs never reaches here
         because Float_lit is not tracked, but a tracked register
         could carry float bits: require integer lhs and target *)
      (match target_ty with
       | Some t when is_integer lhs_ty && is_integer t ->
           (match t with
            | I1 | I8 | I16 | I32 ->
                Some (sign_extend (prim_type_bits t) (mask_target (Some t) a))
            | _ -> Some (mask_target target_ty a))
       | None when is_integer lhs_ty -> Some a
       | _ -> None)
  | Op_ctsel ->
      (match b, c with
       | Some y, Some z -> Some (if a <> 0L then y else z)
       | _ -> None)
  | _ -> None

let def_of_body = function
  | Alloc { dst; _ } | Load { dst; _ } | Atomic_load { dst; _ }
  | Atomic_rmw { dst; _ } | Borrow { dst; _ } | Assign { dst; _ }
  | Op { dst; _ } | Ptr_add { dst; _ } | Try_op { dst; _ }
  | Raw_cast { dst; _ } | Assume_safe { dst; _ }
  | Assume_borrow { dst; _ } | Rdtsc dst -> [ dst ]
  | Cmpxchg { dst; ok; _ } ->
      dst :: (match ok with Some o -> [ o ] | None -> [])
  | Call { dst = Some d; _ } | Call_indirect { dst = Some d; _ } -> [ d ]
  | _ -> []

(* [single]/[targets] may be supplied by the caller when its own
   prescan already computed them (emit_function fuses the walks);
   they are only read here.  The result also lists value uses and
   Br-cond uses this pass removed (Reg operand replaced by Imm,
   folded Op operands, Br/Br_null folded to Jmp), so a caller
   that counted uses on the pre-transform body can decrement
   instead of rescanning the transformed body. *)
(* [insts] is a range view [lo, hi): unchanged returns the view
   as-is; first changed body materialises Array.sub of the range
   (never writes the shared module array) and returns it 0-based. *)
let transform ~params ~return_fallible ~ty_of_reg ?single ?targets
    ?(enabled = enabled ()) insts lo hi =
  if not enabled then
    (insts, lo, hi, { folded = 0; replaced = 0; branches = 0 }, [], [])
  else begin
    let n = hi - lo in
    let (single, targets) =
      match (single, targets) with
      | Some f, Some t -> (f, t)
      | _ ->
          let defs : (string, int ref) Hashtbl.t = Hashtbl.create 32 in
          let bump r =
            match Hashtbl.find_opt defs r with
            | Some c -> incr c
            | None -> Hashtbl.replace defs r (ref 1)
          in
          List.iter (fun p -> bump p.pname) params;
          let targets : (string, unit) Hashtbl.t = Hashtbl.create 16 in
          for i = lo to hi - 1 do
            let inst = insts.(i) in
               List.iter bump (def_of_body inst.body);
               (match inst.body with
               | Jmp l -> Hashtbl.replace targets l ()
               | Br { then_label; else_label; _ } ->
                   Hashtbl.replace targets then_label ();
                   Hashtbl.replace targets else_label ()
               | Br_null { null_label; notnull_label; _ } ->
                   Hashtbl.replace targets null_label ();
                   Hashtbl.replace targets notnull_label ()
               | _ -> ())
          done;
          ( (fun r ->
               match Hashtbl.find_opt defs r with
               | Some c -> !c = 1 | None -> false),
            targets )
    in
    let removed_uses : string list ref = ref [] in
    let removed_br_uses : string list ref = ref [] in
    let consts : (string, int64) Hashtbl.t =
      Hashtbl.create (max 1 (min 32 n)) in
    (* non-entry consts recorded since the last jump-target label;
       clearing at a target removes exactly these instead of folding
       the whole consts table (O(targets * consts) on label-dense
       functions with many entry constants).  Single-definition
       registers are recorded at most once, so no entry const can
       appear here. *)
    let non_entry : string list ref = ref [] in
    let in_entry = ref true in
    let folded = ref 0 and replaced = ref 0 and branches = ref 0 in
    let lookup = function
      | Imm v | Imm_u v -> Some v
      | Reg r -> Hashtbl.find_opt consts r
      | _ -> None
    in
    let subst v =
      match v with
      | Reg r ->
          (match Hashtbl.find_opt consts r with
           | Some k ->
               incr replaced;
               removed_uses := r :: !removed_uses;
               Imm k
           | None -> v)
      | _ -> v
    in
    let subst_opt = function
      | None -> None
      | Some v as o -> let v' = subst v in if v' == v then o else Some v'
    in
    let record dst v =
      if single dst then begin
        Hashtbl.replace consts dst v;
        if not !in_entry then non_entry := dst :: !non_entry
      end
    in
    (* Lazy output: most functions fold/replace nothing (and with
       SA_NO_CONSTPROP shipping off this is the on-path cost), so
       do not copy the instruction array or rebuild unchanged
       bodies.  [out] materialises on the first changed body;
       unchanged bodies keep the original record physically. *)
    let out : instruction array option ref = ref None in
    for i = lo to hi - 1 do
      let inst = insts.(i) in
      (match inst.body with
       | Jmp _ | Br _ | Br_null _ | Return _ | Panic _ | Panic_msg _
       | Early_return -> in_entry := false
       | _ -> ());
      let body =
        match inst.body with
        | Label l ->
            (* entry segment = straight-line code from function entry
               until the first terminator; the entry label itself
               does not end it *)
            if Hashtbl.mem targets l then begin
              List.iter (Hashtbl.remove consts) !non_entry;
              non_entry := []
            end;
            inst.body
        | Assign { dst; src } ->
            let src' = subst src in
            (match lookup src' with
             | Some v -> record dst v
             | None -> ());
            if src' == src then inst.body else Assign { dst; src = src' }
        | Op { dst; op; a; b; c; target_ty } ->
            let lhs_ty =
              match a with Reg r -> ty_of_reg r | _ -> I64
            in
            (match lookup a, Option.map lookup b, Option.map lookup c with
             | Some av, bo, co
               when (match bo with Some None -> false | _ -> true)
                    && (match co with Some None -> false | _ -> true) ->
                 let bv = match bo with Some (Some v) -> Some v | _ -> None in
                 let cv = match co with Some (Some v) -> Some v | _ -> None in
                 (* unary ops have b=None; binary ops need b constant *)
                 let need_b =
                   not (op_is_unary op) && op <> Op_ctsel
                   && not (op_is_conversion op)
                 in
                 if need_b && bv = None then
                   let a' = subst a in
                   let b' = subst_opt b in
                   let c' = subst_opt c in
                   if a' == a && b' == b && c' == c then inst.body
                   else Op { dst; op; a = a'; b = b'; c = c'; target_ty }
                 else
                   (match eval_op ~lhs_ty op av bv cv target_ty with
                    | Some v ->
                        incr folded;
                        (match a with
                         | Reg r -> removed_uses := r :: !removed_uses
                         | _ -> ());
                        (match b with
                         | Some (Reg r) -> removed_uses := r :: !removed_uses
                         | _ -> ());
                        (match c with
                         | Some (Reg r) -> removed_uses := r :: !removed_uses
                         | _ -> ());
                        record dst v;
                        Assign { dst; src = Imm v }
                    | None ->
                        let a' = subst a in
                        let b' = subst_opt b in
                        let c' = subst_opt c in
                        if a' == a && b' == b && c' == c then inst.body
                        else Op { dst; op; a = a'; b = b'; c = c'; target_ty })
             | _ ->
                 let a' = subst a in
                 let b' = subst_opt b in
                 let c' = subst_opt c in
                 if a' == a && b' == b && c' == c then inst.body
                 else Op { dst; op; a = a'; b = b'; c = c'; target_ty })
        | Br { cond; then_label; else_label } ->
            (match Hashtbl.find_opt consts cond with
             | Some v ->
                 incr branches;
                 removed_br_uses := cond :: !removed_br_uses;
                 Jmp (if v <> 0L then then_label else else_label)
             | None -> inst.body)
        | Br_null { reg; null_label; notnull_label } ->
            (match Hashtbl.find_opt consts reg with
             | Some v ->
                 incr branches;
                 removed_uses := reg :: !removed_uses;
                 Jmp (if v = 0L then null_label else notnull_label)
             | None -> inst.body)
        | Store { base; offset; value; ty; move } ->
            let value' = subst value in
            if value' == value then inst.body
            else Store { base; offset; value = value'; ty; move }
        | Atomic_store { base; offset; value; ordering; ty; move } ->
            let value' = subst value in
            if value' == value then inst.body
            else Atomic_store { base; offset; value = value'; ordering; ty; move }
        | Cmpxchg { dst; ok; base; offset; expected; new_value; ty;
                    succ_ordering; fail_ordering } ->
            let expected' = subst expected in
            let new_value' = subst new_value in
            if expected' == expected && new_value' == new_value then inst.body
            else
              Cmpxchg { dst; ok; base; offset; expected = expected';
                        new_value = new_value'; ty;
                        succ_ordering; fail_ordering }
        | Atomic_rmw { dst; base; offset; value; rmw_op; ordering; ty } ->
            let value' = subst value in
            if value' == value then inst.body
            else
              Atomic_rmw { dst; base; offset; value = value';
                           rmw_op; ordering; ty }
        | Ptr_add { dst; base; off } ->
            let off' = subst off in
            if off' == off then inst.body
            else Ptr_add { dst; base; off = off' }
        | Alloc { dst; size; stack; arena; nozero } ->
            let size' = subst size in
            if size' == size then inst.body
            else Alloc { dst; size = size'; stack; arena; nozero }
        | Call { dst; func; args } ->
            (* scan first: rebuilding every arg record + list spine
               for the common no-const-arg call was pure allocation.
               subst is only called in the rebuild pass, so replaced
               counts / removed_uses stay exactly as before. *)
            if List.exists
                 (fun (a : call_arg) ->
                    match a.aval with
                    | Reg r -> Hashtbl.mem consts r
                    | _ -> false)
                 args
            then
              Call { dst; func;
                     args = List.map
                       (fun (a : call_arg) ->
                          let aval' = subst a.aval in
                          if aval' == a.aval then a else { a with aval = aval' })
                       args }
            else inst.body
        | Return (Some v) when not return_fallible ->
            let v' = subst v in
            if v' == v then inst.body else Return (Some v')
        | Panic v ->
            let v' = subst v in
            if v' == v then inst.body else Panic v'
        | Memcpy { dst; src; n = nn } ->
            let nn' = subst nn in
            if nn' == nn then inst.body else Memcpy { dst; src; n = nn' }
        | Memset { dst; val_byte; n = nn } ->
            let val_byte' = subst val_byte in
            let nn' = subst nn in
            if val_byte' == val_byte && nn' == nn then inst.body
            else Memset { dst; val_byte = val_byte'; n = nn' }
        | Memmove { dst; src; n = nn } ->
            let nn' = subst nn in
            if nn' == nn then inst.body else Memmove { dst; src; n = nn' }
        | _ -> inst.body
      in
      if body != inst.body then begin
        let out =
          match !out with
          | Some a -> a
          | None ->
              let a = Array.sub insts lo n in out := Some a; a
        in
        out.(i - lo) <- { inst with body }
      end
    done;
    (match !out with
     | Some a ->
         (a, 0, n,
          { folded = !folded; replaced = !replaced; branches = !branches },
          !removed_uses, !removed_br_uses)
     | None ->
         (insts, lo, hi,
          { folded = !folded; replaced = !replaced; branches = !branches },
          !removed_uses, !removed_br_uses))
  end
