(* F4 Release provenance (shared by the ASM emitter and the
   interpreter so the two routes cannot drift).

   Base rule: a register defined exactly once by a heap [Alloc]
   (not stack, not arena) is an alloc root; [Release] of a root
   really frees.  Everything else (borrow / scalar / stack /
   assign / call results) stays a no-op: leak but safe.

   Home-slot extension (relay 66416, Vec buffer): a container
   ("home") slot that only ever stores alloc roots hands that
   provenance to a load from it, so dropping a Vec frees its
   buffer even though the buffer pointer reaches [Release]
   through [load home+off].  A slot [(base, offset)] qualifies
   only when all of the following hold, conservatively:

   - [base] is defined exactly once by an [Alloc] (heap, stack
     or arena: a fresh home object, never a param/call result)
     and never escapes: it appears only as its own definition,
     as the base of a load/store/atomic access, in
     [Release]/[Move_inst], or in a null test.  Passing it to a
     call, storing it, borrowing it, deriving a pointer from it
     or returning it disqualifies every slot of that home,
     because unseen code could then write the slot.
   - every write overlapping the 8-byte slot is a plain full
     width [Store] at exactly [offset] of either a provenance
     register or the constant 0 (empty-Vec init; freeing 0 is
     a validated no-op).  Narrow/overlapping stores, atomic
     stores, cmpxchg and atomic rmw disqualify the slot.
   - at least one such store stores a provenance register, so
     provenance is grounded in a real heap [Alloc]; chains
     through further home slots resolve by fixpoint and
     ungrounded cycles never qualify.
   - the load result is defined exactly once and is 64-bit
     (ptr/i64/u64), and does not escape: it may only be
     released, null-tested, or used as a load base.  Storing
     it (cons-list head into the new node), passing, returning
     or deriving from it means another alias stays live, so
     releasing this load would free a live block.

   Double release is NOT safe on the ASM route: header/meta
   validation only rejects freeing a block that is still free.
   If the block is reallocated between two releases of aliases
   of the same allocation (the SLA deepcopy assignment shape:
   unconditional drop of the old home-slot value, reallocating
   copy, then a guarded drop of the same slot), the second
   release frees the live new block (ABA).  The interpreter is
   immune (block ids are never reused), so the routes would
   drift.  Therefore an alias group -- an alloc root plus the
   home-slot loads that inherit its provenance, transitively --
   keeps provenance only when it is released at most once in
   the function body; multi-release groups leak instead. *)

open Syntax
open Sa_types

let is_ptr_width = function Ptr | I64 | U64 -> true | _ -> false

(* [extend ~single ~roots insts lo hi] adds home-slot load
   results to [roots] in place.  [single r] says [r] has exactly
   one definition in the function (params count as a definition);
   [roots] initially holds the single-definition heap Alloc
   roots.  Instructions are [insts.(lo) .. insts.(hi-1)]. *)
let extend ~single ~roots insts lo hi =
  if Hashtbl.length roots = 0 then ()
  else begin
    (* Prune alias groups released more than once (see header):
       [qualified] is the list of (stored, loads) home slots that
       qualified; union stored registers with their loads, count
       syntactic Release instructions per group, and drop every
       member of a multi-release group from [roots].  Ungrouped
       roots released more than once are dropped too. *)
    let prune_multi_release qualified =
      let parent : (string, string) Hashtbl.t = Hashtbl.create 16 in
      let rec find r =
        match Hashtbl.find_opt parent r with
        | None -> r
        | Some p ->
            let root = find p in
            Hashtbl.replace parent r root;
            root
      in
      let union a b =
        let ra = find a and rb = find b in
        if ra <> rb then Hashtbl.replace parent ra rb
      in
      List.iter
        (fun (stored, loads) ->
           match stored @ loads with
           | [] -> ()
           | first :: rest -> List.iter (union first) rest)
        qualified;
      let releases : (string, int) Hashtbl.t = Hashtbl.create 16 in
      for i = lo to hi - 1 do
        match insts.(i).body with
        | Release r when Hashtbl.mem roots r ->
            let g = find r in
            Hashtbl.replace releases g
              ((match Hashtbl.find_opt releases g with
                | Some n -> n | None -> 0) + 1)
        | _ -> ()
      done;
      let doomed =
        Hashtbl.fold
          (fun r () acc ->
             match Hashtbl.find_opt releases (find r) with
             | Some n when n > 1 -> r :: acc
             | _ -> acc)
          roots []
      in
      List.iter (Hashtbl.remove roots) doomed
    in
    (* candidate home bases: single-definition Alloc results *)
    let homes : (string, unit) Hashtbl.t = Hashtbl.create 16 in
    for i = lo to hi - 1 do
      match insts.(i).body with
      | Alloc { dst; _ } when single dst ->
          Hashtbl.replace homes dst ()
      | _ -> ()
    done;
    if Hashtbl.length homes = 0 then prune_multi_release []
    else begin
      (* slot key -> load results / writes *)
      let slot_loads : (string * int64, string list ref) Hashtbl.t =
        Hashtbl.create 16
      in
      (* writes to a home: (base, offset, width, stored value);
         value is [None] for writes that can never qualify
         (atomic store / cmpxchg / atomic rmw) *)
      let writes : (string * int64 * int * value option) list ref =
        ref []
      in
      let escaped : (string, unit) Hashtbl.t = Hashtbl.create 16 in
      let load_dsts : (string, unit) Hashtbl.t = Hashtbl.create 16 in
      let escape r =
        if Hashtbl.mem homes r || Hashtbl.mem load_dsts r then
          Hashtbl.replace escaped r ()
      in
      let escape_value = function Reg r -> escape r | _ -> () in
      let escape_opt = function
        | Some v -> escape_value v
        | None -> ()
      in
      for i = lo to hi - 1 do
        match insts.(i).body with
        | Load { dst; base; ty; _ }
          when Hashtbl.mem homes base && single dst && is_ptr_width ty ->
            Hashtbl.replace load_dsts dst ()
        | _ -> ()
      done;
      for i = lo to hi - 1 do
        match insts.(i).body with
        | Alloc { size; _ } -> escape_value size
        | Load { dst; base; offset; ty; _ } ->
            if Hashtbl.mem homes base && single dst && is_ptr_width ty
            then begin
              let key = (base, offset) in
              match Hashtbl.find_opt slot_loads key with
              | Some l -> l := dst :: !l
              | None -> Hashtbl.replace slot_loads key (ref [ dst ])
            end
        | Store { base; offset; value; ty; _ } ->
            if Hashtbl.mem load_dsts base then
              Hashtbl.replace escaped base ();
            if Hashtbl.mem homes base then begin
              let width =
                match ty with
                | Some t -> prim_type_bytes t
                | None -> 8
              in
              let qualifying_shape =
                match ty with
                | None -> true
                | Some t -> is_ptr_width t
              in
              writes :=
                ( base, offset, width,
                  if qualifying_shape then Some value else None )
                :: !writes
            end;
            escape_value value
        | Atomic_load _ -> ()
        | Atomic_store { base; offset; value; ty; _ } ->
            if Hashtbl.mem homes base then begin
              let width =
                match ty with
                | Some t -> prim_type_bytes t
                | None -> 8
              in
              writes := (base, offset, width, None) :: !writes
            end;
            escape_value value
        | Cmpxchg { base; offset; expected; new_value; ty; _ } ->
            if Hashtbl.mem homes base then begin
              let width =
                match ty with
                | Some t -> prim_type_bytes t
                | None -> 8
              in
              writes := (base, offset, width, None) :: !writes
            end;
            escape_value expected;
            escape_value new_value
        | Atomic_rmw { base; offset; value; ty; _ } ->
            if Hashtbl.mem homes base then begin
              let width =
                match ty with
                | Some t -> prim_type_bytes t
                | None -> 8
              in
              writes := (base, offset, width, None) :: !writes
            end;
            escape_value value
        | Borrow { src; _ } -> escape src
        | Move_inst _ | Release _ -> ()
        | Assign { src; _ } -> escape_value src
        | Op { a; b; c; _ } ->
            escape_value a;
            escape_opt b;
            escape_opt c
        | Ptr_add { base; off; _ } ->
            escape base;
            escape_value off
        | Br _ | Jmp _ | Label _ | Fence _ | Early_return
        | Return None | Native _ -> ()
        | Br_null _ -> ()
        | Call { args; _ } ->
            List.iter (fun a -> escape_value a.aval) args
        | Call_indirect { fn; args; _ } ->
            escape_value fn;
            List.iter (fun a -> escape_value a.aval) args
        | Try_op { src; _ } -> escape src
        | Try_bare src -> escape src
        | Panic v -> escape_value v
        | Panic_msg { code; msg; len; _ } ->
            escape_value code;
            escape_opt msg;
            escape_opt len
        | Return (Some v) -> escape_value v
        | Raw_cast { src; _ } | Assume_safe { src; _ }
        | Assume_borrow { src; _ } -> escape src
        | Transfer { container; value_reg; _ } ->
            escape container;
            escape value_reg
        | Memcpy { dst; src; n } | Memmove { dst; src; n } ->
            escape_value dst;
            escape_value src;
            escape_value n
        | Memset { dst; val_byte; n } ->
            escape_value dst;
            escape_value val_byte;
            escape_value n
        | Rdtsc _ -> ()
        | Va_op { operands; _ } -> List.iter escape operands
        | Assert_pred { reg; bound; _ } ->
            escape reg;
            escape_value bound
        | Assume_cap _ | Assert_cap _ | Register_contract _
        | Assume_pred _ | Handle_fails _ -> ()
      done;
      (* per-slot store values, for slots that have a load and a
         non-escaping home; [None] marks a disqualified slot *)
      let slots :
          (string * int64, (string list * string list) option) Hashtbl.t =
        Hashtbl.create 16
      in
      Hashtbl.iter
        (fun (base, offset) loads ->
           if Hashtbl.mem escaped base then
             Hashtbl.replace slots (base, offset) None
           else begin
             let stored = ref [] in
             let bad = ref false in
             List.iter
               (fun (wbase, woffset, width, value) ->
                  if wbase = base then begin
                    (* overlap with [offset, offset+8) *)
                    let lo64 = Int64.sub offset 7L in
                    if
                      Int64.compare woffset lo64 >= 0
                      && Int64.compare woffset
                           (Int64.add offset 8L)
                         < 0
                    then
                      match value with
                      | Some (Reg r)
                        when woffset = offset && width = 8 ->
                          stored := r :: !stored
                      | Some (Imm 0L) | Some (Imm_u 0L)
                        when woffset = offset && width = 8 ->
                          ()
                      | _ -> bad := true
                  end)
               !writes;
             if !bad || !stored = [] then
               Hashtbl.replace slots (base, offset) None
             else
               Hashtbl.replace slots (base, offset)
                 (Some (!stored,
                        List.filter
                          (fun d -> not (Hashtbl.mem escaped d))
                          !loads))
           end)
        slot_loads;
      (* fixpoint: a slot qualifies once every stored register
         is provenance; then its load results become provenance *)
      let pending = ref [] in
      Hashtbl.iter
        (fun _ v ->
           match v with
           | Some (stored, loads) -> pending := (stored, loads) :: !pending
           | None -> ())
        slots;
      let rec fixpoint = function
        | [] -> ()
        | todo ->
            let (ready, rest) =
              List.partition
                (fun (stored, _) ->
                   List.for_all (fun r -> Hashtbl.mem roots r) stored)
                todo
            in
            (match ready with
             | [] -> ()
             | _ ->
                 List.iter
                   (fun (_, loads) ->
                      List.iter
                        (fun dst -> Hashtbl.replace roots dst ())
                        loads)
                   ready;
                 fixpoint rest)
      in
      fixpoint !pending;
      (* a slot qualified iff every stored register ended up
         provenance (its loads were then added to [roots]) *)
      prune_multi_release
        (List.filter
           (fun (stored, _) ->
              List.for_all (fun r -> Hashtbl.mem roots r) stored)
           !pending)
    end
  end
