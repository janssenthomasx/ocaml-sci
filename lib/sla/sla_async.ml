(* BA async: true-suspension async/await, modelled on the
   original Zig SLA semantics (sa_plugin_sla 0679f0f, read as
   text only):

   - [async fn f(...) -> T] does not run its body at the call;
     the call constructs a future state machine.  Polling runs
     the body until it awaits a pending future (suspend,
     poll = false) or completes (poll = true).  Awaiting a
     ready future does not suspend.
   - [future::ready(v)] is ready on the first poll,
     [future::pending::<T>()] never becomes ready, and
     [future::defer_ready(v)] is pending on its first poll and
     ready on the second (so N sequential defer_ready awaits
     complete on poll N+1).
   - [future::join2] completes when both children are ready
     (polling both each time); [future::select2] completes
     with the first ready side (left polled first).
   - [task::new/poll/is_ready/state/result]: [task::poll]
     returns true only on the poll that transitions the task
     to ready; later polls return false and keep the result.
   - [executor::new/poll_one/poll_ready_count] over an array
     or [Vec<Task<T>>] of tasks.
   - [poll::ready/pending/is_ready/is_pending/value].
   - [.await] (or prefix [await]) inside an [async fn]
     suspends; in a sync function it block-on polls to
     completion (the original's sync await).
   - BE: [delay_ms(ms)] is a timer future (element [i32],
     value 0): construction stamps the deadline
     (monotonic [sa_time_instant_ns] + ms), polls before the
     deadline are pending, the first poll at/after it is
     ready -- so [select2] over two delays picks the earlier
     deadline and a task-driven delay completes only after
     real time passes (original
     test_unit_async_await_loop_future).
   - BE: [thread_sleep(Duration::from_millis(n))] and
     [thread::sleep(Duration::from_millis(n))] block the
     calling thread ([sa_time_sleep_ms]); inside an async fn
     the sleep runs in the poll segment that reaches it
     (original block_on_direct / rosetta 09 shape).
   - BE: [vec(f1, f2, ...)] builds a [Vec<future<T>>] queue
     and [queue.pop()] yields [Option<future<T>>], so the
     original [while let Some(task) = queue.pop()] drain
     (parser-desugared to a match loop) block-on awaits each
     future in LIFO order.

   Implementation: a whole-program AST transform run before
   monomorphization.  Every future is the runtime struct
   [__SlaFut] (kind/stage/value, 16 scalar state slots, two
   child-future vectors).  Each async function becomes a
   constructor (capturing parameters into slots/child slots)
   plus one poll segment function per suspension point; the
   segment graph is the state machine, [stage] is the resume
   segment id, and locals live in slots across suspension.
   Two interleaved tasks of one async fn hold independent
   [__SlaFut] values, so their state cannot interfere.

   BT tail (async/Rc): Pin/waker/Box block_on surface
   ([stack_alloc]/[PIN_MUT_NEW]/[PIN_MUT_GET_MUT]/
   [FUTURE_READY_POLL_STATE]/[POLL_IS_READY]/[POLL_VALUE]/
   [PTR_NULL]/[RAW_WAKER_NEW]/[WAKER_FROM_RAW]/
   [CONTEXT_FROM_WAKER]/[THREAD_SLEEP_MS], [Box::new(future)]
   + [*boxed]); generic [async fn] monomorphized per call
   site; Rc/Arc/Weak/Box parameters and locals carried in
   scalar slots across await and dropped on completion;
   [Rc<dyn Trait>]/[Box<dyn Trait>]/[&dyn Trait] dispatch
   over a generated fat pointer; [thread::spawn(^|| ...)]
   on a real OS thread (sa_thr_create) with
   [Arc<Mutex<T>>] lock guards.
   - face4 go/Chan/select (original goroutine syntax):
     [go f(args)] / [go supervised f(args)] spawn a sync
     fn on a real OS thread (the BT [sa_thr_create]
     intrinsic) and yield a [u64] task handle joined by
     [sa_task_join(h)]; spawning an [async fn] is rejected
     (original R1).  [Chan<T>] is a blocking channel over
     a generated state block (mutex + 64-slot ring of
     16-byte payload words, cap 0 = rendezvous): [send]
     blocks while full, [recv] blocks while empty and
     reports [(value, closed)] once closed and drained,
     send-on-closed traps 1 and close-of-closed traps 4
     (original trap codes).  [select] tries arms in
     written order (recv ready = value or closed, send
     ready = room / waiting receiver), then [default],
     then [timeout(ns)]; with neither it blocks.  Inside
     an [async fn] only the non-blocking select-with-
     default form is legal (original R2).  [monitor(h)]
     yields a [Chan<(u64, i32)>] delivering [(h, 0)] on
     exit; [sched_block_on_timeout(fut, ms)] block-on
     polls; [done_new/done_signal/is_done] is the ctx
     done-channel shape.  The backend [sa_chan_*] /
     [sa_task_spawn] synchronous model cannot express
     blocking rendezvous, so the frontend owns this
     runtime; supervised traps are held in the task
     (join status 100, [sa_task_trap_info] code/message
     readback consuming the handle, monitor delivering
     the trap code): a [panic]/chan trap in a supervised
     worker records into the TLS-armed task and exits the
     thread instead of panicking the process.  Traps
     emitted directly by lowering (bounds, division) are
     not captured and still panic.  Subset (loud errors
   outside it): future element types are
   integer/bool/void (plus the join2 pair / select2 either
   results); async parameters and locals that live across an
   await are scalar or future-typed (at most 16 scalar slots
   and 2 child futures); awaits appear in statement position
   after hoisting out of plain expressions (not in loop/if
   conditions, short-circuit operands, closures or macros). *)

open Sla_ast

let err span msg = Sla_error.error span ("async: " ^ msg)

let dummy = Sla_error.dummy_span
let expr ?(span = dummy) edesc = { edesc; espan = span }
let stmt ?(span = dummy) sdesc = { sdesc; sspan = span }
let ident ?span name = expr ?span (Ident name)
let int_lit ?span n = expr ?span (Int_lit (string_of_int n, None))
let bool_lit ?span b = expr ?span (Bool_lit b)
let i64_ty = Prim Sa_types.I64
let bool_ty = Prim Sa_types.I1
let fut_struct_ty = Struct_ty "__SlaFut"
let task_struct_ty = Struct_ty "__SlaTask"

let is_int_prim = function
  | Sa_types.I8 | Sa_types.I16 | Sa_types.I32 | Sa_types.I64
  | Sa_types.U8 | Sa_types.U16 | Sa_types.U32 | Sa_types.U64 -> true
  | _ -> false

(* Element type of a future: scalar prim, void, or the
   join2/select2 result structs. *)
let check_elem span = function
  | Prim p when is_int_prim p || p = Sa_types.I1 || p = Sa_types.Void -> ()
  | Struct_ty ("__SlaPair" | "__SlaEither") -> ()
  | Rc_ty (_, elem) | Box_ty elem ->
      (* BT: a handle element rides the value slot as its
         alloc base; ownership transfers to the awaiter. *)
      (match elem with
       | Prim p when is_int_prim p || p = Sa_types.I1 -> ()
       | Struct_ty _ -> ()
       | _ ->
           err span
             "future element handle payload is not in the \
              async subset")
  | _ ->
      err span
        "future element type is not in the async subset \
         (integer/bool/void futures only)"

let is_dyn_struct = function
  | Struct_ty name ->
      String.length name > 8 && String.sub name 0 8 = "__BtDyn_"
  | _ -> false

let dyn_trait_of = function
  | Struct_ty name when is_dyn_struct (Struct_ty name) ->
      String.sub name 8 (String.length name - 8)
  | _ -> ""

(* slabob r7e: Mutex<T>/guard struct names mangle the
   (rewritten) element type, so distinct non-scalar elements
   (tuple/Vec/String/Result/struct payloads) never share the
   old "__BtMutex_other" shape.  The registry lets
   [vty_of_ty] recover the element from a generated struct
   name; it is reset per program transform with
   [pair_structs].  The naming functions themselves live in
   the [rewrite_ty] recursion group below. *)
let mutex_elem_registry : (string * ty) list ref = ref []

(* face4: generated pair structs for tuple types
   [(A, B)] (fields ["0"]/["1"]); registered by
   [rewrite_ty], reset per program transform.  slabob P0-C
   generalises the registry to n-ary tuples [(A, B, C)] and
   to fixed arrays in element position ([Vec<[T; n]>],
   [&[[T; n]]]): both become a generated struct with numeric
   fields ["0"]..["n-1"], so element index/field access,
   push of an array/tuple literal (converted in
   monomorphization) and destructuring share one shape.
   A standalone [[T; n]] variable/field stays a fixed array. *)
let pair_structs : (string * (string * ty) list) list ref = ref []

let pair_struct_name a b =
  "__SlaPair2_" ^ ty_mangle a ^ "_" ^ ty_mangle b

let tuple_struct_name tys =
  match tys with
  | [ a; b ] -> pair_struct_name a b
  | _ ->
      Printf.sprintf "__SlaTuple%d_%s" (List.length tys)
        (String.concat "_" (List.map ty_mangle tys))

let register_numeric_struct name fields =
  if not (List.mem_assoc name !pair_structs) then
    pair_structs := (name, fields) :: !pair_structs;
  Struct_ty name

let tuple_struct_ty tys =
  register_numeric_struct (tuple_struct_name tys)
    (List.mapi (fun i t -> (string_of_int i, t)) tys)

let arr_struct_ty elem n =
  register_numeric_struct
    (Printf.sprintf "__SlaArr%d_%s" n (ty_mangle elem))
    (List.init n (fun i -> (string_of_int i, elem)))

(* slabob r8c GHA fix round 3: type aliases whose RHS fully
   resolves to declared types expand in [rewrite_ty], like
   monomorphization already expands them.  Without this a
   [&Mutex<Film>] parameter (bob's film tuple alias) named
   [__BtMutex_Film] while the [Mutex::new((..))] construction
   inferred the tuple element and named the tuple mutex, so
   passing the construction to the parameter mismatched.
   An alias over undeclared (cross-module opaque) names
   keeps its written form (the r8a rule).  Registries are
   reset per program transform with [pair_structs]. *)
let type_aliases : (string * string list * ty) list ref = ref []
let declared_ty_names : string list ref = ref []
let struct_enum_names : string list ref = ref []
let alias_expand_depth = ref 0

let rec alias_rhs_declared = function
  | Prim _ | Raw_ptr | Map_ty _ | Set_ty _ | Ty_var _ -> true
  | Struct_ty n | Enum_ty n -> List.mem n !declared_ty_names
  | Generic_ty (n, args) ->
      (List.mem n
         [ "Option"; "Result"; "__SlaTuple"; "Mutex"; "Chan" ]
       || List.mem n !declared_ty_names)
      && List.for_all alias_rhs_declared args
  | Vec_ty t | Iter_ty t | Slice_ty t | Ref_ty t
  | Mut_ref_ty t | Box_ty t | Refcell_ty t | Future_ty t
  | Task_ty t | Rc_ty (_, t) | Array_ty (t, _) ->
      alias_rhs_declared t
  | Closure_ty (ps, r) ->
      List.for_all alias_rhs_declared ps && alias_rhs_declared r

let rec subst_ty_vars subst = function
  | Ty_var n -> (
      match List.assoc_opt n subst with
      | Some t -> t
      | None -> Ty_var n)
  | Array_ty (t, n) -> Array_ty (subst_ty_vars subst t, n)
  | Vec_ty t -> Vec_ty (subst_ty_vars subst t)
  | Iter_ty t -> Iter_ty (subst_ty_vars subst t)
  | Slice_ty t -> Slice_ty (subst_ty_vars subst t)
  | Ref_ty t -> Ref_ty (subst_ty_vars subst t)
  | Mut_ref_ty t -> Mut_ref_ty (subst_ty_vars subst t)
  | Box_ty t -> Box_ty (subst_ty_vars subst t)
  | Refcell_ty t -> Refcell_ty (subst_ty_vars subst t)
  | Future_ty t -> Future_ty (subst_ty_vars subst t)
  | Task_ty t -> Task_ty (subst_ty_vars subst t)
  | Rc_ty (k, t) -> Rc_ty (k, subst_ty_vars subst t)
  | Generic_ty (n, args) ->
      Generic_ty (n, List.map (subst_ty_vars subst) args)
  | Closure_ty (ps, r) ->
      Closure_ty
        (List.map (subst_ty_vars subst) ps, subst_ty_vars subst r)
  | ty -> ty

(* The unrewritten expansion of an alias application, or
   [None] when the name is not an expandable alias (unknown,
   opaque RHS, or a recursive expansion past the cap).
   Lifetime parameters carry no type argument (the parser
   drops them), so a shorter argument list still expands
   when the remaining parameters are lifetimes. *)
let expand_alias_ty name args : ty option =
  if List.mem name !struct_enum_names then None
  else
  match
    List.find_opt (fun (n, _, _) -> n = name) !type_aliases
  with
  | Some (_, tparams, rhs)
    when alias_rhs_declared rhs && !alias_expand_depth < 32 ->
      let rec pair ps args =
        match (ps, args) with
        | [], [] -> Some []
        | p :: ps, a :: args -> (
            match pair ps args with
            | Some rest -> Some ((p, a) :: rest)
            | None -> None)
        | p :: ps, [] ->
            if String.length p > 0 && p.[0] = '\'' then
              pair ps []
            else None
        | [], _ :: _ -> None
      in
      (match pair tparams args with
       | Some subst -> Some (subst_ty_vars subst rhs)
       | None -> None)
  | _ -> None

let rec mutex_struct_name elem =
  let elem = rewrite_ty elem in
  let name =
    match elem with
    | Prim p -> "__BtMutex_" ^ Sa_types.prim_type_name p
    | ty -> "__BtMutex_" ^ ty_mangle ty
  in
  if not (List.mem_assoc name !mutex_elem_registry) then
    mutex_elem_registry := (name, elem) :: !mutex_elem_registry;
  name

and mutex_payload_name elem =
  "__BtMutexPayload_" ^ ty_mangle (rewrite_ty elem)

and guard_struct_name elem =
  let elem = rewrite_ty elem in
  let name =
    match elem with
    | Prim p -> "__BtGuard_" ^ Sa_types.prim_type_name p
    | ty -> "__BtGuard_" ^ ty_mangle ty
  in
  if not (List.mem_assoc name !mutex_elem_registry) then
    mutex_elem_registry := (name, elem) :: !mutex_elem_registry;
  name

and rewrite_ty = function
  | Generic_ty ("Chan", [ _elem ]) -> Prim Sa_types.U64
  | Generic_ty ("__SlaTuple", tys) ->
      tuple_struct_ty (List.map rewrite_ty tys)
  | Future_ty elem -> check_elem dummy elem; fut_struct_ty
  | Task_ty elem -> check_elem dummy elem; task_struct_ty
  | Vec_ty (Array_ty (elem, n)) ->
      Vec_ty (arr_struct_ty (rewrite_ty elem) n)
  | Vec_ty elem -> Vec_ty (rewrite_ty elem)
  | Array_ty (elem, n) -> Array_ty (rewrite_ty elem, n)
  | Box_ty elem when is_dyn_struct elem ->
      (* BT: [Box<dyn T>] shares the Rc<dyn T> fat-pointer
         representation (drop decrements the count; the
         concrete payload behind [data] is not dropped). *)
      Rc_ty (Rc, elem)
  | Box_ty (Array_ty (elem, n)) ->
      Box_ty (arr_struct_ty (rewrite_ty elem) n)
  | Box_ty elem -> Box_ty (rewrite_ty elem)
  | Rc_ty (kind, Array_ty (elem, n)) ->
      Rc_ty (kind, arr_struct_ty (rewrite_ty elem) n)
  | Rc_ty (kind, elem) -> Rc_ty (kind, rewrite_ty elem)
  | Refcell_ty (Array_ty (elem, n)) ->
      Refcell_ty (arr_struct_ty (rewrite_ty elem) n)
  | Refcell_ty elem -> Refcell_ty (rewrite_ty elem)
  | Slice_ty (Array_ty (elem, n)) ->
      Slice_ty (arr_struct_ty (rewrite_ty elem) n)
  | Slice_ty elem -> Slice_ty (rewrite_ty elem)
  | Mut_ref_ty (Slice_ty (Array_ty (elem, n))) ->
      Mut_ref_ty (Slice_ty (arr_struct_ty (rewrite_ty elem) n))
  | Mut_ref_ty elem -> Mut_ref_ty (rewrite_ty elem)
  | Ref_ty elem when is_dyn_struct elem -> elem
  | Ref_ty elem -> Ref_ty (rewrite_ty elem)
  | Iter_ty elem -> Iter_ty (rewrite_ty elem)
  | Generic_ty ("Mutex", [ elem ]) ->
      Struct_ty (mutex_struct_name (rewrite_ty elem))
  | Struct_ty name -> (
      match expand_alias_ty name [] with
      | Some rhs ->
          incr alias_expand_depth;
          let r =
            try rewrite_ty rhs
            with e ->
              decr alias_expand_depth;
              raise e
          in
          decr alias_expand_depth;
          r
      | None -> Struct_ty name)
  | Generic_ty (name, args)
    when expand_alias_ty name args <> None -> (
      match expand_alias_ty name args with
      | Some rhs ->
          incr alias_expand_depth;
          let r =
            try rewrite_ty rhs
            with e ->
              decr alias_expand_depth;
              raise e
          in
          decr alias_expand_depth;
          r
      | None -> assert false)
  | Generic_ty (name, args) ->
      Generic_ty
        ( name,
          List.map
            (function
             | Array_ty (elem, n) -> arr_struct_ty (rewrite_ty elem) n
             | t -> rewrite_ty t)
            args )
  | Closure_ty (params, ret) ->
      Closure_ty (List.map rewrite_ty params, rewrite_ty ret)
  | ty -> ty

(* Value classification for the transform's light typing. *)
type vty =
  | VScalar of ty
  | VFut of ty (* element type *)
  | VTask of ty
  | VPair
  | VEither
  | VPoll of ty
  | VExec
  | VVecFut of ty (* Vec<future<elem>> queue (BE) *)
  | VOptFut of ty (* Option<future<elem>> (BE) *)
  | VPinned of ty (* BT: Pin<&mut future<elem>> slot *)
  | VBoxFut of ty (* BT: Box<future<elem>> (value itself) *)
  | VDyn of string (* BT: dyn Trait fat pointer *)
  | VMutex of ty (* BT: Mutex<elem> *)
  | VGuard of ty (* BT: Mutex guard *)
  | VTryGuard of ty (* slabob r7e: Result<guard, _> of try_lock *)
  | VMutexRef of ty
      (* slabob r7e: [&Mutex<T>] parameter (the parser splits
         the reference into [pref], so the binding records it;
         [into_inner] through it rejects loudly) *)
  | VJoin (* BT: thread JoinHandle *)
  | VChan of ty (* face4: Chan<payload> handle *)
  | VChanRecv of ty (* face4: (payload, closed) pair *)
  | VGoHandle (* face4: go task handle *)
  | VOther of ty

let vty_of_ty = function
  | Future_ty elem -> VFut elem
  | Task_ty elem -> VTask elem
  | Vec_ty (Future_ty elem) -> VVecFut elem
  | Vec_ty (Struct_ty "__SlaFut") -> VVecFut i64_ty
  | Generic_ty ("Option", [ Future_ty elem ]) -> VOptFut elem
  | Generic_ty ("Option", [ Struct_ty "__SlaFut" ]) -> VOptFut i64_ty
  | Struct_ty "__SlaPair" -> VPair
  | Struct_ty "__SlaEither" -> VEither
  | Struct_ty "__SlaFut" -> VFut i64_ty
  | Struct_ty "__SlaTask" -> VTask i64_ty
  | Struct_ty "__SlaExec" -> VExec
  | Struct_ty "__SlaPoll" -> VPoll i64_ty
  | Struct_ty name when is_dyn_struct (Struct_ty name) ->
      VDyn (dyn_trait_of (Struct_ty name))
  | Ref_ty elem when is_dyn_struct elem -> VDyn (dyn_trait_of elem)
  | Generic_ty ("Chan", [ elem ]) -> VChan elem
  | Generic_ty ("__SlaTuple", tys) ->
      VOther (tuple_struct_ty (List.map rewrite_ty tys))
  | Generic_ty ("Mutex", [ elem ]) -> VMutex elem
  | Struct_ty name
    when String.length name > 10
         && String.sub name 0 10 = "__BtMutex_" ->
      VMutex
        (match List.assoc_opt name !mutex_elem_registry with
         | Some elem -> elem
         | None -> (
             match String.sub name 10 (String.length name - 10) with
             | "i32" -> Prim Sa_types.I32
             | "u64" -> Prim Sa_types.U64
             | "u32" -> Prim Sa_types.U32
             | _ -> i64_ty))
  | Struct_ty name
    when String.length name > 10
         && String.sub name 0 10 = "__BtGuard_" ->
      VGuard
        (match List.assoc_opt name !mutex_elem_registry with
         | Some elem -> elem
         | None -> (
             match String.sub name 10 (String.length name - 10) with
             | "i32" -> Prim Sa_types.I32
             | "u64" -> Prim Sa_types.U64
             | "u32" -> Prim Sa_types.U32
             | _ -> i64_ty))
  | Prim _ as ty -> VScalar ty
  | ty -> VOther ty

let ty_of_vty = function
  | VScalar ty -> ty
  | VFut _ -> fut_struct_ty
  | VTask _ -> task_struct_ty
  | VPair -> Struct_ty "__SlaPair"
  | VEither -> Struct_ty "__SlaEither"
  | VPoll _ -> Struct_ty "__SlaPoll"
  | VExec -> Struct_ty "__SlaExec"
  | VVecFut _ -> Vec_ty fut_struct_ty
  | VOptFut _ -> Generic_ty ("Option", [ fut_struct_ty ])
  | VPinned _ | VBoxFut _ -> fut_struct_ty
  | VDyn t -> Struct_ty ("__BtDyn_" ^ t)
  | VMutex elem -> Struct_ty (mutex_struct_name elem)
  | VMutexRef elem -> Ref_ty (Struct_ty (mutex_struct_name elem))
  | VGuard elem -> Struct_ty (guard_struct_name elem)
  | VTryGuard elem ->
      Generic_ty
        ("Result", [ Struct_ty (guard_struct_name elem); i64_ty ])
  | VJoin -> i64_ty
  | VChan _ -> Prim Sa_types.U64
  | VChanRecv elem ->
      Struct_ty ("__SlaChanRecv_" ^ ty_mangle (rewrite_ty elem))
  | VGoHandle -> Prim Sa_types.U64
  | VOther ty -> ty

(* slabob r7e payload place: the element rides in a
   generated holder struct behind [Rc::into_raw] in the
   [data] word (Box<T> aggregate payloads are a later
   lowering slice, Rc<holder> is modelled), so every guard
   access is the [v] field of the dereferenced holder.
   Each access re-reads the [data] word, so the Rc cast
   consumes only that copy. *)
let mutex_payload_place span elem base =
  expr ~span
    (Field
       ( expr ~span
           (Deref
              (expr ~span
                 (Cast
                    ( expr ~span (Field (base, "data")),
                      Rc_ty (Rc, Struct_ty (mutex_payload_name elem))
                    )))),
         "v" ))

(* Cast an i64 slot/value to [ty] (bool is 0/1 in slots). *)
let of_i64 span ty e =
  match ty with
  | Prim Sa_types.I1 -> expr ~span (Binary (Ne, e, int_lit ~span 0))
  | Prim Sa_types.Void -> int_lit ~span 0
  | Prim Sa_types.I64 -> e
  | Prim _ -> expr ~span (Cast (e, ty))
  | Rc_ty _ | Box_ty _ | Refcell_ty _ -> expr ~span (Cast (e, ty))
  | _ -> e

let to_i64 span ty e =
  match ty with
  | Prim Sa_types.I1 ->
      expr ~span
        (If_expr
           ( e,
             { stmts = []; tail = Some (int_lit ~span 1) },
             Some { stmts = []; tail = Some (int_lit ~span 0) } ))
  | Prim Sa_types.Void -> int_lit ~span 0
  | Prim Sa_types.I64 -> e
  | Prim _ -> expr ~span (Cast (e, i64_ty))
  | Rc_ty _ | Box_ty _ | Refcell_ty _ ->
      expr ~span (Cast (e, i64_ty))
  | _ -> e

let slot_name i = Printf.sprintf "s%d" i
let n_slots = 16

(* A future struct literal with the given kind/stage/value and
   child expressions (already rewritten). *)
let fut_lit span ~kind ~stage ~value ~slots ~child ~child2 =
  let slot_fields =
    List.init n_slots (fun i ->
        ( slot_name i,
          match List.assoc_opt i slots with
          | Some e -> e
          | None -> int_lit ~span 0 ))
  in
  let child_field = function
    | Some e -> expr ~span (Call ("__sla_fut_vec1", [ e ]))
    | None ->
        expr ~span
          (Assoc_call ("Vec", "new", []))
  in
  expr ~span
    (Struct_lit
       ( "__SlaFut",
         [ ("kind", int_lit ~span kind); ("stage", int_lit ~span stage);
           ("value", value) ]
         @ slot_fields
         @ [ ("child", child_field child);
             ("child2", child_field child2) ],
         None ))

type fn_info = {
  async_ret : ty option; (* Some elem = async fn *)
  sync_ret : vty;
  kind_id : int;
}

type ctx = {
  fns : (string, fn_info) Hashtbl.t;
  methods : (string * string, fn_info) Hashtbl.t;
  structs : (string, (string * ty) list) Hashtbl.t;
  mutable fresh : int;
  (* BT: trait name -> (method, params, ret) signatures *)
  traits :
    (string, (string * param list * ty * string) list) Hashtbl.t;
      (* method name, params, return, declaring trait (Z1
         supertrait origin for dyn dispatch) *)
  (* BT: (trait, concrete type) -> dispatch tag (1-based) *)
  dyn_tags : (string * string, int) Hashtbl.t;
  mutable dyn_tag_counter : (string, int) Hashtbl.t;
  (* BT: generated decls (spawn entries/arg structs) *)
  mutable bt_decls : decl list;
  mutable bt_mutex_elems : ty list;
  mutable bt_mutex_hint : ty option;
  (* slabob r7f: cross-use-site field type hints for a
     let-bound [Mutex::new((.., Vec::new(), ..))] /
     [[(..), (..)].map(Mutex::new)] whose tuple fields are
     not inferable at the construction site; computed by
     scanning the rest of the enclosing block for guard
     assignments ([job.3 = split(..)]) and pushes, keyed by
     tuple field index.  Set only while rewriting that
     let's initializer. *)
  mutable bt_mutex_field_hints : (int * ty) list;
  mutable bt_dyn_used : string list;
  (* Z1 supertraits: trait -> direct supertraits, and the
     (sub, super) dyn upcast pairs used in this program *)
  trait_supers : (string, string list) Hashtbl.t;
  mutable bt_dyn_upcasts : (string * string) list;
  (* face4 go/Chan/select *)
  fn_sigs : (string, param list * ty * bool * bool) Hashtbl.t;
  mutable chan_payloads : ty list;
  mutable chan_hint : ty option;
  mutable go_chan_used : bool;
  (* Z2 supervised trap: the program spawns a supervised
     task, so [panic] calls rewrite to the trap-or-panic
     form (see [__sla_trap_or_panic] in the runtime). *)
  supervised_used : bool;
}

let fresh ctx prefix =
  let n = ctx.fresh in
  ctx.fresh <- n + 1;
  Printf.sprintf "__ba_%s%d" prefix n

(* ---- face4 go/Chan/select helpers ---- *)

let chan_slot_name elem =
  "__SlaChanSlot_" ^ ty_mangle (rewrite_ty elem)

let chan_recv_name elem =
  "__SlaChanRecv_" ^ ty_mangle (rewrite_ty elem)

(* Payload word size: the runtime slot is 16 bytes (the
   original fixed slot).  [None] = outside the subset. *)
let rec chan_payload_size ctx span ty =
  match ty with
  | Prim Sa_types.Ptr -> 16 (* String: ptr + len *)
  | Prim _ -> 8
  | Raw_ptr -> 8
  | Generic_ty ("Chan", [ _ ]) -> 8
  | Box_ty _ | Rc_ty _ | Refcell_ty _ -> 8
  | Generic_ty ("__SlaTuple", tys) ->
      List.fold_left
        (fun acc t -> acc + chan_payload_size ctx span t)
        0 tys
  | Struct_ty name -> (
      match Hashtbl.find_opt ctx.structs name with
      | Some fields ->
          List.fold_left
            (fun acc (_, fty) -> acc + chan_payload_size ctx span fty)
            0 fields
      | None ->
          err span
            (Printf.sprintf
               "Chan payload struct %s is not declared" name))
  | _ ->
      err span
        "Chan payload type is not in the go/Chan subset \
         (scalar/bool/String/Chan/handle, a struct of \
         those totalling at most 16 bytes, or a pair)"

let register_chan_payload ctx span elem =
  let size = chan_payload_size ctx span elem in
  if size > 16 then
    err span
      "Chan payload exceeds the 16-byte runtime slot in \
       the go/Chan subset";
  ctx.go_chan_used <- true;
  if not (List.mem elem ctx.chan_payloads) then
    ctx.chan_payloads <- elem :: ctx.chan_payloads;
  size

let rec chan_zero_expr ctx span ty =
  match ty with
  | Prim Sa_types.I1 -> bool_lit ~span false
  | Prim Sa_types.Ptr ->
      expr ~span (Call ("format", [ expr ~span (String_lit "") ]))
  | Prim Sa_types.F64 | Prim Sa_types.F32 ->
      expr ~span (Float_lit (0.0, None))
  | Prim _ -> int_lit ~span 0
  | Raw_ptr -> expr ~span (Cast (int_lit ~span 0, Raw_ptr))
  | Generic_ty ("Chan", [ _ ]) -> int_lit ~span 0
  | Box_ty _ | Rc_ty _ | Refcell_ty _ ->
      expr ~span (Cast (int_lit ~span 0, rewrite_ty ty))
  | Generic_ty ("__SlaTuple", tys) ->
      let tys' = List.map rewrite_ty tys in
      ignore (tuple_struct_ty tys');
      expr ~span
        (Struct_lit
           ( tuple_struct_name tys',
             List.mapi
               (fun i t -> (string_of_int i, chan_zero_expr ctx span t))
               tys,
             None ))
  | Struct_ty name -> (
      match Hashtbl.find_opt ctx.structs name with
      | Some fields ->
          expr ~span
            (Struct_lit
               ( name,
                 List.map
                   (fun (fname, fty) ->
                      (fname, chan_zero_expr ctx span fty))
                   fields,
                 None ))
      | None -> int_lit ~span 0)
  | _ -> int_lit ~span 0

(* Pack a payload value into two runtime words through a
   generated slot struct (16-byte copy); [pre] binds the
   slot and the words, the slot value is forgotten so its
   drop cannot release the transferred payload. *)
let chan_pack ctx span elem value' =
  ignore (register_chan_payload ctx span elem);
  let value' =
    match (elem, value'.edesc) with
    | Generic_ty ("__SlaTuple", tys), Array_lit elems
      when List.length elems = List.length tys ->
        let tys' = List.map rewrite_ty tys in
        ignore (tuple_struct_ty tys');
        expr ~span
          (Struct_lit
             ( tuple_struct_name tys',
               List.mapi (fun i e -> (string_of_int i, e)) elems,
               None ))
    | _ -> value'
  in
  let w0 = fresh ctx "chanw0" in
  let w1 = fresh ctx "chanw1" in
  let let_word name e =
    stmt ~span (Let (name, Some (Prim Sa_types.U64), e))
  in
  match elem with
  | Prim Sa_types.Ptr ->
      (* String: ptr + len words; forget the binding so
         ownership transfers to the receiver. *)
      let tmp = fresh ctx "chanstr" in
      let pre =
        [ stmt ~span
            (Let (tmp, Some (Prim Sa_types.Ptr), value'));
          let_word w0
            (expr ~span
               (Unsafe_expr
                  { stmts = [];
                    tail =
                      Some
                        (expr ~span
                           (Cast
                              ( expr ~span
                                  (Call
                                     ("STR_PTR", [ ident ~span tmp ])),
                                Prim Sa_types.U64 ))) } ));
          let_word w1
            (expr ~span
               (Cast
                  ( expr ~span (Call ("len", [ ident ~span tmp ])),
                    Prim Sa_types.U64 )));
          stmt ~span
            (Expr_stmt
               (expr ~span
                  (Assoc_call ("mem", "forget", [ ident ~span tmp ])))) ]
      in
      (pre, ident ~span w0, ident ~span w1)
  | Prim (Sa_types.F64 | Sa_types.F32) | Struct_ty _
  | Generic_ty ("__SlaTuple", _) ->
      (* Aggregate/float: stage through a generated slot
         struct { pad, v } and read the two payload words
         at pad+8 / pad+16 (16-byte slot copy). *)
      let slot = fresh ctx "chanslot" in
      let slot_ty = Struct_ty (chan_slot_name elem) in
      let read_word name off =
        let_word name
          (expr ~span
             (Unsafe_expr
                { stmts = [];
                  tail =
                    Some
                      (expr ~span
                         (Call
                            ( "PTR_READ_U64",
                              [ expr ~span
                                  (Call
                                     ( "PTR_BYTE_ADD",
                                       [ expr ~span
                                           (Ref
                                              (expr ~span
                                                 (Field
                                                    ( ident ~span slot,
                                                      "pad" ))));
                                         int_lit ~span off ] )) ]
                            ))) } ))
      in
      let pre =
        [ stmt ~span
            (Let
               ( slot, Some slot_ty,
                 expr ~span
                   (Struct_lit
                      ( chan_slot_name elem,
                        [ ("pad", int_lit ~span 0); ("v", value') ],
                        None )) ));
          read_word w0 8;
          read_word w1 16;
          stmt ~span
            (Expr_stmt
               (expr ~span
                  (Assoc_call
                     ("mem", "forget", [ ident ~span slot ])))) ]
      in
      (pre, ident ~span w0, ident ~span w1)
  | _ ->
      (* Scalar/handle word. *)
      let pre =
        [ let_word w0
            (expr ~span
               (Cast
                  (to_i64 span elem value', Prim Sa_types.U64)));
          let_word w1 (int_lit ~span 0) ]
      in
      (pre, ident ~span w0, ident ~span w1)

(* Unpack two runtime words (expressions) into a payload
   value; [pre] binds the result. *)
let chan_unpack ctx span elem w0 w1 =
  ignore (register_chan_payload ctx span elem);
  match elem with
  | Prim _ when elem <> Prim Sa_types.Ptr
                && elem <> Prim Sa_types.F64
                && elem <> Prim Sa_types.F32 ->
      ([], of_i64 span elem (expr ~span (Cast (w0, i64_ty))))
  | Raw_ptr | Generic_ty ("Chan", [ _ ]) | Box_ty _ | Rc_ty _
  | Refcell_ty _ ->
      ([], expr ~span (Cast (w0, rewrite_ty elem)))
  | _ ->
      let slot = fresh ctx "chanslot" in
      let res = fresh ctx "chanval" in
      let slot_ty = Struct_ty (chan_slot_name elem) in
      let write_word off w =
        stmt ~span
          (Expr_stmt
             (expr ~span
                (Call
                   ( "PTR_WRITE_U64",
                     [ expr ~span
                         (Call
                            ( "PTR_BYTE_ADD",
                              [ expr ~span
                                  (Ref
                                     (expr ~span
                                        (Field
                                           (ident ~span slot, "pad"))));
                                int_lit ~span off ] ));
                       w ] ))))
      in
      let pre =
        [ stmt ~span
            (Let
               ( slot, Some slot_ty,
                 expr ~span
                   (Struct_lit
                      ( chan_slot_name elem,
                        [ ("pad", int_lit ~span 0);
                          ("v", chan_zero_expr ctx span elem) ],
                        None )) ));
          stmt ~span
            (Expr_stmt
               (expr ~span
                  (Unsafe_expr
                     { stmts = [ write_word 8 w0; write_word 16 w1 ];
                       tail = None })));
          stmt ~span
            (Let
               ( res, Some (rewrite_ty elem),
                 expr ~span (Field (ident ~span slot, "v")) ));
          stmt ~span
            (Expr_stmt
               (expr ~span
                  (Assoc_call
                     ("mem", "forget", [ ident ~span slot ])))) ]
      in
      (pre, ident ~span res)

(* Binding location inside an async state machine. *)
type loc =
  | LSlot of int (* scalar slot *)
  | LChild of int (* 0 = child, 1 = child2 *)
  | LPair of int * int (* two scalar slots *)
  | LStruct of (string * int * ty) list
      (* struct local with scalar fields in slots *)
  | LPlain (* sync context: a plain local *)
  | LGuardAlias
      (* slabob r7e: [let g2 = g] guard alias; the original
         binding owns the unlock, so an alias (the if-let
         Ok extraction binder chain) never double-unlocks *)

type binding = { bname : string; bvty : vty; bloc : loc }

let lookup env name = List.find_opt (fun b -> b.bname = name) env

(* ---- slabob r7f: array [.map] expansion + cross-use
   Mutex tuple field inference helpers ---- *)

(* A pure copy expression may be duplicated or dropped by
   the array-map expansion (the closure parameter used
   zero or several times); anything else must be used
   exactly once, so element side effects and moves happen
   exactly once, in element order. *)
let rec pure_copy_expr (e : expr) =
  match e.edesc with
  | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _
  | Ident _ | None_ctor -> true
  | Field (a, _) -> pure_copy_expr a
  | Index (a, i) -> pure_copy_expr a && pure_copy_expr i
  | Cast (a, _) | Unary (_, a) | Deref a -> pure_copy_expr a
  | Binary (_, a, b) -> pure_copy_expr a && pure_copy_expr b
  | _ -> false

let pattern_binder_names (pat : pattern) =
  let clean n =
    match String.index_opt n '\x00' with
    | Some i -> String.sub n (i + 1) (String.length n - i - 1)
    | None -> n
  in
  match pat.pdesc with
  | PEnum (_, _, names) | PSome names | POk names | PErr names
  | PGenericEnum (_, _, _, names) ->
      List.map clean names
  | PWildcard | PNone -> []

(* Substitute [repl] for free occurrences of [name] in a
   closure body, respecting shadowing binders (inner
   closure parameters, block lets after their initializer,
   match-arm binders, for variables).  Returns the
   rewritten expression and the number of substitutions. *)
let subst_ident name repl (body : expr) : expr * int =
  let uses = ref 0 in
  let rec go shadowed (e : expr) : expr =
    let mk edesc = { e with edesc } in
    match e.edesc with
    | Ident n when n = name && not shadowed ->
        incr uses; repl
    | Ident _ | Int_lit _ | Float_lit _ | String_lit _
    | Bool_lit _ | None_ctor -> e
    | Call (f, args) -> mk (Call (f, List.map (go shadowed) args))
    | Apply (f, args) ->
        mk (Apply (go shadowed f, List.map (go shadowed) args))
    | Generic_call (f, targs, args) ->
        mk (Generic_call (f, targs, List.map (go shadowed) args))
    | Method_call (r, m, args) ->
        mk
          (Method_call
             (go shadowed r, m, List.map (go shadowed) args))
    | Assoc_call (t, m, args) ->
        mk (Assoc_call (t, m, List.map (go shadowed) args))
    | Binary (op, a, b) ->
        mk (Binary (op, go shadowed a, go shadowed b))
    | Unary (op, a) -> mk (Unary (op, go shadowed a))
    | Cast (a, ty) -> mk (Cast (go shadowed a, ty))
    | Ref a -> mk (Ref (go shadowed a))
    | Ref_mut a -> mk (Ref_mut (go shadowed a))
    | Borrow a -> mk (Borrow (go shadowed a))
    | Deref a -> mk (Deref (go shadowed a))
    | Try a -> mk (Try (go shadowed a))
    | Await a -> mk (Await (go shadowed a))
    | Some_ctor a -> mk (Some_ctor (go shadowed a))
    | Ok_ctor a -> mk (Ok_ctor (go shadowed a))
    | Err_ctor a -> mk (Err_ctor (go shadowed a))
    | Array_lit es -> mk (Array_lit (List.map (go shadowed) es))
    | Array_repeat (a, n) -> mk (Array_repeat (go shadowed a, n))
    | Index (a, i) -> mk (Index (go shadowed a, go shadowed i))
    | Field (a, f) -> mk (Field (go shadowed a, f))
    | Struct_lit (n, fields, update) ->
        mk
          (Struct_lit
             ( n,
               List.map (fun (f, fe) -> (f, go shadowed fe)) fields,
               Option.map (go shadowed) update ))
    | Generic_struct_lit (n, targs, fields, update) ->
        mk
          (Generic_struct_lit
             ( n, targs,
               List.map (fun (f, fe) -> (f, go shadowed fe)) fields,
               Option.map (go shadowed) update ))
    | Enum_lit (n, v, fields) ->
        mk
          (Enum_lit
             ( n, v,
               List.map (fun (f, fe) -> (f, go shadowed fe)) fields ))
    | Generic_enum_lit (n, targs, v, fields) ->
        mk
          (Generic_enum_lit
             ( n, targs, v,
               List.map (fun (f, fe) -> (f, go shadowed fe)) fields ))
    | If_expr (c, t, el) ->
        mk
          (If_expr
             ( go shadowed c, go_block shadowed t,
               Option.map (go_block shadowed) el ))
    | Match_expr (s, arms) ->
        mk
          (Match_expr
             ( go shadowed s,
               List.map
                 (fun (arm : match_arm) ->
                    let sh =
                      shadowed
                      || List.mem name (pattern_binder_names arm.pat)
                    in
                    { arm with
                      guard = Option.map (go sh) arm.guard;
                      body = go_block sh arm.body })
                 arms ))
    | Switch_expr (s, cases) ->
        mk
          (Switch_expr
             ( go shadowed s,
               List.map
                 (fun c -> { c with sbody = go_block shadowed c.sbody })
                 cases ))
    | Closure (params, b) ->
        let sh =
          shadowed
          || List.exists (fun p -> p.cpname = name) params
        in
        mk (Closure (params, go sh b))
    | Opt_chain (r, ph, template) ->
        mk (Opt_chain (go shadowed r, ph, go shadowed template))
    | Nullish (a, b) -> mk (Nullish (go shadowed a, go shadowed b))
    | Unsafe_expr b -> mk (Unsafe_expr (go_block shadowed b))
    | Go_spawn (sup, call) -> mk (Go_spawn (sup, go shadowed call))
  and go_block shadowed (b : block) : block =
    let (stmts, sh) =
      List.fold_left
        (fun (acc, sh) (s : stmt) ->
           let (s', sh') = go_stmt sh s in
           (acc @ [ s' ], sh'))
        ([], shadowed) b.stmts
    in
    { stmts; tail = Option.map (go sh) b.tail }
  and go_stmt shadowed (s : stmt) : stmt * bool =
    let mk sdesc = { s with sdesc } in
    match s.sdesc with
    | Let (n, ann, init) ->
        ( mk (Let (n, ann, go shadowed init)),
          shadowed || n = name )
    | Let_const (n, ann, init) ->
        ( mk (Let_const (n, ann, go shadowed init)),
          shadowed || n = name )
    | Place_assign (p, op, v) ->
        ( mk (Place_assign (go shadowed p, op, go shadowed v)),
          shadowed )
    | Nullish_assign (p, v) ->
        ( mk (Nullish_assign (go shadowed p, go shadowed v)),
          shadowed )
    | Return v -> (mk (Return (Option.map (go shadowed) v)), shadowed)
    | Expr_stmt e -> (mk (Expr_stmt (go shadowed e)), shadowed)
    | Defer e -> (mk (Defer (go shadowed e)), shadowed)
    | Block_stmt b -> (mk (Block_stmt (go_block shadowed b)), shadowed)
    | Arena_block b ->
        (mk (Arena_block (go_block shadowed b)), shadowed)
    | While (c, b) ->
        ( mk (While (go shadowed c, go_block shadowed b)), shadowed )
    | For (n, lo, hi, b) ->
        ( mk
            (For
               ( n, go shadowed lo, go shadowed hi,
                 go_block (shadowed || n = name) b )),
          shadowed )
    | For_keys (n, r, b) ->
        ( mk
            (For_keys
               (n, go shadowed r, go_block (shadowed || n = name) b)),
          shadowed )
    | Select_stmt arms ->
        ( mk
            (Select_stmt
               (List.map
                  (fun arm ->
                     let sh =
                       shadowed
                       ||
                       match arm.skind with
                       | Sel_recv (_, names) -> List.mem name names
                       | _ -> false
                     in
                     { arm with selbody = go_block sh arm.selbody })
                  arms)),
          shadowed )
    | Break | Continue | Handle_fails _ | Using_stmt _ ->
        (s, shadowed)
  in
  let body' = go false body in
  (body', !uses)

(* Generic AST walk for the cross-use scan. *)
let rec walk_expr f_expr f_stmt (e : expr) =
  f_expr e;
  let w = walk_expr f_expr f_stmt in
  let wb = walk_block f_expr f_stmt in
  match e.edesc with
  | Call (_, args) | Apply (_, args) -> List.iter w args
  | Generic_call (_, _, args) -> List.iter w args
  | Method_call (r, _, args) -> w r; List.iter w args
  | Assoc_call (_, _, args) -> List.iter w args
  | Binary (_, a, b) -> w a; w b
  | Unary (_, a) | Cast (a, _) | Ref a | Ref_mut a | Borrow a
  | Deref a | Try a | Await a | Some_ctor a | Ok_ctor a
  | Err_ctor a -> w a
  | Array_lit es -> List.iter w es
  | Array_repeat (a, _) -> w a
  | Index (a, i) -> w a; w i
  | Field (a, _) -> w a
  | Struct_lit (_, fields, update) ->
      List.iter (fun (_, fe) -> w fe) fields;
      Option.iter w update
  | Generic_struct_lit (_, _, fields, update) ->
      List.iter (fun (_, fe) -> w fe) fields;
      Option.iter w update
  | Enum_lit (_, _, fields) | Generic_enum_lit (_, _, _, fields) ->
      List.iter (fun (_, fe) -> w fe) fields
  | If_expr (c, t, el) -> w c; wb t; Option.iter wb el
  | Match_expr (s, arms) ->
      w s;
      List.iter
        (fun (arm : match_arm) ->
           Option.iter w arm.guard; wb arm.body)
        arms
  | Switch_expr (s, cases) ->
      w s; List.iter (fun c -> wb c.sbody) cases
  | Closure (_, b) -> w b
  | Opt_chain (r, _, template) -> w r; w template
  | Nullish (a, b) -> w a; w b
  | Unsafe_expr b -> wb b
  | Go_spawn (_, call) -> w call
  | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _
  | Ident _ | None_ctor -> ()

and walk_block f_expr f_stmt (b : block) =
  List.iter (walk_stmt f_expr f_stmt) b.stmts;
  Option.iter (walk_expr f_expr f_stmt) b.tail

and walk_stmt f_expr f_stmt (s : stmt) =
  f_stmt s;
  let w = walk_expr f_expr f_stmt in
  let wb = walk_block f_expr f_stmt in
  match s.sdesc with
  | Let (_, _, e) | Let_const (_, _, e) | Expr_stmt e | Defer e ->
      w e
  | Place_assign (p, _, v) -> w p; w v
  | Nullish_assign (p, v) -> w p; w v
  | Return v -> Option.iter w v
  | Block_stmt b | Arena_block b -> wb b
  | While (c, b) -> w c; wb b
  | For (_, lo, hi, b) -> w lo; w hi; wb b
  | For_keys (_, r, b) -> w r; wb b
  | Select_stmt arms ->
      List.iter
        (fun arm ->
           (match arm.skind with
            | Sel_recv (e, _) -> w e
            | Sel_send (a, b) -> w a; w b
            | Sel_default | Sel_timeout _ -> ());
           wb arm.selbody)
        arms
  | Break | Continue | Handle_fails _ | Using_stmt _ -> ()

(* Light type inference for cross-use hint values and
   tuple field classification.  [None] is "not inferable
   here" (the [VOther i64] placeholder convention); it
   never guesses a concrete type. *)
let rec infer_ty ctx env (e : expr) : ty option =
  let known = function
    | Some ty when ty <> i64_ty -> Some ty
    | _ -> None
  in
  match e.edesc with
  | Int_lit (_, Some p) -> Some (Prim p)
  | Int_lit _ -> Some i64_ty
  | Float_lit (_, suf) ->
      Some (Prim (Option.value suf ~default:Sa_types.F64))
  | String_lit _ -> Some (Prim Sa_types.Ptr)
  | Bool_lit _ -> Some bool_ty
  | Ident name -> (
      match lookup env name with
      | Some b -> (
          match b.bvty with
          | VOther ty when ty = i64_ty -> None
          | v -> Some (ty_of_vty v))
      | None -> None)
  | Call ("__str_slice", base :: _) -> (
      match infer_ty ctx env base with
      | Some (Vec_ty e) -> Some (Slice_ty e)
      | Some (Array_ty (e, _)) -> Some (Slice_ty e)
      | Some (Slice_ty e) -> Some (Slice_ty e)
      | Some (Ref_ty (Vec_ty e)) | Some (Mut_ref_ty (Vec_ty e))
      | Some (Ref_ty (Array_ty (e, _)))
      | Some (Mut_ref_ty (Array_ty (e, _)))
      | Some (Ref_ty (Slice_ty e)) | Some (Mut_ref_ty (Slice_ty e)) ->
          Some (Slice_ty e)
      | Some (Prim Sa_types.Ptr) -> Some (Slice_ty (Prim Sa_types.U8))
      | _ -> None)
  | Call (name, _) -> (
      match Hashtbl.find_opt ctx.fns name with
      | Some info -> (
          match info.sync_ret with
          | VOther ty when ty = i64_ty -> None
          | v -> Some (ty_of_vty v))
      | None -> None)
  | Assoc_call ("String", ("new" | "from" | "with_capacity"), _) ->
      (* slabob r8c GHA fix round 2: [String::from(..)] is a
         String like [String::new()]; without this a tuple
         literal [(String::from(..), 40)] inferred no tuple
         type and [Box::new] fell back to an array reading
         that expected the [40] to be a string. *)
      Some (Prim Sa_types.Ptr)
  | Assoc_call ("Box", "new", [ a ]) ->
      Option.map (fun t -> Box_ty t) (infer_ty ctx env a)
  | Assoc_call (("Rc" | "Arc" as k), "new", [ a ]) ->
      Option.map
        (fun t -> Rc_ty ((if k = "Arc" then Arc else Rc), t))
        (infer_ty ctx env a)
  | Assoc_call (tname, "new", [ _ ])
    when atomic_prim_of_name tname <> None ->
      Some (Struct_ty tname)
  | Assoc_call
      ( "Ordering",
        ("Relaxed" | "Acquire" | "Release" | "AcqRel" | "SeqCst"),
        [] ) ->
      Some (Prim Sa_types.U64)
  | Assoc_call ("Mutex", "new", [ a ]) ->
      Option.map
        (fun t -> Generic_ty ("Mutex", [ t ]))
        (infer_ty ctx env a)
  | Assoc_call (tname, ("new" | "with_capacity"), _) -> (
      (* slabob r9j: builtin container turbofish
         ([Vec::<u8>::new()], bob render.rt:5394) names
         its element type in the encoded qualifier. *)
      match builtin_turbofish_ty tname with
      | Some (_, ty) -> Some ty
      | None -> None)
  | Assoc_call _ -> None
  | Struct_lit (name, _, _) -> Some (Struct_ty name)
  | Enum_lit (name, _, _) -> Some (Enum_ty name)
  | Generic_struct_lit (name, targs, _, _) ->
      Some (Generic_ty (name, targs))
  | Generic_enum_lit (name, targs, _, _) ->
      Some (Generic_ty (name, targs))
  | Cast (_, ty) -> Some ty
  | Binary ((Eq | Ne | Lt | Le | Gt | Ge | And | Or), _, _) ->
      Some bool_ty
  | Binary (_, a, b) -> (
      match known (infer_ty ctx env a) with
      | Some _ as t -> t
      | None -> infer_ty ctx env b)
  | Unary (Not, _) -> Some bool_ty
  | Unary (_, a) -> infer_ty ctx env a
  | Ref a | Ref_mut a
    when (match a.edesc with
          | Call ("__str_slice", _) -> true
          | _ -> false) ->
      (* slabob r8c GHA fix round 2: [&stat[..16]] is the
         slice value itself (the parser desugar already
         yields the borrow pair), not a borrow of a slice. *)
      infer_ty ctx env a
  | Ref a -> Option.map (fun t -> Ref_ty t) (infer_ty ctx env a)
  | Ref_mut a ->
      Option.map (fun t -> Mut_ref_ty t) (infer_ty ctx env a)
  | Borrow a -> infer_ty ctx env a
  | Deref a -> (
      match infer_ty ctx env a with
      | Some (Ref_ty t | Mut_ref_ty t | Box_ty t | Rc_ty (_, t)
             | Refcell_ty t) -> Some t
      | Some (Struct_ty name)
        when String.length name > 10
             && String.sub name 0 10 = "__BtGuard_" -> (
          match List.assoc_opt name !mutex_elem_registry with
          | Some elem -> Some elem
          | None -> None)
      | _ -> None)
  | Some_ctor a ->
      Option.map
        (fun t -> Generic_ty ("Option", [ t ]))
        (known (infer_ty ctx env a))
  | Ok_ctor a ->
      Option.map
        (fun t -> Generic_ty ("Result", [ t; i64_ty ]))
        (known (infer_ty ctx env a))
  | Err_ctor a ->
      Option.map
        (fun t -> Generic_ty ("Result", [ i64_ty; t ]))
        (known (infer_ty ctx env a))
  | Array_lit elems -> (
      let tys = List.map (infer_ty ctx env) elems in
      if List.exists (fun t -> t = None) tys then None
      else
        let tys = List.map Option.get tys in
        match tys with
        | [] -> None
        | t :: rest when List.for_all (fun u -> u = t) rest ->
            Some (Array_ty (t, List.length tys))
        | _ -> Some (Generic_ty ("__SlaTuple", tys)))
  | Array_repeat (a, n) ->
      Option.map (fun t -> Array_ty (t, n)) (infer_ty ctx env a)
  | Index (a, i) -> (
      match (infer_ty ctx env a, i.edesc) with
      | Some (Vec_ty elem | Array_ty (elem, _) | Slice_ty elem), _
        -> Some elem
      | Some (Ref_ty t | Mut_ref_ty t), _ ->
          (match t with
           | Vec_ty elem | Array_ty (elem, _) | Slice_ty elem ->
               Some elem
           | Generic_ty ("__SlaTuple", tys) -> (
               match i.edesc with
               | Int_lit (lex, _) -> (
                   match int_of_string_opt lex with
                   | Some n -> List.nth_opt tys n
                   | None -> None)
               | _ -> None)
           | _ -> None)
      | Some (Generic_ty ("__SlaTuple", tys)), Int_lit (lex, _) -> (
          match int_of_string_opt lex with
          | Some n -> List.nth_opt tys n
          | None -> None)
      | Some (Struct_ty name), Int_lit (lex, _)
        when List.mem_assoc name !pair_structs ->
          List.assoc_opt lex (List.assoc name !pair_structs)
      | _ -> None)
  | Field (a, fname) -> (
      match infer_ty ctx env a with
      | Some (Generic_ty ("__SlaTuple", tys)) -> (
          match int_of_string_opt fname with
          | Some n -> List.nth_opt tys n
          | None -> None)
      | Some (Struct_ty name)
        when List.mem_assoc name !pair_structs ->
          List.assoc_opt fname (List.assoc name !pair_structs)
      | Some (Struct_ty name) -> (
          match Hashtbl.find_opt ctx.structs name with
          | Some fields -> List.assoc_opt fname fields
          | None -> None)
      | Some (Array_ty (elem, _)) ->
          if
            String.length fname > 0
            && String.for_all
                 (fun c -> c >= '0' && c <= '9')
                 fname
          then Some elem
          else None
      | Some (Ref_ty t | Mut_ref_ty t | Box_ty t | Rc_ty (_, t)) ->
          (match t with
           | Struct_ty name -> (
               match Hashtbl.find_opt ctx.structs name with
               | Some fields -> List.assoc_opt fname fields
               | None -> None)
           | Generic_ty ("__SlaTuple", tys) -> (
               match int_of_string_opt fname with
               | Some n -> List.nth_opt tys n
               | None -> None)
           | _ -> None)
      | _ -> None)
  | Method_call (recv, mname, _) -> (
      match mname with
      | "clone" -> infer_ty ctx env recv
      | "len" -> Some (Prim Sa_types.U64)
      | "is_empty" | "is_ok" | "is_err" | "is_some" | "is_none" ->
          Some bool_ty
      | "into_inner" -> (
          match infer_ty ctx env recv with
          | Some (Generic_ty ("Mutex", [ elem ])) -> Some elem
          | Some (Struct_ty name)
            when String.length name > 10
                 && String.sub name 0 10 = "__BtMutex_" ->
              List.assoc_opt name !mutex_elem_registry
          | _ -> None)
      | "lock" | "try_lock" -> (
          match infer_ty ctx env recv with
          | Some (Generic_ty ("Mutex", [ elem ])) ->
              Some (Struct_ty (guard_struct_name elem))
          | _ -> None)
      | "split_at_mut" -> (
          match infer_ty ctx env recv with
          | Some
              ( Slice_ty elem | Vec_ty elem | Array_ty (elem, _)
              | Mut_ref_ty (Slice_ty elem)
              | Ref_ty (Slice_ty elem) ) ->
              let half = Mut_ref_ty (Slice_ty elem) in
              Some (Generic_ty ("__SlaTuple", [ half; half ]))
          | _ -> None)
      | "split_at" -> (
          match infer_ty ctx env recv with
          | Some
              ( Slice_ty elem | Vec_ty elem | Array_ty (elem, _)
              | Mut_ref_ty (Slice_ty elem)
              | Ref_ty (Slice_ty elem) ) ->
              let half = Ref_ty (Slice_ty elem) in
              Some (Generic_ty ("__SlaTuple", [ half; half ]))
          | _ -> None)
      | _ -> (
          match infer_ty ctx env recv with
          | Some (Struct_ty tname | Enum_ty tname) -> (
              match Hashtbl.find_opt ctx.methods (tname, mname) with
              | Some info -> (
                  match info.sync_ret with
                  | VOther ty when ty = i64_ty -> None
                  | v -> Some (ty_of_vty v))
              | None -> None)
          | Some (Vec_ty elem) when mname = "pop" ->
              Some (Generic_ty ("Option", [ elem ]))
          | Some
              ( Vec_ty elem | Slice_ty elem | Array_ty (elem, _)
              | Ref_ty (Vec_ty elem) | Mut_ref_ty (Vec_ty elem)
              | Ref_ty (Slice_ty elem) | Mut_ref_ty (Slice_ty elem) )
            when mname = "at" || mname = "first" || mname = "last" ->
              (* slabob r9r: [px.at(i).map(..)] (bob mesh.rt:39)
                 -- the array-map expansion needs the element
                 shape of a borrowed container element. *)
              Some (Ref_ty elem)
          | Some
              ( Vec_ty elem | Slice_ty elem | Array_ty (elem, _)
              | Ref_ty (Vec_ty elem) | Mut_ref_ty (Vec_ty elem)
              | Ref_ty (Slice_ty elem) | Mut_ref_ty (Slice_ty elem) )
            when mname = "at_mut" ->
              Some (Mut_ref_ty elem)
          | Some (Generic_ty ("Option", [ elem ]))
            when mname = "unwrap" -> Some elem
          | Some (Generic_ty ("Result", [ ok; _ ]))
            when mname = "unwrap" -> Some ok
          | _ -> None))
  | If_expr (_, t, el) -> (
      let tail_ty b =
        match b.tail with
        | Some x -> infer_ty ctx env x
        | None -> None
      in
      match known (tail_ty t) with
      | Some _ as ty -> ty
      | None -> (
          match el with Some b -> tail_ty b | None -> None))
  | _ -> None

(* Cross-use-site hints for a let-bound Mutex construction:
   scan the rest of the enclosing block for guards taken
   from [name] (or [name[i]]) and for assignments / pushes
   through those guards ([job.3 = split(..)],
   [g.1.push(x)], [*g = v] for a direct element).  The
   hint type comes from [infer_ty] on the assigned value;
   conflicting hints for one field reject loudly. *)
let mutex_field_hints ctx env name rest =
  let guards = ref [] in
  let is_mutex_place (e : expr) =
    match e.edesc with
    | Ident n -> n = name
    | Index ({ edesc = Ident n; _ }, _) -> n = name
    | _ -> false
  in
  let collect_guard (s : stmt) =
    match s.sdesc with
    | Let (g, _, init) | Let_const (g, _, init) -> (
        match init.edesc with
        | Method_call (recv, "lock", []) when is_mutex_place recv ->
            guards := g :: !guards
        | Ident src when List.mem src !guards ->
            guards := g :: !guards
        | _ -> ())
    | _ -> ()
  in
  List.iter (walk_stmt (fun _ -> ()) collect_guard) rest;
  (* Annotated locals later in the block help [infer_ty]
     on hint values; they never shadow the outer env. *)
  let extra_env = ref [] in
  let collect_ann (s : stmt) =
    match s.sdesc with
    | Let (n, Some ty, _) | Let_const (n, Some ty, _)
      when lookup env n = None
           && not (List.exists (fun b -> b.bname = n) !extra_env) ->
        extra_env :=
          { bname = n; bvty = vty_of_ty ty; bloc = LPlain }
          :: !extra_env
    | _ -> ()
  in
  List.iter (walk_stmt (fun _ -> ()) collect_ann) rest;
  let env = !extra_env @ env in
  let hints = ref [] in
  let add_hint span idx ty =
    match List.assoc_opt idx !hints with
    | Some old when old <> ty ->
        err span
          "conflicting cross-use types for a Mutex tuple \
           field in the async subset (annotate the Mutex \
           element type)"
    | Some _ -> ()
    | None -> hints := (idx, ty) :: !hints
  in
  let numeric_field fname =
    if
      String.length fname > 0
      && String.for_all (fun c -> c >= '0' && c <= '9') fname
    then int_of_string_opt fname
    else None
  in
  (* [g.1] desugars to an index in the parser, so both
     place shapes name a tuple field. *)
  let guard_field (e : expr) =
    match e.edesc with
    | Field ({ edesc = Ident g; _ }, fname)
      when List.mem g !guards -> numeric_field fname
    | Index ({ edesc = Ident g; _ }, { edesc = Int_lit (lex, _); _ })
      when List.mem g !guards -> int_of_string_opt lex
    | _ -> None
  in
  let scan_expr (e : expr) =
    match e.edesc with
    | Method_call (recv, "push", [ x ]) -> (
        let idx =
          match guard_field recv with
          | Some _ as idx -> idx
          | None -> (
              match recv.edesc with
              | Deref { edesc = Ident g; _ }
                when List.mem g !guards -> Some 0
              | _ -> None)
        in
        match (idx, infer_ty ctx env x) with
        | Some idx, Some ty -> add_hint e.espan idx (Vec_ty ty)
        | _ -> ())
    | _ -> ()
  in
  let scan_stmt (s : stmt) =
    match s.sdesc with
    | Place_assign (place, None, value) -> (
        match place.edesc with
        | Field _ | Index _ -> (
            match (guard_field place, infer_ty ctx env value) with
            | Some idx, Some ty -> add_hint s.sspan idx ty
            | _ -> ())
        | Deref { edesc = Ident g; _ }
          when List.mem g !guards -> (
            match infer_ty ctx env value with
            | Some ty -> add_hint s.sspan 0 ty
            | None -> ())
        | _ -> ())
    | _ -> ()
  in
  List.iter (walk_stmt scan_expr scan_stmt) rest;
  !hints

(* slabob r8c GHA fix round 3: cross-use element hint for a
   let-bound [Mutex::new((..))] passed to a function whose
   parameter is [&Mutex<Film>] (bob's film shape): the
   parameter's element type (alias expanded) fixes the
   construction element, so the inferred tuple fields
   ([3] as i64, [Ok(..)] err as i64) do not name a different
   mutex struct than the parameter.  Conflicting hints
   reject loudly like the field hints. *)
let mutex_elem_hint ctx name rest : ty option =
  let hint = ref None in
  let rec find_mutex = function
    | Generic_ty ("Mutex", [ elem ]) -> Some elem
    | Rc_ty (_, t) | Box_ty t | Vec_ty t | Ref_ty t
    | Mut_ref_ty t | Slice_ty t | Array_ty (t, _) ->
        find_mutex t
    | Generic_ty (_, args) -> List.find_map find_mutex args
    | Struct_ty n | Enum_ty n -> (
        match expand_alias_ty n [] with
        | Some rhs -> find_mutex rhs
        | None -> None)
    | _ -> None
  in
  let expand_elem elem =
    match elem with
    | Struct_ty n -> (
        match expand_alias_ty n [] with
        | Some rhs -> rhs
        | None -> elem)
    | Generic_ty (n, args) -> (
        match expand_alias_ty n args with
        | Some rhs -> rhs
        | None -> elem)
    | _ -> elem
  in
  let is_name_arg (e : expr) =
    match e.edesc with
    | Ident n -> n = name
    | Ref { edesc = Ident n; _ }
    | Ref_mut { edesc = Ident n; _ }
    | Borrow { edesc = Ident n; _ } ->
        n = name
    | _ -> false
  in
  let scan_expr (e : expr) =
    match e.edesc with
    | Call (fname, args) -> (
        match Hashtbl.find_opt ctx.fn_sigs fname with
        | Some (params, _, _, _) ->
            List.iteri
              (fun i arg ->
                 if is_name_arg arg then
                   match List.nth_opt params i with
                   | Some p -> (
                       match find_mutex p.pty with
                       | Some elem ->
                           let elem = expand_elem elem in
                           (match !hint with
                            | Some old when old <> elem ->
                                err e.espan
                                  "conflicting cross-use \
                                   Mutex element types in \
                                   the async subset \
                                   (annotate the Mutex \
                                   element type)"
                            | Some _ -> ()
                            | None -> hint := Some elem)
                       | None -> ())
                   | None -> ())
              args
        | None -> ())
    | _ -> ()
  in
  List.iter (walk_stmt scan_expr (fun _ -> ())) rest;
  !hint

(* Is this initializer a Mutex construction whose tuple
   fields may need cross-use hints? *)
let mutex_hint_shape (e : expr) =
  match e.edesc with
  | Assoc_call ("Mutex", "new", [ _ ]) -> true
  | Method_call
      ( { edesc = Array_lit _; _ }, "map",
        [ { edesc =
              Closure
                ( [ p ],
                  { edesc =
                      Assoc_call
                        ("Mutex", "new", [ { edesc = Ident n; _ } ]);
                    _ } );
            _ } ] ) ->
      n = p.cpname
  | _ -> false

let child_field_name = function 0 -> "child" | _ -> "child2"

(* Read a binding as an expression.  [in_async] reads go
   through the state struct [st]. *)
let read_binding span b =
  match b.bloc with
  | LPlain | LGuardAlias -> ident ~span b.bname
  | LSlot i ->
      let ty =
        match b.bvty with
        | VScalar ty -> ty
        | VOther (Rc_ty _ | Box_ty _ | Refcell_ty _ as ty) -> ty
        | _ -> i64_ty
      in
      of_i64 span ty (expr ~span (Field (ident ~span "st", slot_name i)))
  | LChild c ->
      expr ~span
        (Index
           ( expr ~span (Field (ident ~span "st", child_field_name c)),
             int_lit ~span 0 ))
  | LStruct fields ->
      let sname =
        match b.bvty with VOther (Struct_ty n) -> n | _ -> "__SlaPair"
      in
      expr ~span
        (Struct_lit
           ( sname,
             List.map
               (fun (fname, i, fty) ->
                  ( fname,
                    of_i64 span fty
                      (expr ~span
                         (Field (ident ~span "st", slot_name i))) ))
               fields,
             None ))
  | LPair (i, j) ->
      let f1, f2 =
        match b.bvty with
        | VEither -> ("side", "value")
        | VDyn _ -> ("tag", "data")
        | _ -> ("left", "right")
      in
      let sname =
        match b.bvty with
        | VEither -> "__SlaEither"
        | VDyn t -> "__BtDyn_" ^ t
        | _ -> "__SlaPair"
      in
      expr ~span
        (Struct_lit
           ( sname,
             [ (f1, expr ~span (Field (ident ~span "st", slot_name i)));
               (f2, expr ~span (Field (ident ~span "st", slot_name j))) ],
             None ))

(* Extract a completed future's result.  [fut] is an expression
   denoting the future value (a place or a plain local). *)
let extract span elem fut =
  match elem with
  | Struct_ty "__SlaPair" ->
      expr ~span
        (Struct_lit
           ( "__SlaPair",
             [ ("left", expr ~span (Field (fut, "value")));
               ( "right",
                 expr ~span (Field (fut, slot_name 0)) ) ],
             None ))
  | Struct_ty "__SlaEither" ->
      expr ~span
        (Struct_lit
           ( "__SlaEither",
             [ ("side", expr ~span (Field (fut, slot_name 0)));
               ("value", expr ~span (Field (fut, "value"))) ],
             None ))
  | ty -> of_i64 span ty (expr ~span (Field (fut, "value")))

let elem_of_vty span = function
  | VFut elem -> elem
  | _ -> err span "await of a non-future value"

(* Async state-machine builder state (one per async fn). *)
type terminator =
  | TJump of int
  | TReturn of expr
  | TAwait of int * stmt list * int
      (* child slot, bind statements reading [__ba_c], cont *)
  | TBranch of expr * int * int

type segment = {
  sid : int;
  mutable sstmts : stmt list;
  mutable term : terminator;
}

type astate = {
  actx : ctx;
  afname : string;
  aret : ty;
  mutable next_slot : int;
  child_used : bool array;
  mutable segments : segment list;
  mutable seg_counter : int;
  (* BT: owned handle slots (Rc/Arc/Weak/Box params and
     locals) dropped when the async fn completes. *)
  mutable owned : (int * ty) list;
}

(* BT: drop the owned handle in slot [i] (guarded: a slot
   never written is 0).  The if-block scope exit runs the
   BF drop elaboration exactly once. *)
let drop_slot_stmts span (i, ty) =
  let slot = expr ~span (Field (ident ~span "st", slot_name i)) in
  [ stmt ~span
      (Expr_stmt
         (expr ~span
            (If_expr
               ( expr ~span (Binary (Ne, slot, int_lit ~span 0)),
                 { stmts =
                     [ stmt ~span
                         (Let
                            ( "__bt_drop", Some ty,
                              expr ~span (Cast (slot, ty)) ));
                       stmt ~span
                         (Place_assign (slot, None, int_lit ~span 0)) ];
                   tail = None },
                 None )))) ]

let drop_owned_stmts span ast except_slots =
  List.concat_map
    (fun (i, ty) ->
       if List.mem i except_slots then [] else drop_slot_stmts span (i, ty))
    ast.owned

type mode = Sync | Async of astate

let alloc_slot ast span =
  if ast.next_slot >= n_slots then
    err span
      "async function needs more than 16 scalar state slots \
       (too many parameters/locals live across await)";
  let i = ast.next_slot in
  ast.next_slot <- i + 1;
  i

let alloc_child ast span =
  if not ast.child_used.(0) then begin
    ast.child_used.(0) <- true; 0
  end else if not ast.child_used.(1) then begin
    ast.child_used.(1) <- true; 1
  end else
    err span
      "async function holds more than 2 child futures at once \
       (not in the async subset)"

let is_place e =
  match e.edesc with
  | Ident _ | Field _ | Index _ -> true
  | _ -> false

(* BE: blocking sleep statement for [thread_sleep] /
   [thread::sleep]; [ms] is the rewritten millisecond value
   ([Duration::from_millis] rewrites to a plain u64 count). *)
let sleep_stmt span ms =
  stmt ~span
    (Expr_stmt
       (expr ~span
          (Call
             ( "sa_time_sleep_ms",
               [ expr ~span (Cast (ms, Prim Sa_types.U64)) ] ))))

(* fix7-c (RattleDemos 90/91): unsizing coercion to a
   [dyn Trait] / [impl Trait] fat pointer at call and let
   sites.  The parser desugars both [dyn Trait] and
   [impl Trait] to the generated [__BtDyn_<Trait>] struct,
   and the BT dispatch fns expect [data] to hold the base
   of an inner [Rc<Concrete>] (see the [Rc<dyn T>]
   construction in [rw_stmts_plain]); previously only
   [let o: Rc<dyn T> = Rc::new(Concrete)] built that fat
   pointer, so [&Concrete] against a [&dyn Trait]
   parameter and [Concrete] against an [impl Trait]
   parameter reached lowering as a plain type mismatch.
   [dyn_coerce_payload] builds the same fat pointer from a
   rewritten concrete struct payload.  It returns [None]
   when the payload already is a fat pointer (forwarding
   a [&dyn T] / [Rc<dyn T>] value keeps its existing
   path, ownership included) or when its type is unknown
   here (lowering then rejects loudly as before); a known
   concrete type with no trait impl, and non-struct
   concrete types, reject loudly here instead of silently
   mismatching.  A borrowed coercion ([&dyn Trait] from
   [&Concrete]) heap-copies the concrete value behind the
   inner Rc, so writes through the trait object do not
   alias the original place: that downgrade warns.  A
   by-value coercion ([impl Trait]) moves the value into
   the inner Rc and dispatches through the vtable, which
   is the full semantics for the method shapes the BT
   dispatch supports. *)
let dyn_coerce_payload ctx span trait payload payload_vty ~borrowed :
    expr option =
  match payload_vty with
  | VDyn _ -> None
  | VOther (Rc_ty (_, elem)) when is_dyn_struct elem -> None
  | VOther (Box_ty elem) when is_dyn_struct elem -> None
  | VOther (Struct_ty concrete)
    when not (is_dyn_struct (Struct_ty concrete)) ->
      let tag =
        match Hashtbl.find_opt ctx.dyn_tags (trait, concrete) with
        | Some tag -> tag
        | None ->
            err span
              (Printf.sprintf
                 "no impl %s for %s (dyn/impl Trait coercion                   needs a declared trait and impl)"
                 trait concrete)
      in
      if not (List.mem trait ctx.bt_dyn_used) then
        ctx.bt_dyn_used <- trait :: ctx.bt_dyn_used;
      if borrowed then
        Sla_error.warn span
          (Printf.sprintf
             "&dyn %s argument heap-copies the %s value               behind the trait object (downgrade: writes               through the trait object do not alias the               original place)"
             trait concrete);
      Some
        (expr ~span
           (Struct_lit
              ( "__BtDyn_" ^ trait,
                [ ("tag", int_lit ~span tag);
                  ( "data",
                    expr ~span
                      (Cast
                         ( expr ~span
                             (Assoc_call
                                ( "Rc", "into_raw",
                                  [ expr ~span
                                      (Assoc_call
                                         ("Rc", "new", [ payload ])) ] )),
                           i64_ty )) ) ],
                None )))
  | VOther (Enum_ty _ | Generic_ty _) | VScalar _ ->
      err span
        (Printf.sprintf
           "dyn/impl Trait coercion to dyn %s from a             non-struct concrete value is not in the async             subset (concrete struct payloads only)"
           trait)
  | _ -> None

let rec rw_expr ctx mode env ~allow_await (e : expr) :
    stmt list * expr * vty =
  let span = e.espan in
  let rw = rw_expr ctx mode env ~allow_await in
  let rw_noawait = rw_expr ctx mode env ~allow_await:false in
  let rw_list es =
    let (pre, es', vtys) =
      List.fold_left
        (fun (pre, es', vtys) e ->
           let (p, e', v) = rw e in
           (pre @ p, es' @ [ e' ], vtys @ [ v ]))
        ([], [], []) es
    in
    (pre, es', vtys)
  in
  match e.edesc with
  | Int_lit (_, Some p) -> ([], e, VScalar (Prim p))
  | Int_lit _ -> ([], e, VScalar i64_ty)
  | Float_lit (_, suf) ->
      ([], e, VScalar (Prim (Option.value suf ~default:Sa_types.F64)))
  | String_lit _ -> ([], e, VScalar (Prim Sa_types.Ptr))
  | Bool_lit _ -> ([], e, VScalar bool_ty)
  | Ident name -> (
      match lookup env name with
      | Some b -> ([], read_binding span b, b.bvty)
      | None -> ([], e, VOther i64_ty))
  | Await inner ->
      if not allow_await then
        err span
          "await in this position is not in the async subset \
           (await a future in statement position)";
      let (pre, inner', v) = rw_noawait inner in
      let elem = elem_of_vty span v in
      (* Sync block-on: poll until ready, then extract. *)
      let fname = fresh ctx "f" in
      let poll_call =
        expr ~span
          (Call ("__sla_fut_poll", [ expr ~span (Borrow (ident ~span fname)) ]))
      in
      let pre =
        pre
        @ [ stmt ~span (Let (fname, Some fut_struct_ty, inner'));
            stmt ~span
              (While
                 ( expr ~span (Unary (Not, poll_call)),
                   { stmts = []; tail = None } )) ]
      in
      (pre, extract span elem (ident ~span fname),
       (match elem with
        | Struct_ty "__SlaPair" -> VPair
        | Struct_ty "__SlaEither" -> VEither
        | ty -> VScalar ty))
  | Go_spawn (supervised, call) ->
      rw_go_spawn ctx mode env span supervised call
  | Call (name, args) -> (
      let user_defined = Hashtbl.mem ctx.fns name in
      match (name, args) with
      | ("monitor", [ h ]) when not user_defined ->
          let (pre, h', hv) = rw h in
          (match hv with
           | VGoHandle -> ()
           | _ ->
               err span
                 "monitor takes a go task handle in the \
                  go/Chan subset");
          ctx.go_chan_used <- true;
          let elem =
            Generic_ty
              ("__SlaTuple", [ Prim Sa_types.U64; Prim Sa_types.I32 ])
          in
          ignore (register_chan_payload ctx span elem);
          let chname = fresh ctx "monchan" in
          let spawn_call =
            expr ~span
              (Call
                 ( "__sla_monitor_worker",
                   [ h'; ident ~span chname ] ))
          in
          let (pre2, _handle, _) =
            rw_go_spawn ctx mode env span false spawn_call
          in
          ( pre
            @ [ stmt ~span
                  (Let
                     ( chname, Some (Prim Sa_types.U64),
                       expr ~span
                         (Call
                            ( "__sla_chan_make",
                              [ int_lit ~span 1 ] )) )) ]
            @ pre2,
            ident ~span chname, VChan elem )
      | ("monitor", _) when not user_defined ->
          err span "monitor takes one go task handle"
      | ("sched_block_on_timeout", [ fut; ms ]) when not user_defined ->
          let (pre, fut', fv) = rw fut in
          let elem = elem_of_vty span fv in
          let (pre2, ms', _) = rw ms in
          ctx.go_chan_used <- true;
          let fname = fresh ctx "f" in
          let deadline = fresh ctx "deadline" in
          let poll_call =
            expr ~span
              (Call
                 ("__sla_fut_poll", [ expr ~span (Borrow (ident ~span fname)) ]))
          in
          let pre =
            pre @ pre2
            @ [ stmt ~span (Let (fname, Some fut_struct_ty, fut'));
                stmt ~span
                  (Let
                     ( deadline, Some i64_ty,
                       expr ~span
                         (Binary
                            ( Add,
                              expr ~span
                                (Cast
                                   ( expr ~span
                                       (Call
                                          ("sa_time_instant_ns", [])),
                                     i64_ty )),
                              expr ~span
                                (Binary
                                   ( Mul,
                                     expr ~span (Cast (ms', i64_ty)),
                                     int_lit ~span 1000000 )) )) ));
                stmt ~span
                  (While
                     ( expr ~span (Unary (Not, poll_call)),
                       { stmts =
                           [ stmt ~span
                               (Expr_stmt
                                  (expr ~span
                                     (If_expr
                                        ( expr ~span
                                            (Binary
                                               ( Gt,
                                                 expr ~span
                                                   (Cast
                                                      ( expr ~span
                                                          (Call
                                                             ( "sa_time_instant_ns",
                                                               [] )),
                                                        i64_ty )),
                                                 ident ~span deadline )),
                                          { stmts =
                                              [ stmt ~span
                                                  (Expr_stmt
                                                     (expr ~span
                                                        (Call
                                                           ( "panic",
                                                             [ int_lit
                                                                 ~span
                                                                 9405 ] )))) ];
                                            tail = None },
                                          None ))));
                             stmt ~span
                               (Expr_stmt
                                  (expr ~span
                                     (Call
                                        ( "sa_task_sleep_ns",
                                          [ int_lit ~span 100000 ] )))) ];
                         tail = None } )) ]
          in
          ( pre, extract span elem (ident ~span fname),
            (match elem with
             | Struct_ty "__SlaPair" -> VPair
             | Struct_ty "__SlaEither" -> VEither
             | ty -> VScalar ty) )
      | ("sched_block_on_timeout", _) when not user_defined ->
          err span
            "sched_block_on_timeout takes a future and a \
             millisecond budget"
      | ("done_new", []) when not user_defined ->
          ctx.go_chan_used <- true;
          ignore
            (register_chan_payload ctx span (Prim Sa_types.U64));
          ( [],
            expr ~span
              (Call ("__sla_chan_make", [ int_lit ~span 1 ])),
            VChan (Prim Sa_types.U64) )
      | ("done_signal", [ ch ]) when not user_defined ->
          let (pre, ch', cv) = rw ch in
          (match cv with
           | VChan _ -> ()
           | _ -> err span "done_signal takes a done channel");
          ctx.go_chan_used <- true;
          ( pre,
            expr ~span (Call ("__sla_chan_close_quiet", [ ch' ])),
            VScalar (Prim Sa_types.Void) )
      | ("is_done", [ ch ]) when not user_defined ->
          let (pre, ch', cv) = rw ch in
          (match cv with
           | VChan _ -> ()
           | _ -> err span "is_done takes a done channel");
          ctx.go_chan_used <- true;
          ( pre,
            expr ~span
              (Field
                 ( expr ~span (Call ("__sla_chan_try_recv", [ ch' ])),
                   "ready" )),
            VScalar bool_ty )
      | ("panic", [ arg ])
        when ctx.supervised_used && not user_defined ->
          (* Z2 supervised trap: [panic(code)] /
             [panic("msg")] becomes the two-argument
             trap-or-panic form.  Lowering calls
             [__sla_trap_or_panic], which records the trap
             in the supervised task armed in TLS and exits
             the thread, or panics exactly as before when no
             supervised task is armed (main thread, plain
             [go] worker).  The call keeps the name [panic]
             so never-returning detection is unchanged. *)
          let (pre, arg', _) = rw arg in
          let (code, msg) =
            match arg.edesc with
            | String_lit _ -> (int_lit ~span 101, arg')
            | _ ->
                ( arg',
                  expr ~span (String_lit "") )
          in
          ( pre,
            expr ~span (Call ("panic", [ code; msg ])),
            VOther i64_ty )
      | ("sa_task_trap_info", [ h; a_code; a_ptr; a_len ]) ->
          (* Z2: supervised trap readback (original
             [sa_task_trap_info(handle, &code, &msg_ptr,
             &msg_len)]): writes the held trap code/message
             through the out places and consumes the handle;
             a second read, a clean task, or an unfinished
             task returns nonzero. *)
          let (pre, h', _hv) = rw h in
          ctx.go_chan_used <- true;
          let out_place a =
            match a.edesc with
            | Borrow e | Ref e | Ref_mut e -> e
            | _ ->
                err span
                  "sa_task_trap_info out arguments must be &place (e.g. &code, &msg_ptr, &msg_len)"
          in
          let (pre2, outs) =
            List.fold_left
              (fun (pre, acc) a ->
                 let (p, e', _) = rw (out_place a) in
                 (pre @ p, acc @ [ expr ~span (Ref_mut e') ]))
              (pre, []) [ a_code; a_ptr; a_len ]
          in
          ( pre2,
            expr ~span
              (Call ("__sla_go_trap_info", h' :: outs)),
            VScalar (Prim Sa_types.I32) )
      | ("sa_task_trap_info", _) ->
          err span
            "sa_task_trap_info takes a task handle and three out places (&code, &msg_ptr, &msg_len)"
      | ("sa_task_join", [ h ]) ->
          let (pre, h', hv) = rw h in
          (match hv with
           | VGoHandle ->
               ctx.go_chan_used <- true;
               ( pre,
                 expr ~span (Call ("__sla_go_join", [ h' ])),
                 VScalar (Prim Sa_types.I32) )
           | _ ->
               ( pre,
                 expr ~span (Call ("sa_task_join", [ h' ])),
                 VScalar (Prim Sa_types.I32) ))
      | _ -> (
      match (name, args) with
      | ("delay_ms", [ ms ]) when not user_defined ->
          (* BE timer future: deadline stamped at
             construction into slot 0 (monotonic ns). *)
          let (pre, ms', _) = rw ms in
          let deadline =
            expr ~span
              (Binary
                 ( Add,
                   expr ~span
                     (Cast
                        ( expr ~span
                            (Call ("sa_time_instant_ns", [])),
                          i64_ty )),
                   expr ~span
                     (Binary
                        ( Mul,
                          expr ~span (Cast (ms', i64_ty)),
                          int_lit ~span 1000000 )) ))
          in
          ( pre,
            fut_lit span ~kind:5 ~stage:0 ~value:(int_lit ~span 0)
              ~slots:[ (0, deadline) ] ~child:None ~child2:None,
            VFut (Prim Sa_types.I32) )
      | ("delay_ms", _) when not user_defined ->
          err span "delay_ms takes one argument (milliseconds)"
      | ("thread_sleep", [ ms ]) when not user_defined ->
          let (pre, ms', _) = rw ms in
          ( pre @ [ sleep_stmt span ms' ],
            int_lit ~span 0,
            VScalar (Prim Sa_types.Void) )
      | ("thread_sleep", _) when not user_defined ->
          err span "thread_sleep takes one argument (a Duration)"
      | ("vec", _ :: _) when not user_defined -> (
          let (pre, args', vtys) = rw_list args in
          match vtys with
          | VFut elem :: _
            when List.for_all
                   (function VFut _ -> true | _ -> false)
                   vtys ->
              (* BE future queue: [vec(f1, f2, ...)] is a
                 [Vec<future<T>>] pushed in written order
                 (pop therefore drains LIFO, as the
                 original while-let queue test observes
                 only the sum). *)
              let vname = fresh ctx "queue" in
              let pushes =
                List.map
                  (fun a' ->
                     stmt ~span
                       (Expr_stmt
                          (expr ~span
                             (Method_call
                                (ident ~span vname, "push", [ a' ])))))
                  args'
              in
              ( pre
                @ [ stmt ~span
                      (Let
                         ( vname, Some (Vec_ty fut_struct_ty),
                           expr ~span
                             (Assoc_call ("Vec", "new", [])) )) ]
                @ pushes,
                ident ~span vname,
                VVecFut elem )
          | _ ->
              (pre, expr ~span (Call (name, args')), VOther i64_ty))
      | ("stack_alloc", []) when not user_defined ->
          (* BT Pin: the pinned slot is the future value
             itself; PIN_MUT_NEW assigns into it. *)
          ( [],
            fut_lit span ~kind:1 ~stage:0 ~value:(int_lit ~span 0)
              ~slots:[] ~child:None ~child2:None,
            VPinned i64_ty )
      | ("PIN_MUT_GET_MUT", [ a ]) when not user_defined -> (
          let (pre, a', av) = rw a in
          match av with
          | VPinned elem -> (pre, a', VFut elem)
          | _ ->
              err span
                "PIN_MUT_GET_MUT takes a pinned future slot \
                 (stack_alloc + PIN_MUT_NEW)")
      | ("PIN_MUT_NEW", _) when not user_defined ->
          err span
            "PIN_MUT_NEW is a statement form in the async \
             subset (pin a future local, then poll it)"
      | ("FUTURE_READY_POLL_STATE", [ a ]) when not user_defined -> (
          let (pre, a', av) = rw a in
          let elem = elem_of_vty span av in
          if not (is_place a') then
            err span
              "FUTURE_READY_POLL_STATE needs a future place \
               (a pinned local)";
          let rname = fresh ctx "pollr" in
          let pre =
            pre
            @ [ stmt ~span
                  (Let
                     ( rname, Some bool_ty,
                       expr ~span
                         (Call
                            ( "__sla_fut_poll",
                              [ expr ~span (Borrow a') ] )) )) ]
          in
          ( pre,
            expr ~span
              (Struct_lit
                 ( "__SlaPoll",
                   [ ( "ready",
                       expr ~span
                         (If_expr
                            ( ident ~span rname,
                              { stmts = [];
                                tail = Some (int_lit ~span 1) },
                              Some
                                { stmts = [];
                                  tail = Some (int_lit ~span 0) } )) );
                     ("value", expr ~span (Field (a', "value"))) ],
                   None )),
            VPoll elem ))
      | ("FUTURE_READY_POLL_STATE", _) when not user_defined ->
          err span "FUTURE_READY_POLL_STATE takes one argument"
      | (("POLL_IS_READY" | "POLL_IS_PENDING" | "POLL_VALUE"), [ a ])
        when not user_defined -> (
          let (pre, a', av) = rw a in
          let elem = match av with VPoll t -> t | _ -> i64_ty in
          match name with
          | "POLL_VALUE" ->
              ( pre,
                of_i64 span elem (expr ~span (Field (a', "value"))),
                (match elem with
                 | Rc_ty _ | Box_ty _ -> VOther elem
                 | ty -> VScalar ty) )
          | "POLL_IS_READY" ->
              ( pre,
                expr ~span
                  (Binary
                     (Eq, expr ~span (Field (a', "ready")),
                      int_lit ~span 1)),
                VScalar bool_ty )
          | _ ->
              ( pre,
                expr ~span
                  (Binary
                     (Ne, expr ~span (Field (a', "ready")),
                      int_lit ~span 1)),
                VScalar bool_ty ))
      | ("PTR_NULL", []) when not user_defined ->
          ( [],
            expr ~span (Cast (int_lit ~span 0, Raw_ptr)),
            VOther Raw_ptr )
      | ("RAW_WAKER_NEW", [ a; b ]) when not user_defined ->
          let (pre, _, _) = rw_list [ a; b ] in
          (pre, int_lit ~span 0, VScalar i64_ty)
      | (("WAKER_FROM_RAW" | "CONTEXT_FROM_WAKER"), [ a ])
        when not user_defined ->
          let (pre, _, _) = rw a in
          (pre, int_lit ~span 0, VScalar i64_ty)
      | ("THREAD_SLEEP_MS", [ a ]) when not user_defined ->
          let (pre, a', _) = rw a in
          ( pre @ [ sleep_stmt span a' ],
            int_lit ~span 0,
            VScalar (Prim Sa_types.Void) )
      | _ ->
          let (pre, args', arg_vtys) = rw_list args in
          (* fix7-c (RattleDemos 90/91): coerce concrete
             arguments against [&dyn Trait] / [impl Trait]
             (fat-pointer) parameters of a known sync fn;
             see [dyn_coerce_payload].  An [&dyn T] local
             forwarded bare ([via(d)]) takes the address
             of its fat-pointer home, no copy.  [Rc<dyn T>]
             parameters accept [Rc::new(Concrete)] the way
             the let construction does.  Extern/async
             callees and arity mismatches keep their
             existing loud paths. *)
          let (pre, args') =
            match Hashtbl.find_opt ctx.fn_sigs name with
            | Some (params, _, false, false)
              when List.length params = List.length args' ->
                let (pre, acc) =
                  List.fold_left
                    (fun (pre, acc) ((p : param), (arg', av)) ->
                       let (extra, arg'') =
                         if is_dyn_struct p.pty then
                           let trait = dyn_trait_of p.pty in
                           if p.pref then
                             match (av, arg'.edesc) with
                             | VDyn _, Ident _ ->
                                 ([], expr ~span (Ref arg'))
                             | VDyn _, _ -> ([], arg')
                             | _ ->
                                 let payload =
                                   match arg'.edesc with
                                   | Ref a | Ref_mut a | Borrow a -> a
                                   | _ -> arg'
                                 in
                                 (match
                                    dyn_coerce_payload ctx span trait
                                      payload av ~borrowed:true
                                  with
                                  | Some fat ->
                                      let tmp =
                                        fresh ctx "dyntmp"
                                      in
                                      ( [ stmt ~span
                                            (Let
                                               ( tmp, Some p.pty,
                                                 fat )) ],
                                        expr ~span
                                          (Ref (ident ~span tmp)) )
                                  | None -> ([], arg'))
                           else if p.pborrow then ([], arg')
                           else
                             match
                               dyn_coerce_payload ctx span trait
                                 arg' av ~borrowed:false
                             with
                             | Some fat -> ([], fat)
                             | None -> ([], arg')
                         else
                           match p.pty with
                           | (Rc_ty (_, elem) | Box_ty elem)
                             when is_dyn_struct elem && not p.pref -> (
                               let outer =
                                 match p.pty with
                                 | Rc_ty (Arc, _) -> "Arc"
                                 | _ -> "Rc"
                               in
                               match arg'.edesc with
                               | Assoc_call
                                   ( ("Rc" | "Box" | "Arc"), "new",
                                     [ payload ] ) ->
                                   let pvty =
                                     match payload.edesc with
                                     | Struct_lit (n, _, _) ->
                                         VOther (Struct_ty n)
                                     | Ident n -> (
                                         match lookup env n with
                                         | Some b -> b.bvty
                                         | None -> VOther i64_ty)
                                     | _ -> VOther i64_ty
                                   in
                                   (match
                                      dyn_coerce_payload ctx span
                                        (dyn_trait_of elem) payload
                                        pvty ~borrowed:false
                                    with
                                    | Some fat ->
                                        ( [],
                                          expr ~span
                                            (Assoc_call
                                               (outer, "new", [ fat ]))
                                        )
                                    | None -> ([], arg'))
                               | _ -> ([], arg'))
                           | _ -> ([], arg')
                       in
                       (pre @ extra, arg'' :: acc))
                    (pre, [])
                    (List.combine params
                       (List.combine args' arg_vtys))
                in
                (pre, List.rev acc)
            | _ -> (pre, args')
          in
          let v =
            match Hashtbl.find_opt ctx.fns name with
            | Some { async_ret = Some elem; _ } -> VFut elem
            | Some info -> info.sync_ret
            | None -> VOther i64_ty
          in
          (pre, expr ~span (Call (name, args')), v)))
  | Method_call (recv, mname, args) -> (
      (* slabob r7f: array [.map] expansion.  A fixed array
         (literal, repeat, or a place/call of array type)
         mapped with a one-parameter closure -- including a
         constructor/associated-function value, which the
         parser already turned into [|x| Mutex::new(x)], and
         a plain function name ([.map(rl)]) -- expands to
         the array literal of per-element applications, in
         element order.  Substituting the element expression
         for the parameter is what lets [Mutex::new] see
         each tuple literal and infer its element type
         (with cross-use hints for [Vec::new()] fields);
         a parameter used zero times evaluates and drops
         the element, several times requires a pure-copy
         element or binds it once to a temporary (a tuple
         literal used several times rejects loudly, as it
         cannot be bound without a tuple type).  Option /
         Result / iterator [.map] receivers are not arrays
         and keep their existing paths. *)
      let array_map =
        match (mname, args) with
        | "map", [ arg ] -> (
            let closure =
              match arg.edesc with
              | Closure ([ p ], body) ->
                  (match p.cpty with
                   | Some _ ->
                       Sla_error.warn arg.espan
                         "array map closure parameter type                           annotation is not checked against                           the element type (proof omitted)"
                   | None -> ());
                  Some (p.cpname, body)
              | Ident f when lookup env f = None ->
                  let p =
                    Printf.sprintf "__sla_mapfn%d"
                      span.Sla_error.start
                  in
                  Some
                    ( p,
                      expr ~span
                        (Call (f, [ ident ~span p ])) )
              | _ -> None
            in
            match closure with
            | None -> None
            | Some (pname, body) -> (
                let elems_opt =
                  match recv.edesc with
                  | Array_lit elems -> Some ([], env, elems)
                  | Array_repeat (v, n) ->
                      if n > 1 && not (pure_copy_expr v) then
                        err span
                          "array repeat element is not a pure \
                           copy in the array map subset \
                           ([v; n].map(..) would evaluate v \
                           n times)";
                      Some ([], env, List.init n (fun _ -> v))
                  | _ -> (
                      (* slabob r9r: the receiver may be a
                         container element struct
                         ([__SlaArr3_f32] from [px.at(i)],
                         bob mesh.rt:39) or a borrow of one /
                         of a plain array; element reads are
                         numeric fields there, indices on a
                         plain array.  The result is the array
                         literal of mapped elements either
                         way. *)
                      let recv_ty = infer_ty ctx env recv in
                      let shape =
                        match recv_ty with
                        | Some (Array_ty (elem_ty, n)) ->
                            Some (Array_ty (elem_ty, n), n, false)
                        | Some
                            ( Ref_ty (Array_ty (elem_ty, n))
                            | Mut_ref_ty (Array_ty (elem_ty, n)) ) ->
                            (* A borrow produced by [at]/index
                               into a container is the element
                               struct in mono/lowering, however
                               this light typing spells it
                               [[T; n]]; a named array borrow
                               stays a plain array. *)
                            let numeric =
                              match recv.edesc with
                              | Method_call _ | Index _ -> true
                              | _ -> false
                            in
                            Some (Array_ty (elem_ty, n), n, numeric)
                        | Some
                            ( Struct_ty name
                            | Ref_ty (Struct_ty name)
                            | Mut_ref_ty (Struct_ty name) )
                          when String.length name > 8
                               && String.sub name 0 8 = "__SlaArr"
                               && List.mem_assoc name
                                    !pair_structs ->
                            let fields =
                              List.assoc name !pair_structs
                            in
                            Some
                              ( Struct_ty name,
                                List.length fields, true )
                        | _ -> None
                      in
                      match shape with
                      | Some (_ann_ty, n, numeric_fields) ->
                          if n = 0 then
                            err span
                              "cannot infer the array map \
                               result element type of an empty \
                               array in the async subset";
                          let elem_read base i =
                            if numeric_fields then
                              expr ~span
                                (Field (base, string_of_int i))
                            else
                              expr ~span
                                (Index (base, int_lit ~span i))
                          in
                          (match recv.edesc with
                           | Ident _ | Field _ | Index _
                           | Method_call
                               (_, ("at" | "at_mut"), [ _ ]) ->
                               (* [at(i)] is a place read; reading
                                  its fields directly avoids a
                                  synthetic binding, whose pre
                                  statements a closure body would
                                  drop (bob mesh.rt:39 closure). *)
                               Some
                                 ( [], env,
                                   List.init n (elem_read recv) )
                           | _ ->
                               let (pre, recv', rv) = rw recv in
                               let tmp = fresh ctx "maparr" in
                               Some
                                 ( pre
                                   @ [ stmt ~span
                                         (Let
                                            ( tmp, recv_ty,
                                              recv' )) ],
                                   { bname = tmp; bvty = rv;
                                     bloc = LPlain }
                                   :: env,
                                   List.init n
                                     (elem_read (ident ~span tmp)) ))
                      | None -> None)
                in
                match elems_opt with
                | None -> None
                | Some (_, _, []) ->
                    err span
                      "cannot infer the array map result \
                       element type of an empty array in the \
                       async subset"
                | Some (pre0, env', elems) ->
                    let (pre, results, vtys) =
                      List.fold_left
                        (fun (pre, results, vtys) elem ->
                           let (body', uses) =
                             if pname = "_" then (body, 0)
                             else subst_ident pname elem body
                           in
                           let (pre1, env'', body'') =
                             if uses = 1 || pure_copy_expr elem
                             then ([], env', body')
                             else if uses = 0 then
                               (* Evaluate and drop the element,
                                  as Rust does. *)
                               let (p, elem', _) =
                                 rw_expr ctx mode env'
                                   ~allow_await:false elem
                               in
                               ( p
                                 @ [ stmt ~span
                                       (Expr_stmt elem') ],
                                 env', body' )
                             else
                               match elem.edesc with
                               | Array_lit _ -> (
                                   (* Bind the tuple once under
                                      its tuple type so field
                                      reads share one value. *)
                                   let tys =
                                     match infer_ty ctx env' elem with
                                     | Some
                                         (Generic_ty
                                            ("__SlaTuple", tys)) ->
                                         Some tys
                                     | Some (Array_ty (t, n)) ->
                                         Some
                                           (List.init n
                                              (fun _ -> t))
                                     | _ -> None
                                   in
                                   match tys with
                                   | None ->
                                       err span
                                         "array map closure uses \
                                          a tuple element \
                                          several times in the \
                                          async subset and its \
                                          field types are not \
                                          inferable (bind the \
                                          fields first)"
                                   | Some tys ->
                                       let (p, elem', _) =
                                         rw_expr ctx mode env'
                                           ~allow_await:false elem
                                       in
                                       let tmp =
                                         fresh ctx "mapelem"
                                       in
                                       let ann =
                                         Generic_ty
                                           ("__SlaTuple", tys)
                                       in
                                       let (body'', _) =
                                         subst_ident pname
                                           (ident ~span tmp) body
                                       in
                                       ( p
                                         @ [ stmt ~span
                                               (Let
                                                  ( tmp,
                                                    Some
                                                      (rewrite_ty
                                                         ann),
                                                    elem' )) ],
                                         { bname = tmp;
                                           bvty = vty_of_ty ann;
                                           bloc = LPlain }
                                         :: env',
                                         body'' ))
                               | _ ->
                                   let (p, elem', ev) =
                                     rw_expr ctx mode env'
                                       ~allow_await:false elem
                                   in
                                   let tmp =
                                     fresh ctx "mapelem"
                                   in
                                   let ann =
                                     match ev with
                                     | VOther ty when ty = i64_ty ->
                                         None
                                     | _ ->
                                         Some
                                           (rewrite_ty
                                              (ty_of_vty ev))
                                   in
                                   let (body'', _) =
                                     subst_ident pname
                                       (ident ~span tmp) body
                                   in
                                   ( p
                                     @ [ stmt ~span
                                           (Let
                                              (tmp, ann, elem')) ],
                                     { bname = tmp; bvty = ev;
                                       bloc = LPlain }
                                     :: env',
                                     body'' )
                           in
                           let (p, result, v) =
                             rw_expr ctx mode env''
                               ~allow_await:false body''
                           in
                           ( pre @ pre1 @ p,
                             results @ [ result ], vtys @ [ v ] ))
                        (pre0, [], []) elems
                    in
                    let concrete =
                      List.filter_map
                        (function
                          | VOther ty when ty = i64_ty -> None
                          | v -> Some (ty_of_vty v))
                        vtys
                    in
                    let elem_ty =
                      match concrete with
                      | [] ->
                          Sla_error.warn span
                            "array map result element type                              not inferable; classified as i64                              (proof omitted)";
                          i64_ty
                      | t :: rest ->
                          if List.for_all (fun u -> u = t) rest
                          then t
                          else
                            err span
                              "array map closure returns \
                               inconsistent element types in \
                               the async subset"
                    in
                    Some
                      ( pre,
                        expr ~span (Array_lit results),
                        VOther
                          (Array_ty (elem_ty, List.length elems)) )))
        | _ -> None
      in
      match array_map with
      | Some result -> result
      | None -> (
      let (pre, recv', rv) = rw recv in
      let (pre2, args', _) = rw_list args in
      (* BT dyn dispatch: [obj.m()] on a fat pointer, an
         [Rc<dyn T>] or a [Box<dyn T>] (same representation)
         calls the generated dispatch fn with (tag, data). *)
      let dyn_trait =
        match rv with
        | VDyn t -> Some (t, recv')
        | VOther (Rc_ty (_, elem)) when is_dyn_struct elem ->
            Some (dyn_trait_of elem, recv')
        | _ -> None
      in
      match dyn_trait with
      | Some (t, base)
        when (match Hashtbl.find_opt ctx.traits t with
              | Some ms -> List.exists (fun (n, _, _, _) -> n = mname) ms
              | None -> false) ->
          if not (List.mem t ctx.bt_dyn_used) then
            ctx.bt_dyn_used <- t :: ctx.bt_dyn_used;
          let ret =
            match Hashtbl.find_opt ctx.traits t with
            | Some ms -> (
                match List.find_opt (fun (n, _, _, _) -> n = mname) ms with
                | Some (_, _, r, _) -> r
                | None -> i64_ty)
            | None -> i64_ty
          in
          ( pre @ pre2,
            expr ~span
              (Call
                 ( "__bt_dyn_" ^ t ^ "_" ^ mname ^ "_dispatch",
                   expr ~span (Field (base, "tag"))
                   :: expr ~span (Field (base, "data"))
                   :: args' )),
            vty_of_ty ret )
      | _ -> (
          (* slabob r7e receiver normalisation: [&Mutex<T>]
             locks like [Mutex<T>] (field access goes through
             the reference), and a guard method call is a
             method call on the payload place
             [the dereferenced payload box], so [guard.at_mut(i)] /
             [guard.push(x)] / [guard.is_err()] resolve on T.
             [guard.unwrap()] stays the Rust-style identity. *)
          let (recv', rv, mutex_ref) =
            match (rv, mname) with
            | VGuard _, "unwrap" -> (recv', rv, false)
            | VGuard elem, _ ->
                ( mutex_payload_place span elem recv',
                  vty_of_ty elem, false )
            | VMutexRef elem, _ -> (recv', VMutex elem, true)
            | VOther (Ref_ty (Generic_ty ("Mutex", [ elem ]))), _
            | VOther (Mut_ref_ty (Generic_ty ("Mutex", [ elem ]))), _ ->
                (recv', VMutex elem, true)
            | VOther (Ref_ty (Struct_ty name)), _
            | VOther (Mut_ref_ty (Struct_ty name)), _
              when String.length name > 10
                   && String.sub name 0 10 = "__BtMutex_" -> (
                match vty_of_ty (Struct_ty name) with
                | VMutex elem -> (recv', VMutex elem, true)
                | _ -> (recv', rv, false))
            | _ -> (recv', rv, false)
          in
          match (rv, mname) with
          | (VChan elem, "send") -> (
              match args' with
              | [ v' ] ->
                  (match mode with
                   | Async _ ->
                       err span
                         "blocking ch.send inside an async fn \
                          is not in the go/Chan subset (original \
                          R2: use select with default)"
                   | Sync -> ());
                  let (pack_pre, w0, w1) =
                    chan_pack ctx span elem v'
                  in
                  ( pre @ pre2 @ pack_pre,
                    expr ~span
                      (Call
                         ("__sla_chan_send_words", [ recv'; w0; w1 ])),
                    VScalar (Prim Sa_types.Void) )
              | _ -> err span "ch.send takes one argument")
          | (VChan elem, "recv") -> (
              match args' with
              | [] ->
                  (match mode with
                   | Async _ ->
                       err span
                         "blocking ch.recv inside an async fn \
                          is not in the go/Chan subset (original \
                          R2: use select with default)"
                   | Sync -> ());
                  ignore (register_chan_payload ctx span elem);
                  let words = fresh ctx "chanwords" in
                  let (unpack_pre, value') =
                    chan_unpack ctx span elem
                      (expr ~span (Field (ident ~span words, "w0")))
                      (expr ~span (Field (ident ~span words, "w1")))
                  in
                  ( pre @ pre2
                    @ [ stmt ~span
                          (Let
                             ( words,
                               Some (Struct_ty "__SlaChanWords"),
                               expr ~span
                                 (Call
                                    ( "__sla_chan_recv_words",
                                      [ recv' ] )) )) ]
                    @ unpack_pre,
                    expr ~span
                      (Struct_lit
                         ( chan_recv_name elem,
                           [ ("0", value');
                             ( "1",
                               expr ~span
                                 (Field (ident ~span words, "closed")) )
                           ],
                           None )),
                    VChanRecv elem )
              | _ -> err span "ch.recv takes no arguments")
          | (VChan _, "close") ->
              ctx.go_chan_used <- true;
              ( pre @ pre2,
                expr ~span (Call ("__sla_chan_close", [ recv' ])),
                VScalar (Prim Sa_types.Void) )
          | (VChan _, "destroy") ->
              ctx.go_chan_used <- true;
              ( pre @ pre2,
                expr ~span (Call ("__sla_chan_destroy", [ recv' ])),
                VScalar (Prim Sa_types.Void) )
          | (VChan _, "len") ->
              ctx.go_chan_used <- true;
              ( pre @ pre2,
                expr ~span (Call ("__sla_chan_len", [ recv' ])),
                VScalar (Prim Sa_types.U64) )
          | (VChan _, "cap") ->
              ctx.go_chan_used <- true;
              ( pre @ pre2,
                expr ~span (Call ("__sla_chan_cap", [ recv' ])),
                VScalar (Prim Sa_types.U64) )
          | (VChan _, _) ->
              err span
                (Printf.sprintf
                   "Chan has no method '%s' in the go/Chan \
                    subset (send/recv/close/destroy/len/cap)"
                   mname)
          | (VMutex elem, "lock") ->
              (* BT: lock + guard value; unlock is emitted at
                 the guard binding's block exit / return. *)
              if args' <> [] then
                err span "Mutex::lock takes no arguments";
              if
                not
                  (List.exists
                     (fun e ->
                        mutex_struct_name e = mutex_struct_name elem)
                     ctx.bt_mutex_elems)
              then ctx.bt_mutex_elems <- elem :: ctx.bt_mutex_elems;
              let gname = fresh ctx "guard" in
              let pre3 =
                [ stmt ~span
                    (Let
                       ( gname,
                         Some (Struct_ty (guard_struct_name elem)),
                         expr ~span
                           (Struct_lit
                              ( guard_struct_name elem,
                                [ ( "handle",
                                    expr ~span
                                      (Field (recv', "handle")) );
                                  ( "data",
                                    expr ~span
                                      (Field (recv', "data")) ) ],
                                None )) ));
                  stmt ~span
                    (Expr_stmt
                       (expr ~span
                          (Call
                             ( "sa_sync_mutex_lock",
                               [ expr ~span
                                   (Field (recv', "handle")) ] )))) ]
              in
              (pre @ pre2 @ pre3, ident ~span gname, VGuard elem)
          | (VMutex elem, "try_lock") ->
              (* slabob r7e: [try_lock] is a real non-blocking
                 acquire; the result is [Ok(guard)] exactly when
                 the runtime reports acquisition, [Err(0)]
                 otherwise.  The guard unlocks at its binding's
                 block exit like a [lock] guard. *)
              if args' <> [] then
                err span "Mutex::try_lock takes no arguments";
              if
                not
                  (List.exists
                     (fun e ->
                        mutex_struct_name e = mutex_struct_name elem)
                     ctx.bt_mutex_elems)
              then ctx.bt_mutex_elems <- elem :: ctx.bt_mutex_elems;
              let acq = fresh ctx "tryacq" in
              let rname = fresh ctx "tryres" in
              let guard_lit =
                expr ~span
                  (Struct_lit
                     ( guard_struct_name elem,
                       [ ( "handle",
                           expr ~span (Field (recv', "handle")) );
                         ( "data",
                           expr ~span (Field (recv', "data")) ) ],
                       None ))
              in
              let pre3 =
                [ stmt ~span (Let (acq, Some i64_ty, int_lit ~span 0));
                  stmt ~span
                    (Expr_stmt
                       (expr ~span
                          (Call
                             ( "sa_sync_mutex_try_lock",
                               [ expr ~span
                                   (Field (recv', "handle"));
                                 expr ~span (Ref (ident ~span acq)) ]
                             ))));
                  stmt ~span
                    (Let
                       ( rname,
                         Some
                           (Generic_ty
                              ( "Result",
                                [ Struct_ty (guard_struct_name elem);
                                  i64_ty ] )),
                         expr ~span
                           (If_expr
                              ( expr ~span
                                  (Binary
                                     ( Ne, ident ~span acq,
                                       int_lit ~span 0 )),
                                { stmts = [];
                                  tail =
                                    Some
                                      (expr ~span
                                         (Ok_ctor guard_lit)) },
                                Some
                                  { stmts = [];
                                    tail =
                                      Some
                                        (expr ~span
                                           (Err_ctor
                                              (int_lit ~span 0)))
                                  } )) )) ]
              in
              (pre @ pre2 @ pre3, ident ~span rname, VTryGuard elem)
          | (VMutex elem, "into_inner") ->
              (* Consume the mutex and copy the payload out of
                 its box (the box/handle are not reclaimed, the
                 same boundary as Mutex drop).  Through a
                 reference this would alias a live mutex, so it
                 rejects loudly. *)
              if args' <> [] then
                err span "Mutex::into_inner takes no arguments";
              if mutex_ref then
                err span
                  "Mutex::into_inner through a reference is \
                   not in the async subset (it consumes the \
                   mutex)";
              Sla_error.warn span
                "Mutex::into_inner copies the payload out;                  the payload box and mutex handle are not                  reclaimed (downgrade)";
              ( pre @ pre2,
                mutex_payload_place span elem recv',
                vty_of_ty elem )
          | (VMutex _, _) ->
              err span
                (Printf.sprintf
                   "Mutex has no method '%s' in the async \
                    subset (lock/try_lock/into_inner)"
                   mname)
          | (VTryGuard _, ("is_ok" | "is_err")) ->
              ( pre @ pre2,
                expr ~span (Method_call (recv', mname, args')),
                VScalar bool_ty )
          | (VTryGuard _, _) ->
              err span
                (Printf.sprintf
                   "try_lock result has no method '%s' in the \
                    async subset (match/if-let Ok(guard), \
                    is_ok/is_err)"
                   mname)
          | (VGuard elem, "unwrap") -> (pre @ pre2, recv', VGuard elem)
          | (VJoin, "join") ->
              ( pre @ pre2,
                expr ~span (Call ("__bt_thr_join", [ recv' ])),
                VScalar i64_ty )
          | (VScalar _, "unwrap") -> (pre @ pre2, recv', rv)
          | (_, "raw_ns") -> (pre @ pre2, recv', VScalar (Prim Sa_types.U64))
          | _ ->
              let v =
                match (rv, mname) with
                | (VVecFut elem, "pop") -> VOptFut elem
                | (VOptFut elem, "unwrap") -> VFut elem
                | (VVecFut _, "len") -> VScalar (Prim Sa_types.U64)
                | (VVecFut _, "push") -> VScalar (Prim Sa_types.Void)
                | ( VOther
                      ( Slice_ty elem | Vec_ty elem
                      | Array_ty (elem, _)
                      | Ref_ty (Slice_ty elem)
                      | Mut_ref_ty (Slice_ty elem) ),
                    "split_at_mut" ) ->
                    (* slabob r7f: classification only; the
                       lowering of [split_at_mut] is its own
                       loud wall.  The receiver borrow
                       mutability is not tracked in [vty], so
                       a shared receiver is classified as the
                       mutable halves Rust would reject --
                       the tuple field types are what the
                       Mutex construction needs. *)
                    (match rv with
                     | VOther (Mut_ref_ty (Slice_ty _)) -> ()
                     | _ ->
                         Sla_error.warn span
                           "split_at_mut receiver mutability                             is not tracked; halves classified                             as &mut [T] (proof omitted)");
                    let half = Mut_ref_ty (Slice_ty elem) in
                    VOther (Generic_ty ("__SlaTuple", [ half; half ]))
                | ( VOther
                      ( Slice_ty elem | Vec_ty elem
                      | Array_ty (elem, _)
                      | Ref_ty (Slice_ty elem)
                      | Mut_ref_ty (Slice_ty elem) ),
                    "split_at" ) ->
                    let half = Ref_ty (Slice_ty elem) in
                    VOther (Generic_ty ("__SlaTuple", [ half; half ]))
                | (VOther (Vec_ty elem), "pop") ->
                    VOther (Generic_ty ("Option", [ elem ]))
                | (VOther (Generic_ty ("Option", [ elem ])), "unwrap") ->
                    vty_of_ty elem
                | (VOther (Rc_ty (kind, elem)), "clone") ->
                    VOther (Rc_ty (kind, elem))
                | (VOther (Rc_ty (_, elem)), "downgrade") ->
                    VOther (Rc_ty (Weak, elem))
                | (VOther (Rc_ty (_, elem)), "upgrade") ->
                    VOther
                      (Generic_ty ("Option", [ Rc_ty (Rc, elem) ]))
                | (VOther (Rc_ty _), ("strong_count" | "weak_count")) ->
                    VScalar (Prim Sa_types.I32)
                | (VOther (Struct_ty _), _)
                | (VOther (Enum_ty _), _)
                | (VScalar (Prim _), _) -> (
                    (* Slabob P0-D: trait-renamed impl methods
                       ([__bt_dyn_<Trait>_<m>]) and primitive
                       receivers classify by the impl return
                       type, so chained concrete trait calls
                       ([a.plus(b).up()], [x.f64_in()]) keep
                       their receiver type. *)
                    let tname =
                      match rv with
                      | VOther (Struct_ty n) | VOther (Enum_ty n) ->
                          n
                      | VScalar (Prim t) ->
                          Sa_types.prim_type_name t
                      | _ -> ""
                    in
                    let info =
                      match
                        Hashtbl.find_opt ctx.methods (tname, mname)
                      with
                      | Some _ as hit -> hit
                      | None ->
                          Hashtbl.fold
                            (fun (tt, m) v acc ->
                               if
                                 tt = tname
                                 && String.length m
                                    > String.length mname + 9
                                 && String.sub m 0 9 = "__bt_dyn_"
                                 && String.sub m
                                      (String.length m
                                       - String.length mname - 1)
                                      (String.length mname + 1)
                                    = "_" ^ mname
                               then Some v
                               else acc)
                            ctx.methods None
                    in
                    match info with
                    | Some { async_ret = Some elem; _ } -> VFut elem
                    | Some info -> info.sync_ret
                    | None -> VOther i64_ty)
                | _ -> VOther i64_ty
              in
              (* BT: a trait method called on a concrete
                 value (including [self] inside another trait
                 method) resolves to the renamed impl method. *)
              let mname =
                (* Slabob P0-D: primitive and enum concrete
                   receivers rename the same way ([x.f64()] on
                   a [u8] with [impl ToF64 for u8]). *)
                let concrete_tname =
                  match rv with
                  | VOther (Struct_ty tname)
                  | VOther (Enum_ty tname) -> Some tname
                  | VScalar (Prim t) ->
                      Some (Sa_types.prim_type_name t)
                  | _ -> None
                in
                match concrete_tname with
                | Some tname
                  when not (Hashtbl.mem ctx.methods (tname, mname)) ->
                    (* Slabob P0-D: rename only a unique trait
                       candidate (canonical primitive name
                       first, then its [usize]/[isize] alias);
                       several candidates stay unrenamed so
                       lowering reports the ambiguity loudly. *)
                    let tnames =
                      tname
                      :: (match tname with
                          | "u64" -> [ "usize" ]
                          | "i64" -> [ "isize"; "int" ]
                          | "f64" -> [ "float" ]
                          | "i1" -> [ "bool" ]
                          | _ -> [])
                    in
                    let found_for tname =
                      Hashtbl.fold
                        (fun (t, m) _ acc ->
                           if
                             t = tname
                             && String.length m > String.length mname + 1
                             && String.sub m
                                  (String.length m - String.length mname - 1)
                                  (String.length mname + 1)
                                = "_" ^ mname
                             && String.length m > 9
                             && String.sub m 0 9 = "__bt_dyn_"
                           then m :: acc
                           else acc)
                        ctx.methods []
                    in
                    let rec pick = function
                      | [] -> mname
                      | t :: rest -> (
                          match found_for t with
                          | [ m ] -> m
                          | [] -> pick rest
                          | _ -> mname)
                    in
                    pick tnames
                | _ -> mname
              in
              ( pre @ pre2,
                expr ~span (Method_call (recv', mname, args')),
                v ))))
  | Assoc_call (tname, member, args) ->
      rw_assoc ctx mode env ~allow_await span tname member args
  | Binary ((And | Or) as op, a, b) ->
      let (pre, a', _) = rw a in
      let (pre2, b', _) = rw_noawait b in
      if pre2 <> [] then
        err span "await in a short-circuit operand is not in the async subset";
      (pre, expr ~span (Binary (op, a', b')), VScalar bool_ty)
  | Binary (op, a, b) ->
      let (pre, a', av) = rw a in
      let (pre2, b', _) = rw b in
      let v =
        match op with
        | Eq | Ne | Lt | Le | Gt | Ge | And | Or -> VScalar bool_ty
        | _ -> av
      in
      (pre @ pre2, expr ~span (Binary (op, a', b')), v)
  | Unary (op, a) ->
      let (pre, a', av) = rw a in
      (pre, expr ~span (Unary (op, a')),
       if op = Not then VScalar bool_ty else av)
  | If_expr (cond, then_b, else_b) ->
      (* Sync: an await in the condition block-on polls once,
         hoisted before the enclosing statement.  Async mode
         passes [allow_await=false] here (the segment compiler
         owns branch awaits). *)
      let (pre, cond', _) = rw cond in
      let then_b' = rw_block ctx mode env then_b in
      let else_b' = Option.map (rw_block ctx mode env) else_b in
      (pre, expr ~span (If_expr (cond', then_b', else_b')), VOther i64_ty)
  | Array_lit elems ->
      let (pre, elems', vtys) = rw_list elems in
      (* slabob r7f: an array of tuple literals classifies
         its element as the tuple struct type, so
         [pairs[i].0] and a tuple field taken from
         [sides[0]] carry the tuple type instead of a
         nested-array placeholder.  The literal itself is
         unchanged; lowering a nested array literal stays
         its own loud wall. *)
      let tuple_elem_ty =
        let tys_of (e : expr) =
          match e.edesc with
          | Array_lit fields when fields <> [] -> (
              match infer_ty ctx env e with
              | Some (Generic_ty ("__SlaTuple", tys)) -> Some tys
              | Some (Array_ty (t, n)) ->
                  Some (List.init n (fun _ -> t))
              | _ -> None)
          | _ -> None
        in
        match List.map tys_of elems with
        | Some tys :: rest
          when List.for_all (fun t -> t = Some tys) rest ->
            Sla_error.warn span
              "array of tuple literals classified with a                tuple element type; a genuine nested array                would be misread (ambiguous form)";
            Some (tuple_struct_ty (List.map rewrite_ty tys))
        | _ -> None
      in
      let elem_ty =
        match tuple_elem_ty with
        | Some ty -> ty
        | None -> (
            match vtys with v :: _ -> ty_of_vty v | [] -> i64_ty)
      in
      (pre, expr ~span (Array_lit elems'),
       VOther (Array_ty (elem_ty, List.length elems)))
  | Array_repeat (v, n) ->
      let (pre, v', vv) = rw v in
      let elem_ty =
        match v.edesc with
        | Array_lit fields when fields <> [] -> (
            match infer_ty ctx env v with
            | Some (Generic_ty ("__SlaTuple", tys)) ->
                Sla_error.warn span
                  "array repeat of a tuple literal                    classified with a tuple element type; a                    genuine nested array would be misread                    (ambiguous form)";
                tuple_struct_ty (List.map rewrite_ty tys)
            | Some (Array_ty (t, m)) ->
                Sla_error.warn span
                  "array repeat of a tuple literal                    classified with a tuple element type; a                    genuine nested array would be misread                    (ambiguous form)";
                tuple_struct_ty
                  (List.init m (fun _ -> rewrite_ty t))
            | _ -> ty_of_vty vv)
        | _ -> ty_of_vty vv
      in
      (pre, expr ~span (Array_repeat (v', n)),
       VOther (Array_ty (elem_ty, n)))
  | Index (a, ({ edesc = Int_lit (lexeme, _); _ } as i))
    when String.length lexeme > 0
         && String.for_all (fun c -> c >= '0' && c <= '9') lexeme -> (
      let (pre, a', av) = rw a in
      match av with
      | VGuard elem ->
          (* [guard.0] desugared to an index: payload field. *)
          let place =
            mutex_payload_place span elem a'
          in
          let v =
            match elem with
            | Generic_ty ("__SlaTuple", tys) -> (
                match List.nth_opt tys (int_of_string lexeme) with
                | Some ty -> vty_of_ty ty
                | None -> VOther i64_ty)
            | Vec_ty e | Array_ty (e, _) -> vty_of_ty e
            | _ -> VOther i64_ty
          in
          (pre, expr ~span (Field (place, lexeme)), v)
      | VChanRecv elem ->
          ( pre,
            expr ~span (Field (a', lexeme)),
            if lexeme = "0" then vty_of_ty elem
            else VScalar bool_ty )
      | VOther (Struct_ty tname)
        when List.mem_assoc tname !pair_structs ->
          let v =
            match
              List.assoc_opt lexeme (List.assoc tname !pair_structs)
            with
            | Some ty -> vty_of_ty ty
            | None -> VOther i64_ty
          in
          (pre, expr ~span (Field (a', lexeme)), v)
      | _ ->
          let (pre2, i', _) = rw i in
          ( pre @ pre2,
            expr ~span (Index (a', i')),
            (match av with
             | VVecFut elem -> VFut elem
             | VOther (Vec_ty elem) -> vty_of_ty elem
             | VOther (Array_ty (elem, _)) -> vty_of_ty elem
             | VOther (Generic_ty ("__SlaTuple", tys)) -> (
                 (* slabob r7f: destructuring a tuple value
                    ([let (b1, b2) = boxes.split_at_mut(at)])
                    binds each field type. *)
                 match List.nth_opt tys (int_of_string lexeme) with
                 | Some ty -> vty_of_ty ty
                 | None -> VOther i64_ty)
             | VOther (Slice_ty elem) -> vty_of_ty elem
             | VOther (Ref_ty (Slice_ty elem))
             | VOther (Mut_ref_ty (Slice_ty elem)) ->
                 vty_of_ty elem
             | _ -> VOther i64_ty) ))
  | Index (a, i) ->
      let (pre, a', av) = rw a in
      let (pre2, i', _) = rw i in
      let (a', av) =
        match av with
        | VGuard elem ->
            ( mutex_payload_place span elem a',
              vty_of_ty elem )
        | _ -> (a', av)
      in
      let v =
        match av with
        | VVecFut elem -> VFut elem
        | VOther (Vec_ty (Struct_ty "__SlaTask")) -> VTask i64_ty
        | VOther (Vec_ty elem) -> vty_of_ty elem
        | VOther (Array_ty (elem, _)) -> vty_of_ty elem
        | VOther (Slice_ty elem) -> vty_of_ty elem
        | VOther (Ref_ty (Slice_ty elem))
        | VOther (Mut_ref_ty (Slice_ty elem)) -> vty_of_ty elem
        | _ -> VOther i64_ty
      in
      (pre @ pre2, expr ~span (Index (a', i')), v)
  | Struct_lit (name, fields, update) ->
      let (pre, fields') =
        List.fold_left
          (fun (pre, fields') (fname, fe) ->
             let (p, fe', _) = rw fe in
             (pre @ p, fields' @ [ (fname, fe') ]))
          ([], []) fields
      in
      let (pre2, update') =
        match update with
        | Some u ->
            let (p, u', _) = rw u in
            (p, Some u')
        | None -> ([], None)
      in
      (pre @ pre2, expr ~span (Struct_lit (name, fields', update')),
       VOther (Struct_ty name))
  | Enum_lit (name, variant, fields) ->
      let (pre, fields') =
        List.fold_left
          (fun (pre, fields') (fname, fe) ->
             let (p, fe', _) = rw fe in
             (pre @ p, fields' @ [ (fname, fe') ]))
          ([], []) fields
      in
      (pre, expr ~span (Enum_lit (name, variant, fields')),
       VOther (Enum_ty name))
  | Field (a, fname) -> (
      match a.edesc with
      | Ident base -> (
          match lookup env (base ^ "." ^ fname) with
          | Some b -> ([], read_binding span b, b.bvty)
          | None -> rw_field ctx mode env ~allow_await span a fname)
      | _ -> rw_field ctx mode env ~allow_await span a fname)
  | Match_expr (scrut, arms) ->
      let (pre, scrut', sv) = rw_noawait scrut in
      (* BE: a [Some(name)] binder over an
         [Option<future<T>>] (the while-let queue drain) is
         future-typed in the arm, so [name.await] resolves;
         scalar Option binders keep their element type. *)
      let binder_vty =
        match sv with
        | VOptFut elem -> VFut elem
        | VTryGuard elem -> VGuard elem
        | VOther (Generic_ty ("Option", [ elem ])) -> vty_of_ty elem
        | _ -> VOther i64_ty
      in
      let arms' =
        List.map
          (fun (arm : match_arm) ->
             let env' =
               match arm.pat.pdesc with
               | (PSome [ name ] | POk [ name ]) when name <> "_" ->
                   { bname = name; bvty = binder_vty; bloc = LPlain }
                   :: env
               | _ -> env
             in
             { arm with
               guard =
                 Option.map
                   (fun g ->
                      let (_, g', _) =
                        rw_expr ctx mode env' ~allow_await:false g
                      in
                      g')
                   arm.guard;
               body = rw_block ctx mode env' arm.body })
          arms
      in
      let result_vty =
        (* [match try_lock_result { Ok(g) => g, _ => .. }] is
           the if-let extraction shape: the match value is the
           guard itself. *)
        match sv with
        | VTryGuard elem
          when List.exists
                 (fun (arm : match_arm) ->
                    match (arm.pat.pdesc, arm.body.tail) with
                    | POk [ name ], Some { edesc = Ident n; _ } ->
                        name = n
                    | _ -> false)
                 arms ->
            VGuard elem
        | _ -> VOther i64_ty
      in
      (pre, expr ~span (Match_expr (scrut', arms')), result_vty)
  | Switch_expr (scrut, cases) ->
      let (pre, scrut', _) = rw_noawait scrut in
      let cases' =
        List.map
          (fun c -> { c with sbody = rw_block ctx mode env c.sbody })
          cases
      in
      (pre, expr ~span (Switch_expr (scrut', cases')), VOther i64_ty)
  | Cast (a, ty) ->
      let (pre, a', _) = rw a in
      (pre, expr ~span (Cast (a', rewrite_ty ty)), vty_of_ty ty)
  | Ref a -> (
      (* BT: [&*obj] on an [Rc<dyn T>] is the fat pointer
         value itself. *)
      match a.edesc with
      | Deref inner ->
          let (pre, inner', iv) = rw inner in
          (match iv with
           | VOther (Rc_ty (_, elem)) when is_dyn_struct elem ->
               let t = dyn_trait_of elem in
               if not (List.mem t ctx.bt_dyn_used) then
                 ctx.bt_dyn_used <- t :: ctx.bt_dyn_used;
               ( pre,
                 expr ~span
                   (Struct_lit
                      ( "__BtDyn_" ^ t,
                        [ ("tag", expr ~span (Field (inner', "tag")));
                          ("data", expr ~span (Field (inner', "data"))) ],
                        None )),
                 VDyn t )
           | _ -> (pre, expr ~span (Ref (expr ~span (Deref inner'))), iv))
      | _ ->
          let (pre, a', av) = rw a in
          (pre, expr ~span (Ref a'), av))
  | Ref_mut a ->
      let (pre, a', av) = rw a in
      (pre, expr ~span (Ref_mut a'), av)
  | Borrow a ->
      let (pre, a', av) = rw a in
      (pre, expr ~span (Borrow a'), av)
  | Deref a -> (
      let (pre, a', av) = rw a in
      match av with
      | VBoxFut elem -> (pre, a', VFut elem)
      | VGuard elem ->
          ( pre,
            mutex_payload_place span elem a',
            vty_of_ty elem )
      | VOther (Rc_ty (_, elem)) when is_dyn_struct elem ->
          let t = dyn_trait_of elem in
          if not (List.mem t ctx.bt_dyn_used) then
            ctx.bt_dyn_used <- t :: ctx.bt_dyn_used;
          ( pre,
            expr ~span
              (Struct_lit
                 ( "__BtDyn_" ^ t,
                   [ ("tag", expr ~span (Field (a', "tag")));
                     ("data", expr ~span (Field (a', "data"))) ],
                   None )),
            VDyn t )
      | VOther (Rc_ty (_, elem)) ->
          (pre, expr ~span (Deref a'), vty_of_ty elem)
      | VOther (Box_ty elem) ->
          (pre, expr ~span (Deref a'), vty_of_ty elem)
      | VOther (Refcell_ty elem) ->
          (pre, expr ~span (Deref a'), vty_of_ty elem)
      | _ -> (pre, expr ~span (Deref a'), av))
  | Try a ->
      let (pre, a', av) = rw a in
      (pre, expr ~span (Try a'), av)
  | Closure (params, body) ->
      let env' =
        List.map
          (fun p ->
             { bname = p.cpname;
               bvty = (match p.cpty with Some ty -> vty_of_ty ty | None -> VOther i64_ty);
               bloc = LPlain })
          params
        @ env
      in
      let (_, body', bv) =
        rw_expr ctx mode env' ~allow_await:false body
      in
      ( [],
        expr ~span
          (Closure
             ( List.map
                 (fun p ->
                    { p with cpty = Option.map rewrite_ty p.cpty })
                 params,
               body' )),
        bv )
  | Apply (f, args) ->
      let (pre, f', _) = rw f in
      let (pre2, args', _) = rw_list args in
      (pre @ pre2, expr ~span (Apply (f', args')), VOther i64_ty)
  | Generic_call (name, targs, args) ->
      let (pre, args', _) = rw_list args in
      ( pre,
        expr ~span
          (Generic_call (name, List.map rewrite_ty targs, args')),
        VOther i64_ty )
  | Generic_struct_lit (name, targs, fields, update) ->
      let (pre, fields') =
        List.fold_left
          (fun (pre, fields') (fname, fe) ->
             let (p, fe', _) = rw fe in
             (pre @ p, fields' @ [ (fname, fe') ]))
          ([], []) fields
      in
      let (pre2, update') =
        match update with
        | Some u -> let (p, u', _) = rw u in (p, Some u')
        | None -> ([], None)
      in
      ( pre @ pre2,
        expr ~span
          (Generic_struct_lit
             (name, List.map rewrite_ty targs, fields', update')),
        VOther (Struct_ty name) )
  | Generic_enum_lit (name, targs, variant, fields) ->
      let (pre, fields') =
        List.fold_left
          (fun (pre, fields') (fname, fe) ->
             let (p, fe', _) = rw fe in
             (pre @ p, fields' @ [ (fname, fe') ]))
          ([], []) fields
      in
      ( pre,
        expr ~span
          (Generic_enum_lit
             (name, List.map rewrite_ty targs, variant, fields')),
        VOther (Enum_ty name) )
  | Some_ctor a ->
      let (pre, a', av) = rw a in
      ( pre, expr ~span (Some_ctor a'),
        VOther (Generic_ty ("Option", [ ty_of_vty av ])) )
  | None_ctor -> ([], e, VOther i64_ty)
  | Ok_ctor a ->
      let (pre, a', av) = rw a in
      ( pre, expr ~span (Ok_ctor a'),
        VOther (Generic_ty ("Result", [ ty_of_vty av; i64_ty ])) )
  | Err_ctor a ->
      let (pre, a', av) = rw a in
      ( pre, expr ~span (Err_ctor a'),
        VOther (Generic_ty ("Result", [ i64_ty; ty_of_vty av ])) )
  | Opt_chain (recv, ph, template) ->
      (* Template runs only on the Some edge: await inside it
         cannot hoist out, so rewrite it await-free (loud). *)
      let (pre, recv', _) = rw recv in
      let (pre2, template', _) =
        rw_expr ctx mode env ~allow_await:false template
      in
      (pre @ pre2, expr ~span (Opt_chain (recv', ph, template')),
       VOther i64_ty)
  | Nullish (a, b) ->
      let (pre, a', _) = rw a in
      let (pre2, b', _) = rw_expr ctx mode env ~allow_await:false b in
      (pre @ pre2, expr ~span (Nullish (a', b')), VOther i64_ty)
  | Unsafe_expr b ->
      ([], expr ~span (Unsafe_expr (rw_block ctx mode env b)),
       VOther i64_ty)

and rw_assoc ctx mode env ~allow_await span tname member args =
  let rw = rw_expr ctx mode env ~allow_await in
  let rw_args () =
    List.fold_left
      (fun (pre, args', vtys) a ->
         let (p, a', v) = rw a in
         (pre @ p, args' @ [ a' ], vtys @ [ v ]))
      ([], [], []) args
  in
  let split_turbo member =
    match String.index_opt member '@' with
    | Some i ->
        ( String.sub member 0 i,
          Some (String.sub member (i + 1) (String.length member - i - 1)) )
    | None -> (member, None)
  in
  let (member, turbo) = split_turbo member in
  let turbo_elem () =
    match turbo with
    | Some "i32" -> Prim Sa_types.I32
    | Some "i64" -> i64_ty
    | Some "u64" -> Prim Sa_types.U64
    | Some "u32" -> Prim Sa_types.U32
    | Some "i1" -> bool_ty
    | Some other ->
        err span
          (Printf.sprintf
             "future::pending::<%s> is not in the async subset" other)
    | None -> i64_ty
  in
  match (tname, member) with
  | (("std::io" | "io"), ("stdin" | "stdout" | "stderr"))
    when Sla_error.is_rattle_compat () -> (
      (* slabob r8a: [std::io::stdout()] is the generated
         handle struct over fd 1 (likewise stdin/stderr). *)
      match args with
      | [] ->
          let ty =
            Struct_ty
              ("__SlaIo"
               ^ String.capitalize_ascii member)
          in
          ( [],
            expr ~span
              (Call ("__sla_io_" ^ member, [])),
            VOther ty )
      | _ ->
          err span
            (Printf.sprintf "std::io::%s takes no arguments"
               member))
  | (("std::fs::OpenOptions" | "fs::OpenOptions"), "new")
    when Sla_error.is_rattle_compat () -> (
      match args with
      | [] ->
          ( [],
            expr ~span
              (Assoc_call ("__SlaIoOpenOptions", "new", [])),
            VOther (Struct_ty "__SlaIoOpenOptions") )
      | _ -> err span "OpenOptions::new takes no arguments")
  | (("std::io::ErrorKind" | "io::ErrorKind"), variant)
    when Sla_error.is_rattle_compat () -> (
      match args with
      | [] ->
          ( [],
            expr ~span
              (Enum_lit ("__SlaIoErrorKind", variant, [])),
            VOther (Enum_ty "__SlaIoErrorKind") )
      | _ ->
          err span
            "std::io::ErrorKind variants take no arguments in \
             the slabob subset")
  | ( ( "std::io::Write" | "io::Write" | "Write" | "std::io::Read"
        | "io::Read" | "Read" ),
      ("write_all" | "read_to_end" | "flush") )
    when Sla_error.is_rattle_compat () -> (
      (* slabob r8a: trait-qualified [Write::write_all(&mut
         w, bytes)] / [Read::read_to_end(&mut r, buf)] is the
         inherent method on the generated handle; the [&mut]
         receiver temporary is stripped (the handle is a
         by-copy fd struct). *)
      match args with
      | recv :: rest ->
          let recv =
            match recv.edesc with
            | Ref_mut inner | Ref inner | Borrow inner -> inner
            | _ -> recv
          in
          let (pre, recv', rv) = rw recv in
          let (pre2, rest', _) =
            List.fold_left
              (fun (pre, args', vtys) a ->
                 let (p, a', v) = rw a in
                 (pre @ p, args' @ [ a' ], vtys @ [ v ]))
              ([], [], []) rest
          in
          let v =
            match member with
            | "read_to_end" ->
                VOther
                  (Generic_ty
                     ( "Result",
                       [ Prim Sa_types.U64;
                         Struct_ty "__SlaIoError" ] ))
            | _ ->
                VOther
                  (Generic_ty
                     ( "Result",
                       [ Prim Sa_types.Void;
                         Struct_ty "__SlaIoError" ] ))
          in
          ignore rv;
          ( pre @ pre2,
            expr ~span (Method_call (recv', member, rest')),
            v )
      | [] ->
          err span
            (Printf.sprintf
               "std::io trait call %s needs a receiver" member))
  | (("std::fs" | "fs"), "write")
    when Sla_error.is_rattle_compat () -> (
      (* gapfix-a: [std::fs::write(path, contents)] free
         function over the generated io runtime helper
         (real open with write/create/truncate +
         write_all; errors carry errno/kind like
         [OpenOptions::open]).  [contents] is Rust
         [AsRef<[u8]>]: a string value goes through
         [.as_bytes()], byte buffers pass as written.
         [fs::read]/[read_to_string] are modelled below
         (work-a 61/65) over the same runtime. *)
      match args with
      | [ path; contents ] ->
          let contents =
            match contents.edesc with
            | Method_call (_, "as_bytes", []) -> contents
            | _ -> (
                match infer_ty ctx env contents with
                | Some (Prim Sa_types.Ptr) ->
                    expr ~span
                      (Method_call (contents, "as_bytes", []))
                | _ -> contents)
          in
          let (pre, path', _) = rw path in
          let (pre2, contents', _) = rw contents in
          ( pre @ pre2,
            expr ~span
              (Call ("__sla_fs_write", [ path'; contents' ])),
            VOther
              (Generic_ty
                 ( "Result",
                   [ Prim Sa_types.Void;
                     Struct_ty "__SlaIoError" ] )) )
      | _ ->
          err span
            "std::fs::write takes a path and contents in \
             the slabob subset")
  | (("std::fs" | "fs"), ("read" | "read_to_string" as member))
    when Sla_error.is_rattle_compat () -> (
      (* work-a 61/65: [std::fs::read] / [read_to_string]
         free functions over the generated io runtime
         (real open-read + read_to_end via sa_fd_read;
         errors carry errno/kind, a missing file is
         Err(NotFound), never a silent empty read;
         invalid UTF-8 in read_to_string is
         Err(InvalidData)). *)
      match args with
      | [ path ] ->
          let (pre, path', _) = rw path in
          ( pre,
            expr ~span
              (Call ("__sla_fs_" ^ member, [ path' ])),
            VOther
              (Generic_ty
                 ( "Result",
                   [ (if member = "read" then
                        Vec_ty (Prim Sa_types.U8)
                      else Prim Sa_types.Ptr);
                     Struct_ty "__SlaIoError" ] )) )
      | _ ->
          err span
            (Printf.sprintf
               "std::fs::%s takes a path in the slabob subset"
               member))
  | (("std::env" | "env"), "args")
    when Sla_error.is_rattle_compat () -> (
      (* slabob r8c-b: [std::env::args()] materialises the
         whole argv as a [Vec<String>] (see mono). *)
      Sla_error.warn span
        "std::env::args is materialised as a Vec<String> \
         in the slabob subset (non-UTF-8 arguments \
         become empty strings)";
      match args with
      | [] ->
          ( [],
            expr ~span (Call ("__sla_env_args", [])),
            VOther (Vec_ty (Prim Sa_types.Ptr)) )
      | _ -> err span "std::env::args takes no arguments")
  | (("std::thread" | "thread"), "available_parallelism")
    when Sla_error.is_rattle_compat () ->
      ( [],
        expr ~span (Call ("__sla_available_parallelism", [])),
        VOther
          (Generic_ty
             ( "Result",
               [ Struct_ty "__SlaNonZeroUsize";
                 Struct_ty "__SlaIoError" ] )) )
  | (("std::time::Instant" | "time::Instant" | "Instant"), "now")
    when Sla_error.is_rattle_compat () ->
      ( [],
        expr ~span (Call ("__sla_instant_now", [])),
        VOther (Struct_ty "__SlaInstant") )
  | ( ("std::time::Duration" | "time::Duration" | "Duration"),
      ("from_millis" | "from_secs" | "from_micros" | "from_nanos") )
    when Sla_error.is_rattle_compat () -> (
      match args with
      | [ a ] ->
          let (pre, a', _) = rw a in
          ( pre,
            expr ~span
              (Assoc_call ("__SlaDuration", member, [ a' ])),
            VOther (Struct_ty "__SlaDuration") )
      | _ -> err span "Duration constructor takes one argument")
  | (("std::mem" | "mem"), ("size_of" | "align_of"))
    when Sla_error.is_rattle_compat () -> (
      (* demo-95: mem::size_of::<T>() / align_of::<T>() for
         primitive T, folded to the byte count. *)
      let size =
        match turbo with
        | Some ("i8" | "u8" | "bool" | "i1") -> 1
        | Some ("i16" | "u16") -> 2
        | Some ("i32" | "u32" | "f32" | "char") -> 4
        | Some ("i64" | "u64" | "f64" | "usize" | "isize" | "ptr") -> 8
        | Some ("u128" | "i128") -> 16
        | Some other ->
            err span
              (Printf.sprintf
                 "mem::%s::<%s> is not modelled for                   non-primitive types in the slabob subset"
                 member other)
        | None ->
            err span
              (Printf.sprintf
                 "mem::%s needs a turbofish type in the                   slabob subset" member)
      in
      ( [],
        expr ~span (Int_lit (string_of_int size, None)),
        VOther (Prim Sa_types.U64) ))
  | ( ("std::cmp::Ordering" | "cmp::Ordering" | "Ordering"),
      ("Less" | "Equal" | "Greater") )
    when Sla_error.is_rattle_compat () ->
      (* demo-95: cmp::Ordering as an i64 tag (-1/0/1). *)
      ( [],
        expr ~span
          (Int_lit
             ( (match member with
                | "Less" -> "-1" | "Greater" -> "1" | _ -> "0"),
               None )),
        VOther i64_ty )
  | (("std::path::Path" | "path::Path" | "Path"), "new")
    when Sla_error.is_rattle_compat () -> (
      (* demo-95: Path::new(s) is the string view itself. *)
      match args with
      | [ a ] ->
          Sla_error.warn span
            "Path::new is modelled as the underlying string              view; Path methods are not modelled (downgrade)";
          let (pre, a', v) = rw a in
          (pre, a', v)
      | _ -> err span "Path::new takes one argument")
  | (("std::thread" | "thread"), "sleep") when Sla_error.is_rattle_compat () -> (
      match args with
      | [ a ] ->
          let (pre, a', _) = rw a in
          ( pre,
            expr ~span (Call ("__sla_thread_sleep", [ a' ])),
            VScalar (Prim Sa_types.Void) )
      | _ -> err span "thread::sleep takes one argument")
  | (("std::process" | "process"), "exit") when Sla_error.is_rattle_compat () -> (
      Sla_error.warn span
        "std::process::exit is downgraded to a panic in the \
         slabob subset (the exit code is not preserved)";
      match args with
      | [ a ] ->
          let (pre, a', _) = rw a in
          ( pre,
            expr ~span (Call ("__sla_process_exit", [ a' ])),
            VScalar (Prim Sa_types.Void) )
      | _ -> err span "process::exit takes one argument")
  | ("future", ("ready" | "defer_ready")) -> (
      match args with
      | [ a ] ->
          let (pre, a', av) = rw a in
          let elem =
            match av with
            | VScalar ty -> ty
            | VOther (Rc_ty _ | Box_ty _ as ty) -> ty
            | _ -> i64_ty
          in
          check_elem span elem;
          let kind = if member = "ready" then 0 else 2 in
          let stage = if member = "ready" then 2 else 0 in
          ( pre,
            fut_lit span ~kind ~stage
              ~value:(to_i64 span elem a') ~slots:[] ~child:None
              ~child2:None,
            VFut elem )
      | _ -> err span ("future::" ^ member ^ " takes one argument"))
  | ("future", "pending") ->
      let elem = turbo_elem () in
      ( [],
        fut_lit span ~kind:1 ~stage:0 ~value:(int_lit ~span 0)
          ~slots:[] ~child:None ~child2:None,
        VFut elem )
  | ("future", ("join2" | "select2")) -> (
      match args with
      | [ a; b ] ->
          let (pre, a', av) = rw a in
          let (pre2, b', _) = rw b in
          ignore (elem_of_vty span av);
          let kind = if member = "join2" then 3 else 4 in
          let elem =
            if member = "join2" then Struct_ty "__SlaPair"
            else Struct_ty "__SlaEither"
          in
          ( pre @ pre2,
            fut_lit span ~kind ~stage:0 ~value:(int_lit ~span 0)
              ~slots:[] ~child:(Some a') ~child2:(Some b'),
            VFut elem )
      | _ -> err span ("future::" ^ member ^ " takes two arguments"))
  | ("future", ("pair_left" | "pair_right" | "either_side"
                | "either_left" | "either_right")) -> (
      match args with
      | [ a ] ->
          let (pre, a', _) = rw a in
          let field =
            match member with
            | "pair_left" | "either_left" -> "left"
            | "pair_right" -> "right"
            | "either_side" -> "side"
            | _ -> "value"
          in
          (* either_left/right read the either value field *)
          let a'' =
            if member = "either_left" || member = "either_right" then
              expr ~span (Field (a', "value"))
            else expr ~span (Field (a', field))
          in
          (pre, a'', VScalar i64_ty)
      | _ -> err span ("future::" ^ member ^ " takes one argument"))
  | ("poll", "ready") -> (
      match args with
      | [ a ] ->
          let (pre, a', av) = rw a in
          let elem = match av with VScalar ty -> ty | _ -> i64_ty in
          ( pre,
            expr ~span
              (Struct_lit
                 ( "__SlaPoll",
                   [ ("ready", int_lit ~span 1);
                     ("value", to_i64 span elem a') ],
                   None )),
            VPoll elem )
      | _ -> err span "poll::ready takes one argument")
  | ("poll", "pending") ->
      ( [],
        expr ~span
          (Struct_lit
             ( "__SlaPoll",
               [ ("ready", int_lit ~span 0);
                 ("value", int_lit ~span 0) ],
               None )),
        VPoll (turbo_elem ()) )
  | ("poll", ("is_ready" | "is_pending" | "value")) -> (
      match args with
      | [ a ] ->
          let (pre, a', av) = rw a in
          let elem = match av with VPoll t -> t | _ -> i64_ty in
          (match member with
           | "value" ->
               (pre, of_i64 span elem (expr ~span (Field (a', "value"))),
                VScalar elem)
           | "is_ready" ->
               ( pre,
                 expr ~span
                   (Binary
                      (Eq, expr ~span (Field (a', "ready")),
                       int_lit ~span 1)),
                 VScalar bool_ty )
           | _ ->
               ( pre,
                 expr ~span
                   (Binary
                      (Ne, expr ~span (Field (a', "ready")),
                       int_lit ~span 1)),
                 VScalar bool_ty ))
      | _ -> err span ("poll::" ^ member ^ " takes one argument"))
  | ("task", "new") -> (
      match args with
      | [ a ] ->
          let (pre, a', av) = rw a in
          let elem = elem_of_vty span av in
          ( pre,
            expr ~span
              (Struct_lit
                 ( "__SlaTask",
                   [ ("fut", a'); ("ready", int_lit ~span 0);
                     ("result", int_lit ~span 0) ],
                   None )),
            VTask elem )
      | _ -> err span "task::new takes one argument")
  | ("task", ("poll" | "is_ready" | "state" | "result")) -> (
      match args with
      | [ a ] ->
          let (pre, a', av) = rw a in
          let elem = match av with VTask t -> t | _ -> i64_ty in
          (match member with
           | "poll" ->
               if not (is_place a') then
                 err span "task::poll needs a task place (a variable)";
               ( pre,
                 expr ~span
                   (Call
                      ( "__sla_task_poll",
                        [ expr ~span (Borrow a') ] )),
                 VScalar bool_ty )
           | "is_ready" ->
               ( pre,
                 expr ~span
                   (Binary
                      (Eq, expr ~span (Field (a', "ready")),
                       int_lit ~span 1)),
                 VScalar bool_ty )
           | "state" ->
               (pre, expr ~span (Field (a', "ready")), VScalar i64_ty)
           | _ ->
               ( pre,
                 extract span elem (expr ~span (Field (a', "fut"))),
                 (match elem with
                  | Struct_ty "__SlaPair" -> VPair
                  | Struct_ty "__SlaEither" -> VEither
                  | ty -> VScalar ty) ))
      | _ -> err span ("task::" ^ member ^ " takes one argument"))
  | ("executor", "new") -> (
      match args with
      | [ a ] -> (
          match a.edesc with
          | Array_lit elems ->
              let vname = fresh ctx "tasks" in
              let pre =
                [ stmt ~span
                    (Let
                       ( vname,
                         Some (Vec_ty task_struct_ty),
                         expr ~span (Assoc_call ("Vec", "new", [])) )) ]
              in
              let (pre2, pushes) =
                List.fold_left
                  (fun (pre, pushes) el ->
                     let (p, el', _) = rw el in
                     ( pre @ p,
                       pushes
                       @ [ stmt ~span
                             (Expr_stmt
                                (expr ~span
                                   (Method_call
                                      (ident ~span vname, "push",
                                       [ el' ])))) ] ))
                  ([], []) elems
              in
              ( pre @ pre2 @ pushes,
                expr ~span
                  (Struct_lit
                     ("__SlaExec", [ ("tasks", ident ~span vname) ],
                      None)),
                VExec )
          | Ident name -> (
              match lookup env name with
              | Some { bvty = VOther (Array_ty (_, n)); _ } ->
                  (* [let tasks = [t1, t2]; executor::new(tasks)] *)
                  let vname = fresh ctx "tasks" in
                  let pre =
                    [ stmt ~span
                        (Let
                           ( vname, Some (Vec_ty task_struct_ty),
                             expr ~span
                               (Assoc_call ("Vec", "new", [])) )) ]
                    @ List.init n (fun i ->
                          stmt ~span
                            (Expr_stmt
                               (expr ~span
                                  (Method_call
                                     ( ident ~span vname, "push",
                                       [ expr ~span
                                           (Index
                                              ( ident ~span name,
                                                int_lit ~span i )) ] )))))
                  in
                  ( pre,
                    expr ~span
                      (Struct_lit
                         ("__SlaExec", [ ("tasks", ident ~span vname) ],
                          None)),
                    VExec )
              | _ ->
                  let (pre, a', _) = rw a in
                  ( pre,
                    expr ~span
                      (Struct_lit
                         ("__SlaExec", [ ("tasks", a') ], None)),
                    VExec ))
          | _ ->
              let (pre, a', _) = rw a in
              ( pre,
                expr ~span
                  (Struct_lit
                     ("__SlaExec", [ ("tasks", a') ], None)),
                VExec ))
      | _ -> err span "executor::new takes one argument")
  | ("executor", "poll_one") -> (
      match args with
      | [ a; i ] ->
          let (pre, a', _) = rw a in
          let (pre2, i', _) = rw i in
          if not (is_place a') then
            err span "executor::poll_one needs an executor place";
          ( pre @ pre2,
            expr ~span
              (Call
                 ( "__sla_exec_poll_one",
                   [ expr ~span (Borrow a');
                     expr ~span (Cast (i', i64_ty)) ] )),
            VScalar bool_ty )
      | _ -> err span "executor::poll_one takes two arguments")
  | ("executor", "poll_ready_count") -> (
      match args with
      | [ a ] ->
          let (pre, a', _) = rw a in
          if not (is_place a') then
            err span "executor::poll_ready_count needs an executor place";
          ( pre,
            expr ~span
              (Call
                 ( "__sla_exec_poll_ready_count",
                   [ expr ~span (Borrow a') ] )),
            VScalar (Prim Sa_types.U64) )
      | _ -> err span "executor::poll_ready_count takes one argument")
  | ("Duration", "from_millis") -> (
      match args with
      | [ a ] ->
          let (pre, a', _) = rw a in
          ( pre,
            expr ~span (Cast (a', Prim Sa_types.U64)),
            VScalar (Prim Sa_types.U64) )
      | _ -> err span "Duration::from_millis takes one argument")
  | ("thread", "sleep") -> (
      match args with
      | [ a ] ->
          let (pre, a', _) = rw a in
          ( pre @ [ sleep_stmt span a' ],
            int_lit ~span 0,
            VScalar (Prim Sa_types.Void) )
      | _ -> err span "thread::sleep takes one argument (a Duration)")
  | ("Instant", "now") ->
      ( [],
        expr ~span
          (Cast
             ( expr ~span (Call ("sa_time_instant_ns", [])),
               Prim Sa_types.U64 )),
        VScalar (Prim Sa_types.U64) )
  | ("Box", "new") -> (
      match args with
      | [ a ] -> (
          (* slabob r8c GHA fix: a heterogeneous tuple literal
             payload is the generated tuple struct (the
             [Mutex::new] shape), not an array of the first
             element type. *)
          match (a.edesc, infer_ty ctx env a) with
          | Array_lit elems, Some (Generic_ty ("__SlaTuple", tys))
            when List.length elems = List.length tys ->
              let (pre, elems', _) =
                List.fold_left
                  (fun (pre, es, vs) e ->
                     let (p, e', v) = rw e in
                     (pre @ p, es @ [ e' ], vs @ [ v ]))
                  ([], [], []) elems
              in
              let tys' = List.map rewrite_ty tys in
              ignore (tuple_struct_ty tys');
              ( pre,
                expr ~span
                  (Assoc_call
                     ( "Box", "new",
                       [ expr ~span
                           (Struct_lit
                              ( tuple_struct_name tys',
                                List.mapi
                                  (fun i e ->
                                     (string_of_int i, e))
                                  elems',
                                None )) ] )),
                VOther (Box_ty (tuple_struct_ty tys')) )
          | _ -> (
              let (pre, a', av) = rw a in
              match av with
              | VFut elem ->
                  (* BT: Box<future<T>> is the future value
                     itself (the state struct is already a
                     heap-shaped aggregate; *boxed copies it
                     out). *)
                  (pre, a', VBoxFut elem)
              | _ ->
                  ( pre,
                    expr ~span (Assoc_call ("Box", "new", [ a' ])),
                    VOther (Box_ty (ty_of_vty av)) )))
      | _ -> err span "Box::new takes one argument")
  | (("Rc" | "Arc"), "new") -> (
      match args with
      | [ a ] -> (
          let kind = if tname = "Rc" then Rc else Arc in
          match (a.edesc, infer_ty ctx env a) with
          | Array_lit elems, Some (Generic_ty ("__SlaTuple", tys))
            when List.length elems = List.length tys ->
              let (pre, elems', _) =
                List.fold_left
                  (fun (pre, es, vs) e ->
                     let (p, e', v) = rw e in
                     (pre @ p, es @ [ e' ], vs @ [ v ]))
                  ([], [], []) elems
              in
              let tys' = List.map rewrite_ty tys in
              ignore (tuple_struct_ty tys');
              ( pre,
                expr ~span
                  (Assoc_call
                     ( tname, "new",
                       [ expr ~span
                           (Struct_lit
                              ( tuple_struct_name tys',
                                List.mapi
                                  (fun i e ->
                                     (string_of_int i, e))
                                  elems',
                                None )) ] )),
                VOther (Rc_ty (kind, tuple_struct_ty tys')) )
          | _ ->
              let (pre, a', av) = rw a in
              ( pre,
                expr ~span (Assoc_call (tname, "new", [ a' ])),
                VOther (Rc_ty (kind, rewrite_ty (ty_of_vty av))) ))
      | _ -> err span (tname ^ "::new takes one argument"))
  | ("Chan", "new") -> (
      match args with
      | [ cap ] ->
          let elem =
            match ctx.chan_hint with
            | Some elem -> elem
            | None ->
                err span
                  "cannot infer the Chan element type of \
                   Chan::new (annotate the binding, e.g. \
                   let ch: Chan<u64> = Chan::new(1);)"
          in
          ignore (register_chan_payload ctx span elem);
          let (pre, cap', _) = rw cap in
          ( pre,
            expr ~span
              (Call
                 ( "__sla_chan_make",
                   [ expr ~span
                       (Cast (cap', Prim Sa_types.U64)) ] )),
            VChan elem )
      | _ -> err span "Chan::new takes one capacity argument")
  | ("String", "new") -> (
      match args with
      | [] ->
          ( [],
            expr ~span (Assoc_call ("String", "new", [])),
            VScalar (Prim Sa_types.Ptr) )
      | _ -> err span "String::new takes no arguments")
  | ("Mutex", "new") -> (
      match args with
      | [ a ] ->
          (* slabob r7e: Mutex<T> for non-scalar T.  The
             payload rides in a generated holder behind
             [Rc::into_raw] in the [data] word, so
             tuple/Vec/String/Result/
             struct elements need only element-type modelling:
             the annotation hint wins, a tuple literal infers
             a tuple element from its fields, other values
             infer from their classification.  Uninferrable
             or unmodelled elements reject loudly instead of
             silently boxing them as an i64 word. *)
          let elem_ty_of_vty = function
            | VScalar ty -> ty
            | VOther ty when ty <> i64_ty -> ty
            | VMutex e -> Generic_ty ("Mutex", [ e ])
            | VChan e -> Generic_ty ("Chan", [ e ])
            | VDyn t -> Struct_ty ("__BtDyn_" ^ t)
            | _ ->
                err span
                  "cannot infer the Mutex element type in the \
                   async subset (annotate the binding, e.g. \
                   let m: Mutex<Vec<i64>> = Mutex::new(v); \
                   future/task/guard elements are not modelled)"
          in
          let mutex_hint =
            match ctx.bt_mutex_hint with
            | Some (Struct_ty n) -> (
                match expand_alias_ty n [] with
                | Some rhs -> Some rhs
                | None -> ctx.bt_mutex_hint)
            | Some (Generic_ty (n, args)) -> (
                match expand_alias_ty n args with
                | Some rhs -> Some rhs
                | None -> ctx.bt_mutex_hint)
            | hint -> hint
          in
          let (pre, a', elem) =
            match (mutex_hint, a.edesc) with
            | Some (Generic_ty ("__SlaTuple", tys)), Array_lit elems
              when List.length elems = List.length tys ->
                let (pre, elems', _) =
                  List.fold_left
                    (fun (pre, es, vs) e ->
                       let (p, e', v) = rw e in
                       (pre @ p, es @ [ e' ], vs @ [ v ]))
                    ([], [], []) elems
                in
                let tys' = List.map rewrite_ty tys in
                ignore (tuple_struct_ty tys');
                ( pre,
                  expr ~span
                    (Struct_lit
                       ( tuple_struct_name tys',
                         List.mapi
                           (fun i e -> (string_of_int i, e))
                           elems',
                         None )),
                  Generic_ty ("__SlaTuple", tys) )
            | Some (Array_ty _ as hint), Array_lit _ ->
                let (pre, a', _) = rw a in
                (pre, a', hint)
            | Some _, Array_lit _ ->
                err span
                  "Mutex::new tuple literal element type is \
                   not a tuple type in the async subset \
                   (an opaque type-alias element does not \
                   expand; annotate Mutex<(...)> with the \
                   tuple type)"
            | None, Array_lit elems ->
                (* slabob r7f: each tuple field infers from
                   its own classification, a nested tuple
                   literal recurses, and a field that is not
                   inferable at the construction site
                   ([Vec::new()], [None], an unknown-typed
                   value) takes its type from a cross-use
                   hint ([job.3 = split(..)] in the rest of
                   the block) or rejects loudly naming the
                   field. *)
                let rec rw_field idx (e : expr) =
                  let hint =
                    match idx with
                    | Some i ->
                        List.assoc_opt i ctx.bt_mutex_field_hints
                    | None -> None
                  in
                  let field_err what =
                    err e.espan
                      (Printf.sprintf
                         "cannot infer the Mutex tuple field \
                          %s type in the async subset (%s; \
                          annotate the binding, e.g. let m: \
                          Mutex<(i64, Vec<i64>)> = \
                          Mutex::new((0, Vec::new())); a \
                          later guard assignment \
                          [g.%s = value] or push also fixes \
                          the type)"
                         (match idx with
                          | Some i -> string_of_int i
                          | None -> "nested")
                         what
                         (match idx with
                          | Some i -> string_of_int i
                          | None -> "N"))
                  in
                  match e.edesc with
                  | Array_lit fields when fields <> [] ->
                      Sla_error.warn e.espan
                        "nested tuple/array literal in a                          Mutex element read as a tuple                          (ambiguous form)";
                      let (pre, fields', tys) =
                        List.fold_left
                          (fun (pre, es, tys) fe ->
                             let (p, fe', ty) =
                               rw_field None fe
                             in
                             (pre @ p, es @ [ fe' ], tys @ [ ty ]))
                          ([], [], []) fields
                      in
                      let tys' = List.map rewrite_ty tys in
                      ignore (tuple_struct_ty tys');
                      ( pre,
                        expr ~span
                          (Struct_lit
                             ( tuple_struct_name tys',
                               List.mapi
                                 (fun i fe ->
                                    (string_of_int i, fe))
                                 fields',
                               None )),
                        Generic_ty ("__SlaTuple", tys) )
                  | Assoc_call ("Vec", ("new" | "with_capacity"), _)
                  | None_ctor -> (
                      match hint with
                      | Some ty ->
                          Sla_error.warn e.espan
                            "Mutex tuple field type inferred                              from a later guard assignment/push                              (cross-use inference; other array                              elements assumed the same type)";
                          let (pre, e', _) = rw e in
                          (pre, e', ty)
                      | None ->
                          field_err
                            "an empty Vec/None carries no \
                             element type")
                  | Some_ctor _ | Ok_ctor _ | Err_ctor _
                    when infer_ty ctx env e = None -> (
                      match hint with
                      | Some ty ->
                          let (pre, e', _) = rw e in
                          (pre, e', ty)
                      | None ->
                          field_err
                            "the constructor payload type is \
                             not inferable")
                  | _ ->
                      let (pre, e', v) = rw e in
                      let ty =
                        match v with
                        | VScalar ty -> ty
                        | VOther ty when ty <> i64_ty -> ty
                        | VMutex elem ->
                            Generic_ty ("Mutex", [ elem ])
                        | VChan elem -> Generic_ty ("Chan", [ elem ])
                        | VDyn t -> Struct_ty ("__BtDyn_" ^ t)
                        | _ -> (
                            match infer_ty ctx env e with
                            | Some ty when ty <> i64_ty -> ty
                            | _ -> (
                                match hint with
                                | Some ty -> ty
                                | None ->
                                    field_err
                                      "the field value type is \
                                       not inferable; \
                                       future/task/guard \
                                       elements are not \
                                       modelled"))
                      in
                      (* slabob r8c GHA fix round 2: the
                         [rw] classification of a [&]/[&mut]
                         field is the pointee's, so re-wrap
                         it: bob's [Mutex<(usize, &mut
                         Vec<..>, ..)>] field is one borrow
                         word, not an inline Vec home (the
                         guard side already lays it out as
                         the borrow word). *)
                      let ty =
                        match (e.edesc, ty) with
                        | Ref _, (Ref_ty _ | Mut_ref_ty _) -> ty
                        | Ref _, _ -> Ref_ty ty
                        | Ref_mut _, (Ref_ty _ | Mut_ref_ty _) -> ty
                        | Ref_mut _, _ -> Mut_ref_ty ty
                        | _ -> ty
                      in
                      (pre, e', ty)
                in
                let (pre, elems', tys) =
                  List.fold_left
                    (fun (pre, es, tys) (i, e) ->
                       let (p, e', ty) = rw_field (Some i) e in
                       (pre @ p, es @ [ e' ], tys @ [ ty ]))
                    ([], [], [])
                    (List.mapi (fun i e -> (i, e)) elems)
                in
                let tys' = List.map rewrite_ty tys in
                ignore (tuple_struct_ty tys');
                ( pre,
                  expr ~span
                    (Struct_lit
                       ( tuple_struct_name tys',
                         List.mapi
                           (fun i e -> (string_of_int i, e))
                           elems',
                         None )),
                  Generic_ty ("__SlaTuple", tys) )
            | Some hint, _ ->
                let (pre, a', _) = rw a in
                (pre, a', hint)
            | None, Assoc_call ("Vec", ("new" | "with_capacity"), _)
            | None, None_ctor -> (
                (* slabob r7f: a direct empty-Vec element
                   takes a cross-use hint ([*g = value] /
                   [g.push(x)] through a guard) when the
                   binding is let-bound; otherwise the r7e
                   loud boundary stands. *)
                match
                  List.assoc_opt 0 ctx.bt_mutex_field_hints
                with
                | Some ty ->
                    Sla_error.warn span
                      "Mutex element type inferred from a                        later guard assignment/push (cross-use                        inference)";
                    let (pre, a', _) = rw a in
                    (pre, a', ty)
                | None ->
                    err span
                      "cannot infer the Mutex element type of \
                       Mutex::new(Vec::new()) in the async \
                       subset (annotate the binding, e.g. \
                       let m: Mutex<Vec<i64>> = \
                       Mutex::new(Vec::new());)")
            | None, _ ->
                let (pre, a', av) = rw a in
                let elem =
                  match av with
                  | VOther ty when ty = i64_ty -> (
                      match infer_ty ctx env a with
                      | Some ty when ty <> i64_ty -> ty
                      | _ -> elem_ty_of_vty av)
                  | _ -> elem_ty_of_vty av
                in
                let elem =
                  match (a.edesc, elem) with
                  | Ref _, (Ref_ty _ | Mut_ref_ty _) -> elem
                  | Ref _, _ -> Ref_ty elem
                  | Ref_mut _, (Ref_ty _ | Mut_ref_ty _) -> elem
                  | Ref_mut _, _ -> Mut_ref_ty elem
                  | _ -> elem
                in
                (pre, a', elem)
          in
          (match elem with
           | Ty_var _ | Closure_ty _ ->
               err span
                 "Mutex element type is not modelled in the \
                  async subset (generic/closure element)"
           | _ -> ());
          if
            not
              (List.exists
                 (fun e ->
                    mutex_struct_name e = mutex_struct_name elem)
                 ctx.bt_mutex_elems)
          then ctx.bt_mutex_elems <- elem :: ctx.bt_mutex_elems;
          let hname = fresh ctx "mutexh" in
          let pre =
            pre
            @ [ stmt ~span (Let (hname, Some i64_ty, int_lit ~span 0));
                stmt ~span
                  (Expr_stmt
                     (expr ~span
                        (Call
                           ( "sa_sync_mutex_new",
                             [ expr ~span (Ref (ident ~span hname)) ] )))) ]
          in
          ( pre,
            expr ~span
              (Struct_lit
                 ( mutex_struct_name elem,
                   [ ("handle", ident ~span hname);
                     ( "data",
                       expr ~span
                         (Cast
                            ( expr ~span
                                (Assoc_call
                                   ( "Rc", "into_raw",
                                     [ expr ~span
                                         (Assoc_call
                                            ( "Rc", "new",
                                              [ expr ~span
                                                  (Struct_lit
                                                     ( mutex_payload_name
                                                         elem,
                                                       [ ("v", a') ],
                                                       None )) ] ))
                                     ] )),
                              i64_ty )) ) ],
                   None )),
            VMutex elem )
      | _ -> err span "Mutex::new takes one argument")
  | ("thread", "spawn")
    when (match args with
          | [ { edesc = Borrow { edesc = Closure _; _ }; _ } ] -> true
          | _ -> false) -> (
      match args with
      | [ clo ] ->
          let (cparams, cbody) =
            match clo.edesc with
            | Closure (ps, body) -> (ps, body)
            | Borrow { edesc = Closure (ps, body); _ } -> (ps, body)
            | _ ->
                err span
                  "thread::spawn takes a move closure \
                   (^|| ...) in the async subset"
          in
          if cparams <> [] then
            err span "thread::spawn closure takes no parameters";
          (* Captures: idents in the body bound in [env]. *)
          let rec idents (e : expr) acc =
            match e.edesc with
            | Ident n -> if List.mem n acc then acc else n :: acc
            | Call (_, es) | Apply (_, es) ->
                List.fold_left (fun a x -> idents x a) acc es
            | Method_call (r, _, es) ->
                List.fold_left (fun a x -> idents x a) (idents r acc) es
            | Assoc_call (_, _, es) ->
                List.fold_left (fun a x -> idents x a) acc es
            | Binary (_, a, b) -> idents b (idents a acc)
            | Unary (_, a) | Cast (a, _) | Ref a | Ref_mut a | Borrow a
            | Deref a | Try a | Await a | Some_ctor a | Ok_ctor a
            | Err_ctor a -> idents a acc
            | Field (a, _) -> idents a acc
            | Index (a, i) -> idents i (idents a acc)
            | Struct_lit (_, fs, u) ->
                let acc =
                  List.fold_left (fun a (_, x) -> idents x a) acc fs
                in
                (match u with Some u -> idents u acc | None -> acc)
            | Array_lit es ->
                List.fold_left (fun a x -> idents x a) acc es
            | If_expr (c, t, el) ->
                let acc = idents c acc in
                let acc =
                  match t.tail with Some x -> idents x acc | None -> acc
                in
                (match el with
                 | Some b -> (
                     match b.tail with
                     | Some x -> idents x acc
                     | None -> acc)
                 | None -> acc)
            | _ -> acc
          in
          let caps =
            List.filter_map
              (fun n ->
                 match lookup env n with
                 | Some b -> Some b
                 | None -> None)
              (List.rev (idents cbody []))
          in
          let entry = fresh ctx "spawn_entry" in
          let arg_struct = fresh ctx "SpawnArg" in
          let cap_fields =
            List.map
              (fun b ->
                 ("cap_" ^ b.bname, rewrite_ty (ty_of_vty b.bvty)))
              caps
          in
          ctx.bt_decls <-
            Struct
              { sname = arg_struct; stparams = []; sopaque = false; sunion = false;
                sfields = cap_fields; sspan = span }
            :: ctx.bt_decls;
          let entry_env =
            List.map (fun b -> { b with bloc = LPlain }) caps
          in
          let (body_pre, body', _) =
            rw_expr ctx Sync entry_env ~allow_await:false cbody
          in
          let entry_stmts =
            [ stmt ~span
                (Let
                   ( "__bt_packed",
                     Some (Rc_ty (Rc, Struct_ty arg_struct)),
                     expr ~span
                       (Cast
                          ( ident ~span "__bt_arg",
                            Rc_ty (Rc, Struct_ty arg_struct) )) )) ]
            @ List.map
                (fun b ->
                   stmt ~span
                     (Let
                        ( b.bname,
                          Some (rewrite_ty (ty_of_vty b.bvty)),
                          expr ~span
                            (Field
                               (ident ~span "__bt_packed",
                                "cap_" ^ b.bname)) )))
                caps
            @ body_pre
            @ [ stmt ~span (Expr_stmt body') ]
          in
          ctx.bt_decls <-
            Func
              { fname = entry; ftparams = [];
                params =
                  [ { pname = "__bt_arg"; pty = i64_ty;
                      pborrow = false; pref = false; pmut = false; pstr = false } ];
                ret_ty = i64_ty; ret_borrow_origin = None;
                body =
                  { stmts = entry_stmts;
                    tail = Some (int_lit ~span 0) };
                is_extern = false; is_proto = false;
                is_variadic = false; va_name = None; fcaps = None;
                ffails = None; is_async = false; fpub = false; fno_mangle = false; fspan = span }
            :: ctx.bt_decls;
          let packed = fresh ctx "packed" in
          let cap_exprs =
            List.map
              (fun b ->
                 let (_, e', _) =
                   rw_expr ctx mode env ~allow_await:false
                     (ident ~span b.bname)
                 in
                 ("cap_" ^ b.bname, e'))
              caps
          in
          let pre =
            [ stmt ~span
                (Let
                   ( packed,
                     Some (Rc_ty (Rc, Struct_ty arg_struct)),
                     expr ~span
                       (Assoc_call
                          ( "Rc", "new",
                            [ expr ~span
                                (Struct_lit (arg_struct, cap_exprs, None)) ] )) ));
              ]
          in
          ( pre,
            expr ~span
              (Call
                 ( "__bt_thr_spawn_" ^ entry,
                   [ expr ~span
                       (Cast
                          ( expr ~span
                              (Assoc_call
                                 ( "Rc", "into_raw",
                                   [ ident ~span packed ] )),
                            i64_ty )) ] )),
            VJoin )
      | _ -> err span "thread::spawn takes one argument")
  | _ ->
      let (pre, args', _) = rw_args () in
      (pre, expr ~span (Assoc_call (tname, member, args')), VOther i64_ty)

and rw_go_spawn ctx mode env span supervised call =
  (match mode with
   | Async _ ->
       err span
         "go spawn inside an async fn is not in the \\
          go/Chan subset"
   | Sync -> ());
  ctx.go_chan_used <- true;
  let (name, args) =
    match call.edesc with
    | Call (name, args) -> (name, args)
    | Apply _ ->
        err span
          "go spawn through a function value is not in the \\
           go/Chan subset yet"
    | Method_call _ ->
        err span
          "go spawn of a method call is not in the go/Chan \\
           subset yet"
    | _ -> err span "go operand is not a call expression"
  in
  let (params, _ret, is_async, is_extern) =
    if name = "__sla_monitor_worker" then
      ( [ { pname = "h"; pty = Prim Sa_types.U64;
            pborrow = false; pref = false; pmut = false; pstr = false };
          { pname = "ch"; pty = Prim Sa_types.U64;
            pborrow = false; pref = false; pmut = false; pstr = false } ],
        Prim Sa_types.Void, false, false )
    else
      match Hashtbl.find_opt ctx.fn_sigs name with
      | Some sig_ -> sig_
      | None ->
          err span
            (Printf.sprintf
               "go spawn target '%s' is not a declared \\
                function in the go/Chan subset" name)
  in
  if is_async then
    err span
      "go spawn of an async fn is rejected (original R1: \\
       drive it with sched_block_on_timeout inside a sync \\
       goroutine entry)";
  if is_extern then
    err span "go spawn of an extern fn is not in the go/Chan subset";
  if List.length params <> List.length args then
    err span
      (Printf.sprintf "go spawn of %s takes %d arguments" name
         (List.length params));
  List.iter
    (fun (prm : param) ->
       if prm.pborrow || prm.pref then
         err span
           "go spawn target takes a borrowed parameter \
            (GoNonWordParam)")
    params;
  List.iter
    (fun a ->
       match a.edesc with
       | Borrow _ | Ref _ | Ref_mut _ ->
           err span
             "go spawn argument is a borrow crossing the \\
              goroutine boundary (GoNonWordParam)"
       | _ -> ())
    args;
  let (pre, args') =
    List.fold_left
      (fun (pre, acc) a ->
         let (p, a', _) =
           rw_expr ctx mode env ~allow_await:true a
         in
         (pre @ p, acc @ [ a' ]))
      ([], []) args
  in
  let entry = fresh ctx "go_entry" in
  let arg_struct = fresh ctx "GoArg" in
  let arg_fields =
    List.mapi
      (fun i (prm : param) ->
         (Printf.sprintf "a%d" i, rewrite_ty prm.pty))
      params
    @ [ ("task", Prim Sa_types.U64) ]
  in
  ctx.bt_decls <-
    Struct
      { sname = arg_struct; stparams = []; sopaque = false; sunion = false;
        sfields = arg_fields;
        sspan = span }
    :: ctx.bt_decls;
  let entry_stmts =
    [ stmt ~span
        (Let
           ( "__go_packed",
             Some (Rc_ty (Rc, Struct_ty arg_struct)),
             expr ~span
               (Cast
                  ( ident ~span "__go_arg",
                    Rc_ty (Rc, Struct_ty arg_struct) )) )) ]
    @ List.mapi
        (fun i (prm : param) ->
           stmt ~span
             (Let
                ( prm.pname, Some (rewrite_ty prm.pty),
                  expr ~span
                    (Field
                       ( ident ~span "__go_packed",
                         Printf.sprintf "a%d" i )) )))
        params
    @ [ stmt ~span
          (Let
             ( "__go_prev_trap", Some (Prim Sa_types.U64),
               expr ~span
                 (Call
                    ( "__sla_go_trap_arm",
                      [ if supervised then
                          expr ~span
                            (Field
                               ( ident ~span "__go_packed", "task" ))
                        else int_lit ~span 0 ] )) ));
        stmt ~span
          (Expr_stmt
             (expr ~span
                (Call
                   ( name,
                     List.map
                       (fun (prm : param) -> ident ~span prm.pname)
                       params ))));
        stmt ~span
          (Expr_stmt
             (expr ~span
                (Call
                   ( "__sla_go_trap_disarm",
                     [ ident ~span "__go_prev_trap" ] ))));
        stmt ~span
          (Expr_stmt
             (expr ~span
                (Call
                   ( "__sla_go_done",
                     [ expr ~span
                         (Field (ident ~span "__go_packed", "task")) ]
                   )))) ]
  in
  ctx.bt_decls <-
    Func
      { fname = entry; ftparams = [];
        params =
          [ { pname = "__go_arg"; pty = i64_ty; pborrow = false;
              pref = false; pmut = false; pstr = false } ];
        ret_ty = i64_ty; ret_borrow_origin = None;
        body = { stmts = entry_stmts; tail = Some (int_lit ~span 0) };
        is_extern = false; is_proto = false; is_variadic = false;
        va_name = None; fcaps = None; ffails = None;
        is_async = false; fpub = false; fno_mangle = false;
        fspan = span }
    :: ctx.bt_decls;
  let task = fresh ctx "gotask" in
  let packed = fresh ctx "gopacked" in
  let thr = fresh ctx "gothr" in
  let pre =
    pre
    @ [ stmt ~span
          (Let
             ( task, Some (Prim Sa_types.U64),
               expr ~span
                 (Call
                    ( "__sla_go_task_new",
                      [ int_lit ~span (if supervised then 1 else 0) ]
                    )) ));
        stmt ~span
          (Let
             ( packed, Some (Rc_ty (Rc, Struct_ty arg_struct)),
               expr ~span
                 (Assoc_call
                    ( "Rc", "new",
                      [ expr ~span
                          (Struct_lit
                             ( arg_struct,
                               List.mapi
                                 (fun i a' ->
                                    (Printf.sprintf "a%d" i, a'))
                                 args'
                               @ [ ("task", ident ~span task) ],
                               None )) ] )) ));
        stmt ~span
          (Let
             ( thr, Some i64_ty,
               expr ~span
                 (Call
                    ( "__bt_thr_spawn_" ^ entry,
                      [ expr ~span
                          (Cast
                             ( expr ~span
                                 (Assoc_call
                                    ( "Rc", "into_raw",
                                      [ ident ~span packed ] )),
                               i64_ty )) ] )) ));
        stmt ~span
          (Expr_stmt
             (expr ~span
                (Call
                   ( "__sla_go_task_set_thr",
                     [ ident ~span task; ident ~span thr ] )))) ]
  in
  (pre, ident ~span task, VGoHandle)

and rw_select ctx mode env span arms : stmt list =
  ctx.go_chan_used <- true;
  let defaults =
    List.filter (fun a -> a.skind = Sel_default) arms
  in
  let timeouts =
    List.filter_map
      (fun a ->
         match a.skind with Sel_timeout e -> Some e | _ -> None)
      arms
  in
  if List.length defaults > 1 then
    err span "select with more than one default arm";
  if List.length timeouts > 1 then
    err span "select with more than one timeout arm";
  (match mode with
   | Async _ ->
       if defaults = [] then
         err span
           "blocking select inside an async fn is not in \\
            the go/Chan subset (original R2: only select \\
            with default is non-blocking)";
       if timeouts <> [] then
         err span
           "select timeout inside an async fn is not in \\
            the go/Chan subset"
   | Sync -> ());
  let chosen = fresh ctx "selchosen" in
  let if_stmt cond stmts =
    stmt ~span
      (Expr_stmt
         (expr ~span
            (If_expr (cond, { stmts; tail = None }, None))))
  in
  let chosen_is n =
    expr ~span (Binary (Eq, ident ~span chosen, int_lit ~span n))
  in
  (* Per-arm prepared state. *)
  let arm_infos =
    List.mapi
      (fun i (arm : select_arm) ->
         match arm.skind with
         | Sel_recv (ch, names) ->
             let (pre, ch', cv) =
               rw_expr ctx mode env ~allow_await:false ch
             in
             let elem =
               match cv with
               | VChan elem -> elem
               | _ ->
                   err span
                     "select recv case channel is not a \\
                      Chan<T> in the go/Chan subset"
             in
             ignore (register_chan_payload ctx span elem);
             let chname = fresh ctx "selchan" in
             let valname = fresh ctx "selval" in
             let closedname = fresh ctx "selclosed" in
             let pre =
               pre
               @ [ stmt ~span
                     (Let (chname, Some (Prim Sa_types.U64), ch'));
                   stmt ~span
                     (Let
                        ( valname, Some (rewrite_ty elem),
                          chan_zero_expr ctx span elem ));
                   stmt ~span
                     (Let
                        ( closedname, Some bool_ty,
                          bool_lit ~span false )) ]
             in
             (i, arm, Some elem, names, pre, chname, valname,
              closedname, None)
         | Sel_send (ch, value) ->
             let (pre, ch', cv) =
               rw_expr ctx mode env ~allow_await:false ch
             in
             let elem =
               match cv with
               | VChan elem -> elem
               | _ ->
                   err span
                     "select send case channel is not a \\
                      Chan<T> in the go/Chan subset"
             in
             let (pre2, value', _) =
               rw_expr ctx mode env ~allow_await:false value
             in
             let (pack_pre, w0, w1) =
               chan_pack ctx span elem value'
             in
             let chname = fresh ctx "selchan" in
             let pre =
               pre @ pre2
               @ [ stmt ~span
                     (Let (chname, Some (Prim Sa_types.U64), ch')) ]
               @ pack_pre
             in
             (i, arm, Some elem, [], pre, chname, "", "",
              Some (w0, w1))
         | Sel_default | Sel_timeout _ ->
             (i, arm, None, [], [], "", "", "", None))
      arms
  in
  let pre =
    List.concat_map (fun (_, _, _, _, pre, _, _, _, _) -> pre) arm_infos
  in
  let deadline_pre, deadline_name =
    match timeouts with
    | [ ns ] ->
        let (pre, ns', _) =
          rw_expr ctx mode env ~allow_await:false ns
        in
        let dname = fresh ctx "seldeadline" in
        ( pre
          @ [ stmt ~span
                (Let
                   ( dname, Some i64_ty,
                     expr ~span
                       (Binary
                          ( Add,
                            expr ~span
                              (Cast
                                 ( expr ~span
                                     (Call ("sa_time_instant_ns", [])),
                                   i64_ty )),
                            expr ~span (Cast (ns', i64_ty)) )) )) ],
          Some dname )
    | _ -> ([], None)
  in
  let try_stmts =
    List.concat_map
      (fun (i, arm, elem, _names, _pre, chname, valname, closedname,
            words) ->
         match (arm.skind, elem) with
         | Sel_recv _, Some elem ->
             let words_name = fresh ctx "selwords" in
             let (unpack_pre, value') =
               chan_unpack ctx span elem
                 (expr ~span (Field (ident ~span words_name, "w0")))
                 (expr ~span (Field (ident ~span words_name, "w1")))
             in
             [ if_stmt (chosen_is (-3))
                 [ stmt ~span
                     (Let
                        ( words_name,
                          Some (Struct_ty "__SlaChanWords"),
                          expr ~span
                            (Call
                               ( "__sla_chan_try_recv",
                                 [ ident ~span chname ] )) ));
                   if_stmt
                     (expr ~span
                        (Field (ident ~span words_name, "ready")))
                     (unpack_pre
                      @ [ stmt ~span
                            (Place_assign
                               (ident ~span valname, None, value'));
                          stmt ~span
                            (Place_assign
                               ( ident ~span closedname, None,
                                 expr ~span
                                   (Field
                                      ( ident ~span words_name,
                                        "closed" )) ));
                          stmt ~span
                            (Place_assign
                               ( ident ~span chosen, None,
                                 int_lit ~span i )) ]) ] ]
         | Sel_send _, Some _ -> (
             match words with
             | Some (w0, w1) ->
                 [ if_stmt (chosen_is (-3))
                     [ if_stmt
                         (expr ~span
                            (Binary
                               ( Eq,
                                 expr ~span
                                   (Call
                                      ( "__sla_chan_try_send",
                                        [ ident ~span chname; w0; w1 ]
                                      )),
                                 int_lit ~span 1 )))
                         [ stmt ~span
                             (Place_assign
                                ( ident ~span chosen, None,
                                  int_lit ~span i )) ] ] ]
             | None -> [])
         | _ -> [])
      arm_infos
  in
  let wait_stmts =
    [ if_stmt (chosen_is (-3))
        (match (defaults, deadline_name) with
         | _ :: _, _ ->
             [ stmt ~span
                 (Place_assign
                    (ident ~span chosen, None, int_lit ~span (-1))) ]
         | [], Some dname ->
             [ if_stmt
                 (expr ~span
                    (Binary
                       ( Ge,
                         expr ~span
                           (Cast
                              ( expr ~span
                                  (Call ("sa_time_instant_ns", [])),
                                i64_ty )),
                         ident ~span dname )))
                 [ stmt ~span
                     (Place_assign
                        ( ident ~span chosen, None,
                          int_lit ~span (-2) )) ];
               if_stmt (chosen_is (-3))
                 [ stmt ~span
                     (Expr_stmt
                        (expr ~span
                           (Call
                              ( "sa_task_sleep_ns",
                                [ int_lit ~span 100000 ] )))) ] ]
         | [], None ->
             [ stmt ~span
                 (Expr_stmt
                    (expr ~span
                       (Call
                          ( "sa_task_sleep_ns",
                            [ int_lit ~span 100000 ] )))) ]) ]
  in
  let dispatch =
    List.concat_map
      (fun (i, arm, elem, names, _pre, chname, valname, closedname,
            _words) ->
         let (code, binder_stmts, binder_env) =
           match (arm.skind, elem) with
           | Sel_recv _, Some elem ->
               let stmts =
                 match names with
                 | [ v ] when v <> "_" ->
                     [ stmt ~span
                         (Let (v, Some (rewrite_ty elem),
                               ident ~span valname)) ]
                 | [ v; c ] ->
                     (if v = "_" then []
                      else
                        [ stmt ~span
                            (Let (v, Some (rewrite_ty elem),
                                  ident ~span valname)) ])
                     @ (if c = "_" then []
                        else
                          [ stmt ~span
                              (Let (c, Some bool_ty,
                                    ident ~span closedname)) ])
                 | _ -> []
               in
               let env' =
                 (match names with
                  | [ v ] when v <> "_" ->
                      [ { bname = v; bvty = vty_of_ty elem;
                          bloc = LPlain } ]
                  | [ v; c ] ->
                      (if v = "_" then []
                       else
                         [ { bname = v; bvty = vty_of_ty elem;
                             bloc = LPlain } ])
                      @ (if c = "_" then []
                         else
                           [ { bname = c;
                               bvty = VScalar bool_ty;
                               bloc = LPlain } ])
                  | _ -> [])
                 @ env
               in
               (i, stmts, env')
           | Sel_default, _ -> (-1, [], env)
           | Sel_timeout _, _ -> (-2, [], env)
           | Sel_send _, _ ->
               ( i,
                 [ stmt ~span
                     (Expr_stmt
                        (expr ~span
                           (Call
                              ( "__sla_chan_rendezvous_ack",
                                [ ident ~span chname ] )))) ],
                 env )
           | _ -> (i, [], env)
         in
         let body' = rw_block ctx mode binder_env arm.selbody in
         [ if_stmt (chosen_is code)
             (binder_stmts
              @ [ stmt ~span (Block_stmt body') ]) ])
      arm_infos
  in
  let arm_exits (a : select_arm) =
    match List.rev a.selbody.stmts with
    | { sdesc = Return _ | Break | Continue; _ } :: _ -> true
    | _ -> false
  in
  let tail_guard =
    if arms <> [] && List.for_all arm_exits arms then
      [ stmt ~span
          (Expr_stmt
             (expr ~span (Call ("panic", [ int_lit ~span 9406 ])))) ]
    else []
  in
  pre @ deadline_pre
  @ [ stmt ~span (Let (chosen, Some i64_ty, int_lit ~span (-3)));
      stmt ~span
        (While
           ( chosen_is (-3),
             { stmts = try_stmts @ wait_stmts; tail = None } )) ]
  @ dispatch @ tail_guard

and rw_block ctx mode env (b : block) : block =
  match mode with
  | Async _ ->
      (* Plain (await-free) block inside a segment: rewrite
         statements with slot locations. *)
      let (stmts, env') = rw_stmts_plain ctx mode env b.stmts in
      let tail =
        match b.tail with
        | Some t ->
            let (pre, t', _) =
              rw_expr ctx mode env' ~allow_await:false t
            in
            Some (pre, t')
        | None -> None
      in
      (match tail with
       | Some (pre, t') -> { stmts = stmts @ pre; tail = Some t' }
       | None -> { stmts; tail = None })
  | Sync ->
      let (stmts, env') = rw_stmts_plain ctx mode env b.stmts in
      (* BT: guards declared in this block unlock at block
         exit (after the tail value is materialised). *)
      let guards =
        List.filter
          (fun b ->
             (match b.bvty with VGuard _ -> true | _ -> false)
             && b.bloc = LPlain
             && not
                  (List.exists
                     (fun o -> o.bname = b.bname && o.bvty = b.bvty)
                     env))
          env'
      in
      let unlocks =
        List.map
          (fun b ->
             stmt
               (Expr_stmt
                  (expr
                     (Call
                        ( "sa_sync_mutex_unlock",
                          [ expr (Field (ident b.bname, "handle")) ] )))))
          guards
      in
      (match b.tail with
       | Some t ->
           let (pre, t', tv) =
             rw_expr ctx mode env' ~allow_await:true t
           in
           if unlocks = [] then { stmts = stmts @ pre; tail = Some t' }
           else if
             (* A void tail (an [if] without [else] as the
                block tail, a void call) cannot be materialised
                into a binding; run it as a statement, then
                unlock.  This is the guard-block shape
                [{ let g = m.lock(); if c { return; } }]. *)
             (match t'.edesc with
              | If_expr (_, _, None) -> true
              | _ -> tv = VScalar (Prim Sa_types.Void))
           then
             { stmts =
                 stmts @ pre @ [ stmt (Expr_stmt t') ] @ unlocks;
               tail = None }
           else
             let tname = fresh ctx "tail" in
             { stmts =
                 stmts @ pre
                 @ [ stmt (Let (tname, None, t')) ] @ unlocks;
               tail = Some (ident tname) }
       | None -> { stmts = stmts @ unlocks; tail = None })

(* Rewrite a statement list in a plain context: sync code, or
   an await-free region of an async segment.  Returns the
   rewritten statements and the extended environment. *)
and rw_stmts_plain ctx mode env stmts : stmt list * binding list =
  let allow_await = match mode with Sync -> true | Async _ -> false in
  let rec go env acc = function
    | [] -> (List.rev acc, env)
    | (s : stmt) :: rest ->
        let span = s.sspan in
        (match s.sdesc with
         | Let (name, ann, init) | Let_const (name, ann, init) ->
             (* BT dyn construction: [let o: Rc<dyn T> =
                Rc::new(Concrete { ... })] (Box<dyn T> same,
                Arc<dyn T> with an Arc outer handle since the
                face3 ownership audit) builds the fat pointer;
                the concrete payload is heap-copied behind an
                Rc whose base rides in [data] and is released
                by the generated per-trait drop fn when the
                outer handle's count reaches zero.  A Weak<dyn
                T> annotation is not a construction site: it
                falls through to the ordinary lowering, which
                rejects it loudly. *)
             let dyn_ctor =
               match (ann, init.edesc) with
               | ( Some (Rc_ty (kind, elem)),
                   Assoc_call (("Rc" | "Box" | "Arc"), "new", [ payload ]) )
                 when is_dyn_struct elem && kind <> Weak ->
                   Some (kind, dyn_trait_of elem, payload)
               | ( Some (Box_ty elem),
                   Assoc_call (("Rc" | "Box" | "Arc"), "new", [ payload ]) )
                 when is_dyn_struct elem ->
                   Some (Rc, dyn_trait_of elem, payload)
               | _ -> None
             in
             let (pre, init', iv) =
               match dyn_ctor with
               | Some (outer_kind, trait, payload) ->
                   let concrete =
                     match payload.edesc with
                     | Struct_lit (n, _, _) -> n
                     | Generic_struct_lit (n, _, _, _) -> n
                     | Ident n -> (
                         match lookup env n with
                         | Some { bvty = VOther (Struct_ty sn); _ } -> sn
                         | _ ->
                             err span
                               "dyn construction payload type is \
                                not a known struct in the async \
                                subset")
                     | _ ->
                         err span
                           "dyn construction payload is not a \
                            struct value in the async subset"
                   in
                   let tag =
                     match Hashtbl.find_opt ctx.dyn_tags (trait, concrete) with
                     | Some tag -> tag
                     | None ->
                         err span
                           (Printf.sprintf
                              "no impl %s for %s (trait impls need \
                               a declared trait and impl)"
                              trait concrete)
                   in
                   if not (List.mem trait ctx.bt_dyn_used) then
                     ctx.bt_dyn_used <- trait :: ctx.bt_dyn_used;
                   let (pre, payload', _) =
                     rw_expr ctx mode env ~allow_await:false payload
                   in
                   ( pre,
                     expr ~span
                       (Assoc_call
                          ( (match outer_kind with
                             | Arc -> "Arc"
                             | Rc | Weak -> "Rc"),
                            "new",
                            [ expr ~span
                                (Struct_lit
                                   ( "__BtDyn_" ^ trait,
                                     [ ("tag", int_lit ~span tag);
                                       ( "data",
                                         expr ~span
                                             (Cast
                                                ( expr ~span
                                                    (Assoc_call
                                                       ( "Rc",
                                                         "into_raw",
                                                         [ expr ~span
                                                             (Assoc_call
                                                                ( "Rc",
                                                                  "new",
                                                                  [ payload' ] )) ] )),
                                                  i64_ty )) ) ],
                                     None )) ] )),
                     VOther
                       (Rc_ty (outer_kind, Struct_ty ("__BtDyn_" ^ trait))) )
               | None ->
                   let rec find_mutex = function
                     | Generic_ty ("Mutex", [ elem ]) -> Some elem
                     | Rc_ty (_, t) | Box_ty t | Vec_ty t | Ref_ty t
                     | Mut_ref_ty t | Slice_ty t | Array_ty (t, _) ->
                         find_mutex t
                     | Generic_ty (_, args) ->
                         List.find_map find_mutex args
                     | _ -> None
                   in
                   let saved_hint = ctx.bt_mutex_hint in
                   let saved_chan_hint = ctx.chan_hint in
                   let saved_field_hints =
                     ctx.bt_mutex_field_hints
                   in
                   (match ann with
                    | Some ty ->
                        ctx.bt_mutex_hint <- find_mutex ty;
                        (match ty with
                         | Generic_ty ("Chan", [ elem ]) ->
                             ctx.chan_hint <- Some elem
                         | _ -> ())
                    | None -> ());
                   (* slabob r7f: cross-use-site field hints
                      from the rest of this block for a
                      let-bound Mutex tuple construction
                      ([let jobs = [(..), (..)].map(Mutex::new)]
                      with [job.3 = split(..)] later). *)
                   if mutex_hint_shape init then begin
                     ctx.bt_mutex_field_hints <-
                       mutex_field_hints ctx env name rest;
                     (* slabob r8c GHA fix round 3: a later
                        call passing this binding to a
                        [&Mutex<T>] parameter fixes the
                        element type when the binding itself
                        is unannotated. *)
                     if ann = None then
                       match mutex_elem_hint ctx name rest with
                       | Some elem ->
                           Sla_error.warn span
                             "Mutex element type inferred                              from a later call argument                              (cross-use inference)";
                           ctx.bt_mutex_hint <- Some elem
                       | None -> ()
                   end;
                   let r = rw_expr ctx mode env ~allow_await init in
                   ctx.bt_mutex_hint <- saved_hint;
                   ctx.chan_hint <- saved_chan_hint;
                   ctx.bt_mutex_field_hints <- saved_field_hints;
                   r
             in
             (* Z1 dyn upcast: [let up: &dyn A = borrowed]
                where [borrowed: &dyn B] and [trait B: A]
                rewrites through a generated tag-translation
                function (dispatch tags are per-trait).  The
                fat pointer is non-owning, so copying it is
                sound; [Rc<dyn B>] -> [Rc<dyn A>] ownership
                transfer is not modelled and stays a loud
                type mismatch in the lowering. *)
             let (init', iv) =
               match (ann, iv) with
               | Some ty, VDyn sub when vty_of_ty ty <> iv -> (
                   match vty_of_ty ty with
                   | VDyn super_name ->
                       let rec is_super seen t =
                         t = super_name
                         || (not (List.mem t seen))
                            && List.exists
                                 (is_super (t :: seen))
                                 (match
                                    Hashtbl.find_opt
                                      ctx.trait_supers t
                                  with
                                  | Some ss -> ss
                                  | None -> [])
                       in
                       if not (is_super [] sub) then
                         err span
                           (Printf.sprintf
                              "cannot upcast dyn %s to dyn %s:                                '%s' is not a supertrait of '%s'"
                              sub super_name super_name sub);
                       List.iter
                         (fun t ->
                            if not (List.mem t ctx.bt_dyn_used)
                            then
                              ctx.bt_dyn_used <-
                                t :: ctx.bt_dyn_used)
                         [ sub; super_name ];
                       if
                         not
                           (List.mem (sub, super_name)
                              ctx.bt_dyn_upcasts)
                       then
                         ctx.bt_dyn_upcasts <-
                           (sub, super_name)
                           :: ctx.bt_dyn_upcasts;
                       ( expr ~span
                           (Call
                              ( "__bt_dyn_upcast_" ^ sub ^ "_"
                                ^ super_name,
                                [ init' ] )),
                         VDyn super_name )
                   | _ -> (init', iv))
               | _ -> (init', iv)
             in
             (* fix7-c (RattleDemos 90/91): let-site unsizing
                coercion, the [let] twin of the call-site one
                ([let d: &dyn Shape = &sq], [let v: impl Val
                = W { .. }], [let o: Rc<dyn T> = Concrete]).
                Already-fat initializers ([&*obj], an
                [Rc<dyn T>] construction above) return [None]
                from [dyn_coerce_payload] and keep their
                existing path. *)
             let (init', iv) =
               match ann with
               | Some (Ref_ty elem) when is_dyn_struct elem ->
                   let payload =
                     match init'.edesc with
                     | Ref a | Ref_mut a | Borrow a -> a
                     | _ -> init'
                   in
                   (match
                      dyn_coerce_payload ctx span
                        (dyn_trait_of elem) payload iv
                        ~borrowed:true
                    with
                    | Some fat -> (fat, VDyn (dyn_trait_of elem))
                    | None -> (init', iv))
               | Some elem when is_dyn_struct elem -> (
                   match
                     dyn_coerce_payload ctx span
                       (dyn_trait_of elem) init' iv
                       ~borrowed:false
                   with
                   | Some fat -> (fat, VDyn (dyn_trait_of elem))
                   | None -> (init', iv))
               | Some (Rc_ty (kind, elem)) when is_dyn_struct elem -> (
                   match
                     dyn_coerce_payload ctx span
                       (dyn_trait_of elem) init' iv
                       ~borrowed:false
                   with
                   | Some fat ->
                       ( expr ~span
                           (Assoc_call
                              ( (match kind with
                                 | Arc -> "Arc"
                                 | Rc | Weak -> "Rc"),
                                "new", [ fat ] )),
                         VOther (Rc_ty (kind, elem)) )
                   | None -> (init', iv))
               | Some (Box_ty elem) when is_dyn_struct elem -> (
                   match
                     dyn_coerce_payload ctx span
                       (dyn_trait_of elem) init' iv
                       ~borrowed:false
                   with
                   | Some fat ->
                       ( expr ~span
                           (Assoc_call ("Rc", "new", [ fat ])),
                         VOther (Rc_ty (Rc, elem)) )
                   | None -> (init', iv))
               | _ -> (init', iv)
             in
             let bvty =
               match ann with
               | Some (Future_ty elem) -> VFut elem
               | Some (Task_ty elem) -> VTask elem
               | Some (Box_ty (Future_ty elem)) -> VBoxFut elem
               | Some (Box_ty elem) when is_dyn_struct elem ->
                   VOther (Rc_ty (Rc, elem))
               | Some ty -> vty_of_ty ty
               | None -> iv
             in
             (* [let g2 = g] aliases a guard: [g] keeps the
                unlock duty (see [LGuardAlias]). *)
             let guard_alias =
               match (bvty, init.edesc) with
               | VGuard _, Ident src -> (
                   match lookup env src with
                   | Some { bvty = VGuard _; _ } -> true
                   | _ -> false)
               | _ -> false
             in
             (match mode with
              | Async ast -> (
                  match bvty with
                  | VScalar ty ->
                      let i = alloc_slot ast span in
                      let assign =
                        stmt ~span
                          (Place_assign
                             ( expr ~span
                                 (Field (ident ~span "st", slot_name i)),
                               None, to_i64 span ty init' ))
                      in
                      let b = { bname = name; bvty; bloc = LSlot i } in
                      go (b :: env) (assign :: List.rev_append pre acc) rest
                  | VOther (Rc_ty _ | Box_ty _ as ty) ->
                      (* BT: handle local in a scalar slot,
                         dropped on async completion. *)
                      let i = alloc_slot ast span in
                      ast.owned <- (i, rewrite_ty ty) :: ast.owned;
                      let assign =
                        stmt ~span
                          (Place_assign
                             ( expr ~span
                                   (Field
                                      (ident ~span "st", slot_name i)),
                               None, to_i64 span ty init' ))
                      in
                      (* Move from another handle slot: zero the
                         source so its completion drop is a
                         no-op (ownership transferred). *)
                      let zero_src =
                        match init.edesc with
                        | Ident src -> (
                            match lookup env src with
                            | Some
                                { bloc = LSlot si;
                                  bvty = VOther (Rc_ty _ | Box_ty _); _ }
                              when si <> i ->
                                [ stmt ~span
                                    (Place_assign
                                       ( expr ~span
                                           (Field
                                              ( ident ~span "st",
                                                slot_name si )),
                                         None, int_lit ~span 0 )) ]
                            | _ -> [])
                        | _ -> []
                      in
                      let b = { bname = name; bvty; bloc = LSlot i } in
                      go (b :: env)
                        (List.rev_append (assign :: zero_src)
                           (List.rev_append pre acc))
                        rest
                  | VPair | VEither | VDyn _ ->
                      let i = alloc_slot ast span in
                      let j = alloc_slot ast span in
                      let tname = fresh ctx "p" in
                      let (f1, f2) =
                        match bvty with
                        | VEither -> ("side", "value")
                        | VDyn _ -> ("tag", "data")
                        | _ -> ("left", "right")
                      in
                      let stmts =
                        [ stmt ~span
                            (Let (tname, Some (ty_of_vty bvty), init'));
                          stmt ~span
                            (Place_assign
                               ( expr ~span
                                   (Field (ident ~span "st", slot_name i)),
                                 None,
                                 expr ~span
                                   (Field (ident ~span tname, f1)) ));
                          stmt ~span
                            (Place_assign
                               ( expr ~span
                                   (Field (ident ~span "st", slot_name j)),
                                 None,
                                 expr ~span
                                   (Field (ident ~span tname, f2)) )) ]
                      in
                      let b =
                        { bname = name; bvty; bloc = LPair (i, j) }
                      in
                      go (b :: env)
                        (List.rev_append stmts (List.rev_append pre acc))
                        rest
                  | VOther (Struct_ty sname) -> (
                      match init'.edesc with
                      | Struct_lit (_, fields, None)
                        when List.for_all
                               (fun (_, fe) ->
                                  match fe.edesc with
                                  | Int_lit _ | Bool_lit _ | Ident _
                                  | Field _ | Binary _ | Unary _
                                  | Cast _ -> true
                                  | _ -> false)
                               fields -> (
                          match Hashtbl.find_opt ctx.structs sname with
                          | Some decl_fields
                            when List.for_all
                                   (fun (_, fty) ->
                                      match fty with
                                      | Prim prim ->
                                          is_int_prim prim
                                          || prim = Sa_types.I1
                                      | _ -> false)
                                   decl_fields ->
                              let field_slots =
                                List.map
                                  (fun (fname, fty) ->
                                     (fname, alloc_slot ast span, fty))
                                  decl_fields
                              in
                              let assigns =
                                List.map
                                  (fun (fname, i, fty) ->
                                     let fe =
                                       List.assoc fname fields
                                     in
                                     stmt ~span
                                       (Place_assign
                                          ( expr ~span
                                              (Field
                                                 (ident ~span "st",
                                                  slot_name i)),
                                            None,
                                            to_i64 span fty fe )))
                                  field_slots
                              in
                              let b =
                                { bname = name; bvty;
                                  bloc = LStruct field_slots }
                              in
                              let field_bindings =
                                List.map
                                  (fun (fname, i, fty) ->
                                     { bname = name ^ "." ^ fname;
                                       bvty = VScalar fty;
                                       bloc = LSlot i })
                                  field_slots
                              in
                              go (field_bindings @ (b :: env))
                                (List.rev_append assigns
                                   (List.rev_append pre acc))
                                rest
                          | _ ->
                              let ann' = Option.map rewrite_ty ann in
                              let b =
                                { bname = name; bvty; bloc = LPlain }
                              in
                              go (b :: env)
                                (stmt ~span (Let (name, ann', init'))
                                 :: List.rev_append pre acc)
                                rest)
                      | _ ->
                          let ann' = Option.map rewrite_ty ann in
                          let b =
                            { bname = name; bvty; bloc = LPlain }
                          in
                          go (b :: env)
                            (stmt ~span (Let (name, ann', init'))
                             :: List.rev_append pre acc)
                            rest)
                  | VFut _ ->
                      let c = alloc_child ast span in
                      let set =
                        stmt ~span
                          (Expr_stmt
                             (expr ~span
                                (Call
                                   ( "__sla_fut_set_child",
                                     [ ident ~span "st";
                                       int_lit ~span c; init' ] ))))
                      in
                      let b = { bname = name; bvty; bloc = LChild c } in
                      go (b :: env) (set :: List.rev_append pre acc) rest
                  | _ ->
                      (* Other locals (task/executor/struct) stay
                         plain segment locals; they may not live
                         across an await (checked by the segment
                         compiler, which only reaches here for
                         await-free regions). *)
                      let ann' = Option.map rewrite_ty ann in
                      let b =
                        { bname = name; bvty;
                          bloc =
                            (if guard_alias then LGuardAlias
                             else LPlain) }
                      in
                      go (b :: env)
                        (stmt ~span (Let (name, ann', init'))
                         :: List.rev_append pre acc)
                        rest)
              | Sync ->
                  let ann' = Option.map rewrite_ty ann in
                  let b =
                    { bname = name; bvty;
                      bloc =
                        (if guard_alias then LGuardAlias else LPlain) }
                  in
                  go (b :: env)
                    (stmt ~span (Let (name, ann', init'))
                     :: List.rev_append pre acc)
                    rest)
         | Nullish_assign (place, value) ->
             let (pre, value', _) =
               rw_expr ctx mode env ~allow_await:false value
             in
             go env
               (stmt ~span (Nullish_assign (place, value'))
                :: List.rev_append pre acc)
               rest
         | Place_assign (place, op, value) ->
             let (pre, value', vv) =
               rw_expr ctx mode env ~allow_await value
             in
             let guard_place =
               match place.edesc with
               | Deref { edesc = Ident gname; _ } -> (
                   match lookup env gname with
                   | Some { bvty = VGuard elem; _ } -> Some (gname, elem)
                   | _ -> None)
               | _ -> None
             in
             (match guard_place with
              | Some (gname, elem) ->
                  let place' =
                    mutex_payload_place span elem (ident ~span gname)
                  in
                  go env
                    (stmt ~span (Place_assign (place', op, value'))
                     :: List.rev_append pre acc)
                    rest
              | None ->
             (match (mode, place.edesc) with
              | (Async _, Ident name)
                when (match lookup env name with
                      | Some
                          { bloc = LSlot _;
                            bvty = VOther (Rc_ty _ | Box_ty _); _ } ->
                          true
                      | _ -> false) -> (
                  match lookup env name with
                  | Some ({ bloc = LSlot i; bvty = VOther ty; _ }) ->
                      if op <> None then
                        err span "compound assignment to a handle";
                      let stmts =
                        drop_slot_stmts span (i, rewrite_ty ty)
                        @ [ stmt ~span
                              (Place_assign
                                 ( expr ~span
                                     (Field
                                        (ident ~span "st", slot_name i)),
                                   None, to_i64 span ty value' )) ]
                      in
                      go env
                        (List.rev_append stmts (List.rev_append pre acc))
                        rest
                  | _ -> assert false)
              | (Async _, Ident name) -> (
                  match lookup env name with
                  | Some ({ bloc = LSlot i; bvty = VScalar ty; _ } ) ->
                      let value'' =
                        match op with
                        | None -> to_i64 span ty value'
                        | Some binop ->
                            to_i64 span ty
                              (expr ~span
                                 (Binary
                                    ( binop,
                                      of_i64 span ty
                                        (expr ~span
                                           (Field
                                              (ident ~span "st",
                                               slot_name i))),
                                      value' )))
                      in
                      let assign =
                        stmt ~span
                          (Place_assign
                             ( expr ~span
                                 (Field (ident ~span "st", slot_name i)),
                               None, value'' ))
                      in
                      go env (assign :: List.rev_append pre acc) rest
                  | Some ({ bloc = LChild c; bvty = VFut _; _ }) ->
                      if op <> None then
                        err span "compound assignment to a future";
                      let set =
                        stmt ~span
                          (Expr_stmt
                             (expr ~span
                                (Call
                                   ( "__sla_fut_set_child",
                                     [ ident ~span "st";
                                       int_lit ~span c; value' ] ))))
                      in
                      go env (set :: List.rev_append pre acc) rest
                  | _ ->
                      let (pre2, place', _) =
                        rw_expr ctx mode env ~allow_await:false place
                      in
                      go env
                        (stmt ~span (Place_assign (place', op, value'))
                         :: List.rev_append (pre2 @ pre) acc)
                        rest)
              | _ ->
                  let (pre2, place', _) =
                    rw_expr ctx mode env ~allow_await:false place
                  in
                  ignore vv;
                  go env
                    (stmt ~span (Place_assign (place', op, value'))
                     :: List.rev_append (pre2 @ pre) acc)
                    rest))
         | Return value ->
             let (pre, value') =
               match value with
               | Some v ->
                   let (p, v', _) =
                     rw_expr ctx mode env ~allow_await v
                   in
                   (p, Some v')
               | None -> ([], None)
             in
             (* BT: unlock live guards before returning
                (materialise the value first). *)
             let guards =
               match mode with
               | Sync ->
                   List.filter
                     (fun b ->
                        (match b.bvty with
                         | VGuard _ -> true
                         | _ -> false)
                        && b.bloc = LPlain)
                     env
               | Async _ -> []
             in
             let unlocks =
               List.map
                 (fun b ->
                    stmt ~span
                      (Expr_stmt
                         (expr ~span
                            (Call
                               ( "sa_sync_mutex_unlock",
                                 [ expr ~span
                                     (Field
                                        (ident ~span b.bname, "handle")) ] )))))
                 guards
             in
             let stmts =
               match (unlocks, value') with
               | ([], _) -> [ stmt ~span (Return value') ]
               | (_, Some v) ->
                   let tname = fresh ctx "ret" in
                   [ stmt ~span (Let (tname, None, v)) ]
                   @ unlocks
                   @ [ stmt ~span (Return (Some (ident ~span tname))) ]
               | (_, None) -> unlocks @ [ stmt ~span (Return None) ]
             in
             go env
               (List.rev_append stmts (List.rev_append pre acc))
               rest
         | Expr_stmt
             { edesc = Call ("PIN_MUT_NEW", [ { edesc = Ident pname; _ }; fr ]);
               _ } ->
             (* BT Pin: assign the future into the pinned slot
                and refine its element type. *)
             let (pre, fr', fv) = rw_expr ctx mode env ~allow_await:false fr in
             let elem = elem_of_vty span fv in
             let env' =
               List.map
                 (fun b ->
                    if b.bname = pname then
                      { b with bvty = VPinned elem }
                    else b)
                 env
             in
             if not (List.exists (fun b -> b.bname = pname) env) then
               err span "PIN_MUT_NEW target is not a local";
             go env'
               (stmt ~span
                  (Place_assign (ident ~span pname, None, fr'))
                :: List.rev_append pre acc)
               rest
         | Expr_stmt e ->
             let (pre, e', _) = rw_expr ctx mode env ~allow_await e in
             go env
               (stmt ~span (Expr_stmt e') :: List.rev_append pre acc)
               rest
         | Block_stmt b ->
             let b' = rw_block ctx mode env b in
             go env (stmt ~span (Block_stmt b') :: acc) rest
         | Arena_block b ->
             (* BT: an arena root may not live across a suspension
                point (its domain ends at block exit); await-free
                arena blocks rewrite like plain blocks. *)
             (* await inside errors via allow_await=false above *)
             let b' = rw_block ctx mode env b in
             go env (stmt ~span (Arena_block b') :: acc) rest
         | While (cond, body) ->
             let (_, cond', _) =
               rw_expr ctx mode env ~allow_await:false cond
             in
             let body' = rw_block ctx mode env body in
             go env (stmt ~span (While (cond', body')) :: acc) rest
         | For (name, lo, hi, body) ->
             let (_, lo', _) =
               rw_expr ctx mode env ~allow_await:false lo
             in
             let (_, hi', _) =
               rw_expr ctx mode env ~allow_await:false hi
             in
             let env' =
               { bname = name; bvty = VScalar i64_ty; bloc = LPlain }
               :: env
             in
             let body' = rw_block ctx mode env' body in
             go env (stmt ~span (For (name, lo', hi', body')) :: acc) rest
         | For_keys (name, recv, body) ->
             let (_, recv', _) =
               rw_expr ctx mode env ~allow_await:false recv
             in
             let env' =
               { bname = name; bvty = VOther i64_ty; bloc = LPlain }
               :: env
             in
             let body' = rw_block ctx mode env' body in
             go env (stmt ~span (For_keys (name, recv', body')) :: acc)
               rest
         | Break -> go env (stmt ~span Break :: acc) rest
         | Continue -> go env (stmt ~span Continue :: acc) rest
         | Handle_fails kinds ->
             go env (stmt ~span (Handle_fails kinds) :: acc) rest
         | Using_stmt _ as sd -> go env (stmt ~span sd :: acc) rest
         | Select_stmt arms ->
             let stmts = rw_select ctx mode env span arms in
             go env (List.rev_append stmts acc) rest
         | Defer _ ->
             err span
               "internal: defer was not desugared before the \
                async transform")
  in
  go env [] stmts

and rw_field ctx mode env ~allow_await span a fname =
  let (pre, a', av) = rw_expr ctx mode env ~allow_await a in
  (* slabob r7e: [guard.0] / [guard.field] is the payload
     place: field of the dereferenced payload box. *)
  let (a', av) =
    match av with
    | VGuard elem ->
        ( mutex_payload_place span elem a',
          vty_of_ty elem )
    | _ -> (a', av)
  in
  let v =
    match (av, fname) with
    | (VOther (Generic_ty ("__SlaTuple", tys)), fname)
      when String.length fname > 0
           && String.for_all (fun c -> c >= '0' && c <= '9') fname -> (
        match List.nth_opt tys (int_of_string fname) with
        | Some ty -> vty_of_ty ty
        | None -> VOther i64_ty)
    | (VChanRecv elem, "0") -> vty_of_ty elem
    | (VChanRecv _, "1") -> VScalar bool_ty
    | (VOther (Struct_ty tname), fname)
      when String.length fname > 0
           && String.for_all (fun c -> c >= '0' && c <= '9') fname
           && List.mem_assoc tname !pair_structs -> (
        match List.assoc_opt fname (List.assoc tname !pair_structs) with
        | Some ty -> vty_of_ty ty
        | None -> VOther i64_ty)
    | (VOther (Array_ty (elem, _)), fname)
      when String.length fname > 0
           && String.for_all (fun c -> c >= '0' && c <= '9') fname ->
        vty_of_ty elem
    | (VPair, ("left" | "right")) -> VScalar i64_ty
    | (VEither, ("side" | "value")) -> VScalar i64_ty
    | (VOther (Struct_ty tname), _) -> (
        match Hashtbl.find_opt ctx.structs tname with
        | Some fields -> (
            match List.assoc_opt fname fields with
            | Some ty -> vty_of_ty ty
            | None -> VOther i64_ty)
        | None -> VOther i64_ty)
    | _ -> VOther i64_ty
  in
  (pre, expr ~span (Field (a', fname)), v)

(* ---- await hoisting (ANF) for async statement position ---- *)

let rec contains_await (e : expr) =
  match e.edesc with
  | Await _ -> true
  | Call (_, args) | Apply (_, args) -> List.exists contains_await args
  | Method_call (r, _, args) ->
      contains_await r || List.exists contains_await args
  | Assoc_call (_, _, args) -> List.exists contains_await args
  | Binary (_, a, b) -> contains_await a || contains_await b
  | Unary (_, a) | Cast (a, _) | Ref a | Ref_mut a | Borrow a | Deref a | Try a
  | Some_ctor a | Ok_ctor a | Err_ctor a -> contains_await a
  | If_expr (c, t, el) ->
      contains_await c || contains_await_block t
      || (match el with Some b -> contains_await_block b | None -> false)
  | Array_lit es -> List.exists contains_await es
  | Array_repeat (a, _) -> contains_await a
  | Index (a, i) -> contains_await a || contains_await i
  | Struct_lit (_, fields, update) ->
      List.exists (fun (_, fe) -> contains_await fe) fields
      || (match update with Some u -> contains_await u | None -> false)
  | Enum_lit (_, _, fields) ->
      List.exists (fun (_, fe) -> contains_await fe) fields
  | Field (a, _) -> contains_await a
  | Match_expr (s, arms) ->
      contains_await s
      || List.exists (fun (arm : match_arm) -> contains_await_block arm.body) arms
  | Switch_expr (s, cases) ->
      contains_await s
      || List.exists (fun c -> contains_await_block c.sbody) cases
  | Generic_call (_, _, args) -> List.exists contains_await args
  | Generic_struct_lit (_, _, fields, update) ->
      List.exists (fun (_, fe) -> contains_await fe) fields
      || (match update with Some u -> contains_await u | None -> false)
  | Generic_enum_lit (_, _, _, fields) ->
      List.exists (fun (_, fe) -> contains_await fe) fields
  | Opt_chain (recv, _, template) ->
      contains_await recv || contains_await template
  | Nullish (a, b) -> contains_await a || contains_await b
  | Unsafe_expr b -> contains_await_block b
  | Closure _ -> false
  | Go_spawn (_, call) -> contains_await call
  | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ | Ident _
  | None_ctor -> false

and contains_await_block (b : block) =
  List.exists contains_await_stmt b.stmts
  || (match b.tail with Some t -> contains_await t | None -> false)

and contains_await_stmt (s : stmt) =
  match s.sdesc with
  | Let (_, _, e) | Let_const (_, _, e) | Expr_stmt e | Defer e -> contains_await e
  | Place_assign (p, _, v) -> contains_await p || contains_await v
  | Nullish_assign (p, v) -> contains_await p || contains_await v
  | Return (Some e) -> contains_await e
  | Return None | Break | Continue | Handle_fails _ | Using_stmt _ -> false
  | Block_stmt b | Arena_block b -> contains_await_block b
  | While (c, b) -> contains_await c || contains_await_block b
  | For (_, lo, hi, b) ->
      contains_await lo || contains_await hi || contains_await_block b
  | For_keys (_, recv, b) ->
      contains_await recv || contains_await_block b
  | Select_stmt arms ->
      List.exists
        (fun (a : select_arm) -> contains_await_block a.selbody)
        arms

let rec contains_control_stmt (s : stmt) =
  match s.sdesc with
  | Break | Continue | Return _ -> true
  | Block_stmt b | Arena_block b -> contains_control_block b
  | Expr_stmt { edesc = If_expr (_, then_b, else_b); _ } ->
      contains_control_block then_b
      || (match else_b with
          | Some b -> contains_control_block b
          | None -> false)
  | Expr_stmt { edesc = Unsafe_expr b; _ } -> contains_control_block b
  | Select_stmt arms ->
      List.exists
        (fun (a : select_arm) -> contains_control_block a.selbody)
        arms
  | _ -> false

and contains_control_block (b : block) =
  List.exists contains_control_stmt b.stmts

(* Extract awaits from a plain expression into preceding
   [let __ba_aN = e.await] statements. *)
let hoist_awaits ctx (e : expr) : stmt list * expr =
  let pre = ref [] in
  let rec go (e : expr) : expr =
    let span = e.espan in
    match e.edesc with
    | Await inner ->
        let inner' = go inner in
        let name = fresh ctx "a" in
        pre :=
          stmt ~span (Let (name, None, expr ~span (Await inner')))
          :: !pre;
        ident ~span name
    | If_expr _ | Match_expr _ | Switch_expr _ | Closure _
    | Unsafe_expr _ ->
        if contains_await e then
          err span
            "await inside an if/match/closure expression is not \
             in the async subset (bind it in a statement first)"
        else e
    | Binary ((And | Or) as op, a, b) ->
        if contains_await b then
          err span
            "await in a short-circuit operand is not in the \
             async subset";
        expr ~span (Binary (op, go a, b))
    | Call (name, args) -> expr ~span (Call (name, List.map go args))
    | Method_call (r, m, args) ->
        expr ~span (Method_call (go r, m, List.map go args))
    | Assoc_call (t, m, args) ->
        expr ~span (Assoc_call (t, m, List.map go args))
    | Binary (op, a, b) -> expr ~span (Binary (op, go a, go b))
    | Unary (op, a) -> expr ~span (Unary (op, go a))
    | Array_lit es -> expr ~span (Array_lit (List.map go es))
    | Array_repeat (a, n) -> expr ~span (Array_repeat (go a, n))
    | Index (a, i) -> expr ~span (Index (go a, go i))
    | Struct_lit (name, fields, update) ->
        expr ~span
          (Struct_lit
             ( name,
               List.map (fun (f, fe) -> (f, go fe)) fields,
               Option.map go update ))
    | Enum_lit (name, v, fields) ->
        expr ~span
          (Enum_lit (name, v, List.map (fun (f, fe) -> (f, go fe)) fields))
    | Field (a, f) -> expr ~span (Field (go a, f))
    | Cast (a, ty) -> expr ~span (Cast (go a, ty))
    | Ref a -> expr ~span (Ref (go a))
    | Ref_mut a -> expr ~span (Ref_mut (go a))
    | Borrow a -> expr ~span (Borrow (go a))
    | Deref a -> expr ~span (Deref (go a))
    | Try a -> expr ~span (Try (go a))
    | Some_ctor a -> expr ~span (Some_ctor (go a))
    | Ok_ctor a -> expr ~span (Ok_ctor (go a))
    | Err_ctor a -> expr ~span (Err_ctor (go a))
    | Apply (f, args) -> expr ~span (Apply (go f, List.map go args))
    | Generic_call (name, targs, args) ->
        expr ~span (Generic_call (name, targs, List.map go args))
    | Generic_struct_lit (name, targs, fields, update) ->
        expr ~span
          (Generic_struct_lit
             ( name, targs,
               List.map (fun (f, fe) -> (f, go fe)) fields,
               Option.map go update ))
    | Generic_enum_lit (name, targs, v, fields) ->
        expr ~span
          (Generic_enum_lit
             (name, targs, v, List.map (fun (f, fe) -> (f, go fe)) fields))
    | Opt_chain (recv, ph, template) ->
        if contains_await template then
          err span
            "await in an optional-chain step is not in the \
             async subset";
        expr ~span (Opt_chain (go recv, ph, template))
    | Nullish (a, b) ->
        if contains_await b then
          err span
            "await in a nullish-coalescing right operand is \
             not in the async subset";
        expr ~span (Nullish (go a, b))
    | Go_spawn (supervised, call) ->
        expr ~span (Go_spawn (supervised, go call))
    | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ | Ident _
    | None_ctor -> e
  in
  let e' = go e in
  (List.rev !pre, e')

let rec hoist_block_awaits ctx (b : block) : block =
  { stmts = List.concat_map (hoist_stmt_awaits ctx) b.stmts;
    tail = b.tail }

and hoist_stmt_awaits ctx (s : stmt) : stmt list =
  match s.sdesc with
  | Let (name, ann, init) | Let_const (name, ann, init) ->
      let (pre, init') = hoist_awaits ctx init in
      pre @ [ { s with sdesc = Let (name, ann, init') } ]
  | Place_assign (place, op, value) ->
      let (pre, value') = hoist_awaits ctx value in
      pre @ [ { s with sdesc = Place_assign (place, op, value') } ]
  | Return (Some e) ->
      let (pre, e') = hoist_awaits ctx e in
      pre @ [ { s with sdesc = Return (Some e') } ]
  | Expr_stmt ({ edesc = If_expr (cond, then_b, else_b); _ } as e) ->
      [ { s with
          sdesc =
            Expr_stmt
              { e with
                edesc =
                  If_expr
                    ( cond, hoist_block_awaits ctx then_b,
                      Option.map (hoist_block_awaits ctx) else_b ) } } ]
  | Expr_stmt ({ edesc = Unsafe_expr b; _ } as e) ->
      [ { s with
          sdesc =
            Expr_stmt
              { e with edesc = Unsafe_expr (hoist_block_awaits ctx b) } } ]
  | Expr_stmt e ->
      let (pre, e') = hoist_awaits ctx e in
      pre @ [ { s with sdesc = Expr_stmt e' } ]
  | While (cond, body) ->
      [ { s with sdesc = While (cond, hoist_block_awaits ctx body) } ]
  | Block_stmt b ->
      [ { s with sdesc = Block_stmt (hoist_block_awaits ctx b) } ]
  | Arena_block b when contains_await_block b ->
      err s.sspan "await inside an arena block is not in the async subset"
  | Arena_block b ->
      [ { s with sdesc = Arena_block (hoist_block_awaits ctx b) } ]
  | For (name, lo, hi, body) ->
      [ { s with
          sdesc = For (name, lo, hi, hoist_block_awaits ctx body) } ]
  | _ -> [ s ]

(* Identifiers referenced by a statement list (for the
   plain-local-across-await check). *)
let idents_of_stmts stmts =
  let acc = ref [] in
  let rec go_e (e : expr) =
    match e.edesc with
    | Ident name -> acc := name :: !acc
    | Call (_, args) | Apply (_, args) -> List.iter go_e args
    | Method_call (r, _, args) -> go_e r; List.iter go_e args
    | Assoc_call (_, _, args) -> List.iter go_e args
    | Binary (_, a, b) -> go_e a; go_e b
    | Unary (_, a) | Cast (a, _) | Ref a | Ref_mut a | Borrow a | Deref a | Try a
    | Some_ctor a | Ok_ctor a | Err_ctor a | Await a -> go_e a
    | If_expr (c, t, el) ->
        go_e c; go_b t;
        (match el with Some b -> go_b b | None -> ())
    | Array_lit es -> List.iter go_e es
    | Array_repeat (a, _) -> go_e a
    | Index (a, i) -> go_e a; go_e i
    | Struct_lit (_, fields, update) ->
        List.iter (fun (_, fe) -> go_e fe) fields;
        (match update with Some u -> go_e u | None -> ())
    | Enum_lit (_, _, fields) ->
        List.iter (fun (_, fe) -> go_e fe) fields
    | Field (a, _) -> go_e a
    | Match_expr (s, arms) ->
        go_e s; List.iter (fun (arm : match_arm) -> go_b arm.body) arms
    | Switch_expr (s, cases) ->
        go_e s; List.iter (fun c -> go_b c.sbody) cases
    | Generic_call (_, _, args) -> List.iter go_e args
    | Generic_struct_lit (_, _, fields, update) ->
        List.iter (fun (_, fe) -> go_e fe) fields;
        (match update with Some u -> go_e u | None -> ())
    | Generic_enum_lit (_, _, _, fields) ->
        List.iter (fun (_, fe) -> go_e fe) fields
    | Closure (_, body) -> go_e body
    | Opt_chain (recv, _, template) -> go_e recv; go_e template
    | Go_spawn (_, call) -> go_e call
    | Nullish (a, b) -> go_e a; go_e b
    | Unsafe_expr b -> go_b b
    | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _
    | None_ctor -> ()
  and go_b (b : block) =
    List.iter go_s b.stmts;
    (match b.tail with Some t -> go_e t | None -> ())
  and go_s (s : stmt) =
    match s.sdesc with
    | Let (_, _, e) | Let_const (_, _, e) | Expr_stmt e | Defer e -> go_e e
    | Place_assign (p, _, v) -> go_e p; go_e v
    | Nullish_assign (p, v) -> go_e p; go_e v
    | Return (Some e) -> go_e e
    | Block_stmt b | Arena_block b -> go_b b
    | While (c, b) -> go_e c; go_b b
    | For (_, lo, hi, b) -> go_e lo; go_e hi; go_b b
    | For_keys (_, recv, b) -> go_e recv; go_b b
    | Select_stmt arms ->
        List.iter
          (fun (a : select_arm) ->
             (match a.skind with
              | Sel_recv (ch, _) -> go_e ch
              | Sel_send (ch, v) -> go_e ch; go_e v
              | Sel_timeout ns -> go_e ns
              | Sel_default -> ());
             go_b a.selbody)
          arms
    | Return None | Break | Continue | Handle_fails _ | Using_stmt _ -> ()
  in
  List.iter go_s stmts;
  !acc

(* ---- segment compiler ---- *)

let new_segment ast =
  let sid = ast.seg_counter in
  ast.seg_counter <- sid + 1;
  let seg = { sid; sstmts = []; term = TReturn (bool_lit false) } in
  ast.segments <- seg :: ast.segments;
  seg

let seg_name ast sid = Printf.sprintf "__sla_seg_%s_%d" ast.afname sid

let check_plain_across span env rest =
  let plain =
    List.filter_map
      (fun b -> match b.bloc with LPlain -> Some b.bname | _ -> None)
      env
  in
  let used = idents_of_stmts rest in
  List.iter
    (fun name ->
       if List.mem name used then
         err span
           (Printf.sprintf
              "local '%s' does not live across an await in the \
               async subset (only scalar/future locals are \
               carried in the future state)" name))
    plain

(* Bind statements assigning the completed child [__ba_c]
   result (element type [elem]) to a target described by
   [target]: [Some binding] for a fresh let, [None] to
   discard.  Returns statements and the binding. *)
let bind_stmts span elem target =
  let c = ident ~span "__ba_c" in
  match target with
  | None -> ([], None)
  | Some b -> (
      match (b.bloc, b.bvty) with
      | (LSlot i, _) ->
          ( [ stmt ~span
                (Place_assign
                   ( expr ~span (Field (ident ~span "st", slot_name i)),
                     None, expr ~span (Field (c, "value")) )) ],
            Some b )
      | (LPair (i, j), VEither) ->
          ( [ stmt ~span
                (Place_assign
                   ( expr ~span (Field (ident ~span "st", slot_name i)),
                     None, expr ~span (Field (c, slot_name 0)) ));
              stmt ~span
                (Place_assign
                   ( expr ~span (Field (ident ~span "st", slot_name j)),
                     None, expr ~span (Field (c, "value")) )) ],
            Some b )
      | (LPair (i, j), _) ->
          ( [ stmt ~span
                (Place_assign
                   ( expr ~span (Field (ident ~span "st", slot_name i)),
                     None, expr ~span (Field (c, "value")) ));
              stmt ~span
                (Place_assign
                   ( expr ~span (Field (ident ~span "st", slot_name j)),
                     None, expr ~span (Field (c, slot_name 0)) )) ],
            Some b )
      | _ ->
          ignore elem;
          err span "await result bound to a non-scalar local")

let vty_of_elem = function
  | Struct_ty "__SlaPair" -> VPair
  | Struct_ty "__SlaEither" -> VEither
  | Rc_ty _ | Box_ty _ as ty -> VOther ty
  | ty -> VScalar ty

let alloc_binding ast span name bvty =
  match bvty with
  | VScalar _ ->
      { bname = name; bvty; bloc = LSlot (alloc_slot ast span) }
  | VOther (Rc_ty _ | Box_ty _ as ty) ->
      let i = alloc_slot ast span in
      ast.owned <- (i, rewrite_ty ty) :: ast.owned;
      { bname = name; bvty; bloc = LSlot i }
  | VPair | VEither | VDyn _ ->
      let i = alloc_slot ast span in
      let j = alloc_slot ast span in
      { bname = name; bvty; bloc = LPair (i, j) }
  | VFut _ ->
      { bname = name; bvty; bloc = LChild (alloc_child ast span) }
  | _ -> { bname = name; bvty; bloc = LPlain }

let rec compile_seq ast env loop_ctx stmts cont_id : int =
  match stmts with
  | [] -> cont_id
  | (s : stmt) :: rest ->
      let span = s.sspan in
      let entry = new_segment ast in
      (match s.sdesc with
       | Break -> (
           match loop_ctx with
           | Some (break_id, _) ->
               entry.term <- TJump break_id;
               entry.sid
           | None -> err span "break outside a loop in an async fn")
       | Continue -> (
           match loop_ctx with
           | Some (_, cont_loop_id) ->
               entry.term <- TJump cont_loop_id;
               entry.sid
           | None -> err span "continue outside a loop in an async fn")
       | Return value ->
           let (pre, value') =
             match value with
             | Some v ->
                 let (p, v', _) =
                   rw_expr ast.actx (Async ast) env
                     ~allow_await:false v
                 in
                 (p, Some v')
             | None -> ([], None)
           in
           let value_i64 =
             match value' with
             | Some v -> to_i64 span ast.aret v
             | None -> int_lit ~span 0
           in
           (* BT: drop owned handles on completion, except a
              handle moved out as the return value. *)
           let except_slots =
             match value with
             | Some { edesc = Ident name; _ } -> (
                 match lookup env name with
                 | Some { bloc = LSlot i; bvty = VOther _; _ } -> [ i ]
                 | _ -> [])
             | _ -> []
           in
           entry.sstmts <-
             pre
             @ [ stmt ~span
                   (Place_assign
                      ( expr ~span (Field (ident ~span "st", "value")),
                        None, value_i64 )) ]
             @ drop_owned_stmts span ast except_slots
             @ [ stmt ~span
                   (Place_assign
                      ( expr ~span (Field (ident ~span "st", "stage")),
                        None, int_lit ~span 2 )) ];
           entry.term <- TReturn (bool_lit ~span true);
           entry.sid
       | While (cond, body)
         when contains_await_block body || contains_await cond ->
           if contains_await cond then
             err span "await in a while condition is not in the async subset";
           let rest_id = compile_seq ast env loop_ctx rest cont_id in
           let cond_seg = new_segment ast in
           let body_stmts =
             body.stmts
             @ (match body.tail with
                | Some t -> [ stmt ~span (Expr_stmt t) ]
                | None -> [])
           in
           let body_id =
             compile_seq ast env (Some (rest_id, cond_seg.sid))
               body_stmts cond_seg.sid
           in
           let (_, cond', _) =
             rw_expr ast.actx (Async ast) env ~allow_await:false cond
           in
           cond_seg.term <- TBranch (cond', body_id, rest_id);
           entry.term <- TJump cond_seg.sid;
           entry.sid
       | Expr_stmt { edesc = If_expr (cond, then_b, else_b); _ }
         when contains_await_block then_b
              || contains_control_block then_b
              || (match else_b with
                  | Some b ->
                      contains_await_block b
                      || contains_control_block b
                  | None -> false) ->
           if contains_await cond then
             err span "await in an if condition is not in the async subset";
           let rest_id = compile_seq ast env loop_ctx rest cont_id in
           let block_stmts b =
             b.stmts
             @ (match b.tail with
                | Some t -> [ stmt ~span (Expr_stmt t) ]
                | None -> [])
           in
           let then_id =
             compile_seq ast env loop_ctx (block_stmts then_b) rest_id
           in
           let else_id =
             match else_b with
             | Some b ->
                 compile_seq ast env loop_ctx (block_stmts b) rest_id
             | None -> rest_id
           in
           let (_, cond', _) =
             rw_expr ast.actx (Async ast) env ~allow_await:false cond
           in
           entry.term <- TBranch (cond', then_id, else_id);
           entry.sid
       | Block_stmt b
         when contains_await_block b || contains_control_block b ->
           let rest_id = compile_seq ast env loop_ctx rest cont_id in
           let inner =
             b.stmts
             @ (match b.tail with
                | Some t -> [ stmt ~span (Expr_stmt t) ]
                | None -> [])
           in
           let inner_id = compile_seq ast env loop_ctx inner rest_id in
           entry.term <- TJump inner_id;
           entry.sid
       | Select_stmt arms ->
           (* face4: expand select to its polling loop +
              dispatch if-chain, then segment-compile the
              expansion so arm [return]/[break]/[continue]
              get segment treatment. *)
           let expanded =
             rw_select ast.actx (Async ast) env span arms
           in
           entry.term <-
             TJump (compile_seq ast env loop_ctx (expanded @ rest)
                      cont_id);
           entry.sid
       | For _ when contains_await_stmt s ->
           err span
             "await inside a for loop is not in the async subset \
              (use a while loop)"
       | _ -> (
           (* Await statement or plain run. *)
           let await_target =
             match s.sdesc with
             | Let (name, ann, { edesc = Await inner; _ }) | Let_const (name, ann, { edesc = Await inner; _ }) ->
                 Some (inner, `Let (name, ann))
             | Place_assign (place, None, { edesc = Await inner; _ }) ->
                 Some (inner, `Assign place)
             | Expr_stmt { edesc = Await inner; _ } ->
                 Some (inner, `Discard)
             | _ -> None
           in
           match await_target with
           | Some (inner, target) ->
               check_plain_across span env rest;
               (* Resolve the child slot and element type. *)
               let (pre, child, elem, env_after_consume) =
                 match inner.edesc with
                 | Ident name -> (
                     match lookup env name with
                     | Some ({ bloc = LChild c; bvty = VFut elem; _ }) ->
                         ast.child_used.(c) <- false;
                         let env' =
                           List.filter (fun b -> b.bname <> name) env
                         in
                         ([], c, elem, env')
                     | _ ->
                         err span
                           "await of a non-future local in an async fn")
                 | _ ->
                     let (pre, inner', iv) =
                       rw_expr ast.actx (Async ast) env
                         ~allow_await:false inner
                     in
                     let elem = elem_of_vty span iv in
                     let c = alloc_child ast span in
                     let set =
                       stmt ~span
                         (Expr_stmt
                            (expr ~span
                               (Call
                                  ( "__sla_fut_set_child",
                                    [ ident ~span "st";
                                      int_lit ~span c; inner' ] ))))
                     in
                     (pre @ [ set ], c, elem, env)
               in
               let (binding, env') =
                 match target with
                 | `Let (name, ann) ->
                     let bvty =
                       match ann with
                       | Some (Future_ty _) ->
                           err span "await result is not a future"
                       | Some ty -> vty_of_ty ty
                       | None -> vty_of_elem elem
                     in
                     let b = alloc_binding ast span name bvty in
                     (Some b, b :: env_after_consume)
                 | `Assign place -> (
                     match place.edesc with
                     | Ident name -> (
                         match lookup env name with
                         | Some b -> (Some b, env_after_consume)
                         | None ->
                             err span
                               "assignment to an unknown local in \
                                an async fn")
                     | _ ->
                         err span
                           "await assigned to a non-local place is \
                            not in the async subset (bind a local \
                            first)")
                 | `Discard -> (None, env_after_consume)
               in
               (* The child slot is free again once this await
                  completes, so [rest] may reuse it. *)
               ast.child_used.(child) <- false;
               let rest_id =
                 compile_seq ast env' loop_ctx rest cont_id
               in
               let (bind, _) = bind_stmts span elem binding in
               let await_seg = new_segment ast in
               await_seg.term <- TAwait (child, bind, rest_id);
               entry.sstmts <- pre;
               entry.term <- TJump await_seg.sid;
               entry.sid
           | None ->
               (* Plain run: consume consecutive plain statements. *)
               let rec take_plain acc = function
                 | [] -> (List.rev acc, [])
                 | (s' :: rest') as all ->
                     if contains_await_stmt s'
                        || contains_control_stmt s'
                     then (List.rev acc, all)
                     else
                       (match s'.sdesc with
                        | Return _ | Break | Continue ->
                            (List.rev acc, all)
                        | _ -> take_plain (s' :: acc) rest')
               in
               let (plain, rest') = take_plain [] (s :: rest) in
               let (plain', env') =
                 rw_stmts_plain ast.actx (Async ast) env plain
               in
               let rest_id =
                 compile_seq ast env' loop_ctx rest' cont_id
               in
               entry.sstmts <- plain';
               entry.term <- TJump rest_id;
               entry.sid))

let segment_decl ast seg =
  let span = dummy in
  let call_seg sid =
    expr ~span (Call (seg_name ast sid, [ ident ~span "st" ]))
  in
  let (stmts, tail) =
    match seg.term with
    | TJump sid -> (seg.sstmts, Some (call_seg sid))
    | TReturn e -> (seg.sstmts, Some e)
    | TBranch (cond, then_id, else_id) ->
        ( seg.sstmts,
          Some
            (expr ~span
               (If_expr
                  ( cond,
                    { stmts = []; tail = Some (call_seg then_id) },
                    Some { stmts = []; tail = Some (call_seg else_id) } ))) )
    | TAwait (child, bind, cont_id) ->
        let field = child_field_name child in
        let poll_stmts =
          [ stmt ~span
              (Let
                 ( "__ba_c", Some fut_struct_ty,
                   expr ~span
                     (Index
                        ( expr ~span
                            (Field (ident ~span "st", field)),
                          int_lit ~span 0 )) ));
            stmt ~span
              (Let
                 ( "__ba_r", Some bool_ty,
                   expr ~span
                     (Call
                        ( "__sla_fut_poll",
                          [ expr ~span (Borrow (ident ~span "__ba_c")) ] )) ));
            stmt ~span
              (Place_assign
                 ( expr ~span
                     (Index
                        ( expr ~span
                            (Field (ident ~span "st", field)),
                          int_lit ~span 0 )),
                   None, ident ~span "__ba_c" )) ]
        in
        let branch =
          stmt ~span
            (Expr_stmt
               (expr ~span
                  (If_expr
                     ( ident ~span "__ba_r",
                       { stmts =
                           bind
                           @ [ stmt ~span
                                 (Return (Some (call_seg cont_id))) ];
                         tail = None },
                       Some
                         { stmts =
                             [ stmt ~span
                                 (Place_assign
                                    ( expr ~span
                                        (Field
                                           (ident ~span "st", "stage")),
                                      None, int_lit ~span seg.sid ));
                               stmt ~span
                                 (Return
                                    (Some (bool_lit ~span false))) ];
                           tail = None } ))))
        in
        (seg.sstmts @ poll_stmts @ [ branch ], None)
  in
  { fname = seg_name ast seg.sid;
    ftparams = [];
    params =
      [ { pname = "st"; pty = fut_struct_ty; pborrow = true;
          pref = false; pmut = false; pstr = false } ];
    ret_ty = bool_ty;
    ret_borrow_origin = None;
    body = { stmts; tail };
    is_extern = false; is_proto = false; is_variadic = false;
    va_name = None; fcaps = None; ffails = None; is_async = false; fpub = false; fno_mangle = false;
    fspan = span }

(* ---- async function / method transform ---- *)

let sanitize name =
  String.map
    (fun c ->
       if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
          || (c >= '0' && c <= '9') || c = '_'
       then c else '_')
    name

(* Returns (constructor decl body parts, segment decls,
   entry segment id).  [self_fields] is [Some fields] for an
   async method. *)
let transform_async_body ctx ~kind_id ~seg_prefix ~params ~ret_ty
    ~body ~self_fields span =
  check_elem span ret_ty;
  let ast =
    { actx = ctx; afname = seg_prefix; aret = ret_ty;
      next_slot = 0; child_used = [| false; false |];
      segments = []; seg_counter = 0; owned = [] }
  in
  let slot_inits = ref [] in
  let child_inits = [| None; None |] in
  let env = ref [] in
  (match self_fields with
   | Some fields ->
       List.iter
         (fun (fname, fty) ->
            match fty with
            | Prim p when is_int_prim p || p = Sa_types.I1 ->
                let i = alloc_slot ast span in
                slot_inits :=
                  ( i,
                    to_i64 span fty
                      (expr ~span (Field (ident ~span "self", fname))) )
                  :: !slot_inits;
                env :=
                  { bname = "self." ^ fname; bvty = VScalar fty;
                    bloc = LSlot i }
                  :: !env
            | _ ->
                if List.mem "self" (idents_of_stmts body.stmts) then
                  err span
                    "async method self field is not scalar (not \
                     in the async subset)")
         fields
   | None -> ());
  List.iter
    (fun (p : param) ->
       if p.pborrow || p.pref then
         err span "borrow parameters on an async fn are not in the async subset";
       match p.pty with
       | Future_ty elem ->
           check_elem span elem;
           let c = alloc_child ast span in
           child_inits.(c) <- Some (ident ~span p.pname);
           env :=
             { bname = p.pname; bvty = VFut elem; bloc = LChild c }
             :: !env
       | Prim prim when is_int_prim prim || prim = Sa_types.I1 ->
           let i = alloc_slot ast span in
           slot_inits :=
             (i, to_i64 span p.pty (ident ~span p.pname)) :: !slot_inits;
           env :=
             { bname = p.pname; bvty = VScalar p.pty; bloc = LSlot i }
             :: !env
       | Rc_ty _ | Box_ty _ ->
           (* BT: handle parameter carried in a slot, dropped
              on completion (the constructor moves it in). *)
           let i = alloc_slot ast span in
           ast.owned <- (i, rewrite_ty p.pty) :: ast.owned;
           (* into_raw consumes the constructor parameter so
              its scope-exit drop does not decrement the
              handle the future now owns. *)
           let raw =
             match p.pty with
             | Rc_ty (Rc, _) ->
                 expr ~span
                   (Assoc_call ("Rc", "into_raw", [ ident ~span p.pname ]))
             | Rc_ty (Arc, _) ->
                 expr ~span
                   (Assoc_call ("Arc", "into_raw", [ ident ~span p.pname ]))
             | Rc_ty (Weak, _) ->
                 expr ~span
                   (Assoc_call ("Weak", "into_raw", [ ident ~span p.pname ]))
             | _ ->
                 expr ~span
                   (Assoc_call ("Box", "into_raw", [ ident ~span p.pname ]))
           in
           slot_inits :=
             (i, expr ~span (Cast (raw, i64_ty))) :: !slot_inits;
           env :=
             { bname = p.pname; bvty = VOther p.pty; bloc = LSlot i }
             :: !env
       | Generic_ty ("Chan", [ elem ]) ->
           (* face4: channel handle carried in a slot (u64),
              not owned by the future. *)
           let i = alloc_slot ast span in
           slot_inits :=
             ( i,
               expr ~span
                 (Cast (ident ~span p.pname, i64_ty)) )
             :: !slot_inits;
           env :=
             { bname = p.pname; bvty = VChan elem; bloc = LSlot i }
             :: !env
       | Struct_ty name when is_dyn_struct (Struct_ty name) ->
           err span
             "dyn parameter on an async fn is not in the \
              async subset"
       | _ ->
           if List.mem p.pname (idents_of_stmts body.stmts) then
             err span
               (Printf.sprintf
                  "async fn parameter '%s' is not scalar/future \
                   (not in the async subset)" p.pname)
           else
             env :=
               { bname = p.pname; bvty = vty_of_ty p.pty;
                 bloc = LPlain }
               :: !env)
    params;
  let stmts =
    List.concat_map (hoist_stmt_awaits ctx) body.stmts
    @ (match body.tail with
       | Some t ->
           let (pre, t') = hoist_awaits ctx t in
           pre
           @ [ stmt ~span
                 (if ret_ty = Prim Sa_types.Void then Expr_stmt t'
                  else Return (Some t')) ]
       | None -> [])
  in
  let fallthrough = new_segment ast in
  fallthrough.term <- TReturn (bool_lit ~span true);
  let entry_id = compile_seq ast !env None stmts fallthrough.sid in
  fallthrough.sstmts <-
    drop_owned_stmts span ast []
    @ [ stmt ~span
          (Place_assign
             (expr ~span (Field (ident ~span "st", "stage")), None,
              int_lit ~span 2)) ];
  let fut =
    fut_lit span ~kind:kind_id ~stage:0 ~value:(int_lit ~span 0)
      ~slots:!slot_inits ~child:child_inits.(0) ~child2:child_inits.(1)
  in
  let seg_decls = List.map (segment_decl ast) (List.rev ast.segments) in
  let await_seg_ids =
    List.filter_map
      (fun seg ->
         match seg.term with TAwait _ -> Some seg.sid | _ -> None)
      ast.segments
  in
  (fut, seg_decls, entry_id, await_seg_ids, seg_prefix)

(* ---- runtime declarations ---- *)

let mk_param pname pty = { pname; pty; pborrow = false; pref = false; pmut = false; pstr = false }
let mk_borrow_param pname pty =
  { pname; pty; pborrow = true; pref = false; pmut = false; pstr = false }

let mk_fn fname params ret_ty stmts tail =
  { fname; ftparams = []; params; ret_ty; ret_borrow_origin = None;
    body = { stmts; tail }; is_extern = false; is_proto = false;
    is_variadic = false; va_name = None; fcaps = None;
    ffails = None; is_async = false; fpub = false; fno_mangle = false; fspan = dummy }

let runtime_structs =
  let slot_fields =
    List.init n_slots (fun i -> (slot_name i, i64_ty))
  in
  [ Struct
      { sname = "__SlaFut"; stparams = []; sopaque = false; sunion = false;
        sfields =
          [ ("kind", i64_ty); ("stage", i64_ty); ("value", i64_ty) ]
          @ slot_fields
          @ [ ("child", Vec_ty fut_struct_ty);
              ("child2", Vec_ty fut_struct_ty) ];
        sspan = dummy };
    Struct
      { sname = "__SlaTask"; stparams = []; sopaque = false; sunion = false;
        sfields =
          [ ("fut", fut_struct_ty); ("ready", i64_ty);
            ("result", i64_ty) ];
        sspan = dummy };
    Struct
      { sname = "__SlaExec"; stparams = []; sopaque = false; sunion = false;
        sfields = [ ("tasks", Vec_ty task_struct_ty) ];
        sspan = dummy };
    Struct
      { sname = "__SlaPair"; stparams = []; sopaque = false; sunion = false;
        sfields = [ ("left", i64_ty); ("right", i64_ty) ];
        sspan = dummy };
    Struct
      { sname = "__SlaEither"; stparams = []; sopaque = false; sunion = false;
        sfields = [ ("side", i64_ty); ("value", i64_ty) ];
        sspan = dummy };
    Struct
      { sname = "__SlaPoll"; stparams = []; sopaque = false; sunion = false;
        sfields = [ ("ready", i64_ty); ("value", i64_ty) ];
        sspan = dummy } ]

let if_stmt cond then_stmts else_stmts =
  stmt
    (Expr_stmt
       (expr
          (If_expr
             ( cond,
               { stmts = then_stmts; tail = None },
               (match else_stmts with
                | [] -> None
                | _ -> Some { stmts = else_stmts; tail = None }) ))))

let assign_field base field value =
  stmt
    (Place_assign (expr (Field (ident base, field)), None, value))

let runtime_helpers async_kinds =
  (* async_kinds: (kind_id, seg_prefix, entry_id, await_seg_ids) *)
  let vec1 =
    mk_fn "__sla_fut_vec1" [ mk_param "f" fut_struct_ty ]
      (Vec_ty fut_struct_ty)
      [ stmt
          (Let
             ( "v", Some (Vec_ty fut_struct_ty),
               expr (Assoc_call ("Vec", "new", [])) ));
        stmt
          (Expr_stmt
             (expr (Method_call (ident "v", "push", [ ident "f" ])))) ]
      (Some (ident "v"))
  in
  let set_child =
    let set field =
      if_stmt
        (expr
           (Binary
              ( Eq,
                expr (Method_call (expr (Field (ident "st", field)),
                                   "len", [])),
                int_lit 0 )))
        [ stmt
            (Expr_stmt
               (expr
                  (Method_call
                     (expr (Field (ident "st", field)), "push",
                      [ ident "f" ])))) ]
        [ stmt
            (Place_assign
               ( expr
                   (Index (expr (Field (ident "st", field)),
                           int_lit 0)),
                 None, ident "f" )) ]
    in
    mk_fn "__sla_fut_set_child"
      [ mk_borrow_param "st" fut_struct_ty; mk_param "idx" i64_ty;
        mk_param "f" fut_struct_ty ]
      i64_ty
      [ if_stmt
          (expr (Binary (Eq, ident "idx", int_lit 0)))
          [ set "child" ] [ set "child2" ] ]
      (Some (int_lit 0))
  in
  let poll_child_stmts field cname rname =
    [ stmt
        (Let
           ( cname, Some fut_struct_ty,
             expr
               (Index (expr (Field (ident "f", field)), int_lit 0)) ));
      stmt
        (Let
           ( rname, Some bool_ty,
             expr
               (Call ("__sla_fut_poll",
                      [ expr (Borrow (ident cname)) ])) ));
      stmt
        (Place_assign
           ( expr (Index (expr (Field (ident "f", field)), int_lit 0)),
             None, ident cname )) ]
  in
  let kind_is k = expr (Binary (Eq, expr (Field (ident "f", "kind")), int_lit k)) in
  let dispatch =
    List.map
      (fun (kind_id, seg_prefix, entry_id, await_ids) ->
         let seg_call sid =
           expr
             (Call
                ( Printf.sprintf "__sla_seg_%s_%d" seg_prefix sid,
                  [ ident "f" ] ))
         in
         let stage_is n =
           expr
             (Binary (Eq, expr (Field (ident "f", "stage")), int_lit n))
         in
         let resume =
           List.fold_left
             (fun acc sid ->
                expr
                  (If_expr
                     ( stage_is sid,
                       { stmts = []; tail = Some (seg_call sid) },
                       Some { stmts = []; tail = Some acc } )))
             (seg_call entry_id) await_ids
         in
         if_stmt (kind_is kind_id)
           [ stmt (Return (Some resume)) ] [])
      async_kinds
  in
  let fut_poll =
    mk_fn "__sla_fut_poll" [ mk_borrow_param "f" fut_struct_ty ]
      bool_ty
      ([ if_stmt
           (expr
              (Binary
                 (Eq, expr (Field (ident "f", "stage")), int_lit 2)))
           [ stmt (Return (Some (bool_lit true))) ] [];
         if_stmt (kind_is 0)
           [ assign_field "f" "stage" (int_lit 2);
             stmt (Return (Some (bool_lit true))) ] [];
         if_stmt (kind_is 1)
           [ stmt (Return (Some (bool_lit false))) ] [];
         if_stmt (kind_is 2)
           [ if_stmt
               (expr
                  (Binary
                     (Eq, expr (Field (ident "f", "stage")),
                      int_lit 0)))
               [ assign_field "f" "stage" (int_lit 1);
                 stmt (Return (Some (bool_lit false))) ]
               [ assign_field "f" "stage" (int_lit 2);
                 stmt (Return (Some (bool_lit true))) ] ]
           [];
         if_stmt (kind_is 3)
           (poll_child_stmts "child" "lc" "lr"
            @ poll_child_stmts "child2" "rc" "rr"
            @ [ if_stmt
                  (expr (Binary (And, ident "lr", ident "rr")))
                  [ assign_field "f" "value"
                      (expr (Field (ident "lc", "value")));
                    assign_field "f" (slot_name 0)
                      (expr (Field (ident "rc", "value")));
                    assign_field "f" "stage" (int_lit 2);
                    stmt (Return (Some (bool_lit true))) ]
                  [ stmt (Return (Some (bool_lit false))) ] ])
           [];
         if_stmt (kind_is 4)
           (poll_child_stmts "child" "lc" "lr"
            @ [ if_stmt (ident "lr")
                  [ assign_field "f" "value"
                      (expr (Field (ident "lc", "value")));
                    assign_field "f" (slot_name 0) (int_lit 1);
                    assign_field "f" "stage" (int_lit 2);
                    stmt (Return (Some (bool_lit true))) ]
                  [] ]
            @ poll_child_stmts "child2" "rc" "rr"
            @ [ if_stmt (ident "rr")
                  [ assign_field "f" "value"
                      (expr (Field (ident "rc", "value")));
                    assign_field "f" (slot_name 0) (int_lit 2);
                    assign_field "f" "stage" (int_lit 2);
                    stmt (Return (Some (bool_lit true))) ]
                  [ stmt (Return (Some (bool_lit false))) ] ])
           [];
         (* BE kind 5: delay_ms timer.  Slot 0 is the
            monotonic deadline in ns stamped at construction;
            pending before it, ready (value 0) at/after it. *)
         if_stmt (kind_is 5)
           [ if_stmt
               (expr
                  (Binary
                     ( Ge,
                       expr
                         (Cast
                            ( expr
                                (Call ("sa_time_instant_ns", [])),
                              i64_ty )),
                       expr (Field (ident "f", slot_name 0)) )))
               [ assign_field "f" "value" (int_lit 0);
                 assign_field "f" "stage" (int_lit 2);
                 stmt (Return (Some (bool_lit true))) ]
               [ stmt (Return (Some (bool_lit false))) ] ]
           [] ]
       @ dispatch)
      (Some (bool_lit false))
  in
  let task_poll =
    mk_fn "__sla_task_poll" [ mk_borrow_param "t" task_struct_ty ]
      bool_ty
      [ if_stmt
          (expr
             (Binary (Eq, expr (Field (ident "t", "ready")), int_lit 1)))
          [ stmt (Return (Some (bool_lit false))) ] [];
        stmt (Let ("f", Some fut_struct_ty, expr (Field (ident "t", "fut"))));
        stmt
          (Let
             ( "r", Some bool_ty,
               expr
                 (Call ("__sla_fut_poll",
                        [ expr (Borrow (ident "f")) ])) ));
        assign_field "t" "fut" (ident "f");
        if_stmt (ident "r")
          [ assign_field "t" "ready" (int_lit 1);
            assign_field "t" "result"
              (expr (Field (ident "f", "value")));
            stmt (Return (Some (bool_lit true))) ]
          [ stmt (Return (Some (bool_lit false))) ] ]
      None
  in
  let exec_poll_one =
    mk_fn "__sla_exec_poll_one"
      [ mk_borrow_param "e" (Struct_ty "__SlaExec");
        mk_param "idx" i64_ty ]
      bool_ty
      [ stmt
          (Let
             ( "t", Some task_struct_ty,
               expr
                 (Index
                    (expr (Field (ident "e", "tasks")), ident "idx")) ));
        stmt
          (Let
             ( "r", Some bool_ty,
               expr
                 (Call ("__sla_task_poll",
                        [ expr (Borrow (ident "t")) ])) ));
        stmt
          (Place_assign
             ( expr
                 (Index (expr (Field (ident "e", "tasks")), ident "idx")),
               None, ident "t" )) ]
      (Some (ident "r"))
  in
  let exec_poll_ready_count =
    mk_fn "__sla_exec_poll_ready_count"
      [ mk_borrow_param "e" (Struct_ty "__SlaExec") ]
      (Prim Sa_types.U64)
      [ stmt (Let ("i", Some i64_ty, int_lit 0));
        stmt (Let ("c", Some (Prim Sa_types.U64), int_lit 0));
        stmt
          (While
             ( expr
                 (Binary
                    ( Lt, ident "i",
                      expr
                        (Cast
                           ( expr
                               (Method_call
                                  ( expr
                                      (Field (ident "e", "tasks")),
                                    "len", [] )),
                             i64_ty )) )),
               { stmts =
                   [ stmt
                       (Let
                          ( "t", Some task_struct_ty,
                            expr
                              (Index
                                 ( expr
                                     (Field (ident "e", "tasks")),
                                   ident "i" )) ));
                     stmt
                       (Expr_stmt
                          (expr
                             (Call
                                ( "__sla_task_poll",
                                  [ expr (Borrow (ident "t")) ] ))));
                     stmt
                       (Place_assign
                          ( expr
                              (Index
                                 ( expr
                                     (Field (ident "e", "tasks")),
                                   ident "i" )),
                            None, ident "t" ));
                     if_stmt
                       (expr
                          (Binary
                             ( Eq,
                               expr (Field (ident "t", "ready")),
                               int_lit 1 )))
                       [ stmt
                           (Place_assign
                              ( ident "c", None,
                                expr
                                  (Binary (Add, ident "c", int_lit 1)) )) ]
                       [];
                     stmt
                       (Place_assign
                          ( ident "i", None,
                            expr (Binary (Add, ident "i", int_lit 1)) )) ];
                 tail = None } )) ]
      (Some (ident "c"))
  in
  List.map
    (fun f -> Func f)
    [ vec1; set_child; fut_poll; task_poll; exec_poll_one;
      exec_poll_ready_count ]

(* ---- program transform ---- *)

(* slabob r8a: modelled std io/fs surface.  The parser maps
   [std::io::Result<T>]/[std::io::Error]/[std::fs::File]/
   [std::fs::OpenOptions]/[std::io::Stdin|Stdout|Stderr]/
   [std::io::ErrorKind] (rattle only) to generated
   [__SlaIo*] types; [transform_program] injects their
   declarations, method impls and the fd/open externs, and
   [rw_assoc] rewrites [std::io::stdout()] etc. and the
   [Write::write_all]/[Read::read_to_end] trait-qualified
   forms to ordinary method calls.  Semantics are real:
   open goes through [sa_std_fs_open_options] (flags
   read=1/write=2/create=4/truncate=8/append=16, custom
   flags passed through, handle = fd + 1000000), write/read
   loop over [sa_fd_write]/[sa_fd_read] with EINTR retry,
   and errors carry the raw errno from [sa_last_errno]
   plus the [ErrorKind] discriminant (0 code = a library
   error with no OS number, e.g. WriteZero/InvalidInput).
   Builder methods return [Self] by value: the Rust
   [&mut Self] return is frozen in SLA, and bob only uses
   the chained form, which reads identically.  A discarded
   builder statement ([opts.read(true);]) does not mutate
   [opts] here (known downgrade; bob has no such site). *)
let io_ty_name name =
  (String.length name > 7 && String.sub name 0 7 = "__SlaIo")
  || List.mem name
       [ "__SlaInstant"; "__SlaDuration"; "__SlaNonZeroUsize";
         "__SlaUtf8Error"; "__SlaTryFromSliceError";
         "__SlaTryFromIntError"; "__SlaInfallible" ]

(* The modelled-std runtime is spliced in when the program
   uses that surface.  The io/fs surface is rattle-only, but
   [try_into] (whose [Err] payloads are the modelled
   [__SlaTryFrom*Error] structs) is native SLA too, so its
   detection is not gated on rattle-compat. *)
let program_uses_io (prog : program) =
    let rattle = Sla_error.is_rattle_compat () in
    let rec ty_uses = function
      | Struct_ty name | Enum_ty name -> io_ty_name name
      | Vec_ty t | Slice_ty t | Ref_ty t | Mut_ref_ty t
      | Box_ty t | Refcell_ty t | Future_ty t | Task_ty t
      | Iter_ty t ->
          ty_uses t
      | Rc_ty (_, t) -> ty_uses t
      | Array_ty (t, _) -> ty_uses t
      | Generic_ty (_, args) -> List.exists ty_uses args
      | Closure_ty (ps, r) -> List.exists ty_uses ps || ty_uses r
      | _ -> false
    in
    let rec expr_uses (e : expr) =
      match e.edesc with
      | Assoc_call
          ( ( "std::io" | "io" | "std::io::Write" | "io::Write"
            | "std::io::Read" | "io::Read" | "std::io::ErrorKind"
            | "io::ErrorKind" | "std::fs::OpenOptions"
            | "fs::OpenOptions" | "std::fs::File" | "fs::File"
            | "std::fs" | "fs"
            | "std::thread" | "thread" | "std::time::Instant"
            | "time::Instant" | "Instant" | "std::time::Duration"
            | "time::Duration" | "Duration" | "std::process"
            | "std::env" | "env" | "std::str" | "str"
            | "std::os::linux" | "os::linux" | "linux"
            | "std::os" | "os" ),
            _,
            _ ) ->
          rattle
      | Call ("fstat", args) ->
          (* slabob r8c-b: bare [fstat] from [std::os::linux]
             needs the io runtime helper spliced in *)
          ignore args;
          rattle
      | Call (_, args) | Apply (_, args) | Assoc_call (_, _, args)
      | Generic_call (_, _, args) ->
          List.exists expr_uses args
      | Method_call (r, mname, args) ->
          (* [try_into] desugars in mono to a [Result] whose
             [Err] payload is a modelled error struct from
             this runtime (native and rattle alike). *)
          mname = "try_into"
          || (String.length mname > 9
              && String.sub mname 0 9 = "try_into<")
          || expr_uses r || List.exists expr_uses args
      | Binary (_, a, b) -> expr_uses a || expr_uses b
      | Unary (_, a) | Cast (a, _) | Ref a | Ref_mut a | Borrow a
      | Deref a | Try a | Await a | Some_ctor a | Ok_ctor a
      | Err_ctor a ->
          expr_uses a
          || (match e.edesc with
              | Cast (_, ty) -> ty_uses ty
              | _ -> false)
      | If_expr (c, t, el) ->
          expr_uses c || block_uses t
          || Option.fold ~none:false ~some:block_uses el
      | Array_lit es -> List.exists expr_uses es
      | Array_repeat (a, _) -> expr_uses a
      | Index (a, i) -> expr_uses a || expr_uses i
      | Struct_lit (name, fields, update) ->
          io_ty_name name
          || List.exists (fun (_, fe) -> expr_uses fe) fields
          || Option.fold ~none:false ~some:expr_uses update
      | Enum_lit (name, _, fields) ->
          io_ty_name name
          || List.exists (fun (_, fe) -> expr_uses fe) fields
      | Generic_struct_lit (name, targs, fields, update) ->
          io_ty_name name || List.exists ty_uses targs
          || List.exists (fun (_, fe) -> expr_uses fe) fields
          || Option.fold ~none:false ~some:expr_uses update
      | Generic_enum_lit (name, targs, _, fields) ->
          io_ty_name name || List.exists ty_uses targs
          || List.exists (fun (_, fe) -> expr_uses fe) fields
      | Field (a, _) -> expr_uses a
      | Match_expr (s, arms) ->
          expr_uses s
          || List.exists
               (fun (arm : match_arm) ->
                  (match arm.pat.pdesc with
                   | PEnum (name, _, _) -> io_ty_name name
                   | _ -> false)
                  || Option.fold ~none:false ~some:expr_uses
                       arm.guard
                  || block_uses arm.body)
               arms
      | Switch_expr (s, cases) ->
          expr_uses s
          || List.exists (fun c -> block_uses c.sbody) cases
      | Closure (ps, body) ->
          List.exists
            (fun p ->
               Option.fold ~none:false ~some:ty_uses p.cpty)
            ps
          || expr_uses body
      | Opt_chain (recv, _, template) ->
          expr_uses recv || expr_uses template
      | Nullish (a, b) -> expr_uses a || expr_uses b
      | Unsafe_expr b -> block_uses b
      | Go_spawn (_, call) -> expr_uses call
      | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _
      | Ident _ | None_ctor ->
          false
    and block_uses (b : block) =
      List.exists stmt_uses b.stmts
      || Option.fold ~none:false ~some:expr_uses b.tail
    and stmt_uses (s : stmt) =
      match s.sdesc with
      | Let (_, ann, e) | Let_const (_, ann, e) ->
          Option.fold ~none:false ~some:ty_uses ann
          || expr_uses e
      | Place_assign (p, _, v) -> expr_uses p || expr_uses v
      | Nullish_assign (p, v) -> expr_uses p || expr_uses v
      | Return (Some e) -> expr_uses e
      | Expr_stmt e -> expr_uses e
      | Defer e -> expr_uses e
      | Block_stmt b | Arena_block b -> block_uses b
      | While (c, b) -> expr_uses c || block_uses b
      | For (_, lo, hi, b) ->
          expr_uses lo || expr_uses hi || block_uses b
      | For_keys (_, recv, b) -> expr_uses recv || block_uses b
      | Return None | Break | Continue | Handle_fails _
      | Using_stmt _ | Select_stmt _ ->
          false
    in
    List.exists
      (function
        | Func f ->
            ty_uses f.ret_ty
            || List.exists (fun p -> ty_uses p.pty) f.params
            || block_uses f.body
        | Impl im ->
            io_ty_name im.itype
            || List.exists ty_uses im.itype_args
            || List.exists
                 (fun (m, _) ->
                    ty_uses m.ret_ty
                    || List.exists (fun p -> ty_uses p.pty) m.params
                    || block_uses m.body)
                 im.imethods
        | Test t -> block_uses t.tbody
        | Struct s ->
            io_ty_name s.sname
            || List.exists (fun (_, ty) -> ty_uses ty) s.sfields
        | Enum e ->
            io_ty_name e.ename
            || List.exists
                 (fun v ->
                    List.exists (fun (_, ty) -> ty_uses ty) v.vfields)
                 e.evariants
        | Const c -> ty_uses c.cty || expr_uses c.cvalue
        | Macro m -> block_uses m.mbody
        | Type_alias ad -> ty_uses ad.arhs
        | Import _ | Using _ | Sublanguage_reg _ | Shader _
        | Check_hook _ ->
            false)
      prog.decls

let supervised_seen = ref false

let uses_async_surface_inner (prog : program) =
  let rec ty_uses = function
    | Future_ty _ | Task_ty _ -> true
    | Struct_ty name when is_dyn_struct (Struct_ty name) -> true
    | Generic_ty ("Mutex", _) -> true
    | Generic_ty ("Chan", _) -> true
    | Generic_ty ("__SlaTuple", _) -> true
    (* slabob P0-C: element-position fixed arrays rewrite to
       numeric-field structs in [rewrite_ty]. *)
    | Vec_ty (Array_ty _) | Slice_ty (Array_ty _)
    | Box_ty (Array_ty _) | Refcell_ty (Array_ty _)
    | Rc_ty (_, Array_ty _) -> true
    | Vec_ty t | Array_ty (t, _) | Box_ty t | Refcell_ty t
    | Rc_ty (_, t) | Slice_ty t | Ref_ty t | Mut_ref_ty t
    | Iter_ty t -> ty_uses t
    | Generic_ty (_, args) ->
        List.exists
          (function Array_ty _ -> true | t -> ty_uses t)
          args
    | Closure_ty (ps, r) -> List.exists ty_uses ps || ty_uses r
    | _ -> false
  in
  let rec expr_uses (e : expr) =
    match e.edesc with
    | Await _ -> true
    | Go_spawn (supervised, call) ->
        if supervised then supervised_seen := true;
        ignore call;
        true
    | Assoc_call (("future" | "task" | "executor" | "poll" | "Chan"), _, _) ->
        true
    | Call
        ( ( "monitor" | "sched_block_on_timeout" | "done_new"
          | "done_signal" | "is_done" | "sa_task_trap_info" ),
          _ ) ->
        true
    | Assoc_call (("thread" | "Duration" | "Mutex" | "Instant"), _, args) ->
        ignore args; true
    | Call
        ( ( "delay_ms" | "thread_sleep" | "stack_alloc" | "PIN_MUT_NEW"
          | "PIN_MUT_GET_MUT" | "FUTURE_READY_POLL_STATE"
          | "POLL_IS_READY" | "POLL_IS_PENDING" | "POLL_VALUE"
          | "PTR_NULL" | "RAW_WAKER_NEW" | "WAKER_FROM_RAW"
          | "CONTEXT_FROM_WAKER" | "THREAD_SLEEP_MS" ),
          _ ) ->
        true
    | Call (_, args) | Apply (_, args) -> List.exists expr_uses args
    | Method_call (_, "map", [ { edesc = Closure _; _ } ]) ->
        (* slabob r7f: array [.map] expansion lives in this
           transform; Option/Result/iterator maps pass
           through unchanged. *)
        true
    | Method_call (r, _, args) ->
        expr_uses r || List.exists expr_uses args
    | Assoc_call (_, _, args) -> List.exists expr_uses args
    | Binary (_, a, b) -> expr_uses a || expr_uses b
    | Unary (_, a) | Cast (a, _) | Ref a | Ref_mut a | Borrow a | Deref a
    | Try a | Some_ctor a | Ok_ctor a | Err_ctor a -> expr_uses a
    | If_expr (c, t, el) ->
        expr_uses c || block_uses t
        || (match el with Some b -> block_uses b | None -> false)
    | Array_lit es -> List.exists expr_uses es
    | Array_repeat (a, _) -> expr_uses a
    | Index (a, i) -> expr_uses a || expr_uses i
    | Struct_lit (_, fields, update) ->
        List.exists (fun (_, fe) -> expr_uses fe) fields
        || (match update with Some u -> expr_uses u | None -> false)
    | Enum_lit (_, _, fields) ->
        List.exists (fun (_, fe) -> expr_uses fe) fields
    | Field (a, _) -> expr_uses a
    | Match_expr (s, arms) ->
        expr_uses s || List.exists (fun (arm : match_arm) -> block_uses arm.body) arms
    | Switch_expr (s, cases) ->
        expr_uses s
        || List.exists (fun c -> block_uses c.sbody) cases
    | Generic_call (_, _, args) -> List.exists expr_uses args
    | Generic_struct_lit (_, _, fields, update) ->
        List.exists (fun (_, fe) -> expr_uses fe) fields
        || (match update with Some u -> expr_uses u | None -> false)
    | Generic_enum_lit (_, _, _, fields) ->
        List.exists (fun (_, fe) -> expr_uses fe) fields
    | Closure (_, body) -> expr_uses body
    | Opt_chain (recv, _, template) ->
        expr_uses recv || expr_uses template
    | Nullish (a, b) -> expr_uses a || expr_uses b
    | Unsafe_expr b -> block_uses b
    | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ | Ident _
    | None_ctor -> false
  and block_uses (b : block) =
    List.exists stmt_uses b.stmts
    || (match b.tail with Some t -> expr_uses t | None -> false)
  and stmt_uses (s : stmt) =
    match s.sdesc with
    | Let (_, ann, e) | Let_const (_, ann, e) ->
        (match ann with Some ty -> ty_uses ty | None -> false)
        || expr_uses e
    | Place_assign (p, _, v) -> expr_uses p || expr_uses v
    | Nullish_assign (p, v) -> expr_uses p || expr_uses v
    | Return (Some e) -> expr_uses e
    | Expr_stmt e -> expr_uses e
    | Defer e -> expr_uses e
    | Block_stmt b | Arena_block b -> block_uses b
    | While (c, b) -> expr_uses c || block_uses b
    | For (_, lo, hi, b) ->
        expr_uses lo || expr_uses hi || block_uses b
    | For_keys (_, recv, b) -> expr_uses recv || block_uses b
    | Select_stmt _ -> true
    | Return None | Break | Continue | Handle_fails _ | Using_stmt _ -> false
  in
  List.exists
    (fun x -> x)
    (List.map
       (function
      | Func f ->
          f.is_async || ty_uses f.ret_ty
          || List.exists (fun p -> ty_uses p.pty) f.params
          || block_uses f.body
      | Impl im ->
          (String.length im.itype > 10
           && String.sub im.itype 0 10 = "__BtTrait_")
          || List.exists
               (fun (m, _) ->
                  m.is_async || block_uses m.body
                  || ty_uses m.ret_ty
                  || List.exists (fun p -> ty_uses p.pty) m.params
                  || (String.length m.fname > 9
                      && String.sub m.fname 0 9 = "__bt_dyn_"))
               im.imethods
      | Test t -> block_uses t.tbody
      | Struct s -> List.exists (fun (_, ty) -> ty_uses ty) s.sfields
      | Enum e ->
          List.exists
            (fun v -> List.exists (fun (_, ty) -> ty_uses ty) v.vfields)
            e.evariants
      | Const c -> ty_uses c.cty || expr_uses c.cvalue
      | Macro m -> block_uses m.mbody
      | Type_alias ad -> ty_uses ad.arhs
      | Import _ | Using _ | Sublanguage_reg _ | Shader _ | Check_hook _ -> false)
       prog.decls)

let uses_async_surface (prog : program) =
  program_uses_io prog || uses_async_surface_inner prog

(* BT generic async: monomorphize [async fn f<T>(...)] per
   call site before the state-machine transform.  Type
   arguments come from turbofish or from scalar/struct
   argument inference; anything else is a loud error. *)
let bt_generic_async (prog : program) : program =
  let generics =
    List.filter_map
      (function
        | Func f when f.is_async && f.ftparams <> [] -> Some f
        | _ -> None)
      prog.decls
  in
  if generics = [] then prog
  else begin
    let subst_ty subst =
      let rec go = function
        | Ty_var n -> (
            match List.assoc_opt n subst with Some t -> t | None -> Ty_var n)
        | Vec_ty t -> Vec_ty (go t)
        | Array_ty (t, n) -> Array_ty (go t, n)
        | Box_ty t -> Box_ty (go t)
        | Rc_ty (k, t) -> Rc_ty (k, go t)
        | Refcell_ty t -> Refcell_ty (go t)
        | Slice_ty t -> Slice_ty (go t)
        | Ref_ty t -> Ref_ty (go t)
        | Future_ty t -> Future_ty (go t)
        | Task_ty t -> Task_ty (go t)
        | Generic_ty (n, args) -> Generic_ty (n, List.map go args)
        | Closure_ty (ps, r) -> Closure_ty (List.map go ps, go r)
        | ty -> ty
      in
      go
    in
    let rec subst_expr subst (e : expr) : expr =
      let go = subst_expr subst in
      let edesc =
        match e.edesc with
        | Cast (a, ty) -> Cast (go a, subst_ty subst ty)
        | Call (n, args) -> Call (n, List.map go args)
        | Generic_call (n, targs, args) ->
            Generic_call (n, List.map (subst_ty subst) targs, List.map go args)
        | Method_call (r, m, args) -> Method_call (go r, m, List.map go args)
        | Assoc_call (t, m, args) -> Assoc_call (t, m, List.map go args)
        | Binary (op, a, b) -> Binary (op, go a, go b)
        | Unary (op, a) -> Unary (op, go a)
        | Await a -> Await (go a)
        | Ref a -> Ref (go a)
        | Ref_mut a -> Ref_mut (go a)
        | Borrow a -> Borrow (go a)
        | Deref a -> Deref (go a)
        | Try a -> Try (go a)
        | Field (a, f) -> Field (go a, f)
        | Index (a, i) -> Index (go a, go i)
        | Array_lit es -> Array_lit (List.map go es)
        | Array_repeat (a, n) -> Array_repeat (go a, n)
        | Struct_lit (n, fs, u) ->
            Struct_lit (n, List.map (fun (f, x) -> (f, go x)) fs, Option.map go u)
        | Generic_struct_lit (n, targs, fs, u) ->
            Generic_struct_lit
              ( n, List.map (subst_ty subst) targs,
                List.map (fun (f, x) -> (f, go x)) fs, Option.map go u )
        | Enum_lit (n, v, fs) ->
            Enum_lit (n, v, List.map (fun (f, x) -> (f, go x)) fs)
        | Generic_enum_lit (n, targs, v, fs) ->
            Generic_enum_lit
              ( n, List.map (subst_ty subst) targs, v,
                List.map (fun (f, x) -> (f, go x)) fs )
        | If_expr (c, t, el) ->
            If_expr (go c, subst_block subst t, Option.map (subst_block subst) el)
        | Match_expr (scrut, arms) ->
            Match_expr
              ( go scrut,
                List.map
                  (fun (arm : match_arm) ->
                     { arm with
                       guard = Option.map go arm.guard;
                       body = subst_block subst arm.body })
                  arms )
        | Switch_expr (scrut, cases) ->
            Switch_expr
              ( go scrut,
                List.map
                  (fun c -> { c with sbody = subst_block subst c.sbody })
                  cases )
        | Closure (ps, body) ->
            Closure
              ( List.map
                  (fun p -> { p with cpty = Option.map (subst_ty subst) p.cpty })
                  ps,
                go body )
        | Apply (f, args) -> Apply (go f, List.map go args)
        | Some_ctor a -> Some_ctor (go a)
        | Ok_ctor a -> Ok_ctor (go a)
        | Err_ctor a -> Err_ctor (go a)
        | other -> other
      in
      { e with edesc }
    and subst_block subst (b : block) : block =
      { stmts = List.map (subst_stmt subst) b.stmts;
        tail = Option.map (subst_expr subst) b.tail }
    and subst_stmt subst (s : stmt) : stmt =
      let sdesc =
        match s.sdesc with
        | Let (n, ann, e) | Let_const (n, ann, e) ->
            Let (n, Option.map (subst_ty subst) ann, subst_expr subst e)
        | Place_assign (p, op, v) ->
            Place_assign (subst_expr subst p, op, subst_expr subst v)
        | Return v -> Return (Option.map (subst_expr subst) v)
        | Expr_stmt e -> Expr_stmt (subst_expr subst e)
        | Defer e -> Defer (subst_expr subst e)
        | Block_stmt b -> Block_stmt (subst_block subst b)
        | Arena_block b -> Arena_block (subst_block subst b)
        | While (c, b) -> While (subst_expr subst c, subst_block subst b)
        | For (n, lo, hi, b) ->
            For (n, subst_expr subst lo, subst_expr subst hi, subst_block subst b)
        | other -> other
      in
      { s with sdesc }
    in
    let clones = ref [] in
    let clone_for (f : func_decl) subst span =
      let missing =
        List.filter (fun t -> not (List.mem_assoc t subst)) f.ftparams
      in
      if missing <> [] then
        err span
          (Printf.sprintf
             "cannot infer type argument(s) %s for generic async fn '%s' \
              (write %s::<T>(...))"
             (String.concat ", " missing) f.fname f.fname);
      let name =
        f.fname ^ "__bt_"
        ^ String.concat "_"
            (List.map
               (fun t -> ty_mangle (List.assoc t subst))
               f.ftparams)
      in
      if not (List.exists (fun (c : func_decl) -> c.fname = name) !clones)
      then
        clones :=
          { f with
            fname = name;
            ftparams = [];
            params =
              List.map
                (fun p -> { p with pty = subst_ty subst p.pty })
                f.params;
            ret_ty = subst_ty subst f.ret_ty;
            body = subst_block subst f.body }
          :: !clones;
      name
    in
    let infer_arg env (e : expr) : ty option =
      match e.edesc with
      | Int_lit (_, Some p) -> Some (Prim p)
      | Int_lit _ -> Some i64_ty
      | Bool_lit _ -> Some bool_ty
      | Float_lit (_, suf) ->
          Some (Prim (Option.value suf ~default:Sa_types.F64))
      | Ident n -> List.assoc_opt n env
      | Cast (_, ty) -> Some ty
      | Struct_lit (n, _, _) -> Some (Struct_ty n)
      | _ -> None
    in
    (* Rewrite calls in one function body; [env] maps locals
       to annotated types for inference. *)
    let rec rw_calls env (e : expr) : expr =
      let go = rw_calls env in
      let edesc =
        match e.edesc with
        | Call (name, args) -> (
            match List.find_opt (fun (f : func_decl) -> f.fname = name) generics with
            | Some f ->
                let subst =
                  List.filter_map
                    (fun ((p : param), a) ->
                       match p.pty with
                       | Ty_var t -> (
                           match infer_arg env a with
                           | Some ty -> Some (t, ty)
                           | None -> None)
                       | _ -> None)
                    (List.combine f.params args)
                in
                Call (clone_for f subst e.espan, List.map go args)
            | None -> Call (name, List.map go args))
        | Generic_call (name, targs, args) -> (
            match List.find_opt (fun (f : func_decl) -> f.fname = name) generics with
            | Some f ->
                if List.length targs <> List.length f.ftparams then
                  err e.espan
                    (Printf.sprintf
                       "generic async fn '%s' takes %d type argument(s)"
                       name (List.length f.ftparams));
                Call
                  ( clone_for f (List.combine f.ftparams targs) e.espan,
                    List.map go args )
            | None -> Generic_call (name, targs, List.map go args))
        | Method_call (r, m, args) -> Method_call (go r, m, List.map go args)
        | Assoc_call (t, m, args) -> Assoc_call (t, m, List.map go args)
        | Binary (op, a, b) -> Binary (op, go a, go b)
        | Unary (op, a) -> Unary (op, go a)
        | Await a -> Await (go a)
        | Ref a -> Ref (go a)
        | Ref_mut a -> Ref_mut (go a)
        | Borrow a -> Borrow (go a)
        | Deref a -> Deref (go a)
        | Try a -> Try (go a)
        | Cast (a, ty) -> Cast (go a, ty)
        | Field (a, f) -> Field (go a, f)
        | Index (a, i) -> Index (go a, go i)
        | Array_lit es -> Array_lit (List.map go es)
        | Array_repeat (a, n) -> Array_repeat (go a, n)
        | Struct_lit (n, fs, u) ->
            Struct_lit (n, List.map (fun (f, x) -> (f, go x)) fs, Option.map go u)
        | Generic_struct_lit (n, targs, fs, u) ->
            Generic_struct_lit
              (n, targs, List.map (fun (f, x) -> (f, go x)) fs, Option.map go u)
        | Enum_lit (n, v, fs) ->
            Enum_lit (n, v, List.map (fun (f, x) -> (f, go x)) fs)
        | Generic_enum_lit (n, targs, v, fs) ->
            Generic_enum_lit
              (n, targs, v, List.map (fun (f, x) -> (f, go x)) fs)
        | If_expr (c, t, el) ->
            If_expr (go c, rw_block_calls env t, Option.map (rw_block_calls env) el)
        | Match_expr (scrut, arms) ->
            Match_expr
              ( go scrut,
                List.map
                  (fun (arm : match_arm) ->
                     { arm with
                       guard = Option.map go arm.guard;
                       body = rw_block_calls env arm.body })
                  arms )
        | Switch_expr (scrut, cases) ->
            Switch_expr
              ( go scrut,
                List.map
                  (fun c -> { c with sbody = rw_block_calls env c.sbody })
                  cases )
        | Closure (ps, body) -> Closure (ps, go body)
        | Apply (f, args) -> Apply (go f, List.map go args)
        | Some_ctor a -> Some_ctor (go a)
        | Ok_ctor a -> Ok_ctor (go a)
        | Err_ctor a -> Err_ctor (go a)
        | other -> other
      in
      { e with edesc }
    and rw_block_calls env (b : block) : block =
      let env = ref env in
      let stmts =
        List.map
          (fun (s : stmt) ->
             let sdesc =
               match s.sdesc with
               | Let (n, ann, e) | Let_const (n, ann, e) ->
                   let e' = rw_calls !env e in
                   (match ann with
                    | Some ty -> env := (n, ty) :: !env
                    | None -> ());
                   Let (n, ann, e')
               | Place_assign (p, op, v) ->
                   Place_assign (rw_calls !env p, op, rw_calls !env v)
               | Return v -> Return (Option.map (rw_calls !env) v)
               | Expr_stmt e -> Expr_stmt (rw_calls !env e)
               | Defer e -> Defer (rw_calls !env e)
               | Block_stmt b -> Block_stmt (rw_block_calls !env b)
               | Arena_block b -> Arena_block (rw_block_calls !env b)
               | While (c, b) -> While (rw_calls !env c, rw_block_calls !env b)
               | For (n, lo, hi, b) ->
                   For
                     ( n, rw_calls !env lo, rw_calls !env hi,
                       rw_block_calls ((n, i64_ty) :: !env) b )
               | other -> other
             in
             { s with sdesc })
          b.stmts
      in
      { stmts; tail = Option.map (rw_calls !env) b.tail }
    in
    let rw_func (f : func_decl) =
      let env = List.map (fun (p : param) -> (p.pname, p.pty)) f.params in
      { f with body = rw_block_calls env f.body }
    in
    (* Iterate: clones may call other generic async fns. *)
    let decls = ref prog.decls in
    for _round = 1 to 8 do
      let before = List.length !clones in
      decls :=
        List.filter_map
          (function
            | Func f
              when f.is_async && f.ftparams <> []
                   && List.exists
                        (fun (g : func_decl) -> g.fname = f.fname)
                        generics ->
                None
            | Func f -> Some (Func (rw_func f))
            | Impl im ->
                Some
                  (Impl
                     { im with
                       imethods =
                         List.map (fun (m, hs) -> (rw_func m, hs)) im.imethods })
            | Test t -> Some (Test { t with tbody = rw_block_calls [] t.tbody })
            | other -> Some other)
          !decls;
      let new_clones =
        List.filter
          (fun (c : func_decl) ->
             not
               (List.exists
                  (function Func f -> f.fname = c.fname | _ -> false)
                  !decls))
          !clones
      in
      decls := !decls @ List.map (fun c -> Func c) new_clones;
      if List.length !clones = before && new_clones = [] then ()
    done;
    { decls = !decls }
  end

(* face4 runtime: generated SLA source parsed once per
   program that uses go/Chan/select.  The state block is
   an [Rc] allocation whose raw base is the channel
   handle; every access casts the handle back and forgets
   the cast binding so the count never moves. *)
let go_chan_runtime_src =
  {|
struct __SlaChanState {
    cap: u64, len: u64, head: u64, tail: u64,
    closed: u64, alive: u64, reserved: u64, recv_wait: u64,
    mutex: i64, buf: Vec<u64>
}
struct __SlaChanWords { w0: u64, w1: u64, closed: bool, ready: bool }
struct __SlaGoTask {
    thr: i64, done: u64, joined: u64, supervised: u64,
    trap_code: i64, trap_msg: String, consumed: u64
}

fn __sla_chan_make(cap: u64) -> u64 {
    let h: i64 = 0;
    let rc = sa_sync_mutex_new(&h);
    if rc != 0 { panic(9401); };
    let buf: Vec<u64> = Vec::new();
    let slots = if cap == 0 { 2 } else { cap * 2 };
    let i: u64 = 0;
    while i < slots {
        buf.push(0);
        i = i + 1;
    }
    let st = Rc::new(__SlaChanState {
        cap: cap, len: 0, head: 0, tail: 0, closed: 0,
        alive: 1, reserved: 0, recv_wait: 0, mutex: h,
        buf: buf
    });
    return Rc::into_raw(st) as u64;
}

fn __sla_chan_try_send(ch: u64, w0: u64, w1: u64) -> u64 {
    let st: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    if (*st).alive == 0 { panic(9402); };
    sa_sync_mutex_lock((*st).mutex);
    if (*st).closed != 0 {
        sa_sync_mutex_unlock((*st).mutex);
        __sla_trap_or_panic(1, format("send on closed channel"));
    };
    let room: bool = false;
    if (*st).cap == 0 {
        if (*st).len == 0 && (*st).reserved == 0 && (*st).recv_wait > 0 {
            room = true;
        };
    } else if (*st).len < (*st).cap {
        room = true;
    };
    if !room {
        sa_sync_mutex_unlock((*st).mutex);
        mem::forget(st);
        return 0;
    };
    let eff = if (*st).cap == 0 { 1 } else { (*st).cap };
    let idx = ((*st).tail % eff) * 2;
    (*st).buf[idx] = w0;
    (*st).buf[idx + 1] = w1;
    (*st).tail = (*st).tail + 1;
    (*st).len = (*st).len + 1;
    if (*st).cap == 0 { (*st).reserved = 1; };
    sa_sync_mutex_unlock((*st).mutex);
    mem::forget(st);
    return 1;
}

fn __sla_chan_send_words(ch: u64, w0: u64, w1: u64) {
    let st: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    let cap = (*st).cap;
    mem::forget(st);
    if cap != 0 {
        while __sla_chan_try_send(ch, w0, w1) == 0 {
            sa_task_sleep_ns(100000);
        }
        return;
    };
    // Rendezvous: reserve the single slot, put, then wait
    // until a receiver takes it.
    let put: bool = false;
    while !put {
        let s2: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
        sa_sync_mutex_lock((*s2).mutex);
        if (*s2).closed != 0 {
            sa_sync_mutex_unlock((*s2).mutex);
            __sla_trap_or_panic(1, format("send on closed channel"));
        };
        if (*s2).len == 0 && (*s2).reserved == 0 {
            let idx = ((*s2).tail % 1) * 2;
            (*s2).buf[idx] = w0;
            (*s2).buf[idx + 1] = w1;
            (*s2).tail = (*s2).tail + 1;
            (*s2).len = 1;
            (*s2).reserved = 1;
            put = true;
        };
        sa_sync_mutex_unlock((*s2).mutex);
        mem::forget(s2);
        if !put { sa_task_sleep_ns(100000); };
    }
    let taken: bool = false;
    while !taken {
        let s3: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
        sa_sync_mutex_lock((*s3).mutex);
        if (*s3).len == 0 {
            (*s3).reserved = 0;
            taken = true;
        };
        sa_sync_mutex_unlock((*s3).mutex);
        mem::forget(s3);
        if !taken { sa_task_sleep_ns(100000); };
    }
}

fn __sla_chan_rendezvous_ack(ch: u64) {
    let taken: bool = false;
    while !taken {
        let chc: u64 = ch;
        let s2: Rc<__SlaChanState> = chc as Rc<__SlaChanState>;
        if (*s2).cap != 0 {
            mem::forget(s2);
            return;
        };
        sa_sync_mutex_lock((*s2).mutex);
        if (*s2).len == 0 {
            (*s2).reserved = 0;
            taken = true;
        };
        sa_sync_mutex_unlock((*s2).mutex);
        mem::forget(s2);
        if !taken { sa_task_sleep_ns(100000); };
    }
}

fn __sla_chan_try_recv(ch: u64) -> __SlaChanWords {
    let st: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    if (*st).alive == 0 { panic(9402); };
    sa_sync_mutex_lock((*st).mutex);
    if (*st).len > 0 {
        let eff = if (*st).cap == 0 { 1 } else { (*st).cap };
        let idx = ((*st).head % eff) * 2;
        let w0 = (*st).buf[idx];
        let w1 = (*st).buf[idx + 1];
        (*st).head = (*st).head + 1;
        (*st).len = (*st).len - 1;
        sa_sync_mutex_unlock((*st).mutex);
        mem::forget(st);
        return __SlaChanWords { w0: w0, w1: w1, closed: false, ready: true };
    };
    let closed = (*st).closed != 0;
    sa_sync_mutex_unlock((*st).mutex);
    mem::forget(st);
    return __SlaChanWords { w0: 0, w1: 0, closed: closed, ready: closed };
}

fn __sla_chan_recv_words(ch: u64) -> __SlaChanWords {
    let st: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    sa_sync_mutex_lock((*st).mutex);
    (*st).recv_wait = (*st).recv_wait + 1;
    sa_sync_mutex_unlock((*st).mutex);
    mem::forget(st);
    let out = __SlaChanWords { w0: 0, w1: 0, closed: false, ready: false };
    let done: bool = false;
    while !done {
        let w = __sla_chan_try_recv(ch);
        if w.ready {
            out = w;
            done = true;
        } else {
            sa_task_sleep_ns(100000);
        };
    }
    let s2: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    sa_sync_mutex_lock((*s2).mutex);
    (*s2).recv_wait = (*s2).recv_wait - 1;
    sa_sync_mutex_unlock((*s2).mutex);
    mem::forget(s2);
    return out;
}

fn __sla_chan_close(ch: u64) {
    let st: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    if (*st).alive == 0 { panic(9402); };
    sa_sync_mutex_lock((*st).mutex);
    if (*st).closed != 0 {
        sa_sync_mutex_unlock((*st).mutex);
        __sla_trap_or_panic(4, format("close of closed channel"));
    };
    (*st).closed = 1;
    sa_sync_mutex_unlock((*st).mutex);
    mem::forget(st);
}

fn __sla_chan_close_quiet(ch: u64) {
    let st: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    sa_sync_mutex_lock((*st).mutex);
    (*st).closed = 1;
    sa_sync_mutex_unlock((*st).mutex);
    mem::forget(st);
}

fn __sla_chan_destroy(ch: u64) {
    let st: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    sa_sync_mutex_lock((*st).mutex);
    if (*st).alive == 0 {
        sa_sync_mutex_unlock((*st).mutex);
        panic(9402);
    };
    (*st).alive = 0;
    sa_sync_mutex_unlock((*st).mutex);
    mem::forget(st);
}

fn __sla_chan_len(ch: u64) -> u64 {
    let st: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    sa_sync_mutex_lock((*st).mutex);
    let n = (*st).len;
    sa_sync_mutex_unlock((*st).mutex);
    mem::forget(st);
    return n;
}

fn __sla_chan_cap(ch: u64) -> u64 {
    let st: Rc<__SlaChanState> = ch as Rc<__SlaChanState>;
    let n = (*st).cap;
    mem::forget(st);
    return n;
}

fn __sla_go_task_new(supervised: u64) -> u64 {
    let t = Rc::new(__SlaGoTask {
        thr: 0, done: 0, joined: 0, supervised: supervised,
        trap_code: 0, trap_msg: format(""), consumed: 0
    });
    return Rc::into_raw(t) as u64;
}

// Z2 supervised trap: the armed task handle lives in TLS.
// A supervised entry arms its own task, a plain entry arms
// 0 (so a plain worker spawned from a supervised one does
// not inherit the sink), and the previous value is
// restored on clean exit for nested spawns.
fn __sla_go_trap_arm(h: u64) -> u64 {
    let prev = sa_thr_tls_get() as u64;
    sa_thr_tls_set(h as i64);
    return prev;
}

fn __sla_go_trap_disarm(prev: u64) {
    sa_thr_tls_set(prev as i64);
}

// Record a trap in the armed supervised task and exit the
// thread (skipping drops exactly as a panic would, so no
// owned value is released twice); with no task armed this
// is the ordinary panic: message printed, panic(code).
fn __sla_trap_or_panic(code: i64, msg: String) -> i32 {
    let h = sa_thr_tls_get() as u64;
    if h != 0 {
        let t: Rc<__SlaGoTask> = h as Rc<__SlaGoTask>;
        (*t).trap_code = code;
        if len(msg) > 0 {
            (*t).trap_msg = msg;
        } else if code == 1 {
            (*t).trap_msg = format("send on closed channel");
        } else if code == 4 {
            (*t).trap_msg = format("close of closed channel");
        } else {
            (*t).trap_msg = format("panic");
        };
        (*t).done = 1;
        mem::forget(t);
        sa_thr_tls_set(0);
        sa_thr_exit(0);
        return 0;
    };
    if len(msg) > 0 {
        println("{}", msg);
    };
    panic(code);
    return 0;
}

fn __sla_go_trap_info(h: u64, code: &mut i32, msg_ptr: &mut ptr,
                      msg_len: &mut u64) -> i32 {
    let t: Rc<__SlaGoTask> = h as Rc<__SlaGoTask>;
    if (*t).done == 0 || (*t).trap_code == 0 || (*t).consumed != 0 {
        mem::forget(t);
        return -1;
    };
    (*t).consumed = 1;
    *code = (*t).trap_code as i32;
    *msg_ptr = (*t).trap_msg as ptr;
    *msg_len = len((*t).trap_msg) as u64;
    mem::forget(t);
    return 0;
}

fn __sla_go_task_set_thr(h: u64, thr: i64) {
    let t: Rc<__SlaGoTask> = h as Rc<__SlaGoTask>;
    (*t).thr = thr;
    mem::forget(t);
}

fn __sla_go_done(h: u64) {
    let t: Rc<__SlaGoTask> = h as Rc<__SlaGoTask>;
    (*t).done = 1;
    mem::forget(t);
}

fn __sla_go_join(h: u64) -> i32 {
    // Held trap: joining a trapped supervised task reports
    // 100 every time until trap_info consumes it (and the
    // trap code stays readable by monitor after that).
    let t: Rc<__SlaGoTask> = h as Rc<__SlaGoTask>;
    if (*t).joined != 0 {
        let trapped = (*t).trap_code != 0;
        mem::forget(t);
        if trapped { return 100; };
        return 0;
    };
    (*t).joined = 1;
    let thr = (*t).thr;
    mem::forget(t);
    if thr != 0 {
        let r = __bt_thr_join(thr);
        if r == 999999 { panic(9403); };
    };
    let t2: Rc<__SlaGoTask> = h as Rc<__SlaGoTask>;
    let trapped = (*t2).trap_code != 0;
    mem::forget(t2);
    if trapped { return 100; };
    return 0;
}

fn __sla_monitor_worker(h: u64, ch: u64) {
    let done: bool = false;
    while !done {
        let t: Rc<__SlaGoTask> = h as Rc<__SlaGoTask>;
        if (*t).done != 0 { done = true; };
        mem::forget(t);
        if !done { sa_task_sleep_ns(100000); };
    }
    let t: Rc<__SlaGoTask> = h as Rc<__SlaGoTask>;
    let code = (*t).trap_code as u64;
    mem::forget(t);
    __sla_chan_send_words(ch, h, code);
}
|}

(* slabob r8a generated std io/fs runtime (native SLA,
   parsed and spliced like [go_chan_runtime_src]; the fd/open
   externs are declared in [transform_program]).  ErrorKind
   discriminants follow the Rust std variant order; [kind]
   in [__SlaIoError] is that discriminant, [code] the raw
   errno (0 for library errors: WriteZero, InvalidInput
   from an embedded NUL, InvalidData). *)
let io_runtime_src =
  {|
struct __SlaIoError { code: i32, kind: i32 }
enum __SlaIoErrorKind {
    NotFound, PermissionDenied, ConnectionRefused,
    ConnectionReset, HostUnreachable, NetworkUnreachable,
    ConnectionAborted, NotConnected, AddrInUse,
    AddrNotAvailable, NetworkDown, BrokenPipe, AlreadyExists,
    WouldBlock, NotADirectory, IsADirectory, DirectoryNotEmpty,
    ReadOnlyFilesystem, FilesystemLoop, StaleNetworkFileHandle,
    InvalidInput, InvalidData, TimedOut, WriteZero, StorageFull,
    NotSeekable, QuotaExceeded, FileTooLarge, ResourceBusy,
    ExecutableFileBusy, Deadlock, CrossesDevices, TooManyLinks,
    InvalidFilename, ArgumentListTooLong, Interrupted,
    Unsupported, UnexpectedEof, OutOfMemory, Other
}
struct __SlaIoFile { fd: i64 }
struct __SlaIoStdin { fd: i64 }
struct __SlaIoStdout { fd: i64 }
struct __SlaIoStderr { fd: i64 }
struct __SlaIoOpenOptions { flags: u32, custom: u32, mode: u32 }

fn __sla_io_kind_of(code: i32) -> i32 {
    match code {
        2 => 0, 13 => 1, 1 => 1, 111 => 2, 104 => 3,
        113 => 4, 101 => 5, 103 => 6, 107 => 7, 98 => 8,
        99 => 9, 100 => 10, 32 => 11, 17 => 12, 11 => 13,
        20 => 14, 21 => 15, 39 => 16, 30 => 17, 40 => 18,
        116 => 19, 22 => 20, 110 => 22, 28 => 24, 29 => 25,
        122 => 26, 27 => 27, 16 => 28, 26 => 29, 35 => 30,
        18 => 31, 31 => 32, 36 => 33, 7 => 34, 4 => 35,
        95 => 36, 12 => 38, _ => 39,
    }
}

fn __sla_io_last_error() -> __SlaIoError {
    let c = sa_last_errno();
    return __SlaIoError { code: c, kind: __sla_io_kind_of(c) };
}

fn __sla_io_write_all(fd: i64, buf: &[u8]) -> Result<(), __SlaIoError> {
    let off: u64 = 0;
    let total = buf.len() as u64;
    while off < total {
        let rest = buf[off as usize..];
        let n = unsafe {
            sa_fd_write(fd as i32, rest.as_ptr(), total - off)
        };
        if n > 0 {
            off = off + n as u64;
        } else if n == 0 {
            return Err(__SlaIoError { code: 0, kind: 23 });
        } else {
            let e = sa_last_errno();
            if e != 4 {
                return Err(__SlaIoError {
                    code: e, kind: __sla_io_kind_of(e)
                });
            };
        };
    }
    return Ok(());
}

fn __sla_io_read_to_end(fd: i64, buf: &mut Vec<u8>) -> Result<u64, __SlaIoError> {
    let start = buf.len() as u64;
    let chunk: [u8; 8192] = [0; 8192];
    let done: bool = false;
    while !done {
        let n = unsafe {
            sa_fd_read(fd as i32, chunk.as_ptr(), 8192)
        };
        if n > 0 {
            // work-a 61: byte-push loop, not the slice
            // form of extend_from_slice, which silently
            // reads garbage today (recorded residual);
            // that made read_to_end return empty.
            let j: u64 = 0;
            while j < n as u64 {
                buf.push(chunk[j as usize]);
                j = j + 1;
            }
        } else if n == 0 {
            done = true;
        } else {
            let e = sa_last_errno();
            if e != 4 {
                return Err(__SlaIoError {
                    code: e, kind: __sla_io_kind_of(e)
                });
            };
        };
    }
    return Ok(buf.len() as u64 - start);
}

fn __sla_io_stdin() -> __SlaIoStdin {
    return __SlaIoStdin { fd: 0 };
}

fn __sla_io_stdout() -> __SlaIoStdout {
    return __SlaIoStdout { fd: 1 };
}

fn __sla_io_stderr() -> __SlaIoStderr {
    return __SlaIoStderr { fd: 2 };
}

impl __SlaIoError {
    fn raw_os_error(self) -> Option<i32> {
        if self.code == 0 { return None; };
        return Some(self.code);
    }
    fn kind(self) -> __SlaIoErrorKind {
        match self.kind {
            0 => __SlaIoErrorKind::NotFound,
            1 => __SlaIoErrorKind::PermissionDenied,
            2 => __SlaIoErrorKind::ConnectionRefused,
            3 => __SlaIoErrorKind::ConnectionReset,
            4 => __SlaIoErrorKind::HostUnreachable,
            5 => __SlaIoErrorKind::NetworkUnreachable,
            6 => __SlaIoErrorKind::ConnectionAborted,
            7 => __SlaIoErrorKind::NotConnected,
            8 => __SlaIoErrorKind::AddrInUse,
            9 => __SlaIoErrorKind::AddrNotAvailable,
            10 => __SlaIoErrorKind::NetworkDown,
            11 => __SlaIoErrorKind::BrokenPipe,
            12 => __SlaIoErrorKind::AlreadyExists,
            13 => __SlaIoErrorKind::WouldBlock,
            14 => __SlaIoErrorKind::NotADirectory,
            15 => __SlaIoErrorKind::IsADirectory,
            16 => __SlaIoErrorKind::DirectoryNotEmpty,
            17 => __SlaIoErrorKind::ReadOnlyFilesystem,
            18 => __SlaIoErrorKind::FilesystemLoop,
            19 => __SlaIoErrorKind::StaleNetworkFileHandle,
            20 => __SlaIoErrorKind::InvalidInput,
            21 => __SlaIoErrorKind::InvalidData,
            22 => __SlaIoErrorKind::TimedOut,
            23 => __SlaIoErrorKind::WriteZero,
            24 => __SlaIoErrorKind::StorageFull,
            25 => __SlaIoErrorKind::NotSeekable,
            26 => __SlaIoErrorKind::QuotaExceeded,
            27 => __SlaIoErrorKind::FileTooLarge,
            28 => __SlaIoErrorKind::ResourceBusy,
            29 => __SlaIoErrorKind::ExecutableFileBusy,
            30 => __SlaIoErrorKind::Deadlock,
            31 => __SlaIoErrorKind::CrossesDevices,
            32 => __SlaIoErrorKind::TooManyLinks,
            33 => __SlaIoErrorKind::InvalidFilename,
            34 => __SlaIoErrorKind::ArgumentListTooLong,
            35 => __SlaIoErrorKind::Interrupted,
            36 => __SlaIoErrorKind::Unsupported,
            37 => __SlaIoErrorKind::UnexpectedEof,
            38 => __SlaIoErrorKind::OutOfMemory,
            _ => __SlaIoErrorKind::Other,
        }
    }
}

impl __SlaIoFile {
    fn write_all(self, buf: &[u8]) -> Result<(), __SlaIoError> {
        return __sla_io_write_all(self.fd, buf);
    }
    fn read_to_end(self, buf: &mut Vec<u8>) -> Result<u64, __SlaIoError> {
        return __sla_io_read_to_end(self.fd, buf);
    }
    fn flush(self) -> Result<(), __SlaIoError> {
        return Ok(());
    }
    fn as_raw_fd(self) -> i32 {
        return self.fd as i32;
    }
}

impl __SlaIoStdin {
    fn read_to_end(self, buf: &mut Vec<u8>) -> Result<u64, __SlaIoError> {
        return __sla_io_read_to_end(self.fd, buf);
    }
    fn as_raw_fd(self) -> i32 {
        return self.fd as i32;
    }
}

impl __SlaIoStdout {
    fn write_all(self, buf: &[u8]) -> Result<(), __SlaIoError> {
        return __sla_io_write_all(self.fd, buf);
    }
    fn flush(self) -> Result<(), __SlaIoError> {
        return Ok(());
    }
    fn as_raw_fd(self) -> i32 {
        return self.fd as i32;
    }
}

impl __SlaIoStderr {
    fn write_all(self, buf: &[u8]) -> Result<(), __SlaIoError> {
        return __sla_io_write_all(self.fd, buf);
    }
    fn flush(self) -> Result<(), __SlaIoError> {
        return Ok(());
    }
    fn as_raw_fd(self) -> i32 {
        return self.fd as i32;
    }
}

impl __SlaIoOpenOptions {
    fn new() -> __SlaIoOpenOptions {
        return __SlaIoOpenOptions { flags: 0, custom: 0, mode: 438 };
    }
    fn read(self, on: bool) -> __SlaIoOpenOptions {
        let o = self;
        if on { o.flags = o.flags | 1; } else { o.flags = o.flags & 4294967294; };
        return o;
    }
    fn write(self, on: bool) -> __SlaIoOpenOptions {
        let o = self;
        if on { o.flags = o.flags | 2; } else { o.flags = o.flags & 4294967293; };
        return o;
    }
    fn create(self, on: bool) -> __SlaIoOpenOptions {
        let o = self;
        if on { o.flags = o.flags | 4; } else { o.flags = o.flags & 4294967291; };
        return o;
    }
    fn truncate(self, on: bool) -> __SlaIoOpenOptions {
        let o = self;
        if on { o.flags = o.flags | 8; } else { o.flags = o.flags & 4294967287; };
        return o;
    }
    fn append(self, on: bool) -> __SlaIoOpenOptions {
        let o = self;
        if on { o.flags = o.flags | 16; } else { o.flags = o.flags & 4294967279; };
        return o;
    }
    fn create_new(self, on: bool) -> __SlaIoOpenOptions {
        let o = self;
        if on {
            o.flags = o.flags | 4;
            o.custom = o.custom | 128;
        } else {
            o.custom = o.custom & 4294967167;
        };
        return o;
    }
    fn custom_flags(self, flags: i32) -> __SlaIoOpenOptions {
        let o = self;
        o.custom = flags as u32;
        return o;
    }
    fn mode(self, mode: u32) -> __SlaIoOpenOptions {
        let o = self;
        o.mode = mode;
        return o;
    }
    fn open(self, path: &str) -> Result<__SlaIoFile, __SlaIoError> {
        let bytes = path.as_bytes();
        let i: u64 = 0;
        while i < bytes.len() as u64 {
            if bytes[i as usize] == 0 {
                return Err(__SlaIoError { code: 0, kind: 20 });
            };
            i = i + 1;
        }
        if bytes.len() > 4095 {
            return Err(__SlaIoError { code: 36, kind: 33 });
        };
        let h: u64 = 0;
        let rc = sa_std_fs_open_options(
            STR_PTR(path), bytes.len() as u64,
            self.flags, self.mode, self.custom, &h);
        if rc != 0 {
            return Err(__sla_io_last_error());
        };
        return Ok(__SlaIoFile { fd: h as i64 - 1000000 });
    }
}

fn __sla_fs_write(path: &str, contents: &[u8])
    -> Result<(), __SlaIoError> {
    let f = match __SlaIoOpenOptions::new().write(true)
        .create(true).truncate(true).open(path) {
        Ok(f) => f,
        Err(e) => return Err(e),
    };
    return f.write_all(contents);
}
fn __sla_fs_read(path: &str)
    -> Result<Vec<u8>, __SlaIoError> {
    let f = match __SlaIoOpenOptions::new().read(true)
        .open(path) {
        Ok(f) => f,
        Err(e) => return Err(e),
    };
    let buf: Vec<u8> = Vec::new();
    match f.read_to_end(&mut buf) {
        Ok(_) => {},
        Err(e) => return Err(e),
    };
    return Ok(buf);
}
fn __sla_fs_read_to_string(path: &str)
    -> Result<String, __SlaIoError> {
    let bytes = match __sla_fs_read(path) {
        Ok(b) => b,
        Err(e) => return Err(e),
    };
    match __sla_from_utf8(&bytes) {
        Ok(s) => return Ok(s),
        Err(_) => return Err(__SlaIoError { code: 0, kind: 21 }),
    };
    return Err(__SlaIoError { code: 0, kind: 21 });
}
struct __SlaNonZeroUsize { v: u64 }
impl __SlaNonZeroUsize {
    fn get(self) -> u64 { return self.v; }
}
fn __sla_available_parallelism()
    -> Result<__SlaNonZeroUsize, __SlaIoError> {
    let opts = __SlaIoOpenOptions {
        flags: 1, custom: 0, mode: 438
    };
    let f = match opts.open("/proc/cpuinfo") {
        Ok(f) => f,
        Err(e) => return Err(e),
    };
    let buf: Vec<u8> = Vec::new();
    match f.read_to_end(&mut buf) {
        Ok(_) => {},
        Err(e) => return Err(e),
    };
    let count: u64 = 0;
    let i: u64 = 0;
    while i + 9 < buf.len() as u64 {
        if buf[i as usize] == 112 && buf[(i + 1) as usize] == 114
            && buf[(i + 2) as usize] == 111
            && buf[(i + 3) as usize] == 99
            && buf[(i + 4) as usize] == 101
            && buf[(i + 5) as usize] == 115
            && buf[(i + 6) as usize] == 115
            && buf[(i + 7) as usize] == 111
            && buf[(i + 8) as usize] == 114
            && buf[(i + 9) as usize] == 9 {
            count = count + 1;
        };
        i = i + 1;
    }
    if count < 1 {
        return Err(__SlaIoError { code: 0, kind: 36 });
    };
    return Ok(__SlaNonZeroUsize { v: count });
}
struct __SlaDuration { ns: u64 }
impl __SlaDuration {
    fn from_millis(ms: u64) -> __SlaDuration {
        return __SlaDuration { ns: ms * 1000000 };
    }
    fn from_secs(secs: u64) -> __SlaDuration {
        return __SlaDuration { ns: secs * 1000000000 };
    }
    fn from_micros(us: u64) -> __SlaDuration {
        return __SlaDuration { ns: us * 1000 };
    }
    fn from_nanos(ns: u64) -> __SlaDuration {
        return __SlaDuration { ns: ns };
    }
    fn as_secs_f64(self) -> f64 {
        return self.ns as f64 / 1000000000.0;
    }
    fn as_millis(self) -> u64 { return self.ns / 1000000; }
    fn as_secs(self) -> u64 { return self.ns / 1000000000; }
}
struct __SlaInstant { ns: i64 }
fn __sla_instant_now() -> __SlaInstant {
    return __SlaInstant { ns: sa_time_instant_ns() as i64 };
}
impl __SlaInstant {
    fn elapsed(self) -> __SlaDuration {
        let now = sa_time_instant_ns() as i64;
        let d = now - self.ns;
        if d < 0 { return __SlaDuration { ns: 0 }; };
        return __SlaDuration { ns: d as u64 };
    }
    fn duration_since(self, earlier: __SlaInstant)
        -> __SlaDuration {
        let d = self.ns - earlier.ns;
        if d < 0 { return __SlaDuration { ns: 0 }; };
        return __SlaDuration { ns: d as u64 };
    }
}
fn __sla_thread_sleep(d: __SlaDuration) {
    sa_time_sleep_ms(d.ns / 1000000);
}
fn __sla_process_exit(code: i32) {
    panic!("process::exit");
}
fn __sla_env_args() -> Vec<String> {
    let out: Vec<String> = Vec::new();
    let n = sys_argc();
    let i: i64 = 0;
    while i < n {
        let p = sys_argv(i);
        let bytes: Vec<u8> = Vec::new();
        let j: i64 = 0;
        while unsafe { PTR_BYTE_AT(p, j) } != 0 {
            bytes.push(unsafe { PTR_BYTE_AT(p, j) });
            j = j + 1;
        }
        match __sla_from_utf8(&bytes) {
            Ok(s) => { out.push(s); },
            Err(_) => { out.push(""); },
        };
        i = i + 1;
    }
    return out;
}
fn __sla_fstat(fd: u32, buf: &[u8]) -> i32 {
    if buf.len() < 144 { return -22; };
    return unsafe { sa_fstat(fd as i32, buf.as_ptr()) };
}
struct __SlaTryFromSliceError { code: u64 }
struct __SlaTryFromIntError { code: u64 }
struct __SlaInfallible { code: u64 }
struct __SlaUtf8Error { valid_up_to: u64 }
impl __SlaUtf8Error {
    fn valid_up_to(self) -> u64 { return self.valid_up_to; }
}
fn __sla_from_utf8(buf: &[u8])
    -> Result<String, __SlaUtf8Error> {
    let out = "";
    let i: u64 = 0;
    let n = buf.len() as u64;
    while i < n {
        let b = buf[i as usize] as u32;
        let cp: u32 = 0;
        let adv: u64 = 0;
        if b < 128 {
            cp = b; adv = 1;
        } else if b >= 194 && b < 224 && i + 1 < n
            && buf[(i + 1) as usize] >= 128
            && buf[(i + 1) as usize] < 192 {
            cp = ((b & 31) << 6)
                | (buf[(i + 1) as usize] as u32 & 63);
            adv = 2;
        } else if b >= 224 && b < 240 && i + 2 < n
            && buf[(i + 1) as usize] >= 128
            && buf[(i + 1) as usize] < 192
            && buf[(i + 2) as usize] >= 128
            && buf[(i + 2) as usize] < 192 {
            cp = ((b & 15) << 12)
                | ((buf[(i + 1) as usize] as u32 & 63) << 6)
                | (buf[(i + 2) as usize] as u32 & 63);
            adv = 3;
            if cp < 2048 || (cp >= 55296 && cp < 57344) {
                return Err(__SlaUtf8Error { valid_up_to: i });
            };
        } else if b >= 240 && b < 245 && i + 3 < n
            && buf[(i + 1) as usize] >= 128
            && buf[(i + 1) as usize] < 192
            && buf[(i + 2) as usize] >= 128
            && buf[(i + 2) as usize] < 192
            && buf[(i + 3) as usize] >= 128
            && buf[(i + 3) as usize] < 192 {
            cp = ((b & 7) << 18)
                | ((buf[(i + 1) as usize] as u32 & 63) << 12)
                | ((buf[(i + 2) as usize] as u32 & 63) << 6)
                | (buf[(i + 3) as usize] as u32 & 63);
            adv = 4;
            if cp < 65536 || cp > 1114111 {
                return Err(__SlaUtf8Error { valid_up_to: i });
            };
        } else {
            return Err(__SlaUtf8Error { valid_up_to: i });
        };
        out = out + __sla_char_str(cp);
        i = i + adv;
    }
    return Ok(out);
}
|}


(* Z1 supertrait validation (2026-12-28, user order: every
   original Zig feature).  The parser records [trait B: A]
   as [__bt_super_A] marker methods on the trait marker
   impl; this pass runs on the whole merged program before
   the async transform strips those markers, so it covers
   programs with and without dyn/async surface alike.
   Checks, mirroring the referee trait registry
   (type_checker traitExtendsTrait/findTraitMethod):
   - every supertrait is declared (modelled std traits and
     marker traits Sized/Send/Sync excepted: they carry no
     method surface here);
   - the supertrait graph is acyclic;
   - [impl B for T] requires [impl A for T] for every
     (transitive) declared supertrait [A] of [B] -- a
     blanket impl over a type variable is exempt, its
     bound is the caller's obligation;
   - a trait impl provides every required method of its
     own trait (default-bodied methods and associated
     items excepted; supertrait methods come from the
     supertrait impl, never from the subtrait impl). *)
let validate_supertraits (prog : program) =
  let starts_with pre str =
    String.length str >= String.length pre
    && String.sub str 0 (String.length pre) = pre
  in
  let std_traits =
    [ "Add"; "Sub"; "Mul"; "Div"; "Rem"; "Neg"; "Not";
      "AddAssign"; "SubAssign"; "MulAssign"; "DivAssign";
      "RemAssign"; "BitAnd"; "BitOr"; "BitXor"; "Shl"; "Shr";
      "Display"; "Debug"; "Default"; "Clone"; "Copy";
      "PartialEq"; "Eq"; "PartialOrd"; "Ord"; "Hash"; "Drop";
      "From"; "Into"; "Iterator"; "Deref"; "DerefMut";
      "Index"; "IndexMut"; "Sized"; "Send"; "Sync" ]
  in
  (* trait name -> (supers, required method names, span) *)
  let traits = Hashtbl.create 8 in
  List.iter
    (function
      | Impl im ->
          let tname =
            if starts_with "__BtTrait_" im.itype then
              Some
                (String.sub im.itype 10
                   (String.length im.itype - 10))
            else if starts_with "__SlabobTrait_" im.itype then
              Some
                (String.sub im.itype 14
                   (String.length im.itype - 14))
            else None
          in
          (match tname with
           | None -> ()
           | Some t ->
               let supers =
                 List.filter_map
                   (fun ((m : func_decl), _) ->
                      if starts_with "__bt_super_" m.fname then
                        Some
                          (String.sub m.fname 11
                             (String.length m.fname - 11))
                      else None)
                   im.imethods
               in
               let required =
                 List.filter_map
                   (fun ((m : func_decl), _) ->
                      if
                        starts_with "__" m.fname
                        || m.body.stmts <> []
                        || m.body.tail <> None
                      then None
                      else Some m.fname)
                   im.imethods
               in
               Hashtbl.replace traits t (supers, required, im.ispan))
      | _ -> ())
    prog.decls;
  if Hashtbl.length traits > 0 then begin
    (* declared + acyclic *)
    let rec visit path t =
      if List.mem t path then
        Sla_error.error
          (let (_, _, sp) = Hashtbl.find traits t in sp)
          (Printf.sprintf
             "supertrait cycle: trait '%s' extends itself \
              through %s"
             t (String.concat " -> " (List.rev (t :: path))));
      match Hashtbl.find_opt traits t with
      | None -> ()
      | Some (supers, _, sp) ->
          List.iter
            (fun super_name ->
               if
                 (not (Hashtbl.mem traits super_name))
                 && not (List.mem super_name std_traits)
               then
                 Sla_error.error sp
                   (Printf.sprintf
                      "supertrait '%s' of trait '%s' is not \
                       declared in this program"
                      super_name t);
               visit (t :: path) super_name)
            supers
    in
    Hashtbl.iter (fun t _ -> visit [] t) traits;
    let rec transitive_supers seen t =
      match Hashtbl.find_opt traits t with
      | None -> seen
      | Some (supers, _, _) ->
          List.fold_left
            (fun seen super_name ->
               if List.mem super_name seen then seen
               else
                 transitive_supers (super_name :: seen) super_name)
            seen supers
    in
    (* (trait, target) -> provided method names *)
    let impls = Hashtbl.create 16 in
    let split_encoded pre sep fname =
      if not (starts_with pre fname) then None
      else
        let rest =
          String.sub fname (String.length pre)
            (String.length fname - String.length pre)
        in
        Hashtbl.fold
          (fun t _ acc ->
             if starts_with (t ^ sep) rest then
               match acc with
               | Some (o, _) when String.length o >= String.length t ->
                   acc
               | _ ->
                   Some
                     ( t,
                       String.sub rest
                         (String.length t + String.length sep)
                         (String.length rest - String.length t
                          - String.length sep) )
             else acc)
          traits None
    in
    List.iter
      (function
        | Impl im
          when not
                 (starts_with "__BtTrait_" im.itype
                  || starts_with "__SlabobTrait_" im.itype) ->
            List.iter
              (fun ((m : func_decl), _) ->
                 let decoded =
                   match split_encoded "__bt_dyn_" "_" m.fname with
                   | Some _ as d -> d
                   | None ->
                       split_encoded "__slabob_trait_" "__" m.fname
                 in
                 match decoded with
                 | None -> ()
                 | Some (t, mname) ->
                     let key = (t, im.itype) in
                     let prev =
                       match Hashtbl.find_opt impls key with
                       | Some (names, ftparams, sp) ->
                           (names, ftparams, sp)
                       | None -> ([], [], im.ispan)
                     in
                     let (names, ftparams, sp) = prev in
                     Hashtbl.replace impls key
                       ( mname :: names,
                         m.ftparams @ ftparams, sp ))
              im.imethods
        | _ -> ())
      prog.decls;
    Hashtbl.iter
      (fun (t, target) (provided, ftparams, sp) ->
         let (_, required, _) = Hashtbl.find traits t in
         List.iter
           (fun mname ->
              if not (List.mem mname provided) then
                Sla_error.error sp
                  (Printf.sprintf
                     "impl of trait '%s' for '%s' is missing \
                      required method '%s'"
                     t target mname))
           required;
         if not (List.mem target ftparams) then
           List.iter
             (fun super_name ->
                if
                  Hashtbl.mem traits super_name
                  && not (Hashtbl.mem impls (super_name, target))
                then
                  Sla_error.error sp
                    (Printf.sprintf
                       "impl of trait '%s' for '%s' requires \
                        'impl %s for %s' (supertrait of '%s')"
                       t target super_name target t))
             (transitive_supers [] t))
      impls
  end

let transform_program (prog : program) : program =
  pair_structs := [];
  mutex_elem_registry := [];
  type_aliases := [];
  declared_ty_names := [];
  struct_enum_names := [];
  alias_expand_depth := 0;
  let prog = bt_generic_async prog in
  validate_supertraits prog;
  type_aliases :=
    List.filter_map
      (function
        | Type_alias ad -> Some (ad.aname, ad.atparams, ad.arhs)
        | _ -> None)
      prog.decls;
  declared_ty_names :=
    List.filter_map
      (function
        | Struct s -> Some s.sname
        | Enum e -> Some e.ename
        | Type_alias ad -> Some ad.aname
        | _ -> None)
      prog.decls;
  struct_enum_names :=
    List.filter_map
      (function
        | Struct s -> Some s.sname
        | Enum e -> Some e.ename
        | _ -> None)
      prog.decls;
  supervised_seen := false;
  if not (uses_async_surface prog) then prog
  else begin
    let ctx =
      { fns = Hashtbl.create 16; methods = Hashtbl.create 16;
        structs = Hashtbl.create 16; fresh = 0;
        traits = Hashtbl.create 8; dyn_tags = Hashtbl.create 16;
        dyn_tag_counter = Hashtbl.create 8; bt_decls = [];
        bt_mutex_elems = []; bt_mutex_hint = None;
        bt_mutex_field_hints = []; bt_dyn_used = [];
        trait_supers = Hashtbl.create 8; bt_dyn_upcasts = [];
        fn_sigs = Hashtbl.create 16; chan_payloads = [];
        chan_hint = None; go_chan_used = false;
        supervised_used = !supervised_seen }
    in
    (* BT trait registry: marker impls carry signatures;
       [__bt_dyn_<T>_<m>] methods register dispatch tags.
       Z1: the dyn method table expands supertraits first
       (referee traitMethodCount/dynMethodSlot order), so
       [dyn B] dispatches supertrait methods too; a name
       declared in both keeps the supertrait slot
       (findTraitMethod order).  The dispatch branch calls
       [__bt_dyn_B_<m>] on the concrete value, which the
       lowering resolves to the supertrait impl's method. *)
    let raw_traits = Hashtbl.create 8 in
    List.iter
      (function
        | Impl im
          when String.length im.itype > 10
               && String.sub im.itype 0 10 = "__BtTrait_" ->
            let t =
              String.sub im.itype 10 (String.length im.itype - 10)
            in
            Hashtbl.replace raw_traits t im.imethods
        | _ -> ())
      prog.decls;
    Hashtbl.iter
      (fun t methods ->
         Hashtbl.replace ctx.trait_supers t
           (List.filter_map
              (fun ((m : func_decl), _) ->
                 if
                   String.length m.fname > 11
                   && String.sub m.fname 0 11 = "__bt_super_"
                 then
                   Some
                     (String.sub m.fname 11
                        (String.length m.fname - 11))
                 else None)
              methods))
      raw_traits;
    let rec expand_trait seen t =
      if List.mem t seen then []
      else
        match Hashtbl.find_opt raw_traits t with
        | None -> []
        | Some methods ->
            let supers =
              List.filter_map
                (fun ((m : func_decl), _) ->
                   if
                     String.length m.fname > 11
                     && String.sub m.fname 0 11 = "__bt_super_"
                   then
                     Some
                       (String.sub m.fname 11
                          (String.length m.fname - 11))
                   else None)
                methods
            in
            let own =
              List.filter_map
                (fun ((m : func_decl), _) ->
                   if
                     String.length m.fname >= 2
                     && String.sub m.fname 0 2 = "__"
                   then None
                   else Some (m.fname, m.params, m.ret_ty, t))
                methods
            in
            List.concat_map (expand_trait (t :: seen)) supers @ own
    in
    Hashtbl.iter
      (fun t _ ->
         let expanded = expand_trait [] t in
         let seen = ref [] in
         let deduped =
           List.filter
             (fun (mname, _, _, _) ->
                if List.mem mname !seen then false
                else begin
                  seen := mname :: !seen;
                  true
                end)
             expanded
         in
         Hashtbl.replace ctx.traits t deduped)
      raw_traits;
    List.iter
      (function
        | Impl im ->
            List.iter
              (fun ((m : func_decl), _) ->
                 if
                   String.length m.fname > 9
                   && String.sub m.fname 0 9 = "__bt_dyn_"
                 then begin
                   let rest =
                     String.sub m.fname 9 (String.length m.fname - 9)
                   in
                   (* trait name is the longest declared trait
                      that prefixes [rest ^ "_"] *)
                   let trait =
                     Hashtbl.fold
                       (fun t _ acc ->
                          if
                            String.length rest > String.length t
                            && String.sub rest 0 (String.length t + 1)
                               = t ^ "_"
                          then
                            match acc with
                            | Some o when String.length o >= String.length t ->
                                acc
                            | _ -> Some t
                          else acc)
                       ctx.traits None
                   in
                   match trait with
                   | None ->
                       err m.fspan
                         "trait impls (impl Trait for T) need a \
                          declared trait in the async subset"
                   | Some t ->
                       if not (Hashtbl.mem ctx.dyn_tags (t, im.itype))
                       then begin
                         let n =
                           (match Hashtbl.find_opt ctx.dyn_tag_counter t with
                            | Some n -> n
                            | None -> 0)
                           + 1
                         in
                         Hashtbl.replace ctx.dyn_tag_counter t n;
                         Hashtbl.replace ctx.dyn_tags (t, im.itype) n
                       end
                 end)
              im.imethods
        | _ -> ())
      prog.decls;
    (* BT: mutex/dyn surfaces referenced only in types. *)
    let rec scan_ty = function
      | Generic_ty ("Mutex", [ elem ]) ->
          if
            not
              (List.exists
                 (fun e ->
                    mutex_struct_name e = mutex_struct_name elem)
                 ctx.bt_mutex_elems)
          then ctx.bt_mutex_elems <- elem :: ctx.bt_mutex_elems;
          scan_ty elem
      | Struct_ty name when is_dyn_struct (Struct_ty name) ->
          let t = dyn_trait_of (Struct_ty name) in
          if not (List.mem t ctx.bt_dyn_used) then
            ctx.bt_dyn_used <- t :: ctx.bt_dyn_used
      | Vec_ty t | Array_ty (t, _) | Box_ty t | Rc_ty (_, t)
      | Refcell_ty t | Slice_ty t | Ref_ty t | Mut_ref_ty t
      | Future_ty t | Task_ty t | Iter_ty t ->
          scan_ty t
      | Generic_ty (_, args) -> List.iter scan_ty args
      | Closure_ty (ps, r) -> List.iter scan_ty ps; scan_ty r
      | _ -> ()
    in
    List.iter
      (function
        | Func f ->
            scan_ty f.ret_ty;
            List.iter (fun (p : param) -> scan_ty p.pty) f.params
        | Impl im ->
            List.iter
              (fun ((m : func_decl), _) ->
                 scan_ty m.ret_ty;
                 List.iter (fun (p : param) -> scan_ty p.pty) m.params)
              im.imethods
        | Struct st -> List.iter (fun (_, ty) -> scan_ty ty) st.sfields
        | _ -> ())
      prog.decls;
    let kind_counter = ref 100 in
    let next_kind () =
      let k = !kind_counter in
      kind_counter := k + 1;
      k
    in
    List.iter
      (function
        | Struct s -> Hashtbl.replace ctx.structs s.sname s.sfields
        | Func f ->
            let kind_id = if f.is_async then next_kind () else 0 in
            Hashtbl.replace ctx.fn_sigs f.fname
              (f.params, f.ret_ty, f.is_async, f.is_extern);
            Hashtbl.replace ctx.fns f.fname
              { async_ret =
                  (if f.is_async then Some f.ret_ty else None);
                sync_ret = vty_of_ty f.ret_ty; kind_id }
        | Impl im ->
            List.iter
              (fun (m, _) ->
                 let kind_id = if m.is_async then next_kind () else 0 in
                 Hashtbl.replace ctx.methods (im.itype, m.fname)
                   { async_ret =
                       (if m.is_async then Some m.ret_ty else None);
                     sync_ret = vty_of_ty m.ret_ty; kind_id })
              im.imethods
        | _ -> ())
      prog.decls;
    let async_kinds = ref [] in
    let seg_decls = ref [] in
    let sync_env_of_params params =
      List.map
        (fun (p : param) ->
           { bname = p.pname;
             bvty =
               (match p.pty with
                | Generic_ty ("Mutex", [ elem ])
                  when p.pref || p.pborrow ->
                    VMutexRef elem
                | _ -> vty_of_ty p.pty);
             bloc = LPlain })
        params
    in
    let rewrite_params params =
      List.map (fun p -> { p with pty = rewrite_ty p.pty }) params
    in
    let transform_func (f : func_decl) =
      if f.is_extern then begin
        if f.is_async then
          err f.fspan "extern async fn is not in the async subset";
        { f with params = rewrite_params f.params;
                 ret_ty = rewrite_ty f.ret_ty }
      end else if f.is_async then begin
        if f.ftparams <> [] then
          err f.fspan "generic async fn is not in the async subset";
        let info = Hashtbl.find ctx.fns f.fname in
        let seg_prefix = sanitize f.fname in
        let (fut, segs, entry_id, await_ids, _) =
          transform_async_body ctx ~kind_id:info.kind_id ~seg_prefix
            ~params:f.params ~ret_ty:f.ret_ty ~body:f.body
            ~self_fields:None f.fspan
        in
        async_kinds :=
          (info.kind_id, seg_prefix, entry_id, await_ids)
          :: !async_kinds;
        seg_decls := segs @ !seg_decls;
        { f with
          params = rewrite_params f.params;
          ret_ty = fut_struct_ty;
          body = { stmts = []; tail = Some fut };
          is_async = false }
      end else
        { f with
          params = rewrite_params f.params;
          ret_ty = rewrite_ty f.ret_ty;
          body = rw_block ctx Sync (sync_env_of_params f.params) f.body }
    in
    let transform_method itype ((m : func_decl), has_self) =
      if m.is_async then begin
        let info = Hashtbl.find ctx.methods (itype, m.fname) in
        let seg_prefix = sanitize (itype ^ "_" ^ m.fname) in
        let self_fields =
          if has_self <> No_self then
            match Hashtbl.find_opt ctx.structs itype with
            | Some fields -> Some fields
            | None ->
                err m.fspan
                  "async method on a non-struct type is not in \
                   the async subset"
          else None
        in
        let (fut, segs, entry_id, await_ids, _) =
          transform_async_body ctx ~kind_id:info.kind_id ~seg_prefix
            ~params:m.params ~ret_ty:m.ret_ty ~body:m.body
            ~self_fields m.fspan
        in
        async_kinds :=
          (info.kind_id, seg_prefix, entry_id, await_ids)
          :: !async_kinds;
        seg_decls := segs @ !seg_decls;
        ( { m with
            params = rewrite_params m.params;
            ret_ty = fut_struct_ty;
            body = { stmts = []; tail = Some fut };
            is_async = false },
          has_self )
      end else
        let env =
          (if has_self <> No_self then
             [ { bname = "self";
                 bvty =
                   (* Slabob P0-D: primitive impl target
                      ([impl ToF64 for u8]): [self] is the
                      scalar value, so [self.f64_in()] /
                      [self.checked_add(..)] classify as
                      primitive method calls. *)
                   (match itype with
                    | "i1" -> VScalar (Prim Sa_types.I1)
                    | "i8" -> VScalar (Prim Sa_types.I8)
                    | "i16" -> VScalar (Prim Sa_types.I16)
                    | "i32" -> VScalar (Prim Sa_types.I32)
                    | "i64" | "isize" | "int" -> VScalar (Prim Sa_types.I64)
                    | "u8" -> VScalar (Prim Sa_types.U8)
                    | "u16" -> VScalar (Prim Sa_types.U16)
                    | "u32" -> VScalar (Prim Sa_types.U32)
                    | "u64" | "usize" -> VScalar (Prim Sa_types.U64)
                    | "f32" -> VScalar (Prim Sa_types.F32)
                    | "f64" | "float" -> VScalar (Prim Sa_types.F64)
                    | _ -> VOther (Struct_ty itype));
                 bloc = LPlain } ]
           else [])
          @ sync_env_of_params m.params
        in
        ( { m with
            params = rewrite_params m.params;
            ret_ty = rewrite_ty m.ret_ty;
            body = rw_block ctx Sync env m.body },
          has_self )
    in
    (* slabob r8a GHA fix: a type alias whose right-hand
       side mentions an undeclared (cross-module opaque)
       name keeps its written form: rewriting a tuple RHS
       would register a pair struct over the opaque name
       and lowering then rejects the undeclared field
       type, where the historic reading keeps the alias
       itself opaque (monomorphization warns the
       downgrade).  Declared RHSs rewrite as before so
       tuple aliases stay usable. *)
    let declared_ty_names =
      List.filter_map
        (function
          | Struct s -> Some s.sname
          | Enum e -> Some e.ename
          | Type_alias ad -> Some ad.aname
          | _ -> None)
        prog.decls
    in
    let rec alias_rhs_declared = function
      | Prim _ | Raw_ptr | Map_ty _ | Set_ty _ | Ty_var _ -> true
      | Struct_ty n | Enum_ty n -> List.mem n declared_ty_names
      | Generic_ty (n, args) ->
          (List.mem n
             [ "Option"; "Result"; "__SlaTuple"; "Mutex"; "Chan" ]
           || List.mem n declared_ty_names)
          && List.for_all alias_rhs_declared args
      | Vec_ty t | Iter_ty t | Slice_ty t | Ref_ty t
      | Mut_ref_ty t | Box_ty t | Refcell_ty t | Future_ty t
      | Task_ty t | Rc_ty (_, t) | Array_ty (t, _) ->
          alias_rhs_declared t
      | Closure_ty (ps, r) ->
          List.for_all alias_rhs_declared ps
          && alias_rhs_declared r
    in
    let decls =
      List.filter_map
        (function
          | Impl im
            when String.length im.itype > 10
                 && String.sub im.itype 0 10 = "__BtTrait_" ->
              None
          | Func f -> Some (Func (transform_func f))
          | Impl im ->
              Some
                (Impl
                { im with
                  imethods =
                    List.map (transform_method im.itype) im.imethods })
          | Test t ->
              Some (Test { t with tbody = rw_block ctx Sync [] t.tbody })
          | Struct s ->
              Some
                (Struct
                { s with
                  sfields =
                    List.map
                      (fun (n, ty) -> (n, rewrite_ty ty))
                      s.sfields })
          | Enum e ->
              Some
                (Enum
                { e with
                  evariants =
                    List.map
                      (fun v ->
                         { v with
                           vfields =
                             List.map
                               (fun (n, ty) -> (n, rewrite_ty ty))
                               v.vfields })
                      e.evariants })
          | Const c ->
              let (_, value', _) =
                rw_expr ctx Sync [] ~allow_await:false c.cvalue
              in
              Some (Const { c with cty = rewrite_ty c.cty; cvalue = value' })
          | Macro m ->
              if contains_await_block m.mbody then
                err m.mspan
                  "await inside a macro is not in the async subset";
              Some (Macro m)
          | Import _ as d -> Some d
          | Using _ as d -> Some d
          | Sublanguage_reg _ as d -> Some d
          | Shader _ as d -> Some d
          | Type_alias ad ->
              Some
                (Type_alias
                   (if alias_rhs_declared ad.arhs then
                      { ad with arhs = rewrite_ty ad.arhs }
                    else ad))
          | Check_hook _ as d -> Some d)
        prog.decls
    in
    (* BE: time externs for the delay_ms timer and blocking
       sleep.  Skipped when the program already declares the
       name (e.g. via the modelled sa_std/time.sai surface),
       so no duplicate extern reaches monomorphization. *)
    let existing =
      List.filter_map
        (function Func f -> Some f.fname | _ -> None)
        prog.decls
    in
    let mk_extern fname params ret_ty =
      Func
        { fname; ftparams = []; params; ret_ty;
          ret_borrow_origin = None;
          body = { stmts = []; tail = None };
          is_extern = true; is_proto = true; is_variadic = false;
          va_name = None; fcaps = None; ffails = None;
          is_async = false; fpub = false; fno_mangle = false; fspan = dummy }
    in
    let time_externs =
      List.filter
        (fun d ->
           match d with
           | Func f -> not (List.mem f.fname existing)
           | _ -> true)
        [ mk_extern "sa_time_instant_ns" [] (Prim Sa_types.U64);
          mk_extern "sa_time_sleep_ms"
            [ mk_param "ms" (Prim Sa_types.U64) ]
            (Prim Sa_types.I32) ]
    in
    let bt_externs =
      List.filter
        (fun d ->
           match d with
           | Func f -> not (List.mem f.fname existing)
           | _ -> true)
        (if ctx.bt_mutex_elems = [] then []
         else
           [ mk_extern "sa_sync_mutex_new"
               [ { pname = "out"; pty = i64_ty; pborrow = false;
                   pref = true; pmut = false; pstr = false } ]
               (Prim Sa_types.I32);
             mk_extern "sa_sync_mutex_lock"
               [ mk_param "handle" i64_ty ] (Prim Sa_types.I32);
             mk_extern "sa_sync_mutex_unlock"
               [ mk_param "handle" i64_ty ] (Prim Sa_types.I32);
             mk_extern "sa_sync_mutex_try_lock"
               [ mk_param "handle" i64_ty;
                 { pname = "out"; pty = i64_ty; pborrow = false;
                   pref = true; pmut = false; pstr = false } ]
               (Prim Sa_types.I32) ])
    in
    (* BT generated dyn fat-pointer structs + dispatch fns. *)
    let bt_dyn_decls =
      List.concat_map
        (fun trait ->
           match Hashtbl.find_opt ctx.traits trait with
           | None ->
               err dummy
                 (Printf.sprintf
                    "dyn %s used but trait %s is not declared" trait
                    trait)
           | Some methods ->
               let impls =
                 Hashtbl.fold
                   (fun (t, concrete) tag acc ->
                      if t = trait then (tag, concrete) :: acc else acc)
                   ctx.dyn_tags []
                 |> List.sort compare
               in
               Struct
                 { sname = "__BtDyn_" ^ trait; stparams = []; sopaque = false; sunion = false;
                   sfields = [ ("tag", i64_ty); ("data", i64_ty) ];
                   sspan = dummy }
               :: List.map
                    (fun (mname, mparams, mret, origin) ->
                       let branches =
                         List.map
                           (fun (tag, concrete) ->
                              let call =
                                expr
                                  (Method_call
                                     ( ident "__bt_o",
                                       "__bt_dyn_" ^ origin ^ "_" ^ mname,
                                       List.map
                                         (fun (p : param) -> ident p.pname)
                                         mparams ))
                              in
                              stmt
                                (Expr_stmt
                                   (expr
                                      (If_expr
                                         ( expr
                                             (Binary
                                                ( Eq, ident "__bt_tag",
                                                  int_lit tag )),
                                           { stmts =
                                               [ stmt
                                                   (Let
                                                      ( "__bt_o",
                                                        Some
                                                          (Rc_ty
                                                             ( Rc,
                                                               Struct_ty
                                                                 concrete )),
                                                        expr
                                                          (Cast
                                                             ( ident
                                                                 "__bt_data",
                                                               Rc_ty
                                                                 ( Rc,
                                                                   Struct_ty
                                                                     concrete ) )) ));
                                                 stmt
                                                   (Let
                                                      ( "__bt_r", None,
                                                        call ));
                                                 stmt
                                                   (Let
                                                      ( "__bt_f",
                                                        Some
                                                          (Prim
                                                             Sa_types.U64),
                                                        expr
                                                          (Assoc_call
                                                             ( "Rc",
                                                               "into_raw",
                                                               [ ident
                                                                   "__bt_o" ] )) ));
                                                 stmt
                                                   (Return
                                                      (Some
                                                         (ident "__bt_r"))) ];
                                             tail = None },
                                           None )))))
                           impls
                       in
                       Func
                         { fname =
                             "__bt_dyn_" ^ trait ^ "_" ^ mname
                             ^ "_dispatch";
                           ftparams = [];
                           params =
                             mk_param "__bt_tag" i64_ty
                             :: mk_param "__bt_data" i64_ty
                             :: List.map
                                  (fun (p : param) ->
                                     { p with pty = rewrite_ty p.pty })
                                  mparams;
                           ret_ty = rewrite_ty mret;
                           ret_borrow_origin = None;
                           body =
                             { stmts =
                                 branches
                                 @ [ stmt
                                       (Expr_stmt
                                          (expr
                                             (Call
                                                ("panic", [ int_lit 9601 ])))) ];
                               tail =
                                 (match mret with
                                  | Prim Sa_types.Void -> None
                                  | Prim Sa_types.I1 ->
                                      Some (bool_lit false)
                                  | _ -> Some (int_lit 0)) };
                           is_extern = false; is_proto = false;
                           is_variadic = false; va_name = None;
                           fcaps = None; ffails = None;
                           is_async = false; fpub = false; fno_mangle = false; fspan = dummy })
                    methods
               @ [ (* dyn payload drop (2026-12-26): the fat
                      pointer's [data] holds the inner
                      Rc<Concrete> base (into_raw at
                      construction); without this, dropping the
                      outer Rc leaked payload + owned fields.
                      Rebind as Rc<Concrete> and let scope-end
                      drop release it; unknown tag is a no-op,
                      matching dispatch fall-through. *)
                   Func
                     { fname = "__bt_dyn_" ^ trait ^ "_drop";
                       ftparams = [];
                       params =
                         [ mk_param "__bt_tag" i64_ty;
                           mk_param "__bt_data" i64_ty ];
                       ret_ty = i64_ty;
                       ret_borrow_origin = None;
                       body =
                         { stmts =
                             List.map
                               (fun (tag, concrete) ->
                                  stmt
                                    (Expr_stmt
                                       (expr
                                          (If_expr
                                             ( expr
                                                 (Binary
                                                    ( Eq,
                                                      ident "__bt_tag",
                                                      int_lit tag )),
                                               { stmts =
                                                   [ stmt
                                                       (Let
                                                          ( "__bt_o",
                                                            Some
                                                              (Rc_ty
                                                                 ( Rc,
                                                                   Struct_ty
                                                                     concrete )),
                                                            expr
                                                              (Cast
                                                                 ( ident
                                                                     "__bt_data",
                                                                   Rc_ty
                                                                     ( Rc,
                                                                       Struct_ty
                                                                         concrete ) )) ));
                                                     stmt
                                                       (Return
                                                          (Some
                                                             (int_lit 0))) ];
                                                 tail = None },
                                               None )))))
                               impls;
                           tail = Some (int_lit 0) };
                       is_extern = false; is_proto = false;
                       is_variadic = false; va_name = None;
                       fcaps = None; ffails = None;
                       is_async = false; fpub = false;
                       fno_mangle = false; fspan = dummy } ])
        ctx.bt_dyn_used
    in
    (* Z1 dyn upcast tag translation (see the let rewrite):
       [__bt_dyn_upcast_B_A(fat) -> __BtDyn_A] maps each
       concrete type's B dispatch tag to its A tag, data
       word unchanged.  An unknown tag panics like dispatch
       fall-through. *)
    let bt_upcast_decls =
      List.map
        (fun (sub, super_name) ->
           let branches =
             Hashtbl.fold
               (fun (t, concrete) tag acc ->
                  if t <> sub then acc
                  else
                    match
                      Hashtbl.find_opt ctx.dyn_tags
                        (super_name, concrete)
                    with
                    | None ->
                        err dummy
                          (Printf.sprintf
                             "dyn upcast %s -> %s: no impl %s for %s"
                             sub super_name super_name concrete)
                    | Some super_tag ->
                        stmt
                          (Expr_stmt
                             (expr
                                (If_expr
                                   ( expr
                                       (Binary
                                          ( Eq,
                                            expr
                                              (Field
                                                 ( ident "__bt_fat",
                                                   "tag" )),
                                            int_lit tag )),
                                     { stmts =
                                         [ stmt
                                             (Return
                                                (Some
                                                   (expr
                                                      (Struct_lit
                                                         ( "__BtDyn_"
                                                           ^ super_name,
                                                           [ ( "tag",
                                                               int_lit
                                                                 super_tag );
                                                             ( "data",
                                                               expr
                                                                 (Field
                                                                    ( ident
                                                                        "__bt_fat",
                                                                      "data" )) ) ],
                                                           None ))))) ];
                                       tail = None },
                                     None ))))
                        :: acc)
               ctx.dyn_tags []
           in
           Func
             { fname =
                 "__bt_dyn_upcast_" ^ sub ^ "_" ^ super_name;
               ftparams = [];
               params =
                 [ mk_param "__bt_fat"
                     (Struct_ty ("__BtDyn_" ^ sub)) ];
               ret_ty = Struct_ty ("__BtDyn_" ^ super_name);
               ret_borrow_origin = None;
               body =
                 { stmts =
                     branches
                     @ [ stmt
                           (Expr_stmt
                              (expr
                                 (Call ("panic", [ int_lit 9602 ])))) ];
                   tail =
                     Some
                       (expr
                          (Struct_lit
                             ( "__BtDyn_" ^ super_name,
                               [ ("tag", int_lit 0);
                                 ("data", int_lit 0) ],
                               None ))) };
               is_extern = false; is_proto = false;
               is_variadic = false; va_name = None;
               fcaps = None; ffails = None;
               is_async = false; fpub = false;
               fno_mangle = false; fspan = dummy })
        ctx.bt_dyn_upcasts
    in
    let bt_mutex_decls =
      let seen = Hashtbl.create 16 in
      List.concat_map
        (fun elem ->
           if Hashtbl.mem seen (mutex_struct_name elem) then []
           else begin
             Hashtbl.add seen (mutex_struct_name elem) ();
             (fun elem ->
           [ Struct
               { sname = mutex_struct_name elem; stparams = []; sopaque = false; sunion = false;
                 sfields = [ ("handle", i64_ty); ("data", i64_ty) ];
                 sspan = dummy };
             Struct
               { sname = guard_struct_name elem; stparams = []; sopaque = false; sunion = false;
                 sfields = [ ("handle", i64_ty); ("data", i64_ty) ];
                 sspan = dummy };
             Struct
               { sname = mutex_payload_name elem; stparams = [];
                 sopaque = false; sunion = false;
                 sfields = [ ("v", rewrite_ty elem) ];
                 sspan = dummy } ])
               elem
           end)
        ctx.bt_mutex_elems
    in
    let go_chan_externs =
      List.filter
        (fun d ->
           match d with
           | Func f -> not (List.mem f.fname existing)
           | _ -> true)
        (if not ctx.go_chan_used then []
         else
           [ mk_extern "sa_sync_mutex_new"
               [ { pname = "out"; pty = i64_ty; pborrow = false;
                   pref = true; pmut = false; pstr = false } ]
               (Prim Sa_types.I32);
             mk_extern "sa_sync_mutex_lock"
               [ mk_param "handle" i64_ty ] (Prim Sa_types.I32);
             mk_extern "sa_sync_mutex_unlock"
               [ mk_param "handle" i64_ty ] (Prim Sa_types.I32);
             mk_extern "sa_task_sleep_ns"
               [ mk_param "ns" (Prim Sa_types.U64) ]
               (Prim Sa_types.I32);
             mk_extern "sa_task_yield" [] (Prim Sa_types.I32);
             mk_extern "sa_task_sleep_ms"
               [ mk_param "ms" (Prim Sa_types.U64) ]
               (Prim Sa_types.I32);
             mk_extern "sa_task_join"
               [ mk_param "handle" (Prim Sa_types.U64) ]
               (Prim Sa_types.I32);
             mk_extern "sa_task_detach"
               [ mk_param "handle" (Prim Sa_types.U64) ]
               (Prim Sa_types.I32);
             mk_extern "sa_thr_tls_get" [] i64_ty;
             mk_extern "sa_thr_tls_set"
               [ mk_param "v" i64_ty ] i64_ty;
             mk_extern "sa_thr_exit"
               [ mk_param "r" i64_ty ] i64_ty ])
    in
    let go_chan_decls =
      if not ctx.go_chan_used && !pair_structs = [] then []
      else
        let runtime =
          if ctx.go_chan_used then
            (Sla_parser.parse_source go_chan_runtime_src).decls
          else []
        in
        let pair_decls =
          List.map
            (fun (name, fields) ->
               Struct
                 { sname = name; stparams = []; sopaque = false; sunion = false;
                   sfields = fields;
                   sspan = dummy })
            !pair_structs
        in
        let payload_decls =
          if not ctx.go_chan_used then []
          else
          List.concat_map
            (fun elem ->
               let slot_fields =
                 [ ("pad", Prim Sa_types.U64);
                   ("v", rewrite_ty elem) ]
               in
               [ Struct
                   { sname = chan_slot_name elem; stparams = [];
                     sopaque = false; sunion = false;
                     sfields = slot_fields; sspan = dummy };
                 Struct
                   { sname = chan_recv_name elem; stparams = [];
                     sopaque = false; sunion = false;
                     sfields =
                       [ ("0", rewrite_ty elem); ("1", bool_ty) ];
                     sspan = dummy } ])
            ctx.chan_payloads
        in
        (* Chan<T> rewrites to a u64 handle, so its slot/recv
           struct names can collide with the u64 payload's;
           the shapes are identical, keep the first. *)
        let seen = Hashtbl.create 16 in
        let payload_decls =
          List.filter
            (fun d ->
               match d with
               | Struct st ->
                   if Hashtbl.mem seen st.sname then false
                   else begin
                     Hashtbl.add seen st.sname ();
                     true
                   end
               | _ -> true)
            payload_decls
        in
        pair_decls @ payload_decls @ runtime
    in
    (* slabob r8a: generated std io/fs runtime + fd/open
       externs, only when the program uses that surface.
       Extern shapes mirror sla_import's modelled surfaces:
       [sa_fd_read]/[sa_fd_write] return the byte count or
       -1 with the raw errno in [sa_last_errno];
       [sa_std_fs_open_options] returns a status and stores
       handle = fd + 1000000 through the out parameter. *)
    let io_decls =
      if not (program_uses_io prog) then []
      else
        let externs =
          List.filter
            (fun d ->
               match d with
               | Func f -> not (List.mem f.fname existing)
               | _ -> true)
            [ mk_extern "sa_fd_read"
                [ mk_param "fd" (Prim Sa_types.I32);
                  mk_param "buf" Raw_ptr;
                  mk_param "cap" (Prim Sa_types.U64) ]
                i64_ty;
              mk_extern "sa_fd_write"
                [ mk_param "fd" (Prim Sa_types.I32);
                  mk_param "buf" Raw_ptr;
                  mk_param "len" (Prim Sa_types.U64) ]
                i64_ty;
              mk_extern "sa_last_errno" [] (Prim Sa_types.I32);
              (* slabob r8c-b: env::args argv surface and the
                 fstat syscall wrapper, both existing SA
                 externs. *)
              mk_extern "sys_argc" [] i64_ty;
              mk_extern "sys_argv"
                [ mk_param "i" i64_ty ] Raw_ptr;
              mk_extern "sa_fstat"
                [ mk_param "fd" (Prim Sa_types.I32);
                  mk_param "buf" Raw_ptr ]
                (Prim Sa_types.I32);
              mk_extern "sa_std_fs_open_options"
                [ mk_param "path" Raw_ptr;
                  mk_param "path_len" (Prim Sa_types.U64);
                  mk_param "flags" (Prim Sa_types.U32);
                  mk_param "create_mode" (Prim Sa_types.U32);
                  mk_param "custom_flags" (Prim Sa_types.U32);
                  { pname = "out_handle";
                    pty = Prim Sa_types.U64; pborrow = false;
                    pref = true; pmut = false; pstr = false } ]
                (Prim Sa_types.I32);
              ]
        in
        externs
        @ (Sla_parser.parse_source io_runtime_src).decls
    in
    { decls =
        runtime_structs @ time_externs @ bt_externs
        @ go_chan_externs @ go_chan_decls @ io_decls
        @ runtime_helpers (List.rev !async_kinds)
        @ List.map (fun f -> Func f) (List.rev !seg_decls)
        @ bt_dyn_decls @ bt_upcast_decls @ bt_mutex_decls @ ctx.bt_decls @ decls }
  end
