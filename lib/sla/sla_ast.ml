(* SLA abstract syntax for the ocaml-sci SLA frontend.

   Unit 7 scope (see docs/SLA_FRONTEND.md): everything from
   unit 6 (integer/bool functions, [let]/assignment/[return],
   [if]/[else] as statement and expression including string
   values, [while]/[for] loops with [break]/[continue], calls,
   [panic], string literals with [println] (including [{}]
   format placeholders), [str_eq], fixed arrays [[T; N]] over
   integer/bool elements, resolved [@import] declarations,
   [@test] declarations, [extern fn] declarations, structs
   and enums with [impl] methods, [match] and [switch]) plus
   computed strings: [format(...)] as a value, template
   literals (desugared to [format] by the parser), string
   [+]-concatenation, and string parameters/returns.
   Everything else in the referee grammar (generics, traits,
   tuples, unions, do-while, ...) parses only where noted and
   is rejected loudly by the parser or the lowering, never
   silently dropped. *)

(* Collection flavour (unit 10): the referee's hash and
   B-tree std collections share one concrete surface in this
   subset. *)
type coll_kind = Hash | Btree

(* Collection key type (unit 10): string keys or [i32] keys.
   Map values are always [i32] in this subset. *)
type coll_key = Str_key | I32_key

(* Smart-pointer flavour (BC Rc/Arc/arena line): [Rc] is the
   single-threaded reference-counted handle, [Arc] the atomic
   one, [Weak] the non-owning weak handle produced by
   [downgrade].  All three share one heap block layout
   (strong count at +0, weak count at +8, payload at +16). *)
type rc_kind = Rc | Arc | Weak

let rc_kind_name = function Rc -> "Rc" | Arc -> "Arc" | Weak -> "Weak"

type ty =
  | Prim of Sa_types.prim_type
  | Raw_ptr
      (* raw pointer (unit 20 slice B): the referee [ptr] type,
         distinct from [String]/[string] ([Prim Ptr], the
         ptr+len pair).  A raw ptr is a single 8-byte address:
         plain SA [ptr] parameters/returns, 8-byte fields,
         [len] is a NUL scan, equality is address equality.
         Non-owning and copyable. *)
  | Array_ty of ty * int
      (* fixed array: element type (integer/bool/float/string
         primitives, or a declared struct/enum since unit 21
         slice S1b) and compile-time length *)
  | Struct_ty of string
      (* named struct declared in this program *)
  | Enum_ty of string
      (* named enum declared in this program *)
  | Vec_ty of ty
      (* growable vector [Vec<T>]; [T] is an integer/bool
         primitive, a declared struct/enum, or another [Vec]
         (unit 8) *)
  | Iter_ty of ty
      (* lazy Vec iterator (unit 20 slice D): a non-owning
         descriptor over a borrowed Vec home (source home,
         first index, remaining count, step +1/-1); adapters
         rewrite the descriptor, consumers emit the loop *)
  | Map_ty of coll_kind * coll_key option ref
      (* [HashMap<K, i32>] / [BTreeMap<K, i32>] (unit 10).  The
         key type is inferred from the first [insert]/[get]/
         [contains_key] use, so it starts unresolved ([None])
         at [HashMap::new()]; B-tree [i32] keys are rejected
         loudly at resolution (referee gap #30). *)
  | Set_ty of coll_kind * coll_key option ref
      (* [HashSet<K>] / [BTreeSet<K>] (unit 10); B-tree [i32]
         keys are rejected loudly at resolution (referee
         gap #16). *)
  | Closure_ty of ty list * ty
      (* closure value (unit 12): parameter types and result
         type.  Closures are not first-class in this subset:
         a closure binding may only be called (directly or
         through a plain [let] alias), never passed, returned
         or stored; the type exists so static typing and the
         loud rejections can name it. *)
  | Ty_var of string
      (* type variable (unit 13): only inside a generic
         function/struct template; monomorphization
         substitutes it away before lowering *)
  | Slice_ty of ty
      (* borrowed byte slice [&[T]] / [&[T][owner]] (unit 21
         slice S2): a non-owning (ptr, len) pair view, produced
         by the [__slice_view] intrinsic and returned by the
         wrap buffer-data accessors.  The owner annotation is
         a provenance note only in this subset. *)
  | Ref_ty of ty
      (* borrow type [&T] in parameter position (unit 21 slice
         S2); parameter parsing unwraps it into a [pref]
         parameter, so it never reaches lowering as a value
         type. *)
  | Mut_ref_ty of ty
      (* exclusive borrow type [&mut T] (2026-12-25, user
         decision: &mut enters the SLA frontend only, SA is
         not extended).  Lowers to the same SA borrow/pointer
         representation as [&T]; exclusivity is checked in
         the frontend (sla_lower active_borrows) only. *)
  | Box_ty of ty
      (* heap box [Box<T>] (unit 21 S2a2): an owning single
         [alloc] block whose payload sits at offset +0 (the
         canonical [Box_value] slot, sa_std/core/box.sal).
         The value is the alloc-base register, size 8 /
         align 8 like a raw ptr; [Box::into_raw] consumes the
         binding and yields the base as a [u64]. *)
  | Refcell_ty of ty
      (* interior-mutability cell [RefCell<T>] (unit 21 S3a
         L5): like [Box], an owning single [alloc] block with
         the payload at offset +0, sized to the payload.
         [borrow]/[borrow_mut] yield a [&T] alias of the
         payload home; this subset models no runtime borrow
         flag (the referee's REFCELL_U64 borrow state and its
         double-borrow panic are a later slice). *)
  | Future_ty of ty
      (* [future<T>] (BA async): a suspendable computation
         producing [T]; [Sla_async] rewrites it to the runtime
         future state struct before monomorphization. *)
  | Task_ty of ty
      (* [Task<T>] (BA async): a spawned future handle. *)
  | Rc_ty of rc_kind * ty
      (* reference-counted handle [Rc<T>] / [Arc<T>] /
         [Weak<T>] (BC line, mirroring the referee
         sa_std/core/rc.sa + arc.sa surface): an owning
         single [alloc] block [strong:i64, weak:i64,
         payload] with the payload home at offset +16.
         The value is the alloc-base register, size 8 /
         align 8 like a raw ptr.  [clone] bumps the strong
         count (atomic for [Arc]), scope/overwrite/field
         drops decrement it and release the payload plus
         the block on the last strong (and weak) handle;
         [downgrade] bumps the weak count and [upgrade]
         re-acquires a strong handle while one lives. *)
  | Generic_ty of string * ty list
      (* generic type application [Name<args>] (unit 13):
         a declared generic struct, or the builtin
         [Option<T>]; monomorphization resolves it to a
         concrete struct/enum type before lowering *)

type binop =
  | Add | Sub | Mul | Div | Rem
  | Eq | Ne | Lt | Le | Gt | Ge
  | And | Or
  | Bit_and | Bit_or | Bit_xor | Shl | Shr

type unop = Neg | Not | Bit_not

type expr = { edesc : expr_desc; espan : Sla_error.span }

and expr_desc =
  | Int_lit of string * Sa_types.prim_type option
      (* raw lexeme (underscores/suffix preserved for diagnostics);
         the optional suffix type comes from e.g. [42i32] *)
  | Float_lit of float * Sa_types.prim_type option
      (* slabob r9h: the optional suffix type from e.g.
         [0.0f32]; dropping it bound generic [filled<T>]
         to [f64] and silently retyped bob rows *)
  | String_lit of string
  | Bool_lit of bool
  | Ident of string
  | Call of string * expr list
  | Binary of binop * expr * expr
  | Unary of unop * expr
  | If_expr of expr * block * block option
  | Array_lit of expr list
  | Array_repeat of expr * int
      (* [[v; N]]: [N] copies of [v] *)
  | Index of expr * expr
      (* array target, index *)
  | Struct_lit of string * (string * expr) list * expr option
      (* struct name, field initialisers in written order, and
         the optional [..base] update source *)
  | Enum_lit of string * string * (string * expr) list
      (* enum name, variant name, payload field initialisers
         (tuple-payload fields are named ["0"], ["1"], ... as
         in the referee AST) *)
  | Field of expr * string
      (* aggregate value, field name *)
  | Method_call of expr * string * expr list
      (* receiver, method name, arguments *)
  | Assoc_call of string * string * expr list
      (* type name, associated function name, arguments *)
  | Match_expr of expr * match_arm list
  | Switch_expr of expr * switch_case list
  | Cast of expr * ty
      (* [e as T] numeric cast (unit 8; the referee corpus
         casts [len(...)] results and indices) *)
  | Ref of expr
      (* [&place] borrow argument (unit 21 slice S2): the
         address of a place, passed to a [&] parameter or an
         extern out-parameter; the callee's writes through it
         are caller-visible and the place is not consumed. *)
  | Ref_mut of expr
      (* [&mut place] exclusive borrow (2026-12-25): same SA
         representation as [Ref]; the frontend rejects a
         second live borrow (shared or mutable) of an
         overlapping place in the same scope. *)
  | Borrow of expr
      (* [^place] borrow argument (unit 11); only supported
         in call-argument position against a [^] parameter.
         [^] before a closure literal is the referee's move
         marker (unit 12) and is accepted on [let] closure
         bindings.  In value position (unit 21 S3a L5) [^e]
         is the referee move expression: it moves [e]'s
         place exactly once and yields the value. *)
  | Deref of expr
      (* [*e] dereference (unit 21 S3a L5): loads through a
         borrow ([&] parameter / [&place] binding), a raw
         pointer, or a smart pointer ([Box]/[RefCell]
         payload at offset +0).  Chains ([**x]) and
         address-of-deref ([&*p], [&**b]) are the same node
         nested. *)
  | Try of expr
      (* [e?] try propagation (unit 21 S3a L5): unwraps an
         [Option]/[Result]/custom try-result (a struct with
         [is_err] and [value] fields), returning the
         error/None form from the enclosing function on the
         error edge. *)
  | Closure of closure_param list * expr
      (* closure literal [|x: int| body] / [|| body]
         (unit 12); the body is an expression, mirroring the
         referee parser (block bodies do not parse there) *)
  | Apply of expr * expr list
      (* call of a closure literal (unit 12):
         [(|x: int| x * 2)(21)] *)
  | Generic_call of string * ty list * expr list
      (* generic function call with explicit type arguments
         (unit 13): [id<int>(5)]; monomorphization resolves
         it to a plain [Call] of the instantiation *)
  | Generic_struct_lit of string * ty list * (string * expr) list
      * expr option
      (* generic struct literal (unit 13):
         [Box<int> { v: 5 }]; monomorphization resolves it
         to a plain [Struct_lit] of the instantiation *)
  | Generic_enum_lit of string * ty list * string
      * (string * expr) list
      (* generic enum literal (unit 21 S4d):
         [E<int>::A(5)] / [E<int>::C { x: 5 }] / [E<int>::Unit];
         monomorphization resolves it to a plain [Enum_lit]
         of the instantiation.  The plain [E::A(5)] spelling
         stays an [Enum_lit] and resolves against the
         expected type. *)
  | Some_ctor of expr
      (* [Some(v)] / [Option::Some(v)] (unit 13);
         monomorphization resolves it to an [Enum_lit] of
         the payload's [Option] instantiation *)
  | None_ctor
      (* [None] / [None()] / [Option::None] /
         [Option::None()] (unit 13); the payload type comes
         from the expected type at monomorphization *)
  | Ok_ctor of expr
      (* [Ok(v)] / [Result::Ok(v)] (unit 14);
         monomorphization resolves it to an [Enum_lit] of
         the expected type's [Result] instantiation *)
  | Await of expr
      (* [e.await] / [await e] (BA async): inside an [async fn]
         this suspends until the future is ready; in a sync
         function it block-on polls to completion. *)
  | Err_ctor of expr
      (* [Err(v)] / [Result::Err(v)] (unit 14);
         monomorphization resolves it to an [Enum_lit] of
         the expected type's [Result] instantiation *)
  | Opt_chain of expr * string * expr
      (* optional chaining (2026-12-24): [recv?.field],
         [recv?.method(args)], [recv?.[idx]] / [recv?[idx]],
         plus plain postfix steps absorbed after the [?.]
         ([recv?.a.b], [recv?.m()[i]]).  The receiver must be
         a builtin [Option<T>]; the third component is the
         step template built by the parser over a synthetic
         placeholder binding (the string, never a writable
         identifier) standing for the unwrapped payload.
         Monomorphization rewrites it to a [Match_expr] over
         the receiver: [Some(ph) => Some(template)] (or the
         template itself when it already yields an [Option],
         flattening like JS/Kotlin safe calls; a void
         template stays a void match) and [None => None].
         The receiver evaluates once; the template (method
         arguments and index included) evaluates only on the
         [Some] edge. *)
  | Unsafe_expr of block
      (* [unsafe { ... }] (2026-12-26, user decision via muse
         96078/96203): the scope marker is preserved, no longer
         transparent.  Raw-pointer dereference, raw memory
         access (the [PTR_READ_*]/[PTR_BYTE_AT]/[PTR_BYTE_PUT]/
         [PTR_WRITE_U64] intrinsics), C-string scans (a NUL
         scan of a raw ptr) and typed/raw pointer arithmetic
         ([.add]/[.sub], [PTR_BYTE_ADD]) are only legal inside
         an [unsafe] block; creating or storing a pointer
         stays legal everywhere.  The block's tail value is
         the expression's value (a tail-less block yields
         [true], the pre-existing transparent reading). *)
  | Go_spawn of bool * expr
      (* [go f(args)] / [go supervised f(args)] (face4
         go/Chan/select, mirroring the original Zig SLA
         goroutine syntax): spawn the call as a task and
         yield its [u64] handle.  [Sla_async] rewrites it to
         the [sa_task_spawn] / [sa_task_spawn_supervised]
         runtime entry before monomorphization; no later
         pass sees it.  Spawning an [async fn] directly is
         rejected there (original R1: drive it with
         [sched_block_on_timeout] inside a sync entry). *)
  | Nullish of expr * expr
      (* nullish coalescing [lhs ?? rhs] (2026-12-24): [lhs]
         must be a builtin [Option<T>].  With [rhs : T] the
         result is [T] ([Some(v) => v], [None => rhs]); with
         [rhs : Option<T>] the result is [Option<T>].
         [rhs] evaluates only on the [None] edge.
         Monomorphization rewrites it to a [Match_expr]. *)

and closure_param = { cpname : string; cpty : ty option }

and match_arm = {
  pat : pattern;
  guard : expr option;
  body : block;
}

and pattern = { pdesc : pattern_desc; pspan : Sla_error.span }

and pattern_desc =
  | PEnum of string * string * string list
      (* enum name, variant name, payload binding names in
         written order (["x"] for struct payloads, positional
         for tuple payloads; ["_"] skips a binding).  Macro
         expansion may encode a hygienically renamed binder
         as ["field\x00binder"]: the field half selects the
         struct payload slot, the binder half is the
         environment name (see sla_lower pattern_binding helpers). *)
  | PWildcard
  | PSome of string list
      (* [Some(v)] / [Option::Some(v)] pattern (unit 13);
         monomorphization rewrites it to [PEnum] of the
         scrutinee's [Option] instantiation *)
  | PNone
      (* [None] / [Option::None] pattern (unit 13);
         monomorphization rewrites it to [PEnum] *)
  | POk of string list
      (* [Ok(v)] / [Result::Ok(v)] pattern (unit 14);
         monomorphization rewrites it to [PEnum] of the
         scrutinee's [Result] instantiation *)
  | PErr of string list
      (* [Err(v)] / [Result::Err(v)] pattern (unit 14);
         monomorphization rewrites it to [PEnum] *)
  | PGenericEnum of string * ty list * string * string list
      (* [E<int>::A(v)] pattern (unit 21 S4d);
         monomorphization rewrites it to [PEnum] of the
         instantiation.  The plain [E::A(v)] spelling stays
         a [PEnum] and resolves against the scrutinee type. *)

and switch_case = { spat : switch_pat; sbody : block }

and switch_pat =
  | SInt of string * bool
      (* integer lexeme and whether a unary minus preceded it *)
  | SEnum of string * string
  | SConst of string * bool
      (* top-level [const] name as a case label (unit 8) and
         whether a unary minus preceded it *)
  | SBool of bool
      (* [true]/[false] literal arm for bool scrutinees *)
  | SStr of string
      (* string literal arm for string scrutinees (unit 15) *)
  | SDefault

and stmt = { sdesc : stmt_desc; sspan : Sla_error.span }

and stmt_desc =
  | Let of string * ty option * expr
  | Let_const of string * ty option * expr
      (* immutable local binding (slabob 2026-12-27): [const x = v;]
         in default mode, plain [let] under [@rattle_compat;].
         Assignment / &mut borrow of the binding is rejected in
         lowering; [let mut] is plain [Let] (SLA let is mutable). *)
  | Place_assign of expr * binop option * expr
      (* assignment target place ([Ident], [Field] or [Index]
         chains), optional compound operator, value *)
  | Nullish_assign of expr * expr
      (* [place ??= rhs] (2026-12-24): [place] is an
         [Option<T>] place; on [None] it is assigned
         [Some(rhs)] ([rhs : T]) or [rhs] itself
         ([rhs : Option<T>]), on [Some] nothing evaluates
         past the place read.  Monomorphization rewrites it
         to a match statement. *)
  | Return of expr option
  | Expr_stmt of expr
  | Block_stmt of block
  | Arena_block of block
      (* [arena { ... }] domain block (BC line): bindings
         declared inside are arena roots; the lowering
         checks the referee arena rules (ArenaUnsafe /
         ArenaEscape / ArenaDomain / ArenaGoroutine) and
         then lowers the block as an ordinary scope, so
         roots release at block exit.  [@arena fn] wraps
         the whole body in one such block. *)
  | While of expr * block
  | For of string * expr * expr * block
      (* loop variable, range start, range end (exclusive), body *)
  | For_keys of string * expr * block
      (* loop variable, map/set receiver, body: [for k in
         m.keys()] / [for k in keys(m)] key iteration over a
         snapshot of the collection taken at loop entry *)
  | Break
  | Continue
  | Defer of expr
      (* [defer call(...);] (BD borrow/drop/defer unit,
         mirroring the referee defer_desugar.zig): registers
         the call for the enclosing block.  The parser keeps
         this node; [Sla_parser.parse_program] desugars it
         away before monomorphization (arguments snapshotted
         into synthetic lets at the defer statement, copies
         run LIFO at block fallthrough / [return] /
         [break] / [continue] exits, never on [?]
         propagation or panic), so no later pass sees it. *)
  | Handle_fails of string list
      (* [@handle(io, net);] (capability contract, muse
         84677/84954, bear 85048 spelling): discharge the
         named failure kinds for the rest of the function.
         Only the builtin [@handle] surface may produce this
         node; a user macro body containing it is rejected at
         expansion, so user macros cannot mint handle /
         assume / token / registration nodes. *)
  | Select_stmt of select_arm list
      (* [select { case let v = ch.recv() { ... } case
         ch.send(x) { ... } default { ... } timeout(ns)
         { ... } }] (face4): [Sla_async] rewrites it to one
         [sa_chan_select] call plus a dispatch chain before
         monomorphization; no later pass sees it. *)
  | Using_stmt of string
      (* [using math;] inside a function body (BI using
         static extension, mirroring the referee
         [using_decl] statement): registers the module's
         [pub] functions as extension methods for the rest
         of the enclosing block.  The payload is the
         normalised module prefix ([a::b] becomes [a__b]);
         monomorphization consumes the node (rewriting
         extension calls to plain calls of [prefix__name])
         and drops it, so lowering never sees it. *)

and select_arm = { skind : select_kind; selbody : block }

and select_kind =
  | Sel_recv of expr * string list
      (* [case let v = ch.recv()] / [case let (v, closed) =
         ch.recv()]: channel expression and binder names
         (one or two; ["_"] skips) *)
  | Sel_send of expr * expr
      (* [case ch.send(value)]: channel and value *)
  | Sel_default
  | Sel_timeout of expr
      (* [timeout(ns)]: nanosecond budget expression *)

and block = { stmts : stmt list; tail : expr option }

type param = {
  pname : string;
  pty : ty;
  pborrow : bool;
  pref : bool;
  pmut : bool;
      (* [name: &mut T] parameter (slabob P0-C): [pref] with
         a mutable borrow; kept distinct from [&T] so the
         frozen &mut rule can reject downgrade returns
         ([fn f(r: &mut i32) -> &i32 { &*r }]) *)
  pstr : bool;
      (* [name: &str] parameter (slabob r8c GHA fix round 3):
         the written borrow of the string pair value.  [pty]
         is [Prim Ptr] like an owned [String] parameter and
         [pref] stays false (the pair travels by value), so
         without this marker the two are indistinguishable
         and passing a [&str] parameter onward marked it
         moved (unit 18) although a borrow never consumes. *)
}
(* [pborrow] marks a [^name] borrow parameter (unit 11): the
   callee receives the caller's home pointer without the
   entry copy plain aggregate/Vec parameters make, so writes
   through it are caller-visible.  [pref] marks an [&name] /
   [name: &T] borrow parameter (unit 21 slice S2): the callee
   receives the address of the caller's place (a home for
   aggregates, a slot pointer for scalars) and reads/writes
   through it without consuming the place. *)

(* Method receiver kind (slabob P0-C): plain [self] copies
   ([Self_copy], the historic SLA form), [&self] / [&mut self]
   borrow the receiver home like a [pref] parameter
   ([Self_ref] / [Self_mut]); the receiver is not in
   [params], [self_param] materialises it where a full
   signature is built.  [&mut] return stays frozen: this is
   parameter position only. *)
type self_kind = No_self | Self_copy | Self_ref | Self_mut

let self_param kind ty =
  match kind with
  | No_self -> None
  | Self_copy ->
      Some { pname = "self"; pty = ty; pborrow = false; pref = false; pmut = false; pstr = false }
  | Self_ref ->
      Some { pname = "self"; pty = Ref_ty ty; pborrow = false; pref = true; pmut = false; pstr = false }
  | Self_mut ->
      Some
        { pname = "self"; pty = Mut_ref_ty ty; pborrow = false; pref = true; pmut = true; pstr = false }

let with_self_param kind ty params =
  match self_param kind ty with
  | Some p -> p :: params
  | None -> params

type func_decl = {
  fname : string;
  ftparams : string list;
      (* generic type parameters (unit 13); empty for plain
         functions and for monomorphized instantiations *)
  params : param list;
  ret_ty : ty;
  ret_borrow_origin : string option;
      (* borrow-return origin annotation ([-> &[u8][owner]],
         unit 21 S4b-2): the parameter the returned view
         borrows from; [None] for unannotated returns *)
  body : block;
  fpub : bool;
      (* declared [pub] (BI using static extension): only
         [pub] module functions register as [using]
         extension methods, mirroring the referee visibility
         rule; top-level [pub] is recorded but otherwise
         inert in this subset *)
  is_extern : bool;
      (* extern linkage ([extern fn] / [extern "C" ...]) *)
  is_proto : bool;
      (* declaration only (no body): an [extern] prototype.
         A definition with extern linkage has [is_extern]
         true and [is_proto] false (unit 21 S1c2) *)
  fno_mangle : bool;
      (* [@no_mangle] (BL crate mangling): the definition is
         exported under its bare source name (SA [@export]),
         exempt from the per-crate symbol namespace that
         [build-sla --object] applies to ordinary definitions.
         An [is_extern] definition is exported the same way
         even without the attribute: extern linkage is the
         C ABI surface.  Monomorphized instantiations clear
         it (their names are already mangled). *)
  is_variadic : bool;
      (* trailing variadic marker (unit 21 S1c2): [params]
         holds only the fixed parameters *)
  va_name : string option;
  fcaps : string list option;
      (* [@capability(fs, net)] (muse 84677): [Some caps] is
         an annotated function holding exactly [caps] (subset
         of ["fs"; "net"], [] = @capability(none)); [None] is
         unannotated legacy.  Lowering appends hidden linear
         token parameters [__sla_cap_fs: cap_fs(i64)] etc.
         (bear 85048 spelling), except on [main], which is a
         root and instead gets contract-registered
         [assume_cap] grants at entry. *)
  ffails : string list option;
      (* [@fails(io, net)] (muse 84954, bear 85048): declared
         failure set (closed kinds io/net/oom/parse/arith/
         unknown, [] = @fails(none)); [None] unannotated.
         Lowering emits the SA [fails ...] signature clause
         plus a contract registration; it never generates
         assume/token nodes. *)
      (* the [args: ...] binding name of a variadic
         definition; [None] for a bare [...] prototype and
         for non-variadic functions *)
  is_async : bool;
      (* [async fn] (BA async): the call constructs a future
         state machine instead of running the body; cleared by
         [Sla_async] when it emits the constructor + poll
         segments. *)
  fspan : Sla_error.span;
}

(* Compat-only [&mut] return downgrade provenance (user ruling
   2026-12-30): under [@rattle_compat;] a method whose receiver
   is [&mut self] may return [&mut T] as an explicit warning
   downgrade, but only when every value the body returns
   provably originates in that receiver: a place rooted at
   [self] (or a let-alias of one), a method/associated call on
   such a place, or if/match arms that all qualify.  A return
   sourced from a parameter, a local, a free-function call or
   a container wrap does not qualify, and native mode never
   consults this predicate: the frozen [&mut] rule rejects
   there exactly as before.  Callers combine this with the
   compat gate and a [Self_mut] receiver check. *)
let mut_return_sourced_from_self (body : block) : bool =
  (* A name only proves receiver provenance while it is bound
     to a receiver place: a shadowing [let] with another
     source, a match-arm / loop binder of the same name, or a
     reassignment of the alias ([s = o;]) drops it, so a
     parameter or local can never be laundered through an
     alias named like one (S-2 audit, epoch86). *)
  let drop_names ns names = List.filter (fun n -> not (List.mem n ns)) names in
  let pat_names (p : pattern) =
    let binder n =
      match String.index_opt n '\000' with
      | Some i -> String.sub n (i + 1) (String.length n - i - 1)
      | None -> n
    in
    match p.pdesc with
    | PEnum (_, _, ns) | PGenericEnum (_, _, _, ns)
    | PSome ns | POk ns | PErr ns -> List.map binder ns
    | PWildcard | PNone -> []
  in
  let rec place_rooted names (e : expr) =
    match e.edesc with
    | Ident n -> List.mem n names
    | Field (b, _) | Index (b, _) -> place_rooted names b
    | Deref b -> sourced names b
    | _ -> false
  and sourced names (e : expr) =
    match e.edesc with
    | Ident n -> List.mem n names
    | Ref p | Ref_mut p | Borrow p -> place_rooted names p
    | Field _ | Index _ -> place_rooted names e
    | Deref b | Cast (b, _) -> sourced names b
    | Method_call (recv, _, _) ->
        place_rooted names recv || sourced names recv
    | Assoc_call (_, _, recv :: _) ->
        place_rooted names recv || sourced names recv
    | If_expr (_, t, el) ->
        block_value_sourced names t
        && (match el with
            | Some b -> block_value_sourced names b
            | None -> false)
    | Match_expr (_, arms) ->
        arms <> []
        && List.for_all
             (fun (arm : match_arm) ->
                block_value_sourced
                  (drop_names (pat_names arm.pat) names) arm.body)
             arms
    | _ -> false
  and block_value_sourced names (b : block) =
    let (names, returns_ok) = scan_stmts names b.stmts in
    returns_ok
    && (match b.tail with
        | Some t -> sourced names t
        | None -> b.stmts <> [])
  and scan_stmts names stmts =
    List.fold_left
      (fun (names, ok) (s : stmt) ->
         match s.sdesc with
         | Let (n, _, v) | Let_const (n, _, v) ->
             let ok = ok && expr_returns_ok names v in
             if sourced names v || place_rooted names v then
               (n :: names, ok)
             else (drop_names [ n ] names, ok)
         | Place_assign ({ edesc = Ident n; _ }, _, _)
           when List.mem n names ->
             (* the alias (or the receiver binding itself) is
                rebound: its later uses may name any place *)
             (names, false)
         | Return (Some e) -> (names, ok && sourced names e)
         | Return None -> (names, false)
         | Block_stmt b | Arena_block b ->
             let (_, inner_ok) = scan_stmts names b.stmts in
             let tail_ok =
               match b.tail with
               | Some t -> expr_returns_ok names t
               | None -> true
             in
             (names, ok && inner_ok && tail_ok)
         | While (_, b) ->
             let (_, inner_ok) = scan_stmts names b.stmts in
             (names, ok && inner_ok)
         | For (n, _, _, b) | For_keys (n, _, b) ->
             let (_, inner_ok) = scan_stmts (drop_names [ n ] names) b.stmts in
             (names, ok && inner_ok)
         | Expr_stmt e -> (names, ok && expr_returns_ok names e)
         | Place_assign (_, _, v) | Nullish_assign (_, v) ->
             (names, ok && expr_returns_ok names v)
         | _ -> (names, ok))
      (names, true) stmts
  and expr_returns_ok names (e : expr) =
    (* A [return] nested in an if/match block inside an
       expression still returns from the method; a closure
       body returns from the closure, so it is not scanned. *)
    match e.edesc with
    | If_expr (_, t, el) ->
        let (_, ok_t) = scan_stmts names t.stmts in
        let ok_el =
          match el with
          | Some b ->
              let (_, ok) = scan_stmts names b.stmts in
              ok
          | None -> true
        in
        ok_t && ok_el
    | Match_expr (_, arms) ->
        List.for_all
          (fun (arm : match_arm) ->
             let names = drop_names (pat_names arm.pat) names in
             let (_, ok) = scan_stmts names arm.body.stmts in
             ok)
          arms
    | _ -> true
  in
  block_value_sourced [ "self" ] body

type test_decl = {
  tname : string;
  tbody : block;
  tspan : Sla_error.span;
}

type struct_decl = {
  sname : string;
  stparams : string list;
      (* generic type parameters (unit 13); empty for plain
         structs and for monomorphized instantiations *)
  sfields : (string * ty) list;
  sopaque : bool;
      (* [struct S;] (face8, referee is_opaque): layout is
         external/unknown, [sfields] is empty.  The type may
         only travel behind a raw pointer ([*S] / [ptr], the
         FFI handle shape); by-value use, construction and
         field access are loud errors in monomorphization. *)
  sunion : bool;
      (* [union U { f: T, g: U }] (Z1, referee is_union):
         every field sits at offset 0, size is the largest
         field, a literal initializes exactly one field,
         field access requires [unsafe], and the value is
         never dropped field-wise. *)
  sspan : Sla_error.span;
}

type enum_variant = {
  vname : string;
  vfields : (string * ty) list;
  vtuple : bool;
  vdisc : int64 option;
  vspan : Sla_error.span;
}

type enum_decl = {
  ename : string;
  etparams : string list;
      (* generic type parameters (unit 21 S4d); empty for
         plain enums and for monomorphized instantiations *)
  evariants : enum_variant list;
  espan : Sla_error.span;
}

type impl_decl = {
  itype : string;
  itype_args : ty list;
      (* concrete type arguments of an [@overload Box2<i32>]
         target (BI); empty for plain impls.  Monomorphization
         instantiates the target and rewrites [itype] to the
         mangled instantiation name with [itype_args = []]. *)
  imethods : (func_decl * self_kind) list;
      (* method declaration and whether it takes a [self]
         receiver; the receiver is not in [params] *)
  ispan : Sla_error.span;
}

type const_decl = {
  cname : string;
  cty : ty;
  cvalue : expr;
  cspan : Sla_error.span;
}

(* User macro declaration (unit 21 S3a): [macro name(p, q: T)
   { body }].  Parameters are bare names or carry a declared
   type (the referee J-3 surface); the body is a statement
   block expanded inline at each call site by the lowering
   (place parameters substitute the caller's place, value
   parameters evaluate once into a fresh temp, body locals
   are renamed fresh per expansion).  The declaration itself
   emits no code, and an unreferenced macro body is never
   lowered. *)
type macro_param = {
  mpname : string;
  mpty : ty option;
  mpspan : Sla_error.span;
}

type macro_decl = {
  mname : string;
  mparams : macro_param list;
  mbody : block;
  mspan : Sla_error.span;
}

(* Declaration sublanguage registration (BH, referee J-1):
   [@sublanguage <kind>;] opts the file into a registered
   declaration kind; only [shader] is bound.  Registration is
   load-bearing: without it a [shader] declaration is not
   recognised at all, and registering an unbound kind is
   SublanguageNotBound.  A shader declaration is a typed
   SLASL declaration checked by the shared checker
   (Sla_sublanguage); target emission is library code, so it
   lowers to no SA. *)
type shader_ty =
  | Sh_float | Sh_int | Sh_uint | Sh_bool
  | Sh_vec2 | Sh_vec3 | Sh_vec4
  | Sh_mat3 | Sh_mat4 | Sh_sampler2d

type shader_literal =
  | Sh_lit_float of float
  | Sh_lit_int of int64
  | Sh_lit_bool of bool

type shader_field = { shfname : string; shfty : shader_ty }

type shader_const = {
  shcname : string;
  shcty : shader_ty;
  shcvalue : shader_literal;
}

type shader_global = {
  shgname : string;
  shgfields : shader_field list;
}

type shader_binop =
  | Sh_add | Sh_sub | Sh_mul | Sh_div | Sh_mod
  | Sh_eq | Sh_ne | Sh_lt | Sh_le | Sh_gt | Sh_ge
  | Sh_and | Sh_or

type shader_expr =
  | Sh_int_lit of int64
  | Sh_float_lit of float
  | Sh_bool_lit of bool
  | Sh_ident of string
  | Sh_member of shader_expr * string
  | Sh_sample of shader_expr * shader_expr
  | Sh_construct of shader_ty * shader_expr list
  | Sh_call of string * shader_expr list
  | Sh_neg of shader_expr
  | Sh_not of shader_expr
  | Sh_binary of shader_binop * shader_expr * shader_expr

type shader_stmt =
  | Sh_assign of shader_expr * shader_expr
  | Sh_if of shader_expr * shader_stmt list

type shader_decl = {
  shname : string;
  shpriority : int64 option;
  shglobals : shader_global list;
  shinputs : shader_field list;
  shparams : shader_field list;
  shconsts : shader_const list;
  shvars : shader_field list;
  shinit : shader_stmt list;
  shvertex : shader_stmt list;
  shfragment : shader_stmt list;
  shspan : Sla_error.span;
}

(* Slabob r8a: [type Name<T> = RHS;] alias.  The
   monomorphizer expands uses whose right-hand side fully
   resolves; an unresolvable right-hand side keeps the
   historic opaque-name behaviour with a warning. *)
type alias_decl = {
  aname : string;
  atparams : string list;
  arhs : ty;
  aspan : Sla_error.span;
}

type decl =
  | Func of func_decl
  | Type_alias of alias_decl
  | Test of test_decl
  | Import of string * Sla_error.span
  | Struct of struct_decl
  | Enum of enum_decl
  | Impl of impl_decl
  | Const of const_decl
  | Macro of macro_decl
  | Using of string * Sla_error.span
      (* top-level [using math;] (BI using static
         extension): the normalised module prefix ([a::b]
         becomes [a__b]) whose [pub] functions register as
         extension methods program-wide; monomorphization
         consumes and drops the declaration *)
  | Sublanguage_reg of string * Sla_error.span
  | Shader of shader_decl
  | Check_hook of string * Sla_error.span
      (* [@check_hook <name>;] (face5, referee J-5
         independent_check_hooks): attaches a named read-only
         checker hook (Sla_check_hooks).  Unknown names are
         UnknownCheckHook at check time, not a silent no-op;
         the only registered hook is [macro_param_audit]. *)

type program = { decls : decl list }

(* Monomorphization name mangling (unit 13), shared by the
   monomorphizer (which creates instantiations) and the
   lowering (which recognises [Option] instantiations by
   name).  The mangled names are internal: they never appear
   in source-level diagnostics except through [ty_name]
   rewrites in the lowering. *)
let rec ty_mangle = function
  | Prim t -> Sa_types.prim_type_name t
  | Raw_ptr -> "rawptr"
  | Array_ty (elem, n) ->
      Printf.sprintf "arr_%s_%d" (ty_mangle elem) n
  | Struct_ty name -> name
  | Enum_ty name -> name
  | Vec_ty elem -> "vec_" ^ ty_mangle elem
  | Slice_ty elem -> "slice_" ^ ty_mangle elem
  | Box_ty elem -> "box_" ^ ty_mangle elem
  | Refcell_ty elem -> "refcell_" ^ ty_mangle elem
  | Rc_ty (kind, elem) ->
      (match kind with Rc -> "rc_" | Arc -> "arc_" | Weak -> "weak_")
      ^ ty_mangle elem
  | Ref_ty elem -> "ref_" ^ ty_mangle elem
  | Mut_ref_ty elem -> "mutref_" ^ ty_mangle elem
  | Iter_ty elem -> "iter_" ^ ty_mangle elem
  | Map_ty (kind, key) ->
      (match kind with Hash -> "hashmap" | Btree -> "btreemap")
      ^ "_"
      ^ (match !key with
         | Some Str_key -> "str"
         | Some I32_key -> "i32"
         | None -> "infer")
  | Set_ty (kind, key) ->
      (match kind with Hash -> "hashset" | Btree -> "btreeset")
      ^ "_"
      ^ (match !key with
         | Some Str_key -> "str"
         | Some I32_key -> "i32"
         | None -> "infer")
  | Closure_ty _ -> "closure"
  | Ty_var name -> name
  | Future_ty elem -> "future_" ^ ty_mangle elem
  | Task_ty elem -> "task_" ^ ty_mangle elem
  | Generic_ty (name, args) ->
      name ^ "__" ^ String.concat "_" (List.map ty_mangle args)

(* Reversible type encoding for generic associated calls
   ([Box<int>::default()], unit 21 S4d): the parser cannot
   mangle the instantiation itself (monomorphization owns
   instantiation), so it carries the type arguments encoded
   in the [Assoc_call] type name as [Name<enc;enc>] and
   monomorphization decodes, instantiates, and rewrites to
   the mangled name.  [None] for types with no encoding
   (map/set/iter/ref/closure type arguments). *)
let rec ty_encode = function
  | Prim t -> Some (Printf.sprintf "p%d" (Sa_types.prim_type_tag t))
  | Raw_ptr -> Some "r"
  | Array_ty (elem, n) ->
      (match ty_encode elem with
       | Some e -> Some (Printf.sprintf "a<%s,%d>" e n)
       | None -> None)
  | Struct_ty name -> Some ("s<" ^ name ^ ">")
  | Enum_ty name -> Some ("e<" ^ name ^ ">")
  | Vec_ty elem ->
      (match ty_encode elem with
       | Some e -> Some ("v<" ^ e ^ ">")
       | None -> None)
  | Box_ty elem ->
      (match ty_encode elem with
       | Some e -> Some ("b<" ^ e ^ ">")
       | None -> None)
  | Refcell_ty elem ->
      (match ty_encode elem with
       | Some e -> Some ("c<" ^ e ^ ">")
       | None -> None)
  | Rc_ty (kind, elem) ->
      (match ty_encode elem with
       | Some e ->
           Some
             ((match kind with
               | Rc -> "k<"
               | Arc -> "K<"
               | Weak -> "w<")
              ^ e ^ ">")
       | None -> None)
  | Slice_ty elem ->
      (match ty_encode elem with
       | Some e -> Some ("l<" ^ e ^ ">")
       | None -> None)
  | Ty_var name -> Some ("t<" ^ name ^ ">")
  | Generic_ty (name, args) ->
      let rec all = function
        | [] -> Some []
        | a :: rest -> (
            match (ty_encode a, all rest) with
            | Some e, Some es -> Some (e :: es)
            | _ -> None)
      in
      (match all args with
       | Some es ->
           Some ("g<" ^ name ^ ";" ^ String.concat ";" es ^ ">")
       | None -> None)
  | Map_ty (kind, key) -> (
      match !key with
      | Some k ->
          Some
            (Printf.sprintf "m<%s,%s>"
               (match kind with Hash -> "h" | Btree -> "b")
               (match k with Str_key -> "s" | I32_key -> "i"))
      | None -> None)
  | Set_ty (kind, key) -> (
      match !key with
      | Some k ->
          Some
            (Printf.sprintf "n<%s,%s>"
               (match kind with Hash -> "h" | Btree -> "b")
               (match k with Str_key -> "s" | I32_key -> "i"))
      | None -> None)
  | Iter_ty _ | Ref_ty _ | Mut_ref_ty _ | Closure_ty _ | Future_ty _ | Task_ty _ -> None

let ty_decode (s : string) : ty option =
  let n = String.length s in
  let pos = ref 0 in
  let peek () = if !pos < n then Some s.[!pos] else None in
  let expect c =
    if peek () = Some c then begin
      incr pos;
      true
    end else false
  in
  let ident () =
    let start = !pos in
    while
      !pos < n
      && (let c = s.[!pos] in
          (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
          || (c >= '0' && c <= '9') || c = '_')
    do
      incr pos
    done;
    if !pos = start then None
    else Some (String.sub s start (!pos - start))
  in
  let rec go () =
    match peek () with
    | Some 'p' ->
        incr pos;
        (match ident () with
         | Some digits -> (
             match int_of_string_opt digits with
             | Some tag ->
                 Option.map (fun t -> Prim t)
                   (Sa_types.prim_type_of_tag tag)
             | None -> None)
         | None -> None)
    | Some 'r' ->
        incr pos;
        Some Raw_ptr
    | Some ('s' | 'e' | 't') ->
        let kind = s.[!pos] in
        incr pos;
        if not (expect '<') then None
        else
          (match ident () with
           | Some name when expect '>' ->
               Some
                 (match kind with
                  | 's' -> Struct_ty name
                  | 'e' -> Enum_ty name
                  | _ -> Ty_var name)
           | _ -> None)
    | Some ('v' | 'b' | 'c' | 'l' | 'k' | 'K' | 'w') ->
        let kind = s.[!pos] in
        incr pos;
        if not (expect '<') then None
        else
          (match go () with
           | Some elem when expect '>' ->
               Some
                 (match kind with
                  | 'v' -> Vec_ty elem
                  | 'b' -> Box_ty elem
                  | 'c' -> Refcell_ty elem
                  | 'k' -> Rc_ty (Rc, elem)
                  | 'K' -> Rc_ty (Arc, elem)
                  | 'w' -> Rc_ty (Weak, elem)
                  | _ -> Slice_ty elem)
           | _ -> None)
    | Some 'a' ->
        incr pos;
        if not (expect '<') then None
        else
          (match go () with
           | Some elem when expect ',' -> (
               match ident () with
               | Some digits when expect '>' -> (
                   match int_of_string_opt digits with
                   | Some len -> Some (Array_ty (elem, len))
                   | None -> None)
               | _ -> None)
           | _ -> None)
    | Some ('m' | 'n') ->
        let is_map = s.[!pos] = 'm' in
        incr pos;
        if not (expect '<') then None
        else
          let kc = peek () in
          incr pos;
          if not (expect ',') then None
          else
            let tc = peek () in
            incr pos;
            if not (expect '>') then None
            else
              let kind =
                match kc with
                | Some 'h' -> Some Hash
                | Some 'b' -> Some Btree
                | _ -> None
              in
              let key =
                match tc with
                | Some 's' -> Some Str_key
                | Some 'i' -> Some I32_key
                | _ -> None
              in
              (match (kind, key) with
               | Some kind, Some key ->
                   Some
                     (if is_map then Map_ty (kind, ref (Some key))
                      else Set_ty (kind, ref (Some key)))
               | _ -> None)
    | Some 'g' ->
        incr pos;
        if not (expect '<') then None
        else
          (match ident () with
           | Some name ->
               let rec args acc =
                 if expect '>' then Some (List.rev acc)
                 else if expect ';' then
                   match go () with
                   | Some a -> args (a :: acc)
                   | None -> None
                 else None
               in
               (match args [] with
                | Some [] -> None
                | Some list -> Some (Generic_ty (name, list))
                | None -> None)
           | None -> None)
    | _ -> None
  in
  match go () with
  | Some ty when !pos = n -> Some ty
  | _ -> None

(* slabob r9j: turbofish associated call on a builtin
   container ([Vec::<u8>::new()], bob render.rt:5394):
   the parser encodes the type argument in the
   [Assoc_call] qualifier ([Vec<enc>], see [ty_encode]);
   decode it to the plain container name and the
   container type it names.  Callers guard against a
   user-declared type claiming the name (that keeps the
   generic instantiation path).  [None] for a plain or
   non-builtin qualifier. *)
let builtin_turbofish_ty (tname : string) : (string * ty) option =
  match String.index_opt tname '<' with
  | None -> None
  | Some i ->
      let name = String.sub tname 0 i in
      let rest =
        String.sub tname (i + 1) (String.length tname - i - 1)
      in
      if rest = "" || rest.[String.length rest - 1] <> '>' then
        None
      else
        let inner = String.sub rest 0 (String.length rest - 1) in
        (match String.split_on_char ';' inner with
         | [ enc ] -> (
             match ty_decode enc with
             | Some elem -> (
                 match name with
                 | "Vec" | "VecDeque" | "GrowVec" ->
                     Some (name, Vec_ty elem)
                 | "Box" -> Some (name, Box_ty elem)
                 | "RefCell" | "Cell" ->
                     Some (name, Refcell_ty elem)
                 | "Rc" -> Some (name, Rc_ty (Rc, elem))
                 | "Arc" -> Some (name, Rc_ty (Arc, elem))
                 | "Weak" -> Some (name, Rc_ty (Weak, elem))
                 | _ -> None)
             | None -> None)
         | _ -> None)

let opt_enum_name payload = "__sla_opt_" ^ ty_mangle payload

let is_opt_enum_name name =
  let prefix = "__sla_opt_" in
  String.length name > String.length prefix
  && String.sub name 0 (String.length prefix) = prefix

let res_enum_name ok_ty err_ty =
  "__sla_res_" ^ ty_mangle ok_ty ^ "__" ^ ty_mangle err_ty

let is_res_enum_name name =
  let prefix = "__sla_res_" in
  String.length name > String.length prefix
  && String.sub name 0 (String.length prefix) = prefix

(* Slabob R7-C: SIMD lane types ([f64x4], [f32x8], [u8x32],
   [u32x8], ...) lower scalar-wise in the SLA frontend: the
   parser injects a lane struct (like the u128 pair struct)
   and the lowering emits per-lane SA.  The SA backend is
   untouched.  Only standard lane shapes are modelled;
   other [x] names stay opaque and reject loudly downstream. *)
let simd_lane_ty (name : string) : (Sa_types.prim_type * int) option =
  let n = String.length name in
  match String.index_opt name 'x' with
  | None -> None
  | Some x ->
      if x < 2 || x + 1 >= n then None
      else begin
        let elem_name = String.sub name 0 x in
        let lanes_s = String.sub name (x + 1) (n - x - 1) in
        let digits s =
          String.length s > 0
          && String.for_all (fun c -> c >= '0' && c <= '9') s
        in
        if not (digits lanes_s) then None
        else
          let elem =
            match elem_name with
            | "f32" -> Some Sa_types.F32
            | "f64" -> Some Sa_types.F64
            | "i8" -> Some Sa_types.I8
            | "i16" -> Some Sa_types.I16
            | "i32" -> Some Sa_types.I32
            | "i64" -> Some Sa_types.I64
            | "u8" -> Some Sa_types.U8
            | "u16" -> Some Sa_types.U16
            | "u32" -> Some Sa_types.U32
            | "u64" -> Some Sa_types.U64
            | _ -> None
          in
          match elem with
          | None -> None
          | Some elem ->
              let lanes = int_of_string lanes_s in
              let bits = Sa_types.prim_type_bits elem * lanes in
              if
                List.mem lanes [ 1; 2; 4; 8; 16; 32; 64 ]
                && bits >= 8 && bits <= 512
              then Some (elem, lanes)
              else None
      end

let simd_mask_name name = "__sla_mask_" ^ name

let simd_of_mask_name name =
  let prefix = "__sla_mask_" in
  let lp = String.length prefix in
  if String.length name > lp && String.sub name 0 lp = prefix then
    let base = String.sub name lp (String.length name - lp) in
    match simd_lane_ty base with
    | Some _ -> Some base
    | None -> None
  else None

(* Slabob R8-C/D: [AtomicUsize] and friends are a single
   u64 slot struct injected by the parser (like the u128
   pair); operations lower to plain load/store in the
   frontend with an explicit race warning (no SA atomic
   instruction is modelled yet). *)
let atomic_prim_of_name = function
  | "AtomicUsize" | "AtomicU64" | "AtomicIsize" | "AtomicI64" ->
      Some Sa_types.U64
  | "AtomicU32" | "AtomicI32" -> Some Sa_types.U32
  | "AtomicBool" -> Some Sa_types.U8
  | _ -> None

let is_builtin_lane_ty_name name =
  name = "u128" || name = "i128"
  || simd_lane_ty name <> None
  || simd_of_mask_name name <> None
  || atomic_prim_of_name name <> None
