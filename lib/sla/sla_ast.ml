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
  | Float_lit of float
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
  | Err_ctor of expr
      (* [Err(v)] / [Result::Err(v)] (unit 14);
         monomorphization resolves it to an [Enum_lit] of
         the expected type's [Result] instantiation *)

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
         for tuple payloads; ["_"] skips a binding) *)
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
  | Place_assign of expr * binop option * expr
      (* assignment target place ([Ident], [Field] or [Index]
         chains), optional compound operator, value *)
  | Return of expr option
  | Expr_stmt of expr
  | Block_stmt of block
  | While of expr * block
  | For of string * expr * expr * block
      (* loop variable, range start, range end (exclusive), body *)
  | Break
  | Continue

and block = { stmts : stmt list; tail : expr option }

type param = { pname : string; pty : ty; pborrow : bool; pref : bool }
(* [pborrow] marks a [^name] borrow parameter (unit 11): the
   callee receives the caller's home pointer without the
   entry copy plain aggregate/Vec parameters make, so writes
   through it are caller-visible.  [pref] marks an [&name] /
   [name: &T] borrow parameter (unit 21 slice S2): the callee
   receives the address of the caller's place (a home for
   aggregates, a slot pointer for scalars) and reads/writes
   through it without consuming the place. *)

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
  is_extern : bool;
      (* extern linkage ([extern fn] / [extern "C" ...]) *)
  is_proto : bool;
      (* declaration only (no body): an [extern] prototype.
         A definition with extern linkage has [is_extern]
         true and [is_proto] false (unit 21 S1c2) *)
  is_variadic : bool;
      (* trailing variadic marker (unit 21 S1c2): [params]
         holds only the fixed parameters *)
  va_name : string option;
      (* the [args: ...] binding name of a variadic
         definition; [None] for a bare [...] prototype and
         for non-variadic functions *)
  fspan : Sla_error.span;
}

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
  evariants : enum_variant list;
  espan : Sla_error.span;
}

type impl_decl = {
  itype : string;
  imethods : (func_decl * bool) list;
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

type decl =
  | Func of func_decl
  | Test of test_decl
  | Import of string * Sla_error.span
  | Struct of struct_decl
  | Enum of enum_decl
  | Impl of impl_decl
  | Const of const_decl
  | Macro of macro_decl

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
  | Ref_ty elem -> "ref_" ^ ty_mangle elem
  | Iter_ty elem -> "iter_" ^ ty_mangle elem
  | Map_ty _ -> "map"
  | Set_ty _ -> "set"
  | Closure_ty _ -> "closure"
  | Ty_var name -> name
  | Generic_ty (name, args) ->
      name ^ "__" ^ String.concat "_" (List.map ty_mangle args)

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
