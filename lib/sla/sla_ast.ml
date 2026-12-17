(* SLA abstract syntax for the ocaml-sci SLA frontend.

   Unit 6 scope (see docs/SLA_FRONTEND.md): everything from
   unit 5 (integer/bool functions, [let]/assignment/[return],
   [if]/[else] as statement and expression including string
   values, [while]/[for] loops with [break]/[continue], calls,
   [panic], string literals with [println] (including [{}]
   format placeholders and [format(...)] as [println]'s
   argument), [str_eq], fixed arrays [[T; N]] over integer/bool
   elements, resolved [@import] declarations, [@test]
   declarations and [extern fn] declarations) plus structs and
   enums: named-field [struct] declarations, struct literals
   (including the [..base] update form), field reads and
   writes, [impl] method/associated-function declarations and
   calls, [enum] declarations with unit, tuple-payload and
   struct-payload variants and explicit discriminants on
   fieldless variants, enum construction, [match] with
   variant patterns, payload bindings and guards, and
   [switch] over integers and enums with a [default] arm.
   Everything else in the referee grammar (generics, traits,
   tuples, unions, do-while, computed strings, ...) parses
   only where noted and is rejected loudly by the parser or
   the lowering, never silently dropped. *)

type ty =
  | Prim of Sa_types.prim_type
  | Array_ty of Sa_types.prim_type * int
      (* fixed array: element type (integer/bool in this subset)
         and compile-time length *)
  | Struct_ty of string
      (* named struct declared in this program *)
  | Enum_ty of string
      (* named enum declared in this program *)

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

and switch_case = { spat : switch_pat; sbody : block }

and switch_pat =
  | SInt of string * bool
      (* integer lexeme and whether a unary minus preceded it *)
  | SEnum of string * string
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

type param = { pname : string; pty : ty }

type func_decl = {
  fname : string;
  params : param list;
  ret_ty : ty;
  body : block;
  is_extern : bool;
  fspan : Sla_error.span;
}

type test_decl = {
  tname : string;
  tbody : block;
  tspan : Sla_error.span;
}

type struct_decl = {
  sname : string;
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

type decl =
  | Func of func_decl
  | Test of test_decl
  | Import of string * Sla_error.span
  | Struct of struct_decl
  | Enum of enum_decl
  | Impl of impl_decl

type program = { decls : decl list }
