(* SLA abstract syntax for the ocaml-sci SLA frontend.

   Unit 5 scope (see docs/SLA_FRONTEND.md): integer/bool functions,
   [let]/assignment/[return], [if]/[else] as statement and
   expression (integer/bool and string values), [while]/[for]
   loops with [break]/[continue], calls, [panic], string literals
   with [println] (including [{}] format placeholders and
   [format(...)] as [println]'s argument) and [str_eq], fixed
   arrays [[T; N]] over integer/bool elements (literals, index
   read/write, [len], array parameters), resolved [@import]
   declarations, [@test] declarations and [extern fn]
   declarations.  Everything else in the referee grammar
   (structs, enums, traits, generics, do-while, computed
   strings, ...) parses only where noted and is rejected loudly
   by the parser or the lowering, never silently dropped. *)

type ty =
  | Prim of Sa_types.prim_type
  | Array_ty of Sa_types.prim_type * int
      (* fixed array: element type (integer/bool in this subset)
         and compile-time length *)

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

and stmt = { sdesc : stmt_desc; sspan : Sla_error.span }

and stmt_desc =
  | Let of string * ty option * expr
  | Assign of string * expr
  | Index_assign of expr * expr * binop option * expr
      (* array target, index, optional compound operator, value *)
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

type decl =
  | Func of func_decl
  | Test of test_decl
  | Import of string * Sla_error.span

type program = { decls : decl list }
