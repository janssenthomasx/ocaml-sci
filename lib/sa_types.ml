(* Primitive types, capability prefixes, function kinds and atomic
   orderings.  Variant order matches the sci enum tags exactly
   (src/common/signature.zig, src/common/instruction.zig,
   src/common/atomic.zig) so the SAB layer can emit the tag byte
   directly.  Do NOT reorder. *)

type prim_type =
  | Void | I1 | I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64 | F32 | F64
  | Ptr | Blob_handle | V128

let prim_type_tag = function
  | Void -> 0 | I1 -> 1 | I8 -> 2 | I16 -> 3 | I32 -> 4 | I64 -> 5
  | U8 -> 6 | U16 -> 7 | U32 -> 8 | U64 -> 9 | F32 -> 10 | F64 -> 11
  | Ptr -> 12 | Blob_handle -> 13 | V128 -> 14

let prim_type_of_tag = function
  | 0 -> Some Void | 1 -> Some I1 | 2 -> Some I8 | 3 -> Some I16
  | 4 -> Some I32 | 5 -> Some I64 | 6 -> Some U8 | 7 -> Some U16
  | 8 -> Some U32 | 9 -> Some U64 | 10 -> Some F32 | 11 -> Some F64
  | 12 -> Some Ptr | 13 -> Some Blob_handle | 14 -> Some V128
  | _ -> None

let prim_type_name = function
  | Void -> "void" | I1 -> "i1" | I8 -> "i8" | I16 -> "i16" | I32 -> "i32"
  | I64 -> "i64" | U8 -> "u8" | U16 -> "u16" | U32 -> "u32" | U64 -> "u64"
  | F32 -> "f32" | F64 -> "f64" | Ptr -> "ptr" | Blob_handle -> "blob_handle"
  | V128 -> "v128"

(* Signature aliases accepted by sci (signature.zig parsePrimType):
   string -> ptr, bool -> i1. *)
let parse_prim_type s =
  match String.trim s with
  | "void" -> Some Void | "i1" -> Some I1 | "i8" -> Some I8
  | "i16" -> Some I16 | "i32" -> Some I32 | "i64" -> Some I64
  | "u8" -> Some U8 | "u16" -> Some U16 | "u32" -> Some U32
  | "u64" -> Some U64 | "f32" -> Some F32 | "f64" -> Some F64
  | "ptr" -> Some Ptr | "blob_handle" -> Some Blob_handle
  | "v128" -> Some V128 | "string" -> Some Ptr | "bool" -> Some I1
  | _ -> None

let prim_type_bits = function
  | Void -> 0 | I1 -> 1 | I8 | U8 -> 8 | I16 | U16 -> 16
  | I32 | U32 | F32 -> 32 | I64 | U64 | F64 | Ptr | Blob_handle -> 64
  | V128 -> 128

let prim_type_bytes ty = max 1 (prim_type_bits ty / 8)

(*_scalar_: pure values with no ownership obligation
   (signature.zig isScalarPrimType).  Ptr/blob_handle are owning,
   their obligation is decided by the capability prefix. *)
let is_scalar = function
  | I1 | I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64 | F32 | F64 | V128 -> true
  | Void | Ptr | Blob_handle -> false

let is_integer = function
  | I1 | I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64 -> true
  | _ -> false

let is_float = function F32 | F64 -> true | _ -> false

let find_char s c =
  let n = String.length s in
  let rec go i = if i >= n then None else if s.[i] = c then Some i else go (i + 1) in
  go 0

let is_ident_start c =
  (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c = '_'

let is_ident_char c = is_ident_start c || (c >= '0' && c <= '9')

(* Nominal wrappers: [Fd(i32)] parses as (I32, Some "Fd").
   Mirrors signature.zig parseNominalType. *)
let parse_nominal_type s =
  let s = String.trim s in
  match find_char s '(' with
  | None ->
      (match parse_prim_type s with
       | Some ty -> Ok (ty, None)
       | None -> Error s)
  | Some open_idx ->
      let n = String.length s in
      if n = 0 || s.[n - 1] <> ')' then Error s
      else
        let nm = String.trim (String.sub s 0 open_idx) in
        let inner =
          String.trim (String.sub s (open_idx + 1) (n - open_idx - 2))
        in
        let valid =
          nm <> "" && is_ident_start nm.[0] &&
          (let rec check i =
             i >= String.length nm || (is_ident_char nm.[i] && check (i + 1))
           in check 1)
        in
        if not valid then Error s
        else
          (match parse_prim_type inner with
           | Some ty -> Ok (ty, Some nm)
           | None -> Error s)

type cap = By_value | Borrow | Move | Raw

let cap_tag = function By_value -> 0 | Borrow -> 1 | Move -> 2 | Raw -> 3

let cap_of_tag = function
  | 0 -> Some By_value | 1 -> Some Borrow | 2 -> Some Move | 3 -> Some Raw
  | _ -> None

let cap_text = function
  | By_value -> "" | Borrow -> "&" | Move -> "^" | Raw -> "*"

let parse_cap_prefix s =
  let s = String.trim s in
  if String.length s = 0 then (By_value, s)
  else
    match s.[0] with
    | '&' -> (Borrow, String.trim (String.sub s 1 (String.length s - 1)))
    | '^' -> (Move, String.trim (String.sub s 1 (String.length s - 1)))
    | '*' -> (Raw, String.trim (String.sub s 1 (String.length s - 1)))
    | _ -> (By_value, s)

type func_kind = Normal | Ffi_wrapper | External | Exported | Test_func | Gpu

let func_kind_tag = function
  | Normal -> 0 | Ffi_wrapper -> 1 | External -> 2 | Exported -> 3
  | Test_func -> 4 | Gpu -> 5

let func_kind_of_tag = function
  | 0 -> Some Normal | 1 -> Some Ffi_wrapper | 2 -> Some External
  | 3 -> Some Exported | 4 -> Some Test_func | 5 -> Some Gpu
  | _ -> None

let func_kind_prefix = function
  | Normal -> "@" | Ffi_wrapper -> "@ffi_wrapper " | External -> "@extern "
  | Exported -> "@export " | Test_func -> "@test " | Gpu -> "@gpu "

type atomic_ordering = Relaxed | Acquire | Release | Acq_rel | Seq_cst

let ordering_tag = function
  | Relaxed -> 0 | Acquire -> 1 | Release -> 2 | Acq_rel -> 3 | Seq_cst -> 4

let ordering_of_tag = function
  | 0 -> Some Relaxed | 1 -> Some Acquire | 2 -> Some Release
  | 3 -> Some Acq_rel | 4 -> Some Seq_cst | _ -> None

let ordering_name = function
  | Relaxed -> "relaxed" | Acquire -> "acquire" | Release -> "release"
  | Acq_rel -> "acq_rel" | Seq_cst -> "seq_cst"

let parse_ordering = function
  | "relaxed" -> Some Relaxed | "acquire" -> Some Acquire
  | "release" -> Some Release | "acq_rel" -> Some Acq_rel
  | "seq_cst" -> Some Seq_cst | _ -> None

type atomic_rmw_op =
  | Rmw_add | Rmw_sub | Rmw_and | Rmw_or | Rmw_xor | Rmw_xchg | Rmw_min
  | Rmw_max | Rmw_umin | Rmw_umax

let rmw_tag = function
  | Rmw_add -> 0 | Rmw_sub -> 1 | Rmw_and -> 2 | Rmw_or -> 3 | Rmw_xor -> 4
  | Rmw_xchg -> 5 | Rmw_min -> 6 | Rmw_max -> 7 | Rmw_umin -> 8
  | Rmw_umax -> 9

let rmw_of_tag = function
  | 0 -> Some Rmw_add | 1 -> Some Rmw_sub | 2 -> Some Rmw_and
  | 3 -> Some Rmw_or | 4 -> Some Rmw_xor | 5 -> Some Rmw_xchg
  | 6 -> Some Rmw_min | 7 -> Some Rmw_max | 8 -> Some Rmw_umin
  | 9 -> Some Rmw_umax | _ -> None

let rmw_name = function
  | Rmw_add -> "add" | Rmw_sub -> "sub" | Rmw_and -> "and" | Rmw_or -> "or"
  | Rmw_xor -> "xor" | Rmw_xchg -> "xchg" | Rmw_min -> "min"
  | Rmw_max -> "max" | Rmw_umin -> "umin" | Rmw_umax -> "umax"

let parse_rmw_op = function
  | "add" -> Some Rmw_add | "sub" -> Some Rmw_sub | "and" -> Some Rmw_and
  | "or" -> Some Rmw_or | "xor" -> Some Rmw_xor | "xchg" -> Some Rmw_xchg
  | "min" | "smin" -> Some Rmw_min | "max" | "smax" -> Some Rmw_max
  | "umin" -> Some Rmw_umin | "umax" -> Some Rmw_umax | _ -> None
