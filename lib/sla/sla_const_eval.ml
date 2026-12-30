(* Slabob R6: minimal const evaluation (const-eval wall).

   A small tree-walking interpreter over the SLA AST, enough
   for bob's [t!]/[w!]/[m!]/[k!] macro bodies: [const] locals
   whose value is a [const fn] call ([text::squeeze] /
   [text::first<const N>] / [text::pack] / [text::message] /
   [read::key]), a const tuple field used as an array length
   ([[u8; S.1]]), and [u128] literals/arithmetic in const
   position.  This is deliberately not a full const evaluator:
   anything outside the subset raises [Not_const] and the
   caller keeps the ordinary runtime form (or errors loudly
   where the construct only makes sense at compile time, e.g.
   a call to a known [const fn] in a [const] declaration).
   A failed [assert!] / division by zero / out-of-bounds index
   inside const evaluation is a hard [Const_error], mirroring
   Rattle rejecting the constant.

   Values: integers are [int64] bit patterns (width wrapping
   happens at materialisation / cast sites, as in the existing
   unit-8 const fold); [u128]/[i128] are a (lo, hi) pair of
   [int64] bit patterns, the same shape the runtime struct
   representation uses ([struct u128 { lo: u64, hi: u64 }]).
   Arrays are mutable so const-fn bodies can fill them in
   place ([squeeze]'s [a[n] = b[n]]); tuples are lists
   (the parser desugars tuple expressions to [Array_lit], so
   a heterogeneous array literal evaluates to [VArr] and
   [.0]/[.1] field access reads it like a tuple). *)

open Sla_ast

type value =
  | VInt of int64
  | VU128 of int64 * int64 (* lo, hi bit patterns *)
  | VFloat of float
  | VBool of bool
  | VStr of string
  | VArr of value array
  | VTuple of value list
  | VStruct of string * (string * value) list
  | VUnit

exception Not_const of string
exception Const_error of Sla_error.span * string

let not_const fmt = Printf.ksprintf (fun s -> raise (Not_const s)) fmt

let hard span fmt =
  Printf.ksprintf (fun s -> raise (Const_error (span, s))) fmt

(* A const-fn / const declaration plus the module path it was
   declared in, so unqualified references inside its body
   ([PAIRS] in [text::squeeze], [KEYS] in [read::key]) resolve
   against its home module first. *)
type env = {
  fns : (string, func_decl * string list) Hashtbl.t;
  consts : (string, const_decl * string list) Hashtbl.t;
  const_cache : (string, value) Hashtbl.t;
  mutable steps : int;
  (* the expected array length at a [const] declaration site,
     bound as the const-generic argument of a [first<const N>]
     call evaluated there ([const B: [u8; S.1] = first(&S.0)]) *)
  mutable generic_len : int option;
}

let create_env () =
  { fns = Hashtbl.create 16;
    consts = Hashtbl.create 16;
    const_cache = Hashtbl.create 16;
    steps = 0;
    generic_len = None }

(* Merge [src] into [dst]: qualified keys replace, bare names
   keep the existing (own-file) registration. *)
let merge_env dst src =
  Hashtbl.iter
    (fun k v ->
       if String.contains k ':' then Hashtbl.replace dst.fns k v
       else if not (Hashtbl.mem dst.fns k) then Hashtbl.add dst.fns k v)
    src.fns;
  Hashtbl.iter
    (fun k v ->
       if String.contains k ':' then Hashtbl.replace dst.consts k v
       else if not (Hashtbl.mem dst.consts k) then
         Hashtbl.add dst.consts k v)
    src.consts

(* Registration keys for an item [name] declared in module
   [path]: the bare name, the module-qualified path, and the
   [crate::]-qualified path a macro body in another module
   spells.  Bare-name collisions across modules keep the
   first registration (callers register the file's own items
   before seeded ones where that matters); qualified keys
   always replace. *)
let keys_of path name =
  match path with
  | [] -> [ name ]
  | _ ->
      let q = String.concat "::" (path @ [ name ]) in
      [ name; q; "crate::" ^ q ]

let register_fn env ~path (f : func_decl) =
  List.iter
    (fun k ->
       if k = f.fname then begin
         if not (Hashtbl.mem env.fns k) then
           Hashtbl.add env.fns k (f, path)
       end else Hashtbl.replace env.fns k (f, path))
    (keys_of path f.fname)

let register_const env ~path (c : const_decl) =
  List.iter
    (fun k ->
       if k = c.cname then begin
         if not (Hashtbl.mem env.consts k) then
           Hashtbl.add env.consts k (c, path)
       end else Hashtbl.replace env.consts k (c, path))
    (keys_of path c.cname)

let is_const_fn env key = Hashtbl.mem env.fns key

(* ---- integer lexemes, including [u128]/[i128] ---- *)

let strip_underscores s =
  let b = Buffer.create (String.length s) in
  String.iter (fun c -> if c <> '_' then Buffer.add_char b c) s;
  Buffer.contents b

let suffixes =
  [ "u128"; "i128"; "isize"; "usize"; "i16"; "i32"; "i64"; "u16";
    "u32"; "u64"; "i8"; "u8"; "char"; "byte" ]

let split_suffix lexeme =
  let clean = strip_underscores lexeme in
  let n = String.length clean in
  let rec go = function
    | [] -> (clean, None)
    | suf :: rest ->
        let m = String.length suf in
        if n > m && String.sub clean (n - m) m = suf then
          (String.sub clean 0 (n - m), Some suf)
        else go rest
  in
  go suffixes

let is_u128_lexeme lexeme =
  match split_suffix lexeme with
  | _, Some ("u128" | "i128") -> true
  | _ -> false

(* Parse the digit part of an integer lexeme into a 128-bit
   (lo, hi) pair.  Overflow past 128 bits is [Not_const] so
   the ordinary literal path reports it. *)
let u128_of_lexeme lexeme : int64 * int64 =
  let (digits, _suf) = split_suffix lexeme in
  let (radix, body) =
    if String.length digits > 2 && digits.[0] = '0' then
      match digits.[1] with
      | 'x' | 'X' -> (16, String.sub digits 2 (String.length digits - 2))
      | 'o' | 'O' -> (8, String.sub digits 2 (String.length digits - 2))
      | 'b' | 'B' -> (2, String.sub digits 2 (String.length digits - 2))
      | _ -> (10, digits)
    else (10, digits)
  in
  let digit_val c =
    if c >= '0' && c <= '9' then Char.code c - Char.code '0'
    else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
    else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
    else -1
  in
  let lo = ref 0L and hi = ref 0L in
  String.iter
    (fun c ->
       let d = digit_val c in
       if d < 0 || d >= radix then
         not_const "invalid integer literal '%s'" lexeme;
       (* (hi,lo) = (hi,lo) * radix + d, with overflow check *)
       let r = Int64.of_int radix in
       let lo_lo = Int64.logand !lo 0xffffffffL in
       let lo_hi = Int64.shift_right_logical !lo 32 in
       let p0 = Int64.mul lo_lo r in
       let p1 = Int64.add (Int64.mul lo_hi r)
                  (Int64.shift_right_logical p0 32) in
       let carry = Int64.shift_right_logical p1 32 in
       let new_lo =
         Int64.logor (Int64.shift_left (Int64.logand p1 0xffffffffL) 32)
           (Int64.logand p0 0xffffffffL)
       in
       let new_hi = Int64.add (Int64.mul !hi r) carry in
       if Int64.unsigned_compare new_hi !hi < 0 && !hi <> 0L then
         not_const "integer literal '%s' overflows u128" lexeme;
       lo := new_lo;
       hi := new_hi;
       let lo' = Int64.add !lo (Int64.of_int d) in
       if Int64.unsigned_compare lo' !lo < 0 then
         hi := Int64.add !hi 1L;
       lo := lo')
    body;
  (!lo, !hi)

let int_of_lexeme lexeme : int64 =
  let (lo, _hi) = u128_of_lexeme lexeme in
  lo

(* ---- value helpers ---- *)

let as_int span = function
  | VInt v -> v
  | VBool b -> if b then 1L else 0L
  | VU128 (lo, _) -> lo
  | _ -> hard span "const evaluation: expected an integer value"

let as_bool span = function
  | VBool b -> b
  | VInt v -> v <> 0L
  | _ -> hard span "const evaluation: expected a bool value"

let as_u128 = function
  | VU128 (lo, hi) -> (lo, hi)
  | VInt v -> (v, if v < 0L then -1L else 0L)
  | VBool b -> ((if b then 1L else 0L), 0L)
  | _ -> not_const "const evaluation: expected a u128 value"

let is_u128_value = function VU128 _ -> true | _ -> false

let u128_add (alo, ahi) (blo, bhi) =
  let lo = Int64.add alo blo in
  let carry = if Int64.unsigned_compare lo alo < 0 then 1L else 0L in
  (lo, Int64.add (Int64.add ahi bhi) carry)

let u128_neg (lo, hi) =
  let lo' = Int64.neg lo in
  (lo', Int64.neg (Int64.add hi (if lo = 0L then 0L else 1L)))

let u128_sub a b = u128_add a (u128_neg b)

let u128_mul (alo, ahi) (blo, bhi) =
  (* low 128 bits of the product, via 32-bit limbs *)
  let limb x i =
    Int64.logand (Int64.shift_right_logical x (32 * i)) 0xffffffffL
  in
  let a = [| limb alo 0; limb alo 1; limb ahi 0; limb ahi 1 |] in
  let b = [| limb blo 0; limb blo 1; limb bhi 0; limb bhi 1 |] in
  let out = Array.make 4 0L in
  for i = 0 to 3 do
    let carry = ref 0L in
    for j = 0 to 3 - i do
      let idx = i + j in
      let cur =
        Int64.add out.(idx)
          (Int64.add (Int64.mul a.(i) b.(j)) !carry)
      in
      out.(idx) <- Int64.logand cur 0xffffffffL;
      carry := Int64.shift_right_logical cur 32
    done
  done;
  ( Int64.logor (Int64.shift_left out.(1) 32) out.(0),
    Int64.logor (Int64.shift_left out.(3) 32) out.(2) )

let u128_shl (lo, hi) n =
  if n < 0 || n >= 128 then (0L, 0L)
  else if n = 0 then (lo, hi)
  else if n < 64 then
    ( Int64.shift_left lo n,
      Int64.logor (Int64.shift_left hi n)
        (Int64.shift_right_logical lo (64 - n)) )
  else (0L, Int64.shift_left lo (n - 64))

let u128_shr (lo, hi) n =
  if n < 0 || n >= 128 then (0L, 0L)
  else if n = 0 then (lo, hi)
  else if n < 64 then
    ( Int64.logor (Int64.shift_right_logical lo n)
        (Int64.shift_left hi (64 - n)),
      Int64.shift_right_logical hi n )
  else (Int64.shift_right_logical hi (n - 64), 0L)

let u128_compare (alo, ahi) (blo, bhi) =
  let c = Int64.unsigned_compare ahi bhi in
  if c <> 0 then c else Int64.unsigned_compare alo blo

let u128_divmod a b =
  (* unsigned long division; caller handles a zero divisor *)
  let q = ref (0L, 0L) and r = ref (0L, 0L) in
  for i = 127 downto 0 do
    let bit =
      if i >= 64 then
        Int64.logand (Int64.shift_right_logical (snd a) (i - 64)) 1L
      else Int64.logand (Int64.shift_right_logical (fst a) i) 1L
    in
    let (rlo, rhi) = u128_shl !r 1 in
    r := (Int64.logor rlo bit, rhi);
    if u128_compare !r b >= 0 then begin
      r := u128_sub !r b;
      q := u128_add !q (u128_shl (1L, 0L) i)
    end
  done;
  (!q, !r)

let leading_zeros64 v =
  let rec go i =
    if i >= 64 then 64
    else if Int64.logand v (Int64.shift_left 1L (63 - i)) <> 0L then i
    else go (i + 1)
  in
  go 0

let trailing_zeros64 v =
  let rec go i =
    if i >= 64 then 64
    else if Int64.logand v (Int64.shift_left 1L i) <> 0L then i
    else go (i + 1)
  in
  go 0

let count_ones64 v =
  let rec go i acc =
    if i >= 64 then acc
    else
      go (i + 1)
        (acc + if Int64.logand v (Int64.shift_left 1L i) <> 0L then 1 else 0)
  in
  go 0 0

(* ---- the interpreter ---- *)

type locals = (string * value ref) list

exception Return_value of value
exception Break_loop
exception Continue_loop

let step env span =
  env.steps <- env.steps + 1;
  if env.steps > 64_000_000 then
    hard span "const evaluation step limit exceeded (64M steps)"

let lookup_local locals name = List.assoc_opt name locals

let rec eval_expr env ~home locals (e : expr) : value =
  step env e.espan;
  match e.edesc with
  | Int_lit (lexeme, _) ->
      if is_u128_lexeme lexeme then
        let (lo, hi) = u128_of_lexeme lexeme in
        VU128 (lo, hi)
      else VInt (int_of_lexeme lexeme)
  | Float_lit (f, _) -> VFloat f
  | String_lit s -> VStr s
  | Bool_lit b -> VBool b
  | Ident name -> (
      match lookup_local locals name with
      | Some r -> !r
      | None -> eval_const_name env ~home e.espan name)
  | Array_lit elems ->
      VArr (Array.of_list (List.map (eval_expr env ~home locals) elems))
  | Array_repeat (v, n) ->
      let n =
        if n >= 0 then n
        else
          (* [[0u8; N]] inside a const-generic const fn: the
             length is the call's const-generic binding, bound
             as a local by [call_const_fn]. *)
          match lookup_local locals "__sla_const_generic_len" with
          | Some r -> Int64.to_int (as_int e.espan !r)
          | None ->
              not_const
                "const-generic array repeat outside const \
                 evaluation with a known length"
      in
      if n > 65536 then
        hard e.espan "const array repeat of %d elements is too large" n;
      let v = eval_expr env ~home locals v in
      VArr (Array.init n (fun _ -> v))
  | Index (target, idx) -> (
      let t = eval_expr env ~home locals target in
      let i = Int64.to_int (as_int idx.espan (eval_expr env ~home locals idx)) in
      match t with
      | VArr a ->
          if i < 0 || i >= Array.length a then
            hard e.espan "const index %d out of bounds (length %d)" i
              (Array.length a);
          a.(i)
      | VStr s ->
          if i < 0 || i >= String.length s then
            hard e.espan "const string index %d out of bounds" i;
          VInt (Int64.of_int (Char.code s.[i]))
      | VTuple vs -> (
          match List.nth_opt vs i with
          | Some v -> v
          | None -> hard e.espan "const tuple index %d out of bounds" i)
      | _ -> not_const "const index of a non-array value")
  | Field (base, fname) -> (
      let b = eval_expr env ~home locals base in
      match b with
      | VStruct (_, fields) -> (
          match List.assoc_opt fname fields with
          | Some v -> v
          | None -> not_const "const field '%s' not present" fname)
      | VArr a -> (
          match int_of_string_opt fname with
          | Some i when i >= 0 && i < Array.length a -> a.(i)
          | _ -> not_const "const field '%s' on an array/tuple value" fname)
      | VTuple vs -> (
          match int_of_string_opt fname with
          | Some i -> (
              match List.nth_opt vs i with
              | Some v -> v
              | None -> hard e.espan "const tuple field %d out of bounds" i)
          | None -> not_const "const field '%s' on a tuple value" fname)
      | _ -> not_const "const field access on a non-aggregate value")
  | Struct_lit (name, fields, update) -> (
      match update with
      | Some _ -> not_const "const struct update (..base) is not modelled"
      | None ->
          if name = "u128" || name = "i128" then
            let lo =
              match List.assoc_opt "lo" fields with
              | Some fe -> as_int fe.espan (eval_expr env ~home locals fe)
              | None -> 0L
            in
            let hi =
              match List.assoc_opt "hi" fields with
              | Some fe -> as_int fe.espan (eval_expr env ~home locals fe)
              | None -> 0L
            in
            VU128 (lo, hi)
          else
            VStruct
              ( name,
                List.map
                  (fun (n, fe) -> (n, eval_expr env ~home locals fe))
                  fields ))
  | Enum_lit (ename, vname, fields) ->
      VStruct
        ( ename ^ "::" ^ vname,
          List.map (fun (n, fe) -> (n, eval_expr env ~home locals fe)) fields )
  | Some_ctor inner ->
      VStruct ("Option::Some", [ ("0", eval_expr env ~home locals inner) ])
  | None_ctor -> VStruct ("Option::None", [])
  | Ok_ctor inner ->
      VStruct ("Result::Ok", [ ("0", eval_expr env ~home locals inner) ])
  | Err_ctor inner ->
      VStruct ("Result::Err", [ ("0", eval_expr env ~home locals inner) ])
  | Unary (Neg, inner) -> (
      match eval_expr env ~home locals inner with
      | VInt v -> VInt (Int64.neg v)
      | VU128 (lo, hi) ->
          let (lo, hi) = u128_neg (lo, hi) in
          VU128 (lo, hi)
      | VFloat f -> VFloat (-.f)
      | _ -> not_const "const negation of a non-numeric value")
  | Unary (Not, inner) -> VBool (not (as_bool e.espan (eval_expr env ~home locals inner)))
  | Unary (Bit_not, inner) -> (
      match eval_expr env ~home locals inner with
      | VInt v -> VInt (Int64.lognot v)
      | VU128 (lo, hi) -> VU128 (Int64.lognot lo, Int64.lognot hi)
      | _ -> not_const "const bitwise-not of a non-integer value")
  | Binary (And, a, b) ->
      if as_bool a.espan (eval_expr env ~home locals a) then
        VBool (as_bool b.espan (eval_expr env ~home locals b))
      else VBool false
  | Binary (Or, a, b) ->
      if as_bool a.espan (eval_expr env ~home locals a) then VBool true
      else VBool (as_bool b.espan (eval_expr env ~home locals b))
  | Binary (op, a, b) -> eval_binary env ~home locals e op a b
  | Cast (inner, ty) -> eval_cast env ~home locals e inner ty
  | Ref inner | Ref_mut inner | Borrow inner | Deref inner ->
      eval_expr env ~home locals inner
  | If_expr (cond, then_b, else_b) ->
      if as_bool cond.espan (eval_expr env ~home locals cond) then
        eval_block env ~home locals then_b
      else (
        match else_b with
        | Some b -> eval_block env ~home locals b
        | None -> VUnit)
  | Call (name, args) -> (
      match name with
      | "panic" ->
          let msg =
            match args with
            | [ a ] -> (
                match eval_expr env ~home locals a with
                | VStr s -> s
                | _ -> "panic in const evaluation")
            | _ -> "panic in const evaluation"
          in
          hard e.espan "const evaluation panicked: %s" msg
      | _ -> (
          match Hashtbl.find_opt env.fns name with
          | Some (f, fhome) ->
              let argv = List.map (eval_expr env ~home locals) args in
              call_const_fn env e.espan f fhome argv ~const_generic_len:None
          | None
            when String.length name > 0
                 && name.[0] >= 'A' && name.[0] <= 'Z' ->
              (* tuple-struct constructor ([Real(x)] in
                 [const fn rl]): the parser leaves it a [Call]
                 for the lowering to rewrite, so const
                 evaluation builds the positional struct value
                 directly *)
              VStruct
                ( name,
                  List.mapi
                    (fun i a ->
                       (string_of_int i, eval_expr env ~home locals a))
                    args )
          | None -> not_const "call to '%s' is not a known const fn" name))
  | Assoc_call (qual, member, args) -> (
      let key = qual ^ "::" ^ member in
      match Hashtbl.find_opt env.fns key with
      | Some (f, fhome) ->
          let argv = List.map (eval_expr env ~home locals) args in
          call_const_fn env e.espan f fhome argv ~const_generic_len:None
      | None -> (
          (* associated const ([crate::packed::MESSAGES]) *)
          match Hashtbl.find_opt env.consts key with
          | Some _ when args = [] -> eval_const_name env ~home e.espan key
          | _ ->
              not_const "call to '%s' is not a known const fn" key))
  | Method_call (recv, mname, args) ->
      eval_method env ~home locals e recv mname args
  | Match_expr _ -> not_const "match in const evaluation is not modelled"
  | _ -> not_const "expression form is not modelled in const evaluation"

and eval_binary env ~home locals (e : expr) op a b : value =
  let va = eval_expr env ~home locals a in
  let vb = eval_expr env ~home locals b in
  match (va, vb) with
  | VFloat x, VFloat y -> (
      match op with
      | Add -> VFloat (x +. y)
      | Sub -> VFloat (x -. y)
      | Mul -> VFloat (x *. y)
      | Div -> VFloat (x /. y)
      | Eq -> VBool (x = y)
      | Ne -> VBool (x <> y)
      | Lt -> VBool (x < y)
      | Le -> VBool (x <= y)
      | Gt -> VBool (x > y)
      | Ge -> VBool (x >= y)
      | _ -> not_const "float operator in const evaluation")
  | VStr x, VStr y -> (
      match op with
      | Add -> VStr (x ^ y)
      | Eq -> VBool (x = y)
      | Ne -> VBool (x <> y)
      | _ -> not_const "string operator in const evaluation")
  | _ when is_u128_value va || is_u128_value vb -> (
      let x = as_u128 va and y = as_u128 vb in
      match op with
      | Add ->
          let (lo, hi) = u128_add x y in
          VU128 (lo, hi)
      | Sub ->
          let (lo, hi) = u128_sub x y in
          VU128 (lo, hi)
      | Mul ->
          let (lo, hi) = u128_mul x y in
          VU128 (lo, hi)
      | Bit_and -> VU128 (Int64.logand (fst x) (fst y), Int64.logand (snd x) (snd y))
      | Bit_or -> VU128 (Int64.logor (fst x) (fst y), Int64.logor (snd x) (snd y))
      | Bit_xor -> VU128 (Int64.logxor (fst x) (fst y), Int64.logxor (snd x) (snd y))
      | Shl ->
          let (lo, hi) = u128_shl x (Int64.to_int (as_int b.espan vb)) in
          VU128 (lo, hi)
      | Shr ->
          let (lo, hi) = u128_shr x (Int64.to_int (as_int b.espan vb)) in
          VU128 (lo, hi)
      | Eq -> VBool (u128_compare x y = 0)
      | Ne -> VBool (u128_compare x y <> 0)
      | Lt -> VBool (u128_compare x y < 0)
      | Le -> VBool (u128_compare x y <= 0)
      | Gt -> VBool (u128_compare x y > 0)
      | Ge -> VBool (u128_compare x y >= 0)
      | Div | Rem ->
          if y = (0L, 0L) then hard e.espan "const division by zero";
          let (q, r) = u128_divmod x y in
          let (lo, hi) = if op = Div then q else r in
          VU128 (lo, hi)
      | And | Or -> not_const "logical operator on u128 in const evaluation")
  | _ ->
      let x = as_int a.espan va and y = as_int b.espan vb in
      (match op with
       | Add -> VInt (Int64.add x y)
       | Sub -> VInt (Int64.sub x y)
       | Mul -> VInt (Int64.mul x y)
       | Div ->
           if y = 0L then hard e.espan "const division by zero";
           VInt (Int64.div x y)
       | Rem ->
           if y = 0L then hard e.espan "const division by zero";
           VInt (Int64.rem x y)
       | Bit_and -> VInt (Int64.logand x y)
       | Bit_or -> VInt (Int64.logor x y)
       | Bit_xor -> VInt (Int64.logxor x y)
       | Shl -> VInt (Int64.shift_left x (Int64.to_int (Int64.logand y 63L)))
       | Shr ->
           VInt (Int64.shift_right_logical x (Int64.to_int (Int64.logand y 63L)))
       | Eq -> VBool (x = y)
       | Ne -> VBool (x <> y)
       | Lt -> VBool (Int64.compare x y < 0)
       | Le -> VBool (Int64.compare x y <= 0)
       | Gt -> VBool (Int64.compare x y > 0)
       | Ge -> VBool (Int64.compare x y >= 0)
       | And | Or -> not_const "logical operator on integers in const evaluation")

and eval_cast env ~home locals (e : expr) inner ty : value =
  let v = eval_expr env ~home locals inner in
  match ty with
  | Struct_ty ("u128" | "i128") ->
      let (lo, hi) = as_u128 v in
      VU128 (lo, hi)
  | Prim t -> (
      let width = Sa_types.prim_type_bits t in
      match v with
      | VFloat f -> VInt (Int64.of_float f)
      | VU128 (lo, _) ->
          if width >= 64 then VInt lo
          else
            VInt
              (Int64.logand lo
                 (Int64.sub (Int64.shift_left 1L width) 1L))
      | _ ->
          let x = as_int inner.espan v in
          if width >= 64 then VInt x
          else begin
            let masked =
              Int64.logand x (Int64.sub (Int64.shift_left 1L width) 1L)
            in
            let signed =
              match t with
              | Sa_types.I8 | Sa_types.I16 | Sa_types.I32 | Sa_types.I64
              | Sa_types.I1 ->
                  true
              | _ -> false
            in
            if signed
               && Int64.logand masked (Int64.shift_left 1L (width - 1)) <> 0L
            then VInt (Int64.logor masked (Int64.shift_left (-1L) width))
            else VInt masked
          end)
  | _ ->
      ignore e;
      not_const "cast target is not modelled in const evaluation"

and eval_method env ~home locals (e : expr) recv mname args : value =
  let rv = eval_expr env ~home locals recv in
  let argv () = List.map (eval_expr env ~home locals) args in
  match (mname, rv) with
  | "as_bytes", VStr s ->
      VArr
        (Array.init (String.length s) (fun i ->
             VInt (Int64.of_int (Char.code s.[i]))))
  | "as_bytes", VArr _ -> rv
  | "as_str", VStr _ -> rv
  | "len", VStr s -> VInt (Int64.of_int (String.length s))
  | "len", VArr a -> VInt (Int64.of_int (Array.length a))
  | "is_empty", VStr s -> VBool (s = "")
  | "is_empty", VArr a -> VBool (Array.length a = 0)
  | "clone", _ | "copy", _ -> rv
  | ( "wrapping_add" | "wrapping_sub" | "wrapping_mul"
    | "wrapping_div" | "wrapping_rem" ), _ -> (
      match argv () with
      | [ arg ] ->
          let op =
            match mname with
            | "wrapping_add" -> Add
            | "wrapping_sub" -> Sub
            | "wrapping_div" -> Div
            | "wrapping_rem" -> Rem
            | _ -> Mul
          in
          (match (rv, arg) with
           | _ when is_u128_value rv || is_u128_value arg ->
               let x = as_u128 rv and y = as_u128 arg in
               let (lo, hi) =
                 match op with
                 | Add -> u128_add x y
                 | Sub -> u128_sub x y
                 | Div | Rem ->
                     if y = (0L, 0L) then
                       hard e.espan "const division by zero";
                     let (q, r) = u128_divmod x y in
                     if op = Div then q else r
                 | _ -> u128_mul x y
               in
               VU128 (lo, hi)
           | _ ->
               let x = as_int e.espan rv and y = as_int e.espan arg in
               VInt
                 (match op with
                  | Add -> Int64.add x y
                  | Sub -> Int64.sub x y
                  | Div ->
                      if y = 0L then
                        hard e.espan "const division by zero";
                      Int64.div x y
                  | Rem ->
                      if y = 0L then
                        hard e.espan "const division by zero";
                      Int64.rem x y
                  | _ -> Int64.mul x y))
      | _ -> not_const "const %s arity" mname)
  | "wrapping_neg", _ -> (
      match rv with
      | VU128 (lo, hi) ->
          let (lo, hi) = u128_neg (lo, hi) in
          VU128 (lo, hi)
      | _ -> VInt (Int64.neg (as_int e.espan rv)))
  | ("wrapping_shl" | "wrapping_shr"), _ -> (
      match argv () with
      | [ arg ] ->
          let n = Int64.to_int (as_int e.espan arg) in
          (match rv with
           | VU128 (lo, hi) ->
               let (lo, hi) =
                 if mname = "wrapping_shl" then u128_shl (lo, hi) n
                 else u128_shr (lo, hi) n
               in
               VU128 (lo, hi)
           | _ ->
               let x = as_int e.espan rv in
               VInt
                 (if mname = "wrapping_shl" then
                    Int64.shift_left x (n land 63)
                  else Int64.shift_right_logical x (n land 63)))
      | _ -> not_const "const %s arity" mname)
  | "leading_zeros", VU128 (lo, hi) ->
      VInt
        (Int64.of_int
           (if hi <> 0L then leading_zeros64 hi
            else 64 + leading_zeros64 lo))
  | "leading_zeros", _ ->
      VInt (Int64.of_int (leading_zeros64 (as_int e.espan rv)))
  | "trailing_zeros", VU128 (lo, hi) ->
      VInt
        (Int64.of_int
           (if lo <> 0L then trailing_zeros64 lo
            else 64 + trailing_zeros64 hi))
  | "trailing_zeros", _ ->
      VInt (Int64.of_int (trailing_zeros64 (as_int e.espan rv)))
  | "count_ones", VU128 (lo, hi) ->
      VInt (Int64.of_int (count_ones64 lo + count_ones64 hi))
  | "count_ones", _ ->
      VInt (Int64.of_int (count_ones64 (as_int e.espan rv)))
  | "to_le_bytes", VU128 (lo, hi) ->
      VArr
        (Array.init 16 (fun i ->
             let w = if i < 8 then lo else hi in
             VInt
               (Int64.logand
                  (Int64.shift_right_logical w ((i land 7) * 8))
                  0xffL)))
  | "to_le_bytes", _ ->
      let x = as_int e.espan rv in
      VArr
        (Array.init 8 (fun i ->
             VInt
               (Int64.logand (Int64.shift_right_logical x (i * 8)) 0xffL)))
  | _ -> not_const "method '%s' is not modelled in const evaluation" mname

and eval_const_name env ~home span name : value =
  let candidates =
    match home with
    | [] -> [ name ]
    | _ ->
        [ String.concat "::" (home @ [ name ]);
          "crate::" ^ String.concat "::" (home @ [ name ]);
          name ]
  in
  let rec find = function
    | [] -> None
    | k :: rest -> (
        match Hashtbl.find_opt env.consts k with
        | Some _ as hit -> Some (k, hit)
        | None -> find rest)
  in
  match find candidates with
  | Some (key, Some (c, chome)) -> (
      match Hashtbl.find_opt env.const_cache key with
      | Some v -> v
      | None ->
          (* placeholder against const cycles *)
          Hashtbl.add env.const_cache key VUnit;
          let v =
            try eval_expr env ~home:chome [] c.cvalue
            with exn ->
              Hashtbl.remove env.const_cache key;
              raise exn
          in
          Hashtbl.replace env.const_cache key v;
          v)
  | _ ->
      ignore span;
      not_const "'%s' is not a known const" name

and call_const_fn env span (f : func_decl) fhome argv ~const_generic_len :
    value =
  if List.length argv <> List.length f.params then
    not_const "const fn '%s' called with %d argument(s), takes %d" f.fname
      (List.length argv) (List.length f.params);
  let locals =
    List.map2 (fun (p : param) v -> (p.pname, ref v)) f.params argv
  in
  let const_generic_len =
    match const_generic_len with
    | Some _ as some -> some
    | None -> env.generic_len
  in
  let locals =
    match const_generic_len with
    | Some n ->
        ("__sla_const_generic_len", ref (VInt (Int64.of_int n)))
        :: List.map
             (fun tp -> (tp, ref (VInt (Int64.of_int n))))
             f.ftparams
        @ locals
    | None -> locals
  in
  ignore span;
  try eval_block env ~home:fhome locals f.body
  with Return_value v -> v

and eval_block env ~home locals (b : block) : value =
  let locals = ref locals in
  List.iter
    (fun (s : stmt) -> locals := eval_stmt env ~home !locals s)
    b.stmts;
  match b.tail with
  | Some t -> eval_expr env ~home !locals t
  | None -> VUnit

and eval_stmt env ~home locals (s : stmt) : locals =
  step env s.sspan;
  match s.sdesc with
  | Let (name, _, value) | Let_const (name, _, value) ->
      let v = eval_expr env ~home locals value in
      (name, ref v) :: locals
  | Place_assign (place, op, value) ->
      let v = eval_expr env ~home locals value in
      let v =
        match op with
        | None -> v
        | Some binop ->
            let cur = eval_expr env ~home locals place in
            (* binary semantics on evaluated values *)
            (match (cur, v) with
             | _ when is_u128_value cur || is_u128_value v ->
                 let x = as_u128 cur and y = as_u128 v in
                 let (lo, hi) =
                   match binop with
                   | Add -> u128_add x y
                   | Sub -> u128_sub x y
                   | Mul -> u128_mul x y
                   | Bit_and ->
                       (Int64.logand (fst x) (fst y), Int64.logand (snd x) (snd y))
                   | Bit_or ->
                       (Int64.logor (fst x) (fst y), Int64.logor (snd x) (snd y))
                   | Bit_xor ->
                       (Int64.logxor (fst x) (fst y), Int64.logxor (snd x) (snd y))
                   | Shl -> u128_shl x (Int64.to_int (as_int s.sspan v))
                   | Shr -> u128_shr x (Int64.to_int (as_int s.sspan v))
                   | _ -> not_const "compound assignment operator in const evaluation"
                 in
                 VU128 (lo, hi)
             | VFloat x, VFloat y ->
                 VFloat
                   (match binop with
                    | Add -> x +. y
                    | Sub -> x -. y
                    | Mul -> x *. y
                    | Div -> x /. y
                    | _ -> not_const "float compound assignment in const evaluation")
             | _ ->
                 let x = as_int s.sspan cur and y = as_int s.sspan v in
                 VInt
                   (match binop with
                    | Add -> Int64.add x y
                    | Sub -> Int64.sub x y
                    | Mul -> Int64.mul x y
                    | Div ->
                        if y = 0L then hard s.sspan "const division by zero";
                        Int64.div x y
                    | Rem ->
                        if y = 0L then hard s.sspan "const division by zero";
                        Int64.rem x y
                    | Bit_and -> Int64.logand x y
                    | Bit_or -> Int64.logor x y
                    | Bit_xor -> Int64.logxor x y
                    | Shl -> Int64.shift_left x (Int64.to_int (Int64.logand y 63L))
                    | Shr ->
                        Int64.shift_right_logical x
                          (Int64.to_int (Int64.logand y 63L))
                    | _ -> not_const "compound assignment operator in const evaluation"))
      in
      assign_place env ~home locals s.sspan place v;
      locals
  | Return value ->
      let v =
        match value with
        | Some e -> eval_expr env ~home locals e
        | None -> VUnit
      in
      raise (Return_value v)
  | Expr_stmt e ->
      ignore (eval_expr env ~home locals e);
      locals
  | Block_stmt b | Arena_block b ->
      ignore (eval_block env ~home locals b);
      locals
  | While (cond, body) ->
      let rec loop () =
        step env s.sspan;
        if as_bool cond.espan (eval_expr env ~home locals cond) then begin
          (try ignore (eval_block env ~home locals body)
           with Continue_loop -> ());
          loop ()
        end
      in
      (try loop () with Break_loop -> ());
      locals
  | For (name, lo_e, hi_e, body) ->
      let lo = as_int lo_e.espan (eval_expr env ~home locals lo_e) in
      let hi = as_int hi_e.espan (eval_expr env ~home locals hi_e) in
      let i = ref lo in
      (try
         while Int64.compare !i hi < 0 do
           step env s.sspan;
           let locals' = (name, ref (VInt !i)) :: locals in
           (try ignore (eval_block env ~home locals' body)
            with Continue_loop -> ());
           i := Int64.add !i 1L
         done
       with Break_loop -> ());
      locals
  | Break -> raise Break_loop
  | Continue -> raise Continue_loop
  | _ -> not_const "statement form is not modelled in const evaluation"

and assign_place env ~home locals span (place : expr) (v : value) : unit =
  match place.edesc with
  | Ident name -> (
      match lookup_local locals name with
      | Some r -> r := v
      | None -> not_const "const assignment to unknown local '%s'" name)
  | Index (target, idx) -> (
      let t = eval_expr env ~home locals target in
      let i = Int64.to_int (as_int idx.espan (eval_expr env ~home locals idx)) in
      match t with
      | VArr a ->
          if i < 0 || i >= Array.length a then
            hard span "const index %d out of bounds (length %d)" i
              (Array.length a);
          a.(i) <- v
      | _ -> not_const "const index assignment to a non-array value")
  | Field (base, fname) -> (
      (* struct field assignment needs the place, not a copy:
         only the tuple/array element form is modelled *)
      match (base.edesc, int_of_string_opt fname) with
      | Ident name, Some i -> (
          match lookup_local locals name with
          | Some r -> (
              match !r with
              | VArr a ->
                  if i < 0 || i >= Array.length a then
                    hard span "const tuple field %d out of bounds" i;
                  a.(i) <- v
              | VTuple vs ->
                  r :=
                    VTuple
                      (List.mapi (fun j x -> if j = i then v else x) vs)
              | _ -> not_const "const field assignment on a non-tuple value")
          | None -> not_const "const assignment to unknown local '%s'" name)
      | _ -> not_const "const struct field assignment is not modelled")
  | Deref inner -> assign_place env ~home locals span inner v
  | _ -> not_const "const assignment target is not modelled"

(* ---- materialisation: value -> literal expression ---- *)

let unsigned_decimal v =
  if v = 0L then "0"
  else begin
    let buf = Buffer.create 20 in
    let rec go x =
      if x <> 0L then begin
        let d = Int64.unsigned_rem x 10L in
        go (Int64.unsigned_div x 10L);
        Buffer.add_char buf (Char.chr (Char.code '0' + Int64.to_int d))
      end
    in
    go v;
    Buffer.contents buf
  end

let prim_suffix = function
  | Sa_types.I8 -> "i8" | Sa_types.I16 -> "i16" | Sa_types.I32 -> "i32"
  | Sa_types.I64 -> "i64" | Sa_types.U8 -> "u8" | Sa_types.U16 -> "u16"
  | Sa_types.U32 -> "u32" | Sa_types.U64 -> "u64" | _ -> "i64"

let is_signed_prim = function
  | Sa_types.I8 | Sa_types.I16 | Sa_types.I32 | Sa_types.I64
  | Sa_types.I1 -> true
  | _ -> false

let rec expr_of_value ?ty span (v : value) : expr =
  let mk edesc = { edesc; espan = span } in
  match v with
  | VInt x -> (
      match ty with
      | Some (Prim t) when is_signed_prim t ->
          if x >= 0L then
            mk (Int_lit (Int64.to_string x, Some t))
          else if x = Int64.min_int then
            mk
              (Unary
                 ( Neg,
                   mk (Int_lit ("9223372036854775808", Some Sa_types.I64)) ))
          else
            mk
              (Unary
                 (Neg, mk (Int_lit (Int64.to_string (Int64.neg x), Some t))))
      | Some (Prim t) ->
          mk (Int_lit (unsigned_decimal x ^ prim_suffix t, Some t))
      | _ ->
          if x >= 0L then mk (Int_lit (Int64.to_string x, None))
          else
            mk (Int_lit (unsigned_decimal x ^ "u64", Some Sa_types.U64)))
  | VU128 (lo, hi) ->
      mk
        (Struct_lit
           ( "u128",
             [ ("lo", expr_of_value ~ty:(Prim Sa_types.U64) span (VInt lo));
               ("hi", expr_of_value ~ty:(Prim Sa_types.U64) span (VInt hi)) ],
             None ))
  | VFloat f -> mk (Float_lit (f, None))
  | VBool b -> mk (Bool_lit b)
  | VStr s -> mk (String_lit s)
  | VArr a ->
      let elem_ty =
        match ty with
        | Some (Array_ty (elem, _)) -> Some elem
        | Some (Slice_ty elem) -> Some elem
        | _ -> None
      in
      mk
        (Array_lit
           (List.map
              (fun ev -> expr_of_value ?ty:elem_ty span ev)
              (Array.to_list a)))
  | VTuple vs ->
      let tys =
        match ty with
        | Some (Generic_ty ("__SlaTuple", tys))
          when List.length tys = List.length vs ->
            List.map (fun t -> Some t) tys
        | _ -> List.map (fun _ -> None) vs
      in
      mk
        (Array_lit
           (List.map2 (fun t ev -> expr_of_value ?ty:t span ev) tys vs))
  | VStruct (name, fields) ->
      mk
        (Struct_lit
           (name, List.map (fun (n, fv) -> (n, expr_of_value span fv)) fields, None))
  | VUnit -> mk (Bool_lit true)

(* Whether an expression mentions a call to a known const fn
   (so a const declaration over it must evaluate or fail
   loudly, never fall back to a runtime call of a function
   whose body may not lower). *)
let rec mentions_const_fn env (e : expr) : bool =
  match e.edesc with
  | Call (name, args) ->
      Hashtbl.mem env.fns name || List.exists (mentions_const_fn env) args
  | Assoc_call (qual, member, args) ->
      Hashtbl.mem env.fns (qual ^ "::" ^ member)
      || List.exists (mentions_const_fn env) args
  | Binary (_, a, b) -> mentions_const_fn env a || mentions_const_fn env b
  | Unary (_, a) | Cast (a, _) | Ref a | Ref_mut a | Borrow a | Deref a
  | Try a | Some_ctor a | Ok_ctor a | Err_ctor a | Await a ->
      mentions_const_fn env a
  | Index (a, b) -> mentions_const_fn env a || mentions_const_fn env b
  | Field (a, _) -> mentions_const_fn env a
  | Method_call (r, _, args) ->
      mentions_const_fn env r || List.exists (mentions_const_fn env) args
  | Array_lit elems -> List.exists (mentions_const_fn env) elems
  | Array_repeat (a, _) -> mentions_const_fn env a
  | Struct_lit (_, fields, update) ->
      List.exists (fun (_, fe) -> mentions_const_fn env fe) fields
      || (match update with
          | Some u -> mentions_const_fn env u
          | None -> false)
  | Enum_lit (_, _, fields) ->
      List.exists (fun (_, fe) -> mentions_const_fn env fe) fields
  | If_expr (c, t, el) ->
      mentions_const_fn env c || mentions_const_fn_block env t
      || (match el with
          | Some b -> mentions_const_fn_block env b
          | None -> false)
  | _ -> false

and mentions_const_fn_block env (b : block) : bool =
  List.exists
    (fun (s : stmt) ->
       match s.sdesc with
       | Let (_, _, v) | Let_const (_, _, v) -> mentions_const_fn env v
       | Place_assign (p, _, v) ->
           mentions_const_fn env p || mentions_const_fn env v
       | Return (Some v) | Expr_stmt v | Defer v -> mentions_const_fn env v
       | While (c, body) -> mentions_const_fn env c || mentions_const_fn_block env body
       | Block_stmt body | Arena_block body -> mentions_const_fn_block env body
       | _ -> false)
    b.stmts
  || (match b.tail with
      | Some t -> mentions_const_fn env t
      | None -> false)
