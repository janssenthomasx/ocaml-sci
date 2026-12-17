(* SLA -> SA text lowering for the unit-5 subset.

   The emitted SA is deliberately plain: scalar registers only, one
   instruction per line, explicit labels, [trunc] wraps for sub-64
   bit integer widths.  Unit 2 added string literals (lowered to
   [@const utf8] blobs), the [println] builtin (lowered to the
   [sa_print_bytes] extern surface) and the [str_eq] builtin
   (lowered to a byte-compare helper).  Unit 3 adds [while]/[for]
   loops with [break]/[continue]: loop-carried variables are
   pinned to a single SA slot so back edges read current values,
   and the [for] counter lives in its own slot with the loop
   variable bound as a per-iteration copy, matching the referee
   codegen.  Unit 4 resolves [@import] paths against the referee
   stdlib surfaces the subset implements ([sa_std/fmt.sai],
   [sa_std/io/print.sai], [sa_std/string.sa]; any other path is a
   loud error naming it) and adds format [println]: a string
   literal format with [{}] placeholders ([{{]/[}}] escapes) over
   integer/bool/string arguments, lowered to generated
   digit-printing helpers on the [sa_print_bytes] surface;
   [format(...)] is accepted only as [println]'s argument.
   String values exist only as literals or let-bound literals
   with compile-time-known length; string parameters, string
   returns, concatenation, indexing and computed strings stay
   loudly rejected.  The result is fed through the existing ocaml-sci
   Flattener + Referee, so every lowered program is verified by
   the same checker that verifies hand-written SA. *)

open Sla_ast

type operand = Reg of string | Imm of string

let operand_text = function Reg r -> r | Imm s -> s

type ctx = {
  sigs : (string, func_decl) Hashtbl.t;
  out : Buffer.t;
  mutable reg_counter : int;
  mutable label_counter : int;
  mutable cur_ret : Sa_types.prim_type;
  mutable cur_fname : string;
  mutable diverged : bool;
  (* string literal content -> const name (without [&]) *)
  consts : (string, string) Hashtbl.t;
  mutable const_order : string list;
  (* ptr operand text ([&SLA_STR_n]) -> (byte length, content) *)
  str_info : (string, int * string) Hashtbl.t;
  (* string ptr operand text -> length operand text (immediate
     digits for literal strings, a register for string-valued
     [if] expressions whose length is chosen at run time) *)
  str_lens : (string, string) Hashtbl.t;
  (* string ptr operand text -> maximum byte length (buffer size
     for string-valued [if] expressions) *)
  str_maxlen : (string, int) Hashtbl.t;
  mutable need_print_extern : bool;
  mutable need_str_eq_helper : bool;
  mutable need_print_i64 : bool;
  mutable need_print_u64 : bool;
  mutable need_print_bool : bool;
  (* innermost first: (break label, continue label) *)
  mutable loops : (string * string) list;
}

let emit ctx line =
  if not ctx.diverged then begin
    Buffer.add_string ctx.out "    ";
    Buffer.add_string ctx.out line;
    Buffer.add_char ctx.out '\n'
  end

let emit_terminator ctx line =
  emit ctx line;
  ctx.diverged <- true

let emit_label ctx label =
  Buffer.add_string ctx.out label;
  Buffer.add_string ctx.out ":\n";
  ctx.diverged <- false

let fresh_reg ctx =
  ctx.reg_counter <- ctx.reg_counter + 1;
  Printf.sprintf "sla_t%d" ctx.reg_counter

let fresh_label ctx tag =
  ctx.label_counter <- ctx.label_counter + 1;
  Printf.sprintf "L_SLA_%s_%d" tag ctx.label_counter

let err span msg = Sla_error.error span msg

let is_integer_ty = function
  | Sa_types.I8 | Sa_types.I16 | Sa_types.I32 | Sa_types.I64
  | Sa_types.U8 | Sa_types.U16 | Sa_types.U32 | Sa_types.U64 -> true
  | _ -> false

let is_signed_ty = function
  | Sa_types.I8 | Sa_types.I16 | Sa_types.I32 | Sa_types.I64 -> true
  | _ -> false

let prim_name = Sa_types.prim_type_name

let ty_name = function
  | Prim t -> prim_name t
  | Array_ty (elem, n) -> Printf.sprintf "[%s; %d]" (prim_name elem) n

let check_lowerable_ty span ty =
  if not (is_integer_ty ty || ty = Sa_types.I1 || ty = Sa_types.Void) then
    err span
      (Printf.sprintf
         "type '%s' is not in the sla unit 5 subset (integer/bool/void \
          parameters and returns; strings only as literals or let-bound \
          values)"
         (prim_name ty))

(* Array element types in this subset: integers and bool.  Float
   and string elements stay loudly rejected. *)
let check_array_elem span elem =
  if not (is_integer_ty elem || elem = Sa_types.I1) then
    err span
      (Printf.sprintf
         "arrays of '%s' are not in the sla unit 5 subset (integer/bool \
          elements only)"
         (prim_name elem))

let elem_stride elem =
  match elem with
  | Sa_types.I1 | Sa_types.I8 | Sa_types.U8 -> 1
  | Sa_types.I16 | Sa_types.U16 -> 2
  | Sa_types.I32 | Sa_types.U32 -> 4
  | _ -> 8

(* Register (or reuse) an [@const utf8] blob for [content] and
   return its ptr operand text ([&SLA_STR_n]). *)
let string_const ctx content =
  match Hashtbl.find_opt ctx.consts content with
  | Some name -> "&" ^ name
  | None ->
      let name =
        Printf.sprintf "SLA_STR_%d" (Hashtbl.length ctx.consts + 1)
      in
      Hashtbl.add ctx.consts content name;
      ctx.const_order <- name :: ctx.const_order;
      Hashtbl.replace ctx.str_info ("&" ^ name)
        (String.length content, content);
      Hashtbl.replace ctx.str_lens ("&" ^ name)
        (string_of_int (String.length content));
      Hashtbl.replace ctx.str_maxlen ("&" ^ name) (String.length content);
      "&" ^ name

(* Call-argument text for a string ptr operand at a [&ptr]
   parameter: [&SLA_STR_n] consts already carry the borrow
   prefix; register buffers need it added (SA call-site
   prefixes must match the signature exactly). *)
let borrow_text text =
  if String.length text > 0 && text.[0] = '&' then text else "&" ^ text

let escape_utf8 content =
  let b = Buffer.create (String.length content + 8) in
  String.iter
    (fun c ->
       match c with
       | '"' -> Buffer.add_string b "\\\""
       | '\\' -> Buffer.add_string b "\\\\"
       | '\n' -> Buffer.add_string b "\\n"
       | '\t' -> Buffer.add_string b "\\t"
       | '\r' -> Buffer.add_string b "\\r"
       | c when Char.code c < 0x20 || Char.code c = 0x7f ->
           Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c))
       | c -> Buffer.add_char b c)
    content;
  Buffer.contents b

(* Parse an integer lexeme into (rendered immediate text, fits) for
   [ty].  [neg] folds a unary minus into the literal so that
   [-2147483648] is accepted for i32. *)
let int_operand span lexeme suffix_ty ty ~neg =
  let clean =
    let b = Buffer.create (String.length lexeme) in
    String.iter (fun c -> if c <> '_' then Buffer.add_char b c) lexeme;
    Buffer.contents b
  in
  let strip_suffix s =
    match suffix_ty with
    | None -> s
    | Some _ ->
        let suffixes = [ "isize"; "usize"; "i16"; "i32"; "i64"; "u16";
                         "u32"; "u64"; "i8"; "u8" ] in
        let rec go = function
          | [] -> s
          | suf :: rest ->
              let m = String.length suf and n = String.length s in
              if n > m && String.sub s (n - m) m = suf then
                String.sub s 0 (n - m)
              else go rest
        in
        go suffixes
  in
  let digits = strip_suffix clean in
  let is_hex =
    String.length digits > 2 && digits.[0] = '0'
    && (digits.[1] = 'x' || digits.[1] = 'X')
  in
  let magnitude_ok =
    if is_hex then begin
      let hexpart = String.sub digits 2 (String.length digits - 2) in
      let trimmed =
        let rec drop i =
          if i < String.length hexpart && hexpart.[i] = '0' then drop (i + 1)
          else String.sub hexpart i (String.length hexpart - i)
        in
        drop 0
      in
      String.length trimmed <= 16
    end else begin
      let trimmed =
        let rec drop i =
          if i < String.length digits && digits.[i] = '0' then drop (i + 1)
          else String.sub digits i (String.length digits - i)
        in
        drop 0
      in
      let max_u64 = "18446744073709551615" in
      String.length trimmed < String.length max_u64
      || (String.length trimmed = String.length max_u64 && trimmed <= max_u64)
    end
  in
  if not magnitude_ok then
    err span (Printf.sprintf "integer literal '%s' is out of range" lexeme);
  (* Magnitude modulo 2^64, for range checks against [ty]. *)
  let bits =
    if is_hex then begin
      let acc = ref 0L in
      String.iter
        (fun c ->
           let d =
             if c >= '0' && c <= '9' then Char.code c - Char.code '0'
             else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
             else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
             else -1
           in
           if d >= 0 then
             acc := Int64.add (Int64.mul !acc 16L) (Int64.of_int d))
        (String.sub digits 2 (String.length digits - 2));
      !acc
    end else begin
      let acc = ref 0L in
      String.iter
        (fun c ->
           if c >= '0' && c <= '9' then
             acc := Int64.add (Int64.mul !acc 10L)
                      (Int64.of_int (Char.code c - Char.code '0')))
        digits;
      !acc
    end
  in
  let width = Sa_types.prim_type_bits ty in
  let fits =
    if is_signed_ty ty then begin
      if neg then
        (* magnitude <= 2^(width-1) *)
        let limit = Int64.shift_left 1L (width - 1) in
        Int64.unsigned_compare bits limit <= 0
      else
        let limit = Int64.sub (Int64.shift_left 1L (width - 1)) 1L in
        Int64.unsigned_compare bits limit <= 0
    end else if neg then bits = 0L
    else if width >= 64 then true
    else
      let limit = Int64.sub (Int64.shift_left 1L width) 1L in
      Int64.unsigned_compare bits limit <= 0
  in
  if not fits then
    err span
      (Printf.sprintf "integer literal '%s' does not fit in %s" lexeme
         (prim_name ty));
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
  in
  let rendered =
    if neg then Int64.to_string (Int64.neg bits)
    else if is_signed_ty ty then Int64.to_string bits
    else unsigned_decimal bits
  in
  Imm rendered

let wrap ctx span operand ty =
  match ty with
  | Sa_types.I8 | Sa_types.I16 | Sa_types.I32
  | Sa_types.U8 | Sa_types.U16 | Sa_types.U32 ->
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = trunc %s as %s" r (operand_text operand)
           (prim_name ty));
      Reg r
  | Sa_types.I64 | Sa_types.U64 | Sa_types.I1 -> operand
  | _ ->
      err span
        (Printf.sprintf "cannot wrap a value of type '%s'" (prim_name ty))

let ensure_reg ctx operand ty =
  match operand with
  | Reg _ -> operand
  | Imm s ->
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = %s as %s" r s (prim_name ty));
      Reg r

(* Copy a register operand through a value-preserving op so the
   destination slot owns a fresh SA object.  A plain [dst = src]
   copy aliases the source register's object in the Referee's
   state model; two loop-carried slots initialised from the same
   source register then conflict at the back-edge merge
   (UseAfterMove, referee demos 429/432).  Op results are fresh
   objects, so routing copies through [add]/[eq] keeps every
   slot independent. *)
let copy_operand ctx span operand ty =
  match operand with
  | Imm _ -> operand
  | Reg r ->
      let t = fresh_reg ctx in
      (match ty with
       | Sa_types.I1 -> emit ctx (Printf.sprintf "%s = eq %s, 1" t r)
       | _ -> emit ctx (Printf.sprintf "%s = add %s, 0" t r));
      wrap ctx span (Reg t) ty

(* Convert an integer operand to another integer type (the
   referee checker coerces integer widths in assignment, return,
   argument and binary positions; bool is never coerced).
   Narrowing truncates; widening sign- or zero-extends by the
   source signedness. *)
let convert ctx span (opnd : operand) from_ty to_ty =
  if from_ty = to_ty then opnd
  else if is_integer_ty from_ty && is_integer_ty to_ty then begin
    let wf = Sa_types.prim_type_bits from_ty in
    let wt = Sa_types.prim_type_bits to_ty in
    if wt < wf then wrap ctx span opnd to_ty
    else if wt = wf then wrap ctx span opnd to_ty
    else begin
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s as %s" r
           (if is_signed_ty from_ty then "sext" else "zext")
           (operand_text opnd) (prim_name to_ty));
      Reg r
    end
  end else opnd

(* Coerce an operand to an expected primitive type at a scalar
   position (assignment, return, argument, branch tail, array
   element): integer-to-integer converts, anything else must
   already match. *)
let coerce ctx span (opnd : operand) from_ty to_ty =
  match (from_ty, to_ty) with
  | Prim pf, Prim pt ->
      if pf = pt then opnd
      else if is_integer_ty pf && is_integer_ty pt then
        convert ctx span opnd pf pt
      else
        err span
          (Printf.sprintf "type mismatch: %s where %s was expected"
             (prim_name pf) (prim_name pt))
  | _ ->
      err span
        (Printf.sprintf "type mismatch: %s where %s was expected"
           (ty_name from_ty) (ty_name to_ty))

(* Common integer type for a binary operation: the wider width
   wins; on a tie the signed type wins. *)
let promote_ty a b =
  let wa = Sa_types.prim_type_bits a and wb = Sa_types.prim_type_bits b in
  if wa > wb then a
  else if wb > wa then b
  else if is_signed_ty a then a
  else b

(* (name, (register, type, pinned)).  A pinned binding keeps one
   SA slot across assignments; loop-carried variables and [for]
   variables are pinned so loop back edges observe current values
   (SA registers are mutable slots, as the referee codegen's
   assigned-binding collection assumes). *)
type env = (string * (string * ty * bool)) list

let lookup_env span env name =
  match List.assoc_opt name env with
  | Some v -> v
  | None -> err span (Printf.sprintf "undefined variable '%s'" name)

let rec static_ty ctx env (e : expr) : ty option =
  match e.edesc with
  | Int_lit (_, suf) -> Option.map (fun t -> Prim t) suf
  | Float_lit _ -> Some (Prim Sa_types.F64)
  | String_lit _ -> Some (Prim Sa_types.Ptr)
  | Bool_lit _ -> Some (Prim Sa_types.I1)
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (_, ty, _) -> Some ty
       | None -> None)
  | Call ("str_eq", _) -> Some (Prim Sa_types.I1)
  | Call ("println", _) -> Some (Prim Sa_types.Void)
  | Call ("format", _) -> Some (Prim Sa_types.Ptr)
  | Call ("len", _) -> Some (Prim Sa_types.I32)
  | Call (name, _) ->
      (match Hashtbl.find_opt ctx.sigs name with
       | Some f -> Some f.ret_ty
       | None -> None)
  | Binary (op, a, b) ->
      (match op with
       | Eq | Ne | Lt | Le | Gt | Ge | And | Or -> Some (Prim Sa_types.I1)
       | _ ->
           (match static_ty ctx env a with
            | Some _ as t -> t
            | None -> static_ty ctx env b))
  | Unary (Not, _) -> Some (Prim Sa_types.I1)
  | Unary (_, e') -> static_ty ctx env e'
  | If_expr (_, then_b, else_b) ->
      (match then_b.tail with
       | Some t -> static_ty ctx env t
       | None ->
           (match else_b with
            | Some b ->
                (match b.tail with
                 | Some t -> static_ty ctx env t
                 | None -> None)
            | None -> None))
  | Array_lit elems ->
      (match elems with
       | [] -> None
       | first :: _ ->
           (match static_ty ctx env first with
            | Some (Prim elem) -> Some (Array_ty (elem, List.length elems))
            | None ->
                (match first.edesc with
                 | Int_lit _ -> Some (Array_ty (Sa_types.I64, List.length elems))
                 | _ -> None)
            | _ -> None))
  | Array_repeat (v, n) ->
      (match static_ty ctx env v with
       | Some (Prim elem) -> Some (Array_ty (elem, n))
       | None ->
           (match v.edesc with
            | Int_lit _ -> Some (Array_ty (Sa_types.I64, n))
            | _ -> None)
       | _ -> None)
  | Index (target, _) ->
      (match static_ty ctx env target with
       | Some (Array_ty (elem, _)) -> Some (Prim elem)
       | _ -> None)

(* The primitive type an integer literal should take: its suffix,
   else the expected primitive, else [i32] (the frontend scalar
   default; array literals pass their element type explicitly). *)
let int_lit_prim expected suf =
  match (suf, expected) with
  | Some t, _ -> t
  | None, Some (Prim t) -> t
  | None, _ -> Sa_types.I32

let rec lower_expr ctx env ~expected (e : expr) : operand * ty =
  match e.edesc with
  | Int_lit (lexeme, suf) ->
      let ty = int_lit_prim expected suf in
      check_lowerable_ty e.espan ty;
      if not (is_integer_ty ty) then
        err e.espan "integer literal used where a non-integer was expected";
      (int_operand e.espan lexeme suf ty ~neg:false, Prim ty)
  | Float_lit _ ->
      err e.espan "float literals are not in the sla unit 5 subset"
  | String_lit s -> (Imm (string_const ctx s), Prim Sa_types.Ptr)
  | Bool_lit b -> (Imm (if b then "1" else "0"), Prim Sa_types.I1)
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env e.espan env name in
      (match ty with
       | Prim Sa_types.Ptr -> (Imm reg, ty)
       | _ -> (Reg reg, ty))
  | Array_lit elems -> lower_array_lit ctx env ~expected e elems
  | Array_repeat (v, n) ->
      lower_array_lit ctx env ~expected e (List.init n (fun _ -> v))
  | Index (target, idx) -> lower_index_read ctx env e target idx
  | Call (name, args) -> lower_call ctx env ~expected e name args
  | Binary (op, a, b) -> lower_binary ctx env ~expected e op a b
  | Unary (Neg, inner) ->
      (match inner.edesc with
       | Int_lit (lexeme, suf) ->
           let ty = int_lit_prim expected suf in
           if not (is_signed_ty ty) then
             err e.espan "unary '-' on an unsigned literal";
           (int_operand e.espan lexeme suf ty ~neg:true, Prim ty)
       | _ ->
           let (opnd, ty) = lower_expr ctx env ~expected inner in
           let ty =
             match ty with
             | Prim t when is_integer_ty t -> t
             | _ -> err e.espan "unary '-' requires an integer operand"
           in
           let r = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = neg %s" r (operand_text opnd));
           (wrap ctx e.espan (Reg r) ty, Prim ty))
  | Unary (Not, inner) ->
      let (opnd, ty) = lower_expr ctx env ~expected:None inner in
      (match ty with
       | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
       | _ -> err e.espan "unary '!' requires a bool or integer operand");
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, 0" r (operand_text opnd));
      (Reg r, Prim Sa_types.I1)
  | Unary (Bit_not, inner) ->
      let (opnd, ty) = lower_expr ctx env ~expected inner in
      let ty =
        match ty with
        | Prim t when is_integer_ty t -> t
        | _ -> err e.espan "bitwise not requires an integer operand"
      in
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = not %s" r (operand_text opnd));
      (wrap ctx e.espan (Reg r) ty, Prim ty)
  | If_expr (cond, then_b, else_b) ->
      lower_if ctx env ~expected e cond then_b else_b

(* Resolve a string-typed expression to (ptr operand text, length
   operand text).  Literal and let-bound literal strings have a
   compile-time length (immediate text); a string-valued [if]
   expression lowers to a ptr/len slot pair chosen at run time.
   Anything else is a loud error. *)
and string_operand ctx env (e : expr) : string * string =
  match e.edesc with
  | String_lit s ->
      let t = string_const ctx s in
      (t, string_of_int (String.length s))
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env e.espan env name in
      if ty <> Prim Sa_types.Ptr then
        err e.espan
          (Printf.sprintf
             "expected a string, but '%s' has type %s" name (ty_name ty));
      (match Hashtbl.find_opt ctx.str_lens reg with
       | Some len_text -> (reg, len_text)
       | None ->
           err e.espan
             (Printf.sprintf
                "string variable '%s' has no known literal length in sla \
                 unit 5" name))
  | If_expr _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:(Some (Prim Sa_types.Ptr)) e in
      if ty <> Prim Sa_types.Ptr then
        err e.espan "expected a string-valued if expression";
      let text = operand_text opnd in
      (match Hashtbl.find_opt ctx.str_lens text with
       | Some len_text -> (text, len_text)
       | None ->
           err e.espan "string-valued if expression lost its length slot")
  | Call ("format", _) ->
      err e.espan
        "format(...) as a value is not in the sla unit 5 subset \
         (computed strings are a later unit; use format(...) directly \
         as println's argument)"
  | _ ->
      err e.espan
        "expected a string literal or string variable in sla unit 5 \
         (string concatenation and computed strings are not in the subset)"

(* ---- fixed arrays (unit 5) ----

   An array value is a [stack_alloc] home pointer plus a
   compile-time (element type, length).  Elements live at
   [home + i * stride] with the element's own width as stride
   (the referee's [i32; 5] stride defect, POTENTIAL_ISSUES #1,
   is referee-side; this frontend stores and loads at the
   element width, so [i32; N] behaves as the referee corpus
   asserts).  Array parameters are SA [ptr] parameters pointing
   at the caller's home: referee semantics make them
   caller-visible mutable references (demo 127_arr_swap).
   Whole-array [let]/assignment copies element-wise into a
   fresh (or the existing) home: value semantics for locals.
   Index reads are bounds-checked with [ult]: an out-of-bounds
   read yields 0 (demo 137_oob_zero); an out-of-bounds write
   panics with code 87 (the referee index-assign path's code).
   Array [==]/[!=] is home-pointer identity (demo
   167_arr_identity). *)

and array_home ctx elem n =
  let home = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = stack_alloc %d" home (max 1 (n * elem_stride elem)));
  home

and store_elem ctx span home elem i (opnd : operand) =
  let v = wrap ctx span opnd elem in
  emit ctx
    (Printf.sprintf "store %s+%d, %s as %s" home (i * elem_stride elem)
       (operand_text v) (prim_name elem))

and load_elem ctx home elem i =
  let r = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = load %s+%d as %s" r home (i * elem_stride elem)
       (prim_name elem));
  r

(* Copy [n] elements from [src] home to [dst] home. *)
and array_copy ctx span dst src elem n =
  for i = 0 to n - 1 do
    let r = load_elem ctx src elem i in
    store_elem ctx span dst elem i (Reg r)
  done

(* Element type for an array literal: the expected array type
   wins; otherwise infer from the elements (integer literals
   infer [int]/i64, matching the referee's [[3, 1, 4, 1, 5] :
   [int; 5]] inference). *)
and array_lit_elem ctx env ~expected (e : expr) elems =
  match expected with
  | Some (Array_ty (elem, m)) ->
      if m <> List.length elems then
        err e.espan
          (Printf.sprintf
             "array literal has %d element(s) but the expected type is %s"
             (List.length elems) (ty_name (Array_ty (elem, m))));
      check_array_elem e.espan elem;
      elem
  | _ ->
      (match elems with
       | [] ->
           err e.espan
             "cannot infer the element type of an empty array literal \
              in sla unit 5 (annotate it, e.g. let a: [int; 0] = [];)"
       | first :: _ ->
           (match static_ty ctx env first with
            | Some (Prim elem) ->
                check_array_elem e.espan elem;
                elem
            | Some (Array_ty _) ->
                err e.espan
                  "nested arrays are not in the sla unit 5 subset"
            | None ->
                (match first.edesc with
                 | Int_lit _ -> Sa_types.I64
                 | Array_lit _ | Array_repeat _ ->
                     err e.espan
                       "nested arrays are not in the sla unit 5 subset"
                 | _ ->
                     err e.espan
                       "cannot infer the array element type in sla \
                        unit 5 (annotate the binding)")))

and lower_array_lit ctx env ~expected (e : expr) elems : operand * ty =
  let elem = array_lit_elem ctx env ~expected e elems in
  let n = List.length elems in
  let home = array_home ctx elem n in
  List.iteri
    (fun i el ->
       let (opnd, ty) = lower_expr ctx env ~expected:(Some (Prim elem)) el in
       let opnd =
         match ty with
         | Prim pf when is_integer_ty pf && is_integer_ty elem ->
             convert ctx el.espan opnd pf elem
         | Prim pf when pf = elem -> opnd
         | _ ->
             err el.espan
               (Printf.sprintf
                  "array element has type %s, expected %s" (ty_name ty)
                  (prim_name elem))
       in
       store_elem ctx el.espan home elem i opnd)
    elems;
  (Reg home, Array_ty (elem, n))

(* Lower an array-valued expression to its home register. *)
and lower_array_value ctx env (e : expr) : string * Sa_types.prim_type * int =
  match e.edesc with
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env e.espan env name in
      (match ty with
       | Array_ty (elem, n) -> (reg, elem, n)
       | _ ->
           err e.espan
             (Printf.sprintf
                "'%s' has type %s, not an array" name (ty_name ty)))
  | Array_lit _ | Array_repeat _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (match ty with
       | Array_ty (elem, n) -> (operand_text opnd, elem, n)
       | _ -> err e.espan "internal: array literal did not lower to an array")
  | If_expr _ ->
      let (opnd, ty) = lower_expr ctx env ~expected:None e in
      (match ty with
       | Array_ty (elem, n) -> (operand_text opnd, elem, n)
       | _ ->
           err e.espan
             "this if expression does not produce an array in sla unit 5")
  | Index _ ->
      err e.espan "nested arrays are not in the sla unit 5 subset"
  | _ ->
      err e.espan
        "only array variables, array literals and array-valued if \
         expressions can be indexed or passed as arrays in sla unit 5 \
         (array return values are a later unit)"

(* Bounds-checked element address: emits the [ult] check and
   branches to [l_hit] (in bounds, element pointer in the
   returned register) or [l_miss].  The caller emits both
   labels' bodies. *)
and index_addr ctx env (_e : expr) home elem n idx =
  let (oix, tix) = lower_expr ctx env ~expected:(Some (Prim Sa_types.I64)) idx in
  (match tix with
   | Prim t when is_integer_ty t -> ()
   | _ -> err idx.espan "array index must be an integer");
  let ix =
    match tix with
    | Prim t -> ensure_reg ctx (convert ctx idx.espan oix t Sa_types.I64) Sa_types.I64
    | _ -> ensure_reg ctx oix Sa_types.I64
  in
  let inb = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ult %s, %d" inb (operand_text ix) n);
  let l_hit = fresh_label ctx "IDX_HIT" in
  let l_miss = fresh_label ctx "IDX_MISS" in
  emit_terminator ctx
    (Printf.sprintf "br %s -> %s, %s" inb l_hit l_miss);
  emit_label ctx l_hit;
  let off = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = mul %s, %d" off (operand_text ix)
       (elem_stride elem));
  let ptr = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = ptr_add %s, %s" ptr home off);
  (ptr, l_miss)

and lower_index_read ctx env (e : expr) target idx : operand * ty =
  let (home, elem, n) = lower_array_value ctx env target in
  let result = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as %s" result (prim_name elem));
  let (ptr, l_miss) = index_addr ctx env e home elem n idx in
  let v = fresh_reg ctx in
  emit ctx
    (Printf.sprintf "%s = load %s+0 as %s" v ptr (prim_name elem));
  let cv = copy_operand ctx e.espan (Reg v) elem in
  emit ctx (Printf.sprintf "%s = %s" result (operand_text cv));
  let l_end = fresh_label ctx "IDX_END" in
  emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  emit_label ctx l_miss;
  (* Out-of-bounds read yields 0 (referee demo 137_oob_zero):
     the result slot already holds 0. *)
  emit_label ctx l_end;
  (Reg result, Prim elem)

(* Format-string pieces for unit-4 [println]: literal text and
   [{}] holes.  [{{] and [}}] are literal-brace escapes (referee
   fmt surface); any other placeholder shape is a loud error. *)
and parse_format span (fmt : string) =
  let n = String.length fmt in
  let pieces = ref [] in
  let text = Buffer.create 16 in
  let flush () =
    if Buffer.length text > 0 then begin
      pieces := `Text (Buffer.contents text) :: !pieces;
      Buffer.clear text
    end
  in
  let rec go i =
    if i < n then begin
      match fmt.[i] with
      | '{' ->
          if i + 1 < n && fmt.[i + 1] = '{' then begin
            Buffer.add_char text '{';
            go (i + 2)
          end else if i + 1 < n && fmt.[i + 1] = '}' then begin
            flush ();
            pieces := `Hole :: !pieces;
            go (i + 2)
          end else begin
            let j = ref (i + 1) in
            while !j < n && fmt.[!j] <> '}' do incr j done;
            if !j < n then
              err span
                (Printf.sprintf
                   "format placeholder '%s' is not in the sla unit 5 \
                    subset (only {} placeholders)"
                   (String.sub fmt i (!j - i + 1)))
            else
              err span
                "unterminated '{' in format string (write {{ for a \
                 literal brace)"
          end
      | '}' ->
          if i + 1 < n && fmt.[i + 1] = '}' then begin
            Buffer.add_char text '}';
            go (i + 2)
          end else
            err span
              "unmatched '}' in format string (write }} for a literal \
               brace)"
      | c -> Buffer.add_char text c; go (i + 1)
    end
  in
  go 0;
  flush ();
  List.rev !pieces

(* Lower one format [println] body (without the trailing newline):
   arguments are evaluated first (referee order), then the pieces
   are printed left to right.  Integer arguments print in decimal
   via generated helpers; bools print as [true]/[false]; string
   arguments print their bytes. *)
and lower_format_print ctx env span (fmt : string) (args : expr list) =
  let pieces = parse_format span fmt in
  let holes =
    List.fold_left
      (fun acc p -> match p with `Hole -> acc + 1 | `Text _ -> acc)
      0 pieces
  in
  if holes <> List.length args then
    err span
      (Printf.sprintf
         "format string has %d {} placeholder(s) but %d argument(s) \
          were given"
         holes (List.length args));
  ctx.need_print_extern <- true;
  let lower_fmt_arg (a : expr) =
    match static_ty ctx env a with
    | Some (Prim Sa_types.Ptr) ->
        let (t, l) = string_operand ctx env a in
        `Str (t, l)
    | Some (Array_ty _) ->
        err a.espan
          "arrays cannot be printed with {} in sla unit 5 \
           (print elements or len(a))"
    | _ ->
        let (opnd, ty) = lower_expr ctx env ~expected:None a in
        (match ty with
         | Prim Sa_types.I1 ->
             ctx.need_print_bool <- true;
             `Bool opnd
         | Prim t when is_integer_ty t ->
             if is_signed_ty t then begin
               ctx.need_print_i64 <- true;
               `I64 (opnd, t)
             end else begin
               ctx.need_print_u64 <- true;
               `U64 (opnd, t)
             end
         | Prim Sa_types.F64 ->
             err a.espan
               "float values in format println are not in the sla \
                unit 5 subset"
         | _ ->
             err a.espan
               (Printf.sprintf
                  "a value of type %s cannot be printed with {} in \
                   sla unit 5"
                  (ty_name ty)))
  in
  let lowered = List.map lower_fmt_arg args in
  let queue = ref lowered in
  let next_arg () =
    match !queue with
    | a :: rest -> queue := rest; a
    | [] -> err span "internal: format argument queue underflow"
  in
  List.iter
    (fun piece ->
       match piece with
       | `Text s ->
           let t = string_const ctx s in
           emit ctx
             (Printf.sprintf "call @sa_print_bytes(%s, %d)" t
                (String.length s))
       | `Hole ->
           (match next_arg () with
            | `Str (t, l) ->
                emit ctx
                  (Printf.sprintf "call @sa_print_bytes(%s, %s)"
                     (borrow_text t) l)
            | `Bool opnd ->
                emit ctx
                  (Printf.sprintf "call @__sla_print_bool(%s)"
                     (operand_text opnd))
            | `I64 (opnd, t) ->
                let v =
                  if t = Sa_types.I64 then opnd
                  else begin
                    let r = fresh_reg ctx in
                    emit ctx
                      (Printf.sprintf "%s = sext %s as i64" r
                         (operand_text opnd));
                    Reg r
                  end
                in
                emit ctx
                  (Printf.sprintf "call @__sla_print_i64(%s)"
                     (operand_text v))
            | `U64 (opnd, t) ->
                let v =
                  if t = Sa_types.U64 then opnd
                  else begin
                    let r = fresh_reg ctx in
                    emit ctx
                      (Printf.sprintf "%s = zext %s as u64" r
                         (operand_text opnd));
                    Reg r
                  end
                in
                emit ctx
                  (Printf.sprintf "call @__sla_print_u64(%s)"
                     (operand_text v))))
    pieces

and lower_call ctx env ~expected (e : expr) name args =
  if name = "println" then begin
    let newline () =
      let nl = string_const ctx "\n" in
      emit ctx (Printf.sprintf "call @sa_print_bytes(%s, 1)" nl)
    in
    (match args with
     | [] ->
         err e.espan "println takes at least one argument in sla unit 5"
     | [ { edesc = Call ("format", fargs); _ } ] ->
         (match fargs with
          | { edesc = String_lit fmt; _ } :: rest ->
              lower_format_print ctx env e.espan fmt rest;
              newline ()
          | _ ->
              err e.espan
                "format(...) takes a string literal format as its \
                 first argument in sla unit 5");
         (Imm "0", Prim Sa_types.Void)
     | [ arg ] ->
         ctx.need_print_extern <- true;
         (match arg.edesc with
          | String_lit s ->
              lower_format_print ctx env e.espan s [];
              newline ()
          | _ ->
              let (text, len) = string_operand ctx env arg in
              emit ctx
                (Printf.sprintf "call @sa_print_bytes(%s, %s)"
                   (borrow_text text) len);
              newline ());
         (Imm "0", Prim Sa_types.Void)
     | fmt_arg :: rest ->
         (match fmt_arg.edesc with
          | String_lit fmt ->
              lower_format_print ctx env e.espan fmt rest;
              newline ()
          | _ ->
              err fmt_arg.espan
                "println format string must be a string literal in \
                 sla unit 5");
         (Imm "0", Prim Sa_types.Void))
  end else if name = "format" then begin
    err e.espan
      "format(...) as a value is not in the sla unit 5 subset \
       (computed strings are a later unit; use format(...) directly \
       as println's argument)"
  end else if name = "str_eq" then begin
    (match args with
     | [ a; b ] ->
         ctx.need_str_eq_helper <- true;
         let (ta, la) = string_operand ctx env a in
         let (tb, lb) = string_operand ctx env b in
         let r = fresh_reg ctx in
         emit ctx
           (Printf.sprintf "%s = call @__sla_str_eq(%s, %s, %s, %s)" r
              (borrow_text ta) la (borrow_text tb) lb);
         (Reg r, Prim Sa_types.I1)
     | _ ->
         err e.espan
           "str_eq takes exactly two string arguments in sla unit 5")
  end else if name = "len" then begin
    (match args with
     | [ a ] ->
         let ty = int_lit_prim expected None in
         if not (is_integer_ty ty) then
           err e.espan "len(...) result used where a non-integer was expected";
         (match static_ty ctx env a with
          | Some (Array_ty (_, n)) ->
              (int_operand e.espan (string_of_int n) None ty ~neg:false,
               Prim ty)
          | Some (Prim Sa_types.Ptr) ->
              let (_t, len_text) = string_operand ctx env a in
              let is_digits =
                String.length len_text > 0
                && len_text.[0] >= '0' && len_text.[0] <= '9'
              in
              if is_digits then
                (int_operand e.espan len_text None ty ~neg:false, Prim ty)
              else
                (wrap ctx e.espan (Reg len_text) ty, Prim ty)
          | _ ->
              err a.espan
                "len(...) takes an array or a string in sla unit 5")
     | _ -> err e.espan "len takes exactly one argument in sla unit 5")
  end else if name = "panic" then begin
    (match args with
     | [ code ] ->
         let (opnd, _ty) =
           lower_expr ctx env ~expected:(Some (Prim Sa_types.I64)) code
         in
         emit_terminator ctx (Printf.sprintf "panic(%s)" (operand_text opnd));
         (Imm "0", Prim Sa_types.I32)
     | _ -> err e.espan "panic takes exactly one argument in sla unit 5")
  end else begin
    match Hashtbl.find_opt ctx.sigs name with
    | None ->
        err e.espan
          (Printf.sprintf
             "call to undefined function '%s' (not defined in this \
              program; sla unit 5 resolves imports sa_std/fmt.sai, \
              sa_std/io/print.sai, sa_std/string.sa)"
             name)
    | Some f ->
        if List.length args <> List.length f.params then
          err e.espan
            (Printf.sprintf "function '%s' expects %d arguments, got %d"
               name (List.length f.params) (List.length args));
        let arg_texts =
          List.map2
            (fun (p : param) arg ->
               match p.pty with
               | Array_ty (elem, n) ->
                   let (home, aelem, an) = lower_array_value ctx env arg in
                   if aelem <> elem || an <> n then
                     err arg.espan
                       (Printf.sprintf
                          "argument for '%s' has type %s, expected %s"
                          p.pname (ty_name (Array_ty (aelem, an)))
                          (ty_name p.pty));
                   home
               | Prim _ ->
                   let (opnd, ty) =
                     lower_expr ctx env ~expected:(Some p.pty) arg
                   in
                   if ty <> p.pty then
                     (match (ty, p.pty) with
                      | Prim _, Prim _ ->
                          operand_text (coerce ctx arg.espan opnd ty p.pty)
                      | _ ->
                          err arg.espan
                            (Printf.sprintf
                               "argument for '%s' has type %s, expected %s"
                               p.pname (ty_name ty) (ty_name p.pty)))
                   else operand_text opnd)
            f.params args
        in
        let call_text =
          Printf.sprintf "call @%s(%s)" name (String.concat ", " arg_texts)
        in
        if f.ret_ty = Prim Sa_types.Void then begin
          emit ctx call_text;
          (Imm "0", Prim Sa_types.Void)
        end else begin
          let r = fresh_reg ctx in
          emit ctx (Printf.sprintf "%s = %s" r call_text);
          (Reg r, f.ret_ty)
        end
  end


and lower_binary ctx env ~expected (e : expr) op a b =
  match op with
  | And | Or -> lower_logical ctx env e op a b
  | Eq | Ne
    when (match (static_ty ctx env a, static_ty ctx env b) with
          | Some (Array_ty _), _ | _, Some (Array_ty _) -> true
          | _ -> false) ->
      (* Array equality is home-pointer identity (referee demo
         167_arr_identity): same binding true, distinct bindings
         with equal contents false. *)
      let (ha, ea, na) = lower_array_value ctx env a in
      let (hb, eb, nb) = lower_array_value ctx env b in
      if ea <> eb || na <> nb then
        err e.espan
          (Printf.sprintf
             "cannot compare %s with %s" (ty_name (Array_ty (ea, na)))
             (ty_name (Array_ty (eb, nb))));
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s, %s" r
           (match op with Eq -> "eq" | _ -> "ne") ha hb);
      (Reg r, Prim Sa_types.I1)
  | Eq | Ne | Lt | Le | Gt | Ge ->
      let prim_of = function Some (Prim t) -> Some t | _ -> None in
      let ty =
        match (prim_of (static_ty ctx env a), prim_of (static_ty ctx env b)) with
        | Some t, _ -> t
        | None, Some t -> t
        | None, None -> Sa_types.I32
      in
      if not (is_integer_ty ty || ty = Sa_types.I1) then
        err e.espan
          "comparison operands must be integers or bools (compare strings \
           with str_eq)";
      let (oa, ta) = lower_expr ctx env ~expected:(Some (Prim ty)) a in
      let (ob, tb) = lower_expr ctx env ~expected:(Some (Prim ty)) b in
      let (oa, ob, ty) =
        match (ta, tb) with
        | Prim pa, Prim pb
          when (is_integer_ty pa || pa = Sa_types.I1)
               && (is_integer_ty pb || pb = Sa_types.I1) ->
            if pa = Sa_types.I1 || pb = Sa_types.I1 then begin
              if pa <> pb then
                err e.espan "comparison operand type mismatch";
              (oa, ob, pa)
            end else begin
              let common = promote_ty pa pb in
              (convert ctx a.espan oa pa common,
               convert ctx b.espan ob pb common, common)
            end
        | _ -> err e.espan "comparison operand type mismatch"
      in
      let sa_op =
        match (op, is_signed_ty ty) with
        | Eq, _ -> "eq" | Ne, _ -> "ne"
        | Lt, true -> "slt" | Lt, false -> "ult"
        | Le, true -> "sle" | Le, false -> "ule"
        | Gt, true -> "sgt" | Gt, false -> "ugt"
        | Ge, true -> "sge" | Ge, false -> "uge"
        | _ -> "eq"
      in
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s, %s" r sa_op (operand_text oa)
           (operand_text ob));
      (Reg r, Prim Sa_types.I1)
  | Add | Sub | Mul | Div | Rem | Bit_and | Bit_or | Bit_xor | Shl | Shr ->
      let prim_of = function Some (Prim t) -> Some t | _ -> None in
      let ty =
        match (expected, prim_of (static_ty ctx env a), prim_of (static_ty ctx env b)) with
        | Some (Prim t), _, _ -> t
        | _, Some t, _ -> t
        | _, None, Some t -> t
        | _, None, None -> Sa_types.I32
      in
      if not (is_integer_ty ty) then
        err e.espan "arithmetic operands must be integers";
      if (match static_ty ctx env a with Some (Array_ty _) -> true | _ -> false)
         || (match static_ty ctx env b with Some (Array_ty _) -> true | _ -> false)
      then
        err e.espan "arithmetic operands must be integers";
      let (oa, ta) = lower_expr ctx env ~expected:(Some (Prim ty)) a in
      let rhs_expected =
        match op with Shl | Shr -> Some (Prim Sa_types.I64) | _ -> Some (Prim ty)
      in
      let (ob, tb) = lower_expr ctx env ~expected:rhs_expected b in
      let (oa, ob, ty) =
        match (ta, tb) with
        | Prim pa, Prim pb when is_integer_ty pa && is_integer_ty pb ->
            (match op with
             | Shl | Shr ->
                 (oa, convert ctx b.espan ob pb Sa_types.I64, pa)
             | _ ->
                 let common = promote_ty pa pb in
                 (convert ctx a.espan oa pa common,
                  convert ctx b.espan ob pb common, common))
        | Prim _, _ when (match op with Shl | Shr -> true | _ -> false) ->
            err b.espan "shift amount must be an integer"
        | _ -> err e.espan "arithmetic operands must be integers"
      in
      let sa_op =
        match op with
        | Add -> "add" | Sub -> "sub" | Mul -> "mul"
        | Div -> if is_signed_ty ty then "sdiv" else "udiv"
        | Rem -> if is_signed_ty ty then "srem" else "urem"
        | Bit_and -> "and" | Bit_or -> "or" | Bit_xor -> "xor"
        | Shl -> "shl" | Shr -> if is_signed_ty ty then "ashr" else "lshr"
        | _ -> "add"
      in
      let r = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = %s %s, %s" r sa_op (operand_text oa)
           (operand_text ob));
      (wrap ctx e.espan (Reg r) ty, Prim ty)

and lower_logical ctx env (e : expr) op a b =
  let result = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as i32" result);
  let (oa, ta) = lower_expr ctx env ~expected:(Some (Prim Sa_types.I1)) a in
  (match ta with
   | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
   | _ -> err a.espan "logical operands must be bools");
  let ca = ensure_reg ctx oa Sa_types.I32 in
  let l_rhs = fresh_label ctx "LOGIC_RHS" in
  let l_end = fresh_label ctx "LOGIC_END" in
  (match op with
   | And ->
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text ca) l_rhs l_end)
   | Or ->
       let l_true = fresh_label ctx "LOGIC_TRUE" in
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text ca) l_true l_rhs);
       emit_label ctx l_true;
       emit ctx (Printf.sprintf "%s = 1 as i32" result);
       emit_terminator ctx (Printf.sprintf "jmp %s" l_end)
   | _ -> ());
  emit_label ctx l_rhs;
  let (ob, tb) = lower_expr ctx env ~expected:(Some (Prim Sa_types.I1)) b in
  (match tb with
   | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
   | _ -> err b.espan "logical operands must be bools");
  let cb = ensure_reg ctx ob Sa_types.I32 in
  let v = copy_operand ctx e.espan cb Sa_types.I1 in
  emit ctx (Printf.sprintf "%s = %s" result (operand_text v));
  emit_label ctx l_end;
  ignore e;
  (Reg result, Prim Sa_types.I1)

(* Maximum byte length of a string-valued expression, for sizing
   the copy buffer of a string-valued [if].  [None] when a branch
   is not a literal / let-bound literal / nested string [if]
   (the lowering then rejects it through [string_operand]). *)
and string_static_maxlen ctx env (e : expr) : int option =
  match e.edesc with
  | String_lit s -> Some (String.length s)
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (reg, Prim Sa_types.Ptr, _) -> Hashtbl.find_opt ctx.str_maxlen reg
       | _ -> None)
  | If_expr (_, then_b, else_b) ->
      let branch_max (b : block) =
        match b.tail with
        | Some t -> string_static_maxlen ctx env t
        | None -> None
      in
      (match (branch_max then_b, else_b) with
       | Some a, Some eb ->
           (match branch_max eb with
            | Some b -> Some (max a b)
            | None -> None)
       | _ -> None)
  | _ -> None

(* Copy the string [(text, len_text)] into buffer [buf]: unrolled
   byte stores for literal sources, a byte loop otherwise.  The
   buffer is an owned [stack_alloc] home, so branch merges see
   one Active register on every path (a borrowed [&const]
   pointer in a slot would trip the SA capability merge). *)
and copy_string_into ctx buf (text, len_text) =
  match Hashtbl.find_opt ctx.str_info text with
  | Some (_len, content) ->
      String.iteri
        (fun i c ->
           emit ctx
             (Printf.sprintf "store %s+%d, %d as u8" buf i (Char.code c)))
        content
  | None ->
      let src = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = %s" src text);
      let len_r = ensure_reg ctx (Reg len_text) Sa_types.U64 in
      let i_slot = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" i_slot);
      let l_cond = fresh_label ctx "SCP_COND" in
      let l_body = fresh_label ctx "SCP_BODY" in
      let l_end = fresh_label ctx "SCP_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
      emit_label ctx l_cond;
      let c = fresh_reg ctx in
      emit ctx
        (Printf.sprintf "%s = ult %s, %s" c i_slot (operand_text len_r));
      emit_terminator ctx (Printf.sprintf "br %s -> %s, %s" c l_body l_end);
      emit_label ctx l_body;
      let p1 = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ptr_add %s, %s" p1 src i_slot);
      let b = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as u8" b p1);
      let p2 = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ptr_add %s, %s" p2 buf i_slot);
      emit ctx (Printf.sprintf "store %s+0, %s as u8" p2 b);
      let nxt = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = add %s, 1" nxt i_slot);
      emit ctx (Printf.sprintf "%s = %s" i_slot nxt);
      emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
      emit_label ctx l_end

and lower_if ctx env ~expected (e : expr) cond then_b else_b =
  (* Variables assigned inside a branch that resolve to bindings
     outside it must write through to the outer slot: branch
     environments are discarded at the join, so unpinned
     assignments (fresh-slot renaming) would be lost.  Pinning
     makes branch assignments write the shared slot, as loop
     bodies already do for carried variables.  (Array homes are
     fixed pointers, so index writes already write through.) *)
  let carried =
    collect_carried env then_b
    @ (match else_b with
       | Some b -> collect_carried env b
       | None -> [])
  in
  let env = pin_env env carried in
  let (oc, tc) = lower_expr ctx env ~expected:(Some (Prim Sa_types.I1)) cond in
  (match tc with
   | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
   | _ -> err cond.espan "if condition must be a bool");
  let cc = ensure_reg ctx oc Sa_types.I32 in
  let l_then = fresh_label ctx "IF_THEN" in
  let l_else = fresh_label ctx "IF_ELSE" in
  let l_end = fresh_label ctx "IF_END" in
  let result_ty =
    match expected with
    | Some t -> t
    | None ->
        (match static_ty ctx env e with
         | Some t -> t
         | None ->
             (* Integer-literal tails carry no static type; they
                take the scalar default [i32], as a bare literal
                would. *)
             let tail_is_int_lit b =
               match b.tail with
               | Some { edesc = Int_lit _; _ } -> true
               | Some { edesc = Unary (Neg, { edesc = Int_lit _; _ }); _ } ->
                   true
               | _ -> false
             in
             if tail_is_int_lit then_b
                || (match else_b with
                    | Some b -> tail_is_int_lit b
                    | None -> false)
             then Prim Sa_types.I32
             else Prim Sa_types.Void)
  in
  (* Result slot(s), allocated before the branch so both arms
     write the same slot(s): a scalar slot, a string ptr/len
     slot pair, or an array home the arms copy into. *)
  let result =
    match result_ty with
    | Prim Sa_types.Void -> `Void
    | Prim Sa_types.Ptr ->
        (* The chosen string is copied into a pre-allocated
           buffer (see [copy_string_into]). *)
        let branch_max (b : block) =
          match b.tail with
          | Some t -> string_static_maxlen ctx env t
          | None -> None
        in
        let buf_size =
          match (branch_max then_b, else_b) with
          | Some a, Some eb ->
              (match branch_max eb with
               | Some b -> max 1 (max a b)
               | None ->
                   err e.espan
                     "string-valued if branches must be string literals \
                      or string variables in sla unit 5")
          | _ ->
              err e.espan
                "string-valued if branches must be string literals or \
                 string variables in sla unit 5"
        in
        let buf = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = stack_alloc %d" buf buf_size);
        let len_slot = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as u64" len_slot);
        Hashtbl.replace ctx.str_lens buf len_slot;
        Hashtbl.replace ctx.str_maxlen buf buf_size;
        `Str (buf, len_slot)
    | Prim t ->
        let r = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = 0 as %s" r (prim_name t));
        `Scalar (r, t)
    | Array_ty (elem, n) ->
        check_array_elem e.espan elem;
        `Array (array_home ctx elem n, elem, n)
  in
  (match else_b with
   | Some _ ->
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text cc) l_then l_else)
   | None ->
       if result_ty <> Prim Sa_types.Void then
         err e.espan "if expression without else used as a value";
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text cc) l_then l_end));
  emit_label ctx l_then;
  lower_block_into ctx env then_b result;
  if not (block_diverges then_b) then
    emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  (match else_b with
   | Some eb ->
       emit_label ctx l_else;
       lower_block_into ctx env eb result;
       if not (block_diverges eb) then
         emit_terminator ctx (Printf.sprintf "jmp %s" l_end)
   | None -> ());
  let both_diverge =
    block_diverges then_b
    && (match else_b with
        | Some eb -> block_diverges eb
        | None -> false)
  in
  if both_diverge then ctx.diverged <- true else emit_label ctx l_end;
  (match result with
   | `Scalar (r, t) -> (Reg r, Prim t)
   | `Str (buf, _) -> (Reg buf, Prim Sa_types.Ptr)
   | `Array (home, elem, n) -> (Reg home, Array_ty (elem, n))
   | `Void -> (Imm "0", Prim Sa_types.Void))

and lower_block_into ctx env (b : block) result =
  let (env', _ret) = lower_stmts ctx env b.stmts in
  let need_tail () =
    (* Branch yields no value: acceptable only when the branch
       definitely diverges (return/panic/break/continue);
       otherwise the pre-initialised slot would silently invent
       a value. *)
    if not (block_diverges b) then
      err Sla_error.dummy_span
        "if branch used as a value must end with a tail expression or return"
  in
  match (b.tail, result) with
  | Some t, `Scalar (r, rt) ->
      let (opnd, ty) = lower_expr ctx env' ~expected:(Some (Prim rt)) t in
      let opnd = coerce ctx t.espan opnd ty (Prim rt) in
      let v = copy_operand ctx t.espan opnd rt in
      emit ctx (Printf.sprintf "%s = %s" r (operand_text v))
  | Some t, `Str (buf, len_slot) ->
      let (text, len_text) = string_operand ctx env' t in
      copy_string_into ctx buf (text, len_text);
      emit ctx (Printf.sprintf "%s = %s as u64" len_slot len_text)
  | Some t, `Array (home, elem, n) ->
      let (src, selem, sn) = lower_array_value ctx env' t in
      if selem <> elem || sn <> n then
        err t.espan
          (Printf.sprintf
             "if branch tail has type %s, expected %s"
             (ty_name (Array_ty (selem, sn))) (ty_name (Array_ty (elem, n))));
      array_copy ctx t.espan home src elem n
  | Some t, `Void ->
      let (_opnd, _ty) = lower_expr ctx env' ~expected:None t in
      ()
  | None, `Void -> ()
  | None, _ -> need_tail ()

(* A block diverges when control never falls through to whatever
   follows it: a [return]/[panic]/[break]/[continue], or an [if]
   whose branches all diverge.  Loops never diverge by this
   analysis (conservative may-fall-through, matching the unit-3
   prep ruling), so a function ending in a loop still needs a
   [return] after it. *)
and block_diverges (b : block) =
  List.exists stmt_diverges b.stmts
  || (match b.tail with
      | Some { edesc = If_expr (_, t, Some el); _ } ->
          block_diverges t && block_diverges el
      | Some { edesc = Call ("panic", _); _ } -> true
      | _ -> false)

and stmt_diverges (s : stmt) =
  match s.sdesc with
  | Return _ | Break | Continue -> true
  | Expr_stmt e ->
      (match e.edesc with
       | If_expr (_, t, Some el) ->
           block_diverges t && block_diverges el
       | Call ("panic", _) -> true
       | _ -> false)
  | Block_stmt b -> block_diverges b
  | _ -> false

(* Names assigned inside [b] that resolve to bindings in [env]
   (not shadowed by a [let] inside [b]): the loop-carried set.
   These must be pinned to one slot before the loop head so back
   edges observe current values. *)
and collect_carried env (b : block) : string list =
  let acc = ref [] in
  let rec walk_block locals (b : block) =
    let locals = List.fold_left walk_stmt locals b.stmts in
    (match b.tail with Some e -> walk_expr locals e | None -> ())
  and walk_stmt locals (s : stmt) =
    match s.sdesc with
    | Let (n, _, v) -> walk_expr locals v; n :: locals
    | Assign (n, v) ->
        walk_expr locals v;
        if (not (List.mem n locals)) && List.mem_assoc n env
           && not (List.mem n !acc)
        then acc := n :: !acc;
        locals
    | Return (Some e) -> walk_expr locals e; locals
    | Return None | Break | Continue -> locals
    | Index_assign (target, idx, _, v) ->
        (* Index writes go through the fixed home pointer, so the
           array binding itself is not loop-carried; only the
           index/value expressions can carry scalar assignments. *)
        walk_expr locals target; walk_expr locals idx; walk_expr locals v;
        locals
    | Expr_stmt e -> walk_expr locals e; locals
    | Block_stmt b -> walk_block locals b; locals
    | While (c, b) -> walk_expr locals c; walk_block locals b; locals
    | For (n, lo, hi, b) ->
        walk_expr locals lo; walk_expr locals hi;
        walk_block (n :: locals) b; locals
  and walk_expr locals (e : expr) =
    match e.edesc with
    | If_expr (c, t, el) ->
        walk_expr locals c;
        walk_block locals t;
        (match el with Some b -> walk_block locals b | None -> ())
    | Binary (_, a, b) -> walk_expr locals a; walk_expr locals b
    | Unary (_, e') -> walk_expr locals e'
    | Call (_, args) -> List.iter (walk_expr locals) args
    | Array_lit elems -> List.iter (walk_expr locals) elems
    | Array_repeat (v, _) -> walk_expr locals v
    | Index (t, i) -> walk_expr locals t; walk_expr locals i
    | _ -> ()
  in
  walk_block [] b;
  !acc

(* Mark the first (innermost) binding of each name in [names] as
   pinned, keeping its current register as the loop slot. *)
and pin_env env names =
  let rec go seen = function
    | [] -> []
    | (n, (r, t, p)) :: rest ->
        if List.mem n names && not (List.mem n seen)
        then (n, (r, t, true)) :: go (n :: seen) rest
        else (n, (r, t, p)) :: go seen rest
  in
  go [] env

(* Whether [b] contains a [continue] targeting the loop whose body
   [b] is (continues inside nested loops target those loops). *)
and body_has_continue (b : block) : bool =
  let rec in_block (b : block) =
    List.exists in_stmt b.stmts
    || (match b.tail with Some e -> in_expr e | None -> false)
  and in_stmt (s : stmt) =
    match s.sdesc with
    | Continue -> true
    | Block_stmt b -> in_block b
    | Expr_stmt e -> in_expr e
    | Index_assign (t, i, _, v) -> in_expr t || in_expr i || in_expr v
    | _ -> false
  and in_expr (e : expr) =
    match e.edesc with
    | If_expr (_, t, el) ->
        in_block t
        || (match el with Some b -> in_block b | None -> false)
    | Binary (_, a, b) -> in_expr a || in_expr b
    | Unary (_, e') -> in_expr e'
    | Call (_, args) -> List.exists in_expr args
    | Array_lit elems -> List.exists in_expr elems
    | Array_repeat (v, _) -> in_expr v
    | Index (t, i) -> in_expr t || in_expr i
    | _ -> false
  in
  in_block b

and lower_stmts ctx env stmts =
  let rec go env = function
    | [] -> (env, false)
    | s :: rest ->
        let (env', diverged) = lower_stmt ctx env s in
        if diverged then (env', true) else go env' rest
  in
  go env stmts

and lower_stmt ctx env (s : stmt) : env * bool =
  match s.sdesc with
  | Let (name, ann, value) ->
      let (opnd, ty) = lower_expr ctx env ~expected:ann value in
      let (opnd, ty) =
        match ann with
        | Some (Prim pt) when ty <> Prim pt ->
            (match ty with
             | Prim pf when is_integer_ty pf && is_integer_ty pt ->
                 (convert ctx s.sspan opnd pf pt, Prim pt)
             | _ ->
                 err s.sspan
                   (Printf.sprintf
                      "let '%s' annotated %s but value has type %s" name
                      (ty_name (Prim pt)) (ty_name ty)))
        | Some t when t <> ty ->
            err s.sspan
              (Printf.sprintf "let '%s' annotated %s but value has type %s"
                 name (ty_name t) (ty_name ty))
        | _ -> (opnd, ty)
      in
      (match ty with
       | Prim Sa_types.Void -> err s.sspan "cannot bind a void value"
       | Prim Sa_types.Ptr ->
           (* String binding: the env reg is the string ptr operand
              text itself (a [&SLA_STR_n] const or an if-expression
              ptr register); no SA instruction materialises it.
              An if-expression value was already lowered above, so
              reuse its operand instead of lowering it twice. *)
           let text =
             match value.edesc with
             | If_expr _ -> operand_text opnd
             | _ ->
                 let (text, _len) = string_operand ctx env value in
                 text
           in
           ((name, (text, ty, false)) :: env, false)
       | Array_ty (elem, n) ->
           (match value.edesc with
            | Array_lit _ | Array_repeat _ | If_expr _ ->
                (* Fresh home from the literal / if-expression:
                   bind it directly. *)
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh home with the source
                   elements copied in. *)
                let home = array_home ctx elem n in
                array_copy ctx s.sspan home (operand_text opnd) elem n;
                ((name, (home, ty, true)) :: env, false))
       | Prim t ->
           ctx.reg_counter <- ctx.reg_counter + 1;
           let reg = Printf.sprintf "%s_%d" name ctx.reg_counter in
           let v = copy_operand ctx s.sspan opnd t in
           (match v with
            | Imm txt ->
                emit ctx (Printf.sprintf "%s = %s as %s" reg txt (prim_name t))
            | Reg r ->
                if r <> reg then emit ctx (Printf.sprintf "%s = %s" reg r));
           ((name, (reg, ty, false)) :: env, false))
  | Assign (name, value) ->
      let (old_reg, ty, pinned) = lookup_env s.sspan env name in
      (match ty with
       | Array_ty (elem, n) ->
           (* Whole-array assignment copies into the existing home. *)
           (match value.edesc with
            | Array_lit elems ->
                let elem' =
                  array_lit_elem ctx env ~expected:(Some ty) value elems
                in
                ignore elem';
                List.iteri
                  (fun i el ->
                     let (opnd, ety) =
                       lower_expr ctx env ~expected:(Some (Prim elem)) el
                     in
                     let opnd = coerce ctx el.espan opnd ety (Prim elem) in
                     store_elem ctx el.espan old_reg elem i opnd)
                  elems;
                (env, false)
            | Array_repeat (v, m) ->
                if m <> n then
                  err s.sspan
                    (Printf.sprintf
                       "repeat array has %d element(s) but '%s' has type %s"
                       m name (ty_name ty));
                let (opnd, ety) =
                  lower_expr ctx env ~expected:(Some (Prim elem)) v
                in
                let opnd = coerce ctx v.espan opnd ety (Prim elem) in
                for i = 0 to n - 1 do
                  store_elem ctx v.espan old_reg elem i opnd
                done;
                (env, false)
            | _ ->
                let (src, selem, sn) = lower_array_value ctx env value in
                if selem <> elem || sn <> n then
                  err s.sspan
                    (Printf.sprintf
                       "assignment to '%s' has type %s, expected %s" name
                       (ty_name (Array_ty (selem, sn))) (ty_name ty));
                array_copy ctx s.sspan old_reg src elem n;
                (env, false))
       | Prim Sa_types.Ptr ->
           if ctx.loops <> [] then
             err s.sspan
               "assignment to a string variable inside a loop is not in \
                the sla unit 5 subset";
           let (text, _len) = string_operand ctx env value in
           ((name, (text, ty, false)) :: env, false)
       | Prim t ->
           let (opnd, vty) = lower_expr ctx env ~expected:(Some ty) value in
           let opnd = coerce ctx s.sspan opnd vty ty in
           if pinned then begin
             let v = copy_operand ctx s.sspan opnd t in
             (match v with
              | Imm txt ->
                  emit ctx
                    (Printf.sprintf "%s = %s as %s" old_reg txt (prim_name t))
              | Reg r ->
                  if r <> old_reg then
                    emit ctx (Printf.sprintf "%s = %s" old_reg r));
             (env, false)
           end else begin
             ctx.reg_counter <- ctx.reg_counter + 1;
             let reg = Printf.sprintf "%s_%d" name ctx.reg_counter in
             let v = copy_operand ctx s.sspan opnd t in
             (match v with
              | Imm txt ->
                  emit ctx
                    (Printf.sprintf "%s = %s as %s" reg txt (prim_name t))
              | Reg r ->
                  if r <> reg then emit ctx (Printf.sprintf "%s = %s" reg r));
             ((name, (reg, ty, false)) :: env, false)
           end)
  | Index_assign (target, idx, compound, value) ->
      let name =
        match target.edesc with
        | Ident name -> name
        | _ ->
            err target.espan
              "index assignment target must be an array variable in \
               sla unit 5"
      in
      let (home, ty, _pinned) = lookup_env s.sspan env name in
      let (elem, n) =
        match ty with
        | Array_ty (elem, n) -> (elem, n)
        | _ ->
            err s.sspan
              (Printf.sprintf
                 "'%s' has type %s, not an array" name (ty_name ty))
      in
      let (ptr, l_miss) = index_addr ctx env target home elem n idx in
      (match compound with
       | None ->
           let (opnd, vty) =
             lower_expr ctx env ~expected:(Some (Prim elem)) value
           in
           let opnd = coerce ctx s.sspan opnd vty (Prim elem) in
           let v = wrap ctx s.sspan opnd elem in
           emit ctx
             (Printf.sprintf "store %s+0, %s as %s" ptr (operand_text v)
                (prim_name elem))
       | Some op ->
           let old_v = fresh_reg ctx in
           emit ctx
             (Printf.sprintf "%s = load %s+0 as %s" old_v ptr
                (prim_name elem));
           let bin =
             { edesc =
                 Binary
                   (op, { edesc = Ident "__sla_idx_old"; espan = s.sspan },
                    value);
               espan = s.sspan }
           in
           let env' = ("__sla_idx_old", (old_v, Prim elem, true)) :: env in
           let (opnd, vty) =
             lower_expr ctx env' ~expected:(Some (Prim elem)) bin
           in
           let opnd = coerce ctx s.sspan opnd vty (Prim elem) in
           let v = wrap ctx s.sspan opnd elem in
           emit ctx
             (Printf.sprintf "store %s+0, %s as %s" ptr (operand_text v)
                (prim_name elem)));
      let l_end = fresh_label ctx "IDXW_END" in
      emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
      emit_label ctx l_miss;
      (* Out-of-bounds write panics with code 87, the referee
         index-assign path's code. *)
      emit_terminator ctx "panic(87)";
      emit_label ctx l_end;
      (env, false)
  | Return value ->
      (match (value, ctx.cur_ret) with
       | None, Sa_types.Void -> emit_terminator ctx "return"
       | None, _ -> err s.sspan "return without a value in a non-void function"
       | Some _, Sa_types.Void -> err s.sspan "return with a value in a void function"
       | Some e, ret ->
           let (opnd, ty) = lower_expr ctx env ~expected:(Some (Prim ret)) e in
           let opnd = coerce ctx s.sspan opnd ty (Prim ret) in
           let wrapped = wrap ctx s.sspan opnd ret in
           emit_terminator ctx (Printf.sprintf "return %s" (operand_text wrapped)));
      (env, true)
  | Expr_stmt e ->
      let (_opnd, _ty) = lower_expr ctx env ~expected:None e in
      (env, stmt_diverges s)
  | Block_stmt b ->
      (* Same write-through rule as [if] branches: assignments to
         outer bindings inside the block must reach the outer
         slot, since the block environment is discarded. *)
      let env = pin_env env (collect_carried env b) in
      let (env', _diverged) = lower_stmts ctx env b.stmts in
      (match b.tail with
       | Some t ->
           let (_opnd, _ty) = lower_expr ctx env' ~expected:None t in
           ()
       | None -> ());
      (env, block_diverges b)
  | While (cond, body) ->
      let carried = collect_carried env body in
      let env' = pin_env env carried in
      let l_cond = fresh_label ctx "WHILE_COND" in
      let l_body = fresh_label ctx "WHILE_BODY" in
      let l_end = fresh_label ctx "WHILE_END" in
      emit_label ctx l_cond;
      let (oc, tc) = lower_expr ctx env' ~expected:(Some (Prim Sa_types.I1)) cond in
      (match tc with
       | Prim t when t = Sa_types.I1 || is_integer_ty t -> ()
       | _ -> err cond.espan "while condition must be a bool");
      let cc = ensure_reg ctx oc Sa_types.I32 in
      emit_terminator ctx
        (Printf.sprintf "br %s -> %s, %s" (operand_text cc) l_body l_end);
      emit_label ctx l_body;
      ctx.loops <- (l_end, l_cond) :: ctx.loops;
      let (env'', _diverged) = lower_stmts ctx env' body.stmts in
      ctx.loops <- List.tl ctx.loops;
      (match body.tail with
       | Some t ->
           let (_opnd, _ty) = lower_expr ctx env'' ~expected:None t in
           ()
       | None -> ());
      if not ctx.diverged then
        emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
      emit_label ctx l_end;
      (env, false)
  | For (name, lo, hi, body) ->
      let prim_of = function Some (Prim t) -> Some t | _ -> None in
      let ty =
        match (prim_of (static_ty ctx env lo), prim_of (static_ty ctx env hi)) with
        | Some t, _ -> t
        | None, Some t -> t
        | None, None -> Sa_types.I32
      in
      if not (is_integer_ty ty) then
        err s.sspan "for range bounds must be integers";
      let (olo, tlo) = lower_expr ctx env ~expected:(Some (Prim ty)) lo in
      let (ohi, thi) = lower_expr ctx env ~expected:(Some (Prim ty)) hi in
      let olo = coerce ctx lo.espan olo tlo (Prim ty) in
      let ohi = coerce ctx hi.espan ohi thi (Prim ty) in
      ctx.reg_counter <- ctx.reg_counter + 1;
      let slot = Printf.sprintf "%s_slot_%d" name ctx.reg_counter in
      let vlo = copy_operand ctx s.sspan olo ty in
      (match vlo with
       | Imm txt ->
           emit ctx (Printf.sprintf "%s = %s as %s" slot txt (prim_name ty))
       | Reg r -> emit ctx (Printf.sprintf "%s = %s" slot r));
      let hi_reg = ensure_reg ctx ohi ty in
      let carried = collect_carried env body in
      let env' = pin_env env carried in
      let l_cond = fresh_label ctx "FOR_COND" in
      let l_body = fresh_label ctx "FOR_BODY" in
      let l_step = fresh_label ctx "FOR_STEP" in
      let l_end = fresh_label ctx "FOR_END" in
      emit_label ctx l_cond;
      let cmp = fresh_reg ctx in
      let cmp_op = if is_signed_ty ty then "slt" else "ult" in
      emit ctx
        (Printf.sprintf "%s = %s %s, %s" cmp cmp_op slot
           (operand_text hi_reg));
      emit_terminator ctx
        (Printf.sprintf "br %s -> %s, %s" cmp l_body l_end);
      emit_label ctx l_body;
      ctx.reg_counter <- ctx.reg_counter + 1;
      let var_reg = Printf.sprintf "%s_%d" name ctx.reg_counter in
      let vslot = copy_operand ctx s.sspan (Reg slot) ty in
      emit ctx (Printf.sprintf "%s = %s" var_reg (operand_text vslot));
      let body_env = (name, (var_reg, Prim ty, true)) :: env' in
      ctx.loops <- (l_end, l_step) :: ctx.loops;
      let (env'', _diverged) = lower_stmts ctx body_env body.stmts in
      ctx.loops <- List.tl ctx.loops;
      (match body.tail with
       | Some t ->
           let (_opnd, _ty) = lower_expr ctx env'' ~expected:None t in
           ()
       | None -> ());
      let step_reachable = (not ctx.diverged) || body_has_continue body in
      if not ctx.diverged then
        emit_terminator ctx (Printf.sprintf "jmp %s" l_step);
      if step_reachable then begin
        emit_label ctx l_step;
        let nxt = fresh_reg ctx in
        emit ctx (Printf.sprintf "%s = add %s, 1" nxt slot);
        let v = copy_operand ctx s.sspan (Reg nxt) ty in
        emit ctx (Printf.sprintf "%s = %s" slot (operand_text v));
        emit_terminator ctx (Printf.sprintf "jmp %s" l_cond)
      end;
      emit_label ctx l_end;
      (env, false)
  | Break ->
      (match ctx.loops with
       | (l_break, _) :: _ ->
           emit_terminator ctx (Printf.sprintf "jmp %s" l_break);
           (env, true)
       | [] -> err s.sspan "break outside a loop")
  | Continue ->
      (match ctx.loops with
       | (_, l_cont) :: _ ->
           emit_terminator ctx (Printf.sprintf "jmp %s" l_cont);
           (env, true)
       | [] -> err s.sspan "continue outside a loop")

let lower_func ctx (f : func_decl) =
  let ret_prim =
    match f.ret_ty with
    | Prim t ->
        check_lowerable_ty f.fspan t;
        t
    | Array_ty _ ->
        err f.fspan
          "array return values are not in the sla unit 5 subset"
  in
  List.iter
    (fun (p : param) ->
       match p.pty with
       | Prim t -> check_lowerable_ty f.fspan t
       | Array_ty (elem, _) -> check_array_elem f.fspan elem)
    f.params;
  ctx.cur_ret <- ret_prim;
  ctx.cur_fname <- f.fname;
  let param_text =
    String.concat ", "
      (List.map
         (fun (p : param) ->
            match p.pty with
            | Prim t -> Printf.sprintf "%s: %s" p.pname (prim_name t)
            | Array_ty _ -> Printf.sprintf "%s: ptr" p.pname)
         f.params)
  in
  if f.is_extern then begin
    (match List.find_opt (fun (p : param) -> match p.pty with Array_ty _ -> true | Prim _ -> false) f.params with
     | Some _ ->
         err f.fspan
           "extern fn array parameters are not in the sla unit 5 subset"
     | None -> ());
    Buffer.add_string ctx.out
      (Printf.sprintf "@extern %s(%s) -> %s\n\n" f.fname param_text
         (prim_name ret_prim))
  end else begin
    Buffer.add_string ctx.out
      (Printf.sprintf "@%s(%s) -> %s:\n" f.fname param_text (prim_name ret_prim));
    emit_label ctx "L_ENTRY";
    let env =
      List.map (fun (p : param) -> (p.pname, (p.pname, p.pty, false))) f.params
    in
    let (env', diverged) = lower_stmts ctx env f.body.stmts in
    if not diverged then begin
      match (f.body.tail, ret_prim) with
      | Some t, ret when ret <> Sa_types.Void ->
          let (opnd, ty) = lower_expr ctx env' ~expected:(Some (Prim ret)) t in
          let opnd = coerce ctx t.espan opnd ty (Prim ret) in
          let wrapped = wrap ctx t.espan opnd ret in
          emit_terminator ctx (Printf.sprintf "return %s" (operand_text wrapped))
      | Some t, _ ->
          let (_opnd, _ty) = lower_expr ctx env' ~expected:None t in
          emit_terminator ctx "return"
      | None, Sa_types.Void -> emit_terminator ctx "return"
      | None, _ ->
          err f.fspan
            (Printf.sprintf
               "function '%s' may reach its end without returning a value"
               f.fname)
    end;
    Buffer.add_char ctx.out '\n'
  end

let lower_test ctx (t : test_decl) =
  ctx.cur_ret <- Sa_types.Void;
  ctx.cur_fname <- t.tname;
  let escaped =
    let b = Buffer.create (String.length t.tname) in
    String.iter
      (fun c ->
         match c with
         | '"' -> Buffer.add_string b "\\\""
         | '\\' -> Buffer.add_string b "\\\\"
         | c -> Buffer.add_char b c)
      t.tname;
    Buffer.contents b
  in
  Buffer.add_string ctx.out
    (Printf.sprintf "@test \"%s\"() -> void:\n" escaped);
  emit_label ctx "L_ENTRY";
  let (env', diverged) = lower_stmts ctx [] t.tbody.stmts in
  (match t.tbody.tail with
   | Some e ->
       let (_opnd, _ty) = lower_expr ctx env' ~expected:None e in
       ()
   | None -> ());
  if not diverged then emit_terminator ctx "return";
  Buffer.add_char ctx.out '\n'

(* Referee stdlib import surfaces the unit-5 subset implements:
   [fmt.sai] (format surface), [io/print.sai] (println surface)
   and [string.sa] (string surface; the subset's string builtins
   are [str_eq] and string [println]).  Any other [@import] path
   is unresolved and rejected loudly, naming the path. *)
let resolved_imports =
  [ "sa_std/fmt.sai"; "sa_std/io/print.sai"; "sa_std/string.sa" ]

let lower_program (prog : program) : string =
  let sigs = Hashtbl.create 16 in
  List.iter
    (fun d ->
       match d with
       | Func f ->
           if Hashtbl.mem sigs f.fname then
             err f.fspan (Printf.sprintf "duplicate function '%s'" f.fname);
           Hashtbl.add sigs f.fname f
       | _ -> ())
    prog.decls;
  List.iter
    (fun d ->
       match d with
       | Import (path, span) ->
           if not (List.mem path resolved_imports) then
             err span
               (Printf.sprintf
                  "import \"%s\" is not resolved in sla unit 5 \
                   (resolved imports: %s); symbols from unresolved \
                   imports are outside the subset"
                  path (String.concat ", " resolved_imports))
       | _ -> ())
    prog.decls;
  let ctx =
    { sigs; out = Buffer.create 4096; reg_counter = 0; label_counter = 0;
      cur_ret = Sa_types.Void; cur_fname = ""; diverged = false;
      consts = Hashtbl.create 16; const_order = [];
      str_info = Hashtbl.create 16;
    str_lens = Hashtbl.create 16;
    str_maxlen = Hashtbl.create 16;
      need_print_extern = false; need_str_eq_helper = false;
      need_print_i64 = false; need_print_u64 = false;
      need_print_bool = false; loops = [] }
  in
  List.iter
    (fun d ->
       match d with
       | Func f -> lower_func ctx f
       | Test t -> lower_test ctx t
       | Import _ -> ())
    prog.decls;
  (* Register the constants the format-print helpers reference so
     they join the [@const] block below. *)
  let digits_const =
    if ctx.need_print_i64 || ctx.need_print_u64 then
      string_const ctx "0123456789"
    else ""
  in
  let minus_const =
    if ctx.need_print_i64 then string_const ctx "-" else ""
  in
  let true_const =
    if ctx.need_print_bool then string_const ctx "true" else ""
  in
  let false_const =
    if ctx.need_print_bool then string_const ctx "false" else ""
  in
  let head = Buffer.create 1024 in
  Buffer.add_string head
    "// generated by ocaml-sci sla frontend unit 4 (sla -> sa)\n";
  if ctx.need_print_extern then
    Buffer.add_string head
      "@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n\n";
  List.iter
    (fun name ->
       let content =
         Hashtbl.fold
           (fun c n acc -> if n = name then c else acc)
           ctx.consts ""
       in
       Buffer.add_string head
         (Printf.sprintf "@const %s = utf8:\"%s\"\n" name
            (escape_utf8 content)))
    (List.rev ctx.const_order);
  if ctx.const_order <> [] then Buffer.add_char head '\n';
  if ctx.need_str_eq_helper then
    Buffer.add_string head
      "@__sla_str_eq(&a: ptr, alen: u64, &b: ptr, blen: u64) -> i32:\n\
       L_ENTRY:\n\
      \    i = 0 as u64\n\
      \    len_ne = ne alen, blen\n\
      \    br len_ne -> L_SEQ_NO, L_SEQ_HEAD\n\
       L_SEQ_HEAD:\n\
      \    done = eq i, alen\n\
      \    br done -> L_SEQ_YES, L_SEQ_BODY\n\
       L_SEQ_BODY:\n\
      \    pa = ptr_add a, i\n\
      \    ba = load pa+0 as u8\n\
      \    !pa\n\
      \    pb = ptr_add b, i\n\
      \    bb = load pb+0 as u8\n\
      \    !pb\n\
      \    diff = ne ba, bb\n\
      \    i = add i, 1\n\
      \    br diff -> L_SEQ_NO, L_SEQ_HEAD\n\
       L_SEQ_YES:\n\
      \    return 1\n\
       L_SEQ_NO:\n\
      \    return 0\n\n";
  if ctx.need_print_u64 then
    Buffer.add_string head
      (Printf.sprintf
         "@__sla_print_u64(v: u64) -> void:\n\
          L_ENTRY:\n\
         \    q = udiv v, 10\n\
         \    r = urem v, 10\n\
         \    more = ne q, 0\n\
         \    br more -> L_PU_REC, L_PU_EMIT\n\
          L_PU_REC:\n\
         \    call @__sla_print_u64(q)\n\
         \    jmp L_PU_EMIT\n\
          L_PU_EMIT:\n\
         \    dp = %s\n\
         \    p = ptr_add dp, r\n\
         \    call @sa_print_bytes(&p, 1)\n\
         \    !p\n\
         \    return\n\n"
         digits_const);
  if ctx.need_print_i64 then
    Buffer.add_string head
      (Printf.sprintf
         "@__sla_print_i64(v: i64) -> void:\n\
          L_ENTRY:\n\
         \    neg = slt v, 0\n\
         \    br neg -> L_PI_NEG, L_PI_MAG\n\
          L_PI_NEG:\n\
         \    call @sa_print_bytes(%s, 1)\n\
         \    v = neg v\n\
         \    jmp L_PI_MAG\n\
          L_PI_MAG:\n\
         \    q = udiv v, 10\n\
         \    r = urem v, 10\n\
         \    more = ne q, 0\n\
         \    br more -> L_PI_REC, L_PI_EMIT\n\
          L_PI_REC:\n\
         \    call @__sla_print_i64_mag(q)\n\
         \    jmp L_PI_EMIT\n\
          L_PI_EMIT:\n\
         \    dp = %s\n\
         \    p = ptr_add dp, r\n\
         \    call @sa_print_bytes(&p, 1)\n\
         \    !p\n\
         \    return\n\n\
          @__sla_print_i64_mag(v: i64) -> void:\n\
          L_ENTRY:\n\
         \    q = udiv v, 10\n\
         \    r = urem v, 10\n\
         \    more = ne q, 0\n\
         \    br more -> L_PM_REC, L_PM_EMIT\n\
          L_PM_REC:\n\
         \    call @__sla_print_i64_mag(q)\n\
         \    jmp L_PM_EMIT\n\
          L_PM_EMIT:\n\
         \    dp = %s\n\
         \    p = ptr_add dp, r\n\
         \    call @sa_print_bytes(&p, 1)\n\
         \    !p\n\
         \    return\n\n"
         minus_const digits_const digits_const);
  if ctx.need_print_bool then
    Buffer.add_string head
      (Printf.sprintf
         "@__sla_print_bool(v: i1) -> void:\n\
          L_ENTRY:\n\
         \    br v -> L_PB_T, L_PB_F\n\
          L_PB_T:\n\
         \    call @sa_print_bytes(%s, 4)\n\
         \    return\n\
          L_PB_F:\n\
         \    call @sa_print_bytes(%s, 5)\n\
         \    return\n\n"
         true_const false_const);
  Buffer.contents head ^ Buffer.contents ctx.out
