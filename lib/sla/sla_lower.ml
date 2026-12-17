(* SLA -> SA text lowering for the unit-3 subset.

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
   codegen.  String values exist only as literals or let-bound
   literals with compile-time-known length; string parameters,
   string returns, concatenation and indexing stay loudly
   rejected.  The result is fed through the existing ocaml-sci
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
  mutable cur_ret : ty;
  mutable cur_fname : string;
  mutable diverged : bool;
  (* string literal content -> const name (without [&]) *)
  consts : (string, string) Hashtbl.t;
  mutable const_order : string list;
  (* ptr operand text ([&SLA_STR_n]) -> (byte length, content) *)
  str_info : (string, int * string) Hashtbl.t;
  mutable need_print_extern : bool;
  mutable need_str_eq_helper : bool;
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

let ty_name = Sa_types.prim_type_name

let check_lowerable_ty span ty =
  if not (is_integer_ty ty || ty = Sa_types.I1 || ty = Sa_types.Void) then
    err span
      (Printf.sprintf
         "type '%s' is not in the sla unit 3 subset (integer/bool/void \
          parameters and returns; strings only as literals or let-bound \
          values)"
         (ty_name ty))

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
      "&" ^ name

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
         (ty_name ty));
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
           (ty_name ty));
      Reg r
  | Sa_types.I64 | Sa_types.U64 | Sa_types.I1 -> operand
  | _ ->
      err span
        (Printf.sprintf "cannot wrap a value of type '%s'" (ty_name ty))

let ensure_reg ctx operand ty =
  match operand with
  | Reg _ -> operand
  | Imm s ->
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = %s as %s" r s (ty_name ty));
      Reg r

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
  | Int_lit (_, suf) -> suf
  | Float_lit _ -> Some Sa_types.F64
  | String_lit _ -> Some Sa_types.Ptr
  | Bool_lit _ -> Some Sa_types.I1
  | Ident name ->
      (match List.assoc_opt name env with
       | Some (_, ty, _) -> Some ty
       | None -> None)
  | Call ("str_eq", _) -> Some Sa_types.I1
  | Call ("println", _) -> Some Sa_types.Void
  | Call (name, _) ->
      (match Hashtbl.find_opt ctx.sigs name with
       | Some f -> Some f.ret_ty
       | None -> None)
  | Binary (op, a, b) ->
      (match op with
       | Eq | Ne | Lt | Le | Gt | Ge | And | Or -> Some Sa_types.I1
       | _ ->
           (match static_ty ctx env a with
            | Some _ as t -> t
            | None -> static_ty ctx env b))
  | Unary (Not, _) -> Some Sa_types.I1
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

let rec lower_expr ctx env ~expected (e : expr) : operand * ty =
  match e.edesc with
  | Int_lit (lexeme, suf) ->
      let ty =
        match (suf, expected) with
        | Some t, _ -> t
        | None, Some t -> t
        | None, None -> Sa_types.I32
      in
      check_lowerable_ty e.espan ty;
      if not (is_integer_ty ty) then
        err e.espan "integer literal used where a non-integer was expected";
      (int_operand e.espan lexeme suf ty ~neg:false, ty)
  | Float_lit _ ->
      err e.espan "float literals are not in the sla unit 3 subset"
  | String_lit s -> (Imm (string_const ctx s), Sa_types.Ptr)
  | Bool_lit b -> (Imm (if b then "1" else "0"), Sa_types.I1)
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env e.espan env name in
      if ty = Sa_types.Ptr then (Imm reg, ty) else (Reg reg, ty)
  | Call (name, args) -> lower_call ctx env e name args
  | Binary (op, a, b) -> lower_binary ctx env ~expected e op a b
  | Unary (Neg, inner) ->
      (match inner.edesc with
       | Int_lit (lexeme, suf) ->
           let ty =
             match (suf, expected) with
             | Some t, _ -> t
             | None, Some t -> t
             | None, None -> Sa_types.I32
           in
           if not (is_signed_ty ty) then
             err e.espan "unary '-' on an unsigned literal";
           (int_operand e.espan lexeme suf ty ~neg:true, ty)
       | _ ->
           let (opnd, ty) = lower_expr ctx env ~expected inner in
           if not (is_integer_ty ty) then
             err e.espan "unary '-' requires an integer operand";
           let r = fresh_reg ctx in
           emit ctx (Printf.sprintf "%s = neg %s" r (operand_text opnd));
           (wrap ctx e.espan (Reg r) ty, ty))
  | Unary (Not, inner) ->
      let (opnd, ty) = lower_expr ctx env ~expected:None inner in
      if ty <> Sa_types.I1 && not (is_integer_ty ty) then
        err e.espan "unary '!' requires a bool or integer operand";
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = eq %s, 0" r (operand_text opnd));
      (Reg r, Sa_types.I1)
  | Unary (Bit_not, inner) ->
      let (opnd, ty) = lower_expr ctx env ~expected inner in
      if not (is_integer_ty ty) then
        err e.espan "bitwise not requires an integer operand";
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = not %s" r (operand_text opnd));
      (wrap ctx e.espan (Reg r) ty, ty)
  | If_expr (cond, then_b, else_b) ->
      lower_if ctx env ~expected e cond then_b else_b

(* Resolve a string-typed expression to (ptr operand text, byte
   length).  Unit 2 strings are literals or let-bound literals, so
   the length is always compile-time known; anything else is a loud
   error. *)
and string_operand ctx env (e : expr) : string * int =
  match e.edesc with
  | String_lit s -> (string_const ctx s, String.length s)
  | Ident name ->
      let (reg, ty, _pinned) = lookup_env e.espan env name in
      if ty <> Sa_types.Ptr then
        err e.espan
          (Printf.sprintf
             "expected a string, but '%s' has type %s" name (ty_name ty));
      (match Hashtbl.find_opt ctx.str_info reg with
       | Some (len, _content) -> (reg, len)
       | None ->
           err e.espan
             (Printf.sprintf
                "string variable '%s' has no known literal length in sla \
                 unit 3" name))
  | _ ->
      err e.espan
        "expected a string literal or string variable in sla unit 3 \
         (string concatenation and computed strings are not in the subset)"

and lower_call ctx env (e : expr) name args =
  if name = "println" then begin
    (match args with
     | [ arg ] ->
         ctx.need_print_extern <- true;
         (match arg.edesc with
          | String_lit s ->
              let text = string_const ctx (s ^ "\n") in
              emit ctx
                (Printf.sprintf "call @sa_print_bytes(%s, %d)" text
                   (String.length s + 1))
          | _ ->
              let (text, len) = string_operand ctx env arg in
              emit ctx
                (Printf.sprintf "call @sa_print_bytes(%s, %d)" text len);
              let nl = string_const ctx "\n" in
              emit ctx (Printf.sprintf "call @sa_print_bytes(%s, 1)" nl));
         (Imm "0", Sa_types.Void)
     | _ ->
         err e.espan
           "println takes exactly one string argument in sla unit 3")
  end else if name = "str_eq" then begin
    (match args with
     | [ a; b ] ->
         ctx.need_str_eq_helper <- true;
         let (ta, la) = string_operand ctx env a in
         let (tb, lb) = string_operand ctx env b in
         let r = fresh_reg ctx in
         emit ctx
           (Printf.sprintf "%s = call @__sla_str_eq(%s, %d, %s, %d)" r ta
              la tb lb);
         (Reg r, Sa_types.I1)
     | _ ->
         err e.espan
           "str_eq takes exactly two string arguments in sla unit 3")
  end else if name = "panic" then begin
    (match args with
     | [ code ] ->
         let (opnd, _ty) =
           lower_expr ctx env ~expected:(Some Sa_types.I64) code
         in
         emit_terminator ctx (Printf.sprintf "panic(%s)" (operand_text opnd));
         (Imm "0", Sa_types.I32)
     | _ -> err e.espan "panic takes exactly one argument in sla unit 3")
  end else begin
    match Hashtbl.find_opt ctx.sigs name with
    | None ->
        err e.espan
          (Printf.sprintf
             "call to undefined function '%s' (imports are not resolved in sla unit 3)"
             name)
    | Some f ->
        if List.length args <> List.length f.params then
          err e.espan
            (Printf.sprintf "function '%s' expects %d arguments, got %d"
               name (List.length f.params) (List.length args));
        let arg_texts =
          List.map2
            (fun (p : param) arg ->
               let (opnd, ty) =
                 lower_expr ctx env ~expected:(Some p.pty) arg
               in
               if ty <> p.pty then
                 err arg.espan
                   (Printf.sprintf
                      "argument for '%s' has type %s, expected %s" p.pname
                      (ty_name ty) (ty_name p.pty));
               operand_text opnd)
            f.params args
        in
        let call_text =
          Printf.sprintf "call @%s(%s)" name (String.concat ", " arg_texts)
        in
        if f.ret_ty = Sa_types.Void then begin
          emit ctx call_text;
          (Imm "0", Sa_types.Void)
        end else begin
          let r = fresh_reg ctx in
          emit ctx (Printf.sprintf "%s = %s" r call_text);
          (Reg r, f.ret_ty)
        end
  end


and lower_binary ctx env ~expected (e : expr) op a b =
  match op with
  | And | Or -> lower_logical ctx env e op a b
  | Eq | Ne | Lt | Le | Gt | Ge ->
      let ty =
        match (static_ty ctx env a, static_ty ctx env b) with
        | Some t, _ -> t
        | None, Some t -> t
        | None, None -> Sa_types.I32
      in
      if not (is_integer_ty ty || ty = Sa_types.I1) then
        err e.espan
          "comparison operands must be integers or bools (compare strings \
           with str_eq)";
      let (oa, ta) = lower_expr ctx env ~expected:(Some ty) a in
      let (ob, tb) = lower_expr ctx env ~expected:(Some ty) b in
      if ta <> ty || tb <> ty then
        err e.espan "comparison operand type mismatch";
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
      (Reg r, Sa_types.I1)
  | Add | Sub | Mul | Div | Rem | Bit_and | Bit_or | Bit_xor | Shl | Shr ->
      let ty =
        match (expected, static_ty ctx env a, static_ty ctx env b) with
        | Some t, _, _ -> t
        | None, Some t, _ -> t
        | None, None, Some t -> t
        | None, None, None -> Sa_types.I32
      in
      if not (is_integer_ty ty) then
        err e.espan "arithmetic operands must be integers";
      let (oa, ta) = lower_expr ctx env ~expected:(Some ty) a in
      let rhs_expected =
        match op with Shl | Shr -> Some Sa_types.I64 | _ -> Some ty
      in
      let (ob, tb) = lower_expr ctx env ~expected:rhs_expected b in
      if ta <> ty then err a.espan "arithmetic operand type mismatch";
      (match op with
       | Shl | Shr -> if not (is_integer_ty tb) then err b.espan "shift amount must be an integer"
       | _ -> if tb <> ty then err b.espan "arithmetic operand type mismatch");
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
      (wrap ctx e.espan (Reg r) ty, ty)

and lower_logical ctx env (e : expr) op a b =
  let result = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = 0 as i32" result);
  let (oa, ta) = lower_expr ctx env ~expected:(Some Sa_types.I1) a in
  if ta <> Sa_types.I1 && not (is_integer_ty ta) then
    err a.espan "logical operands must be bools";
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
  let (ob, tb) = lower_expr ctx env ~expected:(Some Sa_types.I1) b in
  if tb <> Sa_types.I1 && not (is_integer_ty tb) then
    err b.espan "logical operands must be bools";
  let cb = ensure_reg ctx ob Sa_types.I32 in
  emit ctx (Printf.sprintf "%s = %s" result (operand_text cb));
  emit_label ctx l_end;
  ignore e;
  (Reg result, Sa_types.I1)

and lower_if ctx env ~expected (e : expr) cond then_b else_b =
  let (oc, tc) = lower_expr ctx env ~expected:(Some Sa_types.I1) cond in
  if tc <> Sa_types.I1 && not (is_integer_ty tc) then
    err cond.espan "if condition must be a bool";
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
         | None -> Sa_types.Void)
  in
  if result_ty = Sa_types.Ptr then
    err e.espan
      "string values in if expressions are not in the sla unit 3 subset";
  let result =
    if result_ty = Sa_types.Void then None
    else begin
      let r = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as %s" r (ty_name result_ty));
      Some r
    end
  in
  (match else_b with
   | Some _ ->
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text cc) l_then l_else)
   | None ->
       if result_ty <> Sa_types.Void then
         err e.espan "if expression without else used as a value";
       emit_terminator ctx
         (Printf.sprintf "br %s -> %s, %s" (operand_text cc) l_then l_end));
  emit_label ctx l_then;
  lower_block_into ctx env then_b result result_ty;
  if not (block_diverges then_b) then
    emit_terminator ctx (Printf.sprintf "jmp %s" l_end);
  (match else_b with
   | Some eb ->
       emit_label ctx l_else;
       lower_block_into ctx env eb result result_ty;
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
   | Some r -> (Reg r, result_ty)
   | None -> (Imm "0", Sa_types.Void))

and lower_block_into ctx env (b : block) result result_ty =
  let (env', _ret) = lower_stmts ctx env b.stmts in
  match (b.tail, result) with
  | Some t, Some r ->
      let (opnd, ty) = lower_expr ctx env' ~expected:(Some result_ty) t in
      if ty <> result_ty then
        err t.espan "if branch tail type mismatch";
      let wrapped = wrap ctx t.espan opnd result_ty in
      emit ctx (Printf.sprintf "%s = %s" r (operand_text wrapped))
  | Some t, None ->
      let (_opnd, _ty) = lower_expr ctx env' ~expected:None t in
      ()
  | None, Some _ ->
      (* Branch yields no value: acceptable only when the branch
         definitely diverges (return/panic/break/continue);
         otherwise the pre-initialised 0 would silently invent a
         value. *)
      if not (block_diverges b) then
        err Sla_error.dummy_span
          "if branch used as a value must end with a tail expression or return"
  | None, None -> ()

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
    | _ -> false
  and in_expr (e : expr) =
    match e.edesc with
    | If_expr (_, t, el) ->
        in_block t
        || (match el with Some b -> in_block b | None -> false)
    | Binary (_, a, b) -> in_expr a || in_expr b
    | Unary (_, e') -> in_expr e'
    | Call (_, args) -> List.exists in_expr args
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
      (match ann with
       | Some t when t <> ty ->
           err s.sspan
             (Printf.sprintf "let '%s' annotated %s but value has type %s"
                name (ty_name t) (ty_name ty))
       | _ -> ());
      if ty = Sa_types.Void then
        err s.sspan "cannot bind a void value";
      if ty = Sa_types.Ptr then begin
        (* String binding: the env reg is the [&SLA_STR_n] operand
           text itself; no SA instruction materialises it. *)
        let (text, _len) = string_operand ctx env value in
        ((name, (text, ty, false)) :: env, false)
      end else begin
        ctx.reg_counter <- ctx.reg_counter + 1;
        let reg = Printf.sprintf "%s_%d" name ctx.reg_counter in
        (match opnd with
         | Imm txt -> emit ctx (Printf.sprintf "%s = %s as %s" reg txt (ty_name ty))
         | Reg r ->
             if r <> reg then emit ctx (Printf.sprintf "%s = %s" reg r));
        ((name, (reg, ty, false)) :: env, false)
      end
  | Assign (name, value) ->
      let (old_reg, ty, pinned) = lookup_env s.sspan env name in
      let (opnd, vty) = lower_expr ctx env ~expected:(Some ty) value in
      if vty <> ty then err s.sspan "assignment type mismatch";
      if ty = Sa_types.Ptr then begin
        if ctx.loops <> [] then
          err s.sspan
            "assignment to a string variable inside a loop is not in \
             the sla unit 3 subset";
        let (text, _len) = string_operand ctx env value in
        ((name, (text, ty, false)) :: env, false)
      end else if pinned then begin
        (match opnd with
         | Imm txt ->
             emit ctx (Printf.sprintf "%s = %s as %s" old_reg txt (ty_name ty))
         | Reg r ->
             if r <> old_reg then
               emit ctx (Printf.sprintf "%s = %s" old_reg r));
        (env, false)
      end else begin
        ctx.reg_counter <- ctx.reg_counter + 1;
        let reg = Printf.sprintf "%s_%d" name ctx.reg_counter in
        (match opnd with
         | Imm txt -> emit ctx (Printf.sprintf "%s = %s as %s" reg txt (ty_name ty))
         | Reg r -> if r <> reg then emit ctx (Printf.sprintf "%s = %s" reg r));
        ((name, (reg, ty, false)) :: env, false)
      end
  | Return value ->
      (match (value, ctx.cur_ret) with
       | None, Sa_types.Void -> emit_terminator ctx "return"
       | None, _ -> err s.sspan "return without a value in a non-void function"
       | Some _, Sa_types.Void -> err s.sspan "return with a value in a void function"
       | Some e, ret ->
           let (opnd, ty) = lower_expr ctx env ~expected:(Some ret) e in
           if ty <> ret then err s.sspan "return type mismatch";
           let wrapped = wrap ctx s.sspan opnd ret in
           emit_terminator ctx (Printf.sprintf "return %s" (operand_text wrapped)));
      (env, true)
  | Expr_stmt e ->
      let (_opnd, _ty) = lower_expr ctx env ~expected:None e in
      (env, stmt_diverges s)
  | Block_stmt b ->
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
      let (oc, tc) = lower_expr ctx env' ~expected:(Some Sa_types.I1) cond in
      if tc <> Sa_types.I1 && not (is_integer_ty tc) then
        err cond.espan "while condition must be a bool";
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
      let ty =
        match (static_ty ctx env lo, static_ty ctx env hi) with
        | Some t, _ -> t
        | None, Some t -> t
        | None, None -> Sa_types.I32
      in
      if not (is_integer_ty ty) then
        err s.sspan "for range bounds must be integers";
      let (olo, tlo) = lower_expr ctx env ~expected:(Some ty) lo in
      let (ohi, thi) = lower_expr ctx env ~expected:(Some ty) hi in
      if tlo <> ty || thi <> ty then
        err s.sspan "for range bound type mismatch";
      ctx.reg_counter <- ctx.reg_counter + 1;
      let slot = Printf.sprintf "%s_slot_%d" name ctx.reg_counter in
      (match olo with
       | Imm txt ->
           emit ctx (Printf.sprintf "%s = %s as %s" slot txt (ty_name ty))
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
      emit ctx (Printf.sprintf "%s = %s" var_reg slot);
      let body_env = (name, (var_reg, ty, true)) :: env' in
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
        let wrapped = wrap ctx s.sspan (Reg nxt) ty in
        emit ctx (Printf.sprintf "%s = %s" slot (operand_text wrapped));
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
  check_lowerable_ty f.fspan f.ret_ty;
  List.iter (fun (p : param) -> check_lowerable_ty f.fspan p.pty) f.params;
  ctx.cur_ret <- f.ret_ty;
  ctx.cur_fname <- f.fname;
  let param_text =
    String.concat ", "
      (List.map
         (fun (p : param) -> Printf.sprintf "%s: %s" p.pname (ty_name p.pty))
         f.params)
  in
  if f.is_extern then begin
    Buffer.add_string ctx.out
      (Printf.sprintf "@extern %s(%s) -> %s\n\n" f.fname param_text
         (ty_name f.ret_ty))
  end else begin
    Buffer.add_string ctx.out
      (Printf.sprintf "@%s(%s) -> %s:\n" f.fname param_text (ty_name f.ret_ty));
    emit_label ctx "L_ENTRY";
    let env =
      List.map (fun (p : param) -> (p.pname, (p.pname, p.pty, false))) f.params
    in
    let (env', diverged) = lower_stmts ctx env f.body.stmts in
    if not diverged then begin
      match (f.body.tail, f.ret_ty) with
      | Some t, ret when ret <> Sa_types.Void ->
          let (opnd, ty) = lower_expr ctx env' ~expected:(Some ret) t in
          if ty <> ret then err t.espan "function tail type mismatch";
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
  let ctx =
    { sigs; out = Buffer.create 4096; reg_counter = 0; label_counter = 0;
      cur_ret = Sa_types.Void; cur_fname = ""; diverged = false;
      consts = Hashtbl.create 16; const_order = [];
      str_info = Hashtbl.create 16;
      need_print_extern = false; need_str_eq_helper = false; loops = [] }
  in
  List.iter
    (fun d ->
       match d with
       | Func f -> lower_func ctx f
       | Test t -> lower_test ctx t
       | Import _ -> ())
    prog.decls;
  let head = Buffer.create 1024 in
  Buffer.add_string head
    "// generated by ocaml-sci sla frontend unit 3 (sla -> sa)\n";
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
  Buffer.contents head ^ Buffer.contents ctx.out
