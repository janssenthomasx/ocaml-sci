(* SLA -> SA text lowering for the unit-4 subset.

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

let ty_name = Sa_types.prim_type_name

let check_lowerable_ty span ty =
  if not (is_integer_ty ty || ty = Sa_types.I1 || ty = Sa_types.Void) then
    err span
      (Printf.sprintf
         "type '%s' is not in the sla unit 4 subset (integer/bool/void \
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
  | Call ("format", _) -> Some Sa_types.Ptr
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
      err e.espan "float literals are not in the sla unit 4 subset"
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
                 unit 4" name))
  | Call ("format", _) ->
      err e.espan
        "format(...) as a value is not in the sla unit 4 subset \
         (computed strings are a later unit; use format(...) directly \
         as println's argument)"
  | _ ->
      err e.espan
        "expected a string literal or string variable in sla unit 4 \
         (string concatenation and computed strings are not in the subset)"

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
                   "format placeholder '%s' is not in the sla unit 4 \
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
    | Some Sa_types.Ptr ->
        let (t, l) = string_operand ctx env a in
        `Str (t, l)
    | _ ->
        let (opnd, ty) = lower_expr ctx env ~expected:None a in
        (match ty with
         | Sa_types.I1 ->
             ctx.need_print_bool <- true;
             `Bool opnd
         | t when is_integer_ty t ->
             if is_signed_ty t then begin
               ctx.need_print_i64 <- true;
               `I64 (opnd, t)
             end else begin
               ctx.need_print_u64 <- true;
               `U64 (opnd, t)
             end
         | Sa_types.F64 ->
             err a.espan
               "float values in format println are not in the sla \
                unit 4 subset"
         | _ ->
             err a.espan
               (Printf.sprintf
                  "a value of type %s cannot be printed with {} in \
                   sla unit 4"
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
                  (Printf.sprintf "call @sa_print_bytes(%s, %d)" t l)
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

and lower_call ctx env (e : expr) name args =
  if name = "println" then begin
    let newline () =
      let nl = string_const ctx "\n" in
      emit ctx (Printf.sprintf "call @sa_print_bytes(%s, 1)" nl)
    in
    (match args with
     | [] ->
         err e.espan "println takes at least one argument in sla unit 4"
     | [ { edesc = Call ("format", fargs); _ } ] ->
         (match fargs with
          | { edesc = String_lit fmt; _ } :: rest ->
              lower_format_print ctx env e.espan fmt rest;
              newline ()
          | _ ->
              err e.espan
                "format(...) takes a string literal format as its \
                 first argument in sla unit 4");
         (Imm "0", Sa_types.Void)
     | [ arg ] ->
         ctx.need_print_extern <- true;
         (match arg.edesc with
          | String_lit s ->
              lower_format_print ctx env e.espan s [];
              newline ()
          | _ ->
              let (text, len) = string_operand ctx env arg in
              emit ctx
                (Printf.sprintf "call @sa_print_bytes(%s, %d)" text len);
              newline ());
         (Imm "0", Sa_types.Void)
     | fmt_arg :: rest ->
         (match fmt_arg.edesc with
          | String_lit fmt ->
              lower_format_print ctx env e.espan fmt rest;
              newline ()
          | _ ->
              err fmt_arg.espan
                "println format string must be a string literal in \
                 sla unit 4");
         (Imm "0", Sa_types.Void))
  end else if name = "format" then begin
    err e.espan
      "format(...) as a value is not in the sla unit 4 subset \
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
           (Printf.sprintf "%s = call @__sla_str_eq(%s, %d, %s, %d)" r ta
              la tb lb);
         (Reg r, Sa_types.I1)
     | _ ->
         err e.espan
           "str_eq takes exactly two string arguments in sla unit 4")
  end else if name = "panic" then begin
    (match args with
     | [ code ] ->
         let (opnd, _ty) =
           lower_expr ctx env ~expected:(Some Sa_types.I64) code
         in
         emit_terminator ctx (Printf.sprintf "panic(%s)" (operand_text opnd));
         (Imm "0", Sa_types.I32)
     | _ -> err e.espan "panic takes exactly one argument in sla unit 4")
  end else begin
    match Hashtbl.find_opt ctx.sigs name with
    | None ->
        err e.espan
          (Printf.sprintf
             "call to undefined function '%s' (not defined in this \
              program; sla unit 4 resolves imports sa_std/fmt.sai, \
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
  let v = copy_operand ctx e.espan cb Sa_types.I1 in
  emit ctx (Printf.sprintf "%s = %s" result (operand_text v));
  emit_label ctx l_end;
  ignore e;
  (Reg result, Sa_types.I1)

and lower_if ctx env ~expected (e : expr) cond then_b else_b =
  (* Variables assigned inside a branch that resolve to bindings
     outside it must write through to the outer slot: branch
     environments are discarded at the join, so unpinned
     assignments (fresh-slot renaming) would be lost.  Pinning
     makes branch assignments write the shared slot, as loop
     bodies already do for carried variables. *)
  let carried =
    collect_carried env then_b
    @ (match else_b with
       | Some b -> collect_carried env b
       | None -> [])
  in
  let env = pin_env env carried in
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
      "string values in if expressions are not in the sla unit 4 subset";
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
      let v = copy_operand ctx t.espan opnd result_ty in
      emit ctx (Printf.sprintf "%s = %s" r (operand_text v))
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
        let v = copy_operand ctx s.sspan opnd ty in
        (match v with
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
             the sla unit 4 subset";
        let (text, _len) = string_operand ctx env value in
        ((name, (text, ty, false)) :: env, false)
      end else if pinned then begin
        let v = copy_operand ctx s.sspan opnd ty in
        (match v with
         | Imm txt ->
             emit ctx (Printf.sprintf "%s = %s as %s" old_reg txt (ty_name ty))
         | Reg r ->
             if r <> old_reg then
               emit ctx (Printf.sprintf "%s = %s" old_reg r));
        (env, false)
      end else begin
        ctx.reg_counter <- ctx.reg_counter + 1;
        let reg = Printf.sprintf "%s_%d" name ctx.reg_counter in
        let v = copy_operand ctx s.sspan opnd ty in
        (match v with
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
      let vlo = copy_operand ctx s.sspan olo ty in
      (match vlo with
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
      let vslot = copy_operand ctx s.sspan (Reg slot) ty in
      emit ctx (Printf.sprintf "%s = %s" var_reg (operand_text vslot));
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

(* Referee stdlib import surfaces the unit-4 subset implements:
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
                  "import \"%s\" is not resolved in sla unit 4 \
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
