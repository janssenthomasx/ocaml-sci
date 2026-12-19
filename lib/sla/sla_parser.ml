(* SLA parser for the unit-6 subset (see Sla_ast).  Grammar shapes
   follow the referee parser (sa_plugin_sla src/parser.zig):
   [fn]/[struct]/[enum]/[impl] declarations, [name: type]
   parameters and [-> type] returns, [let]/[return] statements,
   [while]/[for] loops, expression-oriented blocks with an
   optional tail expression, struct literals with the [..base]
   update form, enum literals ([E::V], [E::V { ... }],
   [E::V(...)]) , field/method postfix chains, [match] with
   variant patterns and guards, [switch] with a [default] arm,
   and Rust-like operator precedence.  A token pre-scan
   collects the program's struct/enum names so struct literals
   and named types parse unambiguously (the referee parser
   keeps the same registry).  Constructs outside the subset
   fail with a named "not in sla unit 7 subset" error at the
   offending token. *)

open Sla_ast

type state = {
  toks : Sla_lexer.token array;
  mutable pos : int;
  struct_names : string list;
  enum_names : string list;
  generic_fn_names : string list;
  (* type parameters of the generic declaration currently
     being parsed (unit 13); empty outside one *)
  mutable tparams : string list;
  (* borrow-return origin annotation captured while parsing
     a return type (unit 21 S4b-2): [parse_ty] records the
     [&[T][owner]] owner here; function/method parsing
     resets it before the return type and reads it after *)
  mutable slice_origin : string option;
  (* (enum, variant, payload kind) from the token pre-scan;
     a fieldless variant must not swallow a following [{]
     (e.g. an [if] block after [e == E::A]). *)
  variant_kinds : (string * string * [ `Unit | `Struct | `Tuple ]) list;
  (* macro names declared so far in this file (unit 21 S3a);
     a second declaration of one name is a Redeclaration.
     Cross-file duplicates (imports splice several files into
     one program) are caught again when the lowering builds
     its macro registry. *)
  mutable macro_names : string list;
}

let cur st = st.toks.(st.pos)
let kind st = (cur st).Sla_lexer.kind
let span st = (cur st).Sla_lexer.span

let advance st = if st.pos < Array.length st.toks - 1 then st.pos <- st.pos + 1

let err st msg = Sla_error.error (span st) msg

let expect_sym st sym what =
  match kind st with
  | Sla_lexer.Symbol s when s = sym -> advance st
  | _ ->
      err st
        (Printf.sprintf "expected %s, found %s" what
           (Sla_lexer.describe (cur st)))

let accept_sym st sym =
  match kind st with
  | Sla_lexer.Symbol s when s = sym -> advance st; true
  | _ -> false

let accept_kw st kw =
  match kind st with
  | Sla_lexer.Keyword k when k = kw -> advance st; true
  | _ -> false

let expect_kw st kw =
  if not (accept_kw st kw) then
    err st
      (Printf.sprintf "expected '%s', found %s" kw
         (Sla_lexer.describe (cur st)))

let expect_ident st what =
  match kind st with
  | Sla_lexer.Ident s -> advance st; s
  | _ ->
      err st
        (Printf.sprintf "expected %s, found %s" what
           (Sla_lexer.describe (cur st)))

let unsupported st what =
  err st (what ^ " is not in the sla unit 7 subset")

(* Decode a raw string lexeme (quotes included).  Only the escapes
   the unit-1 surface needs; anything else is a loud error. *)
let decode_string st raw =
  let n = String.length raw in
  let buf = Buffer.create (max 0 (n - 2)) in
  let rec go i =
    if i < n - 1 then begin
      match raw.[i] with
      | '\\' ->
          if i + 1 >= n - 1 then err st "unterminated string escape";
          (match raw.[i + 1] with
           | 'n' -> Buffer.add_char buf '\n'; go (i + 2)
           | 't' -> Buffer.add_char buf '\t'; go (i + 2)
           | 'r' -> Buffer.add_char buf '\r'; go (i + 2)
           | '0' -> Buffer.add_char buf '\000'; go (i + 2)
           | '\\' -> Buffer.add_char buf '\\'; go (i + 2)
           | '"' -> Buffer.add_char buf '"'; go (i + 2)
           | '\'' -> Buffer.add_char buf '\''; go (i + 2)
           | c -> err st (Printf.sprintf "unsupported string escape '\\%c'" c))
      | c -> Buffer.add_char buf c; go (i + 1)
    end
  in
  go 1;
  Buffer.contents buf

let prim_of_name = function
  | "i1" -> Some Sa_types.I1
  | "i8" -> Some Sa_types.I8 | "i16" -> Some Sa_types.I16
  | "i32" -> Some Sa_types.I32
  | "i64" | "int" | "isize" -> Some Sa_types.I64
  | "u8" -> Some Sa_types.U8 | "u16" -> Some Sa_types.U16
  | "u32" -> Some Sa_types.U32
  | "u64" | "usize" -> Some Sa_types.U64
  | "f32" -> Some Sa_types.F32 | "f64" | "float" -> Some Sa_types.F64
  | "bool" -> Some Sa_types.I1
  | "void" -> Some Sa_types.Void
  | "ptr" | "string" | "String" -> Some Sa_types.Ptr
  | _ -> None

(* Array length: a plain decimal literal (underscores allowed).
   The cap keeps whole-array copy unrolling bounded; referee
   fixed arrays in the corpus are far below it. *)
let parse_array_len st =
  match kind st with
  | Sla_lexer.Int_lit lexeme ->
      advance st;
      let clean =
        String.concat "" (String.split_on_char '_' lexeme)
      in
      (match int_of_string_opt clean with
       | Some n when n >= 0 && n <= 8192 -> n
       | _ ->
           err st
             (Printf.sprintf
                "array length '%s' is not in the sla unit 7 subset \
                 (decimal length 0..8192)"
                lexeme))
  | _ ->
      err st
        (Printf.sprintf "expected an array length, found %s"
           (Sla_lexer.describe (cur st)))

(* Consume the closing [>] of a generic argument list.  The
   lexer folds [>>] into one token; split it so nested
   applications ([Vec<Vec<T>>], [Option<Vec<T>>]) close one
   bracket at a time. *)
let expect_gt st what =
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Greater_than -> advance st
  | Sla_lexer.Symbol Sla_lexer.Greater_greater ->
      st.toks.(st.pos) <-
        { (cur st) with
          Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.Greater_than }
  | _ ->
      err st
        (Printf.sprintf "expected '>' after %s, found %s" what
           (Sla_lexer.describe (cur st)))

let rec parse_ty ?(sugar_ok = true) st =
  let ty = parse_ty_primary ~sugar_ok st in
  (* Fallible sugar [T!] (unit 21 slice S2): [Result<T, i32>].
     The sugar exists only in return position: in parameter
     position it would claim a calling convention the ABI
     does not have, so it is rejected loudly there
     (referee neg_fallible_sugar_param). *)
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Bang ->
      if not sugar_ok then
        err st
          "fallible sugar (T!) in parameter position is not in \
           the sla unit 21 subset (the sugar exists only in \
           return position; write Result<T, i32> for a fallible \
           parameter)";
      advance st;
      Generic_ty ("Result", [ ty; Prim Sa_types.I32 ])
  | _ -> ty

and parse_ty_primary ?(sugar_ok = true) st =
  match kind st with
  | Sla_lexer.Ident "Box"
    when not (List.mem "Box" st.struct_names) ->
      (* Builtin [Box<T>] (unit 21 S2a2); a user-declared
         generic struct named [Box] keeps the generic-struct
         route below. *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st "Box element type";
           Box_ty elem
       | _ ->
           err st
             "bare 'Box' without an element type is not in the \
              sla unit 21 subset (write Box<T>)")
  | Sla_lexer.Ident "RefCell"
    when not (List.mem "RefCell" st.struct_names) ->
      (* Builtin [RefCell<T>] (unit 21 S3a L5); a user-declared
         generic struct named [RefCell] keeps the
         generic-struct route below. *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st "RefCell element type";
           Refcell_ty elem
       | _ ->
           err st
             "bare 'RefCell' without an element type is not in \
              the sla unit 21 subset (write RefCell<T>)")
  | Sla_lexer.Ident "Vec" ->
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st "Vec element type";
           Vec_ty elem
       | Sla_lexer.Symbol Sla_lexer.Bang ->
           (* Bare [Vec!] (the fallible ABI fixture): keep a
              placeholder element so the fallible payload gate
              can reject it at the extern declaration with its
              own diagnostic. *)
           Vec_ty (Prim Sa_types.I64)
       | _ ->
           err st
             "bare 'Vec' without an element type is not in the \
              sla unit 8 subset (write Vec<T>)")
  | Sla_lexer.Ident name ->
      advance st;
      (match prim_of_name name with
       | Some _ when name = "ptr" -> Raw_ptr
       | Some t -> Prim t
       | None ->
           if List.mem name st.tparams then Ty_var name
           else
             (match kind st with
              | Sla_lexer.Symbol Sla_lexer.Less_than ->
                  if
                    List.mem name st.struct_names
                    || name = "Option" || name = "Result"
                  then begin
                    advance st;
                    let args = parse_ty_args ~sugar_ok st in
                    expect_gt st
                      (Printf.sprintf "%s type arguments" name);
                    Generic_ty (name, args)
                  end else
                    unsupported st
                      (Printf.sprintf "generic types (%s<...>)" name)
              | _ ->
                  if List.mem name st.struct_names then Struct_ty name
                  else if List.mem name st.enum_names then Enum_ty name
                  else if name = "Option" || name = "Result" then
                    err st
                      (Printf.sprintf
                         "bare '%s' without type arguments is not \
                          in the sla unit 13 subset (write %s<T>)"
                         name name)
                  else
                    err st
                      (Printf.sprintf
                         "type '%s' is not declared in this program \
                          (sla unit 13 types are integer/bool/void, \
                          fixed arrays, Vec<T>, Option<T>, generic \
                          struct applications, and declared \
                          struct/enum types)"
                         name)))

  | Sla_lexer.Symbol Sla_lexer.L_bracket ->
      advance st;
      let elem =
        match kind st with
        | Sla_lexer.Ident name ->
            (match prim_of_name name with
             | Some t ->
                 (* Preserve the pre-unit-21 element reading: a
                    primitive name (including [ptr]/[string]) is
                    the primitive element type. *)
                 advance st; Prim t
             | None -> parse_ty ~sugar_ok st)
        | Sla_lexer.Symbol Sla_lexer.L_bracket ->
            unsupported st "nested array types ([[T; N]; M])"
        | _ ->
            err st
              (Printf.sprintf "expected an array element type, found %s"
                 (Sla_lexer.describe (cur st)))
      in
      expect_sym st Sla_lexer.Semicolon "';' in array type";
      let n = parse_array_len st in
      expect_sym st Sla_lexer.R_bracket "']' after array type";
      Array_ty (elem, n)
  | Sla_lexer.Symbol Sla_lexer.Ampersand ->
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.L_bracket ->
           (* Slice type [&[T]] / [&[T][owner]] (unit 21 S2). *)
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_sym st Sla_lexer.R_bracket "']' after slice element type";
           (match kind st with
            | Sla_lexer.Symbol Sla_lexer.L_bracket ->
                advance st;
                st.slice_origin <-
                  Some (expect_ident st "a slice owner name");
                expect_sym st Sla_lexer.R_bracket
                  "']' after slice owner"
            | _ -> ());
           Slice_ty elem
       | _ -> Ref_ty (parse_ty ~sugar_ok st))
  | _ ->
      err st
        (Printf.sprintf "expected a type, found %s"
           (Sla_lexer.describe (cur st)))

and parse_ty_args ?(sugar_ok = true) st =
  let first = parse_ty ~sugar_ok st in
  let rec rest acc =
    if accept_sym st Sla_lexer.Comma then rest (parse_ty ~sugar_ok st :: acc)
    else List.rev acc
  in
  rest [ first ]

let int_suffix_ty st lexeme =
  (* Strip a trailing type suffix (i32/u64/...) from a decimal or hex
     lexeme, mirroring the referee parser's suffix validation. *)
  let suffixes =
    [ ("i8", Sa_types.I8); ("i16", Sa_types.I16); ("i32", Sa_types.I32);
      ("i64", Sa_types.I64); ("u8", Sa_types.U8); ("u16", Sa_types.U16);
      ("u32", Sa_types.U32); ("u64", Sa_types.U64);
      ("isize", Sa_types.I64); ("usize", Sa_types.U64) ]
  in
  let n = String.length lexeme in
  let rec try_suffix = function
    | [] -> None
    | (suf, ty) :: rest ->
        let m = String.length suf in
        if n > m && String.sub lexeme (n - m) m = suf then Some ty
        else try_suffix rest
  in
  match try_suffix suffixes with
  | Some _ as r -> r
  | None ->
      (* Reject other trailing letters loudly (e.g. [1e] from a
         malformed exponent, [12abc]). *)
      let is_hex =
        n > 2 && lexeme.[0] = '0' && (lexeme.[1] = 'x' || lexeme.[1] = 'X')
      in
      let digit_ok c =
        if is_hex then
          (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
          || (c >= 'A' && c <= 'F') || c = '_'
        else (c >= '0' && c <= '9') || c = '_'
      in
      let body = if is_hex then String.sub lexeme 2 (n - 2) else lexeme in
      let rec all_digits i =
        i >= String.length body || (digit_ok body.[i] && all_digits (i + 1))
      in
      if body = "" || not (all_digits 0) then
        err st (Printf.sprintf "invalid integer literal '%s'" lexeme);
      None

(* Ternary [c ? a : b] desugars to an if-expression (referee
   demo 185_nested_ternary); right-associative, lowest
   precedence. *)
let rec parse_expr st =
  let cond = parse_binary st 0 in
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Question_mark ->
      let sp = span st in
      advance st;
      let then_e = parse_expr st in
      expect_sym st Sla_lexer.Colon "':' in ternary expression";
      let else_e = parse_expr st in
      { edesc =
          If_expr
            (cond, { stmts = []; tail = Some then_e },
             Some { stmts = []; tail = Some else_e });
        espan = sp }
  | _ -> cond

and binop_of st =
  match kind st with
  | Sla_lexer.Symbol s ->
      (match s with
       | Sla_lexer.Pipe_pipe -> Some (Or, 1)
       | Sla_lexer.Amp_amp -> Some (And, 2)
       | Sla_lexer.Equal_equal -> Some (Eq, 3)
       | Sla_lexer.Bang_equal -> Some (Ne, 3)
       | Sla_lexer.Less_than -> Some (Lt, 3)
       | Sla_lexer.Less_equal -> Some (Le, 3)
       | Sla_lexer.Greater_than -> Some (Gt, 3)
       | Sla_lexer.Greater_equal -> Some (Ge, 3)
       | Sla_lexer.Pipe -> Some (Bit_or, 4)
       | Sla_lexer.Caret -> Some (Bit_xor, 5)
       | Sla_lexer.Ampersand -> Some (Bit_and, 6)
       | Sla_lexer.Less_less -> Some (Shl, 7)
       | Sla_lexer.Greater_greater -> Some (Shr, 7)
       | Sla_lexer.Plus -> Some (Add, 8)
       | Sla_lexer.Minus -> Some (Sub, 8)
       | Sla_lexer.Asterisk -> Some (Mul, 9)
       | Sla_lexer.Slash -> Some (Div, 9)
       | Sla_lexer.Percent -> Some (Rem, 9)
       | _ -> None)
  | _ -> None

and parse_binary st min_prec =
  let lhs = ref (parse_unary st) in
  let rec loop () =
    match binop_of st with
    | Some (op, prec) when prec >= min_prec ->
        let sp = span st in
        advance st;
        let rhs = parse_binary st (prec + 1) in
        lhs := { edesc = Binary (op, !lhs, rhs); espan = sp };
        loop ()
    | _ -> ()
  in
  loop ();
  !lhs

and parse_unary st =
  let sp = span st in
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Minus ->
      advance st;
      { edesc = Unary (Neg, parse_unary st); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Bang ->
      advance st;
      { edesc = Unary (Not, parse_unary st); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Caret ->
      (* [^place] borrow argument (unit 11).  Parsing accepts
         it in prefix position; lowering only supports it as
         a call argument against a [^] parameter and rejects
         every other position loudly.  The operand is a unary
         expression so [^*p] and [*^p] nest (unit 21 S3a L5). *)
      advance st;
      { edesc = Borrow (parse_unary st); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Ampersand ->
      (* [&place] borrow argument (unit 21 slice S2); lowering
         only supports it as a call argument against an [&]
         parameter or an extern out-parameter.  The operand
         is a unary expression so [&*p] / [&**b] nest
         (unit 21 S3a L5). *)
      advance st;
      { edesc = Ref (parse_unary st); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Asterisk ->
      (* [*e] dereference (unit 21 S3a L5): binds tighter
         than every binary operator and looser than postfix,
         so [*a.b] is [*(a.b)] and [**x] nests. *)
      advance st;
      { edesc = Deref (parse_unary st); espan = sp }
  | _ -> parse_postfix st

and parse_postfix st =
  let rec loop e =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Dot ->
        let sp = span st in
        advance st;
        (match kind st with
         | Sla_lexer.Int_lit lexeme ->
             (* Tuple field access [.N] (unit 21 S3a): the
                index form of the tuple-as-array desugar. *)
             advance st;
             let idx =
               { edesc = Int_lit (lexeme, None); espan = sp }
             in
             loop { edesc = Index (e, idx); espan = sp }
         | _ ->
        let field = expect_ident st "a field or method name" in
        (match kind st with
         | Sla_lexer.Symbol Sla_lexer.L_paren ->
             advance st;
             let args = parse_args st in
             expect_sym st Sla_lexer.R_paren "')'";
             loop { edesc = Method_call (e, field, args); espan = sp }
         | _ -> loop { edesc = Field (e, field); espan = sp }))
    | Sla_lexer.Symbol Sla_lexer.L_bracket ->
        let sp = span st in
        advance st;
        let idx = parse_expr st in
        (match kind st with
         | Sla_lexer.Symbol Sla_lexer.Range ->
             unsupported st "slice expressions (a[lo..hi])"
         | _ -> ());
        expect_sym st Sla_lexer.R_bracket "']' after index";
        loop { edesc = Index (e, idx); espan = sp }
    | Sla_lexer.Symbol Sla_lexer.L_paren ->
        (match e.edesc with
         | Ident name ->
             advance st;
             let args = parse_args st in
             expect_sym st Sla_lexer.R_paren "')'";
             loop { edesc = Call (name, args); espan = e.espan }
         | Closure _ ->
             (* Immediately-invoked closure literal (unit 12;
                referee #13). *)
             advance st;
             let args = parse_args st in
             expect_sym st Sla_lexer.R_paren "')'";
             loop { edesc = Apply (e, args); espan = e.espan }
         | Borrow ({ edesc = Closure _; _ } as lit) ->
             (* [^|x| ...](args): the move marker on a directly
                invoked literal. *)
             advance st;
             let args = parse_args st in
             expect_sym st Sla_lexer.R_paren "')'";
             loop { edesc = Apply (lit, args); espan = e.espan }
         | _ ->
             err st
               "call target must be a function name, a method, a \
                Type::name associated function, or a closure \
                literal in sla unit 12")
    | Sla_lexer.Keyword "as" ->
        let sp = span st in
        advance st;
        let ty = parse_ty st in
        loop { edesc = Cast (e, ty); espan = sp }
    | Sla_lexer.Symbol Sla_lexer.Question_mark ->
        (* [e?] try propagation vs the ternary [c ? a : b]
           (unit 21 S3a L5), mirroring the referee parser:
           speculatively parse a ternary then-branch; when a
           [:] follows, the [?] is the ternary's and is left
           for [parse_expr] (which owns the loosest
           precedence); otherwise the [?] is the postfix try
           operator and postfix chaining continues. *)
        let sp = span st in
        let saved_pos = st.pos in
        let saved_toks = Array.copy st.toks in
        let ternary_ok =
          try
            advance st;
            let _ = parse_expr st in
            (match kind st with
             | Sla_lexer.Symbol Sla_lexer.Colon -> true
             | _ -> false)
          with Sla_error.Error _ -> false
        in
        st.pos <- saved_pos;
        Array.blit saved_toks 0 st.toks 0 (Array.length saved_toks);
        if ternary_ok then e
        else begin
          advance st;
          loop { edesc = Try e; espan = sp }
        end
    | _ -> e
  in
  loop (parse_primary st)

and parse_args st =
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.R_paren -> []
  | _ ->
      let first = parse_expr st in
      let rec rest acc =
        if accept_sym st Sla_lexer.Comma then
          (match kind st with
           | Sla_lexer.Symbol Sla_lexer.R_paren -> List.rev acc
           | _ -> rest (parse_expr st :: acc))
        else List.rev acc
      in
      rest [ first ]

(* Named field initialisers inside [{ ... }] for struct literals
   and struct-payload enum literals: [name: expr] pairs with
   optional commas (the referee parser makes the comma
   optional), plus the struct-update tail [..base]. *)
and parse_field_inits st ~allow_update =
  expect_sym st Sla_lexer.L_brace "'{'";
  let fields = ref [] in
  let update = ref None in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | Sla_lexer.Symbol Sla_lexer.Range ->
        if not allow_update then
          err st
            "struct update (..base) is only allowed in struct \
             literals in sla unit 7";
        advance st;
        update := Some (parse_expr st);
        ignore (accept_sym st Sla_lexer.Comma);
        expect_sym st Sla_lexer.R_brace "'}' after struct update"
    | _ ->
        let name = expect_ident st "a field name" in
        expect_sym st Sla_lexer.Colon "':' after field name";
        let value = parse_expr st in
        fields := (name, value) :: !fields;
        ignore (accept_sym st Sla_lexer.Comma);
        loop ()
  in
  loop ();
  (List.rev !fields, !update)

(* Closure parameters (unit 12): [name] or [name: ty],
   comma-separated, mirroring the referee parser (a missing
   annotation is the referee's [infer] type). *)
and parse_closure_params st =
  let rec loop acc =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Pipe -> List.rev acc
    | _ ->
        let name = expect_ident st "a closure parameter name" in
        if List.exists (fun (p : closure_param) -> p.cpname = name) acc
        then
          err st
            (Printf.sprintf "duplicate closure parameter '%s'" name);
        let cpty =
          if accept_sym st Sla_lexer.Colon then Some (parse_ty st)
          else None
        in
        let acc = { cpname = name; cpty } :: acc in
        if accept_sym st Sla_lexer.Comma then loop acc else List.rev acc
  in
  loop []

(* A closure body is an expression (unit 12), as in the
   referee parser; block bodies do not parse there and are
   rejected loudly here. *)
and parse_closure_body st =
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.L_brace ->
      unsupported st "closure block bodies (|x| { ... })"
  | _ -> parse_expr st

and parse_primary st =
  let sp = span st in
  match kind st with
  | Sla_lexer.Int_lit lexeme ->
      advance st;
      let suf = int_suffix_ty st lexeme in
      { edesc = Int_lit (lexeme, suf); espan = sp }
  | Sla_lexer.Float_lit lexeme ->
      advance st;
      let clean =
        String.concat "" (String.split_on_char '_' lexeme)
      in
      (match float_of_string_opt clean with
       | Some f -> { edesc = Float_lit f; espan = sp }
       | None -> err st (Printf.sprintf "invalid float literal '%s'" lexeme))
  | Sla_lexer.String_lit raw ->
      advance st;
      { edesc = String_lit (decode_string st raw); espan = sp }
  | Sla_lexer.Ident "true" -> advance st; { edesc = Bool_lit true; espan = sp }
  | Sla_lexer.Ident "false" -> advance st; { edesc = Bool_lit false; espan = sp }
  | Sla_lexer.Ident name ->
      let next_kind =
        st.toks.(min (st.pos + 1) (Array.length st.toks - 1)).Sla_lexer.kind
      in
      (match next_kind with
       | Sla_lexer.Symbol Sla_lexer.Double_colon when name = "Option" ->
           (* [Option::Some(v)] / [Option::None] / [Option::None()]
              (unit 13) *)
           advance st;
           advance st;
           let member = expect_ident st "an Option constructor name" in
           (match member with
            | "Some" ->
                expect_sym st Sla_lexer.L_paren "'(' after Option::Some";
                let args = parse_args st in
                expect_sym st Sla_lexer.R_paren "')'";
                (match args with
                 | [ v ] -> { edesc = Some_ctor v; espan = sp }
                 | _ ->
                     err st
                       (Printf.sprintf
                          "Option::Some takes exactly one argument, \
                           got %d"
                          (List.length args)))
            | "None" ->
                (match kind st with
                 | Sla_lexer.Symbol Sla_lexer.L_paren ->
                     advance st;
                     expect_sym st Sla_lexer.R_paren
                       "')' after Option::None(";
                     { edesc = None_ctor; espan = sp }
                 | _ -> { edesc = None_ctor; espan = sp })
            | _ ->
                err st
                  (Printf.sprintf
                     "Option has no constructor '%s' in sla unit 13 \
                      (the constructors are Option::Some(v) and \
                      Option::None)"
                     member))
       | Sla_lexer.Symbol Sla_lexer.Double_colon when name = "Result" ->
           (* [Result::Ok(v)] / [Result::Err(v)] (unit 14) *)
           advance st;
           advance st;
           let member = expect_ident st "a Result constructor name" in
           (match member with
            | "Ok" | "Err" ->
                expect_sym st Sla_lexer.L_paren
                  (Printf.sprintf "'(' after Result::%s" member);
                let args = parse_args st in
                expect_sym st Sla_lexer.R_paren "')'";
                (match args with
                 | [ v ] ->
                     { edesc =
                         (if member = "Ok" then Ok_ctor v
                          else Err_ctor v);
                       espan = sp }
                 | _ ->
                     err st
                       (Printf.sprintf
                          "Result::%s takes exactly one argument, \
                           got %d"
                          member (List.length args)))
            | _ ->
                err st
                  (Printf.sprintf
                     "Result has no constructor '%s' in sla unit 14 \
                      (the constructors are Result::Ok(v) and \
                      Result::Err(v))"
                     member))
       | Sla_lexer.Symbol Sla_lexer.Double_colon ->
           (* [E::V] enum literal or [T::m(...)] associated call *)
           advance st;
           advance st;
           let member = expect_ident st "a variant or associated function name" in
           if List.mem name st.enum_names then begin
             let vkind : [ `Unit | `Struct | `Tuple | `Unknown ] =
               match
                 List.find_opt
                   (fun (en, vn, _) -> en = name && vn = member)
                   st.variant_kinds
               with
               | Some (_, _, k) -> (k :> [ `Unit | `Struct | `Tuple | `Unknown ])
               | None -> `Unknown
             in
             match (vkind, kind st) with
             | (`Struct | `Tuple | `Unknown),
               Sla_lexer.Symbol Sla_lexer.L_brace ->
                 let (fields, _) = parse_field_inits st ~allow_update:false in
                 { edesc = Enum_lit (name, member, fields); espan = sp }
             | (`Struct | `Tuple | `Unknown),
               Sla_lexer.Symbol Sla_lexer.L_paren ->
                 advance st;
                 let args = parse_args st in
                 expect_sym st Sla_lexer.R_paren "')'";
                 let fields =
                   List.mapi (fun i a -> (string_of_int i, a)) args
                 in
                 { edesc = Enum_lit (name, member, fields); espan = sp }
             | _ -> { edesc = Enum_lit (name, member, []); espan = sp }
           end else begin
             expect_sym st Sla_lexer.L_paren
               "'(' after Type::name (associated function call)";
             let args = parse_args st in
             expect_sym st Sla_lexer.R_paren "')'";
             { edesc = Assoc_call (name, member, args); espan = sp }
           end
       | Sla_lexer.Symbol Sla_lexer.L_brace when List.mem name st.struct_names ->
           advance st;
           let (fields, update) = parse_field_inits st ~allow_update:true in
           { edesc = Struct_lit (name, fields, update); espan = sp }
       | Sla_lexer.Symbol Sla_lexer.Less_than
         when List.mem name st.struct_names ->
           (* [Box<int> { v: 5 }] generic struct literal (unit 13) *)
           advance st;
           advance st;
           let targs = parse_ty_args st in
           expect_gt st (Printf.sprintf "%s type arguments" name);
           let (fields, update) = parse_field_inits st ~allow_update:true in
           { edesc = Generic_struct_lit (name, targs, fields, update);
             espan = sp }
       | Sla_lexer.Symbol Sla_lexer.Less_than
         when List.mem name st.generic_fn_names ->
           (* [id<int>(5)] explicit generic call (unit 13) *)
           advance st;
           advance st;
           let targs = parse_ty_args st in
           expect_gt st (Printf.sprintf "%s type arguments" name);
           expect_sym st Sla_lexer.L_paren
             "'(' after generic function type arguments";
           let args = parse_args st in
           expect_sym st Sla_lexer.R_paren "')'";
           { edesc = Generic_call (name, targs, args); espan = sp }
       | Sla_lexer.Symbol Sla_lexer.Less_than
         when List.mem name st.enum_names ->
           unsupported st (Printf.sprintf "generic type literals (%s<...>)" name)
       | Sla_lexer.Symbol Sla_lexer.L_paren when name = "Some" ->
           advance st;
           advance st;
           let args = parse_args st in
           expect_sym st Sla_lexer.R_paren "')'";
           (match args with
            | [ v ] -> { edesc = Some_ctor v; espan = sp }
            | _ ->
                err st
                  (Printf.sprintf
                     "Some takes exactly one argument, got %d"
                     (List.length args)))
       | Sla_lexer.Symbol Sla_lexer.L_paren when name = "None" ->
           advance st;
           advance st;
           expect_sym st Sla_lexer.R_paren "')' after None(";
           { edesc = None_ctor; espan = sp }
       | Sla_lexer.Symbol Sla_lexer.L_paren
         when List.mem name [ "Ok"; "Err" ] ->
           advance st;
           advance st;
           let args = parse_args st in
           expect_sym st Sla_lexer.R_paren "')'";
           (match args with
            | [ v ] ->
                { edesc =
                    (if name = "Ok" then Ok_ctor v else Err_ctor v);
                  espan = sp }
            | _ ->
                err st
                  (Printf.sprintf
                     "%s takes exactly one argument, got %d" name
                     (List.length args)))
       | _ when name = "None" ->
           advance st; { edesc = None_ctor; espan = sp }
       | _ when name = "Some" ->
           err st
             "Some needs a payload argument in sla unit 13 \
              (write Some(v))"
       | _ when List.mem name [ "Ok"; "Err" ] ->
           err st
             (Printf.sprintf
                "%s needs a payload argument in sla unit 14 \
                 (write %s(v))"
                name name)
       | _ -> advance st; { edesc = Ident name; espan = sp })
  | Sla_lexer.Symbol Sla_lexer.L_paren ->
      advance st;
      let e = parse_expr st in
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Comma ->
           (* Tuple expression (unit 21 S3a): desugared to a
              fixed array literal, with [.N] access desugared
              to indexing below.  The subset has no tuple
              type, so only homogeneous tuples lower (a
              heterogeneous tuple fails the array element
              check loudly); tuple type annotations stay
              rejected by [parse_ty]. *)
           let rec rest acc =
             if accept_sym st Sla_lexer.Comma then
               (match kind st with
                | Sla_lexer.Symbol Sla_lexer.R_paren -> List.rev acc
                | _ -> rest (parse_expr st :: acc))
             else List.rev acc
           in
           let elems = rest [ e ] in
           expect_sym st Sla_lexer.R_paren "')' after tuple expression";
           { edesc = Array_lit elems; espan = sp }
       | _ ->
           expect_sym st Sla_lexer.R_paren "')'";
           e)
  | Sla_lexer.Symbol Sla_lexer.L_bracket ->
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.R_bracket ->
           advance st;
           { edesc = Array_lit []; espan = sp }
       | _ ->
           let first = parse_expr st in
           (match kind st with
            | Sla_lexer.Symbol Sla_lexer.Semicolon ->
                advance st;
                let n = parse_array_len st in
                expect_sym st Sla_lexer.R_bracket "']' after repeat array";
                { edesc = Array_repeat (first, n); espan = sp }
            | _ ->
                let rec rest acc =
                  if accept_sym st Sla_lexer.Comma then
                    (match kind st with
                     | Sla_lexer.Symbol Sla_lexer.R_bracket ->
                         List.rev acc
                     | _ -> rest (parse_expr st :: acc))
                  else List.rev acc
                in
                let elems = rest [ first ] in
                expect_sym st Sla_lexer.R_bracket "']' after array literal";
                { edesc = Array_lit elems; espan = sp }))
  | Sla_lexer.Symbol Sla_lexer.Pipe_pipe ->
      (* [|| body]: zero-parameter closure (unit 12). *)
      advance st;
      let body = parse_closure_body st in
      { edesc = Closure ([], body); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Pipe ->
      (* [|params| body] closure literal (unit 12).  In
         primary position a leading [|] can only start a
         closure; binary [|] is handled by [parse_binary]
         after a left operand exists. *)
      advance st;
      let params = parse_closure_params st in
      expect_sym st Sla_lexer.Pipe "'|' after closure parameters";
      let body = parse_closure_body st in
      { edesc = Closure (params, body); espan = sp }
  | Sla_lexer.Keyword "if" -> parse_if st
  | Sla_lexer.Keyword "unsafe" ->
      (* [unsafe { ... }] is transparent in this subset (unit
         21 S1c2): the block's tail value is the expression's
         value; statement sequences ride an [if true] block
         expression. *)
      advance st;
      let b = parse_block st in
      (match (b.stmts, b.tail) with
       | [], Some e -> e
       | [], None -> { edesc = Bool_lit true; espan = sp }
       | _ ->
           { edesc =
               If_expr
                 ( { edesc = Bool_lit true; espan = sp }, b, None );
             espan = sp })
  | Sla_lexer.Keyword "match" -> parse_match st
  | Sla_lexer.Keyword "switch" -> parse_switch st
  | Sla_lexer.Template_start -> parse_template st
  | Sla_lexer.Invalid ->
      err st (Printf.sprintf "invalid character '%s'" (cur st).Sla_lexer.lexeme)
  | _ ->
      err st
        (Printf.sprintf "expected an expression, found %s"
           (Sla_lexer.describe (cur st)))

(* Template literal: desugared to [format(...)] at parse time,
   mirroring the referee parser.  Text chunks decode the
   template-only escapes [\${] and [\`] plus the regular string
   escapes; [{]/[}] are doubled for the synthesized format
   string.  A template without interpolation degrades to a
   plain string literal. *)
and parse_template st =
  let sp = span st in
  advance st;
  let fmt = Buffer.create 32 in
  let plain = Buffer.create 32 in
  let args = ref [] in
  let add_text raw =
    let n = String.length raw in
    let rec go i =
      if i < n then begin
        match raw.[i] with
        | '\\' ->
            if i + 1 >= n then begin
              Buffer.add_char fmt '\\';
              Buffer.add_char plain '\\';
              go (i + 1)
            end else if raw.[i + 1] = '$' && i + 2 < n && raw.[i + 2] = '{'
            then begin
              Buffer.add_string fmt "${";
              Buffer.add_string plain "${";
              go (i + 3)
            end else begin
              let c =
                match raw.[i + 1] with
                | '`' -> '`'
                | 'n' -> '\n'
                | 't' -> '\t'
                | 'r' -> '\r'
                | '0' -> '\000'
                | '\\' -> '\\'
                | '"' -> '"'
                | '\'' -> '\''
                | c ->
                    err st
                      (Printf.sprintf "unsupported template escape '\\%c'" c)
              in
              (match c with
               | '{' -> Buffer.add_string fmt "{{"
               | '}' -> Buffer.add_string fmt "}}"
               | _ -> Buffer.add_char fmt c);
              Buffer.add_char plain c;
              go (i + 2)
            end
        | '{' ->
            Buffer.add_string fmt "{{";
            Buffer.add_char plain '{';
            go (i + 1)
        | '}' ->
            Buffer.add_string fmt "}}";
            Buffer.add_char plain '}';
            go (i + 1)
        | c ->
            Buffer.add_char fmt c;
            Buffer.add_char plain c;
            go (i + 1)
      end
    in
    go 0
  in
  let rec loop () =
    match kind st with
    | Sla_lexer.Template_string raw ->
        advance st;
        add_text raw;
        loop ()
    | Sla_lexer.Template_interp ->
        advance st;
        let e = parse_expr st in
        expect_sym st Sla_lexer.R_brace "'}' after template interpolation";
        Buffer.add_string fmt "{}";
        args := e :: !args;
        loop ()
    | Sla_lexer.Template_end -> advance st
    | Sla_lexer.Invalid -> err st "unterminated template literal"
    | _ ->
        err st
          (Printf.sprintf "expected template text, found %s"
             (Sla_lexer.describe (cur st)))
  in
  loop ();
  match List.rev !args with
  | [] -> { edesc = String_lit (Buffer.contents plain); espan = sp }
  | args ->
      let fmt_expr =
        { edesc = String_lit (Buffer.contents fmt); espan = sp }
      in
      { edesc = Call ("format", fmt_expr :: args); espan = sp }

and parse_if st =
  let sp = span st in
  expect_kw st "if";
  (match kind st with
   | Sla_lexer.Keyword "let" -> unsupported st "if-let patterns"
   | _ -> ());
  let cond = parse_expr st in
  let then_block = parse_block st in
  let else_block =
    if accept_kw st "else" then
      match kind st with
      | Sla_lexer.Keyword "if" ->
          let nested = parse_if st in
          Some
            { stmts = []; tail = Some nested }
      | _ -> Some (parse_block st)
    else None
  in
  { edesc = If_expr (cond, then_block, else_block); espan = sp }

and parse_pattern st =
  let sp = span st in
  match kind st with
  | Sla_lexer.Ident "_" ->
      advance st;
      { pdesc = PWildcard; pspan = sp }
  | Sla_lexer.Ident name ->
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Double_colon ->
           advance st;
           let variant = expect_ident st "a variant name" in
           let bindings =
             match kind st with
             | Sla_lexer.Symbol Sla_lexer.L_brace ->
                 advance st;
                 let rec go acc =
                   match kind st with
                   | Sla_lexer.Symbol Sla_lexer.R_brace ->
                       advance st; List.rev acc
                   | _ ->
                       let b = expect_ident st "a payload binding name" in
                       ignore (accept_sym st Sla_lexer.Comma);
                       go (b :: acc)
                 in
                 go []
             | Sla_lexer.Symbol Sla_lexer.L_paren ->
                 advance st;
                 let rec go acc =
                   match kind st with
                   | Sla_lexer.Symbol Sla_lexer.R_paren ->
                       advance st; List.rev acc
                   | _ ->
                       let b = expect_ident st "a payload binding name" in
                       ignore (accept_sym st Sla_lexer.Comma);
                       go (b :: acc)
                 in
                 go []
             | _ -> []
           in
           { pdesc = PEnum (name, variant, bindings); pspan = sp }
       | _ ->
           if name = "Some" then begin
             (* [Some(v)] / [Some(_)] (unit 13) *)
             match kind st with
             | Sla_lexer.Symbol Sla_lexer.L_paren ->
                 advance st;
                 let rec go acc =
                   match kind st with
                   | Sla_lexer.Symbol Sla_lexer.R_paren ->
                       advance st; List.rev acc
                   | _ ->
                       let b = expect_ident st "a payload binding name" in
                       ignore (accept_sym st Sla_lexer.Comma);
                       go (b :: acc)
                 in
                 { pdesc = PSome (go []); pspan = sp }
             | _ ->
                 err st
                   "Some pattern needs a payload binding in sla \
                    unit 13 (write Some(v) or Some(_))"
           end else if name = "None" then begin
             (match kind st with
              | Sla_lexer.Symbol Sla_lexer.L_paren ->
                  advance st;
                  expect_sym st Sla_lexer.R_paren "')' after None("
              | _ -> ());
             { pdesc = PNone; pspan = sp }
           end else if List.mem name [ "Ok"; "Err" ] then begin
             (* [Ok(v)] / [Err(v)] (unit 14) *)
             match kind st with
             | Sla_lexer.Symbol Sla_lexer.L_paren ->
                 advance st;
                 let rec go acc =
                   match kind st with
                   | Sla_lexer.Symbol Sla_lexer.R_paren ->
                       advance st; List.rev acc
                   | _ ->
                       let b = expect_ident st "a payload binding name" in
                       ignore (accept_sym st Sla_lexer.Comma);
                       go (b :: acc)
                 in
                 { pdesc =
                     (if name = "Ok" then POk (go []) else PErr (go []));
                   pspan = sp }
             | _ ->
                 err st
                   (Printf.sprintf
                      "%s pattern needs a payload binding in sla \
                       unit 14 (write %s(v) or %s(_))"
                      name name name)
           end
           else
             err st
               (Printf.sprintf
                  "match pattern '%s' is not in the sla unit 14 \
                   subset (patterns are Enum::Variant, Some(v), \
                   None, Ok(v), Err(v), with optional payload \
                   bindings, or _)"
                  name))
  | _ ->
      err st
        (Printf.sprintf
           "expected a match pattern (Enum::Variant or _), found %s"
           (Sla_lexer.describe (cur st)))

and parse_match st =
  let sp = span st in
  expect_kw st "match";
  let scrut = parse_expr st in
  expect_sym st Sla_lexer.L_brace "'{' after match scrutinee";
  let arms = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | Sla_lexer.Eof -> err st "expected '}' after match arms, found end of file"
    | _ ->
        let pat = parse_pattern st in
        let guard =
          if accept_kw st "if" then Some (parse_expr st) else None
        in
        expect_sym st Sla_lexer.Fat_arrow "'=>' after match pattern";
        let body = parse_block st in
        arms := { pat; guard; body } :: !arms;
        ignore (accept_sym st Sla_lexer.Comma);
        loop ()
  in
  loop ();
  { edesc = Match_expr (scrut, List.rev !arms); espan = sp }

and parse_switch st =
  let sp = span st in
  expect_kw st "switch";
  let scrut = parse_expr st in
  expect_sym st Sla_lexer.L_brace "'{' after switch scrutinee";
  let cases = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | Sla_lexer.Eof ->
        err st "expected '}' after switch cases, found end of file"
    | _ ->
        let psp = span st in
        let pat_e = parse_expr st in
        let spat =
          match pat_e.edesc with
          | Int_lit (lexeme, _) -> SInt (lexeme, false)
          | Unary (Neg, { edesc = Int_lit (lexeme, _); _ }) ->
              SInt (lexeme, true)
          | Enum_lit (e, v, []) -> SEnum (e, v)
          | Bool_lit b -> SBool b
          | String_lit s -> SStr s
          | Ident "default" -> SDefault
          | Ident name -> SConst (name, false)
          | Unary (Neg, { edesc = Ident name; _ }) -> SConst (name, true)
          | _ ->
              err st
                "switch patterns must be integer literals, \
                 string literals, const names, Enum::Variant, \
                 or default in sla unit 15"
        in
        ignore psp;
        expect_sym st Sla_lexer.Fat_arrow "'=>' after switch pattern";
        let body =
          match kind st with
          | Sla_lexer.Symbol Sla_lexer.L_brace -> parse_block st
          | _ ->
              err st
                "switch case bodies must be blocks in sla unit 7"
        in
        cases := { spat; sbody = body } :: !cases;
        ignore (accept_sym st Sla_lexer.Comma);
        loop ()
  in
  loop ();
  { edesc = Switch_expr (scrut, List.rev !cases); espan = sp }

and parse_block st =
  expect_sym st Sla_lexer.L_brace "'{'";
  let stmts = ref [] in
  let tail = ref None in
  let assign_op_of = function
    | Sla_lexer.Symbol Sla_lexer.Equal -> Some None
    | Sla_lexer.Symbol Sla_lexer.Plus_equal -> Some (Some Add)
    | Sla_lexer.Symbol Sla_lexer.Minus_equal -> Some (Some Sub)
    | Sla_lexer.Symbol Sla_lexer.Asterisk_equal -> Some (Some Mul)
    | Sla_lexer.Symbol Sla_lexer.Slash_equal -> Some (Some Div)
    | Sla_lexer.Symbol Sla_lexer.Percent_equal -> Some (Some Rem)
    | Sla_lexer.Symbol Sla_lexer.Pipe_equal -> Some (Some Bit_or)
    | Sla_lexer.Symbol Sla_lexer.Ampersand_equal -> Some (Some Bit_and)
    | _ -> None
  in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | Sla_lexer.Eof -> err st "expected '}', found end of file"
    | Sla_lexer.Keyword "let" -> stmts := parse_let st :: !stmts; loop ()
    | Sla_lexer.Keyword "return" ->
        stmts := parse_return st :: !stmts; loop ()
    | Sla_lexer.Keyword "while" -> stmts := parse_while st :: !stmts; loop ()
    | Sla_lexer.Keyword "for" -> stmts := parse_for st :: !stmts; loop ()
    | Sla_lexer.Keyword "break" ->
        let sp = span st in
        advance st;
        expect_sym st Sla_lexer.Semicolon "';' after break";
        stmts := { sdesc = Break; sspan = sp } :: !stmts; loop ()
    | Sla_lexer.Keyword "continue" ->
        let sp = span st in
        advance st;
        expect_sym st Sla_lexer.Semicolon "';' after continue";
        stmts := { sdesc = Continue; sspan = sp } :: !stmts; loop ()
    | Sla_lexer.Ident "do"
      when st.toks.(min (st.pos + 1) (Array.length st.toks - 1)).Sla_lexer.kind
           = Sla_lexer.Symbol Sla_lexer.L_brace ->
        unsupported st "do-while loops"
    | Sla_lexer.Symbol Sla_lexer.L_brace ->
        let sp = span st in
        let b = parse_block st in
        stmts := { sdesc = Block_stmt b; sspan = sp } :: !stmts;
        loop ()
    | _ ->
        let e = parse_expr st in
        (match assign_op_of (kind st) with
         | Some op ->
             (match e.edesc with
              | Ident _ | Index _ | Field _ | Deref _ ->
                  advance st;
                  let value = parse_expr st in
                  (match op with
                   | Some _ ->
                       expect_sym st Sla_lexer.Semicolon "';'";
                       stmts :=
                         { sdesc = Place_assign (e, op, value);
                           sspan = e.espan } :: !stmts
                   | None ->
                       (* unit 17: right-associative plain-= chains
                          (a = b = value) desugar to a block that
                          evaluates the value once into __chain<pos>
                          and assigns right-to-left, mirroring the
                          referee parser. *)
                       let targets = ref [ e ] in
                       let value = ref value in
                       while kind st = Sla_lexer.Symbol Sla_lexer.Equal do
                         (match (!value).edesc with
                          | Ident _ | Index _ | Field _ | Deref _ -> ()
                          | _ ->
                              err st
                                "assignment target must be a variable, \
                                 a field path, or an array index in \
                                 sla unit 7");
                         targets := !value :: !targets;
                         advance st;
                         value := parse_expr st
                       done;
                       expect_sym st Sla_lexer.Semicolon "';'";
                       (match !targets with
                        | [ _ ] ->
                            stmts :=
                              { sdesc = Place_assign (e, op, !value);
                                sspan = e.espan } :: !stmts
                        | _ ->
                            let tmp =
                              Printf.sprintf "__chain%d" st.pos
                            in
                            let tmp_expr =
                              { edesc = Ident tmp; espan = e.espan }
                            in
                            let assigns =
                              List.map
                                (fun t ->
                                  { sdesc =
                                      Place_assign (t, None, tmp_expr);
                                    sspan = t.espan })
                                !targets
                            in
                            let chain_block =
                              { stmts =
                                  { sdesc = Let (tmp, None, !value);
                                    sspan = e.espan } :: assigns;
                                tail = None }
                            in
                            stmts :=
                              { sdesc = Block_stmt chain_block;
                                sspan = e.espan } :: !stmts));
                  loop ()
              | _ ->
                  err st
                    "assignment target must be a variable, a field \
                     path, or an array index in sla unit 7")
         | None ->
             if accept_sym st Sla_lexer.Semicolon then begin
               stmts := { sdesc = Expr_stmt e; sspan = e.espan } :: !stmts;
               loop ()
             end else
               (match kind st with
                | Sla_lexer.Symbol Sla_lexer.R_brace ->
                    tail := Some e; advance st
                | _ ->
                    (match e.edesc with
                     | If_expr _ | Match_expr _ | Switch_expr _ ->
                         stmts :=
                           { sdesc = Expr_stmt e; sspan = e.espan } :: !stmts;
                         loop ()
                     | _ ->
                         err st
                           (Printf.sprintf
                              "expected ';' or '}', found %s"
                              (Sla_lexer.describe (cur st))))))
  in
  loop ();
  { stmts = List.rev !stmts; tail = !tail }

and parse_let st =
  let sp = span st in
  expect_kw st "let";
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.L_paren ->
       unsupported st "destructuring let patterns"
   | _ -> ());
  let name = expect_ident st "a variable name" in
  let ann =
    if accept_sym st Sla_lexer.Colon then Some (parse_ty st) else None
  in
  expect_sym st Sla_lexer.Equal "'='";
  let value = parse_expr st in
  expect_sym st Sla_lexer.Semicolon "';'";
  { sdesc = Let (name, ann, value); sspan = sp }

and parse_return st =
  let sp = span st in
  expect_kw st "return";
  let value =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Semicolon -> None
    | _ -> Some (parse_expr st)
  in
  expect_sym st Sla_lexer.Semicolon "';'";
  { sdesc = Return value; sspan = sp }

and parse_while st =
  let sp = span st in
  expect_kw st "while";
  (match kind st with
   | Sla_lexer.Keyword "let" -> unsupported st "while-let patterns"
   | _ -> ());
  let cond = parse_expr st in
  let body = parse_block st in
  ignore (accept_sym st Sla_lexer.Semicolon);
  { sdesc = While (cond, body); sspan = sp }

and parse_for st =
  let sp = span st in
  expect_kw st "for";
  let name = expect_ident st "a loop variable name" in
  expect_kw st "in";
  let lo = parse_expr st in
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.Range -> advance st
   | _ ->
       unsupported st
         "for over collections (only integer ranges 'for i in lo..hi')");
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.Equal ->
       unsupported st "inclusive ranges (..=)"
   | _ -> ());
  let hi = parse_expr st in
  let body = parse_block st in
  ignore (accept_sym st Sla_lexer.Semicolon);
  { sdesc = For (name, lo, hi, body); sspan = sp }

let parse_param_list st =
  (* Parses [name: type, ...] up to (not consuming) [')'].
     A trailing variadic marker (unit 21 S1c2) is either a
     bare [...] (prototype form) or [name: ...] (definition
     form binding the VaList name); it must come last and is
     not part of the returned fixed parameter list. *)
  let params = ref [] in
  let variadic = ref None in
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.R_paren -> ()
   | _ ->
       let rec loop () =
         match kind st with
         | Sla_lexer.Symbol Sla_lexer.Ellipsis ->
             advance st;
             variadic := Some None;
             (match kind st with
              | Sla_lexer.Symbol Sla_lexer.R_paren -> ()
              | _ ->
                  err st
                    "the variadic marker '...' must be the last \
                     parameter")
         | _ ->
             let (pborrow, pref0) =
               match kind st with
               | Sla_lexer.Symbol Sla_lexer.Ampersand ->
                   advance st;
                   (false, true)
               | Sla_lexer.Symbol Sla_lexer.Caret ->
                   advance st;
                   (true, false)
               | _ -> (false, false)
             in
             let pname = expect_ident st "a parameter name" in
             expect_sym st Sla_lexer.Colon "':'";
             (match kind st with
              | Sla_lexer.Symbol Sla_lexer.Ellipsis ->
                  advance st;
                  if pborrow then
                    err st
                      "a variadic parameter cannot be a borrow \
                       parameter";
                  variadic := Some (Some pname);
                  (match kind st with
                   | Sla_lexer.Symbol Sla_lexer.R_paren -> ()
                   | _ ->
                       err st
                         "the variadic marker '...' must be the \
                          last parameter")
              | _ ->
                  let pty = parse_ty ~sugar_ok:false st in
                  let (pty, pref) =
                    match pty with
                    | Ref_ty t -> (t, true)
                    | t -> (t, pref0)
                  in
                  params := { pname; pty; pborrow; pref } :: !params;
                  if accept_sym st Sla_lexer.Comma then
                    (match kind st with
                     | Sla_lexer.Symbol Sla_lexer.R_paren -> ()
                     | _ -> loop ()))
       in
       loop ());
  (List.rev !params, !variadic)

let parse_params st =
  expect_sym st Sla_lexer.L_paren "'('";
  let (params, variadic) = parse_param_list st in
  expect_sym st Sla_lexer.R_paren "')'";
  (params, variadic)

(* Generic type parameter list [<T, U>] after a declaration
   name (unit 13); empty when no [<] follows. *)
let parse_tparams st =
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Less_than ->
      advance st;
      let rec go acc =
        let name = expect_ident st "a type parameter name" in
        if List.mem name acc then
          err st
            (Printf.sprintf "duplicate type parameter '%s'" name);
        let acc = name :: acc in
        if accept_sym st Sla_lexer.Comma then go acc else List.rev acc
      in
      let tps = go [] in
      expect_sym st Sla_lexer.Greater_than "'>' after type parameters";
      tps
  | _ -> []

let parse_func st ~is_extern =
  let sp = span st in
  expect_kw st "fn";
  let fname = expect_ident st "a function name" in
  let ftparams = parse_tparams st in
  if is_extern && ftparams <> [] then
    unsupported st "generic extern functions";
  let saved_tparams = st.tparams in
  st.tparams <- ftparams;
  let (params, variadic) = parse_params st in
  let (is_variadic, va_name) =
    match variadic with
    | Some va -> (true, va)
    | None -> (false, None)
  in
  st.slice_origin <- None;
  let ret_ty =
    if accept_sym st Sla_lexer.Arrow then parse_ty st else Prim Sa_types.Void
  in
  let ret_borrow_origin = st.slice_origin in
  st.slice_origin <- None;
  let result =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.L_brace ->
        let body = parse_block st in
        { fname; ftparams; params; ret_ty; ret_borrow_origin; body;
          is_extern; is_proto = false; is_variadic; va_name;
          fspan = sp }
    | _ ->
        if not is_extern then
          err st
            (Printf.sprintf
               "expected '{' to start the body of function '%s', \
                found %s"
               fname (Sla_lexer.describe (cur st)));
        expect_sym st Sla_lexer.Semicolon "';' after extern fn declaration";
        { fname; ftparams; params; ret_ty; ret_borrow_origin;
          body = { stmts = []; tail = None };
          is_extern = true; is_proto = true; is_variadic; va_name;
          fspan = sp }
  in
  st.tparams <- saved_tparams;
  result

let parse_struct_decl st =
  let sp = span st in
  expect_kw st "struct";
  let sname = expect_ident st "a struct name" in
  let stparams = parse_tparams st in
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.Semicolon ->
       unsupported st "opaque structs (struct S;)"
   | Sla_lexer.Symbol Sla_lexer.L_paren ->
       unsupported st "tuple structs (struct S(T, ...))"
   | _ -> ());
  expect_sym st Sla_lexer.L_brace "'{' after struct name";
  let saved_tparams = st.tparams in
  st.tparams <- stparams;
  let fields = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | _ ->
        let fname = expect_ident st "a field name" in
        expect_sym st Sla_lexer.Colon "':' after field name";
        let fty = parse_ty st in
        fields := (fname, fty) :: !fields;
        ignore (accept_sym st Sla_lexer.Comma);
        loop ()
  in
  loop ();
  st.tparams <- saved_tparams;
  ignore (accept_sym st Sla_lexer.Semicolon);
  Struct { sname; stparams; sfields = List.rev !fields; sspan = sp }

let parse_discriminant st =
  (* After [=]: optional minus, decimal digits with [_]
     separators and an ignored type suffix (referee grammar). *)
  let neg = accept_sym st Sla_lexer.Minus in
  match kind st with
  | Sla_lexer.Int_lit lexeme ->
      advance st;
      let n = String.length lexeme in
      if n > 2 && lexeme.[0] = '0' && (lexeme.[1] = 'x' || lexeme.[1] = 'X')
      then
        err st
          (Printf.sprintf
             "hexadecimal enum discriminant '%s' is not in the \
              sla unit 7 subset (decimal discriminants)"
             lexeme);
      let digits = Buffer.create n in
      let rec go i =
        if i < n then begin
          let c = lexeme.[i] in
          if c >= '0' && c <= '9' then begin
            Buffer.add_char digits c; go (i + 1)
          end else if c = '_' then go (i + 1)
          else if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') then
            (* type suffix: the rest must be a known suffix *)
            let suffix = String.sub lexeme i (n - i) in
            if not
                 (List.mem suffix
                    [ "i8"; "i16"; "i32"; "i64"; "u8"; "u16"; "u32";
                      "u64"; "isize"; "usize" ])
            then
              err st
                (Printf.sprintf "invalid enum discriminant '%s'" lexeme)
          else
            err st
              (Printf.sprintf "invalid enum discriminant '%s'" lexeme)
        end
      in
      go 0;
      (match Int64.of_string_opt (Buffer.contents digits) with
       | Some v -> if neg then Int64.neg v else v
       | None ->
           err st
             (Printf.sprintf "enum discriminant '%s' is out of range" lexeme))
  | _ ->
      err st
        (Printf.sprintf "expected an enum discriminant, found %s"
           (Sla_lexer.describe (cur st)))

let parse_enum_decl st =
  let sp = span st in
  expect_kw st "enum";
  let ename = expect_ident st "an enum name" in
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.Less_than ->
       unsupported st "generic enums"
   | _ -> ());
  expect_sym st Sla_lexer.L_brace "'{' after enum name";
  let variants = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | _ ->
        let vsp = span st in
        let vname = expect_ident st "a variant name" in
        let vdisc =
          if accept_sym st Sla_lexer.Equal then
            Some (parse_discriminant st)
          else None
        in
        let (vfields, vtuple) =
          match kind st with
          | Sla_lexer.Symbol Sla_lexer.L_brace ->
              advance st;
              let fields = ref [] in
              let rec floop () =
                match kind st with
                | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
                | _ ->
                    let fname = expect_ident st "a payload field name" in
                    expect_sym st Sla_lexer.Colon "':' after field name";
                    let fty = parse_ty st in
                    fields := (fname, fty) :: !fields;
                    ignore (accept_sym st Sla_lexer.Comma);
                    floop ()
              in
              floop ();
              (List.rev !fields, false)
          | Sla_lexer.Symbol Sla_lexer.L_paren ->
              advance st;
              let fields = ref [] in
              let idx = ref 0 in
              let rec floop () =
                match kind st with
                | Sla_lexer.Symbol Sla_lexer.R_paren -> advance st
                | _ ->
                    let fty = parse_ty st in
                    fields := (string_of_int !idx, fty) :: !fields;
                    incr idx;
                    ignore (accept_sym st Sla_lexer.Comma);
                    floop ()
              in
              floop ();
              (List.rev !fields, true)
          | _ -> ([], false)
        in
        variants :=
          { vname; vfields; vtuple; vdisc; vspan = vsp } :: !variants;
        ignore (accept_sym st Sla_lexer.Comma);
        loop ()
  in
  loop ();
  ignore (accept_sym st Sla_lexer.Semicolon);
  Enum { ename; evariants = List.rev !variants; espan = sp }

let parse_method st =
  let sp = span st in
  expect_kw st "fn";
  let fname = expect_ident st "a method name" in
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.Less_than ->
       unsupported st "generic methods"
   | _ -> ());
  expect_sym st Sla_lexer.L_paren "'('";
  let has_self =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Ampersand
    | Sla_lexer.Symbol Sla_lexer.Caret ->
        (* [&self] / [^self]: look ahead for the receiver name
           to name the unsupported form precisely. *)
        let next_kind =
          st.toks.(min (st.pos + 1) (Array.length st.toks - 1)).Sla_lexer.kind
        in
        (match next_kind with
         | Sla_lexer.Ident "self" ->
             unsupported st "borrow/move self receivers (&self/^self)"
         | _ -> unsupported st "borrow/move parameters (&name/^name)")
    | Sla_lexer.Ident "self" ->
        advance st;
        ignore (accept_sym st Sla_lexer.Comma);
        true
    | _ -> false
  in
  let (params, variadic) = parse_param_list st in
  (match variadic with
   | Some _ -> unsupported st "variadic methods"
   | None -> ());
  expect_sym st Sla_lexer.R_paren "')'";
  st.slice_origin <- None;
  let ret_ty =
    if accept_sym st Sla_lexer.Arrow then parse_ty st else Prim Sa_types.Void
  in
  let ret_borrow_origin = st.slice_origin in
  st.slice_origin <- None;
  let body = parse_block st in
  ({ fname; ftparams = []; params; ret_ty; ret_borrow_origin; body;
     is_extern = false; is_proto = false; is_variadic = false;
     va_name = None; fspan = sp }, has_self)

let parse_impl_decl st =
  let sp = span st in
  expect_kw st "impl";
  let itype = expect_ident st "an impl target type name" in
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.Less_than ->
       unsupported st "generic impls"
   | Sla_lexer.Keyword "for" ->
       unsupported st "trait impls (impl Trait for T)"
   | _ -> ());
  expect_sym st Sla_lexer.L_brace "'{' after impl target";
  let methods = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | _ ->
        methods := parse_method st :: !methods;
        ignore (accept_sym st Sla_lexer.Semicolon);
        loop ()
  in
  loop ();
  ignore (accept_sym st Sla_lexer.Semicolon);
  Impl { itype; imethods = List.rev !methods; ispan = sp }

let parse_const_decl st =
  let sp = span st in
  expect_kw st "const";
  let cname = expect_ident st "a const name" in
  expect_sym st Sla_lexer.Colon "':' after const name";
  let cty = parse_ty st in
  expect_sym st Sla_lexer.Equal "'=' in const declaration";
  let cvalue = parse_expr st in
  expect_sym st Sla_lexer.Semicolon "';' after const declaration";
  Const { cname; cty; cvalue; cspan = sp }

(* After [extern]: an optional ABI string (only ["C"] is in
   this subset), then either a block of prototypes
   ([extern "C" { fn f(...); ... }]) or a single function
   (prototype or definition).  Returns the declarations. *)
let parse_extern_rest st =
  (match kind st with
   | Sla_lexer.String_lit raw ->
       advance st;
       let abi = decode_string st raw in
       if abi <> "C" then
         unsupported st
           (Printf.sprintf "extern \"%s\" ABI (only \"C\")" abi)
   | _ -> ());
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.L_brace ->
      advance st;
      let decls = ref [] in
      let rec loop () =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
        | Sla_lexer.Keyword "pub" ->
            advance st;
            let f = parse_func st ~is_extern:true in
            if not f.is_proto then
              err st
                "definitions are not allowed inside an extern \
                 block (prototypes only)";
            decls := Func f :: !decls;
            loop ()
        | Sla_lexer.Keyword "fn" ->
            let f = parse_func st ~is_extern:true in
            if not f.is_proto then
              err st
                "definitions are not allowed inside an extern \
                 block (prototypes only)";
            decls := Func f :: !decls;
            loop ()
        | _ ->
            err st
              (Printf.sprintf
                 "expected a prototype or '}' in extern block, \
                  found %s"
                 (Sla_lexer.describe (cur st)))
      in
      loop ();
      ignore (accept_sym st Sla_lexer.Semicolon);
      List.rev !decls
  | _ ->
      let f = parse_func st ~is_extern:true in
      ignore (accept_sym st Sla_lexer.Semicolon);
      [ Func f ]

(* [@overload T { fn +(self: T, other: T) -> T { ... } }]
   (unit 21 S1c2): operator overloads register as methods
   named [op_add]/[op_sub]/[op_mul]/[op_div] on [T], mirroring
   the referee parser; monomorphization rewrites binary
   operators on [T] operands to those methods. *)
let parse_overload_decl st sp =
  advance st;
  let itype = expect_ident st "an @overload target type name" in
  expect_sym st Sla_lexer.L_brace "'{' after @overload target";
  let methods = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | _ ->
        let msp = span st in
        expect_kw st "fn";
        let fname =
          match kind st with
          | Sla_lexer.Symbol Sla_lexer.Plus -> advance st; "op_add"
          | Sla_lexer.Symbol Sla_lexer.Minus -> advance st; "op_sub"
          | Sla_lexer.Symbol Sla_lexer.Asterisk -> advance st; "op_mul"
          | Sla_lexer.Symbol Sla_lexer.Slash -> advance st; "op_div"
          | _ ->
              err st
                (Printf.sprintf
                   "expected an operator (+, -, *, /) after 'fn' \
                    in @overload, found %s"
                   (Sla_lexer.describe (cur st)))
        in
        let (params, variadic) = parse_params st in
        (match variadic with
         | Some _ -> unsupported st "variadic operator overloads"
         | None -> ());
        let (params, has_self) =
          match params with
          | (p : param) :: rest when p.pname = "self" ->
              if p.pty <> Struct_ty itype && p.pty <> Enum_ty itype then
                err st
                  (Printf.sprintf
                     "@overload %s self parameter must have type \
                      %s"
                     itype itype);
              (rest, true)
          | _ ->
              err st
                "@overload methods take (self: T, ...) as their \
                 first parameter"
        in
        st.slice_origin <- None;
        let ret_ty =
          if accept_sym st Sla_lexer.Arrow then parse_ty st
          else Prim Sa_types.Void
        in
        let ret_borrow_origin = st.slice_origin in
        st.slice_origin <- None;
        let body = parse_block st in
        methods :=
          ({ fname; ftparams = []; params; ret_ty; ret_borrow_origin;
             body;
             is_extern = false; is_proto = false;
             is_variadic = false; va_name = None; fspan = msp },
           has_self)
          :: !methods;
        ignore (accept_sym st Sla_lexer.Semicolon);
        loop ()
  in
  loop ();
  ignore (accept_sym st Sla_lexer.Semicolon);
  [ Impl { itype; imethods = List.rev !methods; ispan = sp } ]

(* User macro declaration (unit 21 S3a): [macro name(p, q: T)
   { body }].  A parameter is a bare name or [name: type]
   (the referee J-3 surface); a repeated macro name or a
   repeated parameter name is a Redeclaration.  The body is
   an ordinary block; it is not checked here (an unreferenced
   macro body is never lowered). *)
let parse_macro_decl st =
  let sp = span st in
  expect_kw st "macro";
  let mname = expect_ident st "a macro name" in
  if List.mem mname st.macro_names then
    err st
      (Printf.sprintf
         "Redeclaration: macro `%s` is already defined in sla \
          unit 21 (a macro name may be declared only once)"
         mname);
  st.macro_names <- mname :: st.macro_names;
  expect_sym st Sla_lexer.L_paren "'(' after macro name";
  let params = ref [] in
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.R_paren -> ()
   | _ ->
       let rec loop () =
         let psp = span st in
         let mpname = expect_ident st "a macro parameter name" in
         if List.exists (fun p -> p.mpname = mpname) !params then
           err st
             (Printf.sprintf
                "Redeclaration: duplicate parameter `%s` in \
                 macro `%s` in sla unit 21 (each macro \
                 parameter name may be declared only once)"
                mpname mname);
         let mpty =
           if accept_sym st Sla_lexer.Colon then
             Some (parse_ty ~sugar_ok:false st)
           else None
         in
         params := { mpname; mpty; mpspan = psp } :: !params;
         if accept_sym st Sla_lexer.Comma then
           (match kind st with
            | Sla_lexer.Symbol Sla_lexer.R_paren -> ()
            | _ -> loop ())
       in
       loop ());
  expect_sym st Sla_lexer.R_paren "')' after macro parameters";
  let mbody = parse_block st in
  ignore (accept_sym st Sla_lexer.Semicolon);
  Macro { mname; mparams = List.rev !params; mbody; mspan = sp }

let parse_decl st : decl list =
  let sp = span st in
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.At ->
      advance st;
      (match kind st with
       | Sla_lexer.Keyword "overload" -> parse_overload_decl st sp
       | Sla_lexer.Ident "no_mangle" ->
           advance st;
           ignore (accept_kw st "pub");
           (match kind st with
            | Sla_lexer.Keyword "extern" ->
                advance st;
                parse_extern_rest st
            | Sla_lexer.Keyword "fn" ->
                let f = parse_func st ~is_extern:false in
                ignore (accept_sym st Sla_lexer.Semicolon);
                [ Func f ]
            | _ ->
                err st
                  (Printf.sprintf
                     "expected 'extern' or 'fn' after @no_mangle, \
                      found %s"
                     (Sla_lexer.describe (cur st))))
       | Sla_lexer.Ident "import" ->
           advance st;
           (match kind st with
            | Sla_lexer.String_lit raw ->
                advance st;
                ignore (accept_sym st Sla_lexer.Semicolon);
                [Import (decode_string st raw, sp)]
            | _ -> err st "expected a string path after @import")
       | Sla_lexer.Ident "test" ->
           advance st;
           (match kind st with
            | Sla_lexer.String_lit raw ->
                advance st;
                let tname = decode_string st raw in
                expect_sym st Sla_lexer.L_paren "'('";
                expect_sym st Sla_lexer.R_paren "')'";
                let tbody = parse_block st in
                ignore (accept_sym st Sla_lexer.Semicolon);
                [Test { tname; tbody; tspan = sp }]
            | _ -> err st "expected a string name after @test")
       | Sla_lexer.Ident other ->
           err st
             (Printf.sprintf
                "@%s declarations are not in the sla unit 7 subset" other)
       | _ ->
           err st
             (Printf.sprintf "expected a declaration after '@', found %s"
                (Sla_lexer.describe (cur st))))
  | Sla_lexer.Keyword "pub" ->
      advance st;
      (match kind st with
       | Sla_lexer.Keyword "extern" ->
           advance st;
           parse_extern_rest st
       | Sla_lexer.Keyword "fn" ->
           let f = parse_func st ~is_extern:false in
           (* The referee corpus writes [};] after some
              function declarations (rosetta demos). *)
           ignore (accept_sym st Sla_lexer.Semicolon);
            [Func f]
       | Sla_lexer.Keyword "struct" ->  [parse_struct_decl st]
       | Sla_lexer.Keyword "enum" ->  [parse_enum_decl st]
       | Sla_lexer.Keyword "impl" ->  [parse_impl_decl st]
       | Sla_lexer.Keyword "const" ->  [parse_const_decl st]
       | Sla_lexer.Keyword "macro" ->  [parse_macro_decl st]
       | _ ->
           err st
             (Printf.sprintf
                "expected a declaration after 'pub', found %s"
                (Sla_lexer.describe (cur st))))
  | Sla_lexer.Keyword "extern" ->
      advance st;
      parse_extern_rest st
  | Sla_lexer.Keyword "fn" ->
      let f = parse_func st ~is_extern:false in
      ignore (accept_sym st Sla_lexer.Semicolon);
       [Func f]
  | Sla_lexer.Keyword "struct" ->  [parse_struct_decl st]
  | Sla_lexer.Keyword "enum" ->  [parse_enum_decl st]
  | Sla_lexer.Keyword "impl" ->  [parse_impl_decl st]
  | Sla_lexer.Keyword "const" ->  [parse_const_decl st]
  | Sla_lexer.Keyword "macro" ->  [parse_macro_decl st]
  | Sla_lexer.Keyword "inline" ->
      (* [inline macro] never parses as a macro declaration:
         the referee rejects the [inline] prefix on a macro
         outright (InlineMacroNotAllowed). *)
      err st
        "InlineMacroNotAllowed: 'inline' declarations are not \
         allowed in sla unit 21 (a macro declaration takes no \
         'inline' prefix; write plain 'macro')"
  | Sla_lexer.Keyword "union" -> unsupported st "union declarations"
  | Sla_lexer.Keyword kw ->
      err st
        (Printf.sprintf
           "'%s' declarations are not in the sla unit 7 subset" kw)
  | Sla_lexer.Invalid ->
      err st (Printf.sprintf "invalid character '%s'" (cur st).Sla_lexer.lexeme)
  | _ ->
      err st
        (Printf.sprintf "expected a declaration, found %s"
           (Sla_lexer.describe (cur st)))

type type_surface =
  string list
  * string list
  * string list
  * (string * string * [ `Struct | `Tuple | `Unit ]) list

(* Pre-scan for struct/enum names and enum variant payload
   kinds (the referee parser keeps the same registry for
   struct-literal disambiguation).  Exported so the import
   loader can seed a file's parse with the type surface of the
   modules it transitively imports: an imported module's bodies
   build literals of types defined one import further down
   (the referee's defect #1 shape), so the surface must be
   collected across the whole import graph before any file in
   it is parsed. *)
let scan_type_surface toks =
  let toks = Array.of_list toks in
  let struct_names = ref [] in
  let enum_names = ref [] in
  let generic_fn_names = ref [] in
  let variant_kinds = ref [] in
  let n = Array.length toks in
  let kind_at i =
    if i < n then toks.(i).Sla_lexer.kind else Sla_lexer.Eof
  in
  let scan_enum_variants ename i =
    (* [i] points just past the enum name; skip generics and
       the opening brace, then read variant shapes. *)
    let rec skip_balanced i open_sym close_sym depth =
      if i >= n then i
      else
        match kind_at i with
        | Sla_lexer.Symbol s when s = open_sym ->
            skip_balanced (i + 1) open_sym close_sym (depth + 1)
        | Sla_lexer.Symbol s when s = close_sym ->
            if depth <= 1 then i + 1
            else skip_balanced (i + 1) open_sym close_sym (depth - 1)
        | _ -> skip_balanced (i + 1) open_sym close_sym depth
    in
    let i =
      match kind_at i with
      | Sla_lexer.Symbol Sla_lexer.Less_than ->
          skip_balanced i Sla_lexer.Less_than Sla_lexer.Greater_than 0
      | _ -> i
    in
    let i =
      match kind_at i with
      | Sla_lexer.Symbol Sla_lexer.L_brace -> i + 1
      | _ -> i
    in
    let rec variants i =
      match kind_at i with
      | Sla_lexer.Ident vname ->
          let i = i + 1 in
          let i =
            match kind_at i with
            | Sla_lexer.Symbol Sla_lexer.Equal ->
                let i = i + 1 in
                let i =
                  match kind_at i with
                  | Sla_lexer.Symbol Sla_lexer.Minus -> i + 1
                  | _ -> i
                in
                (match kind_at i with
                 | Sla_lexer.Int_lit _ -> i + 1
                 | _ -> i)
            | _ -> i
          in
          (match kind_at i with
           | Sla_lexer.Symbol Sla_lexer.L_brace ->
               variant_kinds := (ename, vname, `Struct) :: !variant_kinds;
               variants
                 (skip_balanced i Sla_lexer.L_brace Sla_lexer.R_brace 0)
           | Sla_lexer.Symbol Sla_lexer.L_paren ->
               variant_kinds := (ename, vname, `Tuple) :: !variant_kinds;
               variants
                 (skip_balanced i Sla_lexer.L_paren Sla_lexer.R_paren 0)
           | _ ->
               variant_kinds := (ename, vname, `Unit) :: !variant_kinds;
               variants i)
      | Sla_lexer.Symbol Sla_lexer.Comma -> variants (i + 1)
      | _ -> ()
    in
    variants i
  in
  Array.iteri
    (fun i t ->
       match t.Sla_lexer.kind with
       | Sla_lexer.Keyword "fn" ->
           if i + 2 < n then
             (match
                (toks.(i + 1).Sla_lexer.kind, toks.(i + 2).Sla_lexer.kind)
              with
              | Sla_lexer.Ident nm, Sla_lexer.Symbol Sla_lexer.Less_than ->
                  generic_fn_names := nm :: !generic_fn_names
              | _ -> ())
       | Sla_lexer.Keyword "struct" ->
           if i + 1 < n then
             (match toks.(i + 1).Sla_lexer.kind with
              | Sla_lexer.Ident nm -> struct_names := nm :: !struct_names
              | _ -> ())
       | Sla_lexer.Keyword "enum" ->
           if i + 1 < n then
             (match toks.(i + 1).Sla_lexer.kind with
              | Sla_lexer.Ident nm ->
                  enum_names := nm :: !enum_names;
                  scan_enum_variants nm (i + 2)
              | _ -> ())
       | _ -> ())
    toks;
  (!struct_names, !enum_names, !generic_fn_names, !variant_kinds)

let parse_program ?seed toks =
  let toks = Array.of_list toks in
  let (own_structs, own_enums, own_generic_fns, own_variants) =
    scan_type_surface (Array.to_list toks)
  in
  let (seed_structs, seed_enums, seed_generic_fns, seed_variants) =
    match seed with
    | Some s -> s
    | None -> ([], [], [], [])
  in
  let st =
    { toks; pos = 0;
      struct_names = seed_structs @ own_structs;
      enum_names = seed_enums @ own_enums;
      generic_fn_names = seed_generic_fns @ own_generic_fns;
      tparams = [];
      slice_origin = None;
      variant_kinds = seed_variants @ own_variants;
      macro_names = [] }
  in
  let decls = ref [] in
  while kind st <> Sla_lexer.Eof do
    decls := List.rev_append (parse_decl st) !decls
  done;
  { decls = List.rev !decls }

let parse_source ?seed src =
  parse_program ?seed (Sla_lexer.tokenize src)
