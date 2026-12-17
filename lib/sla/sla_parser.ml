(* SLA parser for the unit-5 subset (see Sla_ast).  Grammar shapes
   follow the referee parser (sa_plugin_sla src/parser.zig):
   [fn] declarations with [name: type] parameters and [-> type]
   returns, [let]/[return] statements, [while]/[for] loops,
   expression-oriented blocks with an optional tail expression,
   and Rust-like operator precedence.  Constructs outside the
   subset fail with a named "not in sla unit 5 subset" error at
   the offending token. *)

open Sla_ast

type state = { toks : Sla_lexer.token array; mutable pos : int }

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
  err st (what ^ " is not in the sla unit 5 subset")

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

let ty_of_name st name =
  match name with
  | "i8" -> Sa_types.I8 | "i16" -> Sa_types.I16 | "i32" -> Sa_types.I32
  | "i64" | "int" | "isize" -> Sa_types.I64
  | "u8" -> Sa_types.U8 | "u16" -> Sa_types.U16 | "u32" -> Sa_types.U32
  | "u64" | "usize" -> Sa_types.U64
  | "f32" -> Sa_types.F32 | "f64" | "float" -> Sa_types.F64
  | "bool" -> Sa_types.I1
  | "void" -> Sa_types.Void
  | "ptr" | "string" -> Sa_types.Ptr
  | _ ->
      err st
        (Printf.sprintf
           "type '%s' is not in the sla unit 5 subset (integer/bool/void types; string/ptr only as string literal values)"
           name)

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
                "array length '%s' is not in the sla unit 5 subset \
                 (decimal length 0..8192)"
                lexeme))
  | _ ->
      err st
        (Printf.sprintf "expected an array length, found %s"
           (Sla_lexer.describe (cur st)))

let parse_ty st =
  match kind st with
  | Sla_lexer.Ident name -> advance st; Prim (ty_of_name st name)
  | Sla_lexer.Symbol Sla_lexer.L_bracket ->
      advance st;
      let elem =
        match kind st with
        | Sla_lexer.Ident name -> advance st; ty_of_name st name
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
      unsupported st "borrow types (&T)"
  | _ ->
      err st
        (Printf.sprintf "expected a type, found %s"
           (Sla_lexer.describe (cur st)))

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
      (* [^x] is the SLA move prefix; scalar unit 1 treats it as a
         loud unsupported form rather than a bitwise not. *)
      unsupported st "move expressions (^x)"
  | Sla_lexer.Symbol Sla_lexer.Ampersand ->
      unsupported st "borrow expressions (&x)"
  | _ -> parse_postfix st

and parse_postfix st =
  let e = parse_primary st in
  let e =
    match (e.edesc, kind st) with
    | Ident name, Sla_lexer.Symbol Sla_lexer.L_paren ->
        advance st;
        let args = parse_args st in
        expect_sym st Sla_lexer.R_paren "')'";
        { edesc = Call (name, args); espan = e.espan }
    | _ -> e
  in
  let rec indices e =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.L_bracket ->
        let sp = span st in
        advance st;
        let idx = parse_expr st in
        (match kind st with
         | Sla_lexer.Symbol Sla_lexer.Range ->
             unsupported st "slice expressions (a[lo..hi])"
         | _ -> ());
        expect_sym st Sla_lexer.R_bracket "']' after index";
        indices { edesc = Index (e, idx); espan = sp }
    | Sla_lexer.Symbol Sla_lexer.Dot ->
        unsupported st "field/method access"
    | _ -> e
  in
  indices e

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
  | Sla_lexer.Ident name -> advance st; { edesc = Ident name; espan = sp }
  | Sla_lexer.Symbol Sla_lexer.L_paren ->
      advance st;
      let e = parse_expr st in
      expect_sym st Sla_lexer.R_paren "')'";
      e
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
  | Sla_lexer.Keyword "if" -> parse_if st
  | Sla_lexer.Invalid ->
      err st (Printf.sprintf "invalid character '%s'" (cur st).Sla_lexer.lexeme)
  | _ ->
      err st
        (Printf.sprintf "expected an expression, found %s"
           (Sla_lexer.describe (cur st)))

and parse_if st =
  let sp = span st in
  expect_kw st "if";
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

and parse_block st =
  expect_sym st Sla_lexer.L_brace "'{'";
  let stmts = ref [] in
  let tail = ref None in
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
        (* assignment or expression statement / tail *)
        (match (kind st, st.toks.(min (st.pos + 1) (Array.length st.toks - 1)).Sla_lexer.kind) with
         | Sla_lexer.Ident _, Sla_lexer.Symbol Sla_lexer.L_bracket ->
             let e = parse_expr st in
             (match kind st with
              | Sla_lexer.Symbol s
                when s = Sla_lexer.Equal || s = Sla_lexer.Plus_equal
                     || s = Sla_lexer.Minus_equal
                     || s = Sla_lexer.Asterisk_equal
                     || s = Sla_lexer.Slash_equal
                     || s = Sla_lexer.Percent_equal ->
                  (match e.edesc with
                   | Index (target, idx) ->
                       advance st;
                       let value = parse_expr st in
                       expect_sym st Sla_lexer.Semicolon "';'";
                       let op =
                         match s with
                         | Sla_lexer.Equal -> None
                         | Sla_lexer.Plus_equal -> Some Add
                         | Sla_lexer.Minus_equal -> Some Sub
                         | Sla_lexer.Asterisk_equal -> Some Mul
                         | Sla_lexer.Slash_equal -> Some Div
                         | _ -> Some Rem
                       in
                       stmts :=
                         { sdesc = Index_assign (target, idx, op, value);
                           sspan = e.espan } :: !stmts;
                       loop ()
                   | _ ->
                       err st
                         "assignment target must be a variable or an \
                          array index in sla unit 5")
              | _ ->
                  if accept_sym st Sla_lexer.Semicolon then begin
                    stmts := { sdesc = Expr_stmt e; sspan = e.espan } :: !stmts;
                    loop ()
                  end else
                    (match kind st with
                     | Sla_lexer.Symbol Sla_lexer.R_brace ->
                         tail := Some e; advance st
                     | _ ->
                         err st
                           (Printf.sprintf
                              "expected ';' or '}', found %s"
                              (Sla_lexer.describe (cur st)))))
         | Sla_lexer.Ident name, Sla_lexer.Symbol s
           when s = Sla_lexer.Equal || s = Sla_lexer.Plus_equal
                || s = Sla_lexer.Minus_equal || s = Sla_lexer.Asterisk_equal
                || s = Sla_lexer.Slash_equal || s = Sla_lexer.Percent_equal ->
             stmts := parse_assign st name s :: !stmts; loop ()
         | _ ->
             let e = parse_expr st in
             if accept_sym st Sla_lexer.Semicolon then begin
               stmts := { sdesc = Expr_stmt e; sspan = e.espan } :: !stmts;
               loop ()
             end else
               (match kind st with
                | Sla_lexer.Symbol Sla_lexer.R_brace ->
                    tail := Some e; advance st
                | _ ->
                    (match e.edesc with
                     | If_expr _ ->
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

and parse_assign st name sym =
  let sp = span st in
  advance st; (* name *)
  advance st; (* operator *)
  let value = parse_expr st in
  expect_sym st Sla_lexer.Semicolon "';'";
  let rhs =
    match sym with
    | Sla_lexer.Equal -> value
    | Sla_lexer.Plus_equal ->
        { edesc = Binary (Add, { edesc = Ident name; espan = sp }, value); espan = sp }
    | Sla_lexer.Minus_equal ->
        { edesc = Binary (Sub, { edesc = Ident name; espan = sp }, value); espan = sp }
    | Sla_lexer.Asterisk_equal ->
        { edesc = Binary (Mul, { edesc = Ident name; espan = sp }, value); espan = sp }
    | Sla_lexer.Slash_equal ->
        { edesc = Binary (Div, { edesc = Ident name; espan = sp }, value); espan = sp }
    | Sla_lexer.Percent_equal ->
        { edesc = Binary (Rem, { edesc = Ident name; espan = sp }, value); espan = sp }
    | _ -> value
  in
  { sdesc = Assign (name, rhs); sspan = sp }

let parse_params st =
  expect_sym st Sla_lexer.L_paren "'('";
  let params = ref [] in
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.R_paren -> ()
   | _ ->
       let rec loop () =
         (match kind st with
          | Sla_lexer.Symbol Sla_lexer.Ampersand ->
              unsupported st "borrow parameters (&name)"
          | Sla_lexer.Symbol Sla_lexer.Caret ->
              unsupported st "move parameters (^name)"
          | _ -> ());
         let pname = expect_ident st "a parameter name" in
         expect_sym st Sla_lexer.Colon "':'";
         let pty = parse_ty st in
         params := { pname; pty } :: !params;
         if accept_sym st Sla_lexer.Comma then
           (match kind st with
            | Sla_lexer.Symbol Sla_lexer.R_paren -> ()
            | _ -> loop ())
       in
       loop ());
  expect_sym st Sla_lexer.R_paren "')'";
  List.rev !params

let parse_func st ~is_extern =
  let sp = span st in
  expect_kw st "fn";
  let fname = expect_ident st "a function name" in
  (match kind st with
   | Sla_lexer.Symbol Sla_lexer.Less_than ->
       unsupported st "generic functions"
   | _ -> ());
  let params = parse_params st in
  let ret_ty =
    if accept_sym st Sla_lexer.Arrow then parse_ty st else Prim Sa_types.Void
  in
  if is_extern then begin
    expect_sym st Sla_lexer.Semicolon "';' after extern fn declaration";
    { fname; params; ret_ty; body = { stmts = []; tail = None };
      is_extern = true; fspan = sp }
  end else begin
    let body = parse_block st in
    { fname; params; ret_ty; body; is_extern = false; fspan = sp }
  end

let parse_decl st =
  let sp = span st in
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.At ->
      advance st;
      (match kind st with
       | Sla_lexer.Ident "import" ->
           advance st;
           (match kind st with
            | Sla_lexer.String_lit raw ->
                advance st;
                ignore (accept_sym st Sla_lexer.Semicolon);
                Import (decode_string st raw, sp)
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
                Test { tname; tbody; tspan = sp }
            | _ -> err st "expected a string name after @test")
       | Sla_lexer.Ident other ->
           err st
             (Printf.sprintf
                "@%s declarations are not in the sla unit 5 subset" other)
       | _ ->
           err st
             (Printf.sprintf "expected a declaration after '@', found %s"
                (Sla_lexer.describe (cur st))))
  | Sla_lexer.Keyword "pub" ->
      advance st;
      let is_extern = accept_kw st "extern" in
      Func (parse_func st ~is_extern)
  | Sla_lexer.Keyword "extern" ->
      advance st;
      Func (parse_func st ~is_extern:true)
  | Sla_lexer.Keyword "fn" -> Func (parse_func st ~is_extern:false)
  | Sla_lexer.Keyword kw ->
      err st
        (Printf.sprintf
           "'%s' declarations are not in the sla unit 5 subset" kw)
  | Sla_lexer.Invalid ->
      err st (Printf.sprintf "invalid character '%s'" (cur st).Sla_lexer.lexeme)
  | _ ->
      err st
        (Printf.sprintf "expected a declaration, found %s"
           (Sla_lexer.describe (cur st)))

let parse_program toks =
  let st = { toks = Array.of_list toks; pos = 0 } in
  let decls = ref [] in
  while kind st <> Sla_lexer.Eof do
    decls := parse_decl st :: !decls
  done;
  { decls = List.rev !decls }

let parse_source src = parse_program (Sla_lexer.tokenize src)
