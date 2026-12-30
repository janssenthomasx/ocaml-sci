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
  (* cold36: name registries as hash sets, not lists.  The
     seed is the union surface of the whole import graph
     (duplicates included), so [List.mem] over it made every
     type/name probe a linear string-compare scan; set
     membership is the same predicate.  Built once per
     [parse_program] from seed + own surface (duplicates
     collapse); never mutated during the parse. *)
  struct_names : (string, unit) Hashtbl.t;
  enum_names : (string, unit) Hashtbl.t;
  generic_fn_names : (string, unit) Hashtbl.t;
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
  (* cold36: keyed by (enum, variant); built add-if-absent
     seed-first so the first entry wins, exactly the old
     [List.find_opt] over [seed @ own] semantics *)
  variant_kinds : (string * string, [ `Unit | `Struct | `Tuple ]) Hashtbl.t;
  (* macro names declared so far in this file (unit 21 S3a);
     a second declaration of one name is a Redeclaration.
     Cross-file duplicates (imports splice several files into
     one program) are caught again when the lowering builds
     its macro registry. *)
  mutable macro_names : string list;
  (* inside an [async fn] body (unit 21 S4d): [await] is only
     accepted there.  Async functions lower eagerly (the body
     runs to completion at the call, [await e] is [e]); there
     is no suspension/state-machine lowering in this subset,
     so interleaving semantics are not modelled. *)
  mutable in_async : bool;
  (* declaration sublanguage kinds registered so far in this
     file by [@sublanguage <kind>;] (BH, referee J-1); a
     [shader] declaration is only recognised after its kind
     registers, exactly as in the referee parser *)
  mutable sublanguages : string list;
  (* cold33: set at the sole [Defer] construction site;
     [parse_program] skips the whole-AST [desugar_defers]
     rebuild when no defer was parsed (the desugar is the
     identity then: no own defers, no emitted copies, no
     snapshots), so output bytes are unchanged *)
  mutable saw_defer : bool;
  (* slabob: [@rattle_compat;] file switch; plain [let] then
     parses as immutable [Let_const], [let mut] as [Let] *)
  mutable rattle_compat : bool;
  (* slabob P0-B: while parsing a [for] range's low bound,
     [..] belongs to the for-header, not a range value *)
  mutable no_range_expr : bool;
  (* slabob r9e: while parsing a prefix-unary operand under
     [@rattle_compat;], a trailing [as] belongs to the whole
     unary expression (Rust precedence: [!point as u32] is
     [(!point) as u32], bob mesh.rt rings.put), not to the
     operand's postfix chain.  [parse_expr] clears it for
     delimited subexpressions (parens, arguments, indexes). *)
  mutable no_cast_expr : bool;
  (* slabob P0-E: enclosing [mod] prefix while parsing a
     module body, so trait declarations/impls inside the
     module register under [prefix__Trait] instead of
     colliding with a same-named outer trait *)
  mutable mod_prefix : string option;
  (* slabob R5-D: types declared [derive(Copy)] so far in
     this file, for nested [derive(Copy)] validation *)
  copy_types : (string, unit) Hashtbl.t;
  (* slabob R5-D: integer consts declared in this file, for
     array lengths spelled by name ([[Real; STACK]],
     [[0; KEPT]]) *)
  const_lens : (string, int) Hashtbl.t;
  (* slabob R6 const-eval: known [const fn]s and top-level
     consts (this file's prescan plus the whole-program seed
     from [Sla_rattle_mod]), evaluated local [const] bindings
     in scope for array lengths ([[u8; S.1]]), the const
     generic parameters of the declaration being parsed
     ([first<const N: usize>]), and whether a [u128]/[i128]
     type or literal appeared (the pair struct declaration is
     injected at [parse_program] exit). *)
  mutable const_env : Sla_const_eval.env;
  mutable const_locals : (string * Sla_const_eval.value) list;
  mutable const_tparams : string list;
  mutable last_const_tparams : string list;
  mutable saw_u128 : bool;
  mutable saw_i128 : bool;
  (* demo-98: loop-value / labeled-loop desugar state *)
  mutable loop_depth : int;
  mutable loop_val_stack : string list;
  mutable label_stack : (string * int * string * string) list;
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

(* slabob R5-D: an assignment statement may end a block
   without a semicolon ([if c { lo = mid } else { hi = mid }],
   anim.rt); the [}] is left for [parse_block]'s loop. *)
let expect_semi_or_brace st =
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Semicolon -> advance st
  | Sla_lexer.Symbol Sla_lexer.R_brace -> ()
  | _ ->
      err st
        (Printf.sprintf "expected ';' or '}', found %s"
           (Sla_lexer.describe (cur st)))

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

(* slabob P0-H: a name in fn/method/field position may be an
   SLA keyword ([fn go(...)], [x.go()], [s.union(..)]): the
   position is unambiguous, so the keyword reads as the name. *)
let expect_name st what =
  match kind st with
  | Sla_lexer.Ident s | Sla_lexer.Keyword s -> advance st; s
  | _ ->
      err st
        (Printf.sprintf "expected %s, found %s" what
           (Sla_lexer.describe (cur st)))

(* slabob P0-B: lifetimes lex as quoted identifiers (['a]);
   they are accepted and dropped everywhere they may appear
   (type parameters, references, type arguments) — the
   frontend's borrow rules do not model lifetimes. *)
let is_lifetime_name name =
  String.length name > 1 && name.[0] = '\''

let accept_lifetime st =
  match kind st with
  | Sla_lexer.Ident name when is_lifetime_name name ->
      Sla_error.warn (span st)
        (Printf.sprintf
           "lifetime %s is dropped; borrow lifetimes are \
            not modelled (proof omitted)"
           name);
      advance st; true
  | _ -> false

let unsupported st what =
  err st (what ^ " is not in the sla unit 7 subset")

(* Decode a raw string lexeme (quotes included).  Only the escapes
   the unit-1 surface needs plus slabob R5-C [\xHH] (one byte,
   packed.rt byte-string data) and [\u{...}] (one codepoint,
   UTF-8 encoded); anything else is a loud error. *)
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
           | 'x' ->
               let hex j =
                 if j >= n - 1 then -1
                 else
                   let c = raw.[j] in
                   if c >= '0' && c <= '9' then Char.code c - 48
                   else if c >= 'a' && c <= 'f' then Char.code c - 87
                   else if c >= 'A' && c <= 'F' then Char.code c - 55
                   else -1
               in
               let hi = hex (i + 2) and lo = hex (i + 3) in
               if hi < 0 || lo < 0 then
                 err st "string escape '\\x' needs two hex digits";
               Buffer.add_char buf (Char.chr ((hi * 16) + lo));
               go (i + 4)
           | 'u' ->
               if i + 2 >= n - 1 || raw.[i + 2] <> '{' then
                 err st "string escape '\\u' needs a {hex} codepoint";
               let rec scan j acc ndig =
                 if j >= n - 1 then
                   err st "unterminated string escape '\\u{...}'"
                 else if raw.[j] = '}' then
                   if ndig = 0 then
                     err st "string escape '\\u{}' needs hex digits"
                   else (acc, j + 1)
                 else
                   let c = raw.[j] in
                   let v =
                     if c >= '0' && c <= '9' then Char.code c - 48
                     else if c >= 'a' && c <= 'f' then Char.code c - 87
                     else if c >= 'A' && c <= 'F' then Char.code c - 55
                     else -1
                   in
                   if v < 0 then
                     err st "string escape '\\u{...}' needs hex digits";
                   scan (j + 1) ((acc * 16) + v) (ndig + 1)
               in
               let cp, next = scan (i + 3) 0 0 in
               if cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF)
               then
                 err st
                   (Printf.sprintf
                      "string escape '\\u{%x}' is not a Unicode \
                       scalar value"
                      cp);
               Buffer.add_utf_8_uchar buf (Uchar.of_int cp);
               go next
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
  | "u32" | "char" -> Some Sa_types.U32
     (* slabob R6: [char] is a u32 codepoint word; char
        literals already lex as codepoints. *)
  | "u64" | "usize" -> Some Sa_types.U64
  | "f32" -> Some Sa_types.F32 | "f64" | "float" -> Some Sa_types.F64
  | "bool" -> Some Sa_types.I1
  | "void" -> Some Sa_types.Void
  | "ptr" | "string" | "String" | "str" -> Some Sa_types.Ptr
  | _ -> None

(* A path [a::b::Name] (trait position in a qualified
   associated type): only the last segment names the trait
   in this frontend (modules are spliced flat).  The impl
   head parser has its own copy ([parse_trait_path] below);
   this one sits before [parse_ty] for [<T as Trait>::Assoc]. *)
let parse_trait_path_fwd st =
  let name = ref (expect_ident st "a trait name") in
  while accept_sym st Sla_lexer.Double_colon do
    name := expect_ident st "a trait path segment"
  done;
  !name

(* Array length: a plain decimal literal (underscores allowed).
   The cap keeps whole-array copy unrolling bounded; referee
   fixed arrays in the corpus are far below it. *)
let parse_array_len st =
  let check_len name n =
    if n >= 0 && n <= 8192 then n
    else
      err st
        (Printf.sprintf
           "array length const '%s' = %d is not in the sla \
            unit 7 subset (length 0..8192)"
           name n)
  in
  match kind st with
  | Sla_lexer.Ident name -> (
      let peek off =
        st.toks.(min (st.pos + off) (Array.length st.toks - 1))
          .Sla_lexer.kind
      in
      match (peek 1, peek 2) with
      | Sla_lexer.Symbol Sla_lexer.Dot, Sla_lexer.Int_lit lexeme
        when st.rattle_compat -> (
          (* slabob R6: [[u8; S.1]] -- a const tuple field as
             an array length (bob's [t!] macro body).  [S] is
             the evaluated local [const] registered by
             [parse_let]. *)
          match List.assoc_opt name st.const_locals with
          | Some v -> (
              let idx = int_of_string_opt lexeme in
              let field =
                match (v, idx) with
                | Sla_const_eval.VArr a, Some i
                  when i >= 0 && i < Array.length a ->
                    Some a.(i)
                | Sla_const_eval.VTuple vs, Some i ->
                    List.nth_opt vs i
                | _ -> None
              in
              match field with
              | Some (Sla_const_eval.VInt n) ->
                  advance st; advance st; advance st;
                  check_len (name ^ "." ^ lexeme) (Int64.to_int n)
              | _ ->
                  err st
                    (Printf.sprintf
                       "array length '%s.%s' is not an integer \
                        field of an evaluated const tuple"
                       name lexeme))
          | None ->
              err st
                (Printf.sprintf
                   "array length '%s.%s': '%s' is not an \
                    evaluated const in scope"
                   name lexeme name))
      | _ -> (
          (* slabob R5-D: [[T; STACK]] / [[0; KEPT]] array
             length by const name (same-file integer const
             prescanned in [parse_program]); R6 adds evaluated
             local consts, const-generic parameters (the [-1]
             sentinel, resolved by const evaluation at the
             call site and loud anywhere else), and seeded
             cross-module consts. *)
          match List.assoc_opt name st.const_locals with
          | Some (Sla_const_eval.VInt n) when st.rattle_compat ->
              advance st;
              check_len name (Int64.to_int n)
          | _ -> (
              match Hashtbl.find_opt st.const_lens name with
              | Some n ->
                  advance st;
                  check_len name n
              | None ->
                  if List.mem name st.const_tparams then begin
                    advance st; -1
                  end else if st.rattle_compat then begin
                    let evaluated =
                      try
                        Some
                          (Sla_const_eval.eval_const_name st.const_env
                             ~home:[] (span st) name)
                      with
                      | Sla_const_eval.Not_const _ -> None
                      | Sla_const_eval.Const_error (sp, msg) ->
                          Sla_error.error sp msg
                    in
                    match evaluated with
                    | Some (Sla_const_eval.VInt n) ->
                        advance st;
                        check_len name (Int64.to_int n)
                    | _ ->
                        err st
                          (Printf.sprintf
                             "array length const '%s' is not an \
                              integer const declared in this file \
                              or seeded from another module"
                             name)
                  end else
                    err st
                      (Printf.sprintf
                         "array length const '%s' is not an integer \
                          const declared in this file (cross-module \
                          array length consts are not in the slabob \
                          subset yet)"
                         name))))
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

(* Slabob R6 const-eval at a [const] declaration site: try to
   evaluate [value] with the known const fns/consts and the
   evaluated local consts in scope.  The annotation's array
   length, when present, is the const-generic argument of a
   [first<const N>] call.  Returns the value on success;
   [Not_const] is [None] (the caller decides whether a
   fallback is legal), a hard const failure (assert/div0/
   bounds) is a loud parse error at its span. *)
let try_const_eval st ann (value : expr) : Sla_const_eval.value option =
  let env = st.const_env in
  let saved_len = env.Sla_const_eval.generic_len in
  env.Sla_const_eval.generic_len <-
    (match ann with
     | Some (Array_ty (_, n)) when n >= 0 -> Some n
     | _ -> saved_len);
  let locals =
    List.map (fun (n, v) -> (n, ref v)) st.const_locals
  in
  let result =
    try Some (Sla_const_eval.eval_expr env ~home:[] locals value)
    with
    | Sla_const_eval.Not_const _ -> None
    | Sla_const_eval.Const_error (sp, msg) -> Sla_error.error sp msg
  in
  env.Sla_const_eval.generic_len <- saved_len;
  result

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
  | Sla_lexer.Symbol Sla_lexer.Bang ->
      (* Rattle/Rust never type [!] (panic stubs): Void *)
      advance st;
      Prim Sa_types.Void
  | Sla_lexer.Symbol Sla_lexer.Asterisk ->
      (* face8 typed raw pointer [*S] (referee FFI spelling,
         rosetta115 [*Opaque]): collapses to the untyped
         [ptr] / Raw_ptr surface -- the pointee name is
         documentation for the FFI handle, no deref or field
         access is implied (those stay unsafe ptr ops).
         Only a declared struct/enum name (optionally
         generic, [struct Rc<T>;] shape) may be pointed at;
         [*i32] and friends stay loud. *)
      advance st;
      (* demo-99: Rust [*const T] / [*mut T] raw pointers
         collapse to the same [Raw_ptr] surface; the pointee
         type is documentation (deref stays unsafe-gated in
         the lowering). *)
      if st.rattle_compat then begin
        ignore (accept_kw st "const");
        ignore (accept_kw st "mut")
      end;
      (match kind st with
       | _ when st.rattle_compat ->
           ignore (parse_ty_primary ~sugar_ok st);
           Raw_ptr
       | Sla_lexer.Ident name
         when Hashtbl.mem st.struct_names name
              || Hashtbl.mem st.enum_names name ->
           advance st;
           if accept_sym st Sla_lexer.Less_than then begin
             ignore (parse_ty_args ~sugar_ok st);
             expect_gt st "pointee type arguments"
           end;
           Raw_ptr
       | _ ->
           unsupported st
             "typed raw pointers to non-struct types (*T; \
              only *<declared struct/enum> / ptr is in the \
              face8 subset)")
  | Sla_lexer.Ident "Self" ->
      (* slabob P0-D: [Self] and [Self::Assoc] in trait/impl
         signatures and bodies.  Encoded as [Ty_var]s; the
         lowering pre-rewrite substitutes the impl target
         (and its associated-type bindings) before async/mono,
         so no later pass sees them except a trait signature,
         where [Self] stays abstract (dyn dispatch over a
         [Self]-returning trait is object-unsafe and stays
         loud downstream). *)
      advance st;
      if accept_sym st Sla_lexer.Double_colon then
        Ty_var
          ("Self::" ^ expect_ident st "an associated type name")
      else Ty_var "Self"
  | Sla_lexer.Symbol Sla_lexer.Less_than ->
      (* slabob P0-D: qualified associated projection
         [<Self as Trait>::Output] / [<Real as Add>::Output]
         (minimal subset: the trait qualifier is recorded
         nowhere, resolution is by target + associated name
         in the lowering pre-rewrite, ambiguity is loud). *)
      advance st;
      let target =
        match kind st with
        | Sla_lexer.Ident name ->
            advance st; name
        | _ ->
            err st
              "expected a type name in a qualified associated \
               type (<T as Trait>::Assoc)"
      in
      if accept_sym st Sla_lexer.Less_than then begin
        ignore (parse_ty_args ~sugar_ok st);
        expect_gt st "qualified associated type arguments"
      end;
      expect_kw st "as";
      ignore (parse_trait_path_fwd st);
      if accept_sym st Sla_lexer.Less_than then begin
        ignore (parse_ty_args ~sugar_ok st);
        expect_gt st "qualified associated trait arguments"
      end;
      expect_gt st "qualified associated type";
      expect_sym st Sla_lexer.Double_colon
        "'::' in a qualified associated type";
      Ty_var
        (target ^ "::"
         ^ expect_ident st "an associated type name")
  | Sla_lexer.Ident ("Box" as name)
    when not (Hashtbl.mem st.struct_names name) ->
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
  | Sla_lexer.Ident (("RefCell" | "Cell") as name)
    when not (Hashtbl.mem st.struct_names name) ->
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
  | Sla_lexer.Ident (("Rc" | "Arc" | "Weak") as name)
    when not (Hashtbl.mem st.struct_names name) ->
      (* Builtin [Rc<T>] / [Arc<T>] / [Weak<T>] (BC line);
         a user-declared generic struct with one of these
         names keeps the generic-struct route below. *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st (name ^ " element type");
           Rc_ty
             ( (match name with
                | "Rc" -> Rc
                | "Arc" -> Arc
                | _ -> Weak),
               elem )
       | _ ->
           err st
             (Printf.sprintf
                "bare '%s' without an element type is not in \
                 the sla subset (write %s<T>)"
                name name))
  | Sla_lexer.Ident "Slice"
    when not (Hashtbl.mem st.struct_names "Slice") ->
      (* Builtin [Slice<T>] (S4c app bodies): the sa_std app
         surface spelling of the unit-21 slice type [&[T]];
         a user-declared generic struct named [Slice] keeps
         the generic-struct route below. *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st "Slice element type";
           Slice_ty elem
       | _ ->
           err st
             "bare 'Slice' without an element type is not in \
              the sla subset (write Slice<T>)")
  | Sla_lexer.Ident
      (("HashMap" | "BTreeMap" | "HashSet" | "BTreeSet") as name)
    when not (Hashtbl.mem st.struct_names name)
         && not (Hashtbl.mem st.enum_names name) ->
      (* Builtin collection types (unit 21 S4d field derive):
         [HashMap<K, i32>] / [BTreeMap<K, i32>] /
         [HashSet<K>] / [BTreeSet<K>] with [K] = [string] /
         [str] / [i32] (map values are always [i32] in this
         subset; B-tree [i32] keys stay the loud referee
         gate).  A user-declared type with one of these names
         keeps the named-type route below. *)
      advance st;
      let is_map = name = "HashMap" || name = "BTreeMap" in
      let coll_kind =
        if name = "BTreeMap" || name = "BTreeSet" then Btree
        else Hash
      in
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let key =
             match kind st with
             | Sla_lexer.Ident ("string" | "String" | "str") ->
                 advance st;
                 Str_key
             | Sla_lexer.Ident "i32" ->
                 advance st;
                 if coll_kind = Btree then
                   err st
                     (Printf.sprintf
                        "%s with i32 keys is not in the sla unit \
                         10 subset (the referee gates B-tree \
                         integer keys loudly, gaps #30/#16; use \
                         %s for i32 keys)"
                        name
                        (if is_map then "HashMap" else "HashSet"));
                 I32_key
             | _ ->
                 err st
                   (Printf.sprintf
                      "%s keys must be str or i32 in sla unit 10 \
                       (write %s<string%s> or %s<i32%s>)"
                      name name
                      (if is_map then ", i32" else "")
                      name
                      (if is_map then ", i32" else ""))
           in
           if is_map then begin
             expect_sym st Sla_lexer.Comma "',' in map type";
             (match kind st with
              | Sla_lexer.Ident "i32" -> advance st
              | _ ->
                  err st
                    "map values are i32 in sla unit 10 (write \
                     HashMap<K, i32> / BTreeMap<K, i32>)")
           end;
           expect_gt st (Printf.sprintf "%s type arguments" name);
           if is_map then Map_ty (coll_kind, ref (Some key))
           else Set_ty (coll_kind, ref (Some key))
       | _ ->
           err st
             (Printf.sprintf
                "bare '%s' without type arguments is not in the \
                 sla unit 21 S4d subset (write %s)"
                name
                (if is_map then name ^ "<string, i32>"
                 else name ^ "<string>")))
  | Sla_lexer.Ident (("future" | "Task") as name)
    when not (Hashtbl.mem st.struct_names name)
         && not (Hashtbl.mem st.enum_names name) ->
      (* [future<T>] / [Task<T>] (BA async) *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st (name ^ " element type");
           if name = "future" then Future_ty elem else Task_ty elem
       | _ ->
           err st
             (Printf.sprintf
                "bare '%s' without an element type is not in the \
                 sla async subset (write %s<T>)" name name))
  | Sla_lexer.Keyword ("dyn" | "impl") ->
      (* BT: [dyn Trait] trait object, desugared to the
         generated fat-pointer struct [__BtDyn_<Trait>]
         (tag + data) by Sla_async; [Rc<dyn T>] /
         [Box<dyn T>] / [&dyn T] compose from it.
         slabob R5-C: [dyn Fn(A) -> B] / [FnMut] / [FnOnce]
         (gauge.rt [&dyn Fn(usize) -> _], render.rt
         [&(dyn Fn(V3, Real) -> V3 + Unconditional)]) parses
         to the closure type; trailing [+ Trait] bounds are
         recorded nowhere (Sync/Unconditional are proof-side
         in Rattle) and warn as a downgrade.  Slabob R8-C:
         a [_] return is the inferred-return placeholder
         [Ty_var "__dyn_ret"] (csg.rt [q], lang.rt [point]
         return a tuple/struct through it); mono resolves
         it from the coerced closure/fn item, never void. *)
      advance st;
      let tname = expect_ident st "a trait name after 'dyn'" in
      if tname = "FnMut" || tname = "FnOnce" then
        Sla_error.warn (span st)
          (Printf.sprintf
             "dyn %s is modelled as dyn Fn (downgrade: \
              FnMut capture write-back / FnOnce consumption \
              are not modelled)"
             tname);
      if
        List.mem tname [ "Fn"; "FnMut"; "FnOnce" ]
        && kind st = Sla_lexer.Symbol Sla_lexer.L_paren
      then begin
        advance st;
        let args =
          match kind st with
          | Sla_lexer.Symbol Sla_lexer.R_paren ->
              advance st; []
          | _ ->
              let rec loop acc =
                let arg =
                  match kind st with
                  | Sla_lexer.Ident "_" ->
                      advance st; Prim Sa_types.I64
                  | _ -> parse_ty ~sugar_ok st
                in
                if accept_sym st Sla_lexer.Comma then
                  match kind st with
                  | Sla_lexer.Symbol Sla_lexer.R_paren ->
                      advance st; List.rev (arg :: acc)
                  | _ -> loop (arg :: acc)
                else begin
                  expect_sym st Sla_lexer.R_paren
                    "')' after dyn Fn argument types";
                  List.rev (arg :: acc)
                end
              in
              loop []
        in
        let ret =
          if accept_sym st Sla_lexer.Arrow then
            match kind st with
            | Sla_lexer.Ident "_" ->
                advance st; Ty_var "__dyn_ret"
            | _ -> parse_ty ~sugar_ok st
          else Prim Sa_types.Void
        in
        while accept_sym st Sla_lexer.Plus do
          Sla_error.warn (span st)
            "dyn Fn bound (+ Sync / + Unconditional) is \
             dropped; thread-safety of the captured \
             environment is not modelled (proof omitted)";
          ignore (parse_trait_path_fwd st);
          if accept_sym st Sla_lexer.Less_than then begin
            ignore (parse_ty_args ~sugar_ok st);
            expect_gt st "dyn Fn bound type arguments"
          end
        done;
        Closure_ty (args, ret)
      end else Struct_ty ("__BtDyn_" ^ tname)
  | Sla_lexer.Ident "Chan"
    when not (Hashtbl.mem st.struct_names "Chan") ->
      (* face4: [Chan<T>] goroutine channel; [Sla_async]
         rewrites it to the [u64] runtime handle. *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st "Chan element type";
           Generic_ty ("Chan", [ elem ])
       | _ ->
           err st
             "bare 'Chan' without an element type is not in \
              the sla subset (write Chan<T>)")
  | Sla_lexer.Symbol Sla_lexer.L_paren ->
      (* face4: tuple type [(A, B)] (channel payloads and
         [monitor] results); [Sla_async] rewrites it to a
         generated pair struct with fields ["0"]/["1"]. *)
      advance st;
      (* slabob R6: unit type [()] ([Result<(), Fail>]) is
         one zero word ([i64]); [void] cannot be a payload
         field in this frontend. *)
      if accept_sym st Sla_lexer.R_paren then Prim Sa_types.I64
      else
      let first = parse_ty ~sugar_ok st in
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Comma ->
           let rec rest acc =
             if accept_sym st Sla_lexer.Comma then
               match kind st with
               | Sla_lexer.Symbol Sla_lexer.R_paren -> List.rev acc
               | _ -> rest (parse_ty ~sugar_ok st :: acc)
             else List.rev acc
           in
           let elems = rest [ first ] in
           expect_sym st Sla_lexer.R_paren "')' after tuple type";
           Generic_ty ("__SlaTuple", elems)
       | _ ->
           expect_sym st Sla_lexer.R_paren "')' after parenthesised type";
           first)
  | Sla_lexer.Ident "Mutex"
    when not (Hashtbl.mem st.struct_names "Mutex") ->
      (* BT: [Mutex<T>] (thread pool), modelled by Sla_async
         as a generated struct over sa_sync_mutex_*. *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st "Mutex element type";
           Generic_ty ("Mutex", [ elem ])
       | _ ->
           err st
             "bare 'Mutex' without an element type is not in \
              the sla subset (write Mutex<T>)")
  | Sla_lexer.Ident (("Vec" | "VecDeque") as _name) ->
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
  | Sla_lexer.Ident "GrowVec"
    when not (Hashtbl.mem st.struct_names "GrowVec")
         && not (Hashtbl.mem st.enum_names "GrowVec") ->
      (* gapfix-d: bare [GrowVec<T>] (Zig std surface; the
         modelled sla_std/wrap/growvec.sla only exposes the
         sla_growvec_* free functions, so the bare type name
         was unregistered) reads as the Vec carrier it wraps
         -- same copy semantics (docs/SLA_FRONTEND.md); the
         SA growvec capacity bound is not modelled, warned
         at the constructor in sla_lower.  A user-declared
         GrowVec keeps the generic-struct route below. *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st "GrowVec element type";
           Vec_ty elem
       | _ ->
           err st
             "bare 'GrowVec' without an element type is not \
              in the sla subset (write GrowVec<T>)")
  | Sla_lexer.Ident "Bytes"
    when not (Hashtbl.mem st.struct_names "Bytes")
         && not (Hashtbl.mem st.enum_names "Bytes") ->
      (* gapfix-d: bare [Bytes] (Zig std surface; the
         modelled sla_std/bytes.sla struct only registers
         when imported) reads as its [Vec<u8>] carrier.
         Importing sla_std/bytes.sla declares the struct and
         keeps the struct route; [Bytes::from]/[Bytes::new]
         lower in sla_lower with a downgrade warning. *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           err st
             "'Bytes' takes no type arguments in the sla \
              subset (Bytes is the Vec<u8> carrier)"
       | _ -> Vec_ty (Prim Sa_types.U8))
  | Sla_lexer.Ident "MaybeNan"
    when not (Hashtbl.mem st.struct_names "MaybeNan")
         && not (Hashtbl.mem st.enum_names "MaybeNan") ->
      (* slabob P0-E: std [MaybeNan<f64>] is modelled as the
         plain [f64] it wraps: SLA float arithmetic is already
         IEEE (no NaN proof goal), so the wrapper is the
         identity representation.  [MaybeNan::new] /
         [.to_bits()] / [f64::from_bits] lower in sla_lower. *)
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.Less_than ->
           advance st;
           let elem = parse_ty ~sugar_ok st in
           expect_gt st "MaybeNan element type";
           (match elem with
            | Prim (Sa_types.F64 | Sa_types.F32) -> elem
            | _ ->
                err st
                  "MaybeNan<T> is only modelled for T = f64/f32 \
                   in the slabob subset")
       | _ ->
           err st
             "bare 'MaybeNan' without an element type is not in \
              the slabob subset (write MaybeNan<f64>)")
  | Sla_lexer.Ident name ->
      advance st;
      (* slabob P0-D+P0-E: associated projection
         [Real::Output] / [T::Output] / [u8::Output] (encoded
         like [Self::Output], resolved by target + associated
         name in the lowering pre-rewrite) when the first
         segment is a declared type / type parameter /
         primitive and the second is not itself a declared
         type; otherwise a path type [a::b::Name] resolves by
         its last segment (modules splice flat), so
         [std::num::MaybeNan<f64>] and [crate::Real] read as
         the named type. *)
      let assoc_proj =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.Double_colon -> (
            let peek off =
              st.toks.(
                min (st.pos + off) (Array.length st.toks - 1))
                .Sla_lexer.kind
            in
            match peek 1 with
            | Sla_lexer.Ident seg
              when (List.mem name st.tparams
                    || Hashtbl.mem st.struct_names name
                    || Hashtbl.mem st.enum_names name
                    || prim_of_name name <> None)
                   (* [seg] may itself be in [struct_names]:
                      the pre-scan registers [type Output;]
                      associated items as alias names, and a
                      type cannot nest inside a type, so
                      [<type>::<seg>] in type position is an
                      associated projection either way. *)
                   && prim_of_name seg = None
                   && not (List.mem seg st.tparams)
                   && peek 2 <> Sla_lexer.Symbol Sla_lexer.Double_colon ->
                Some seg
            | _ -> None)
        | _ -> None
      in
      (match assoc_proj with
       | Some seg ->
           advance st;
           advance st;
           Ty_var
             ((match prim_of_name name with
               | Some t -> Sa_types.prim_type_name t
               | None -> name)
              ^ "::" ^ seg)
       | None ->
      let (name, path) =
        let segs = ref [ name ] in
        while accept_sym st Sla_lexer.Double_colon do
          segs := expect_ident st "a type path segment" :: !segs
        done;
        (List.hd !segs, List.rev !segs)
      in
      let is_fmt_path =
        match List.rev path with
        | _ :: "fmt" :: _ -> true
        | _ -> false
      in
      (* slabob R5-B: a qualified type path in rattle mode
         keeps its module path encoded in the type name
         ([crate::text::Words]); the whole-program module
         resolver (Sla_rattle_mod) rewrites it to the
         mangled declaration name before lowering.  [std::]
         paths keep the last-segment reading the std surface
         expects, and plain SLA is unchanged. *)
      let qname =
        if
          st.rattle_compat && List.length path > 1
          && List.hd path <> "std"
        then String.concat "::" path
        else name
      in
      if
        st.rattle_compat
        && (path = [ "std"; "io"; "Result" ]
            || path = [ "io"; "Result" ])
      then begin
        (* slabob r8a: [std::io::Result<T>] is the one-argument
           alias for [Result<T, std::io::Error>] (bob cli.rt
           [opened]); the error payload is the generated
           [__SlaIoError] struct injected by Sla_async.  Plain
           SLA keeps the exact-two-arguments rejection. *)
        expect_sym st Sla_lexer.Less_than "'<' after io::Result";
        let elem = parse_ty ~sugar_ok st in
        expect_gt st "io::Result element type";
        Generic_ty ("Result", [ elem; Struct_ty "__SlaIoError" ])
      end else if
        st.rattle_compat
        && (match path with
            | [ "std"; "io"; _ ] | [ "io"; _ ]
            | [ "std"; "fs"; _ ] ->
                true
            | _ -> false)
        && List.mem name
             [ "Error"; "ErrorKind"; "Stdin"; "Stdout"; "Stderr";
               "File"; "OpenOptions" ]
      then
        (* slabob r8a: modelled std io/fs handle types read as
           the generated [__SlaIo*] structs/enum (Sla_async
           injects the declarations and method impls); the
           qualified path is what distinguishes them from a
           user type of the same last segment. *)
        if name = "ErrorKind" then Enum_ty "__SlaIoErrorKind"
        else Struct_ty ("__SlaIo" ^ name)
      else if
        st.rattle_compat
        && (path = [ "std"; "time"; "Instant" ]
            || path = [ "std"; "time"; "Duration" ]
            || path = [ "std"; "num"; "NonZeroUsize" ])
      then
        (* slabob r8a: modelled std time/num value types. *)
        Struct_ty ("__Sla" ^ name)
      else if name = "ManuallyDrop"
         && not (Hashtbl.mem st.struct_names name)
         && not (Hashtbl.mem st.enum_names name)
      then begin
        (* Z1: [ManuallyDrop<T>] is transparent in this
           frontend (referee rosetta 160 union payload):
           the wrapper has T's layout and
           [ManuallyDrop::new]/[into_inner] are identities.
           The one semantic difference is drop: a value
           that is never taken back out is dropped at scope
           end here where the referee leaks it -- safe
           (never a double free), warned as a downgrade. *)
        expect_sym st Sla_lexer.Less_than "'<' after ManuallyDrop";
        let elem = parse_ty ~sugar_ok st in
        expect_gt st "ManuallyDrop element type";
        Sla_error.warn (span st)
          "ManuallyDrop<T> is transparent here; a value            never taken back out is dropped instead of            leaked (downgrade)";
        elem
      end else if name = "MaybeNan"
         && not (Hashtbl.mem st.struct_names name)
         && not (Hashtbl.mem st.enum_names name)
      then begin
        expect_sym st Sla_lexer.Less_than "'<' after MaybeNan";
        let elem = parse_ty ~sugar_ok st in
        expect_gt st "MaybeNan element type";
        match elem with
        | Prim (Sa_types.F64 | Sa_types.F32) -> elem
        | _ ->
            err st
              "MaybeNan<T> is only modelled for T = f64/f32 in \
               the slabob subset"
      end else if
        st.rattle_compat && List.length path > 1
        && (name = "Rc" || name = "Arc" || name = "Weak"
            || name = "Box" || name = "RefCell" || name = "Cell")
        && not (Hashtbl.mem st.struct_names name)
      then begin
        (* slabob r7 merge: qualified builtin handle types
           ([std::rc::Rc<T>], [std::sync::Arc<T>], bob
           lang.rt) read as the same builtin as the bare
           spelling; the path head is not a module type. *)
        expect_sym st Sla_lexer.Less_than
          ("'<' after " ^ name);
        let elem = parse_ty ~sugar_ok st in
        expect_gt st (name ^ " element type");
        match name with
        | "Rc" -> Rc_ty (Rc, elem)
        | "Arc" -> Rc_ty (Arc, elem)
        | "Weak" -> Rc_ty (Weak, elem)
        | "Box" -> Box_ty elem
        | _ -> Refcell_ty elem
      end else if name = "Vec" || name = "VecDeque"
                  || (name = "GrowVec"
                      && not (Hashtbl.mem st.struct_names name)
                      && not (Hashtbl.mem st.enum_names name))
      then begin
        (* gapfix-d: qualified [GrowVec<T>] reads as the Vec
           carrier, like the bare spelling above. *)
        expect_sym st Sla_lexer.Less_than
          ("'<' after " ^ name);
        let elem = parse_ty ~sugar_ok st in
        expect_gt st (name ^ " element type");
        Vec_ty elem
      end else if name = "Bytes"
                  && not (Hashtbl.mem st.struct_names name)
                  && not (Hashtbl.mem st.enum_names name)
      then
        (* gapfix-d: qualified [Bytes] is the Vec<u8>
           carrier, like the bare spelling above. *)
        Vec_ty (Prim Sa_types.U8)
      else if is_fmt_path && name = "Formatter"
                  && not (Hashtbl.mem st.struct_names name)
      then
        (* slabob P0-E: std [fmt::Formatter] is an opaque
           handle (Prim Ptr); Display/Debug fmt lower to a
           sink stub in sla_lower -- formatting output is
           NOT modelled, only the compile/run surface *)
        Prim Sa_types.Ptr
      else if is_fmt_path && (name = "Result" || name = "Error")
              && not (Hashtbl.mem st.struct_names name)
              && not (Hashtbl.mem st.enum_names name)
      then Prim Sa_types.I32
      else if
        (name = "TryFromSliceError" || name = "TryFromIntError"
        || name = "Infallible")
        && not (Hashtbl.mem st.struct_names name)
        && not (Hashtbl.mem st.enum_names name)
      then
        (* try_into [Err] payload types (native and rattle):
           the modelled error structs injected by the async
           transform. *)
        Struct_ty ("__Sla" ^ name)
      else if name = "Self" then Struct_ty "Self"
      else if
        st.rattle_compat && atomic_prim_of_name name <> None
        && not (Hashtbl.mem st.struct_names name)
      then
        (* slabob R8-C/D: [AtomicUsize] slot struct, injected
           at [parse_program] exit like the SIMD lanes. *)
        Struct_ty name
      else if
        st.rattle_compat && name = "Ordering"
        && not (Hashtbl.mem st.struct_names name)
        && not (Hashtbl.mem st.enum_names name)
      then
        (* slabob R8-C/D: [Ordering] is a dummy u64 tag; the
           lowering warns that ordering is not modelled. *)
        Prim Sa_types.U64
      else
      (match prim_of_name name with
       | Some _ when name = "ptr" -> Raw_ptr
       | Some t -> Prim t
       | None ->
           if List.mem name st.tparams then Ty_var name
           else
             (match kind st with
              | Sla_lexer.Symbol Sla_lexer.Less_than ->
                  if
                    Hashtbl.mem st.struct_names name
                    || Hashtbl.mem st.enum_names name
                    || name = "Option" || name = "Result"
                    (* slabob P0-G: in rattle compat mode an
                       unknown capitalised generic type is a
                       cross-module type ([Box<Mesh>],
                       [Arc<...>]) and stays an opaque generic
                       application until whole-program linking;
                       plain SLA keeps the loud rejection. *)
                    || (st.rattle_compat && String.length name > 0
                        && name.[0] >= 'A' && name.[0] <= 'Z')
                  then begin
                    advance st;
                    let args = parse_ty_args ~sugar_ok st in
                    expect_gt st
                      (Printf.sprintf "%s type arguments" name);
                    Generic_ty (qname, args)
                  end else
                    unsupported st
                      (Printf.sprintf "generic types (%s<...>)" name)
              | _ ->
                  if Hashtbl.mem st.struct_names name then Struct_ty qname
                  else if Hashtbl.mem st.enum_names name then Enum_ty qname
                  else if
                    (* slabob P0-G: cross-module type imported
                       by glob ([use crate::mesh::*;] then
                       [Mesh]/[V3]/[Real]) -- opaque struct
                       type in rattle compat mode only. *)
                    st.rattle_compat && String.length name > 0
                    && name.[0] >= 'A' && name.[0] <= 'Z'
                  then Struct_ty qname
                  else if
                    (* slabob R5-C/R7-C: SIMD lane types
                       ([f64x4], [f32x8], ...) parse as struct
                       types; in rattle mode the lane struct
                       is injected at [parse_program] exit and
                       the lowering emits per-lane scalar SA.
                       Non-standard lane shapes stay opaque
                       and reject loudly downstream.  R6:
                       [u128]/[i128] are the (lo, hi) pair
                       struct injected at [parse_program]
                       exit in rattle mode, with const-eval
                       and a runtime operator subset in the
                       lowering; plain SLA keeps the opaque
                       reading. *)
                    name = "u128" || name = "i128"
                    || (let n = String.length name in
                        n >= 4
                        && (name.[0] = 'f' || name.[0] = 'i'
                            || name.[0] = 'u')
                        && (try
                              let x = String.index name 'x' in
                              x >= 2
                              && String.for_all
                                   (fun c -> c >= '0' && c <= '9')
                                   (String.sub name 1 (x - 1))
                              && String.for_all
                                   (fun c -> c >= '0' && c <= '9')
                                   (String.sub name (x + 1)
                                      (n - x - 1))
                            with Not_found -> false))
                  then begin
                    if st.rattle_compat && name = "u128" then
                      st.saw_u128 <- true;
                    if st.rattle_compat && name = "i128" then
                      st.saw_i128 <- true;
                    Struct_ty name
                  end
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
                         name))))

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
        | _ ->
            (* Nested bracket / parenthesized / reference
               element types recurse like the referee
               parseType; [[T]] is a slice of slices (face1
               A1), [[T; N]; M] stays the loud nested array
               rejection below. *)
            parse_ty ~sugar_ok st
      in
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.R_bracket ->
           (* Bare slice type [[T]] (face1 A1): the referee
              desugars it to [Slice<T>], the same node as
              [&[T]] / [Slice<T>] here. *)
           advance st;
           Slice_ty elem
       | Sla_lexer.Symbol Sla_lexer.Semicolon ->
           (* slabob R6: nested array type [[[T; N]; M]]
              (export.rt YUV const) parses in rattle mode;
              layout/lowering treat the inner array as the
              element.  Plain SLA keeps the loud rejection. *)
           (match elem with
            | Array_ty _ when not st.rattle_compat ->
                unsupported st "nested array types ([[T; N]; M])"
            | _ -> ());
           advance st;
           let n = parse_array_len st in
           expect_sym st Sla_lexer.R_bracket "']' after array type";
           Array_ty (elem, n)
       | _ ->
           err st
             (Printf.sprintf
                "expected ';' in array type or ']' in slice type, \
                 found %s"
                (Sla_lexer.describe (cur st))))
  | Sla_lexer.Symbol Sla_lexer.Ampersand ->
      advance st;
      ignore (accept_lifetime st);
      (match kind st with
       | Sla_lexer.Keyword "mut" ->
           advance st;
           ignore (accept_lifetime st);
           Mut_ref_ty (parse_ty ~sugar_ok st)
       | Sla_lexer.Symbol Sla_lexer.L_bracket ->
           (* Slice type [&[T]] / [&[T][owner]] (unit 21 S2),
              or reference-to-array [&[T; N]] (S4c app bodies:
              ip.sla [buf: &[u8; 16]]). *)
           advance st;
           let elem = parse_ty ~sugar_ok st in
           (match kind st with
            | Sla_lexer.Symbol Sla_lexer.Semicolon ->
                advance st;
                let n = parse_array_len st in
                expect_sym st Sla_lexer.R_bracket
                  "']' after array reference type";
                Ref_ty (Array_ty (elem, n))
            | _ ->
           expect_sym st Sla_lexer.R_bracket "']' after slice element type";
           (match kind st with
            | Sla_lexer.Symbol Sla_lexer.L_bracket ->
                advance st;
                st.slice_origin <-
                  Some (expect_ident st "a slice owner name");
                expect_sym st Sla_lexer.R_bracket
                  "']' after slice owner"
            | _ -> ());
           Slice_ty elem)
       | Sla_lexer.Ident "String" ->
           (* slabob R7-C: [&String] is a borrow of the owned
              string place (parameter pref / pair slot), unlike
              [&str] which is the pair value itself. *)
           advance st;
           Ref_ty (Prim Sa_types.Ptr)
       | Sla_lexer.Ident ("str" | "string") ->
           (* slabob P0-E: [&str] is the string (ptr, len) pair
              value itself in this frontend, like a [string]
              parameter/return; the borrow is read-only by
              construction (no write surface on the pair). *)
           advance st;
           Prim Sa_types.Ptr
       | _ -> Ref_ty (parse_ty ~sugar_ok st))
  | _ ->
      err st
        (Printf.sprintf "expected a type, found %s"
           (Sla_lexer.describe (cur st)))

and parse_ty_args ?(sugar_ok = true) st =
  (* slabob R6: lifetime-only arguments ([Xml<'a>],
     export.rt) carry no type; they are dropped, so a
     lifetime-generic application has an empty argument
     list and reads as the plain type downstream. *)
  let rec one () =
    if accept_lifetime st then
      if accept_sym st Sla_lexer.Comma then one ()
      else None
    else if st.rattle_compat
            && (match kind st with
                | Sla_lexer.Ident _ ->
                    st.toks.(min (st.pos + 1)
                               (Array.length st.toks - 1))
                      .Sla_lexer.kind
                    = Sla_lexer.Symbol Sla_lexer.Equal
                | _ -> false)
    then begin
      (* demo-89: associated-type binding [Trait<Out = i32>]
         in bound/type position; the binding is recorded by
         dropping it (bounds are not checked downstream). *)
      advance st; advance st;
      Some (parse_ty ~sugar_ok st)
    end
    else Some (parse_ty ~sugar_ok st)
  in
  let rec rest acc =
    if accept_sym st Sla_lexer.Comma then
      match one () with
      | Some ty -> rest (ty :: acc)
      | None -> List.rev acc
    else List.rev acc
  in
  match one () with
  | Some first -> rest [ first ]
  | None -> []

let int_suffix_ty st lexeme =
  (* slabob bob-feed: lexer-tagged char/byte literals type as
     [char]=U32 / [u8] in rattle compat; outside compat they
     stay unanchored integers (the tag is stripped by the
     magnitude readers). *)
  let n0 = String.length lexeme in
  let tagged suf_name ty =
    let m = String.length suf_name in
    n0 > m && String.sub lexeme (n0 - m) m = suf_name
    && st.rattle_compat
    && (ignore ty; true)
  in
  if tagged "char" Sa_types.U32 then Some Sa_types.U32
  else if tagged "byte" Sa_types.U8 then Some Sa_types.U8
  else if
    (n0 > 4 && String.sub lexeme (n0 - 4) 4 = "char")
    || (n0 > 4 && String.sub lexeme (n0 - 4) 4 = "byte")
  then None
  else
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
      (* slabob R5-C: [0b]/[0o] radix literals beside [0x] *)
      let radix =
        if n > 2 && lexeme.[0] = '0' then
          match lexeme.[1] with
          | 'x' | 'X' -> 16
          | 'o' | 'O' -> 8
          | 'b' | 'B' -> 2
          | _ -> 10
        else 10
      in
      let digit_ok c =
        c = '_'
        || (c >= '0' && c <= '9' && Char.code c - 48 < radix)
        || (radix = 16
            && ((c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')))
      in
      let body =
        if radix <> 10 then String.sub lexeme 2 (n - 2) else lexeme
      in
      let rec all_digits i =
        i >= String.length body || (digit_ok body.[i] && all_digits (i + 1))
      in
      if body = "" || not (all_digits 0) then
        err st (Printf.sprintf "invalid integer literal '%s'" lexeme);
      None

(* slabob r9h: a float lexeme with its [f32]/[f64] suffix
   kept by the lexer; the value is rounded to [f32] when
   suffixed so const folds and immediates agree. *)
let float_lit_of_lexeme lexeme =
  let n = String.length lexeme in
  let (body, suf) =
    if n > 3 && String.sub lexeme (n - 3) 3 = "f32" then
      (String.sub lexeme 0 (n - 3), Some Sa_types.F32)
    else if n > 3 && String.sub lexeme (n - 3) 3 = "f64" then
      (String.sub lexeme 0 (n - 3), Some Sa_types.F64)
    else (lexeme, None)
  in
  let clean = String.concat "" (String.split_on_char '_' body) in
  match float_of_string_opt clean with
  | Some f ->
      let f =
        match suf with
        | Some Sa_types.F32 ->
            Int32.float_of_bits (Int32.bits_of_float f)
        | _ -> f
      in
      Some (f, suf)
  | None -> None

(* Ternary [c ? a : b] desugars to an if-expression (referee
   demo 185_nested_ternary); right-associative, lowest
   precedence.  Nullish coalescing [a ?? b] (2026-12-24)
   binds tighter than the ternary and looser than every
   binary operator, right-associative: [a ?? b ?? c] is
   [a ?? (b ?? c)] and [a ?? b ? c : d] is [(a ?? b) ? c : d].
   The [??=] token is distinct, so assignment statements
   never reach here. *)
let parse_attr_kinds st attr allowed =
  expect_sym st Sla_lexer.L_paren ("'(' after @" ^ attr);
  let kinds = ref [] in
  let rec loop () =
    let k = expect_ident st ("a kind name in @" ^ attr) in
    if k <> "none" && not (List.mem k allowed) then
      err st
        (Printf.sprintf
           "unknown @%s kind '%s' (allowed: %s, or none alone)"
           attr k (String.concat ", " allowed));
    if List.mem k !kinds then
      err st (Printf.sprintf "duplicate @%s kind '%s'" attr k);
    kinds := k :: !kinds;
    if accept_sym st Sla_lexer.Comma then loop ()
  in
  loop ();
  expect_sym st Sla_lexer.R_paren ("')' after @" ^ attr ^ " kinds");
  match List.rev !kinds with
  | [ "none" ] -> []
  | ks when List.mem "none" ks ->
      err st
        (Printf.sprintf
           "@%s(none) cannot be combined with other kinds" attr)
  | ks -> ks

(* [using a::b;] module path (BI using static extension):
   identifier segments joined by [::], normalised to the
   referee symbol prefix ([a__b]) at parse time.  The
   referee path token sequence also admits [.]/[/]/[*]
   segments (import-path spelling); only the module form
   names a [mod] prefix, so other spellings are loud. *)
let parse_using_path st =
  let first = expect_ident st "a module name after 'using'" in
  let rec go acc =
    if accept_sym st Sla_lexer.Double_colon then
      go (acc ^ "__" ^ expect_ident st "a module name after '::'")
    else acc
  in
  go first

(* slabob P0-C: tuple destructuring binders, shared by
   [let (a, mut b, (c, _)) = expr;] and [for (i, x) in ...].
   A binder is a plain name (optional [mut]), [_], or a
   nested tuple of binders.  Desugaring binds the value once
   to a synthetic let (a tuple literal binds its elements
   directly, so heterogeneous literals work) and then one
   let per leaf over the [tmp[i]] index form, which reads
   pair/arr struct fields and fixed-array elements alike. *)
type binder = BName of string * bool | BTuple of binder list

let rec parse_binder st =
  (* slabob R6: ref-pattern binder ([for &(x, y) in p],
     ops.rt; [let &x = ...]): the element value is already
     handed over by value in this frontend, so [&]/[&mut]
     is accepted and dropped. *)
  if accept_sym st Sla_lexer.Ampersand then
    ignore (accept_kw st "mut");
  (* demo-87: [ref x] / [ref mut x] binder: the value is
     handed over by value in this frontend, so [ref] is
     accepted and dropped (downgrade; writes through the
     binder do not reach the place). *)
  if st.rattle_compat
     && (match kind st with
         | Sla_lexer.Ident "ref" -> advance st; true | _ -> false)
  then begin
    ignore (accept_kw st "mut");
    Sla_error.warn (span st)
      "ref binder is downgraded to a by-value binding        (writes through it do not reach the place)"
  end;
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.L_paren ->
      advance st;
      let rec loop acc =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.R_paren ->
            advance st;
            BTuple (List.rev acc)
        | _ ->
            let b = parse_binder st in
            ignore (accept_sym st Sla_lexer.Comma);
            loop (b :: acc)
      in
      loop []
  | Sla_lexer.Symbol Sla_lexer.L_bracket ->
      (* slabob R5-C: array destructuring binder
         [let [a, b, c] = arr;] shares the tuple desugar
         (index reads work for arrays and pair structs) *)
      advance st;
      let rec loop acc =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.R_bracket ->
            advance st;
            BTuple (List.rev acc)
        | Sla_lexer.Symbol Sla_lexer.Range ->
            (* slabob R6: slice rest binder ([a, .., b] /
               [a, b, ..], render.rt) is a [..] marker;
               [destructure_stmts] indexes the tail binders
               from the end.  A named rest ([rest @ ..])
               stays loud (it binds a slice value). *)
            advance st;
            ignore (accept_sym st Sla_lexer.Comma);
            loop (BName ("..", false) :: acc)
        | _ ->
            let b = parse_binder st in
            ignore (accept_sym st Sla_lexer.Comma);
            loop (b :: acc)
      in
      loop []
  | _ ->
      let is_mut = accept_kw st "mut" in
      let name =
        match kind st with
        | Sla_lexer.Ident "_" -> advance st; "_"
        | _ -> expect_name st "a destructuring binder name"
      in
      BName (name, is_mut)

let destructure_stmts sp ~immutable binder value =
  let counter = ref 0 in
  let rec go binder value =
    match binder with
    | BName ("_", _) ->
        [ { sdesc = Expr_stmt value; sspan = sp } ]
    | BName (name, is_mut) ->
        let imm = immutable && not is_mut in
        [ { sdesc =
              (if imm then Let_const (name, None, value)
               else Let (name, None, value));
            sspan = sp } ]
    | BTuple binders -> (
        match value.edesc with
        | Array_lit elems when List.length elems = List.length binders ->
            List.concat (List.map2 go binders elems)
        | _ ->
            incr counter;
            let tmp =
              Printf.sprintf "__sla_destr%d_%d" sp.Sla_error.start
                !counter
            in
            let tmp_expr = { edesc = Ident tmp; espan = sp } in
            let index_expr idx =
              let ix = { edesc = Index (tmp_expr, idx); espan = sp } in
              (* slabob bob-feed: destructuring an [&mut tuple]
                 (for-head iter_mut tuple binder, bob lang.rt
                 diameters) binds [&mut field], so [*k = ..]
                 writes land in the element. *)
              match value.edesc with
              | Ref_mut _ -> { edesc = Ref_mut ix; espan = sp }
              | Ref _ -> { edesc = Ref ix; espan = sp }
              | _ -> ix
            in
            let int_expr n =
              { edesc = Int_lit (string_of_int n, None); espan = sp }
            in
            (* slabob R6: [..] rest marker splits head/tail
               binders; tail indexes from [len]. *)
            let rec split acc = function
              | BName ("..", _) :: rest -> (List.rev acc, rest)
              | b :: rest -> split (b :: acc) rest
              | [] -> (List.rev acc, [])
            in
            let (head, tail) =
              if
                List.exists
                  (function BName ("..", _) -> true | _ -> false)
                  binders
              then split [] binders
              else (binders, [])
            in
            { sdesc = Let (tmp, None, value); sspan = sp }
            :: (List.concat
                  (List.mapi
                     (fun i b -> go b (index_expr (int_expr i)))
                     head)
                @ List.concat
                    (List.mapi
                       (fun j b ->
                          let from_end = List.length tail - j in
                          go b
                            (index_expr
                               { edesc =
                                   Binary
                                     ( Sub,
                                       { edesc =
                                           Method_call
                                             (tmp_expr, "len", []);
                                         espan = sp },
                                       int_expr from_end );
                                 espan = sp }))
                       tail)))
  in
  go binder value

(* slabob P0-C: statement-position Vec helpers bob uses
   ([resize]/[sort]/[sort_unstable]/[extend_from_slice]/
   [truncate]) desugar to index loops over the receiver
   place.  Sort is insertion sort over scalar elements
   (the [>] comparison rejects aggregates loudly); resize
   clones the fill value per push (copy semantics). *)
let desugar_vec_stmt (e : expr) : stmt list option =
  let sp = e.espan in
  let ident name = { edesc = Ident name; espan = sp } in
  let int n =
    { edesc = Int_lit (string_of_int n, None); espan = sp }
  in
  let stmt sdesc = { sdesc; sspan = sp } in
  let method_call recv m args =
    { edesc = Method_call (recv, m, args); espan = sp }
  in
  let bin op a b = { edesc = Binary (op, a, b); espan = sp } in
  let uniq base =
    Printf.sprintf "__sla_%s%d" base sp.Sla_error.start
  in
  match e.edesc with
  | Method_call (recv, "resize", [ n; v ])
    when (match recv.edesc with
          | Ident _ | Field _ | Index _ -> true
          | _ -> false) ->
      let nname = uniq "resize_n" in
      (* A place/literal fill pushes directly so Vec element
         inference sees the literal/place type; a computed
         fill evaluates once into a synthetic let. *)
      let vname = uniq "resize_v" in
      let fill, fill_stmts =
        match v.edesc with
        | Ident _ | Int_lit _ | Float_lit _ | Field _ | Index _ ->
            (v, [])
        | _ -> (ident vname, [ stmt (Let (vname, None, v)) ])
      in
      Some
        ([ stmt (Let (nname, None, n)) ] @ fill_stmts
         @ [ stmt
            (While
               ( bin Lt (method_call recv "len" []) (ident nname),
                 { stmts =
                     [ stmt
                         (Expr_stmt
                            (method_call recv "push" [ fill ])) ];
                   tail = None } ));
          stmt
            (Expr_stmt
               (method_call recv "truncate" [ ident nname ])) ])
  | Method_call (recv, ("sort" | "sort_unstable"), [])
    when (match recv.edesc with
          | Ident _ | Field _ | Index _ -> true
          | _ -> false) ->
      let iname = uniq "sort_i" in
      let jname = uniq "sort_j" in
      let tname = uniq "sort_t" in
      let idx name = { edesc = Index (recv, ident name); espan = sp } in
      let idx_prev =
        { edesc =
            Index (recv, bin Sub (ident jname) (int 1));
          espan = sp }
      in
      Some
        [ stmt (Let (iname, None, int 1));
          stmt
            (While
               ( bin Lt (ident iname) (method_call recv "len" []),
                 { stmts =
                     [ stmt (Let (jname, None, ident iname));
                       stmt
                         (While
                            ( bin And
                                (bin Gt (ident jname) (int 0))
                                (bin Gt idx_prev (idx jname)),
                              { stmts =
                                  [ stmt (Let (tname, None, idx_prev));
                                    stmt
                                      (Place_assign
                                         (idx_prev, None, idx jname));
                                    stmt
                                      (Place_assign
                                         (idx jname, None,
                                          ident tname));
                                    stmt
                                      (Place_assign
                                         ( ident jname, Some Sub,
                                           int 1 )) ];
                                tail = None } ));
                       stmt
                         (Place_assign (ident iname, Some Add, int 1))
                     ];
                   tail = None } )) ]
  | Method_call (recv, "extend_from_slice", [ arg ])
    when (match recv.edesc with
          | Ident _ | Field _ | Index _ -> true
          | _ -> false) -> (
      match arg.edesc with
      | Ref { edesc = Array_lit elems; _ } ->
          Some
            (List.map
               (fun el ->
                  stmt (Expr_stmt (method_call recv "push" [ el ])))
               elems)
      | _ ->
          let src =
            match arg.edesc with
            | Ref inner -> inner
            | _ -> arg
          in
          let iname = uniq "ext_i" in
          let src_stmts, src_expr =
            match src.edesc with
            | Ident _ | Field _ | Index _ -> ([], src)
            | _ ->
                let sname = uniq "ext_src" in
                ([ stmt (Let (sname, None, src)) ], ident sname)
          in
          Some
            (src_stmts
             @ [ stmt (Let (iname, None, int 0));
                 stmt
                   (While
                      ( bin Lt (ident iname)
                          (method_call src_expr "len" []),
                        { stmts =
                            [ stmt
                                (Expr_stmt
                                   (method_call recv "push"
                                      [ { edesc =
                                            Index
                                              (src_expr,
                                               ident iname);
                                          espan = sp } ]));
                              stmt
                                (Place_assign
                                   (ident iname, Some Add, int 1)) ];
                          tail = None } )) ]))
  | _ -> None

(* slabob R5-C: extended match patterns (literal / const /
   char / string / bool, range, tuple, array, or-pattern,
   [name @ pat], [Some(lit)]-style nested payloads, plain
   binders).  The AST pattern surface stays enum-only; a
   match (or if-let) using any extended arm desugars at
   parse time to an if-chain over a synthetic scrutinee
   binding, so mono/lower/defcache see only existing nodes.
   Enum arms inside such a match test through a bool match
   and extract each payload binder through its own match
   (the non-matching edge panics and is unreachable after
   the condition).  A non-exhaustive extended match panics
   at runtime instead of failing exhaustiveness at compile
   time (Rattle rejects it statically; recorded lossy).
   String literal arms compare with [str_eq].  A plain
   uppercase identifier is a const pattern, lowercase is a
   binder (the Rust convention bob follows). *)
type ext_pat =
  | XEnum of pattern
  | XLit of expr
  | XBind of string
  | XBind_at of string * ext_pat
  | XTuple of ext_pat list
  | XArray of ext_pat list
  | XArray_rest of ext_pat list * string option * ext_pat list
      (* slabob r5a-diff: slice rest pattern
         [[a, .., b]] / [[a, rest @ ..]] / [[.., b]] *)
  | XSome of ext_pat
  | XOk of ext_pat
  | XErr of ext_pat
  | XRange of expr * expr * bool (* lo, hi, inclusive *)
  | XOr of ext_pat list
  (* slabob R5-D: [Enum::Variant(pat, ...)] with extended
     payload patterns ([Expr::Bin(op @ OP_EQ..=OP_GE, x, y, _)],
     [Some(x @ Value::Str(_))]); the [pattern] carries fresh
     payload binders, inner patterns test/bind against the
     extracted payloads. *)
  | XVariant of pattern * ext_pat list

let rec parse_expr st =
  (* slabob r9e: a delimited subexpression (parens, call
     arguments, index, ...) owns its own trailing [as]; the
     prefix-unary operand suppression in [no_cast_expr] only
     applies at the operand's own postfix level. *)
  let saved_no_cast = st.no_cast_expr in
  st.no_cast_expr <- false;
  Fun.protect
    ~finally:(fun () -> st.no_cast_expr <- saved_no_cast)
    (fun () ->
       let cond = parse_nullish st in
       match kind st with
       | Sla_lexer.Symbol Sla_lexer.Question_mark ->
           let sp = span st in
           advance st;
           let then_e = parse_expr st in
           expect_sym st Sla_lexer.Colon
             "':' in ternary expression";
           let else_e = parse_expr st in
           { edesc =
               If_expr
                 (cond, { stmts = []; tail = Some then_e },
                  Some { stmts = []; tail = Some else_e });
             espan = sp }
       | _ -> cond)

and parse_nullish st =
  (* slabob P0-B: a range expression [lo..hi] / [lo..] /
     [..hi] in value position (Rattle [v.get(lo..hi)])
     parses to the [__sla_range] placeholder; lowering
     rejects it with a recorded blocker unless a future
     range surface consumes it.  Index/for ranges keep
     their existing dedicated parses. *)
  let lhs =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Range when not st.no_range_expr ->
        let sp = span st in
        advance st;
        let hi = parse_binary st 0 in
        { edesc =
            Call
              ( "__sla_range",
                [ { edesc = Int_lit ("0", None); espan = sp }; hi ] );
          espan = sp }
    | _ -> parse_binary st 0
  in
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Range when not st.no_range_expr ->
      let sp = span st in
      advance st;
      let inclusive =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.Equal ->
            if not st.rattle_compat then
              unsupported st "inclusive ranges (..=)";
            advance st; true
        | _ -> false
      in
      let hi =
        match kind st with
        | Sla_lexer.Symbol
            (Sla_lexer.R_paren | Sla_lexer.R_bracket
            | Sla_lexer.Comma | Sla_lexer.Semicolon
            | Sla_lexer.R_brace) ->
            { edesc = Call ("__sla_range_end", []); espan = sp }
        | _ -> parse_binary st 0
      in
      (* demo-85: [lo..=hi] value range desugars to the
         half-open [lo..hi+1] placeholder (integer bounds). *)
      let hi =
        if inclusive then
          { edesc =
              Binary (Add, hi,
                      { edesc = Int_lit ("1", None); espan = sp });
            espan = sp }
        else hi
      in
      { edesc = Call ("__sla_range", [ lhs; hi ]); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Question_question ->
      let sp = span st in
      advance st;
      let rhs = parse_nullish st in
      { edesc = Nullish (lhs, rhs); espan = sp }
  | _ -> lhs

and binop_of st =
  (* Z2: plain SLA follows the original Zig precedence table
     (parser.zig getInfixPrecedence): [||] and [|] share 1,
     [&&] and [^] share 2, [&] 3, [==]/[!=] 4, relational 5,
     shifts 6, [+]/[-] 7, [*]/[/]/[%] 8 ([as] 9 and postfix
     10 live in the postfix chain; [??]/[?:] are the loosest
     level in [parse_expr]/[parse_nullish]).  So [a & b == c]
     reads [a & (b == c)] and [a || b | c] reads
     [(a || b) | c], exactly as the original.  Rattle/Rust
     sources keep Rust precedence under [@rattle_compat;]
     (bitwise tighter than comparison), since bob is Rust
     semantics and must not regroup.  The original [<=>]
     spaceship (precedence 4, Ordering result) stays loud:
     it has no binop lowering in this frontend yet. *)
  match kind st with
  | Sla_lexer.Symbol s ->
      if st.rattle_compat then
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
      else
        (match s with
         | Sla_lexer.Pipe_pipe -> Some (Or, 1)
         | Sla_lexer.Pipe -> Some (Bit_or, 1)
         | Sla_lexer.Amp_amp -> Some (And, 2)
         | Sla_lexer.Caret -> Some (Bit_xor, 2)
         | Sla_lexer.Ampersand -> Some (Bit_and, 3)
         | Sla_lexer.Equal_equal -> Some (Eq, 4)
         | Sla_lexer.Bang_equal -> Some (Ne, 4)
         | Sla_lexer.Less_than -> Some (Lt, 5)
         | Sla_lexer.Less_equal -> Some (Le, 5)
         | Sla_lexer.Greater_than -> Some (Gt, 5)
         | Sla_lexer.Greater_equal -> Some (Ge, 5)
         | Sla_lexer.Less_less -> Some (Shl, 6)
         | Sla_lexer.Greater_greater -> Some (Shr, 6)
         | Sla_lexer.Plus -> Some (Add, 7)
         | Sla_lexer.Minus -> Some (Sub, 7)
         | Sla_lexer.Asterisk -> Some (Mul, 8)
         | Sla_lexer.Slash -> Some (Div, 8)
         | Sla_lexer.Percent -> Some (Rem, 8)
         | _ -> None)
  | _ -> None

and parse_binary st min_prec =
  let lhs = ref (parse_unary st) in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Spaceship when 3 >= min_prec ->
        (* Z1 spaceship ([a <=> b], referee BinaryOp.spaceship
           at comparison precedence): yields the [Ordering]
           struct from [sla_std/cmp.sla] ({value: -1|0|1});
           without that import (or a user [Ordering] of the
           same shape) the literal is a loud unknown-struct
           error, as in the referee.  Desugared here to a
           block that binds each operand once, then compares
           with [<]/[>] -- numeric, string and
           [@derive(ord)] struct operands all ride the
           existing comparison lowering, and a NaN operand
           compares neither less nor greater, so it yields
           equal, matching the referee float spaceship. *)
        let sp = span st in
        advance st;
        let rhs = parse_binary st 4 in
        let mk edesc = { edesc; espan = sp } in
        let ordering v =
          mk
            (Struct_lit
               ( "Ordering",
                 [ ( "value",
                     if v < 0 then
                       mk (Unary (Neg, mk (Int_lit ("1", None))))
                     else mk (Int_lit (string_of_int v, None)) ) ],
                 None ))
        in
        let cmp op =
          mk (Binary (op, mk (Ident "__cmp_lhs"), mk (Ident "__cmp_rhs")))
        in
        let tail =
          mk
            (If_expr
               ( cmp Lt,
                 { stmts = []; tail = Some (ordering (-1)) },
                 Some
                   { stmts = [];
                     tail =
                       Some
                         (mk
                            (If_expr
                               ( cmp Gt,
                                 { stmts = [];
                                   tail = Some (ordering 1) },
                                 Some
                                   { stmts = [];
                                     tail = Some (ordering 0) } ))) } ))
        in
        lhs :=
          mk
            (If_expr
               ( mk (Bool_lit true),
                 { stmts =
                     [ { sdesc = Let ("__cmp_lhs", None, !lhs);
                         sspan = sp };
                       { sdesc = Let ("__cmp_rhs", None, rhs);
                         sspan = sp } ];
                   tail = Some tail },
                 None ));
        loop ()
    | _ -> (
        match binop_of st with
        | Some (op, prec) when prec >= min_prec ->
            let sp = span st in
            advance st;
            let rhs = parse_binary st (prec + 1) in
            lhs := { edesc = Binary (op, !lhs, rhs); espan = sp };
            loop ()
        | _ -> ())
  in
  loop ();
  !lhs

and parse_unary st =
  let sp = span st in
  (* slabob r9e: under [@rattle_compat;] a prefix unary binds
     tighter than [as] (Rust precedence), so [!point as u32]
     is the cast of [!point] and [*k as i32] the cast of the
     deref; previously the operand's postfix chain swallowed
     the cast, giving the negation of a cast, inferred
     [i1] and rejecting bob mesh.rt [rings.put((base,
     !point as u32))] against [__SlaPair2_u32_u32].  The
     operand parses with [no_cast_expr] set so its postfix
     chain leaves a trailing [as] for the outermost unary
     node, which then consumes the cast chain; nested
     prefixes ([!*p as u32]) leave it to the outer node.
     Plain SLA keeps the historical grouping. *)
  let operand () =
    if st.rattle_compat then begin
      let saved = st.no_cast_expr in
      st.no_cast_expr <- true;
      let e = parse_unary st in
      st.no_cast_expr <- saved;
      e
    end
    else parse_unary st
  in
  let finish e =
    if st.rattle_compat && not st.no_cast_expr then
      let rec cast_loop e =
        match kind st with
        | Sla_lexer.Keyword "as" ->
            let csp = span st in
            advance st;
            let ty = parse_ty st in
            cast_loop { edesc = Cast (e, ty); espan = csp }
        | _ -> e
      in
      cast_loop e
    else e
  in
  match kind st with
  | Sla_lexer.Keyword "go" when not st.rattle_compat ->
      (* face4: [go f(args)] / [go supervised f(args)]
         goroutine spawn; the operand is a call expression
         (plain, function-value, or method call). *)
      advance st;
      let supervised =
        match kind st with
        | Sla_lexer.Ident "supervised" -> advance st; true
        | _ -> false
      in
      let call = parse_unary st in
      (match call.edesc with
       | Call _ | Apply _ | Method_call _ -> ()
       | _ -> err st "go operand is not a call expression");
      { edesc = Go_spawn (supervised, call); espan = sp }
  | Sla_lexer.Keyword "await" ->
      (* [await e] (BA async): prefix spelling of [e.await];
         suspends inside an [async fn], block-on polls in a
         sync function.  The operand must be a future. *)
      advance st;
      finish { edesc = Await (operand ()); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Minus ->
      advance st;
      finish { edesc = Unary (Neg, operand ()); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Bang ->
      advance st;
      finish { edesc = Unary (Not, operand ()); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Caret ->
      (* [^place] borrow argument (unit 11).  Parsing accepts
         it in prefix position; lowering only supports it as
         a call argument against a [^] parameter and rejects
         every other position loudly.  The operand is a unary
         expression so [^*p] and [*^p] nest (unit 21 S3a L5). *)
      advance st;
      finish { edesc = Borrow (operand ()); espan = sp }
  | Sla_lexer.Symbol Sla_lexer.Ampersand ->
      (* [&place] borrow argument (unit 21 slice S2); lowering
         only supports it as a call argument against an [&]
         parameter or an extern out-parameter.  The operand
         is a unary expression so [&*p] / [&**b] nest
         (unit 21 S3a L5). *)
      advance st;
      (match kind st with
       | Sla_lexer.Keyword "mut" ->
           advance st;
           finish { edesc = Ref_mut (operand ()); espan = sp }
       | _ -> finish { edesc = Ref (operand ()); espan = sp })
  | Sla_lexer.Symbol Sla_lexer.Asterisk ->
      (* [*e] dereference (unit 21 S3a L5): binds tighter
         than every binary operator and looser than postfix,
         so [*a.b] is [*(a.b)] and [**x] nests. *)
      advance st;
      finish { edesc = Deref (operand ()); espan = sp }
  | _ -> parse_postfix st

and parse_postfix st =
  (* Optional chaining (2026-12-24): [e?.field],
     [e?.method(args)], [e?.0], [e?.[idx]] / [e?.[lo..hi]],
     [e?[idx]], and the optional call [e?.(args)] / [e?(args)]
     (the payload must be callable; monomorphization rejects
     the non-callable payloads this subset cannot represent).
     A [?.] step builds an [Opt_chain] whose template is the
     step applied to a synthetic placeholder for the unwrapped
     payload; plain [.field] / [.method(args)] / [[idx]] steps
     that follow in the same postfix chain are absorbed into
     that template, so [e?.a.b] and [e?.m()[i]] short-circuit
     as one chain (the JS grouping), while a further [?.]
     starts a fresh chain over the previous chain's [Option]
     result ([e?.a?.b]).  Casts, try [?], and plain calls end
     the absorption and apply to the [Option] result. *)
  let ph_name sp = Printf.sprintf "__sla_optchain#%d" sp.Sla_error.start in
  (* One [.field] / [.method(args)] / [.N] step as a builder
     over its base; the dot itself is already consumed. *)
  let parse_dot_step sp : expr -> expr =
    match kind st with
    | Sla_lexer.Keyword "await" ->
        (* [e.await] (BA async) *)
        advance st;
        fun base -> { edesc = Await base; espan = sp }
    | Sla_lexer.Int_lit lexeme ->
        (* Tuple field access [.N] (unit 21 S3a): the
           index form of the tuple-as-array desugar. *)
        advance st;
        fun base ->
          { edesc =
              Index (base, { edesc = Int_lit (lexeme, None); espan = sp });
            espan = sp }
    | Sla_lexer.Float_lit lexeme ->
        (* slabob R6: chained tuple fields ([self.0.0],
           text.rt) lex the second [.0] into the float
           lexeme [0.0]; split it back into two index
           steps.  A genuine float after a dot is not a
           field, so anything else stays loud. *)
        advance st;
        (match String.split_on_char '.' lexeme with
         | [ a; b ]
           when String.for_all
                  (fun c -> c >= '0' && c <= '9') a
                && String.for_all
                     (fun c -> c >= '0' && c <= '9') b
                && a <> "" && b <> "" ->
             fun base ->
               let idx n =
                 { edesc = Int_lit (n, None); espan = sp }
               in
               { edesc =
                   Index
                     ( { edesc = Index (base, idx a); espan = sp },
                       idx b );
                 espan = sp }
         | _ ->
             err st
               (Printf.sprintf
                  "expected a field or method name, found '%s'"
                  lexeme))
    | _ ->
        (* Face6: [union] is a declaration keyword but also
           the HashSet method name ([s.union(other)]); after
           a dot it reads as a plain method name. *)
        let field = expect_name st "a field or method name" in
        (* Turbofish method call [recv.m<T>(args)] (S4c app
           bodies: [arr.iter().collect<String>()]).  The type
           argument rides in the method name as [m<mangled>];
           the lowering accepts the collect<String> form and
           rejects every other turbofish loudly. *)
        let field =
          match kind st with
          | Sla_lexer.Symbol
              (Sla_lexer.Less_than | Sla_lexer.Double_colon) ->
              (* Speculative: [a.end < n] is a field comparison,
                 not a turbofish.  Only [<Ty>(] (or the Rust
                 [::<Ty>(] spelling) commits; any failure
                 restores the token state (including the [>>]
                 split [expect_gt] may have made). *)
              let saved_pos = st.pos in
              let saved_toks = Array.copy st.toks in
              let saved_origin = st.slice_origin in
              (match
                 (try
                    (match kind st with
                     | Sla_lexer.Symbol Sla_lexer.Double_colon ->
                         advance st;
                         (match kind st with
                          | Sla_lexer.Symbol Sla_lexer.Less_than ->
                              ()
                          | _ ->
                              err st
                                "expected '<' after '::' in a \
                                 method turbofish")
                     | _ -> ());
                    advance st;
                    (* slabob r9n: const turbofish for the
                       chunk family ([first_chunk::<8>()]);
                       the length rides in the method name
                       as [first_chunk<8>]. *)
                    let encoded =
                      match kind st with
                      | Sla_lexer.Int_lit lexeme
                        when List.mem field
                               [ "first_chunk"; "last_chunk";
                                 "first_chunk_mut";
                                 "last_chunk_mut" ] ->
                          advance st;
                          lexeme
                      | _ -> ty_mangle (parse_ty st)
                    in
                    expect_gt st "method type argument";
                    (match kind st with
                     | Sla_lexer.Symbol Sla_lexer.L_paren ->
                         Some (field ^ "<" ^ encoded ^ ">")
                     | _ -> None)
                  with Sla_error.Error _ -> None)
               with
               | Some f -> f
               | None ->
                   st.pos <- saved_pos;
                   Array.blit saved_toks 0 st.toks 0
                     (Array.length st.toks);
                   st.slice_origin <- saved_origin;
                   field)
          | _ -> field
        in
        (match kind st with
         | Sla_lexer.Symbol Sla_lexer.L_paren ->
             advance st;
             let args = parse_args st in
             expect_sym st Sla_lexer.R_paren "')'";
             fun base ->
               { edesc = Method_call (base, field, args); espan = sp }
         | _ -> fun base -> { edesc = Field (base, field); espan = sp })
  in
  (* One [[idx]] / [[lo..hi]] step as a builder over its base;
     the bracket itself is already consumed.  Slice
     expressions [a[lo..hi]] (str_view substring): either bound
     may be omitted ([a[..hi]], [a[lo..]], [a[..]]).  Desugared
     to the [__str_slice] intrinsic; the lowering resolves the
     base type (String/Str/slice/Vec/array view, bounds
     clamped) and rejects other bases loudly. *)
  let parse_bracket_step sp : expr -> expr =
    let lo =
      match kind st with
      | Sla_lexer.Symbol Sla_lexer.Range -> None
      | _ ->
          let saved_no_range = st.no_range_expr in
          st.no_range_expr <- true;
          let e = parse_expr st in
          st.no_range_expr <- saved_no_range;
          Some e
    in
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Range ->
        advance st;
        let hi =
          match kind st with
          | Sla_lexer.Symbol Sla_lexer.R_bracket -> None
          | _ -> Some (parse_expr st)
        in
        expect_sym st Sla_lexer.R_bracket "']' after slice";
        let lo =
          match lo with
          | Some lo -> lo
          | None -> { edesc = Int_lit ("0", None); espan = sp }
        in
        fun base ->
          let args =
            match hi with
            | Some hi -> [ base; lo; hi ]
            | None -> [ base; lo ]
          in
          { edesc = Call ("__str_slice", args); espan = sp }
    | _ -> (
        match lo with
        | Some idx ->
            expect_sym st Sla_lexer.R_bracket "']' after index";
            fun base -> { edesc = Index (base, idx); espan = sp }
        | None -> err st "expected an index or '..' after '['")
  in
  let parse_call_args () =
    (* The ['('] is the current token. *)
    advance st;
    let args = parse_args st in
    expect_sym st Sla_lexer.R_paren "')'";
    args
  in
  let rec loop e absorb =
    let plain_step sp step =
      match absorb with
      | Some (recv, ph, template) ->
          let template' = step template in
          loop
            { edesc = Opt_chain (recv, ph, template'); espan = sp }
            (Some (recv, ph, template'))
      | None -> loop (step e) None
    in
    let opt_step sp step =
      let ph = ph_name sp in
      let template = step { edesc = Ident ph; espan = sp } in
      loop
        { edesc = Opt_chain (e, ph, template); espan = sp }
        (Some (e, ph, template))
    in
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Dot ->
        let sp = span st in
        advance st;
        plain_step sp (parse_dot_step sp)
    | Sla_lexer.Symbol Sla_lexer.Question_dot ->
        let sp = span st in
        advance st;
        if Sla_error.is_rattle_compat () && absorb = None then
          (* slabob r8a: Rattle [e?.m()] is try-then-method
             ([count_of(..)?.max(k)]), not optional chaining *)
          let try_e = { edesc = Try e; espan = sp } in
          (match kind st with
           | Sla_lexer.Symbol Sla_lexer.L_bracket ->
               advance st;
               loop (parse_bracket_step sp try_e) None
           | Sla_lexer.Symbol Sla_lexer.L_paren ->
               let args = parse_call_args () in
               loop
                 { edesc = Apply (try_e, args); espan = sp }
                 None
           | _ -> loop (parse_dot_step sp try_e) None)
        else
          (match kind st with
           | Sla_lexer.Symbol Sla_lexer.L_bracket ->
               advance st;
               opt_step sp (parse_bracket_step sp)
           | Sla_lexer.Symbol Sla_lexer.L_paren ->
               let args = parse_call_args () in
               opt_step sp (fun base ->
                   { edesc = Apply (base, args); espan = sp })
           | _ -> opt_step sp (parse_dot_step sp))
    | Sla_lexer.Symbol Sla_lexer.L_bracket ->
        let sp = span st in
        advance st;
        plain_step sp (parse_bracket_step sp)
    | Sla_lexer.Symbol Sla_lexer.L_paren ->
        (match e.edesc with
         | Ident name ->
             let args = parse_call_args () in
             loop { edesc = Call (name, args); espan = e.espan } None
         | Closure _ ->
             (* Immediately-invoked closure literal (unit 12;
                referee #13). *)
             let args = parse_call_args () in
             loop { edesc = Apply (e, args); espan = e.espan } None
         | Borrow ({ edesc = Closure _; _ } as lit) ->
             (* [^|x| ...](args): the move marker on a directly
                invoked literal. *)
             let args = parse_call_args () in
             loop { edesc = Apply (lit, args); espan = e.espan } None
         | _ when st.rattle_compat ->
             (* work-a 63/64: [(v[0])(x)] / [(h.f)(x)] -- a
                stored dyn Fn value (Vec element, struct
                field) called in place; mono dispatches on
                the callee type and rejects a non-dyn callee
                loudly.  Native keeps the unit-12 rejection. *)
             let args = parse_call_args () in
             loop { edesc = Apply (e, args); espan = e.espan } None
         | _ ->
             err st
               "call target must be a function name, a method, a \
                Type::name associated function, or a closure \
                literal in sla unit 12 (use ?.() for an optional \
                call on an Option payload)")
    | Sla_lexer.Keyword "as" when not st.no_cast_expr ->
        let sp = span st in
        advance st;
        let ty = parse_ty st in
        loop { edesc = Cast (e, ty); espan = sp } None
    | Sla_lexer.Symbol Sla_lexer.Question_mark ->
        (* [e?] try propagation vs the ternary [c ? a : b]
           (unit 21 S3a L5), mirroring the referee parser:
           speculatively parse a ternary then-branch; when a
           [:] follows, the [?] is the ternary's and is left
           for [parse_expr] (which owns the loosest
           precedence); otherwise a following [[...]] or
           [(...)] makes it an optional index/call
           ([e?[idx]] / [e?(args)], 2026-12-24) and anything
           else the postfix try operator, with postfix
           chaining continuing either way. *)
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
          match kind st with
          | Sla_lexer.Symbol Sla_lexer.L_bracket ->
              advance st;
              opt_step sp (parse_bracket_step sp)
          | Sla_lexer.Symbol Sla_lexer.L_paren ->
              let args = parse_call_args () in
              opt_step sp (fun base ->
                  { edesc = Apply (base, args); espan = sp })
          | _ -> loop { edesc = Try e; espan = sp } None
        end
    | _ -> e
  in
  loop (parse_primary st) None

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
        let fspan = span st in
        let name = expect_ident st "a field name" in
        (* slabob P0-H: field shorthand [P { x, y }] is
           [P { x: x, y: y }] (Rattle/Rust). *)
        let value =
          if accept_sym st Sla_lexer.Colon then parse_expr st
          else { edesc = Ident name; espan = fspan }
        in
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
  let rec loop acc pre =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Pipe -> (List.rev acc, List.rev pre)
    | Sla_lexer.Symbol (Sla_lexer.L_paren | Sla_lexer.L_bracket) ->
        (* slabob R6: tuple/array destructuring closure
           parameter ([|(r, _, a, b)| ...], csg.rt): a
           synthetic parameter destructures at the top of
           the body (returned as pre-statements). *)
        let sp = span st in
        let binder = parse_binder st in
        let name =
          Printf.sprintf "__sla_cparam%d" sp.Sla_error.start
        in
        let cpty =
          if accept_sym st Sla_lexer.Colon then Some (parse_ty st)
          else None
        in
        let pre =
          List.rev_append
            (destructure_stmts sp ~immutable:false binder
               { edesc = Ident name; espan = sp })
            pre
        in
        let acc = { cpname = name; cpty } :: acc in
        if accept_sym st Sla_lexer.Comma then loop acc pre
        else (List.rev acc, List.rev pre)
    | _ ->
        (* slabob R6: [|mut f| ...] -- SLA bindings are
           mutable by default, so [mut] is accepted and
           dropped. *)
        ignore (accept_kw st "mut");
        (* slabob R6: [|&i| ...] / [|&mut i| ...] ref-pattern
           closure parameter (cli.rt iter().any): the
           iterator adapters already hand the element value
           to the closure in this frontend, so the [&] is
           accepted and dropped like [mut]. *)
        if accept_sym st Sla_lexer.Ampersand then
          ignore (accept_kw st "mut");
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
        if accept_sym st Sla_lexer.Comma then loop acc pre
        else (List.rev acc, List.rev pre)
  in
  loop [] []

(* A closure body is an expression (unit 12), as in the
   referee parser; block bodies do not parse there and are
   rejected loudly here. *)
and parse_closure_body st =
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.L_brace ->
      (* slabob P0-H: closure block body [|x| { ... }] is the
         block value, via the [if true { ... }] shape (no
         unsafe scope is granted). *)
      let sp = span st in
      let b = parse_block st in
      { edesc =
          If_expr
            ({ edesc = Bool_lit true; espan = sp }, b, None);
        espan = sp }
  | _ -> parse_expr st

and parse_primary st =
  let sp = span st in
  match kind st with
  | Sla_lexer.Int_lit lexeme ->
      advance st;
      if st.rattle_compat && Sla_const_eval.is_u128_lexeme lexeme then begin
        (* slabob R6: [1u128] / [0xffff...u128] materialise as
           the (lo, hi) pair struct literal. *)
        let (lo, hi) =
          try Sla_const_eval.u128_of_lexeme lexeme
          with Sla_const_eval.Not_const msg -> err st msg
        in
        let is_i128 =
          let n = String.length lexeme in
          n >= 4 && String.sub lexeme (n - 4) 4 = "i128"
        in
        if is_i128 then st.saw_i128 <- true else st.saw_u128 <- true;
        Sla_const_eval.expr_of_value sp (Sla_const_eval.VU128 (lo, hi))
        |> fun e ->
        if is_i128 then
          match e.edesc with
          | Struct_lit (_, fields, update) ->
              { edesc = Struct_lit ("i128", fields, update); espan = sp }
          | _ -> e
        else e
      end else begin
        let suf = int_suffix_ty st lexeme in
        { edesc = Int_lit (lexeme, suf); espan = sp }
      end
  | Sla_lexer.Float_lit lexeme ->
      advance st;
      (match float_lit_of_lexeme lexeme with
       | Some (f, suf) -> { edesc = Float_lit (f, suf); espan = sp }
       | None -> err st (Printf.sprintf "invalid float literal '%s'" lexeme))
  | Sla_lexer.String_lit raw ->
      advance st;
      { edesc = String_lit (decode_string st raw); espan = sp }
  | Sla_lexer.Ident "loop"
    when st.rattle_compat
         && st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
              .Sla_lexer.kind
            = Sla_lexer.Symbol Sla_lexer.L_brace ->
      (* demo-98: [loop { ... break v; }] as a value:
         desugars to a synthetic result binding assigned by
         [break v] (see the break statement), read as the
         block tail. *)
      advance st;
      let vname =
        Printf.sprintf "__sla_loop_val_%d" sp.Sla_error.start
      in
      st.loop_val_stack <- vname :: st.loop_val_stack;
      st.loop_depth <- st.loop_depth + 1;
      let body = parse_block st in
      st.loop_depth <- st.loop_depth - 1;
      st.loop_val_stack <- List.tl st.loop_val_stack;
      let ident n = { edesc = Ident n; espan = sp } in
      { edesc =
          If_expr
            ( { edesc = Bool_lit true; espan = sp },
              { stmts =
                  [ { sdesc =
                        Let (vname, None,
                             { edesc = Int_lit ("0", None);
                               espan = sp });
                      sspan = sp };
                    { sdesc =
                        While
                          ({ edesc = Bool_lit true; espan = sp },
                           body);
                      sspan = sp } ];
                tail = Some (ident vname) },
              None );
        espan = sp }
  | Sla_lexer.Ident "true" -> advance st; { edesc = Bool_lit true; espan = sp }
  | Sla_lexer.Ident "false" -> advance st; { edesc = Bool_lit false; espan = sp }
  | Sla_lexer.Ident name ->
      let next_kind =
        st.toks.(min (st.pos + 1) (Array.length st.toks - 1)).Sla_lexer.kind
      in
      if
        name = "move" && st.rattle_compat
        && (next_kind = Sla_lexer.Symbol Sla_lexer.Pipe
            || next_kind = Sla_lexer.Symbol Sla_lexer.Pipe_pipe)
      then begin
        (* slabob r8c GHA fix: Rust-style [move || ..] /
           [move |x| ..] (thread::scope spawn argument).
           Captures are modelled as live-place captures like
           a plain closure (downgrade: move-into-environment
           ownership transfer is not modelled). *)
        Sla_error.warn sp
          "move closure is modelled as a plain closure \
           (downgrade: captures stay live places; \
           move-into-environment ownership is not modelled)";
        advance st;
        parse_primary st
      end else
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
       | Sla_lexer.Symbol Sla_lexer.Double_colon
         when Hashtbl.mem st.generic_fn_names name
              && (match st.toks.(min (st.pos + 2) (Array.length st.toks - 1)).Sla_lexer.kind with
                  | Sla_lexer.Symbol Sla_lexer.Less_than -> true
                  | _ -> false) ->
           (* BT: [f::<T>(...)] turbofish generic call *)
           advance st;
           advance st;
           advance st;
           let targs = parse_ty_args st in
           expect_gt st (Printf.sprintf "%s type arguments" name);
           expect_sym st Sla_lexer.L_paren
             "'(' after generic function type arguments";
           let args = parse_args st in
           expect_sym st Sla_lexer.R_paren "')'";
           { edesc = Generic_call (name, targs, args); espan = sp }
       | Sla_lexer.Symbol Sla_lexer.Double_colon ->
           (* [E::V] enum literal or [T::m(...)] associated call *)
           advance st;
           advance st;
           (* slabob R6: turbofish associated call
              ([Vec::<u8>::new()], render.rt): type arguments
              ride encoded in the qualifier like the generic
              associated-call form. *)
           let name =
             if accept_sym st Sla_lexer.Less_than then begin
               let targs = parse_ty_args st in
               expect_gt st "turbofish type arguments";
               expect_sym st Sla_lexer.Double_colon
                 "'::' after turbofish type arguments";
               let encoded =
                 List.map
                   (fun t ->
                      match ty_encode t with
                      | Some e -> e
                      | None ->
                          err st
                            "this type argument is not in the \
                             turbofish associated-call subset")
                   targs
               in
               name ^ "<" ^ String.concat ";" encoded ^ ">"
             end else name
           in
           let member = expect_ident st "a variant or associated function name" in
           if Hashtbl.mem st.enum_names name then begin
             let vkind : [ `Unit | `Struct | `Tuple | `Unknown ] =
               match
                 Hashtbl.find_opt st.variant_kinds (name, member)
               with
               | Some k -> (k :> [ `Unit | `Struct | `Tuple | `Unknown ])
               | None -> `Unknown
             in
             match (vkind, kind st) with
             | `Unknown, Sla_lexer.Symbol Sla_lexer.L_paren ->
                (* [E::default()]: an associated function on an
                   enum type (unit 21 S4d @derive(Default)); a
                   member that is not a declared variant cannot
                   be a tuple-variant literal. *)
                advance st;
                let args = parse_args st in
                expect_sym st Sla_lexer.R_paren "')'";
                { edesc = Assoc_call (name, member, args); espan = sp }
             | (`Struct | `Tuple | `Unknown),
               Sla_lexer.Symbol Sla_lexer.L_brace ->
                 let (fields, _) = parse_field_inits st ~allow_update:false in
                 { edesc = Enum_lit (name, member, fields); espan = sp }
             | (`Struct | `Tuple), Sla_lexer.Symbol Sla_lexer.L_paren ->
                 advance st;
                 let args = parse_args st in
                 expect_sym st Sla_lexer.R_paren "')'";
                 let fields =
                   List.mapi (fun i a -> (string_of_int i, a)) args
                 in
                 { edesc = Enum_lit (name, member, fields); espan = sp }
             | _ -> { edesc = Enum_lit (name, member, []); espan = sp }
           end else begin
             (* slabob P0-E: a longer path [a::b::member] keeps
                [a::b] as the qualifier (so [super::At::at] and
                [std::num::MaybeNan::new] stay distinguishable);
                no parens is an associated const use
                ([Real::ZERO]). *)
             let qualifier = ref name in
             let member = ref member in
             let rec path () =
               match kind st with
               | Sla_lexer.Symbol Sla_lexer.Double_colon ->
                   let peek1 =
                     st.toks.(
                       min (st.pos + 1) (Array.length st.toks - 1))
                       .Sla_lexer.kind
                   in
                   (match peek1 with
                    | Sla_lexer.Ident seg ->
                        advance st;
                        advance st;
                        qualifier := !qualifier ^ "::" ^ !member;
                        member := seg;
                        path ()
                    | _ -> ())
               | _ -> ()
             in
             path ();
             let member =
               match kind st with
               | Sla_lexer.Symbol Sla_lexer.Double_colon ->
                   (* [future::pending::<i32>()] turbofish (BA
                      async): the type argument rides in the
                      member name for [Sla_async]. *)
                   advance st;
                   expect_sym st Sla_lexer.Less_than
                     "'<' after '::' in a turbofish call";
                   let ty = parse_ty st in
                   expect_gt st "turbofish type argument";
                   !member ^ "@" ^ ty_mangle ty
               | _ -> !member
             in
             (match kind st with
              | Sla_lexer.Symbol Sla_lexer.L_brace
                when st.rattle_compat
                     (* slabob R6: a SCREAMING member is an
                        associated const ([usize::MAX { s }
                        else ...], files.rt), never a struct
                        literal; the brace is the if-block. *)
                     && not
                          (String.length member > 0
                           && String.for_all
                                (fun c ->
                                   (c >= 'A' && c <= 'Z')
                                   || (c >= '0' && c <= '9')
                                   || c = '_')
                                member)
                     && (let peek off =
                           st.toks.(
                             min (st.pos + off)
                               (Array.length st.toks - 1))
                             .Sla_lexer.kind
                         in
                         match (peek 1, peek 2) with
                         | Sla_lexer.Symbol Sla_lexer.R_brace, _ -> true
                         | Sla_lexer.Symbol Sla_lexer.Ellipsis, _ -> true
                         | Sla_lexer.Ident _,
                           Sla_lexer.Symbol
                             ( Sla_lexer.Colon | Sla_lexer.Comma
                             | Sla_lexer.R_brace ) ->
                             true
                         | _ -> false) ->
                  (* slabob R5-B: qualified struct literal
                     [crate::mesh::Mesh { .. }] (or a struct
                     variant [crate::lang::Value::Rig { .. }],
                     which the module resolver reclassifies);
                     the full path rides encoded in the
                     struct name.  The field-init lookahead
                     keeps a following block (after an
                     associated const in a condition) from
                     being swallowed. *)
                  let (fields, update) =
                    parse_field_inits st ~allow_update:true
                  in
                  { edesc =
                      Struct_lit
                        (!qualifier ^ "::" ^ member, fields, update);
                    espan = sp }
              | Sla_lexer.Symbol Sla_lexer.L_paren ->
                  advance st;
                  let args = parse_args st in
                  expect_sym st Sla_lexer.R_paren "')'";
                  { edesc = Assoc_call (!qualifier, member, args);
                    espan = sp }
              | _
                when String.length member > 0
                     && member.[0] >= 'A' && member.[0] <= 'Z' ->
                  (* slabob P0-D+E: associated const
                     ([u32::MAX], [Real::ZERO], [Self::ZERO],
                     qualified [a::b::CONST]) as a no-argument
                     associated call; primitive consts resolve
                     in mono/lowering, impl consts are renamed
                     to the plain name by the pre-rewrite. *)
                  { edesc = Assoc_call (!qualifier, member, []);
                    espan = sp }
              | _ ->
                  (* slabob R6: associated function as a
                     value ([.map(u32::swap_bytes)], math.rt)
                     is the one-argument closure calling it;
                     adapter inlining does the rest. *)
                  let param =
                    Printf.sprintf "__sla_assocfn%d"
                      sp.Sla_error.start
                  in
                  { edesc =
                      Closure
                        ( [ { cpname = param; cpty = None } ],
                          { edesc =
                              Assoc_call
                                ( !qualifier, member,
                                  [ { edesc = Ident param;
                                      espan = sp } ] );
                            espan = sp } );
                    espan = sp })
           end
       | Sla_lexer.Symbol Sla_lexer.L_brace
         when Hashtbl.mem st.struct_names name || name = "Self" ->
           advance st;
           let (fields, update) = parse_field_inits st ~allow_update:true in
           { edesc = Struct_lit (name, fields, update); espan = sp }
       | Sla_lexer.Symbol Sla_lexer.Less_than
         when Hashtbl.mem st.struct_names name
              || Hashtbl.mem st.enum_names name ->
           (* [Box<int> { v: 5 }] generic struct literal (unit
              13), [E<int>::A(5)] generic enum literal (unit 21
              S4d), or [Box<int>::default()] /
              [E<int>::default()] generic associated call: the
              associated call's type arguments ride encoded in
              the [Assoc_call] type name for monomorphization
              (see [Sla_ast.ty_encode]). *)
           advance st;
           advance st;
           let targs = parse_ty_args st in
           expect_gt st (Printf.sprintf "%s type arguments" name);
           if accept_sym st Sla_lexer.Double_colon then begin
             let member =
               expect_ident st "a variant or associated function name"
             in
             let vkind : [ `Unit | `Struct | `Tuple | `Unknown ] =
               if Hashtbl.mem st.enum_names name then
                 match
                   Hashtbl.find_opt st.variant_kinds (name, member)
                 with
                 | Some k ->
                     (k :> [ `Unit | `Struct | `Tuple | `Unknown ])
                 | None -> `Unknown
               else `Unknown
             in
             match (vkind, kind st) with
             | (`Struct | `Tuple | `Unknown),
               Sla_lexer.Symbol Sla_lexer.L_brace
               when Hashtbl.mem st.enum_names name ->
                 let (fields, _) =
                   parse_field_inits st ~allow_update:false
                 in
                 { edesc =
                     Generic_enum_lit (name, targs, member, fields);
                   espan = sp }
             | (`Struct | `Tuple), Sla_lexer.Symbol Sla_lexer.L_paren ->
                 advance st;
                 let args = parse_args st in
                 expect_sym st Sla_lexer.R_paren "')'";
                 let fields =
                   List.mapi (fun i a -> (string_of_int i, a)) args
                 in
                 { edesc =
                     Generic_enum_lit (name, targs, member, fields);
                   espan = sp }
             | (`Unit | `Struct | `Tuple), _ ->
                 { edesc = Generic_enum_lit (name, targs, member, []);
                   espan = sp }
             | `Unknown, _ ->
                 expect_sym st Sla_lexer.L_paren
                   "'(' after Type<T>::name (associated function \
                    call)";
                 let args = parse_args st in
                 expect_sym st Sla_lexer.R_paren "')'";
                 let encoded =
                   List.map
                     (fun t ->
                        match ty_encode t with
                        | Some e -> e
                        | None ->
                            err st
                              "this type argument is not in the \
                               sla unit 21 S4d generic \
                               associated-call subset \
                               (iter/ref/closure type arguments)")
                     targs
                 in
                 { edesc =
                     Assoc_call
                       ( name ^ "<" ^ String.concat ";" encoded ^ ">",
                         member, args );
                   espan = sp }
           end else if Hashtbl.mem st.enum_names name then
             err st
               (Printf.sprintf
                  "generic enum literal needs a variant (write \
                   %s<T>::Variant(...)) in sla unit 21 S4d"
                  name)
           else begin
             let (fields, update) =
               parse_field_inits st ~allow_update:true
             in
             { edesc = Generic_struct_lit (name, targs, fields, update);
               espan = sp }
           end
       | Sla_lexer.Symbol Sla_lexer.Less_than
         when Hashtbl.mem st.generic_fn_names name ->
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
       | _ when List.mem name [ "Some"; "Ok"; "Err" ] ->
           (* slabob R6: constructor as a function value
              ([.map(Some)], lang.rt) is the one-argument
              closure wrapping its payload; closure inlining
              at the adapter call site does the rest, no
              function-pointer value is formed. *)
           advance st;
           let param =
             Printf.sprintf "__sla_ctor%d" sp.Sla_error.start
           in
           let arg = { edesc = Ident param; espan = sp } in
           { edesc =
               Closure
                 ( [ { cpname = param; cpty = None } ],
                   { edesc =
                       (match name with
                        | "Some" -> Some_ctor arg
                        | "Ok" -> Ok_ctor arg
                        | _ -> Err_ctor arg);
                     espan = sp } );
             espan = sp }
       | _ -> advance st; { edesc = Ident name; espan = sp })
  | Sla_lexer.Symbol Sla_lexer.L_paren ->
      advance st;
      (* slabob R6: unit value [()] ([Ok(())]) is the zero
         word; its type position is [Prim Void] (above), so
         payload layout stays one word. *)
      if accept_sym st Sla_lexer.R_paren then
        { edesc = Int_lit ("0", None); espan = sp }
      else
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
      let (params, pre_stmts) = parse_closure_params st in
      expect_sym st Sla_lexer.Pipe "'|' after closure parameters";
      (* slabob R6: closure return annotation
         ([|i: usize| -> bool { ... }], csg.rt) is recorded
         nowhere; the body type is inferred as before. *)
      if accept_sym st Sla_lexer.Arrow then
        ignore (parse_ty st);
      let body = parse_closure_body st in
      let body =
        match pre_stmts with
        | [] -> body
        | _ ->
            { edesc =
                If_expr
                  ( { edesc = Bool_lit true; espan = sp },
                    { stmts = pre_stmts; tail = Some body },
                    None );
              espan = sp }
      in
      { edesc = Closure (params, body); espan = sp }
  | Sla_lexer.Keyword "go" when st.rattle_compat ->
      (* slabob R6: in Rattle source [go] is an ordinary
         name (render.rt binder), not a goroutine spawn. *)
      advance st;
      { edesc = Ident "go"; espan = sp }
  | Sla_lexer.Symbol Sla_lexer.L_brace ->
      (* slabob R6: block expression in value position
         ([for chunk in [ihdr, { let mut d = ...; d }]],
         export.rt), via the [if true { ... }] shape. *)
      let b = parse_block st in
      { edesc =
          If_expr
            ({ edesc = Bool_lit true; espan = sp }, b, None);
        espan = sp }
  | Sla_lexer.Keyword "if" -> parse_if st
  | Sla_lexer.Keyword "unsafe" ->
      (* [unsafe { ... }] keeps its scope marker (2026-12-26):
         lowering gates raw-pointer operations on being
         lexically inside this node.  The block's tail value
         is the expression's value. *)
      advance st;
      let b = parse_block st in
      { edesc = Unsafe_expr b; espan = sp }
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

(* slabob P0-C: [match coll.get(i) { Some(x) => B, None => E }]
   and the [get_mut] form desugar to a bounds-checked index
   borrow, so [x] is a real [&]/[&mut] element binding and
   [*x] reads/writes land in the collection (the kernel
   [next.get_mut(k)] shape).  This is a frontend desugar
   only: no [&mut] value is returned or stored, the borrow
   lives inside the Some arm.  The receiver must be a place
   (ident/field/index) so it can be named twice; the index
   evaluates once into a synthetic let.  Any other shape
   (guards, extra arms, temporary receiver) keeps the plain
   match and its existing diagnostics. *)
and desugar_get_match sp scrut arms =
  let some_arm = ref None in
  let none_arm = ref None in
  let ok = ref (List.length arms = 2) in
  List.iter
    (fun (arm : match_arm) ->
       if arm.guard <> None then ok := false;
       match arm.pat.pdesc with
       | PSome [ binder ] | PEnum ("Option", "Some", [ binder ]) ->
           if !some_arm <> None then ok := false;
           some_arm := Some (binder, arm.body)
       | PNone | PEnum ("Option", "None", []) | PWildcard ->
           if !none_arm <> None then ok := false;
           none_arm := Some arm.body
       | _ -> ok := false)
    arms;
  match (!ok, scrut.edesc, !some_arm, !none_arm) with
  | true, Method_call (recv, ("get" | "get_mut" as mname), [ idx ]),
    Some (binder, some_body), Some none_body
    when (match recv.edesc with
          | Ident _ | Field _ | Index _ | Deref _ -> true
          | _ -> false) ->
      let iname = Printf.sprintf "__sla_get_idx%d" sp.Sla_error.start in
      let ident name = { edesc = Ident name; espan = sp } in
      let len_expr =
        { edesc = Method_call (recv, "len", []); espan = sp }
      in
      (* slabob P0-E: [get(lo..hi)] / [get_mut(lo..hi)] is the
         range form: [Some] iff [lo <= hi <= len], and the
         binder is the zero-copy slice view of the receiver
         buffer (a true borrow for [Vec]/slice/array/string
         receivers; see the [__str_slice] lowering).  The
         open end [lo..] reads [hi] as the receiver length. *)
      let (pre_lets, borrow, cond) =
        match idx.edesc with
        | Call ("__sla_range", [ lo; hi ]) ->
            let loname = iname ^ "_lo" in
            let hiname = iname ^ "_hi" in
            let hi_expr =
              match hi.edesc with
              | Call ("__sla_range_end", []) -> len_expr
              | _ -> hi
            in
            ( [ { sdesc = Let (loname, None, lo); sspan = sp };
                { sdesc = Let (hiname, None, hi_expr); sspan = sp } ],
              { edesc =
                  Call
                    ( "__str_slice",
                      [ recv; ident loname; ident hiname ] );
                espan = sp },
              { edesc =
                  Binary
                    ( And,
                      { edesc =
                          Binary (Le, ident loname, ident hiname);
                        espan = sp },
                      { edesc = Binary (Le, ident hiname, len_expr);
                        espan = sp } );
                espan = sp } )
        | _ ->
            let elem =
              { edesc = Index (recv, ident iname); espan = sp }
            in
            ( [ { sdesc = Let (iname, None, idx); sspan = sp } ],
              (if mname = "get_mut" then
                 { edesc = Ref_mut elem; espan = sp }
               else { edesc = Ref elem; espan = sp }),
              { edesc = Binary (Lt, ident iname, len_expr);
                espan = sp } )
      in
      let bind_stmts =
        if binder = "_" then []
        else [ { sdesc = Let (binder, None, borrow); sspan = sp } ]
      in
      Some
        { edesc =
            If_expr
              ( { edesc = Bool_lit true; espan = sp },
                { stmts = pre_lets;
                  tail =
                    Some
                      { edesc =
                          If_expr
                            ( cond,
                              { stmts = bind_stmts @ some_body.stmts;
                                tail = some_body.tail },
                              Some none_body );
                        espan = sp } },
                None );
          espan = sp }
  | _ -> None

and parse_ext_pat st =
  let first = parse_ext_pat_atom st in
  if kind st = Sla_lexer.Symbol Sla_lexer.Pipe then begin
    let rec rest acc =
      if accept_sym st Sla_lexer.Pipe then
        rest (parse_ext_pat_atom st :: acc)
      else List.rev acc
    in
    XOr (rest [ first ])
  end else first

and parse_ext_pat_atom st =
  let sp = span st in
  let rec lit_expr () =
    (* one literal / const / negated literal as an expression,
       for [XLit] and range endpoints *)
    match kind st with
    | Sla_lexer.Int_lit lexeme ->
        advance st;
        { edesc = Int_lit (lexeme, int_suffix_ty st lexeme);
          espan = sp }
    | Sla_lexer.Float_lit lexeme ->
        advance st;
        (match float_lit_of_lexeme lexeme with
         | Some (f, suf) -> { edesc = Float_lit (f, suf); espan = sp }
         | None ->
             err st
               (Printf.sprintf "invalid float literal '%s'" lexeme))
    | Sla_lexer.String_lit raw ->
        advance st;
        { edesc = String_lit (decode_string st raw); espan = sp }
    | Sla_lexer.Ident "true" ->
        advance st; { edesc = Bool_lit true; espan = sp }
    | Sla_lexer.Ident "false" ->
        advance st; { edesc = Bool_lit false; espan = sp }
    | Sla_lexer.Ident name ->
        advance st; { edesc = Ident name; espan = sp }
    | Sla_lexer.Symbol Sla_lexer.Minus ->
        advance st;
        let inner = lit_expr () in
        { edesc = Unary (Neg, inner); espan = sp }
    | _ ->
        err st
          (Printf.sprintf
             "expected a match pattern, found %s"
             (Sla_lexer.describe (cur st)))
  in
  let maybe_range lo =
    if accept_sym st Sla_lexer.Range then begin
      let inclusive = accept_sym st Sla_lexer.Equal in
      match kind st with
      | Sla_lexer.Int_lit _ | Sla_lexer.Float_lit _
      | Sla_lexer.Ident _ | Sla_lexer.Symbol Sla_lexer.Minus ->
          XRange (lo, lit_expr (), inclusive)
      | _ ->
          err st
            "open-ended range patterns (.. / lo.. / ..=hi) are \
             not in the slabob subset (write lo..hi or lo..=hi)"
    end else XLit lo
  in
  match kind st with
  | Sla_lexer.Int_lit _ | Sla_lexer.Float_lit _
  | Sla_lexer.String_lit _
  | Sla_lexer.Symbol Sla_lexer.Minus ->
      maybe_range (lit_expr ())
  | Sla_lexer.Symbol Sla_lexer.L_paren ->
      advance st;
      (match kind st with
       | Sla_lexer.Symbol Sla_lexer.R_paren ->
           advance st; XTuple []
       | _ ->
           let rec loop acc =
             match kind st with
             | Sla_lexer.Symbol Sla_lexer.R_paren ->
                 advance st; List.rev acc
             | _ ->
                 let p = parse_ext_pat st in
                 ignore (accept_sym st Sla_lexer.Comma);
                 loop (p :: acc)
           in
           (match loop [] with
            | [ single ] -> single
            | pats -> XTuple pats))
  | Sla_lexer.Symbol Sla_lexer.L_bracket ->
      advance st;
      let peek off =
        st.toks.(min (st.pos + off) (Array.length st.toks - 1))
          .Sla_lexer.kind
      in
      let rec loop acc rest post =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.R_bracket ->
            advance st;
            (match rest with
             | None -> XArray (List.rev acc)
             | Some binder ->
                 XArray_rest (List.rev acc, binder, List.rev post))
        | Sla_lexer.Symbol Sla_lexer.Range ->
            if rest <> None then
              err st
                "a slice pattern has at most one rest (..) \
                 in the slabob subset";
            advance st;
            ignore (accept_sym st Sla_lexer.Comma);
            loop acc (Some None) post
        | Sla_lexer.Ident name
          when peek 1 = Sla_lexer.Symbol Sla_lexer.At
               && peek 2 = Sla_lexer.Symbol Sla_lexer.Range ->
            if rest <> None then
              err st
                "a slice pattern has at most one rest (..) \
                 in the slabob subset";
            advance st; advance st; advance st;
            ignore (accept_sym st Sla_lexer.Comma);
            loop acc (Some (Some name)) post
        | _ ->
            let p = parse_ext_pat st in
            ignore (accept_sym st Sla_lexer.Comma);
            if rest = None then loop (p :: acc) rest post
            else loop acc rest (p :: post)
      in
      loop [] None []
  | Sla_lexer.Keyword "mut" ->
      advance st;
      (match parse_ext_pat_atom st with
       | XBind _ as p -> p
       | _ -> err st "'mut' in a pattern needs a binder name")
  | Sla_lexer.Ident "_" ->
      advance st; XBind "_"
  | Sla_lexer.Ident "None" -> XEnum (parse_pattern st)
  | Sla_lexer.Ident (("Some" | "Ok" | "Err") as ctor)
    when st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
           .Sla_lexer.kind
         = Sla_lexer.Symbol Sla_lexer.L_paren ->
      advance st;
      advance st;
      let inner = parse_ext_pat st in
      expect_sym st Sla_lexer.R_paren
        ("')' after " ^ ctor ^ " pattern");
      (match inner with
       | XBind binder ->
           (* plain [Some(v)] keeps the enum pattern surface
              (get/get_mut desugar, exhaustiveness) *)
           XEnum
             { pdesc =
                 (match ctor with
                  | "Some" -> PSome [ binder ]
                  | "Ok" -> POk [ binder ]
                  | _ -> PErr [ binder ]);
               pspan = sp }
       | _ ->
           (match ctor with
            | "Some" -> XSome inner
            | "Ok" -> XOk inner
            | _ -> XErr inner))
  | Sla_lexer.Ident name ->
      let next_kind =
        st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
          .Sla_lexer.kind
      in
      (match next_kind with
       | Sla_lexer.Symbol Sla_lexer.Double_colon ->
           (* [Enum::Variant(...)] / [Option::Some(v)]: the
              existing pattern surface.  [Option::Some(lit)]
              keeps the literal payload through [XSome]. *)
           if
             name = "Option"
             && st.pos + 3 < Array.length st.toks
             && st.toks.(st.pos + 2).Sla_lexer.kind
                = Sla_lexer.Ident "Some"
             && st.toks.(st.pos + 3).Sla_lexer.kind
                = Sla_lexer.Symbol Sla_lexer.L_paren
           then begin
             advance st; advance st; advance st; advance st;
             let inner = parse_ext_pat st in
             expect_sym st Sla_lexer.R_paren
               "')' after Option::Some pattern";
             (match inner with
              | XBind binder ->
                  XEnum { pdesc = PSome [ binder ]; pspan = sp }
              | _ -> XSome inner)
           end else begin
             (* slabob R5-D: [Enum::Variant(pat, ...)] /
                [Enum::Variant { f: pat, g }] with extended
                payload patterns; all-binder payloads keep
                the plain enum pattern surface.  A path with
                no payload parens/braces is the existing
                pattern surface (unit variant / const path). *)
             let save = st.pos in
             advance st;
             let segs = ref [ name ] in
             while accept_sym st Sla_lexer.Double_colon do
               segs := expect_ident st "a variant name" :: !segs
             done;
             let segs = List.rev !segs in
             let (ename, variant) =
               match List.rev segs with
               | v :: rest ->
                   (String.concat "::" (List.rev rest), v)
               | [] -> assert false
             in
             let finish inners =
               if
                 List.for_all
                   (function XBind _ -> true | _ -> false)
                   inners
               then
                 XEnum
                   { pdesc =
                       PEnum
                         ( ename, variant,
                           List.map
                             (function
                               | XBind b -> b | _ -> "_")
                             inners );
                     pspan = sp }
               else
                 let binders =
                   List.mapi
                     (fun i _ ->
                        Printf.sprintf "__patv%d_%d" save i)
                     inners
                 in
                 XVariant
                   ( { pdesc = PEnum (ename, variant, binders);
                       pspan = sp },
                     inners )
             in
             match kind st with
             | Sla_lexer.Symbol Sla_lexer.L_paren ->
                 advance st;
                 let rec go acc =
                   match kind st with
                   | Sla_lexer.Symbol Sla_lexer.R_paren ->
                       advance st; List.rev acc
                   | _ ->
                       let p = parse_ext_pat st in
                       ignore (accept_sym st Sla_lexer.Comma);
                       go (p :: acc)
                 in
                 finish (go [])
             | Sla_lexer.Symbol Sla_lexer.L_brace ->
                 advance st;
                 let rec go acc =
                   match kind st with
                   | Sla_lexer.Symbol Sla_lexer.R_brace ->
                       advance st; List.rev acc
                   | Sla_lexer.Symbol Sla_lexer.Range ->
                       err st
                         "struct-variant pattern [..] rest is \
                          not in the slabob subset yet (name \
                          every field)"
                   | _ ->
                       let _field =
                         expect_ident st "a variant field name"
                       in
                       let p =
                         if accept_sym st Sla_lexer.Colon then
                           parse_ext_pat st
                         else XBind _field
                       in
                       ignore (accept_sym st Sla_lexer.Comma);
                       go (p :: acc)
                 in
                 finish (go [])
             | _ ->
                 st.pos <- save;
                 XEnum (parse_pattern st)
           end
       | Sla_lexer.Symbol Sla_lexer.Less_than
         when Hashtbl.mem st.enum_names name ->
           XEnum (parse_pattern st)
       | Sla_lexer.Symbol Sla_lexer.At ->
           advance st;
           advance st;
           XBind_at (name, parse_ext_pat_atom st)
       | _ ->
           if name = "true" || name = "false" then
             maybe_range (lit_expr ())
           else if
             String.length name > 0
             && name.[0] >= 'A' && name.[0] <= 'Z'
           then
             (* uppercase: const pattern (JOIN, OP_EQ..=OP_GE);
                a bare unit variant name also lands here and
                resolves as the const/variant value *)
             maybe_range (lit_expr ())
           else begin
             advance st;
             XBind name
           end)
  | _ -> XEnum (parse_pattern st)

and ext_pat_is_plain = function
  | XEnum _ -> true
  (* A bare [_] arm is the plain wildcard, not an extended
     binder: an all-plain match (enum arms plus [_], or [_]
     alone) keeps the [Match_expr] surface so lowering still
     rejects a non-enum / computed scrutinee and checks
     exhaustiveness.  Mixed with a literal/binder/tuple arm
     the match stays extended and [_] binds nothing there. *)
  | XBind "_" -> true
  | _ -> false

(* Desugar a match/if-let with at least one extended arm to
   an if-chain.  [arms] is (pattern, guard, body) triples;
   [fallback] is the block for no arm matching (a panic for
   match, the else block for if-let). *)
and desugar_ext_match sp scrut arms fallback =
  let counter = ref 0 in
  let fresh base =
    incr counter;
    Printf.sprintf "__sla_%s%d_%d" base sp.Sla_error.start
      !counter
  in
  let ident name = { edesc = Ident name; espan = sp } in
  let bool_lit b = { edesc = Bool_lit b; espan = sp } in
  let bin op a b = { edesc = Binary (op, a, b); espan = sp } in
  let panic_expr msg =
    { edesc = Call ("panic", [ { edesc = String_lit msg;
                                  espan = sp } ]);
      espan = sp }
  in
  let index_of value i =
    { edesc =
        Index
          ( value,
            { edesc = Int_lit (string_of_int i, None);
              espan = sp } );
      espan = sp }
  in
  let pat_binders (pat : pattern) =
    match pat.pdesc with
    | PEnum (_, _, bs) | PSome bs | POk bs | PErr bs
    | PGenericEnum (_, _, _, bs) -> bs
    | PWildcard | PNone -> []
  in
  let pat_with_binders (pat : pattern) bs =
    let pdesc =
      match pat.pdesc with
      | PEnum (e, v, _) -> PEnum (e, v, bs)
      | PSome _ -> PSome bs
      | POk _ -> POk bs
      | PErr _ -> PErr bs
      | PGenericEnum (e, targs, v, _) ->
          PGenericEnum (e, targs, v, bs)
      | (PWildcard | PNone) as d -> d
    in
    { pat with pdesc }
  in
  let match_bool value pat =
    { edesc =
        Match_expr
          ( value,
            [ { pat; guard = None;
                body = { stmts = []; tail = Some (bool_lit true) } };
              { pat = { pdesc = PWildcard; pspan = sp };
                guard = None;
                body =
                  { stmts = []; tail = Some (bool_lit false) } } ] );
      espan = sp }
  in
  (* Extract payload [i] of a variant pattern as an
     expression (match with only that binder kept); used by
     [XVariant] conditions and bindings. *)
  let extract_expr pat bs i value =
    let only =
      List.mapi (fun j b -> if j = i then b else "_") bs
    in
    { edesc =
        Match_expr
          ( value,
            [ { pat = pat_with_binders pat only; guard = None;
                body =
                  { stmts = [];
                    tail = Some (ident (List.nth bs i)) } };
              { pat = { pdesc = PWildcard; pspan = sp };
                guard = None;
                body =
                  { stmts = [];
                    tail =
                      Some
                        (panic_expr
                           "match pattern binding extracted on \
                            a non-matching arm") } } ] );
      espan = sp }
  in
  let rec cond_of pat value =
    (* [None] = always matches *)
    match pat with
    | XBind _ -> None
    | XBind_at (_, inner) -> cond_of inner value
    | XLit lit ->
        Some
          (match lit.edesc with
           | String_lit _ ->
               { edesc = Call ("str_eq", [ value; lit ]);
                 espan = sp }
           | _ -> bin Eq value lit)
    | XRange (lo, hi, inclusive) ->
        Some
          (bin And (bin Ge value lo)
             (bin (if inclusive then Le else Lt) value hi))
    | XTuple pats ->
        let conds =
          List.filter_map
            (fun (i, p) -> cond_of p (index_of value i))
            (List.mapi (fun i p -> (i, p)) pats)
        in
        (match conds with
         | [] -> None
         | c :: rest ->
             Some (List.fold_left (bin And) c rest))
    | XArray pats ->
        let len_cond =
          bin Eq
            { edesc = Method_call (value, "len", []);
              espan = sp }
            { edesc =
                Int_lit (string_of_int (List.length pats), None);
              espan = sp }
        in
        let conds =
          len_cond
          :: List.filter_map
               (fun (i, p) -> cond_of p (index_of value i))
               (List.mapi (fun i p -> (i, p)) pats)
        in
        Some
          (match conds with
           | c :: rest -> List.fold_left (bin And) c rest
           | [] -> bool_lit true)
    | XArray_rest (pre, _binder, post) ->
        let len_expr =
          { edesc = Method_call (value, "len", []); espan = sp }
        in
        let int_lit n =
          { edesc = Int_lit (string_of_int n, None); espan = sp }
        in
        let tail_index k =
          (* element [k] from the end, 1-based *)
          { edesc =
              Index (value, bin Sub len_expr (int_lit k));
            espan = sp }
        in
        let npost = List.length post in
        let conds =
          bin Ge len_expr (int_lit (List.length pre + npost))
          :: (List.filter_map
                (fun (i, p) -> cond_of p (index_of value i))
                (List.mapi (fun i p -> (i, p)) pre)
              @ List.filter_map
                  (fun (i, p) ->
                     cond_of p (tail_index (npost - i)))
                  (List.mapi (fun i p -> (i, p)) post))
        in
        Some
          (match conds with
           | c :: rest -> List.fold_left (bin And) c rest
           | [] -> bool_lit true)
    | XSome inner -> ctor_cond "Some" inner value
    | XOk inner -> ctor_cond "Ok" inner value
    | XErr inner -> ctor_cond "Err" inner value
    | XEnum pat -> Some (match_bool value pat)
    | XVariant (pat, inners) ->
        let bs = pat_binders pat in
        let conds =
          match_bool value pat
          :: List.filter_map
               (fun (i, inner) ->
                  cond_of inner (extract_expr pat bs i value))
               (List.mapi (fun i p -> (i, p)) inners)
        in
        Some
          (match conds with
           | c :: rest -> List.fold_left (bin And) c rest
           | [] -> bool_lit true)
    | XOr alts ->
        let conds =
          List.map
            (fun alt ->
               match cond_of alt value with
               | Some c -> c
               | None -> bool_lit true)
            alts
        in
        (match conds with
         | [] -> Some (bool_lit false)
         | c :: rest -> Some (List.fold_left (bin Or) c rest))
  and ctor_cond ctor inner value =
    let vname = fresh "pat_v" in
    let pat =
      { pdesc =
          (match ctor with
           | "Some" -> PSome [ vname ]
           | "Ok" -> POk [ vname ]
           | _ -> PErr [ vname ]);
        pspan = sp }
    in
    match cond_of inner (ident vname) with
    | None -> Some (match_bool value pat)
    | Some inner_cond ->
        Some
          { edesc =
              Match_expr
                ( value,
                  [ { pat; guard = None;
                      body =
                        { stmts = []; tail = Some inner_cond } };
                    { pat = { pdesc = PWildcard; pspan = sp };
                      guard = None;
                      body =
                        { stmts = [];
                          tail = Some (bool_lit false) } } ] );
            espan = sp }
  in
  let rec bind_stmts_of pat value =
    match pat with
    | XBind "_" | XLit _ | XRange _ -> []
    | XBind name ->
        [ { sdesc = Let (name, None, value); sspan = sp } ]
    | XBind_at (name, inner) ->
        { sdesc = Let (name, None, value); sspan = sp }
        :: bind_stmts_of inner value
    | XTuple pats | XArray pats ->
        List.concat
          (List.mapi
             (fun i p -> bind_stmts_of p (index_of value i))
             pats)
    | XArray_rest (pre, binder, post) ->
        let len_expr =
          { edesc = Method_call (value, "len", []); espan = sp }
        in
        let int_lit n =
          { edesc = Int_lit (string_of_int n, None); espan = sp }
        in
        let npost = List.length post in
        let tail_index k =
          { edesc =
              Index (value, bin Sub len_expr (int_lit k));
            espan = sp }
        in
        List.concat
          (List.mapi
             (fun i p -> bind_stmts_of p (index_of value i))
             pre)
        @ (match binder with
           | Some name when name <> "_" ->
               [ { sdesc =
                     Let
                       ( name,
                         None,
                         { edesc =
                             Call
                               ( "__str_slice",
                                 [ value;
                                   int_lit (List.length pre);
                                   bin Sub len_expr
                                     (int_lit npost) ] );
                           espan = sp } );
                   sspan = sp } ]
           | _ -> [])
        @ List.concat
            (List.mapi
               (fun i p ->
                  bind_stmts_of p (tail_index (npost - i)))
               post)
    | XVariant (pat, inners) ->
        let bs = pat_binders pat in
        List.concat
          (List.mapi
             (fun i inner ->
                match inner with
                | XBind "_" | XLit _ | XRange _ -> []
                | _ ->
                    bind_stmts_of inner
                      (extract_expr pat bs i value))
             inners)
    | XSome inner -> ctor_bind "Some" inner value
    | XOk inner -> ctor_bind "Ok" inner value
    | XErr inner -> ctor_bind "Err" inner value
    | XEnum pat ->
        let bs = pat_binders pat in
        List.concat
          (List.mapi
             (fun i b ->
                if b = "_" then []
                else
                  let only =
                    List.mapi
                      (fun j _ -> if j = i then b else "_")
                      bs
                  in
                  let extract =
                    { edesc =
                        Match_expr
                          ( value,
                            [ { pat = pat_with_binders pat only;
                                guard = None;
                                body =
                                  { stmts = [];
                                    tail = Some (ident b) } };
                              { pat =
                                  { pdesc = PWildcard;
                                    pspan = sp };
                                guard = None;
                                body =
                                  { stmts = [];
                                    tail =
                                      Some
                                        (panic_expr
                                           "match pattern \
                                            binding extracted \
                                            on a \
                                            non-matching arm") }
                              } ] );
                      espan = sp }
                  in
                  [ { sdesc = Let (b, None, extract);
                      sspan = sp } ])
             bs)
    | XOr alts ->
        (* bindings come from the first alt that binds; the
           other alts must bind the same names (Rust rule,
           not checked here) *)
        (match
           List.find_opt
             (fun alt -> bind_stmts_of alt value <> [])
             alts
         with
         | Some alt -> bind_stmts_of alt value
         | None -> [])
  and ctor_bind ctor inner value =
    let vname = fresh "pat_bind" in
    let pat =
      { pdesc =
          (match ctor with
           | "Some" -> PSome [ vname ]
           | "Ok" -> POk [ vname ]
           | _ -> PErr [ vname ]);
        pspan = sp }
    in
    let extract =
      { edesc =
          Match_expr
            ( value,
              [ { pat; guard = None;
                  body = { stmts = []; tail = Some (ident vname) } };
                { pat = { pdesc = PWildcard; pspan = sp };
                  guard = None;
                  body =
                    { stmts = [];
                      tail =
                        Some
                          (panic_expr
                             "match pattern binding extracted \
                              on a non-matching arm") } } ] );
        espan = sp }
    in
    { sdesc = Let (vname, None, extract); sspan = sp }
    :: bind_stmts_of inner (ident vname)
  in
  let (pre_stmts, value) =
    match scrut.edesc with
    | Ident _ -> ([], scrut)
    | _ ->
        let tmp = fresh "match_scrut" in
        ([ { sdesc = Let (tmp, None, scrut); sspan = sp } ],
         ident tmp)
  in
  let rec chain = function
    | [] -> fallback
    | (pat, guard, body) :: rest ->
        let cond =
          match cond_of pat value with
          | Some c -> c
          | None -> bool_lit true
        in
        let binds = bind_stmts_of pat value in
        let rest_block = { stmts = []; tail = Some (chain rest) } in
        let then_block =
          match guard with
          | None ->
              { stmts = binds @ body.stmts; tail = body.tail }
          | Some g ->
              (* slabob bob-feed: guard-false rest arm must
                 see outer bindings, not this arm's binders
                 ([match (x, y) { (Num(x), Num(y)) if ..,
                 _ => binop(x.clone(), ..) }], bob lang.rt
                 about): bind under fresh names, alias back
                 inside the guard-true body only. *)
              let rec subst map (e : expr) : expr =
                let go = subst map in
                let edesc =
                  match e.edesc with
                  | Ident n -> (
                      match List.assoc_opt n map with
                      | Some n' -> Ident n'
                      | None -> Ident n)
                  | Binary (op, a, b) -> Binary (op, go a, go b)
                  | Unary (op, a) -> Unary (op, go a)
                  | Call (n, args) -> Call (n, List.map go args)
                  | Method_call (r, m, args) ->
                      Method_call (go r, m, List.map go args)
                  | Assoc_call (t, m, args) ->
                      Assoc_call (t, m, List.map go args)
                  | Field (b, f) -> Field (go b, f)
                  | Index (b, i) -> Index (go b, go i)
                  | Deref a -> Deref (go a)
                  | Ref a -> Ref (go a)
                  | Ref_mut a -> Ref_mut (go a)
                  | Borrow a -> Borrow (go a)
                  | Cast (a, t) -> Cast (go a, t)
                  | Try a -> Try (go a)
                  | Array_lit es -> Array_lit (List.map go es)
                  | _ -> e.edesc
                in
                { e with edesc }
              in
              let rest_idents =
                let rec go_e acc (e : expr) =
                  match e.edesc with
                  | Ident n -> n :: acc
                  | Binary (_, a, b) -> go_e (go_e acc a) b
                  | Unary (_, a) | Deref a | Ref a | Ref_mut a
                  | Borrow a | Cast (a, _) | Try a | Some_ctor a
                  | Ok_ctor a | Err_ctor a | Await a
                  | Array_repeat (a, _) -> go_e acc a
                  | Call (_, args) | Assoc_call (_, _, args)
                  | Array_lit args ->
                      List.fold_left go_e acc args
                  | Method_call (r, _, args) ->
                      List.fold_left go_e (go_e acc r) args
                  | Field (b, _) -> go_e acc b
                  | Index (b, i) -> go_e (go_e acc b) i
                  | If_expr (c, t, eopt) ->
                      let acc = go_b (go_e acc c) t in
                      (match eopt with
                       | Some b -> go_b acc b
                       | None -> acc)
                  | Match_expr (scrut, arms) ->
                      List.fold_left
                        (fun acc (arm : match_arm) ->
                           let acc =
                             match arm.guard with
                             | Some g -> go_e acc g
                             | None -> acc
                           in
                           go_b acc arm.body)
                        (go_e acc scrut) arms
                  | Struct_lit (_, fields, base) ->
                      let acc =
                        List.fold_left
                          (fun acc (_, v) -> go_e acc v)
                          acc fields
                      in
                      (match base with
                       | Some b -> go_e acc b
                       | None -> acc)
                  | Enum_lit (_, _, fields) ->
                      List.fold_left
                        (fun acc (_, v) -> go_e acc v)
                        acc fields
                  | Closure (_, body) -> go_e acc body
                  | Apply (f, args) ->
                      List.fold_left go_e (go_e acc f) args
                  | _ -> acc
                and go_b acc (b : block) =
                  let acc =
                    List.fold_left go_s acc b.stmts
                  in
                  match b.tail with
                  | Some t -> go_e acc t
                  | None -> acc
                and go_s acc (st : stmt) =
                  match st.sdesc with
                  | Let (_, _, v) | Let_const (_, _, v)
                  | Expr_stmt v | Return (Some v) -> go_e acc v
                  | Place_assign (place, _, v)
                  | Nullish_assign (place, v) ->
                      go_e (go_e acc place) v
                  | Block_stmt b | Arena_block b -> go_b acc b
                  | While (c, b) -> go_b (go_e acc c) b
                  | For (_, lo, hi, b) ->
                      go_b (go_e (go_e acc lo) hi) b
                  | _ -> acc
                in
                List.fold_left
                  (fun acc (_, g, b) ->
                     let acc =
                       match g with
                       | Some g -> go_e acc g
                       | None -> acc
                     in
                     go_b acc b)
                  [] rest
              in
              let (binds', map) =
                List.fold_left
                  (fun (acc, map) (st : stmt) ->
                     match st.sdesc with
                     | Let (name, ann, v)
                       when List.mem name rest_idents
                            && not
                                 (String.length name > 6
                                  && String.sub name 0 6
                                     = "__sla_") ->
                         let name' = fresh ("pat_" ^ name) in
                         ( acc
                           @ [ { st with
                                 sdesc =
                                   Let (name', ann, subst map v) } ],
                           (name, name') :: map )
                     | _ -> (acc @ [ st ], map))
                  ([], []) binds
              in
              let aliases =
                List.map
                  (fun (name, name') ->
                     { sdesc = Let (name, None, ident name');
                       sspan = sp })
                  (List.rev map)
              in
              { stmts = binds';
                tail =
                  Some
                    { edesc =
                        If_expr
                          ( subst map g,
                            { stmts = aliases @ body.stmts;
                              tail = body.tail },
                            Some rest_block );
                      espan = sp } }
        in
        { edesc = If_expr (cond, then_block, Some rest_block);
          espan = sp }
  in
  let inner = chain arms in
  match pre_stmts with
  | [] -> inner
  | _ ->
      (* the else arm is a panic so the wrapper keeps the
         chain's value type in binding position *)
      { edesc =
          If_expr
            ( bool_lit true,
              { stmts = pre_stmts; tail = Some inner },
              Some
                { stmts = [];
                  tail =
                    Some (panic_expr "unreachable match wrapper") } );
        espan = sp }

(* slabob R5-C: tuple/array assignment [(lo, hi) = (a, b);] /
   [[a, b] = arr;]: the value evaluates once into a synthetic
   let (so swaps work), then each place assigns from its
   index; nested tuple places recurse, [_] places skip. *)
and tuple_assign_stmts sp targets value =
  let counter = ref 0 in
  (* slabob r8a: a tuple-literal value whose elements do
     not read any target root assigns elementwise directly
     (each element then sees its place type; a heterogeneous
     tuple temporary has no array type).  Swaps and other
     aliasing shapes keep the evaluate-once temporary. *)
  let rec root_of (e : expr) =
    match e.edesc with
    | Ident n -> Some n
    | Field (b, _) | Index (b, _) | Deref b -> root_of b
    | _ -> None
  in
  let rec idents_of (e : expr) acc =
    match e.edesc with
    | Ident n -> n :: acc
    | Field (b, _) | Deref b | Ref b | Ref_mut b | Borrow b
    | Unary (_, b) | Cast (b, _) | Try b ->
        idents_of b acc
    | Index (a, b) | Binary (_, a, b) ->
        idents_of a (idents_of b acc)
    | Call (_, args) | Method_call (_, _, args)
    | Assoc_call (_, _, args) | Array_lit args ->
        List.fold_left (fun acc a -> idents_of a acc) acc args
    | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ -> acc
    | _ -> "\x00unknown" :: acc
  in
  let rec go targets value =
    match value.edesc with
    | Array_lit elems
      when List.length elems = List.length targets
           && (let roots =
                 List.filter_map root_of targets
               in
               let used =
                 List.fold_left
                   (fun acc el -> idents_of el acc)
                   [] elems
               in
               (not (List.mem "\x00unknown" used))
               && List.for_all
                    (fun r -> not (List.mem r used))
                    roots) ->
        List.concat
          (List.map2
             (fun target elem ->
                match target.edesc with
                | Ident "_" -> []
                | Ident _ | Field _ | Index _ | Deref _ ->
                    [ { sdesc =
                          Place_assign (target, None, elem);
                        sspan = sp } ]
                | Array_lit nested -> go nested elem
                | _ ->
                    Sla_error.error sp
                      "tuple assignment target must be a \
                       variable, a field path, an array \
                       index, _ or a nested tuple of those")
             targets elems)
    | _ -> go_tmp targets value
  and go_tmp targets value =
    incr counter;
    let tmp =
      Printf.sprintf "__sla_tassign%d_%d" sp.Sla_error.start
        !counter
    in
    { sdesc = Let (tmp, None, value); sspan = sp }
    :: List.concat
         (List.mapi
            (fun i target ->
               let elem =
                 { edesc =
                     Index
                       ( { edesc = Ident tmp; espan = sp },
                         { edesc =
                             Int_lit (string_of_int i, None);
                           espan = sp } );
                   espan = sp }
               in
               match target.edesc with
               | Ident "_" -> []
               | Ident _ | Field _ | Index _ | Deref _ ->
                   [ { sdesc = Place_assign (target, None, elem);
                       sspan = sp } ]
               | Array_lit nested -> go nested elem
               | _ ->
                   Sla_error.error sp
                     "tuple assignment target must be a variable, \
                      a field path, an array index, _ or a nested \
                      tuple of those")
            targets)
  in
  go targets value

and parse_if st =
  let sp = span st in
  expect_kw st "if";
  if accept_kw st "let" then begin
    let xpat = parse_ext_pat st in
    expect_sym st Sla_lexer.Equal "'=' in if-let";
    let scrut = parse_expr st in
    let then_block = parse_block st in
    let else_block =
      if accept_kw st "else" then
        match kind st with
        | Sla_lexer.Keyword "if" ->
            let nested = parse_if st in
            { stmts = []; tail = Some nested }
        | _ -> parse_block st
      else { stmts = []; tail = None }
    in
    (match xpat with
     | XEnum pat ->
         let arms =
           [ { pat; guard = None; body = then_block };
             { pat = { pdesc = PWildcard; pspan = sp };
               guard = None; body = else_block } ]
         in
         (match desugar_get_match sp scrut arms with
          | Some e -> e
          | None -> { edesc = Match_expr (scrut, arms); espan = sp })
     | _ ->
         (* slabob R5-C: if-let with an extended pattern
            (tuple/literal/array) desugars like match, with
            the else block as the fallback *)
         desugar_ext_match sp scrut
           [ (xpat, None, then_block) ]
           { edesc = If_expr
                       ({ edesc = Bool_lit true; espan = sp },
                        else_block,
                        Some
                          { stmts = [];
                            tail =
                              Some
                                { edesc =
                                    Call
                                      ( "panic",
                                        [ { edesc =
                                              String_lit
                                                "unreachable \
                                                 if-let wrapper";
                                            espan = sp } ] );
                                  espan = sp } });
             espan = sp })
  end else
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
       | Sla_lexer.Symbol Sla_lexer.Less_than
         when Hashtbl.mem st.enum_names name ->
           (* [E<int>::A(v)] generic enum pattern (unit 21
              S4d); the plain [E::A(v)] spelling below resolves
              against the scrutinee type in monomorphization. *)
           advance st;
           let targs = parse_ty_args st in
           expect_gt st (Printf.sprintf "%s type arguments" name);
           expect_sym st Sla_lexer.Double_colon
             "'::' after generic enum pattern type";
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
           { pdesc = PGenericEnum (name, targs, variant, bindings);
             pspan = sp }
       | Sla_lexer.Symbol Sla_lexer.Double_colon ->
           (* slabob R5-B: a qualified variant pattern
              [crate::lang::Value::Rig(a)] keeps the enum
              path encoded in the enum name for the
              whole-program module resolver. *)
           let segs = ref [ name ] in
           while accept_sym st Sla_lexer.Double_colon do
             segs := expect_ident st "a variant name" :: !segs
           done;
           let segs = List.rev !segs in
           let (name, variant) =
             match List.rev segs with
             | v :: rest ->
                 let ename = String.concat "::" (List.rev rest) in
                 (* slabob r8a: [std::io::ErrorKind::InvalidData]
                    pattern (bob text.rt) is the generated
                    [__SlaIoErrorKind] enum. *)
                 ( (if
                      st.rattle_compat
                      && (ename = "std::io::ErrorKind"
                          || ename = "io::ErrorKind")
                    then "__SlaIoErrorKind"
                    else ename),
                   v )
             | [] -> assert false
           in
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
        let pat = parse_ext_pat st in
        let guard =
          if accept_kw st "if" then Some (parse_expr st) else None
        in
        expect_sym st Sla_lexer.Fat_arrow "'=>' after match pattern";
        let body =
          match kind st with
          | Sla_lexer.Symbol Sla_lexer.L_brace -> parse_block st
          | Sla_lexer.Keyword "return" ->
              (* slabob R5-C: diverging arm body
                 ([_ => return None,], no semicolon) *)
              let sp = span st in
              advance st;
              let value =
                match kind st with
                | Sla_lexer.Symbol
                    (Sla_lexer.Comma | Sla_lexer.R_brace
                    | Sla_lexer.Semicolon) -> None
                | _ -> Some (parse_expr st)
              in
              ignore (accept_sym st Sla_lexer.Semicolon);
              { stmts = [ { sdesc = Return value; sspan = sp } ];
                tail = None }
          | Sla_lexer.Keyword ("break" | "continue") ->
              let sp = span st in
              let is_break = kind st = Sla_lexer.Keyword "break" in
              advance st;
              { stmts =
                  [ { sdesc = (if is_break then Break else Continue);
                      sspan = sp } ];
                tail = None }
          | _ ->
              (* slabob P0-B: Rust-style expression arm
                 ([Some(x) => x,]) as a tail-only block.
                 slabob R6: an assignment arm body
                 ([0 => o.json = true,],
                 [1 => (o.json, o.full) = (true, true),],
                 compound [+=] alike) is a statement, not an
                 expression: parse the place, then the assign
                 operator, mirroring [parse_block]. *)
              let e = parse_expr st in
              let assign_op =
                match kind st with
                | Sla_lexer.Symbol Sla_lexer.Equal -> Some None
                | Sla_lexer.Symbol Sla_lexer.Plus_equal ->
                    Some (Some Add)
                | Sla_lexer.Symbol Sla_lexer.Minus_equal ->
                    Some (Some Sub)
                | Sla_lexer.Symbol Sla_lexer.Asterisk_equal ->
                    Some (Some Mul)
                | Sla_lexer.Symbol Sla_lexer.Slash_equal ->
                    Some (Some Div)
                | Sla_lexer.Symbol Sla_lexer.Percent_equal ->
                    Some (Some Rem)
                | Sla_lexer.Symbol Sla_lexer.Pipe_equal ->
                    Some (Some Bit_or)
                | Sla_lexer.Symbol Sla_lexer.Ampersand_equal ->
                    Some (Some Bit_and)
                | Sla_lexer.Symbol Sla_lexer.Caret_equal ->
                    Some (Some Bit_xor)
                | Sla_lexer.Symbol Sla_lexer.Less_less_equal ->
                    Some (Some Shl)
                | Sla_lexer.Symbol Sla_lexer.Greater_greater_equal ->
                    Some (Some Shr)
                | _ -> None
              in
              (match assign_op with
               | None -> { stmts = []; tail = Some e }
               | Some op ->
                   (match e.edesc with
                    | Ident _ | Index _ | Field _ | Deref _ ->
                        advance st;
                        let value = parse_expr st in
                        (match op with
                         | Some _ ->
                             { stmts =
                                 [ { sdesc =
                                       Place_assign (e, op, value);
                                     sspan = e.espan } ];
                               tail = None }
                         | None ->
                             (* right-assoc chain [a = b = v] *)
                             let targets = ref [ e ] in
                             let value = ref value in
                             while
                               kind st
                               = Sla_lexer.Symbol Sla_lexer.Equal
                             do
                               (match (!value).edesc with
                                | Ident _ | Index _ | Field _
                                | Deref _ -> ()
                                | _ ->
                                    err st
                                      "assignment target must be \
                                       a variable, a field path, \
                                       or an array index");
                               targets := !value :: !targets;
                               advance st;
                               value := parse_expr st
                             done;
                             (match !targets with
                              | [ _ ] ->
                                  { stmts =
                                      [ { sdesc =
                                            Place_assign
                                              (e, op, !value);
                                          sspan = e.espan } ];
                                    tail = None }
                              | _ ->
                                  let tmp =
                                    Printf.sprintf "__chain%d"
                                      st.pos
                                  in
                                  let tmp_expr =
                                    { edesc = Ident tmp;
                                      espan = e.espan }
                                  in
                                  { stmts =
                                      { sdesc =
                                          Let (tmp, None, !value);
                                        sspan = e.espan }
                                      :: List.map
                                           (fun t ->
                                              { sdesc =
                                                  Place_assign
                                                    (t, None,
                                                     tmp_expr);
                                                sspan = t.espan })
                                           !targets;
                                    tail = None }))
                    | Array_lit targets when op = None ->
                        advance st;
                        let value = parse_expr st in
                        { stmts =
                            tuple_assign_stmts e.espan targets
                              value;
                          tail = None }
                    | _ ->
                        err st
                          "assignment target must be a variable, \
                           a field path, or an array index"))
        in
        arms := (pat, guard, body) :: !arms;
        ignore (accept_sym st Sla_lexer.Comma);
        loop ()
  in
  loop ();
  let arms = List.rev !arms in
  if List.for_all (fun (pat, _, _) -> ext_pat_is_plain pat) arms
  then
    (* plain enum arms keep the exact old surface, including
       the get/get_mut desugar and exhaustiveness checks *)
    let plain_arms =
      List.map
        (fun (pat, guard, body) ->
           match pat with
           | XEnum pat -> { pat; guard; body }
           | XBind "_" ->
               { pat = { pdesc = PWildcard; pspan = sp };
                 guard; body }
           | XOr _ ->
               (* or of plain enum patterns: split into arms,
                  guard duplicated per alt *)
               err st
                 "internal: plain or-pattern reached the plain \
                  match path"
           | _ ->
               err st
                 "internal: extended pattern reached the plain \
                  match path")
        arms
    in
    (match desugar_get_match sp scrut plain_arms with
     | Some e -> e
     | None -> { edesc = Match_expr (scrut, plain_arms); espan = sp })
  else
    desugar_ext_match sp scrut arms
      { edesc =
          Call
            ( "panic",
              [ { edesc = String_lit "non-exhaustive match";
                  espan = sp } ] );
        espan = sp }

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
    | Sla_lexer.Symbol Sla_lexer.Caret_equal -> Some (Some Bit_xor)
    | Sla_lexer.Symbol Sla_lexer.Less_less_equal -> Some (Some Shl)
    | Sla_lexer.Symbol Sla_lexer.Greater_greater_equal ->
        Some (Some Shr)
    | _ -> None
  in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | Sla_lexer.Eof -> err st "expected '}', found end of file"
    | Sla_lexer.Keyword "let"
      when (let tok i =
              st.toks.(min (st.pos + i) (Array.length st.toks - 1))
                .Sla_lexer.kind
            in
            let i = if tok 1 = Sla_lexer.Keyword "mut" then 2 else 1 in
            match tok i with
            | Sla_lexer.Ident _ ->
                let rec qualified j =
                  tok j = Sla_lexer.Symbol Sla_lexer.Double_colon
                  && (match tok (j + 1) with
                      | Sla_lexer.Ident _ ->
                          qualified (j + 2)
                          || (match tok (j + 2) with
                              | Sla_lexer.Symbol
                                  ( Sla_lexer.L_paren
                                  | Sla_lexer.L_brace
                                  | Sla_lexer.Equal ) -> true
                              | _ -> false)
                      | _ -> false)
                in
                qualified (i + 1)
            | _ -> false) ->
        (* slabob R6: [let E::V(a, b) = scrut else { diverge };]
           (cli.rt set_var): the rest of this block is the
           match arm body, so payload bindings scope over it
           exactly as written; the else block is the wildcard
           arm.  A rest tail becomes the match value (the
           enclosing block tail), a diverging else arm keeps
           the result type from the rest arm. *)
        let sp = span st in
        advance st;
        ignore (accept_kw st "mut");
        let pat = parse_pattern st in
        expect_sym st Sla_lexer.Equal "'=' in let-else pattern";
        let scrut = parse_expr st in
        expect_kw st "else";
        let else_block = parse_block st in
        ignore (accept_sym st Sla_lexer.Semicolon);
        let saved_stmts = !stmts in
        stmts := [];
        tail := None;
        loop ();
        let rest = { stmts = List.rev !stmts; tail = !tail } in
        let match_expr =
          { edesc =
              Match_expr
                ( scrut,
                  [ { pat; guard = None; body = rest };
                    { pat = { pdesc = PWildcard; pspan = sp };
                      guard = None; body = else_block } ] );
            espan = sp }
        in
        (match rest.tail with
         | Some _ ->
             stmts := saved_stmts;
             tail := Some match_expr
         | None ->
             stmts :=
               { sdesc = Expr_stmt match_expr; sspan = sp }
               :: saved_stmts;
             tail := None)
    | Sla_lexer.Keyword ("let" | "const") ->
        stmts := List.rev_append (parse_let st) !stmts; loop ()
    | Sla_lexer.Keyword "return" ->
        stmts := parse_return st :: !stmts; loop ()
    | Sla_lexer.Keyword "defer" ->
        let sp = span st in
        st.saw_defer <- true;
        advance st;
        let call = parse_expr st in
        (match call.edesc with
         | Call _ | Method_call _ | Assoc_call _ | Generic_call _ -> ()
         | _ -> err st "defer operand is not a call expression");
        expect_sym st Sla_lexer.Semicolon "';' after defer call";
        stmts := { sdesc = Defer call; sspan = sp } :: !stmts; loop ()
    | Sla_lexer.Keyword "using" ->
        let sp = span st in
        advance st;
        let prefix = parse_using_path st in
        ignore (accept_sym st Sla_lexer.Semicolon);
        stmts := { sdesc = Using_stmt prefix; sspan = sp } :: !stmts;
        loop ()
    | Sla_lexer.Symbol Sla_lexer.Hash when st.rattle_compat ->
        (* slabob R5-B: a statement attribute from a crate
           macro body (#[allow(unused_imports)] before a
           local [use] in bob's [cat!]/[words!]/[put!]):
           recorded and skipped; the following statement
           parses normally. *)
        advance st;
        ignore (accept_sym st Sla_lexer.Bang);
        expect_sym st Sla_lexer.L_bracket "'[' after '#'";
        let depth = ref 1 in
        while !depth > 0 do
          (match kind st with
           | Sla_lexer.Eof -> err st "unterminated statement attribute"
           | Sla_lexer.Symbol Sla_lexer.L_bracket -> incr depth
           | Sla_lexer.Symbol Sla_lexer.R_bracket -> decr depth
           | _ -> ());
          advance st
        done;
        loop ()
    | Sla_lexer.Ident "use" when st.rattle_compat ->
        (* slabob R5-B: a local [use] (trait-in-scope import
           in a macro body or function): recorded and
           skipped; whole-program resolution reads [use]
           lines from the token stream at file scope. *)
        let depth = ref 0 in
        let rec skip () =
          match kind st with
          | Sla_lexer.Eof -> err st "unterminated use statement"
          | Sla_lexer.Symbol Sla_lexer.Semicolon when !depth = 0 ->
              advance st
          | Sla_lexer.Symbol Sla_lexer.L_brace ->
              incr depth; advance st; skip ()
          | Sla_lexer.Symbol Sla_lexer.R_brace ->
              decr depth; advance st; skip ()
          | _ -> advance st; skip ()
        in
        skip ();
        loop ()
    | Sla_lexer.Keyword "select" ->
        stmts := parse_select st :: !stmts; loop ()
    | Sla_lexer.Keyword "while" ->
        st.loop_depth <- st.loop_depth + 1;
        let s = parse_while st in
        st.loop_depth <- st.loop_depth - 1;
        stmts := s :: !stmts; loop ()
    | Sla_lexer.Keyword "for" ->
        st.loop_depth <- st.loop_depth + 1;
        let s = parse_for st in
        st.loop_depth <- st.loop_depth - 1;
        stmts := s :: !stmts; loop ()
    | Sla_lexer.Keyword "break" ->
        let sp = span st in
        advance st;
        (* demo-98: [break 'label;] / [break 'label v;] /
           [break v;].  A label at this loop depth is a plain
           break; a label on an outer loop sets its break
           flag and breaks the innermost loop (the labeled
           loop checks the flag after each inner loop). *)
        let label =
          match kind st with
          | Sla_lexer.Ident name
            when st.rattle_compat && is_lifetime_name name ->
              advance st; Some name
          | _ -> None
        in
        let value =
          match kind st with
          | Sla_lexer.Symbol (Sla_lexer.Semicolon | Sla_lexer.R_brace) ->
              None
          | _ when st.rattle_compat -> Some (parse_expr st)
          | _ -> None
        in
        if kind st <> Sla_lexer.Symbol Sla_lexer.R_brace then
          expect_sym st Sla_lexer.Semicolon "';' after break";
        let assign name v =
          { sdesc =
              Place_assign
                ({ edesc = Ident name; espan = sp }, None, v);
            sspan = sp }
        in
        let int1 = { edesc = Int_lit ("1", None); espan = sp } in
        let brk = { sdesc = Break; sspan = sp } in
        let new_stmts =
          match label with
          | Some name -> (
              match
                List.find_opt (fun (n, _, _, _) -> n = name)
                  st.label_stack
              with
              | Some (_, depth, bflag, _) ->
                  let base =
                    if depth = st.loop_depth then [ brk ]
                    else [ assign bflag int1; brk ]
                  in
                  (match value with
                   | Some v -> (
                       match st.loop_val_stack with
                       | vname :: _ -> assign vname v :: base
                       | [] ->
                           err st
                             "break with a value outside a                               value loop")
                   | None -> base)
              | None ->
                  err st
                    (Printf.sprintf "unknown loop label %s" name))
          | None -> (
              match value with
              | Some v -> (
                  match st.loop_val_stack with
                  | vname :: _ -> [ assign vname v; brk ]
                  | [] ->
                      err st
                        "break with a value outside a value loop")
              | None -> [ brk ])
        in
        stmts := List.rev_append new_stmts !stmts; loop ()
    | Sla_lexer.Symbol Sla_lexer.At ->
        let sp = span st in
        advance st;
        (match kind st with
         | Sla_lexer.Ident "handle" ->
             advance st;
             let kinds =
               parse_attr_kinds st "handle"
                 [ "io"; "net"; "oom"; "parse"; "arith"; "unknown" ]
             in
             expect_sym st Sla_lexer.Semicolon "';' after @handle(...)";
             stmts := { sdesc = Handle_fails kinds; sspan = sp } :: !stmts;
             loop ()
         | Sla_lexer.Ident other ->
             err st
               (Printf.sprintf
                  "@%s is not a statement attribute (only \
                   @handle(...) discharges failure kinds)" other)
         | _ -> err st "expected @handle(...) statement")
    | Sla_lexer.Keyword "continue" ->
        let sp = span st in
        advance st;
        (* demo-98: [continue 'label;] (see break). *)
        let label =
          match kind st with
          | Sla_lexer.Ident name
            when st.rattle_compat && is_lifetime_name name ->
              advance st; Some name
          | _ -> None
        in
        if kind st <> Sla_lexer.Symbol Sla_lexer.R_brace then
          expect_sym st Sla_lexer.Semicolon "';' after continue";
        let new_stmts =
          match label with
          | Some name -> (
              match
                List.find_opt (fun (n, _, _, _) -> n = name)
                  st.label_stack
              with
              | Some (_, depth, _, cflag) ->
                  if depth = st.loop_depth then
                    [ { sdesc = Continue; sspan = sp } ]
                  else
                    [ { sdesc =
                          Place_assign
                            ( { edesc = Ident cflag; espan = sp },
                              None,
                              { edesc = Int_lit ("1", None);
                                espan = sp } );
                        sspan = sp };
                      { sdesc = Break; sspan = sp } ]
              | None ->
                  err st
                    (Printf.sprintf "unknown loop label %s" name))
          | None -> [ { sdesc = Continue; sspan = sp } ]
        in
        stmts := List.rev_append new_stmts !stmts; loop ()
    | Sla_lexer.Ident name
      when st.rattle_compat && is_lifetime_name name
           && st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
                .Sla_lexer.kind
              = Sla_lexer.Symbol Sla_lexer.Colon ->
        (* demo-98: labeled loop ['outer: for/while/loop].
           [break]/[continue] to the label from an inner loop
           set a flag and break the innermost loop; checks
           inserted after each inner loop (and recursively in
           nested blocks) continue/break this loop. *)
        let sp = span st in
        advance st; advance st;
        let bflag =
          Printf.sprintf "__sla_lbl_break_%d" sp.Sla_error.start
        in
        let cflag =
          Printf.sprintf "__sla_lbl_cont_%d" sp.Sla_error.start
        in
        st.label_stack <-
          (name, st.loop_depth + 1, bflag, cflag) :: st.label_stack;
        st.loop_depth <- st.loop_depth + 1;
        let loop_stmt =
          match kind st with
          | Sla_lexer.Keyword "while" -> parse_while st
          | Sla_lexer.Keyword "for" -> parse_for st
          | Sla_lexer.Ident "loop" ->
              advance st;
              let body = parse_block st in
              ignore (accept_sym st Sla_lexer.Semicolon);
              { sdesc =
                  While ({ edesc = Bool_lit true; espan = sp }, body);
                sspan = sp }
          | _ -> err st "a label must precede a loop"
        in
        st.loop_depth <- st.loop_depth - 1;
        st.label_stack <- List.tl st.label_stack;
        let ident n = { edesc = Ident n; espan = sp } in
        let int n =
          { edesc = Int_lit (string_of_int n, None); espan = sp }
        in
        let check_stmts =
          let if_stmt flag body =
            { sdesc =
                Expr_stmt
                  { edesc =
                      If_expr
                        ( { edesc = Binary (Eq, ident flag, int 1);
                            espan = sp },
                          body, None );
                    espan = sp };
              sspan = sp }
          in
          [ if_stmt cflag
              { stmts =
                  [ { sdesc =
                        Place_assign (ident cflag, None, int 0);
                      sspan = sp };
                    { sdesc = Continue; sspan = sp } ];
                tail = None };
            if_stmt bflag
              { stmts = [ { sdesc = Break; sspan = sp } ];
                tail = None } ]
        in
        let rec xform_block (b : block) : block =
          { b with stmts = List.concat_map xform_stmt b.stmts }
        and xform_stmt (stmt : stmt) : stmt list =
          match stmt.sdesc with
          | While (c, body) ->
              [ { stmt with
                  sdesc = While (c, xform_block body) } ]
              @ check_stmts
          | For (v, lo, hi, body) ->
              [ { stmt with
                  sdesc = For (v, lo, hi, xform_block body) } ]
              @ check_stmts
          | For_keys (v, recv, body) ->
              [ { stmt with
                  sdesc = For_keys (v, recv, xform_block body) } ]
              @ check_stmts
          | Block_stmt b ->
              [ { stmt with sdesc = Block_stmt (xform_block b) } ]
          | _ -> [ stmt ]
        in
        let loop_stmt =
          match loop_stmt.sdesc with
          | While (c, body) ->
              { loop_stmt with sdesc = While (c, xform_block body) }
          | For (v, lo, hi, body) ->
              { loop_stmt with
                sdesc = For (v, lo, hi, xform_block body) }
          | For_keys (v, recv, body) ->
              { loop_stmt with
                sdesc = For_keys (v, recv, xform_block body) }
          | _ -> loop_stmt
        in
        let flag_let n =
          { sdesc = Let (n, None, int 0); sspan = sp }
        in
        stmts :=
          { sdesc =
              Block_stmt
                { stmts =
                    [ flag_let bflag; flag_let cflag; loop_stmt ];
                  tail = None };
            sspan = sp }
          :: !stmts;
        loop ()
    | Sla_lexer.Ident "loop"
      when st.toks.(min (st.pos + 1) (Array.length st.toks - 1)).Sla_lexer.kind
           = Sla_lexer.Symbol Sla_lexer.L_brace ->
        (* slabob P0-H: [loop { ... }] is [while true { ... }]. *)
        let sp = span st in
        advance st;
        st.loop_depth <- st.loop_depth + 1;
        let body = parse_block st in
        st.loop_depth <- st.loop_depth - 1;
        ignore (accept_sym st Sla_lexer.Semicolon);
        stmts :=
          { sdesc =
              While ({ edesc = Bool_lit true; espan = sp }, body);
            sspan = sp }
          :: !stmts;
        loop ()
    | Sla_lexer.Ident "arena"
      when st.toks.(min (st.pos + 1) (Array.length st.toks - 1)).Sla_lexer.kind
           = Sla_lexer.Symbol Sla_lexer.L_brace ->
        let sp = span st in
        advance st;
        let b = parse_block st in
        ignore (accept_sym st Sla_lexer.Semicolon);
        stmts := { sdesc = Arena_block b; sspan = sp } :: !stmts;
        loop ()
    | Sla_lexer.Ident "do"
      when st.toks.(min (st.pos + 1) (Array.length st.toks - 1)).Sla_lexer.kind
           = Sla_lexer.Symbol Sla_lexer.L_brace ->
        unsupported st "do-while loops"
    | Sla_lexer.Symbol Sla_lexer.L_brace ->
        let sp = span st in
        let b = parse_block st in
        stmts := { sdesc = Block_stmt b; sspan = sp } :: !stmts;
        loop ()
    | Sla_lexer.Keyword ("if" | "match" | "switch") ->
        (* slabob P0-C: a block-like expression statement
           ([if ... { ... }] with no else) followed by a
           deref assignment ([*at = ...], the kernel meets
           shape) must not swallow the [*] as multiplication.
           Parse the block-like head alone; only when a real
           binary operator follows (not [*]/[&], which start
           the next statement) reparse as a full expression. *)
        let save = st.pos in
        let e =
          match kind st with
          | Sla_lexer.Keyword "if" -> parse_if st
          | Sla_lexer.Keyword "match" -> parse_match st
          | _ -> parse_switch st
        in
        (match kind st with
         | Sla_lexer.Symbol
             ( Sla_lexer.Plus | Sla_lexer.Minus | Sla_lexer.Slash
             | Sla_lexer.Percent | Sla_lexer.Equal_equal
             | Sla_lexer.Bang_equal | Sla_lexer.Less_than
             | Sla_lexer.Greater_than | Sla_lexer.Less_equal
             | Sla_lexer.Greater_equal | Sla_lexer.Pipe
             | Sla_lexer.Caret | Sla_lexer.Less_less
             | Sla_lexer.Greater_greater | Sla_lexer.Amp_amp
             | Sla_lexer.Pipe_pipe | Sla_lexer.Question_question
             | Sla_lexer.Dot ) ->
             st.pos <- save;
             let e = parse_expr st in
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
                         (Sla_lexer.describe (cur st))))
         | Sla_lexer.Symbol Sla_lexer.R_brace ->
             tail := Some e; advance st
         | _ ->
             ignore (accept_sym st Sla_lexer.Semicolon);
             stmts := { sdesc = Expr_stmt e; sspan = e.espan } :: !stmts;
             loop ())
    | _ ->
        let e = parse_expr st in
        (match (kind st, desugar_vec_stmt e) with
         | Sla_lexer.Symbol Sla_lexer.Semicolon, Some stmts' ->
             advance st;
             stmts := List.rev_append stmts' !stmts;
             loop ()
         | _ ->
        (match kind st with
         | Sla_lexer.Symbol Sla_lexer.Question_question_equal ->
             (* [place ??= rhs] (2026-12-24): logical nullish
                assignment over an [Option] place; chained
                [a ??= b ??= c] is not in the subset and the
                second [??=] fails the [';'] expectation
                loudly. *)
             (match e.edesc with
              | Ident _ | Index _ | Field _ | Deref _ ->
                  advance st;
                  let value = parse_expr st in
                  expect_semi_or_brace st;
                  stmts :=
                    { sdesc = Nullish_assign (e, value);
                      sspan = e.espan } :: !stmts;
                  loop ()
              | _ ->
                  err st
                    "??= target must be a variable, a field \
                     path, or an array index holding an Option \
                     (an optional chain is not assignable)")
         | _ ->
        (match assign_op_of (kind st) with
         | Some op ->
             (match e.edesc with
              | Ident _ | Index _ | Field _ | Deref _ ->
                  advance st;
                  let value = parse_expr st in
                  (match op with
                   | Some _ ->
                       expect_semi_or_brace st;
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
                       expect_semi_or_brace st;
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
              | Array_lit targets when op = None ->
                  (* slabob R5-C tuple/array assignment *)
                  advance st;
                  let value = parse_expr st in
                  expect_semi_or_brace st;
                  stmts :=
                    List.rev_append
                      (tuple_assign_stmts e.espan targets value)
                      !stmts;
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
                     | If_expr _ | Match_expr _ | Switch_expr _ | Unsafe_expr _ ->
                         stmts :=
                           { sdesc = Expr_stmt e; sspan = e.espan } :: !stmts;
                         loop ()
                     | _ ->
                         err st
                           (Printf.sprintf
                              "expected ';' or '}', found %s"
                              (Sla_lexer.describe (cur st))))))))
  in
  loop ();
  { stmts = List.rev !stmts; tail = !tail }

and parse_select st =
  let sp = span st in
  expect_kw st "select";
  expect_sym st Sla_lexer.L_brace "'{' after select";
  let arms = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | Sla_lexer.Eof -> err st "expected '}' after select arms"
    | Sla_lexer.Ident "default" ->
        advance st;
        let body = parse_block st in
        arms := { skind = Sel_default; selbody = body } :: !arms;
        loop ()
    | Sla_lexer.Ident "timeout" ->
        advance st;
        expect_sym st Sla_lexer.L_paren "'(' after timeout";
        let ns = parse_expr st in
        expect_sym st Sla_lexer.R_paren "')' after timeout budget";
        let body = parse_block st in
        arms := { skind = Sel_timeout ns; selbody = body } :: !arms;
        loop ()
    | Sla_lexer.Ident "case" ->
        advance st;
        let skind =
          match kind st with
          | Sla_lexer.Keyword "let" ->
              advance st;
              let names =
                match kind st with
                | Sla_lexer.Symbol Sla_lexer.L_paren ->
                    advance st;
                    let rec binders acc =
                      let name =
                        match kind st with
                        | Sla_lexer.Ident "_" -> advance st; "_"
                        | _ ->
                            expect_ident st "a select recv binder name"
                      in
                      if accept_sym st Sla_lexer.Comma then
                        binders (name :: acc)
                      else List.rev (name :: acc)
                    in
                    let ns = binders [] in
                    expect_sym st Sla_lexer.R_paren
                      "')' after select recv binders";
                    ns
                | _ -> [ expect_ident st "a select recv binder name" ]
              in
              if List.length names > 2 then
                err st
                  "select recv case takes one or two binders \
                   (case let v = ch.recv() / case let (v, \
                   closed) = ch.recv())";
              expect_sym st Sla_lexer.Equal "'=' in select recv case";
              let e = parse_expr st in
              (match e.edesc with
               | Method_call (ch, "recv", []) -> Sel_recv (ch, names)
               | _ ->
                   err st
                     "select recv case must be \
                      case let v = ch.recv()")
          | _ ->
              let e = parse_expr st in
              (match e.edesc with
               | Method_call (ch, "send", [ v ]) -> Sel_send (ch, v)
               | _ ->
                   err st
                     "select case must be case let v = \
                      ch.recv() or case ch.send(value)")
        in
        let body = parse_block st in
        arms := { skind; selbody = body } :: !arms;
        loop ()
    | _ ->
        err st
          (Printf.sprintf
             "expected a select arm (case / default / \
              timeout), found %s"
             (Sla_lexer.describe (cur st)))
  in
  loop ();
  if !arms = [] then err st "select with no arms";
  { sdesc = Select_stmt (List.rev !arms); sspan = sp }

and parse_let st =
  let sp = span st in
  let is_const_kw = accept_kw st "const" in
  if not is_const_kw then expect_kw st "let";
  let is_mut = (not is_const_kw) && accept_kw st "mut" in
  let immutable = is_const_kw || (st.rattle_compat && not is_mut) in
  match kind st with
  | Sla_lexer.Symbol
      (Sla_lexer.L_paren | Sla_lexer.L_bracket | Sla_lexer.Ampersand) ->
      let is_array_binder =
        kind st = Sla_lexer.Symbol Sla_lexer.L_bracket
      in
      let binder = parse_binder st in
      (match binder with
       | BTuple bs when List.length bs >= 1 -> ()
       | _ ->
           err st
             "destructuring let takes at least one binder in \
              the sla subset (let (a, b) = expr / let [a, b] \
              = expr)");
      let ann =
        if accept_sym st Sla_lexer.Colon then Some (parse_ty st)
        else None
      in
      expect_sym st Sla_lexer.Equal "'='";
      let value = parse_expr st in
      (* slabob R6: [let [pose, wind] = items(...) else
         { break };] (lang.rt): an array binder matches a
         slice/Vec of exactly the binder length, guarded
         before destructuring; a tuple binder always
         matches, so its else block is unreachable but
         parsed (it must still diverge in Rattle). *)
      let else_block =
        if accept_kw st "else" then Some (parse_block st)
        else None
      in
      ignore (accept_sym st Sla_lexer.Semicolon);
      (match (ann, else_block) with
       | None, None -> destructure_stmts sp ~immutable binder value
       | _, Some else_block ->
           let tmp =
             Printf.sprintf "__sla_letelse%d" sp.Sla_error.start
           in
           let tmp_expr = { edesc = Ident tmp; espan = sp } in
           let guard =
             if is_array_binder then
               let n =
                 match binder with
                 | BTuple bs -> List.length bs
                 | BName _ -> 0
               in
               [ { sdesc =
                     Expr_stmt
                       { edesc =
                           If_expr
                             ( { edesc =
                                   Binary
                                     ( Ne,
                                       { edesc =
                                           Method_call
                                             (tmp_expr, "len", []);
                                         espan = sp },
                                       { edesc =
                                           Int_lit
                                             (string_of_int n, None);
                                         espan = sp } );
                                 espan = sp },
                               else_block, None );
                         espan = sp };
                   sspan = sp } ]
             else []
           in
           { sdesc = Let (tmp, ann, value); sspan = sp }
           :: guard
           @ destructure_stmts sp ~immutable binder tmp_expr
       | Some ty, None ->
           (* Annotate through a synthetic let so a tuple
              literal converts to the pair struct type. *)
           let tmp =
             Printf.sprintf "__sla_destr%d_ann" sp.Sla_error.start
           in
           { sdesc = Let (tmp, Some ty, value); sspan = sp }
           :: destructure_stmts sp ~immutable binder
                { edesc = Ident tmp; espan = sp })

  | Sla_lexer.Ident name
    when st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
           .Sla_lexer.kind
         = Sla_lexer.Symbol Sla_lexer.L_brace
         && (Hashtbl.mem st.struct_names name
             || (String.length name > 0
                 && name.[0] >= 'A' && name.[0] <= 'Z')) ->
      (* slabob R6: struct destructuring let
         ([let Wide { b, kid } = &w;], render.rt): bind the
         value once, then one let per field (shorthand,
         [field: binder], [..] rest ignored).  A refutable
         else is not modelled for a plain struct pattern
         (it always matches). *)
      advance st;
      expect_sym st Sla_lexer.L_brace "'{' in struct pattern";
      let fields = ref [] in
      let rec loop () =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
        | Sla_lexer.Symbol Sla_lexer.Range ->
            advance st;
            ignore (accept_sym st Sla_lexer.Comma);
            loop ()
        | _ ->
            ignore (accept_kw st "mut");
            (* demo-87: shorthand [ref x] field binder *)
            if st.rattle_compat
               && (match kind st with
                   | Sla_lexer.Ident "ref" -> advance st; true
                   | _ -> false)
            then ignore (accept_kw st "mut");
            let field = expect_ident st "a struct pattern field" in
            let binder =
              if accept_sym st Sla_lexer.Colon then parse_binder st
              else BName (field, false)
            in
            fields := (field, binder) :: !fields;
            ignore (accept_sym st Sla_lexer.Comma);
            loop ()
      in
      loop ();
      expect_sym st Sla_lexer.Equal "'=' in struct destructuring let";
      let value = parse_expr st in
      (match kind st with
       | Sla_lexer.Keyword "else" ->
           unsupported st "let-else struct destructuring"
       | _ -> ());
      expect_sym st Sla_lexer.Semicolon "';'";
      let tmp =
        Printf.sprintf "__sla_structdestr%d" sp.Sla_error.start
      in
      let tmp_expr = { edesc = Ident tmp; espan = sp } in
      { sdesc = Let (tmp, None, value); sspan = sp }
      :: List.concat_map
           (fun (field, binder) ->
              destructure_stmts sp ~immutable binder
                { edesc = Field (tmp_expr, field); espan = sp })
           (List.rev !fields)
  | Sla_lexer.Ident (("Some" | "Ok") as ctor)
    when st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
           .Sla_lexer.kind
         = Sla_lexer.Symbol Sla_lexer.L_paren ->
      (* slabob P0-C: [let Some(x) = expr else { diverge };]
         desugars to a guard plus an unwrap binding; the
         [get]/[get_mut] scrutinee form guards on the index
         and binds the element borrow directly, like the
         match desugar.  A non-diverging else block stays
         loud (it would fall through to the unwrap). *)
      advance st;
      expect_sym st Sla_lexer.L_paren "'('";
      let binder = parse_binder st in
      expect_sym st Sla_lexer.R_paren "')'";
      expect_sym st Sla_lexer.Equal "'='";
      let value = parse_expr st in
      (match kind st with
       | Sla_lexer.Keyword "else" -> advance st
       | _ ->
           err st
             "let-pattern needs an else block in the sla \
              subset (let Some(x) = expr else { return };)");
      let else_block = parse_block st in
      ignore (accept_sym st Sla_lexer.Semicolon);
      let diverges =
        List.exists
          (fun (stmt : stmt) ->
             match stmt.sdesc with
             | Return _ | Break | Continue -> true
             | _ -> false)
          else_block.stmts
      in
      if not diverges then
        unsupported st
          "let-else with a non-diverging else block (the else \
           block must return/break/continue)";
      let ident name = { edesc = Ident name; espan = sp } in
      let guard_stmt cond =
        { sdesc =
            Expr_stmt
              { edesc = If_expr (cond, else_block, None);
                espan = sp };
          sspan = sp }
      in
      (match value.edesc with
       | Method_call (recv, ("get" | "get_mut" as mname), [ idx ])
         when ctor = "Some"
              && (match recv.edesc with
                  | Ident _ | Field _ | Index _ -> true
                  | _ -> false) ->
           let iname =
             Printf.sprintf "__sla_get_idx%d" sp.Sla_error.start
           in
           let elem =
             { edesc = Index (recv, ident iname); espan = sp }
           in
           let borrow =
             if mname = "get_mut" then
               { edesc = Ref_mut elem; espan = sp }
             else { edesc = Ref elem; espan = sp }
           in
           let cond =
             { edesc =
                 Binary
                   ( Ge, ident iname,
                     { edesc = Method_call (recv, "len", []);
                       espan = sp } );
               espan = sp }
           in
           { sdesc = Let (iname, None, idx); sspan = sp }
           :: guard_stmt cond
           :: destructure_stmts sp ~immutable binder borrow
       | _ ->
           let tmp =
             Printf.sprintf "__sla_letelse%d" sp.Sla_error.start
           in
           let check = if ctor = "Some" then "is_none" else "is_err" in
           let cond =
             { edesc = Method_call (ident tmp, check, []);
               espan = sp }
           in
           let unwrap =
             { edesc = Method_call (ident tmp, "unwrap", []);
               espan = sp }
           in
           { sdesc = Let (tmp, None, value); sspan = sp }
           :: guard_stmt cond
           :: destructure_stmts sp ~immutable binder unwrap)
  | _ ->
      let name = expect_name st "a variable name" in
      let ann =
        if accept_sym st Sla_lexer.Colon then Some (parse_ty st) else None
      in
      if accept_sym st Sla_lexer.Semicolon then begin
        (* slabob R5-C: uninitialized [let x;] / [let mut x: T;]
           (blend.rt [let cut;] assigned in one branch).
           Scalar/string/Vec annotations zero-initialize;
           the binding stays mutable so the later assignment
           lands (definite-assignment is not checked: reading
           before assignment reads the zero value, recorded
           lossy).  An unannotated or aggregate-annotated
           declaration gets an i64 zero placeholder, so a
           later aggregate assignment fails loudly on the
           type mismatch instead of silently mapping. *)
        if is_const_kw then
          err st "const declaration needs an initializer";
        let zero =
          match ann with
          | Some (Prim Sa_types.I1) ->
              { edesc = Bool_lit false; espan = sp }
          | Some (Prim (Sa_types.F32 | Sa_types.F64)) ->
              { edesc = Float_lit (0.0, None); espan = sp }
          | Some (Prim Sa_types.Ptr) ->
              { edesc = String_lit ""; espan = sp }
          | Some (Vec_ty _) ->
              { edesc = Assoc_call ("Vec", "new", []); espan = sp }
          | None ->
              (* slabob r8a: unannotated uninitialized let
                 ([let mut ls;] in lang.rt sketch) takes its
                 type from later assignments in mono *)
              { edesc = Call ("__sla_uninit", []); espan = sp }
          | _ -> { edesc = Int_lit ("0", None); espan = sp }
        in
        [ { sdesc = Let (name, ann, zero); sspan = sp } ]
      end else begin
        expect_sym st Sla_lexer.Equal "'='";
        let value = parse_expr st in
        (match kind st with
         | Sla_lexer.Keyword "else" ->
             unsupported st "let-else without a pattern"
         | _ -> ());
        expect_sym st Sla_lexer.Semicolon "';'";
        let value =
          if is_const_kw && st.rattle_compat then begin
            (* Slabob R6: a local [const] is evaluated now
               (bob's [t!]/[w!]/[m!]/[k!] macro bodies) and
               materialised as a literal, so the runtime
               binding carries the packed bytes/word/message
               index and later array lengths ([[u8; S.1]])
               resolve against the registered value.  A value
               that mentions a known const fn must evaluate:
               falling back to a runtime call would silently
               change the constant's meaning.  Other values
               keep the ordinary runtime form. *)
            match try_const_eval st ann value with
            | Some v ->
                st.const_locals <- (name, v) :: st.const_locals;
                Sla_const_eval.expr_of_value ?ty:ann sp v
            | None ->
                if Sla_const_eval.mentions_const_fn st.const_env value
                then
                  err st
                    (Printf.sprintf
                       "const '%s' calls a const fn but is not \
                        const-evaluable in the slabob subset"
                       name)
                else value
          end else value
        in
        [ { sdesc =
              (if immutable then Let_const (name, ann, value)
               else Let (name, ann, value));
            sspan = sp } ]
      end

and parse_return st =
  let sp = span st in
  expect_kw st "return";
  let value =
    match kind st with
    | Sla_lexer.Symbol
        (Sla_lexer.Semicolon | Sla_lexer.R_brace) -> None
    | _ -> Some (parse_expr st)
  in
  (* slabob R5-D: [{ return 2 }] block-tail return, the
     let-else else-block shape. *)
  expect_semi_or_brace st;
  { sdesc = Return value; sspan = sp }

and parse_while st =
  let sp = span st in
  expect_kw st "while";
  match kind st with
  | Sla_lexer.Keyword "let" ->
      (* BE async: [while let Some(x) = expr { body }] (the
         original future-queue shape) desugars at parse time
         to a match loop, so lowering/defcache/the async
         transform see only While/Match/Break:
           while true {
             match expr {
               Some(x) => { body },
               None => { break }
             };
           }
         [continue]/[return]/defer inside [body] keep their
         loop meaning (the match is not a loop; defer chains
         reset at the loop body as for a plain while).  Only
         the [Some(name)] pattern is in the subset. *)
      advance st;
      if
        st.rattle_compat
        && (let tok i =
           st.toks.(min (st.pos + i) (Array.length st.toks - 1))
             .Sla_lexer.kind
         in
         match (tok 0, tok 1, tok 2, tok 3) with
         | Sla_lexer.Ident "Some", Sla_lexer.Symbol Sla_lexer.L_paren,
           Sla_lexer.Ident _, Sla_lexer.Symbol Sla_lexer.Double_colon ->
             true
         | Sla_lexer.Ident "Some", _, _, _ -> false
         | _ -> true)
      then begin
        (* slabob R6: [while let Some(Stmt::Assign(n, e, _)) =
           prog.get(i)] (lang.rt) and other extended
           patterns desugar like match, with [break] as the
           non-matching edge. *)
        let xpat = parse_ext_pat st in
        expect_sym st Sla_lexer.Equal "'=' in while-let";
        let scrut = parse_expr st in
        let body = parse_block st in
        ignore (accept_sym st Sla_lexer.Semicolon);
        let fallback =
          { edesc =
              If_expr
                ( { edesc = Bool_lit true; espan = sp },
                  { stmts = [ { sdesc = Break; sspan = sp } ];
                    tail = None },
                  Some
                    { stmts = [];
                      tail =
                        Some
                          { edesc =
                              Call
                                ( "panic",
                                  [ { edesc =
                                        String_lit
                                          "unreachable while-let \
                                           wrapper";
                                      espan = sp } ] );
                            espan = sp } } );
            espan = sp }
        in
        let match_expr =
          desugar_ext_match sp scrut [ (xpat, None, body) ] fallback
        in
        { sdesc =
            While
              ( { edesc = Bool_lit true; espan = sp },
                { stmts =
                    [ { sdesc = Expr_stmt match_expr; sspan = sp } ];
                  tail = None } );
          sspan = sp }
      end else begin
      (match kind st with
       | Sla_lexer.Ident "Some" -> ()
       | _ ->
           err st
             "while-let pattern is not in the sla subset \
              (only while let Some(name) = expr)");
      advance st;
      expect_sym st Sla_lexer.L_paren "'(' after Some";
      (* slabob R6: [while let Some((id, mut ps)) = work.pop()]
         (csg.rt): a tuple/array binder destructures the
         payload at the top of the arm body. *)
      let binder = parse_binder st in
      expect_sym st Sla_lexer.R_paren "')' after while-let binder";
      let (pat, pre_stmts) =
        match binder with
        | BName (name, _) ->
            ( { pdesc = PSome [ name ]; pspan = sp }, [] )
        | BTuple _ ->
            let tmp =
              Printf.sprintf "__sla_whilelet%d" sp.Sla_error.start
            in
            ( { pdesc = PSome [ tmp ]; pspan = sp },
              destructure_stmts sp ~immutable:false binder
                { edesc = Ident tmp; espan = sp } )
      in
      expect_sym st Sla_lexer.Equal "'='";
      let scrut = parse_expr st in
      let body = parse_block st in
      let body =
        { stmts = pre_stmts @ body.stmts; tail = body.tail }
      in
      ignore (accept_sym st Sla_lexer.Semicolon);
      let break_block =
        { stmts = [ { sdesc = Break; sspan = sp } ]; tail = None }
      in
      let arms =
        [ { pat; guard = None; body };
          { pat = { pdesc = PNone; pspan = sp };
            guard = None; body = break_block } ]
      in
      let match_expr =
        match desugar_get_match sp scrut arms with
        | Some e -> e
        | None -> { edesc = Match_expr (scrut, arms); espan = sp }
      in
      { sdesc =
          While
            ( { edesc = Bool_lit true; espan = sp },
              { stmts = [ { sdesc = Expr_stmt match_expr; sspan = sp } ];
                tail = None } );
        sspan = sp }
      end
  | _ ->
      let cond = parse_expr st in
      let body = parse_block st in
      ignore (accept_sym st Sla_lexer.Semicolon);
      { sdesc = While (cond, body); sspan = sp }

and parse_for st =
  let sp = span st in
  expect_kw st "for";
  let binder = parse_binder st in
  expect_kw st "in";
  (* slabob R6: parse the iterable with range expressions
     enabled so [(i..j).rev()] (csg.rt) and plain [i..j]
     both arrive as the [__sla_range] placeholder node,
     handled below; collection iterables carry no range. *)
  let lo = parse_expr st in
  let plain_name () =
    match binder with
    | BName (name, _) -> name
    | BTuple _ ->
        err st
          "tuple binder in a range/key for loop is not in the \
           sla subset (tuple binders iterate collections)"
  in
  match lo.edesc with
  | Call ("__sla_range", [ rlo; rhi ]) ->
      let body = parse_block st in
      ignore (accept_sym st Sla_lexer.Semicolon);
      { sdesc = For (plain_name (), rlo, rhi, body); sspan = sp }
  | Method_call
      ({ edesc = Call ("__sla_range", [ rlo; rhi ]); _ }, "rev", []) ->
      (* slabob R6: descending [(lo..hi).rev()]: decrement
         at the top of a while loop, so [continue] still
         steps and [break] exits, matching the iterator. *)
      let body = parse_block st in
      ignore (accept_sym st Sla_lexer.Semicolon);
      let name = plain_name () in
      let ctr = Printf.sprintf "__for_rev_%d" sp.Sla_error.start in
      let ident n = { edesc = Ident n; espan = sp } in
      let int n = { edesc = Int_lit (string_of_int n, None); espan = sp } in
      let stmt sdesc = { sdesc; sspan = sp } in
      { sdesc =
          Block_stmt
            { stmts =
                [ stmt (Let (ctr, None, rhi));
                  stmt
                    (While
                       ( { edesc = Binary (Gt, ident ctr, rlo);
                           espan = sp },
                         { stmts =
                             stmt
                               (Place_assign
                                  ( ident ctr, None,
                                    { edesc =
                                        Binary (Sub, ident ctr, int 1);
                                      espan = sp } ))
                             :: stmt (Let (name, None, ident ctr))
                             :: body.stmts;
                           tail = body.tail } )) ];
              tail = None };
        sspan = sp }
  | _ -> (
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Range ->
      advance st;
      let inclusive =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.Equal ->
            if not st.rattle_compat then
              unsupported st "inclusive ranges (..=)";
            advance st; true
        | _ -> false
      in
      let hi = parse_expr st in
      let hi =
        if inclusive then
          { edesc =
              Binary (Add, hi,
                      { edesc = Int_lit ("1", None); espan = sp });
            espan = sp }
        else hi
      in
      let body = parse_block st in
      ignore (accept_sym st Sla_lexer.Semicolon);
      { sdesc = For (plain_name (), lo, hi, body); sspan = sp }
  | _ ->
      (* Key iteration over a map/set: [for k in m.keys()] and
         [for k in keys(m)] (an optional [&] borrow marker on
         either spelling is accepted and dropped; the loop
         snapshots the collection at entry, so no borrow is
         held across the body). *)
      let rec keys_receiver (e : expr) =
        match e.edesc with
        | Method_call (recv, "keys", []) -> Some recv
        | Method_call (_, "keys", _) ->
            err st "keys() takes no arguments in a for-keys loop"
        | Call ("keys", [ recv ]) -> Some recv
        | Call ("keys", _) ->
            err st "keys(...) takes exactly one map/set argument"
        | Borrow inner | Ref inner | Ref_mut inner -> keys_receiver inner
        | Method_call (_, "values", []) | Call ("values", [ _ ]) ->
            (* slabob R6: [self.values(k, 3)] (read.rt) is an
               ordinary method returning a collection, not
               map [values()] iteration. *)
            unsupported st
              "for over values (only key iteration 'for k in \
               m.keys()' / 'for k in keys(m)')"
        | _ -> None
      in
      (match keys_receiver lo with
       | Some recv ->
           let body = parse_block st in
           ignore (accept_sym st Sla_lexer.Semicolon);
           { sdesc = For_keys (plain_name (), recv, body); sspan = sp }
       | None ->
      (* slabob P0-C collection iteration, desugared to the
         range loop [for __for_idx in 0..coll.len() { ... }]
         so break/continue and place-merge handling are the
         range loop's own; the length is read once at entry,
         elements are read live each iteration, and the
         collection is not consumed.  Forms:
           for x in coll / &coll / coll.iter()   (value copy)
           for x in &mut coll / coll.iter_mut()  (&mut elem:
             [let x = &mut coll[idx]], writes land in coll)
           for (i, x) in coll.iter().enumerate() (i = index)
           for (a, b) in coll                    (elem tuple/
             array destructured per iteration)
         A place collection is indexed in place; any other
         collection expression is bound once first. *)
      let body = parse_block st in
      ignore (accept_sym st Sla_lexer.Semicolon);
      (* slabob r9c2: [for ch in coll.chunks(n)] (bob
         export.rt:1840, mesh.rt:1330, ops.rt:713/1806)
         desugars to the index loop over ceil(len/n) chunk
         slices; the last chunk is short.  [n = 0] divides
         by zero in the bound, trapping like Rust's panic.
         RattleDemos 77: the whole family rides the same
         loop -- [chunks_exact] drops the short tail
         (bound len/n), the [_mut] forms bind each chunk
         through the [span_mut] element-range place borrow
         (bob draw.rt:893 [chunks_exact_mut(64)
         .enumerate()]), and a trailing [.enumerate()]
         binds [(index, chunk)].  No [&mut] value is
         stored or returned: the chunk binder is the
         let-bound mutable slice view, exactly the
         [span_mut] downgrade surface. *)
      let (chunk_enumerate, chunk_head) =
        match lo.edesc with
        | Method_call (inner, "enumerate", []) -> (true, inner)
        | _ -> (false, lo)
      in
      let chunks =
        match chunk_head.edesc with
        | Method_call
            ( coll,
              (("chunks" | "chunks_exact" | "chunks_mut"
               | "chunks_exact_mut") as mname),
              [ n ] ) ->
            Some (coll, n, mname)
        | _ -> None
      in
      match chunks with
      | Some (coll, n, mname) ->
          let exact =
            mname = "chunks_exact" || mname = "chunks_exact_mut"
          in
          let mut_chunk =
            mname = "chunks_mut" || mname = "chunks_exact_mut"
          in
          let idx = Printf.sprintf "__for_idx_%d" sp.start in
          let nname = Printf.sprintf "__for_chunk_n_%d" sp.start in
          let ident nm = { edesc = Ident nm; espan = sp } in
          let int v =
            { edesc = Int_lit (string_of_int v, None); espan = sp }
          in
          let bin op a b = { edesc = Binary (op, a, b); espan = sp } in
          let (pre, coll_expr) =
            match coll.edesc with
            | Ident _ | Field _ | Index _ | Deref _ -> ([], coll)
            | _ ->
                let cname =
                  Printf.sprintf "__for_coll_%d" sp.start
                in
                ( [ { sdesc = Let (cname, None, coll); sspan = sp } ],
                  ident cname )
          in
          let len_e =
            { edesc = Method_call (coll_expr, "len", []);
              espan = sp }
          in
          let lo_e = bin Mul (ident idx) (ident nname) in
          let hi_raw =
            bin Mul (bin Add (ident idx) (int 1)) (ident nname)
          in
          let hi_e =
            if exact then hi_raw
            else
              { edesc =
                  If_expr
                    ( bin Lt hi_raw len_e,
                      { stmts = []; tail = Some hi_raw },
                      Some { stmts = []; tail = Some len_e } );
                espan = sp }
          in
          let chunk_e =
            if mut_chunk then
              { edesc =
                  Method_call
                    (coll_expr, "span_mut", [ lo_e; hi_e ]);
                espan = sp }
            else
              { edesc =
                  Call ("__str_slice", [ coll_expr; lo_e; hi_e ]);
                espan = sp }
          in
          let bound =
            if exact then bin Div len_e (ident nname)
            else
              bin Div
                (bin Sub (bin Add len_e (ident nname)) (int 1))
                (ident nname)
          in
          let bind_value =
            if chunk_enumerate then
              { edesc = Array_lit [ ident idx; chunk_e ];
                espan = sp }
            else chunk_e
          in
          let loop_stmt =
            { sdesc =
                For
                  ( idx,
                    int 0,
                    bound,
                    { stmts =
                        destructure_stmts sp ~immutable:false
                          binder bind_value
                        @ body.stmts;
                      tail = body.tail } );
              sspan = sp }
          in
          { sdesc =
              Block_stmt
                { stmts =
                    pre
                    @ [ { sdesc = Let (nname, None, n);
                          sspan = sp };
                        loop_stmt ];
                  tail = None };
            sspan = sp }
      | None ->
      let (enumerate, lo) =
        match lo.edesc with
        | Method_call (inner, "enumerate", []) -> (true, inner)
        | _ -> (false, lo)
      in
      (* slabob r9n: track whether the binder is a borrow
         ([for m in &coll] / [coll.iter()]) or owned
         ([for m in coll] / [into_iter()]): a borrowed
         binder binds [&elem] so it aliases the element
         (pushing it into a [Vec<&T>] stores the element
         address, not a per-iteration copy home). *)
      let rec unwrap mut_elem borrowed e =
        match e.edesc with
        | Ref inner -> unwrap mut_elem true inner
        | Ref_mut inner -> unwrap true true inner
        | Method_call (recv, "iter", []) ->
            unwrap mut_elem true recv
        | Method_call (recv, "into_iter", []) ->
            unwrap mut_elem borrowed recv
        | Method_call (recv, "iter_mut", []) ->
            unwrap true true recv
        | _ -> (mut_elem, borrowed, e)
      in
      (* slabob r8a: [for v in coll.iter().rev()] indexes
         from the end; the binder is [&elem] as written *)
      let (rev_iter, lo) =
        match lo.edesc with
        | Method_call (inner, "rev", []) -> (true, inner)
        | _ -> (false, lo)
      in
      (* slabob r9b: adaptor combinations in the for head
         ([iter_mut().skip(1)], [zip(..).take(n)],
         [chain(..).enumerate()], [filter(..)],
         [step_by(3)], range adaptors) desugar to the same
         index loop over the bound iterator value: the
         lowering's iterator [len]/index read the descriptor
         window (skip/take/rev/step_by) or the materialised
         sequence (enumerate/zip/chain/filter/map), and an
         [iter_mut] spine yields [&mut elem] writing through
         the slot.  A materialising adaptor on an [iter_mut]
         spine copies the elements, so writes do not land in
         the source: warned with file:line. *)
      let adaptors =
        [ "skip"; "take"; "step_by"; "chain"; "filter"; "map";
          "enumerate"; "zip"; "copied"; "cloned"; "rev" ]
      in
      let rec spine_mut e =
        match e.edesc with
        | Method_call (_, "iter_mut", []) -> true
        | Method_call (recv, m, _) when List.mem m adaptors ->
            spine_mut recv
        | Ref_mut _ -> true
        | _ -> false
      in
      let rec spine_materialises e =
        match e.edesc with
        | Method_call
            (recv, ("filter" | "map" | "chain" | "zip" | "enumerate"),
             _) ->
            ignore recv;
            true
        | Method_call (recv, m, _) when List.mem m adaptors ->
            spine_materialises recv
        | _ -> false
      in
      let is_adaptor_chain e =
        match e.edesc with
        | Method_call (_, m, _) -> List.mem m adaptors
        | Call ("__sla_range", _) -> true
        | _ -> false
      in
      (* slabob r8a: [for (a, b) in x.zip(y)] desugars to
         the index loop over the shorter collection, each
         binder reading its own collection element (with
         [iter_mut] yielding [&mut elem] as usual).  Under
         [enumerate] the zip stays a pair sequence instead. *)
      let zip =
        match lo.edesc with
        | Method_call (inner, "zip", [ other ]) when not enumerate ->
            let arm e =
              let (m, b, c) = unwrap false false e in
              (m || spine_mut e, b, c)
            in
            Some (arm inner, arm other)
        | _ -> None
      in
      let (mut_elem, borrowed_elem, coll) =
        match zip with
        (* Zip arms keep copy binders: both arms may borrow
           the same collection ([r.iter().zip(r.iter())]),
           which the borrow checker reads as overlapping
           [&elem] lets. *)
        | Some ((m, _b, c), _) -> (m, false, c)
        | None when is_adaptor_chain lo ->
            (spine_mut lo, not (spine_mut lo), lo)
        | None -> unwrap false false lo
      in
      if mut_elem && zip = None && spine_materialises lo then
        Sla_error.warn sp
          "for-head iterator adaptor materialises a copy in \
           the slabob subset (downgrade: &mut writes through \
           the binder do not land in the iter_mut source; \
           proof omitted)";
      let idx = Printf.sprintf "__for_idx_%d" sp.start in
      let bind_coll suffix coll =
        match coll.edesc with
        | Ident _ | Field _ | Index _ -> ([], coll)
        | _ ->
            let cname =
              Printf.sprintf "__for_coll%s_%d" suffix sp.start
            in
            ( [ { sdesc = Let (cname, None, coll); sspan = sp } ],
              { edesc = Ident cname; espan = sp } )
      in
      let (pre, coll_expr) = bind_coll "" coll in
      let (pre2, coll2_expr, mut2, _borrowed2) =
        match zip with
        | Some (_, (m2, b2, c2)) ->
            let (p2, e2) = bind_coll "2" c2 in
            (p2, Some e2, m2, b2)
        | None -> ([], None, false, false)
      in
      let pre = pre @ pre2 in
      let elem_expr =
        let index =
          if rev_iter then
            { edesc =
                Binary
                  ( Sub,
                    { edesc =
                        Binary
                          ( Sub,
                            { edesc =
                                Method_call
                                  (coll_expr, "len", []);
                              espan = sp },
                            { edesc = Int_lit ("1", None);
                              espan = sp } );
                      espan = sp },
                    { edesc = Ident idx; espan = sp } );
              espan = sp }
          else { edesc = Ident idx; espan = sp }
        in
        { edesc = Index (coll_expr, index); espan = sp }
      in
      let elem_value =
        if mut_elem then { edesc = Ref_mut elem_expr; espan = sp }
        else if rev_iter || borrowed_elem then
          { edesc = Ref elem_expr; espan = sp }
        else elem_expr
      in
      let bind_stmts =
        match (zip, coll2_expr, binder) with
        | Some _, Some coll2, BTuple [ ba; bb ] ->
            let elem2 =
              { edesc =
                  Index
                    ( coll2,
                      { edesc = Ident idx; espan = sp } );
                espan = sp }
            in
            let elem2_value =
              if mut2 then
                { edesc = Ref_mut elem2; espan = sp }
              else elem2
            in
            destructure_stmts sp ~immutable:false ba elem_value
            @ destructure_stmts sp ~immutable:false bb
                elem2_value
        | Some _, _, _ ->
            err st
              "zip() iteration takes a tuple binder in the \
               sla subset (for (a, b) in x.zip(y))"
        | _ ->
        if enumerate then
          match binder with
          | BTuple [ index_binder; elem_binder ] ->
              destructure_stmts sp ~immutable:false index_binder
                { edesc = Ident idx; espan = sp }
              @ destructure_stmts sp ~immutable:false elem_binder
                  elem_value
          | _ ->
              err st
                "enumerate() iteration takes a tuple binder in \
                 the sla subset (for (i, x) in \
                 coll.iter().enumerate())"
        else
          destructure_stmts sp ~immutable:false binder elem_value
      in
      let loop_stmt =
        { sdesc =
            For
              ( idx,
                { edesc = Int_lit ("0", None); espan = sp },
                (match coll2_expr with
                 | Some coll2 ->
                     let len_of c =
                       { edesc = Method_call (c, "len", []);
                         espan = sp }
                     in
                     { edesc =
                         If_expr
                           ( { edesc =
                                 Binary
                                   ( Lt, len_of coll_expr,
                                     len_of coll2 );
                               espan = sp },
                             { stmts = [];
                               tail = Some (len_of coll_expr) },
                             Some
                               { stmts = [];
                                 tail = Some (len_of coll2) } );
                       espan = sp }
                 | None ->
                     { edesc =
                         Method_call (coll_expr, "len", []);
                       espan = sp }),
                { stmts = bind_stmts @ body.stmts; tail = body.tail } );
          sspan = sp }
      in
      (match pre with
       | [] -> loop_stmt
       | _ ->
           { sdesc =
               Block_stmt { stmts = pre @ [ loop_stmt ]; tail = None };
             sspan = sp })))

let parse_param_list st =
  (* Parses [name: type, ...] up to (not consuming) [')'].
     A trailing variadic marker (unit 21 S1c2) is either a
     bare [...] (prototype form) or [name: ...] (definition
     form binding the VaList name); it must come last and is
     not part of the returned fixed parameter list. *)
  let params = ref [] in
  let variadic = ref None in
  let prologue = ref [] in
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
             (* slabob: [mut name: T] parameter (Rattle); SLA
               parameters are mutable by default, so [mut] is
               accepted and dropped. *)
            ignore (accept_kw st "mut");
            let psp = span st in
            let (pname, binder) =
              match kind st with
              | Sla_lexer.Symbol
                  (Sla_lexer.L_bracket | Sla_lexer.L_paren) ->
                  (* slabob R5-D: destructuring parameter
                     ([[up, tip, yaw]: [Real; 3]], anim.rt
                     stand); a synthetic parameter carries
                     the value and the body prologue binds
                     the pattern names. *)
                  let binder = parse_binder st in
                  ( Printf.sprintf "__pat_param%d" st.pos,
                    Some binder )
              | _ ->
                  (expect_ident st "a parameter name", None)
            in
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
                  (* slabob r8c GHA fix round 3: [&str] /
                     [&'a str] parses to the [Prim Ptr] pair
                     value, indistinguishable from an owned
                     [String] parameter downstream; record
                     the written borrow in [pstr] so passing
                     it onward is not a move. *)
                  let pstr =
                    let peek off =
                      st.toks.(
                        min (st.pos + off)
                          (Array.length st.toks - 1))
                        .Sla_lexer.kind
                    in
                    match (peek 0, peek 1, peek 2) with
                    | ( Sla_lexer.Symbol Sla_lexer.Ampersand,
                        Sla_lexer.Ident ("str" | "string"),
                        _ ) ->
                        true
                    | ( Sla_lexer.Symbol Sla_lexer.Ampersand,
                        Sla_lexer.Ident lt,
                        Sla_lexer.Ident ("str" | "string") )
                      when is_lifetime_name lt ->
                        true
                    | _ -> false
                  in
                  let pty = parse_ty ~sugar_ok:false st in
                  let (pty, pref, pmut) =
                    match pty with
                    | Ref_ty t -> (t, true, false)
                    | Mut_ref_ty t -> (t, true, true)
                    | t -> (t, pref0, false)
                  in
                  params :=
                    { pname; pty; pborrow; pref; pmut; pstr }
                    :: !params;
                  (match binder with
                   | Some binder ->
                       prologue :=
                         !prologue
                         @ destructure_stmts psp
                             ~immutable:st.rattle_compat binder
                             { edesc = Ident pname; espan = psp }
                   | None -> ());
                  if accept_sym st Sla_lexer.Comma then
                    (match kind st with
                     | Sla_lexer.Symbol Sla_lexer.R_paren -> ()
                     | _ -> loop ()))
       in
       loop ());
  (List.rev !params, !variadic, !prologue)

let parse_params st =
  expect_sym st Sla_lexer.L_paren "'('";
  let (params, variadic, prologue) = parse_param_list st in
  expect_sym st Sla_lexer.R_paren "')'";
  (params, variadic, prologue)

(* Generic type parameter list [<T, U>] after a declaration
   name (unit 13); empty when no [<] follows. *)
let parse_tparams st =
  st.last_const_tparams <- [];
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Less_than ->
      advance st;
      let rec go acc =
        if accept_lifetime st then
          if accept_sym st Sla_lexer.Comma then go acc
          else List.rev acc
        else
        let is_const_param =
          (* [const N: usize] parameter (slabob P0-B): recorded
             by name like a type parameter; R6 also records it
             in [last_const_tparams] so [[u8; N]] parses to the
             const-generic sentinel length. *)
          accept_kw st "const"
        in
        let name = expect_ident st "a type parameter name" in
        if is_const_param then
          st.last_const_tparams <- name :: st.last_const_tparams;
        if List.mem name acc then
          err st
            (Printf.sprintf "duplicate type parameter '%s'" name);
        (* Bound [<T: Bound>] (face1 A3): the referee parser
           reads one bound identifier and discards it (it
           never reaches the AST), so accepting and dropping
           it here is the equivalent reading, not a relaxed
           check. *)
        if accept_sym st Sla_lexer.Colon then begin
          (* slabob R6: multiple bounds ([T: Default + Drop],
             math.rt) are dropped like the first. *)
          let rec bound () =
            ignore (accept_lifetime st);
            ignore (expect_ident st "a bound name after ':'");
            while accept_sym st Sla_lexer.Double_colon do
              ignore (expect_ident st "a bound path segment")
            done;
            if accept_sym st Sla_lexer.Less_than then begin
              ignore (parse_ty_args st);
              expect_gt st "bound type arguments"
            end;
            if st.rattle_compat && accept_sym st Sla_lexer.Plus
            then bound ()
          in
          bound ()
        end;
        let acc = name :: acc in
        if accept_sym st Sla_lexer.Comma then go acc else List.rev acc
      in
      let tps = go [] in
      expect_sym st Sla_lexer.Greater_than "'>' after type parameters";
      tps
  | _ -> []

let parse_func ?(fcaps = None) ?(ffails = None) ?(is_pub = false) ?(fno_mangle = false) st ~is_extern ?(is_async = false) () =
  let sp = span st in
  expect_kw st "fn";
  let fname = expect_name st "a function name" in
  let ftparams = parse_tparams st in
  if is_extern && ftparams <> [] then
    unsupported st "generic extern functions";
  let saved_tparams = st.tparams in
  st.tparams <- ftparams;
  let saved_const_tparams = st.const_tparams in
  st.const_tparams <- st.last_const_tparams;
  (* evaluated consts in scope at the declaration (top-level
     consts) stay visible in the body; locals added while
     parsing the body are dropped on exit *)
  let saved_const_locals = st.const_locals in
  let (params, variadic, prologue) = parse_params st in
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
  let rec skip_contracts () =
    match kind st with
    | Sla_lexer.Ident (("ensures" | "requires") as clause) ->
        Sla_error.warn (span st)
          (Printf.sprintf
             "%s contract clause is skipped; proofs are not \
              checked (proof omitted)"
             clause);
        advance st;
        expect_sym st Sla_lexer.L_brace "'{' after contract clause";
        let depth = ref 1 in
        while !depth > 0 do
          (match kind st with
           | Sla_lexer.Eof -> err st "unterminated contract clause"
           | Sla_lexer.Symbol Sla_lexer.L_brace -> incr depth
           | Sla_lexer.Symbol Sla_lexer.R_brace -> decr depth
           | _ -> ());
          advance st
        done;
        skip_contracts ()
    | _ -> ()
  in
  (* demo-88: [where T: Bound, ...] clause (bob uses 0;
     SLA document surface): bounds are dropped like
     [<T: Bound>] bounds, which downstream never checks. *)
  (match kind st with
   | Sla_lexer.Ident "where" when st.rattle_compat ->
       advance st;
       let angle = ref 0 and paren = ref 0 in
       let rec skip () =
         match kind st with
         | Sla_lexer.Eof -> err st "unterminated where clause"
         | Sla_lexer.Symbol Sla_lexer.L_brace
           when !angle = 0 && !paren = 0 -> ()
         | Sla_lexer.Symbol Sla_lexer.Semicolon
           when !angle = 0 && !paren = 0 -> ()
         | Sla_lexer.Symbol Sla_lexer.Less_than ->
             incr angle; advance st; skip ()
         | Sla_lexer.Symbol Sla_lexer.Greater_than ->
             if !angle > 0 then decr angle; advance st; skip ()
         | Sla_lexer.Symbol Sla_lexer.Greater_greater ->
             angle := max 0 (!angle - 2); advance st; skip ()
         | Sla_lexer.Symbol Sla_lexer.L_paren ->
             incr paren; advance st; skip ()
         | Sla_lexer.Symbol Sla_lexer.R_paren ->
             if !paren > 0 then decr paren; advance st; skip ()
         | _ -> advance st; skip ()
       in
       skip ()
   | _ -> ());
  skip_contracts ();
  let result =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.L_brace ->
        let saved_async = st.in_async in
        st.in_async <- is_async;
        let body = parse_block st in
        st.in_async <- saved_async;
        let body =
          { body with stmts = prologue @ body.stmts }
        in
        { fname; ftparams; params; ret_ty; ret_borrow_origin; body;
          fpub = is_pub;
          is_extern; is_proto = false; fno_mangle; is_variadic; va_name; fcaps; ffails;
          is_async; fspan = sp }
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
          fpub = is_pub;
          is_extern = true; is_proto = true; fno_mangle = false;
          is_variadic; va_name; fcaps; ffails;
          is_async = false; fspan = sp }
  in
  st.tparams <- saved_tparams;
  st.const_tparams <- saved_const_tparams;
  st.const_locals <- saved_const_locals;
  result

(* [struct]/[union] aggregate declaration (Z1 union: the
   referee parseAggregateDecl is_union flag; same field
   grammar, layout/access rules differ in the lowering). *)
let parse_aggregate_decl st is_union =
  let sp = span st in
  expect_kw st (if is_union then "union" else "struct");
  let sname =
    expect_ident st
      (if is_union then "a union name" else "a struct name")
  in
  let stparams = parse_tparams st in
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Semicolon ->
      (* face8 opaque struct ([struct S;] / [struct S<T>;],
         referee is_opaque): external layout, no fields; only
         [*S] / [ptr] handles may travel (mono rejects
         by-value use, construction and field access).
         Slabob r8a: in rattle mode [struct Sep;] is a Rust
         unit struct (zero-sized value, impls attach), not
         an FFI opaque handle. *)
      advance st;
      Struct
        { sname; stparams; sfields = [];
          sopaque = not st.rattle_compat; sunion = is_union;
          sspan = sp }
  | Sla_lexer.Symbol Sla_lexer.L_paren ->
      (* slabob P0-B: tuple struct [struct S(pub T, U);]
         (Rattle/Rust form).  Fields are named ["0"], ["1"],
         ... exactly like tuple-variant payloads, so layout,
         derive synthesis and field access reuse the named
         paths; construction [S(v, ...)] is rewritten to a
         positional [Struct_lit] by the lowering (it needs the
         whole program to tell a tuple-struct constructor from
         a function call), and [.0] reads/writes resolve there
         too.  Field visibility is not modelled anywhere in
         this frontend, so [pub] is accepted and dropped, as
         on declarations. *)
      advance st;
      let saved_tparams = st.tparams in
      st.tparams <- stparams;
      let saved_const_tparams = st.const_tparams in
      st.const_tparams <- st.last_const_tparams;
      let fields = ref [] in
      let idx = ref 0 in
      let rec loop () =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.R_paren -> advance st
        | _ ->
            ignore (accept_kw st "pub");
            let fty = parse_ty st in
            fields := (string_of_int !idx, fty) :: !fields;
            incr idx;
            ignore (accept_sym st Sla_lexer.Comma);
            loop ()
      in
      loop ();
      st.tparams <- saved_tparams;
      st.const_tparams <- saved_const_tparams;
      ignore (accept_sym st Sla_lexer.Semicolon);
      Struct
        { sname; stparams; sfields = List.rev !fields;
          sopaque = false; sunion = is_union; sspan = sp }
  | _ ->
  expect_sym st Sla_lexer.L_brace "'{' after struct name";
  let saved_tparams = st.tparams in
  st.tparams <- stparams;
  let saved_const_tparams = st.const_tparams in
  st.const_tparams <- st.last_const_tparams;
  let fields = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | _ ->
        ignore (accept_kw st "pub");
        let fname = expect_ident st "a field name" in
        expect_sym st Sla_lexer.Colon "':' after field name";
        let fty = parse_ty st in
        fields := (fname, fty) :: !fields;
        ignore (accept_sym st Sla_lexer.Comma);
        loop ()
  in
  loop ();
  st.tparams <- saved_tparams;
  st.const_tparams <- saved_const_tparams;
  ignore (accept_sym st Sla_lexer.Semicolon);
  Struct
    { sname; stparams; sfields = List.rev !fields;
      sopaque = false; sunion = is_union; sspan = sp }

let parse_struct_decl st = parse_aggregate_decl st false
let parse_union_decl st = parse_aggregate_decl st true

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
  let etparams = parse_tparams st in
  expect_sym st Sla_lexer.L_brace "'{' after enum name";
  let saved_tparams = st.tparams in
  st.tparams <- etparams;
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
  st.tparams <- saved_tparams;
  ignore (accept_sym st Sla_lexer.Semicolon);
  Enum { ename; etparams; evariants = List.rev !variants; espan = sp }

let parse_contract_attrs st =
  (* [st] is just past the first [@]; the attribute name is
     current.  Consumes stacked @capability/@fails and returns
     (fcaps, ffails). *)
  let fcaps = ref None in
  let ffails = ref None in
  let rec loop () =
    match kind st with
    | Sla_lexer.Ident "capability" ->
        if !fcaps <> None then
          err st "duplicate @capability attribute";
        advance st;
        fcaps := Some (parse_attr_kinds st "capability" [ "fs"; "net"; "gpu" ]);
        if accept_sym st Sla_lexer.At then loop ()
    | Sla_lexer.Ident "fails" ->
        if !ffails <> None then err st "duplicate @fails attribute";
        advance st;
        ffails :=
          Some
            (parse_attr_kinds st "fails"
               [ "io"; "net"; "oom"; "parse"; "arith"; "unknown" ]);
        if accept_sym st Sla_lexer.At then loop ()
    | _ -> ()
  in
  loop ();
  (!fcaps, !ffails)


(* slabob P0-B: stacked Rattle hint attributes before an
   impl/trait method (#[inline(always)], #[cold], ...), the
   same known set and loud unknown-attribute error as at
   declaration level. *)
let accept_hint_attrs st =
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Hash ->
        advance st;
        ignore (accept_sym st Sla_lexer.Bang);
        expect_sym st Sla_lexer.L_bracket "'[' after '#'";
        let aname =
          match kind st with
          | Sla_lexer.Ident n | Sla_lexer.Keyword n -> advance st; n
          | _ -> err st "expected an attribute name after '#['"
        in
        (match aname with
         | "inline" | "cold" | "unconfined" | "total" | "allow"
         | "must_use"
         | "global_allocator" | "targets" ->
             if accept_sym st Sla_lexer.L_paren then begin
               let depth = ref 1 in
               while !depth > 0 do
                 (match kind st with
                  | Sla_lexer.Eof ->
                      err st "unterminated attribute arguments"
                  | Sla_lexer.Symbol Sla_lexer.L_paren -> incr depth
                  | Sla_lexer.Symbol Sla_lexer.R_paren -> decr depth
                  | _ -> ());
                 advance st
               done
             end;
             expect_sym st Sla_lexer.R_bracket
               "']' after attribute";
             loop ()
         | other ->
             err st
               (Printf.sprintf
                  "unknown attribute #[%s] is not in the sla \
                   subset (known: \
                   inline/cold/unconfined/total/derive/allow)"
                  other))
    | _ -> ()
  in
  loop ()

let parse_method ?(trait_ctx = false) ?(proto_ok = false) st =
  ignore trait_ctx;
  accept_hint_attrs st;
  let sp = span st in
  (* cap unit2: impl methods may carry @capability/@fails,
     same spelling as free functions; lowering charges the
     caller through lower_user_call like a direct call. *)
  let (fcaps, ffails) =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.At ->
        advance st;
        (match kind st with
         | Sla_lexer.Ident ("capability" | "fails") ->
             parse_contract_attrs st
         | _ ->
             err st
               "expected @capability/@fails before an impl method")
    | _ -> (None, None)
  in
  let fpub = accept_kw st "pub" in
  ignore (accept_kw st "const");
  let is_async = accept_kw st "async" in
  expect_kw st "fn";
  let fname = expect_name st "a method name" in
  (* slabob R6: generic method ([fn fail<T>(&self, x: T) -> T],
     lang.rt): method type parameters join the impl's in
     [ftparams] (union at the impl merge below) and scope
     over the signature/body like a generic function. *)
  let method_tparams = parse_tparams st in
  let saved_tparams = st.tparams in
  st.tparams <- method_tparams @ saved_tparams;
  expect_sym st Sla_lexer.L_paren "'('";
  (* slabob P0-C: [&self] / [&mut self] receivers borrow the
     receiver home (Self_ref / Self_mut, like a [pref]
     parameter); plain [self] / [mut self] keep the historic
     copy receiver.  Trait receivers stay copy receivers:
     dyn dispatch passes a payload copy, so reads match the
     referee and writes through self do not persist; a trait
     [&mut self] has no dispatch home to write back to and
     stays loud. *)
  let has_self =
    let tok_at k =
      st.toks.(min (st.pos + k) (Array.length st.toks - 1)).Sla_lexer.kind
    in
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Ampersand -> (
        match (tok_at 1, tok_at 2) with
        | Sla_lexer.Ident "self", _ ->
            (* [&self] borrows the receiver home read-only
               (Self_ref), inherent and trait impls alike
               (slabob P0-E: trait dispatch is static/dyn over
               the payload home, so a [&T] return can truly
               borrow the receiver; the BT payload-copy
               receiver is gone). *)
            advance st; advance st;
            ignore (accept_sym st Sla_lexer.Comma);
            Self_ref
        | Sla_lexer.Keyword "mut", Sla_lexer.Ident "self" ->
            (* [&mut self] borrows the receiver home for
               write-back (Self_mut), inherent and trait
               impls alike (slabob P0-E).  [&mut] in return
               position stays frozen: that rejection lives in
               the lowering rewrite, not here. *)
            advance st; advance st; advance st;
            ignore (accept_sym st Sla_lexer.Comma);
            Self_mut
        | _ -> unsupported st "borrow/move parameters (&name/^name)")
    | Sla_lexer.Symbol Sla_lexer.Caret -> (
        match tok_at 1 with
        | Sla_lexer.Ident "self" ->
            unsupported st "move self receivers (^self)"
        | _ -> unsupported st "borrow/move parameters (&name/^name)")
    | Sla_lexer.Keyword "mut" when tok_at 1 = Sla_lexer.Ident "self" ->
        advance st; advance st;
        ignore (accept_sym st Sla_lexer.Comma);
        Self_copy
    | Sla_lexer.Ident "self" ->
        advance st;
        ignore (accept_sym st Sla_lexer.Comma);
        Self_copy
    | _ -> No_self
  in
  let (params, variadic, prologue) = parse_param_list st in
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
  (* demo-88: method [where ...] clause, dropped like
     [<T: Bound>] bounds. *)
  (match kind st with
   | Sla_lexer.Ident "where" when st.rattle_compat ->
       advance st;
       let angle = ref 0 and paren = ref 0 in
       let rec skip () =
         match kind st with
         | Sla_lexer.Eof -> err st "unterminated where clause"
         | Sla_lexer.Symbol (Sla_lexer.L_brace | Sla_lexer.Semicolon)
           when !angle = 0 && !paren = 0 -> ()
         | Sla_lexer.Symbol Sla_lexer.Less_than ->
             incr angle; advance st; skip ()
         | Sla_lexer.Symbol Sla_lexer.Greater_than ->
             if !angle > 0 then decr angle; advance st; skip ()
         | Sla_lexer.Symbol Sla_lexer.Greater_greater ->
             angle := max 0 (!angle - 2); advance st; skip ()
         | Sla_lexer.Symbol Sla_lexer.L_paren ->
             incr paren; advance st; skip ()
         | Sla_lexer.Symbol Sla_lexer.R_paren ->
             if !paren > 0 then decr paren; advance st; skip ()
         | _ -> advance st; skip ()
       in
       skip ()
   | _ -> ());
  (* slabob R6: proof-only [ensures { ... }] / [requires
     { ... }] clauses (math.rt Put::put) are skipped;
     proofs are out of scope for this frontend. *)
  (match kind st with
   | Sla_lexer.Ident (("ensures" | "requires") as clause)
   | Sla_lexer.Keyword (("ensures" | "requires") as clause) ->
       Sla_error.warn (span st)
         (Printf.sprintf
            "%s contract clause is skipped; proofs are not \
             checked (proof omitted)"
            clause);
       advance st;
       expect_sym st Sla_lexer.L_brace "'{' after ensures/requires";
       let depth = ref 1 in
       while !depth > 0 do
         (match kind st with
          | Sla_lexer.Eof -> err st "unterminated ensures clause"
          | Sla_lexer.Symbol Sla_lexer.L_brace -> incr depth
          | Sla_lexer.Symbol Sla_lexer.R_brace -> decr depth
          | _ -> ());
         advance st
       done
   | _ -> ());
  let saved_async = st.in_async in
  st.in_async <- is_async;
  let body =
    if proto_ok
       && (match kind st with
           | Sla_lexer.Symbol Sla_lexer.Semicolon -> true
           | _ -> false)
    then { stmts = []; tail = None }
    else parse_block st
  in
  let body = { body with stmts = prologue @ body.stmts } in
  st.in_async <- saved_async;
  st.tparams <- saved_tparams;
  ({ fname; ftparams = method_tparams; params; ret_ty;
     ret_borrow_origin; body;
     fpub;
     is_extern = false; is_proto = false; fno_mangle = false; is_variadic = false;
     va_name = None; fcaps; ffails; is_async;
       fspan = sp }, has_self)

(* slabob P0-D: associated items inside a trait/impl body.
   [type Output = Real;] / [type Item;] and
   [const ZERO: Real = Real(0.0);] / [const MAX: u32;] are
   recorded as marker methods ([__slabob_assoc_<Name>] with
   the bound type as [ret_ty], [__slabob_assoc_const_<Name>]
   with the value as the body tail); the lowering
   pre-rewrite registers them, substitutes [Self] /
   [Self::Assoc] in the impl, renames an impl associated
   const to its plain name (so [Real::ZERO] dispatches as a
   no-receiver associated call) and strips every marker, so
   async/mono/lowering never see one.  A trait associated
   type without a default and an impl that omits it stay
   accepted until [Self::Assoc] is actually used, matching
   the P0-B accept surface; using it unresolved is loud. *)
let assoc_marker st fname ret_ty body =
  ( { fname; ftparams = []; params = []; ret_ty;
      ret_borrow_origin = None; body; fpub = false;
      is_extern = false; is_proto = false; fno_mangle = false;
      is_variadic = false; va_name = None; fcaps = None;
      ffails = None; is_async = false; fspan = span st },
    No_self )

let accept_assoc_item st =
  let tok_at k =
    st.toks.(min (st.pos + k) (Array.length st.toks - 1)).Sla_lexer.kind
  in
  if
    (match kind st with
     | Sla_lexer.Ident "ghost" | Sla_lexer.Keyword "ghost" -> true
     | _ -> false)
  then begin
    (* slabob R6: proof-only [ghost] items (math.rt Put
       trait) are skipped to their semicolon; proofs are
       out of scope for this frontend. *)
    Sla_error.warn (span st)
      "ghost item is skipped; proofs are not checked \
       (proof omitted)";
    advance st;
    let name = expect_ident st "a ghost item name" in
    let depth = ref 0 in
    let rec skip () =
      match kind st with
      | Sla_lexer.Eof -> err st "unterminated ghost item"
      | Sla_lexer.Symbol Sla_lexer.L_brace ->
          incr depth; advance st; skip ()
      | Sla_lexer.Symbol Sla_lexer.R_brace ->
          decr depth; advance st; skip ()
      | Sla_lexer.Symbol Sla_lexer.Semicolon when !depth <= 0 ->
          advance st
      | _ -> advance st; skip ()
    in
    skip ();
    Some
      (assoc_marker st ("__slabob_assoc___ghost_" ^ name)
         (Prim Sa_types.Void) { stmts = []; tail = None })
  end else if accept_kw st "type" then begin
    let name = expect_ident st "an associated type name" in
    ignore (parse_tparams st);
    (* bounds ([type Item: Clone + Send;]) are consumed;
       bound checking is not modelled in this subset *)
    if accept_sym st Sla_lexer.Colon then begin
      let rec bounds () =
        ignore (accept_lifetime st);
        ignore (parse_trait_path_fwd st);
        if accept_sym st Sla_lexer.Less_than then begin
          ignore (parse_ty_args st);
          expect_gt st "associated type bound arguments"
        end;
        if accept_sym st Sla_lexer.Plus then bounds ()
      in
      bounds ()
    end;
    let bound =
      if accept_sym st Sla_lexer.Equal then parse_ty st
      else Prim Sa_types.Void
    in
    expect_sym st Sla_lexer.Semicolon "';' after associated type";
    Some
      (assoc_marker st ("__slabob_assoc_" ^ name) bound
         { stmts = []; tail = None })
  end else if
    (match (kind st, tok_at 1) with
     | Sla_lexer.Keyword "const", _ -> true
     | Sla_lexer.Keyword "pub", Sla_lexer.Keyword "const" -> true
     | _ -> false)
  then begin
    ignore (accept_kw st "pub");
    expect_kw st "const";
    let name = expect_ident st "an associated const name" in
    expect_sym st Sla_lexer.Colon "':' after associated const name";
    let cty = parse_ty st in
    let body =
      if accept_sym st Sla_lexer.Equal then
        { stmts = []; tail = Some (parse_expr st) }
      else { stmts = []; tail = None }
    in
    expect_sym st Sla_lexer.Semicolon "';' after associated const";
    Some
      (assoc_marker st ("__slabob_assoc_const_" ^ name) cty body)
  end else None

(* A path [a::b::Name] in trait position: only the last
   segment names the trait in this frontend (modules are
   spliced flat), matching how [use]d names resolve. *)
let parse_trait_path st =
  let segs = ref [ expect_ident st "a trait name" ] in
  while accept_sym st Sla_lexer.Double_colon do
    segs := expect_ident st "a trait path segment" :: !segs
  done;
  let segs = List.rev !segs in
  (* slabob R5-B: in rattle mode keep the full path encoded
     ([crate::conv::Strict] trait, [crate::mesh::Mesh] impl
     target) for the whole-program module resolver; plain
     SLA keeps the last-segment reading. *)
  match segs with
  | [ "std"; ("io" | "fs"); name ]
    when st.rattle_compat
         && List.mem name
              [ "Error"; "ErrorKind"; "Stdin"; "Stdout"; "Stderr";
                "File"; "OpenOptions" ] ->
      (* slabob r8a: impl target [std::fs::File] is the
         generated handle struct, as in type position. *)
      "__SlaIo" ^ name
  | _ ->
      if
        st.rattle_compat && List.length segs > 1
        && List.hd segs <> "std"
      then String.concat "::" segs
      else List.hd (List.rev segs)

(* slabob P0-E: an associated const in an impl/trait body,
   [[pub] const NAME: Ty = expr;], desugars to a receiverless
   method named [NAME] returning the value, so [Real::ZERO]
   resolves through the ordinary associated-call route and
   each use constructs a fresh value (const inline/copy
   semantics).  A trait declaration without a value
   ([const NAME: Ty;]) is a signature only and is consumed. *)
let parse_assoc_const_opt st =
  let peek i =
    st.toks.(min (st.pos + i) (Array.length st.toks - 1)).Sla_lexer.kind
  in
  let is_const =
    match (kind st, peek 1) with
    | Sla_lexer.Keyword "const", _ -> true
    | Sla_lexer.Keyword "pub", Sla_lexer.Keyword "const" -> true
    | _ -> false
  in
  if not is_const then None
  else begin
    let sp = span st in
    let is_pub = accept_kw st "pub" in
    expect_kw st "const";
    let cname = expect_ident st "an associated const name" in
    expect_sym st Sla_lexer.Colon "':' after associated const name";
    let cty = parse_ty st in
    if accept_sym st Sla_lexer.Semicolon then Some None
    else begin
      expect_sym st Sla_lexer.Equal "'=' in associated const";
      let value = parse_expr st in
      expect_sym st Sla_lexer.Semicolon
        "';' after associated const value";
      Some
        (Some
        { fname = cname; ftparams = []; params = []; ret_ty = cty;
          ret_borrow_origin = None;
          body = { stmts = []; tail = Some value };
          is_extern = false; is_proto = false; is_variadic = false;
          va_name = None; fcaps = None; ffails = None;
          is_async = false; fpub = is_pub; fno_mangle = false;
          fspan = sp })
    end
  end

(* slabob P0-B impl head:
     impl [<tparams>] Trait [<args>] for Target { ... }
     impl [<tparams>] Target { ... }
   Target is a plain type name with optional arguments, or a
   builtin shape ([Vec<T>], [[T; N]], [&[T]], [&str],
   [&mut [T]], [*mut T]) encoded as [__SlabobBuiltin_<shape>]
   so the lowering rewrite can reject it with a recorded
   blocker naming the shape instead of a parse error.
   Generic trait impls on a plain target rename their
   methods [__slabob_trait_<Trait>__<method>]; the lowering
   validates the trait declaration, rejects reference
   returns loudly (&mut returns are frozen; &T returns would
   dangle through the by-copy receiver), then strips the
   prefix so calls dispatch as ordinary methods.  The
   non-generic trait form keeps the BT [__bt_dyn_] desugar. *)
let parse_impl_decl st =
  let sp = span st in
  expect_kw st "impl";
  let impl_tparams = parse_tparams st in
  let saved_tparams = st.tparams in
  st.tparams <- impl_tparams @ saved_tparams;
  let rec parse_target () : string * ty list =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.Ampersand ->
        advance st;
        ignore (accept_lifetime st);
        let mut = accept_kw st "mut" in
        ignore (accept_lifetime st);
        (match kind st with
         | Sla_lexer.Symbol Sla_lexer.Ampersand ->
             (* slabob R6: nested reference impl target
                ([impl Piece for &'a &'b str], text.rt). *)
             let (_inner_name, inner_args) = parse_target () in
             ( (if mut then "__SlabobBuiltin_RefMutRef"
                else "__SlabobBuiltin_RefRef"),
               inner_args )
         | Sla_lexer.Symbol Sla_lexer.L_bracket ->
             advance st;
             let elem = parse_ty st in
             expect_sym st Sla_lexer.R_bracket
               "']' after slice impl target";
             ( (if mut then "__SlabobBuiltin_RefMutSlice"
                else "__SlabobBuiltin_RefSlice"),
               [ elem ] )
         | Sla_lexer.Ident name ->
             advance st;
             (* slabob R6: qualified reference target
                ([&'a std::io::Error], text.rt). *)
             let name = ref name in
             while accept_sym st Sla_lexer.Double_colon do
               name :=
                 !name ^ "::"
                 ^ expect_ident st "an impl target path segment"
             done;
             ( (if mut then "__SlabobBuiltin_RefMut"
                else "__SlabobBuiltin_Ref"),
               [ (if !name = "String" then Struct_ty "String"
                  else if
                    (* slabob r8a: [impl Piece for
                       &std::io::Error] targets the generated
                       error struct. *)
                    st.rattle_compat
                    && (!name = "std::io::Error"
                        || !name = "io::Error")
                  then Struct_ty "__SlaIoError"
                  else
                    match prim_of_name !name with
                    | Some t -> Prim t
                    | None -> Struct_ty !name) ] )
         | _ ->
             err st
               (Printf.sprintf
                  "expected an impl target after '&', found %s"
                  (Sla_lexer.describe (cur st))))
    | Sla_lexer.Symbol Sla_lexer.L_bracket ->
        advance st;
        let elem = parse_ty st in
        (match kind st with
         | Sla_lexer.Symbol Sla_lexer.Semicolon ->
             advance st;
             (* [T; N]: N is a literal or a const parameter *)
             (match kind st with
              | Sla_lexer.Int_lit _ | Sla_lexer.Ident _ -> advance st
              | _ ->
                  err st "expected an array length in impl target");
             expect_sym st Sla_lexer.R_bracket
               "']' after array impl target";
             ("__SlabobBuiltin_Array", [ elem ])
         | _ ->
             expect_sym st Sla_lexer.R_bracket
               "']' after slice impl target";
             ("__SlabobBuiltin_Slice", [ elem ]))
    | Sla_lexer.Symbol Sla_lexer.Asterisk ->
        advance st;
        ignore (accept_kw st "mut");
        ignore (accept_kw st "const");
        let elem = parse_ty st in
        ("__SlabobBuiltin_RawPtr", [ elem ])
    | Sla_lexer.Ident _ ->
        let name = parse_trait_path st in
        let args =
          if accept_sym st Sla_lexer.Less_than then begin
            let args = parse_ty_args st in
            expect_gt st "impl target type arguments";
            args
          end else []
        in
        if name = "Vec" && args <> [] then
          ("__SlabobBuiltin_Vec", args)
        else if args = [] then
          (* slabob P0-D: primitive impl target ([impl ToF64
             for u8], [impl usize { ... }]).  The spelling is
             kept as the method-table key: bob impls the same
             trait for both [usize] and [u64], which are one
             primitive here, and dispatch prefers the
             canonical-name impl when both exist.
             [ptr]/[string]/[str]/[void] targets stay loud
             downstream (string receivers have their own
             method surface). *)
          (name, args)
        else (name, args)
    | _ ->
        err st
          (Printf.sprintf "expected an impl target, found %s"
             (Sla_lexer.describe (cur st)))
  in
  (* Head: a trait path (with optional arguments) followed by
     [for], or a plain target.  The first identifier may be
     either, so look ahead past a path and optional [<...>]
     for the [for] keyword; on failure rewind and read a
     target. *)
  let (trait_name, trait_args, itype, itype_args) =
    let saved_pos = st.pos in
    let saved_toks = Array.copy st.toks in
    let speculative =
      try
        (match kind st with
         | Sla_lexer.Ident _ ->
             let tname = parse_trait_path st in
             let targs =
               if accept_sym st Sla_lexer.Less_than then begin
                 let args = parse_ty_args st in
                 expect_gt st "trait type arguments";
                 args
               end else []
             in
             if accept_kw st "for" then Some (tname, targs)
             else None
         | _ -> None)
      with Sla_error.Error _ -> None
    in
    match speculative with
    | Some (tname, targs) ->
        let (itype, itype_args) = parse_target () in
        (Some tname, targs, itype, itype_args)
    | None ->
        st.pos <- saved_pos;
        Array.blit saved_toks 0 st.toks 0 (Array.length st.toks);
        let (itype, itype_args) = parse_target () in
        (None, [], itype, itype_args)
  in
  let trait_name =
    (* slabob P0-E: inside a [mod], a non-std trait name in an
       impl head names the module's own trait declaration. *)
    match (st.mod_prefix, trait_name) with
    | Some prefix, Some t
      when (not (String.contains t ':'))
           && not
             (List.mem t
                [ "Add"; "Sub"; "Mul"; "Div"; "Rem"; "Neg"; "Not";
                  "AddAssign"; "SubAssign"; "MulAssign"; "DivAssign";
                  "RemAssign"; "BitAnd"; "BitOr"; "BitXor"; "Shl";
                  "Shr"; "Display"; "Debug"; "Default"; "Clone";
                  "Copy"; "PartialEq"; "Eq"; "PartialOrd"; "Ord";
                  "Hash"; "Drop"; "From"; "Into"; "Iterator";
                  "Deref"; "DerefMut"; "Index"; "IndexMut" ]) ->
        Some (prefix ^ "__" ^ t)
    | _, t -> t
  in
  let generic_trait_impl =
    trait_name <> None
    && (impl_tparams <> [] || trait_args <> []
        || (String.length itype > 15
            && String.sub itype 0 15 = "__SlabobBuiltin"))
  in
  expect_sym st Sla_lexer.L_brace "'{' after impl target";
  let methods = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | _ ->
        (match accept_assoc_item st with
         | Some marker ->
             methods := marker :: !methods;
             loop ()
         | None ->
          let (m, has_self) =
            match parse_assoc_const_opt st with
            | Some (Some m) -> (m, No_self)
            | Some None ->
                (* signature-only assoc const in an impl: no
                   value to register; parse the next member *)
                parse_method ~trait_ctx:(trait_name <> None) st
            | None ->
                parse_method ~trait_ctx:(trait_name <> None) st
          in
          let m =
            match trait_name with
            | Some t when generic_trait_impl ->
                { m with
                  fname = "__slabob_trait_" ^ t ^ "__" ^ m.fname;
                  ftparams =
                    impl_tparams
                    @ List.filter
                        (fun tp -> not (List.mem tp impl_tparams))
                        m.ftparams }
            | Some t ->
                { m with fname = "__bt_dyn_" ^ t ^ "_" ^ m.fname }
            | None ->
                { m with
                  ftparams =
                    impl_tparams
                    @ List.filter
                        (fun tp -> not (List.mem tp impl_tparams))
                        m.ftparams }
          in
          methods := (m, has_self) :: !methods;
          ignore (accept_sym st Sla_lexer.Semicolon);
          loop ())
  in
  loop ();
  st.tparams <- saved_tparams;
  ignore (accept_sym st Sla_lexer.Semicolon);
  let methods =
    match trait_name with
    | Some t when generic_trait_impl ->
        (* work-a 60/66: record the impl's trait arguments
           ([impl Wrap<i32> for W]) on a marker method, params
           carrying the argument types and [ftparams] the
           impl parameters.  [impl_decl] has no trait-args
           field, and the lowering needs the arguments to
           substitute the trait parameters into inherited
           default method bodies; the marker also registers
           an empty generic impl ([impl B<i32> for S {}]).
           [Sla_lower.slabob_self_assoc_rewrite] strips it. *)
        ( { fname = "__slabob_trait_" ^ t ^ "____args";
            ftparams = impl_tparams;
            params =
              List.mapi
                (fun i ty ->
                   { pname = Printf.sprintf "__a%d" i; pty = ty;
                     pborrow = false; pref = false; pmut = false;
                     pstr = false })
                trait_args;
            ret_ty = Prim Sa_types.Void;
            ret_borrow_origin = None;
            body = { stmts = []; tail = None };
            is_extern = false; is_proto = true; is_variadic = false;
            va_name = None; fcaps = None; ffails = None;
            is_async = false; fpub = false; fno_mangle = false;
            fspan = sp },
          No_self )
        :: List.rev !methods
    | Some t when not generic_trait_impl ->
        (* Marker so an empty trait impl still registers
           (and is rejected when the trait is undeclared). *)
        ( { fname = "__bt_dyn_" ^ t ^ "___marker"; ftparams = [];
            params = []; ret_ty = Prim Sa_types.Void;
            ret_borrow_origin = None;
            body = { stmts = []; tail = None };
            is_extern = false; is_proto = false; is_variadic = false;
            va_name = None; fcaps = None; ffails = None;
            is_async = false; fpub = false; fno_mangle = false; fspan = sp },
          No_self )
        :: List.rev !methods
    | _ -> List.rev !methods
  in
  Impl { itype; itype_args; imethods = methods; ispan = sp }

(* BT: [trait Name { fn m(&self, ...) -> T; ... }] desugars
   to a marker impl on [__BtTrait_<Name>] carrying the method
   signatures; Sla_async consumes it and emits the dyn
   fat-pointer struct plus dispatch functions.
   Slabob P0-B: a generic trait [trait At<T> { ... }] instead
   desugars to a marker impl on [__SlabobTrait_<Name>] whose
   method signatures carry the trait parameters in
   [ftparams]; the lowering rewrite registers it, validates
   generic trait impls against it, and strips the marker
   before async/mono (dyn dispatch over a generic trait is
   not modelled).  Supertrait bounds ([trait B: A + C],
   Z1) are recorded as [__bt_super_<Super>] marker methods
   on the trait marker impl: Sla_async validates them
   (declared, acyclic, every [impl B for T] also has
   [impl A for T]) and expands the dyn method table
   supertraits-first, mirroring the referee
   traitMethodCount/dynMethodSlot/findTraitMethod order.
   Associated types are consumed; default method bodies
   are recorded on the marker impl and inherited by an
   impl that omits them in the lowering pre-rewrite
   ([Sla_lower.slabob_self_assoc_rewrite], gapfix B). *)
let parse_trait_decl st =
  let sp = span st in
  expect_kw st "trait";
  let tname = expect_ident st "a trait name" in
  let tname =
    match st.mod_prefix with
    | Some prefix -> prefix ^ "__" ^ tname
    | None -> tname
  in
  let tparams = parse_tparams st in
  let saved_tparams0 = st.tparams in
  st.tparams <- tparams @ saved_tparams0;
  let supers = ref [] in
  if accept_sym st Sla_lexer.Colon then begin
    (* supertrait bound(s): [trait B: A + C<T> + 'a] (Z1:
       recorded, not consumed; a bare lifetime bound carries
       no method surface and is dropped like every lifetime
       in this frontend, generic supertrait arguments are
       recorded by trait name only with a downgrade warning
       because impl matching does not check them yet) *)
    let rec bounds () =
      let had_lifetime = accept_lifetime st in
      (match kind st with
       | Sla_lexer.Symbol (Sla_lexer.Plus | Sla_lexer.L_brace)
         when had_lifetime -> ()
       | _ ->
           let super_name = parse_trait_path st in
           let super_name =
             match st.mod_prefix with
             | Some prefix
               when (not (String.contains super_name ':'))
                    && not
                         (List.mem super_name
                            [ "Add"; "Sub"; "Mul"; "Div"; "Rem";
                              "Neg"; "Not"; "AddAssign"; "SubAssign";
                              "MulAssign"; "DivAssign"; "RemAssign";
                              "BitAnd"; "BitOr"; "BitXor"; "Shl";
                              "Shr"; "Display"; "Debug"; "Default";
                              "Clone"; "Copy"; "PartialEq"; "Eq";
                              "PartialOrd"; "Ord"; "Hash"; "Drop";
                              "From"; "Into"; "Iterator"; "Deref";
                              "DerefMut"; "Index"; "IndexMut";
                              "Sized"; "Send"; "Sync" ]) ->
                 prefix ^ "__" ^ super_name
             | _ -> super_name
           in
           if accept_sym st Sla_lexer.Less_than then begin
             ignore (parse_ty_args st);
             expect_gt st "supertrait type arguments";
             Sla_error.warn sp
               (Printf.sprintf
                  "supertrait '%s' type arguments are not checked against impls yet (trait name recorded only)"
                  super_name)
           end;
           supers := super_name :: !supers);
      if accept_sym st Sla_lexer.Plus then bounds ()
    in
    bounds ()
  end;
  let supers = List.rev !supers in
  expect_sym st Sla_lexer.L_brace "'{' after trait name";
  let saved_tparams = saved_tparams0 in
  st.tparams <- tparams @ saved_tparams;
  let methods = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | _ ->
        (match accept_assoc_item st with
         | Some marker ->
             methods := marker :: !methods;
             loop ()
         | None ->
          let (m, has_self) =
            match parse_assoc_const_opt st with
            | Some (Some m) -> (m, No_self)
            | Some None ->
                parse_method ~trait_ctx:true ~proto_ok:true st
            | None ->
                parse_method ~trait_ctx:true ~proto_ok:true st
          in
          methods :=
            ( { m with
                ftparams =
                  tparams
                  @ List.filter
                      (fun tp -> not (List.mem tp tparams))
                      m.ftparams },
              has_self )
            :: !methods;
          ignore (accept_sym st Sla_lexer.Semicolon);
          loop ())
  in
  loop ();
  st.tparams <- saved_tparams;
  ignore (accept_sym st Sla_lexer.Semicolon);
  let super_markers =
    (* work-a 60/66: a generic trait records its parameter
       names on a marker method ([ftparams]), so the lowering
       can zip them with an impl's trait arguments when
       inheriting default bodies.  Stripped by
       [Sla_lower.slabob_self_assoc_rewrite]. *)
    (if tparams = [] then []
     else
       [ ( { fname = "__slabob_trait_params"; ftparams = tparams;
             params = []; ret_ty = Prim Sa_types.Void;
             ret_borrow_origin = None;
             body = { stmts = []; tail = None };
             is_extern = false; is_proto = true;
             is_variadic = false; va_name = None; fcaps = None;
             ffails = None; is_async = false; fpub = false;
             fno_mangle = false; fspan = sp },
           No_self ) ])
    @ List.map
      (fun super_name ->
         ( { fname = "__bt_super_" ^ super_name; ftparams = [];
             params = []; ret_ty = Prim Sa_types.Void;
             ret_borrow_origin = None;
             body = { stmts = []; tail = None };
             is_extern = false; is_proto = true; is_variadic = false;
             va_name = None; fcaps = None; ffails = None;
             is_async = false; fpub = false; fno_mangle = false;
             fspan = sp },
           No_self ))
      supers
  in
  Impl
    { itype =
        (if tparams = [] then "__BtTrait_" ^ tname
         else "__SlabobTrait_" ^ tname);
      itype_args = [];
      imethods = super_markers @ List.rev !methods; ispan = sp }

let parse_const_decl st =
  let sp = span st in
  expect_kw st "const";
  let cname = expect_ident st "a const name" in
  expect_sym st Sla_lexer.Colon "':' after const name";
  let cty = parse_ty st in
  expect_sym st Sla_lexer.Equal "'=' in const declaration";
  let cvalue = parse_expr st in
  expect_sym st Sla_lexer.Semicolon "';' after const declaration";
  let cvalue =
    if st.rattle_compat then begin
      (* Slabob R6: register the declaration for later const
         evaluation and array lengths, and materialise the
         value when it calls a const fn ([const EPS: Real =
         rl(1e-7)]) or its type is outside the lowering's
         unit-8 const fold (tuple/struct/u128 consts).
         Plain scalar/array/slice consts keep their written
         form so the existing fold (with its overflow
         checks) still owns them. *)
      Sla_const_eval.register_const st.const_env ~path:[]
        { cname; cty; cvalue; cspan = sp };
      let needs_materialise =
        Sla_const_eval.mentions_const_fn st.const_env cvalue
        ||
        match cty with
        | Struct_ty _ | Generic_ty ("__SlaTuple", _) -> true
        | _ -> false
      in
      match try_const_eval st (Some cty) cvalue with
      | Some v ->
          st.const_locals <- (cname, v) :: st.const_locals;
          if needs_materialise then
            Sla_const_eval.expr_of_value ~ty:cty sp v
          else cvalue
      | None ->
          if needs_materialise then
            err st
              (Printf.sprintf
                 "const '%s' is not const-evaluable in the \
                  slabob subset"
                 cname)
          else cvalue
    end else cvalue
  in
  Const { cname; cty; cvalue; cspan = sp }

(* After [extern]: an optional ABI string (["C"] and
   ["C-unwind"], face8: the referee accepts any ABI name and
   treats C-unwind as a C ABI for variadics; this subset
   keeps other names loud), then either a block of prototypes
   ([extern "C" { fn f(...); ... }]) or a single function
   (prototype or definition).  Returns the declarations. *)
let parse_extern_rest ?(fno_mangle = false) st =
  (match kind st with
   | Sla_lexer.String_lit raw ->
       advance st;
       let abi = decode_string st raw in
       if abi <> "C" && abi <> "C-unwind" then
         unsupported st
           (Printf.sprintf
              "extern \"%s\" ABI (only \"C\" / \"C-unwind\")" abi)
   | _ -> ());
  (* [extern inline fn] (face1 A2): hint only, as at top
     level; an inline extern block stays rejected. *)
  let is_inline = accept_kw st "inline" in
  if is_inline && kind st = Sla_lexer.Symbol Sla_lexer.L_brace then
    err st
      "ExpectedDeclaration: 'inline' does not apply to an \
       extern block";
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.L_brace ->
      if fno_mangle then
        err st
          "@no_mangle on an extern block (prototypes only; annotate the definition instead)";
      advance st;
      let decls = ref [] in
      let rec loop () =
        match kind st with
        | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
        | Sla_lexer.Symbol Sla_lexer.At ->
            (* cap unit2: annotated extern prototype inside a
               block; the call site is charged like a direct
               annotated call (hidden token arguments). *)
            advance st;
            (match kind st with
             | Sla_lexer.Ident ("capability" | "fails") -> ()
             | _ ->
                 err st
                   "expected @capability/@fails in extern block");
            let (fcaps, ffails) = parse_contract_attrs st in
            ignore (accept_kw st "pub");
            let f = parse_func ~fcaps ~ffails st ~is_extern:true () in
            if not f.is_proto then
              err st
                "definitions are not allowed inside an extern \
                 block (prototypes only)";
            decls := Func f :: !decls;
            loop ()
        | Sla_lexer.Keyword "pub" ->
            advance st;
            let f = parse_func st ~is_extern:true () in
            if not f.is_proto then
              err st
                "definitions are not allowed inside an extern \
                 block (prototypes only)";
            decls := Func f :: !decls;
            loop ()
        | Sla_lexer.Keyword "fn" ->
            let f = parse_func st ~is_extern:true () in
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
      let f = parse_func ~fno_mangle st ~is_extern:true () in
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
  (* Concrete generic target ([@overload Box2<i32>], BI):
     the referee parses a full type here; monomorphization
     instantiates it and keys the operator methods by the
     mangled instantiation name. *)
  let itype_args =
    if accept_sym st Sla_lexer.Less_than then begin
      let args = parse_ty_args st in
      expect_sym st Sla_lexer.Greater_than
        "'>' after @overload target type arguments";
      args
    end else []
  in
  expect_sym st Sla_lexer.L_brace "'{' after @overload target";
  let methods = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | _ ->
        let msp = span st in
        (* cap unit2b: @overload methods may carry
           @capability/@fails before [fn], same spelling as
           impl methods; the operator dispatch call is
           charged like a direct annotated call. *)
        let (fcaps, ffails) =
          match kind st with
          | Sla_lexer.Symbol Sla_lexer.At ->
              advance st;
              (match kind st with
               | Sla_lexer.Ident ("capability" | "fails") ->
                   parse_contract_attrs st
               | _ ->
                   err st
                     "expected @capability/@fails before an \
                      @overload method")
          | _ -> (None, None)
        in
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
        let (params, variadic, prologue) = parse_params st in
        (match variadic with
         | Some _ -> unsupported st "variadic operator overloads"
         | None -> ());
        let (params, has_self) =
          match params with
          | (p : param) :: rest when p.pname = "self" ->
              if
                p.pty <> Struct_ty itype && p.pty <> Enum_ty itype
                && p.pty <> Generic_ty (itype, itype_args)
              then
                err st
                  (Printf.sprintf
                     "@overload %s self parameter must have type \
                      %s"
                     itype itype);
              (rest, Self_copy)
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
        let body =
          { body with stmts = prologue @ body.stmts }
        in
        methods :=
          ({ fname; ftparams = []; params; ret_ty; ret_borrow_origin;
             body; fpub = false;
             is_extern = false; is_proto = false; fno_mangle = false;
             is_variadic = false; va_name = None;
             fcaps; ffails; is_async = false; fspan = msp },
           has_self)
          :: !methods;
        ignore (accept_sym st Sla_lexer.Semicolon);
        loop ()
  in
  loop ();
  ignore (accept_sym st Sla_lexer.Semicolon);
  [ Impl { itype; itype_args; imethods = List.rev !methods; ispan = sp } ]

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

(* [@derive(...)] on a struct/enum (unit 21 S4d); synthesis
   lives in [Sla_derive] (shared with monomorphization).
   [Clone]/[Copy] generate no code; [Debug]/[PartialEq]/[Eq]/
   [Hash]/[Default] synthesize [debug]/[eq]/[hash]/[default]
   methods over the fields/payloads, recursing into container
   fields ([Vec]/array/[Box]/[RefCell]/[Option]/[Result]/
   slice/map/set).
   A generic struct/enum cannot synthesize at parse time (a
   [T] field compares differently per instantiation), so it
   emits a marker [impl] ([__derive_eq]/[__derive_debug]/
   [__derive_hash]/[__derive_default]/[__derive_copy]
   methods) that
   monomorphization expands per instantiation over the
   concrete field types, loudly rejecting instantiations
   whose fields fall outside the subset.  Other derive names,
   duplicates, and empty lists are loud errors, never silent
   no-ops. *)
let derive_ctx_of st : Sla_derive.ctx =
  { copy_field_ok =
      (fun ty ->
         (* Under [@rattle_compat;] the source derive was
            checked by Rattle (bob's [Spring { hz: Real,
            sag: V3 }] derives Copy over cross-module
            types this file cannot see); plain SLA requires
            the field type to have derived Copy earlier in
            the file. *)
         st.rattle_compat
         ||
         match ty with
         | Struct_ty n | Enum_ty n | Generic_ty (n, _) ->
             Hashtbl.mem st.copy_types n
         | _ -> false);
    opt_payload =
      (function
       | Generic_ty ("Option", [ t ]) -> Some t
       | _ -> None);
    res_payloads =
      (function
       | Generic_ty ("Result", [ t; e ]) -> Some (t, e)
       | _ -> None);
    opt_ty = (fun t -> Generic_ty ("Option", [ t ]));
    res_ty = (fun t e -> Generic_ty ("Result", [ t; e ]));
    some_pat = (fun _ b -> PSome [ b ]);
    none_pat = (fun _ -> PNone);
    ok_pat = (fun _ _ b -> POk [ b ]);
    err_pat = (fun _ _ b -> PErr [ b ]);
    some_ctor = (fun _ e -> Some_ctor e);
    none_ctor = (fun _ -> None_ctor);
    ok_ctor = (fun _ _ e -> Ok_ctor e);
    err_ctor = (fun _ _ e -> Err_ctor e) }

(* Marker impl for a generic struct/enum derive: placeholder
   bodies monomorphization expands per instantiation (see
   above); [__derive_copy] carries no method, only the
   per-instantiation [Copy] validation. *)
let derive_marker_impl sp tparams type_name default_tail names =
  let expr edesc = { edesc; espan = sp } in
  let marker fname params ret_ty tail has_self =
    ( { fname; ftparams = tparams; params; ret_ty;
        ret_borrow_origin = None;
        body = { stmts = []; tail = Some tail };
        fpub = false;
        is_extern = false; is_proto = false; fno_mangle = false; is_variadic = false;
        va_name = None; fcaps = None; ffails = None; is_async = false;
        fspan = sp },
      has_self )
  in
  let self_ty =
    Generic_ty (type_name, List.map (fun tp -> Ty_var tp) tparams)
  in
  let methods = ref [] in
  if Sla_derive.wants_eq names then
    methods :=
      marker "__derive_eq"
        [ { pname = "other"; pty = self_ty;
            pborrow = false; pref = false; pmut = false; pstr = false } ]
        (Prim Sa_types.I1) (expr (Bool_lit true)) Self_copy
      :: !methods;
  if List.mem "Debug" names then
    methods :=
      marker "__derive_debug" [] (Prim Sa_types.Ptr)
        (expr (String_lit "")) Self_copy
      :: !methods;
  if List.mem "Hash" names then
    methods :=
      marker "__derive_hash" [] (Prim Sa_types.I64)
        (expr (Int_lit ("0", None))) Self_copy
      :: !methods;
  if List.mem "Default" names then
    methods :=
      marker "__derive_default" [] self_ty default_tail No_self
      :: !methods;
  if List.mem "PartialOrd" names then
    methods :=
      marker "__derive_partialord"
        [ { pname = "other"; pty = self_ty;
            pborrow = false; pref = false; pmut = false; pstr = false } ]
        (Prim Sa_types.I1) (expr (Bool_lit true)) Self_copy
      :: !methods;
  if List.mem "Copy" names then
    methods :=
      marker "__derive_copy" [] (Prim Sa_types.Void)
        (expr (Int_lit ("0", None))) Self_copy
      :: !methods;
  match !methods with
  | [] -> []
  | ms -> [ Impl { itype = type_name; itype_args = []; imethods = List.rev ms; ispan = sp } ]

let synthesize_derive_impl st (sd : struct_decl) names =
  let derive_ctx = derive_ctx_of st in
  if List.mem "Copy" names then
    Hashtbl.replace st.copy_types sd.sname ();
  let sp = sd.sspan in
  if sd.stparams <> [] then begin
    Sla_derive.validate_fields derive_ctx sp ~kind:"struct"
      ~type_name:sd.sname ~variant:None sd.sfields names;
    let expr edesc = { edesc; espan = sp } in
    derive_marker_impl sp sd.stparams sd.sname
      (expr
         (Struct_lit
            ( sd.sname,
              List.map
                (fun (fname, _) -> (fname, expr (Int_lit ("0", None))))
                sd.sfields,
              None )))
      names
  end else
    match
      Sla_derive.synthesize_struct derive_ctx sp ~validate:true
        ~display:sd.sname ~self_name:sd.sname
        ~self_ty:(Struct_ty sd.sname) ~fields:sd.sfields names
    with
    | [] -> []
    | ms -> [ Impl { itype = sd.sname; itype_args = []; imethods = ms; ispan = sp } ]

let synthesize_derive_enum_impl st (ed : enum_decl) names =
  let derive_ctx = derive_ctx_of st in
  if List.mem "Copy" names then
    Hashtbl.replace st.copy_types ed.ename ();
  if ed.etparams <> [] then begin
    List.iter
      (fun (v : enum_variant) ->
         Sla_derive.validate_fields derive_ctx ed.espan
           ~kind:"enum" ~type_name:ed.ename
           ~variant:(Some v.vname) v.vfields names)
      ed.evariants;
    if List.mem "Default" names && ed.evariants = [] then
      Sla_error.error ed.espan
        (Printf.sprintf
           "@derive(Default) on enum '%s': an empty enum has no \
            default variant in the sla unit 21 S4d derive subset"
           ed.ename);
    let expr edesc = { edesc; espan = ed.espan } in
    let default_tail =
      match ed.evariants with
      | v :: _ ->
          expr
            (Enum_lit
               ( ed.ename, v.vname,
                 List.map
                   (fun (fname, _) ->
                      (fname, expr (Int_lit ("0", None))))
                   v.vfields ))
      | [] -> expr (Int_lit ("0", None))
    in
    derive_marker_impl ed.espan ed.etparams ed.ename default_tail
      names
  end else
    match Sla_derive.synthesize_enum derive_ctx ed names with
    | [] -> []
    | ms -> [ Impl { itype = ed.ename; itype_args = []; imethods = ms; ispan = ed.espan } ]

let parse_derive_decl st =
  expect_sym st Sla_lexer.L_paren "'(' after @derive";
  (* Face5 (referee derive surface): derive names match
     case-insensitively (lowering_rules.deriveNameMatches),
     [eq] is the referee spelling of the equality derive
     (structHasDerive: [eq] also matches a [PartialEq]
     derive), and an unrecognised name is a language-neutral
     annotation (test_unit_derive_component: @derive(Alpha)
     carries no semantics), not an error.  [ord]/[PartialOrd]/
     [Ord] are recognised by the referee (lexicographic
     ordering, structHasDerive: [ord] also matches a
     [PartialOrd] derive); slabob P0-B synthesised them for
     structs under [@rattle_compat;] and Z1 (2026-12-28,
     user order: every original Zig feature) lifts the
     rattle gate -- native [@derive(ord)] synthesises the
     same [lt]/[le]/[gt]/[ge] methods (see Sla_derive), and
     enums order by variant then payload. *)
  let canonical name =
    match String.lowercase_ascii name with
    | "clone" -> Some "Clone"
    | "debug" -> Some "Debug"
    | "partialeq" -> Some "PartialEq"
    | "eq" -> Some "Eq"
    | "hash" -> Some "Hash"
    | "default" -> Some "Default"
    | "copy" -> Some "Copy"
    | "drop" -> Some "Drop"
    | "ord" | "partialord" -> Some "PartialOrd"
    | _ -> None
  in
  let names = ref [] in
  let raw_names = ref [] in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_paren -> advance st
    | Sla_lexer.Ident name ->
        advance st;
        raw_names := name :: !raw_names;
        (match canonical name with
         | Some canon ->
             if List.mem canon !names then
               err st
                 (Printf.sprintf
                    "Redeclaration: duplicate @derive(%s) in sla \
                     unit 21 S4d"
                    name);
             names := canon :: !names
         | None -> ());
        ignore (accept_sym st Sla_lexer.Comma);
        loop ()
    | _ ->
        err st
          (Printf.sprintf
             "expected a derive name in @derive(...), found %s"
             (Sla_lexer.describe (cur st)))
  in
  loop ();
  (* #[derive(...)] bracket closes before the declaration *)
  ignore (accept_sym st Sla_lexer.R_bracket);
  if !raw_names = [] then
    err st "@derive() with no derive name is not in the sla unit 21 S4d subset";
  ignore (accept_kw st "pub");
  let names =
    (* S4c app bodies spell it @derive(copy): a sole lowercase
       [copy] is a no-op marker (struct values already copy by
       value), distinct from S4d @derive(Copy)
       validation/synthesis; mixed with other derives it is
       the Copy derive (referee @derive(copy, eq, ...)). *)
    if !raw_names = [ "copy" ] then []
    else List.filter (fun n -> n <> "Drop") !names
  in
  match kind st with
  | Sla_lexer.Keyword "struct" -> (
      match parse_struct_decl st with
      | Struct sd as decl -> decl :: synthesize_derive_impl st sd names
      | _ -> assert false)
  | Sla_lexer.Keyword "enum" -> (
      match parse_enum_decl st with
      | Enum ed as decl ->
          decl :: synthesize_derive_enum_impl st ed names
      | _ -> assert false)
  | Sla_lexer.Keyword "union" -> (
      (* Z1: a union derives only Clone/Copy (the Rust
         rule; field-wise eq/hash/debug/order over
         overlapping fields would read the inactive arm).
         Union values already copy shallowly and are never
         dropped field-wise, so both are markers. *)
      match parse_union_decl st with
      | Struct sd as decl ->
          List.iter
            (fun n ->
               if n <> "Clone" && n <> "Copy" then
                 err st
                   (Printf.sprintf
                      "@derive(%s) on union '%s' is not in the \
                       sla subset (unions derive only Clone/Copy)"
                      n sd.sname))
            names;
          if List.mem "Copy" names then
            Hashtbl.replace st.copy_types sd.sname ();
          [ decl ]
      | _ -> assert false)
  | _ ->
      err st
        (Printf.sprintf
           "expected 'struct', 'union' or 'enum' after \
            @derive(...), found %s"
           (Sla_lexer.describe (cur st)))

(* Capability contract attributes (muse 84677/84954, bear
   85048 spelling): [@capability(fs, net)] / [@capability(none)]
   and [@fails(io, net)] / [@fails(none)] stack before a [fn]
   (either order, each at most once).  These are builtin
   attribute macros: they only annotate the declaration; the
   lowering turns them into hidden linear token parameters,
   contract registrations and [assume]/[handle] provenance.
   A user macro may not reuse these names (see parse_macro_decl
   guard in lower_program) and may not generate the nodes. *)

(* [mod name { ... }] (BI using static extension, mirroring
   the referee parseModuleDeclInto): each function registers
   under the mangled symbol [prefix__name] with its [pub]
   flag recorded, so [using prefix;] can resolve extension
   calls to it.  Slabob R5-B: a module may hold every
   declaration kind (bob's [pub mod cold] traits/impls,
   [mod heat] functions with [use] lines, structs/enums/
   consts in inline modules); declaration names mangle
   under the module prefix exactly like functions, and
   [use]/[type] alias/[static] lines are recorded-skipped
   (the whole-program module resolver reads them from the
   token stream).  References inside the module body keep
   their written names; Sla_rattle_mod resolves them
   against the module scope in whole-program builds, and
   in single-module feed they resolve flat as before. *)
(* Slabob r8a: [type Name<T> = RHS;] parses for real; the
   monomorphizer expands resolvable aliases. *)
let parse_type_alias_decl st : decl =
  let aspan = span st in
  expect_kw st "type";
  let aname = expect_ident st "a type alias name" in
  let atparams = parse_tparams st in
  (* where-clause bounds are dropped like tparam bounds *)
  if accept_kw st "where" then begin
    let depth = ref 0 in
    let rec go () =
      match kind st with
      | Sla_lexer.Symbol Sla_lexer.Equal when !depth = 0 -> ()
      | Sla_lexer.Symbol
          (Sla_lexer.Less_than | Sla_lexer.L_paren
          | Sla_lexer.L_bracket) ->
          incr depth; advance st; go ()
      | Sla_lexer.Symbol
          (Sla_lexer.Greater_than | Sla_lexer.R_paren
          | Sla_lexer.R_bracket) ->
          decr depth; advance st; go ()
      | Sla_lexer.Eof -> err st "unterminated type alias"
      | _ -> advance st; go ()
    in
    go ()
  end;
  expect_sym st Sla_lexer.Equal "'=' in a type alias";
  let saved = st.tparams in
  st.tparams <- atparams @ saved;
  let arhs =
    try parse_ty st
    with e ->
      st.tparams <- saved;
      raise e
  in
  st.tparams <- saved;
  expect_sym st Sla_lexer.Semicolon "';' after a type alias";
  Type_alias { aname; atparams; arhs; aspan }

let rec parse_mod_decl st prefix : decl list =
  expect_kw st "mod";
  let name = expect_ident st "a module name" in
  let prefix =
    match prefix with None -> name | Some p -> p ^ "__" ^ name
  in
  (* slabob P0-H: [mod name;] is a file module declaration;
     recorded and skipped in single-module feed (whole-program
     linking loads the file). *)
  if accept_sym st Sla_lexer.Semicolon then []
  else begin
  expect_sym st Sla_lexer.L_brace "'{' after module name";
  let decls = ref [] in
  let peek1 () =
    st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
      .Sla_lexer.kind
  in
  (* Recorded-skip to the semicolon at bracket depth zero
     (the [skip_recorded_decl] shape, defined below). *)
  let skip_to_semi what =
    let depth = ref 0 in
    let rec go () =
      match kind st with
      | Sla_lexer.Eof -> err st ("unterminated " ^ what ^ " declaration")
      | Sla_lexer.Symbol Sla_lexer.Semicolon when !depth = 0 ->
          advance st
      | Sla_lexer.Symbol
          (Sla_lexer.L_paren | Sla_lexer.L_brace | Sla_lexer.L_bracket) ->
          incr depth; advance st; go ()
      | Sla_lexer.Symbol
          (Sla_lexer.R_paren | Sla_lexer.R_brace | Sla_lexer.R_bracket) ->
          decr depth; advance st; go ()
      | _ -> advance st; go ()
    in
    go ()
  in
  let starts_with pre str =
    String.length str >= String.length pre
    && String.sub str 0 (String.length pre) = pre
  in
  let mangle_decl = function
    | Func f when not f.is_extern ->
        Func { f with fname = prefix ^ "__" ^ f.fname }
    | Struct sd -> Struct { sd with sname = prefix ^ "__" ^ sd.sname }
    | Enum ed -> Enum { ed with ename = prefix ^ "__" ^ ed.ename }
    | Const cd -> Const { cd with cname = prefix ^ "__" ^ cd.cname }
    | Macro md -> Macro { md with mname = prefix ^ "__" ^ md.mname }
    | Type_alias ad ->
        Type_alias { ad with aname = prefix ^ "__" ^ ad.aname }
    | Impl im ->
        if
          starts_with "__BtTrait_" im.itype
          || starts_with "__SlabobTrait_" im.itype
          || starts_with "__SlabobBuiltin_" im.itype
          || String.contains im.itype ':'
        then Impl im
        else Impl { im with itype = prefix ^ "__" ^ im.itype }
    | d -> d
  in
  let add ds =
    decls := List.rev_append (List.map mangle_decl ds) !decls
  in
  let rec loop () =
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.R_brace -> advance st
    | Sla_lexer.Symbol Sla_lexer.Semicolon -> advance st; loop ()
    | Sla_lexer.Keyword "mod" ->
        decls :=
          List.rev_append (parse_mod_decl st (Some prefix)) !decls;
        ignore (accept_sym st Sla_lexer.Semicolon);
        loop ()
    | Sla_lexer.Keyword "pub"
      when peek1 () = Sla_lexer.Keyword "mod" ->
        advance st;
        decls :=
          List.rev_append (parse_mod_decl st (Some prefix)) !decls;
        ignore (accept_sym st Sla_lexer.Semicolon);
        loop ()
    | Sla_lexer.Ident "use" -> skip_to_semi "use"; loop ()
    | Sla_lexer.Keyword "pub" when peek1 () = Sla_lexer.Ident "use" ->
        skip_to_semi "pub use"; loop ()
    | Sla_lexer.Keyword "type" ->
        add [ parse_type_alias_decl st ]; loop ()
    | Sla_lexer.Keyword "pub"
      when peek1 () = Sla_lexer.Keyword "type" ->
        advance st; add [ parse_type_alias_decl st ]; loop ()
    | Sla_lexer.Ident "static" -> skip_to_semi "static"; loop ()
    | Sla_lexer.Keyword "pub"
      when peek1 () = Sla_lexer.Ident "static" ->
        skip_to_semi "static"; loop ()
    | Sla_lexer.Ident "ghost" ->
        Sla_error.warn (span st)
          "ghost block is skipped; proofs are not checked \
           (proof omitted)";
        advance st;
        expect_sym st Sla_lexer.L_brace "'{' after ghost";
        let depth = ref 1 in
        while !depth > 0 do
          (match kind st with
           | Sla_lexer.Eof -> err st "unterminated ghost block"
           | Sla_lexer.Symbol Sla_lexer.L_brace -> incr depth
           | Sla_lexer.Symbol Sla_lexer.R_brace -> decr depth
           | _ -> ());
          advance st
        done;
        ignore (accept_sym st Sla_lexer.Semicolon);
        loop ()
    | Sla_lexer.Symbol Sla_lexer.Hash ->
        advance st;
        ignore (accept_sym st Sla_lexer.Bang);
        expect_sym st Sla_lexer.L_bracket "'[' after '#'";
        let aname =
          match kind st with
          | Sla_lexer.Ident n | Sla_lexer.Keyword n -> advance st; n
          | _ -> err st "expected an attribute name after '#['"
        in
        (match aname with
         | "derive" ->
             let saved_prefix = st.mod_prefix in
             st.mod_prefix <- Some prefix;
             add (parse_derive_decl st);
             st.mod_prefix <- saved_prefix
         | "inline" | "cold" | "unconfined" | "total" | "allow"
         | "must_use"
         | "global_allocator" | "targets" ->
             if accept_sym st Sla_lexer.L_paren then begin
               let depth = ref 1 in
               while !depth > 0 do
                 (match kind st with
                  | Sla_lexer.Eof ->
                      err st "unterminated attribute arguments"
                  | Sla_lexer.Symbol Sla_lexer.L_paren -> incr depth
                  | Sla_lexer.Symbol Sla_lexer.R_paren -> decr depth
                  | _ -> ());
                 advance st
               done
             end;
             expect_sym st Sla_lexer.R_bracket "']' after attribute"
         | other ->
             err st
               (Printf.sprintf
                  "unknown attribute #[%s] is not in the sla subset \
                   (known: inline/cold/unconfined/total/derive/allow)"
                  other));
        loop ()
    | _ -> decl_route ()
  and decl_route () =
    let saved_prefix = st.mod_prefix in
    st.mod_prefix <- Some prefix;
    let inline_rest is_pub =
      match kind st with
      | Sla_lexer.Keyword "fn" ->
          [ Func (parse_func ~is_pub st ~is_extern:false ()) ]
      | Sla_lexer.Keyword "async" ->
          advance st;
          [ Func
              (parse_func ~is_pub st ~is_extern:false ~is_async:true
                 ()) ]
      | _ ->
          err st
            (Printf.sprintf
               "expected 'fn' after 'inline' inside module '%s', \
                found %s"
               prefix (Sla_lexer.describe (cur st)))
    in
    let const_route is_pub =
      (* [pub const fn] / [const fn]: const is a hint here *)
      if peek1 () = Sla_lexer.Keyword "fn" then begin
        advance st;
        [ Func (parse_func ~is_pub st ~is_extern:false ()) ]
      end else [ parse_const_decl st ]
    in
    let ds =
      match kind st with
      | Sla_lexer.Keyword "pub" -> (
          advance st;
          match kind st with
          | Sla_lexer.Keyword "fn" ->
              [ Func (parse_func ~is_pub:true st ~is_extern:false ()) ]
          | Sla_lexer.Keyword "async" ->
              advance st;
              [ Func
                  (parse_func ~is_pub:true st ~is_extern:false
                     ~is_async:true ()) ]
          | Sla_lexer.Keyword "struct" -> [ parse_struct_decl st ]
          | Sla_lexer.Keyword "union" -> [ parse_union_decl st ]
          | Sla_lexer.Keyword "enum" -> [ parse_enum_decl st ]
          | Sla_lexer.Keyword "impl" -> [ parse_impl_decl st ]
          | Sla_lexer.Keyword "trait" -> [ parse_trait_decl st ]
          | Sla_lexer.Keyword "const" -> const_route true
          | Sla_lexer.Keyword "macro" -> [ parse_macro_decl st ]
          | Sla_lexer.Keyword "extern" -> parse_extern_rest st
          | Sla_lexer.Keyword "inline" -> advance st; inline_rest true
          | _ ->
              err st
                (Printf.sprintf
                   "expected a declaration after 'pub' inside \
                    module '%s', found %s"
                   prefix (Sla_lexer.describe (cur st))))
      | Sla_lexer.Keyword "fn" ->
          [ Func (parse_func st ~is_extern:false ()) ]
      | Sla_lexer.Keyword "async" ->
          advance st;
          [ Func (parse_func st ~is_extern:false ~is_async:true ()) ]
      | Sla_lexer.Keyword "struct" -> [ parse_struct_decl st ]
      | Sla_lexer.Keyword "union" -> [ parse_union_decl st ]
      | Sla_lexer.Keyword "enum" -> [ parse_enum_decl st ]
      | Sla_lexer.Keyword "impl" -> [ parse_impl_decl st ]
      | Sla_lexer.Keyword "trait" -> [ parse_trait_decl st ]
      | Sla_lexer.Keyword "const" -> const_route false
      | Sla_lexer.Keyword "macro" -> [ parse_macro_decl st ]
      | Sla_lexer.Keyword "extern" -> parse_extern_rest st
      | Sla_lexer.Keyword "inline" -> advance st; inline_rest false
      | Sla_lexer.Keyword "using" ->
          let sp = span st in
          advance st;
          let p = parse_using_path st in
          [ Using (p, sp) ]
      | _ ->
          err st
            (Printf.sprintf
               "expected a declaration inside module '%s', found %s"
               prefix (Sla_lexer.describe (cur st)))
    in
    st.mod_prefix <- saved_prefix;
    add ds;
    ignore (accept_sym st Sla_lexer.Semicolon);
    loop ()
  in
  loop ();
  ignore (accept_sym st Sla_lexer.Semicolon);
  List.rev !decls
  end
(* Shader sub-parser (BH, referee J-1): consumes
   [shader Name { ... }] after [@sublanguage shader;]
   registered the kind.  Grammar mirrors the referee
   sublanguage_shader schema: [priority N;], [@global struct
   G { f: ty; ... }], [@input]/[@param] fields, [@const]
   comptime literals, [var] fields, and [init]/[vertex]/
   [fragment] stage blocks of assignments and [if]s. *)
let shader_ty_of_name = function
  | "f32" | "float" -> Some Sh_float
  | "i32" | "int" -> Some Sh_int
  | "u32" | "uint" -> Some Sh_uint
  | "bool" -> Some Sh_bool
  | "vec2" -> Some Sh_vec2
  | "vec3" -> Some Sh_vec3
  | "vec4" -> Some Sh_vec4
  | "mat3" -> Some Sh_mat3
  | "mat4" -> Some Sh_mat4
  | "sampler2D" -> Some Sh_sampler2d
  | _ -> None

let parse_shader_ty st =
  match kind st with
  | Sla_lexer.Ident name ->
      (match shader_ty_of_name name with
       | Some ty -> advance st; ty
       | None ->
           err st
             (Printf.sprintf
                "SyntaxError: `%s` is not a shader type" name))
  | _ ->
      err st
        (Printf.sprintf "expected a shader type, found %s"
           (Sla_lexer.describe (cur st)))

let parse_shader_field st =
  let shfname = expect_ident st "a shader field name" in
  expect_sym st Sla_lexer.Colon "':' after shader field name";
  let shfty = parse_shader_ty st in
  { shfname; shfty }

let shader_int_of_lexeme st lexeme =
  let clean =
    let b = Buffer.create (String.length lexeme) in
    String.iter (fun c -> if c <> '_' then Buffer.add_char b c) lexeme;
    Buffer.contents b
  in
  match Int64.of_string_opt clean with
  | Some v -> v
  | None ->
      err st
        (Printf.sprintf
           "Overflow: shader integer literal `%s` is outside the \
            i64 range"
           lexeme)

let rec parse_shader_literal st =
  match kind st with
  | Sla_lexer.Int_lit lexeme ->
      advance st;
      Sh_lit_int (shader_int_of_lexeme st lexeme)
  | Sla_lexer.Float_lit lexeme ->
      advance st;
      (match float_lit_of_lexeme lexeme with
       | Some (v, _) -> Sh_lit_float v
       | None ->
           err st
             (Printf.sprintf
                "SyntaxError: bad shader float literal `%s`" lexeme))
  | Sla_lexer.Ident "true" -> advance st; Sh_lit_bool true
  | Sla_lexer.Ident "false" -> advance st; Sh_lit_bool false
  | Sla_lexer.Symbol Sla_lexer.Minus ->
      advance st;
      (match parse_shader_literal st with
       | Sh_lit_int v -> Sh_lit_int (Int64.neg v)
       | Sh_lit_float v -> Sh_lit_float (-.v)
       | Sh_lit_bool _ ->
           err st "SyntaxError: cannot negate a shader bool literal")
  | _ ->
      err st
        (Printf.sprintf
           "expected a shader literal, found %s"
           (Sla_lexer.describe (cur st)))

let shader_infix = function
  | Sla_lexer.Symbol Sla_lexer.Pipe_pipe -> Some (Sh_or, 1)
  | Sla_lexer.Symbol Sla_lexer.Amp_amp -> Some (Sh_and, 2)
  | Sla_lexer.Symbol Sla_lexer.Equal_equal -> Some (Sh_eq, 3)
  | Sla_lexer.Symbol Sla_lexer.Bang_equal -> Some (Sh_ne, 3)
  | Sla_lexer.Symbol Sla_lexer.Less_than -> Some (Sh_lt, 4)
  | Sla_lexer.Symbol Sla_lexer.Less_equal -> Some (Sh_le, 4)
  | Sla_lexer.Symbol Sla_lexer.Greater_than -> Some (Sh_gt, 4)
  | Sla_lexer.Symbol Sla_lexer.Greater_equal -> Some (Sh_ge, 4)
  | Sla_lexer.Symbol Sla_lexer.Plus -> Some (Sh_add, 5)
  | Sla_lexer.Symbol Sla_lexer.Minus -> Some (Sh_sub, 5)
  | Sla_lexer.Symbol Sla_lexer.Asterisk -> Some (Sh_mul, 6)
  | Sla_lexer.Symbol Sla_lexer.Slash -> Some (Sh_div, 6)
  | Sla_lexer.Symbol Sla_lexer.Percent -> Some (Sh_mod, 6)
  | _ -> None

let rec parse_shader_expr st = parse_shader_binary st 0

and parse_shader_binary st min_prec =
  let lhs = ref (parse_shader_unary st) in
  let rec loop () =
    match shader_infix (kind st) with
    | Some (op, prec) when prec >= min_prec ->
        advance st;
        let rhs = parse_shader_binary st (prec + 1) in
        lhs := Sh_binary (op, !lhs, rhs);
        loop ()
    | _ -> ()
  in
  loop ();
  !lhs

and parse_shader_unary st =
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Minus ->
      advance st; Sh_neg (parse_shader_unary st)
  | Sla_lexer.Symbol Sla_lexer.Bang ->
      advance st; Sh_not (parse_shader_unary st)
  | _ -> parse_shader_postfix st

and parse_shader_postfix st =
  let expr = ref (parse_shader_primary st) in
  while accept_sym st Sla_lexer.Dot do
    let field = expect_ident st "a shader member name after '.'" in
    if field = "get"
       && kind st = Sla_lexer.Symbol Sla_lexer.L_paren
    then begin
      advance st;
      let uv = parse_shader_expr st in
      expect_sym st Sla_lexer.R_paren "')' after sampler coordinates";
      expr := Sh_sample (!expr, uv)
    end else
      expr := Sh_member (!expr, field)
  done;
  !expr

and parse_shader_primary st =
  match kind st with
  | Sla_lexer.Int_lit lexeme ->
      advance st;
      Sh_int_lit (shader_int_of_lexeme st lexeme)
  | Sla_lexer.Float_lit lexeme ->
      advance st;
      (match float_lit_of_lexeme lexeme with
       | Some (v, _) -> Sh_float_lit v
       | None ->
           err st
             (Printf.sprintf
                "SyntaxError: bad shader float literal `%s`" lexeme))
  | Sla_lexer.Symbol Sla_lexer.L_paren ->
      advance st;
      let inner = parse_shader_expr st in
      expect_sym st Sla_lexer.R_paren "')' after shader expression";
      inner
  | Sla_lexer.Ident "true" -> advance st; Sh_bool_lit true
  | Sla_lexer.Ident "false" -> advance st; Sh_bool_lit false
  | Sla_lexer.Ident name ->
      advance st;
      if accept_sym st Sla_lexer.L_paren then begin
        let args = ref [] in
        if kind st <> Sla_lexer.Symbol Sla_lexer.R_paren then begin
          let rec collect () =
            args := parse_shader_expr st :: !args;
            if accept_sym st Sla_lexer.Comma then collect ()
          in
          collect ()
        end;
        expect_sym st Sla_lexer.R_paren "')' after shader arguments";
        let args = List.rev !args in
        match shader_ty_of_name name with
        | Some ty -> Sh_construct (ty, args)
        | None -> Sh_call (name, args)
      end else
        Sh_ident name
  | _ ->
      err st
        (Printf.sprintf
           "SyntaxError: expected a shader expression, found %s"
           (Sla_lexer.describe (cur st)))

let rec parse_shader_stmt st =
  if accept_kw st "if" then begin
    let cond = parse_shader_expr st in
    Sh_if (cond, parse_shader_block st)
  end else begin
    let target = parse_shader_expr st in
    expect_sym st Sla_lexer.Equal "'=' in shader assignment";
    let value = parse_shader_expr st in
    expect_sym st Sla_lexer.Semicolon "';' after shader assignment";
    Sh_assign (target, value)
  end

and parse_shader_block st =
  expect_sym st Sla_lexer.L_brace "'{' to open a shader stage block";
  let stmts = ref [] in
  while kind st <> Sla_lexer.Symbol Sla_lexer.R_brace
        && kind st <> Sla_lexer.Eof
  do
    stmts := parse_shader_stmt st :: !stmts
  done;
  expect_sym st Sla_lexer.R_brace "'}' to close a shader stage block";
  List.rev !stmts

let parse_shader_decl st =
  let shspan = span st in
  ignore (expect_ident st "the shader kind name");
  let shname = expect_ident st "a shader name" in
  expect_sym st Sla_lexer.L_brace "'{' after shader name";
  let priority = ref None in
  let globals = ref [] in
  let inputs = ref [] in
  let params = ref [] in
  let consts = ref [] in
  let vars = ref [] in
  let init = ref [] in
  let vertex = ref [] in
  let fragment = ref [] in
  while kind st <> Sla_lexer.Symbol Sla_lexer.R_brace
        && kind st <> Sla_lexer.Eof
  do
    match kind st with
    | Sla_lexer.Symbol Sla_lexer.At ->
        advance st;
        if accept_kw st "const" then begin
          let field = parse_shader_field st in
          expect_sym st Sla_lexer.Equal "'=' in shader @const";
          let shcvalue = parse_shader_literal st in
          expect_sym st Sla_lexer.Semicolon "';' after shader @const";
          consts :=
            { shcname = field.shfname; shcty = field.shfty; shcvalue }
            :: !consts
        end else begin
          let qual = expect_ident st "a shader qualifier after '@'" in
          match qual with
          | "global" ->
              expect_kw st "struct";
              let shgname =
                expect_ident st "a shader @global struct name"
              in
              expect_sym st Sla_lexer.L_brace
                "'{' after shader @global struct name";
              let fields = ref [] in
              while kind st <> Sla_lexer.Symbol Sla_lexer.R_brace
                    && kind st <> Sla_lexer.Eof
              do
                fields := parse_shader_field st :: !fields;
                expect_sym st Sla_lexer.Semicolon
                  "';' after shader @global field"
              done;
              expect_sym st Sla_lexer.R_brace
                "'}' after shader @global struct";
              globals :=
                { shgname; shgfields = List.rev !fields } :: !globals
          | "input" ->
              inputs := parse_shader_field st :: !inputs;
              expect_sym st Sla_lexer.Semicolon
                "';' after shader @input"
          | "param" ->
              params := parse_shader_field st :: !params;
              expect_sym st Sla_lexer.Semicolon
                "';' after shader @param"
          | other ->
              err st
                (Printf.sprintf
                   "SyntaxError: `@%s` is not a shader qualifier"
                   other)
        end
    | Sla_lexer.Keyword "var" ->
        advance st;
        vars := parse_shader_field st :: !vars;
        expect_sym st Sla_lexer.Semicolon "';' after shader var"
    | Sla_lexer.Ident "priority" ->
        advance st;
        (match kind st with
         | Sla_lexer.Int_lit lexeme ->
             advance st;
             priority := Some (shader_int_of_lexeme st lexeme)
         | _ ->
             err st "expected an integer shader priority");
        expect_sym st Sla_lexer.Semicolon "';' after shader priority"
    | Sla_lexer.Ident "init" ->
        advance st;
        init := !init @ parse_shader_block st
    | Sla_lexer.Ident "vertex" ->
        advance st;
        vertex := !vertex @ parse_shader_block st
    | Sla_lexer.Ident "fragment" ->
        advance st;
        fragment := !fragment @ parse_shader_block st
    | _ ->
        err st
          (Printf.sprintf
             "SyntaxError: expected a shader member, found %s"
             (Sla_lexer.describe (cur st)))
  done;
  expect_sym st Sla_lexer.R_brace "'}' after shader declaration";
  Shader
    { shname;
      shpriority = !priority;
      shglobals = List.rev !globals;
      shinputs = List.rev !inputs;
      shparams = List.rev !params;
      shconsts = List.rev !consts;
      shvars = List.rev !vars;
      shinit = !init;
      shvertex = !vertex;
      shfragment = !fragment;
      shspan }

(* [inline fn] / [inline async fn] (face1 A2): the referee
   records [is_inline] as an optimization hint on the same
   function declaration; no AST/lowering distinction exists
   here, so the hint is accepted and dropped.  [inline] on
   struct/impl/macro keeps the referee's named rejections. *)
let parse_inline_rest ?(is_pub = false) st : decl list =
  match kind st with
  | Sla_lexer.Keyword "fn" ->
      let f = parse_func ~is_pub st ~is_extern:false () in
      ignore (accept_sym st Sla_lexer.Semicolon);
      [ Func f ]
  | Sla_lexer.Keyword "async" ->
      advance st;
      let f =
        parse_func ~is_pub st ~is_extern:false ~is_async:true ()
      in
      ignore (accept_sym st Sla_lexer.Semicolon);
      [ Func f ]
  | Sla_lexer.Keyword "struct" ->
      err st
        "InlineStructNotAllowed: 'inline' declarations are not \
         allowed on a struct (write plain 'struct')"
  | Sla_lexer.Keyword "impl" ->
      err st
        "InlineImplNotAllowed: 'inline' declarations are not \
         allowed on an impl (write plain 'impl')"
  | Sla_lexer.Keyword "macro" ->
      err st
        "InlineMacroNotAllowed: 'inline' declarations are not \
         allowed on a macro (a macro declaration takes no \
         'inline' prefix; write plain 'macro')"
  | _ ->
      err st
        (Printf.sprintf
           "ExpectedDeclaration: expected 'fn' after 'inline', \
            found %s"
           (Sla_lexer.describe (cur st)))

(* slabob P0-G: skip a declaration this frontend records but
   does not model ([type X = ...;] alias, [pub use ...;]
   re-export, [static X: T = ...;] global): consume to the
   semicolon at bracket depth zero (array types carry their
   own [;] inside brackets).  The alias name itself is
   registered by [scan_type_surface_array], so uses of it
   parse as an opaque struct type; the right-hand side is
   not modelled and whole-program linking owns it. *)
let skip_recorded_decl st what =
  let depth = ref 0 in
  let rec go () =
    match kind st with
    | Sla_lexer.Eof -> err st ("unterminated " ^ what ^ " declaration")
    | Sla_lexer.Symbol Sla_lexer.Semicolon when !depth = 0 ->
        advance st
    | Sla_lexer.Symbol
        (Sla_lexer.L_paren | Sla_lexer.L_brace | Sla_lexer.L_bracket) ->
        incr depth; advance st; go ()
    | Sla_lexer.Symbol
        (Sla_lexer.R_paren | Sla_lexer.R_brace | Sla_lexer.R_bracket) ->
        decr depth; advance st; go ()
    | _ -> advance st; go ()
  in
  go ()

let rec parse_decl st : decl list =
  let sp = span st in
  match kind st with
  | Sla_lexer.Symbol Sla_lexer.Semicolon ->
      (* slabob: empty item, e.g. the [;] after an item-position
         macro invocation [exact_f64!(u8, u16);] once expanded *)
      advance st;
      if kind st = Sla_lexer.Eof then [] else parse_decl st
  | Sla_lexer.Symbol Sla_lexer.Hash ->
      (* slabob Rattle attributes #[...] (2026-12-27): known
         markers are accepted and recorded by name; semantics:
         inline(never/always)/cold = layout hints (never is the
         volume wall, recorded for emit), unconfined = effect
         permission (SLA has no confinement check to lift),
         total = unproven termination contract, derive(Drop) =
         drop permission (SLA drops by default). Unknown
         attributes are a loud error, never silently swallowed. *)
      advance st;
      ignore (accept_sym st Sla_lexer.Bang);
      expect_sym st Sla_lexer.L_bracket "'[' after '#'";
      let aname =
        match kind st with
        | Sla_lexer.Ident n | Sla_lexer.Keyword n -> advance st; n
        | _ -> err st "expected an attribute name after '#['"
      in
      (match aname with
       | "derive" ->
           parse_derive_decl st
       | "cfg" ->
           (* demo-93: #[cfg(...)] at declaration level:
              any/all/not over unix/target_os="linux"/
              target_arch="x86_64" (true here); unknown cfg
              names are false, warned.  A false cfg parses
              and drops the following declaration. *)
           let toks = ref [] in
           if accept_sym st Sla_lexer.L_paren then begin
             let depth = ref 1 in
             while !depth > 0 do
               (match kind st with
                | Sla_lexer.Eof ->
                    err st "unterminated cfg arguments"
                | Sla_lexer.Symbol Sla_lexer.L_paren ->
                    incr depth; toks := "(" :: !toks
                | Sla_lexer.Symbol Sla_lexer.R_paren ->
                    decr depth;
                    if !depth > 0 then toks := ")" :: !toks
                | Sla_lexer.Ident n | Sla_lexer.Keyword n ->
                    toks := n :: !toks
                | Sla_lexer.String_lit lit -> toks := lit :: !toks
                | Sla_lexer.Symbol Sla_lexer.Equal ->
                    toks := "=" :: !toks
                | Sla_lexer.Symbol Sla_lexer.Comma ->
                    toks := "," :: !toks
                | _ -> ());
               advance st
             done
           end;
           expect_sym st Sla_lexer.R_bracket "']' after cfg";
           let toks = List.rev !toks in
           let rec eval = function
             | "any" :: "(" :: rest -> eval_list true rest
             | "all" :: "(" :: rest -> eval_list false rest
             | "not" :: "(" :: rest ->
                 let v, _ = eval_one rest in not v
             | "unix" :: _ -> true
             | "target_os" :: "=" :: "\"linux\"" :: _ -> true
             | "target_arch" :: "=" :: "\"x86_64\"" :: _ -> true
             | _ -> false
           and eval_one toks =
             (* returns value and tokens past this cfg expr *)
             match toks with
             | ("any" | "all" | "not") :: "(" :: rest ->
                 let rec skip depth = function
                   | [] -> []
                   | "(" :: r -> skip (depth + 1) r
                   | ")" :: r ->
                       if depth = 1 then r else skip (depth - 1) r
                   | _ :: r -> skip depth r
                 in
                 (eval toks, skip 1 rest)
             | _ :: "=" :: _ :: rest -> (eval toks, rest)
             | _ :: rest -> (eval toks, rest)
             | [] -> (false, [])
           and eval_list is_any toks =
             let rec go acc = function
               | ")" :: _ | [] -> acc
               | "," :: rest -> go acc rest
               | rest ->
                   let v, rest' = eval_one rest in
                   go (if is_any then acc || v else acc && v) rest'
             in
             go (not is_any) toks
           in
           Sla_error.warn sp
             "cfg attribute evaluated for unix/x86_64-linux;               unknown cfg names are false (downgrade)";
           if eval toks then parse_decl st
           else begin
             ignore (parse_decl st);
             if kind st = Sla_lexer.Eof then [] else parse_decl st
           end
       | "inline" | "cold" | "unconfined" | "total" | "allow"
         | "must_use"
       | "global_allocator" | "targets" ->
           (* optional (args) token soup, balanced parens *)
           if accept_sym st Sla_lexer.L_paren then begin
             let depth = ref 1 in
             while !depth > 0 do
               (match kind st with
                | Sla_lexer.Eof -> err st "unterminated attribute arguments"
                | Sla_lexer.Symbol Sla_lexer.L_paren -> incr depth
                | Sla_lexer.Symbol Sla_lexer.R_paren -> decr depth
                | _ -> ());
               advance st
             done
           end;
           expect_sym st Sla_lexer.R_bracket "']' after attribute";
           parse_decl st
       | other ->
           err st
             (Printf.sprintf
                "unknown attribute #[%s] is not in the sla subset \
                 (known: inline/cold/unconfined/total/derive/allow)"
                other))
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
                parse_extern_rest ~fno_mangle:true st
            | Sla_lexer.Keyword "fn" ->
                let f =
                  parse_func ~fno_mangle:true st ~is_extern:false ()
                in
                ignore (accept_sym st Sla_lexer.Semicolon);
                [ Func f ]
            | _ ->
                err st
                  (Printf.sprintf
                     "expected 'extern' or 'fn' after @no_mangle, \
                      found %s"
                     (Sla_lexer.describe (cur st))))
       | Sla_lexer.Ident "arena" ->
           (* [@arena fn] sugar (BC line): the whole body is
              one arena domain; parameters stay
              ordinary-domain.  The body tail becomes a
              [return] inside the arena block so the escape
              check sees it like an explicit return. *)
           advance st;
           ignore (accept_kw st "pub");
           (match kind st with
            | Sla_lexer.Keyword "fn" ->
                let f = parse_func st ~is_extern:false () in
                ignore (accept_sym st Sla_lexer.Semicolon);
                let inner =
                  match f.body.tail with
                  | Some t ->
                      { stmts =
                          f.body.stmts
                          @ [ { sdesc = Return (Some t);
                                sspan = t.espan } ];
                        tail = None }
                  | None -> f.body
                in
                [ Func
                    { f with
                      body =
                        { stmts =
                            [ { sdesc = Arena_block inner;
                                sspan = sp } ];
                          tail = None } } ]
            | _ ->
                err st
                  (Printf.sprintf
                     "expected 'fn' after @arena, found %s"
                     (Sla_lexer.describe (cur st))))
       | Sla_lexer.Ident "sublanguage" ->
           advance st;
           let kind_name =
             expect_ident st "a sublanguage kind after @sublanguage"
           in
           if not (Sla_sublanguage.is_bound_kind kind_name) then
             err st
               (Printf.sprintf
                  "SublanguageNotBound: no sub-parser is registered                    for declaration kind `%s` (this frontend binds:                    shader)"
                  kind_name);
           expect_sym st Sla_lexer.Semicolon
             "';' after @sublanguage registration";
           if not (List.mem kind_name st.sublanguages) then
             st.sublanguages <- kind_name :: st.sublanguages;
           [Sublanguage_reg (kind_name, sp)]
       | Sla_lexer.Ident "check_hook" ->
           (* [@check_hook <name>;] (face5, referee J-5): the
              parser only records the attachment; unknown hook
              names are diagnosed by the checker
              (UnknownCheckHook), mirroring the referee. *)
           advance st;
           let hook_name =
             expect_ident st "a check hook name after @check_hook"
           in
           expect_sym st Sla_lexer.Semicolon
             "';' after @check_hook attachment";
           [Check_hook (hook_name, sp)]
       | Sla_lexer.Ident "rattle_compat" ->
           advance st;
           expect_sym st Sla_lexer.Semicolon "';' after @rattle_compat";
           st.rattle_compat <- true;
           Sla_error.set_rattle_compat true;
           parse_decl st
       | Sla_lexer.Ident "derive" ->
           advance st;
           parse_derive_decl st
       | Sla_lexer.Ident "import" ->
           advance st;
           (match kind st with
            | Sla_lexer.String_lit raw ->
                advance st;
                ignore (accept_sym st Sla_lexer.Semicolon);
                [Import (decode_string st raw, sp)]
            | _ ->
                (* Token-sequence path [@import a/b-c.sla;]
                   (face1 A4): the referee concatenates the
                   lexemes of identifier / [*] / [/] / [.] /
                   [..] / [-] / [::] tokens into the same path
                   string the quoted form yields, so the
                   import loader sees an identical [Import]
                   node.  A glob [*] path reaches the loader
                   unchanged and is rejected loudly there
                   (FileNotFound), never silently dropped. *)
                let buf = Buffer.create 32 in
                let rec collect () =
                  match kind st with
                  | Sla_lexer.Ident _
                  | Sla_lexer.Symbol
                      ( Sla_lexer.Asterisk | Sla_lexer.Slash
                      | Sla_lexer.Dot | Sla_lexer.Range
                      | Sla_lexer.Minus | Sla_lexer.Double_colon ) ->
                      Buffer.add_string buf (cur st).Sla_lexer.lexeme;
                      advance st;
                      collect ()
                  | _ -> ()
                in
                collect ();
                if Buffer.length buf = 0 then
                  err st
                    "expected a string or token path after @import";
                ignore (accept_sym st Sla_lexer.Semicolon);
                [ Import (Buffer.contents buf, sp) ])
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
       | Sla_lexer.Ident ("capability" | "fails") ->
           let (fcaps, ffails) = parse_contract_attrs st in
           ignore (accept_kw st "pub");
           (match kind st with
            | Sla_lexer.Keyword "extern" ->
                advance st;
                (match kind st with
                 | Sla_lexer.Keyword "fn" ->
                     let f =
                       parse_func ~fcaps ~ffails st ~is_extern:true ()
                     in
                     ignore (accept_sym st Sla_lexer.Semicolon);
                     [ Func f ]
                 | _ ->
                     err st
                       "@capability/@fails apply to a single fn, \
                        not an extern block")
            | Sla_lexer.Keyword "fn" ->
                let f = parse_func ~fcaps ~ffails st ~is_extern:false () in
                ignore (accept_sym st Sla_lexer.Semicolon);
                [ Func f ]
            | _ ->
                err st
                  "expected 'fn' after @capability/@fails attribute")
       | Sla_lexer.Ident other ->
           err st
             (Printf.sprintf
                "@%s declarations are not in the sla unit 7 subset" other)
       | _ ->
           err st
             (Printf.sprintf "expected a declaration after '@', found %s"
                (Sla_lexer.describe (cur st))))
  | Sla_lexer.Ident "use" ->
      advance st;
      let depth = ref 0 in
      let rec skip () =
        match kind st with
        | Sla_lexer.Eof -> err st "unterminated use declaration"
        | Sla_lexer.Symbol Sla_lexer.Semicolon when !depth = 0 -> advance st
        | Sla_lexer.Symbol Sla_lexer.L_brace -> incr depth; advance st; skip ()
        | Sla_lexer.Symbol Sla_lexer.R_brace -> decr depth; advance st; skip ()
        | _ -> advance st; skip ()
      in
      skip ();
      parse_decl st
  | Sla_lexer.Ident "ghost" ->
      Sla_error.warn (span st)
        "ghost block is skipped; proofs are not checked \
         (proof omitted)";
      advance st;
      expect_sym st Sla_lexer.L_brace "'{' after ghost";
      let depth = ref 1 in
      while !depth > 0 do
        (match kind st with
         | Sla_lexer.Eof -> err st "unterminated ghost block"
         | Sla_lexer.Symbol Sla_lexer.L_brace -> incr depth
         | Sla_lexer.Symbol Sla_lexer.R_brace -> decr depth
         | _ -> ());
        advance st
      done;
      ignore (accept_sym st Sla_lexer.Semicolon);
      parse_decl st
  | Sla_lexer.Keyword "mod" -> parse_mod_decl st None
  | Sla_lexer.Keyword "using" ->
      advance st;
      let prefix = parse_using_path st in
      ignore (accept_sym st Sla_lexer.Semicolon);
      [ Using (prefix, sp) ]
  | Sla_lexer.Keyword "pub" ->
      advance st;
      (match kind st with
       | Sla_lexer.Keyword "inline" ->
           advance st;
           parse_inline_rest ~is_pub:true st
       | Sla_lexer.Keyword "extern" ->
           advance st;
           parse_extern_rest st
       | Sla_lexer.Keyword "fn" ->
           let f = parse_func ~is_pub:true st ~is_extern:false () in
           (* The referee corpus writes [};] after some
              function declarations (rosetta demos). *)
           ignore (accept_sym st Sla_lexer.Semicolon);
            [Func f]
       | Sla_lexer.Keyword "async" ->
           advance st;
           let f = parse_func st ~is_extern:false ~is_async:true () in
           ignore (accept_sym st Sla_lexer.Semicolon);
           [ Func f ]
       | Sla_lexer.Keyword "struct" ->  [parse_struct_decl st]
       | Sla_lexer.Keyword "union" ->  [parse_union_decl st]
       | Sla_lexer.Keyword "enum" ->  [parse_enum_decl st]
       | Sla_lexer.Keyword "impl" ->  [parse_impl_decl st]
       | Sla_lexer.Keyword "trait" ->  [parse_trait_decl st]
       | Sla_lexer.Keyword "mod" -> parse_mod_decl st None
       | Sla_lexer.Keyword "const" ->
           (* [pub const fn] (bob): const is a hint here *)
           let peek1 =
             st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
               .Sla_lexer.kind
           in
           (match peek1 with
            | Sla_lexer.Keyword "fn" ->
                advance st;
                let f = parse_func ~is_pub:true st ~is_extern:false () in
                ignore (accept_sym st Sla_lexer.Semicolon);
                [ Func f ]
            | _ -> [ parse_const_decl st ])
       | Sla_lexer.Keyword "macro" ->  [parse_macro_decl st]
       | Sla_lexer.Keyword "type" -> [ parse_type_alias_decl st ]
       | Sla_lexer.Ident "use" ->
           skip_recorded_decl st "pub use";
           parse_decl st
       | Sla_lexer.Ident "static" ->
           skip_recorded_decl st "static";
           parse_decl st
       | _ ->
           err st
             (Printf.sprintf
                "expected a declaration after 'pub', found %s"
                (Sla_lexer.describe (cur st))))
  | Sla_lexer.Keyword "extern" ->
      advance st;
      parse_extern_rest st
  | Sla_lexer.Keyword "fn" ->
      let f = parse_func st ~is_extern:false () in
      ignore (accept_sym st Sla_lexer.Semicolon);
       [Func f]
  | Sla_lexer.Keyword "async" ->
      advance st;
      let f = parse_func st ~is_extern:false ~is_async:true () in
      ignore (accept_sym st Sla_lexer.Semicolon);
      [ Func f ]
  | Sla_lexer.Keyword "struct" ->  [parse_struct_decl st]
  | Sla_lexer.Keyword "union" ->  [parse_union_decl st]
  | Sla_lexer.Keyword "enum" ->  [parse_enum_decl st]
  | Sla_lexer.Keyword "impl" ->  [parse_impl_decl st]
  | Sla_lexer.Keyword "trait" ->  [parse_trait_decl st]
  | Sla_lexer.Keyword "const" ->
      (* [const fn] at top level (bob's [read::key]): const is
         a hint for the runtime declaration; the const-eval
         registry comes from the prescan *)
      let peek1 =
        st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
          .Sla_lexer.kind
      in
      (match peek1 with
       | Sla_lexer.Keyword "fn" ->
           advance st;
           let f = parse_func st ~is_extern:false () in
           ignore (accept_sym st Sla_lexer.Semicolon);
           [ Func f ]
       | _ -> [ parse_const_decl st ])
  | Sla_lexer.Keyword "macro" ->  [parse_macro_decl st]
  | Sla_lexer.Keyword "inline" ->
      advance st;
      parse_inline_rest st
  | Sla_lexer.Ident name when List.mem name st.sublanguages ->
      [parse_shader_decl st]
  | Sla_lexer.Keyword "type" -> [ parse_type_alias_decl st ]
  | Sla_lexer.Ident "static" ->
      skip_recorded_decl st "static";
      parse_decl st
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
let scan_type_surface_array toks =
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
       | Sla_lexer.Keyword ("struct" | "union") ->
           if i + 1 < n then
             (match toks.(i + 1).Sla_lexer.kind with
              | Sla_lexer.Ident nm -> struct_names := nm :: !struct_names
              | _ -> ())
       | Sla_lexer.Keyword "type" ->
           (* slabob P0-G: [type Name<...> = ...;] alias names
              join the opaque struct surface (see
              [skip_recorded_decl]). *)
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

let scan_type_surface toks = scan_type_surface_array (Array.of_list toks)

(* Defer desugar (BD borrow/drop/defer unit), mirroring the
   referee src/defer_desugar.zig shape for shape.  Runs at the
   end of [parse_program] -- after parsing (the referee runs it
   after import expansion; here import expansion splices source
   text and re-parses, so parse exit is the same point) and
   before monomorphization, so the checker/lowering/defcache
   never see a [Defer] node.

   Semantics (referee DESIGN section 5): a defer registers its
   call for the enclosing BLOCK.  Arguments are snapshotted
   into synthetic lets at the defer statement (Go's
   evaluate-at-defer rule; the method receiver is cloned into
   the template and re-read at exit, as in the referee code),
   and copies of the call run, last-in first-out, at every
   block exit the desugar can see: block fallthrough,
   [return], and [break]/[continue] crossing the block.
   Defers do NOT run on [?]-propagation exits or on
   panic/trap.  The return value (and a block tail value) is
   evaluated before deferred calls run: a non-identifier,
   non-literal value is snapshotted into a synthetic let
   first.  Loop bodies reset the defer chain (a break crosses
   only blocks within the loop body); if/match/switch arm
   blocks pass the chain through; closure and macro bodies
   are independent root scopes. *)

let desugar_defers (prog : program) : program =
  let counter = ref 0 in
  let fresh prefix =
    incr counter;
    Printf.sprintf "%s%d" prefix !counter
  in
  let ident span name = { edesc = Ident name; espan = span } in
  (* Deep-copy a defer template (emitted once per exit path).
     Shapes the referee cloneExpr rejects (if/match/switch/
     closure bodies in receiver position) fail loudly here
     too. *)
  let rec clone_expr (e : expr) : expr =
    let c = clone_expr in
    let desc =
      match e.edesc with
      | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _
      | Ident _ | None_ctor ->
          e.edesc
      | Call (f, args) -> Call (f, List.map c args)
      | Generic_call (f, tys, args) -> Generic_call (f, tys, List.map c args)
      | Assoc_call (t, m, args) -> Assoc_call (t, m, List.map c args)
      | Method_call (recv, m, args) -> Method_call (c recv, m, List.map c args)
      | Binary (op, a, b) -> Binary (op, c a, c b)
      | Unary (op, a) -> Unary (op, c a)
      | Array_lit elems -> Array_lit (List.map c elems)
      | Array_repeat (v, n) -> Array_repeat (c v, n)
      | Index (t, i) -> Index (c t, c i)
      | Struct_lit (n, fields, base) ->
          Struct_lit
            (n, List.map (fun (f, v) -> (f, c v)) fields, Option.map c base)
      | Generic_struct_lit (n, tys, fields, base) ->
          Generic_struct_lit
            ( n, tys, List.map (fun (f, v) -> (f, c v)) fields,
              Option.map c base )
      | Enum_lit (n, v, fields) ->
          Enum_lit (n, v, List.map (fun (f, x) -> (f, c x)) fields)
      | Generic_enum_lit (n, tys, v, fields) ->
          Generic_enum_lit (n, tys, v, List.map (fun (f, x) -> (f, c x)) fields)
      | Field (t, f) -> Field (c t, f)
      | Cast (a, ty) -> Cast (c a, ty)
      | Ref a -> Ref (c a)
      | Ref_mut a -> Ref_mut (c a)
      | Borrow a -> Borrow (c a)
      | Deref a -> Deref (c a)
      | Try a -> Try (c a)
      | Opt_chain (recv, ph, template) -> Opt_chain (c recv, ph, c template)
      | Nullish (a, b) -> Nullish (c a, c b)
      | Some_ctor a -> Some_ctor (c a)
      | Ok_ctor a -> Ok_ctor (c a)
      | Err_ctor a -> Err_ctor (c a)
      | Await _ ->
          Sla_error.error e.espan
            "defer: await in a deferred call is not in the \
             async subset (await into a local first)"
      | If_expr _ | Match_expr _ | Switch_expr _ | Closure _
      | Apply _ | Unsafe_expr _ | Go_spawn _ ->
          Sla_error.error e.espan
            "defer: argument expression of this shape cannot be \
             deferred in this batch"
    in
    { e with edesc = desc }
  in
  (* One block's registered defer templates, registration
     order.  A chain is the enclosing blocks' lists within the
     current loop body (or the whole function outside loops),
     innermost last. *)
  let emit_defers (chain : expr list list) : stmt list =
    List.concat_map
      (fun defers ->
        List.rev_map
          (fun template ->
            { sdesc = Expr_stmt (clone_expr template);
              sspan = template.espan })
          defers)
      (List.rev chain)
  in
  let is_simple_value (e : expr) =
    match e.edesc with
    | Ident _ | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ ->
        true
    | _ -> false
  in
  let rec process_block (chain : expr list list) (b : block) : block =
    let own : expr list ref = ref [] in
    let chain () = chain @ [ !own ] in
    let out : stmt list ref = ref [] in
    let push s = out := s :: !out in
    let push_all ss = List.iter push ss in
    let last_was_exit = ref false in
    List.iter
      (fun stmt ->
        last_was_exit := false;
        match stmt.sdesc with
        | Defer call ->
            let template = snapshot_call push (chain ()) call in
            own := !own @ [ template ]
        | Return value ->
            let value = Option.map (process_expr (chain ())) value in
            let ch = chain () in
            let has_defers = List.exists (fun l -> l <> []) ch in
            (match value with
             | Some v when has_defers && not (is_simple_value v) ->
                 let name = fresh "__dfret_" in
                 push { sdesc = Let (name, None, v); sspan = stmt.sspan };
                 push_all (emit_defers ch);
                 push
                   { sdesc = Return (Some (ident v.espan name));
                     sspan = stmt.sspan }
             | _ ->
                 push_all (emit_defers ch);
                 push { stmt with sdesc = Return value });
            last_was_exit := true
        | Break | Continue ->
            push_all (emit_defers (chain ()));
            push stmt;
            last_was_exit := true
        | _ -> push (process_stmt (chain ()) stmt))
      b.stmts;
    let tail = Option.map (process_expr (chain ())) b.tail in
    let tail =
      if !last_was_exit then tail
      else
        match tail with
        | Some v when !own <> [] && not (is_simple_value v) ->
            let name = fresh "__dfret_" in
            push { sdesc = Let (name, None, v); sspan = v.espan };
            push_all (emit_defers [ !own ]);
            Some (ident v.espan name)
        | _ ->
            push_all (emit_defers [ !own ]);
            tail
    in
    { stmts = List.rev !out; tail }
  and snapshot_call push chain (call : expr) : expr =
    let snapshot_args args =
      List.map
        (fun arg ->
          let arg = process_expr chain arg in
          let name = fresh "__dfa_" in
          push { sdesc = Let (name, None, arg); sspan = arg.espan };
          ident arg.espan name)
        args
    in
    let desc =
      match call.edesc with
      | Call (f, args) -> Call (f, snapshot_args args)
      | Generic_call (f, tys, args) ->
          Generic_call (f, tys, snapshot_args args)
      | Assoc_call (t, m, args) -> Assoc_call (t, m, snapshot_args args)
      | Method_call (recv, m, args) ->
          (* Receiver cloned, not snapshotted (referee code);
             nested defers inside it still desugar. *)
          let recv = process_expr chain recv in
          Method_call (clone_expr recv, m, snapshot_args args)
      | _ ->
          Sla_error.error call.espan
            "defer operand is not a call expression"
    in
    { call with edesc = desc }
  and process_stmt chain (stmt : stmt) : stmt =
    let pe = process_expr chain in
    let desc =
      match stmt.sdesc with
      | Let (n, ty, v) -> Let (n, ty, pe v)
      | Let_const (n, ty, v) -> Let_const (n, ty, pe v)
      | Place_assign (t, op, v) -> Place_assign (pe t, op, pe v)
      | Expr_stmt e -> Expr_stmt (pe e)
      | Block_stmt b -> Block_stmt (process_block chain b)
      | Arena_block b -> Arena_block (process_block chain b)
      | While (cond, body) -> While (pe cond, process_block [] body)
      | For (n, lo, hi, body) ->
          For (n, pe lo, pe hi, process_block [] body)
      | For_keys (n, recv, body) ->
          For_keys (n, pe recv, process_block [] body)
      | Nullish_assign (t, v) -> Nullish_assign (pe t, pe v)
      | Select_stmt arms ->
          Select_stmt
            (List.map
               (fun arm ->
                  let skind =
                    match arm.skind with
                    | Sel_recv (ch, names) -> Sel_recv (pe ch, names)
                    | Sel_send (ch, v) -> Sel_send (pe ch, pe v)
                    | Sel_default -> Sel_default
                    | Sel_timeout e -> Sel_timeout (pe e)
                  in
                  { skind; selbody = process_block chain arm.selbody })
               arms)
      | Return _ | Break | Continue | Defer _ | Handle_fails _
      | Using_stmt _ ->
          stmt.sdesc
    in
    { stmt with sdesc = desc }
  and process_expr chain (e : expr) : expr =
    let pe = process_expr chain in
    let desc =
      match e.edesc with
      | If_expr (cond, then_b, else_b) ->
          If_expr
            ( pe cond, process_block chain then_b,
              Option.map (process_block chain) else_b )
      | Unsafe_expr b -> Unsafe_expr (process_block chain b)
      | Match_expr (scrut, arms) ->
          Match_expr
            ( pe scrut,
              List.map
                (fun arm ->
                  { arm with
                    guard = Option.map pe arm.guard;
                    body = process_block chain arm.body })
                arms )
      | Switch_expr (scrut, cases) ->
          Switch_expr
            ( pe scrut,
              List.map
                (fun (case : switch_case) ->
                  { case with sbody = process_block chain case.sbody })
                cases )
      | Closure (params, body) ->
          Closure (params, process_expr [] body)
      | Call (f, args) -> Call (f, List.map pe args)
      | Generic_call (f, tys, args) -> Generic_call (f, tys, List.map pe args)
      | Assoc_call (t, m, args) -> Assoc_call (t, m, List.map pe args)
      | Method_call (recv, m, args) -> Method_call (pe recv, m, List.map pe args)
      | Apply (f, args) -> Apply (pe f, List.map pe args)
      | Binary (op, a, b) -> Binary (op, pe a, pe b)
      | Unary (op, a) -> Unary (op, pe a)
      | Array_lit elems -> Array_lit (List.map pe elems)
      | Array_repeat (v, n) -> Array_repeat (pe v, n)
      | Index (t, i) -> Index (pe t, pe i)
      | Struct_lit (n, fields, base) ->
          Struct_lit
            (n, List.map (fun (f, v) -> (f, pe v)) fields, Option.map pe base)
      | Generic_struct_lit (n, tys, fields, base) ->
          Generic_struct_lit
            ( n, tys, List.map (fun (f, v) -> (f, pe v)) fields,
              Option.map pe base )
      | Enum_lit (n, v, fields) ->
          Enum_lit (n, v, List.map (fun (f, x) -> (f, pe x)) fields)
      | Generic_enum_lit (n, tys, v, fields) ->
          Generic_enum_lit (n, tys, v, List.map (fun (f, x) -> (f, pe x)) fields)
      | Field (t, f) -> Field (pe t, f)
      | Cast (a, ty) -> Cast (pe a, ty)
      | Ref a -> Ref (pe a)
      | Ref_mut a -> Ref_mut (pe a)
      | Borrow a -> Borrow (pe a)
      | Deref a -> Deref (pe a)
      | Try a -> Try (pe a)
      | Await a -> Await (pe a)
      | Opt_chain (recv, ph, template) ->
          Opt_chain (pe recv, ph, pe template)
      | Go_spawn (supervised, call) -> Go_spawn (supervised, pe call)
      | Nullish (a, b) -> Nullish (pe a, pe b)
      | Some_ctor a -> Some_ctor (pe a)
      | Ok_ctor a -> Ok_ctor (pe a)
      | Err_ctor a -> Err_ctor (pe a)
      | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _
      | Ident _ | None_ctor ->
          e.edesc
    in
    { e with edesc = desc }
  in
  let process_decl = function
    | Func f -> Func { f with body = process_block [] f.body }
    | Test t -> Test { t with tbody = process_block [] t.tbody }
    | Impl i ->
        Impl
          { i with
            imethods =
              List.map
                (fun (m, has_self) ->
                  ({ m with body = process_block [] m.body }, has_self))
                i.imethods }
    | Macro m -> Macro { m with mbody = process_block [] m.mbody }
    | Const c -> Const { c with cvalue = process_expr [] c.cvalue }
    | (Import _ | Struct _ | Enum _ | Using _ | Sublanguage_reg _ | Shader _ | Check_hook _ | Type_alias _) as d -> d
  in
  { decls = List.map process_decl prog.decls }



(* slabob P0-A (2026-12-27): Rattle/Rust [macro_rules!] minimal
   token-level compatibility plus [panic!] mapping, run in
   [parse_program] before the type-surface scan so expanded
   [impl]s are seen by every later pass.  Bob source stays
   zero-change: definitions are removed from the token stream,
   invocations (item, statement or expression position alike)
   splice the transcriber tokens, captured fragments keep their
   own spans and copied transcriber tokens take the invocation
   span.  Supported subset (all 16 bob definitions fit):
   fragments [expr]/[ty]/[ident]/[literal]/[tt], literal-token
   matching, groups, repetitions [$(...)<sep>?*] / [+] / [?]
   (nested included, [?] matcher-only as in Rust), several arms
   tried in order, nested macro invocations in arguments/body
   rescanned (depth cap 64).  Anything else is a loud error
   naming the macro: unknown macro, unsupported fragment
   ([pat]/[path]/[stmt]/...), [$crate]/[$$], transcriber
   variable at the wrong repetition depth, invocation matching
   no arm.  Deliberate leniencies vs Rust (superset only, bob
   does not rely on rejecting these): a trailing separator
   after the last repetition iteration is accepted, and a
   later definition shadows an earlier one.  Known subset
   limits: [expr]/[ty] capture stops at the first top-level
   comma/semicolon (or the following literal matcher token),
   so a top-level comma inside [::<A, B>] turbofish in a
   captured fragment splits early; no hygiene (transcriber
   locals are ordinary names).  [panic!("msg")] maps to the
   existing [panic("msg")] builtin (print + panic(101)
   terminator, diverging), [panic!()] to [panic("panic")],
   [panic!(code)] to [panic(code)]; format-argument
   [panic!("...", x)] is loud.  Programs without [name!]
   take a no-allocation fast path and are byte-identical, so
   no cache-epoch bump (only previously-rejected syntax is
   newly accepted). *)

type mr_quant = Mr_star | Mr_plus | Mr_quest

type mr_elem =
  | Mr_lit of Sla_lexer.token
  | Mr_var of string * string option (* fragment in matcher *)
  | Mr_group of Sla_lexer.token * mr_elem list (* open token *)
  | Mr_rep of mr_elem list * Sla_lexer.token option * mr_quant

type mr_binding =
  | Mr_single of Sla_lexer.token list
  | Mr_list of mr_binding list

type mr_arm = { mr_matcher : mr_elem list; mr_body : mr_elem list }

let mr_err span msg = Sla_error.error span msg

let mr_is_open = function
  | Sla_lexer.Symbol
      (Sla_lexer.L_paren | Sla_lexer.L_brace | Sla_lexer.L_bracket) ->
      true
  | _ -> false

let mr_is_close = function
  | Sla_lexer.Symbol
      (Sla_lexer.R_paren | Sla_lexer.R_brace | Sla_lexer.R_bracket) ->
      true
  | _ -> false

let mr_close_kind = function
  | Sla_lexer.Symbol Sla_lexer.L_paren ->
      Sla_lexer.Symbol Sla_lexer.R_paren
  | Sla_lexer.Symbol Sla_lexer.L_brace ->
      Sla_lexer.Symbol Sla_lexer.R_brace
  | _ -> Sla_lexer.Symbol Sla_lexer.R_bracket

let mr_close_lexeme = function
  | Sla_lexer.Symbol Sla_lexer.L_paren -> ")"
  | Sla_lexer.Symbol Sla_lexer.L_brace -> "}"
  | _ -> "]"

let mr_tok_eq (a : Sla_lexer.token) (b : Sla_lexer.token) =
  a.Sla_lexer.kind = b.Sla_lexer.kind

let mr_make kind lexeme span : Sla_lexer.token =
  { Sla_lexer.kind; lexeme; span }

(* Split a balanced group: [toks] starts with an open delimiter;
   returns (inner tokens, tokens after the matching close). *)
let mr_split_group toks =
  match toks with
  | open_tok :: rest when mr_is_open open_tok.Sla_lexer.kind ->
      let rec go stack acc = function
        | [] -> None
        | t :: rest when mr_is_open t.Sla_lexer.kind ->
            go (mr_close_kind t.Sla_lexer.kind :: stack) (t :: acc) rest
        | t :: rest when mr_is_close t.Sla_lexer.kind ->
            (match stack with
             | [ expected ] when t.Sla_lexer.kind = expected ->
                 Some (List.rev acc, rest)
             | expected :: stack' when t.Sla_lexer.kind = expected ->
                 go stack' (t :: acc) rest
             | _ -> None)
        | t :: rest -> go stack (t :: acc) rest
      in
      go [ mr_close_kind open_tok.Sla_lexer.kind ] [] rest
  | _ -> None

let mr_vars elems =
  let rec collect acc = function
    | [] -> acc
    | Mr_var (name, _) :: rest ->
        collect (if List.mem name acc then acc else name :: acc) rest
    | Mr_group (_, inner) :: rest -> collect (collect acc inner) rest
    | Mr_rep (inner, _, _) :: rest -> collect (collect acc inner) rest
    | Mr_lit _ :: rest -> collect acc rest
  in
  List.rev (collect [] elems)

let mr_quant_of (t : Sla_lexer.token) =
  match t.Sla_lexer.kind with
  | Sla_lexer.Symbol Sla_lexer.Asterisk -> Some Mr_star
  | Sla_lexer.Symbol Sla_lexer.Plus -> Some Mr_plus
  | Sla_lexer.Symbol Sla_lexer.Question_mark -> Some Mr_quest
  | _ -> None

let rec mr_parse_elems ~matcher ~mname span toks =
  match toks with
  | [] -> []
  | t :: rest when t.Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.Dollar ->
      (match rest with
       | t2 :: _ when mr_is_open t2.Sla_lexer.kind ->
           (match mr_split_group rest with
            | None ->
                mr_err span
                  (Printf.sprintf
                     "macro_rules! %s: unbalanced $(...) repetition"
                     mname)
            | Some (inner, after) ->
                let inner_elems =
                  mr_parse_elems ~matcher ~mname span inner
                in
                if inner_elems = [] then
                  mr_err span
                    (Printf.sprintf
                       "macro_rules! %s: empty $(...) repetition"
                       mname);
                (match after with
                 | q :: after' ->
                     (match mr_quant_of q with
                      | Some quant ->
                          Mr_rep (inner_elems, None, quant)
                          :: mr_parse_elems ~matcher ~mname span after'
                      | None ->
                          (match after' with
                           | q2 :: after'' ->
                               (match mr_quant_of q2 with
                                | Some quant ->
                                    Mr_rep (inner_elems, Some q, quant)
                                    :: mr_parse_elems ~matcher ~mname
                                         span after''
                                | None ->
                                    mr_err span
                                      (Printf.sprintf
                                         "macro_rules! %s: $(...) \
                                          repetition must be followed \
                                          by *, + or ? (optionally \
                                          after one separator token)"
                                         mname))
                           | [] ->
                               mr_err span
                                 (Printf.sprintf
                                    "macro_rules! %s: $(...) \
                                     repetition must be followed by \
                                     *, + or ?"
                                    mname)))
                 | [] ->
                     mr_err span
                       (Printf.sprintf
                          "macro_rules! %s: $(...) repetition must \
                           be followed by *, + or ?"
                          mname)))
       | { Sla_lexer.kind = Sla_lexer.Ident name; _ }
         :: { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.Colon; _ }
         :: { Sla_lexer.kind = Sla_lexer.Ident frag; _ } :: rest2 ->
           if not matcher then
             mr_err span
               (Printf.sprintf
                  "macro_rules! %s: fragment specifier $%s:%s in the \
                   transcriber is not in the slabob subset (write \
                   $%s)"
                  mname name frag name)
           else if
             not
               (List.mem frag [ "expr"; "ty"; "ident"; "literal"; "tt" ])
           then
             mr_err span
               (Printf.sprintf
                  "macro_rules! %s: fragment $%s:%s is not in the \
                   slabob subset (supported: expr, ty, ident, \
                   literal, tt)"
                  mname name frag)
           else
             Mr_var (name, Some frag)
             :: mr_parse_elems ~matcher ~mname span rest2
       | { Sla_lexer.kind = Sla_lexer.Ident name; _ } :: rest2 ->
           if matcher then
             mr_err span
               (Printf.sprintf
                  "macro_rules! %s: macro variable $%s in the \
                   matcher needs a fragment specifier (write \
                   $%s:expr, $%s:ty, $%s:ident, $%s:literal or \
                   $%s:tt)"
                  mname name name name name name name)
           else
             Mr_var (name, None)
             :: mr_parse_elems ~matcher ~mname span rest2
       | _ ->
           mr_err span
             (Printf.sprintf
                "macro_rules! %s: unsupported $ form is not in the \
                 slabob subset (only $name:fragment, $name and \
                 $(...) repetitions; $crate and $$ are unsupported)"
                mname))
  | t :: _ when mr_is_open t.Sla_lexer.kind ->
      (match mr_split_group toks with
       | Some (inner, after) ->
           Mr_group (t, mr_parse_elems ~matcher ~mname span inner)
           :: mr_parse_elems ~matcher ~mname span after
       | None ->
           mr_err span
             (Printf.sprintf
                "macro_rules! %s: unbalanced delimiters" mname))
  | t :: _ when mr_is_close t.Sla_lexer.kind ->
      mr_err span
        (Printf.sprintf
           "macro_rules! %s: unbalanced closing delimiter" mname)
  | t :: rest -> Mr_lit t :: mr_parse_elems ~matcher ~mname span rest

let mr_validate_arm ~mname span matcher body =
  let mvars = mr_vars matcher in
  let rec dup = function
    | [] -> ()
    | v :: rest ->
        (* [mr_vars] dedups, so recount occurrences in the tree *)
        let rec count = function
          | [] -> 0
          | Mr_var (n, _) :: r -> (if n = v then 1 else 0) + count r
          | Mr_group (_, inner) :: r -> count inner + count r
          | Mr_rep (inner, _, _) :: r -> count inner + count r
          | Mr_lit _ :: r -> count r
        in
        if count matcher > 1 then
          mr_err span
            (Printf.sprintf
               "macro_rules! %s: macro variable $%s is bound more \
                than once in one matcher arm"
               mname v);
        dup rest
  in
  dup mvars;
  List.iter
    (fun v ->
       if not (List.mem v mvars) then
         mr_err span
           (Printf.sprintf
              "macro_rules! %s: transcriber uses $%s, which the \
               matcher does not bind"
              mname v))
    (mr_vars body);
  let rec no_quest = function
    | [] -> ()
    | Mr_rep (_, _, Mr_quest) :: _ ->
        mr_err span
          (Printf.sprintf
             "macro_rules! %s: $(...)? in the transcriber is not \
              in the slabob subset (Rust allows ? in the matcher \
              only)"
             mname)
    | Mr_rep (inner, _, _) :: rest -> no_quest inner; no_quest rest
    | Mr_group (_, inner) :: rest -> no_quest inner; no_quest rest
    | _ :: rest -> no_quest rest
  in
  no_quest body

let mr_parse_arms ~mname span toks =
  if toks = [] then
    mr_err span
      (Printf.sprintf "macro_rules! %s: no matcher arms" mname);
  let rec go toks acc =
    match toks with
    | [] -> List.rev acc
    | t :: _ when mr_is_open t.Sla_lexer.kind ->
        (match mr_split_group toks with
         | None ->
             mr_err span
               (Printf.sprintf
                  "macro_rules! %s: unbalanced matcher delimiters"
                  mname)
         | Some (matcher_toks, after) ->
             (match after with
              | { Sla_lexer.kind =
                    Sla_lexer.Symbol Sla_lexer.Fat_arrow; _ }
                :: body_toks
                when (match body_toks with
                      | b :: _ -> mr_is_open b.Sla_lexer.kind
                      | [] -> false) ->
                  (match mr_split_group body_toks with
                   | None ->
                       mr_err span
                         (Printf.sprintf
                            "macro_rules! %s: unbalanced \
                             transcriber delimiters"
                            mname)
                   | Some (body_inner, after_body) ->
                       let matcher =
                         mr_parse_elems ~matcher:true ~mname span
                           matcher_toks
                       in
                       let body =
                         mr_parse_elems ~matcher:false ~mname span
                           body_inner
                       in
                       mr_validate_arm ~mname span matcher body;
                       let after_body =
                         match after_body with
                         | { Sla_lexer.kind =
                               Sla_lexer.Symbol Sla_lexer.Semicolon;
                             _ }
                           :: r ->
                             r
                         | r -> r
                       in
                       go after_body
                         ({ mr_matcher = matcher; mr_body = body }
                          :: acc))
              | _ ->
                  mr_err span
                    (Printf.sprintf
                       "macro_rules! %s: expected (matcher) => \
                        {body} arm"
                       mname)))
    | t :: _ ->
        mr_err t.Sla_lexer.span
          (Printf.sprintf
             "macro_rules! %s: expected (matcher) => {body} arm, \
              found %s"
             mname (Sla_lexer.describe t))
  in
  go toks []

let mr_append_bindings env inner_vars sub =
  List.fold_left
    (fun env v ->
       let sub_val =
         match List.assoc_opt v sub with
         | Some b -> b
         | None -> Mr_list []
       in
       let new_val =
         match List.assoc_opt v env with
         | Some (Mr_list l) -> Mr_list (l @ [ sub_val ])
         | _ -> Mr_list [ sub_val ]
       in
       (v, new_val) :: List.remove_assoc v env)
    env inner_vars

let mr_split_at n toks =
  let rec go n acc = function
    | rest when n = 0 -> (List.rev acc, rest)
    | t :: rest -> go (n - 1) (t :: acc) rest
    | [] -> (List.rev acc, [])
  in
  go n [] toks

(* Balanced-prefix lengths of [toks] (delimiter depth returns to
   zero), ascending; stops before an unmatched close. *)
let mr_balanced_lengths toks =
  let rec go depth idx acc = function
    | [] -> List.rev acc
    | t :: rest ->
        let depth' =
          if mr_is_open t.Sla_lexer.kind then depth + 1
          else if mr_is_close t.Sla_lexer.kind then depth - 1
          else depth
        in
        if depth' < 0 then List.rev acc
        else
          go depth' (idx + 1)
            (if depth' = 0 then (idx + 1) :: acc else acc)
            rest
  in
  go 0 0 [] toks

(* Preferred [expr]/[ty] capture length: up to the following
   literal matcher token at depth zero, else the first top-level
   comma/semicolon, else the whole remaining input. *)
let mr_preferred_len next_elem toks =
  let stop_kind =
    match next_elem with
    | Some (Mr_lit t) -> Some t.Sla_lexer.kind
    | _ -> None
  in
  let rec go depth idx = function
    | [] -> idx
    | t :: rest ->
        if depth = 0 && idx > 0 then
          match stop_kind with
          | Some k when t.Sla_lexer.kind = k -> idx
          | None
            when t.Sla_lexer.kind
                 = Sla_lexer.Symbol Sla_lexer.Comma
                 || t.Sla_lexer.kind
                    = Sla_lexer.Symbol Sla_lexer.Semicolon ->
              idx
          | _ -> step depth idx t rest
        else step depth idx t rest
  and step depth idx t rest =
    let depth' =
      if mr_is_open t.Sla_lexer.kind then depth + 1
      else if mr_is_close t.Sla_lexer.kind then depth - 1
      else depth
    in
    if depth' < 0 then idx else go depth' (idx + 1) rest
  in
  go 0 0 toks

let rec mr_match_elems elems toks env k =
  match elems with
  | [] -> k env toks
  | Mr_lit t :: rest ->
      (match toks with
       | t2 :: rest2 when mr_tok_eq t t2 ->
           mr_match_elems rest rest2 env k
       | _ -> None)
  | Mr_group (open_tok, inner) :: rest ->
      (match toks with
       | t2 :: _ when mr_tok_eq open_tok t2 ->
           (match mr_split_group toks with
            | Some (inner_toks, after) ->
                mr_match_elems inner inner_toks env (fun env' rem ->
                    if rem = [] then mr_match_elems rest after env' k
                    else None)
            | None -> None)
       | _ -> None)
  | Mr_var (name, Some frag) :: rest ->
      let capture captured after =
        mr_match_elems rest after ((name, Mr_single captured) :: env) k
      in
      (match frag with
       | "ident" ->
           (match toks with
            | t :: after
              when (match t.Sla_lexer.kind with
                    | Sla_lexer.Ident _ | Sla_lexer.Keyword _ -> true
                    | _ -> false) ->
                capture [ t ] after
            | _ -> None)
       | "literal" ->
           (match toks with
            | t :: after
              when (match t.Sla_lexer.kind with
                    | Sla_lexer.Int_lit _ | Sla_lexer.Float_lit _
                    | Sla_lexer.String_lit _ ->
                        true
                    | _ -> false) ->
                capture [ t ] after
            | _ -> None)
       | "tt" ->
           (match toks with
            | t :: _ when mr_is_open t.Sla_lexer.kind ->
                (match mr_split_group toks with
                 | Some (_, after) ->
                     let captured, _ =
                       mr_split_at
                         (List.length toks - List.length after)
                         toks
                     in
                     capture captured after
                 | None -> None)
            | t :: after
              when (not (mr_is_close t.Sla_lexer.kind))
                   && t.Sla_lexer.kind <> Sla_lexer.Eof ->
                capture [ t ] after
            | _ -> None)
       | _ ->
           (* expr / ty *)
           let lengths = mr_balanced_lengths toks in
           let preferred =
             mr_preferred_len
               (match rest with e :: _ -> Some e | [] -> None)
               toks
           in
           let ordered =
             (if preferred > 0 && List.mem preferred lengths then
                [ preferred ]
              else [])
             @ List.filter (fun n -> n <> preferred) lengths
           in
           let rec try_lengths = function
             | [] -> None
             | n :: ns ->
                 let captured, after = mr_split_at n toks in
                 (match capture captured after with
                  | Some _ as hit -> hit
                  | None -> try_lengths ns)
           in
           try_lengths ordered)
  | Mr_var (_, None) :: _ -> None
  | Mr_rep (inner, sep, quant) :: rest ->
      let inner_vars = mr_vars inner in
      let rec rep count toks env =
        let end_rep () =
          if quant = Mr_plus && count = 0 then None
          else mr_match_elems rest toks env k
        in
        let more () =
          if quant = Mr_quest && count >= 1 then None
          else
            mr_match_elems inner toks [] (fun sub rem ->
                if List.length rem = List.length toks then None
                else
                  let env' = mr_append_bindings env inner_vars sub in
                  match sep with
                  | None -> rep (count + 1) rem env'
                  | Some s ->
                      (match rem with
                       | t :: rem' when mr_tok_eq s t ->
                           rep (count + 1) rem' env'
                       | _ -> mr_match_elems rest rem env' k))
        in
        match more () with Some _ as hit -> hit | None -> end_rep ()
      in
      rep 0 toks env

let mr_descend binding indices =
  let rec go binding = function
    | [] -> Some binding
    | i :: rest ->
        (match binding with
         | Mr_list l when i < List.length l ->
             go (List.nth l i) rest
         | _ -> None)
  in
  go binding indices

let rec mr_expand_elems ~mname span elems env indices =
  List.concat_map
    (function
      | Mr_lit t -> [ { t with Sla_lexer.span } ]
      | Mr_group (open_tok, inner) ->
          mr_make open_tok.Sla_lexer.kind open_tok.Sla_lexer.lexeme
            span
          :: mr_expand_elems ~mname span inner env indices
          @ [ mr_make
                (mr_close_kind open_tok.Sla_lexer.kind)
                (mr_close_lexeme open_tok.Sla_lexer.kind)
                span ]
      | Mr_var (name, _) ->
          (match List.assoc_opt name env with
           | Some (Mr_single toks) ->
               (* a depth-0 capture used inside a repetition
                  driven by another variable (put!'s $out) is
                  spliced unchanged each iteration, as in Rust *)
               toks
           | Some binding ->
               (match mr_descend binding indices with
                | Some (Mr_single toks) -> toks
                | _ ->
                    mr_err span
                      (Printf.sprintf
                         "macro_rules! %s: variable $%s is used at \
                          the wrong repetition depth in the \
                          transcriber"
                         mname name))
           | None ->
               mr_err span
                 (Printf.sprintf
                    "macro_rules! %s: variable $%s has no captured \
                     value at this repetition depth"
                    mname name))
      | Mr_rep (body, sep, quant) ->
          let candidates =
            List.filter_map
              (fun v ->
                 match List.assoc_opt v env with
                 | Some binding ->
                     (match mr_descend binding indices with
                      | Some (Mr_list l) -> Some (List.length l)
                      | _ -> None)
                 | None -> Some 0)
              (mr_vars body)
          in
          let count =
            match candidates with
            | [] ->
                mr_err span
                  (Printf.sprintf
                     "macro_rules! %s: repetition in the \
                      transcriber has no macro variable to drive \
                      it"
                     mname)
            | c :: cs ->
                if List.exists (fun n -> n <> c) cs then
                  mr_err span
                    (Printf.sprintf
                       "macro_rules! %s: repetition variables have \
                        mismatched capture counts in the \
                        transcriber"
                       mname);
                c
          in
          if quant = Mr_plus && count = 0 then
            mr_err span
              (Printf.sprintf
                 "macro_rules! %s: $(...)+ repetition expanded \
                  zero times"
                 mname);
          let rec iterations i =
            if i >= count then []
            else
              let here =
                mr_expand_elems ~mname span body env (indices @ [ i ])
              in
              if i + 1 >= count then here
              else
                here
                @ (match sep with
                   | Some s ->
                       [ mr_make s.Sla_lexer.kind s.Sla_lexer.lexeme
                           span ]
                   | None -> [])
                @ iterations (i + 1)
          in
          iterations 0)
    elems

let mr_expand_invocation ~mname span arms inner_toks =
  let rec try_arms = function
    | [] ->
        mr_err span
          (Printf.sprintf
             "macro invocation %s! does not match any arm of \
              macro_rules! %s in the slabob subset (fragments \
              expr/ty/ident/literal/tt, repetitions $(...)*, \
              $(...)+ and matcher $(...)?)"
             mname mname)
    | arm :: rest ->
        (match
           mr_match_elems arm.mr_matcher inner_toks []
             (fun env rem -> if rem = [] then Some env else None)
         with
         | Some env ->
             let expanded =
               mr_expand_elems ~mname span arm.mr_body env []
             in
             (* An expansion that is one brace block (the
                [{{ ... }}] expression-macro shape: cat!/words!/
                put!/free!/w!/t!/m!/k!) becomes [(if true { ... })]
                so it parses in every expression position
                (return, argument, closure body, postfix receiver)
                without adding a block-expression AST node or
                granting [unsafe] scope.  Statement position sees
                an expression statement; the block tail is the
                value, exactly the [Unsafe_expr] lowering shape. *)
             (match expanded with
              | { Sla_lexer.kind =
                    Sla_lexer.Symbol Sla_lexer.L_brace; _ } :: _
                when (match mr_split_group expanded with
                      | Some (_, []) -> true
                      | _ -> false) ->
                  mr_make (Sla_lexer.Symbol Sla_lexer.L_paren) "(" span
                  :: mr_make (Sla_lexer.Keyword "if") "if" span
                  :: mr_make (Sla_lexer.Ident "true") "true" span
                  :: expanded
                  @ [ mr_make (Sla_lexer.Symbol Sla_lexer.R_paren) ")"
                        span ]
              | _ -> expanded)
         | None -> try_arms rest)
  in
  try_arms arms

let mr_panic_expand span inner =
  let inner =
    (* one trailing comma: panic!("msg",) *)
    match List.rev inner with
    | { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.Comma; _ } :: r
      when r <> [] ->
        List.rev r
    | _ -> inner
  in
  let rec has_top_comma depth = function
    | [] -> false
    | t :: rest ->
        if
          depth = 0
          && t.Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.Comma
        then true
        else
          let depth' =
            if mr_is_open t.Sla_lexer.kind then depth + 1
            else if mr_is_close t.Sla_lexer.kind then depth - 1
            else depth
          in
          has_top_comma depth' rest
  in
  if has_top_comma 0 inner then
    mr_err span
      "panic! with format arguments is not in the slabob subset \
       (only panic!(), panic!(\"msg\") and panic!(code))";
  let contents =
    if inner = [] then
      [ mr_make (Sla_lexer.String_lit "\"panic\"") "\"panic\"" span ]
    else inner
  in
  mr_make (Sla_lexer.Ident "panic") "panic" span
  :: mr_make (Sla_lexer.Symbol Sla_lexer.L_paren) "(" span
  :: contents
  @ [ mr_make (Sla_lexer.Symbol Sla_lexer.R_paren) ")" span ]

(* slabob P0-F (2026-12-27): builtin macro fallback, used only
   when no [macro_rules!] definition of the name precedes the
   invocation in this file (a user/crate definition always
   shadows the builtin, so whole-program bob builds keep the
   [main.rt] definitions of [cat!]/[words!]/[put!]/[free!]/
   [w!]/[t!]/[m!] verbatim).  The fallback exists for
   single-module direct feed, where those crate macros and
   [crate::text]/[crate::math] are absent.  Real semantics:
   [assert!(cond)] / [assert!(cond, "msg")] panics when the
   condition is false (further format arguments are dropped);
   [matches!(expr, pat)] is a [match] with top-level
   or-patterns split into arms and a guard attached to each
   arm (literal/range/slice patterns stay as loud as the
   underlying match-pattern surface); [vec![a, b]] /
   [vec![x; n]] / [vec![]] build a [Vec] by push/resize.
   Single-module stubs, deliberately lossy and documented:
   [free!(...)] and [put!(...)] expand to unit (arguments not
   evaluated; the lists still drop at scope end, appended
   text is lost), [cat!(...)]/[words!(...)] expand to the
   empty string, [w!("...")] to [0], [t!("...")]/[m!("...")]
   keep their literal as a string.  Only previously-rejected
   invocations are newly accepted, so no cache-epoch bump. *)
let mr_builtin_names =
  [ "panic"; "assert"; "debug_assert"; "matches"; "vec"; "free";
    "put"; "cat"; "words"; "w"; "t"; "m"; "println"; "print";
    "eprintln"; "eprint"; "format"; "cfg"; "concat"; "env" ]

let mr_split_top (sep : Sla_lexer.symbol) toks =
  let rec go depth acc_rev cur_rev = function
    | [] -> List.rev (List.rev cur_rev :: acc_rev)
    | t :: rest ->
        if depth = 0 && t.Sla_lexer.kind = Sla_lexer.Symbol sep then
          go depth (List.rev cur_rev :: acc_rev) [] rest
        else
          let depth' =
            if mr_is_open t.Sla_lexer.kind then depth + 1
            else if mr_is_close t.Sla_lexer.kind then depth - 1
            else depth
          in
          go depth' acc_rev (t :: cur_rev) rest
  in
  go 0 [] [] toks

let mr_builtin_expand ~mname span inner =
  let sym s lex = mr_make (Sla_lexer.Symbol s) lex span in
  let kw k = mr_make (Sla_lexer.Keyword k) k span in
  let id i = mr_make (Sla_lexer.Ident i) i span in
  let unit_block =
    [ sym Sla_lexer.L_paren "("; kw "if"; id "true";
      sym Sla_lexer.L_brace "{"; sym Sla_lexer.R_brace "}";
      sym Sla_lexer.R_paren ")" ]
  in
  let empty_string =
    [ mr_make (Sla_lexer.String_lit "\"\"") "\"\"" span ]
  in
  match mname with
  | "panic" -> mr_panic_expand span inner
  | "println" | "print" | "eprintln" | "eprint" | "format" ->
      (* slabob R5-C: the print macro family maps onto the
         existing [println]/[format] builtin calls (format
         string plus [{}]/[{:?}] holes, evaluated in order);
         [print]/[eprint] omit the newline and [eprintln]/
         [eprint] currently write to stdout because the SA
         runtime surface has no stderr extern (documented
         lossy in FEED_LOG).  [println!()] with no arguments
         prints a bare newline. *)
      let inner =
        if inner = [] && (mname = "println" || mname = "eprintln")
        then [ mr_make (Sla_lexer.String_lit "\"\"") "\"\"" span ]
        else inner
      in
      id mname :: sym Sla_lexer.L_paren "(" :: inner
      @ [ sym Sla_lexer.R_paren ")" ]
  | "assert" | "debug_assert" -> (
      match mr_split_top Sla_lexer.Comma inner with
      | cond :: rest when cond <> [] ->
          let msg =
            match rest with
            | [ [ ({ Sla_lexer.kind = Sla_lexer.String_lit _; _ }
                    as lit) ] ] ->
                [ lit ]
            | _ ->
                [ mr_make
                    (Sla_lexer.String_lit "\"assertion failed\"")
                    "\"assertion failed\"" span ]
          in
          [ sym Sla_lexer.L_paren "("; kw "if";
            sym Sla_lexer.Bang "!"; sym Sla_lexer.L_paren "(" ]
          @ cond
          @ [ sym Sla_lexer.R_paren ")"; sym Sla_lexer.L_brace "{";
              id "panic"; sym Sla_lexer.L_paren "(" ]
          @ msg
          @ [ sym Sla_lexer.R_paren ")"; sym Sla_lexer.Semicolon ";";
              sym Sla_lexer.R_brace "}"; sym Sla_lexer.R_paren ")" ]
      | _ ->
          mr_err span "assert! with no condition is not supported")
  | "matches" -> (
      match mr_split_top Sla_lexer.Comma inner with
      | expr :: pat_parts when expr <> [] && pat_parts <> [] ->
          let pat_all =
            List.concat
              (List.mapi
                 (fun i part ->
                   if i = 0 then part
                   else sym Sla_lexer.Comma "," :: part)
                 pat_parts)
          in
          (* split a top-level [if guard] off the pattern *)
          let rec split_guard depth acc_rev = function
            | [] -> (List.rev acc_rev, [])
            | t :: rest
              when depth = 0
                   && t.Sla_lexer.kind = Sla_lexer.Keyword "if" ->
                (List.rev acc_rev, rest)
            | t :: rest ->
                let depth' =
                  if mr_is_open t.Sla_lexer.kind then depth + 1
                  else if mr_is_close t.Sla_lexer.kind then depth - 1
                  else depth
                in
                split_guard depth' (t :: acc_rev) rest
          in
          let pat, guard = split_guard 0 [] pat_all in
          let guard_toks =
            if guard = [] then [] else kw "if" :: guard
          in
          let arms =
            List.concat_map
              (fun alt ->
                alt @ guard_toks
                @ [ sym Sla_lexer.Fat_arrow "=>"; id "true";
                    sym Sla_lexer.Comma "," ])
              (mr_split_top Sla_lexer.Pipe pat)
          in
          [ sym Sla_lexer.L_paren "("; kw "match";
            sym Sla_lexer.L_paren "(" ]
          @ expr
          @ [ sym Sla_lexer.R_paren ")"; sym Sla_lexer.L_brace "{" ]
          @ arms
          @ [ id "_"; sym Sla_lexer.Fat_arrow "=>"; id "false";
              sym Sla_lexer.R_brace "}"; sym Sla_lexer.R_paren ")" ]
      | _ ->
          mr_err span
            "matches! needs an expression and a pattern")
  | "vec" ->
      let vec_new =
        [ id "Vec"; sym Sla_lexer.Double_colon "::"; id "new";
          sym Sla_lexer.L_paren "("; sym Sla_lexer.R_paren ")" ]
      in
      if inner = [] then vec_new
      else
        let body =
          match mr_split_top Sla_lexer.Semicolon inner with
          | [ elem; count ] when elem <> [] && count <> [] ->
              [ id "__slabob_v"; sym Sla_lexer.Dot "."; id "resize";
                sym Sla_lexer.L_paren "(" ]
              @ count
              @ [ sym Sla_lexer.Comma "," ] @ elem
              @ [ sym Sla_lexer.R_paren ")";
                  sym Sla_lexer.Semicolon ";" ]
          | _ ->
              List.concat_map
                (fun elem ->
                  if elem = [] then []
                  else
                    [ id "__slabob_v"; sym Sla_lexer.Dot ".";
                      id "push"; sym Sla_lexer.L_paren "(" ]
                    @ elem
                    @ [ sym Sla_lexer.R_paren ")";
                        sym Sla_lexer.Semicolon ";" ])
                (mr_split_top Sla_lexer.Comma inner)
        in
        [ sym Sla_lexer.L_paren "("; kw "if"; id "true";
          sym Sla_lexer.L_brace "{"; kw "let"; kw "mut";
          id "__slabob_v"; sym Sla_lexer.Equal "=" ]
        @ vec_new
        @ [ sym Sla_lexer.Semicolon ";" ] @ body
        @ [ id "__slabob_v"; sym Sla_lexer.R_brace "}";
            sym Sla_lexer.R_paren ")" ]
  | "simd_swizzle" -> (
      (* slabob R6: [simd_swizzle!(b, [4, 5, ...])] (render.rt)
         expands to a placeholder call; SIMD lane semantics
         are not modelled, so lowering rejects it loudly
         naming the placeholder instead of a parse wall. *)
      match mr_split_top Sla_lexer.Comma inner with
      | value :: index_parts when value <> [] ->
          let indices =
            List.concat
              (List.mapi
                 (fun i part ->
                    if i = 0 then part
                    else sym Sla_lexer.Comma "," :: part)
                 index_parts)
          in
          let indices =
            match indices with
            | { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.L_bracket; _ }
              :: rest -> (
                match List.rev rest with
                | { Sla_lexer.kind =
                      Sla_lexer.Symbol Sla_lexer.R_bracket; _ }
                  :: rev_rest ->
                    List.rev rev_rest
                | _ -> indices)
            | _ -> indices
          in
          [ id "__sla_simd_swizzle"; sym Sla_lexer.L_paren "(" ]
          @ value
          @ [ sym Sla_lexer.Comma "," ] @ indices
          @ [ sym Sla_lexer.R_paren ")" ]
      | _ ->
          mr_err span
            "simd_swizzle! needs a value and lane indices")
  | "cfg" -> (
      (* demo-93: cfg! evaluates any()/all()/not() over
         unknown cfg names as false (no target cfg set is
         modelled), warned as a downgrade. *)
      let rec eval toks =
        match toks with
        | [ { Sla_lexer.kind = Sla_lexer.Ident "any"; _ };
            { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.L_paren; _ };
            { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.R_paren; _ } ] ->
            false
        | [ { Sla_lexer.kind = Sla_lexer.Ident "all"; _ };
            { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.L_paren; _ };
            { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.R_paren; _ } ] ->
            true
        | { Sla_lexer.kind = Sla_lexer.Ident ("any" | "all" as op); _ }
          :: { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.L_paren; _ }
          :: rest -> (
            match List.rev rest with
            | { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.R_paren; _ }
              :: rev_inner ->
                let parts =
                  mr_split_top Sla_lexer.Comma (List.rev rev_inner)
                in
                if op = "any" then List.exists eval parts
                else List.for_all eval parts
            | _ -> false)
        | { Sla_lexer.kind = Sla_lexer.Ident "not"; _ }
          :: { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.L_paren; _ }
          :: rest -> (
            match List.rev rest with
            | { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.R_paren; _ }
              :: rev_inner ->
                not (eval (List.rev rev_inner))
            | _ -> false)
        | _ -> false
      in
      Sla_error.warn span
        "cfg! evaluated with no modelled target cfg set          (unknown cfg names are false; downgrade)";
      [ id (if eval inner then "true" else "false") ])
  | "concat" -> (
      (* demo-99: concat! joins string literal arguments. *)
      let parts =
        List.filter_map
          (function
            | [ { Sla_lexer.kind = Sla_lexer.String_lit lit; _ } ]
              when String.length lit >= 2 ->
                Some (String.sub lit 1 (String.length lit - 2))
            | _ -> None)
          (mr_split_top Sla_lexer.Comma inner)
      in
      if List.length parts
         <> List.length (mr_split_top Sla_lexer.Comma inner)
      then
        mr_err span "concat! needs string literal arguments"
      else
        [ mr_make
            (Sla_lexer.String_lit
               ("\"" ^ String.concat "" parts ^ "\""))
            ("\"" ^ String.concat "" parts ^ "\"") span ])
  | "env" -> (
      (* demo-99: env! reads the build environment; a
         missing variable is the empty string, warned. *)
      match inner with
      | [ { Sla_lexer.kind = Sla_lexer.String_lit lit; _ } ]
        when String.length lit >= 2 -> (
          let name = String.sub lit 1 (String.length lit - 2) in
          match Sys.getenv_opt name with
          | Some v when not (String.contains v '"') ->
              [ mr_make (Sla_lexer.String_lit ("\"" ^ v ^ "\""))
                  ("\"" ^ v ^ "\"") span ]
          | _ ->
              Sla_error.warn span
                (Printf.sprintf
                   "env!(%S) not set (or unquotable) at build                     time; empty string (downgrade)" name);
              empty_string)
      | _ -> mr_err span "env! needs one string literal argument")
  | "free" | "put" -> unit_block
  | "cat" | "words" -> empty_string
  | "w" -> [ mr_make (Sla_lexer.Int_lit "0") "0" span ]
  | "t" | "m" -> (
      match inner with
      | [ ({ Sla_lexer.kind = Sla_lexer.String_lit _; _ } as lit) ] ->
          [ lit ]
      | _ -> empty_string)
  | _ ->
      mr_err span
        (Printf.sprintf
           "unknown macro %s!: no macro_rules! %s is defined \
            before this use in this file, and it is not a slabob \
            builtin (panic!/assert!/debug_assert!/matches!/vec!/cfg!/concat!/env! and the \
            single-module stubs free!/put!/cat!/words!/w!/t!/m!)"
           mname mname)

let mr_expand_tokens toks =
  let rec has_trigger = function
    | { Sla_lexer.kind = Sla_lexer.Ident _; _ }
      :: { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.Bang; _ }
      :: _ ->
        true
    | _ :: rest -> has_trigger rest
    | [] -> false
  in
  if not (has_trigger toks) then toks
  else
    let table : (string, mr_arm list) Hashtbl.t = Hashtbl.create 16 in
    let rec scan depth toks acc_rev =
      match toks with
      | [] -> List.rev acc_rev
      | { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.Hash; _ }
        :: { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.L_bracket; _ }
        :: { Sla_lexer.kind =
               Sla_lexer.Ident ("macro_export" | "macro_use"); _ }
        :: { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.R_bracket; _ }
        :: rest
        when (match rest with
              | { Sla_lexer.kind = Sla_lexer.Ident "macro_rules"; _ }
                :: _ -> true
              | { Sla_lexer.kind = Sla_lexer.Keyword "mod"; _ } :: _ ->
                  true
              | { Sla_lexer.kind = Sla_lexer.Keyword "pub"; _ }
                :: { Sla_lexer.kind = Sla_lexer.Keyword "mod"; _ }
                :: _ -> true
              | _ -> false) ->
          (* Z2 imported macros: the module loaders read
             [#[macro_export]] / [#[macro_use]] off the raw
             token stream to seed other modules; the
             attribute itself carries no declaration, so it
             is dropped here instead of hitting the
             unknown-attribute error.  Before anything else
             it stays loud. *)
          scan depth rest acc_rev
      | { Sla_lexer.kind = Sla_lexer.Ident "macro_rules"; _ } as t1
        :: { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.Bang; _ }
        :: { Sla_lexer.kind = Sla_lexer.Ident mname; _ } :: rest ->
          (match rest with
           | open_tok :: _ when mr_is_open open_tok.Sla_lexer.kind ->
               (match mr_split_group rest with
                | Some (inner, after) ->
                    let arms =
                      mr_parse_arms ~mname t1.Sla_lexer.span inner
                    in
                    Hashtbl.replace table mname arms;
                    scan depth after acc_rev
                | None ->
                    mr_err t1.Sla_lexer.span
                      (Printf.sprintf
                         "macro_rules! %s: unbalanced definition \
                          delimiters"
                         mname))
           | _ ->
               mr_err t1.Sla_lexer.span
                 (Printf.sprintf
                    "expected { (matcher) => {body}; ... } after \
                     macro_rules! %s"
                    mname))
      | { Sla_lexer.kind = Sla_lexer.Ident mname; _ } as t1
        :: { Sla_lexer.kind = Sla_lexer.Symbol Sla_lexer.Bang; _ }
        :: rest ->
          (match rest with
           | open_tok :: _
             when mr_is_open open_tok.Sla_lexer.kind
                  && (Hashtbl.mem table mname
                      || List.mem mname mr_builtin_names
                      || open_tok.Sla_lexer.kind
                         <> Sla_lexer.Symbol Sla_lexer.L_brace) ->
               (* An unknown [name!{...}] is left alone: it is the
                  fallible-sugar return type [fn f() -> T! { ... }]
                  shape, which the parser owns.  Unknown
                  [name!(...)] / [name![...]] is a loud macro
                  error below. *)
               (match mr_split_group rest with
                | Some (inner, after) ->
                    if depth >= 64 then
                      mr_err t1.Sla_lexer.span
                        (Printf.sprintf
                           "macro_rules! %s: expansion depth limit \
                            (64) exceeded; recursive macro?"
                           mname);
                    let expanded =
                      match Hashtbl.find_opt table mname with
                      | Some arms ->
                          mr_expand_invocation ~mname
                            t1.Sla_lexer.span arms inner
                      | None ->
                          mr_builtin_expand ~mname
                            t1.Sla_lexer.span inner
                    in
                    let expanded = scan (depth + 1) expanded [] in
                    scan depth after
                      (List.rev_append expanded acc_rev)
                | None ->
                    mr_err t1.Sla_lexer.span
                      (Printf.sprintf
                         "macro invocation %s!: unbalanced \
                          delimiters"
                         mname))
           | _ -> scan depth (List.tl toks) (t1 :: acc_rev))
      | t :: rest -> scan depth rest (t :: acc_rev)
    in
    scan 0 toks []


(* Slabob R6 const-eval prescan: extract the top-level
   [const fn] and [const] declaration token slices of a file
   so they can be parsed in isolation and registered in the
   const-eval environment before the file itself parses
   (a [t!] expansion in [cli] evaluates [text::squeeze],
   whose body lives in another module; a same-file [const]
   may also be used above its declaration).  Only brace
   depth zero is scanned: associated consts and inline-module
   items keep their existing routes.  A slice that fails to
   parse in isolation is skipped -- the real parse of the
   file still reports its own error at the real site. *)
let const_prescan_depth = ref 0

let extract_const_items (toks : Sla_lexer.token list)
    : Sla_lexer.token list list =
  let arr = Array.of_list toks in
  let n = Array.length arr in
  let kind_at i =
    if i < n then arr.(i).Sla_lexer.kind else Sla_lexer.Eof
  in
  let is_open = function
    | Sla_lexer.Symbol
        (Sla_lexer.L_brace | Sla_lexer.L_paren | Sla_lexer.L_bracket) ->
        true
    | _ -> false
  in
  let is_close = function
    | Sla_lexer.Symbol
        (Sla_lexer.R_brace | Sla_lexer.R_paren | Sla_lexer.R_bracket) ->
        true
    | _ -> false
  in
  (* end index (exclusive) of a const-fn slice starting at
     [start]: the matching close of the first [{] at bracket
     depth zero (the body; struct literals inside it nest) *)
  let fn_slice_end start =
    let rec seek i depth =
      if i >= n then n
      else
        match kind_at i with
        | Sla_lexer.Symbol Sla_lexer.L_brace when depth = 0 ->
            let rec close j d =
              if j >= n then n
              else if is_open (kind_at j) then close (j + 1) (d + 1)
              else if is_close (kind_at j) then
                if d <= 1 then j + 1 else close (j + 1) (d - 1)
              else close (j + 1) d
            in
            close i 0
        | k when is_open k -> seek (i + 1) (depth + 1)
        | k when is_close k -> seek (i + 1) (depth - 1)
        | Sla_lexer.Symbol Sla_lexer.Semicolon when depth = 0 -> i + 1
        | _ -> seek (i + 1) depth
    in
    seek start 0
  in
  let const_slice_end start =
    let rec go i depth =
      if i >= n then n
      else
        match kind_at i with
        | Sla_lexer.Symbol Sla_lexer.Semicolon when depth = 0 -> i + 1
        | k when is_open k -> go (i + 1) (depth + 1)
        | k when is_close k -> go (i + 1) (depth - 1)
        | _ -> go (i + 1) depth
    in
    go start 0
  in
  let slices = ref [] in
  let i = ref 0 in
  let depth = ref 0 in
  while !i < n do
    let start =
      if !depth = 0 then
        match (kind_at !i, kind_at (!i + 1), kind_at (!i + 2)) with
        | Sla_lexer.Keyword "pub", Sla_lexer.Keyword "const", _ ->
            Some !i
        | Sla_lexer.Keyword "const", Sla_lexer.Keyword "fn", _ ->
            Some !i
        | Sla_lexer.Keyword "const", Sla_lexer.Ident _, _ -> Some !i
        | _ -> None
      else None
    in
    match start with
    | Some s ->
        let is_fn =
          kind_at (s + 1) = Sla_lexer.Keyword "fn"
          || kind_at (s + 2) = Sla_lexer.Keyword "fn"
        in
        let e = if is_fn then fn_slice_end s else const_slice_end s in
        if e > s then
          slices := Array.to_list (Array.sub arr s (e - s)) :: !slices;
        i := max e (s + 1)
    | None ->
        (match kind_at !i with
         | k when is_open k -> incr depth
         | k when is_close k -> decr depth
         | _ -> ());
        incr i
  done;
  List.rev !slices

(* AX: [seed_complete] is the caller's proof that the
   text's own type surface is empty (no [struct]/[enum]
   declaration and no generic [fn] header anywhere in it,
   strings and comments included), so [scan_type_surface]
   over its tokens would return four empty lists and the
   seeded parse is byte-identical without it.  Only the
   defcache seed path passes it, under its keyword-count
   guards; every other caller keeps the full scan. *)
(* Z2 imported macros: the top-level [macro_rules!]
   definitions of a token stream as (name, exported, toks),
   for seeding another file/module's parse (the [@import]
   loader and the Rattle module loader).  [exported] is the
   [#[macro_export]] marker (crate-root visibility in Rust).
   Definitions inside a function/impl body are not exported:
   only brace depth zero counts, matching Rust's textual
   scoping for the un-annotated form. *)
let macro_def_tokens (toks : Sla_lexer.token list)
    : (string * bool * Sla_lexer.token list) list =
  let arr = Array.of_list toks in
  let n = Array.length arr in
  let kind_at i =
    if i < n then arr.(i).Sla_lexer.kind else Sla_lexer.Eof
  in
  let is_open = function
    | Sla_lexer.Symbol
        (Sla_lexer.L_brace | Sla_lexer.L_paren | Sla_lexer.L_bracket) ->
        true
    | _ -> false
  in
  let is_close = function
    | Sla_lexer.Symbol
        (Sla_lexer.R_brace | Sla_lexer.R_paren | Sla_lexer.R_bracket) ->
        true
    | _ -> false
  in
  let defs = ref [] in
  let i = ref 0 in
  let depth = ref 0 in
  let exported = ref false in
  while !i < n do
    (match
       (kind_at !i, kind_at (!i + 1), kind_at (!i + 2),
        kind_at (!i + 3))
     with
     | Sla_lexer.Symbol Sla_lexer.Hash,
       Sla_lexer.Symbol Sla_lexer.L_bracket,
       Sla_lexer.Ident "macro_export",
       Sla_lexer.Symbol Sla_lexer.R_bracket
       when !depth = 0 ->
         exported := true;
         i := !i + 4
     | Sla_lexer.Ident "macro_rules", Sla_lexer.Symbol Sla_lexer.Bang,
       Sla_lexer.Ident mname, _
       when !depth = 0 -> (
         let j = ref (!i + 3) in
         match kind_at !j with
         | Sla_lexer.Symbol
             (Sla_lexer.L_brace | Sla_lexer.L_paren
             | Sla_lexer.L_bracket) ->
             let d = ref 0 in
             let started = ref false in
             while !j < n && (not !started || !d > 0) do
               (match kind_at !j with
                | k when is_open k ->
                    incr d;
                    started := true
                | k when is_close k -> decr d
                | _ -> ());
               incr j
             done;
             if kind_at !j = Sla_lexer.Symbol Sla_lexer.Semicolon
             then incr j;
             defs :=
               ( mname, !exported,
                 Array.to_list (Array.sub arr !i (!j - !i)) )
               :: !defs;
             exported := false;
             i := !j
         | _ ->
             exported := false;
             incr i)
     | k, _, _, _ ->
         if is_open k then incr depth
         else if is_close k then decr depth;
         if k <> Sla_lexer.Symbol Sla_lexer.Hash then
           exported := false;
         incr i)
  done;
  List.rev !defs

let rec parse_program ?seed ?const_seed ?(seed_complete = false)
    ?(macro_seed = []) toks =
  (* Z2: imported [macro_rules!] definitions seed the
     expansion table before the file's own tokens, so an
     invocation expands with the defining module's body; a
     same-name definition in the file itself shadows the
     seed (the table replaces), and the seed definitions
     themselves emit no declarations. *)
  let toks =
    Array.of_list
      (mr_expand_tokens
         (List.filter
            (fun t -> t.Sla_lexer.kind <> Sla_lexer.Eof)
            macro_seed
          @ toks))
  in
  let (own_structs, own_enums, own_generic_fns, own_variants) =
    if seed_complete then ([], [], [], [])
    else scan_type_surface_array toks
  in
  let (seed_structs, seed_enums, seed_generic_fns, seed_variants) =
    match seed with
    | Some s -> s
    | None -> ([], [], [], [])
  in
  (* cold36: build the hash registries.  Seed entries go in
     first; for [variant_kinds] add-if-absent keeps the
     seed's first entry for a duplicated (enum, variant),
     matching [List.find_opt] over [seed @ own].  Name sets
     dedup the seed's repeated names as a side effect. *)
  let name_set seed own =
    let t =
      Hashtbl.create
        (max 16 (min 2048 (List.length seed + List.length own)))
    in
    List.iter (fun n -> Hashtbl.replace t n ()) seed;
    List.iter (fun n -> Hashtbl.replace t n ()) own;
    t
  in
  let variant_kinds =
    let t =
      Hashtbl.create
        (max 16
           (min 2048 (List.length seed_variants + List.length own_variants)))
    in
    let add (en, vn, k) =
      if not (Hashtbl.mem t (en, vn)) then Hashtbl.add t (en, vn) k
    in
    List.iter add seed_variants;
    List.iter add own_variants;
    t
  in
  let st =
    { toks; pos = 0;
      struct_names = name_set seed_structs own_structs;
      enum_names = name_set seed_enums own_enums;
      generic_fn_names = name_set seed_generic_fns own_generic_fns;
      tparams = [];
      slice_origin = None;
      variant_kinds;
      macro_names = [];
      in_async = false;
      sublanguages = [];
      saw_defer = false; rattle_compat = false;
      no_range_expr = false; no_cast_expr = false;
      mod_prefix = None;
      copy_types = Hashtbl.create 16;
      const_lens = Hashtbl.create 16;
      const_env = Sla_const_eval.create_env ();
      const_locals = []; const_tparams = [];
      last_const_tparams = []; saw_u128 = false;
      saw_i128 = false;
      loop_depth = 0; loop_val_stack = []; label_stack = [] }
  in
  (* slabob R5-D: prescan integer const declarations for
     array lengths by name; a few passes so a const may
     build on an earlier/later one.  Only simple integer
     expressions (literals, known consts, + - * / % << >>
     and parentheses) register; anything else simply does
     not, and the array-length site errors loudly. *)
  let scan_const_lens () =
    let n = Array.length toks in
    let kind_at i =
      if i < n then toks.(i).Sla_lexer.kind else Sla_lexer.Eof
    in
    let eval toks_slice =
      let arr = Array.of_list toks_slice in
      let pos = ref 0 in
      let peek () =
        if !pos < Array.length arr then arr.(!pos).Sla_lexer.kind
        else Sla_lexer.Eof
      in
      let rec expr () =
        let v = shift () in
        match peek () with
        | Sla_lexer.Symbol Sla_lexer.Plus ->
            incr pos; v + expr ()
        | Sla_lexer.Symbol Sla_lexer.Minus ->
            incr pos; v - expr ()
        | _ -> v
      and shift () =
        let v = term () in
        match peek () with
        | Sla_lexer.Symbol Sla_lexer.Less_less ->
            incr pos; v lsl term ()
        | Sla_lexer.Symbol Sla_lexer.Greater_greater ->
            incr pos; v lsr term ()
        | _ -> v
      and term () =
        let v = factor () in
        match peek () with
        | Sla_lexer.Symbol Sla_lexer.Asterisk ->
            incr pos; v * term ()
        | Sla_lexer.Symbol Sla_lexer.Slash ->
            incr pos;
            let d = term () in
            if d = 0 then raise Exit else v / d
        | Sla_lexer.Symbol Sla_lexer.Percent ->
            incr pos;
            let d = term () in
            if d = 0 then raise Exit else v mod d
        | _ -> v
      and factor () =
        match peek () with
        | Sla_lexer.Int_lit lexeme ->
            incr pos;
            let clean =
              String.concat ""
                (String.split_on_char '_' lexeme)
            in
            let clean =
              let rec strip s =
                let l = String.length s in
                if
                  l > 0
                  && (match s.[l - 1] with
                      | 'u' | 'i' | 's' -> true
                      | _ -> false)
                then strip (String.sub s 0 (l - 1))
                else s
              in
              (* strip a trailing type suffix like [usize] *)
              let rec find i =
                if i >= String.length clean then clean
                else if
                  (clean.[i] >= '0' && clean.[i] <= '9')
                  || clean.[i] = 'x' || clean.[i] = 'b'
                  || clean.[i] = 'o'
                  || (clean.[i] >= 'a' && clean.[i] <= 'f')
                  || (clean.[i] >= 'A' && clean.[i] <= 'F')
                then find (i + 1)
                else String.sub clean 0 i
              in
              ignore strip;
              find 0
            in
            (match int_of_string_opt clean with
             | Some v -> v
             | None -> raise Exit)
        | Sla_lexer.Ident name -> (
            incr pos;
            match Hashtbl.find_opt st.const_lens name with
            | Some v -> v
            | None -> raise Exit)
        | Sla_lexer.Symbol Sla_lexer.Minus ->
            incr pos; -factor ()
        | Sla_lexer.Symbol Sla_lexer.L_paren ->
            incr pos;
            let v = expr () in
            (match peek () with
             | Sla_lexer.Symbol Sla_lexer.R_paren -> incr pos
             | _ -> raise Exit);
            v
        | _ -> raise Exit
      in
      try
        let v = expr () in
        if !pos = Array.length arr then Some v else None
      with Exit -> None
    in
    for _pass = 1 to 4 do
      let i = ref 0 in
      while !i < n do
        (match (kind_at !i, kind_at (!i + 1)) with
         | Sla_lexer.Keyword "const", Sla_lexer.Ident name
           when not (Hashtbl.mem st.const_lens name) -> (
             (* find [=] then slice to [;] at depth zero *)
             let j = ref (!i + 2) in
             while
               !j < n
               && kind_at !j <> Sla_lexer.Symbol Sla_lexer.Equal
               && kind_at !j <> Sla_lexer.Symbol Sla_lexer.Semicolon
             do
               incr j
             done;
             if kind_at !j = Sla_lexer.Symbol Sla_lexer.Equal
             then begin
               let k = ref (!j + 1) in
               let depth = ref 0 in
               while
                 !k < n
                 && not
                      (!depth = 0
                      && kind_at !k
                         = Sla_lexer.Symbol Sla_lexer.Semicolon)
               do
                 (match kind_at !k with
                  | Sla_lexer.Symbol
                      (Sla_lexer.L_paren | Sla_lexer.L_bracket
                      | Sla_lexer.L_brace) ->
                      incr depth
                  | Sla_lexer.Symbol
                      (Sla_lexer.R_paren | Sla_lexer.R_bracket
                      | Sla_lexer.R_brace) ->
                      decr depth
                  | _ -> ());
                 incr k
               done;
               let slice =
                 Array.to_list (Array.sub toks (!j + 1) (!k - !j - 1))
               in
               (match eval slice with
                | Some v -> Hashtbl.replace st.const_lens name v
                | None -> ());
               i := !k
             end)
         | _ -> ());
        incr i
      done
    done
  in
  scan_const_lens ();
  (* Slabob R6 const-eval prescan (rattle mode only): register
     this file's own const fns/consts first (bare names win),
     then merge the whole-program seed from [Sla_rattle_mod]
     (qualified [crate::text::squeeze] keys).  The compat
     directive is a token in the stream at this point. *)
  let rattle_file =
    Array.exists
      (fun t -> t.Sla_lexer.kind = Sla_lexer.Ident "rattle_compat")
      toks
  in
  if rattle_file && !const_prescan_depth = 0 then begin
    let seed_surface =
      ( seed_structs @ own_structs, seed_enums @ own_enums,
        seed_generic_fns @ own_generic_fns,
        seed_variants @ own_variants )
    in
    register_const_items ~seed:seed_surface ~path:[]
      st.const_env (Array.to_list toks);
    match const_seed with
    | Some seed_env -> Sla_const_eval.merge_env st.const_env seed_env
    | None -> ()
  end;
  let decls = ref [] in
  while kind st <> Sla_lexer.Eof do
    decls := List.rev_append (parse_decl st) !decls
  done;
  let decls = List.rev !decls in
  let decls =
    if st.rattle_compat then begin
      (* Slabob R6: a const-generic const fn ([first<const N>])
         exists only for const evaluation -- its signature
         carries the sentinel array length, so it must not
         reach monomorphisation.  Ordinary const fns stay:
         [rl]/[vf] are also called at runtime. *)
      let decls =
        List.filter
          (fun d ->
             match d with
             | Func f ->
                 not
                   (Hashtbl.mem st.const_env.Sla_const_eval.fns
                      f.fname
                   && (match f.ret_ty with
                       | Array_ty (_, n) -> n < 0
                       | _ -> false))
             | _ -> true)
          decls
      in
      let pair_struct name =
        Struct
          { sname = name; stparams = [];
            sfields =
              [ ("lo", Prim Sa_types.U64);
                ("hi", Prim Sa_types.U64) ];
            sopaque = false; sunion = false; sspan = Sla_error.dummy_span }
      in
      let has_struct name =
        List.exists
          (function
            | Struct sd -> sd.sname = name
            | _ -> false)
          decls
      in
      let decls =
        if st.saw_u128 && not (has_struct "u128") then
          pair_struct "u128" :: decls
        else decls
      in
      let decls =
        if st.saw_i128 && not (has_struct "i128") then
          pair_struct "i128" :: decls
        else decls
      in
      (* Slabob R7-C: SIMD lane structs.  Token scan covers
         annotation, [use] and associated-call positions
         ([f64x4::splat]); each lane type gets a lane struct
         plus its mask struct for [simd_lt]/[select]. *)
      let simd_names =
        let seen = ref [] in
        Array.iter
          (fun tok ->
             match tok.Sla_lexer.kind with
             | Sla_lexer.Ident name
               when simd_lane_ty name <> None
                    && not (List.mem name !seen) ->
                 seen := name :: !seen
             | _ -> ())
          st.toks;
        !seen
      in
      let decls =
        List.fold_left
          (fun decls name ->
             match simd_lane_ty name with
           | None -> decls
           | Some (elem, lanes) ->
               let lane_struct sname field_ty =
                 Struct
                   { sname; stparams = [];
                     sfields =
                       List.init lanes (fun i ->
                           ("l" ^ string_of_int i, Prim field_ty));
                     sopaque = false; sunion = false;
                     sspan = Sla_error.dummy_span }
               in
               let decls =
                 if has_struct name then decls
                 else lane_struct name elem :: decls
               in
               let mask = simd_mask_name name in
               if has_struct mask then decls
               else lane_struct mask Sa_types.U8 :: decls)
          decls simd_names
      in
      (* Slabob R8-C/D: atomic slot structs ({v: u64}, stride
         8 in Vec<AtomicUsize>); token scan like SIMD. *)
      let atomic_names =
        let seen = ref [] in
        Array.iter
          (fun tok ->
             match tok.Sla_lexer.kind with
             | Sla_lexer.Ident name
               when atomic_prim_of_name name <> None
                    && not (List.mem name !seen) ->
                 seen := name :: !seen
             | _ -> ())
          st.toks;
        !seen
      in
      List.fold_left
        (fun decls name ->
           if has_struct name then decls
           else
             Struct
               { sname = name; stparams = [];
                 sfields = [ ("v", Prim Sa_types.U64) ];
                 sopaque = false; sunion = false; sspan = Sla_error.dummy_span }
             :: decls)
        decls atomic_names
    end else decls
  in
  let prog = { decls } in
  if st.saw_defer then desugar_defers prog else prog

(* Parse each extracted slice in isolation (rattle compat,
   seeded type surface) and register its const fns/consts
   under [path].  [parse_program] is mutually recursive with
   this through the prescan; the depth guard keeps a slice
   parse from prescanning itself. *)
and register_const_items ~seed ~path env toks =
  let compat_toks =
    List.filter
      (fun t -> t.Sla_lexer.kind <> Sla_lexer.Eof)
      (Sla_lexer.tokenize "@rattle_compat;")
  in
  List.iter
    (fun slice ->
       incr const_prescan_depth;
       let prog =
         try
           Some
             (parse_program ~seed
                (compat_toks @ slice
                 @ [ { Sla_lexer.kind = Sla_lexer.Eof;
                       lexeme = "";
                       span = Sla_error.dummy_span } ]))
         with Sla_error.Error _ -> None
       in
       decr const_prescan_depth;
       match prog with
       | None -> ()
       | Some prog ->
           List.iter
             (fun d ->
                match d with
                | Func f -> Sla_const_eval.register_fn env ~path f
                | Const c -> Sla_const_eval.register_const env ~path c
                | _ -> ())
             prog.decls)
    (extract_const_items toks)


let parse_source ?seed ?const_seed ?seed_complete src =
  parse_program ?seed ?const_seed ?seed_complete
    (Sla_lexer.tokenize src)
