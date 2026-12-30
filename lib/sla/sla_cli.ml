(* BG CLI tool surface (2026-12-24): the SLA-level commands the
   referee plugin exposes as [sa sla build-js|build-wasm|build-c|
   lint|init] (sa_plugin_sla plugin_commands.zig / plugin_cli.zig /
   plugin_file_lint.zig), which ocaml-sci lacked: its host
   build-js/build-wasm/build-c were deferred stubs over [.sa] and
   there was no [sla] namespace, [lint] or [init] at all.

   The referee routes SLA -> SA/SAB -> host [sa build-js] etc.
   Here the three backends transpile the SLA AST directly, over a
   deliberately bounded subset: scalar integer/bool/float/string
   values, fixed arrays and plain structs (JS/C), functions and
   impl methods, if/while/for/break/continue, switch, casts,
   [println]/[print] with [{}] placeholders, [len], [str_eq],
   [panic].  Target-conditional declarations ([@target-begin]
   blocks) materialize first: wasm32 for build-wasm, native
   for build-js/build-c (face7, referee decl_materialize).
   Every program is then run through the full frontend
   ([Sla_frontend.compile_to_sa]) on that variant so
   type/semantic errors are the frontend's; anything outside
   the subset then raises [Unsupported] loudly -- never a
   silent miscompile.
   Generics, enums/match, Vec/Map/Set, closures, borrows, async,
   externs and @import-ed bodies are outside the subset (the
   imported/macro call is rejected by name).  [unsafe { ... }] is
   transparent here: it is only a boundary marker, so the inner
   block is emitted as-is and anything outside the subset inside
   it (raw ptr deref, Vec, ...) is still rejected by name.

   [lint] and [init] mirror the referee semantics and output
   text (plugin_file_lint.zig / runSlaInitCommand) as closely as
   the host allows; see the notes at each implementation. *)

open Sla_ast

exception Unsupported of string

let unsupported fmt =
  Printf.ksprintf (fun s -> raise (Unsupported s)) fmt

type target = Js of [ `Esm | `Cjs ] | C | Wasm

let target_name = function
  | Js _ -> "JS" | C -> "C" | Wasm -> "WASM"

(* Subset value types.  [SInt]/[SFloat] carry the prim so width
   and signedness survive to each backend's wrap/convert rules. *)
type sty =
  | SVoid
  | SBool
  | SInt of Sa_types.prim_type
  | SFloat of Sa_types.prim_type
  | SString
  | SStruct of string
  | SArray of sty * int

let sty_name = function
  | SVoid -> "void"
  | SBool -> "bool"
  | SInt p | SFloat p -> Sa_types.prim_type_name p
  | SString -> "string"
  | SStruct n -> n
  | SArray (e, n) -> Printf.sprintf "[%s; %d]" (match e with
      | SInt p | SFloat p -> Sa_types.prim_type_name p
      | SBool -> "bool" | SString -> "string" | SVoid -> "void"
      | SStruct s -> s | SArray _ -> "[..]") n

let is_unsigned = function
  | Sa_types.U8 | U16 | U32 | U64 -> true
  | _ -> false

let int_bits p = Sa_types.prim_type_bits p

type ctx = {
  target : target;
  funcs : (string, func_decl) Hashtbl.t;
  generic_funcs : (string, unit) Hashtbl.t;
  structs : (string, struct_decl) Hashtbl.t;
  methods : (string * string, func_decl * self_kind) Hashtbl.t;
  consts : (string, const_decl) Hashtbl.t;
  mutable fresh : int;
  mutable ret_sty : sty;
}

let fresh_id ctx =
  ctx.fresh <- ctx.fresh + 1;
  ctx.fresh

let rec sty_of_ty ctx = function
  | Prim Sa_types.Void -> SVoid
  | Prim Sa_types.I1 -> SBool
  | Prim (Sa_types.I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64 as p) ->
      SInt p
  | Prim (Sa_types.F32 | F64 as p) -> SFloat p
  | Prim Sa_types.Ptr -> SString
  | Prim p ->
      unsupported "type %s is outside the %s CLI subset"
        (Sa_types.prim_type_name p) (target_name ctx.target)
  | Array_ty (elem, n) ->
      let e = sty_of_ty ctx elem in
      (match e with
       | SArray _ | SVoid ->
           unsupported "nested/void fixed arrays are outside the %s CLI subset"
             (target_name ctx.target)
       | _ -> SArray (e, n))
  | Struct_ty name ->
      if Hashtbl.mem ctx.structs name then SStruct name
      else unsupported "struct %s is not declared in this file (imported \
                        types are outside the %s CLI subset)"
             name (target_name ctx.target)
  | Enum_ty name ->
      unsupported "enum %s is outside the %s CLI subset" name
        (target_name ctx.target)
  | Vec_ty _ -> unsupported "Vec<T> is outside the %s CLI subset"
                  (target_name ctx.target)
  | Map_ty _ -> unsupported "HashMap/BTreeMap is outside the %s CLI subset"
                  (target_name ctx.target)
  | Set_ty _ -> unsupported "HashSet/BTreeSet is outside the %s CLI subset"
                  (target_name ctx.target)
  | Closure_ty _ -> unsupported "closures are outside the %s CLI subset"
                      (target_name ctx.target)
  | Slice_ty _ -> unsupported "slices are outside the %s CLI subset"
                    (target_name ctx.target)
  | Box_ty _ -> unsupported "Box<T> is outside the %s CLI subset"
                  (target_name ctx.target)
  | Refcell_ty _ -> unsupported "RefCell<T> is outside the %s CLI subset"
                      (target_name ctx.target)
  | Iter_ty _ -> unsupported "iterators are outside the %s CLI subset"
                   (target_name ctx.target)
  | Ref_ty _ | Mut_ref_ty _ -> unsupported "borrow types are outside the %s CLI subset"
                  (target_name ctx.target)
  | Raw_ptr -> unsupported "raw ptr is outside the %s CLI subset"
                 (target_name ctx.target)
  | Ty_var name ->
      unsupported "generic type parameter %s is outside the %s CLI subset"
        name (target_name ctx.target)
  | Generic_ty (name, _) ->
      unsupported "generic type %s<..> is outside the %s CLI subset" name
        (target_name ctx.target)
  | Future_ty _ | Task_ty _ | Rc_ty _ ->
      unsupported "async/Rc types are outside the %s CLI subset"
        (target_name ctx.target)

(* Per-target placement rules, checked on signatures and lets so
   the rejection names the construct instead of emitting junk. *)
let check_placeable ctx ~what sty =
  match (ctx.target, sty) with
  | Wasm, (SString | SStruct _ | SArray _) ->
      unsupported "%s of type %s is outside the WASM CLI subset \
                   (only integer/bool/float values; string literals \
                   may appear in println)" what (sty_name sty)
  | C, SArray _ when what = "parameter" || what = "return value" ->
      unsupported "array %s is outside the C CLI subset" what
  | _ -> ()

let build_ctx target (prog : program) =
  let ctx =
    { target;
      funcs = Hashtbl.create 32;
      generic_funcs = Hashtbl.create 8;
      structs = Hashtbl.create 16;
      methods = Hashtbl.create 16;
      consts = Hashtbl.create 16;
      fresh = 0;
      ret_sty = SVoid }
  in
  List.iter
    (function
      | Func f ->
          if f.ftparams <> [] then
            Hashtbl.replace ctx.generic_funcs f.fname ()
          else Hashtbl.replace ctx.funcs f.fname f
      | Struct s ->
          if s.stparams = [] then Hashtbl.replace ctx.structs s.sname s
      | Impl im ->
          List.iter
            (fun (m, has_self) ->
               if m.ftparams = [] then
                 Hashtbl.replace ctx.methods (im.itype, m.fname)
                   (m, has_self))
            im.imethods
      | Const c -> Hashtbl.replace ctx.consts c.cname c
      | Shader sh ->
          (* z3 (audit P0-3): the JS/C/WASM subset backends
             have no shader emission (no GLSL/WGSL/SPIR-V);
             dropping the declaration silently would claim a
             complete compile.  Refuse loudly, with span. *)
          unsupported
            "shader declaration `%s` at %d:%d is outside the \
             %s CLI subset (no GLSL/WGSL/SPIR-V emission; \
             refusing to silently drop it)"
            sh.shname sh.shspan.line sh.shspan.col
            (target_name target)
      | Test _ | Import _ | Enum _ | Macro _ | Using _
      | Sublanguage_reg _ | Check_hook _ | Type_alias _ -> ())
    prog.decls;
  ctx

let emitted_funcs ctx =
  Hashtbl.fold
    (fun _ f acc -> if f.is_proto then acc else f :: acc)
    ctx.funcs []
  |> List.sort (fun a b -> compare a.fname b.fname)

let emitted_methods ctx =
  Hashtbl.fold
    (fun (ty, name) (m, has_self) acc ->
       if m.is_proto then acc else (ty, name, m, has_self) :: acc)
    ctx.methods []
  |> List.sort (fun (a, b, _, _) (c, d, _, _) -> compare (a, b) (c, d))

let check_func_signature ctx (f : func_decl) =
  if f.is_extern && not f.is_proto then
    unsupported "extern fn %s is outside the %s CLI subset" f.fname
      (target_name ctx.target);
  if f.is_variadic then
    unsupported "variadic fn %s is outside the %s CLI subset" f.fname
      (target_name ctx.target);
  List.iter
    (fun p ->
       if p.pborrow || p.pref then
         unsupported "borrow parameter %s of fn %s is outside the %s CLI subset"
           p.pname f.fname (target_name ctx.target);
       check_placeable ctx ~what:"parameter" (sty_of_ty ctx p.pty))
    f.params;
  check_placeable ctx ~what:"return value" (sty_of_ty ctx f.ret_ty)

(* ---- type inference over the subset ---- *)

type env = (string * (string * sty)) list

let env_lookup env name = List.assoc_opt name env

let promote_int a b =
  match (a, b) with
  | SInt pa, SInt pb ->
      let ba = int_bits pa and bb = int_bits pb in
      if ba > bb then SInt pa
      else if bb > ba then SInt pb
      else if is_unsigned pa || is_unsigned pb then
        SInt (match ba with 8 -> Sa_types.U8 | 16 -> U16 | 32 -> U32 | _ -> U64)
      else SInt pa
  | SBool, SInt _ -> b
  | SInt _, SBool -> a
  | _ -> a

let rec infer ctx (env : env) (e : expr) : sty =
  match e.edesc with
  | Int_lit (_, Some p) ->
      (match p with
       | Sa_types.I1 -> SBool
       | Sa_types.F32 | F64 -> SFloat p
       | Sa_types.Ptr | Void | Blob_handle | V128 -> SInt Sa_types.I64
       | _ -> SInt p)
  | Int_lit (_, None) -> SInt Sa_types.I64
  | Float_lit (_, suf) ->
      SFloat (Option.value suf ~default:Sa_types.F64)
  | String_lit _ -> SString
  | Bool_lit _ -> SBool
  | Ident name ->
      (match env_lookup env name with
       | Some (_, sty) -> sty
       | None ->
           (match Hashtbl.find_opt ctx.consts name with
            | Some c -> sty_of_ty ctx c.cty
            | None ->
                unsupported "identifier %s is not a local or const in the \
                             %s CLI subset" name (target_name ctx.target)))
  | Call (name, args) -> infer_call ctx env name args
  | Binary (op, a, b) ->
      let ta = infer ctx env a and tb = infer ctx env b in
      (match op with
       | And | Or -> SBool
       | Eq | Ne | Lt | Le | Gt | Ge -> SBool
       | Add when ta = SString && tb = SString -> SString
       | Shl | Shr -> ta
       | Add | Sub | Mul | Div | Rem | Bit_and | Bit_or | Bit_xor ->
           (match (ta, tb) with
            | SFloat Sa_types.F64, _ | _, SFloat Sa_types.F64 ->
                SFloat Sa_types.F64
            | SFloat _, _ | _, SFloat _ -> SFloat Sa_types.F32
            | _ -> promote_int ta tb))
  | Unary (op, a) ->
      let ta = infer ctx env a in
      (match op with
       | Neg -> ta
       | Not -> (match ta with SBool -> SBool | _ -> ta)
       | Bit_not -> ta)
  | If_expr (_, then_b, else_b) ->
      let tt = infer_block_tail ctx env then_b in
      (match else_b with
       | None -> SVoid
       | Some eb ->
           let te = infer_block_tail ctx env eb in
           if tt = SVoid then te else tt)
  | Array_lit elems ->
      let elem =
        match elems with
        | [] -> SInt Sa_types.I64
        | e0 :: _ -> infer ctx env e0
      in
      SArray (elem, List.length elems)
  | Array_repeat (v, n) -> SArray (infer ctx env v, n)
  | Index (arr, idx) ->
      ignore (infer ctx env idx);
      (match infer ctx env arr with
       | SArray (elem, _) -> elem
       | t ->
           unsupported "indexing a %s value is outside the %s CLI subset"
             (sty_name t) (target_name ctx.target))
  | Struct_lit (name, _fields, _base) ->
      if Hashtbl.mem ctx.structs name then SStruct name
      else unsupported "struct literal %s is not declared in this file" name
  | Field (recv, field) ->
      (match infer ctx env recv with
       | SStruct name ->
           let s = Hashtbl.find ctx.structs name in
           (match List.assoc_opt field s.sfields with
            | Some ty -> sty_of_ty ctx ty
            | None ->
                unsupported "struct %s has no field %s" name field)
       | SArray _ when field = "len" -> SInt Sa_types.I64
       | SString when field = "len" -> SInt Sa_types.I64
       | t ->
           unsupported "field access .%s on a %s value is outside the %s \
                        CLI subset" field (sty_name t)
             (target_name ctx.target))
  | Method_call (recv, mname, args) ->
      let tr = infer ctx env recv in
      (match tr with
       | SStruct tyname ->
           (match Hashtbl.find_opt ctx.methods (tyname, mname) with
            | Some (m, _) ->
                List.iter (fun a -> ignore (infer ctx env a)) args;
                sty_of_ty ctx m.ret_ty
            | None ->
                unsupported "method %s.%s is not declared in this file"
                  tyname mname)
       | (SArray _ | SString) when mname = "len" -> SInt Sa_types.I64
       | t ->
           unsupported "method call .%s() on a %s value is outside the %s \
                        CLI subset" mname (sty_name t)
             (target_name ctx.target))
  | Assoc_call (tyname, mname, args) ->
      (match Hashtbl.find_opt ctx.methods (tyname, mname) with
       | Some (m, _) ->
           List.iter (fun a -> ignore (infer ctx env a)) args;
           sty_of_ty ctx m.ret_ty
       | None ->
           unsupported "associated call %s::%s is outside the %s CLI subset"
             tyname mname (target_name ctx.target))
  | Switch_expr (_, cases) ->
      let rec find = function
        | [] -> SVoid
        | c :: rest ->
            let t = infer_block_tail ctx env c.sbody in
            if t = SVoid then find rest else t
      in
      find cases
  | Cast (_, ty) -> sty_of_ty ctx ty
  | Enum_lit (name, _, _) ->
      unsupported "enum literal %s::.. is outside the %s CLI subset" name
        (target_name ctx.target)
  | Match_expr _ ->
      unsupported "match is outside the %s CLI subset"
        (target_name ctx.target)
  | Ref _ | Borrow _ | Ref_mut _ ->
      unsupported "borrow expressions are outside the %s CLI subset"
        (target_name ctx.target)
  | Deref _ ->
      unsupported "dereference is outside the %s CLI subset"
        (target_name ctx.target)
  | Try _ ->
      unsupported "try (?) propagation is outside the %s CLI subset"
        (target_name ctx.target)
  | Closure _ | Apply _ ->
      unsupported "closures are outside the %s CLI subset"
        (target_name ctx.target)
  | Generic_call (name, _, _) ->
      unsupported "generic call %s<..> is outside the %s CLI subset" name
        (target_name ctx.target)
  | Generic_struct_lit (name, _, _, _) ->
      unsupported "generic struct literal %s<..> is outside the %s CLI subset"
        name (target_name ctx.target)
  | Generic_enum_lit (name, _, _, _) ->
      unsupported "generic enum literal %s<..> is outside the %s CLI subset"
        name (target_name ctx.target)
  | Some_ctor _ | None_ctor | Ok_ctor _ | Err_ctor _ ->
      unsupported "Option/Result constructors are outside the %s CLI subset"
        (target_name ctx.target)
  | Unsafe_expr b -> infer_block_tail ctx env b
  | Await _ | Opt_chain _ | Nullish _ | Go_spawn _ ->
      unsupported "async/optional-chaining expressions are outside the %s CLI subset"
        (target_name ctx.target)

and infer_block_tail ctx env (b : block) : sty =
  (* Lets inside the block extend the env for the tail; other
     statements do not bind.  Shadowing order matches emission. *)
  let env =
    List.fold_left
      (fun env stmt ->
         match stmt.sdesc with
         | Let (name, ty_opt, init) | Let_const (name, ty_opt, init) ->
             let sty =
               match ty_opt with
               | Some ty -> sty_of_ty ctx ty
               | None -> infer ctx env init
             in
             (name, ("", sty)) :: env
         | _ -> env)
      env b.stmts
  in
  match b.tail with
  | Some e -> infer ctx env e
  | None -> SVoid

and infer_call ctx env name args =
  match name with
  | "println" | "print" ->
      List.iter (fun a -> ignore (infer ctx env a)) args;
      SVoid
  | "panic" ->
      List.iter (fun a -> ignore (infer ctx env a)) args;
      SVoid
  | "len" ->
      (match args with
       | [ a ] ->
           (match infer ctx env a with
            | SString | SArray _ -> SInt Sa_types.I64
            | t ->
                unsupported "len() of a %s value is outside the %s CLI subset"
                  (sty_name t) (target_name ctx.target))
       | _ -> unsupported "len() takes one argument")
  | "str_eq" ->
      List.iter (fun a -> ignore (infer ctx env a)) args;
      SBool
  | _ ->
      if Hashtbl.mem ctx.generic_funcs name then
        unsupported "generic fn %s is outside the %s CLI subset" name
          (target_name ctx.target);
      (match Hashtbl.find_opt ctx.funcs name with
       | Some f ->
           if f.is_proto then
             unsupported "extern fn %s is outside the %s CLI subset" name
               (target_name ctx.target);
           if List.length args <> List.length f.params then
             unsupported "call to %s with %d arguments (declared %d)" name
               (List.length args) (List.length f.params);
           List.iter (fun a -> ignore (infer ctx env a)) args;
           sty_of_ty ctx f.ret_ty
       | None ->
           unsupported "call to %s is outside the %s CLI subset (not a \
                        function declared in this file; macros, imports \
                        and std surfaces are not transpiled)" name
             (target_name ctx.target))

(* println/print format splitting: [{}] placeholders in a literal
   first argument, mirroring the native frontend.  Returns the
   literal segments (n_args+1 of them) or [None] when the first
   argument is a plain string value with no format arguments. *)
let split_format fmt =
  let n = String.length fmt in
  let segs = ref [] and cur = Buffer.create 32 in
  let rec go i =
    if i >= n then begin
      segs := Buffer.contents cur :: !segs;
      List.rev !segs
    end else if fmt.[i] = '{' && i + 1 < n && fmt.[i + 1] = '}' then begin
      segs := Buffer.contents cur :: !segs;
      Buffer.clear cur;
      go (i + 2)
    end else begin
      Buffer.add_char cur fmt.[i];
      go (i + 1)
    end
  in
  go 0

let format_parts ctx name args =
  match args with
  | [] -> ([ "" ], [])
  | first :: rest ->
      (match first.edesc with
       | String_lit fmt ->
           let segs = split_format fmt in
           if List.length segs - 1 <> List.length rest then
             unsupported "%s format has %d placeholders but %d arguments"
               name (List.length segs - 1) (List.length rest);
           (segs, rest)
       | Ident cname when rest = [] ->
           (match Hashtbl.find_opt ctx.consts cname with
            | Some { cvalue = { edesc = String_lit fmt; _ }; _ } ->
                let segs = split_format fmt in
                if List.length segs > 1 then
                  unsupported "%s const format has placeholders but no \
                               arguments" name;
                (segs, [])
            | _ -> ([ ""; "" ], [ first ]))
       | _ ->
           if rest <> [] then
             unsupported "%s with format arguments needs a string literal \
                          format in the %s CLI subset" name
               (target_name ctx.target);
           ([ ""; "" ], [ first ]))

(* Integer literal lexeme -> (decimal/hex text without underscores
   or suffix). *)
let int_lexeme raw =
  let s = String.concat "" (String.split_on_char '_' raw) in
  let n = String.length s in
  let rec cut i =
    if i >= n then n
    else
      let c = s.[i] in
      if (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
         || (c >= 'A' && c <= 'F') || c = 'x' || c = 'X' || c = 'b'
         || c = 'o'
      then cut (i + 1)
      else i
  in
  (* suffix starts at the first i/u letter that is not part of a
     hex digit run; the lexer already validated the lexeme, so a
     simple scan for the suffix spellings is enough *)
  let is_hex =
    n > 2 && s.[0] = '0' && (s.[1] = 'x' || s.[1] = 'X')
  in
  let suffixes =
    if is_hex then
      [ "i8"; "i16"; "i32"; "i64"; "u8"; "u16"; "u32"; "u64";
        "char"; "byte" ]
    else
      [ "i8"; "i16"; "i32"; "i64"; "u8"; "u16"; "u32"; "u64"; "f32"; "f64";
        "char"; "byte" ]
  in
  let rec strip = function
    | [] -> s
    | suf :: rest ->
        let m = String.length suf in
        if n > m && String.sub s (n - m) m = suf then
          String.sub s 0 (n - m)
        else strip rest
  in
  ignore cut;
  strip suffixes

let float_lexeme v =
  if v <> v then unsupported "NaN float literal is outside the CLI subset";
  if v = infinity || v = neg_infinity then
    unsupported "infinite float literal is outside the CLI subset";
  let s = Printf.sprintf "%.17g" v in
  if String.contains s '.' || String.contains s 'e' then s else s ^ ".0"

let escape_string s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
       match c with
       | '"' -> Buffer.add_string b "\\\""
       | '\\' -> Buffer.add_string b "\\\\"
       | '\n' -> Buffer.add_string b "\\n"
       | '\r' -> Buffer.add_string b "\\r"
       | '\t' -> Buffer.add_string b "\\t"
       | c when Char.code c < 0x20 ->
           Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c))
       | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let sanitize name =
  String.map
    (fun c ->
       if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
          || (c >= '0' && c <= '9') || c = '_'
       then c else '_')
    name

(* ================= JS backend =================
   Numbers are IEEE doubles: 32-bit and narrower integers wrap
   exactly (|0 / >>>0 / shift pairs), i64/u64 are exact only
   within 2^53 (documented subset limit), division truncates. *)

let js_wrap sty s =
  match sty with
  | SInt Sa_types.I32 -> Printf.sprintf "((%s) | 0)" s
  | SInt Sa_types.U32 -> Printf.sprintf "((%s) >>> 0)" s
  | SInt Sa_types.I8 -> Printf.sprintf "(((%s) << 24) >> 24)" s
  | SInt Sa_types.I16 -> Printf.sprintf "(((%s) << 16) >> 16)" s
  | SInt Sa_types.U8 -> Printf.sprintf "((%s) & 255)" s
  | SInt Sa_types.U16 -> Printf.sprintf "((%s) & 65535)" s
  | SFloat Sa_types.F32 -> Printf.sprintf "Math.fround(%s)" s
  | SBool -> Printf.sprintf "!!(%s)" s
  | _ -> Printf.sprintf "(%s)" s

let js_convert _ctx sty s = js_wrap sty s

let rec js_expr ctx env (e : expr) : string =
  let sty = infer ctx env e in
  match e.edesc with
  | Int_lit (raw, _) -> int_lexeme raw
  | Float_lit (v, _) -> float_lexeme v
  | String_lit s -> "\"" ^ escape_string s ^ "\""
  | Bool_lit b -> if b then "true" else "false"
  | Ident name ->
      (match env_lookup env name with
       | Some (emitted, _) -> emitted
       | None -> "v_" ^ sanitize name (* const *))
  | Call (name, args) -> js_call ctx env name args
  | Binary (op, a, b) ->
      let ta = infer ctx env a and tb = infer ctx env b in
      let sa = js_expr ctx env a and sb = js_expr ctx env b in
      (match op with
       | And -> Printf.sprintf "(%s && %s)" sa sb
       | Or -> Printf.sprintf "(%s || %s)" sa sb
       | Eq | Ne ->
           (match (ta, tb) with
            | SStruct _, _ | SArray _, _ ->
                unsupported "aggregate equality is outside the JS CLI subset"
            | _ ->
                Printf.sprintf "(%s %s %s)" sa
                  (if op = Eq then "===" else "!==") sb)
       | Lt | Le | Gt | Ge ->
           let sym =
             match op with Lt -> "<" | Le -> "<=" | Gt -> ">" | _ -> ">="
           in
           let (sa, sb) =
             match (ta, tb) with
             | SInt Sa_types.U32, _ | _, SInt Sa_types.U32 ->
                 (Printf.sprintf "(%s >>> 0)" sa,
                  Printf.sprintf "(%s >>> 0)" sb)
             | _ -> (sa, sb)
           in
           Printf.sprintf "(%s %s %s)" sa sym sb
       | Add when ta = SString ->
           Printf.sprintf "(%s + %s)" sa sb
       | Div ->
           (match sty with
            | SFloat _ -> Printf.sprintf "(%s / %s)" sa sb
            | SInt Sa_types.U32 ->
                Printf.sprintf "(((%s >>> 0) / (%s >>> 0)) >>> 0)" sa sb
            | _ -> js_wrap sty (Printf.sprintf "Math.trunc(%s / %s)" sa sb))
       | Rem ->
           (match sty with
            | SFloat _ ->
                unsupported "float remainder is outside the JS CLI subset"
            | SInt Sa_types.U32 ->
                Printf.sprintf "(((%s >>> 0) %% (%s >>> 0)) >>> 0)" sa sb
            | _ -> js_wrap sty (Printf.sprintf "(%s %% %s)" sa sb))
       | Shl | Shr ->
           let sym = if op = Shl then "<<" else ">>" in
           let sym =
             if op = Shr && is_unsigned (match ta with SInt p -> p | _ -> Sa_types.I64)
             then ">>>" else sym
           in
           js_wrap sty (Printf.sprintf "(%s %s %s)" sa sym sb)
       | Add | Sub | Mul | Bit_and | Bit_or | Bit_xor ->
           let sym =
             match op with
             | Add -> "+" | Sub -> "-" | Mul -> "*"
             | Bit_and -> "&" | Bit_or -> "|" | _ -> "^"
           in
           js_wrap sty (Printf.sprintf "(%s %s %s)" sa sym sb))
  | Unary (op, a) ->
      let sa = js_expr ctx env a in
      (match op with
       | Neg -> js_wrap sty (Printf.sprintf "(-%s)" sa)
       | Not ->
           (match sty with
            | SBool -> Printf.sprintf "(!%s)" sa
            | _ -> js_wrap sty (Printf.sprintf "(~%s)" sa))
       | Bit_not -> js_wrap sty (Printf.sprintf "(~%s)" sa))
  | If_expr (cond, then_b, else_b) ->
      let sc = js_expr ctx env cond in
      (match else_b with
       | Some eb when then_b.stmts = [] && eb.stmts = [] ->
           let st = js_block_value ctx env then_b in
           let se = js_block_value ctx env eb in
           Printf.sprintf "(%s ? %s : %s)" sc st se
       | _ ->
           if block_has_escape then_b
              || (match else_b with Some eb -> block_has_escape eb | None -> false)
           then
             unsupported "return/break/continue inside an if-expression \
                          block is outside the JS CLI subset";
           let body_of b =
             let buf = Buffer.create 128 in
             js_block ctx env buf 1 b ~tail_return:true ();
             Buffer.contents buf
           in
           (match else_b with
            | Some eb ->
                Printf.sprintf "(() => { if (%s) {\n%s} else {\n%s} })()"
                  sc (body_of then_b) (body_of eb)
            | None ->
                Printf.sprintf "(() => { if (%s) {\n%s} })()" sc
                  (body_of then_b)))
  | Array_lit elems ->
      "[" ^ String.concat ", " (List.map (js_expr ctx env) elems) ^ "]"
  | Array_repeat (v, n) ->
      Printf.sprintf "Array(%d).fill(%s)" n (js_expr ctx env v)
  | Index (arr, idx) ->
      Printf.sprintf "%s[%s]" (js_expr ctx env arr) (js_expr ctx env idx)
  | Struct_lit (_name, fields, base) ->
      let parts =
        List.map
          (fun (fname, fe) ->
             Printf.sprintf "%s: %s" (sanitize fname) (js_expr ctx env fe))
          fields
      in
      (match base with
       | None -> "({" ^ String.concat ", " parts ^ "})"
       | Some b ->
           "({" ^ js_expr ctx env b ^ ", "
           ^ String.concat ", " parts ^ "})")
  | Field (recv, field) ->
      (match infer ctx env recv with
       | SArray _ | SString when field = "len" ->
           Printf.sprintf "%s.length" (js_expr ctx env recv)
       | _ ->
           Printf.sprintf "%s.%s" (js_expr ctx env recv) (sanitize field))
  | Method_call (recv, mname, args) ->
      (match infer ctx env recv with
       | SStruct tyname ->
           let m, _ = Hashtbl.find ctx.methods (tyname, mname) in
           let all =
             js_expr ctx env recv
             :: List.map2
                  (fun p a ->
                     js_convert ctx (sty_of_ty ctx p.pty)
                       (js_expr ctx env a))
                  m.params args
           in
           Printf.sprintf "sla_%s_%s(%s)" (sanitize tyname)
             (sanitize mname) (String.concat ", " all)
       | SArray _ | SString ->
           Printf.sprintf "%s.length" (js_expr ctx env recv)
       | _ -> unsupported "method call outside the JS CLI subset")
  | Assoc_call (tyname, mname, args) ->
      let m, _ = Hashtbl.find ctx.methods (tyname, mname) in
      let all =
        List.map2
          (fun p a ->
             js_convert ctx (sty_of_ty ctx p.pty) (js_expr ctx env a))
          m.params args
      in
      Printf.sprintf "sla_%s_%s(%s)" (sanitize tyname) (sanitize mname)
        (String.concat ", " all)
  | Switch_expr (scrut, cases) ->
      if List.exists (fun c -> block_has_escape c.sbody) cases then
        unsupported "return/break/continue inside a switch block is \
                     outside the JS CLI subset";
      let buf = Buffer.create 256 in
      Buffer.add_string buf "(() => { switch (";
      Buffer.add_string buf (js_expr ctx env scrut);
      Buffer.add_string buf ") {\n";
      List.iter
        (fun c ->
           let label =
             match c.spat with
             | SInt (raw, neg) ->
                 "case " ^ (if neg then "-" else "") ^ int_lexeme raw ^ ":"
             | SBool b -> "case " ^ (if b then "true" else "false") ^ ":"
             | SStr s -> "case \"" ^ escape_string s ^ "\":"
             | SConst (name, neg) ->
                 "case " ^ (if neg then "-" else "") ^ "v_"
                 ^ sanitize name ^ ":"
             | SEnum _ ->
                 unsupported "enum switch arms are outside the JS CLI subset"
             | SDefault -> "default:"
           in
           Buffer.add_string buf (label ^ " {\n");
           js_block ctx env buf 1 c.sbody ~tail_return:true ();
           Buffer.add_string buf "break; }\n")
        cases;
      Buffer.add_string buf "} })()";
      Buffer.contents buf
  | Unsafe_expr b ->
      (* transparent: emit the inner block; an IIFE only when it
         has statements, and return/break/continue inside would
         bind to the IIFE, so those are rejected in expression
         position (statement/tail position emits the block
         directly and keeps them binding outward). *)
      if b.stmts = [] then js_block_value ctx env b
      else if block_has_escape b then
        unsupported "return/break/continue inside an unsafe \
                     expression block is outside the JS CLI subset"
      else begin
        let buf = Buffer.create 128 in
        js_block ctx env buf 1 b ~tail_return:true ();
        Printf.sprintf "(() => {\n%s})()" (Buffer.contents buf)
      end
  | Cast (a, ty) ->
      let target = sty_of_ty ctx ty in
      (match target with
       | SString | SStruct _ | SArray _ ->
           unsupported "cast to %s is outside the JS CLI subset"
             (sty_name target)
       | SBool ->
           Printf.sprintf "((%s) !== 0)" (js_expr ctx env a)
       | _ -> js_wrap target (js_expr ctx env a))
  | _ ->
      (* infer above already rejected everything else *)
      unsupported "expression outside the JS CLI subset"

and block_has_escape (b : block) =
  let rec stmt_escape s =
    match s.sdesc with
    | Return _ | Break | Continue -> true
    | Block_stmt inner -> block_has_escape inner
    | While _ | For _ -> false (* escapes bind to the loop *)
    | Let (_, _, e) | Let_const (_, _, e) | Expr_stmt e | Place_assign (_, _, e) ->
        expr_escape e
    | Defer e -> expr_escape e
    | Handle_fails _ -> false
    | Nullish_assign _ | Arena_block _ | For_keys _ | Using_stmt _
    | Select_stmt _ ->
        false
  and expr_escape e =
    match e.edesc with
    | If_expr (_, t, el) ->
        block_has_escape t
        || (match el with Some b -> block_has_escape b | None -> false)
    | Switch_expr (_, cases) ->
        List.exists (fun c -> block_has_escape c.sbody) cases
    | Unsafe_expr b -> block_has_escape b
    | Binary (_, a, b) -> expr_escape a || expr_escape b
    | Unary (_, a) | Cast (a, _) | Index (a, _) | Field (a, _) ->
        expr_escape a
    | Call (_, args) -> List.exists expr_escape args
    | _ -> false
  in
  List.exists stmt_escape b.stmts
  || (match b.tail with Some e -> expr_escape e | None -> false)

and js_block_value ctx env (b : block) =
  match b.tail with
  | Some e -> js_expr ctx env e
  | None -> "undefined"

and js_call ctx env name args =
  match name with
  | "println" | "print" ->
      let (segs, fmt_args) = format_parts ctx name args in
      let parts = ref [] in
      let rec zip segs fmt_args =
        match (segs, fmt_args) with
        | [ last ], [] ->
            if last <> "" then
              parts := ("\"" ^ escape_string last ^ "\"") :: !parts
        | seg :: rest_segs, a :: rest_args ->
            if seg <> "" then
              parts := ("\"" ^ escape_string seg ^ "\"") :: !parts;
            parts := js_expr ctx env a :: !parts;
            zip rest_segs rest_args
        | _ -> ()
      in
      zip segs fmt_args;
      let joined =
        match List.rev !parts with
        | [] -> "\"\""
        | ps -> String.concat " + " ps
      in
      if name = "println" then Printf.sprintf "console.log(%s)" joined
      else Printf.sprintf "process.stdout.write(String(%s))" joined
  | "panic" ->
      let msg =
        match args with
        | [ a ] -> js_expr ctx env a
        | _ -> "\"panic\""
      in
      Printf.sprintf "(() => { throw new Error(%s); })()" msg
  | "len" ->
      (match args with
       | [ a ] -> Printf.sprintf "%s.length" (js_expr ctx env a)
       | _ -> unsupported "len() takes one argument")
  | "str_eq" ->
      (match args with
       | [ a; b ] ->
           Printf.sprintf "(%s === %s)" (js_expr ctx env a)
             (js_expr ctx env b)
       | _ -> unsupported "str_eq() takes two arguments")
  | _ ->
      let f = Hashtbl.find ctx.funcs name in
      let all =
        List.map2
          (fun p a ->
             js_convert ctx (sty_of_ty ctx p.pty) (js_expr ctx env a))
          f.params args
      in
      Printf.sprintf "sla_%s(%s)" (sanitize name)
        (String.concat ", " all)

and js_block ctx env buf indent (b : block) ~tail_return
    ?(tail_convert = fun s -> s) () =
  let pad = String.make (indent * 2) ' ' in
  let env = ref env in
  List.iter
    (fun stmt ->
       env := js_stmt ctx !env buf indent stmt)
    b.stmts;
  (match b.tail with
   | Some { edesc = Unsafe_expr inner; _ } ->
       (* tail-position unsafe: emit the block directly so
          return/break/continue inside bind outward *)
       Buffer.add_string buf (pad ^ "{\n");
       js_block ctx !env buf (indent + 1) inner ~tail_return
         ~tail_convert ();
       Buffer.add_string buf (pad ^ "}\n")
   | Some e ->
       if tail_return then
         Buffer.add_string buf
           (pad ^ "return " ^ tail_convert (js_expr ctx !env e) ^ ";\n")
       else
         Buffer.add_string buf (pad ^ js_expr ctx !env e ^ ";\n")
   | None -> ())

and js_stmt ctx env buf indent stmt =
  let pad = String.make (indent * 2) ' ' in
  match stmt.sdesc with
  | Let (name, ty_opt, init) | Let_const (name, ty_opt, init) ->
      let sty =
        match ty_opt with
        | Some ty -> sty_of_ty ctx ty
        | None -> infer ctx env init
      in
      check_placeable ctx ~what:"variable" sty;
      let emitted =
        Printf.sprintf "v_%s_%d" (sanitize name) (fresh_id ctx)
      in
      Buffer.add_string buf
        (Printf.sprintf "%slet %s = %s;\n" pad emitted
           (js_convert ctx sty (js_expr ctx env init)));
      (name, (emitted, sty)) :: env
  | Place_assign (place, compound, value) ->
      let target = js_place ctx env place in
      let sty = infer ctx env place in
      let rhs =
        match compound with
        | None -> js_expr ctx env value
        | Some op ->
            js_expr ctx env
              { edesc = Binary (op, place, value); espan = stmt.sspan }
      in
      Buffer.add_string buf
        (Printf.sprintf "%s%s = %s;\n" pad target
           (js_convert ctx sty rhs));
      env
  | Return None ->
      Buffer.add_string buf (pad ^ "return;\n");
      env
  | Return (Some { edesc = Unsafe_expr inner; _ }) ->
      Buffer.add_string buf (pad ^ "{\n");
      js_block ctx env buf (indent + 1) inner ~tail_return:true
        ~tail_convert:(js_convert ctx ctx.ret_sty) ();
      Buffer.add_string buf (pad ^ "}\n");
      env
  | Return (Some e) ->
      Buffer.add_string buf
        (pad ^ "return "
         ^ js_convert ctx ctx.ret_sty (js_expr ctx env e) ^ ";\n");
      env
  | Expr_stmt e ->
      (match e.edesc with
       | Unsafe_expr inner ->
           (* statement-position unsafe: direct block so
              return/break/continue inside bind outward *)
           Buffer.add_string buf (pad ^ "{\n");
           js_block ctx env buf (indent + 1) inner
             ~tail_return:false ();
           Buffer.add_string buf (pad ^ "}\n")
       | If_expr (cond, then_b, else_b) ->
           (* statement-position if: emit a real if so return /
              break / continue inside bind to the function/loop *)
           Buffer.add_string buf
             (Printf.sprintf "%sif (%s) {\n" pad (js_expr ctx env cond));
           js_block ctx env buf (indent + 1) then_b ~tail_return:false ();
           (match else_b with
            | Some eb ->
                Buffer.add_string buf (pad ^ "} else {\n");
                js_block ctx env buf (indent + 1) eb ~tail_return:false ();
            | None -> ());
           Buffer.add_string buf (pad ^ "}\n")
       | Switch_expr (scrut, cases) ->
           Buffer.add_string buf
             (Printf.sprintf "%sswitch (%s) {\n" pad
                (js_expr ctx env scrut));
           List.iter
             (fun c ->
                let label =
                  match c.spat with
                  | SInt (raw, neg) ->
                      "case " ^ (if neg then "-" else "")
                      ^ int_lexeme raw ^ ":"
                  | SBool b ->
                      "case " ^ (if b then "true" else "false") ^ ":"
                  | SStr str ->
                      "case \"" ^ escape_string str ^ "\":"
                  | SConst (name, neg) ->
                      "case " ^ (if neg then "-" else "") ^ "v_"
                      ^ sanitize name ^ ":"
                  | SEnum _ ->
                      unsupported
                        "enum switch arms are outside the JS CLI subset"
                  | SDefault -> "default:"
                in
                Buffer.add_string buf (pad ^ label ^ " {\n");
                js_block ctx env buf (indent + 1) c.sbody
                  ~tail_return:false ();
                Buffer.add_string buf (pad ^ "break; }\n"))
             cases;
           Buffer.add_string buf (pad ^ "}\n")
       | _ ->
           Buffer.add_string buf (pad ^ js_expr ctx env e ^ ";\n"));
      env
  | Block_stmt inner ->
      Buffer.add_string buf (pad ^ "{\n");
      js_block ctx env buf (indent + 1) inner ~tail_return:false ();
      Buffer.add_string buf (pad ^ "}\n");
      env
  | While (cond, body) ->
      Buffer.add_string buf
        (Printf.sprintf "%swhile (%s) {\n" pad (js_expr ctx env cond));
      js_block ctx env buf (indent + 1) body ~tail_return:false ();
      Buffer.add_string buf (pad ^ "}\n");
      env
  | For (var, start, stop, body) ->
      let emitted =
        Printf.sprintf "v_%s_%d" (sanitize var) (fresh_id ctx)
      in
      Buffer.add_string buf
        (Printf.sprintf "%sfor (let %s = %s; %s < %s; %s++) {\n" pad
           emitted (js_expr ctx env start) emitted
           (js_expr ctx env stop) emitted);
      js_block ctx
        ((var, (emitted, SInt Sa_types.I64)) :: env)
        buf (indent + 1) body ~tail_return:false ();
      Buffer.add_string buf (pad ^ "}\n");
      env
  | Break ->
      Buffer.add_string buf (pad ^ "break;\n");
      env
  | Continue ->
      Buffer.add_string buf (pad ^ "continue;\n");
      env
  | Defer _ ->
      unsupported "defer is outside the JS CLI subset (parser desugar \
                   should have removed it)"
  | Nullish_assign _ | Arena_block _ | For_keys _ | Using_stmt _
    | Select_stmt _ ->
      unsupported "statement is outside the JS CLI subset"
  | Handle_fails _ ->
      Buffer.add_string buf (pad ^ "/* @handle discharged */\n");
      env

and js_place ctx env place =
  match place.edesc with
  | Ident name ->
      (match env_lookup env name with
       | Some (emitted, _) -> emitted
       | None -> unsupported "assignment to unknown name %s" name)
  | Field (recv, field) ->
      Printf.sprintf "%s.%s" (js_expr ctx env recv) (sanitize field)
  | Index (arr, idx) ->
      Printf.sprintf "%s[%s]" (js_expr ctx env arr) (js_expr ctx env idx)
  | _ -> unsupported "assignment target outside the JS CLI subset"

let rec js_function ctx buf ~name (f : func_decl) ~self_ty =
  check_func_signature ctx f;
  let ret_sty = sty_of_ty ctx f.ret_ty in
  let env = ref [] in
  let params = ref [] in
  (match self_ty with
   | Some tyname ->
       let emitted = "v_self" in
       params := [ emitted ];
       env := [ ("self", (emitted, SStruct tyname)) ]
   | None -> ());
  List.iter
    (fun p ->
       let emitted = "v_" ^ sanitize p.pname in
       params := !params @ [ emitted ];
       env := (p.pname, (emitted, sty_of_ty ctx p.pty)) :: !env)
    f.params;
  Buffer.add_string buf
    (Printf.sprintf "function %s(%s) {\n" name
       (String.concat ", " !params));
  (* Return sites convert through ctx.ret_sty (set here); the
     body tail is the implicit return. *)
  ctx.ret_sty <- ret_sty;
  js_body ctx !env buf f ret_sty;
  Buffer.add_string buf "}\n\n"

and js_body ctx env buf (f : func_decl) ret_sty =
  let env = ref env in
  List.iter
    (fun stmt -> env := js_stmt ctx !env buf 1 stmt)
    f.body.stmts;
  match f.body.tail with
  | Some { edesc = Unsafe_expr inner; _ } ->
      Buffer.add_string buf "  {\n";
      js_block ctx !env buf 2 inner
        ~tail_return:(ret_sty <> SVoid)
        ~tail_convert:(js_convert ctx ret_sty) ();
      Buffer.add_string buf "  }\n"
  | Some e ->
      if ret_sty = SVoid then
        Buffer.add_string buf ("  " ^ js_expr ctx !env e ^ ";\n")
      else
        Buffer.add_string buf
          ("  return " ^ js_convert ctx ret_sty (js_expr ctx !env e)
           ^ ";\n")
  | None -> ()

(* ================= C backend =================
   Portable C11 for the scalar/string/struct subset; an
   if/switch expression with statements uses a GNU statement
   expression (gcc/clang), the tail-only form a plain ternary.
   Signed narrow arithmetic goes through the unsigned type of
   the same width so overflow wraps instead of invoking UB. *)

let rec c_type = function
  | SVoid -> "void"
  | SBool -> "bool"
  | SInt Sa_types.I8 -> "int8_t"
  | SInt Sa_types.I16 -> "int16_t"
  | SInt Sa_types.I32 -> "int32_t"
  | SInt Sa_types.I64 -> "int64_t"
  | SInt Sa_types.U8 -> "uint8_t"
  | SInt Sa_types.U16 -> "uint16_t"
  | SInt Sa_types.U32 -> "uint32_t"
  | SInt Sa_types.U64 -> "uint64_t"
  | SInt _ -> "int64_t"
  | SFloat Sa_types.F32 -> "float"
  | SFloat _ -> "double"
  | SString -> "const char *"
  | SStruct name -> "struct " ^ sanitize name
  | SArray (elem, _) -> c_type elem (* declarator adds [n] *)

let c_unsigned_type = function
  | Sa_types.I8 | U8 -> "uint8_t"
  | Sa_types.I16 | U16 -> "uint16_t"
  | Sa_types.I32 | U32 -> "uint32_t"
  | _ -> "uint64_t"

let c_convert sty s =
  match sty with
  | SVoid | SStruct _ | SArray _ -> s
  | SBool -> Printf.sprintf "((%s) != 0)" s
  | _ -> Printf.sprintf "((%s)(%s))" (c_type sty) s

let c_int_literal raw sty =
  let lex = int_lexeme raw in
  match sty with
  | SInt p when is_unsigned p && int_bits p = 64 -> lex ^ "ULL"
  | SInt Sa_types.I64 -> lex ^ "LL"
  | _ ->
      (* decimal literal too wide for C int gets LL so the value
         survives on 32-bit-int hosts *)
      (match Int64.of_string_opt lex with
       | Some v when v > 2147483647L -> lex ^ "LL"
       | _ -> lex)

let rec c_expr ctx env (e : expr) : string =
  let sty = infer ctx env e in
  match e.edesc with
  | Int_lit (raw, _) -> c_int_literal raw sty
  | Float_lit (v, _) -> float_lexeme v
  | String_lit s -> "\"" ^ escape_string s ^ "\""
  | Bool_lit b -> if b then "true" else "false"
  | Ident name ->
      (match env_lookup env name with
       | Some (emitted, _) -> emitted
       | None -> "v_" ^ sanitize name)
  | Call (name, args) -> c_call ctx env name args
  | Binary (op, a, b) ->
      let ta = infer ctx env a and tb = infer ctx env b in
      let sa = c_expr ctx env a and sb = c_expr ctx env b in
      (match op with
       | And -> Printf.sprintf "(%s && %s)" sa sb
       | Or -> Printf.sprintf "(%s || %s)" sa sb
       | Eq | Ne ->
           (match (ta, tb) with
            | SString, SString ->
                Printf.sprintf "(strcmp(%s, %s) %s 0)" sa sb
                  (if op = Eq then "==" else "!=")
            | SStruct _, _ | SArray _, _ ->
                unsupported "aggregate equality is outside the C CLI subset"
            | _ ->
                Printf.sprintf "(%s %s %s)" sa
                  (if op = Eq then "==" else "!=") sb)
       | Lt | Le | Gt | Ge ->
           if ta = SString then
             unsupported "string ordering is outside the C CLI subset";
           let sym =
             match op with Lt -> "<" | Le -> "<=" | Gt -> ">" | _ -> ">="
           in
           Printf.sprintf "(%s %s %s)" sa sym sb
       | Add when ta = SString ->
           unsupported "string concatenation is outside the C CLI subset \
                        (use println format placeholders)"
       | Shl | Shr ->
           let sym = if op = Shl then "<<" else ">>" in
           c_convert sty (Printf.sprintf "(%s %s %s)" sa sym sb)
       | Add | Sub | Mul | Div | Rem | Bit_and | Bit_or | Bit_xor ->
           let sym =
             match op with
             | Add -> "+" | Sub -> "-" | Mul -> "*" | Div -> "/"
             | Rem -> "%" | Bit_and -> "&" | Bit_or -> "|" | _ -> "^"
           in
           (match sty with
            | SFloat _ when op = Rem ->
                unsupported "float remainder is outside the C CLI subset"
            | SInt p when not (is_unsigned p)
                          && (op = Add || op = Sub || op = Mul) ->
                let u = c_unsigned_type p in
                Printf.sprintf "((%s)((%s)(%s) %s (%s)(%s)))"
                  (c_type sty) u sa sym u sb
            | _ -> c_convert sty (Printf.sprintf "(%s %s %s)" sa sym sb)))
  | Unary (op, a) ->
      let sa = c_expr ctx env a in
      (match op with
       | Neg ->
           (match sty with
            | SInt p when not (is_unsigned p) ->
                Printf.sprintf "((%s)(-(%s)(%s)))" (c_type sty)
                  (c_unsigned_type p) sa
            | _ -> c_convert sty (Printf.sprintf "(-%s)" sa))
       | Not ->
           (match sty with
            | SBool -> Printf.sprintf "(!%s)" sa
            | _ -> c_convert sty (Printf.sprintf "(~%s)" sa))
       | Bit_not -> c_convert sty (Printf.sprintf "(~%s)" sa))
  | If_expr (cond, then_b, else_b) ->
      let sc = c_expr ctx env cond in
      (match else_b with
       | Some eb when then_b.stmts = [] && eb.stmts = [] ->
           Printf.sprintf "(%s ? %s : %s)" sc
             (c_block_value ctx env then_b) (c_block_value ctx env eb)
       | _ ->
           if sty = SVoid then
             unsupported "void if-expression in value position is outside \
                          the C CLI subset";
           let buf = Buffer.create 128 in
           Buffer.add_string buf "({ ";
           let result =
             Printf.sprintf "sla_r_%d" (fresh_id ctx)
           in
           Buffer.add_string buf
             (Printf.sprintf "%s %s; if (%s) {\n" (c_type sty) result sc);
           c_block_assign ctx env buf 1 then_b result;
           (match else_b with
            | Some eb ->
                Buffer.add_string buf "} else {\n";
                c_block_assign ctx env buf 1 eb result
            | None -> ());
           Buffer.add_string buf
             (Printf.sprintf "} %s; })" result);
           Buffer.contents buf)
  | Array_lit elems ->
      (* only valid as a let initialiser; c_stmt special-cases it,
         other positions are rejected there by type placement *)
      "{" ^ String.concat ", " (List.map (c_expr ctx env) elems) ^ "}"
  | Array_repeat (v, n) ->
      let sv = c_expr ctx env v in
      "{" ^ String.concat ", " (List.init n (fun _ -> sv)) ^ "}"
  | Index (arr, idx) ->
      Printf.sprintf "%s[%s]" (c_expr ctx env arr) (c_expr ctx env idx)
  | Struct_lit (name, fields, base) ->
      (match base with
       | Some _ ->
           unsupported "struct update (..base) is outside the C CLI subset"
       | None ->
           let parts =
             List.map
               (fun (fname, fe) ->
                  Printf.sprintf ".%s = %s" (sanitize fname)
                    (c_expr ctx env fe))
               fields
           in
           Printf.sprintf "((struct %s){%s})" (sanitize name)
             (String.concat ", " parts))
  | Field (recv, field) ->
      (match infer ctx env recv with
       | SArray (_, n) when field = "len" -> string_of_int n ^ "LL"
       | SString when field = "len" ->
           Printf.sprintf "((int64_t)strlen(%s))" (c_expr ctx env recv)
       | _ ->
           Printf.sprintf "%s.%s" (c_expr ctx env recv) (sanitize field))
  | Method_call (recv, mname, args) ->
      (match infer ctx env recv with
       | SStruct tyname ->
           let m, _ = Hashtbl.find ctx.methods (tyname, mname) in
           let all =
             c_expr ctx env recv
             :: List.map2
                  (fun p a ->
                     c_convert (sty_of_ty ctx p.pty) (c_expr ctx env a))
                  m.params args
           in
           Printf.sprintf "sla_%s_%s(%s)" (sanitize tyname)
             (sanitize mname) (String.concat ", " all)
       | SArray (_, n) -> string_of_int n ^ "LL"
       | SString ->
           Printf.sprintf "((int64_t)strlen(%s))" (c_expr ctx env recv)
       | _ -> unsupported "method call outside the C CLI subset")
  | Assoc_call (tyname, mname, args) ->
      let m, _ = Hashtbl.find ctx.methods (tyname, mname) in
      let all =
        List.map2
          (fun p a ->
             c_convert (sty_of_ty ctx p.pty) (c_expr ctx env a))
          m.params args
      in
      Printf.sprintf "sla_%s_%s(%s)" (sanitize tyname) (sanitize mname)
        (String.concat ", " all)
  | Switch_expr (scrut, cases) ->
      if sty = SVoid then
        unsupported "void switch in value position is outside the C CLI \
                     subset";
      let buf = Buffer.create 256 in
      let result = Printf.sprintf "sla_r_%d" (fresh_id ctx) in
      Buffer.add_string buf
        (Printf.sprintf "({ %s %s; switch (%s) {\n" (c_type sty) result
           (c_expr ctx env scrut));
      List.iter
        (fun c ->
           let label =
             match c.spat with
             | SInt (raw, neg) ->
                 "case " ^ (if neg then "-" else "") ^ int_lexeme raw ^ ":"
             | SBool b -> "case " ^ (if b then "1" else "0") ^ ":"
             | SConst (name, neg) ->
                 "case " ^ (if neg then "-" else "") ^ "v_"
                 ^ sanitize name ^ ":"
             | SStr _ ->
                 unsupported "string switch arms are outside the C CLI subset"
             | SEnum _ ->
                 unsupported "enum switch arms are outside the C CLI subset"
             | SDefault -> "default:"
           in
           Buffer.add_string buf (label ^ " {\n");
           c_block_assign ctx env buf 1 c.sbody result;
           Buffer.add_string buf "break; }\n")
        cases;
      Buffer.add_string buf (Printf.sprintf "} %s; })" result);
      Buffer.contents buf
  | Unsafe_expr b ->
      (* transparent: statement-expression over the inner block
         (return/break/continue inside bind outward in C); a
         statement-free block is just its tail value. *)
      if b.stmts = [] then c_block_value ctx env b
      else if sty = SVoid then begin
        let buf = Buffer.create 128 in
        Buffer.add_string buf "({ ";
        c_block ctx env buf 1 b;
        Buffer.add_string buf "(void)0; })";
        Buffer.contents buf
      end else begin
        let buf = Buffer.create 128 in
        let result = Printf.sprintf "sla_r_%d" (fresh_id ctx) in
        Buffer.add_string buf
          (Printf.sprintf "({ %s %s;\n" (c_type sty) result);
        c_block_assign ctx env buf 1 b result;
        Buffer.add_string buf (Printf.sprintf "%s; })" result);
        Buffer.contents buf
      end
  | Cast (a, ty) ->
      let target = sty_of_ty ctx ty in
      (match target with
       | SString | SStruct _ | SArray _ ->
           unsupported "cast to %s is outside the C CLI subset"
             (sty_name target)
       | _ -> c_convert target (c_expr ctx env a))
  | _ -> unsupported "expression outside the C CLI subset"

and c_block_value ctx env (b : block) =
  match b.tail with
  | Some e -> c_expr ctx env e
  | None -> "0"

and c_block_assign ctx env buf indent (b : block) result =
  let env = ref env in
  List.iter (fun stmt -> env := c_stmt ctx !env buf indent stmt) b.stmts;
  match b.tail with
  | Some { edesc = Unsafe_expr inner; _ } ->
      Buffer.add_string buf
        (String.make (indent * 2) ' ' ^ "{\n");
      c_block_assign ctx !env buf (indent + 1) inner result;
      Buffer.add_string buf (String.make (indent * 2) ' ' ^ "}\n")
  | Some e ->
      Buffer.add_string buf
        (Printf.sprintf "%s%s = %s;\n"
           (String.make (indent * 2) ' ') result (c_expr ctx !env e))
  | None -> ()

and c_call ctx env name args =
  match name with
  | "println" | "print" ->
      let (segs, fmt_args) = format_parts ctx name args in
      let fmt = Buffer.create 64 in
      let c_args = ref [] in
      let rec zip segs fmt_args =
        match (segs, fmt_args) with
        | [ last ], [] -> Buffer.add_string fmt (c_escape_percent last)
        | seg :: rest_segs, a :: rest_args ->
            Buffer.add_string fmt (c_escape_percent seg);
            let ta = infer ctx env a in
            let sa = c_expr ctx env a in
            (match ta with
             | SInt p when is_unsigned p ->
                 Buffer.add_string fmt "%llu";
                 c_args := Printf.sprintf "((unsigned long long)(%s))" sa
                           :: !c_args
             | SInt _ ->
                 Buffer.add_string fmt "%lld";
                 c_args := Printf.sprintf "((long long)(%s))" sa :: !c_args
             | SBool ->
                 Buffer.add_string fmt "%s";
                 c_args := Printf.sprintf "((%s) ? \"true\" : \"false\")" sa
                           :: !c_args
             | SFloat _ ->
                 Buffer.add_string fmt "%g";
                 c_args := Printf.sprintf "((double)(%s))" sa :: !c_args
             | SString ->
                 Buffer.add_string fmt "%s";
                 c_args := sa :: !c_args
             | t ->
                 unsupported "println of a %s value is outside the C CLI \
                              subset" (sty_name t));
            zip rest_segs rest_args
        | _ -> ()
      in
      zip segs fmt_args;
      if name = "println" then Buffer.add_char fmt '\n';
      let all =
        ("\"" ^ escape_string (Buffer.contents fmt) ^ "\"")
        :: List.rev !c_args
      in
      Printf.sprintf "printf(%s)" (String.concat ", " all)
  | "panic" ->
      let msg =
        match args with
        | [ a ] -> c_expr ctx env a
        | _ -> "\"panic\""
      in
      Printf.sprintf "sla_panic(%s)" msg
  | "len" ->
      (match args with
       | [ a ] ->
           (match infer ctx env a with
            | SArray (_, n) -> string_of_int n ^ "LL"
            | _ ->
                Printf.sprintf "((int64_t)strlen(%s))" (c_expr ctx env a))
       | _ -> unsupported "len() takes one argument")
  | "str_eq" ->
      (match args with
       | [ a; b ] ->
           Printf.sprintf "(strcmp(%s, %s) == 0)" (c_expr ctx env a)
             (c_expr ctx env b)
       | _ -> unsupported "str_eq() takes two arguments")
  | _ ->
      let f = Hashtbl.find ctx.funcs name in
      let all =
        List.map2
          (fun p a ->
             c_convert (sty_of_ty ctx p.pty) (c_expr ctx env a))
          f.params args
      in
      Printf.sprintf "sla_%s(%s)" (sanitize name)
        (String.concat ", " all)

and c_escape_percent s =
  String.concat "%%" (String.split_on_char '%' s)

and c_block ctx env buf indent (b : block) =
  let env = ref env in
  List.iter (fun stmt -> env := c_stmt ctx !env buf indent stmt) b.stmts;
  match b.tail with
  | Some { edesc = Unsafe_expr inner; _ } ->
      Buffer.add_string buf
        (String.make (indent * 2) ' ' ^ "{\n");
      c_block ctx !env buf (indent + 1) inner;
      Buffer.add_string buf (String.make (indent * 2) ' ' ^ "}\n")
  | Some e ->
      (* tail in statement position: a discarded value *)
      Buffer.add_string buf
        (String.make (indent * 2) ' ' ^ "(void)(" ^ c_expr ctx !env e
         ^ ");\n")
  | None -> ()

and c_stmt ctx env buf indent stmt =
  let pad = String.make (indent * 2) ' ' in
  match stmt.sdesc with
  | Let (name, ty_opt, init) | Let_const (name, ty_opt, init) ->
      let sty =
        match ty_opt with
        | Some ty -> sty_of_ty ctx ty
        | None -> infer ctx env init
      in
      check_placeable ctx ~what:"variable" sty;
      let emitted =
        Printf.sprintf "v_%s_%d" (sanitize name) (fresh_id ctx)
      in
      (match sty with
       | SArray (elem, n) ->
           (match init.edesc with
            | Array_lit _ | Array_repeat _ ->
                Buffer.add_string buf
                  (Printf.sprintf "%s%s %s[%d] = %s;\n" pad
                     (c_type elem) emitted n (c_expr ctx env init))
            | Unsafe_expr { stmts = []; tail = Some inner } ->
                (match inner.edesc with
                 | Array_lit _ | Array_repeat _ ->
                     Buffer.add_string buf
                       (Printf.sprintf "%s%s %s[%d] = %s;\n" pad
                          (c_type elem) emitted n (c_expr ctx env inner))
                 | _ ->
                     unsupported "array let from a non-literal is \
                                  outside the C CLI subset")
            | _ ->
                unsupported "array let from a non-literal is outside the \
                             C CLI subset")
       | _ ->
           Buffer.add_string buf
             (Printf.sprintf "%s%s %s = %s;\n" pad (c_type sty) emitted
                (c_convert sty (c_expr ctx env init))));
      (name, (emitted, sty)) :: env
  | Place_assign (place, compound, value) ->
      let target = c_place ctx env place in
      let sty = infer ctx env place in
      (match sty with
       | SArray _ ->
           unsupported "whole-array assignment is outside the C CLI subset"
       | _ -> ());
      let rhs =
        match compound with
        | None -> c_expr ctx env value
        | Some op ->
            c_expr ctx env
              { edesc = Binary (op, place, value); espan = stmt.sspan }
      in
      Buffer.add_string buf
        (Printf.sprintf "%s%s = %s;\n" pad target (c_convert sty rhs));
      env
  | Return None ->
      Buffer.add_string buf (pad ^ "return;\n");
      env
  | Return (Some e) ->
      Buffer.add_string buf
        (pad ^ "return "
         ^ c_convert ctx.ret_sty (c_expr ctx env e) ^ ";\n");
      env
  | Expr_stmt e ->
      (match e.edesc with
       | Unsafe_expr inner ->
           Buffer.add_string buf (pad ^ "{\n");
           c_block ctx env buf (indent + 1) inner;
           Buffer.add_string buf (pad ^ "}\n")
       | If_expr (cond, then_b, else_b) when infer ctx env e = SVoid ->
           Buffer.add_string buf
             (Printf.sprintf "%sif (%s) {\n" pad (c_expr ctx env cond));
           c_block ctx env buf (indent + 1) then_b;
           (match else_b with
            | Some eb ->
                Buffer.add_string buf (pad ^ "} else {\n");
                c_block ctx env buf (indent + 1) eb
            | None -> ());
           Buffer.add_string buf (pad ^ "}\n")
       | Switch_expr (scrut, cases) ->
           Buffer.add_string buf
             (Printf.sprintf "%sswitch (%s) {\n" pad
                (c_expr ctx env scrut));
           List.iter
             (fun c ->
                let label =
                  match c.spat with
                  | SInt (raw, neg) ->
                      "case " ^ (if neg then "-" else "")
                      ^ int_lexeme raw ^ ":"
                  | SBool b -> "case " ^ (if b then "1" else "0") ^ ":"
                  | SConst (name, neg) ->
                      "case " ^ (if neg then "-" else "") ^ "v_"
                      ^ sanitize name ^ ":"
                  | SStr _ ->
                      unsupported
                        "string switch arms are outside the C CLI subset"
                  | SEnum _ ->
                      unsupported
                        "enum switch arms are outside the C CLI subset"
                  | SDefault -> "default:"
                in
                Buffer.add_string buf (pad ^ label ^ " {\n");
                c_block ctx env buf (indent + 1) c.sbody;
                Buffer.add_string buf (pad ^ "break; }\n"))
             cases;
           Buffer.add_string buf (pad ^ "}\n")
       | _ ->
           Buffer.add_string buf
             (pad ^ "(void)(" ^ c_expr ctx env e ^ ");\n"));
      env
  | Block_stmt inner ->
      Buffer.add_string buf (pad ^ "{\n");
      c_block ctx env buf (indent + 1) inner;
      Buffer.add_string buf (pad ^ "}\n");
      env
  | While (cond, body) ->
      Buffer.add_string buf
        (Printf.sprintf "%swhile (%s) {\n" pad (c_expr ctx env cond));
      c_block ctx env buf (indent + 1) body;
      Buffer.add_string buf (pad ^ "}\n");
      env
  | For (var, start, stop, body) ->
      let emitted =
        Printf.sprintf "v_%s_%d" (sanitize var) (fresh_id ctx)
      in
      Buffer.add_string buf
        (Printf.sprintf
           "%sfor (int64_t %s = %s; %s < %s; %s++) {\n" pad emitted
           (c_expr ctx env start) emitted (c_expr ctx env stop) emitted);
      c_block ctx
        ((var, (emitted, SInt Sa_types.I64)) :: env)
        buf (indent + 1) body;
      Buffer.add_string buf (pad ^ "}\n");
      env
  | Break ->
      Buffer.add_string buf (pad ^ "break;\n");
      env
  | Continue ->
      Buffer.add_string buf (pad ^ "continue;\n");
      env
  | Defer _ ->
      unsupported "defer is outside the C CLI subset (parser desugar \
                   should have removed it)"
  | Nullish_assign _ | Arena_block _ | For_keys _ | Using_stmt _
    | Select_stmt _ ->
      unsupported "statement is outside the C CLI subset"
  | Handle_fails _ ->
      Buffer.add_string buf (pad ^ "/* @handle discharged */\n");
      env

and c_place ctx env place =
  match place.edesc with
  | Ident name ->
      (match env_lookup env name with
       | Some (emitted, _) -> emitted
       | None -> unsupported "assignment to unknown name %s" name)
  | Field (recv, field) ->
      Printf.sprintf "%s.%s" (c_expr ctx env recv) (sanitize field)
  | Index (arr, idx) ->
      Printf.sprintf "%s[%s]" (c_expr ctx env arr) (c_expr ctx env idx)
  | _ -> unsupported "assignment target outside the C CLI subset"

let c_signature ctx ~name (f : func_decl) ~self_ty =
  let params = ref [] in
  (match self_ty with
   | Some tyname ->
       params := [ Printf.sprintf "struct %s v_self" (sanitize tyname) ]
   | None -> ());
  List.iter
    (fun p ->
       params :=
         !params
         @ [ Printf.sprintf "%s v_%s" (c_type (sty_of_ty ctx p.pty))
               (sanitize p.pname) ])
    f.params;
  let params =
    match !params with [] -> "void" | ps -> String.concat ", " ps
  in
  Printf.sprintf "%s %s(%s)" (c_type (sty_of_ty ctx f.ret_ty)) name params

let c_function ctx buf ~name (f : func_decl) ~self_ty =
  check_func_signature ctx f;
  let ret_sty = sty_of_ty ctx f.ret_ty in
  ctx.ret_sty <- ret_sty;
  let env = ref [] in
  (match self_ty with
   | Some tyname -> env := [ ("self", ("v_self", SStruct tyname)) ]
   | None -> ());
  List.iter
    (fun p ->
       env :=
         (p.pname, ("v_" ^ sanitize p.pname, sty_of_ty ctx p.pty))
         :: !env)
    f.params;
  Buffer.add_string buf (c_signature ctx ~name f ~self_ty ^ " {\n");
  let env = ref !env in
  List.iter
    (fun stmt -> env := c_stmt ctx !env buf 1 stmt)
    f.body.stmts;
  (match f.body.tail with
   | Some { edesc = Unsafe_expr inner; _ } ->
       if ret_sty = SVoid then begin
         Buffer.add_string buf "  {\n";
         c_block ctx !env buf 2 inner;
         Buffer.add_string buf "  }\n"
       end else begin
         let result = Printf.sprintf "sla_r_%d" (fresh_id ctx) in
         Buffer.add_string buf
           (Printf.sprintf "  %s %s;\n  {\n" (c_type ret_sty) result);
         c_block_assign ctx !env buf 2 inner result;
         Buffer.add_string buf
           (Printf.sprintf "  }\n  return %s;\n" result)
       end
   | Some e ->
       if ret_sty = SVoid then
         Buffer.add_string buf
           ("  (void)(" ^ c_expr ctx !env e ^ ");\n")
       else
         Buffer.add_string buf
           ("  return " ^ c_convert ret_sty (c_expr ctx !env e) ^ ";\n")
   | None -> ());
  Buffer.add_string buf "}\n\n"

(* ================= WASM backend =================
   A real WebAssembly binary for the integer/bool/float subset.
   [println]/[print] go through host imports (the referee host
   likewise supplies the runtime): env.sla_print_str(ptr,len)
   over the exported memory, env.sla_print_i64/u64/f64/bool and
   env.sla_print_newline.  Modules without println import
   nothing and export every function by its SLA name. *)

let leb_u buf n =
  let rec go n =
    let byte = n land 0x7f in
    let rest = n lsr 7 in
    if rest = 0 then Buffer.add_char buf (Char.chr byte)
    else begin
      Buffer.add_char buf (Char.chr (byte lor 0x80));
      go rest
    end
  in
  go n

let leb_s64 buf (v : int64) =
  let rec go v =
    let byte = Int64.to_int (Int64.logand v 0x7fL) in
    let rest = Int64.shift_right v 7 in
    let sign = byte land 0x40 <> 0 in
    if (rest = 0L && not sign) || (rest = -1L && sign) then
      Buffer.add_char buf (Char.chr byte)
    else begin
      Buffer.add_char buf (Char.chr (byte lor 0x80));
      go rest
    end
  in
  go v

let wasm_name buf s =
  leb_u buf (String.length s);
  Buffer.add_string buf s

let wasm_valtype = function
  | SBool | SInt (Sa_types.I8 | I16 | I32 | U8 | U16 | U32) -> '\x7f'
  | SInt _ -> '\x7e'
  | SFloat Sa_types.F32 -> '\x7d'
  | SFloat _ -> '\x7c'
  | t -> unsupported "type %s has no WASM value type in the CLI subset"
           (sty_name t)

let parse_i64_mod lex =
  let n = String.length lex in
  let (base, start) =
    if n > 2 && lex.[0] = '0' && (lex.[1] = 'x' || lex.[1] = 'X')
    then (16L, 2)
    else if n > 2 && lex.[0] = '0' && (lex.[1] = 'b' || lex.[1] = 'B')
    then (2L, 2)
    else if n > 2 && lex.[0] = '0' && (lex.[1] = 'o' || lex.[1] = 'O')
    then (8L, 2)
    else (10L, 0)
  in
  let digit c =
    if c >= '0' && c <= '9' then Char.code c - Char.code '0'
    else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
    else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
    else -1
  in
  let acc = ref 0L in
  for i = start to n - 1 do
    let d = digit lex.[i] in
    if d >= 0 then
      acc := Int64.add (Int64.mul !acc base) (Int64.of_int d)
  done;
  !acc

type wasm_state = {
  wctx : ctx;
  mutable wbuf : Buffer.t;
  mutable wlocals : sty list;
  mutable wnparams : int;
  mutable wnest : int;
  mutable wloops : (int * int) list;
  wfunc_index : (string, int) Hashtbl.t;
  wdata : (int * string) list ref;
  wdata_off : int ref;
  whas_print : bool;
}

let wbyte st c = Buffer.add_char st.wbuf c
let wleb st n = leb_u st.wbuf n

let wasm_alloc_local st sty =
  let idx = st.wnparams + List.length st.wlocals in
  st.wlocals <- st.wlocals @ [ sty ];
  idx

let wasm_wrap_small st sty =
  match sty with
  | SInt Sa_types.I8 -> wbyte st '\xc0' (* i32.extend8_s *)
  | SInt Sa_types.I16 -> wbyte st '\xc1' (* i32.extend16_s *)
  | SInt Sa_types.U8 ->
      wbyte st '\x41'; leb_s64 st.wbuf 255L; wbyte st '\x71'
  | SInt Sa_types.U16 ->
      wbyte st '\x41'; leb_s64 st.wbuf 65535L; wbyte st '\x71'
  | SBool ->
      wbyte st '\x45'; wbyte st '\x45' (* eqz; eqz *)
  | _ -> ()

let wasm_is_i64 = function
  | SInt (Sa_types.I64 | U64) -> true
  | _ -> false

let wasm_convert st from_sty to_sty =
  match (from_sty, to_sty) with
  | SVoid, _ | _, SVoid -> ()
  | SString, _ | _, SString | SStruct _, _ | _, SStruct _
  | SArray _, _ | _, SArray _ ->
      unsupported "conversion %s -> %s is outside the WASM CLI subset"
        (sty_name from_sty) (sty_name to_sty)
  | SFloat Sa_types.F32, SFloat Sa_types.F64 -> wbyte st '\xbb'
  | SFloat Sa_types.F64, SFloat Sa_types.F32 -> wbyte st '\xb6'
  | SFloat _, SFloat _ -> ()
  | SFloat fp, (SInt _ | SBool) ->
      let unsigned =
        match to_sty with
        | SBool -> true
        | SInt p -> is_unsigned p
        | _ -> false
      in
      let opcode =
        match (fp, wasm_is_i64 to_sty, unsigned) with
        | Sa_types.F32, false, false -> '\xa8'
        | Sa_types.F32, false, true -> '\xa9'
        | Sa_types.F32, true, false -> '\xae'
        | Sa_types.F32, true, true -> '\xaf'
        | _, false, false -> '\xaa'
        | _, false, true -> '\xab'
        | _, true, false -> '\xb0'
        | _, true, true -> '\xb1'
      in
      wbyte st opcode;
      wasm_wrap_small st to_sty
  | (SInt _ | SBool), SFloat fp ->
      let unsigned =
        match from_sty with
        | SBool -> true
        | SInt p -> is_unsigned p
        | _ -> false
      in
      let opcode =
        match (fp, wasm_is_i64 from_sty, unsigned) with
        | Sa_types.F32, false, false -> '\xb2'
        | Sa_types.F32, false, true -> '\xb3'
        | Sa_types.F32, true, false -> '\xb4'
        | Sa_types.F32, true, true -> '\xb5'
        | _, false, false -> '\xb7'
        | _, false, true -> '\xb8'
        | _, true, false -> '\xb9'
        | _, true, true -> '\xba'
      in
      wbyte st opcode
  | (SInt _ | SBool), (SInt _ | SBool) ->
      if wasm_is_i64 from_sty && not (wasm_is_i64 to_sty) then
        wbyte st '\xa7' (* i32.wrap_i64 *)
      else if not (wasm_is_i64 from_sty) && wasm_is_i64 to_sty then begin
        let unsigned =
          match from_sty with
          | SBool -> true
          | SInt p -> is_unsigned p
          | _ -> false
        in
        wbyte st (if unsigned then '\xad' else '\xac')
      end;
      wasm_wrap_small st to_sty

let wasm_binary_opcode st op sty =
  let unsigned =
    match sty with SInt p -> is_unsigned p | _ -> false
  in
  let opcode =
    match (sty, op) with
    | SFloat Sa_types.F32, Add -> '\x92'
    | SFloat Sa_types.F32, Sub -> '\x93'
    | SFloat Sa_types.F32, Mul -> '\x94'
    | SFloat Sa_types.F32, Div -> '\x95'
    | SFloat _, Add -> '\xa0'
    | SFloat _, Sub -> '\xa1'
    | SFloat _, Mul -> '\xa2'
    | SFloat _, Div -> '\xa3'
    | SFloat _, Rem ->
        unsupported "float remainder is outside the WASM CLI subset"
    | SFloat _, (Bit_and | Bit_or | Bit_xor | Shl | Shr) ->
        unsupported "bit operations on floats are outside the WASM CLI subset"
    | _, Add -> if wasm_is_i64 sty then '\x7c' else '\x6a'
    | _, Sub -> if wasm_is_i64 sty then '\x7d' else '\x6b'
    | _, Mul -> if wasm_is_i64 sty then '\x7e' else '\x6c'
    | _, Div ->
        if wasm_is_i64 sty then (if unsigned then '\x80' else '\x7f')
        else if unsigned then '\x6e' else '\x6d'
    | _, Rem ->
        if wasm_is_i64 sty then (if unsigned then '\x82' else '\x81')
        else if unsigned then '\x70' else '\x6f'
    | _, Bit_and -> if wasm_is_i64 sty then '\x83' else '\x71'
    | _, Bit_or -> if wasm_is_i64 sty then '\x84' else '\x72'
    | _, Bit_xor -> if wasm_is_i64 sty then '\x85' else '\x73'
    | _, Shl -> if wasm_is_i64 sty then '\x86' else '\x74'
    | _, Shr ->
        if wasm_is_i64 sty then (if unsigned then '\x88' else '\x87')
        else if unsigned then '\x76' else '\x75'
    | _, (Eq | Ne | Lt | Le | Gt | Ge | And | Or) ->
        unsupported "internal: comparison opcode requested as binary"
  in
  wbyte st opcode

let wasm_compare_opcode st op sty =
  let unsigned =
    match sty with SInt p -> is_unsigned p | _ -> false
  in
  let opcode =
    match (sty, op) with
    | SFloat Sa_types.F32, Eq -> '\x5b'
    | SFloat Sa_types.F32, Ne -> '\x5c'
    | SFloat Sa_types.F32, Lt -> '\x5d'
    | SFloat Sa_types.F32, Gt -> '\x5e'
    | SFloat Sa_types.F32, Le -> '\x5f'
    | SFloat Sa_types.F32, Ge -> '\x60'
    | SFloat _, Eq -> '\x61'
    | SFloat _, Ne -> '\x62'
    | SFloat _, Lt -> '\x63'
    | SFloat _, Gt -> '\x64'
    | SFloat _, Le -> '\x65'
    | SFloat _, Ge -> '\x66'
    | _, Eq -> if wasm_is_i64 sty then '\x51' else '\x46'
    | _, Ne -> if wasm_is_i64 sty then '\x52' else '\x47'
    | _, Lt ->
        if wasm_is_i64 sty then (if unsigned then '\x54' else '\x53')
        else if unsigned then '\x49' else '\x48'
    | _, Gt ->
        if wasm_is_i64 sty then (if unsigned then '\x56' else '\x55')
        else if unsigned then '\x4b' else '\x4a'
    | _, Le ->
        if wasm_is_i64 sty then (if unsigned then '\x58' else '\x57')
        else if unsigned then '\x4d' else '\x4c'
    | _, Ge ->
        if wasm_is_i64 sty then (if unsigned then '\x5a' else '\x59')
        else if unsigned then '\x4f' else '\x4e'
    | _ -> unsupported "internal: binary opcode requested as comparison"
  in
  wbyte st opcode

let wasm_data_segment st s =
  let off = !(st.wdata_off) in
  st.wdata := (off, s) :: !(st.wdata);
  st.wdata_off := off + String.length s;
  off

(* import indices, fixed order when println is present *)
let wasm_import_names =
  [ "sla_print_str"; "sla_print_i64"; "sla_print_u64";
    "sla_print_f64"; "sla_print_bool"; "sla_print_newline" ]

let rec wasm_expr st env (e : expr) : unit =
  let ctx = st.wctx in
  let sty = infer ctx env e in
  match e.edesc with
  | Int_lit (raw, _) ->
      let v = parse_i64_mod (int_lexeme raw) in
      if wasm_is_i64 sty then begin
        wbyte st '\x42'; leb_s64 st.wbuf v
      end else begin
        wbyte st '\x41'; leb_s64 st.wbuf (Int64.of_int32 (Int64.to_int32 v))
      end
  | Float_lit (v, _) ->
      (match sty with
       | SFloat Sa_types.F32 ->
           wbyte st '\x43';
           let bits = Int32.bits_of_float v in
           for i = 0 to 3 do
             wbyte st
               (Char.chr
                  (Int32.to_int
                     (Int32.logand (Int32.shift_right_logical bits (i * 8))
                        0xffl)))
           done
       | _ ->
           wbyte st '\x44';
           let bits = Int64.bits_of_float v in
           for i = 0 to 7 do
             wbyte st
               (Char.chr
                  (Int64.to_int
                     (Int64.logand (Int64.shift_right_logical bits (i * 8))
                        0xffL)))
           done)
  | String_lit _ ->
      unsupported "string values are outside the WASM CLI subset \
                   (only println string literals)"
  | Bool_lit b ->
      wbyte st '\x41'; leb_s64 st.wbuf (if b then 1L else 0L)
  | Ident name ->
      (match env_lookup env name with
       | Some (idx, _) -> wbyte st '\x20'; wleb st (int_of_string idx)
       | None ->
           (match Hashtbl.find_opt ctx.consts name with
            | Some c ->
                (match c.cvalue.edesc with
                 | Int_lit _ | Float_lit _ | Bool_lit _ ->
                     wasm_expr st env c.cvalue;
                     wasm_convert st (infer ctx env c.cvalue) sty
                 | Unary (Neg, inner) ->
                     wasm_expr st env
                       { edesc = Unary (Neg, inner); espan = e.espan }
                 | _ ->
                     unsupported "const %s is not a scalar literal in the \
                                  WASM CLI subset" name)
            | None -> unsupported "unknown identifier %s" name))
  | Call (name, args) -> wasm_call st env name args
  | Binary (And, a, b) ->
      wasm_expr st env a;
      wbyte st '\x04'; wbyte st '\x7f';
      st.wnest <- st.wnest + 1;
      wasm_expr st env b;
      st.wnest <- st.wnest - 1;
      wbyte st '\x05';
      wbyte st '\x41'; leb_s64 st.wbuf 0L;
      wbyte st '\x0b'
  | Binary (Or, a, b) ->
      wasm_expr st env a;
      wbyte st '\x04'; wbyte st '\x7f';
      st.wnest <- st.wnest + 1;
      wbyte st '\x41'; leb_s64 st.wbuf 1L;
      st.wnest <- st.wnest - 1;
      wbyte st '\x05';
      wasm_expr st env b;
      wbyte st '\x0b'
  | Binary ((Eq | Ne | Lt | Le | Gt | Ge) as op, a, b) ->
      let ta = infer ctx env a and tb = infer ctx env b in
      (match (ta, tb) with
       | SString, _ | SStruct _, _ | SArray _, _ ->
           unsupported "aggregate/string comparison is outside the WASM \
                        CLI subset"
       | _ -> ());
      let common =
        match (ta, tb) with
        | SFloat Sa_types.F64, _ | _, SFloat Sa_types.F64 ->
            SFloat Sa_types.F64
        | SFloat _, _ | _, SFloat _ -> SFloat Sa_types.F32
        | _ -> promote_int ta tb
      in
      wasm_expr st env a;
      wasm_convert st ta common;
      wasm_expr st env b;
      wasm_convert st tb common;
      wasm_compare_opcode st op common
  | Binary (op, a, b) ->
      let ta = infer ctx env a and tb = infer ctx env b in
      wasm_expr st env a;
      wasm_convert st ta sty;
      wasm_expr st env b;
      (match op with
       | Shl | Shr -> wasm_convert st tb sty
       | _ -> wasm_convert st tb sty);
      wasm_binary_opcode st op sty;
      wasm_wrap_small st sty
  | Unary (op, a) ->
      let ta = infer ctx env a in
      (match op with
       | Neg ->
           (match sty with
            | SFloat Sa_types.F32 ->
                wasm_expr st env a; wbyte st '\x8c'
            | SFloat _ ->
                wasm_expr st env a; wbyte st '\x9a'
            | _ ->
                if wasm_is_i64 sty then begin
                  wbyte st '\x42'; leb_s64 st.wbuf 0L
                end else begin
                  wbyte st '\x41'; leb_s64 st.wbuf 0L
                end;
                wasm_expr st env a;
                wasm_convert st ta sty;
                wasm_binary_opcode st Sub sty;
                wasm_wrap_small st sty)
       | Not ->
           wasm_expr st env a;
           (match sty with
            | SBool -> wbyte st '\x45'
            | _ ->
                wasm_convert st ta sty;
                if wasm_is_i64 sty then begin
                  wbyte st '\x42'; leb_s64 st.wbuf (-1L)
                end else begin
                  wbyte st '\x41'; leb_s64 st.wbuf (-1L)
                end;
                wasm_binary_opcode st Bit_xor sty;
                wasm_wrap_small st sty)
       | Bit_not ->
           wasm_expr st env a;
           wasm_convert st ta sty;
           if wasm_is_i64 sty then begin
             wbyte st '\x42'; leb_s64 st.wbuf (-1L)
           end else begin
             wbyte st '\x41'; leb_s64 st.wbuf (-1L)
           end;
           wasm_binary_opcode st Bit_xor sty;
           wasm_wrap_small st sty)
  | If_expr (cond, then_b, else_b) ->
      wasm_expr st env cond;
      wbyte st '\x04';
      if sty = SVoid then wbyte st '\x40'
      else wbyte st (wasm_valtype sty);
      st.wnest <- st.wnest + 1;
      wasm_block_value st env then_b sty;
      (match else_b with
       | Some eb ->
           wbyte st '\x05';
           wasm_block_value st env eb sty
       | None ->
           if sty <> SVoid then begin
             (* missing else: zero value of the result type *)
             wbyte st '\x05';
             wasm_zero st sty
           end);
      st.wnest <- st.wnest - 1;
      wbyte st '\x0b'
  | Switch_expr (scrut, cases) ->
      let tscrut = infer ctx env scrut in
      let tmp = wasm_alloc_local st tscrut in
      wasm_expr st env scrut;
      wbyte st '\x21'; wleb st tmp;
      let rec emit_cases = function
        | [] ->
            if sty <> SVoid then wasm_zero st sty
        | c :: rest ->
            (match c.spat with
             | SDefault ->
                 wasm_block_value st env c.sbody sty;
                 (* remaining cases are unreachable in SLA switch;
                    still emit nothing for them *)
                 ignore rest
             | SInt (raw, neg) ->
                 wbyte st '\x20'; wleb st tmp;
                 let v = parse_i64_mod (int_lexeme raw) in
                 let v = if neg then Int64.neg v else v in
                 if wasm_is_i64 tscrut then begin
                   wbyte st '\x42'; leb_s64 st.wbuf v
                 end else begin
                   wbyte st '\x41';
                   leb_s64 st.wbuf (Int64.of_int32 (Int64.to_int32 v))
                 end;
                 wasm_compare_opcode st Eq tscrut;
                 wbyte st '\x04';
                 if sty = SVoid then wbyte st '\x40'
                 else wbyte st (wasm_valtype sty);
                 st.wnest <- st.wnest + 1;
                 wasm_block_value st env c.sbody sty;
                 wbyte st '\x05';
                 emit_cases rest;
                 st.wnest <- st.wnest - 1;
                 wbyte st '\x0b'
             | SBool b ->
                 wbyte st '\x20'; wleb st tmp;
                 wbyte st '\x41'; leb_s64 st.wbuf (if b then 1L else 0L);
                 wasm_compare_opcode st Eq SBool;
                 wbyte st '\x04';
                 if sty = SVoid then wbyte st '\x40'
                 else wbyte st (wasm_valtype sty);
                 st.wnest <- st.wnest + 1;
                 wasm_block_value st env c.sbody sty;
                 wbyte st '\x05';
                 emit_cases rest;
                 st.wnest <- st.wnest - 1;
                 wbyte st '\x0b'
             | SConst (name, neg) ->
                 wbyte st '\x20'; wleb st tmp;
                 wasm_expr st env
                   { edesc = Ident name; espan = e.espan };
                 if neg then begin
                   (* negate the const on the stack: 0 - x needs the
                      const second, so use xor -1 + 1 via sub from
                      a fresh zero is not possible; reject instead *)
                   unsupported "negated const switch arm -%s is outside \
                                the WASM CLI subset" name
                 end;
                 wasm_compare_opcode st Eq tscrut;
                 wbyte st '\x04';
                 if sty = SVoid then wbyte st '\x40'
                 else wbyte st (wasm_valtype sty);
                 st.wnest <- st.wnest + 1;
                 wasm_block_value st env c.sbody sty;
                 wbyte st '\x05';
                 emit_cases rest;
                 st.wnest <- st.wnest - 1;
                 wbyte st '\x0b'
             | SStr _ ->
                 unsupported "string switch arms are outside the WASM CLI \
                              subset"
             | SEnum _ ->
                 unsupported "enum switch arms are outside the WASM CLI \
                              subset")
      in
      emit_cases cases
  | Unsafe_expr b ->
      (* transparent: statements then tail value, no extra block,
         so return/break/continue inside bind outward *)
      wasm_block_value st env b sty
  | Cast (a, ty) ->
      let target = sty_of_ty ctx ty in
      wasm_expr st env a;
      wasm_convert st (infer ctx env a) target
  | _ -> unsupported "expression outside the WASM CLI subset"

and wasm_zero st sty =
  match sty with
  | SFloat Sa_types.F32 ->
      wbyte st '\x43';
      for _ = 1 to 4 do wbyte st '\x00' done
  | SFloat _ ->
      wbyte st '\x44';
      for _ = 1 to 8 do wbyte st '\x00' done
  | _ when wasm_is_i64 sty ->
      wbyte st '\x42'; leb_s64 st.wbuf 0L
  | _ ->
      wbyte st '\x41'; leb_s64 st.wbuf 0L

and wasm_block_value st env (b : block) sty =
  let env = ref env in
  List.iter (fun stmt -> env := wasm_stmt st !env stmt) b.stmts;
  match b.tail with
  | Some e ->
      wasm_expr st !env e;
      wasm_convert st (infer st.wctx !env e) sty
  | None ->
      if sty <> SVoid then wasm_zero st sty

and wasm_call st env name args =
  let ctx = st.wctx in
  match name with
  | "println" | "print" ->
      let (segs, fmt_args) = format_parts ctx name args in
      let print_str s =
        if s <> "" then begin
          let off = wasm_data_segment st s in
          wbyte st '\x41'; leb_s64 st.wbuf (Int64.of_int off);
          wbyte st '\x41';
          leb_s64 st.wbuf (Int64.of_int (String.length s));
          wbyte st '\x10'; wleb st 0
        end
      in
      let rec zip segs fmt_args =
        match (segs, fmt_args) with
        | [ last ], [] -> print_str last
        | seg :: rest_segs, a :: rest_args ->
            print_str seg;
            (match a.edesc with
             | String_lit s -> print_str s
             | _ ->
                 let ta = infer ctx env a in
                 wasm_expr st env a;
                 (match ta with
                  | SBool ->
                      wbyte st '\x10'; wleb st 4
                  | SInt p when is_unsigned p ->
                      wasm_convert st ta (SInt Sa_types.U64);
                      wbyte st '\x10'; wleb st 2
                  | SInt _ ->
                      wasm_convert st ta (SInt Sa_types.I64);
                      wbyte st '\x10'; wleb st 1
                  | SFloat _ ->
                      wasm_convert st ta (SFloat Sa_types.F64);
                      wbyte st '\x10'; wleb st 3
                  | SString ->
                      unsupported "println of a string variable is \
                                   outside the WASM CLI subset"
                  | t ->
                      unsupported "println of a %s value is outside the \
                                   WASM CLI subset" (sty_name t)));
            zip rest_segs rest_args
        | _ -> ()
      in
      zip segs fmt_args;
      if name = "println" then begin
        wbyte st '\x10'; wleb st 5
      end
  | "panic" ->
      List.iter
        (fun a ->
           (match a.edesc with
            | String_lit _ -> ()
            | _ ->
                wasm_expr st env a;
                if infer ctx env a <> SVoid then wbyte st '\x1a'))
        args;
      wbyte st '\x00' (* unreachable *)
  | "len" ->
      unsupported "len() is outside the WASM CLI subset (no string/array \
                   values)"
  | "str_eq" ->
      unsupported "str_eq() is outside the WASM CLI subset"
  | _ ->
      let f = Hashtbl.find ctx.funcs name in
      List.iter2
        (fun p a ->
           wasm_expr st env a;
           wasm_convert st (infer ctx env a) (sty_of_ty ctx p.pty))
        f.params args;
      wbyte st '\x10';
      wleb st (Hashtbl.find st.wfunc_index name)

and wasm_stmt st env stmt =
  let ctx = st.wctx in
  match stmt.sdesc with
  | Let (name, ty_opt, init) | Let_const (name, ty_opt, init) ->
      let sty =
        match ty_opt with
        | Some ty -> sty_of_ty ctx ty
        | None -> infer ctx env init
      in
      check_placeable ctx ~what:"variable" sty;
      wasm_expr st env init;
      wasm_convert st (infer ctx env init) sty;
      let idx = wasm_alloc_local st sty in
      wbyte st '\x21'; wleb st idx;
      (name, (string_of_int idx, sty)) :: env
  | Place_assign (place, compound, value) ->
      (match place.edesc with
       | Ident name ->
           (match env_lookup env name with
            | Some (idx_text, sty) ->
                let idx = int_of_string idx_text in
                (match compound with
                 | None ->
                     wasm_expr st env value;
                     wasm_convert st (infer ctx env value) sty
                 | Some op ->
                     wasm_expr st env
                       { edesc = Binary (op, place, value);
                         espan = stmt.sspan };
                     wasm_convert st
                       (infer ctx env
                          { edesc = Binary (op, place, value);
                            espan = stmt.sspan })
                       sty);
                wbyte st '\x21'; wleb st idx;
                env
            | None -> unsupported "assignment to unknown name %s" name)
       | _ ->
           unsupported "field/index assignment is outside the WASM CLI \
                        subset")
  | Return None ->
      wbyte st '\x0f';
      env
  | Return (Some e) ->
      wasm_expr st env e;
      wasm_convert st (infer ctx env e) ctx.ret_sty;
      wbyte st '\x0f';
      env
  | Expr_stmt e ->
      wasm_expr st env e;
      if infer ctx env e <> SVoid then wbyte st '\x1a';
      env
  | Block_stmt inner ->
      let env2 = ref env in
      List.iter (fun s -> env2 := wasm_stmt st !env2 s) inner.stmts;
      (match inner.tail with
       | Some e ->
           wasm_expr st !env2 e;
           if infer ctx !env2 e <> SVoid then wbyte st '\x1a'
       | None -> ());
      env
  | While (cond, body) ->
      wbyte st '\x02'; wbyte st '\x40';
      st.wnest <- st.wnest + 1;
      let break_level = st.wnest in
      wbyte st '\x03'; wbyte st '\x40';
      st.wnest <- st.wnest + 1;
      let cont_level = st.wnest in
      wasm_expr st env cond;
      wbyte st '\x45';
      wbyte st '\x0d'; wleb st (st.wnest - break_level);
      st.wloops <- (break_level, cont_level) :: st.wloops;
      let env2 = ref env in
      List.iter (fun s -> env2 := wasm_stmt st !env2 s) body.stmts;
      (match body.tail with
       | Some e ->
           wasm_expr st !env2 e;
           if infer ctx !env2 e <> SVoid then wbyte st '\x1a'
       | None -> ());
      st.wloops <- List.tl st.wloops;
      wbyte st '\x0c'; wleb st (st.wnest - cont_level);
      st.wnest <- st.wnest - 1;
      wbyte st '\x0b';
      st.wnest <- st.wnest - 1;
      wbyte st '\x0b';
      env
  | For (var, start, stop, body) ->
      let idx = wasm_alloc_local st (SInt Sa_types.I64) in
      wasm_expr st env start;
      wasm_convert st (infer ctx env start) (SInt Sa_types.I64);
      wbyte st '\x21'; wleb st idx;
      let env = (var, (string_of_int idx, SInt Sa_types.I64)) :: env in
      wbyte st '\x02'; wbyte st '\x40';
      st.wnest <- st.wnest + 1;
      let break_level = st.wnest in
      wbyte st '\x03'; wbyte st '\x40';
      st.wnest <- st.wnest + 1;
      let cont_level = st.wnest in
      wbyte st '\x20'; wleb st idx;
      wasm_expr st env stop;
      wasm_convert st (infer ctx env stop) (SInt Sa_types.I64);
      wasm_compare_opcode st Ge (SInt Sa_types.I64);
      wbyte st '\x0d'; wleb st (st.wnest - break_level);
      wbyte st '\x02'; wbyte st '\x40';
      st.wnest <- st.wnest + 1;
      let cont_block = st.wnest in
      st.wloops <- (break_level, cont_block) :: st.wloops;
      let env2 = ref env in
      List.iter (fun s -> env2 := wasm_stmt st !env2 s) body.stmts;
      (match body.tail with
       | Some e ->
           wasm_expr st !env2 e;
           if infer ctx !env2 e <> SVoid then wbyte st '\x1a'
       | None -> ());
      st.wloops <- List.tl st.wloops;
      st.wnest <- st.wnest - 1;
      wbyte st '\x0b';
      wbyte st '\x20'; wleb st idx;
      wbyte st '\x42'; leb_s64 st.wbuf 1L;
      wasm_binary_opcode st Add (SInt Sa_types.I64);
      wbyte st '\x21'; wleb st idx;
      wbyte st '\x0c'; wleb st (st.wnest - cont_level);
      st.wnest <- st.wnest - 1;
      wbyte st '\x0b';
      st.wnest <- st.wnest - 1;
      wbyte st '\x0b';
      env
  | Break ->
      (match st.wloops with
       | (break_level, _) :: _ ->
           wbyte st '\x0c'; wleb st (st.wnest - break_level);
           env
       | [] -> unsupported "break outside a loop")
  | Continue ->
      (match st.wloops with
       | (_, cont_level) :: _ ->
           wbyte st '\x0c'; wleb st (st.wnest - cont_level);
           env
       | [] -> unsupported "continue outside a loop")
  | Defer _ ->
      unsupported "defer is outside the WASM CLI subset (parser desugar \
                   should have removed it)"
  | Nullish_assign _ | Arena_block _ | For_keys _ | Using_stmt _
    | Select_stmt _ ->
      unsupported "statement is outside the WASM CLI subset"
  | Handle_fails _ -> env

(* ================= top-level emitters ================= *)

let prepare target filename src =
  (* Target-conditional declarations materialize to wasm32
     for build-wasm and native for build-js/build-c, exactly
     the referee's compile options; validation then runs the
     frontend on that variant, subset rejections after. *)
  let decl_target =
    match target with
    | Wasm -> Sla_decl_target.Wasm32
    | Js _ | C -> Sla_decl_target.Native
  in
  let src = Sla_decl_target.materialize decl_target src in
  ignore (Sla_frontend.compile_to_sa ~filename ~decl_target src);
  let prog = Sla_parser.parse_source src in
  let ctx = build_ctx target prog in
  List.iter (check_func_signature ctx) (emitted_funcs ctx);
  List.iter
    (fun (_, _, m, _) -> check_func_signature ctx m)
    (emitted_methods ctx);
  (match target with
   | Wasm ->
       if emitted_methods ctx <> [] then
         unsupported "impl methods (struct values) are outside the WASM \
                      CLI subset"
   | Js _ | C ->
       (match Hashtbl.find_opt ctx.funcs "main" with
        | None ->
            unsupported "no fn main in this file; build-%s needs an entry \
                         point" (match target with Js _ -> "js" | _ -> "c")
        | Some f ->
            (match sty_of_ty ctx f.ret_ty with
             | SVoid | SInt _ -> ()
             | t ->
                 unsupported "fn main returning %s is outside the CLI subset"
                   (sty_name t))));
  (ctx, prog)

let const_decls (prog : program) =
  List.filter_map
    (function Const c -> Some c | _ -> None)
    prog.decls

let emit_js ~filename ~format src =
  let target = Js format in
  let (ctx, prog) = prepare target filename src in
  let buf = Buffer.create 4096 in
  Buffer.add_string buf
    "// Generated by ocaml-sci `sla build-js` (BG CLI subset backend).\n\
     // i64/u64 values are JS numbers: exact within 2^53.\n\n";
  List.iter
    (fun c ->
       let sty = sty_of_ty ctx c.cty in
       Buffer.add_string buf
         (Printf.sprintf "const v_%s = %s;\n" (sanitize c.cname)
            (js_convert ctx sty (js_expr ctx [] c.cvalue))))
    (const_decls prog);
  if const_decls prog <> [] then Buffer.add_string buf "\n";
  List.iter
    (fun f ->
       js_function ctx buf ~name:("sla_" ^ sanitize f.fname) f
         ~self_ty:None)
    (emitted_funcs ctx);
  List.iter
    (fun (tyname, mname, m, has_self) ->
       js_function ctx buf
         ~name:(Printf.sprintf "sla_%s_%s" (sanitize tyname)
                  (sanitize mname))
         m ~self_ty:(if has_self <> No_self then Some tyname else None))
    (emitted_methods ctx);
  let main_f = Hashtbl.find ctx.funcs "main" in
  (match sty_of_ty ctx main_f.ret_ty with
   | SVoid -> Buffer.add_string buf "sla_main();\n"
   | _ -> Buffer.add_string buf "process.exitCode = sla_main() | 0;\n");
  let exports =
    List.map
      (fun f ->
         Printf.sprintf "sla_%s as %s" (sanitize f.fname)
           (sanitize f.fname))
      (emitted_funcs ctx)
  in
  (match format with
   | `Esm ->
       Buffer.add_string buf
         (Printf.sprintf "export { %s };\n"
            (String.concat ", " exports))
   | `Cjs ->
       let pairs =
         List.map
           (fun f ->
              Printf.sprintf "%s: sla_%s" (sanitize f.fname)
                (sanitize f.fname))
           (emitted_funcs ctx)
       in
       Buffer.add_string buf
         (Printf.sprintf "module.exports = { %s };\n"
            (String.concat ", " pairs)));
  Buffer.contents buf

let emit_c ~filename src =
  let (ctx, prog) = prepare C filename src in
  let buf = Buffer.create 4096 in
  Buffer.add_string buf
    "/* Generated by ocaml-sci `sla build-c` (BG CLI subset backend). */\n\
     #include <stdbool.h>\n\
     #include <stdint.h>\n\
     #include <stdio.h>\n\
     #include <stdlib.h>\n\
     #include <string.h>\n\n\
     static __attribute__((unused)) int64_t sla_panic(const char *msg) {\n\
     \  fprintf(stderr, \"panic: %s\\n\", msg);\n\
     \  abort();\n\
     }\n\n";
  List.iter
    (function
      | Struct s when s.stparams = [] ->
          Buffer.add_string buf
            (Printf.sprintf "struct %s {\n" (sanitize s.sname));
          List.iter
            (fun (fname, fty) ->
               match sty_of_ty ctx fty with
               | SArray (elem, n) ->
                   Buffer.add_string buf
                     (Printf.sprintf "  %s %s[%d];\n" (c_type elem)
                        (sanitize fname) n)
               | SVoid ->
                   unsupported "void field %s.%s is outside the C CLI subset"
                     s.sname fname
               | sty ->
                   Buffer.add_string buf
                     (Printf.sprintf "  %s %s;\n" (c_type sty)
                        (sanitize fname)))
            s.sfields;
          Buffer.add_string buf "};\n\n"
      | _ -> ())
    prog.decls;
  List.iter
    (fun c ->
       let sty = sty_of_ty ctx c.cty in
       match sty with
       | SArray _ ->
           unsupported "array const %s is outside the C CLI subset" c.cname
       | SString ->
           Buffer.add_string buf
             (Printf.sprintf "static const char *const v_%s = %s;\n"
                (sanitize c.cname) (c_expr ctx [] c.cvalue))
       | _ ->
           Buffer.add_string buf
             (Printf.sprintf "static const %s v_%s = %s;\n" (c_type sty)
                (sanitize c.cname)
                (c_convert sty (c_expr ctx [] c.cvalue))))
    (const_decls prog);
  if const_decls prog <> [] then Buffer.add_string buf "\n";
  List.iter
    (fun f ->
       Buffer.add_string buf
         (c_signature ctx ~name:("sla_" ^ sanitize f.fname) f
            ~self_ty:None
          ^ ";\n"))
    (emitted_funcs ctx);
  List.iter
    (fun (tyname, mname, m, has_self) ->
       Buffer.add_string buf
         (c_signature ctx
            ~name:(Printf.sprintf "sla_%s_%s" (sanitize tyname)
                     (sanitize mname))
            m ~self_ty:(if has_self <> No_self then Some tyname else None)
          ^ ";\n"))
    (emitted_methods ctx);
  Buffer.add_string buf "\n";
  List.iter
    (fun f ->
       c_function ctx buf ~name:("sla_" ^ sanitize f.fname) f
         ~self_ty:None)
    (emitted_funcs ctx);
  List.iter
    (fun (tyname, mname, m, has_self) ->
       c_function ctx buf
         ~name:(Printf.sprintf "sla_%s_%s" (sanitize tyname)
                  (sanitize mname))
         m ~self_ty:(if has_self <> No_self then Some tyname else None))
    (emitted_methods ctx);
  let main_f = Hashtbl.find ctx.funcs "main" in
  (match sty_of_ty ctx main_f.ret_ty with
   | SVoid ->
       Buffer.add_string buf
         "int main(void) {\n  sla_main();\n  return 0;\n}\n"
   | _ ->
       Buffer.add_string buf
         "int main(void) {\n  return (int)sla_main();\n}\n");
  Buffer.contents buf

let program_uses_print (prog : program) =
  let rec expr_uses e =
    match e.edesc with
    | Call (("println" | "print"), _) -> true
    | Call (_, args) -> List.exists expr_uses args
    | Binary (_, a, b) -> expr_uses a || expr_uses b
    | Unary (_, a) | Cast (a, _) | Field (a, _) -> expr_uses a
    | Index (a, b) -> expr_uses a || expr_uses b
    | If_expr (c, t, el) ->
        expr_uses c || block_uses t
        || (match el with Some b -> block_uses b | None -> false)
    | Array_lit elems -> List.exists expr_uses elems
    | Array_repeat (v, _) -> expr_uses v
    | Struct_lit (_, fields, base) ->
        List.exists (fun (_, fe) -> expr_uses fe) fields
        || (match base with Some b -> expr_uses b | None -> false)
    | Method_call (r, _, args) ->
        expr_uses r || List.exists expr_uses args
    | Assoc_call (_, _, args) -> List.exists expr_uses args
    | Switch_expr (s, cases) ->
        expr_uses s || List.exists (fun c -> block_uses c.sbody) cases
    | Match_expr (s, arms) ->
        expr_uses s || List.exists (fun (a : match_arm) -> block_uses a.body) arms
    | Unsafe_expr b -> block_uses b
    | _ -> false
  and block_uses b =
    List.exists stmt_uses b.stmts
    || (match b.tail with Some e -> expr_uses e | None -> false)
  and stmt_uses s =
    match s.sdesc with
    | Let (_, _, e) | Let_const (_, _, e) | Expr_stmt e | Place_assign (_, _, e) | Defer e ->
        expr_uses e
    | Return (Some e) -> expr_uses e
    | Block_stmt b -> block_uses b
    | While (c, b) -> expr_uses c || block_uses b
    | For (_, a, b, body) -> expr_uses a || expr_uses b || block_uses body
    | _ -> false
  in
  List.exists
    (function
      | Func f -> block_uses f.body
      | Impl im ->
          List.exists (fun (m, _) -> block_uses m.body) im.imethods
      | _ -> false)
    prog.decls

let emit_wasm ~filename src =
  let (ctx, prog) = prepare Wasm filename src in
  let has_print = program_uses_print prog in
  let funcs = emitted_funcs ctx in
  let import_count = if has_print then 6 else 0 in
  let func_index = Hashtbl.create 32 in
  List.iteri
    (fun i f -> Hashtbl.replace func_index f.fname (import_count + i))
    funcs;
  let st =
    { wctx = ctx;
      wbuf = Buffer.create 1024;
      wlocals = [];
      wnparams = 0;
      wnest = 0;
      wloops = [];
      wfunc_index = func_index;
      wdata = ref [];
      wdata_off = ref 1024;
      whas_print = has_print }
  in
  (* Emit bodies first: println data segments are collected here. *)
  let bodies =
    List.map
      (fun f ->
         check_func_signature ctx f;
         let ret_sty = sty_of_ty ctx f.ret_ty in
         ctx.ret_sty <- ret_sty;
         st.wbuf <- Buffer.create 1024;
         st.wlocals <- [];
         st.wnparams <- List.length f.params;
         st.wnest <- 0;
         st.wloops <- [];
         let env = ref [] in
         List.iteri
           (fun i p ->
              env :=
                (p.pname, (string_of_int i, sty_of_ty ctx p.pty)) :: !env)
           f.params;
         let env = ref !env in
         List.iter
           (fun stmt -> env := wasm_stmt st !env stmt)
           f.body.stmts;
         (match f.body.tail with
          | Some e ->
              wasm_expr st !env e;
              if ret_sty = SVoid then begin
                if infer ctx !env e <> SVoid then wbyte st '\x1a'
              end else
                wasm_convert st (infer ctx !env e) ret_sty
          | None ->
              if ret_sty <> SVoid then wasm_zero st ret_sty);
         wbyte st '\x0b';
         let code = Buffer.contents st.wbuf in
         let locals = st.wlocals in
         (f, locals, code))
      funcs
  in
  let out = Buffer.create 4096 in
  Buffer.add_string out "\x00asm\x01\x00\x00\x00";
  let section id payload =
    Buffer.add_char out (Char.chr id);
    leb_u out (Buffer.length payload);
    Buffer.add_buffer out payload
  in
  (* type section *)
  let types = Buffer.create 256 in
  let import_sigs =
    if has_print then
      [ ([ '\x7f'; '\x7f' ], []); ([ '\x7e' ], []); ([ '\x7e' ], []);
        ([ '\x7c' ], []); ([ '\x7f' ], []); ([], []) ]
    else []
  in
  let func_sigs =
    List.map
      (fun f ->
         (List.map (fun p -> wasm_valtype (sty_of_ty ctx p.pty)) f.params,
          match sty_of_ty ctx f.ret_ty with
          | SVoid -> []
          | sty -> [ wasm_valtype sty ]))
      funcs
  in
  let all_sigs = import_sigs @ func_sigs in
  leb_u types (List.length all_sigs);
  List.iter
    (fun (params, results) ->
       Buffer.add_char types '\x60';
       leb_u types (List.length params);
       List.iter (Buffer.add_char types) params;
       leb_u types (List.length results);
       List.iter (Buffer.add_char types) results)
    all_sigs;
  section 1 types;
  (* import section *)
  if has_print then begin
    let imports = Buffer.create 256 in
    leb_u imports 6;
    List.iteri
      (fun i name ->
         wasm_name imports "env";
         wasm_name imports name;
         Buffer.add_char imports '\x00';
         leb_u imports i)
      wasm_import_names;
    section 2 imports
  end;
  (* function section *)
  let funcsec = Buffer.create 64 in
  leb_u funcsec (List.length funcs);
  List.iteri (fun i _ -> leb_u funcsec (import_count + i)) funcs;
  section 3 funcsec;
  (* memory section *)
  if has_print then begin
    let mem = Buffer.create 8 in
    leb_u mem 1;
    Buffer.add_char mem '\x00';
    leb_u mem 1;
    section 5 mem
  end;
  (* export section *)
  let exports = Buffer.create 256 in
  leb_u exports (List.length funcs + if has_print then 1 else 0);
  List.iteri
    (fun i f ->
       wasm_name exports f.fname;
       Buffer.add_char exports '\x00';
       leb_u exports (import_count + i))
    funcs;
  if has_print then begin
    wasm_name exports "memory";
    Buffer.add_char exports '\x02';
    leb_u exports 0
  end;
  section 7 exports;
  (* code section *)
  let code = Buffer.create 1024 in
  leb_u code (List.length bodies);
  List.iter
    (fun (_f, locals, body) ->
       let entry = Buffer.create (String.length body + 16) in
       leb_u entry (List.length locals);
       List.iter
         (fun sty ->
            leb_u entry 1;
            Buffer.add_char entry (wasm_valtype sty))
         locals;
       Buffer.add_string entry body;
       leb_u code (Buffer.length entry);
       Buffer.add_buffer code entry)
    bodies;
  section 10 code;
  (* data section *)
  if has_print && !(st.wdata) <> [] then begin
    let data = Buffer.create 256 in
    let segs = List.rev !(st.wdata) in
    leb_u data (List.length segs);
    List.iter
      (fun (off, s) ->
         leb_u data 0;
         Buffer.add_char data '\x41';
         leb_s64 data (Int64.of_int off);
         Buffer.add_char data '\x0b';
         leb_u data (String.length s);
         Buffer.add_string data s)
      segs;
    section 11 data
  end;
  Buffer.contents out

(* ================= help / usage (referee text) ================= *)

let sla_help =
  "usage: sla <command> [options]\n\
   \       sa sla <command> [options]\n\n\
   Commands:\n\
   \  init       [path]\n\
   \  skills     [--json]\n\
   \  stability  schema|verify ...\n\
   \  build      [file] [-p <package>] [--out <file>]\n\
   \  build-workspace [-p <package>] [--test-backend auto|sab|sa] [sa-build-exe args]\n\
   \  build-exe  [file] [-p <package>] [--test-backend auto|sab|sa] [sa-build-exe args]\n\
   \  build-wasm [file] [-p <package>] [--test-backend auto|sab|sa] [sa-build-wasm args]\n\
   \  build-js   [file] [-p <package>] [--test-backend auto|sab|sa] [sa-build-js args]\n\
   \  build-c    [file] [-p <package>] [--test-backend auto|sab|sa] [sa-build-c args]\n\
   \  sab build  [file] [-p <package>] [--out <file.sab>]\n\
   \  sab workspace [-p <package>] [--sab-out <file.sab>] [sa-build-exe args]\n\
   \  sab disasm <file.sab> [--out <file.sa>]\n\
   \  slab build|workspace|disasm ...    Short alias\n\
   \  check      [file] [-p <package>]\n\
   \  test       [file] [-p <package>] [--test-backend auto|sab|sa] [sa-test args]\n\
   \  lint       <file-or-dir>... [--strict] [--max-lines <N>]\n\n\
   Caching:\n\
   \  Frontend output is reused from the host frontend cache and .sla-cache,\n\
   \  on by default. Set SLA_NO_FRESHNESS_CACHE=1 to bypass the freshness\n\
   \  gate, or delete .sla-cache (or run `sa cache clean --all`) for a cold run.\n\
   \  Pass --no-cache to any compiling sa sla command to bypass every cache\n\
   \  for one run; host builds also get --no-incremental.\n"

let command_usage = function
  | "init" -> "usage: sa sla init [path]\n"
  | "build" -> "usage: sa sla build [file] [-p <package>] [--out <file>]\n"
  | "build-exe" ->
      "usage: sa sla build-exe [file] [-p <package>] [sa-build-exe-options...]\n"
  | "build-wasm" ->
      "usage: sa sla build-wasm [file] [-p <package>] [sa-build-wasm-options...]\n"
  | "build-js" ->
      "usage: sa sla build-js [file] [-p <package>] [sa-build-js-options...]\n"
  | "build-c" ->
      "usage: sa sla build-c [file] [-p <package>] [sa-build-c-options...]\n"
  | "check" ->
      "usage: sa sla check [file] [-p <package>] [--json|--error-format=json]\n"
  | "lint" -> "usage: sa sla lint <file-or-dir>... [--strict] [--max-lines <N>]\n"
  | _ -> "usage: sla <command> [options]\n       sa sla <command> [options]\n"

let lint_help_body =
  "Scan SLA source files (.sla/.sai/.sal) and each file's @import closure.\n\
   Every file is judged on its own by its physical line count; imports are\n\
   never merged and no macro expansion or compilation is performed.\n\n\
   \  --strict              Over-limit files are errors (non-zero rc); by default\n\
   \                        they are severe warnings and lint still succeeds.\n\
   \  --max-lines <N>       Per-file line limit, default 10000. Also accepts\n\
   \                        --max-lines=<N>. Custom values are recorded in the\n\
   \                        diagnostics.\n\
   \  -h, --help            Show this help message\n"

let command_help cmd =
  let usage = command_usage cmd in
  match cmd with
  | "init" ->
      usage
      ^ "\nCreate a new SLA binary project with sa.mod, src/main.sla, and \
         .gitignore.\n\n  -h, --help              Show this help message\n"
  | "build" | "build-exe" | "build-wasm" | "build-js" | "build-c"
  | "check" ->
      let backend =
        if cmd = "build" || cmd = "check" then ""
        else
          "  --emit-sab              Also write a sibling .sab artifact for inspection\n\
           \  --test-backend auto|sab|sa\n\
           \                          Select compiler backend; default auto uses SA text, sab opts into SAB\n"
      in
      let json =
        if cmd = "check" then
          "  --json                  Emit machine-readable JSON diagnostics on failure\n\
           \  --error-format=json     Same as --json\n"
        else ""
      in
      usage ^ "\n  -p, --package <name>    Select a workspace member package\n"
      ^ backend
      ^ "  --no-cache              Bypass every SLA cache for this run: the freshness gate\n\
         \                          and .sla-cache indexes are not read; host builds also get --no-incremental\n"
      ^ json
      ^ "  -h, --help              Show this help message\n"
  | "lint" -> usage ^ lint_help_body
  | _ -> usage

let zig_error_name = function
  | Unix.ENOENT -> "FileNotFound"
  | Unix.EACCES | Unix.EPERM -> "AccessDenied"
  | Unix.EEXIST -> "PathAlreadyExists"
  | Unix.ENOTDIR -> "NotDir"
  | Unix.EISDIR -> "IsDir"
  | Unix.ENOSPC -> "NoSpaceLeft"
  | e -> Unix.error_message e

let rec mkdir_p path =
  if path = "" || path = "." then ()
  else
    try Unix.mkdir path 0o755
    with
    | Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    | Unix.Unix_error (Unix.ENOENT, _, _) ->
        mkdir_p (Filename.dirname path);
        (try Unix.mkdir path 0o755
         with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

(* ================= init (runSlaInitCommand) ================= *)

let run_init ?(out = stdout) ?(err = stderr) args =
  let project_path = ref None in
  let rec parse = function
    | [] -> `Ok
    | ("-h" | "--help") :: _ -> `Help
    | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
        Printf.fprintf err "Unknown sla init option: %s\n%!" arg;
        output_string err (command_help "init");
        `Error
    | arg :: rest ->
        (match !project_path with
         | Some _ ->
             Printf.fprintf err "Unexpected sla init argument: %s\n%!" arg;
             output_string err (command_help "init");
             `Error
         | None ->
             project_path := Some arg;
             parse rest)
  in
  match parse args with
  | `Help ->
      output_string err (command_help "init");
      0
  | `Error -> 1
  | `Ok ->
      let root = match !project_path with Some p -> p | None -> "." in
      let package_name =
        if root = "." then "app"
        else
          let base = Filename.basename root in
          if base = "" || base = "." then "app" else base
      in
      (try
         mkdir_p root;
         mkdir_p (Filename.concat root "src");
         let manifest_path = Filename.concat root "sa.mod" in
         let main_path =
           Filename.concat (Filename.concat root "src") "main.sla"
         in
         let gitignore_path = Filename.concat root ".gitignore" in
         let ensure_new_file path bytes =
           try
             mkdir_p (Filename.dirname path);
             let oc =
               open_out_gen
                 [ Open_wronly; Open_creat; Open_excl; Open_binary ]
                 0o644 path
             in
             output_string oc bytes;
             close_out oc;
             true
           with
           | Sys_error _ | Unix.Unix_error _ as exn ->
               let name =
                 match exn with
                 | Unix.Unix_error (e, _, _) -> zig_error_name e
                 | Sys_error msg ->
                     let needle = "File exists" in
                     let rec contains i =
                       i + String.length needle <= String.length msg
                       && (String.sub msg i (String.length needle) = needle
                           || contains (i + 1))
                     in
                     if contains 0 then "PathAlreadyExists" else msg
                 | _ -> "Unknown"
               in
               Printf.fprintf err "File Error: failed to create %s: %s\n%!"
                 path name;
               false
         in
         let manifest =
           Printf.sprintf "# generated by sla init\npackage \"%s\"\n"
             package_name
         in
         if not (ensure_new_file manifest_path manifest) then 1
         else if
           not
             (ensure_new_file main_path
                "fn main() -> i32 {\n    return 0;\n};\n")
         then 1
         else if
           not
             (ensure_new_file gitignore_path
                ".sla-cache/\n.zig-cache/\n.sa_cache/\nzig-out/\n*.out\n\
                 *.sa.bc\n")
         then 1
         else begin
           Printf.fprintf out "Initialized SLA binary project: %s\n%!" root;
           Printf.fprintf out "Entry: %s\n%!" main_path;
           0
         end
       with Unix.Unix_error (e, _, _) ->
         Printf.fprintf err "File Error: failed to create %s: %s\n%!" root
           (zig_error_name e);
         1)

(* ================= lint (plugin_file_lint.zig) ================= *)

let lint_default_max_lines = 10_000
let lint_max_walk_depth = 64
let lint_max_printed_unresolved = 20

let count_physical_lines source =
  let n = String.length source in
  if n = 0 then 0
  else begin
    let lines = ref 1 in
    String.iter (fun c -> if c = '\n' then incr lines) source;
    if source.[n - 1] = '\n' then decr lines;
    !lines
  end

let is_sla_source_path path =
  let ends suf =
    let n = String.length path and m = String.length suf in
    n >= m && String.sub path (n - m) m = suf
  in
  ends ".sla" || ends ".sai" || ends ".sal"

let is_skipped_dir name =
  List.mem name
    [ ".git"; ".zig-cache"; ".sla-cache"; ".sa_cache"; "zig-out";
      "__pycache__"; "node_modules"; ".cache" ]

let trim_ws s =
  let n = String.length s in
  let i = ref 0 and j = ref (n - 1) in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\r') do
    incr i
  done;
  while !j >= !i && (s.[!j] = ' ' || s.[!j] = '\t' || s.[!j] = '\r') do
    decr j
  done;
  if !j < !i then "" else String.sub s !i (!j - !i + 1)

(* plugin_imports.importPathFromLine, mirrored. *)
let import_path_from_line raw_line =
  let line = trim_ws raw_line in
  let prefix = "@import" in
  let plen = String.length prefix in
  if String.length line < plen || String.sub line 0 plen <> prefix then None
  else begin
    let rest =
      trim_ws (String.sub line plen (String.length line - plen))
    in
    if rest = "" then None
    else if rest.[0] <> '"' then begin
      let rest =
        match
          let rec find i =
            if i + 1 >= String.length rest then None
            else if rest.[i] = '/' && rest.[i + 1] = '/' then Some i
            else find (i + 1)
          in
          find 0
        with
        | Some idx -> String.sub rest 0 idx
        | None -> rest
      in
      let rest =
        let r = trim_ws rest in
        let n = String.length r in
        let rec strip i =
          if i >= 0 && (r.[i] = ';' || r.[i] = ' ' || r.[i] = '\t'
                        || r.[i] = '\r')
          then strip (i - 1)
          else i
        in
        let j = strip (n - 1) in
        if j < 0 then "" else String.sub r 0 (j + 1)
      in
      if rest = "" then None else Some rest
    end else if String.length rest < 2 then None
    else begin
      let body = String.sub rest 1 (String.length rest - 1) in
      let n = String.length body in
      let rec go i =
        if i >= n then None
        else if body.[i] = '\\' then go (i + 2)
        else if body.[i] = '"' then Some (String.sub body 0 i)
        else go (i + 1)
      in
      go 0
    end
  end

let glob_match pattern name =
  let lp = String.length pattern and ln = String.length name in
  let rec go pi ni =
    if pi >= lp then ni >= ln
    else
      match pattern.[pi] with
      | '*' ->
          let rec try_at k =
            if k > ln then false
            else if go (pi + 1) k then true
            else try_at (k + 1)
          in
          try_at ni
      | '?' -> ni < ln && go (pi + 1) (ni + 1)
      | c -> ni < ln && name.[ni] = c && go (pi + 1) (ni + 1)
  in
  go 0 0

type lint_state = {
  lmax : int;
  lseen : (string, unit) Hashtbl.t;
  mutable lscanned : int;
  mutable lover : int;
  lunresolved : string list ref;
  lerr : out_channel;
}

exception Lint_read_failed

let canonical_key path =
  try Unix.realpath path with _ -> path

let read_whole_file path =
  let ic = open_in_bin path in
  let buf = Buffer.create 8192 in
  (try
     while true do
       Buffer.add_channel buf ic 8192
     done
   with End_of_file -> ());
  close_in ic;
  Buffer.contents buf

(* Resolve one @import for lint: relative to the importing file,
   then as written (cwd-relative), with glob support in the final
   component -- the referee's relative/glob routes.  sla_std /
   sa_std / plugin / workspace-package imports are not resolved
   here and surface as unresolved notes. *)
let lint_resolve_imports base_dir import_path =
  let is_glob =
    String.contains import_path '*' || String.contains import_path '?'
  in
  if is_glob then begin
    let pattern_path =
      if Filename.is_relative import_path then
        Filename.concat base_dir import_path
      else import_path
    in
    let dir = Filename.dirname pattern_path in
    let pattern = Filename.basename pattern_path in
    match (try Some (Sys.readdir dir) with _ -> None) with
    | None -> []
    | Some entries ->
        Array.to_list entries
        |> List.filter (fun name -> glob_match pattern name)
        |> List.sort compare
        |> List.map (Filename.concat dir)
        |> List.filter (fun p ->
               try not (Sys.is_directory p) with _ -> false)
  end else begin
    let candidates =
      if Filename.is_relative import_path then
        [ Filename.concat base_dir import_path; import_path ]
      else [ import_path ]
    in
    match
      List.find_opt
        (fun p -> try not (Sys.is_directory p) with _ -> false)
        candidates
    with
    | Some p -> [ p ]
    | None -> []
  end

let rec lint_walk_file st path depth =
  let key = canonical_key path in
  if Hashtbl.mem st.lseen key then ()
  else begin
    Hashtbl.replace st.lseen key ();
    if depth > lint_max_walk_depth then
      Printf.fprintf st.lerr
        "SLA File Lint Warning: import depth cap reached at %s; deeper \
         imports not scanned\n%!"
        key
    else begin
      let source =
        try read_whole_file key
        with
        | Sys_error msg ->
            Printf.fprintf st.lerr
              "SLA File Lint Error: cannot read %s: %s\n%!" key msg;
            raise Lint_read_failed
        | Unix.Unix_error (e, _, _) ->
            Printf.fprintf st.lerr
              "SLA File Lint Error: cannot read %s: %s\n%!" key
              (zig_error_name e);
            raise Lint_read_failed
      in
      st.lscanned <- st.lscanned + 1;
      let lines = count_physical_lines source in
      if lines > st.lmax then begin
        st.lover <- st.lover + 1;
        Printf.fprintf st.lerr
          "SLA File Lint Severe Warning: %s: %d lines exceeds per-file \
           limit %d\n%!"
          key lines st.lmax
      end;
      let base_dir = Filename.dirname key in
      List.iter
        (fun line ->
           match import_path_from_line line with
           | None -> ()
           | Some import_path ->
               let resolved = lint_resolve_imports base_dir import_path in
               if resolved = [] then
                 st.lunresolved :=
                   Printf.sprintf "%s: unresolved @import \"%s\"" key
                     import_path
                   :: !(st.lunresolved)
               else
                 List.iter
                   (fun p ->
                      if is_sla_source_path p then
                        lint_walk_file st p (depth + 1))
                   resolved)
        (String.split_on_char '\n' source)
    end
  end

let rec lint_collect_dir dir_path files =
  let entries = Sys.readdir dir_path in
  Array.iter
    (fun name ->
       let child = Filename.concat dir_path name in
       let kind =
         try (Unix.lstat child).Unix.st_kind with _ -> Unix.S_REG
       in
       match kind with
       | Unix.S_DIR ->
           if not (is_skipped_dir name) then lint_collect_dir child files
       | Unix.S_REG | Unix.S_LNK ->
           if is_sla_source_path name then files := child :: !files
       | _ -> ())
    entries

let run_lint ?(out = stdout) ?(err = stderr) args =
  let help = ref false in
  let strict = ref false in
  let max_lines = ref lint_default_max_lines in
  let custom = ref false in
  let targets = ref [] in
  let spec_error fmt =
    Printf.ksprintf
      (fun s ->
         Printf.fprintf err "SLA File Lint Error: %s\n%!" s;
         output_string err lint_help_body)
      fmt
  in
  let rec parse = function
    | [] -> `Ok
    | ("-h" | "--help") :: rest ->
        help := true;
        parse rest
    | "--strict" :: rest ->
        strict := true;
        parse rest
    | "--max-lines" :: rest ->
        (match rest with
         | [] ->
             spec_error
               "--max-lines requires a positive decimal integer value";
             `Error
         | value :: rest -> set_max value rest)
    | arg :: rest
      when String.length arg > 12
           && String.sub arg 0 12 = "--max-lines=" ->
        set_max (String.sub arg 12 (String.length arg - 12)) rest
    | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
        spec_error "unknown option '%s'" arg;
        `Error
    | arg :: rest ->
        targets := arg :: !targets;
        parse rest
  and set_max value rest =
    match int_of_string_opt value with
    | Some n when n > 0 && string_of_int n = value ->
        max_lines := n;
        custom := true;
        parse rest
    | Some 0 ->
        spec_error
          "invalid --max-lines value '%s' (must be greater than zero)"
          value;
        `Error
    | _ ->
        spec_error
          "invalid --max-lines value '%s' (expected a positive decimal \
           integer)"
          value;
        `Error
  in
  match parse args with
  | `Error -> 1
  | `Ok ->
      if !help then begin
        output_string err (command_help "lint");
        0
      end else if !targets = [] then begin
        spec_error
          "missing lint target (pass a .sla/.sai/.sal file or a directory)";
        1
      end else begin
        if !custom then
          Printf.fprintf err
            "SLA File Lint: custom --max-lines=%d in effect (default %d)\n%!"
            !max_lines lint_default_max_lines;
        let st =
          { lmax = !max_lines;
            lseen = Hashtbl.create 64;
            lscanned = 0;
            lover = 0;
            lunresolved = ref [];
            lerr = err }
        in
        let files = ref [] in
        let stat_failed = ref false in
        List.iter
          (fun target ->
             if not !stat_failed then
               match (try Ok (Unix.stat target)
                      with Unix.Unix_error (e, _, _) -> Error e) with
               | Error e ->
                   Printf.fprintf err
                     "SLA File Lint Error: cannot stat %s: %s\n%!" target
                     (zig_error_name e);
                   stat_failed := true
               | Ok stat ->
                   if stat.Unix.st_kind = Unix.S_DIR then
                     (try lint_collect_dir target files
                      with Sys_error msg ->
                        Printf.fprintf err
                          "SLA File Lint Error: cannot scan directory %s: \
                           %s\n%!"
                          target msg;
                        stat_failed := true)
                   else if is_sla_source_path target then
                     files := target :: !files
                   else
                     Printf.fprintf err
                       "SLA File Lint Warning: skipping non-SLA source \
                        target %s\n%!"
                       target)
          (List.rev !targets);
        if !stat_failed then 1
        else begin
          let files = List.sort compare !files in
          let aborted = ref false in
          List.iter
            (fun path ->
               if not !aborted then
                 try lint_walk_file st path 0
                 with Lint_read_failed ->
                   Printf.fprintf err
                     "SLA File Lint Error: aborted on %s: LintReadFailed\n%!"
                     path;
                   aborted := true)
            files;
          if !aborted then 1
          else begin
            let unresolved = List.rev !(st.lunresolved) in
            if unresolved <> [] then begin
              let shown =
                List.filteri
                  (fun i _ -> i < lint_max_printed_unresolved)
                  unresolved
              in
              List.iter
                (fun note ->
                   Printf.fprintf err "SLA File Lint Note: %s\n%!" note)
                shown;
              if List.length unresolved > lint_max_printed_unresolved then
                Printf.fprintf err
                  "SLA File Lint Note: ... and %d more unresolved imports\n%!"
                  (List.length unresolved - lint_max_printed_unresolved)
            end;
            if !strict && st.lover <> 0 then begin
              Printf.fprintf err
                "SLA File Lint: %d over-limit file(s) of %d scanned; strict \
                 mode rejects\n%!"
                st.lover st.lscanned;
              1
            end else begin
              Printf.fprintf out
                "SLA File Lint: scanned %d file(s); %d over-limit; %s\n%!"
                st.lscanned st.lover
                (if !strict then "strict mode" else "warning mode");
              0
            end
          end
        end
      end
