(* Slabob R5-B: whole-program Rattle module loading.

   A Rattle crate root ([main.rt]) declares file modules with
   [mod name;]; each module file in turn may declare
   submodules ([render.rt] -> [render/draw.rt]) and inline
   modules ([pub mod cold { ... }] in [at.rt]).  Single-module
   direct feed records and skips [mod name;] (P0-H); this
   module is the whole-program link step:

   - load the module tree from disk ([mod name;] resolves
     beside the declaring file, in its stem directory, or as
     [name/mod.rt], [.rt] before [.sla]);
   - parse every file in [@rattle_compat;] mode, seeded with
     the union type surface of the whole tree, with the
     crate root's [macro_rules!] definitions prepended so
     [cat!]/[w!]/[free!] expand with their real bodies in
     every module (the builtin single-module stubs of P0-F
     stay for direct feed);
   - build a symbol table per module path (declarations,
     type aliases and statics recorded from the token
     stream, [pub use] re-exports) and rename every
     declaration to its mangled [mod__sub__name] form;
   - rewrite references in each file against its scope:
     own inline module, own file module, explicit [use]
     aliases, glob imports in source order, crate root.
     Qualified paths ([crate::text::Piece],
     [cli::run()], [super::At::at], [uv::byte()] through a
     [use crate::uv::{self}] alias) resolve by longest
     module-path prefix.  Locals shadow module names.
   - splice all declarations into one program for the
     ordinary lowering.  No proof checking is involved
     (Rattle contracts stay recorded/skipped as before).

   Trigger discipline: expansion only happens when the root
   declares [mod name;] and at least one module file
   resolves on disk (or the root is a [.rt] file, where a
   missing module is a loud error).  Anything else returns
   [None] and the caller keeps the historic single-module /
   [@import] behaviour byte-for-byte, so the SLA corpus and
   in-memory test sources with a stray [mod x;] are
   untouched.

   Recorded limits: type aliases and statics register as
   opaque names (their right-hand sides are not modelled,
   P0-G); glob ambiguity resolves to the first glob in
   source order instead of erroring; [use] lines inside
   function bodies join the file scope (bob only uses that
   for [std] traits and the macro-local [Piece as _]);
   visibility is not enforced. *)

open Sla_ast
module L = Sla_lexer

type entry_kind = KFn | KStruct | KEnum | KConst | KTrait | KAlias | KMacro

type entry = { mangled : string; ekind : entry_kind; epub : bool }

type use_item = {
  upath : string list;
  (* module path the item lives in, as written *)
  uname : string option;
  (* item name; [None] for a [self] module import or a glob *)
  ualias : string option;
  uglob : bool;
  upub : bool;
  uctx : string list;
  (* inline-module context inside the file ([] = file scope) *)
}

type scan = {
  file_mods : (string list * string) list;
  inline_mods : string list list;
  uses : use_item list;
  aliases : (string list * string) list;
  macros : L.token list;
  (* Z2 imported macros: (inline ctx, name, #[macro_export],
     definition tokens) per top-level [macro_rules!], and
     (ctx, name) per [#[macro_use] mod name]. *)
  macro_defs : (string list * string * bool * L.token list) list;
  macro_use_mods : (string list * string) list;
  pub_names : (string list * string) list;
}

let path_key path = String.concat "\x00" path
let mangle path name = String.concat "__" (path @ [ name ])
let starts_with pre s =
  String.length s >= String.length pre
  && String.sub s 0 (String.length pre) = pre

let split_path s = String.split_on_char ':' s |> List.filter (fun x -> x <> "")

(* ---- use-tree parsing over a token slice ---- *)

let parse_use_tree toks ~upub ~uctx : use_item list =
  let rest = ref toks in
  let peek () =
    match !rest with t :: _ -> Some t.L.kind | [] -> None
  in
  let next () =
    match !rest with
    | t :: r -> rest := r; Some t.L.kind
    | [] -> None
  in
  let ident () =
    match next () with
    | Some (L.Ident s) -> Some s
    | Some (L.Keyword s) -> Some s
    | _ -> None
  in
  let rec parse_items prefix acc =
    (* inside [{ ... }]: comma-separated items *)
    match peek () with
    | Some (L.Symbol L.R_brace) ->
        ignore (next ());
        acc
    | Some (L.Symbol L.Comma) ->
        ignore (next ());
        parse_items prefix acc
    | Some _ ->
        let acc = parse_one prefix acc in
        parse_items prefix acc
    | None -> acc
  and parse_one prefix acc =
    match peek () with
    | Some (L.Symbol L.Asterisk) ->
        ignore (next ());
        { upath = prefix; uname = None; ualias = None; uglob = true;
          upub; uctx }
        :: acc
    | Some (L.Ident "self") ->
        ignore (next ());
        let alias =
          if peek () = Some (L.Keyword "as") then begin
            ignore (next ());
            ident ()
          end else None
        in
        { upath = prefix; uname = None; ualias = alias; uglob = false;
          upub; uctx }
        :: acc
    | Some (L.Ident _) | Some (L.Keyword _) -> (
        let seg = Option.get (ident ()) in
        match peek () with
        | Some (L.Symbol L.Double_colon) -> (
            ignore (next ());
            match peek () with
            | Some (L.Symbol L.L_brace) ->
                ignore (next ());
                parse_items (prefix @ [ seg ]) acc
            | Some (L.Symbol L.Asterisk) ->
                ignore (next ());
                { upath = prefix @ [ seg ]; uname = None;
                  ualias = None; uglob = true; upub; uctx }
                :: acc
            | _ -> parse_one (prefix @ [ seg ]) acc)
        | _ ->
            let alias =
              if peek () = Some (L.Keyword "as") then begin
                ignore (next ());
                ident ()
              end else None
            in
            { upath = prefix; uname = Some seg; ualias = alias;
              uglob = false; upub; uctx }
            :: acc)
    | _ ->
        ignore (next ());
        acc
  in
  List.rev (parse_one [] [])

(* ---- token scan of one file ---- *)

let scan_tokens (toks : L.token list) : scan =
  let arr = Array.of_list toks in
  let n = Array.length arr in
  let kind_at i = if i < n then arr.(i).L.kind else L.Eof in
  let file_mods = ref [] in
  let inline_mods = ref [] in
  let uses = ref [] in
  let aliases = ref [] in
  let macros = ref [] in
  let macro_defs = ref [] in
  let macro_use_mods = ref [] in
  let pub_names = ref [] in
  let pending_export = ref false in
  let pending_macro_use = ref false in
  (* brace stack: [Some name] for a [mod name {] brace *)
  let stack = ref [] in
  let pending_mod = ref None in
  let ctx () =
    List.rev (List.filter_map (fun x -> x) !stack)
  in
  let at_top () = List.for_all (fun x -> x <> None) !stack in
  let decl_prev i =
    i = 0
    ||
    match kind_at (i - 1) with
    | L.Symbol (L.Semicolon | L.L_brace | L.R_brace | L.R_bracket)
    | L.Keyword "pub" ->
        true
    | _ -> false
  in
  let i = ref 0 in
  while !i < n do
    let k = kind_at !i in
    (match k with
     | L.Symbol L.Hash
       when kind_at (!i + 1) = L.Symbol L.L_bracket
            && (kind_at (!i + 2) = L.Ident "macro_export"
                || kind_at (!i + 2) = L.Ident "macro_use")
            && kind_at (!i + 3) = L.Symbol L.R_bracket ->
         if kind_at (!i + 2) = L.Ident "macro_export" then
           pending_export := true
         else pending_macro_use := true;
         i := !i + 4
     | L.Keyword "mod" -> (
         match (kind_at (!i + 1), kind_at (!i + 2)) with
         | L.Ident name, L.Symbol L.Semicolon ->
             if !pending_macro_use then
               macro_use_mods := (ctx (), name) :: !macro_use_mods;
             pending_macro_use := false;
             pending_export := false;
             file_mods := (ctx (), name) :: !file_mods;
             i := !i + 3
         | L.Ident name, L.Symbol L.L_brace ->
             if !pending_macro_use then
               macro_use_mods := (ctx (), name) :: !macro_use_mods;
             pending_macro_use := false;
             pending_export := false;
             inline_mods := (ctx () @ [ name ]) :: !inline_mods;
             pending_mod := Some name;
             i := !i + 2
         | _ -> incr i)
     | L.Ident "macro_rules"
       when kind_at (!i + 1) = L.Symbol L.Bang -> (
         (* collect (at top level) and skip the whole
            definition so its body cannot false-trigger the
            [use]/[mod] scans *)
         let j = ref (!i + 2) in
         (match kind_at !j with
          | L.Ident _ -> incr j
          | _ -> ());
         let open_sym =
           match kind_at !j with
           | L.Symbol (L.L_brace | L.L_paren | L.L_bracket) as s -> Some s
           | _ -> None
         in
         (match open_sym with
          | Some _ ->
              let depth = ref 0 in
              let started = ref false in
              while !j < n && (not !started || !depth > 0) do
                (match kind_at !j with
                 | L.Symbol (L.L_brace | L.L_paren | L.L_bracket) ->
                     incr depth;
                     started := true
                 | L.Symbol (L.R_brace | L.R_paren | L.R_bracket) ->
                     decr depth
                 | _ -> ());
                incr j
              done;
              if kind_at !j = L.Symbol L.Semicolon then incr j;
              if at_top () then begin
                let dtoks =
                  Array.to_list (Array.sub arr !i (!j - !i))
                in
                macros := !macros @ dtoks;
                (match kind_at (!i + 2) with
                 | L.Ident mname ->
                     macro_defs :=
                       (ctx (), mname, !pending_export, dtoks)
                       :: !macro_defs
                 | _ -> ())
              end;
              pending_export := false;
              pending_macro_use := false;
              i := !j
          | None -> incr i))
     | L.Ident "use" when decl_prev !i ->
         (* slice to the semicolon at depth zero *)
         let j = ref (!i + 1) in
         let depth = ref 0 in
         while
           !j < n
           && not (!depth = 0 && kind_at !j = L.Symbol L.Semicolon)
         do
           (match kind_at !j with
            | L.Symbol (L.L_brace | L.L_paren | L.L_bracket) -> incr depth
            | L.Symbol (L.R_brace | L.R_paren | L.R_bracket) -> decr depth
            | _ -> ());
           incr j
         done;
         let slice =
           Array.to_list (Array.sub arr (!i + 1) (max 0 (!j - !i - 1)))
         in
         let upub = !i > 0 && kind_at (!i - 1) = L.Keyword "pub" in
         uses := parse_use_tree slice ~upub ~uctx:(ctx ()) @ !uses;
         i := !j + 1
     | L.Keyword "type" when decl_prev !i && at_top () -> (
         match kind_at (!i + 1) with
         | L.Ident name ->
             aliases := (ctx (), name) :: !aliases;
             incr i
         | _ -> incr i)
     | L.Ident "static" when decl_prev !i && at_top () -> (
         match kind_at (!i + 1) with
         | L.Ident name ->
             aliases := (ctx (), name) :: !aliases;
             incr i
         | _ -> incr i)
     | L.Keyword "pub" when at_top () ->
         (* record [pub fn/struct/enum/const/trait/type NAME]
            for glob visibility (private items do not glob) *)
         let j = ref (!i + 1) in
         if kind_at !j = L.Symbol L.L_paren then begin
           while !j < n && kind_at !j <> L.Symbol L.R_paren do
             incr j
           done;
           incr j
         end;
         (match (kind_at !j, kind_at (!j + 1)) with
          | ( L.Keyword
                ("fn" | "struct" | "enum" | "const" | "trait"
                | "type" | "union"),
              L.Ident name ) ->
              pub_names := (ctx (), name) :: !pub_names
          | L.Ident "static", L.Ident name ->
              pub_names := (ctx (), name) :: !pub_names
          | _ -> ());
         incr i
     | L.Symbol L.L_brace ->
         stack := !pending_mod :: !stack;
         pending_mod := None;
         incr i
     | L.Symbol L.R_brace ->
         (match !stack with _ :: r -> stack := r | [] -> ());
         incr i
     | _ -> incr i)
  done;
  { file_mods = List.rev !file_mods;
    inline_mods = List.rev !inline_mods;
    uses = List.rev !uses;
    aliases = List.rev !aliases;
    macros = !macros;
    macro_defs = List.rev !macro_defs;
    macro_use_mods = List.rev !macro_use_mods;
    pub_names = List.rev !pub_names }

(* ---- module tree ---- *)

type mfile = {
  path : string list;
  file : string;
  src : string;
  scan : scan;
  ancestor_macros : L.token list;
  mutable prog : program option;
}

let read_file path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

let file_exists p =
  try Sys.file_exists p && not (Sys.is_directory p) with _ -> false

let stem_of file =
  let base = Filename.basename file in
  match String.rindex_opt base '.' with
  | Some i -> String.sub base 0 i
  | None -> base

let resolve_module_file ~dir ~stem ~ctx name =
  let join parts = List.fold_left Filename.concat dir parts in
  let sibling =
    [ join (ctx @ [ name ^ ".rt" ]); join (ctx @ [ name ^ ".sla" ]) ]
  in
  let stemdir =
    [ join (stem :: ctx @ [ name ^ ".rt" ]);
      join (stem :: ctx @ [ name ^ ".sla" ]) ]
  in
  let modfile =
    [ join (ctx @ [ name; "mod.rt" ]); join (ctx @ [ name; "mod.sla" ]) ]
  in
  let candidates =
    if stem = "main" || stem = "mod" || stem = "lib" then
      sibling @ stemdir @ modfile
    else stemdir @ sibling @ modfile
  in
  List.find_opt file_exists candidates

(* ---- symbol tables and scope resolution ---- *)

type env = {
  tables : (string, (string, entry) Hashtbl.t) Hashtbl.t;
  module_paths : (string, string list) Hashtbl.t;
  enum_variants : (string, string list) Hashtbl.t;
  file : mfile;
}

let table_of env path =
  match Hashtbl.find_opt env.tables (path_key path) with
  | Some t -> Some t
  | None -> None

let lookup env path name =
  match table_of env path with
  | Some t -> Hashtbl.find_opt t name
  | None -> None

let module_exists env path = Hashtbl.mem env.module_paths (path_key path)

(* canonical path behind a (possibly re-export alias) key *)
let canonical_module env path =
  Hashtbl.find_opt env.module_paths (path_key path)

(* Resolve a written module path against the file scope.
   [crate::] is the root, [super::] the parent of the
   current (inline) module, [self::] the current module;
   a plain path tries the current module, the file module,
   then the crate root (bob writes [heat::...] inside rig,
   [cold::...] inside at, [cli::run] in main), and a first
   segment bound by [use ...::{self}] / [use crate::{coat}]
   as a module alias. *)
let rec resolve_module_path env ~ctx segs : string list option =
  let cur = env.file.path @ ctx in
  let parent p =
    match List.rev p with _ :: r -> List.rev r | [] -> []
  in
  match segs with
  | [] -> None
  | ("crate" | "super" | "self") :: _ ->
      (* slabob r7d: a leading chain of path keywords
         ([super::super::Trait] from a nested inline module,
         [self::super::...]) folds segment by segment:
         [crate] resets to the root, [self] keeps the current
         module, each [super] pops one level.  The remaining
         plain segments append to that base. *)
      let rec fold base = function
        | "crate" :: rest -> fold [] rest
        | "self" :: rest -> fold base rest
        | "super" :: rest -> fold (parent base) rest
        | rest -> canonical_module env (base @ rest)
      in
      fold cur segs
  | first :: rest -> (
      let candidates =
        [ cur @ segs; env.file.path @ segs; segs ]
      in
      match
        List.find_map (canonical_module env) candidates
      with
      | Some _ as hit -> hit
      | None -> (
          match module_alias env ~ctx first with
          | Some base -> canonical_module env (base @ rest)
          | None -> None))

and module_alias env ~ctx name : string list option =
  (* [use crate::uv::{self, ...}] binds [uv];
     [use crate::{coat, ...}] binds [coat] as a module. *)
  let uses =
    List.filter
      (fun u -> u.uctx = ctx || u.uctx = [])
      env.file.scan.uses
  in
  List.find_map
    (fun u ->
      if u.uglob then None
      else
        let bound =
          match (u.ualias, u.uname) with
          | Some a, _ -> Some a
          | None, Some n -> Some n
          | None, None -> (
              match List.rev u.upath with
              | last :: _ -> Some last
              | [] -> None)
        in
        if bound <> Some name then None
        else
          match u.uname with
          | None -> resolve_module_path env ~ctx:u.uctx u.upath
          | Some item -> (
              match resolve_module_path env ~ctx:u.uctx u.upath with
              | Some base ->
                  let cand = base @ [ item ] in
                  if module_exists env cand then Some cand else None
              | None -> None))
    uses

(* Explicit [use] alias for an item name, inner context
   first. *)
let use_alias env ~ctx name : entry option =
  let try_ctx c =
    List.find_map
      (fun u ->
        if u.uglob || u.uctx <> c then None
        else
          match u.uname with
          | None -> None
          | Some item ->
              let bound = Option.value u.ualias ~default:item in
              if bound <> name || bound = "_" then None
              else
                match resolve_module_path env ~ctx:c u.upath with
                | Some base -> lookup env base item
                | None -> None)
      env.file.scan.uses
  in
  match try_ctx ctx with
  | Some _ as hit -> hit
  | None -> if ctx = [] then None else try_ctx []

let glob_modules env ~ctx : string list list =
  let of_ctx c =
    List.filter_map
      (fun u ->
        if u.uglob && u.uctx = c then
          resolve_module_path env ~ctx:c u.upath
        else None)
      env.file.scan.uses
  in
  of_ctx ctx @ if ctx = [] then [] else of_ctx []

let resolve_unqualified env ~ctx name : entry option =
  let cur = env.file.path @ ctx in
  let glob_hits =
    List.filter_map
      (fun g ->
         match lookup env g name with
         | Some e -> Some (g, e)
         | None -> None)
      (glob_modules env ~ctx)
  in
  let glob_hit =
    (* own declaration in the globbed module beats a
       re-export through another glob ([mesh::find] over
       [lang::*] re-exporting [text::find] in render.rt) *)
    match
      List.find_opt
        (fun (g, e) -> e.epub && e.mangled = mangle g name)
        glob_hits
    with
    | Some (_, e) -> Some e
    | None -> (
        match
          List.find_opt
            (fun (_, e) -> e.epub || e.ekind <> KFn)
            glob_hits
        with
        | Some (_, e) -> Some e
        | None -> (
            match glob_hits with
            | (_, e) :: _ -> Some e
            | [] -> None))
  in
  let own = lookup env env.file.path name in
  let glob_own =
    match
      List.find_opt
        (fun (g, e) -> e.epub && e.mangled = mangle g name)
        glob_hits
    with
    | Some (_, e) -> Some e
    | None -> None
  in
  let own_is_decl =
    match own with
    | Some e -> e.mangled = mangle env.file.path name
    | None -> false
  in
  let attempts =
    (if ctx = [] then [] else [ lookup env cur name ])
    @ (if own_is_decl then [ own; use_alias env ~ctx name ]
       else [ use_alias env ~ctx name; glob_own; own ])
    @ [ glob_hit; lookup env [] name ]
  in
  List.find_map (fun x -> x) attempts

(* [segs] is a full item path: module prefix + item name. *)
let resolve_item_path env ~ctx segs : entry option =
  match List.rev segs with
  | [] | [ _ ] -> None
  | item :: rev_prefix -> (
      let prefix = List.rev rev_prefix in
      match resolve_module_path env ~ctx prefix with
      | Some base -> lookup env base item
      | None -> None)

let resolve_written env ~ctx name : entry option =
  (* a name as written in a type/struct-lit/pattern slot:
     either a plain name or a [::]-encoded path *)
  if String.contains name ':' then
    match resolve_item_path env ~ctx (split_path name) with
    | Some _ as hit -> hit
    | None ->
        (* fall back to the last segment in scope
           ([crate::Real] through a glob re-export) *)
        let last =
          match List.rev (split_path name) with
          | l :: _ -> l
          | [] -> name
        in
        resolve_unqualified env ~ctx last
  else resolve_unqualified env ~ctx name

(* ---- reference rewriting ---- *)

let decl_ctx env rawname =
  List.fold_left
    (fun best ctx ->
      let pre = String.concat "__" ctx ^ "__" in
      if starts_with pre rawname && List.length ctx > List.length best
      then ctx
      else best)
    [] env.file.scan.inline_mods

let rec rename_ty env ~ctx ty =
  let r = rename_ty env ~ctx in
  match ty with
  | Struct_ty name when is_builtin_lane_ty_name name -> ty
  | Struct_ty name -> (
      match resolve_written env ~ctx name with
      | Some e -> Struct_ty e.mangled
      | None -> ty)
  | Enum_ty name -> (
      match resolve_written env ~ctx name with
      | Some e -> Enum_ty e.mangled
      | None -> ty)
  | Generic_ty (name, args) ->
      let name =
        match resolve_written env ~ctx name with
        | Some e -> e.mangled
        | None -> name
      in
      Generic_ty (name, List.map r args)
  | Ty_var name when String.contains name ':' -> (
      (* associated projection [Real::Output]: rename the
         target so it keys against the renamed impl *)
      match split_path name with
      | target :: rest -> (
          match resolve_unqualified env ~ctx target with
          | Some e -> Ty_var (e.mangled ^ "::" ^ String.concat "::" rest)
          | None -> ty)
      | [] -> ty)
  | Array_ty (t, n) -> Array_ty (r t, n)
  | Vec_ty t -> Vec_ty (r t)
  | Iter_ty t -> Iter_ty (r t)
  | Slice_ty t -> Slice_ty (r t)
  | Ref_ty t -> Ref_ty (r t)
  | Mut_ref_ty t -> Mut_ref_ty (r t)
  | Box_ty t -> Box_ty (r t)
  | Refcell_ty t -> Refcell_ty (r t)
  | Future_ty t -> Future_ty (r t)
  | Task_ty t -> Task_ty (r t)
  | Rc_ty (k, t) -> Rc_ty (k, r t)
  | Closure_ty (ps, ret) -> Closure_ty (List.map r ps, r ret)
  | Prim _ | Raw_ptr | Map_ty _ | Set_ty _ | Ty_var _ -> ty

let pattern_binders = function
  | PEnum (_, _, bs) | PSome bs | POk bs | PErr bs
  | PGenericEnum (_, _, _, bs) ->
      List.map
        (fun b ->
          match String.index_opt b '\x00' with
          | Some i -> String.sub b (i + 1) (String.length b - i - 1)
          | None -> b)
        bs
  | PWildcard | PNone -> []

let rename_pattern env ~ctx (pat : pattern) : pattern =
  let pdesc =
    match pat.pdesc with
    | PEnum (name, variant, bs) ->
        let name =
          match resolve_written env ~ctx name with
          | Some e -> e.mangled
          | None -> name
        in
        PEnum (name, variant, bs)
    | PGenericEnum (name, args, variant, bs) ->
        let name =
          match resolve_written env ~ctx name with
          | Some e -> e.mangled
          | None -> name
        in
        PGenericEnum
          (name, List.map (rename_ty env ~ctx) args, variant, bs)
    | d -> d
  in
  { pat with pdesc }

(* Rename type names inside a [Name<enc;enc>] generic
   associated-call qualifier (Sla_ast.ty_encode forms). *)
let rename_encoded env ~ctx qual =
  match String.index_opt qual '<' with
  | None -> qual
  | Some i ->
      let name = String.sub qual 0 i in
      let rest = String.sub qual i (String.length qual - i) in
      let name =
        match resolve_written env ~ctx name with
        | Some e -> e.mangled
        | None -> name
      in
      (* [s<Name>] / [e<Name>] / [g<Name;...>] payloads *)
      let buf = Buffer.create (String.length rest + 16) in
      let n = String.length rest in
      let j = ref 0 in
      while !j < n do
        let c = rest.[!j] in
        if
          (c = 's' || c = 'e' || c = 'g')
          && !j + 1 < n && rest.[!j + 1] = '<'
        then begin
          Buffer.add_char buf c;
          Buffer.add_char buf '<';
          j := !j + 2;
          let start = !j in
          while
            !j < n
            && (let ch = rest.[!j] in
                (ch >= 'a' && ch <= 'z')
                || (ch >= 'A' && ch <= 'Z')
                || (ch >= '0' && ch <= '9')
                || ch = '_')
          do
            incr j
          done;
          let inner = String.sub rest start (!j - start) in
          let inner =
            match resolve_unqualified env ~ctx inner with
            | Some e -> e.mangled
            | None -> inner
          in
          Buffer.add_string buf inner
        end else begin
          Buffer.add_char buf c;
          incr j
        end
      done;
      name ^ Buffer.contents buf

let rec rename_expr env ~ctx bound (e : expr) : expr =
  let r = rename_expr env ~ctx bound in
  let edesc =
    match e.edesc with
    | Ident name ->
        if List.mem name bound then e.edesc
        else (
          match resolve_unqualified env ~ctx name with
          | Some en -> Ident en.mangled
          | None -> e.edesc)
    | Call (name, args) ->
        let name =
          if List.mem name bound then name
          else
            match resolve_unqualified env ~ctx name with
            | Some en -> en.mangled
            | None -> name
        in
        Call (name, List.map r args)
    | Generic_call (name, targs, args) ->
        let name =
          if List.mem name bound then name
          else
            match resolve_unqualified env ~ctx name with
            | Some en -> en.mangled
            | None -> name
        in
        Generic_call
          ( name,
            List.map (rename_ty env ~ctx) targs,
            List.map r args )
    | Assoc_call (qual, member, args) ->
        rename_assoc env ~ctx bound e qual member args
    | Struct_lit (name, fields, update) ->
        let fields = List.map (fun (f, v) -> (f, r v)) fields in
        let update = Option.map r update in
        rename_struct_lit env ~ctx e name fields update
    | Enum_lit (name, variant, fields) ->
        let name =
          match resolve_written env ~ctx name with
          | Some en -> en.mangled
          | None -> name
        in
        Enum_lit (name, variant, List.map (fun (f, v) -> (f, r v)) fields)
    | Generic_struct_lit (name, targs, fields, update) ->
        let name =
          match resolve_written env ~ctx name with
          | Some en -> en.mangled
          | None -> name
        in
        Generic_struct_lit
          ( name,
            List.map (rename_ty env ~ctx) targs,
            List.map (fun (f, v) -> (f, r v)) fields,
            Option.map r update )
    | Generic_enum_lit (name, targs, variant, fields) ->
        let name =
          match resolve_written env ~ctx name with
          | Some en -> en.mangled
          | None -> name
        in
        Generic_enum_lit
          ( name,
            List.map (rename_ty env ~ctx) targs,
            variant,
            List.map (fun (f, v) -> (f, r v)) fields )
    | Method_call (recv, m, args) ->
        Method_call (r recv, m, List.map r args)
    | Field (recv, f) -> Field (r recv, f)
    | Index (a, i) -> Index (r a, r i)
    | Binary (op, a, b) -> Binary (op, r a, r b)
    | Unary (op, a) -> Unary (op, r a)
    | If_expr (cond, then_b, else_b) ->
        If_expr
          ( r cond,
            rename_block env ~ctx bound then_b,
            Option.map (rename_block env ~ctx bound) else_b )
    | Array_lit es -> Array_lit (List.map r es)
    | Array_repeat (v, n) -> Array_repeat (r v, n)
    | Cast (v, ty) -> Cast (r v, rename_ty env ~ctx ty)
    | Ref v -> Ref (r v)
    | Ref_mut v -> Ref_mut (r v)
    | Borrow v -> Borrow (r v)
    | Deref v -> Deref (r v)
    | Try v -> Try (r v)
    | Await v -> Await (r v)
    | Some_ctor v -> Some_ctor (r v)
    | Ok_ctor v -> Ok_ctor (r v)
    | Err_ctor v -> Err_ctor (r v)
    | Closure (params, body) ->
        let params =
          List.map
            (fun cp ->
              { cp with cpty = Option.map (rename_ty env ~ctx) cp.cpty })
            params
        in
        let bound' =
          List.fold_left (fun b cp -> cp.cpname :: b) bound params
        in
        Closure (params, rename_expr env ~ctx bound' body)
    | Apply (f, args) -> Apply (r f, List.map r args)
    | Opt_chain (recv, ph, template) ->
        Opt_chain
          (r recv, ph, rename_expr env ~ctx (ph :: bound) template)
    | Unsafe_expr b -> Unsafe_expr (rename_block env ~ctx bound b)
    | Go_spawn (supervised, v) -> Go_spawn (supervised, r v)
    | Nullish (a, b) -> Nullish (r a, r b)
    | Match_expr (scrut, arms) ->
        Match_expr
          ( r scrut,
            List.map
              (fun arm ->
                let pat = rename_pattern env ~ctx arm.pat in
                let bound' = pattern_binders pat.pdesc @ bound in
                { pat;
                  guard =
                    Option.map (rename_expr env ~ctx bound') arm.guard;
                  body = rename_block env ~ctx bound' arm.body })
              arms )
    | Switch_expr (scrut, cases) ->
        Switch_expr
          ( r scrut,
            List.map
              (fun c ->
                let spat =
                  match c.spat with
                  | SEnum (name, variant) ->
                      let name =
                        match resolve_written env ~ctx name with
                        | Some en -> en.mangled
                        | None -> name
                      in
                      SEnum (name, variant)
                  | SConst (name, neg) ->
                      let name =
                        match resolve_unqualified env ~ctx name with
                        | Some en -> en.mangled
                        | None -> name
                      in
                      SConst (name, neg)
                  | s -> s
                in
                { spat; sbody = rename_block env ~ctx bound c.sbody })
              cases )
    | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _ | None_ctor ->
        e.edesc
  in
  { e with edesc }

and rename_assoc env ~ctx bound e qual member args =
  let args = List.map (rename_expr env ~ctx bound) args in
  if qual = "Self" then Assoc_call (qual, member, args)
  else if starts_with "std::" qual then
    (* [std::mem::forget] -> the [mem::forget] std surface;
       a capitalised last segment is a std type path
       ([std::fs::OpenOptions::new], [std::io::ErrorKind::..],
       [std::time::Instant::now]) and keeps its full path
       for the modelled-std rewrite. *)
    let last =
      match List.rev (split_path qual) with l :: _ -> l | [] -> qual
    in
    if
      String.length last > 0
      && last.[0] >= 'A' && last.[0] <= 'Z'
    then Assoc_call (qual, member, args)
    else Assoc_call (last, member, args)
  else if String.contains qual '<' then
    Assoc_call (rename_encoded env ~ctx qual, member, args)
  else
    let segs = split_path qual in
    match resolve_item_path env ~ctx (segs @ [ member ]) with
    | Some en -> (
        match en.ekind with
        | KFn | KMacro -> Call (en.mangled, args)
        | KConst when args = [] -> Ident en.mangled
        | KStruct | KEnum | KAlias ->
            (* tuple-struct / unit-struct construction
               ([crate::text::Word(W)]) *)
            if args = [] then Struct_lit (en.mangled, [], None)
            else Call (en.mangled, args)
        | KConst | KTrait -> Assoc_call (en.mangled, member, args))
    | None -> (
        match resolve_written env ~ctx qual with
        | Some en ->
            if
              en.ekind = KEnum
              && List.mem member
                   (Option.value
                      (Hashtbl.find_opt env.enum_variants en.mangled)
                      ~default:[])
            then
              Enum_lit
                ( en.mangled,
                  member,
                  List.mapi (fun i a -> (string_of_int i, a)) args )
            else Assoc_call (en.mangled, member, args)
        | None -> Assoc_call (qual, member, args))
  |> fun edesc -> ignore e; edesc

and rename_struct_lit env ~ctx e name fields update =
  ignore e;
  (* qualified enum struct-variant:
     [crate::lang::Value::Rig { .. }] *)
  let as_variant =
    if String.contains name ':' then
      match List.rev (split_path name) with
      | variant :: rev_prefix -> (
          let prefix = List.rev rev_prefix in
          match resolve_item_path env ~ctx prefix with
          | Some en
            when en.ekind = KEnum
                 && List.mem variant
                      (Option.value
                         (Hashtbl.find_opt env.enum_variants en.mangled)
                         ~default:[]) ->
              Some (Enum_lit (en.mangled, variant, fields))
          | _ -> None)
      | [] -> None
    else None
  in
  match as_variant with
  | Some edesc -> edesc
  | None -> (
      match resolve_written env ~ctx name with
      | Some en -> Struct_lit (en.mangled, fields, update)
      | None -> Struct_lit (name, fields, update))

and rename_block env ~ctx bound (b : block) : block =
  let bound = ref bound in
  let stmts =
    List.map
      (fun st ->
        let (st', bound') = rename_stmt env ~ctx !bound st in
        bound := bound';
        st')
      b.stmts
  in
  { stmts; tail = Option.map (rename_expr env ~ctx !bound) b.tail }

and rename_stmt env ~ctx bound (st : stmt) : stmt * string list =
  let r = rename_expr env ~ctx bound in
  let rb = rename_block env ~ctx bound in
  let (sdesc, bound') =
    match st.sdesc with
    | Let (name, ty, v) ->
        ( Let
            ( name,
              Option.map (rename_ty env ~ctx) ty,
              r v ),
          name :: bound )
    | Let_const (name, ty, v) ->
        ( Let_const
            ( name,
              Option.map (rename_ty env ~ctx) ty,
              r v ),
          name :: bound )
    | Place_assign (place, op, v) ->
        (Place_assign (r place, op, r v), bound)
    | Nullish_assign (place, v) -> (Nullish_assign (r place, r v), bound)
    | Return v -> (Return (Option.map r v), bound)
    | Expr_stmt v -> (Expr_stmt (r v), bound)
    | Block_stmt b -> (Block_stmt (rb b), bound)
    | Arena_block b -> (Arena_block (rb b), bound)
    | While (cond, body) -> (While (r cond, rb body), bound)
    | For (var, lo, hi, body) ->
        ( For
            ( var,
              r lo,
              r hi,
              rename_block env ~ctx (var :: bound) body ),
          bound )
    | For_keys (var, recv, body) ->
        ( For_keys
            (var, r recv, rename_block env ~ctx (var :: bound) body),
          bound )
    | Break -> (Break, bound)
    | Continue -> (Continue, bound)
    | Defer v -> (Defer (r v), bound)
    | Handle_fails caps -> (Handle_fails caps, bound)
    | Select_stmt arms ->
        ( Select_stmt
            (List.map
               (fun arm ->
                 let binders =
                   match arm.skind with
                   | Sel_recv (_, bs) -> bs
                   | _ -> []
                 in
                 let selkind =
                   match arm.skind with
                   | Sel_recv (ch, bs) -> Sel_recv (r ch, bs)
                   | Sel_send (ch, v) -> Sel_send (r ch, r v)
                   | k -> k
                 in
                 { skind = selkind;
                   selbody =
                     rename_block env ~ctx (binders @ bound) arm.selbody })
               arms),
          bound )
    | Using_stmt _ -> (st.sdesc, bound)
  in
  ({ st with sdesc }, bound')

let rename_func env ~ctx (f : func_decl) : func_decl =
  let params =
    List.map
      (fun p -> { p with pty = rename_ty env ~ctx p.pty })
      f.params
  in
  let bound =
    "self" :: List.map (fun p -> p.pname) params
  in
  { f with
    params;
    ret_ty = rename_ty env ~ctx f.ret_ty;
    body = rename_block env ~ctx bound f.body }

(* Trait identity rides in method-name prefixes
   ([__slabob_trait_<Trait>__<m>] / [__bt_dyn_<Trait>_<m>]);
   rename the trait part to its mangled name so two
   same-named traits in different modules stay distinct.
   The longest split that resolves to a declared trait
   wins; std traits are not in the tables and stay. *)
let rename_trait_method env ~ctx fname =
  let resolve_spelling t =
    let cand =
      if String.contains t ':' then
        resolve_item_path env ~ctx (split_path t)
      else
        match lookup env env.file.path t with
        | Some _ as hit -> hit
        | None -> resolve_unqualified env ~ctx t
    in
    match cand with
    | Some en when en.ekind = KTrait -> Some en.mangled
    | _ ->
        (* slabob r7d: an unresolved qualified spelling falls
           back to its last segment only for a modelled std
           trait under a std module prefix ([fmt::Display],
           [core::ops::AddAssign]).  A local root
           ([crate::text::Piece], [super::Tag], [self::Tag])
           must resolve to the declared trait above; falling
           back for any last segment let the longest split
           win on the marker/method underscores
           ([crate::text::Piece___marker] read as trait
           [Piece], [crate::text::Piece_put_to] as
           [Piece_put]) and the declared [text__Piece] was
           never reached.  An unresolved local path now
           stays spelled out, so the lowering rejects it
           loudly under its qualified name. *)
        if String.contains t ':' then
          match split_path t with
          | first :: _ :: _ ->
              let last =
                match List.rev (split_path t) with
                | l :: _ -> l
                | [] -> t
              in
              if
                List.mem first
                  [ "core"; "std"; "fmt"; "ops"; "hash"; "cmp";
                    "iter"; "borrow"; "convert"; "default";
                    "marker"; "pin"; "task"; "future"; "io" ]
                && List.mem last
                     [ "Add"; "Sub"; "Mul"; "Div"; "Rem"; "Neg";
                       "Not"; "AddAssign"; "SubAssign";
                       "MulAssign"; "DivAssign"; "RemAssign";
                       "BitAnd"; "BitOr"; "BitXor"; "Shl"; "Shr";
                       "Display"; "Debug"; "Default"; "Clone";
                       "Copy"; "PartialEq"; "Eq"; "PartialOrd";
                       "Ord"; "Hash"; "Drop"; "From"; "Into";
                       "Iterator"; "Deref"; "DerefMut"; "Index";
                       "IndexMut" ]
              then Some last
              else None
          | _ -> None
        else None
  in
  let try_prefix pre sep =
    if not (starts_with pre fname) then None
    else
      let rest =
        String.sub fname (String.length pre)
          (String.length fname - String.length pre)
      in
      let n = String.length rest in
      let m = String.length sep in
      let splits = ref [] in
      for i = 0 to n - m do
        if String.sub rest i m = sep then splits := i :: !splits
      done;
      (* longest trait spelling first *)
      List.find_map
        (fun i ->
          let t = String.sub rest 0 i in
          let meth = String.sub rest (i + m) (n - i - m) in
          if meth = "" then None
          else
            Option.map
              (fun mangled -> pre ^ mangled ^ sep ^ meth)
              (resolve_spelling t))
        !splits
  in
  (* Z1: a supertrait marker ([__bt_super_<Super>]) carries
     the whole supertrait spelling after the prefix. *)
  if starts_with "__bt_super_" fname then
    let rest =
      String.sub fname 11 (String.length fname - 11)
    in
    match resolve_spelling rest with
    | Some mangled -> "__bt_super_" ^ mangled
    | None -> fname
  else
    match try_prefix "__slabob_trait_" "__" with
    | Some renamed -> renamed
    | None -> (
        match try_prefix "__bt_dyn_" "_" with
        | Some renamed -> renamed
        | None -> fname)

let trait_marker_name itype =
  if starts_with "__BtTrait_" itype then
    Some ("__BtTrait_", String.sub itype 10 (String.length itype - 10))
  else if starts_with "__SlabobTrait_" itype then
    Some
      ( "__SlabobTrait_",
        String.sub itype 14 (String.length itype - 14) )
  else None

let impl_ctx env (im : impl_decl) =
  let from_name name =
    let ctx = decl_ctx env name in
    if ctx = [] then None else Some ctx
  in
  let candidates =
    im.itype
    :: List.map (fun (m, _) -> m.fname) im.imethods
  in
  (* a trait-method prefix carries the inline context:
     [__slabob_trait_cold__At__at] *)
  let strip_prefixes name =
    List.fold_left
      (fun acc pre ->
        if starts_with pre acc then
          String.sub acc (String.length pre)
            (String.length acc - String.length pre)
        else acc)
      name
      [ "__slabob_trait_"; "__bt_dyn_"; "__BtTrait_"; "__SlabobTrait_" ]
  in
  match
    List.find_map (fun n -> from_name (strip_prefixes n)) candidates
  with
  | Some ctx -> ctx
  | None -> []

let rename_decl env (decl : decl) : decl list =
  let path = env.file.path in
  match decl with
  | Func f ->
      let ctx = decl_ctx env f.fname in
      let f = rename_func env ~ctx f in
      let fname =
        if f.is_extern then f.fname else mangle path f.fname
      in
      [ Func { f with fname } ]
  | Struct sd ->
      let ctx = decl_ctx env sd.sname in
      [ Struct
          { sd with
            (* slabob R7-C: injected u128/SIMD lane structs
               keep their builtin name across modules (the
               lowering recognises them by name); duplicates
               are deduped at assembly below *)
            sname =
              (if is_builtin_lane_ty_name sd.sname then sd.sname
               else mangle path sd.sname);
            sfields =
              List.map
                (fun (n, t) -> (n, rename_ty env ~ctx t))
                sd.sfields } ]
  | Enum ed ->
      let ctx = decl_ctx env ed.ename in
      [ Enum
          { ed with
            ename = mangle path ed.ename;
            evariants =
              List.map
                (fun v ->
                  { v with
                    vfields =
                      List.map
                        (fun (n, t) -> (n, rename_ty env ~ctx t))
                        v.vfields })
                ed.evariants } ]
  | Const cd ->
      let ctx = decl_ctx env cd.cname in
      [ Const
          { cd with
            cname = mangle path cd.cname;
            cty = rename_ty env ~ctx cd.cty;
            cvalue = rename_expr env ~ctx [] cd.cvalue } ]
  | Macro md ->
      let ctx = decl_ctx env md.mname in
      let bound = List.map (fun p -> p.mpname) md.mparams in
      [ Macro
          { md with
            mname = mangle path md.mname;
            mparams =
              List.map
                (fun p ->
                  { p with
                    mpty = Option.map (rename_ty env ~ctx) p.mpty })
                md.mparams;
            mbody = rename_block env ~ctx bound md.mbody } ]
  | Impl im ->
      let ctx = impl_ctx env im in
      let itype =
        match trait_marker_name im.itype with
        | Some (pre, tname) -> pre ^ mangle path tname
        | None ->
            if starts_with "__SlabobBuiltin_" im.itype then im.itype
            else if String.contains im.itype ':' then
              match
                resolve_item_path env ~ctx (split_path im.itype)
              with
              | Some en -> en.mangled
              | None -> (
                  match List.rev (split_path im.itype) with
                  | last :: _ -> last
                  | [] -> im.itype)
            else (
              match lookup env path im.itype with
              | Some en -> en.mangled
              | None -> (
                  match resolve_unqualified env ~ctx im.itype with
                  | Some en -> en.mangled
                  | None ->
                      (* inline-prefixed target that lives
                         outside the inline module *)
                      let pre =
                        if ctx = [] then ""
                        else String.concat "__" ctx ^ "__"
                      in
                      if pre <> "" && starts_with pre im.itype then
                        let rest =
                          String.sub im.itype (String.length pre)
                            (String.length im.itype - String.length pre)
                        in
                        match resolve_unqualified env ~ctx:[] rest with
                        | Some en -> en.mangled
                        | None ->
                            (* slabob r7d: the inline prefix on
                               a primitive impl target
                               ([impl super::Tag for u32] inside
                               [mod inner] parses as
                               [inner__u32]) only carries the
                               inline context [ctx] above; the
                               target itself is the primitive,
                               not a struct named [inner__u32]. *)
                            if
                              List.mem rest
                                [ "i1"; "bool"; "i8"; "i16"; "i32";
                                  "i64"; "int"; "isize"; "i128";
                                  "u8"; "u16"; "u32"; "char"; "u64";
                                  "usize"; "u128"; "f32"; "f64";
                                  "float" ]
                            then rest
                            else im.itype
                      else im.itype))
      in
      [ Impl
          { im with
            itype;
            itype_args =
              List.map (rename_ty env ~ctx) im.itype_args;
            imethods =
              List.map
                (fun (m, self_kind) ->
                  let m = rename_func env ~ctx m in
                  ( { m with
                      fname = rename_trait_method env ~ctx m.fname },
                    self_kind ))
                im.imethods } ]
  | Test td ->
      if path <> [] then []
      else
        [ Test
            { td with tbody = rename_block env ~ctx:[] [] td.tbody } ]
  | Import (p, span) ->
      Sla_error.error span
        (Printf.sprintf
           "rattle whole-program module [%s] uses @import \"%s\", \
            which the module loader does not splice (recorded \
            limit)"
           (String.concat "::" path) p)
  | Type_alias ad ->
      let ctx = decl_ctx env ad.aname in
      [ Type_alias
          { ad with
            aname = mangle path ad.aname;
            arhs = rename_ty env ~ctx ad.arhs } ]
  | Using _ | Sublanguage_reg _ | Shader _ | Check_hook _ -> [ decl ]

(* ---- registration ---- *)

let register_file tables module_paths enum_variants (file : mfile) =
  let ensure_table path =
    match Hashtbl.find_opt tables (path_key path) with
    | Some t -> t
    | None ->
        let t = Hashtbl.create 64 in
        Hashtbl.add tables (path_key path) t;
        t
  in
  let add path name entry =
    Hashtbl.replace (ensure_table path) name entry
  in
  let add_if_absent path name entry =
    let t = ensure_table path in
    if not (Hashtbl.mem t name) then Hashtbl.add t name entry
  in
  Hashtbl.replace module_paths (path_key file.path) file.path;
  ignore (ensure_table file.path);
  List.iter
    (fun ctx ->
      let p = file.path @ ctx in
      Hashtbl.replace module_paths (path_key p) p;
      ignore (ensure_table p))
    file.scan.inline_mods;
  let add_with_inline rawname entry =
    add file.path rawname entry;
    List.iter
      (fun ctx ->
        let pre = String.concat "__" ctx ^ "__" in
        if starts_with pre rawname then
          let rest =
            String.sub rawname (String.length pre)
              (String.length rawname - String.length pre)
          in
          add (file.path @ ctx) rest entry)
      file.scan.inline_mods
  in
  let prog = Option.get file.prog in
  let is_pub rawname =
    let base =
      match List.rev (String.split_on_char '_' rawname) with
      | _ -> rawname
    in
    ignore base;
    List.exists
      (fun (ctx, name) ->
         rawname = name
         || rawname
            = String.concat "__" (ctx @ [ name ]))
      file.scan.pub_names
  in
  List.iter
    (fun decl ->
      match decl with
      | Func f ->
          if f.is_extern then
            add file.path f.fname { mangled = f.fname; ekind = KFn; epub = true }
          else
            add_with_inline f.fname
              { mangled = mangle file.path f.fname; ekind = KFn; epub = is_pub f.fname }
      | Struct sd ->
          add_with_inline sd.sname
            { mangled =
                (if is_builtin_lane_ty_name sd.sname then sd.sname
                 else mangle file.path sd.sname);
              ekind = KStruct; epub = is_pub sd.sname }
      | Enum ed ->
          let mangled = mangle file.path ed.ename in
          add_with_inline ed.ename { mangled; ekind = KEnum; epub = is_pub ed.ename };
          Hashtbl.replace enum_variants mangled
            (List.map (fun v -> v.vname) ed.evariants)
      | Const cd ->
          add_with_inline cd.cname
            { mangled = mangle file.path cd.cname; ekind = KConst; epub = is_pub cd.cname }
      | Macro md ->
          add_with_inline md.mname
            { mangled = mangle file.path md.mname; ekind = KMacro; epub = true }
      | Impl im -> (
          match trait_marker_name im.itype with
          | Some (_, tname) ->
              add_with_inline tname
                { mangled = mangle file.path tname; ekind = KTrait; epub = is_pub tname }
          | None -> ())
      | _ -> ())
    prog.decls;
  List.iter
    (fun (ctx, name) ->
      add_if_absent (file.path @ ctx) name
        { mangled = mangle (file.path @ ctx) name; ekind = KAlias; epub = List.mem (ctx, name) file.scan.pub_names })
    file.scan.aliases

(* [pub use] re-exports, to a fixpoint (a re-export may
   itself re-export).  Slabob r8a: glob imports and private
   explicit imports register into the importing module's
   table too (own declarations shadow, first glob wins):
   a child module's [use super::*] must see the parent's
   glob-imported names ([impl Call for V3] in
   render/draw.rt, where V3 reaches render through
   [use crate::math::*]), and visibility is already not
   enforced in this resolver. *)
let register_reexports tables module_paths enum_variants files =
  let envs =
    List.map
      (fun file -> { tables; module_paths; enum_variants; file })
      files
  in
  let rec pass fuel =
    if fuel <= 0 then ()
    else
      let changed = ref false in
      List.iter
        (fun env ->
          (* slabob r8a: explicit imports shadow glob
             imports ([use crate::text::{find}] over
             [use crate::mesh::*] in lang.rt): the explicit
             branch below overwrites a glob-imported entry,
             never an own declaration *)
          List.iter
            (fun u ->
              if u.uglob then
                match
                  resolve_module_path env ~ctx:u.uctx u.upath
                with
                | Some base ->
                    let here = env.file.path @ u.uctx in
                    (match
                       ( table_of env base,
                         Hashtbl.find_opt tables
                           (path_key here) )
                     with
                     | Some src, Some dst ->
                         let entries =
                           Hashtbl.fold
                             (fun n e acc -> (n, e) :: acc)
                             src []
                         in
                         List.iter
                           (fun (n, e) ->
                              let dominated =
                                match Hashtbl.find_opt dst n with
                                | None -> false
                                | Some old ->
                                    not
                                      (e.epub && e.ekind = KFn
                                       && old.ekind = KFn
                                       && not old.epub
                                       && old.mangled
                                          <> mangle here n)
                              in
                              if not dominated then begin
                                Hashtbl.replace dst n e;
                                changed := true
                              end)
                           entries
                     | _ -> ())
                | None -> ()
              else
                match u.uname with
                | Some item -> (
                    let bound =
                      Option.value u.ualias ~default:item
                    in
                    let here = env.file.path @ u.uctx in
                    if
                      bound <> "_"
                      && (match lookup env here bound with
                          | None -> true
                          | Some e ->
                              e.mangled <> mangle here bound)
                    then
                      match
                        resolve_module_path env ~ctx:u.uctx u.upath
                      with
                      | Some base -> (
                          match lookup env base item with
                          | Some entry ->
                              let t =
                                Hashtbl.find tables (path_key here)
                              in
                              Hashtbl.replace t bound entry;
                              changed := true
                          | None ->
                              let cand = base @ [ item ] in
                              if module_exists env cand then begin
                                Hashtbl.replace module_paths
                                  (path_key (here @ [ bound ]))
                                  cand;
                                changed := true
                              end)
                      | None -> ())
                | None -> (
                    (* [pub use a::b::{self}] module re-export *)
                    match
                      ( u.ualias,
                        resolve_module_path env ~ctx:u.uctx u.upath )
                    with
                    | Some bound, Some base ->
                        let here = env.file.path @ u.uctx in
                        if
                          not
                            (Hashtbl.mem module_paths
                               (path_key (here @ [ bound ])))
                        then begin
                          Hashtbl.replace module_paths
                            (path_key (here @ [ bound ]))
                            base;
                          changed := true
                        end
                    | _ -> ()))
            env.file.scan.uses)
        envs;
      if !changed then pass (fuel - 1)
  in
  pass 16

(* ---- whole-program expansion ---- *)

let contains_sub s sub =
  let n = String.length s and m = String.length sub in
  let rec go i =
    i + m <= n && (String.sub s i m = sub || go (i + 1))
  in
  m = 0 || go 0

let expand ~dir ~filename src : program option =
  let root_toks = L.tokenize src in
  let root_scan = scan_tokens root_toks in
  if root_scan.file_mods = [] then None
  else if contains_sub src "@import" then
    (* historic [@import] splicing owns this root *)
    None
  else
    let root_file =
      match filename with
      | Some f -> f
      | None -> Filename.concat dir "main.rt"
    in
    let is_rt =
      match filename with
      | Some f -> Filename.check_suffix f ".rt"
      | None -> false
    in
    let files = Hashtbl.create 32 in
    let order = ref [] in
    let missing = ref [] in
    let rec load path file src ancestor_macros =
      if Hashtbl.mem files (path_key path) then ()
      else begin
        let scan =
          if path = [] then root_scan
          else scan_tokens (L.tokenize src)
        in
        let mf =
          { path; file; src; scan; ancestor_macros; prog = None }
        in
        Hashtbl.add files (path_key path) mf;
        order := mf :: !order;
        List.iter
          (fun (ctx, name) ->
            let mpath = path @ ctx @ [ name ] in
            match
              resolve_module_file
                ~dir:(Filename.dirname file)
                ~stem:(stem_of file) ~ctx name
            with
            | Some f ->
                load mpath f (read_file f)
                  (ancestor_macros @ scan.macros)
            | None -> missing := mpath :: !missing)
          scan.file_mods
      end
    in
    load [] root_file src [];
    (* Sibling extern crates ([kernel::glb] in bob
       export.rt, the proved kernel crate beside src/):
       a [name::] path whose name is no loaded module and
       a [../name/src/lib.rt] (or [name/src/lib.rt]) file
       exists loads as module [name]. *)
    let extern_candidates =
      List.concat_map
        (fun mf ->
           let toks = Array.of_list (L.tokenize mf.src) in
           let acc = ref [] in
           for i = 0 to Array.length toks - 2 do
             match (toks.(i).L.kind, toks.(i + 1).L.kind) with
             | L.Ident name, L.Symbol L.Double_colon ->
                 if not (List.mem name !acc) then
                   acc := name :: !acc
             | _ -> ()
           done;
           !acc)
        (List.rev !order)
    in
    List.iter
      (fun name ->
         if
           (not (Hashtbl.mem files (path_key [ name ])))
           && name <> "std" && name <> "crate" && name <> "super"
           && name <> "self" && name <> "core" && name <> "alloc"
         then
           let root_dir = Filename.dirname root_file in
           let candidates =
             [ Filename.concat root_dir
                 (Filename.concat ".."
                    (Filename.concat name
                       (Filename.concat "src" "lib.rt")));
               Filename.concat root_dir
                 (Filename.concat name
                    (Filename.concat "src" "lib.rt")) ]
           in
           match List.find_opt file_exists candidates with
           | Some f -> load [ name ] f (read_file f) []
           | None -> ())
      extern_candidates;
    let files = List.rev !order in
    if List.length files = 1 && not is_rt then
      (* no module file resolves: historic single-module
         feed (in-memory sources, copied roots) *)
      None
    else begin
      (match !missing with
       | [] -> ()
       | ms ->
           Sla_error.error Sla_error.dummy_span
             (Printf.sprintf
                "rattle module file not found for: %s (searched \
                 beside the declaring file, its stem directory, \
                 and name/mod.rt)"
                (String.concat ", "
                   (List.map (String.concat "::") (List.rev ms)))));
      (* parse every file, seeded with the union surface *)
      let surfaces =
        List.map
          (fun mf -> Sla_parser.scan_type_surface (L.tokenize mf.src))
          files
      in
      let seed =
        List.fold_left
          (fun (s1, e1, g1, v1) (s2, e2, g2, v2) ->
            (s1 @ s2, e1 @ e2, g1 @ g2, v1 @ v2))
          ([], [], [], []) surfaces
      in
      let compat_toks =
        List.filter
          (fun t -> t.L.kind <> L.Eof)
          (L.tokenize "@rattle_compat;")
      in
      (* Slabob R6 const-eval seed: every module's top-level
         [const fn]/[const] declarations, registered under
         their module path so a [t!]/[w!]/[m!] expansion in
         any module can evaluate [crate::text::squeeze] /
         [pack] / [message] (and [read::key]) at parse time,
         before the defining module itself is parsed. *)
      let const_seed = Sla_const_eval.create_env () in
      List.iter
        (fun mf ->
           Sla_parser.register_const_items ~seed ~path:mf.path
             const_seed (L.tokenize mf.src))
        files;

      (* Z2 imported macros: a registry of every module's
         [macro_rules!] definitions (#[macro_export] also
         registers at the crate root), seeded into a file's
         parse when the file imports it ([use crate::m::mac],
         [use crate::m::*], [use crate::mac] for an exported
         macro, [#[macro_use] mod m] in an ancestor), and
         qualified invocations ([crate::m::mac!(...)],
         [m::mac!(...)]) rewritten to a mangled seed name.
         Seeds dedup by (bound name, definition text): a
         macro reached through several import paths
         registers once, so its expansion (and the release
         of an owned argument) happens exactly once per
         invocation.  Ancestor macros keep their historic
         prepend route; a same-name definition in the file
         shadows any seed. *)
      let macro_registry =
        List.concat_map
          (fun mf ->
             List.concat_map
               (fun (ctx, mname, exported, dtoks) ->
                  let path = mf.path @ ctx in
                  (path, mname, dtoks)
                  :: (if exported && path <> [] then
                        [ ([], mname, dtoks) ]
                      else []))
               mf.scan.macro_defs)
          files
      in
      let module_set =
        List.concat_map
          (fun mf ->
             mf.path
             :: List.map (fun ctx -> mf.path @ ctx) mf.scan.inline_mods)
          files
      in
      let registry_lookup path mname =
        List.find_map
          (fun (p, n, dtoks) ->
             if p = path && n = mname then Some dtoks else None)
          macro_registry
      in
      let resolve_macro_path mf ~ctx segs =
        let cur = mf.path @ ctx in
        let parent p =
          match List.rev p with _ :: r -> List.rev r | [] -> []
        in
        let known p =
          List.mem p module_set
          || List.exists (fun (rp, _, _) -> rp = p) macro_registry
        in
        match segs with
        | ("crate" | "super" | "self") :: _ ->
            let rec fold base = function
              | "crate" :: rest -> fold [] rest
              | "self" :: rest -> fold base rest
              | "super" :: rest -> fold (parent base) rest
              | rest ->
                  let p = base @ rest in
                  if known p then Some p else None
            in
            fold cur segs
        | _ ->
            List.find_map
              (fun p -> if known p then Some p else None)
              [ cur @ segs; mf.path @ segs; segs ]
      in
      let rename_macro_def dtoks bound =
        List.mapi
          (fun i t ->
             if i = 2 then
               { t with L.kind = L.Ident bound; lexeme = bound }
             else t)
          dtoks
      in
      let macro_seed_for mf src_toks =
        let seen = Hashtbl.create 16 in
        let seeds = ref [] in
        let add bound dtoks =
          let key =
            bound ^ "\x00"
            ^ String.concat " "
                (List.map (fun t -> t.L.lexeme) dtoks)
          in
          if not (Hashtbl.mem seen key) then begin
            Hashtbl.add seen key ();
            seeds := rename_macro_def dtoks bound :: !seeds
          end
        in
        List.iter
          (fun u ->
             match
               resolve_macro_path mf ~ctx:u.uctx u.upath
             with
             | None -> ()
             | Some base ->
                 if u.uglob then
                   List.iter
                     (fun (p, n, dtoks) ->
                        if p = base then add n dtoks)
                     macro_registry
                 else
                   (match u.uname with
                    | Some item -> (
                        match registry_lookup base item with
                        | Some dtoks ->
                            add
                              (Option.value u.ualias ~default:item)
                              dtoks
                        | None -> ())
                    | None -> ()))
          mf.scan.uses;
        (* [#[macro_use] mod m] in this file or an ancestor
           file: m's macros seed this file. *)
        List.iter
          (fun mf2 ->
             let is_ancestor =
               let rec pre a b =
                 match (a, b) with
                 | [], _ -> true
                 | x :: a', y :: b' -> x = y && pre a' b'
                 | _ -> false
               in
               pre mf2.path mf.path
             in
             if is_ancestor then
               List.iter
                 (fun (ctx, mname) ->
                    let base = mf2.path @ ctx @ [ mname ] in
                    List.iter
                      (fun (p, n, dtoks) ->
                         if p = base then add n dtoks)
                      macro_registry)
                 mf2.scan.macro_use_mods)
          files;
        (* Qualified invocations [path::mac!(...)]: seed
           under a mangled name and rewrite the path to it,
           so two same-name macros from different modules
           never collide. *)
        let rewrites = ref [] in
        let rec scan_toks = function
          | [] -> ()
          | { L.kind = L.Ident first; _ } :: rest -> (
              let rec collect segs = function
                | { L.kind = L.Symbol L.Double_colon; _ }
                  :: { L.kind = L.Ident seg; _ } :: rest ->
                    collect (segs @ [ seg ]) rest
                | { L.kind = L.Symbol L.Bang; _ }
                  :: ({ L.kind =
                          L.Symbol
                            (L.L_paren | L.L_bracket | L.L_brace);
                        _ }
                      :: _ as rest) ->
                    (segs, rest)
                | rest -> (segs, rest)
              in
              match collect [ first ] rest with
              | segs, _ :: _ when List.length segs >= 2 -> (
                  match List.rev segs with
                  | mname :: rev_prefix -> (
                      match
                        resolve_macro_path mf ~ctx:[]
                          (List.rev rev_prefix)
                      with
                      | Some base -> (
                          match registry_lookup base mname with
                          | Some dtoks ->
                              let bound =
                                "__mr_"
                                ^ String.concat "__"
                                    (base @ [ mname ])
                              in
                              add bound dtoks;
                              if
                                not
                                  (List.mem_assoc segs !rewrites)
                              then
                                rewrites :=
                                  (segs, bound) :: !rewrites;
                              scan_toks rest
                          | None -> scan_toks rest)
                      | None -> scan_toks rest)
                  | [] -> scan_toks rest)
              | _ -> scan_toks rest)
          | _ :: rest -> scan_toks rest
        in
        scan_toks src_toks;
        let rewrite toks =
          if !rewrites = [] then toks
          else
            let rec go = function
              | [] -> []
              | ({ L.kind = L.Ident first; _ } as t) :: rest -> (
                  let rec collect segs acc = function
                    | ({ L.kind = L.Symbol L.Double_colon; _ } as dc)
                      :: ({ L.kind = L.Ident seg; _ } as st)
                      :: rest ->
                        collect (segs @ [ seg ]) (acc @ [ dc; st ])
                          rest
                    | rest -> (segs, acc, rest)
                  in
                  match collect [ first ] [ t ] rest with
                  | segs, _acc, ({ L.kind = L.Symbol L.Bang; _ } :: _
                                 as rest')
                    when List.mem_assoc segs !rewrites ->
                      let bound = List.assoc segs !rewrites in
                      { t with L.kind = L.Ident bound; lexeme = bound }
                      :: go rest'
                  | _ -> t :: go rest)
              | t :: rest -> t :: go rest
            in
            go toks
        in
        (List.concat (List.rev !seeds), rewrite)
      in
      List.iter
        (fun mf ->
          (* slabob r7 merge: parse-time downgrade warnings
             name the module file they occur in *)
          Sla_error.set_filename (mf : mfile).file;
          let src_toks = L.tokenize mf.src in
          List.iter
            (fun (token : L.token) ->
               Sla_error.register_span_source ~filename:mf.file token.span)
            src_toks;
          let (macro_seed, rewrite) = macro_seed_for mf src_toks in
          let toks =
            rewrite
              (compat_toks @ mf.ancestor_macros @ src_toks)
          in
          let prog =
            try
              Sla_parser.parse_program ~seed ~const_seed
                ~macro_seed toks
            with Sla_error.Error (span, msg) ->
              Sla_error.error span
                (Printf.sprintf "in module %s (%s): %s"
                   (if mf.path = [] then "<crate root>"
                    else String.concat "::" mf.path)
                   mf.file msg)
          in
          mf.prog <- Some prog)
        files;
      Sla_error.set_filename root_file;
      let tables = Hashtbl.create 32 in
      let module_paths = Hashtbl.create 32 in
      let enum_variants = Hashtbl.create 32 in
      List.iter
        (register_file tables module_paths enum_variants)
        files;
      register_reexports tables module_paths enum_variants files;
      let decls =
        List.concat_map
          (fun mf ->
            let env = { tables; module_paths; enum_variants; file = mf } in
            List.concat_map (rename_decl env) (Option.get mf.prog).decls)
          files
      in
      (* slabob R7-C: one copy of each injected builtin lane
         struct (u128/i128/SIMD/mask), however many modules
         injected it *)
      let seen_builtin = Hashtbl.create 16 in
      let decls =
        List.filter
          (fun d ->
             match d with
             | Struct sd when is_builtin_lane_ty_name sd.sname ->
                 if Hashtbl.mem seen_builtin sd.sname then false
                 else begin
                   Hashtbl.add seen_builtin sd.sname ();
                   true
                 end
             | _ -> true)
          decls
      in
      Some { decls }
    end
