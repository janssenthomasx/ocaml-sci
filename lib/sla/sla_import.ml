(* SLA @import expansion (unit 21, import52 slice S1).

   The referee resolves [@import "path"] by loading the named
   module and merging its declarations into the importing
   program, transitively: a root that imports only module A
   still sees the types A itself imports from module B
   (tests/test_unit_import_single_import_chain.sla).  Earlier
   units modelled a fixed set of [sa_std] surfaces as builtins
   and rejected every other import in the lowering; this module
   performs the real expansion before lowering:

   - [.sla] modules are resolved on disk, parsed, and their
     declarations spliced in at the import point, recursively.
     Resolution tries the importing file's directory first, then
     each ancestor directory (so [sla_std/wrap/...] resolves
     against the referee root and [tests/import_fixtures/...]
     against the root above [tests/]).  Each canonical path is
     merged once, so diamond imports and cycles terminate.
     [@test] declarations of imported modules are not carried
     into the root program (module semantics: only the root
     file's tests run).
   - [.sai] interface files contribute their [@extern] lines as
     [extern fn] declarations.  [.sal] layout files carry no
     SLA-level declarations and expand to nothing.
   - [.sa] SA-language modules and unresolved [sa_std] surfaces
     keep their [Import] declaration for now: the lowering's
     resolved-surface list still governs them, and real [.sa]
     parsing lands with the pkgjson/macro slice.
   - A missing [.sla] import is a loud [FileNotFound] error at
     the import span (the referee's neg_file_not_found shape),
     never a silent skip. *)

open Sla_ast

let read_file path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

let file_exists p =
  try Sys.file_exists p && not (Sys.is_directory p) with _ -> false

(* Resolve [path] against [dir] and its ancestors; returns the
   first existing candidate. *)
let resolve ~dir path =
  if not (Filename.is_relative path) then
    if file_exists path then Some path else None
  else begin
    let rec go d =
      let cand = Filename.concat d path in
      if file_exists cand then Some cand
      else begin
        let parent = Filename.dirname d in
        if parent = d then None else go parent
      end
    in
    go dir
  end

let has_suffix path suf =
  let n = String.length path and m = String.length suf in
  n >= m && String.sub path (n - m) m = suf

(* Canonical identity for dedup: absolute, lexically normalised
   enough for the corpus (no symlinked module dirs). *)
let canonical path =
  let abs =
    if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path
    else path
  in
  let parts =
    List.fold_left
      (fun acc part ->
         match part with
         | "" | "." -> acc
         | ".." -> (match acc with _ :: tl -> tl | [] -> [])
         | p -> p :: acc)
      [] (String.split_on_char '/' abs)
  in
  "/" ^ String.concat "/" (List.rev parts)

(* One SA [@extern] line -> one SLA [extern fn] declaration,
   via the SLA parser itself so type names stay in one place.
   SA borrow markers ([&name], [^name]) on parameters and a
   borrowed return ([-> &ptr]) map to the plain pointer the
   SLA subset passes by value; richer out-parameter discipline
   is the wrap slice's business, not the loader's. *)
let extern_decl_of_line span line =
  let line = String.trim line in
  let prefix = "@extern " in
  if
    String.length line <= String.length prefix
    || String.sub line 0 (String.length prefix) <> prefix
  then None
  else begin
    let rest =
      String.sub line (String.length prefix)
        (String.length line - String.length prefix)
    in
    (* Split name(params) -> ret *)
    match String.index_opt rest '(' with
    | None -> None
    | Some lp -> begin
        let name = String.trim (String.sub rest 0 lp) in
        match String.rindex_opt rest ')' with
        | None -> None
        | Some rp ->
            let params_s = String.sub rest (lp + 1) (rp - lp - 1) in
            let after =
              String.trim
                (String.sub rest (rp + 1) (String.length rest - rp - 1))
            in
            let ret_s =
              if
                String.length after >= 2
                && String.sub after 0 2 = "->"
              then
                String.trim
                  (String.sub after 2 (String.length after - 2))
              else "void"
            in
            let clean_param p =
              let p = String.trim p in
              if p = "" then None
              else begin
                let p =
                  if p.[0] = '&' || p.[0] = '^' then
                    String.sub p 1 (String.length p - 1)
                  else p
                in
                Some p
              end
            in
            let params =
              String.split_on_char ',' params_s
              |> List.filter_map clean_param
              |> String.concat ", "
            in
            let ret_s =
              if ret_s <> "" && ret_s.[0] = '&' then
                String.sub ret_s 1 (String.length ret_s - 1)
              else ret_s
            in
            let src =
              Printf.sprintf "extern fn %s(%s) -> %s;" name params ret_s
            in
            (match
               (try Some (Sla_parser.parse_source src)
                with Sla_error.Error _ -> None)
             with
             | Some { decls = [ Func f ] } ->
                 Some (Func { f with fspan = span })
             | _ -> None)
      end
  end

let expand_sai span path =
  let src = read_file path in
  String.split_on_char '\n' src
  |> List.filter_map (extern_decl_of_line span)

(* [@import] paths named by a token stream, with the span of
   the [@] token for diagnostics. *)
let decode_path raw =
  let n = String.length raw in
  let inner =
    if n >= 2 && raw.[0] = '"' && raw.[n - 1] = '"' then
      String.sub raw 1 (n - 2)
    else raw
  in
  let b = Buffer.create (String.length inner) in
  let rec go i =
    if i < String.length inner then begin
      if inner.[i] = '\\' && i + 1 < String.length inner then begin
        Buffer.add_char b inner.[i + 1];
        go (i + 2)
      end
      else begin
        Buffer.add_char b inner.[i];
        go (i + 1)
      end
    end
  in
  go 0;
  Buffer.contents b

let imports_of_tokens toks =
  let arr = Array.of_list toks in
  let acc = ref [] in
  for i = 0 to Array.length arr - 3 do
    match
      ( arr.(i).Sla_lexer.kind,
        arr.(i + 1).Sla_lexer.kind,
        arr.(i + 2).Sla_lexer.kind )
    with
    | Sla_lexer.Symbol Sla_lexer.At, Sla_lexer.Ident "import",
      Sla_lexer.String_lit raw ->
        acc := (decode_path raw, arr.(i).Sla_lexer.span) :: !acc
    | _ -> ()
  done;
  List.rev !acc

(* Parse [src] (the file living in [dir]) with its whole
   import graph expanded.  Phase one walks the graph at token
   level, resolving every [.sla] import (a missing one is a
   loud [FileNotFound] at its span) and unioning the type
   surface of every file reached; phase two parses each file
   seeded with that surface and splices declarations in at
   each import point, each canonical path merged once. *)
let expand_source ~dir src : program =
  (* Phase one: graph walk + surface union. *)
  let files = Hashtbl.create 16 in
  let surfaces = ref [] in
  let rec walk ~dir src =
    let toks = Sla_lexer.tokenize src in
    surfaces := Sla_parser.scan_type_surface toks :: !surfaces;
    List.iter
      (fun (path, span) ->
         if has_suffix path ".sla" then begin
           match resolve ~dir path with
           | None ->
               Sla_error.error span
                 (Printf.sprintf
                    "FileNotFound: import \"%s\" does not resolve \
                     to a file (searched from %s upward)"
                    path dir)
           | Some file ->
               let key = canonical file in
               if not (Hashtbl.mem files key) then begin
                 let fsrc = read_file file in
                 Hashtbl.add files key (file, fsrc);
                 walk ~dir:(Filename.dirname file) fsrc
               end
         end)
      (imports_of_tokens toks)
  in
  walk ~dir src;
  let seed =
    List.fold_left
      (fun (s1, e1, g1, v1) (s2, e2, g2, v2) ->
         (s1 @ s2, e1 @ e2, g1 @ g2, v1 @ v2))
      ([], [], [], []) !surfaces
  in
  (* Phase two: seeded parse + splice. *)
  let spliced = Hashtbl.create 16 in
  let parsed = Hashtbl.create 16 in
  let parse_file file fsrc =
    let key = canonical file in
    match Hashtbl.find_opt parsed key with
    | Some p -> p
    | None ->
        let p = Sla_parser.parse_source ~seed fsrc in
        Hashtbl.add parsed key p;
        p
  in
  let rec expand_decls ~dir ~is_root decls =
    List.concat_map
      (fun d ->
         match d with
         | Import (path, span) -> expand_import ~dir span path
         | Test _ when not is_root -> []
         | _ -> [ d ])
      decls
  and expand_import ~dir span path =
    if has_suffix path ".sla" then begin
      match resolve ~dir path with
      | None ->
          (* Phase one already raised; keep the guard loud. *)
          Sla_error.error span
            (Printf.sprintf "FileNotFound: import \"%s\"" path)
      | Some file ->
          let key = canonical file in
          if Hashtbl.mem spliced key then []
          else begin
            Hashtbl.add spliced key ();
            let (_, fsrc) = Hashtbl.find files key in
            let sub = parse_file file fsrc in
            expand_decls ~dir:(Filename.dirname file) ~is_root:false
              sub.decls
          end
    end
    else if has_suffix path ".sai" then begin
      match resolve ~dir path with
      | Some file ->
          let key = canonical file in
          if Hashtbl.mem spliced key then []
          else begin
            Hashtbl.add spliced key ();
            expand_sai span file
          end
      | None -> [ Import (path, span) ]
    end
    else if has_suffix path ".sal" then begin
      match resolve ~dir path with
      | Some _ -> []
      | None -> [ Import (path, span) ]
    end
    else [ Import (path, span) ]
  in
  let root = Sla_parser.parse_source ~seed src in
  { decls = expand_decls ~dir ~is_root:true root.decls }
