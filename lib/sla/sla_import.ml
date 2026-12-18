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

(* Each seeded extern needs its own span start: monomorphization
   keys function output names by [fspan.start], so decls sharing
   the import span would collide and rename onto one another.
   Diagnostics still point at the import line. *)
let distinct_spans span decls =
  List.mapi
    (fun i d ->
       match d with
       | Func f ->
           Func
             { f with
               fspan =
                 { span with
                   Sla_error.start = span.Sla_error.start + i;
                   stop = span.Sla_error.stop + i } }
       | d -> d)
    decls

let expand_sai span path =
  let src = read_file path in
  String.split_on_char '\n' src
  |> List.filter_map (extern_decl_of_line span)
  |> distinct_spans span

(* Modelled [sa_std] [.sai] surfaces (unit 21 slice S2): the
   referee corpus imports these paths but the [.sai] files live
   in the sci stdlib tree, not beside the corpus, so resolution
   on disk fails.  Like the surfaces the lowering already models
   as builtins, the used extern signatures are seeded here from
   the canonical sci [.sai] files (signatures copied verbatim;
   only symbols the wrap modules actually call).  Seeding goes
   through [extern_decl_of_line] so SA borrow markers map to
   the plain pointer the SLA subset passes by value. *)
let modelled_sai : (string * string list) list =
  [ ( "sa_std/math.sai",
      [ "@extern sa_math_floor(x: f64) -> f64";
        "@extern sa_math_ceil(x: f64) -> f64";
        "@extern sa_math_sqrt(x: f64) -> f64";
        "@extern sa_math_sin(x: f64) -> f64";
        "@extern sa_math_cos(x: f64) -> f64";
        "@extern sa_math_pow(base: f64, exp: f64) -> f64";
        "@extern sa_math_random() -> f64" ] );
    ( "sa_std/num.sai",
      [ "@extern sa_num_add_checked(a: i64, b: i64) -> i64";
        "@extern sa_num_sub_checked(a: i64, b: i64) -> i64";
        "@extern sa_num_mul_checked(a: i64, b: i64) -> i64" ] );
    ( "sa_std/modstate.sai",
      [ "@extern sa_modstate_get_u64(key: u64) -> u64";
        "@extern sa_modstate_set_u64(key: u64, value: u64) -> i32" ]
    );
    ("sa_std/ts_host.sai", [ "@extern sa_host_is_bun() -> i32" ]);
    ( "sa_std/io/print.sai",
      [ "@extern sa_print_bytes(&msg: ptr, len: u64) -> void" ] );
    (* Wrap surfaces (unit 21 slice S2): signatures mirror the
       [sla_std/wrap] wrappers 1:1 (a [&name: T] wrapper
       parameter is the extern's [name: &T] out-parameter, a
       [^name] wrapper parameter is a plain extern value, and
       a slice-returning buffer-data wrapper calls an extern
       returning the raw buffer pointer). *)
    ( "sa_std/fmt.sai",
      [ "@extern sa_fmt_i64(value: i64, base: u32) -> u64";
        "@extern sa_fmt_u64(value: u64, base: u32) -> u64";
        "@extern sa_fmt_f64(value: f64, precision: u32) -> u64";
        "@extern sa_fmt_bool(value: i1) -> u64";
        "@extern sa_fmt_bytes(buf: ptr, len: u64) -> u64";
        "@extern sa_fmt_i64_into(value: i64, base: u32, out: ptr, out_cap: u64, out_len: &u64) -> i32";
        "@extern sa_fmt_u64_into(value: u64, base: u32, out: ptr, out_cap: u64, out_len: &u64) -> i32";
        "@extern sa_fmt_f64_into(value: f64, precision: u32, out: ptr, out_cap: u64, out_len: &u64) -> i32";
        "@extern sa_fmt_bool_into(value: i1, out: ptr, out_cap: u64, out_len: &u64) -> i32";
        "@extern sa_fmt_bytes_into(buf: ptr, len: u64, out: ptr, out_cap: u64, out_len: &u64) -> i32";
        "@extern sa_fmt_buffer_data(buffer: u64) -> ptr";
        "@extern sa_fmt_buffer_len(buffer: u64) -> u64";
        "@extern sa_fmt_buffer_write_to(buffer: u64, writer: u64) -> i32";
        "@extern sa_fmt_buffer_free(buffer: u64) -> i32";
        "@extern sa_mem_free(ptr: ptr) -> void" ] );
    ( "sa_std/env.sai",
      [ "@extern sa_env_get(key: ptr, key_len: u64) -> u64";
        "@extern sa_env_has(key: ptr, key_len: u64) -> i32";
        "@extern sa_env_set_var(key: ptr, key_len: u64, value: ptr, value_len: u64) -> i32";
        "@extern sa_env_remove_var(key: ptr, key_len: u64) -> i32";
        "@extern sa_env_current_dir() -> u64";
        "@extern sa_env_set_current_dir(path: ptr, path_len: u64) -> i32";
        "@extern sa_env_temp_dir() -> u64";
        "@extern sa_env_current_exe() -> u64";
        "@extern sa_env_home_dir() -> u64";
        "@extern sa_env_args_json() -> u64";
        "@extern sa_env_argc() -> u64";
        "@extern sa_env_vars_json() -> u64";
        "@extern sa_env_split_paths_json(path_list: ptr, path_list_len: u64) -> u64";
        "@extern sa_env_join_paths_json(paths_json: ptr, paths_json_len: u64) -> u64";
        "@extern sa_env_xdg_data_home_dir() -> u64";
        "@extern sa_env_xdg_config_home_dir() -> u64";
        "@extern sa_env_xdg_state_home_dir() -> u64";
        "@extern sa_env_xdg_cache_home_dir() -> u64";
        "@extern sa_env_xdg_data_dirs() -> u64";
        "@extern sa_env_xdg_config_dirs() -> u64";
        "@extern sa_env_buffer_data(buffer: u64) -> ptr";
        "@extern sa_env_buffer_len(buffer: u64) -> u64";
        "@extern sa_env_buffer_free(buffer: u64) -> i32" ] );
    ( "sa_std/io.sai",
      [ "@extern sa_io_stdin() -> u64";
        "@extern sa_io_stdout() -> u64";
        "@extern sa_io_stderr() -> u64";
        "@extern sa_std_println(msg: ptr, len: u64) -> i32!";
        "@extern sa_io_read_line(handle: u64, max_bytes: u64, out_handle: &u64) -> i32";
        "@extern sa_io_read(handle: u64, buf: &u8, cap: u64, out_read: &u64) -> i32";
        "@extern sa_io_read_exact(handle: u64, buf: ptr, len: u64) -> i32";
        "@extern sa_io_write(handle: u64, buf: ptr, len: u64, out_written: &u64) -> i32";
        "@extern sa_io_write_all(handle: u64, buf: ptr, len: u64) -> i32";
        "@extern sa_io_flush(handle: u64) -> i32";
        "@extern sa_io_close(handle: u64) -> i32";
        "@extern sa_io_buffer_data(buffer: u64) -> ptr";
        "@extern sa_io_buffer_len(buffer: u64) -> u64";
        "@extern sa_io_buffer_free(buffer: u64) -> i32";
        "@extern sa_print_bytes(msg: ptr, len: u64) -> void" ] );
    ( "sa_std/text/regex.sai",
      [ "@extern sa_regex_compile(pattern: ptr, pattern_len: u64, cflags: i32) -> u64";
        "@extern sa_regex_match(regex: u64, text: ptr, text_len: u64) -> u64";
        "@extern sa_regex_group_ptr(match_v: u64, group_idx: u32) -> ptr";
        "@extern sa_regex_group_len(match_v: u64, group_idx: u32) -> u64";
        "@extern sa_regex_group_start(match_v: u64, group_idx: u32) -> u64";
        "@extern sa_regex_group_count(regex: u64) -> u64";
        "@extern sa_regex_free(regex: u64) -> i32!";
        "@extern sa_regex_match_free(match_v: u64) -> i32!";
        "@extern sa_regex_match_all(regex: u64, text: ptr, text_len: u64) -> u64";
        "@extern sa_regex_match_list_count(list: u64) -> u64";
        "@extern sa_regex_match_list_at(list: u64, index: u64) -> u64";
        "@extern sa_regex_match_list_free(list: u64) -> i32!";
        "@extern sa_regex_replace(regex: u64, text: ptr, text_len: u64, replacement: ptr, replacement_len: u64) -> u64";
        "@extern sa_regex_replace_all(regex: u64, text: ptr, text_len: u64, replacement: ptr, replacement_len: u64) -> u64";
        "@extern sa_regex_buffer_data(buffer: u64) -> ptr";
        "@extern sa_regex_buffer_len(buffer: u64) -> u64";
        "@extern sa_regex_buffer_free(buffer: u64) -> i32!";
        "@extern sa_regex_split(regex: u64, text: ptr, text_len: u64, limit: u64) -> u64";
        "@extern sa_regex_split_count(list: u64) -> u64";
        "@extern sa_regex_split_ptr(list: u64, index: u64) -> ptr";
        "@extern sa_regex_split_len(list: u64, index: u64) -> u64";
        "@extern sa_regex_split_free(list: u64) -> i32!" ] );
    ( "sa_std/thread.sai",
      [ "@extern pthread_spawn(entry: ptr, arg: ptr) -> i32";
        "@extern pthread_spawn_detached(entry: ptr, arg: ptr) -> i32";
        "@extern sa_pthread_join(handle: i32, out: ptr) -> i32";
        "@extern pthread_drop(handle: i32) -> void";
        "@extern sa_thread_current_id() -> u64";
        "@extern sa_thread_yield_now() -> i32";
        "@extern sa_thread_as_pthread_t(handle: i32, out_raw: &u64) -> i32";
        "@extern sa_thread_into_pthread_t(handle: i32, out_raw: &u64) -> i32";
        "@extern sa_thread_raw_pthread_join(raw: u64, out: ptr) -> i32" ] );
    ( "sa_std/testing/assert.sai",
      [ "@extern sa_assert_eq_i64(actual: i64, expected: i64, code: i32) -> void";
        "@extern sa_assert_eq_i64_at(actual: i64, expected: i64, code: i32, file: ptr, file_len: u64, line: u32, col: u32) -> void";
        "@extern sa_test_debug_i64(name: ptr, name_len: u64, value: i64) -> void";
        "@extern sa_test_fallible_i32_value(value: i32) -> i32!" ] ) ]

let expand_modelled_sai span path =
  match List.assoc_opt path modelled_sai with
  | None -> None
  | Some lines ->
      Some
        (List.filter_map (extern_decl_of_line span) lines
        |> distinct_spans span)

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
      | None -> (
          match expand_modelled_sai span path with
          | Some decls ->
              let key = "modelled:" ^ path in
              if Hashtbl.mem spliced key then []
              else begin
                Hashtbl.add spliced key ();
                decls
              end
          | None -> [ Import (path, span) ])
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
