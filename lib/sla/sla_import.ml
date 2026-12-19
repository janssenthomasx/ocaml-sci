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
   - Modelled [.sa] macro surfaces (unit 21 slice S3b) seed
     SLA [macro] declarations plus their externs (see
     [modelled_sa] below).  Any other [.sa] SA-language module
     or unresolved [sa_std] surface keeps its [Import]
     declaration: the lowering's resolved-surface list still
     governs those.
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
              else if
                String.length p > 11
                && String.sub p 0 5 = "&out_"
                && String.sub p (String.length p - 5) 5 = ": ptr"
              then
                (* SA out-slot convention (unit 21 S3b L3a/L3b1):
                   an [&out_*: ptr] extern parameter receives
                   the address of the caller's u64 slot and
                   writes the handle/pointer/length through it,
                   so it maps to an SLA [&u64] ref parameter;
                   SLA callers pass [&slot] and the write-back
                   lands the value.  Input [&name: ptr]
                   parameters (key/data/bytes) stay plain
                   pointers passed by value. *)
                Some
                  (String.sub p 1 (String.length p - 6) ^ ": &u64")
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
   Starts are allocated from a counter in a range disjoint from
   any source offset, reset per [expand_source]: per-expansion
   [span.start + i] ranges overlap across expansions at nearby
   import lines (unit 21 S3b: the ~70 json.sai externs seeded
   from one import line collided with the string.sai externs
   seeded from the next, surfacing as a duplicate
   [sa_str_is_ascii]).  Diagnostics still point at the import
   line through the span's line/col fields. *)
let seeded_span_counter = ref 0

let distinct_spans span decls =
  List.map
    (fun d ->
       match d with
       | Func f ->
           incr seeded_span_counter;
           let start = 1_000_000_000 + !seeded_span_counter in
           Func
             { f with
               fspan =
                 { span with
                   Sla_error.start = start; stop = start + 1 } }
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
        "@extern sa_test_fallible_i32_value(value: i32) -> i32!" ] );
    (* JSON surface (unit 21 slice S3b): signatures copied
       verbatim from the canonical sa_std/encoding/json.sai;
       handles are owned u64, text bytes and out-params are
       real ptrs. *)
    ( "sa_std/encoding/json.sai",
      [ "@extern sa_json_parse(&json_bytes: ptr, len: u64) -> u64";
        "@extern sa_json_kind(node: u64) -> u32";
        "@extern sa_json_object_get(node: u64, &key: ptr, key_len: u64, &out_handle: ptr) -> i32";
        "@extern sa_json_array_get(node: u64, index: u64, &out_handle: ptr) -> i32";
        "@extern sa_json_object_key_at(node: u64, index: u64, &out_ptr: ptr, &out_len: ptr) -> i32";
        "@extern sa_json_object_get_string(node: u64, &key: ptr, key_len: u64, &out_ptr: ptr, &out_len: ptr) -> i32";
        "@extern sa_json_object_get_bool(node: u64, &key: ptr, key_len: u64, &out_value: ptr) -> i32";
        "@extern sa_json_object_get_i64(node: u64, &key: ptr, key_len: u64, &out_value: ptr) -> i32";
        "@extern sa_json_object_get_f64(node: u64, &key: ptr, key_len: u64, &out_value: ptr) -> i32";
        "@extern sa_json_as_f64(node: u64, &out_value: ptr) -> i32";
        "@extern sa_json_as_i64(node: u64, &out_value: ptr) -> i32";
        "@extern sa_json_as_bool(node: u64, &out_value: ptr) -> i32";
        "@extern sa_json_object_set_string(node: u64, &key: ptr, key_len: u64, &data: ptr, len: u64) -> i32";
        "@extern sa_json_object_set_i64(node: u64, &key: ptr, key_len: u64, value: i64) -> i32";
        "@extern sa_json_object_set_f64(node: u64, &key: ptr, key_len: u64, value: f64) -> i32";
        "@extern sa_json_object_set_bool(node: u64, &key: ptr, key_len: u64, value: u8) -> i32";
        "@extern sa_json_object_set_null(node: u64, &key: ptr, key_len: u64) -> i32";
        "@extern sa_json_object_set_node(node: u64, &key: ptr, key_len: u64, child: u64) -> i32";
        "@extern sa_json_object_remove(node: u64, &key: ptr, key_len: u64) -> i32";
        "@extern sa_json_array_push_string(node: u64, &data: ptr, len: u64) -> i32";
        "@extern sa_json_array_push_i64(node: u64, value: i64) -> i32";
        "@extern sa_json_array_push_f64(node: u64, value: f64) -> i32";
        "@extern sa_json_array_push_bool(node: u64, value: u8) -> i32";
        "@extern sa_json_array_push_null(node: u64) -> i32";
        "@extern sa_json_array_push_node(node: u64, child: u64) -> i32";
        "@extern sa_json_string_ptr(node: u64) -> &ptr";
        "@extern sa_json_string_len(node: u64) -> u64";
        "@extern sa_json_value_count(node: u64, &out_count: ptr) -> i32";
        "@extern sa_json_free(^node: u64) -> i32!";
        "@extern sa_json_stringify(node: u64, &out_handle: ptr) -> i32";
        "@extern sa_json_buffer_data(buffer: u64) -> &ptr";
        "@extern sa_json_buffer_len(buffer: u64) -> u64";
        "@extern sa_json_buffer_free(^buffer: u64) -> i32!";
        "@extern sa_json_scanner_new(&out_handle: ptr) -> i32";
        "@extern sa_json_scanner_feed(scanner: u64, &input: ptr, len: u64) -> i32";
        "@extern sa_json_scanner_end_input(scanner: u64) -> i32";
        "@extern sa_json_scanner_next(scanner: u64, &out_token: ptr) -> i32";
        "@extern sa_json_scanner_free(^scanner: u64) -> i32";
        "@extern sa_json_stream_new(&json_bytes: ptr, len: u64) -> u64";
        "@extern sa_json_stream_next(stream: u64) -> u32";
        "@extern sa_json_stream_get_slice_ptr(stream: u64) -> &ptr";
        "@extern sa_json_stream_get_slice_len(stream: u64) -> u64";
        "@extern sa_json_stream_free(^stream: u64) -> i32!";
        "@extern sa_json_writer_new(whitespace: u32, emit_null_optional_fields: u8, emit_strings_as_arrays: u8, escape_unicode: u8, emit_nonportable_numbers_as_strings: u8, &out_handle: ptr) -> i32";
        "@extern sa_json_writer_begin_object(writer: u64) -> i32";
        "@extern sa_json_writer_end_object(writer: u64) -> i32";
        "@extern sa_json_writer_begin_array(writer: u64) -> i32";
        "@extern sa_json_writer_end_array(writer: u64) -> i32";
        "@extern sa_json_writer_object_field(writer: u64, &key: ptr, key_len: u64) -> i32";
        "@extern sa_json_writer_field_string(writer: u64, &key: ptr, key_len: u64, &data: ptr, len: u64) -> i32";
        "@extern sa_json_writer_field_bool(writer: u64, &key: ptr, key_len: u64, value: u8) -> i32";
        "@extern sa_json_writer_field_i64(writer: u64, &key: ptr, key_len: u64, value: i64) -> i32";
        "@extern sa_json_writer_field_f64(writer: u64, &key: ptr, key_len: u64, value: f64) -> i32";
        "@extern sa_json_writer_field_null(writer: u64, &key: ptr, key_len: u64) -> i32";
        "@extern sa_json_writer_field_node(writer: u64, &key: ptr, key_len: u64, node: u64) -> i32";
        "@extern sa_json_writer_write_bool(writer: u64, value: u8) -> i32";
        "@extern sa_json_writer_write_i64(writer: u64, value: i64) -> i32";
        "@extern sa_json_writer_write_f64(writer: u64, value: f64) -> i32";
        "@extern sa_json_writer_write_string(writer: u64, &data: ptr, len: u64) -> i32";
        "@extern sa_json_writer_write_null(writer: u64) -> i32";
        "@extern sa_json_writer_write_node(writer: u64, node: u64) -> i32";
        "@extern sa_json_writer_finish(writer: u64, &out_handle: ptr) -> i32";
        "@extern sa_json_writer_finish_buffer(writer: u64) -> u64";
        "@extern sa_json_writer_free(^writer: u64) -> i32" ] );
    (* String extern surface (unit 21 slice S3b): signatures
       copied verbatim from the canonical
       sa_std/string/string/string.sai (the sa_std/string.sai
       shim target). *)
    ( "sa_std/string.sai",
      [ "@extern sa_str_is_ascii(ptr: ptr, len: u64) -> i32";
        "@extern sa_str_eq_ignore_ascii_case(left: ptr, left_len: u64, right: ptr, right_len: u64) -> i32";
        "@extern sa_str_trim_ascii_start_index(ptr: ptr, len: u64) -> u64";
        "@extern sa_str_trim_ascii_end_len(ptr: ptr, len: u64) -> u64";
        "@extern sa_str_utf8_char_count(ptr: ptr, len: u64) -> u64";
        "@extern sa_str_utf8_validate(ptr: ptr, len: u64) -> i32";
        "@extern sa_str_utf8_char_at(ptr: ptr, len: u64, char_index: u64, out_codepoint: ptr) -> i32";
        "@extern sa_str_utf8_char_at_byte(ptr: ptr, len: u64, byte_index: u64, out_codepoint: ptr, out_len: ptr) -> i32";
        "@extern sa_str_utf8_lossy_next(ptr: ptr, len: u64, byte_index: u64, out_codepoint: ptr, out_len: ptr) -> i32";
        "@extern sa_str_utf8_char_range_at(ptr: ptr, len: u64, char_index: u64, out_start: ptr, out_len: ptr) -> i32";
        "@extern sa_string_concat(left: ptr, left_len: u64, right: ptr, right_len: u64) -> u64";
        "@extern sa_string_from_char_code(code: i32) -> u64";
        "@extern sa_string_index_of(hay_ptr: ptr, hay_len: u64, ndl_ptr: ptr, ndl_len: u64, from: u64) -> i32";
        "@extern sa_string_last_index_of(hay_ptr: ptr, hay_len: u64, ndl_ptr: ptr, ndl_len: u64, from: u64) -> i32";
        "@extern sa_string_starts_with(hay_ptr: ptr, hay_len: u64, ndl_ptr: ptr, ndl_len: u64) -> i32";
        "@extern sa_string_ends_with(hay_ptr: ptr, hay_len: u64, ndl_ptr: ptr, ndl_len: u64) -> i32";
        "@extern sa_string_to_lower_ascii(ptr: ptr, len: u64) -> u64";
        "@extern sa_string_to_upper_ascii(ptr: ptr, len: u64) -> u64";
        "@extern sa_parse_float(ptr: ptr, len: u64) -> f64";
        "@extern sa_string_repeat(ptr: ptr, len: u64, count: u64) -> u64";
        "@extern sa_string_pad_start(ptr: ptr, len: u64, target_len: u64, pad_ptr: ptr, pad_len: u64) -> u64";
        "@extern sa_string_pad_end(ptr: ptr, len: u64, target_len: u64, pad_ptr: ptr, pad_len: u64) -> u64";
        "@extern sa_string_replace(hay_ptr: ptr, hay_len: u64, ndl_ptr: ptr, ndl_len: u64, rep_ptr: ptr, rep_len: u64, all: u64) -> u64";
        "@extern sa_string_code_point_at(ptr: ptr, len: u64, idx: u64) -> i32";
        "@extern sa_string_from_code_point(code: i32) -> u64";
        "@extern sa_string_from_bytes(ptr: ptr, len: u64) -> u64" ] );
    (* Process surface (unit 21 slice S4b-1 G1): signatures mirror
       the generated [sla_std/wrap/process.sla] wrappers 1:1
       (a [&name: T] wrapper parameter is the extern's
       [name: &T] out-parameter); status returns stay plain
       [i32] as in the fmt/env surfaces. *)
    ( "sa_std/process.sai",
      [ "@extern sa_std_process_run(argv: ptr, argv_len: u64, out_handle: &u64) -> i32";
        "@extern sa_std_process_run_cwd(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn(argv: ptr, argv_len: u64, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_cwd(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_stream(argv: ptr, argv_len: u64, out_process: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_spawn_stream_cwd(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, out_process: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_spawn_bidi(argv: ptr, argv_len: u64, out_process: &u64, out_stdin: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_spawn_bidi_cwd(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, out_process: &u64, out_stdin: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_run_command_ext(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_command_ext(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_stream_command_ext(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, out_process: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_run_command_ext_pidfd(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, create_pidfd: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_command_ext_pidfd(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, create_pidfd: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_stream_command_ext_pidfd(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, create_pidfd: u32, out_process: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_run_command_ext_uid_gid(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, uid: u32, has_uid: u32, gid: u32, has_gid: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_command_ext_uid_gid(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, uid: u32, has_uid: u32, gid: u32, has_gid: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_stream_command_ext_uid_gid(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, uid: u32, has_uid: u32, gid: u32, has_gid: u32, out_process: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_run_command_ext_groups(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, groups: ptr, groups_len: u64, has_groups: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_command_ext_groups(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, groups: ptr, groups_len: u64, has_groups: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_stream_command_ext_groups(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, groups: ptr, groups_len: u64, has_groups: u32, out_process: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_run_command_ext_chroot(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, chroot: ptr, chroot_len: u64, has_chroot: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_command_ext_chroot(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, chroot: ptr, chroot_len: u64, has_chroot: u32, out_handle: &u64) -> i32";
        "@extern sa_std_process_spawn_stream_command_ext_chroot(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, chroot: ptr, chroot_len: u64, has_chroot: u32, out_process: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_exec_command_ext(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, has_cwd: u32, arg0: ptr, arg0_len: u64, has_arg0: u32, process_group: i32, has_process_group: u32, setsid: u32, uid: u32, has_uid: u32, gid: u32, has_gid: u32, groups: ptr, groups_len: u64, has_groups: u32, chroot: ptr, chroot_len: u64, has_chroot: u32) -> i32";
        "@extern sa_std_process_id() -> u32";
        "@extern sa_std_process_parent_id() -> u32";
        "@extern sa_std_process_user_id() -> u32";
        "@extern sa_std_process_group_id() -> u32";
        "@extern sa_std_process_abort() -> void";
        "@extern sa_std_process_child_id(handle: u64, out_pid: &u64) -> i32";
        "@extern sa_std_process_pidfd(handle: u64, out_pidfd: &u64) -> i32";
        "@extern sa_std_process_into_pidfd(handle: u64, out_pidfd: &u64) -> i32";
        "@extern sa_std_process_wait(handle: u64, out_code: &u64) -> i32";
        "@extern sa_std_process_wait_raw(handle: u64, out_raw: &u64) -> i32";
        "@extern sa_std_process_try_wait(handle: u64, out_ready: &u64, out_code: &u64) -> i32";
        "@extern sa_std_process_try_wait_raw(handle: u64, out_ready: &u64, out_raw: &u64) -> i32";
        "@extern sa_std_process_kill(handle: u64) -> i32";
        "@extern sa_std_process_send_signal(handle: u64, signal: i32) -> i32";
        "@extern sa_std_process_send_process_group_signal(handle: u64, signal: i32) -> i32";
        "@extern sa_std_process_kill_process_group(handle: u64) -> i32";
        "@extern sa_std_pidfd_kill(handle: u64) -> i32";
        "@extern sa_std_pidfd_send_signal(handle: u64, signal: i32) -> i32";
        "@extern sa_std_pidfd_wait(handle: u64, out_code: &u64) -> i32";
        "@extern sa_std_pidfd_wait_raw(handle: u64, out_raw: &u64) -> i32";
        "@extern sa_std_pidfd_try_wait(handle: u64, out_ready: &u64, out_code: &u64) -> i32";
        "@extern sa_std_pidfd_try_wait_raw(handle: u64, out_ready: &u64, out_raw: &u64) -> i32";
        "@extern sa_std_process_exit_status_code(raw: i32) -> u32";
        "@extern sa_std_process_exit_status_signal(raw: i32) -> i32";
        "@extern sa_std_process_exit_status_core_dumped(raw: i32) -> u8";
        "@extern sa_std_process_exit_status_stopped_signal(raw: i32) -> i32";
        "@extern sa_std_process_exit_status_continued(raw: i32) -> u8";
        "@extern sa_std_process_read_stdout(handle: u64, buf: &u8, cap: u64, out_read: &u64) -> i32";
        "@extern sa_std_process_read_stderr(handle: u64, buf: &u8, cap: u64, out_read: &u64) -> i32";
        "@extern sa_std_process_exec_capture(argv: ptr, argv_len: u64, out_code: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_exec_capture_cwd(argv: ptr, argv_len: u64, cwd: ptr, cwd_len: u64, out_code: &u64, out_stdout: &u64, out_stderr: &u64) -> i32";
        "@extern sa_std_process_close(handle: u64) -> i32" ] );
    (* Time surface (unit 21 slice S4b-1 G2): signatures mirror
       the generated [sla_std/wrap/time.sla] wrappers 1:1, same
       out-parameter and plain-[i32] status conventions as the
       process surface above. *)
    ( "sa_std/time.sai",
      [ "@extern sa_time_instant_ns() -> u64";
        "@extern sa_time_unix_s() -> i64";
        "@extern sa_time_unix_ms() -> i64";
        "@extern sa_time_unix_ns() -> i64";
        "@extern sa_time_utc_now(out: &u64) -> i32";
        "@extern sa_time_sleep_ns(ns: u64) -> i32";
        "@extern sa_time_sleep_ms(ms: u64) -> i32";
        "@extern sa_time_iso_from_unix_ms(ms: i64) -> u64";
        "@extern sa_time_parse_iso(iso: ptr, len: u64, out_ms: &u64) -> i32";
        "@extern sa_time_get_full_year(ms: i64) -> i64";
        "@extern sa_time_get_month(ms: i64) -> i64";
        "@extern sa_time_get_date(ms: i64) -> i64";
        "@extern sa_time_get_hours(ms: i64) -> i64";
        "@extern sa_time_get_minutes(ms: i64) -> i64";
        "@extern sa_time_get_seconds(ms: i64) -> i64";
        "@extern sa_time_get_milliseconds(ms: i64) -> i64";
        "@extern sa_time_get_day(ms: i64) -> i64";
        "@extern sa_time_set_field(ms: i64, field: u64, value: i64) -> i64";
        "@extern sa_time_format_utc(ms: i64, fmt: u64) -> u64" ] );
    (* Fs surface (unit 21 slice S4b-1 G3): signatures mirror
       the generated [sla_std/wrap/fs.sla] wrappers 1:1, same
       out-parameter and plain-[i32] status conventions as
       the process surface above; the [Fs*Buffer!] wrappers'
       [Ok(h)] handle payloads model as [u64!], the
       [&[u8]] view wrappers' data externs as [ptr], and
       direct fallible returns ([u64!]/[i32!]) carry over. *)
    ( "sa_std/fs.sai",
      [ "@extern sa_fs_file_open(path: ptr, path_len: u64, flags: u32) -> i32";
        "@extern sa_fs_file_create(path: ptr, path_len: u64) -> i32";
        "@extern sa_fs_file_close(file: u64) -> i32";
        "@extern sa_fs_file_read(file: u64, buf: &u8, cap: u64) -> i32";
        "@extern sa_fs_file_read_exact(file: u64, buf: ptr, len: u64) -> i32";
        "@extern sa_fs_file_write(file: u64, buf: ptr, len: u64) -> i32";
        "@extern sa_fs_file_write_all(file: u64, buf: ptr, len: u64) -> i32";
        "@extern sa_fs_file_flush(file: u64) -> i32";
        "@extern sa_fs_file_sync_data(file: u64) -> i32";
        "@extern sa_fs_file_sync(file: u64) -> i32";
        "@extern sa_fs_file_truncate(file: u64, new_size: u64) -> i32";
        "@extern sa_fs_file_seek(file: u64, whence: u32, offset: i64) -> i32";
        "@extern sa_std_fs_open_read(path: ptr, path_len: u64, out_handle: &u64) -> i32";
        "@extern sa_std_fs_open_write(path: ptr, path_len: u64, truncate: u32, out_handle: &u64) -> i32";
        "@extern sa_std_fs_open_options(path: ptr, path_len: u64, flags: u32, create_mode: u32, custom_flags: u32, out_handle: &u64) -> i32";
        "@extern sa_std_fs_open_create_excl(path: ptr, path_len: u64, out_handle: &u64) -> i32";
        "@extern sa_std_fs_file_from_raw_fd(fd: i32, out_handle: &u64) -> i32";
        "@extern sa_std_fs_file_read(file: u64, buf: &u8, cap: u64, out_read: &u64) -> i32";
        "@extern sa_std_fs_file_read_at(file: u64, buf: &u8, cap: u64, offset: u64, out_read: &u64) -> i32";
        "@extern sa_std_fs_file_read_exact_at(file: u64, buf: ptr, len: u64, offset: u64) -> i32";
        "@extern sa_std_fs_file_write(file: u64, buf: ptr, len: u64, out_written: &u64) -> i32";
        "@extern sa_std_fs_file_write_at(file: u64, buf: ptr, len: u64, offset: u64, out_written: &u64) -> i32";
        "@extern sa_std_fs_file_write_all_at(file: u64, buf: ptr, len: u64, offset: u64) -> i32";
        "@extern sa_std_fs_file_seek(file: u64, whence: u32, offset: i64, out_pos: &u64) -> i32";
        "@extern sa_std_fs_remove(path: ptr, path_len: u64) -> i32";
        "@extern sa_std_fs_exists(path: ptr, path_len: u64) -> i32";
        "@extern sa_std_fs_try_exists(path: ptr, path_len: u64, out_exists: &u64) -> i32";
        "@extern sa_std_fs_len(path: ptr, path_len: u64, out_len: &u64) -> i32";
        "@extern sa_std_fs_read_file(path: ptr, path_len: u64, max_bytes: u64, out_handle: &u64) -> i32";
        "@extern sa_std_fs_read_to_string(path: ptr, path_len: u64, max_bytes: u64, out_handle: &u64) -> i32";
        "@extern sa_std_fs_read_file_base64(path: ptr, path_len: u64, max_bytes: u64, out_handle: &u64) -> i32";
        "@extern sa_std_fs_read_dir_json(path: ptr, path_len: u64, max_entries: u64, out_handle: &u64) -> i32";
        "@extern sa_std_fs_read_dir_entries(path: ptr, path_len: u64, max_entries: u64, out_handle: &u64) -> i32";
        "@extern sa_std_fs_dir_entries_get(entries: u64, index: u64, out_entry: &u64) -> i32";
        "@extern sa_std_fs_metadata(path: ptr, path_len: u64, out_handle: &u64) -> i32";
        "@extern sa_std_fs_metadata_json(path: ptr, path_len: u64, out_handle: &u64) -> i32";
        "@extern sa_std_fs_metadata_free(metadata: u64) -> i32";
        "@extern sa_std_fs_canonicalize(path: ptr, path_len: u64, out_handle: &u64) -> i32";
        "@extern sa_std_close(handle: u64) -> i32";
        "@extern sa_fs_read_file(path: ptr, path_len: u64, max_bytes: u64) -> u64!";
        "@extern sa_fs_read_to_string(path: ptr, path_len: u64, max_bytes: u64) -> u64!";
        "@extern sa_fs_write_file(path: ptr, path_len: u64, buf: ptr, len: u64) -> i32";
        "@extern sa_fs_read_buffer_data(buffer: u64) -> ptr";
        "@extern sa_fs_read_buffer_len(buffer: u64) -> u64";
        "@extern sa_fs_read_buffer_free(^buffer: u64) -> i32";
        "@extern sa_fs_read_file_base64(path: ptr, path_len: u64, max_bytes: u64) -> u64!";
        "@extern sa_fs_write_file_base64(path: ptr, path_len: u64, data_base64: ptr, data_base64_len: u64) -> i32";
        "@extern sa_fs_read_dir_json(path: ptr, path_len: u64, max_entries: u64) -> u64!";
        "@extern sa_fs_dir_buffer_data(buffer: u64) -> ptr";
        "@extern sa_fs_dir_buffer_len(buffer: u64) -> u64";
        "@extern sa_fs_dir_buffer_free(^buffer: u64) -> i32";
        "@extern sa_fs_read_dir_entries(path: ptr, path_len: u64, max_entries: u64) -> u64!";
        "@extern sa_fs_dir_entries_len(entries: u64) -> u64";
        "@extern sa_fs_dir_entries_free(^entries: u64) -> i32";
        "@extern sa_fs_dir_entry_name_ptr(entry: u64) -> ptr";
        "@extern sa_fs_dir_entry_name_len(entry: u64) -> u64";
        "@extern sa_fs_dir_entry_file_name_ptr(entry: u64) -> ptr";
        "@extern sa_fs_dir_entry_file_name_len(entry: u64) -> u64";
        "@extern sa_fs_dir_entry_kind(entry: u64) -> u32";
        "@extern sa_fs_dir_entry_ino(entry: u64) -> u64";
        "@extern sa_fs_dir_entry_free(^entry: u64) -> i32";
        "@extern sa_fs_metadata(path: ptr, path_len: u64) -> u64!";
        "@extern sa_fs_metadata_json(path: ptr, path_len: u64) -> u64!";
        "@extern sa_fs_metadata_is_file(metadata: u64) -> u8";
        "@extern sa_fs_metadata_is_directory(metadata: u64) -> u8";
        "@extern sa_fs_metadata_is_symlink(metadata: u64) -> u8";
        "@extern sa_fs_metadata_is_block_device(metadata: u64) -> u8";
        "@extern sa_fs_metadata_is_char_device(metadata: u64) -> u8";
        "@extern sa_fs_metadata_is_fifo(metadata: u64) -> u8";
        "@extern sa_fs_metadata_is_socket(metadata: u64) -> u8";
        "@extern sa_fs_metadata_modified_ms(metadata: u64) -> i64";
        "@extern sa_fs_metadata_created_ms(metadata: u64) -> i64";
        "@extern sa_fs_metadata_accessed_ms(metadata: u64) -> i64";
        "@extern sa_fs_metadata_changed_ms(metadata: u64) -> i64";
        "@extern sa_fs_metadata_len(metadata: u64) -> u64";
        "@extern sa_fs_metadata_mode(metadata: u64) -> u32";
        "@extern sa_fs_metadata_uid(metadata: u64) -> u32";
        "@extern sa_fs_metadata_gid(metadata: u64) -> u32";
        "@extern sa_fs_metadata_ino(metadata: u64) -> u64";
        "@extern sa_fs_metadata_dev(metadata: u64) -> u64";
        "@extern sa_fs_metadata_nlink(metadata: u64) -> u64";
        "@extern sa_fs_metadata_rdev(metadata: u64) -> u64";
        "@extern sa_fs_metadata_blksize(metadata: u64) -> u64";
        "@extern sa_fs_metadata_blocks(metadata: u64) -> u64";
        "@extern sa_fs_metadata_st_dev(metadata: u64) -> u64";
        "@extern sa_fs_metadata_st_ino(metadata: u64) -> u64";
        "@extern sa_fs_metadata_st_mode(metadata: u64) -> u32";
        "@extern sa_fs_metadata_st_nlink(metadata: u64) -> u64";
        "@extern sa_fs_metadata_st_uid(metadata: u64) -> u32";
        "@extern sa_fs_metadata_st_gid(metadata: u64) -> u32";
        "@extern sa_fs_metadata_st_rdev(metadata: u64) -> u64";
        "@extern sa_fs_metadata_st_size(metadata: u64) -> u64";
        "@extern sa_fs_metadata_st_atime(metadata: u64) -> i64";
        "@extern sa_fs_metadata_st_atime_nsec(metadata: u64) -> i64";
        "@extern sa_fs_metadata_st_mtime(metadata: u64) -> i64";
        "@extern sa_fs_metadata_st_mtime_nsec(metadata: u64) -> i64";
        "@extern sa_fs_metadata_st_ctime(metadata: u64) -> i64";
        "@extern sa_fs_metadata_st_ctime_nsec(metadata: u64) -> i64";
        "@extern sa_fs_metadata_st_blksize(metadata: u64) -> u64";
        "@extern sa_fs_metadata_st_blocks(metadata: u64) -> u64";
        "@extern sa_fs_metadata_free(metadata: u64) -> i32!";
        "@extern sa_fs_remove_file(path: ptr, path_len: u64) -> i32";
        "@extern sa_fs_rename(from_path: ptr, from_len: u64, to_path: ptr, to_len: u64) -> i32";
        "@extern sa_fs_make_dir(path: ptr, path_len: u64) -> i32";
        "@extern sa_fs_make_dir_mode(path: ptr, path_len: u64, mode: u32) -> i32";
        "@extern sa_fs_create_dir(path: ptr, path_len: u64) -> i32";
        "@extern sa_fs_create_dir_mode(path: ptr, path_len: u64, mode: u32) -> i32";
        "@extern sa_fs_mkdir_p(path: ptr, path_len: u64) -> i32";
        "@extern sa_fs_remove_dir(path: ptr, path_len: u64) -> i32";
        "@extern sa_fs_remove_dir_all(path: ptr, path_len: u64) -> i32";
        "@extern sa_fs_remove_path(path: ptr, path_len: u64) -> i32";
        "@extern sa_fs_copy_file(from_path: ptr, from_len: u64, to_path: ptr, to_len: u64) -> i32";
        "@extern sa_fs_set_permissions(path: ptr, path_len: u64, mode: u32) -> i32";
        "@extern sa_fs_set_times_ms(path: ptr, path_len: u64, accessed_ms: i64, modified_ms: i64) -> i32";
        "@extern sa_fs_hard_link(from_path: ptr, from_len: u64, to_path: ptr, to_len: u64) -> i32";
        "@extern sa_fs_symlink(target_path: ptr, target_len: u64, link_path: ptr, link_len: u64) -> i32";
        "@extern sa_fs_chown(path: ptr, path_len: u64, uid: u32, gid: u32, has_uid: u32, has_gid: u32) -> i32";
        "@extern sa_fs_lchown(path: ptr, path_len: u64, uid: u32, gid: u32, has_uid: u32, has_gid: u32) -> i32";
        "@extern sa_fs_fchown(file: u64, uid: u32, gid: u32, has_uid: u32, has_gid: u32) -> i32";
        "@extern sa_fs_chroot(path: ptr, path_len: u64) -> i32";
        "@extern sa_fs_mkfifo(path: ptr, path_len: u64, mode: u32) -> i32";
        "@extern sa_std_fs_read_link(path: ptr, path_len: u64, out_handle: &u64) -> i32";
        "@extern sa_fs_watch_create(out_handle: &u64) -> i32";
        "@extern sa_fs_watch_add(handle: u64, path: ptr, path_len: u64, mask: u32, out_wd: &u64) -> i32";
        "@extern sa_fs_watch_remove(handle: u64, wd: i32) -> i32";
        "@extern sa_fs_watch_poll(handle: u64, timeout_ms: i32, out_pending: &u64) -> i32";
        "@extern sa_fs_watch_next(handle: u64, out_ready: &u64, out_wd: &u64, out_mask: &u64, out_cookie: &u64, name: &u64, name_cap: u64, out_name_len: &u64) -> i32";
        "@extern sa_fs_watch_close(^handle: u64) -> i32" ] );
    (* Term surface (unit 21 slice S4b-1 G4): signatures mirror
       the generated [sla_std/wrap/term.sla] wrappers 1:1, same
       out-parameter ([&name: T] wrapper parameter = extern
       [name: &T], [&buf: u8] = [buf: &u8], [^handle] kept
       verbatim) and plain-[i32] status conventions as the
       process surface above. *)
    ( "sa_std/term.sai",
      [ "@extern sa_term_raw_enter(handle: u64, out_session: &u64) -> i32";
        "@extern sa_term_raw_leave(session: u64) -> i32";
        "@extern sa_term_winsize(handle: u64, out_size: &u64) -> i32";
        "@extern sa_term_epoll_create(flags: u32, out_handle: &u64) -> i32";
        "@extern sa_term_epoll_ctl(epoll: u64, op: u32, target: u64, events: u32, data: u64) -> i32";
        "@extern sa_term_epoll_wait(epoll: u64, events: &u64, max_events: u64, timeout_ms: i32, out_count: &u64) -> i32";
        "@extern sa_term_epoll_close(epoll: u64) -> i32";
        "@extern sa_pty_spawn(file: ptr, file_len: u64, argv: ptr, argv_len: u64, cols: u16, rows: u16, out_handle: &u64) -> i32";
        "@extern sa_pty_read(handle: u64, buf: &u8, cap: u64, out_read: &u64) -> i32";
        "@extern sa_pty_write(handle: u64, buf: ptr, len: u64, out_written: &u64) -> i32";
        "@extern sa_pty_poll(handle: u64, timeout_ms: i32, out_events: &u64) -> i32";
        "@extern sa_pty_resize(handle: u64, cols: u16, rows: u16) -> i32";
        "@extern sa_pty_winsize(handle: u64, out_cols: &u64, out_rows: &u64) -> i32";
        "@extern sa_pty_pid(handle: u64, out_pid: &u64) -> i32";
        "@extern sa_pty_kill(handle: u64, sig: u32) -> i32";
        "@extern sa_pty_try_wait(handle: u64, out_done: &u64, out_status: &u64) -> i32";
        "@extern sa_pty_close(^handle: u64) -> i32" ] ) ]

(* Import-path aliases onto modelled [.sai] surfaces (unit 21
   slice S4a): the corpus reaches the string extern surface
   through the canonical long path
   [sa_std/string/string/string.sai] (via [sla_std/str.sla]),
   while the modelled entry is keyed by the shim path
   [sa_std/string.sai].  Canonicalizing before lookup and
   before the spliced-key dedup keeps a file that imports
   both spellings (directly, or through the modelled
   [string.sa] sai-dep) from splicing the externs twice. *)
let canonical_modelled_sai_path path =
  match path with
  | "sa_std/string/string/string.sai" -> "sa_std/string.sai"
  | "sa_std/io/io.sai" -> "sa_std/io.sai"
  | "sa_std/fmt/fmt.sai" -> "sa_std/fmt.sai"
  | _ -> path

let expand_modelled_sai span path =
  match List.assoc_opt (canonical_modelled_sai_path path) modelled_sai with
  | None -> None
  | Some lines ->
      Some
        (List.filter_map (extern_decl_of_line span) lines
        |> distinct_spans span)

(* Modelled [.sa] macro surfaces (unit 21 slice S3b).  The SA
   stdlib and the corpus import fixtures define [MACRO]s whose
   bodies are SA instruction sequences; like the modelled
   [.sai] surfaces above, the macros the corpus actually calls
   are seeded here as SLA [macro] declarations with typed
   leading outputs, so the S3a expansion machinery (place
   substitution for assigned outputs, nested macro calls for
   EXPAND, the J-4 expression form) gives them the referee's
   imported-macro semantics.  Each entry mirrors its SA body
   1:1: a [call @fn(&%x, %y)] becomes [fn(x, y)] (the extern
   seed already mapped the borrow marker to a plain ptr), the
   [stack_alloc] out-slot idiom becomes a [&slot] local, a
   [ptr_add]/[load]/[store] triple becomes the PTR_BYTE_AT /
   PTR_BYTE_PUT / PTR_READ_U64 / PTR_WRITE_U64 builtins, and
   [!temp] releases are the block-exit retire the lowering
   already performs.  Only modelled paths resolve; any other
   [.sa] import keeps its [Import] declaration and the
   lowering's loud unresolved-import reject. *)
type modelled_sa_entry = {
  sa_externs : string list;
  sa_sai_deps : string list;
  sa_sa_deps : string list;
  sa_macros : string list;
}

let sa_entry ?(externs = []) ?(sai_deps = []) ?(sa_deps = []) macros =
  { sa_externs = externs; sa_sai_deps = sai_deps; sa_sa_deps = sa_deps;
    sa_macros = macros }

let modelled_sa : (string * modelled_sa_entry) list =
  [ ( "sa_std/fs.sa",
      (* The macro bodies call the [fs.sai] externs; depend on
         that surface instead of redeclaring them, so a unit
         importing both [fs.sa] and [fs.sai] sees each extern
         once (unit 21 S4b-1 G3). *)
      sa_entry ~sai_deps:[ "sa_std/fs.sai" ]
        [ "macro FS_EXISTS(out_flag: i32, path, path_len) { \
             let __fs_exists_status = sa_std_fs_exists(path, path_len); \
             if __fs_exists_status == 0 { out_flag = 1; } else { out_flag = 0; }; }";
          "macro FS_READ_TO_STRING(out_status: i32, out_buffer: u64, path, path_len, max_bytes) { \
             let __fs_read_handle: u64 = 0; \
             out_status = sa_std_fs_read_to_string(path, path_len, max_bytes, &__fs_read_handle); \
             out_buffer = __fs_read_handle; }";
          "macro FS_READ_BUFFER_DATA(out_ptr: ptr, buffer) { \
             out_ptr = sa_fs_read_buffer_data(buffer); }";
          "macro FS_READ_BUFFER_LEN(out_len: u64, buffer) { \
             out_len = sa_fs_read_buffer_len(buffer); }";
          "macro FS_READ_BUFFER_FREE(out_status: i32, buffer) { \
             out_status = sa_fs_read_buffer_free(buffer); }" ] );
    ( "sa_std/encoding/json.sa",
      sa_entry ~sai_deps:[ "sa_std/encoding/json.sai" ]
        [ "macro JSON_PARSE(out_root: u64, bytes, len) { \
             out_root = sa_json_parse(bytes, len); }";
          (* The macro surface is signed: corpus code compares
             [JSON_KIND(x) < 0] as an error-sentinel check, which
             the referee accepts (its checker never sees an
             unsigned operand here), while the sai extern stays
             u32 and the same-width assignment reinterprets the
             bits (unit 21 slice S3b L3b3). *)
          "macro JSON_KIND(out_kind: i32, node) { \
             out_kind = sa_json_kind(node); }" ] );
    ( "sa_std/num.sa",
      sa_entry
        [ "macro NUM_U64_CHECKED_ADD(out_ok: u64, out_value: u64, lhs, rhs) { \
             let __num_add_sum = lhs + rhs; \
             if __num_add_sum < lhs { out_value = 0; out_ok = 0; } \
             else { out_value = __num_add_sum; out_ok = 1; }; }" ] );
    (* Process macro surface (unit 21 slice S4b-1 G1b): the SA
       body stores the {pointer, length} pair of one argv entry
       into the flattened u64 slot array at [index * 2] /
       [index * 2 + 1] (SaProcessArgv_data layout, per the D3
       regression test's direct-form expectation).  No canonical
       [.sa] is on disk; the call site passes [&a.slots], and the
       expansion's place substitution hands the body the array
       place itself (a raw-ptr form rejects with "expected a
       raw ptr, got [u64; 40]", probe r1; a direct indexed
       store rejects the ptr value where u64 is expected, probe
       r2; PTR_WRITE_U64's coercion rejects it too, r3), so
       the body stores through indexed places with the SLA
       [as u64] ptr reinterpret the term corpus uses for the
       same slot shape. *)
    ( "sa_std/process.sa",
      sa_entry
        [ "macro PROCESS_ARGV_SET_PTR(argv, index, p, n) { \
             argv[index * 2] = p as u64; \
             argv[index * 2 + 1] = n; }" ] ) ]

(* Corpus import fixtures, matched by path suffix (the corpus
   writes both [import_fixtures/...] and
   [tests/import_fixtures/...] spellings). *)
let modelled_sa_suffixes : (string * modelled_sa_entry) list =
  [ ( "imported_assigned_output_macros.sa",
      sa_entry
        [ "macro SLA_IMPORTED_ASSIGNED_PTR_NEW(out_p: ptr, v) { \
             out_p = RAW_ALLOC(8); PTR_WRITE_U64(out_p, v); }";
          "macro SLA_IMPORTED_ASSIGNED_PTR_GET(out_v: u64, p) { \
             out_v = PTR_READ_U64(p); }";
          "macro SLA_IMPORTED_ASSIGNED_U64_STEP(out_db: u64, v) { \
             let __step_t = v + 7; out_db = __step_t; }";
          "macro SLA_IMPORTED_ASSIGNED_U64_PAIR(out_status: u64, out_db: u64, v) { \
             out_db = 0; SLA_IMPORTED_ASSIGNED_U64_STEP(out_db, v); \
             out_status = 0; }" ] );
    ( "imported_borrow_helpers.sa",
      sa_entry
        [ "macro SLA_IMPORTED_READ_I64(out: i64, value) { \
             out = imported_macro_read_i64(&value); }";
          "macro SLA_IMPORTED_WRITE_29_I64(out: i64, value) { \
             value = 29; out = 29; }";
          "macro SLA_IMPORTED_READ_PAIR_SUM(out: i64, value) { \
             out = imported_macro_read_pair_sum(&value); }";
          "macro SLA_IMPORTED_WRITE_PAIR_LEFT(out: i64, value) { \
             out = imported_macro_write_pair_left(&value); }" ] );
    ( "pkgjson/ptr_helpers.sa",
      sa_entry
        [ "macro SLA_BYTE_AT(out_byte: u8, base, offset) { \
             out_byte = PTR_BYTE_AT(base, offset); }";
          "macro SLA_PTR_ADD(out_ptr: ptr, base, offset) { \
             out_ptr = PTR_BYTE_ADD(base, offset); }";
          "macro SLA_BUF_ALLOC(out_ptr: ptr, size) { \
             out_ptr = RAW_ALLOC(size); }";
          "macro SLA_BYTE_PUT(base, offset, value) { \
             PTR_BYTE_PUT(base, offset, value); }" ] );
    ( "pkgjson/fs_helpers.sa",
      sa_entry ~sa_deps:[ "sa_std/fs.sa" ]
        [ "macro SLA_FS_EXISTS(out_exists: i32, path, path_len) { \
             FS_EXISTS(out_exists, path, path_len); }";
          "macro SLA_FS_READ_TO_STRING(out_buffer: u64, path, path_len, max_bytes) { \
             let __sla_fs_read_status: i32 = 0; \
             FS_READ_TO_STRING(__sla_fs_read_status, out_buffer, path, path_len, max_bytes); }";
          "macro SLA_FS_BUFFER_DATA(out_ptr: ptr, buffer) { \
             FS_READ_BUFFER_DATA(out_ptr, buffer); }";
          "macro SLA_FS_BUFFER_LEN(out_len: u64, buffer) { \
             FS_READ_BUFFER_LEN(out_len, buffer); }" ] );
    ( "pkgjson/json_helpers.sa",
      sa_entry
        ~sai_deps:[ "sa_std/encoding/json.sai"; "sa_std/string.sai" ]
        [ "macro SLA_JSON_OBJECT_GET(out_node: u64, node, key, key_len) { \
             let __sla_jog_slot: u64 = 0; \
             let __sla_jog_tmp = sa_json_object_get(node, key, key_len, &__sla_jog_slot); \
             out_node = __sla_jog_slot; }";
          "macro SLA_JSON_STRING_PTR(out_ptr: ptr, node) { \
             out_ptr = sa_json_string_ptr(node); }";
          "macro SLA_JSON_STRING_LEN(out_len: u64, node) { \
             out_len = sa_json_string_len(node); }" ] ) ]

let lookup_modelled_sa path =
  match List.assoc_opt path modelled_sa with
  | Some entry -> Some (path, entry)
  | None ->
      List.find_map
        (fun (suffix, entry) ->
           if path = suffix || has_suffix path ("/" ^ suffix) then
             Some (suffix, entry)
           else None)
        modelled_sa_suffixes

(* Parse an entry's macro sources as one program.  A space
   prefix of [span.start] bytes shifts every synthetic span
   to the import point, so diagnostics from a macro body
   point at the import line rather than at offset zero of a
   synthetic file. *)
let parse_modelled_macros span sources =
  let src =
    String.make span.Sla_error.start ' '
    ^ String.concat "\n" sources
  in
  match (try Some (Sla_parser.parse_source src)
         with Sla_error.Error _ -> None) with
  | Some { decls } -> decls
  | None -> []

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
  seeded_span_counter := 0;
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
  (* Modelled [.sa] expansion (unit 21 slice S3b): deps first
     (each modelled surface merged once under its own dedup
     key), then the entry's externs and macros.  All seeded
     [Func] decls share the import span, so they are
     re-distincted as one list for the monomorphization
     [fspan.start] keys. *)
  let rec expand_modelled_sa ~span key entry =
    let skey = "modelled-sa:" ^ key in
    if Hashtbl.mem spliced skey then []
    else begin
      Hashtbl.add spliced skey ();
      let sai_funcs =
        List.concat_map
          (fun p ->
             match expand_modelled_sai span p with
             | Some decls ->
                 let k = "modelled:" ^ p in
                 if Hashtbl.mem spliced k then []
                 else begin
                   Hashtbl.add spliced k ();
                   decls
                 end
             | None -> [])
          entry.sa_sai_deps
      in
      let sa_decls =
        List.concat_map
          (fun p ->
             match lookup_modelled_sa p with
             | Some (k2, e2) -> expand_modelled_sa ~span k2 e2
             | None -> [])
          entry.sa_sa_deps
      in
      let extern_funcs =
        List.filter_map (extern_decl_of_line span) entry.sa_externs
      in
      distinct_spans span (sai_funcs @ extern_funcs)
      @ sa_decls @ parse_modelled_macros span entry.sa_macros
    end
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
              let key = "modelled:" ^ canonical_modelled_sai_path path in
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
    else if has_suffix path ".sa" then begin
      match lookup_modelled_sa path with
      | Some (key, entry) -> expand_modelled_sa ~span key entry
      | None -> [ Import (path, span) ]
    end
    else [ Import (path, span) ]
  in
  let root = Sla_parser.parse_source ~seed src in
  { decls = expand_decls ~dir ~is_root:true root.decls }
