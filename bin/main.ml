(* [sa] command line driver for ocaml-sci.

   Supported surface (host-native commands over .sa text; see
   docs/MIGRATION.md for the full sci command inventory and what is
   deliberately not ported yet):

     sa check <file.sa> [--emit-sab <path>]   flatten + verify only
     sa run <file.sa> [args...] [--gas N]     interpret via the in-process VM
     sa build-asm <file.sa> [-o out.s] [--link=static|dynamic] [--object|--runtime]
     x86-64 GNU as output (dynamic: opt-in libc entry + dlopen;
     --object/--runtime: separate compilation, docs/OBJECT_MODE.md)
     sa build-js <file.sa> [-o out.mjs] [--format esm|cjs]
     sa build-ll <file.sa> [-o out.ll]        LLVM IR text (scalar subset)
     sa build-wasm <file.sa> [-o out.wasm]    WebAssembly binary (subset)
     sa build-c <file.sa>                     deferred (sci emit_c port)
     sa layout --name N --fields a:u32,b:f64 [--format text|json] [--target 64]
     sa explain <trap-code-or-name>
     sa test <file.sa> [--list] [--filter sub]
     sa sab-disasm <file.sab>                 deferred (SAB phase 3)
     sa version | --version | help / --help

   Global flag: --json (structured TrapReport JSON on stderr). *)

let version_string = "ocaml-sci 0.1.0"

let usage =
  "usage: sa <command> [options]\n\
  \n\
  commands:\n\
  \  check <file.sa> [--emit-sab <path>]      flatten + verify (.sa)\n\
  \  run <file.sa> [args...] [--gas N]        interpret the program\n\
  \  build-asm <file.sa>... [-o out.s] [--link=static|dynamic] [--object|--runtime]\n\
  \        [--emit-obj]  with --object: write .o directly (fallback to as)\n\
  \        [--jobs N] [--cache-dir DIR] [--out-dir DIR]  batch parallel + cache\n\
  \                                           x86-64 GNU assembler output\n\
  \  build-js <file.sa> [-o out.mjs] [--format esm|cjs]\n\
  \  build-ll <file.sa> [-o out.ll]           LLVM IR text\n\
  \  build-wasm <file.sa> [-o out.wasm]       WebAssembly binary\n\
  \  build-c <file.sa> [-o out.c]             deferred\n\
  \  test <file.sa> [--list] [--filter SUB]   run @test functions\n\
  \  layout --name N --fields a:u32,b:f64     struct layout as #def dict\n\
  \  explain <code-or-name>                    explain a trap code\n\
  \  sab-disasm <file.sab>                     deferred (SAB phase 3)\n\
  \  version | help\n\
  \n\
  global: --json  (structured diagnostics)\n\
  \        --fn-size-warn N   warn above N instructions/function (default 2000)\n\
  \        --fn-size-error N  reject above N instructions/function (default 5000)\n\
  \        --timing           per-stage wall-clock on stderr (build-asm/check)\n"

let json_mode = ref false

(* --timing: per-stage wall-clock on stderr for build-asm/check
   (load_parse / verify / emit_asm / write).  Implies SA_PROFILE so
   the flattener/referee/emit sub-segments print too.  komodo relay
   64049: compile-stage timing stats for ococ. *)
let timing_mode = ref false

let timing_now () = if !timing_mode then Unix.gettimeofday () else 0.0

let print_trap r =
  if !json_mode then
    Printf.eprintf "%s\n%!" (Trap.trap_json r)
  else
    Printf.eprintf "error[%s]: %s\n%!" (Trap.name r.Trap.trap) r.Trap.message;
  if not !json_mode then
    (match r.Trap.register with
     | Some reg -> Printf.eprintf "  register: %s\n%!" reg
     | None -> ());
  if not !json_mode then
    (match r.Trap.hint with
     | Some h -> Printf.eprintf "  hint: %s\n%!" h
     | None -> ());
  ()

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_file path =
  let ic =
    try open_in_bin path with
    | Sys_error msg ->
        Printf.eprintf "error: cannot open '%s': %s\n%!" path msg;
        exit 1
  in
  let s =
    try Util.read_channel_capped ic path with
    | Sys_error msg ->
        (try close_in ic with _ -> ());
        Printf.eprintf "error: %s\n%!" msg;
        exit 1
  in
  close_in ic;
  s

(* Degradable read for our own build artifacts (cache entries and the
   just-written output being stored into the cache).  Unlike
   read_file this applies no source cap -- SA_MAX_SOURCE_BYTES guards
   compiler inputs, and generated .s/.o routinely exceeds it (sweep.s
   crossed 64 MiB after inline widening) -- and never exits: any
   failure is None, so callers treat it as a cache miss / skip the
   store and keep compiling.  read_file's exit 1 cannot be caught by
   a surrounding try, which is exactly how the sweep gate died. *)
let read_artifact_opt path =
  try
    let ic = open_in_bin path in
    (try
       let s = really_input_string ic (in_channel_length ic) in
       close_in ic;
       Some s
     with e ->
       (try close_in ic with _ -> ());
       raise e)
  with _ -> None

let load_and_verify path =
  let m = Compile.load_path path in
  let gas = Compile.verify m in
  (m, gas)

let replace_extension path ext =
  let n = String.length path in
  if n > 3 && String.sub path (n - 3) 3 = ".sa" then
    String.sub path 0 (n - 3) ^ ext
  else path ^ ext

let split_options args =
  (* returns (opts assoc, positionals) recognising -o/--out, --format,
     --name, --fields, --target, --filter, --emit-sab, --gas *)
  let value_opts = ref [] in
  let flags = ref [] in
  let pos = ref [] in
  let rec go = function
    | [] -> ()
    | "--" :: rest ->
        List.iter (fun x -> pos := x :: !pos) rest
    | "-o" :: v :: rest ->
        value_opts := ("o", v) :: !value_opts; go rest
    | "--out" :: v :: rest ->
        value_opts := ("o", v) :: !value_opts; go rest
    | "--format" :: v :: rest ->
        value_opts := ("format", v) :: !value_opts; go rest
    | "--name" :: v :: rest ->
        value_opts := ("name", v) :: !value_opts; go rest
    | "--fields" :: v :: rest ->
        value_opts := ("fields", v) :: !value_opts; go rest
    | "--target" :: v :: rest ->
        value_opts := ("target", v) :: !value_opts; go rest
    | "--filter" :: v :: rest ->
        value_opts := ("filter", v) :: !value_opts; go rest
    | "--emit-sab" :: v :: rest ->
        value_opts := ("emit-sab", v) :: !value_opts; go rest
    | "--gas" :: v :: rest ->
        value_opts := ("gas", v) :: !value_opts; go rest
    | "--link" :: v :: rest ->
        value_opts := ("link", v) :: !value_opts; go rest
    | "--jobs" :: v :: rest ->
        value_opts := ("jobs", v) :: !value_opts; go rest
    | x :: rest when String.length x > 7 && String.sub x 0 7 = "--jobs=" ->
        value_opts := ("jobs", String.sub x 7 (String.length x - 7)) :: !value_opts;
        go rest
    | "--cache-dir" :: v :: rest ->
        value_opts := ("cache-dir", v) :: !value_opts; go rest
    | x :: rest when String.length x > 12 && String.sub x 0 12 = "--cache-dir=" ->
        value_opts := ("cache-dir", String.sub x 12 (String.length x - 12)) :: !value_opts;
        go rest
    | "--out-dir" :: v :: rest ->
        value_opts := ("out-dir", v) :: !value_opts; go rest
    | x :: rest when String.length x > 7 && String.sub x 0 7 = "--link=" ->
        value_opts := ("link", String.sub x 7 (String.length x - 7)) :: !value_opts;
        go rest
    | "--object" :: rest -> flags := "object" :: !flags; go rest
    | "--emit-obj" :: rest -> flags := "emit-obj" :: !flags; go rest
    | "--runtime" :: rest -> flags := "runtime" :: !flags; go rest
    | "--list" :: rest -> flags := "list" :: !flags; go rest
    | "--dump-ir" :: rest -> flags := "dump-ir" :: !flags; go rest
    | x :: rest -> pos := x :: !pos; go rest
  in
  go args;
  (!value_opts, !flags, List.rev !pos)

let opt_value opts key =
  let rec go = function [] -> None | (k, v) :: r -> if k = key then Some v else go r in
  go opts

let file_arg pos cmd =
  match pos with
  | [] ->
      Printf.eprintf "error: %s requires a file argument\n%!" cmd;
      Printf.eprintf "%s%!" usage;
      exit 2
  | f :: _ -> f

let do_check opts flags pos =
  let path = file_arg pos "check" in
  let tt0 = timing_now () in
  let m = Compile.load_path path in
  let tt1 = timing_now () in
  if List.mem "dump-ir" flags then
    Array.iteri
      (fun i inst ->
         Printf.printf "%d: %s [%s]\n%!" i inst.Syntax.raw_text inst.Syntax.origin_file)
      m.Syntax.insts;
  let gas = Compile.verify m in
  let tt2 = timing_now () in
  if !timing_mode then
    Printf.eprintf
      "[timing] check load_parse=%.3fs verify=%.3fs total=%.3fs insts=%d funcs=%d\n%!"
      (tt1 -. tt0) (tt2 -. tt1) (tt2 -. tt0)
      (Array.length m.Syntax.insts) (List.length m.Syntax.sigs);
  (match opt_value opts "emit-sab" with
   | Some out -> ignore (Sab.encode m); ignore out
   | None -> ());
  if !json_mode then
    Printf.printf
      "{\"file\":\"%s\",\"ok\":true,\"instructions\":%d,\"gas\":%d,\"trap\":null}\n%!"
      (Trap.json_escape path) (Array.length m.Syntax.insts) gas
  else
    Printf.printf "%s: OK (%d instructions, gas %d)\n%!" path
      (Array.length m.Syntax.insts) gas;
  0

let do_run opts pos =
  let path = file_arg pos "run" in
  let prog_args = match pos with _ :: r -> r | [] -> [] in
  let gas_limit =
    match opt_value opts "gas" with
    | Some n -> Some (int_of_string n)
    | None -> None
  in
  let m = Compile.load_path path in
  ignore (Compile.verify m);
  let stdout_cb s = print_string s; flush stdout in
  let stderr_cb s = output_string stderr s; flush stderr in
  Interp.run_module m ~argv:(path :: prog_args) ~gas_limit ~stdout:stdout_cb
    ~stderr:stderr_cb

(* Direct .o (U3): --emit-obj with --object writes the ELF object
   straight from Obj_encode; any parse/encode fallback writes a
   temp .s and shells out to as, and that unit is not cacheable
   (the external assembler's version is not in the cache key).
   The flag itself rides in the flags string of the cache tag. *)
let emit_obj flags = List.mem "emit-obj" flags

let out_extension flags = if emit_obj flags then ".o" else ".s"

let assemble_fallback src out why =
  Printf.eprintf "[emit-obj] fallback to as for %s: %s\n%!" out why;
  let (tmp, oc) = Filename.open_temp_file "sa_obj_" ".s" in
  output_string oc src;
  close_out oc;
  let code =
    try
      match Unix.fork () with
      | 0 ->
          (try Unix.execvp "as" [| "as"; "-o"; out; tmp |]
           with _ -> Unix._exit 127)
      | pid ->
          (match Unix.waitpid [] pid with
           | (_, Unix.WEXITED n) -> n
           | _ -> 1)
    with _ -> 1
  in
  (try Sys.remove tmp with _ -> ());
  code

let do_build_asm_one ?contents ?root_lines opts flags path =
  let tt0 = timing_now () in
  let m = Compile.load_path ?contents ?root_lines path in
  let tt1 = timing_now () in
  let _gas = Compile.verify m in
  let tt2 = timing_now () in
  let out =
    match (opt_value opts "o", opt_value opts "out-dir") with
    | Some o, _ -> o
    | None, Some dir ->
        Filename.concat dir
          (Filename.basename (replace_extension path (out_extension flags)))
    | None, None -> replace_extension path (out_extension flags)
  in
  let link =
    match opt_value opts "link" with
    | None | Some "static" -> Emit_asm.Static
    | Some "dynamic" -> Emit_asm.Dynamic
    | Some other ->
        Printf.eprintf "error: unknown --link '%s' (static|dynamic)\n%!" other;
        exit 2
  in
  let mode =
    match (List.mem "object" flags, List.mem "runtime" flags) with
    | (true, true) ->
        Printf.eprintf "error: --object and --runtime are exclusive\n%!";
        exit 2
    | (true, false) -> Emit_asm.Object
    | (false, true) -> Emit_asm.Runtime
    | (false, false) -> Emit_asm.Whole
  in
  let src = Emit_asm.emit_asm ~link ~mode m in
  (* Direct .o U1 (docs/OBJECT_MODE.md): SA_OBJ_STATS=1 parses the
     object-mode .s into the Obj_parse ADT and reports shape
     coverage / whole-unit fallback on stderr.  Observation only:
     the .s is still written, no cache-key or output change. *)
  (match Sys.getenv_opt "SA_OBJ_STATS" with
   | Some ("1" | "true") when mode = Emit_asm.Object ->
       (match Obj_parse.shape_stats src with
        | Ok st ->
            let shapes =
              Hashtbl.fold (fun k v acc -> (k, v) :: acc) st.Obj_parse.st_shapes []
              |> List.sort (fun (_, a) (_, b) -> compare b a)
            in
            Printf.eprintf
              "[obj-stats] %s lines=%d insts=%d shapes=%d fallback=none\n%!"
              path st.Obj_parse.st_lines st.Obj_parse.st_insts
              (List.length shapes);
            List.iter
              (fun (k, v) -> Printf.eprintf "[obj-stats]   %d %s\n%!" v k)
              shapes
        | Error fb ->
            Printf.eprintf
              "[obj-stats] %s fallback line=%d why=%s text=%s\n%!"
              path fb.Obj_parse.fb_line fb.Obj_parse.fb_why
              fb.Obj_parse.fb_text)
   | _ -> ());
  let tt3 = timing_now () in
  let (code, cacheable, out_bytes, fallback, reject_bucket) =
    if emit_obj flags then begin
      (* runtime units permanently go through as (muse ruling
         66463): direct .o is object-mode only, enforced here as
         well as at the CLI entry so no caller can bypass it *)
      if mode <> Emit_asm.Object then begin
        Printf.eprintf
          "error: --emit-obj requires --object (runtime units use as)\n%!";
        exit 2
      end;
      match Obj_encode.encode_string_classified src with
      | Ok bytes ->
          write_file out bytes;
          (0, true, String.length bytes, 0, None)
      | Error rj ->
          let code = assemble_fallback src out rj.Obj_encode.rj_why in
          let bytes =
            try (Unix.stat out).Unix.st_size with _ -> 0
          in
          (code, false, bytes, 1, Some rj.Obj_encode.rj_bucket)
    end else begin
      write_file out src;
      (0, true, String.length src, 0, None)
    end
  in
  let tt4 = timing_now () in
  if !timing_mode then
    Printf.eprintf
      "[timing] build-asm load_parse=%.3fs verify=%.3fs emit_asm=%.3fs write=%.3fs total=%.3fs insts=%d funcs=%d out_bytes=%d fallback=%d\n%!"
      (tt1 -. tt0) (tt2 -. tt1) (tt3 -. tt2) (tt4 -. tt3) (tt4 -. tt0)
      (Array.length m.Syntax.insts) (List.length m.Syntax.sigs)
      out_bytes fallback;
  (code, cacheable, reject_bucket, String.length src)

(* Batch build-asm: multiple .sa units, fork pool (--jobs N,
   default 1 = serial in-process), optional content cache
   (--cache-dir DIR): key digests the dependency manifest
   (Flattener.dependency_closure: source + @import closure +
   .sai/.sal sidecars, INCLUDE! targets) plus link/mode/env.
   Cache hit
   copies the .s and skips parse/verify/emit entirely. *)
(* Backend build fingerprint: version_string is static, so a
   rebuilt backend would otherwise serve stale cache entries.
   Stat identity (size/mtime/ctime/inode) of the executable is
   enough: any rebuild or replace changes it, and it costs one
   stat instead of digesting a ~25MB binary per invocation. *)
let build_fingerprint =
  lazy
    (try
       let st = Unix.stat Sys.executable_name in
       Some
         (Printf.sprintf "%s|exe=%d:%.6f:%.6f:%d" version_string
            st.Unix.st_size st.Unix.st_mtime st.Unix.st_ctime st.Unix.st_ino)
     with _ -> None)

(* Returns (key, contents, root_lines): contents is the
   manifest's read table and root_lines its collect traversal,
   handed to a miss build so parse reuses the exact bytes the
   key digested and skips re-collecting the closure. *)
let cache_key opts flags path =
  match opt_value opts "cache-dir" with
  | None -> (None, None, None)
  | Some dir ->
      (* Dependency manifest: the key digests the whole closure
         Flattener.dependency_closure resolves (@import targets and
         .sai/.sal sidecars, same resolver as the parser), so units
         with imports/sidecars cache too and any dependency change,
         newly appearing sidecar, or resolution change rekeys.
         INCLUDE!/INCLUDE_STR!/INCLUDE_BYTES! targets are in the
         closure too; a non-literal INCLUDE path raises there and
         bypasses here.  Environment that steers
         resolution or emission is part of the tag, as are the
         fn-size thresholds (a hit skips verify, so a stricter
         limit must rekey, not silently pass) and the values of
         ENV!/OPTION_ENV! keys the closure reads at expansion. *)
      (* Extract ENV!/OPTION_ENV! keys: the first quoted string
         after each ENV! occurrence (EXPAND ENV! out, "KEY").  A key that is not a plain
         identifier (macro %param substitution, computed text)
         cannot be keyed statically, so it bypasses. *)
      let env_keys content =
        (* Strict same-line form only: ENV! <reg>, "PLAIN_KEY".
           Anything else (macro %param key, computed text, a stray
           mention in a comment) bypasses rather than guessing. *)
        let n = String.length content in
        let keys = ref [] and ok = ref true in
        let is_ident c =
          (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
          || (c >= '0' && c <= '9') || c = '_'
        in
        let rec scan i =
          (* Jump to the next 'E' candidate; byte-compare, no
             per-byte substring allocation. *)
          match String.index_from_opt content i 'E' with
          | Some i when i + 4 <= n ->
            if content.[i + 1] = 'N' && content.[i + 2] = 'V'
               && content.[i + 3] = '!' then begin
              let j = ref (i + 4) in
              let skip_ws () =
                while !j < n && (content.[!j] = ' ' || content.[!j] = '\t')
                do incr j done
              in
              skip_ws ();
              let reg_start = !j in
              while !j < n && is_ident content.[!j] do incr j done;
              skip_ws ();
              if !j = reg_start || !j >= n || content.[!j] <> ',' then
                ok := false
              else begin
                incr j; skip_ws ();
                if !j >= n || content.[!j] <> '"' then ok := false
                else
                  match String.index_from_opt content (!j + 1) '"' with
                  | None -> ok := false
                  | Some e ->
                      let key = String.sub content (!j + 1) (e - !j - 1) in
                      if key <> "" && String.for_all is_ident key then
                        keys := key :: !keys
                      else ok := false
              end;
              scan (i + 4)
            end
            else scan (i + 1)
          | _ -> ()
        in
        scan 0;
        if !ok then Some !keys else None
      in
      (* Shared key finish: tag + digest of dep parts.  [parts]
         is built dep :: digest :: ... per dep in reverse dep
         order, exactly as the manifest path builds it, so a
         fast-path key is byte-identical to the manifest key for
         the same unit under the same binary. *)
      let finish ~parts ~keys ~bypass ~contents ~root_lines =
        if bypass then (None, contents, root_lines)
        else match Lazy.force build_fingerprint with
        | None -> (None, contents, root_lines)
        | Some fingerprint -> begin
          let env name =
            match Sys.getenv_opt name with Some v -> v | None -> ""
          in
          (* Path-spelling normalization (xiaomao per-crate batch,
             muse 76765): the same unit reached as a relative path,
             ./x.sa, dir/../x.sa or an absolute path must hit the
             same cache entry.  Dependency paths in [parts] and the
             file names embedded by FILE!/MODULE_PATH! are already
             Flattener.normalize_path canon, so output bytes do not
             depend on the caller's spelling; only this tag carried
             raw spellings (root, SA_PATH/SA_STD_PATH, cwd).  Root
             and each search-path entry (empty entries dropped,
             matching Flattener.env_list) are normalized the same
             way, and cwd is dropped: everything cwd could steer
             (relative root/search entries, import resolution) is
             already captured by the normalized root/entries and
             the resolved dependency manifest, which is recomputed
             on every run, so a shadowing file appearing later
             still rekeys via the manifest. *)
          let norm_env_path name =
            env name
            |> String.split_on_char ':'
            |> List.filter (fun s -> s <> "")
            |> List.map Flattener.normalize_path
            |> String.concat ":"
          in
          let env_tag =
            keys
            |> List.sort_uniq String.compare
            |> List.map (fun k ->
                   k ^ "="
                   ^ (match Sys.getenv_opt k with
                      | Some v ->
                          Printf.sprintf "1:%d:%s" (String.length v) v
                      | None -> "0:"))
            |> String.concat ","
          in
          let tag =
            String.concat "|"
              [ fingerprint;
                (match opt_value opts "link" with
                 | Some v -> v | None -> "static");
                String.concat "," flags;
                Printf.sprintf "fnsize=%d/%d" (Compile.fn_size_warn ())
                  (Compile.fn_size_limit ());
                "root=" ^ Flattener.normalize_path path;
                "noinline=" ^ env "SA_NO_INLINE";
                "inlsingle=" ^ env "SA_INLINE_SINGLE_CALL";
                "inlmulti=" ^ env "SA_INLINE_MULTI_CALL";
                "inlfall=" ^ env "SA_INLINE_FALLIBLE";
                "inldepth2=" ^ env "SA_INLINE_DEPTH2";
                "inlexported=" ^ env "SA_INLINE_EXPORTED";
                "inlindirect=" ^ env "SA_INLINE_INDIRECT";
                "inlmaxbody=" ^ env "SA_INLINE_MAX_BODY";
                "inlmaxinner=" ^ env "SA_INLINE_MAX_INNER_CALLS";
                "noconstprop=" ^ env "SA_NO_CONSTPROP";
                "noregalloc=" ^ env "SA_NO_REGALLOC";
                "noallocinline=" ^ env "SA_NO_ALLOC_INLINE";
                "noflushelide=" ^ env "SA_NO_FLUSH_ELIDE";
                "nomodifyinline=" ^ env "SA_NO_MODIFY_INLINE";
                "norel8=" ^ env "SA_NO_REL8";
                "sa_path=" ^ norm_env_path "SA_PATH";
                "sa_std_path=" ^ norm_env_path "SA_STD_PATH";
                "maxsrc=" ^ env "SA_MAX_SOURCE_BYTES";
                "heapmb=" ^ env "SA_HEAP_MB";
                "envkeys=" ^ env_tag ]
          in
          (Some (Filename.concat dir
                   (Digest.to_hex
                      (Digest.string
                         (tag ^ "\n" ^ String.concat "\n" (List.rev parts)))
                    ^ out_extension flags)),
           contents, root_lines)
        end
      in
      (* Single-file fast path (komodo 67390/67392, muse 67399):
         a unit with no @import, no INCLUDE-family token and no
         .sai/.sal sidecar has itself as its whole dependency
         closure, so dependency_manifest's collect traversal
         (line splitting + line records for the whole unit), its
         INCLUDE scan and the retained root_lines snapshot are
         pure overhead on every cold-cache unit -- measured as
         the dominant cold-batch cost on import-free ococ blocks
         (321 units: 23.2s wall without cache, 105.2s with a cold
         cache).  Read the unit once, run three substring probes
         plus the ENV! key scan, digest, done.  The probes are
         conservative: a mention inside a string or comment also
         falls back to the full manifest, never the reverse.
         @import can only enter via a literal import line and
         INCLUDE only via literal text (macro bodies included),
         so under the same literal-scan assumption the manifest
         itself makes, absence of the substrings means the
         closure is the unit alone.  root_lines is None: a miss
         re-collects in
         parse_file exactly as the no-cache path does, and no
         line-record snapshot is retained through emit.  The
         contents snapshot is kept, so the miss still builds
         from the exact bytes the key digested. *)
      let fast_single_file () =
        let canon = Flattener.normalize_path path in
        let has_sidecar =
          if Util.ends_with path ".sa" then
            let stem = String.sub canon 0 (String.length canon - 3) in
            Sys.file_exists (stem ^ ".sai")
            || Sys.file_exists (stem ^ ".sal")
          else false
        in
        if has_sidecar then None
        else begin
          let ic = open_in_bin path in
          let content =
            try
              let c = Util.read_channel_capped ic path in
              close_in ic; c
            with e -> (try close_in ic with _ -> ()); raise e
          in
          let n = String.length content in
          let contains pat =
            let m = String.length pat in
            let rec scan i =
              match String.index_from_opt content i pat.[0] with
              | None -> false
              | Some j ->
                  if j + m <= n
                     && (let rec eq k =
                           k = m || (content.[j + k] = pat.[k] && eq (k + 1))
                         in eq 1)
                  then true
                  else scan (j + 1)
            in
            scan 0
          in
          if contains "@import" || contains "INCLUDE" then None
          else begin
            let contents = Hashtbl.create 1 in
            Hashtbl.replace contents canon content;
            (* Manifest order: parts := dep :: digest :: [] for the
               single dep, finish revs it.  Match exactly. *)
            let parts =
              [ canon; Digest.to_hex (Digest.string content) ]
            in
            match env_keys content with
            | None ->
                Some (finish ~parts ~keys:[] ~bypass:true
                        ~contents:(Some contents) ~root_lines:None)
            | Some keys ->
                Some (finish ~parts ~keys ~bypass:false
                        ~contents:(Some contents) ~root_lines:None)
          end
        end
      in
      (try
         match fast_single_file () with
         | Some result -> result
         | None ->
         (* Manifest carries the content the closure scan already
            read; only unscanned INCLUDE_STR!/BYTES! targets are
            read here.  Dep order and digests are unchanged, so
            the key is byte-identical. *)
         let (deps, contents, root_lines) =
           Flattener.dependency_manifest path in
         let parts = ref [] in
         let bypass = ref false in
         let keys = ref [] in
         List.iter
           (fun (dep, scanned) ->
              let content =
                match scanned with
                | Some c -> c
                | None ->
                    let c = read_file dep in
                    Hashtbl.replace contents dep c;
                    c
              in
              (match env_keys content with
               | Some ks -> keys := ks @ !keys
               | None -> bypass := true);
              parts := dep :: Digest.to_hex (Digest.string content) :: !parts)
           deps;
         finish ~parts:!parts ~keys:!keys ~bypass:!bypass
           ~contents:(Some contents) ~root_lines:(Some root_lines)
       with _ -> (None, None, None))

let do_build_asm opts flags pos =
  (if emit_obj flags then begin
     if List.mem "runtime" flags then begin
       Printf.eprintf
         "error: --emit-obj is object-only (runtime units use as)\n%!";
       exit 2
     end;
     if not (List.mem "object" flags) then begin
       Printf.eprintf "error: --emit-obj requires --object\n%!";
       exit 2
     end;
     match opt_value opts "link" with
     | None | Some "static" -> ()
     | Some "dynamic" ->
         Printf.eprintf
           "error: --emit-obj is static-only (--link=dynamic unsupported)\n%!";
         exit 2
     | Some other ->
         Printf.eprintf "error: unknown --link '%s' (static|dynamic)\n%!"
           other;
         exit 2
   end);
  match pos with
  | [] -> ignore (file_arg pos "build-asm"); 2
  | [ single ] when opt_value opts "jobs" = None
                    && opt_value opts "cache-dir" = None ->
      let (code, _, _, _) = do_build_asm_one opts flags single in
      code
  | files ->
      (match opt_value opts "o" with
       | Some _ ->
           Printf.eprintf
             "error: -o is single-file only; batch/cache mode writes <unit>.s or --out-dir\n%!";
           exit 2
       | None -> ());
      let jobs =
        match opt_value opts "jobs" with
        | None -> 1
        | Some v -> (match int_of_string_opt v with
                     | Some n when n >= 1 -> n
                     | _ -> Printf.eprintf "error: --jobs expects positive int\n%!"; exit 2)
      in
      (match opt_value opts "cache-dir" with
       | Some dir ->
           (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
       | None -> ());
      (match opt_value opts "out-dir" with
       | Some dir ->
           (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
       | None -> ());
      let t0 = Unix.gettimeofday () in
      let hits = ref 0 and misses = ref 0 in
      (* direct-.o fallback aggregation: reject buckets by shape,
         dual rates by unit count and by .s bytes (as work proxy).
         Denominators count attempted units only; cache hits do
         no encode/as work and are reported separately. *)
      let fb_buckets : (string, int) Hashtbl.t = Hashtbl.create 16 in
      let fb_units = ref 0 and direct_units = ref 0 in
      let fb_src_bytes = ref 0 and attempted_src_bytes = ref 0 in
      let last_bucket = ref "internal" in
      let record_outcome reject_bucket src_bytes =
        if emit_obj flags then begin
          attempted_src_bytes := !attempted_src_bytes + src_bytes;
          match reject_bucket with
          | None -> incr direct_units
          | Some bucket ->
              last_bucket := bucket;
              incr fb_units;
              fb_src_bytes := !fb_src_bytes + src_bytes;
              let prev =
                match Hashtbl.find_opt fb_buckets bucket with
                | Some n -> n | None -> 0
              in
              Hashtbl.replace fb_buckets bucket (prev + 1)
        end
      in
      let out_path path =
        match opt_value opts "out-dir" with
        | Some dir ->
            Filename.concat dir
              (Filename.basename
                 (replace_extension path (out_extension flags)))
        | None -> replace_extension path (out_extension flags)
      in
      (* The key is computed exactly once per file, in the parent,
         and threaded through: hits copy here, misses carry the
         key into build_one (fork children inherit it), so neither
         path pays the closure scan + digest a second time. *)
      let build_one path (cache, contents, root_lines) =
        (* Cache hit validation: our own writes are tmp+rename, but
           a truncated or externally polluted entry must not be
           delivered as a .o.  Direct-.o entries must look like an
           ELF64 x86-64 relocatable; anything else is a miss and
           gets overwritten by the rebuild below. *)
        let hit_bytes =
          match cache with
          | Some key when Sys.file_exists key ->
              let bytes = read_artifact_opt key in
              (match bytes with
               | Some b
                 when not (emit_obj flags)
                      || (String.length b >= 64
                          && String.sub b 0 4 = "\x7fELF"
                          && b.[4] = '\x02' (* ELFCLASS64 *)
                          && b.[16] = '\x01' && b.[17] = '\x00' (* ET_REL *)
                          && b.[18] = '\x3e' && b.[19] = '\x00'
                          (* EM_X86_64 *)) ->
                   Some b
               | _ -> None)
          | _ -> None
        in
        match hit_bytes with
        | Some bytes ->
            write_file (out_path path) bytes;
            incr hits;
            0
        | None ->
            let (code, cacheable, reject_bucket, src_bytes) =
              do_build_asm_one ?contents ?root_lines opts flags path
            in
            record_outcome reject_bucket src_bytes;
            (* Fast-path units (root_lines None) re-collect on a
               miss, so a sidecar appearing between keying and
               build would enter the product without entering the
               key: re-probe before storing, skip the store if
               one showed up. *)
            let sidecar_appeared =
              root_lines = None && contents <> None
              && Util.ends_with path ".sa"
              && (let canon = Flattener.normalize_path path in
                  let stem =
                    String.sub canon 0 (String.length canon - 3) in
                  Sys.file_exists (stem ^ ".sai")
                  || Sys.file_exists (stem ^ ".sal"))
            in
            (match cache with
             | Some key when code = 0 && cacheable
                             && not sidecar_appeared ->
                 let out = out_path path in
                 (try
                    let tmp =
                      Printf.sprintf "%s.tmp%d" key (Unix.getpid ())
                    in
                    (match read_artifact_opt out with
                     | Some bytes ->
                         write_file tmp bytes;
                         Unix.rename tmp key
                     | None -> ())
                  with _ -> ())
             | _ -> ());
            code
      in
      (* Parallel cache path: the child computes its own key
         (dependency manifest scan + digest) instead of the parent
         doing every unit serially before forking.  Contents and
         root_lines stay in the child that uses them, so the
         parent also retains no snapshot window. *)
      let build_one_lazy path =
        let cache = cache_key opts flags path in
        (match cache with
         | (Some key, _, _) when Sys.file_exists key -> ()
         | _ -> incr misses);
        build_one path cache
      in
      let failures = ref 0 in
      (* cache hits resolved in parent so counters stay accurate
         under the fork pool *)
      let total_files = List.length files in
      (* Snapshot retention budget (compile perf / memory): keys
         used to be computed for every file up front, each miss
         retaining its contents table + root_lines until built --
         on a 327-unit cold batch that is the whole corpus held
         in the parent (and inherited by every fork child) at
         once, common closures duplicated per unit.  Schedule in
         windows instead: accumulate misses until the estimated
         retained snapshot bytes pass the budget (or the window
         count cap), build the window, release, repeat.  Snapshot
         semantics are byte-identical to the unbounded form --
         nothing is dropped or re-read, so no cache-poisoning
         window opens.  A single unit over budget gets its own
         window.  SA_BATCH_SNAPSHOT_MB=0 means unlimited. *)
      let snapshot_budget =
        match Sys.getenv_opt "SA_BATCH_SNAPSHOT_MB" with
        | Some v ->
            (match int_of_string_opt v with
             | Some n when n >= 0 -> n * 1024 * 1024
             | _ -> 128 * 1024 * 1024)
        | None -> 128 * 1024 * 1024
      in
      let snapshot_bytes (contents, root_lines) =
        let c =
          match contents with
          | None -> 0
          | Some t ->
              Hashtbl.fold
                (fun k v acc -> acc + String.length k + String.length v + 64)
                t 0
        in
        let r =
          match root_lines with
          | None -> 0
          | Some lines ->
              List.fold_left
                (fun acc ln ->
                   acc + String.length ln.Flattener.text
                   + String.length ln.Flattener.file + 64)
                0 lines
        in
        c + r
      in
      let build_window ?(count_miss = false) window =
        if jobs <= 1 then
          List.iter
            (fun (f, cache) ->
               let code =
                 match cache with
                 | Some c -> build_one f c
                 | None -> build_one_lazy f
               in
               if code <> 0 then incr failures)
            window
        else begin
          let pending = ref window in
          let running = ref [] in
          (* outcome pipe per child: one short line
             "direct <src_bytes>" or "fallback <src_bytes> <bucket>".
             Well under the pipe buffer, so the child never blocks
             and the parent can read after wait without deadlock;
             a child that dies without writing is counted in the
             internal bucket, never silently dropped. *)
          let reap () =
            let (pid, status) = Unix.wait () in
            (match status with
             | Unix.WEXITED 0 -> ()
             | _ -> incr failures);
            let fd =
              match List.assoc_opt pid !running with
              | Some fd -> fd
              | None -> Unix.stdin
            in
            running := List.remove_assoc pid !running;
            begin
              let buf = Bytes.create 512 in
              let n =
                try Unix.read fd buf 0 512 with _ -> 0
              in
              (try Unix.close fd with _ -> ());
              let line = Bytes.sub_string buf 0 n in
              match String.split_on_char ' ' (String.trim line) with
              | [ "hit" ] -> incr hits
              | "miss" :: rest ->
                  if count_miss then incr misses;
                  (match rest with
                   | [ "direct"; bytes ] ->
                       record_outcome None
                         (match int_of_string_opt bytes with
                          | Some b -> b | None -> 0)
                   | "fallback" :: bytes :: bucket_parts ->
                       record_outcome
                         (Some (String.concat " " bucket_parts))
                         (match int_of_string_opt bytes with
                          | Some b -> b | None -> 0)
                   | [ "plain" ] -> ()
                   | _ -> record_outcome (Some "internal") 0)
              | _ ->
                  if count_miss then incr misses;
                  record_outcome (Some "internal") 0
            end
          in
          while !pending <> [] || !running <> [] do
            while !pending <> [] && List.length !running < jobs do
              let (f, cache) = List.hd !pending in
              pending := List.tl !pending;
              let (rd, wr) = Unix.pipe () in
              Unix.set_close_on_exec rd;
              match Unix.fork () with
              | 0 ->
                  Unix.close rd;
                  let before_fb = !fb_units in
                  let before_hits = !hits in
                  let before_bytes = !attempted_src_bytes in
                  let code =
                    (try
                       match cache with
                       | Some c -> build_one f c
                       | None -> build_one_lazy f
                     with _ -> 1)
                  in
                  begin
                    let src_bytes = !attempted_src_bytes - before_bytes in
                    let line =
                      if !hits > before_hits then "hit\n"
                      else if !fb_units > before_fb then
                        Printf.sprintf "miss fallback %d %s\n" src_bytes
                          !last_bucket
                      else if emit_obj flags && code = 0 then
                        Printf.sprintf "miss direct %d\n" src_bytes
                      else "miss plain\n"
                    in
                    ignore
                      (Unix.write wr (Bytes.of_string line) 0
                         (String.length line))
                  end;
                  Unix.close wr;
                  flush stdout; flush stderr;
                  Unix._exit code
              | pid ->
                  Unix.close wr;
                  running := (pid, rd) :: !running
            done;
            if !running <> [] then reap ()
          done
        end
      in
      let window_cap = max 32 (4 * jobs) in
      let window = ref [] in
      let window_bytes = ref 0 in
      let flush_window () =
        if !window <> [] then begin
          build_window (List.rev !window);
          window := [];
          window_bytes := 0
        end
      in
      (* Cold/warm split: with a mostly-empty cache the units
         are misses and child-side keying parallelizes the
         manifest scan; with a warm cache most units are hits,
         where forking per hit costs more than the parent key
         scan + copy it replaces (measured 120-unit hit batch
         0.07s parent vs 0.19s fork-per-hit), so keep the
         parent path there. *)
      let cold_cache =
        match opt_value opts "cache-dir" with
        | Some dir ->
            (try Array.length (Sys.readdir dir) * 2 < List.length files
             with _ -> true)
        | None -> false
      in
      if jobs > 1 && cold_cache then
        build_window ~count_miss:true
          (List.map (fun f -> (f, None)) files)
      else
      List.iter
        (fun f ->
           let (key, contents, root_lines) = cache_key opts flags f in
           match key with
           | Some k when Sys.file_exists k ->
               ignore (build_one f (key, contents, root_lines))
           | _ ->
               incr misses;
               let bytes = snapshot_bytes (contents, root_lines) in
               if snapshot_budget > 0 && !window <> []
                  && (!window_bytes + bytes > snapshot_budget
                      || List.length !window >= window_cap)
               then flush_window ();
               window := (f, Some (key, contents, root_lines)) :: !window;
               window_bytes := !window_bytes + bytes)
        files;
      flush_window ();
      if !timing_mode then
        Printf.eprintf
          "[timing] build-asm batch files=%d jobs=%d cache_hits=%d misses=%d failures=%d total=%.3fs\n%!"
          total_files jobs !hits !misses !failures
          (Unix.gettimeofday () -. t0);
      if emit_obj flags && (!timing_mode || !fb_units > 0) then begin
        let attempted = !direct_units + !fb_units in
        let unit_rate =
          if attempted = 0 then 0.0
          else float_of_int !fb_units /. float_of_int attempted
        in
        let byte_rate =
          if !attempted_src_bytes = 0 then 0.0
          else
            float_of_int !fb_src_bytes
            /. float_of_int !attempted_src_bytes
        in
        Printf.eprintf
          "[emit-obj] batch attempted=%d direct=%d fallback=%d fallback_unit_rate=%.4f fallback_src_bytes=%d attempted_src_bytes=%d fallback_byte_rate=%.4f cache_hits=%d\n%!"
          attempted !direct_units !fb_units unit_rate !fb_src_bytes
          !attempted_src_bytes byte_rate !hits;
        let buckets =
          Hashtbl.fold (fun k v acc -> (k, v) :: acc) fb_buckets []
          |> List.sort (fun (_, a) (_, b) -> compare b a)
        in
        List.iter
          (fun (bucket, n) ->
             Printf.eprintf "[emit-obj] reject %d %s\n%!" n bucket)
          buckets
      end;
      if !failures > 0 then 1 else 0

let do_build_js opts pos =
  let path = file_arg pos "build-js" in
  let (m, _gas) = load_and_verify path in
  let format =
    match opt_value opts "format" with
    | Some "cjs" -> `Cjs
    | Some "esm" | None -> `Esm
    | Some other ->
        Printf.eprintf "error: unknown --format '%s' (esm|cjs)\n%!" other;
        exit 2
  in
  let out =
    match opt_value opts "o" with
    | Some o -> o
    | None -> replace_extension path (if format = `Cjs then ".cjs" else ".mjs")
  in
  (try
     let src = Emit_js.emit_js m ~format in
     write_file out src
   with Emit_js.Emit_error msg ->
     Printf.eprintf "error: build-js: %s\n%!" msg;
     exit 1);
  0

let do_build_ll opts pos =
  let path = file_arg pos "build-ll" in
  let (m, _gas) = load_and_verify path in
  let out =
    match opt_value opts "o" with
    | Some o -> o
    | None -> replace_extension path ".ll"
  in
  (try write_file out (Emit_llvm.emit_llvm m)
   with Emit_llvm.Emit_error msg ->
     Printf.eprintf "error: build-ll: %s\n%!" msg;
     exit 1);
  0

let do_build_wasm opts pos =
  let path = file_arg pos "build-wasm" in
  let (m, _gas) = load_and_verify path in
  let out =
    match opt_value opts "o" with
    | Some o -> o
    | None -> replace_extension path ".wasm"
  in
  (try write_file out (Emit_wasm.emit_wasm m)
   with Emit_wasm.Emit_error msg ->
     Printf.eprintf "error: build-wasm: %s\n%!" msg;
     exit 1);
  0

let do_build_c opts pos =
  ignore opts;
  ignore (file_arg pos "build-c");
  Printf.eprintf
    "error: build-c is deferred in ocaml-sci (SA->C backend port is phase 4; see docs/MIGRATION.md)\n%!";
  1

let do_sab_disasm _opts pos =
  let path = file_arg pos "sab-disasm" in
  ignore (read_file path);
  Printf.eprintf
    "error: SAB support is deferred in ocaml-sci (see docs/MIGRATION.md phase 3)\n%!";
  1

let do_layout opts _pos =
  let name =
    match opt_value opts "name" with
    | Some n -> n
    | None ->
        Printf.eprintf "error: layout requires --name <TypeName>\n%!";
        exit 2
  in
  let fields_text =
    match opt_value opts "fields" with
    | Some f -> f
    | None ->
        Printf.eprintf "error: layout requires --fields <name:ty,...>\n%!";
        exit 2
  in
  let target_bits =
    match opt_value opts "target" with
    | Some "32" -> 32
    | _ -> 64
  in
  let fields = Layout.parse_fields fields_text in
  (match opt_value opts "format" with
   | Some "json" ->
       Printf.printf "%s\n%!" (Layout.render_json ~name ~target_bits fields)
   | _ -> print_string (Layout.render_text ~name ~target_bits fields));
  0

let do_explain pos =
  match pos with
  | [] ->
      Printf.eprintf "usage: sa explain <trap-code-or-name>\n%!";
      2
  | arg :: _ ->
      let by_code =
        (try Some (int_of_string arg) with _ -> None)
      in
      let found =
        match by_code with
        | Some code ->
            let rec go = function
              | [] -> None
              | t :: r -> if Trap.code t = code then Some t else go r
            in
            go Trap.all
        | None -> Trap.of_name arg
      in
      (match found with
       | Some t ->
           Printf.printf "%s\n%!" (Trap.explain t);
           0
       | None ->
           Printf.eprintf "error: unknown trap code or name '%s'\n%!" arg;
           1)

let display_test_name fsig =
  let n = fsig.Syntax.fname in
  let len = String.length n in
  if len >= 2 && n.[0] = '"' && n.[len - 1] = '"' then
    String.sub n 1 (len - 2)
  else n

let do_test opts flags pos =
  let path = file_arg pos "test" in
  let (m, _gas) = load_and_verify path in
  let filter = opt_value opts "filter" in
  let tests =
    List.filter
      (fun (s : Syntax.func_sig) ->
         s.Syntax.fkind = Sa_types.Test_func && Syntax.has_body s &&
         (match filter with
          | None -> true
          | Some sub -> Util.contains (display_test_name s) sub))
      m.Syntax.sigs
  in
  if List.mem "list" flags then begin
    List.iter (fun s -> Printf.printf "%s\n%!" (display_test_name s)) tests;
    0
  end
  else begin
    let passed = ref 0 and failed = ref 0 and skipped = ref 0 in
    List.iter
      (fun (s : Syntax.func_sig) ->
         if s.Syntax.ignored then incr skipped
         else begin
           let name = display_test_name s in
           let outcome =
             try
               let rv =
                 Interp.call_named m s.Syntax.fname []
                   ~stdout:(fun _ -> ()) ~stderr:(fun _ -> ()) ~gas_limit:None
               in
               (* void test functions: only panic/runtime errors fail;
                  a [return v] value is discarded (ASSERT macros fail
                  via panic, not via the return value) *)
               if s.Syntax.return_ty = Sa_types.Void then `Pass
               else
                 (match rv with
                  | Interp.VInt n when n <> 0L -> `Fail
                  | Interp.VFallible (st, _) when st <> 0L -> `Fail
                  | _ -> `Pass)
             with
             | Interp.Panic_exn _ | Interp.Runtime_error _ -> `Panic
           in
           let ok =
             (outcome = `Pass && not s.Syntax.should_panic) ||
             (outcome = `Panic && s.Syntax.should_panic)
           in
           if ok then begin
             incr passed;
             Printf.printf "test %s ... ok\n%!" name
           end
           else begin
             incr failed;
             Printf.printf "test %s ... FAILED\n%!" name
           end
         end)
      tests;
    Printf.printf "%d passed; %d failed; %d skipped\n%!" !passed !failed !skipped;
    if !failed = 0 then 0 else 1
  end

let run argv =
  let argv =
    List.filter
      (fun a ->
         if a = "--json" then begin json_mode := true; false end
         else if a = "--timing" then begin
           timing_mode := true;
           if Sys.getenv_opt "SA_PROFILE" = None then
             Unix.putenv "SA_PROFILE" "1";
           false
         end
         else true)
      argv
  in
  match argv with
  | [] ->
      prerr_string usage;
      2
  | "--version" :: _
  | "version" :: _ ->
      Printf.printf "sa %s\n%!" version_string;
      0
  | "--help" :: _ | "-h" :: _ | "help" :: _ ->
      print_string usage;
      0
  | cmd :: rest ->
      let (opts, flags, pos) = split_options rest in
      (match cmd with
       | "check" -> do_check opts flags pos
       | "run" -> do_run opts pos
       | "build-asm" -> do_build_asm opts flags pos
       | "build-js" -> do_build_js opts pos
       | "build-ll" | "emit-llvm" -> do_build_ll opts pos
       | "build-wasm" -> do_build_wasm opts pos
       | "build-c" -> do_build_c opts pos
       | "sab-disasm" | "sab" -> do_sab_disasm opts pos
       | "layout" -> do_layout opts pos
       | "explain" -> do_explain pos
       | "test" -> do_test opts flags pos
       | _ ->
           Printf.eprintf "error: unknown command '%s'\n%!" cmd;
           prerr_string usage;
           2)

(* Fn-size guard flags (sci policy: warn 2000 / error 5000 by
   default).  Thresholds must be positive integers with warn <
   error; 0 does not disable the guard and is rejected loudly,
   as are missing or non-numeric values. *)
let strip_fn_size_flag argv =
  let set flag v =
    match int_of_string_opt v with
    | Some n when n > 0 ->
        if flag = "--fn-size-warn" then Compile.set_fn_size_warn n
        else Compile.set_fn_size_limit n
    | _ ->
        invalid_arg
          (Printf.sprintf
             "%s expects a positive integer threshold (got '%s'); the fn-size guard cannot be disabled"
             flag v)
  in
  let rec go acc = function
    | [] -> List.rev acc
    | ("--fn-size-warn" | "--fn-size-error") as flag :: v :: rest ->
        set flag v;
        go acc rest
    | [ ("--fn-size-warn" | "--fn-size-error") as flag ] ->
        invalid_arg (flag ^ " expects a positive integer threshold")
    | a :: rest
      when Util.starts_with a "--fn-size-warn="
           || Util.starts_with a "--fn-size-error=" ->
        let eq = String.index a '=' in
        set (String.sub a 0 eq)
          (String.sub a (eq + 1) (String.length a - eq - 1));
        go acc rest
    | a :: rest -> go (a :: acc) rest
  in
  let argv = go [] argv in
  if Compile.fn_size_warn () >= Compile.fn_size_limit () then
    invalid_arg
      (Printf.sprintf
         "fn-size thresholds must satisfy warn < error (got warn=%d error=%d)"
         (Compile.fn_size_warn ()) (Compile.fn_size_limit ()));
  argv

let () =
  let code =
    try run (strip_fn_size_flag (List.tl (Array.to_list Sys.argv))) with
    | Invalid_argument msg ->
        Printf.eprintf "error: %s\n%!" msg;
        2
    | Trap.Trap_exn r ->
        print_trap r;
        1
    | Interp.Runtime_error msg ->
        Printf.eprintf "error[Runtime]: %s\n%!" msg;
        1
    | Interp.Panic_exn (code, msg) ->
        Printf.eprintf "PANIC: code=%d %s\n%!" code msg;
        128 + (code land 0x7F)
    | Emit_asm.Emit_error msg ->
        Printf.eprintf "error: build-asm: %s\n%!" msg;
        1
    | Sab.Deferred msg ->
        Printf.eprintf "error: %s\n%!" msg;
        1
    | Sys_error msg ->
        Printf.eprintf "error: %s\n%!" msg;
        1
  in
  exit code
