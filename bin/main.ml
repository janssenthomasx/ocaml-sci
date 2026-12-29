(* [sa] command line driver for ocaml-sci.

   Supported surface (host-native commands over .sa text; see
   docs/MIGRATION.md for the full sci command inventory and what is
   deliberately not ported yet):

     sa check <file.sa> [--emit-sab <path>]   flatten + verify only
     sa run <file.sa> [args...] [--gas N]     interpret via the in-process VM
     sa build-asm <file.sa> [-o out.s] [--link=static|dynamic] [--object|--runtime]
     x86-64 GNU as output (dynamic: opt-in libc entry + dlopen;
     --object/--runtime: separate compilation, docs/OBJECT_MODE.md)
     sa build-js <file.sla> [-o out.mjs] [--format esm|cjs]
     sa build-ll <file.sa> [-o out.ll]        LLVM IR text (scalar subset)
     sa build-wasm <file.sla> [-o out.wasm]   WebAssembly binary (subset)
     sa build-c <file.sla> [-o out.c]         portable C (subset)
     sa sla <init|lint|build|check|build-js|build-wasm|build-c> ...
                                              SLA plugin command surface
                                              (BG CLI subset, sla_cli.ml)
     sa init [path] / sa lint <file-or-dir>...  aliases of sla init/lint
     (.sa inputs to build-js/build-wasm/build-c stay deferred stubs)
     sa build-wasm <file.sa> [-o out.wasm]    WebAssembly binary (subset)
     sa build-c <file.sa> [-o out.c] [--shrink[=0|1]]  C99 source (scalar/ptr
     subset; shrink drops unreachable static runtime chunks, on by default,
     --shrink=0 / --no-shrink / SA_EMIT_C_SHRINK=0 escapes to unshrunk;
     constant pool dedups repeated string literals, on by default,
     --constpool=0 / --no-constpool / SA_EMIT_C_CONSTPOOL=0 escapes)
     sa layout --name N --fields a:u32,b:f64 [--format text|json] [--target 64]
     sa explain <trap-code-or-name>
     sa test <file.sa> [--list] [--filter sub]
     sa sab-disasm <file.sab>                 deferred (SAB phase 3)
     sa version | --version | help / --help

   Global flag: --json (structured TrapReport JSON on stderr). *)

(* Derived from the single source [Compiler_version]
   (lib/compiler_version.ml); never hard-code the version
   here. *)
let version_string = Compiler_version.version_string

let usage =
  "usage: sa <command> [options]\n\
  \n\
  commands:\n\
  \  check <file.sa> [--emit-sab <path>]      flatten + verify (.sa)\n\
  \  dump-cap <file.sa> [--format text|json]  capability stats per function:\n\
  \        declared/required/used sets, call-chain source, entry coverage;\n\
  \        exit 1 if any function is uncovered (analysis, not the gate)\n\
  \  run <file.sa> [args...] [--gas N]        interpret the program\n\
  \  build-asm <file.sa>... [-o out.s] [--link=static|dynamic] [--object|--runtime]\n\
  \        [--emit-obj]  write .o directly, whole or --object (fallback to as)\n\
  \        [--crate NAME]  with --object (single unit): crate-mangle\n\
  \                        ordinary symbols as sa_f_<len><crate>_<name>\n\
  \        [--jobs N] [--cache-dir DIR] [--out-dir DIR]  batch parallel + cache\n\
  \        [--no-sort]  batch units run largest-first unless --no-sort\n\
  \        [--strip]  release density mode (H18 regalloc+density switches;\n\
  \                   ~4.7x build-asm time, smaller .text; NOT default;\n\
  \                   symbol stripping stays a packaging step)\n\
  \        [--dce full|std|no]  dead-code elimination (sci --dce):\n\
  \                   full (whole-mode default) drops every unreachable\n\
  \                   function and dead const, std drops unreachable\n\
  \                   sa_std bodies only, no/off emits everything;\n\
  \                   object/runtime\n\
  \                   never prune (cross-unit symbols; link --gc-sections\n\
  \                   is the DCE there).  SA_DCE env sets the same.\n\
  \                                           x86-64 GNU assembler output\n\
  \  build-sla <file.sla>... [--object] [--emit-obj] [--cold|--defcache]\n\
  \        [--crate NAME]  single unit: override the crate namespace\n\
  \                        derived from the path in --object mode\n\
  \        [--jobs N] [--out-dir DIR] [-o out]  SLA -> SA -> asm/.o in-process\n\
  \        (cold by default: defcache off unless SLA_DEFCACHE is set\n\
  \         or --defcache; batch needs --out-dir, default jobs = cores<=4)\n\
  \  build [file.sla|dir|config.toml]... [-o out] [--jobs N]\n\
  \        [--cold|--defcache] [--emit exe|obj|asm|sa] [--out-dir DIR]\n\
  \        [--dump-sa] [--keep-asm] [--strip|--debug] [--quiet]\n\
  \        --quiet: silence explicit downgrade/proof-omission\n\
  \        warnings (default on, warning: file:line:col:)\n\
  \        [--framed [--framed-backend EXE]]  opt-in: pipe SA units\n\
  \                        framed (SAUNIT1, crate=derived namespace,\n\
  \                        B route) to a BEAR framed backend\n\
  \                        (build-obj-stdin --framed); default off,\n\
  \                        backend from --framed-backend or\n\
  \                        SLA_FRAMED_BACKEND; --emit obj or\n\
  \                        multi-unit exe only, not --debug\n\
  \        sla build: single .sla, multi-unit, or project\n\
  \        (no arg / dir / config.toml: config.toml upward\n\
  \         [sa.mod|sla.toml compat], entry src/main.sla,\n\
  \         out target/<name>); SA/asm stay in memory, .o via\n\
  \         in-process emit-obj core (fallback to as is marked)\n\
  \        --debug: no strip, symbols/DWARF, still in-memory;\n\
  \        SA file only on explicit --dump-sa (alias --keep-sa)\n\
  \        (alias: sa sla build ...; symlink sla -> sa for sla build)\n\
  \  build-js <file.sla|file.sa> [-o out.mjs] [--format esm|cjs]\n\
  \  emit-runtime <unit.o>... [-o runtime.s] [--link=static|dynamic]\n\
  \        synthesize the runtime unit covering the unit objects\x27\n\
  \        undefined builtins (whole-link; docs/OBJECT_MODE.md)\n\
  \  build-ll <file.sa> [-o out.ll]           LLVM IR text\n\
  \  build-wasm <file.sla> [-o out.wasm]      WebAssembly binary\n\
  \  build-c <file.sla> [-o out.c]            portable C\n\
  \  sla <command> [options]                  SLA commands: init, lint,\n\
  \        build, check, build-js, build-wasm, build-c (sla help)\n\
  \  init [path]                              scaffold an SLA project\n\
  \  lint <file-or-dir>... [--strict] [--max-lines <N>]\n\
  \  build-wasm <file.sa> [-o out.wasm]       WebAssembly binary\n\
  \  build-c <file.sa> [-o out.c] [--shrink[=0|1]] [--constpool[=0|1]]  C99 source (shrink+constpool on by default; =0 escapes)\n\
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
    | "--crate" :: v :: rest ->
        value_opts := ("crate", v) :: !value_opts; go rest
    | "--framed-backend" :: v :: rest ->
        value_opts := ("framed-backend", v) :: !value_opts; go rest
    | x :: rest
      when String.length x > 17 && String.sub x 0 17 = "--framed-backend=" ->
        value_opts :=
          ("framed-backend", String.sub x 17 (String.length x - 17))
          :: !value_opts;
        go rest
    | x :: rest when String.length x > 8 && String.sub x 0 8 = "--crate=" ->
        value_opts := ("crate", String.sub x 8 (String.length x - 8)) :: !value_opts;
        go rest
    | x :: rest when String.length x > 7 && String.sub x 0 7 = "--link=" ->
        value_opts := ("link", String.sub x 7 (String.length x - 7)) :: !value_opts;
        go rest
    | "--emit" :: v :: rest ->
        value_opts := ("emit", v) :: !value_opts; go rest
    | x :: rest when String.length x > 7 && String.sub x 0 7 = "--emit=" ->
        value_opts := ("emit", String.sub x 7 (String.length x - 7)) :: !value_opts;
        go rest
    | "--quiet" :: rest ->
        Sla_error.set_quiet true;
        flags := "quiet" :: !flags; go rest
    | "--framed" :: rest -> flags := "framed" :: !flags; go rest
    | "--keep-sa" :: rest -> flags := "keep-sa" :: !flags; go rest
    | "--dump-sa" :: rest -> flags := "dump-sa" :: !flags; go rest
    | "--debug" :: rest -> flags := "debug" :: !flags; go rest
    | "--keep-asm" :: rest -> flags := "keep-asm" :: !flags; go rest
    | "--strip" :: rest -> flags := "strip" :: !flags; go rest
    | "--dce" :: v :: rest ->
        flags := ("dce=" ^ v) :: !flags; go rest
    | x :: rest when String.length x > 6 && String.sub x 0 6 = "--dce=" ->
        flags := String.sub x 2 (String.length x - 2) :: !flags; go rest
    | "--object" :: rest -> flags := "object" :: !flags; go rest
    | "--emit-obj" :: rest -> flags := "emit-obj" :: !flags; go rest
    | "--cold" :: rest -> flags := "cold" :: !flags; go rest
    | "--defcache" :: rest -> flags := "defcache" :: !flags; go rest
    | "--no-sort" :: rest -> flags := "no-sort" :: !flags; go rest
    | "--runtime" :: rest -> flags := "runtime" :: !flags; go rest
    | "--list" :: rest -> flags := "list" :: !flags; go rest
    | "--dump-ir" :: rest -> flags := "dump-ir" :: !flags; go rest
    | "--shrink" :: rest -> flags := "shrink" :: !flags; go rest
    | "--shrink=1" :: rest -> flags := "shrink" :: !flags; go rest
    | "--shrink=0" :: rest -> flags := "no-shrink" :: !flags; go rest
    | "--no-shrink" :: rest -> flags := "no-shrink" :: !flags; go rest
    | "--constpool" :: rest -> flags := "constpool" :: !flags; go rest
    | "--constpool=1" :: rest -> flags := "constpool" :: !flags; go rest
    | "--constpool=0" :: rest -> flags := "no-constpool" :: !flags; go rest
    | "--no-constpool" :: rest -> flags := "no-constpool" :: !flags; go rest
    | x :: rest -> pos := x :: !pos; go rest
  in
  go args;
  (!value_opts, !flags, List.rev !pos)

let opt_value opts key =
  let rec go = function [] -> None | (k, v) :: r -> if k = key then Some v else go r in
  go opts

(* Cold-build batch levers (AH, 2026-12-24; pilot A/B in
   compile-pilot-ab-20261224.md): the fork pools already refill
   dynamically, but argv order lets the largest unit start last
   and tail the whole batch (LPT scheduling fixes the tail), and
   --jobs defaulting to 1 leaves the measured batch/emit-obj win
   (-52% wall on the 15-crate subset) opt-in only.  Sorting is
   by input bytes descending (entry size is a proxy for closure
   cost), tie-broken by name so dispatch is deterministic;
   output names and summary counts are unchanged.  --no-sort
   restores argv order. *)
let sort_largest_first_by flags name_of items =
  if List.mem "no-sort" flags || List.length items < 2 then items
  else
    let size_of f =
      try (Unix.stat f).Unix.st_size with _ -> 0
    in
    items
    |> List.map (fun x -> let f = name_of x in (size_of f, f, x))
    |> List.sort (fun (sa, fa, _) (sb, fb, _) ->
           if sa <> sb then compare sb sa else compare fa fb)
    |> List.map (fun (_, _, x) -> x)

let sort_largest_first flags files =
  sort_largest_first_by flags (fun f -> f) files

(* [sla build] Exe fork pool: dispatch in the same largest-first
   order as the build-sla/build-asm batches.  Items carry their
   original index, and results are re-sorted by that index before
   linking, so dispatch order cannot change link order, object
   names (unit<idx>.o) or summary counts. *)
let sort_indexed_largest_first flags indexed =
  sort_largest_first_by flags snd indexed

(* Default batch width: online cores capped at 4.  The pilot
   showed jobs=4 emit-obj best and jobs beyond the core count
   pure contention (B4 slower than B2 under load, CPU 2.55x);
   4 also bounds peak RSS (single-unit peak ~2.3GiB measured).
   /proc/cpuinfo is the portable-enough source on the Linux
   build hosts; undetectable means sequential, never a guess. *)
let default_jobs nfiles =
  let cores =
    try
      let ic = open_in "/proc/cpuinfo" in
      let n = ref 0 in
      (try
         while true do
           let line = input_line ic in
           if String.length line >= 9
              && String.sub line 0 9 = "processor"
           then incr n
         done
       with End_of_file -> ());
      close_in ic;
      !n
    with _ -> 0
  in
  if cores <= 0 then 1 else max 1 (min (min 4 cores) nfiles)

let batch_jobs opts files =
  match opt_value opts "jobs" with
  | None -> default_jobs (List.length files)
  | Some v ->
      (match int_of_string_opt v with
       | Some n when n >= 1 -> n
       | _ ->
           Printf.eprintf "error: --jobs expects positive int\n%!";
           exit 2)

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

let do_dump_cap opts pos =
  let path = file_arg pos "dump-cap" in
  let format =
    match opt_value opts "format" with
    | Some f -> f
    | None -> if !json_mode then "json" else "text"
  in
  if format <> "text" && format <> "json" then begin
    Printf.eprintf "error: dump-cap --format expects text|json (got '%s')\n%!"
      format;
    2
  end
  else begin
    let m = Compile.load_path path in
    let rows = Cap_contract.dump_rows m in
    print_string
      (if format = "json" then Cap_contract.dump_json rows
       else Cap_contract.dump_text rows);
    flush stdout;
    if Cap_contract.dump_has_uncovered rows then 1 else 0
  end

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
  let crate_namespace =
    match opt_value opts "crate" with
    | None -> None
    | Some ns ->
        if mode <> Emit_asm.Object then begin
          Printf.eprintf "error: --crate requires --object\n%!";
          exit 2
        end;
        if not (Emit_asm.valid_crate_namespace ns) then begin
          Printf.eprintf
            "error: invalid --crate '%s' (expected [A-Za-z_][A-Za-z0-9_]*)\n%!"
            ns;
          exit 2
        end;
        Some ns
  in
  let dce =
    match
      List.find_opt
        (fun f -> String.length f > 4 && String.sub f 0 4 = "dce=")
        flags
    with
    | None -> None
    | Some f ->
        let v = String.sub f 4 (String.length f - 4) in
        (match Dce.mode_of_string v with
         | Some d -> Some d
         | None ->
             Printf.eprintf "error: --dce expects full|std|no|off (got '%s')\n%!" v;
             exit 2)
  in
  let src = Emit_asm.emit_asm ~link ~mode ?crate_namespace ?dce m in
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
  let enc_secs = ref 0.0 in
  let (code, cacheable, out_bytes, fallback, reject_bucket) =
    if emit_obj flags then begin
      (* runtime units permanently go through as (muse ruling
         66463); whole and object units encode directly, with
         as fallback on any uncovered shape.  Enforced here as
         well as at the CLI entry so no caller can bypass it *)
      if mode = Emit_asm.Runtime then begin
        Printf.eprintf
          "error: --emit-obj is whole/object-only (runtime units use as)\n%!";
        exit 2
      end;
      let enc_t0 = timing_now () in
      let enc_result = Obj_encode.encode_string_classified src in
      enc_secs := timing_now () -. enc_t0;
      match enc_result with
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
      "[timing] build-asm load_parse=%.3fs verify=%.3fs emit_asm=%.3fs write=%.3fs total=%.3fs insts=%d funcs=%d out_bytes=%d fallback=%d encode=%.3fs\n%!"
      (tt1 -. tt0) (tt2 -. tt1) (tt3 -. tt2) (tt4 -. tt3) (tt4 -. tt0)
      (Array.length m.Syntax.insts) (List.length m.Syntax.sigs)
      out_bytes fallback !enc_secs;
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
          (* Every SA_* switch in the environment is part of the
             key, not just the hand-listed ones below: emission
             reads dozens of them (SA_ALLOC_OUTLINE, the --strip
             density bundle SA_REGALLOC/SA_SLOT_SHARE/SA_IMM32_MOV/
             SA_FUNCTION_SECTIONS/... which strip_density_reexec
             injects via env after removing --strip from argv, so
             flags alone cannot distinguish the tiers), and a
             hand-maintained list silently goes stale -- a shared
             cache dir then serves the previous tier's bytes and
             the new switch looks like it does nothing (alloc
             outline, 2026-12-25).  SA_PATH/SA_STD_PATH are the
             only exclusions: they enter normalized above, and
             raw spellings would defeat that normalization.
             Irrelevant SA_* vars changing costs a miss, never a
             wrong hit.  Values are length-prefixed so no value
             can forge another entry's boundary. *)
          let sa_env_tag =
            Unix.environment ()
            |> Array.to_list
            |> List.filter_map (fun kv ->
                   match String.index_opt kv '=' with
                   | Some i when i > 3
                                 && String.sub kv 0 3 = "SA_" ->
                       let k = String.sub kv 0 i in
                       if k = "SA_PATH" || k = "SA_STD_PATH" then None
                       else
                         let v =
                           String.sub kv (i + 1)
                             (String.length kv - i - 1) in
                         Some (Printf.sprintf "%s=%d:%s" k
                                 (String.length v) v)
                   | _ -> None)
            |> List.sort_uniq String.compare
            |> String.concat ","
          in
          let tag =
            String.concat "|"
              [ fingerprint;
                (* AL: plaintext backend labels from the single
                   source, after the fingerprint and before the
                   switch list, so a version/epoch change
                   rekeys backend cache entries. *)
                Compiler_version.sa_version_label;
                Compiler_version.sa_epoch_label;
                (match opt_value opts "link" with
                 | Some v -> v | None -> "static");
                String.concat "," flags;
                Printf.sprintf "fnsize=%d/%d" (Compile.fn_size_warn ())
                  (Compile.fn_size_limit ());
                "root=" ^ Flattener.normalize_path path;
                "crate=" ^ (match opt_value opts "crate" with
                            | Some v -> v | None -> "");
                "noinline=" ^ env "SA_NO_INLINE";
                "inlsingle=" ^ env "SA_INLINE_SINGLE_CALL";
                "inlmulti=" ^ env "SA_INLINE_MULTI_CALL";
                "inlfall=" ^ env "SA_INLINE_FALLIBLE";
                "inldepth2=" ^ env "SA_INLINE_DEPTH2";
                "inlexported=" ^ env "SA_INLINE_EXPORTED";
                "inlindirect=" ^ env "SA_INLINE_INDIRECT";
                "inlmaxbody=" ^ env "SA_INLINE_MAX_BODY";
                "inlmaxadded=" ^ env "SA_INLINE_MAX_ADDED";
                "inlmaxinner=" ^ env "SA_INLINE_MAX_INNER_CALLS";
                "noconstprop=" ^ env "SA_NO_CONSTPROP";
                "noregalloc=" ^ env "SA_NO_REGALLOC";
                "noallocinline=" ^ env "SA_NO_ALLOC_INLINE";
                "noflushelide=" ^ env "SA_NO_FLUSH_ELIDE";
                "nomodifyinline=" ^ env "SA_NO_MODIFY_INLINE";
                "allocstinline=v2:" ^ env "SA_ALLOC_ST_INLINE"
                ^ "/" ^ env "SA_NO_ALLOC_ST_INLINE";
                "norel8=" ^ env "SA_NO_REL8";
                (* Every other env switch that can change emitted
                   bytes (muse 84480): the H18 density bundle is
                   injected by --strip re-exec, which strips the
                   flag itself, so without these the density tier
                   and the default tier collided on one cache
                   entry.  Pure timing/stats switches
                   (SA_PROFILE, SA_OBJ_STATS, SA_REGALLOC_TIMING,
                   census/debug prints) stay out: they do not
                   change output (SA_PIN_CENSUS is in: it forces the
                   clobber scan and can drop the fifth pin).  When
                   adding a new emit switch,
                   add it here. *)
                String.concat ","
                  (List.map
                     (fun k -> k ^ "=" ^ env k)
                     [ "SA_ABS32_K"; "SA_ALLOC_DIE";
                       "SA_COMDAT_ALL_SLA"; "SA_CONST_COMDAT";
                       "SA_CS_FRAME"; "SA_CS_MIN_GAIN";
                       "SA_CS_PRESERVE"; "SA_CS_PROMOTE"; "SA_DEAD";
                       "SA_DTLS_DEBUG"; "SA_EPI_STUB";
                       "SA_FRAME_SHRINK"; "SA_FRAME_SORT";
                       "SA_FUNCTION_SECTIONS"; "SA_IMM32_MOV";
                       "SA_IMM32_ZX"; "SA_INLINE_SLA_COPY";
                       "SA_MEMCPY_CALL"; "SA_MOVE_ELIDE";
                       "SA_MOVE_ELIDE_DLOCAL"; "SA_MOVE_ELIDE_FW";
                       "SA_MOVE_ELIDE_ZFILL"; "SA_NARROW";
                       "SA_NOFRAME"; "SA_NO_COMDAT_HELPERS";
                       "SA_PANIC_STUB"; "SA_PEEP"; "SA_PIN_CENSUS";
                       "SA_PRO_STUB";
                       "SA_PUSH_IMM"; "SA_REGALLOC";
                       "SA_REGALLOC_PROMOTE"; "SA_REGALLOC_XZ";
                       "SA_REMAT"; "SA_RETARGET_FAR"; "SA_RET_VOID";
                       "SA_RSP_FRAME"; "SA_SLOT_SHARE";
                       "SA_STRIP_DENSITY"; "SA_XCHG";
                       "SA_XMM15_ZERO"; "SA_ZERO_ELIDE";
                       "SA_ZERO_PAIR" ]);
                "sa_path=" ^ norm_env_path "SA_PATH";
                "sa_std_path=" ^ norm_env_path "SA_STD_PATH";
                "maxsrc=" ^ env "SA_MAX_SOURCE_BYTES";
                "heapmb=" ^ env "SA_HEAP_MB";
                "saenv=" ^ sa_env_tag;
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
  (match opt_value opts "crate" with
   | Some _ when List.length pos > 1 ->
       Printf.eprintf
         "error: --crate names one unit's namespace; batch units each need their own\n%!";
       exit 2
   | _ -> ());
  (if emit_obj flags then begin
     if List.mem "runtime" flags then begin
       Printf.eprintf
         "error: --emit-obj is whole/object-only (runtime units use as)\n%!";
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
      let files = sort_largest_first flags files in
      let jobs = batch_jobs opts files in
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

(* emit-runtime: synthesize the runtime unit for a set of
   --object unit .o files (AZ whole-link, 2026-12-24).  The
   runtime .sa used to be hand-written (one @extern line per
   builtin the whole program uses); at 274 crates nobody can
   maintain that list, and a missing line only surfaces as an
   undefined symbol at ld.  Here the union of undefined symbols
   across the unit objects, minus everything some unit defines
   (weak closure copies included) and minus sa_f_main (the
   entry unit's job), is partitioned by the builtin name set:
   builtins become @extern declarations in a generated runtime
   module emitted in Runtime mode; anything else is reported
   on stderr and left undefined so a missing unit still fails
   loudly at link time.  Declaration signatures are dummies --
   builtin implementation selection gates on names only, with
   two exceptions handled here: mmap is declared with its real
   6 parameters (a <=2-parameter declaration selects the demo
   compat-page form) and no main is declared (the runtime
   _start then calls sa_f_main and exits with its eax). *)
let elf_undef_defined path =
  let data = read_file path in
  let n = String.length data in
  let bad why =
    Printf.eprintf "error: emit-runtime: %s: %s\n%!" path why;
    exit 2
  in
  if n < 64 || String.sub data 0 4 <> "\x7fELF" then bad "not an ELF file";
  if data.[4] <> '\x02' then bad "not ELF64";
  if data.[5] <> '\x01' then bad "not little-endian";
  let u16 off =
    if off + 2 > n then bad "truncated ELF";
    Char.code data.[off] lor (Char.code data.[off + 1] lsl 8)
  in
  let u32 off =
    if off + 4 > n then bad "truncated ELF";
    Int32.to_int
      (Int32.logor (Int32.of_int (Char.code data.[off]))
         (Int32.shift_left
            (Int32.logor (Int32.of_int (Char.code data.[off + 1]))
               (Int32.shift_left
                  (Int32.logor (Int32.of_int (Char.code data.[off + 2]))
                     (Int32.shift_left
                        (Int32.of_int (Char.code data.[off + 3])) 8))
                  8))
            8))
  in
  let u64 off =
    if off + 8 > n then bad "truncated ELF";
    let lo = Int64.of_int32 (Int32.of_int (u32 off)) in
    let hi = Int64.of_int32 (Int32.of_int (u32 (off + 4))) in
    Int64.to_int (Int64.logor lo (Int64.shift_left hi 32))
  in
  let shoff = u64 0x28 in
  let shentsize = u16 0x3a in
  let shnum = u16 0x3c in
  if shoff = 0 || shentsize < 64 then bad "no section headers";
  let section i =
    let off = shoff + i * shentsize in
    (u32 (off + 4), u64 (off + 24), u64 (off + 32), u32 (off + 40),
     u64 (off + 56))
  in
  let undef = Hashtbl.create 64 and defined = Hashtbl.create 64 in
  for i = 0 to shnum - 1 do
    let (shtype, sh_offset, sh_size, sh_link, sh_entsize) = section i in
    if shtype = 2 (* SHT_SYMTAB *) then begin
      if sh_entsize < 24 then bad "bad symtab entry size";
      let (_, str_off, str_size, _, _) = section sh_link in
      let name_of noff =
        if noff = 0 then ""
        else begin
          let start = str_off + noff in
          if start >= str_off + str_size || start >= n then
            bad "symbol name out of range";
          let stop =
            match String.index_from_opt data start '\x00' with
            | Some j -> j
            | None -> bad "unterminated symbol name"
          in
          String.sub data start (stop - start)
        end
      in
      let count = sh_size / sh_entsize in
      for j = 0 to count - 1 do
        let off = sh_offset + j * sh_entsize in
        if off + 24 > n then bad "truncated symtab";
        let name = name_of (u32 off) in
        let bind = Char.code data.[off + 4] lsr 4 in
        let shndx = u16 (off + 6) in
        if name <> "" && (bind = 1 || bind = 2) then
          if shndx = 0 then Hashtbl.replace undef name ()
          else Hashtbl.replace defined name ()
      done
    end
  done;
  (undef, defined)

let do_emit_runtime opts _flags pos =
  match pos with
  | [] ->
      Printf.eprintf
        "error: emit-runtime needs at least one unit .o\n%!";
      2
  | _ ->
      let undef = Hashtbl.create 256 and defined = Hashtbl.create 1024 in
      List.iter
        (fun path ->
           let (u, d) = elf_undef_defined path in
           Hashtbl.iter (fun k () -> Hashtbl.replace undef k ()) u;
           Hashtbl.iter (fun k () -> Hashtbl.replace defined k ()) d)
        pos;
      let builtins = Lazy.force Emit_asm.builtin_extern_set in
      let is_builtin name =
        Hashtbl.mem builtins name
        || name = "sa_heap_alloc" || name = "sa_heap_free"
        || name = "sa_oom_die"
      in
      let wanted = ref [] and other = ref [] in
      Hashtbl.iter
        (fun name () ->
           if name <> "sa_f_main" && not (Hashtbl.mem defined name) then
             if is_builtin name then wanted := name :: !wanted
             else other := name :: !other)
        undef;
      let wanted = List.sort compare !wanted in
      let other = List.sort compare !other in
      let src =
        String.concat ""
          (List.map
             (fun name ->
                if name = "mmap" then
                  "@extern mmap(a: i64, b: i64, c: i64, d: i64, \
                   e: i64, f: i64) -> i64\n"
                else Printf.sprintf "@extern %s(x: i64) -> i64\n" name)
             wanted)
      in
      let link =
        match opt_value opts "link" with
        | None | Some "static" -> Emit_asm.Static
        | Some "dynamic" -> Emit_asm.Dynamic
        | Some other_link ->
            Printf.eprintf "error: unknown --link '%s' (static|dynamic)\n%!"
              other_link;
            exit 2
      in
      let m = Compile.load_source ~filename:"<emit-runtime>" src in
      ignore (Compile.verify m);
      let asm = Emit_asm.emit_asm ~link ~mode:Emit_asm.Runtime m in
      (match opt_value opts "o" with
       | Some out -> write_file out asm
       | None -> print_string asm);
      Printf.eprintf
        "[emit-runtime] units=%d builtins=%d unresolved_nonbuiltin=%d\n%!"
        (List.length pos) (List.length wanted) (List.length other);
      List.iter
        (fun name ->
           Printf.eprintf
             "[emit-runtime] unresolved (not a builtin, left for ld): %s\n%!"
             name)
        other;
      0

(* build-sla: SLA -> SA -> asm/.o in one process.  The cold
   whole-program path (274-crate ococ corpus): previously the
   frontend lived only in the test binary (--dump-sa, one file,
   SA text to stdout) and the backend batch consumed .sa files,
   so a cold build paid two process spawns per unit plus SA
   text landing on disk (57MB per 15 large crates in the
   2026-12-24 pilot) before build-asm --emit-obj could run.
   Here the SA text never leaves memory: compile_to_sa feeds
   Compile.load_source, verify and Emit_asm run in-process,
   and --object --emit-obj writes the .o straight from
   Obj_encode (fallback to as, same contract as build-asm).
   Cold by default (AH): on @import crates the definition
   cache mints nothing and measured +75% frontend time in the
   pilot A/B, so with no SLA_DEFCACHE in the environment this
   command turns it off; --cold/--defcache force either way,
   an explicit environment value is honored.  Batch dispatch
   is largest-first with default jobs = cores capped at 4
   (sort_largest_first / batch_jobs above).
   No --cache-dir: content caching stays build-asm's job. *)
let replace_sla_extension path ext =
  let n = String.length path in
  if n > 4 && String.sub path (n - 4) 4 = ".sla" then
    String.sub path 0 (n - 4) ^ ext
  else path ^ ext

let do_build_sla_one opts flags path =
  let tt0 = Unix.gettimeofday () in
  try
    let src = read_file path in
    let sa = Sla_frontend.compile_to_sa ~filename:path src in
    let tt1 = Unix.gettimeofday () in
    let m =
      Compile.load_source
        ~filename:(replace_sla_extension path ".sa") sa
    in
    let _gas = Compile.verify m in
    let tt2 = Unix.gettimeofday () in
    let mode =
      if List.mem "object" flags then Emit_asm.Object
      else Emit_asm.Whole
    in
    (* BL crate mangling: an SLA crate unit is self-contained
       (its @import closure is spliced in), so ordinary
       definitions are crate-internal and get the crate
       namespace in object mode; @export (extern/@no_mangle)
       and main keep the bare ABI.  --crate overrides the
       namespace derived from the entry path. *)
    let crate_namespace =
      match (mode, opt_value opts "crate") with
      | (Emit_asm.Object, Some ns) ->
          if not (Emit_asm.valid_crate_namespace ns) then begin
            Printf.eprintf
              "error: invalid --crate '%s' (expected [A-Za-z_][A-Za-z0-9_]*)\n%!"
              ns;
            exit 2
          end;
          Some ns
      | (Emit_asm.Object, None) ->
          Some (Emit_asm.crate_namespace_of_path path)
      | (_, Some _) ->
          Printf.eprintf "error: --crate requires --object\n%!";
          exit 2
      | (_, None) -> None
    in
    let asm =
      Emit_asm.emit_asm ~link:Emit_asm.Static ~mode ?crate_namespace m
    in
    let tt3 = Unix.gettimeofday () in
    let out =
      match (opt_value opts "o", opt_value opts "out-dir") with
      | Some o, _ -> o
      | None, Some dir ->
          Filename.concat dir
            (Filename.basename
               (replace_sla_extension path (out_extension flags)))
      | None, None -> replace_sla_extension path (out_extension flags)
    in
    let (code, reject_bucket, out_bytes) =
      if emit_obj flags then
        match Obj_encode.encode_string_classified asm with
        | Ok bytes ->
            write_file out bytes;
            (0, None, String.length bytes)
        | Error rj ->
            let code = assemble_fallback asm out rj.Obj_encode.rj_why in
            let bytes = try (Unix.stat out).Unix.st_size with _ -> 0 in
            (code, Some rj.Obj_encode.rj_bucket, bytes)
      else begin
        write_file out asm;
        (0, None, String.length asm)
      end
    in
    let tt4 = Unix.gettimeofday () in
    if !timing_mode then
      Printf.eprintf
        "[timing] build-sla %s frontend=%.3fs parse_verify=%.3fs emit_asm=%.3fs write=%.3fs total=%.3fs sa_bytes=%d asm_bytes=%d out_bytes=%d fallback=%d\n%!"
        path (tt1 -. tt0) (tt2 -. tt1) (tt3 -. tt2) (tt4 -. tt3)
        (tt4 -. tt0) (String.length sa) (String.length asm) out_bytes
        (match reject_bucket with Some _ -> 1 | None -> 0);
    (code, reject_bucket, String.length sa, String.length asm, out_bytes)
  with
  | Sla_error.Error (span, msg) ->
      Printf.eprintf "%s\n%!" (Sla_error.format ~filename:path (span, msg));
      (2, None, 0, 0, 0)
  | Trap.Trap_exn r ->
      Printf.eprintf "%s: " path;
      print_trap r;
      (1, None, 0, 0, 0)
  | Emit_asm.Emit_error msg ->
      Printf.eprintf "error: build-sla %s: %s\n%!" path msg;
      (1, None, 0, 0, 0)
  | Sys_error msg ->
      Printf.eprintf "error: build-sla %s: %s\n%!" path msg;
      (1, None, 0, 0, 0)

let do_build_sla opts flags pos =
  (match opt_value opts "crate" with
   | Some _ when List.length pos > 1 ->
       Printf.eprintf
         "error: --crate names one unit's namespace; batch units derive theirs from their paths\n%!";
       exit 2
   | _ -> ());
  if List.mem "runtime" flags then begin
    Printf.eprintf
      "error: build-sla has no --runtime (runtime units are .sa extern decls; use build-asm)\n%!";
    exit 2
  end;
  (* --emit-obj without --object encodes the whole program
     (runtime included) straight to .o; fallback to as on any
     uncovered shape, same as object mode *)
  (match opt_value opts "link" with
   | None | Some "static" -> ()
   | Some other ->
       Printf.eprintf
         "error: build-sla is static-only (--link=%s unsupported)\n%!" other;
       exit 2);
  (match opt_value opts "cache-dir" with
   | Some _ ->
       Printf.eprintf
         "error: build-sla has no --cache-dir (content cache is build-asm's; --cold is the cold path)\n%!";
       exit 2
   | None -> ());
  (* Cold by default (AH): on @import crates the definition
     cache mints nothing and costs +75% frontend time (pilot
     A/B, 15/15 fallback-whole), so a build-sla invocation with
     no cache opinion must not pay it.  An explicit SLA_DEFCACHE
     in the environment is the caller's opinion and is honored;
     --defcache forces it on, --cold forces it off. *)
  (match (List.mem "cold" flags, List.mem "defcache" flags) with
   | (true, true) ->
       Printf.eprintf "error: --cold and --defcache are exclusive\n%!";
       exit 2
   | (true, false) -> Unix.putenv "SLA_DEFCACHE" "0"
   | (false, true) -> Unix.putenv "SLA_DEFCACHE" "1"
   | (false, false) ->
       (match Sys.getenv_opt "SLA_DEFCACHE" with
        | Some _ -> ()
        | None -> Unix.putenv "SLA_DEFCACHE" "0"));
  match pos with
  | [] -> ignore (file_arg pos "build-sla"); 2
  | [ single ] when opt_value opts "jobs" = None ->
      let (code, _, _, _, _) = do_build_sla_one opts flags single in
      code
  | files ->
      (match opt_value opts "o" with
       | Some _ ->
           Printf.eprintf
             "error: -o is single-file only; batch mode needs --out-dir\n%!";
           exit 2
       | None -> ());
      let out_dir =
        match opt_value opts "out-dir" with
        | Some dir -> dir
        | None ->
            Printf.eprintf "error: build-sla batch requires --out-dir\n%!";
            exit 2
      in
      (try Unix.mkdir out_dir 0o755
       with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
      (* Flat out-dir: two units with the same basename would
         silently overwrite each other, so refuse loudly. *)
      let seen = Hashtbl.create 64 in
      List.iter
        (fun f ->
           let base =
             Filename.basename
               (replace_sla_extension f (out_extension flags))
           in
           match Hashtbl.find_opt seen base with
           | Some prev ->
               Printf.eprintf
                 "error: build-sla output collision: %s and %s both write %s\n%!"
                 prev f base;
               exit 2
           | None -> Hashtbl.replace seen base f)
        files;
      let files = sort_largest_first flags files in
      let jobs = batch_jobs opts files in
      let t0 = Unix.gettimeofday () in
      let failures = ref 0 in
      let direct_units = ref 0 and fb_units = ref 0 in
      let fb_buckets : (string, int) Hashtbl.t = Hashtbl.create 16 in
      let sa_total = ref 0 and asm_total = ref 0 and out_total = ref 0 in
      let record (code, reject_bucket, sa_b, asm_b, out_b) =
        if code <> 0 then incr failures
        else begin
          sa_total := !sa_total + sa_b;
          asm_total := !asm_total + asm_b;
          out_total := !out_total + out_b;
          match reject_bucket with
          | None -> if emit_obj flags then incr direct_units
          | Some bucket ->
              incr fb_units;
              let prev =
                match Hashtbl.find_opt fb_buckets bucket with
                | Some n -> n | None -> 0
              in
              Hashtbl.replace fb_buckets bucket (prev + 1)
        end
      in
      if jobs <= 1 then
        List.iter (fun f -> record (do_build_sla_one opts flags f)) files
      else begin
        (* Fork pool, one outcome line per child over a pipe:
           "ok <direct|fallback> <sa> <asm> <out> [bucket]" or
           "fail".  A child that dies without writing counts as
           a failure, never silently dropped. *)
        let pending = ref files in
        let running = ref [] in
        let reap () =
          let (pid, status) = Unix.wait () in
          let fd =
            match List.assoc_opt pid !running with
            | Some fd -> fd
            | None -> Unix.stdin
          in
          running := List.remove_assoc pid !running;
          let buf = Bytes.create 512 in
          let n = try Unix.read fd buf 0 512 with _ -> 0 in
          (try Unix.close fd with _ -> ());
          let line = String.trim (Bytes.sub_string buf 0 n) in
          let exited_ok =
            match status with Unix.WEXITED 0 -> true | _ -> false
          in
          match String.split_on_char ' ' line with
          | "ok" :: kind :: sa_b :: asm_b :: out_b :: bucket_parts
            when exited_ok ->
              let int_or_0 s =
                match int_of_string_opt s with Some v -> v | None -> 0
              in
              record
                (0,
                 (if kind = "fallback" then
                    Some (String.concat " " bucket_parts)
                  else None),
                 int_or_0 sa_b, int_or_0 asm_b, int_or_0 out_b)
          | _ -> record (1, None, 0, 0, 0)
        in
        while !pending <> [] || !running <> [] do
          while !pending <> [] && List.length !running < jobs do
            let f = List.hd !pending in
            pending := List.tl !pending;
            let (rd, wr) = Unix.pipe () in
            Unix.set_close_on_exec rd;
            match Unix.fork () with
            | 0 ->
                Unix.close rd;
                let (code, reject_bucket, sa_b, asm_b, out_b) =
                  try do_build_sla_one opts flags f
                  with _ -> (1, None, 0, 0, 0)
                in
                let line =
                  if code <> 0 then "fail\n"
                  else
                    match reject_bucket with
                    | None ->
                        Printf.sprintf "ok direct %d %d %d\n" sa_b asm_b
                          out_b
                    | Some bucket ->
                        Printf.sprintf "ok fallback %d %d %d %s\n" sa_b
                          asm_b out_b bucket
                in
                ignore
                  (Unix.write wr (Bytes.of_string line) 0
                     (String.length line));
                Unix.close wr;
                flush stdout; flush stderr;
                Unix._exit code
            | pid ->
                Unix.close wr;
                running := (pid, rd) :: !running
          done;
          if !running <> [] then reap ()
        done
      end;
      Printf.eprintf
        "[build-sla] files=%d jobs=%d direct=%d fallback=%d failures=%d sa_bytes=%d asm_bytes=%d out_bytes=%d total=%.3fs\n%!"
        (List.length files) jobs !direct_units !fb_units !failures
        !sa_total !asm_total !out_total (Unix.gettimeofday () -. t0);
      let buckets =
        Hashtbl.fold (fun k v acc -> (k, v) :: acc) fb_buckets []
        |> List.sort (fun (_, a) (_, b) -> compare b a)
      in
      List.iter
        (fun (bucket, n) ->
           Printf.eprintf "[build-sla] reject %d %s\n%!" n bucket)
        buckets;
      if !failures > 0 then 1 else 0

(* sla build: user-facing build over the same in-process path
   as build-sla, one step further -- it links an executable.

     sla build hello.sla            single file -> ./hello
     sla build a.sla b.sla -o prog  multi-unit (object mode +
                                    synthesized runtime unit)
     sla build [dir]                project: sa.mod / sla.toml /
                                    sla.mod found upward from dir
                                    (default cwd), entry
                                    src/main.sla (or main.sla, or
                                    manifest entry/units), output
                                    <root>/target/<name>

   The SA text never lands on disk: compile_to_sa feeds
   Compile.load_source in memory exactly as build-sla does.
   The asm text does not land either: it is piped to
   `as -o unit.o -` on stdin.  Only the intermediate .o files
   (in a private temp dir, removed after linking) and the
   final executable touch disk.  --keep-sa / --keep-asm are
   the explicit opt-in to also write those texts beside the
   output; --emit sa|asm writes just that text (single unit).

   Multi-unit: each .sla compiles in object mode; the runtime
   unit is synthesized in memory from the builtin names the
   units' asm references but does not define (declared as
   @extern lines, Emit_asm Runtime mode), so no runtime.sa
   file is needed either.  Cross-unit calls use the ordinary
   `extern fn helper() -> i32;` declaration in the caller.

   Cold by default, same contract as build-sla (defcache off
   unless SLA_DEFCACHE is set or --defcache).  Static only. *)

let build_mkdir_p dir =
  let rec go d =
    if d = "" || d = "." || d = "/" then ()
    else if Sys.file_exists d then ()
    else begin
      go (Filename.dirname d);
      try Unix.mkdir d 0o755
      with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go dir

let build_run ?stdin_text argv =
  (* Run argv, optionally feeding stdin_text on stdin (the asm
     pipe).  Returns the exit code; 127 if exec fails. *)
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  try
    match stdin_text with
    | None ->
        (match Unix.fork () with
         | 0 ->
             (try Unix.execvp argv.(0) argv with _ -> Unix._exit 127)
         | pid ->
             (match Unix.waitpid [] pid with
              | (_, Unix.WEXITED n) -> n
              | _ -> 1))
    | Some text ->
        let (rd, wr) = Unix.pipe () in
        (match Unix.fork () with
         | 0 ->
             Unix.close wr;
             Unix.dup2 rd Unix.stdin;
             Unix.close rd;
             (try Unix.execvp argv.(0) argv with _ -> Unix._exit 127)
         | pid ->
             Unix.close rd;
             let bytes = Bytes.of_string text in
             let len = Bytes.length bytes in
             let rec write_all off =
               if off < len then
                 match Unix.write wr bytes off (len - off) with
                 | n -> write_all (off + n)
                 | exception Unix.Unix_error (Unix.EINTR, _, _) ->
                     write_all off
                 | exception Unix.Unix_error (Unix.EPIPE, _, _) -> ()
             in
             write_all 0;
             Unix.close wr;
             (match Unix.waitpid [] pid with
              | (_, Unix.WEXITED n) -> n
              | _ -> 1))
  with Unix.Unix_error (e, _, _) ->
    Printf.eprintf "error: build: cannot run %s: %s\n%!" argv.(0)
      (Unix.error_message e);
    127

let build_asm_to_obj ~debug ~label asm dest =
  (* Final in-memory path (BEAR alignment): direct in-process
     Obj_encode core; only on classified rejection fall back to
     `as` fed on stdin (asm still never lands), with a loud
     fallback marker.  Returns (code, fell_back).
     --debug: DWARF needs the external assembler, so route via
     `as --gdwarf-5` on stdin and mark debug=as-gdwarf; symbols
     are kept (no strip). *)
  if debug then begin
    Printf.eprintf "[build] debug=as-gdwarf unit=%s\n%!" label;
    (build_run ~stdin_text:asm
       [| "as"; "--gdwarf-5"; "-o"; dest; "-" |], false)
  end
  else
    match Obj_encode.encode_string_classified asm with
    | Ok bytes -> write_file dest bytes; (0, false)
    | Error rj ->
        Printf.eprintf
          "[build] fallback=as unit=%s bucket=%s why=%s\n%!"
          label rj.Obj_encode.rj_bucket rj.Obj_encode.rj_why;
        (build_run ~stdin_text:asm [| "as"; "-o"; dest; "-" |], true)

let build_compile_unit ?(debug_sa_dir = None) ?crate_namespace mode path =
  (* (code, sa_text, asm_text).  SA stays in memory
     (load_source) in release and --debug alike (user
     2026-12-25); a .sa file is written only by the explicit
     --dump-sa path in do_build, never implicitly. *)
  try
    let src = read_file path in
    let sa = Sla_frontend.compile_to_sa ~filename:path src in
    let m =
      match debug_sa_dir with
      | None ->
          Compile.load_source
            ~filename:(replace_sla_extension path ".sa") sa
      | Some dir ->
          let stem =
            let base = Filename.basename path in
            if Util.ends_with base ".sla" then
              String.sub base 0 (String.length base - 4)
            else base
          in
          let sa_path = Filename.concat dir (stem ^ ".sa") in
          write_file sa_path sa;
          Compile.load_path sa_path
    in
    let _gas = Compile.verify m in
    let asm =
      Emit_asm.emit_asm ~link:Emit_asm.Static ~mode ?crate_namespace m
    in
    (0, sa, asm)
  with
  | Sla_error.Error (span, msg) ->
      Printf.eprintf "%s\n%!" (Sla_error.format ~filename:path (span, msg));
      (2, "", "")
  | Trap.Trap_exn r ->
      Printf.eprintf "%s: " path;
      print_trap r;
      (1, "", "")
  | Emit_asm.Emit_error msg ->
      Printf.eprintf "error: build %s: %s\n%!" path msg;
      (1, "", "")
  | Sys_error msg ->
      Printf.eprintf "error: build %s: %s\n%!" path msg;
      (1, "", "")

(* Framed backend client (BEAR alignment, B route agreed
   2026-12-26): [sla build --framed] pipes each unit's SA text
   to a BEAR framed backend process
   ([build-obj-stdin --framed -o -]) as
   [SAUNIT1 <sa_version> <crate_len> <name_len> <src_len>\n
    <crate><name><src>] where the crate field carries the
   frontend-derived crate namespace
   ([Emit_asm.crate_namespace_of_path], the exact namespace
   build-sla --object mangles with) and the backend uses it
   verbatim as the namespace -- it must not hash it again.
   Replies are [SAOBJ1 <sa_version> <crate_len> <name_len>
   <obj_len> <fallback>\n<crate><name><obj>]; version, crate
   and name are verified per unit and any mismatch refuses
   loudly (never consume a foreign stream).  sa_version is
   the SA protocol stamp [sa=<version>+epoch1]; its epoch is
   the framed protocol generation, not the cache epoch.
   Opt-in only (default off): the in-process path stays the
   default until the backend verbatim-namespace branch is
   merged and byte-equivalence with build-sla --object is
   proven; the backend binary comes from --framed-backend
   or SLA_FRAMED_BACKEND, never guessed.  Units are sent in
   small chunks (one backend process per chunk) so neither
   direction can deadlock on pipe capacity and peak memory
   stays bounded on large batches. *)
let framed_sa_version = "sa=" ^ Compiler_version.version ^ "+epoch1"

let framed_run_chunk backend units =
  (* units: (crate, name, sa) list.  Returns
     (code, (crate, name, obj, fallback) list). *)
  let stream = Buffer.create 65536 in
  List.iter
    (fun (crate, name, sa) ->
       Buffer.add_string stream
         (Printf.sprintf "SAUNIT1 %s %d %d %d\n" framed_sa_version
            (String.length crate) (String.length name)
            (String.length sa));
       Buffer.add_string stream crate;
       Buffer.add_string stream name;
       Buffer.add_string stream sa)
    units;
  let payload = Buffer.contents stream in
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let (in_rd, in_wr) = Unix.pipe () in
  let (out_rd, out_wr) = Unix.pipe () in
  match Unix.fork () with
  | 0 ->
      (try
         Unix.close in_wr;
         Unix.close out_rd;
         Unix.dup2 in_rd Unix.stdin;
         Unix.dup2 out_wr Unix.stdout;
         Unix.close in_rd;
         Unix.close out_wr;
         Unix.execvp backend
           [| backend; "build-obj-stdin"; "--framed"; "-o"; "-" |]
       with _ -> Unix._exit 127)
  | pid ->
      Unix.close in_rd;
      Unix.close out_wr;
      let writer =
        match Unix.fork () with
        | 0 ->
            Unix.close out_rd;
            let bytes = Bytes.of_string payload in
            let len = Bytes.length bytes in
            let rec write_all off =
              if off < len then
                match Unix.write in_wr bytes off (len - off) with
                | n -> write_all (off + n)
                | exception Unix.Unix_error (Unix.EINTR, _, _) ->
                    write_all off
                | exception Unix.Unix_error (Unix.EPIPE, _, _) -> ()
            in
            write_all 0;
            (try Unix.close in_wr with _ -> ());
            Unix._exit 0
        | wpid -> wpid
      in
      Unix.close in_wr;
      let buf = Buffer.create 65536 in
      let chunk = Bytes.create 65536 in
      (try
         while true do
           let n = Unix.read out_rd chunk 0 65536 in
           if n = 0 then raise Exit;
           Buffer.add_subbytes buf chunk 0 n
         done
       with Exit | Unix.Unix_error _ -> ());
      (try Unix.close out_rd with _ -> ());
      let (_, status) = Unix.waitpid [] pid in
      (try ignore (Unix.waitpid [] writer) with _ -> ());
      let code =
        match status with Unix.WEXITED n -> n | _ -> 1
      in
      if code <> 0 then (code, [])
      else begin
        let data = Buffer.contents buf in
        let total = String.length data in
        let pos = ref 0 in
        let objs = ref [] in
        let bad msg =
          Printf.eprintf "error: build --framed: %s\n%!" msg;
          raise Exit
        in
        (try
           while !pos < total do
             let nl =
               match String.index_from_opt data !pos '\n' with
               | Some i -> i
               | None -> bad "truncated SAOBJ1 header"
             in
             let header = String.sub data !pos (nl - !pos) in
             (match String.split_on_char ' ' header with
              | [ "SAOBJ1"; ver; cl; nl2; ol; fb ] ->
                  if ver <> framed_sa_version then
                    bad
                      (Printf.sprintf
                         "SA version mismatch: backend replied %s, frontend sent %s; refusing stream"
                         ver framed_sa_version);
                  let cl = int_of_string cl
                  and nl2 = int_of_string nl2
                  and ol = int_of_string ol
                  and fb = int_of_string fb in
                  let start = nl + 1 in
                  if cl < 0 || nl2 < 0 || ol < 0
                     || start + cl + nl2 + ol > total
                  then bad "truncated SAOBJ1 frame";
                  let crate = String.sub data start cl in
                  let name = String.sub data (start + cl) nl2 in
                  let obj = String.sub data (start + cl + nl2) ol in
                  objs := (crate, name, obj, fb) :: !objs;
                  pos := start + cl + nl2 + ol
              | _ -> bad ("bad SAOBJ1 header: " ^ header))
           done;
           (0, List.rev !objs)
         with
         | Exit -> (1, [])
         | Failure _ -> (1, []))
      end

let build_framed_objs backend units =
  (* Frontend-compile each unit to SA (in memory), derive its
     crate namespace from the entry path (B route: the
     namespace itself travels in the crate field), and pipe
     framed chunks to the backend.  Returns
     (code, (path, sa, obj, fallback) list) in unit order;
     code <> 0 on the first failure, loudly. *)
  let compiled = ref [] in
  let failure = ref 0 in
  List.iter
    (fun path ->
       if !failure = 0 then
         try
           let src = read_file path in
           let sa = Sla_frontend.compile_to_sa ~filename:path src in
           let crate = Emit_asm.crate_namespace_of_path path in
           let name =
             Filename.basename (replace_sla_extension path ".sa")
           in
           compiled := (path, crate, name, sa) :: !compiled
         with
         | Sla_error.Error (span, msg) ->
             Printf.eprintf "%s\n%!"
               (Sla_error.format ~filename:path (span, msg));
             failure := 2
         | Trap.Trap_exn r ->
             Printf.eprintf "%s: " path;
             print_trap r;
             failure := 1
         | Sys_error msg ->
             Printf.eprintf "error: build %s: %s\n%!" path msg;
             failure := 1)
    units;
  if !failure <> 0 then (!failure, [])
  else begin
    let compiled = List.rev !compiled in
    let rec chunks acc cur cur_bytes = function
      | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
      | ((_, _, _, sa) as u) :: rest ->
          let n = String.length sa in
          if cur <> [] && cur_bytes + n > 4194304 then
            chunks (List.rev cur :: acc) [ u ] n rest
          else chunks acc (u :: cur) (cur_bytes + n) rest
    in
    let results = ref [] in
    let code = ref 0 in
    List.iter
      (fun chunk ->
         if !code = 0 then begin
           let frames =
             List.map (fun (_, crate, name, sa) -> (crate, name, sa)) chunk
           in
           let (rc, objs) = framed_run_chunk backend frames in
           if rc <> 0 then begin
             Printf.eprintf
               "error: build --framed: backend %s exited %d\n%!"
               backend rc;
             code := rc
           end
           else if List.length objs <> List.length chunk then begin
             Printf.eprintf
               "error: build --framed: backend replied %d objects for %d units\n%!"
               (List.length objs) (List.length chunk);
             code := 1
           end
           else
             List.iter2
               (fun (path, crate, name, sa) (rcrate, rname, obj, fb) ->
                  if rcrate <> crate || rname <> name then begin
                    Printf.eprintf
                      "error: build --framed: reply identity mismatch for %s (crate %s/%s name %s/%s)\n%!"
                      path rcrate crate rname name;
                    code := 1
                  end
                  else results := (path, sa, obj, fb) :: !results)
               chunk objs
         end)
      (chunks [] [] 0 compiled);
    (!code, List.rev !results)
  end


let build_builtin_set =
  lazy
    (let set = Hashtbl.create 2048 in
     String.split_on_char '\n' Emit_asm.builtin_externs_raw
     |> List.iter (fun line ->
            String.split_on_char ' ' line
            |> List.iter (fun w ->
                   if w <> "" then Hashtbl.replace set w ()));
     set)

let build_undefined_builtins asm =
  (* Builtin names referenced by the asm but not defined in it.
     Token scan (idents only); a name inside a comment or string
     may over-declare a runtime builtin, which is harmless --
     the runtime unit just carries an unused implementation.
     Defined labels (name: / .set name,) are excluded. *)
  let builtins = Lazy.force build_builtin_set in
  let defined = Hashtbl.create 256 in
  let is_ident c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c = '_' || c = '.'
  in
  List.iter
    (fun line ->
       let t = String.trim line in
       let n = String.length t in
       if n > 1 && t.[n - 1] = ':' then begin
         let name = String.sub t 0 (n - 1) in
         if String.for_all is_ident name then
           Hashtbl.replace defined name ()
       end
       else if Util.starts_with t ".set " then begin
         let rest = String.sub t 5 (n - 5) in
         match String.index_opt rest ',' with
         | Some i ->
             Hashtbl.replace defined (String.trim (String.sub rest 0 i)) ()
         | None -> ()
       end)
    (String.split_on_char '\n' asm);
  let found = Hashtbl.create 64 in
  let n = String.length asm in
  let i = ref 0 in
  while !i < n do
    if is_ident asm.[!i] then begin
      let start = !i in
      while !i < n && is_ident asm.[!i] do incr i done;
      let tok = String.sub asm start (!i - start) in
      if Hashtbl.mem builtins tok && not (Hashtbl.mem defined tok) then
        Hashtbl.replace found tok ()
    end
    else incr i
  done;
  Hashtbl.fold (fun k () acc -> k :: acc) found []
  |> List.sort String.compare

let build_runtime_asm undef =
  (* Synthesize the runtime unit in memory: one @extern line
     per referenced builtin, Runtime-mode emit (global builtin
     implementations + _start).  No runtime.sa on disk. *)
  let decls =
    match undef with
    | [] -> "@extern sa_print_bytes() -> void\n"
    | names ->
        String.concat ""
          (List.map (fun name -> "@extern " ^ name ^ "() -> void\n") names)
  in
  let m = Compile.load_source ~filename:"<sla-build-runtime>.sa" decls in
  let _gas = Compile.verify m in
  Emit_asm.emit_asm ~link:Emit_asm.Static ~mode:Emit_asm.Runtime m

let build_stem path =
  let base = Filename.basename path in
  if Util.ends_with base ".sla" then
    String.sub base 0 (String.length base - 4)
  else if Util.ends_with base ".rt" then
    String.sub base 0 (String.length base - 3)
  else base

(* Manifest: config.toml is the canonical project file
   (user 2026-12-25); sa.mod (package "name") and
   sla.toml / sla.mod stay as compat.  Recognised keys:
   name/package, entry/main/bin, units = ["a.sla", ...],
   debug = true|false, sla_version = "x.y.z", sla_epoch = N. *)
let build_parse_manifest path =
  let name = ref None and entry = ref None and units = ref [] in
  let debug = ref false and expect_version = ref None in
  let expect_epoch = ref None in
  let quoted s =
    match String.index_opt s '"' with
    | None -> None
    | Some a ->
        (match String.index_from_opt s (a + 1) '"' with
         | None -> None
         | Some b -> Some (String.sub s (a + 1) (b - a - 1)))
  in
  let all_quoted s =
    let rec go i acc =
      match String.index_from_opt s i '"' with
      | None -> List.rev acc
      | Some a ->
          (match String.index_from_opt s (a + 1) '"' with
           | None -> List.rev acc
           | Some b ->
               go (b + 1) (String.sub s (a + 1) (b - a - 1) :: acc))
    in
    go 0 []
  in
  let text = try read_file path with _ -> "" in
  List.iter
    (fun line ->
       let t = String.trim line in
       let key_value key =
         if Util.starts_with t key then
           let rest =
             String.trim
               (String.sub t (String.length key)
                  (String.length t - String.length key))
           in
           let rest =
             if Util.starts_with rest "=" then
               String.trim (String.sub rest 1 (String.length rest - 1))
             else rest
           in
           quoted rest
         else None
       in
       (match key_value "package" with
        | Some v -> name := Some v
        | None -> ());
       (match key_value "name" with
        | Some v -> name := Some v
        | None -> ());
       List.iter
         (fun key ->
            match key_value key with
            | Some v -> entry := Some v
            | None -> ())
         [ "entry"; "main"; "bin" ];
       if Util.starts_with t "units" then
         units :=
           List.filter (fun s -> Util.ends_with s ".sla") (all_quoted t);
       if Util.starts_with t "debug" then begin
         let rest = String.trim (String.sub t 5 (String.length t - 5)) in
         let rest =
           if Util.starts_with rest "=" then
             String.trim (String.sub rest 1 (String.length rest - 1))
           else rest
         in
         if rest = "true" then debug := true
         else if rest = "false" then debug := false
       end;
       (match key_value "sla_version" with
        | Some v -> expect_version := Some v
        | None -> ());
       if Util.starts_with t "sla_epoch" then begin
         let rest =
           String.trim (String.sub t 9 (String.length t - 9))
         in
         let rest =
           if Util.starts_with rest "=" then
             String.trim (String.sub rest 1 (String.length rest - 1))
           else rest
         in
         (match int_of_string_opt rest with
          | Some v -> expect_epoch := Some v
          | None -> ())
       end)
    (String.split_on_char '\n' text);
  (!name, !entry, !units, !debug, !expect_version, !expect_epoch)

let build_find_project start_dir =
  (* (root, manifest_path option) searching upward; a directory
     with src/main.sla or main.sla but no manifest is its own
     project root. *)
  let manifest_names = [ "config.toml"; "sa.mod"; "sla.toml"; "sla.mod" ] in
  let rec up dir =
    let manifest =
      List.find_map
        (fun n ->
           let p = Filename.concat dir n in
           if Sys.file_exists p then Some p else None)
        manifest_names
    in
    match manifest with
    | Some p -> Some (dir, Some p)
    | None ->
        let parent = Filename.dirname dir in
        if parent = dir then None else up parent
  in
  let start =
    let joined =
      if Filename.is_relative start_dir then
        Filename.concat (Sys.getcwd ()) start_dir
      else start_dir
    in
    if Util.ends_with joined "/." then
      String.sub joined 0 (String.length joined - 2)
    else joined
  in
  match up start with
  | Some _ as hit -> hit
  | None ->
      if Sys.file_exists (Filename.concat start "src/main.sla")
         || Sys.file_exists (Filename.concat start "main.sla")
      then Some (start, None)
      else None

let build_resolve_project start_dir =
  (* (units, default_out, project_name) or exit 2 loudly. *)
  match build_find_project start_dir with
  | None ->
      Printf.eprintf
        "error: build: no project found from %s (looked upward for config.toml [sa.mod/sla.toml compat], and for src/main.sla)\n%!"
        start_dir;
      exit 2
  | Some (root, manifest) ->
      let (mname, mentry, munits, mdebug, mver, mepoch) =
        match manifest with
        | Some p -> build_parse_manifest p
        | None -> (None, None, [], false, None, None)
      in
      let name =
        match mname with
        | Some n when n <> "" -> Filename.basename n
        | _ ->
            let base = Filename.basename root in
            if base = "" || base = "/" then "app" else base
      in
      let units =
        if munits <> [] then
          List.map (fun u -> Filename.concat root u) munits
        else
          let entry =
            match mentry with
            | Some e -> Filename.concat root e
            | None ->
                let src_main = Filename.concat root "src/main.sla" in
                if Sys.file_exists src_main then src_main
                else Filename.concat root "main.sla"
          in
          [ entry ]
      in
      List.iter
        (fun u ->
           if not (Sys.file_exists u) then begin
             Printf.eprintf "error: build: project unit not found: %s\n%!" u;
             exit 2
           end)
        units;
      (units, Filename.concat (Filename.concat root "target") name, name,
       mdebug, mver, mepoch)

let do_build opts flags pos =
  if List.mem "debug" flags && List.mem "strip" flags then begin
    Printf.eprintf "error: build --debug and --strip are exclusive\n%!";
    exit 2
  end;
  (* Version/epoch gate (BEAR alignment): expectations from
     config.toml sla_version/sla_epoch or SLA_EXPECT_VERSION /
     SLA_EXPECT_EPOCH env; mismatch refuses loudly, never
     falls back to disk or a stale cache.  The defcache key
     already carries sla_version+sla_epoch in its envtag
     (Sla_def_cache.envtag_sla), so a version move orphans
     old entries instead of false-hitting. *)
  let check_version expect_version expect_epoch =
    let ev =
      match expect_version with
      | Some _ as v -> v
      | None -> Sys.getenv_opt "SLA_EXPECT_VERSION"
    in
    let ee =
      match expect_epoch with
      | Some _ as v -> v
      | None ->
          (match Sys.getenv_opt "SLA_EXPECT_EPOCH" with
           | Some t -> int_of_string_opt t
           | None -> None)
    in
    (match ev with
     | Some v when v <> Sla_def_cache.sla_version ->
         Printf.eprintf
           "error: build: sla_version mismatch: project expects %s, compiler is %s+epoch%d\n%!"
           v Sla_def_cache.sla_version Sla_def_cache.sla_cache_epoch;
         exit 2
     | _ -> ());
    (match ee with
     | Some e when e <> Sla_def_cache.sla_cache_epoch ->
         Printf.eprintf
           "error: build: sla_epoch mismatch: project expects %d, compiler is %s+epoch%d\n%!"
           e Sla_def_cache.sla_version Sla_def_cache.sla_cache_epoch;
         exit 2
     | _ -> ())
  in
  (match opt_value opts "link" with
   | None | Some "static" -> ()
   | Some other ->
       Printf.eprintf
         "error: build is static-only (--link=%s unsupported)\n%!" other;
       exit 2);
  (match opt_value opts "cache-dir" with
   | Some _ ->
       Printf.eprintf "error: build has no --cache-dir\n%!";
       exit 2
   | None -> ());
  let emit =
    match opt_value opts "emit" with
    | None | Some "exe" -> `Exe
    | Some "obj" -> `Obj
    | Some "asm" -> `Asm
    | Some "sa" -> `Sa
    | Some other ->
        Printf.eprintf
          "error: build --emit expects exe|obj|asm|sa (got '%s')\n%!" other;
        exit 2
  in
  (* Cold by default, same contract as build-sla. *)
  (match (List.mem "cold" flags, List.mem "defcache" flags) with
   | (true, true) ->
       Printf.eprintf "error: --cold and --defcache are exclusive\n%!";
       exit 2
   | (true, false) -> Unix.putenv "SLA_DEFCACHE" "0"
   | (false, true) -> Unix.putenv "SLA_DEFCACHE" "1"
   | (false, false) ->
       (match Sys.getenv_opt "SLA_DEFCACHE" with
        | Some _ -> ()
        | None -> Unix.putenv "SLA_DEFCACHE" "0"));
  let is_dir p =
    try (Unix.stat p).Unix.st_kind = Unix.S_DIR with _ -> false
  in
  (* Resolve target: project (no arg / one dir), single file
     (xxx.sla, or xxx meaning xxx.sla), or multi-unit list. *)
  let manifest_debug = ref false in
  let (units, default_out) =
    match pos with
    | [] ->
        let (units, out, _name, mdebug, mver, mepoch) =
          build_resolve_project "."
        in
        manifest_debug := mdebug; check_version mver mepoch;
        (units, out)
    | [ p ] when is_dir p ->
        let (units, out, _name, mdebug, mver, mepoch) =
          build_resolve_project p
        in
        manifest_debug := mdebug; check_version mver mepoch;
        (units, out)
    | [ p ]
      when Sys.file_exists p
           && List.mem (Filename.basename p)
                [ "config.toml"; "sa.mod"; "sla.toml"; "sla.mod" ] ->
        let dir = Filename.dirname p in
        let (units, out, _name, mdebug, mver, mepoch) =
          build_resolve_project (if dir = "" then "." else dir)
        in
        manifest_debug := mdebug; check_version mver mepoch;
        (units, out)
    | [ p ] when not (Util.ends_with p ".sla")
                 && Sys.file_exists (p ^ ".sla") ->
        ([ p ^ ".sla" ], Filename.concat (Sys.getcwd ()) (build_stem p))
    | [ p ]
      when Sys.file_exists p
           && (Util.ends_with p ".sla" || Util.ends_with p ".rt") ->
        (* slabob R5-B: a Rattle crate root [.rt] builds as a
           whole program through the module loader *)
        ([ p ], Filename.concat (Sys.getcwd ()) (build_stem p))
    | [ p ] ->
        Printf.eprintf
          "error: build: '%s' is not a .sla/.rt file or project directory\n%!" p;
        exit 2
    | files ->
        List.iter
          (fun f ->
             if not (Sys.file_exists f && Util.ends_with f ".sla") then begin
               Printf.eprintf
                 "error: build: multi-unit input must be .sla files: %s\n%!" f;
               exit 2
             end)
          files;
        (files,
         Filename.concat (Sys.getcwd ()) (build_stem (List.hd files)))
  in
  let out =
    match (opt_value opts "o", opt_value opts "out-dir") with
    | Some o, _ -> o
    | None, Some dir -> Filename.concat dir (Filename.basename default_out)
    | None, None -> default_out
  in
  check_version None None;
  (* CLI --debug wins; config.toml debug=true is the default.
     --debug: no strip, symbols/DWARF kept, still all in
     memory; SA lands only on explicit --dump-sa/--emit sa. *)
  let debug = List.mem "debug" flags || !manifest_debug in
  if debug && List.mem "strip" flags then begin
    Printf.eprintf
      "error: build --debug (config.toml) and --strip are exclusive\n%!";
    exit 2
  end;
  (* Framed backend (opt-in, default off; B route): only the
     object-producing shapes route through it -- --emit obj
     (any unit count) and multi-unit exe.  Single-unit exe
     stays whole-mode in-process, --emit sa/asm never frame,
     and --debug needs the external assembler for DWARF. *)
  let framed_backend =
    if not (List.mem "framed" flags) then None
    else begin
      if debug then begin
        Printf.eprintf
          "error: build --framed and --debug are exclusive\n%!";
        exit 2
      end;
      (match emit with
       | `Obj -> ()
       | `Exe when List.length units > 1 -> ()
       | _ ->
           Printf.eprintf
             "error: build --framed requires --emit obj or multi-unit exe\n%!";
           exit 2);
      match
        (match opt_value opts "framed-backend" with
         | Some _ as v -> v
         | None -> Sys.getenv_opt "SLA_FRAMED_BACKEND")
      with
      | Some exe when exe <> "" -> Some exe
      | _ ->
          Printf.eprintf
            "error: build --framed requires --framed-backend EXE or SLA_FRAMED_BACKEND (BEAR framed backend binary)\n%!";
          exit 2
    end
  in
  if List.mem out units then begin
    Printf.eprintf "error: build: output would overwrite input %s\n%!" out;
    exit 2
  end;
  let t0 = Unix.gettimeofday () in
  let keep_dir =
    match opt_value opts "out-dir" with
    | Some dir -> dir
    | None -> Filename.dirname out
  in
  let debug_sa_dir = None in
  let write_kept path sa asm =
    (* SA file only on explicit dump: --dump-sa (canonical)
       or its alias --keep-sa; --debug alone never dumps. *)
    if List.mem "dump-sa" flags || List.mem "keep-sa" flags then begin
      build_mkdir_p keep_dir;
      write_file
        (Filename.concat keep_dir (build_stem path ^ ".sa")) sa
    end;
    if List.mem "keep-asm" flags then begin
      build_mkdir_p keep_dir;
      write_file
        (Filename.concat keep_dir (build_stem path ^ ".s")) asm
    end
  in
  match emit with
  | `Sa | `Asm ->
      (match units with
       | [ single ] ->
           let mode =
             if List.mem "object" flags then Emit_asm.Object
             else Emit_asm.Whole
           in
           let (code, sa, asm) =
             build_compile_unit ~debug_sa_dir mode single in
           if code <> 0 then code
           else begin
             let text = if emit = `Sa then sa else asm in
             (match opt_value opts "o" with
              | Some "-" -> print_string text; flush stdout
              | _ ->
                  let dest =
                    if opt_value opts "o" <> None
                       || opt_value opts "out-dir" <> None
                    then out
                    else
                      Filename.concat (Sys.getcwd ())
                        (build_stem single
                         ^ if emit = `Sa then ".sa" else ".s")
                  in
                  build_mkdir_p (Filename.dirname dest);
                  write_file dest text;
                  Printf.eprintf "[build] %s\n%!" dest);
             0
           end
       | _ ->
           Printf.eprintf
             "error: build --emit %s is single-unit only\n%!"
             (if emit = `Sa then "sa" else "asm");
           2)
  | `Obj ->
      (* Object(s) only, no link, no runtime unit. *)
      let dest_of path =
        match units with
        | [ _ ] when opt_value opts "o" <> None -> out
        | _ ->
            (match opt_value opts "out-dir" with
             | Some dir ->
                 Filename.concat dir (build_stem path ^ ".o")
             | None ->
                 if List.length units > 1 then begin
                   Printf.eprintf
                     "error: build --emit obj with multiple units requires --out-dir\n%!";
                   exit 2
                 end
                 else Filename.concat (Sys.getcwd ()) (build_stem path ^ ".o"))
      in
      let failures = ref 0 in
      (match framed_backend with
       | Some backend ->
           let (code, results) = build_framed_objs backend units in
           if code <> 0 then failures := 1
           else
             List.iter
               (fun (path, sa, obj, fb) ->
                  write_kept path sa "";
                  let dest = dest_of path in
                  build_mkdir_p (Filename.dirname dest);
                  write_file dest obj;
                  Printf.eprintf "[build] %s (framed fallback=%d)\n%!"
                    dest fb)
               results
       | None ->
      List.iter
        (fun path ->
           (* Object units are crate units: mangle with the
              path-derived namespace exactly as build-sla
              --object does (and as the framed B route sends
              in the crate field), so same-named helpers in
              different crates link together. *)
           let (code, sa, asm) =
             build_compile_unit ~debug_sa_dir
               ~crate_namespace:(Emit_asm.crate_namespace_of_path path)
               Emit_asm.Object path
           in
           if code <> 0 then incr failures
           else begin
             write_kept path sa asm;
             let dest = dest_of path in
             build_mkdir_p (Filename.dirname dest);
             let (acode, _fb) =
               build_asm_to_obj ~debug ~label:path asm dest
             in
             if acode <> 0 then incr failures
             else Printf.eprintf "[build] %s\n%!" dest
           end)
        units);
      if !failures > 0 then 1 else 0
  | `Exe ->
      let tmp_dir =
        let base = Filename.get_temp_dir_name () in
        let dir =
          Filename.concat base
            (Printf.sprintf "sla-build-%d" (Unix.getpid ()))
        in
        build_mkdir_p dir;
        dir
      in
      let cleanup objs =
        List.iter (fun o -> try Sys.remove o with _ -> ()) objs;
        try Unix.rmdir tmp_dir with _ -> ()
      in
      let single = List.length units = 1 in
      let mode = if single then Emit_asm.Whole else Emit_asm.Object in
      (* Compile + assemble one unit; SA and asm in memory,
         asm piped to as. Reports sizes, builtins and public definitions. *)
      let unit_to_obj idx path =
        let obj =
          Filename.concat tmp_dir (Printf.sprintf "unit%d.o" idx)
        in
        let (code, sa, asm) =
          build_compile_unit ~debug_sa_dir mode path
        in
        if code <> 0 then (code, obj, 0, 0, [], 0, [])
        else begin
          write_kept path sa asm;
          let (acode, fb) =
            build_asm_to_obj ~debug ~label:path asm obj
          in
          (acode, obj, String.length sa, String.length asm,
           (if single then [] else build_undefined_builtins asm),
           (if fb then 1 else 0), Sla_link.exported_definitions sa)
        end
      in
      let jobs = batch_jobs opts units in
      let results =
        match framed_backend with
        | Some backend ->
            (* Framed multi-unit exe: SA units pipe to the
               backend (crate field = derived namespace, B
               route); objects land in the temp dir, the
               runtime unit is still synthesized in-process
               from undefined builtins scanned off the SA
               text (over-declaring is harmless).  Sequential
               frontend compile: bounded memory, chunked
               backend processes. *)
            let (code, framed) = build_framed_objs backend units in
            if code <> 0 then
              List.mapi
                (fun i _ ->
                   (code,
                    Filename.concat tmp_dir
                      (Printf.sprintf "unit%d.o" i),
                    0, 0, [], 0, []))
                units
            else
              List.mapi
                (fun i (path, sa, obj, fb) ->
                   let dest =
                     Filename.concat tmp_dir
                       (Printf.sprintf "unit%d.o" i)
                   in
                   write_kept path sa "";
                   write_file dest obj;
                   (0, dest, String.length sa, 0,
                    build_undefined_builtins sa, fb,
                    Sla_link.exported_definitions sa))
                framed
        | None ->
        if single || jobs <= 1 then
          List.mapi (fun i p -> unit_to_obj i p) units
        else begin
          (* Fork pool: SA/asm stay in the child's memory. Small metadata
             reports use private temp files: waiting before draining a
             pipe can deadlock when an export list exceeds pipe capacity.
             These files contain no SA/asm and are removed on reap. *)
          let indexed =
            sort_indexed_largest_first flags
              (List.mapi (fun i p -> (i, p)) units)
          in
          let pending = ref indexed in
          let running = ref [] in
          let done_results = ref [] in
          let reap () =
            let (pid, status) = Unix.wait () in
            let (idx, report_path) =
              match List.assoc_opt pid !running with
              | Some v -> v
              | None -> failwith "build: unexpected worker process"
            in
            running := List.remove_assoc pid !running;
            let exit_code =
              match status with Unix.WEXITED n -> n | _ -> 1
            in
            let (exit_code, (sa_b, asm_b, fb, undef, exports)) =
              try
                let report = read_file report_path in
                if Marshal.total_size (Bytes.of_string report) 0 <> String.length report
                then failwith "build: incomplete worker metadata";
                let metadata : int * int * int * string list * string list =
                  Marshal.from_string report 0
                in
                (exit_code, metadata)
              with _ ->
                Printf.eprintf "error: build: missing/invalid worker metadata for %s\n%!"
                  (List.nth units idx);
                (1, (0, 0, 0, [], []))
            in
            (try Sys.remove report_path with _ -> ());
            done_results :=
              (idx,
               (exit_code,
                Filename.concat tmp_dir
                  (Printf.sprintf "unit%d.o" idx),
                sa_b, asm_b, undef, fb, exports))
              :: !done_results
          in
          while !pending <> [] || !running <> [] do
            while !pending <> [] && List.length !running < jobs do
              let (idx, path) = List.hd !pending in
              pending := List.tl !pending;
              let report_path = Filename.temp_file ~temp_dir:tmp_dir "metadata-" ".bin" in
              (match Unix.fork () with
               | 0 ->
                   let (code, _obj, sa_b, asm_b, undef, fb, exports) =
                     try unit_to_obj idx path
                     with _ -> (1, "", 0, 0, [], 0, [])
                   in
                   let code =
                     try
                       write_file report_path
                         (Marshal.to_string (sa_b, asm_b, fb, undef, exports)
                            [Marshal.No_sharing]);
                       code
                     with _ -> 1
                   in
                   flush stdout; flush stderr;
                   Unix._exit code
               | pid ->
                   running := (pid, (idx, report_path)) :: !running)
            done;
            if !running <> [] then reap ()
          done;
          List.sort (fun (a, _) (b, _) -> compare a b) !done_results
          |> List.map snd
        end
      in
      let objs = List.map (fun (_, obj, _, _, _, _, _) -> obj) results in
      let failures =
        List.fold_left
          (fun acc (code, _, _, _, _, _, _) ->
             if code <> 0 then acc + 1 else acc)
          0 results
      in
      if failures > 0 then begin
        cleanup objs;
        Printf.eprintf "[build] failed: %d unit(s)\n%!" failures;
        1
      end
      else if
        (match Sla_link.duplicate_definition
                 (List.map2
                    (fun path (_, _, _, _, _, _, exports) -> (path, exports))
                    units results) with
         | None -> false
         | Some msg -> Printf.eprintf "error: build: %s\n%!" msg; true)
      then begin
        cleanup objs;
        1
      end
      else begin
        let runtime_fb = ref 0 in
        let link_objs =
          if single then objs
          else begin
            let undef =
              List.concat_map (fun (_, _, _, _, u, _, _) -> u) results
              |> List.sort_uniq String.compare
            in
            let runtime_obj = Filename.concat tmp_dir "runtime.o" in
            let (rcode, rfb) =
              try
                let rasm = build_runtime_asm undef in
                build_asm_to_obj ~debug ~label:"<runtime>" rasm
                  runtime_obj
              with
              | Trap.Trap_exn r -> print_trap r; (1, false)
              | Emit_asm.Emit_error msg ->
                  Printf.eprintf "error: build runtime: %s\n%!" msg;
                  (1, false)
            in
            if rfb then runtime_fb := 1;
            if rcode <> 0 then begin
              cleanup (runtime_obj :: objs);
              Printf.eprintf "[build] runtime unit failed\n%!";
              exit 1
            end;
            objs @ [ runtime_obj ]
          end
        in
        build_mkdir_p (Filename.dirname out);
        let lcode =
          build_run
            (Array.of_list ("ld" :: "-o" :: out :: link_objs))
        in
        cleanup link_objs;
        if lcode <> 0 then begin
          Printf.eprintf "[build] link failed (ld exit %d)\n%!" lcode;
          lcode
        end
        else begin
          if List.mem "strip" flags then
            ignore (build_run [| "strip"; out |]);
          let sa_total =
            List.fold_left (fun a (_, _, s, _, _, _, _) -> a + s) 0 results
          in
          let asm_total =
            List.fold_left (fun a (_, _, _, s, _, _, _) -> a + s) 0 results
          in
          let fb_total =
            List.fold_left (fun a (_, _, _, _, _, f, _) -> a + f) 0 results
            + !runtime_fb
          in
          Printf.eprintf
            "[build] %s (%d unit%s, %s, fallback=%d, sla=%s+epoch%d%s)\n%!"
            out (List.length units)
            (if single then "" else "s")
            (if debug then "debug, SA/asm in-memory"
             else "SA/asm in-memory, emit-obj direct")
            fb_total Sla_def_cache.sla_version
            Sla_def_cache.sla_cache_epoch
            (if debug then ", debug" else "");
          if !timing_mode then
            Printf.eprintf
              "[timing] build units=%d jobs=%d sa_bytes=%d asm_bytes=%d fallback=%d total=%.3fs out=%s\n%!"
              (List.length units) jobs sa_total asm_total fb_total
              (Unix.gettimeofday () -. t0) out;
          0
        end
      end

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

let do_build_wasm opts pos =
  let path = file_arg pos "build-wasm" in
  let (m, _gas) = load_and_verify path in
  let out =
    match opt_value opts "o" with
    | Some o -> o
    | None -> replace_extension path ".wasm"
  in
  (try
     (* SA_WASM_EXN=try_table selects the cluster-7 second
        exception form (panic throws sa_exn_tag); default is
        the exn-flag + trap form. *)
     let try_table_form =
       match Sys.getenv_opt "SA_WASM_EXN" with
       | Some "try_table" -> true
       | Some other ->
           Printf.eprintf
             "error: build-wasm: SA_WASM_EXN=%s unknown (want try_table)\n%!"
             other;
           exit 1
       | None -> false
     in
     (* SA_WASM_STAGE=0..4 selects the shrink stage for A/B
        size/perf readings (cluster 15); default is stage 4
        (full shrink), matching emit_wasm. *)
     let stage =
       match Sys.getenv_opt "SA_WASM_STAGE" with
       | None -> 4
       | Some v ->
           (match int_of_string_opt v with
            | Some n when n >= 0 && n <= 4 -> n
            | _ ->
                Printf.eprintf
                  "error: build-wasm: SA_WASM_STAGE=%s unknown (want 0..4)\n%!"
                  v;
                exit 1)
     in
     write_file out
       (Emit_wasm.emit_wasm_stage_exn stage try_table_form m);
     let glue, authfs_chunk =
       Emit_wasm.emit_glue_files_stage_exn stage try_table_form m in
     if glue <> "" then write_file (out ^ ".glue.mjs") glue;
     (* cluster 32: authorized-fs lazy chunk, deployed beside
        the glue; the glue dynamically imports ./sa-authfs.mjs
        on first authorized-fs call *)
     (match authfs_chunk with
      | Some chunk ->
          write_file
            (Filename.concat (Filename.dirname out) "sa-authfs.mjs")
            chunk
      | None -> ())
   with Emit_wasm.Emit_error msg ->
     Printf.eprintf "error: build-wasm: %s\n%!" msg;
     exit 1);
  0

let do_build_c opts flags pos =
  let path = file_arg pos "build-c" in
  let (m, _gas) = load_and_verify path in
  let out =
    match opt_value opts "o" with
    | Some o -> o
    | None -> replace_extension path ".c"
  in
  (* ruili segment77: shrink and constpool on by default;
     the last explicit flag wins, else the =0 environment
     escape applies.  Ported selectively from ruili
     65e6460 (segment94 cap metadata) 2026-12-27. *)
  let opt_on on_flag off_flag env =
    let rec last = function
      | [] -> Sys.getenv_opt env <> Some "0"
      | f :: _ when f = on_flag -> true
      | f :: _ when f = off_flag -> false
      | _ :: r -> last r
    in
    last flags
  in
  let shrink = opt_on "shrink" "no-shrink" "SA_EMIT_C_SHRINK" in
  let constpool =
    opt_on "constpool" "no-constpool" "SA_EMIT_C_CONSTPOOL"
  in
  (try
     write_file out (Emit_c.emit_c_opt ~shrink ~constpool m)
   with Emit_c.Emit_error msg ->
     Printf.eprintf "error: build-c: %s\n%!" msg;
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

(* BG CLI tool surface: [sa sla init|lint|build|check|build-js|
   build-wasm|build-c] mirroring the referee plugin commands
   (plugin_commands.zig), plus top-level init/lint aliases and
   .sla routing for the host build-js/build-wasm/build-c names.
   The backends live in Sla_cli (scalar/string/struct subset,
   loud rejection outside it); .sa inputs keep the deferred
   stub errors. *)
type sla_build_args = {
  bfile : string option;
  bout : string option;
  bformat : string option;
  bpackage : string option;
  bbackend : string;
  bjson : bool;
}

let parse_sla_build_args cmd args =
  let file = ref None and out = ref None and format = ref None in
  let package = ref None and backend = ref "auto" and json = ref false in
  let starts_with s pre =
    String.length s > String.length pre
    && String.sub s 0 (String.length pre) = pre
  in
  let after s pre =
    String.sub s (String.length pre) (String.length s - String.length pre)
  in
  let rec go = function
    | [] -> `Ok
    | ("-h" | "--help") :: _ -> `Help
    | ("-o" | "--out") :: v :: rest -> out := Some v; go rest
    | x :: rest when starts_with x "--out=" ->
        out := Some (after x "--out="); go rest
    | "--format" :: v :: rest -> format := Some v; go rest
    | x :: rest when starts_with x "--format=" ->
        format := Some (after x "--format="); go rest
    | ("-p" | "--package") :: v :: rest -> package := Some v; go rest
    | x :: rest when starts_with x "--package=" ->
        package := Some (after x "--package="); go rest
    | x :: rest when starts_with x "-p=" ->
        package := Some (after x "-p="); go rest
    | "--test-backend" :: v :: rest -> set_backend v rest
    | x :: rest when starts_with x "--test-backend=" ->
        set_backend (after x "--test-backend=") rest
    | "--no-cache" :: rest -> go rest
    | ("--emit-sab" | "--emit-sab-file") :: _ ->
        Printf.eprintf
          "error: sla %s --emit-sab is deferred in ocaml-sci (SAB phase 3)\n%!"
          cmd;
        `Error
    | "--json" :: rest -> json := true; go rest
    | "--error-format=json" :: rest -> json := true; go rest
    | "--error-format" :: "json" :: rest -> json := true; go rest
    | x :: _ when String.length x > 0 && x.[0] = '-' ->
        Printf.eprintf "error: unknown sla %s option: %s\n%!" cmd x;
        prerr_string (Sla_cli.command_help cmd);
        `Error
    | x :: rest ->
        (match !file with
         | Some _ ->
             Printf.eprintf
               "error: unexpected sla %s argument: %s\n%!" cmd x;
             prerr_string (Sla_cli.command_help cmd);
             `Error
         | None -> file := Some x; go rest)
  and set_backend v rest =
    match v with
    | "auto" | "sab" | "sa" -> backend := v; go rest
    | _ ->
        Printf.eprintf
          "error: unknown --test-backend '%s' (auto|sab|sa)\n%!" v;
        prerr_string (Sla_cli.command_help cmd);
        `Error
  in
  match go args with
  | `Ok ->
      `Ok
        { bfile = !file; bout = !out; bformat = !format;
          bpackage = !package; bbackend = !backend; bjson = !json }
  | `Help -> `Help
  | `Error -> `Error

(* Workspace entry resolution, skeleton form of the referee's
   resolveWorkspaceSourcePath: src/main.sla, then main.sla, in the
   current directory; -p is checked against the sa.mod package
   name when a manifest is present.  Member-workspace traversal
   is not implemented. *)
let resolve_sla_input b =
  match b.bfile with
  | Some f -> Some f
  | None ->
      let package_ok =
        match b.bpackage with
        | None -> true
        | Some pkg ->
            if Sys.file_exists "sa.mod" then begin
              let text = read_file "sa.mod" in
              let declared =
                let lines = String.split_on_char '\n' text in
                List.fold_left
                  (fun acc line ->
                     let line = String.trim line in
                     if String.length line > 8
                        && String.sub line 0 8 = "package "
                     then
                       let rest =
                         String.trim
                           (String.sub line 8 (String.length line - 8))
                       in
                       let n = String.length rest in
                       if n >= 2 && rest.[0] = '"'
                          && rest.[n - 1] = '"'
                       then Some (String.sub rest 1 (n - 2))
                       else Some rest
                     else acc)
                  None lines
              in
              match declared with
              | Some name when name = pkg -> true
              | _ ->
                  Printf.eprintf
                    "Error: unknown workspace package: %s\n%!" pkg;
                  false
            end else begin
              Printf.eprintf
                "Error: missing file argument and no workspace source \
                 could be resolved from the current directory\n%!";
              false
            end
      in
      if not package_ok then None
      else if Sys.file_exists "src/main.sla" then Some "src/main.sla"
      else if Sys.file_exists "main.sla" then Some "main.sla"
      else begin
        Printf.eprintf
          "Error: missing file argument and no workspace source could be \
           resolved from the current directory\n%!";
        None
      end

let do_sla_build_target cmd args =
  match parse_sla_build_args cmd args with
  | `Help ->
      prerr_string (Sla_cli.command_help cmd);
      0
  | `Error -> 1
  | `Ok b ->
      if b.bbackend = "sab" then begin
        Printf.eprintf
          "error: sla %s --test-backend sab is deferred in ocaml-sci \
           (SAB phase 3); use auto|sa\n%!"
          cmd;
        1
      end else
        match resolve_sla_input b with
        | None -> 1
        | Some path ->
            if Util.ends_with path ".sa" && cmd <> "build"
               && cmd <> "check"
            then begin
              (* host .sa backends stay deferred stubs *)
              let (m, _gas) = load_and_verify path in
              (try
                 (match cmd with
                  | "build-js" ->
                      ignore (Emit_js.emit_js m ~format:`Esm)
                  | "build-wasm" -> ignore (Emit_wasm.emit_wasm m)
                  | _ -> ignore (Emit_c.emit_c m));
                 0
               with
               | Emit_js.Emit_error msg
               | Emit_wasm.Emit_error msg
               | Emit_c.Emit_error msg ->
                   Printf.eprintf "error: %s: %s\n%!" cmd msg;
                   1)
            end else begin
              if Sys.getenv_opt "SLA_DEFCACHE" = None then
                Unix.putenv "SLA_DEFCACHE" "0";
              let src = read_file path in
              try
                let format =
                  match (cmd, b.bformat) with
                  | "build-js", (None | Some "esm") -> `Esm
                  | "build-js", Some "cjs" -> `Cjs
                  | "build-js", Some other ->
                      Printf.eprintf
                        "error: unknown --format '%s' (esm|cjs)\n%!" other;
                      raise Exit
                  | _, Some other ->
                      Printf.eprintf
                        "error: sla %s has no --format '%s'\n%!" cmd other;
                      raise Exit
                  | _ -> `Esm
                in
                if cmd = "check" then begin
                  ignore
                    (Sla_frontend.compile_to_sa ~filename:path src);
                  if b.bjson then
                    Printf.printf
                      "{\"file\":\"%s\",\"ok\":true}\n%!"
                      (Trap.json_escape path)
                  else
                    Printf.printf
                      "Sla Compiler: Successfully parsed and verified \
                       syntax and types of %s.\n%!"
                      path;
                  0
                end else begin
                  let (out, content) =
                    match cmd with
                    | "build" ->
                        let out =
                          match b.bout with
                          | Some o -> o
                          | None -> replace_sla_extension path ".sa"
                        in
                        (out,
                         Sla_frontend.compile_to_sa ~filename:path src)
                    | "build-js" ->
                        let out =
                          match b.bout with
                          | Some o -> o
                          | None ->
                              replace_sla_extension path
                                (if format = `Cjs then ".cjs" else ".mjs")
                        in
                        (out,
                         Sla_cli.emit_js ~filename:path ~format src)
                    | "build-wasm" ->
                        let out =
                          match b.bout with
                          | Some o -> o
                          | None -> replace_sla_extension path ".wasm"
                        in
                        (out, Sla_cli.emit_wasm ~filename:path src)
                    | _ ->
                        let out =
                          match b.bout with
                          | Some o -> o
                          | None -> replace_sla_extension path ".c"
                        in
                        (out, Sla_cli.emit_c ~filename:path src)
                  in
                  write_file out content;
                  Printf.printf
                    "Sla Compiler: Successfully compiled %s to %s.\n%!"
                    path out;
                  0
                end
              with
              | Exit -> 1
              | Sla_cli.Unsupported msg ->
                  Printf.eprintf "error: sla %s: %s\n%!" cmd msg;
                  1
              | Sla_error.Error (span, msg) ->
                  Printf.eprintf "%s\n%!"
                    (Sla_error.format ~filename:path (span, msg));
                  1
              | Trap.Trap_exn r ->
                  print_trap r;
                  1
            end

let do_sla args =
  match args with
  | [] ->
      Printf.eprintf "usage: sa sla <command> [options]\n%!";
      1
  | ("help" | "-h" | "--help") :: _ ->
      prerr_string Sla_cli.sla_help;
      0
  | "init" :: rest -> Sla_cli.run_init rest
  | "lint" :: rest -> Sla_cli.run_lint rest
  | "build" :: rest ->
      (* mainline sla build final state wins over BG build->.sa:
         project/single-file, SA in memory, links an executable;
         .sa emission stays available via --emit sa / --dump-sa *)
      let (opts, flags, pos) = split_options rest in
      do_build opts flags pos
  | ("build-js" | "build-wasm" | "build-c" | "check") as cmd :: rest ->
      do_sla_build_target cmd rest
  | ("skills" | "stability" | "build-exe" | "build-workspace" | "test"
    | "sab") as cmd :: _ ->
      Printf.eprintf
        "error: sla %s is not implemented in ocaml-sci yet (BG CLI \
         subset: init, lint, build, check, build-js, build-wasm, \
         build-c)\n%!"
        cmd;
      1
  | cmd :: _ ->
      Printf.eprintf "Unknown sla command: %s\n%!" cmd;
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
  let argv =
    (* [sa sla build ...] is the mainline sla-build alias; other
       [sa sla <cmd>] go to the BG CLI namespace (do_sla), so only
       strip the prefix for build. *)
    match argv with
    | "sla" :: ("build" :: _ as rest) -> rest
    | _ -> argv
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
      (match cmd with
       | "sla" -> do_sla rest
       | "init" -> Sla_cli.run_init rest
       | "lint" -> Sla_cli.run_lint rest
       | "build-js" | "build-wasm" | "build-c" ->
           if List.exists (fun a -> Util.ends_with a ".sa") rest
              && not (List.exists (fun a -> Util.ends_with a ".sla") rest)
           then
             let (opts, flags, pos) = split_options rest in
             (match cmd with
              | "build-js" -> do_build_js opts pos
              | "build-wasm" -> do_build_wasm opts pos
              | _ -> do_build_c opts flags pos)
           else do_sla_build_target cmd rest
       | _ ->
           let (opts, flags, pos) = split_options rest in
           (match cmd with
       | "check" -> do_check opts flags pos
       | "dump-cap" -> do_dump_cap opts pos
       | "run" -> do_run opts pos
       | "build-asm" -> do_build_asm opts flags pos
       | "build-sla" -> do_build_sla opts flags pos
       | "build" -> do_build opts flags pos
       | "emit-runtime" -> do_emit_runtime opts flags pos
       | "build-js" -> do_build_js opts pos
       | "build-wasm" -> do_build_wasm opts pos
       | "build-ll" | "emit-llvm" -> do_build_ll opts pos
       | "build-c" -> do_build_c opts flags pos
       | "sab-disasm" | "sab" -> do_sab_disasm opts pos
       | "layout" -> do_layout opts pos
       | "explain" -> do_explain pos
       | "test" -> do_test opts flags pos
       | _ ->
           Printf.eprintf "error: unknown command '%s'\n%!" cmd;
           prerr_string usage;
           2))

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

(* --strip (user ruling 2026-12-23): H18 density mode is a release/
   packaging tier only, never default (build-asm ~4.7x).  Density
   switches are read at module init, so re-exec self with the bundle
   in env and --strip removed.  Explicit user env wins.  Symbol
   stripping itself remains a packaging step after link. *)
let strip_density_reexec argv =
  if List.mem "--strip" argv
     && Sys.getenv_opt "SA_STRIP_DENSITY" = None then begin
    let set k v =
      if Sys.getenv_opt k = None then Unix.putenv k v in
    set "SA_STRIP_DENSITY" "1";
    set "SA_REGALLOC" "1";
    set "SA_SLOT_SHARE" "1";
    set "SA_IMM32_MOV" "1";
    set "SA_ALLOC_DIE" "1";
    set "SA_MEMCPY_CALL" "1";
    set "SA_FUNCTION_SECTIONS" "1";
    (* release tier inlines mid-size leaf helpers (swap-class,
       body <= 32) that the default compile budget skips *)
    set "SA_INLINE_MAX_BODY" "32";
    if not (List.mem "--object" argv || List.mem "--runtime" argv
            || List.mem "--link=dynamic" argv) then
      set "SA_XMM15_ZERO" "1";
    let argv' = List.filter (fun a -> a <> "--strip") argv in
    Unix.execv Sys.executable_name
      (Array.of_list (Sys.executable_name :: argv'))
  end

(* cold34: default minor heap 1048576 words (8MB on 64-bit), up
   from the runtime default (256K words / 2MB).  The cold33 GC
   probe (OCAMLRUNPARAM s=1048576, 8-unit subset, interleaved)
   measured total median -2.5%; fork-pool children inherit the
   setting from here.  Precedence, highest first:
   - SLA_GC_MINOR_WORDS set: a positive integer is the minor heap
     size in words; 0 disables this default entirely (runtime
     settings untouched); an unparsable or negative value is
     ignored and the rules below apply.
   - OCAMLRUNPARAM present in the environment (any value): the
     user already tuned the runtime, never override it.
   - Otherwise: apply the 1048576-word default. *)
let gc_minor_default () =
  let apply words =
    Gc.set { (Gc.get ()) with Gc.minor_heap_size = words } in
  match Sys.getenv_opt "SLA_GC_MINOR_WORDS" with
  | Some s -> (
      match int_of_string_opt (String.trim s) with
      | Some 0 -> ()
      | Some words when words > 0 -> apply words
      | _ ->
          if Sys.getenv_opt "OCAMLRUNPARAM" = None then
            apply 1048576)
  | None ->
      if Sys.getenv_opt "OCAMLRUNPARAM" = None then apply 1048576

let () =
  gc_minor_default ();
  let argv = List.tl (Array.to_list Sys.argv) in
  strip_density_reexec argv;
  let code =
    try run (strip_fn_size_flag argv) with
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
