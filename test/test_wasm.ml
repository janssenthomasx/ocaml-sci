(* SA -> WASM cluster 1 tests (Sunny, 2026-12-26).
   Emit integer-scalar functions, run them under Node
   WebAssembly, byte-compare results.  Unsupported shapes
   must fail loudly. *)

let passed = ref 0
let failed = ref 0

let report name ok detail =
  if ok then begin incr passed; Printf.printf "ok   %s\n%!" name end
  else begin incr failed; Printf.printf "FAIL %s  (%s)\n%!" name detail end

let write_file path contents =
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc

let run_node wasm js =
  let dir = Filename.temp_file "sa-wasm-test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let wpath = Filename.concat dir "prog.wasm" in
  let jpath = Filename.concat dir "run.cjs" in
  write_file wpath wasm;
  write_file jpath
    ("const fs=require('fs');\n"
     ^ "WebAssembly.instantiate(fs.readFileSync(process.argv[2]))"
     ^ ".then(({instance})=>{const e=instance.exports;\n" ^ js
     ^ "\n}).catch(err=>{console.error(String(err));process.exit(1)});\n");
  let cmd =
    Printf.sprintf "node %s %s" (Filename.quote jpath) (Filename.quote wpath)
  in
  let ic = Unix.open_process_in cmd in
  let out = Buffer.create 64 in
  (try while true do Buffer.add_channel out ic 64 done
   with End_of_file -> ());
  let status = Unix.close_process_in ic in
  (status, String.trim (Buffer.contents out))

let check_run name src js want =
  match
    (try Ok (Emit_wasm.emit_wasm (Flattener.parse_string src))
     with e -> Error (Printexc.to_string e))
  with
  | Error msg -> report name false ("emit: " ^ msg)
  | Ok wasm ->
      if String.length wasm < 8 || String.sub wasm 0 4 <> "\x00asm" then
        report name false "bad magic"
      else
        let status, out = run_node wasm js in
        report name (status = Unix.WEXITED 0 && out = want)
          (Printf.sprintf "out=%S want=%S" out want)

let check_trap name src js =
  match
    (try Ok (Emit_wasm.emit_wasm (Flattener.parse_string src))
     with e -> Error (Printexc.to_string e))
  with
  | Error msg -> report name false ("emit: " ^ msg)
  | Ok wasm ->
      let status, _ = run_node wasm js in
      report name (status <> Unix.WEXITED 0) "no trap"

let check_err name src =
  match
    (try ignore (Emit_wasm.emit_wasm (Flattener.parse_string src)); `Ok
     with Emit_wasm.Emit_error _ -> `Err | e -> `Other (Printexc.to_string e))
  with
  | `Err -> report name true ""
  | `Ok -> report name false "emitted, want Emit_error"
  | `Other msg -> report name false ("wrong exception: " ^ msg)

let run_node_imports wasm imports_js js =
  let dir = Filename.temp_file "sa-wasm-test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let wpath = Filename.concat dir "prog.wasm" in
  let jpath = Filename.concat dir "run.cjs" in
  write_file wpath wasm;
  write_file jpath
    ("const fs=require('fs');\n"
     ^ "WebAssembly.instantiate(fs.readFileSync(process.argv[2]),"
     ^ imports_js ^ ")"
     ^ ".then(({instance})=>{const e=instance.exports;\n" ^ js
     ^ "\n}).catch(err=>{console.error(String(err));process.exit(1)});\n");
  let cmd =
    Printf.sprintf "node %s %s" (Filename.quote jpath) (Filename.quote wpath)
  in
  let ic = Unix.open_process_in cmd in
  let out = Buffer.create 64 in
  (try while true do Buffer.add_channel out ic 64 done
   with End_of_file -> ());
  let status = Unix.close_process_in ic in
  (status, String.trim (Buffer.contents out))

let check_imports name src imports_js js want =
  match
    (try Ok (Emit_wasm.emit_wasm (Flattener.parse_string src))
     with e -> Error (Printexc.to_string e))
  with
  | Error msg -> report name false ("emit: " ^ msg)
  | Ok wasm ->
      let status, out = run_node_imports wasm imports_js js in
      report name (status = Unix.WEXITED 0 && out = want)
        (Printf.sprintf "out=%S want=%S" out want)

let check_link_fail name src imports_js =
  match
    (try Ok (Emit_wasm.emit_wasm (Flattener.parse_string src))
     with e -> Error (Printexc.to_string e))
  with
  | Error msg -> report name false ("emit: " ^ msg)
  | Ok wasm ->
      let status, _ = run_node_imports wasm imports_js "console.log('linked')" in
      report name (status <> Unix.WEXITED 0) "linked, want LinkError"

let run_node_glue src js =
  let m = Flattener.parse_string src in
  let wasm = Emit_wasm.emit_wasm m in
  let glue = Emit_wasm.emit_glue m in
  let dir = Filename.temp_file "sa-wasm-glue" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let wpath = Filename.concat dir "prog.wasm" in
  write_file wpath wasm;
  write_file (Filename.concat dir "glue.mjs") glue;
  (match Emit_wasm.emit_authfs_chunk m with
   | Some chunk ->
       write_file (Filename.concat dir "sa-authfs.mjs") chunk
   | None -> ());
  let jpath = Filename.concat dir "run.mjs" in
  write_file jpath
    ("import fs from 'fs';\n"
     ^ "import {instantiateSaWasm,requiredCapabilities,externImports,closureTargets}"
     ^ " from './glue.mjs';\n"
     ^ "const bytes=fs.readFileSync(process.argv[2]);\n" ^ js ^ "\n");
  let cmd =
    Printf.sprintf "node %s %s" (Filename.quote jpath) (Filename.quote wpath)
  in
  let ic = Unix.open_process_in cmd in
  let out = Buffer.create 64 in
  (try while true do Buffer.add_channel out ic 64 done
   with End_of_file -> ());
  let status = Unix.close_process_in ic in
  (status, String.trim (Buffer.contents out))

let check_glue name src js want =
  match (try Ok (run_node_glue src js)
         with e -> Error (Printexc.to_string e)) with
  | Error msg -> report name false ("emit: " ^ msg)
  | Ok (status, out) ->
      report name (status = Unix.WEXITED 0 && out = want)
        (Printf.sprintf "out=%S want=%S" out want)


(* cluster 4 shrink A/B: emit stages 0..4, run each under
   Node with the same imports, outputs must be identical;
   sizes must not grow, and stages in [strict] must shrink
   versus the previous stage. *)
let check_shrink name src imports_js js want strict =
  match
    (try
       let m = Flattener.parse_string src in
       Ok (List.init 5 (fun stage -> Emit_wasm.emit_wasm_stage stage m))
     with e -> Error (Printexc.to_string e))
  with
  | Error msg -> report name false ("emit: " ^ msg)
  | Ok wasms ->
      let sizes = List.map String.length wasms in
      Printf.printf "     %s sizes %s\n%!" name
        (String.concat "->" (List.map string_of_int sizes));
      let outs =
        List.map (fun wasm -> run_node_imports wasm imports_js js) wasms in
      let outs_ok =
        List.for_all (fun (status, out) ->
            status = Unix.WEXITED 0 && out = want) outs in
      let rec mono = function
        | a :: (b :: _ as rest) -> b <= a && mono rest
        | _ -> true in
      let strict_ok =
        List.for_all (fun stage ->
            List.nth sizes stage < List.nth sizes (stage - 1)) strict in
      report name (outs_ok && mono sizes && strict_ok)
        (Printf.sprintf "sizes=%s outs=%s"
           (String.concat "," (List.map string_of_int sizes))
           (String.concat "|" (List.map snd outs)))

let () =
  check_run "add i64"
    "@add(a: i64, b: i64) -> i64:\nL_ENTRY:\n    s = add a, b\n    return s\n"
    "console.log(e.add(40n,2n).toString())" "42";
  check_run "mul/sub/neg i64"
    "@f(a: i64) -> i64:\nL_ENTRY:\n    m = mul a, 3\n    d = sub m, 1\n    n = neg d\n    return n\n"
    "console.log(e.f(10n).toString())" "-29";
  check_run "compare i32"
    "@lt(a: i64, b: i64) -> i32:\nL_ENTRY:\n    c = slt a, b\n    return c\n"
    "console.log(e.lt(1n,2n)+','+e.lt(2n,1n))" "1,0";
  check_run "direct call"
    ("@dbl(a: i64) -> i64:\nL_ENTRY:\n    s = add a, a\n    return s\n"
     ^ "@quad(a: i64) -> i64:\nL_ENTRY:\n    t = call @dbl(a)\n"
     ^ "    r = call @dbl(t)\n    return r\n")
    "console.log(e.quad(21n).toString())" "84";
  check_run "i32 params"
    "@add32(a: i32, b: i32) -> i32:\nL_ENTRY:\n    s = add a, b\n    return s\n"
    "console.log(e.add32(40,2))" "42";
  check_imports "extern import call"
    ("@extern host_add(a: i64, b: i64) -> i64\n"
     ^ "@f(a: i64) -> i64:\nL_ENTRY:\n    r = call @host_add(a, 40)\n    return r\n")
    "{sa:{host_add:(a,b)=>a+b}}"
    "console.log(e.f(2n).toString())" "42";
  check_link_fail "extern missing host link fails loud"
    ("@extern host_add(a: i64, b: i64) -> i64\n"
     ^ "@f(a: i64) -> i64:\nL_ENTRY:\n    r = call @host_add(a, 40)\n    return r\n")
    "{}";
  (* cluster 2: linear memory.  Word = i64 (tagged int
     unchanged); ptr = i64 register holding a zero-extended
     i32 linear-memory offset; null = 0; heap bump from 1024,
     8-aligned, zero-filled, grows on demand. *)
  check_run "alloc/store/load i64"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 16\n"
     ^ "    store p+0, 42 as i64\n    store p+8, 7 as i64\n"
     ^ "    a = load p+0 as i64\n    b = load p+8 as i64\n"
     ^ "    s = add a, b\n    return s\n")
    "console.log(e.f().toString())" "49";
  check_run "alloc zero-filled + distinct"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 8\n    q = alloc 8\n"
     ^ "    store p+0, 5 as i64\n    a = load q+0 as i64\n"
     ^ "    d = sub q, p\n    s = add a, d\n    return s\n")
    "console.log(e.f().toString())" "16";
  check_run "widths sign/zero extend"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 8\n"
     ^ "    store p+0, -1 as i8\n    a = load p+0 as i8\n"
     ^ "    b = load p+0 as u8\n    s = add a, b\n    return s\n")
    "console.log(e.f().toString())" "254";
  check_run "ptr store/load + ptr_add"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 16\n    q = alloc 8\n"
     ^ "    store q+0, 99 as i64\n    store p+0, q as ptr\n"
     ^ "    r = load p+0 as ptr\n    v = load r+0 as i64\n"
     ^ "    p2 = ptr_add p, 8\n    store p2+0, 1 as i64\n"
     ^ "    w = load p+8 as i64\n    s = add v, w\n    return s\n")
    "console.log(e.f().toString())" "100";
  check_run "memset/memcpy"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 16\n    q = alloc 16\n"
     ^ "    memset p, 65, 4\n    memcpy q, p, 4\n"
     ^ "    a = load q+3 as u8\n    return a\n")
    "console.log(e.f().toString())" "65";
  check_run "grow past one page"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 200000\n"
     ^ "    q = ptr_add p, 199992\n    store q+0, 1234 as i64\n"
     ^ "    v = load q+0 as i64\n    return v\n")
    "console.log(e.f().toString())" "1234";
  check_trap "ptr_add negative traps"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 8\n"
     ^ "    q = ptr_add p, -4096\n    return q\n")
    "e.f()";
  check_trap "ptr_add huge traps"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 8\n"
     ^ "    q = ptr_add p, 5000000000\n    return q\n")
    "e.f()";
  check_trap "huge alloc traps"
    "@f() -> i64:\nL_ENTRY:\n    p = alloc 5000000000\n    return p\n"
    "e.f()";
  check_trap "memcpy overflow traps"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 16\n    q = alloc 16\n"
     ^ "    memcpy q, p, 5000000000\n    return 0\n")
    "e.f()";
  check_run "bool/char extension"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 8\n"
     ^ "    store p+0, 1 as i1\n    a = load p+0 as i1\n"
     ^ "    store p+1, 128 as u8\n    b = load p+1 as u8\n"
     ^ "    store p+2, 255 as u8\n    c = load p+2 as i8\n"
     ^ "    s = add a, b\n    t = add s, c\n    return t\n")
    "console.log(e.f().toString())" "128";
  check_run "bump pages reading (release debt)"
    (let buf = Buffer.create 4096 in
     Buffer.add_string buf "@f() -> i64:\nL_ENTRY:\n";
     for i = 0 to 49 do
       Buffer.add_string buf
         (Printf.sprintf "    p%d = alloc 4096\n    !p%d\n" i i)
     done;
     Buffer.add_string buf "    return 0\n";
     Buffer.contents buf)
    "e.f();console.log(e.memory.buffer.byteLength)" "262144";
  (* browser caliber (BEAR six nails): no WASI assumed,
     memory exported as "memory", non-shared; JS glue only
     marshals.  Verified via Node V8 WebAssembly +
     instantiateStreaming(Response) as browser-equivalent
     instantiation; real-browser engine run still owed and
     disclosed.  Grow invalidates buffer: glue re-acquires. *)
  check_run "browser streaming+grow buffer reacquire"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 200000\n"
     ^ "    store p+0, 77 as i64\n    v = load p+0 as i64\n"
     ^ "    return v\n")
    ("const before=e.memory.buffer.byteLength;"
     ^ "const r=e.f();const after=e.memory.buffer.byteLength;"
     ^ "const view=new DataView(e.memory.buffer);"
     ^ "console.log(before+','+after+','+r.toString()+','"
     ^ "+view.getBigInt64(1032,true).toString())")
    "65536,262144,77,77";
  check_run "bigint untag large"
    ("@f(a: i64) -> i64:\nL_ENTRY:\n    s = add a, 1\n"
     ^ "    return s\n")
    "console.log(((e.f(9007199254740993n*2n+1n)-1n)/2n).toString())"
    "9007199254740993";
  check_run "float load/store/arith"
    ("@f(a: f64) -> f64:\nL_ENTRY:\n    p = alloc 8\n"
     ^ "    store p+0, a as f64\n    v = load p+0 as f64\n"
     ^ "    w = add v, v\n    return w\n")
    "console.log(e.f(1.25))" "2.5";
  check_run "atomic load/store/rmw/cmpxchg/fence"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 16\n"
     ^ "    atomic_store p+0, 40 as i64 seq_cst\n"
     ^ "    a = atomic_rmw_add p+0, 2 seq_cst\n"
     ^ "    b = atomic_load p+0 as i64 acquire\n"
     ^ "    old, okv = cmpxchg p+0, 42, 100 seq_cst acquire\n"
     ^ "    old2, ok2 = cmpxchg p+0, 42, 7 seq_cst acquire\n"
     ^ "    c = atomic_load p+0 as i64 seq_cst\n"
     ^ "    atomic_store p+8, -1 as i8 release\n"
     ^ "    d = atomic_load p+8 as i8 acquire\n"
     ^ "    e = atomic_rmw_min p+8, 5 as i8 seq_cst\n"
     ^ "    fence seq_cst\n"
     ^ "    s = add a, b\n    t = add s, c\n"
     ^ "    u = add t, old\n    v = add u, old2\n"
     ^ "    w = add v, d\n    x = add w, e\n"
     ^ "    y = add x, okv\n    z = add y, ok2\n"
     ^ "    return z\n")
    "console.log(e.f().toString())" "323";
  check_trap "atomic forged base traps"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = atomic_load p+0 as i64 seq_cst\n    return v\n")
    "e.f(4294968320n)";
  (* base range nail (BEAR review item 1): forged ptr outside
     [0, 2^32) must trap, never i32.wrap-alias a valid address.
     1024 is the first heap address; +/-2^32 aliases it. *)
  check_trap "load forged base +2^32 traps"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n    v = load p+0 as i64\n"
     ^ "    return v\n")
    "e.f(4294968320n)";
  check_trap "store forged base +2^32 traps"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n    store p+0, 1 as i64\n"
     ^ "    return 0\n")
    "e.f(4294968320n)";
  check_trap "load forged base -2^32 traps"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n    v = load p+0 as i64\n"
     ^ "    return v\n")
    "e.f(-4294966272n)";
  check_trap "store forged base -2^32 traps"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n    store p+0, 1 as i64\n"
     ^ "    return 0\n")
    "e.f(-4294966272n)";
  check_trap "memcpy forged dst +2^32 traps"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n    q = alloc 16\n"
     ^ "    memcpy p, q, 0\n    return 0\n")
    "e.f(4294968320n)";

  (* cluster 3: control flow dispatch, exn flag, statics *)
  check_run "loop sum 1..100"
    ("@f() -> i64:\nL_ENTRY:\n    i = 1\n    acc = 0\n"
     ^ "L_LOOP:\n    done = sgt i, 100\n    br done -> L_DONE, L_BODY\n"
     ^ "L_BODY:\n    acc = add acc, i\n    i = add i, 1\n    jmp L_LOOP\n"
     ^ "L_DONE:\n    return acc\n")
    "console.log(e.f().toString())" "5050";
  check_run "br if/else i64 cond"
    ("@f(a: i64) -> i64:\nL_ENTRY:\n    br a -> L_Y, L_N\n"
     ^ "L_Y:\n    return 1\nL_N:\n    return 2\n")
    "console.log(e.f(5n)+','+e.f(0n))" "1,2";
  check_run "switch chain void branches"
    ("@sink(a: i64) -> void:\nL_ENTRY:\n    return\n"
     ^ "@f(a: i64) -> i64:\nL_ENTRY:\n    c0 = eq a, 0\n"
     ^ "    br c0 -> L_0, L_C1\n"
     ^ "L_C1:\n    c1 = eq a, 1\n    br c1 -> L_1, L_D\n"
     ^ "L_0:\n    call @sink(a)\n    return 10\n"
     ^ "L_1:\n    call @sink(a)\n    return 11\n"
     ^ "L_D:\n    return 99\n")
    "console.log(e.f(0n)+','+e.f(1n)+','+e.f(7n))" "10,11,99";
  check_run "br_null"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n    br_null p -> L_NULL, L_OK\n"
     ^ "L_NULL:\n    return 0\nL_OK:\n    v = load p+0 as i64\n    return v\n")
    ("console.log(e.f(0n).toString());"
     ^ "new DataView(e.memory.buffer).setBigInt64(2048,33n,true);"
     ^ "console.log(e.f(2048n).toString())") "0\n33";
  check_run "nested loops"
    ("@f() -> i64:\nL_ENTRY:\n    i = 0\n    acc = 0\n"
     ^ "L_OUT:\n    od = sge i, 10\n    br od -> L_DONE, L_IN0\n"
     ^ "L_IN0:\n    j = 0\n"
     ^ "L_IN:\n    id = sge j, 10\n    br id -> L_NEXT, L_BODY\n"
     ^ "L_BODY:\n    acc = add acc, 1\n    j = add j, 1\n    jmp L_IN\n"
     ^ "L_NEXT:\n    i = add i, 1\n    jmp L_OUT\n"
     ^ "L_DONE:\n    return acc\n")
    "console.log(e.f().toString())" "100";
  check_err "jump undefined label loud"
    "@f() -> i64:\nL_ENTRY:\n    jmp L_NOPE\n";
  check_run "panic sets exn flag+code"
    "@f() -> i64:\nL_ENTRY:\n    panic(1701)\n"
    ("try{e.f();console.log('notrap')}catch(err){"
     ^ "console.log(e.sa_exn_flag.value+','+e.sa_exn_code.value)}")
    "1,1701";
  check_run "wasm trap leaves exn flag 0"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n    v = load p+0 as i64\n"
     ^ "    return v\n")
    ("try{e.f(4294968320n);console.log('notrap')}catch(err){"
     ^ "console.log(e.sa_exn_flag.value)}")
    "0";
  check_run "panic_msg ptr+len"
    ("@const MSG = utf8:\"boom\\n\"\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    panic_msg(42, &MSG, 5)\n")
    ("try{e.f()}catch(err){const p=Number(e.sa_exn_msg_ptr.value);"
     ^ "const l=Number(e.sa_exn_msg_len.value);"
     ^ "const bytes=new Uint8Array(e.memory.buffer,p,l);"
     ^ "console.log(e.sa_exn_code.value+','+new TextDecoder().decode(bytes))}")
    "42,boom";
  check_run "fallible try success"
    ("@g(a: i64) -> i64!:\nL_ENTRY:\n    return a\n"
     ^ "@f() -> i64!:\nL_ENTRY:\n    r = call @g(41)\n"
     ^ "    v = ? r\n    s = add v, 1\n    return s\n")
    "console.log(e.f().join(','))" "0,42";
  check_run "fallible early_return propagates"
    ("@g() -> i64!:\nL_ENTRY:\n    early_return\n"
     ^ "@f() -> i64!:\nL_ENTRY:\n    r = call @g()\n"
     ^ "    v = ? r\n    return v\n")
    "console.log(e.f().join(','))" "1,0";
  check_run "static string bytes + heap after statics"
    ("@const MSG = utf8:\"hello\"\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    p = &MSG\n"
     ^ "    a = load p+0 as u8\n    b = load p+4 as u8\n"
     ^ "    q = alloc 8\n    d = sub q, p\n"
     ^ "    s = add a, b\n    t = add s, d\n    return t\n")
    "console.log(e.f().toString())" "231";
  check_run "large static const heap disjoint"
    (let big = String.make 5000 'A' in
     "@const BIG = utf8:\"" ^ big ^ "\"\n"
     ^ "@const TAIL = utf8:\"Z\"\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    p = &TAIL\n"
     ^ "    a = load p+0 as u8\n    q = alloc 8\n"
     ^ "    store q+0, 7 as i64\n    v = load q+0 as i64\n"
     ^ "    b = load p+0 as u8\n    s = add a, b\n"
     ^ "    t = add s, v\n    return t\n")
    "console.log(e.f().toString())" "187";

  (* cluster 3b: extern capability imports + glue *)
  check_imports "cap_fs extern module granted"
    ("@extern sa_fs_read(fd: i64) -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    r = call @sa_fs_read(3)\n    return r\n")
    "{sa_cap_fs:{sa_fs_read:(fd)=>fd*10n}}"
    "console.log(e.f().toString())" "30";
  check_link_fail "cap_fs extern ungranted link fails loud"
    ("@extern sa_fs_read(fd: i64) -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    r = call @sa_fs_read(3)\n    return r\n")
    "{sa:{sa_fs_read:(fd)=>fd}}";
  check_imports "cap_net extern module granted"
    ("@extern sa_net_send(fd: i64) -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    r = call @sa_net_send(2)\n    return r\n")
    "{sa_cap_net:{sa_net_send:(fd)=>fd+5n}}"
    "console.log(e.f().toString())" "7";
  check_run "uncalled extern not imported"
    ("@extern sa_fs_read(fd: i64) -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    return 9\n")
    "console.log(e.f().toString())" "9";
  check_imports "extern fallible multi-value"
    ("@extern host_maybe(a: i64) -> i64!\n"
     ^ "@f() -> i64!:\nL_ENTRY:\n    r = call @host_maybe(41)\n"
     ^ "    v = ? r\n    s = add v, 1\n    return s\n")
    "{sa:{host_maybe:(a)=>[0n,a]}}"
    "console.log(e.f().join(','))" "0,42";
  check_glue "glue grant+string utf8+bigint untag"
    ("@const MSG = utf8:\"h\\xc3\\xa9llo\"\n"
     ^ "@extern sa_log(p: ptr, len: u64) -> void\n"
     ^ "@extern sa_fs_size() -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    call @sa_log(&MSG, 6)\n"
     ^ "    r = call @sa_fs_size()\n    return r\n")
    ("let api,captured='';"
     ^ "api=await instantiateSaWasm(bytes,"
     ^ "{sa_log:(p,l)=>{captured=api.readString(p,l)},"
     ^ "sa_fs_size:()=>9007199254740993n*2n+1n},['cap_fs']);"
     ^ "const r=api.instance.exports.f();"
     ^ "console.log(requiredCapabilities.join('+')+','+captured+','"
     ^ "+api.untagInt(r).toString())")
    "cap_fs,h\xc3\xa9llo,9007199254740993";
  check_glue "glue ungranted capability loud"
    ("@extern sa_fs_size() -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    r = call @sa_fs_size()\n    return r\n")
    ("try{await instantiateSaWasm(bytes,{sa_fs_size:()=>1n},[]);"
     ^ "console.log('linked')}catch(e){console.log(e.message)}")
    "sa-wasm: capability not granted: cap_fs";
  check_glue "glue missing host loud no stub"
    ("@extern host_add(a: i64) -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    r = call @host_add(1)\n    return r\n")
    ("try{await instantiateSaWasm(bytes,{},[]);"
     ^ "console.log('linked')}catch(e){console.log(e.message)}")
    "sa-wasm: missing host extern: host_add";
  check_glue "glue host throw is JS throw class"
    ("@extern host_boom() -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    r = call @host_boom()\n    return r\n")
    ("const api=await instantiateSaWasm(bytes,"
     ^ "{host_boom:()=>{throw new Error('kaput')}},[]);"
     ^ "try{api.instance.exports.f();console.log('nothrow')}"
     ^ "catch(e){console.log(e.message+','"
     ^ "+api.instance.exports.sa_exn_flag.value)}")
    "sa extern host_boom threw: kaput,0";

  (* cluster 4: shrink, BEAR order, each step A/B+differential *)
  check_shrink "shrink1 reachable prunes dead fn/const/extern"
    ("@const DEAD = utf8:\"dead-dead-dead-dead-dead-dead-dead-dead\"\n"
     ^ "@extern sa_fs_read(fd: i64) -> i64\n"
     ^ "@used(a: i64) -> i64:\nL_ENTRY:\n    s = add a, 1\n    return s\n"
     ^ "@dead(a: i64) -> i64:\nL_ENTRY:\n    x = mul a, 12345\n"
     ^ "    y = add x, 6789\n    z = mul y, 3\n"
     ^ "    r = call @sa_fs_read(z)\n    return r\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    r = call @used(41)\n    return r\n")
    "{sa_cap_fs:{sa_fs_read:(x)=>x}}"
    "console.log(e.main().toString())" "42" [1];
  check_shrink "shrink2 dedup equivalent, cap-different externs kept"
    ("@extern sa_fs_read(fd: i64) -> i64\n"
     ^ "@extern sa_net_send(fd: i64) -> i64\n"
     ^ "@dup_a(a: i64) -> i64:\nL_ENTRY:\n    x = mul a, 3\n"
     ^ "    y = add x, 5\n    return y\n"
     ^ "@dup_b(q: i64) -> i64:\nL_ENTRY:\n    m = mul q, 3\n"
     ^ "    n = add m, 5\n    return n\n"
     ^ "@via_fs(a: i64) -> i64:\nL_ENTRY:\n"
     ^ "    r = call @sa_fs_read(a)\n    return r\n"
     ^ "@via_net(a: i64) -> i64:\nL_ENTRY:\n"
     ^ "    r = call @sa_net_send(a)\n    return r\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    a = call @dup_a(10)\n"
     ^ "    b = call @dup_b(10)\n    c = call @via_fs(1)\n"
     ^ "    d = call @via_net(2)\n    s = add a, b\n"
     ^ "    t = add s, c\n    u = add t, d\n    return u\n")
    "{sa_cap_fs:{sa_fs_read:(x)=>x+100n},sa_cap_net:{sa_net_send:(x)=>x+200n}}"
    "console.log(e.main().toString())" "373" [2];
  check_shrink "shrink2 exported duplicate keeps alias"
    ("@export dup_a(a: i64) -> i64:\nL_ENTRY:\n    x = mul a, 7\n"
     ^ "    y = add x, 1\n    return y\n"
     ^ "@export dup_b(q: i64) -> i64:\nL_ENTRY:\n    m = mul q, 7\n"
     ^ "    n = add m, 1\n    return n\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    return 0\n")
    "{}"
    "console.log(e.dup_a(6n).toString()+','+e.dup_b(6n).toString())"
    "43,43" [2];
  check_shrink "shrink3 single-use inline"
    ("@leaf(a: i64) -> i64:\nL_ENTRY:\n    s = add a, a\n    return s\n"
     ^ "@wrap(a: i64) -> i64:\nL_ENTRY:\n    x = call @leaf(a)\n"
     ^ "    y = call @leaf(x)\n    s = add y, 2\n    return s\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    r = call @wrap(10)\n    return r\n")
    "{}" "console.log(e.main().toString())" "42" [3];
  check_shrink "shrink4 recheck dead assign orphans const"
    ("@const MSG = utf8:\"orphan-orphan-orphan-orphan-orphan-orphan\"\n"
     ^ "@wrap(a: i64) -> i64:\nL_ENTRY:\n    p = &MSG\n"
     ^ "    s = add a, 2\n    return s\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    r = call @wrap(40)\n    return r\n")
    "{}" "console.log(e.main().toString())" "42" [3; 4];
  check_shrink "shrink library no-root keeps exports"
    ("@dup_a(a: i64) -> i64:\nL_ENTRY:\n    s = add a, 1\n    return s\n"
     ^ "@unused(a: i64) -> i64:\nL_ENTRY:\n    s = add a, 2\n    return s\n")
    "{}"
    "console.log(e.dup_a(1n).toString()+','+e.unused(1n).toString())"
    "2,3" [];
  (* cluster 5: ADT/closure layout, memory maximum, arena *)
  check_run "vtable call_indirect closure object"
    ("@const VT = vtable { call = @dbl }\n"
     ^ "@dbl(&self: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = load self+0 as i64\n    r = add v, v\n    return r\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    slot = alloc 16\n"
     ^ "    store slot+0, 21 as i64\n    store slot+8, &VT as ptr\n"
     ^ "    fnp = load slot+8 as ptr\n    fn = load fnp+0 as ptr\n"
     ^ "    cellp = ptr_add slot, 0\n"
     ^ "    v = call_indirect fn(&cellp)\n    return v\n")
    "console.log(e.main().toString())" "42";
  check_run "adt tag word + payload inline match"
    ("@f() -> i64:\nL_ENTRY:\n    o = alloc 24\n"
     ^ "    store o+0, 288230376151711746 as i64\n"
     ^ "    store o+8, 40 as i64\n    store o+16, 2 as i64\n"
     ^ "    tag = load o+0 as i64\n"
     ^ "    kind = shr tag, 56\n    ctor = and tag, 72057594037927935\n"
     ^ "    k4 = eq kind, 4\n    br k4 -> L_K, L_NO\n"
     ^ "L_K:\n    c2 = eq ctor, 2\n    br c2 -> L_Y, L_NO\n"
     ^ "L_Y:\n    a = load o+8 as i64\n    b = load o+16 as i64\n"
     ^ "    s = add a, b\n    return s\n"
     ^ "L_NO:\n    return 0\n")
    "console.log(e.f().toString())" "42";
  check_run "array layout len/cap/elems sum"
    ("@f() -> i64:\nL_ENTRY:\n    a = alloc 56\n"
     ^ "    store a+0, 5 as i64\n    store a+8, 5 as i64\n"
     ^ "    store a+16, 1 as i64\n    store a+24, 2 as i64\n"
     ^ "    store a+32, 3 as i64\n    store a+40, 4 as i64\n"
     ^ "    store a+48, 5 as i64\n"
     ^ "    len = load a+0 as i64\n    i = 0\n    acc = 0\n"
     ^ "L_LOOP:\n    done = sge i, len\n    br done -> L_DONE, L_BODY\n"
     ^ "L_BODY:\n    off = mul i, 8\n    base = ptr_add a, 16\n"
     ^ "    ep = ptr_add base, off\n    v = load ep+0 as i64\n"
     ^ "    acc = add acc, v\n    i = add i, 1\n    jmp L_LOOP\n"
     ^ "L_DONE:\n    return acc\n")
    "console.log(e.f().toString())" "15";
  check_run "struct const packed static"
    ("@const S = struct { a: 4 = utf8:\"wxyz\", b: 4 = utf8:\"ABCD\" }\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    p = &S\n"
     ^ "    a = load p+0 as u8\n    b = load p+4 as u8\n"
     ^ "    s = add a, b\n    return s\n")
    "console.log(e.f().toString())" "184";
  check_trap "forged closure code_index traps"
    ("@export dbl(&self: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = load self+0 as i64\n    return v\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    c = alloc 16\n"
     ^ "    store c+0, 9999 as i64\n    store c+8, 0 as i64\n"
     ^ "    v = call_indirect c(&c)\n    return v\n")
    "e.main()";
  check_trap "forged closure ptr +2^32 traps"
    ("@dbl(&self: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = load self+0 as i64\n    return v\n"
     ^ "@main(p: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = call_indirect p(&p)\n    return v\n")
    "e.main(4294968320n)";
  check_err "call_indirect ambiguous signature loud"
    ("@export a(x: i32) -> i64:\nL_ENTRY:\n    return x\n"
     ^ "@export b(x: i64) -> i64:\nL_ENTRY:\n    return x\n"
     ^ "@main(p: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = call_indirect p(41)\n    return v\n");
  check_run "memory maximum 16384 pages declared"
    "@f() -> i64:\nL_ENTRY:\n    return 0\n"
    ("let over;try{over=e.memory.grow(16384)}catch(err){over='throw'}"
     ^ "console.log(over+','+e.memory.grow(1)+','"
     ^ "+e.memory.buffer.byteLength)") "throw,1,131072";
  check_glue "glue makeClosure captures + arena checkpoint"
    ("@addcap(&self: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    n = load self+8 as i64\n    a = load self+16 as i64\n"
     ^ "    b = load self+24 as i64\n    s = add a, b\n"
     ^ "    t = add s, n\n    return t\n"
     ^ "@apply(f: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = call_indirect f(&f)\n    return v\n"
     ^ "@alloc8() -> i64:\nL_ENTRY:\n    p = alloc 8\n    return p\n")
    ("const api=await instantiateSaWasm(bytes,{},[]);"
     ^ "const c=api.makeClosure('addcap',[40n,0n]);"
     ^ "const r=api.instance.exports.apply(c);"
     ^ "const cp=api.arenaCheckpoint();"
     ^ "const p1=api.instance.exports.alloc8();"
     ^ "api.arenaRestore(cp);"
     ^ "const p2=api.instance.exports.alloc8();"
     ^ "console.log(r.toString()+','+(p1===p2)+','"
     ^ "+(closureTargets.addcap>=0))")
    "42,true,true";
  (* cluster 6: carried_sig narrowing *)
  check_run "call_indirect carried_sig narrows ambiguity"
    ("@export a(x: i64) -> i64:\nL_ENTRY:\n    r = add x, 1\n    return r\n"
     ^ "@export b(x: f64) -> f64:\nL_ENTRY:\n    return x\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    c = alloc 16\n"
     ^ "    store c+0, 0 as i64\n    store c+8, 0 as i64\n"
     ^ "    v = call_indirect c(41) : (i64) -> i64\n    return v\n")
    "console.log(e.main().toString())" "42";
  check_run "call_indirect carried_sig fallible narrows"
    ("@export a(x: i64) -> i64!:\nL_ENTRY:\n    r = add x, 1\n    return r\n"
     ^ "@export b(x: f64) -> f64:\nL_ENTRY:\n    return x\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    c = alloc 16\n"
     ^ "    store c+0, 0 as i64\n    store c+8, 0 as i64\n"
     ^ "    v = call_indirect c(41) : (i64) -> i64!\n    return v\n")
    "console.log(e.main().toString())" "42";
  check_err "call_indirect carried_sig mismatch loud"
    ("@export a(x: i64) -> i64:\nL_ENTRY:\n    return x\n"
     ^ "@main(p: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = call_indirect p(&p) : (i32) -> i32\n    return v\n");
  check_err "call_indirect carried_sig arity mismatch loud"
    ("@export a(x: i64) -> i64:\nL_ENTRY:\n    return x\n"
     ^ "@main(p: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = call_indirect p(&p) : (i64, i64) -> i64\n"
     ^ "    return v\n");
  check_run "stack_alloc exit restore reuses region"
    ("@export f() -> i64:\nL_ENTRY:\n    p = stack_alloc 4096\n"
     ^ "    store p+0, 42 as i64\n    v = load p+0 as i64\n"
     ^ "    return v\n")
    ("const h0=e.sa_heap_ptr.value;const a=e.f();"
     ^ "const h1=e.sa_heap_ptr.value;const b=e.f();"
     ^ "console.log(a+','+b+','+(h0===h1)+','"
     ^ "+(e.sa_heap_ptr.value===h0))")
    "42,42,true,true";
  (* cluster 7: census-driven fixes + try_table form *)
  check_imports "register reused at i32 then i64 widths"
    (("@extern host_code() -> i32\n"
      ^ "@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n"
      ^ "    c = eq v, want\n    br c -> L_Y, L_N\n"
      ^ "L_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n"
      ^ "@main() -> i64:\nL_ENTRY:\n"
      ^ "    r = call @host_code()\n"
      ^ "    c = call @chk(r, 7)\n"
      ^ "    r = add r, 35\n"
      ^ "    s = add r, c\n    return s\n"))
    "{sa:{host_code:()=>7}}"
    "console.log(e.main().toString())" "43";
  check_run "assert_pred holds + assume family nop"
    ("@f() -> i64:\nL_ENTRY:\n    x = add 40, 2\n"
     ^ "    assert_pred x lt 100\n"
     ^ "    assume_pred x gt 0 from contract:bounds:1\n"
     ^ "    return x\n")
    "console.log(e.f().toString())" "42";
  check_run "assert_pred failure exn code 191"
    ("@f() -> i64:\nL_ENTRY:\n    x = add 40, 2\n"
     ^ "    assert_pred x lt 10\n    return 0\n")
    ("try{e.f();console.log('notrap')}catch(err){"
     ^ "console.log(e.sa_exn_flag.value+','+e.sa_exn_code.value)}")
    "1,191";
  check_run "float literal f64.const"
    "@f() -> f64:\nL_ENTRY:\n    return 1.5\n"
    "console.log(e.f())" "1.5";
  (* try_table second form: panic throws sa_exn_tag, trap and
     JS host throw stay distinct; exn globals still set *)
  let check_try_table name src imports_js js want =
    match
      (try Ok (Emit_wasm.emit_wasm_try_table
                 (Flattener.parse_string src))
       with e -> Error (Printexc.to_string e))
    with
    | Error msg -> report name false ("emit: " ^ msg)
    | Ok wasm ->
        let status, out = run_node_imports wasm imports_js js in
        report name (status = Unix.WEXITED 0 && out = want)
          (Printf.sprintf "out=%S want=%S" out want)
  in
  check_try_table "try_table panic_msg throws sa_exn_tag"
    ("@const MSG = utf8:\"boom\\n\"\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    panic_msg(42, &MSG, 5)\n")
    "{}"
    ("try{e.f();console.log('nothrow')}catch(err){"
     ^ "const t=e.sa_exn_tag;"
     ^ "console.log((err instanceof WebAssembly.Exception)+','"
     ^ "+err.is(t)+','+err.getArg(t,0)+','+err.getArg(t,2)+','"
     ^ "+e.sa_exn_flag.value+','+e.sa_exn_code.value)}")
    "true,true,42,5,1,42";
  check_try_table "try_table bounds trap is not sa_exn"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n    v = load p+0 as i64\n"
     ^ "    return v\n")
    "{}"
    ("try{e.f(4294968320n);console.log('notrap')}catch(err){"
     ^ "console.log((err instanceof WebAssembly.Exception)+','"
     ^ "+e.sa_exn_flag.value)}")
    "false,0";
  check_try_table "try_table host JS throw is not sa_exn"
    ("@extern host_boom() -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    r = call @host_boom()\n"
     ^ "    return r\n")
    "{sa:{host_boom:()=>{throw new Error('host')}}}"
    ("try{e.f();console.log('nothrow')}catch(err){"
     ^ "console.log((err instanceof WebAssembly.Exception)+','"
     ^ "+err.message+','+e.sa_exn_flag.value)}")
    "false,host,0";
  check_try_table "try_table normal return unchanged"
    "@f() -> i64:\nL_ENTRY:\n    return 42\n"
    "{}"
    "console.log(e.f().toString()+','+e.sa_exn_flag.value)"
    "42,0";
  (* cluster 8: thread/goroutine synchronous runtime.
     Spawn/create runs the entry now (interp model); handles
     are opaque small ints; no host imports for these. *)
  let chk_fn =
    "@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n"
    ^ "    ok = eq v, want\n    br ok -> L_Y, L_N\n"
    ^ "L_Y:\n    return 1\nL_N:\n    return 0\n" in
  let chk32_fn =
    "@chk32(v: i32, want: i32) -> i64:\nL_ENTRY:\n"
    ^ "    ok = eq v, want\n    br ok -> L_Y, L_N\n"
    ^ "L_Y:\n    return 1\nL_N:\n    return 0\n" in
  check_run "task spawn sync + monitor + detach + supervised"
    (chk_fn
     ^ "@extern sa_task_spawn(*entry: ptr, arg: ptr, &out_handle: ptr) -> i32\n"
     ^ "@extern sa_task_spawn_supervised(*entry: ptr, arg: ptr, *sink: ptr, *sink_ctx: ptr, &out_handle: ptr) -> i32\n"
     ^ "@extern sa_task_join(handle: u64) -> i32\n"
     ^ "@extern sa_task_detach(handle: u64) -> i32\n"
     ^ "@extern sa_task_monitor(handle: u64, &out_chan: ptr) -> i32\n"
     ^ "@extern sa_task_trap_info(handle: u64, &out_code: ptr, &out_msg_ptr: ptr, &out_msg_len: ptr) -> i32\n"
     ^ "@extern sa_chan_recv(handle: u64, &out_value: ptr, &out_closed: ptr) -> i32\n"
     ^ "@extern sa_chan_destroy(handle: u64) -> i32\n"
     ^ "@const W_VT = vtable { call = @worker }\n"
     ^ "@worker(arg: ptr) -> void:\nL_ENTRY:\n"
     ^ "    v = load arg+0 as i64\n    v2 = add v, 42\n"
     ^ "    store arg+0, v2 as i64\n    return\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    cnt = 0\n"
     ^ "    slot = alloc 8\n    cell = alloc 8\n"
     ^ "    out = alloc 16\n    closed = alloc 8\n"
     ^ "    store cell+0, 0 as i64\n"
     ^ "    vt = &W_VT\n    fncell = load vt+0 as ptr\n"
     ^ "    raw = *fncell\n    safe = assume_safe raw\n"
     ^ "    st = call @sa_task_spawn(*safe, cell, &slot)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    h1 = load slot+0 as u64\n"
     ^ "    v = load cell+0 as i64\n"
     ^ "    c = call @chk(v, 42)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_monitor(h1, &slot)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    mch = load slot+0 as u64\n"
     ^ "    st = call @sa_task_trap_info(h1, &slot, &out, &closed)\n"
     ^ "    c = call @chk(st, 2)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_recv(mch, &out, &closed)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    v = load out+0 as i64\n"
     ^ "    c = call @chk(v, h1)\n    cnt = add cnt, c\n"
     ^ "    v = load out+8 as i64\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    v = load closed+0 as i64\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_destroy(mch)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_detach(h1)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_detach(h1)\n"
     ^ "    c = call @chk(st, 2)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_monitor(h1, &slot)\n"
     ^ "    c = call @chk(st, 2)\n    cnt = add cnt, c\n"
     ^ "    v = load slot+0 as i64\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_spawn_supervised(*safe, cell, *safe, *cell, &slot)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    h2 = load slot+0 as u64\n"
     ^ "    v = load cell+0 as i64\n"
     ^ "    c = call @chk(v, 84)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_join(h2)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_detach(h2)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    return cnt\n")
    "console.log(e.main().toString())" "17";
  check_run "chan buffered send/recv/len/cap/close/destroy"
    (chk_fn
     ^ "@extern sa_chan_make(capacity: u32, &out_handle: ptr) -> i32\n"
     ^ "@extern sa_chan_send(handle: u64, *value: ptr) -> i32\n"
     ^ "@extern sa_chan_recv(handle: u64, &out_value: ptr, &out_closed: ptr) -> i32\n"
     ^ "@extern sa_chan_len(handle: u64, &out_len: ptr) -> i32\n"
     ^ "@extern sa_chan_cap(handle: u64, &out_cap: ptr) -> i32\n"
     ^ "@extern sa_chan_close(handle: u64) -> i32\n"
     ^ "@extern sa_chan_destroy(handle: u64) -> i32\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    cnt = 0\n"
     ^ "    slot = alloc 8\n    val = alloc 16\n"
     ^ "    out = alloc 16\n    closed = alloc 8\n"
     ^ "    st = call @sa_chan_make(4, &slot)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    ch = load slot+0 as u64\n"
     ^ "    store val+0, 40 as i64\n    store val+8, 2 as i64\n"
     ^ "    st = call @sa_chan_send(ch, *val)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    store val+0, 7 as i64\n    store val+8, 8 as i64\n"
     ^ "    st = call @sa_chan_send(ch, *val)\n"
     ^ "    st = call @sa_chan_len(ch, &slot)\n"
     ^ "    v = load slot+0 as i64\n"
     ^ "    c = call @chk(v, 2)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_cap(ch, &slot)\n"
     ^ "    v = load slot+0 as i64\n"
     ^ "    c = call @chk(v, 4)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_recv(ch, &out, &closed)\n"
     ^ "    v = load out+0 as i64\n"
     ^ "    c = call @chk(v, 40)\n    cnt = add cnt, c\n"
     ^ "    v = load out+8 as i64\n"
     ^ "    c = call @chk(v, 2)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_close(ch)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_recv(ch, &out, &closed)\n"
     ^ "    v = load out+0 as i64\n"
     ^ "    c = call @chk(v, 7)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_recv(ch, &out, &closed)\n"
     ^ "    v = load closed+0 as i64\n"
     ^ "    c = call @chk(v, 1)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_destroy(ch)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_len(ch, &slot)\n"
     ^ "    c = call @chk(st, 3)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_destroy(0)\n"
     ^ "    c = call @chk(st, 1)\n    cnt = add cnt, c\n"
     ^ "    return cnt\n")
    "console.log(e.main().toString())" "12";
  check_run "chan send on closed panics 109"
    ("@extern sa_chan_make(capacity: u32, &out_handle: ptr) -> i32\n"
     ^ "@extern sa_chan_send(handle: u64, *value: ptr) -> i32\n"
     ^ "@extern sa_chan_close(handle: u64) -> i32\n"
     ^ "@main() -> i64:\nL_ENTRY:\n"
     ^ "    slot = alloc 8\n    val = alloc 16\n"
     ^ "    st = call @sa_chan_make(1, &slot)\n"
     ^ "    ch = load slot+0 as u64\n"
     ^ "    st = call @sa_chan_close(ch)\n"
     ^ "    st = call @sa_chan_send(ch, *val)\n"
     ^ "    return st\n")
    ("try{e.main();console.log('notrap')}catch(err){"
     ^ "console.log(e.sa_exn_flag.value+','+e.sa_exn_code.value+','"
     ^ "+e.sa_exn_msg_len.value)}")
    "1,109,31";
  check_run "chan select default/timeout/blocked/send/recv"
    (chk_fn
     ^ "@extern sa_chan_make(capacity: u32, &out_handle: ptr) -> i32\n"
     ^ "@extern sa_chan_send(handle: u64, *value: ptr) -> i32\n"
     ^ "@extern sa_chan_select(*cases: ptr, *ops: ptr, *slots: ptr, count: u64, has_default: u32, timeout_ns: i64, &out_index: ptr, &out_closed: ptr) -> i32\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    cnt = 0\n"
     ^ "    slot = alloc 8\n    cases = alloc 8\n"
     ^ "    ops = alloc 8\n    slots = alloc 16\n"
     ^ "    idx = alloc 8\n    closed = alloc 8\n"
     ^ "    val = alloc 16\n"
     ^ "    st = call @sa_chan_make(4, &slot)\n"
     ^ "    ch = load slot+0 as u64\n"
     ^ "    store cases+0, ch as u64\n"
     ^ "    store ops+0, 0 as u32\n"
     ^ "    store closed+0, 99 as u64\n"
     ^ "    st = call @sa_chan_select(*cases, *ops, *slots, 1, 1, 16000000, &idx, &closed)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    v = load idx+0 as i64\n"
     ^ "    c = call @chk(v, -1)\n    cnt = add cnt, c\n"
     ^ "    v = load closed+0 as i64\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_select(*cases, *ops, *slots, 1, 0, 0, &idx, &closed)\n"
     ^ "    v = load idx+0 as i64\n"
     ^ "    c = call @chk(v, -2)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_select(*cases, *ops, *slots, 1, 0, 50000000, &idx, &closed)\n"
     ^ "    v = load idx+0 as i64\n"
     ^ "    c = call @chk(v, -2)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_chan_select(*cases, *ops, *slots, 1, 0, -1, &idx, &closed)\n"
     ^ "    c = call @chk(st, 1073741824)\n    cnt = add cnt, c\n"
     ^ "    store val+0, 40 as i64\n    store val+8, 2 as i64\n"
     ^ "    st = call @sa_chan_send(ch, *val)\n"
     ^ "    st = call @sa_chan_select(*cases, *ops, *slots, 1, 1, 0, &idx, &closed)\n"
     ^ "    v = load idx+0 as i64\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    v = load slots+0 as i64\n"
     ^ "    c = call @chk(v, 40)\n    cnt = add cnt, c\n"
     ^ "    v = load slots+8 as i64\n"
     ^ "    c = call @chk(v, 2)\n    cnt = add cnt, c\n"
     ^ "    store ops+0, 1 as u32\n"
     ^ "    store slots+0, 9 as i64\n    store slots+8, 9 as i64\n"
     ^ "    st = call @sa_chan_select(*cases, *ops, *slots, 1, 0, 0, &idx, &closed)\n"
     ^ "    v = load idx+0 as i64\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    store ops+0, 0 as u32\n"
     ^ "    st = call @sa_chan_select(*cases, *ops, *slots, 1, 0, 0, &idx, &closed)\n"
     ^ "    v = load slots+0 as i64\n"
     ^ "    c = call @chk(v, 9)\n    cnt = add cnt, c\n"
     ^ "    return cnt\n")
    "console.log(e.main().toString())" "11";
  check_run "sync mutex/rwlock/once/waitgroup/destroy"
    (chk_fn
     ^ "@extern sa_sync_mutex_new(&out_handle: ptr) -> i32\n"
     ^ "@extern sa_sync_mutex_lock(handle: u64) -> i32\n"
     ^ "@extern sa_sync_mutex_unlock(handle: u64) -> i32\n"
     ^ "@extern sa_sync_mutex_try_lock(handle: u64, &out_acquired: ptr) -> i32\n"
     ^ "@extern sa_sync_rwlock_new(&out_handle: ptr) -> i32\n"
     ^ "@extern sa_sync_rwlock_rlock(handle: u64) -> i32\n"
     ^ "@extern sa_sync_rwlock_runlock(handle: u64) -> i32\n"
     ^ "@extern sa_sync_rwlock_lock(handle: u64) -> i32\n"
     ^ "@extern sa_sync_rwlock_unlock(handle: u64) -> i32\n"
     ^ "@extern sa_sync_once_new(&out_handle: ptr) -> i32\n"
     ^ "@extern sa_sync_once_do(handle: u64, *entry: ptr, arg: ptr) -> i32\n"
     ^ "@extern sa_sync_waitgroup_new(&out_handle: ptr) -> i32\n"
     ^ "@extern sa_sync_waitgroup_add(handle: u64, delta: i64) -> i32\n"
     ^ "@extern sa_sync_waitgroup_done(handle: u64) -> i32\n"
     ^ "@extern sa_sync_waitgroup_wait(handle: u64) -> i32\n"
     ^ "@extern sa_sync_destroy(handle: u64) -> i32\n"
     ^ "@const O_VT = vtable { call = @once_fn }\n"
     ^ "@once_fn(arg: ptr) -> void:\nL_ENTRY:\n"
     ^ "    v = load arg+0 as i64\n    v2 = add v, 1\n"
     ^ "    store arg+0, v2 as i64\n    return\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    cnt = 0\n"
     ^ "    slot = alloc 8\n    acq = alloc 8\n    cell = alloc 8\n"
     ^ "    store cell+0, 40 as i64\n"
     ^ "    st = call @sa_sync_mutex_new(&slot)\n"
     ^ "    mu = load slot+0 as u64\n"
     ^ "    st = call @sa_sync_mutex_try_lock(mu, &acq)\n"
     ^ "    v = load acq+0 as u32\n"
     ^ "    c = call @chk(v, 1)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_mutex_try_lock(mu, &acq)\n"
     ^ "    v = load acq+0 as u32\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_mutex_unlock(mu)\n"
     ^ "    st = call @sa_sync_mutex_lock(mu)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_mutex_unlock(mu)\n"
     ^ "    st = call @sa_sync_destroy(mu)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_destroy(mu)\n"
     ^ "    c = call @chk(st, 3)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_destroy(0)\n"
     ^ "    c = call @chk(st, 1)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_rwlock_new(&slot)\n"
     ^ "    rw = load slot+0 as u64\n"
     ^ "    st = call @sa_sync_rwlock_rlock(rw)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_rwlock_rlock(rw)\n"
     ^ "    st = call @sa_sync_rwlock_runlock(rw)\n"
     ^ "    st = call @sa_sync_rwlock_lock(rw)\n"
     ^ "    st = call @sa_sync_rwlock_unlock(rw)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_rwlock_rlock(9999)\n"
     ^ "    c = call @chk(st, 3)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_once_new(&slot)\n"
     ^ "    once = load slot+0 as u64\n"
     ^ "    vt = &O_VT\n    fncell = load vt+0 as ptr\n"
     ^ "    raw = *fncell\n    safe = assume_safe raw\n"
     ^ "    st = call @sa_sync_once_do(once, *safe, cell)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_once_do(once, *safe, cell)\n"
     ^ "    v = load cell+0 as i64\n"
     ^ "    c = call @chk(v, 41)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_once_do(9999, *safe, cell)\n"
     ^ "    c = call @chk(st, 3)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_sync_waitgroup_new(&slot)\n"
     ^ "    wg = load slot+0 as u64\n"
     ^ "    st = call @sa_sync_waitgroup_add(wg, 2)\n"
     ^ "    st = call @sa_sync_waitgroup_done(wg)\n"
     ^ "    st = call @sa_sync_waitgroup_done(wg)\n"
     ^ "    st = call @sa_sync_waitgroup_wait(wg)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    return cnt\n")
    "console.log(e.main().toString())" "13";
  check_run "thr create/join/tls/self/mutex/cond"
    (chk_fn ^ chk32_fn
     ^ "@extern sa_thr_create(*entry: ptr, arg: u64, stack_bytes: u64, &out: ptr) -> i32\n"
     ^ "@extern sa_thr_join(handle: ptr, out_result: ptr) -> i32\n"
     ^ "@extern sa_thr_detach(handle: ptr) -> i32\n"
     ^ "@extern sa_thr_self_id() -> u64\n"
     ^ "@extern sa_thr_yield() -> i32\n"
     ^ "@extern sa_thr_tls_get() -> u64\n"
     ^ "@extern sa_thr_tls_set(v: u64) -> i32\n"
     ^ "@extern sa_thr_mutex_init(m: ptr) -> i32\n"
     ^ "@extern sa_thr_mutex_lock(m: ptr) -> i32\n"
     ^ "@extern sa_thr_mutex_try_lock(m: ptr) -> i32\n"
     ^ "@extern sa_thr_mutex_unlock(m: ptr) -> i32\n"
     ^ "@extern sa_thr_mutex_owner(m: ptr) -> u64\n"
     ^ "@extern sa_thr_cond_init(c: ptr) -> i32\n"
     ^ "@extern sa_thr_cond_wait(c: ptr, m: ptr, timeout_ms: i64) -> i32\n"
     ^ "@extern sa_thr_cond_signal(c: ptr) -> i32\n"
     ^ "@const T_VT = vtable { call = @thr_fn }\n"
     ^ "@thr_fn(arg: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    st = call @sa_thr_tls_set(99)\n"
     ^ "    tid = call @sa_thr_self_id()\n"
     ^ "    store arg+8, tid as i64\n"
     ^ "    v = load arg+0 as i64\n    r = add v, 1\n"
     ^ "    return r\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    cnt = 0\n"
     ^ "    slot = alloc 8\n    blk = alloc 16\n"
     ^ "    res = alloc 8\n    m = alloc 32\n    cond = alloc 32\n"
     ^ "    store blk+0, 41 as i64\n"
     ^ "    st = call @sa_thr_tls_set(7)\n"
     ^ "    vt = &T_VT\n    fncell = load vt+0 as ptr\n"
     ^ "    raw = *fncell\n    safe = assume_safe raw\n"
     ^ "    c = call @sa_thr_create(*safe, blk, 0, &slot)\n"
     ^ "    x = call @chk(c, 0)\n    cnt = add cnt, x\n"
     ^ "    h = load slot+0 as i64\n"
     ^ "    v = load blk+8 as i64\n"
     ^ "    big = sgt v, 100000\n"
     ^ "    x = call @chk(big, 1)\n    cnt = add cnt, x\n"
     ^ "    v = call @sa_thr_tls_get()\n"
     ^ "    x = call @chk(v, 7)\n    cnt = add cnt, x\n"
     ^ "    v = call @sa_thr_self_id()\n"
     ^ "    x = call @chk(v, 1)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_join(h, res)\n"
     ^ "    x = call @chk(c, 0)\n    cnt = add cnt, x\n"
     ^ "    v = load res+0 as i64\n"
     ^ "    x = call @chk(v, 42)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_join(h, res)\n"
     ^ "    x = call @chk32(c, -22)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_detach(h)\n"
     ^ "    x = call @chk32(c, -22)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_create(*safe, blk, 1073741825, &slot)\n"
     ^ "    x = call @chk32(c, -22)\n    cnt = add cnt, x\n"
     ^ "    v = load slot+0 as i64\n"
     ^ "    x = call @chk(v, 0)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_yield()\n"
     ^ "    x = call @chk(c, 0)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_mutex_init(m)\n"
     ^ "    c = call @sa_thr_mutex_lock(m)\n"
     ^ "    x = call @chk(c, 0)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_mutex_try_lock(m)\n"
     ^ "    x = call @chk32(c, -16)\n    cnt = add cnt, x\n"
     ^ "    v = call @sa_thr_mutex_owner(m)\n"
     ^ "    x = call @chk(v, 1)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_cond_init(cond)\n"
     ^ "    c = call @sa_thr_cond_wait(cond, m, 0)\n"
     ^ "    x = call @chk32(c, -110)\n    cnt = add cnt, x\n"
     ^ "    v = call @sa_thr_mutex_owner(m)\n"
     ^ "    x = call @chk(v, 1)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_cond_signal(cond)\n"
     ^ "    x = call @chk(c, 0)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_mutex_unlock(m)\n"
     ^ "    v = call @sa_thr_mutex_owner(m)\n"
     ^ "    x = call @chk(v, 0)\n    cnt = add cnt, x\n"
     ^ "    c = call @sa_thr_mutex_init(0)\n"
     ^ "    x = call @chk32(c, -22)\n    cnt = add cnt, x\n"
     ^ "    return cnt\n")
    "console.log(e.main().toString())" "19";
  check_run "pthread spawn/raw join + thread local + coop"
    (chk_fn ^ chk32_fn
     ^ "@extern pthread_spawn(*entry: ptr, *arg: ptr) -> i32\n"
     ^ "@extern pthread_spawn_detached(*entry: ptr, *arg: ptr) -> i32\n"
     ^ "@extern sa_pthread_join(handle: i32, *out: ptr) -> i32\n"
     ^ "@extern pthread_drop(handle: i32) -> void\n"
     ^ "@extern sa_thread_current_id() -> u64\n"
     ^ "@extern sa_thread_yield_now() -> i32\n"
     ^ "@extern sa_thread_as_pthread_t(handle: i32, &out_raw: ptr) -> i32\n"
     ^ "@extern sa_thread_raw_pthread_join(raw: u64, *out: ptr) -> i32\n"
     ^ "@extern sa_thread_local_supported(&out_supported: ptr) -> i32\n"
     ^ "@extern sa_thread_local_slot(key: u64) -> ptr\n"
     ^ "@extern sa_coop_take_result(&out_status: ptr) -> i32\n"
     ^ "@extern sa_coop_finish() -> void\n"
     ^ "@extern sa_coop_run_main(*entry: ptr, arg: ptr) -> i32\n"
     ^ "@const P_VT = vtable { call = @pth_fn }\n"
     ^ "@pth_fn(arg: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    v = load arg+0 as i64\n    r = add v, 5\n"
     ^ "    return r\n"
     ^ "@const C_VT = vtable { call = @coop_fn }\n"
     ^ "@coop_fn(arg: ptr) -> void:\nL_ENTRY:\n"
     ^ "    store arg+0, 42 as i64\n    return\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    cnt = 0\n"
     ^ "    blk = alloc 8\n    out = alloc 8\n    rawslot = alloc 8\n"
     ^ "    store blk+0, 37 as i64\n"
     ^ "    vt = &P_VT\n    fncell = load vt+0 as ptr\n"
     ^ "    raw = *fncell\n    safe = assume_safe raw\n"
     ^ "    h = call @pthread_spawn(*safe, *blk)\n"
     ^ "    nz = ne h, 0\n"
     ^ "    x = call @chk(nz, 1)\n    cnt = add cnt, x\n"
     ^ "    store out+0, 777 as i64\n"
     ^ "    st = call @sa_pthread_join(h, *out)\n"
     ^ "    x = call @chk(st, 0)\n    cnt = add cnt, x\n"
     ^ "    v = load out+0 as i64\n"
     ^ "    x = call @chk(v, 777)\n    cnt = add cnt, x\n"
     ^ "    st = call @sa_thread_as_pthread_t(h, &rawslot)\n"
     ^ "    x = call @chk(st, 0)\n    cnt = add cnt, x\n"
     ^ "    rawv = load rawslot+0 as u64\n"
     ^ "    st = call @sa_thread_raw_pthread_join(rawv, *out)\n"
     ^ "    x = call @chk(st, 0)\n    cnt = add cnt, x\n"
     ^ "    v = load out+0 as u32\n"
     ^ "    x = call @chk(v, 42)\n    cnt = add cnt, x\n"
     ^ "    st = call @sa_thread_raw_pthread_join(rawv, *out)\n"
     ^ "    x = call @chk(st, 2)\n    cnt = add cnt, x\n"
     ^ "    st = call @pthread_spawn_detached(*safe, *blk)\n"
     ^ "    x = call @chk(st, 0)\n    cnt = add cnt, x\n"
     ^ "    v = call @sa_thread_current_id()\n"
     ^ "    x = call @chk(v, 1)\n    cnt = add cnt, x\n"
     ^ "    st = call @sa_thread_yield_now()\n"
     ^ "    x = call @chk(st, 0)\n    cnt = add cnt, x\n"
     ^ "    st = call @sa_thread_local_supported(&out)\n"
     ^ "    v = load out+0 as u32\n"
     ^ "    x = call @chk(v, 1)\n    cnt = add cnt, x\n"
     ^ "    st = call @sa_thread_local_supported(0)\n"
     ^ "    x = call @chk32(st, -22)\n    cnt = add cnt, x\n"
     ^ "    cell = call @sa_thread_local_slot(1234)\n"
     ^ "    store cell+0, 42 as i64\n"
     ^ "    cell2 = call @sa_thread_local_slot(1234)\n"
     ^ "    v = load cell2+0 as i64\n"
     ^ "    x = call @chk(v, 42)\n    cnt = add cnt, x\n"
     ^ "    cell3 = call @sa_thread_local_slot(5678)\n"
     ^ "    v = load cell3+0 as i64\n"
     ^ "    x = call @chk(v, 0)\n    cnt = add cnt, x\n"
     ^ "    store out+0, 777 as i64\n"
     ^ "    st = call @sa_coop_take_result(&out)\n"
     ^ "    x = call @chk(st, 1)\n    cnt = add cnt, x\n"
     ^ "    v = load out+0 as i32\n"
     ^ "    x = call @chk(v, 0)\n    cnt = add cnt, x\n"
     ^ "    vt2 = &C_VT\n    fncell2 = load vt2+0 as ptr\n"
     ^ "    raw2 = *fncell2\n    safe2 = assume_safe raw2\n"
     ^ "    store blk+0, 0 as i64\n"
     ^ "    st = call @sa_coop_run_main(*safe2, blk)\n"
     ^ "    v = load blk+0 as i64\n"
     ^ "    x = call @chk(v, 42)\n    cnt = add cnt, x\n"
     ^ "    call @sa_coop_finish()\n"
     ^ "    call @pthread_drop(h)\n"
     ^ "    return cnt\n")
    "console.log(e.main().toString())" "17";
  check_run "sleep/yield/current/live/net_wait shapes"
    (chk_fn
     ^ "@extern sa_task_sleep_ns(ns: u64) -> i32\n"
     ^ "@extern sa_task_sleep_ms(ms: u64) -> i32\n"
     ^ "@extern sa_task_yield() -> i32\n"
     ^ "@extern sa_task_current(&out_handle: ptr) -> i32\n"
     ^ "@extern sa_task_live_count(&out_count: ptr) -> i32\n"
     ^ "@extern sa_task_deadlock_guard_arm() -> i32\n"
     ^ "@extern sa_task_net_wait(handle: u64, interest: u32, timeout_ns: i64, &out_ready: ptr) -> i32\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    cnt = 0\n"
     ^ "    slot = alloc 8\n"
     ^ "    st = call @sa_task_sleep_ns(1000000)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_sleep_ms(5)\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_sleep_ms(18446744073710)\n"
     ^ "    c = call @chk(st, 1)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_yield()\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    store slot+0, 777 as i64\n"
     ^ "    st = call @sa_task_current(&slot)\n"
     ^ "    v = load slot+0 as i64\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    store slot+0, 777 as i64\n"
     ^ "    st = call @sa_task_live_count(&slot)\n"
     ^ "    v = load slot+0 as i64\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_deadlock_guard_arm()\n"
     ^ "    c = call @chk(st, 0)\n    cnt = add cnt, c\n"
     ^ "    store slot+0, 777 as i64\n"
     ^ "    st = call @sa_task_net_wait(1, 0, 0, &slot)\n"
     ^ "    c = call @chk(st, 1)\n    cnt = add cnt, c\n"
     ^ "    v = load slot+0 as u32\n"
     ^ "    c = call @chk(v, 0)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_net_wait(1, 3, 0, &slot)\n"
     ^ "    c = call @chk(st, 2)\n    cnt = add cnt, c\n"
     ^ "    st = call @sa_task_net_wait(1, 8, 0, &slot)\n"
     ^ "    c = call @chk(st, 1)\n    cnt = add cnt, c\n"
     ^ "    return cnt\n")
    "console.log(e.main().toString())" "11";
  check_run "thr_exit traps with exn_code=result"
    ("@extern sa_thr_exit(result: u64) -> i32\n"
     ^ "@main() -> i64:\nL_ENTRY:\n"
     ^ "    st = call @sa_thr_exit(42)\n    return st\n")
    ("try{e.main();console.log('notrap')}catch(err){"
     ^ "console.log(e.sa_exn_flag.value+','+e.sa_exn_code.value)}")
    "1,42";
  check_glue "glue thread runtime needs no host extern"
    ("@extern sa_chan_make(capacity: u32, &out_handle: ptr) -> i32\n"
     ^ "@extern sa_task_yield() -> i32\n"
     ^ "@main() -> i64:\nL_ENTRY:\n"
     ^ "    slot = alloc 8\n"
     ^ "    st = call @sa_chan_make(2, &slot)\n"
     ^ "    st2 = call @sa_task_yield()\n"
     ^ "    s = add st, st2\n    return s\n")
    ("const api=await instantiateSaWasm(bytes,{},[]);"
     ^ "console.log(externImports.length+','"
     ^ "+api.instance.exports.main().toString())")
    "0,0";
  check_shrink "shrink stages thread runtime differential"
    ("@extern sa_chan_make(capacity: u32, &out_handle: ptr) -> i32\n"
     ^ "@extern sa_chan_send(handle: u64, *value: ptr) -> i32\n"
     ^ "@extern sa_chan_recv(handle: u64, &out_value: ptr, &out_closed: ptr) -> i32\n"
     ^ "@main() -> i64:\nL_ENTRY:\n"
     ^ "    slot = alloc 8\n    val = alloc 16\n"
     ^ "    out = alloc 16\n    closed = alloc 8\n"
     ^ "    st = call @sa_chan_make(2, &slot)\n"
     ^ "    ch = load slot+0 as u64\n"
     ^ "    store val+0, 40 as i64\n    store val+8, 2 as i64\n"
     ^ "    st = call @sa_chan_send(ch, *val)\n"
     ^ "    st = call @sa_chan_recv(ch, &out, &closed)\n"
     ^ "    a = load out+0 as i64\n    b = load out+8 as i64\n"
     ^ "    s = add a, b\n    return s\n")
    "{}" "console.log(e.main().toString())" "42" [];
  (* cluster 9: sa_std census gaps bitcast/fneg/fcmp/fp-conv,
     no-target trunc identity, emit const fold *)
  check_run "bitcast ptr/u64/f64 bits"
    ("@f(p: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    b = bitcast p as u64\n    q = bitcast b as ptr\n"
     ^ "    v = load q+0 as i64\n    return v\n"
     ^ "@g() -> i64:\nL_ENTRY:\n    p = alloc 8\n"
     ^ "    store p+0, 42 as i64\n    r = call @f(p)\n    return r\n"
     ^ "@h(x: f64) -> i64:\nL_ENTRY:\n"
     ^ "    bits = bitcast x as u64\n    y = bitcast bits as f64\n"
     ^ "    c = fcmp_eq y, x\n    return c\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    a = call @g()\n"
     ^ "    c = call @h(1.5)\n    s = add a, c\n    return s\n")
    "console.log(e.main().toString())" "43";
  check_run "fneg/fcmp_ne/trunc-no-target/fptosi-sat"
    ("@f(x: f64) -> i64:\nL_ENTRY:\n"
     ^ "    n = fneg x\n    c = fcmp_ne n, x\n"
     ^ "    t = trunc c\n    big = fptosi 1e30\n"
     ^ "    m = sitofp t\n    c2 = fcmp_lt m, x\n"
     ^ "    s = add t, c2\n    return s\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    r = call @f(2.5)\n    return r\n")
    "console.log(e.main().toString())" "2";
  check_run "const fold binop"
    ("@main() -> i64:\nL_ENTRY:\n"
     ^ "    a = add 40, 2\n    b = mul 6, 7\n"
     ^ "    c = shl 1, 5\n    d = sdiv -84, 2\n"
     ^ "    e1 = eq a, b\n    s = add a, c\n    return s\n")
    "console.log(e.main().toString())" "74";
  check_trap "const fold keeps div-by-zero trap"
    ("@main() -> i64:\nL_ENTRY:\n"
     ^ "    a = sdiv 1, 0\n    return a\n")
    "e.main()";
  check_run "empty module macro-only census" ""
    "console.log(typeof e.memory + ':' + typeof e.sa_heap_ptr)"
    "object:object";
  (* cluster 10: differential vs interp found try/early_return
     in non-fallible frames; interp returns the status as the
     frame value (main rc=status), wasm now matches *)
  check_run "try in non-fallible main ok"
    ("@g(a: i64) -> i64!:\nL_ENTRY:\n    return a\n"
     ^ "@main() -> i32:\nL_ENTRY:\n    r = call @g(41)\n"
     ^ "    v = ? r\n    s = add v, 1\n    return s\n")
    "console.log(e.main())" "42";
  check_run "try in non-fallible main error status"
    ("@g() -> i64!:\nL_ENTRY:\n    early_return\n"
     ^ "@main() -> i32:\nL_ENTRY:\n    r = call @g()\n"
     ^ "    v = ? r\n    return v\n")
    "console.log(e.main())" "1";
  check_run "early_return in non-fallible main"
    "@main() -> i32:\nL_ENTRY:\n    early_return\n"
    "console.log(e.main())" "1";
  (* Cluster 11 differential fixes (corpus 1708/1708) *)
  check_run "fallible i32 try error path width"
    ("@g() -> i32!:\nL_ENTRY:\n    early_return\n"
     ^ "@f() -> i32!:\nL_ENTRY:\n    r = call @g()\n    v = ? r\n    return v\n"
     ^ "@main() -> i32:\nL_ENTRY:\n    r = call @f()\n    v = ? r\n    return v\n")
    "console.log(e.main())" "1";
  check_run "zext i16 load masks source width"
    ("@main() -> i32:\nL_ENTRY:\n    buf = alloc 8\n"
     ^ "    store buf+0, -1 as i16\n    a = load buf+0 as i16\n"
     ^ "    z = zext a as i64\n    e = trunc z as u32\n"
     ^ "    ok = eq e, 65535\n    !buf\n    return ok\n")
    "console.log(e.main())" "1";
  check_run "rem u64 loaded unsigned"
    ("@main() -> i32:\nL_ENTRY:\n    max = 18446744073709551615 as u64\n"
     ^ "    buf = alloc 8\n    store buf+0, max as u64\n"
     ^ "    ld = load buf+0 as u64\n    t = 2 as i64\n"
     ^ "    two64 = trunc t as u64\n    r = rem ld, two64\n"
     ^ "    ok = eq r, 1\n    !buf\n    return ok\n")
    "console.log(e.main())" "1";
  check_run "sitofp f32 bitcast i32"
    ("@main() -> i32:\nL_ENTRY:\n    seven = 7 as i32\n"
     ^ "    f = sitofp seven as f32\n    i = bitcast f as i32\n"
     ^ "    ok = eq i, 1088421888\n    return ok\n")
    "console.log(e.main())" "1";
  check_run "bitcast i32 f32 roundtrip"
    ("@main() -> i32:\nL_ENTRY:\n    big = 1065353216 as u64\n"
     ^ "    c = trunc big as i32\n    f = bitcast c as f32\n"
     ^ "    i = bitcast f as i32\n    ok = eq i, c\n    return ok\n")
    "console.log(e.main())" "1";
  check_run "trunc i32 sign widen eq"
    ("@main() -> i32:\nL_ENTRY:\n    max32 = 4294967295 as u64\n"
     ^ "    tm = trunc max32 as i32\n    ok = eq tm, -1\n    return ok\n")
    "console.log(e.main())" "1";
  check_run "shr i32 signed arithmetic"
    ("@main() -> i32:\nL_ENTRY:\n    big8 = 4294967288 as u64\n"
     ^ "    m = trunc big8 as i32\n    k = 2 as i64\n"
     ^ "    s = shr m, k\n    ok = eq s, -2\n    return ok\n")
    "console.log(e.main())" "1";
  (* Cluster 12: call_indirect inference + f32 load/store *)
  check_run "call_indirect arg prim narrows ambiguity"
    ("@export a(x: i64) -> i64:\nL_ENTRY:\n    r = add x, 1\n    return r\n"
     ^ "@export b(x: f64) -> f64:\nL_ENTRY:\n    return x\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    c = alloc 16\n"
     ^ "    store c+0, 0 as i64\n    store c+8, 0 as i64\n"
     ^ "    arg = 41 as i64\n"
     ^ "    v = call_indirect c(arg)\n    return v\n")
    "console.log(e.main().toString())" "42";
  check_run "call_indirect vtable taken narrows"
    ("@const VT = vtable { f = @impl }\n"
     ^ "@impl(&self: ptr, x: f64) -> f64:\nL_ENTRY:\n"
     ^ "    r = fadd x, x\n    return r\n"
     ^ "@other(&self: ptr, x: i64) -> i64:\nL_ENTRY:\n    return x\n"
     ^ "@main() -> i32:\nL_ENTRY:\n    vt = &VT\n"
     ^ "    slot = load vt+0 as ptr\n"
     ^ "    data = alloc 8\n"
     ^ "    three = 3 as i32\n    xf = sitofp three as f64\n"
     ^ "    v = call_indirect slot(&data, xf)\n"
     ^ "    six = 6 as i32\n    sf = sitofp six as f64\n"
     ^ "    ok = fcmp_eq v, sf\n    return ok\n")
    "console.log(e.main())" "1";
  check_run "f32 store load roundtrip demote promote"
    ("@main() -> i32:\nL_ENTRY:\n    buf = alloc 8\n"
     ^ "    seven = 7 as i32\n    f = sitofp seven as f32\n"
     ^ "    store buf+0, f as f32\n"
     ^ "    g = load buf+0 as f32\n"
     ^ "    i = bitcast g as i32\n"
     ^ "    ok = eq i, 1088421888\n    return ok\n")
    "console.log(e.main())" "1";
  check_run "call_indirect vtable provenance two results"
    ("@const VT_C = vtable { invoke = @cb_code }\n"
     ^ "@const VT_V = vtable { invoke = @cb_val }\n"
     ^ "@cb_code(x: i64) -> i64:\nL_ENTRY:\n    !x\n    return 0\n"
     ^ "@cb_val(x: i64) -> f64:\nL_ENTRY:\n"
     ^ "    three = 3 as i32\n    two_i = 2 as i32\n"
     ^ "    three_f = sitofp three as f64\n"
     ^ "    two_f = sitofp two_i as f64\n"
     ^ "    h = fdiv three_f, two_f\n    !x\n    return h\n"
     ^ "@main() -> i32:\nL_ENTRY:\n"
     ^ "    t_c = &VT_C\n    fp_c = load t_c + 0 as ptr\n"
     ^ "    t_v = &VT_V\n    fp_v = load t_v + 0 as ptr\n"
     ^ "    z = 0 as i64\n"
     ^ "    code = call_indirect fp_c(z)\n"
     ^ "    v = call_indirect fp_v(z)\n"
     ^ "    three = 3 as i32\n    two_i = 2 as i32\n"
     ^ "    three_f = sitofp three as f64\n"
     ^ "    two_f = sitofp two_i as f64\n"
     ^ "    expect = fdiv three_f, two_f\n"
     ^ "    ok_c = eq code, 0\n    ok_v = fcmp_eq v, expect\n"
     ^ "    ok = and ok_c, ok_v\n"
     ^ "    !t_c\n    !fp_c\n    !t_v\n    !fp_v\n    !z\n"
     ^ "    !code\n    !v\n    !three\n    !two_i\n"
     ^ "    !three_f\n    !two_f\n    !expect\n"
     ^ "    !ok_c\n    !ok_v\n    return ok\n")
    "console.log(e.main())" "1";
  check_run "native empty asm template nop"
    ("@main() -> i32:\nL_ENTRY:\n    value = alloc 4\n"
     ^ "    store value+0, 7 as i32\n"
     ^ "    $call void asm sideeffect \"\", \"\"()$\n"
     ^ "    result = load value+0 as i32\n"
     ^ "    ok = eq result, 7\n    return ok\n")
    "console.log(e.main())" "1";
  check_run "register reused u64 then eq i1 read"
    ("@main() -> i32:\nL_ENTRY:\n    ok = 0 as u64\n"
     ^ "    value = 5 as u64\n    ok = eq value, 5\n"
     ^ "    br ok -> L_OK, L_ERR\n"
     ^ "L_OK:\n    return 1\nL_ERR:\n    return 0\n")
    "console.log(e.main())" "1";
  check_run "call_indirect i32 result sign widen sle"
    ("@const VT = vtable { cmp = @cmpfn }\n"
     ^ "@cmpfn(&lhs: ptr, &rhs: ptr) -> i32:\nL_ENTRY:\n"
     ^ "    return -1\n"
     ^ "@other(&lhs: ptr, &rhs: ptr) -> i64:\nL_ENTRY:\n"
     ^ "    return 0\n"
     ^ "@main() -> i32:\nL_ENTRY:\n    vt = &VT\n"
     ^ "    fp = load vt+0 as ptr\n"
     ^ "    a = alloc 8\n    b = alloc 8\n"
     ^ "    cmp = call_indirect fp(&a, &b)\n"
     ^ "    should = sle cmp, 0\n    return should\n")
    "console.log(e.main())" "1";
  check_run "builtin realloc growth zero tail"
    ("@extern realloc(^p: ptr, size: u64) -> ptr\n"
     ^ "@main() -> i32:\nL_ENTRY:\n    p = alloc 16\n"
     ^ "    store p+0, 42 as i64\n    store p+8, 7 as i64\n"
     ^ "    q = call @realloc(^p, 64)\n"
     ^ "    a = load q+0 as i64\n    b = load q+8 as i64\n"
     ^ "    c = load q+56 as i64\n"
     ^ "    s = add a, b\n    s2 = add s, c\n"
     ^ "    ok = eq s2, 49\n    return ok\n")
    "console.log(e.main())" "1";

  (* Cluster 13: compress/multipart builtin runtime + cap classes *)
  check_run "builtin compress gzip zlib raw roundtrip"
    {|
@const DATA = utf8:"hello hello hello"
@extern sa_std_compress_supported(&out_flags: ptr) -> i32
@extern sa_std_compress_encode(format: u32, &data: ptr, data_len: u64, &out_handle: ptr) -> i32
@extern sa_std_compress_decode(format: u32, &data: ptr, data_len: u64, &out_handle: ptr) -> i32
@extern sa_std_compress_buffer_data(buffer: u64) -> ptr
@extern sa_std_compress_buffer_len(buffer: u64) -> u64
@extern sa_std_compress_buffer_free(^buffer: u64) -> i32
@roundtrip(fmt: u32) -> i64:
L_ENTRY:
    enc = stack_alloc 8
    store enc+0, 0 as u64
    eo = ptr_add enc, 0
    st = call @sa_std_compress_encode(fmt, &DATA, 17, &eo)
    bad = ne st, 0
    br bad -> L_FAIL, L_DEC
L_DEC:
    eh = load enc+0 as u64
    ep = call @sa_std_compress_buffer_data(eh)
    eh2 = load enc+0 as u64
    el = call @sa_std_compress_buffer_len(eh2)
    dec = stack_alloc 8
    store dec+0, 0 as u64
    do_ = ptr_add dec, 0
    st2 = call @sa_std_compress_decode(fmt, &ep, el, &do_)
    bad2 = ne st2, 0
    br bad2 -> L_FAIL, L_CHK
L_CHK:
    dh = load dec+0 as u64
    dp = call @sa_std_compress_buffer_data(dh)
    dh2 = load dec+0 as u64
    dl = call @sa_std_compress_buffer_len(dh2)
    okl = eq dl, 17
    br okl -> L_BYTE, L_FAIL
L_BYTE:
    b0 = load dp+0 as u8
    w0 = zext b0 as u64
    ok0 = eq w0, 104
    br ok0 -> L_LAST, L_FAIL
L_LAST:
    lp = ptr_add dp, 16
    bl = load lp+0 as u8
    wl = zext bl as u64
    okl2 = eq wl, 111
    br okl2 -> L_FREE, L_FAIL
L_FREE:
    dh3 = load dec+0 as u64
    fst = call @sa_std_compress_buffer_free(^dh3)
    okf = eq fst, 0
    br okf -> L_OK, L_FAIL
L_OK:
    return 1
L_FAIL:
    return 0
@main() -> i32:
L_ENTRY:
    flags = stack_alloc 8
    store flags+0, 0 as u64
    fp = ptr_add flags, 0
    st = call @sa_std_compress_supported(&fp)
    fl = load flags+0 as u32
    bit = and fl, 1
    a = call @roundtrip(1)
    b = call @roundtrip(2)
    c = call @roundtrip(3)
    enc = stack_alloc 8
    store enc+0, 0 as u64
    eo = ptr_add enc, 0
    st4 = call @sa_std_compress_encode(4, &DATA, 17, &eo)
    ok4 = eq st4, 8
    dec = stack_alloc 8
    store dec+0, 0 as u64
    do_ = ptr_add dec, 0
    st5 = call @sa_std_compress_decode(1, &DATA, 17, &do_)
    ok5 = eq st5, 1
    sum = add a, b
    sum = add sum, c
    sum = add sum, bit
    sum = add sum, ok4
    sum = add sum, ok5
    ok = eq sum, 6
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    "console.log(e.main())" "42";
  check_run "builtin multipart parse builder reparse"
    {|
@const BODY = utf8:"--X\r\nContent-Disposition: form-data; name=\"a\"\r\n\r\n1\r\n--X\r\nContent-Disposition: form-data; name=\"f\"; filename=\"x.txt\"\r\nContent-Type: text/plain\r\n\r\nDATA\r\n--X--\r\n"
@const CT = utf8:"multipart/form-data; boundary=X"
@const NAME_A = utf8:"a"
@const V1 = utf8:"1"
@extern sa_std_multipart_parse(&body: ptr, body_len: u64, &content_type: ptr, content_type_len: u64, &out_handle: ptr) -> i32
@extern sa_std_multipart_count(handle: u64) -> u64
@extern sa_std_multipart_part_name(handle: u64, index: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_std_multipart_part_filename(handle: u64, index: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_std_multipart_part_body(handle: u64, index: u64, &out_ptr: ptr, &out_len: ptr) -> i32
@extern sa_std_multipart_builder_new(&out_handle: ptr) -> i32
@extern sa_std_multipart_builder_add_field(handle: u64, &name: ptr, name_len: u64, &value: ptr, value_len: u64) -> i32
@extern sa_std_multipart_builder_content_type(handle: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_std_multipart_builder_finish(handle: u64, &out_handle: ptr) -> i32
@extern sa_std_multipart_buffer_data(buffer: u64) -> &ptr
@extern sa_std_multipart_buffer_len(buffer: u64) -> u64
@main() -> i32:
L_ENTRY:
    h = stack_alloc 8
    store h+0, 0 as u64
    ho = ptr_add h, 0
    st = call @sa_std_multipart_parse(&BODY, 158, &CT, 31, &ho)
    bad = ne st, 0
    br bad -> L_FAIL, L_CNT
L_CNT:
    hv = load h+0 as u64
    cnt = call @sa_std_multipart_count(hv)
    okc = eq cnt, 2
    br okc -> L_FN, L_FAIL
L_FN:
    fb = stack_alloc 64
    fl = stack_alloc 8
    store fl+0, 9 as u64
    hv2 = load h+0 as u64
    fbo = ptr_add fb, 0
    flo = ptr_add fl, 0
    st2 = call @sa_std_multipart_part_filename(hv2, 0, &fbo, 64, &flo)
    okabs = eq st2, 100
    br okabs -> L_NAME, L_FAIL
L_NAME:
    flv = load fl+0 as u64
    okfl = eq flv, 0
    br okfl -> L_NAME2, L_FAIL
L_NAME2:
    hv3 = load h+0 as u64
    fbo2 = ptr_add fb, 0
    flo2 = ptr_add fl, 0
    st3 = call @sa_std_multipart_part_name(hv3, 1, &fbo2, 64, &flo2)
    bad3 = ne st3, 0
    br bad3 -> L_FAIL, L_NLEN
L_NLEN:
    nlv = load fl+0 as u64
    okn = eq nlv, 1
    br okn -> L_BUILD, L_FAIL
L_BUILD:
    b = stack_alloc 8
    store b+0, 0 as u64
    bo = ptr_add b, 0
    st4 = call @sa_std_multipart_builder_new(&bo)
    bad4 = ne st4, 0
    br bad4 -> L_FAIL, L_ADD
L_ADD:
    bv = load b+0 as u64
    st5 = call @sa_std_multipart_builder_add_field(bv, &NAME_A, 1, &V1, 1)
    bad5 = ne st5, 0
    br bad5 -> L_FAIL, L_CT
L_CT:
    ctb = stack_alloc 128
    ctl = stack_alloc 8
    store ctl+0, 0 as u64
    bv2 = load b+0 as u64
    ctbo = ptr_add ctb, 0
    ctlo = ptr_add ctl, 0
    st6 = call @sa_std_multipart_builder_content_type(bv2, &ctbo, 128, &ctlo)
    bad6 = ne st6, 0
    br bad6 -> L_FAIL, L_FIN
L_FIN:
    buf = stack_alloc 8
    store buf+0, 0 as u64
    bv3 = load b+0 as u64
    bufo = ptr_add buf, 0
    st7 = call @sa_std_multipart_builder_finish(bv3, &bufo)
    bad7 = ne st7, 0
    br bad7 -> L_FAIL, L_LATE
L_LATE:
    bv4 = load b+0 as u64
    st8 = call @sa_std_multipart_builder_add_field(bv4, &NAME_A, 1, &V1, 1)
    oklate = eq st8, 1
    br oklate -> L_REPARSE, L_FAIL
L_REPARSE:
    bufv = load buf+0 as u64
    blen = call @sa_std_multipart_buffer_len(bufv)
    bufv2 = load buf+0 as u64
    bdata = call @sa_std_multipart_buffer_data(bufv2)
    ctlv = load ctl+0 as u64
    h2 = stack_alloc 8
    store h2+0, 0 as u64
    h2o = ptr_add h2, 0
    ctbp = ptr_add ctb, 0
    st9 = call @sa_std_multipart_parse(&bdata, blen, &ctbp, ctlv, &h2o)
    bad9 = ne st9, 0
    br bad9 -> L_FAIL, L_CNT2
L_CNT2:
    h2v = load h2+0 as u64
    cnt2 = call @sa_std_multipart_count(h2v)
    okc2 = eq cnt2, 1
    br okc2 -> L_BODY, L_FAIL
L_BODY:
    bp = stack_alloc 8
    store bp+0, 0 as ptr
    bl = stack_alloc 8
    store bl+0, 0 as u64
    h2v2 = load h2+0 as u64
    bpo = ptr_add bp, 0
    blo = ptr_add bl, 0
    st10 = call @sa_std_multipart_part_body(h2v2, 0, &bpo, &blo)
    bad10 = ne st10, 0
    br bad10 -> L_FAIL, L_BLEN
L_BLEN:
    blv = load bl+0 as u64
    okb = eq blv, 1
    br okb -> L_OK, L_FAIL
L_OK:
    return 42
L_FAIL:
    return 0
|}
    "console.log(e.main())" "42";
  check_imports "cap_fs fd_open module granted"
    ("@extern fd_open(p: ptr, n: u64) -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    r = call @fd_open(0, 1)\n    return r\n")
    "{sa_cap_fs:{fd_open:(p,n)=>41n}}"
    "console.log(e.f().toString())" "41";
  check_link_fail "cap_fs fd_open ungranted link fails loud"
    ("@extern fd_open(p: ptr, n: u64) -> i64\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    r = call @fd_open(0, 1)\n    return r\n")
    "{sa:{fd_open:(p,n)=>41n}}";
  check_imports "cap_host npm module granted"
    ("@extern npm_totalmem() -> u64\n"
     ^ "@f() -> u64:\nL_ENTRY:\n    r = call @npm_totalmem()\n    return r\n")
    "{sa_cap_host:{npm_totalmem:()=>42n}}"
    "console.log(e.f().toString())" "42";
  check_glue "glue ungranted cap_host loud"
    ("@extern npm_totalmem() -> u64\n"
     ^ "@f() -> u64:\nL_ENTRY:\n    r = call @npm_totalmem()\n    return r\n")
    ("try{await instantiateSaWasm(bytes,{npm_totalmem:()=>1n},[]);"
     ^ "console.log('linked')}catch(e){console.log(e.message)}")
    "sa-wasm: capability not granted: cap_host";
  (* Cluster 14: glue default host (npm/js-handle/fd/http) *)
  check_glue "default host npm os path util"
    {|
@const ABS = utf8:"/a/b"
@const REL = utf8:"rel"
@extern npm_totalmem() -> u64
@extern npm_parallelism() -> u64
@extern npm_isabs(&p: ptr, p_len: u64) -> u32
@extern npm_iseq(&a: ptr, a_len: u64, &b: ptr, b_len: u64) -> u32
@main() -> i32:
L_ENTRY:
    t = call @npm_totalmem()
    ok1 = ugt t, 0
    n = call @npm_parallelism()
    ok2 = uge n, 1
    r1 = call @npm_isabs(&ABS, 4)
    ok3 = eq r1, 1
    r2 = call @npm_isabs(&REL, 3)
    ok4 = eq r2, 0
    r3 = call @npm_iseq(&ABS, 4, &ABS, 4)
    ok5 = eq r3, 1
    r4 = call @npm_iseq(&ABS, 4, &REL, 3)
    ok6 = eq r4, 0
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    ok = eq sum, 6
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_host']);"
     ^ "console.log(api.instance.exports.main())")
    "42";
  check_glue "default host ee hash userinfo handles"
    {|
@const ALG = utf8:"sha256"
@const DATA = utf8:"abc"
@extern ee_new() -> blob_handle
@extern ee_max_listeners(self: blob_handle) -> i32
@extern hash_new(&alg: ptr, alg_len: u64) -> blob_handle
@extern hash_update(self: blob_handle, &data: ptr, data_len: u64) -> blob_handle
@extern hash_digest(self: blob_handle) -> blob_handle
@extern buf_length(self: blob_handle) -> i32
@extern os_user_info() -> blob_handle
@extern ui_username(self: blob_handle, buf: ptr, cap: u64, len_ptr: ptr) -> i32
@extern sa_js_value_release(handle: blob_handle) -> i32
@main() -> i32:
L_ENTRY:
    e = call @ee_new()
    m = call @ee_max_listeners(e)
    ok1 = eq m, 10
    h = call @hash_new(&ALG, 6)
    h2 = call @hash_update(h, &DATA, 3)
    d = call @hash_digest(h2)
    n = call @buf_length(d)
    ok2 = eq n, 32
    ui = call @os_user_info()
    buf = stack_alloc 64
    len_slot = stack_alloc 8
    st1 = call @ui_username(ui, buf, 0, len_slot)
    ok3 = eq st1, 1
    n1 = load len_slot+0 as u64
    ok4 = uge n1, 1
    st2 = call @ui_username(ui, buf, 64, len_slot)
    ok5 = eq st2, 0
    r1 = call @sa_js_value_release(e)
    r2 = call @sa_js_value_release(d)
    ok6 = eq r1, 0
    ok7 = eq r2, 0
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    sum = add sum, ok7
    ok = eq sum, 7
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_host'],"
     ^ "{username:'sa-tester'});"
     ^ "console.log(api.instance.exports.main())")
    "42";
  check_glue "default host js callback queue"
    {|
@const CB_VT = vtable { invoke = @cb_double }
@const EV = utf8:"tick"
@extern ee_new() -> blob_handle
@extern ee_on(self: blob_handle, &ev: ptr, ev_len: u64, cb: blob_handle) -> blob_handle
@extern ee_emit(self: blob_handle, &ev: ptr, ev_len: u64, arg: f64) -> i32
@extern sa_js_make_callback(fn: u64) -> blob_handle
@extern sa_js_callback_poll(fn_out: ptr, argc_out: ptr, args_out: ptr) -> i64
@extern sa_js_value_release(handle: blob_handle) -> i32
@cb_double(x: f64) -> f64:
L_ENTRY:
    r = fadd x, x
    !x
    return r
@main() -> i32:
L_ENTRY:
    e = call @ee_new()
    vt = &CB_VT
    fp0 = load vt+0 as u64
    cb = call @sa_js_make_callback(fp0)
    e2 = call @ee_on(e, &EV, 4, cb)
    fn_slot = stack_alloc 8
    argc_slot = stack_alloc 8
    args_slot = stack_alloc 64
    store fn_slot+0, 0 as i64
    store argc_slot+0, 0 as i64
    p0 = call @sa_js_callback_poll(fn_slot, argc_slot, args_slot)
    ok1 = eq p0, 0
    seven_i = 7 as i32
    seven = sitofp seven_i as f64
    em1 = call @ee_emit(e, &EV, 4, seven)
    ok2 = eq em1, 1
    p1 = call @sa_js_callback_poll(fn_slot, argc_slot, args_slot)
    ok3 = eq p1, 1
    fp1 = load fn_slot+0 as ptr
    argc1 = load argc_slot+0 as i64
    ok4 = eq argc1, 1
    arg1 = load args_slot+0 as f64
    v1 = call_indirect fp1(arg1)
    fourteen_i = 14 as i32
    fourteen = sitofp fourteen_i as f64
    ok5 = fcmp_eq v1, fourteen
    p2 = call @sa_js_callback_poll(fn_slot, argc_slot, args_slot)
    ok6 = eq p2, 0
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    ok = eq sum, 6
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_host']);"
     ^ "console.log(api.instance.exports.main())")
    "42";
  check_glue "default host fd node fs sync"
    {|
@const NULL_PATH = utf8:"/dev/null\0"
@const NO_PATH = utf8:"/nonexistent-sa-wasm-14\0"
@extern fd_open(*path: ptr) -> i32
@extern fd_read(fd: i32) -> i32
@extern fd_close(fd: i32) -> i32
@main() -> i32:
L_ENTRY:
    fd = call @fd_open(*NULL_PATH)
    ok1 = ne fd, 0
    ok1b = ne fd, -1
    n = call @fd_read(fd)
    ok2 = eq n, 0
    c = call @fd_close(fd)
    ok3 = eq c, 0
    bad = call @fd_open(*NO_PATH)
    ok4 = eq bad, -1
    c2 = call @fd_close(fd)
    ok5 = eq c2, -1
    sum = add ok1, ok1b
    sum = add sum, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    ok = eq sum, 6
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_fs']);"
     ^ "console.log(api.instance.exports.main())")
    "42";
  check_glue "default host http client sync local server"
    {|
@const URL = utf8:"http://127.0.0.1:18091/echo"
@extern sa_http_client_new(use_tls: u8, &out_client: ptr) -> u32
@extern sa_http_client_req_new(client: ptr, method: u8, &url: ptr, url_len: u64, &out_req: ptr) -> u32
@extern sa_http_client_req_send(req: ptr, &out_resp: ptr) -> u32
@extern sa_http_client_resp_status(resp: ptr) -> u16
@extern sa_http_client_resp_body_reader(resp: ptr, &out_reader: ptr) -> u32
@extern sa_http_client_resp_read_chunk(reader: ptr, &buf: ptr, cap: u64, &out_len: ptr) -> u32
@extern sa_http_client_resp_free(^resp: ptr) -> u32
@extern sa_http_client_body_reader_free(^reader: ptr) -> u32
@extern sa_http_client_req_free(^req: ptr) -> u32
@extern sa_http_client_free(^client: ptr) -> u32
@main() -> i32:
L_ENTRY:
    cslot = stack_alloc 8
    qslot = stack_alloc 8
    rslot = stack_alloc 8
    dslot = stack_alloc 8
    lslot = stack_alloc 8
    buf = stack_alloc 64
    store cslot+0, 0 as u64
    store qslot+0, 0 as u64
    store rslot+0, 0 as u64
    store dslot+0, 0 as u64
    store lslot+0, 0 as u64
    co = ptr_add cslot, 0
    st1 = call @sa_http_client_new(0, &co)
    ok1 = eq st1, 0
    client = load cslot+0 as u64
    qo = ptr_add qslot, 0
    st2 = call @sa_http_client_req_new(client, 1, &URL, 27, &qo)
    ok2 = eq st2, 0
    req = load qslot+0 as u64
    ro = ptr_add rslot, 0
    st3 = call @sa_http_client_req_send(req, &ro)
    ok3 = eq st3, 0
    resp = load rslot+0 as u64
    status = call @sa_http_client_resp_status(resp)
    ok4 = eq status, 200
    do_ = ptr_add dslot, 0
    st4 = call @sa_http_client_resp_body_reader(resp, &do_)
    ok5 = eq st4, 0
    reader = load dslot+0 as u64
    bo = ptr_add buf, 0
    lo = ptr_add lslot, 0
    st5 = call @sa_http_client_resp_read_chunk(reader, &bo, 64, &lo)
    ok6 = eq st5, 0
    n = load lslot+0 as u64
    ok7 = eq n, 2
    b0 = load buf+0 as u8
    w0 = zext b0 as u64
    ok8 = eq w0, 111
    b1 = load buf+1 as u8
    w1 = zext b1 as u64
    ok9 = eq w1, 107
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    sum = add sum, ok7
    sum = add sum, ok8
    sum = add sum, ok9
    ok = eq sum, 9
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("import {spawn} from 'node:child_process';"
     ^ "const srv=spawn(process.execPath,['-e',\"require('http')"
     ^ ".createServer((q,s)=>s.end('ok')).listen(18091,'127.0.0.1')\"],"
     ^ "{stdio:'ignore'});"
     ^ "await new Promise(r=>setTimeout(r,300));"
     ^ "try{const api=await instantiateSaWasm(bytes,{},['cap_net']);"
     ^ "console.log(api.instance.exports.main())}"
     ^ "finally{srv.kill()}")
    "42";
  check_glue "default host http server loud unavailable"
    ("@extern sa_http_server_new(&out_server: ptr) -> u32\n"
     ^ "@f() -> u32:\nL_ENTRY:\n    slot = stack_alloc 8\n"
     ^ "    so = ptr_add slot, 0\n"
     ^ "    r = call @sa_http_server_new(&so)\n    return r\n")
    ("try{await instantiateSaWasm(bytes,{},['cap_net']);"
     ^ "console.log('linked')}catch(e){console.log(e.message)}")
    ("sa-wasm: sync http server unavailable in glue default host "
     ^ "(accept cannot block): sa_http_server_new; "
     ^ "seed options.httpServerRequests or supply "
     ^ "host.sa_http_server_new");
  check_glue "default host disabled missing loud"
    ("@extern npm_totalmem() -> u64\n"
     ^ "@f() -> u64:\nL_ENTRY:\n    r = call @npm_totalmem()\n"
     ^ "    return r\n")
    ("try{await instantiateSaWasm(bytes,{},['cap_host'],"
     ^ "{defaultHost:false});console.log('linked')}"
     ^ "catch(e){console.log(e.message)}")
    "sa-wasm: missing host extern: npm_totalmem";

  check_glue "default host signal/dl/sqlite synthetic"
    {|
@const LIB = utf8:"libdemo.so\0"
@const SYM = utf8:"demo_entry\0"
@extern signal(sig: i32, handler: ptr) -> i32
@extern dlopen(*path: ptr, flags: i32) -> ptr
@extern dlsym(*handle: ptr, *symbol: ptr) -> ptr
@extern dlclose(*handle: ptr) -> i32
@extern sqlite3_prepare(*db: ptr, *sql: ptr, len: i32, *out: ptr) -> i32
@extern sqlite3_step(*stmt: ptr) -> i32
@extern sqlite3_finalize(*stmt: ptr) -> i32
@main() -> i32:
L_ENTRY:
    slot = stack_alloc 8
    store slot+0, 0 as u64
    r1 = call @signal(2, 0)
    ok1 = eq r1, 2
    bad = call @signal(0, 0)
    ok2 = eq bad, -1
    h = call @dlopen(*LIB, 2)
    ok3 = ne h, 0
    sym = call @dlsym(*h, *SYM)
    ok4 = ne sym, 0
    sym2 = call @dlsym(*h, *SYM)
    ok5 = eq sym, sym2
    closed = call @dlclose(*h)
    ok6 = eq closed, 0
    prep = call @sqlite3_prepare(*slot, *LIB, 4, *slot)
    ok7 = eq prep, 0
    step = call @sqlite3_step(*slot)
    ok8 = eq step, 101
    fin = call @sqlite3_finalize(*slot)
    ok9 = eq fin, 0
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    sum = add sum, ok7
    sum = add sum, ok8
    sum = add sum, ok9
    ok = eq sum, 9
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs','cap_host']);"
     ^ "console.log(api.instance.exports.main())")
    "42";
  check_glue "default host http server seeded queue"
    {|
@const HOST = utf8:"127.0.0.1"
@const HDR = utf8:"content-type"
@const CHUNK = utf8:"data: first\n\n"
@extern sa_http_server_new(&out_server: ptr) -> u32
@extern sa_http_server_start(server: ptr, &host: ptr, host_len: u64, port: u16) -> u32
@extern sa_http_server_accept(server: ptr, &out_req: ptr) -> u32
@extern sa_http_server_req_get_path(req: ptr, &out_path: ptr, &out_len: ptr) -> u32
@extern sa_http_server_req_get_header(req: ptr, &key: ptr, key_len: u64, &out_val: ptr, &out_len: ptr) -> u32
@extern sa_http_server_resp_stream_new(req: ptr, status: u16, &out_resp: ptr) -> u32
@extern sa_http_server_resp_stream_write(resp: ptr, &body: ptr, body_len: u64) -> u32
@extern sa_http_server_resp_stream_end(resp: ptr) -> u32
@extern sa_http_server_resp_stream_free(^resp: ptr) -> u32
@extern sa_http_server_req_free(^req: ptr) -> u32
@extern sa_http_server_free(^server: ptr) -> u32
@main() -> i32:
L_ENTRY:
    sslot = stack_alloc 8
    rslot = stack_alloc 8
    pslot = stack_alloc 8
    lslot = stack_alloc 8
    hslot = stack_alloc 8
    hlslot = stack_alloc 8
    wslot = stack_alloc 8
    store sslot+0, 0 as u64
    store rslot+0, 0 as u64
    so = ptr_add sslot, 0
    st1 = call @sa_http_server_new(&so)
    server = load sslot+0 as u64
    st2 = call @sa_http_server_start(server, &HOST, 9, 18091)
    ro = ptr_add rslot, 0
    st3 = call @sa_http_server_accept(server, &ro)
    req = load rslot+0 as u64
    po = ptr_add pslot, 0
    lo = ptr_add lslot, 0
    st4 = call @sa_http_server_req_get_path(req, &po, &lo)
    plen = load lslot+0 as u64
    ho = ptr_add hslot, 0
    hlo = ptr_add hlslot, 0
    st5 = call @sa_http_server_req_get_header(req, &HDR, 12, &ho, &hlo)
    hlen = load hlslot+0 as u64
    wo = ptr_add wslot, 0
    st6 = call @sa_http_server_resp_stream_new(req, 200, &wo)
    resp = load wslot+0 as u64
    st7 = call @sa_http_server_resp_stream_write(resp, &CHUNK, 13)
    st8 = call @sa_http_server_resp_stream_end(resp)
    sum = add st1, st2
    sum = add sum, st3
    sum = add sum, st4
    sum = add sum, st5
    sum = add sum, st6
    sum = add sum, st7
    sum = add sum, st8
    ok1 = eq sum, 0
    ok2 = eq plen, 7
    ok3 = eq hlen, 10
    ok = and ok1, ok2
    ok = and ok, ok3
    call @sa_http_server_resp_stream_free(^resp)
    call @sa_http_server_req_free(^req)
    call @sa_http_server_free(^server)
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_net'],"
     ^ "{httpServerRequests:[{path:'/stream',"
     ^ "headers:{'Content-Type':'text/plain'},body:''}]});"
     ^ "const rc=api.instance.exports.main();"
     ^ "const rs=api.httpServerResponses();"
     ^ "console.log(rc+':'+rs.length+':'+rs[0].status+':'"
     ^ "+JSON.stringify(rs[0].body))")
    "42:1:200:\"data: first\\n\\n\"";
  (* Cluster 16: glue slimming -- default-host faces only for
     externs the module imports. *)
  let glue_has glue sub =
    let n = String.length glue and m = String.length sub in
    let rec go i = i + m <= n
      && (String.sub glue i m = sub || go (i + 1)) in
    m = 0 || go 0 in
  let glue_of src = Emit_wasm.emit_glue (Flattener.parse_string src) in
  let g0 = glue_of {|
@main() -> i32:
L_ENTRY:
    return 42
|} in
  report "glue slim no-extern drops default host"
    (* 6015 at cluster 27: exitCode() api line added *)
    (String.length g0 < 6400
     && not (glue_has g0 "saDefaultHost")
     && not (glue_has g0 "saSha256")
     && glue_has g0 "defaultHostExterns = []")
    (Printf.sprintf "glue %d bytes" (String.length g0));
  let g1 = glue_of {|
@const ABS = utf8:"/a/b"
@extern npm_isabs(&p: ptr, p_len: u64) -> u32
@main() -> i32:
L_ENTRY:
    r = call @npm_isabs(&ABS, 4)
    return r
|} in
  report "glue slim npm-only face"
    (glue_has g1 "npm_isabs:"
     && not (glue_has g1 "fd_open:")
     && not (glue_has g1 "sa_http_client_req_send:")
     && not (glue_has g1 "saSha256")
     && String.length g1 < 12000)
    (Printf.sprintf "glue %d bytes" (String.length g1));
  let g2 = glue_of {|
@const ALG = utf8:"sha256"
@extern hash_new(&alg: ptr, alg_len: u64) -> blob_handle
@extern hash_digest(self: blob_handle) -> blob_handle
@main() -> i32:
L_ENTRY:
    h = call @hash_new(&ALG, 6)
    d = call @hash_digest(h)
    return 42
|} in
  report "glue slim hash keeps sha256 only"
    (glue_has g2 "saSha256" && glue_has g2 "hash_digest:"
     && not (glue_has g2 "fd_open:")
     && not (glue_has g2 "npm_totalmem:"))
    (Printf.sprintf "glue %d bytes" (String.length g2));
  (* Cluster 17: fallthrough dispatch -- transfer to the next
     block emits nothing; conditional dispatch only on the
     non-next side.  Probes cover loop fallthrough, br with
     then=next, and br_null with null=next. *)
  check_run "fallthrough loop sum" {|
@main() -> i32:
L_ENTRY:
    i = add 0, 0
    acc = add 0, 0
    jmp L_LOOP
L_LOOP:
    done = sge i, 100
    br done -> L_DONE, L_BODY
L_BODY:
    !done
    acc = add acc, i
    i = add i, 1
    jmp L_LOOP
L_DONE:
    !done
    !i
    ok = eq acc, 4950
    !acc
    br ok -> L_OK, L_ERR
L_OK:
    !ok
    return 42
L_ERR:
    !ok
    return 1
|} "console.log(e.main())" "42";
  check_run "fallthrough br else-next" {|
@pick(n: i64) -> i64:
L_ENTRY:
    big = sgt n, 10
    br big -> L_BIG, L_SMALL
L_SMALL:
    !big
    return 1
L_BIG:
    !big
    return 2
@main() -> i32:
L_ENTRY:
    a = call @pick(5)
    b = call @pick(50)
    s = add a, b
    !a
    !b
    r = add s, 39
    !s
    return r
|} "console.log(e.main())" "42";
  check_run "fallthrough br_null null-next" {|
@pick(p: ptr) -> i64:
L_ENTRY:
    br_null p -> L_NULL, L_NOTNULL
L_NULL:
    return 40
L_NOTNULL:
    return 2
@main() -> i32:
L_ENTRY:
    a = call @pick(0)
    b = call @pick(1024)
    s = add a, b
    !a
    !b
    return s
|} "console.log(e.main())" "42";
  (* Cluster 18: structured control flow -- nested loops with
     a far break out of both, sequential loops, and an
     irreducible entry-into-loop-middle shape that must fall
     back to dispatch (counted in sa.controlflow, not silent)
     and still run correctly. *)
  let check_cf name src want =
    match
      (try Ok (Emit_wasm.emit_wasm (Flattener.parse_string src))
       with e -> Error (Printexc.to_string e))
    with
    | Error msg -> report name false ("emit: " ^ msg)
    | Ok wasm ->
        let found =
          let n = String.length wasm and m = String.length want in
          let rec go i =
            i + m <= n && (String.sub wasm i m = want || go (i + 1)) in
          go 0 in
        report name found ("want controlflow " ^ want)
  in
  let nested_src = {|
@main() -> i32:
L_ENTRY:
    i = add 0, 0
    acc = add 0, 0
    jmp L_OUTER
L_OUTER:
    odone = sge i, 100
    br odone -> L_DONE, L_OINIT
L_OINIT:
    !odone
    j = add 0, 0
    jmp L_INNER
L_INNER:
    idone = sge j, 100
    br idone -> L_OEND, L_IBODY
L_IBODY:
    !idone
    acc = add acc, 1
    hit = eq acc, 7
    br hit -> L_DONE, L_ICONT
L_ICONT:
    !hit
    j = add j, 1
    jmp L_INNER
L_OEND:
    !idone
    i = add i, 1
    jmp L_OUTER
L_DONE:
    r = add acc, 35
    !acc
    return r
|} in
  check_run "structured nested loops far break" nested_src
    "console.log(e.main())" "42";
  check_cf "structured nested counted structured" nested_src
    "s=1 d=0";
  check_run "structured sequential loops" {|
@main() -> i32:
L_ENTRY:
    i = add 0, 0
    acc = add 0, 0
    jmp L_LOOP1
L_LOOP1:
    done = sge i, 10
    br done -> L_MID, L_BODY1
L_BODY1:
    !done
    acc = add acc, i
    i = add i, 1
    jmp L_LOOP1
L_MID:
    !done
    i = add 0, 0
    jmp L_LOOP2
L_LOOP2:
    done2 = sge i, 10
    br done2 -> L_DONE, L_BODY2
L_BODY2:
    !done2
    acc = add acc, i
    i = add i, 1
    jmp L_LOOP2
L_DONE:
    !done2
    r = sub acc, 48
    !acc
    return r
|} "console.log(e.main())" "42";
  let irreducible_src = {|
@main() -> i32:
L_ENTRY:
    i = add 0, 0
    acc = add 0, 0
    c = eq i, 0
    br c -> L_MID, L_LOOP
L_LOOP:
    done = sge i, 3
    br done -> L_DONE, L_BODY
L_MID:
    acc = add acc, 10
    jmp L_BODY
L_BODY:
    acc = add acc, 1
    i = add i, 1
    jmp L_LOOP
L_DONE:
    r = add acc, 29
    !acc
    return r
|} in
  check_run "irreducible fallback dispatch runs" irreducible_src
    "console.log(e.main())" "42";
  check_cf "irreducible counted dispatch" irreducible_src
    "s=0 d=1";
  (* Cluster 19: locals coalescing -- disjoint-lifetime temps
     share one slot (counted in sa.controlflow), simultaneously
     live names never merge. *)
  let chain_src = {|
@main() -> i32:
L_ENTRY:
    a = add 20, 22
    b = add a, 0
    c = add b, 0
    r = add c, 0
    return r
|} in
  check_run "coalesce disjoint temps run" chain_src
    "console.log(e.main())" "42";
  check_cf "coalesce disjoint temps counted" chain_src
    "l=4>1";
  let live2_src = {|
@main() -> i32:
L_ENTRY:
    a = add 20, 0
    b = add 22, 0
    r = add a, b
    return r
|} in
  check_run "coalesce live pair run" live2_src
    "console.log(e.main())" "42";
  check_cf "coalesce live pair counted" live2_src
    "l=3>2";
  (* Cluster 20: const pool dedup -- identical byte consts
     share one static copy, a Utf8 suffix shares the tail. *)
  let dedup_src =
    "@const A = utf8:\"hello world\"\n"
    ^ "@const B = utf8:\"hello world\"\n"
    ^ "@f() -> i64:\nL_ENTRY:\n    p = &A\n    q = &B\n"
    ^ "    d = sub q, p\n    a = load p+0 as u8\n"
    ^ "    s = add a, d\n    return s\n" in
  check_run "const dedup identical share addr" dedup_src
    "console.log(e.f().toString())" "104";
  check_run "const byte pack tight no align pad"
    ("@const A = utf8:\"hello\"\n"
     ^ "@const B = utf8:\"Z\"\n"
     ^ "@f() -> i64:\nL_ENTRY:\n    p = &A\n    q = &B\n"
     ^ "    d = sub q, p\n    a = load q+0 as u8\n"
     ^ "    s = add a, d\n    return s\n")
    "console.log(e.f().toString())" "95";
  let suffix_src =
    "@const A = utf8:\"hello\"\n"
    ^ "@const B = utf8:\"llo\"\n"
    ^ "@f() -> i64:\nL_ENTRY:\n    p = &A\n    q = &B\n"
    ^ "    d = sub q, p\n    a = load q+0 as u8\n"
    ^ "    s = add a, d\n    return s\n" in
  check_run "const dedup utf8 suffix shares tail" suffix_src
    "console.log(e.f().toString())" "110";
  (* Cluster 21: peephole identities -- loop break fallthrough,
     const-identity binops, same-slot self ops, wrap/extend
     roundtrip; results must be unchanged. *)
  check_run "peephole loop break value" {|
@main() -> i32:
L_ENTRY:
    i = add 0, 0
    s = add 0, 0
    jmp L_LOOP
L_LOOP:
    done = sge i, 10
    br done -> L_DONE, L_BODY
L_BODY:
    !done
    s = add s, i
    i = add i, 1
    jmp L_LOOP
L_DONE:
    !done
    r = trunc s as i32
    return r
|} "console.log(e.main())" "45";
  check_run "peephole const identity chain" {|
@f(x: i64) -> i64:
L_ENTRY:
    a = add x, 0
    b = sub a, 0
    c = or b, 0
    d = xor c, 0
    e = and d, -1
    g = shl e, 0
    return g
|} "console.log(e.f(42n).toString())" "42";
  check_run "peephole self sub eq" {|
@f(x: i64) -> i64:
L_ENTRY:
    d = sub x, x
    q = eq x, x
    q64 = zext q as i64
    r = add d, q64
    s = add r, 41
    return s
|} "console.log(e.f(123456789n).toString())" "42";
  check_run "peephole wrap extend roundtrip" {|
@f(x: i64) -> i64:
L_ENTRY:
    t = trunc x as i32
    z = zext t as i64
    s = trunc z as i32
    w = zext s as i64
    return w
|} "console.log(e.f(4294967295n).toString())" "4294967295";
  (* Cluster 22: block-local copy/constant propagation --
     const forwarding into a fold, copy forwarding into a
     self-sub, dead store overwritten before read, and a
     loop-carried value that must NOT be forwarded across
     the block boundary. *)
  check_run "propagate const fold" {|
@f(x: i64) -> i64:
L_ENTRY:
    a = add 20, 0
    b = add a, 22
    c = add b, x
    return c
|} "console.log(e.f(0n).toString())" "42";
  check_run "propagate copy self sub" {|
@f(x: i64) -> i64:
L_ENTRY:
    a = add x, 0
    d = sub a, x
    r = add d, 42
    return r
|} "console.log(e.f(987654321n).toString())" "42";
  check_run "propagate dead store" {|
@f(x: i64) -> i64:
L_ENTRY:
    a = add 1, 0
    a = add x, 41
    return a
|} "console.log(e.f(1n).toString())" "42";
  check_run "propagate loop carried not forwarded" {|
@main() -> i32:
L_ENTRY:
    i = add 0, 0
    s = add 0, 0
    jmp L_LOOP
L_LOOP:
    done = sge i, 5
    br done -> L_DONE, L_BODY
L_BODY:
    !done
    s = add s, 2
    i = add i, 1
    jmp L_LOOP
L_DONE:
    !done
    r = add s, 32
    t = trunc r as i32
    return t
|} "console.log(e.main())" "42";
  (* cluster 23: multi-use small inline *)
  check_shrink "inline multi-use small leaf"
    ("@leaf(a: i64) -> i64:\nL_ENTRY:\n    s = add a, a\n    return s\n"
     ^ "@main() -> i64:\nL_ENTRY:\n    x = call @leaf(3)\n"
     ^ "    y = call @leaf(x)\n    z = call @leaf(y)\n"
     ^ "    r = add z, 18\n    return r\n")
    "{}" "console.log(e.main().toString())" "42" [3];
  Unix.putenv "SA_WASM_INLINE_MULTI_MAX" "8";
  check_run "inline multi-use branch labels per site" {|
@pick(a: i64) -> i64:
L_ENTRY:
    c = slt a, 0
    br c -> L_NEG, L_POS
L_NEG:
    r = sub 0, a
    return r
L_POS:
    return a
@main() -> i64:
L_ENTRY:
    x = call @pick(-20)
    y = call @pick(22)
    r = add x, y
    return r
|} "console.log(e.main().toString())" "42";
  Unix.putenv "SA_WASM_INLINE_MULTI_MAX" "4";
  check_run "inline multi-use void store" {|
@bump(p: ptr) -> void:
L_ENTRY:
    v = load p+0 as i64
    v2 = add v, 1
    store p+0, v2 as i64
    return
@main() -> i64:
L_ENTRY:
    slot = alloc 8
    store slot+0, 40 as i64
    call @bump(slot)
    call @bump(slot)
    r = load slot+0 as i64
    return r
|} "console.log(e.main().toString())" "42";
  check_run "inline multi-use large body stays call" {|
@big(a: i64) -> i64:
L_ENTRY:
    a1 = add a, 1
    a2 = add a1, 2
    a3 = add a2, 3
    a4 = add a3, 4
    a5 = add a4, 5
    return a5
@main() -> i64:
L_ENTRY:
    x = call @big(10)
    y = call @big(x)
    r = add y, 2
    return r
|} "console.log(e.main().toString())" "42";
  (* cluster 24: compact metadata sections by default,
     SA_WASM_METADATA=full restores verbose payloads *)
  let contains hay needle =
    let n = String.length hay and m = String.length needle in
    let rec go i =
      i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
    go 0 in
  let meta_src =
    "@main() -> i64:\nL_ENTRY:\n    return 42\n" in
  let compact =
    Emit_wasm.emit_wasm (Flattener.parse_string meta_src) in
  report "metadata compact layout section"
    (contains compact "sa.layout"
     && contains compact "v1 adt8 arr16 clo16"
     && not (contains compact "payload words"))
    "compact layout payload missing or verbose text present";
  report "metadata compact controlflow section"
    (contains compact "sa.controlflow" && contains compact "s="
     && not (contains compact "structured_funcs="))
    "compact controlflow payload missing or verbose text present";
  Unix.putenv "SA_WASM_METADATA" "full";
  let full = Emit_wasm.emit_wasm (Flattener.parse_string meta_src) in
  Unix.putenv "SA_WASM_METADATA" "compact";
  report "metadata full env restores verbose and grows"
    (contains full "payload words"
     && contains full "structured_funcs="
     && String.length full > String.length compact + 100)
    (Printf.sprintf "full=%d compact=%d"
       (String.length full) (String.length compact));
  (* cluster 25: web host (localStorage virtual FS, fetch
     async face, seeded prefetch, websocket/SSE handle tables).
     Node side uses a Map-backed localStorage shim; Chrome
     real-browser probe is in the cluster evidence. *)
  let shim_js =
    "const store=new Map();"
    ^ "const shim={getItem:k=>store.has(k)?store.get(k):null,"
    ^ "setItem:(k,v)=>store.set(k,String(v)),"
    ^ "removeItem:k=>store.delete(k),"
    ^ "key:i=>[...store.keys()][i]??null,"
    ^ "get length(){return store.size}};" in
  let webfs_src = {|
@const P = utf8:"notes/hello.txt"
@const DATA = utf8:"hello-web"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@extern sa_fs_read_file(&path: ptr, path_len: u64, max_bytes: u64) -> u64!
@extern sa_fs_read_buffer_len(buffer: u64) -> u64
@extern sa_fs_read_buffer_data(buffer: u64) -> &ptr
@write_it() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&P, 15, &DATA, 9)
    return st
@read_it() -> i32:
L_ENTRY:
    h = call @sa_fs_read_file(&P, 15, 1024)
    v = ? h
    n = call @sa_fs_read_buffer_len(v)
    ok1 = eq n, 9
    d = call @sa_fs_read_buffer_data(v)
    b0 = load d+0 as u8
    w0 = zext b0 as u64
    ok2 = eq w0, 104
    sum = add ok1, ok2
    ok = eq sum, 2
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|} in
  check_glue "web fs localStorage write read cross-instance prefix"
    webfs_src
    (shim_js
     ^ "const a=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'probe'});"
     ^ "const w=a.instance.exports.write_it();"
     ^ "const b=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'probe'});"
     ^ "const r=b.instance.exports.read_it();"
     ^ "const c=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'other'});"
     ^ "const miss=c.instance.exports.read_it();"
     ^ "console.log(w+','+r+','+miss+','"
     ^ "+Object.keys(b.webFsFiles()).join('|')+','"
     ^ "+[...store.keys()].join('|'))")
    "0,42,3,notes/hello.txt,sa-fs:probe|notes/hello.txt";
  check_glue "web fs quota loud file unchanged"
    webfs_src
    (shim_js
     ^ "const a=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'q',fsQuotaBytes:10000});"
     ^ "const w1=a.instance.exports.write_it();"
     ^ "const b=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'q',fsQuotaBytes:10});"
     ^ "const w2=b.instance.exports.write_it();"
     ^ "const err=String(b.hostError()).includes('quota');"
     ^ "const r=b.instance.exports.read_it();"
     ^ "console.log(w1+','+w2+','+err+','+r)")
    "0,6,true,42";
  check_glue "web fs fd sa_fd sa_fs_file faces"
    {|
@const P = utf8:"a.txt"
@const PZ = utf8:"a.txt\0"
@const DATA = utf8:"abcde"
@extern sa_fs_file_open(&path: ptr, path_len: u64, flags: u32) -> i32
@extern sa_fd_write(fd: i64, &buf: ptr, len: u64) -> i64
@extern sa_fd_read(fd: i64, &buf: ptr, cap: u64) -> i64
@extern sa_fs_file_seek(file: u64, whence: u32, offset: i64) -> i32
@extern sa_fs_file_close(file: u64) -> i32
@extern fd_open(*path: ptr) -> i32
@extern fd_read(fd: i32) -> i32
@extern fd_close(fd: i32) -> i32
@main() -> i32:
L_ENTRY:
    buf = stack_alloc 16
    fd = call @sa_fs_file_open(&P, 5, 14)
    ok1 = sgt fd, 2
    fdw = zext fd as u64
    nw = call @sa_fd_write(fdw, &DATA, 5)
    ok2 = eq nw, 5
    sk = call @sa_fs_file_seek(fdw, 0, 0)
    ok3 = eq sk, 0
    bo = ptr_add buf, 0
    nr = call @sa_fd_read(fdw, &bo, 16)
    ok4 = eq nr, 5
    b0 = load buf+0 as u8
    w0 = zext b0 as u64
    ok5 = eq w0, 97
    cl = call @sa_fs_file_close(fdw)
    ok6 = eq cl, 0
    fd2 = call @fd_open(*PZ)
    ok7 = sgt fd2, 2
    n2 = call @fd_read(fd2)
    ok8 = eq n2, 5
    c2 = call @fd_close(fd2)
    ok9 = eq c2, 0
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    sum = add sum, ok7
    sum = add sum, ok8
    sum = add sum, ok9
    ok = eq sum, 9
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    (shim_js
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'fd'});"
     ^ "console.log(api.instance.exports.main())")
    "42";
  let dir_src = {|
@const D = utf8:"a/b"
@const F = utf8:"a/b/f.txt"
@const G = utf8:"a/b/g.txt"
@const DATA = utf8:"xyz"
@extern sa_fs_mkdir_p(&path: ptr, path_len: u64) -> i32
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@extern sa_fs_read_dir_json(&path: ptr, path_len: u64, max_entries: u64) -> u64!
@extern sa_fs_dir_buffer_len(buffer: u64) -> u64
@extern sa_fs_dir_buffer_data(buffer: u64) -> &ptr
@extern sa_fs_rename(&from_path: ptr, from_len: u64, &to_path: ptr, to_len: u64) -> i32
@extern sa_fs_metadata(&path: ptr, path_len: u64) -> u64!
@extern sa_fs_metadata_len(metadata: u64) -> u64
@extern sa_fs_metadata_is_file(metadata: u64) -> u8
@extern sa_fs_metadata_free(metadata: u64) -> i32!
@extern sa_fs_remove_file(&path: ptr, path_len: u64) -> i32
@main() -> i32:
L_ENTRY:
    s1 = call @sa_fs_mkdir_p(&D, 3)
    ok1 = eq s1, 0
    s2 = call @sa_fs_write_file(&F, 9, &DATA, 3)
    ok2 = eq s2, 0
    h = call @sa_fs_read_dir_json(&D, 3, 16)
    v = ? h
    n = call @sa_fs_dir_buffer_len(v)
    ok3 = sgt n, 10
    d = call @sa_fs_dir_buffer_data(v)
    b0 = load d+0 as u8
    w0 = zext b0 as u64
    ok4 = eq w0, 123
    s3 = call @sa_fs_rename(&F, 9, &G, 9)
    ok5 = eq s3, 0
    mh = call @sa_fs_metadata(&G, 9)
    mv = ? mh
    ml = call @sa_fs_metadata_len(mv)
    ok6 = eq ml, 3
    isf = call @sa_fs_metadata_is_file(mv)
    ok7 = eq isf, 1
    mf = call @sa_fs_metadata_free(mv)
    mfv = ? mf
    ok8 = eq mfv, 0
    s4 = call @sa_fs_remove_file(&G, 9)
    ok9 = eq s4, 0
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    sum = add sum, ok7
    sum = add sum, ok8
    sum = add sum, ok9
    ok = eq sum, 9
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|} in
  check_glue "web fs dir rename metadata faces" dir_src
    (shim_js
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'dir'});"
     ^ "console.log(api.instance.exports.main()+','"
     ^ "+Object.keys(api.webFsFiles()).length)")
    "42,0";
  check_glue "node fs sa_fs faces same program" dir_src
    ("import {mkdtempSync,existsSync} from 'node:fs';"
     ^ "import {tmpdir} from 'node:os';"
     ^ "import {join} from 'node:path';"
     ^ "const root=mkdtempSync(join(tmpdir(),'sa-wasm25-'));"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{fsRoot:root});"
     ^ "console.log(api.instance.exports.main()+','"
     ^ "+existsSync(join(root,'a','b')))")
    "42,true";
  check_glue "web http seeded prefetch sync unseeded loud"
    {|
@const URL = utf8:"http://example.test/x"
@extern sa_http_fetch_bytes(&url: ptr, url_len: u64, &buf: ptr, cap: u64, &out_len: ptr) -> u32
@main() -> i32:
L_ENTRY:
    buf = stack_alloc 64
    lslot = stack_alloc 8
    store lslot+0, 0 as u64
    bo = ptr_add buf, 0
    lo = ptr_add lslot, 0
    st = call @sa_http_fetch_bytes(&URL, 21, &bo, 64, &lo)
    ok1 = eq st, 0
    br ok1 -> L_OK, L_ERR
L_OK:
    n = load lslot+0 as u64
    ok2 = eq n, 6
    b0 = load buf+0 as u8
    w0 = zext b0 as u64
    ok3 = eq w0, 115
    sum = add ok2, ok3
    ok = eq sum, 2
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
L_ERR:
    return st
|}
    ("const seed=[{url:'http://example.test/x',status:200,"
     ^ "body:'seeded'}];"
     ^ "const a=await instantiateSaWasm(bytes,{},['cap_net'],"
     ^ "{webHost:true,httpPrefetch:seed});"
     ^ "const r1=a.instance.exports.main();"
     ^ "const b=await instantiateSaWasm(bytes,{},['cap_net'],"
     ^ "{webHost:true});"
     ^ "const r2=b.instance.exports.main();"
     ^ "console.log(r1+','+r2+','"
     ^ "+String(b.hostError()).includes('prefetch'))")
    "42,6,true";
  check_glue "web http async fetch prefetchHttp send_async"
    {|
@const URL = utf8:"http://127.0.0.1:18092/echo"
@extern sa_http_fetch_bytes(&url: ptr, url_len: u64, &buf: ptr, cap: u64, &out_len: ptr) -> u32
@extern sa_http_client_new(use_tls: u8, &out_client: ptr) -> u32
@extern sa_http_client_req_new(client: ptr, method: u8, &url: ptr, url_len: u64, &out_req: ptr) -> u32
@extern sa_http_client_req_send_async(req: ptr, &out_op: ptr) -> u32
@extern sa_http_client_async_poll(op: ptr, &out_done: ptr) -> u32
@extern sa_http_client_async_take_response(op: ptr, &out_resp: ptr) -> u32
@extern sa_http_client_resp_status(resp: ptr) -> u16
@export start() -> i64:
L_ENTRY:
    cslot = stack_alloc 8
    qslot = stack_alloc 8
    oslot = stack_alloc 8
    store cslot+0, 0 as u64
    store qslot+0, 0 as u64
    store oslot+0, 0 as u64
    co = ptr_add cslot, 0
    st1 = call @sa_http_client_new(0, &co)
    client = load cslot+0 as u64
    qo = ptr_add qslot, 0
    st2 = call @sa_http_client_req_new(client, 1, &URL, 27, &qo)
    req = load qslot+0 as u64
    oo = ptr_add oslot, 0
    st3 = call @sa_http_client_req_send_async(req, &oo)
    op = load oslot+0 as u64
    return op
@export finish(op: i64) -> i32:
L_ENTRY:
    dslot = stack_alloc 8
    rslot = stack_alloc 8
    store dslot+0, 0 as u64
    store rslot+0, 0 as u64
    do_ = ptr_add dslot, 0
    st1 = call @sa_http_client_async_poll(op, &do_)
    done = load dslot+0 as u8
    ok1 = eq done, 1
    br ok1 -> L_TAKE, L_NO
L_TAKE:
    ro = ptr_add rslot, 0
    st2 = call @sa_http_client_async_take_response(op, &ro)
    ok2 = eq st2, 0
    resp = load rslot+0 as u64
    status = call @sa_http_client_resp_status(resp)
    ok3 = eq status, 200
    sum = add ok2, ok3
    ok = eq sum, 2
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
@main() -> i32:
L_ENTRY:
    buf = stack_alloc 64
    lslot = stack_alloc 8
    store lslot+0, 0 as u64
    bo = ptr_add buf, 0
    lo = ptr_add lslot, 0
    st = call @sa_http_fetch_bytes(&URL, 27, &bo, 64, &lo)
    ok1 = eq st, 0
    n = load lslot+0 as u64
    ok2 = eq n, 2
    sum = add ok1, ok2
    ok = eq sum, 2
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("import {spawn} from 'node:child_process';"
     ^ "const srv=spawn(process.execPath,['-e',\"require('http')"
     ^ ".createServer((q,s)=>s.end('ok')).listen(18092,'127.0.0.1')\"],"
     ^ "{stdio:'ignore'});"
     ^ "await new Promise(r=>setTimeout(r,300));"
     ^ "try{const api=await instantiateSaWasm(bytes,{},['cap_net'],"
     ^ "{webHost:true});"
     ^ "const op=api.instance.exports.start();"
     ^ "await new Promise(r=>setTimeout(r,400));"
     ^ "const fin=api.instance.exports.finish(op);"
     ^ "const pre=await api.prefetchHttp("
     ^ "'http://127.0.0.1:18092/echo');"
     ^ "const main=api.instance.exports.main();"
     ^ "const direct=await api.httpSendAsync("
     ^ "'http://127.0.0.1:18092/echo');"
     ^ "console.log(fin+','+pre.status+','+main+','+direct.text())}"
     ^ "finally{srv.kill()}")
    "42,200,42,ok";
  check_glue "web websocket sse seeded handle tables"
    {|
@const WSURL = utf8:"ws://example.test/chat"
@const SSEURL = utf8:"http://example.test/sse"
@const BODY = utf8:"{}"
@const KEY = utf8:"k"
@const PING = utf8:"ping"
@extern sa_http_client_new(use_tls: u8, &out_client: ptr) -> u32
@extern sa_http_client_websocket_connect(client: ptr, &url: ptr, url_len: u64, &out_ws: ptr) -> u32
@extern sa_http_websocket_poll_v2(ws: ptr, interests: u32, timeout_ms: u32, &out_events: ptr) -> u32
@extern sa_http_websocket_read(ws: ptr, max_len: u64, &out_opcode: ptr, &out_ptr: ptr, &out_len: ptr) -> u32
@extern sa_http_websocket_write(ws: ptr, opcode: u8, &data: ptr, data_len: u64) -> u32
@extern sa_http_client_sse_post(&url: ptr, url_len: u64, &body: ptr, body_len: u64, &key: ptr, key_len: u64, &out_handle: ptr) -> u32
@extern sa_http_client_sse_poll(handle: ptr, &out_done: ptr) -> u32
@extern sa_http_client_sse_status(handle: ptr) -> u16
@extern sa_http_client_sse_read(handle: ptr, &buf: ptr, buf_cap: u64, &out_len: ptr) -> u32
@main() -> i32:
L_ENTRY:
    cslot = stack_alloc 8
    wslot = stack_alloc 8
    eslot = stack_alloc 8
    oslot = stack_alloc 8
    pslot = stack_alloc 8
    lslot = stack_alloc 8
    hslot = stack_alloc 8
    dslot = stack_alloc 8
    buf = stack_alloc 64
    store cslot+0, 0 as u64
    store wslot+0, 0 as u64
    store eslot+0, 0 as u64
    store oslot+0, 0 as u64
    store pslot+0, 0 as u64
    store lslot+0, 0 as u64
    store hslot+0, 0 as u64
    store dslot+0, 0 as u64
    co = ptr_add cslot, 0
    st1 = call @sa_http_client_new(0, &co)
    client = load cslot+0 as u64
    wo = ptr_add wslot, 0
    st2 = call @sa_http_client_websocket_connect(client, &WSURL, 22, &wo)
    ok1 = eq st2, 0
    ws = load wslot+0 as u64
    eo = ptr_add eslot, 0
    st3 = call @sa_http_websocket_poll_v2(ws, 1, 0, &eo)
    ev = load eslot+0 as u64
    ok2 = eq ev, 1
    oo = ptr_add oslot, 0
    po = ptr_add pslot, 0
    lo = ptr_add lslot, 0
    st4 = call @sa_http_websocket_read(ws, 64, &oo, &po, &lo)
    ok3 = eq st4, 0
    opcode = load oslot+0 as u64
    ok4 = eq opcode, 1
    mlen = load lslot+0 as u64
    ok5 = eq mlen, 2
    dp = load pslot+0 as u64
    b0 = load dp+0 as u8
    w0 = zext b0 as u64
    ok6 = eq w0, 104
    st5 = call @sa_http_websocket_write(ws, 1, &PING, 4)
    ok7 = eq st5, 0
    ho = ptr_add hslot, 0
    st6 = call @sa_http_client_sse_post(&SSEURL, 23, &BODY, 2, &KEY, 1, &ho)
    ok8 = eq st6, 0
    handle = load hslot+0 as u64
    do_ = ptr_add dslot, 0
    st7 = call @sa_http_client_sse_poll(handle, &do_)
    done = load dslot+0 as u8
    ok9 = eq done, 1
    status = call @sa_http_client_sse_status(handle)
    ok10 = eq status, 200
    store lslot+0, 0 as u64
    bo = ptr_add buf, 0
    st8 = call @sa_http_client_sse_read(handle, &bo, 64, &lo)
    n = load lslot+0 as u64
    ok11 = eq n, 9
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    sum = add sum, ok7
    sum = add sum, ok8
    sum = add sum, ok9
    sum = add sum, ok10
    sum = add sum, ok11
    ok = eq sum, 11
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_net'],"
     ^ "{webHost:true,websocketMessages:['hi'],"
     ^ "sseChunks:['data: x\\n\\n']});"
     ^ "const main=api.instance.exports.main();"
     ^ "const sent=api.websocketSent();"
     ^ "console.log(main+','+sent.length+','"
     ^ "+new TextDecoder().decode(sent[0].data))")
    "42,1,ping";
  (* cluster 26: authorized fs face.  Simulated localStorage
     FS is the test/default face; real use authorizes local
     files/dirs via File System Access handles.  Headless
     cannot show the picker, so probes inject fake handles
     and a fake IndexedDB (disclosed); Chrome probe likewise
     injects handles. *)
  let fake_handle_js =
    "const mkFile=(name,text)=>{"
    ^ "let data=new TextEncoder().encode(text);let perm='granted';"
    ^ "let mtime=1000;"
    ^ "return{name,kind:'file',"
    ^ "_get:()=>new TextDecoder().decode(data),"
    ^ "_setData:t=>{data=new TextEncoder().encode(t);mtime++},"
    ^ "_setPerm:p=>{perm=p},"
    ^ "queryPermission:async()=>perm,"
    ^ "requestPermission:async()=>{perm='granted';return perm},"
    ^ "getFile:async()=>({size:data.length,lastModified:mtime,"
    ^ "arrayBuffer:async()=>data.slice().buffer}),"
    ^ "createWritable:async()=>{const chunks=[];return{"
    ^ "write:async b=>chunks.push(new Uint8Array(b)),"
    ^ "close:async()=>{const n=chunks.reduce((a,c)=>a+c.length,0);"
    ^ "data=new Uint8Array(n);let o=0;mtime++;"
    ^ "for(const c of chunks){data.set(c,o);o+=c.length}}}}}};"
    ^ "const mkDir=(name,entries)=>{const map=new Map(entries);"
    ^ "return{name,kind:'directory',_map:map,"
    ^ "queryPermission:async()=>'granted',"
    ^ "requestPermission:async()=>'granted',"
    ^ "values:async function*(){yield*map.values()},"
    ^ "getFileHandle:async(n,o)=>{if(!map.has(n)){"
    ^ "if(!(o&&o.create))throw new Error('NotFound');"
    ^ "map.set(n,mkFile(n,''))}return map.get(n)},"
    ^ "getDirectoryHandle:async(n,o)=>{if(!map.has(n)){"
    ^ "if(!(o&&o.create))throw new Error('NotFound');"
    ^ "map.set(n,mkDir(n,[]))}return map.get(n)},"
    ^ "removeEntry:async n=>{if(!map.delete(n))"
    ^ "throw new Error('NotFound')}}};"
    ^ "const mkIdb=()=>{const store=new Map();"
    ^ "const db={createObjectStore:()=>{},"
    ^ "transaction:()=>({objectStore:()=>({"
    ^ "put:(v,k)=>store.set(k,v),"
    ^ "delete:k=>store.delete(k),"
    ^ "openCursor:()=>{const req={};"
    ^ "const entries=[...store.entries()];let i=0;"
    ^ "const step=()=>{req.result=i<entries.length"
    ^ "?{key:entries[i][0],value:entries[i][1],"
    ^ "continue:()=>{i++;queueMicrotask(step)}}:null;"
    ^ "req.onsuccess&&req.onsuccess()};"
    ^ "queueMicrotask(step);return req}}),"
    ^ "set oncomplete(f){queueMicrotask(f)},set onerror(f){}})};"
    ^ "return{open:()=>{const req={result:db};"
    ^ "queueMicrotask(()=>{req.onupgradeneeded"
    ^ "&&req.onupgradeneeded();req.onsuccess&&req.onsuccess()});"
    ^ "return req}}};" in
  check_glue "authorized file preload run flush writeback"
    webfs_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const handle=mkFile('hello.txt','hello-web');"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'auth',indexedDB:idb});"
     ^ "const info=await api.fsAuthorizeFile("
     ^ "{picker:async()=>[handle],path:'notes/hello.txt'});"
     ^ "const r=api.instance.exports.read_it();"
     ^ "const w=api.instance.exports.write_it();"
     ^ "const flushed=await api.fsFlushAuthorized();"
     ^ "console.log(info.path+','+info.size+','+info.persisted"
     ^ "+','+r+','+w+','+flushed.length"
     ^ "+','+flushed.skippedClean.length+','+handle._get())")
    (* cluster 27 dirty-only flush: write_it rewrites the
       identical bytes, so nothing is written back *)
    "notes/hello.txt,9,true,42,0,0,1,hello-web";
  check_glue "authorized directory walk restore permission"
    webfs_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const a=mkFile('hello.txt','hello-web');"
     ^ "const b=mkFile('b.txt','bee');"
     ^ "const sub={name:'notes',kind:'directory',"
     ^ "queryPermission:async()=>'granted',"
     ^ "values:async function*(){yield a}};"
     ^ "const dir={name:'proj',kind:'directory',"
     ^ "queryPermission:async()=>'granted',"
     ^ "requestPermission:async()=>'granted',"
     ^ "values:async function*(){yield sub;yield b}};"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authdir',indexedDB:idb});"
     ^ "const info=await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir});"
     ^ "const r=api.instance.exports.read_it();"
     ^ "a._setPerm('prompt');"
     ^ "const api2=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authdir',indexedDB:idb});"
     ^ "const noReq=await api2.fsRestoreAuthorized();"
     ^ "const yesReq=await api2.fsRestoreAuthorized("
     ^ "{requestPermission:true});"
     ^ "console.log(info.name+','+info.files.length+','+r"
     ^ "+','+noReq.restored.length+','+noReq.skipped.join('|')"
     ^ "+','+yesReq.restored.length+','+yesReq.directory)")
    "proj,2,42,1,notes/hello.txt,2,proj";
  check_glue "authorized fs loud unavailable and no handles"
    webfs_src
    (shim_js
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authloud'});"
     ^ "let e1='';try{await api.fsAuthorizeFile()}"
     ^ "catch(e){e1=e.message}"
     ^ "let e2='';try{await api.fsFlushAuthorized()}"
     ^ "catch(e){e2=e.message}"
     ^ "console.log(e1.includes('File System Access unavailable')"
     ^ "+','+e2.includes('no authorized handles'))")
    "true,true";
  (* cluster 27 (komodo 98163/lion 98172, muse 98173):
     negative-offset load/store, OCaml host externs with a
     hello program running in Node on the default host
     alone, and authorized-FS hardening (memory-only +
     revoke, preload caps/exclusions, dirty-only flush with
     conflict detection and delete semantics). *)
  check_run "negative offset load store header"
    ("@f() -> i64:\nL_ENTRY:\n    p = alloc 24\n"
     ^ "    store p+0, 1024 as i64\n    blk = add p, 8\n"
     ^ "    hdr = load blk-8 as i64\n"
     ^ "    store blk-8, 2048 as i64\n"
     ^ "    hdr2 = load blk-8 as i64\n"
     ^ "    store blk+8, 7 as i64\n"
     ^ "    v = load blk+8 as i64\n"
     ^ "    s = add hdr, hdr2\n    s2 = add s, v\n"
     ^ "    return s2\n")
    "console.log(e.f().toString())" "3079";
  check_trap "negative offset underflow traps"
    "@f(p: ptr) -> i64:\nL_ENTRY:\n    v = load p-8 as i64\n    return v\n"
    "e.f(4n)";
  check_trap "negative offset forged base traps"
    "@f(p: ptr) -> i64:\nL_ENTRY:\n    v = load p-8 as i64\n    return v\n"
    "e.f(4294967304n)";
  let hello_src = {|
@const MSG = utf8:"hello from ocaml-sa wasm\n"
@const KEY = utf8:"SA_WASM_HELLO"
@extern sa_io_stdout() -> i32
@extern sa_io_write_all(h: i32, &buf: ptr, len: u64) -> i32
@extern sa_env_get(&key: ptr, klen: u64) -> ptr
@extern sa_env_buffer_len(buf: ptr) -> u64
@extern memset(&dst: ptr, val: i32, n: u64) -> ptr
@extern memcmp(&a: ptr, &b: ptr, n: u64) -> i32
@extern mprotect(&addr: ptr, len: u64, prot: i32) -> i32
@extern sa_modstate_slot(key: u64) -> ptr
@extern sys_argc() -> i32
@main() -> i32:
L_ENTRY:
    buf = alloc 24
    store buf+0, 1024 as i64
    blk = add buf, 8
    hdr = load blk-8 as i64
    store blk-8, 2048 as i64
    hdr2 = load blk-8 as i64
    a = alloc 16
    b = alloc 16
    pa = ptr_add a, 0
    pb = ptr_add b, 0
    r1 = call @memset(&pa, 65, 4)
    r2 = call @memset(&pb, 65, 4)
    cmp = call @memcmp(&pa, &pb, 4)
    slot = call @sa_modstate_slot(7)
    store slot+0, 99 as u64
    slot2 = call @sa_modstate_slot(7)
    sv = load slot2+0 as u64
    prot = call @mprotect(&pa, 4096, 3)
    argc = call @sys_argc()
    env = call @sa_env_get(&KEY, 13)
    envlen = call @sa_env_buffer_len(env)
    out = call @sa_io_stdout()
    wst = call @sa_io_write_all(out, &MSG, 25)
    ok1 = eq hdr, 1024
    ok2 = eq hdr2, 2048
    ok3 = eq cmp, 0
    ok4 = eq sv, 99
    ok5 = eq prot, 0
    ok6 = eq argc, 2
    ok7 = eq envlen, 3
    ok8 = eq wst, 0
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    sum = add sum, ok7
    sum = add sum, ok8
    ok = eq sum, 8
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|} in
  check_glue "ocaml hello default host node"
    hello_src
    ("let out='';"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_host'],"
     ^ "{argv:['hello','x'],env:{SA_WASM_HELLO:'yes'},"
     ^ "onStdout:t=>{out+=t}});"
     ^ "const rc=api.instance.exports.main();"
     ^ "console.log(rc+','+out.trim())")
    "42,hello from ocaml-sa wasm";
  check_glue "ocaml host mmap time sys_exit"
    {|
@extern mmap(addr: ptr, len: u64, prot: i32, flags: i32, fd: i32, offset: u64) -> ptr
@extern time(tloc: ptr) -> i64
@extern sa_time_unix_s() -> i64
@extern sys_exit(code: i32) -> void
@main() -> i32:
L_ENTRY:
    p = call @mmap(0, 65536, 3, 34, -1, 0)
    store p+0, 1234 as i64
    v = load p+0 as i64
    huge = call @mmap(0, 8589934592, 3, 34, -1, 0)
    ok1 = eq v, 1234
    ok2 = eq huge, -1
    t = call @time(0)
    ok3 = sgt t, 0
    t2 = call @sa_time_unix_s()
    ok4 = sgt t2, 0
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    ok = eq sum, 4
    br ok -> L_EXIT, L_NO
L_EXIT:
    call @sys_exit(7)
    return 0
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_host'],{});"
     ^ "let msg='';try{api.instance.exports.main()}"
     ^ "catch(e){msg=e.message}"
     ^ "console.log(api.exitCode()+','+msg.includes('sys_exit(7)'))")
    "7,true";
  let auth_src = {|
@const P = utf8:"notes/hello.txt"
@const DATA2 = utf8:"hello-v2!"
@const PA = utf8:"a.txt"
@const AV2 = utf8:"a-v2"
@const PN = utf8:"new.txt"
@const ND = utf8:"new"
@const PB = utf8:"b.txt"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@extern sa_fs_read_file(&path: ptr, path_len: u64, max_bytes: u64) -> u64!
@extern sa_fs_read_buffer_len(buffer: u64) -> u64
@extern sa_fs_read_buffer_data(buffer: u64) -> &ptr
@extern sa_fs_remove_file(&path: ptr, path_len: u64) -> i32
@read_it() -> i32:
L_ENTRY:
    h = call @sa_fs_read_file(&P, 15, 1024)
    v = ? h
    n = call @sa_fs_read_buffer_len(v)
    ok1 = eq n, 9
    d = call @sa_fs_read_buffer_data(v)
    b0 = load d+0 as u8
    w0 = zext b0 as u64
    ok2 = eq w0, 104
    sum = add ok1, ok2
    ok = eq sum, 2
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
@write_v2() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&P, 15, &DATA2, 9)
    return st
@write_a() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&PA, 5, &AV2, 4)
    return st
@write_new() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&PN, 7, &ND, 3)
    return st
@remove_b() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_file(&PB, 5)
    return st
|} in
  check_glue "authorized memory-only dirty flush revoke"
    auth_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const handle=mkFile('hello.txt','hello-web');"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authmem',indexedDB:idb});"
     ^ "await api.fsAuthorizeFile("
     ^ "{picker:async()=>[handle],path:'notes/hello.txt'});"
     ^ "const lsAfterAuth=store.size;"
     ^ "const r=api.instance.exports.read_it();"
     ^ "const clean=await api.fsFlushAuthorized();"
     ^ "api.instance.exports.write_v2();"
     ^ "const dirty=await api.fsFlushAuthorized();"
     ^ "const again=await api.fsFlushAuthorized();"
     ^ "const revoked=await api.fsRevokeAuthorized();"
     ^ "const restored=await api.fsRestoreAuthorized();"
     ^ "let loud='';try{await api.fsFlushAuthorized()}"
     ^ "catch(e){loud=e.message}"
     ^ "console.log(lsAfterAuth+','+r+','+clean.length"
     ^ "+','+clean.skippedClean.join('|')+','+dirty.length"
     ^ "+','+handle._get()+','+again.length"
     ^ "+','+revoked.revoked.join('|')"
     ^ "+','+restored.restored.length+','+store.size"
     ^ "+','+loud.includes('no authorized handles'))")
    "0,42,0,notes/hello.txt,1,hello-v2!,0,notes/hello.txt,0,0,true";
  check_glue "authorized directory caps exclude confirm"
    auth_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const git=mkDir('.git',[['config',mkFile('config','g')]]);"
     ^ "const nm=mkDir('node_modules',"
     ^ "[['pkg.js',mkFile('pkg.js','n')]]);"
     ^ "const dir=mkDir('proj',[['keep.txt',mkFile('keep.txt','k')],"
     ^ "['.git',git],['node_modules',nm],"
     ^ "['big.bin',mkFile('big.bin','x'.repeat(100))]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authcaps',indexedDB:idb});"
     ^ "const info=await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir,maxFileBytes:10});"
     ^ "const dir2=mkDir('p2',[['a.txt',mkFile('a.txt','a')],"
     ^ "['b.txt',mkFile('b.txt','b')]]);"
     ^ "const api2=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authcaps2',indexedDB:idb});"
     ^ "let over='';try{await api2.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir2,maxFiles:1})}"
     ^ "catch(e){over=e.message}"
     ^ "let cancel='';try{await api2.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir2,"
     ^ "confirmPreload:async()=>false})}"
     ^ "catch(e){cancel=e.message}"
     ^ "console.log(info.files.map(f=>f.path).join('|')"
     ^ "+','+info.skipped.map(s=>s.path+':'+s.reason).join('|')"
     ^ "+','+info.totalBytes"
     ^ "+','+over.includes('over cap')"
     ^ "+','+over.includes('nothing preloaded')"
     ^ "+','+cancel.includes('cancelled'))")
    "keep.txt,.git:excluded|node_modules:excluded|big.bin:file-too-large,1,true,true,true";
  check_glue "authorized flush conflict created delete"
    auth_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const a=mkFile('a.txt','aaa');"
     ^ "const b=mkFile('b.txt','bee');"
     ^ "const dir=mkDir('proj',[['a.txt',a],['b.txt',b]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authconf',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.write_a();"
     ^ "api.instance.exports.write_new();"
     ^ "api.instance.exports.remove_b();"
     ^ "a._setData('external!');"
     ^ "let conflict='';try{await api.fsFlushAuthorized()}"
     ^ "catch(e){conflict=e.message+':'+e.conflicts[0].reason}"
     ^ "const notCreated=!dir._map.has('new.txt');"
     ^ "const forced=await api.fsFlushAuthorized({force:true});"
     ^ "const pending=forced.pendingDeletes.join('|');"
     ^ "const confirmed=await api.fsFlushAuthorized("
     ^ "{confirmDeletes:true});"
     ^ "console.log(conflict.includes('a.txt')"
     ^ "+','+conflict.includes('external-modified')"
     ^ "+','+notCreated+','+a._get()"
     ^ "+','+forced.created.join('|')"
     ^ "+','+dir._map.get('new.txt')._get()"
     ^ "+','+pending+','+confirmed.deleted.join('|')"
     ^ "+','+dir._map.has('b.txt'))")
    "true,true,true,a-v2,new.txt,new,b.txt,b.txt,false";
  (* Cluster 28: GC reserve profile.  Canonical mmap is the
     builtin runtime face; emit-time SA_WASM_GC_RESERVE_MIB
     caps it (checked in evidence with a 1MiB profile).
     Here: a 64MiB PROT_NONE-style reserve (prot=0) succeeds
     as committed zeroed linear memory, tail write/read works,
     memoryPages reports the grown size, and the glue option
     gcReserveMiB is readable.  Over-cap (8GiB) stays
     MAP_FAILED -- never a fake reserve base. *)
  check_glue "gc reserve profile 64mib"
    {|
@extern mmap(addr: ptr, len: u64, prot: i32, flags: i32, fd: i32, offset: u64) -> ptr
@extern mprotect(&addr: ptr, len: u64, prot: i32) -> i32
@main() -> i32:
L_ENTRY:
    p = call @mmap(0, 67108864, 0, 34, -1, 0)
    bad = slt p, 0
    br bad -> L_NO, L_OK
L_OK:
    tail = add p, 67108856
    store tail+0, 4242 as i64
    v = load tail+0 as i64
    z = load p+0 as i64
    huge = call @mmap(0, 8589934592, 0, 34, -1, 0)
    ok1 = eq v, 4242
    ok2 = eq z, 0
    ok3 = eq huge, -1
    sum = add ok1, ok2
    sum = add sum, ok3
    ok = eq sum, 3
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_host'],"
     ^ "{gcReserveMiB:128});"
     ^ "const rc=api.instance.exports.main();"
     ^ "console.log(rc+','+api.gcReserveMiB()+','"
     ^ "+(api.memoryPages()>=1024))")
    "42,128,true";
  (* Cluster 29 (lion 98299 probes): mmap/munmap reuse via
     free list (memory cannot shrink; pages must not grow on
     remap), errno ENOMEM/EINVAL via sa_wasm_last_errno,
     MAP_FIXED loud MAP_FAILED, PROT_NONE committed zeroed. *)
  check_glue "mmap munmap reuse errno fixed"
    {|
@extern mmap(addr: ptr, len: u64, prot: i32, flags: i32, fd: i32, offset: u64) -> ptr
@extern munmap(addr: ptr, len: u64) -> i32
@extern sa_wasm_last_errno() -> i32
@main() -> i32:
L_ENTRY:
    p = call @mmap(0, 67108864, 0, 34, -1, 0)
    bad = slt p, 0
    br bad -> L_NO, L_W
L_W:
    store p+0, 99 as i64
    u = call @munmap(p, 67108864)
    q = call @mmap(0, 67108864, 3, 34, -1, 0)
    same = eq q, p
    z = load q+0 as i64
    huge = call @mmap(0, 8589934592, 3, 34, -1, 0)
    e1 = call @sa_wasm_last_errno()
    fixed = call @mmap(0, 4096, 3, 50, -1, 0)
    e2 = call @sa_wasm_last_errno()
    badu = call @munmap(0, 4096)
    sum = add same, u
    ok1 = eq z, 0
    ok2 = eq huge, -1
    ok3 = eq e1, 12
    ok4 = eq fixed, -1
    ok5 = eq e2, 22
    ok6 = eq badu, -1
    total = add sum, ok1
    total = add total, ok2
    total = add total, ok3
    total = add total, ok4
    total = add total, ok5
    total = add total, ok6
    ok = eq total, 7
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_host'],"
     ^ "{gcReserveMiB:128});"
     ^ "const rc=api.instance.exports.main();"
     ^ "console.log(rc+','+api.memoryPages())")
    "42,1025";
  (* Cluster 29: caps are performance-only.  >128 live slots
     (coalesce skip path), mutual recursion (SCC dedup must
     not merge distinct bodies), single-use chain; same
     result under default caps and tiny env caps =1. *)
  let caps_src =
    let buf = Buffer.create 8192 in
    Buffer.add_string buf
      "@even(n: i64) -> i64:\nL_ENTRY:\n    z = eq n, 0\n    br z -> L_Z, L_R\nL_Z:\n    return 100\nL_R:\n    m = sub n, 1\n    r = call @odd(m)\n    return r\n@odd(n: i64) -> i64:\nL_ENTRY:\n    z = eq n, 0\n    br z -> L_Z, L_R\nL_Z:\n    return 200\nL_R:\n    m = sub n, 1\n    r = call @even(m)\n    return r\n@leaf(a: i64) -> i64:\nL_ENTRY:\n    s = add a, 1\n    return s\n@main() -> i64:\nL_ENTRY:\n";
    for i = 0 to 199 do
      Buffer.add_string buf
        (Printf.sprintf "    v%d = add %d, 1\n" i i)
    done;
    Buffer.add_string buf "    acc = add v0, v1\n";
    for i = 2 to 199 do
      Buffer.add_string buf
        (Printf.sprintf "    acc = add acc, v%d\n" i)
    done;
    Buffer.add_string buf
      "    e = call @even(10)\n    o = call @odd(10)\n    l = call @leaf(acc)\n    t = add l, e\n    t = add t, o\n    return t\n";
    Buffer.contents buf in
  check_run "caps default >128 live mutual recursion" caps_src
    "console.log(e.main().toString())" "20401";
  Unix.putenv "SA_WASM_COALESCE_MAX_SLOTS" "1";
  Unix.putenv "SA_WASM_INLINE_MAX_BODY" "1";
  check_run "caps tiny env same semantics" caps_src
    "console.log(e.main().toString())" "20401";
  Unix.putenv "SA_WASM_COALESCE_MAX_SLOTS" "100000";
  Unix.putenv "SA_WASM_INLINE_MAX_BODY" "100000";
  check_run "caps huge env same semantics" caps_src
    "console.log(e.main().toString())" "20401";
  Unix.putenv "SA_WASM_COALESCE_MAX_SLOTS" "128";
  Unix.putenv "SA_WASM_INLINE_MAX_BODY" "256";

  (* Cluster 30 (lion 98333 seven, muse 98360): PROT_NONE
     protection NOT enforced (read/write succeed -- POSIX
     divergence, guard pages do not guard), partial munmap +
     split remainder + adjacent coalesce (incl. bridging),
     overlapping/double munmap EINVAL, zeroing at reuse not
     at munmap, errno preserved across successful calls
     (POSIX), mprotect no-op. *)
  check_glue "mmap partial split coalesce errno prot-none"
    {|
@extern mmap(addr: ptr, len: u64, prot: i32, flags: i32, fd: i32, offset: u64) -> ptr
@extern munmap(addr: ptr, len: u64) -> i32
@extern sa_wasm_last_errno() -> i32
@extern mprotect(&addr: ptr, len: u64, prot: i32) -> i32
@main() -> i32:
L_ENTRY:
    e0 = call @sa_wasm_last_errno()
    p = call @mmap(0, 2097152, 0, 34, -1, 0)
    store p+0, 11 as i64
    hi = add p, 1048576
    store hi+0, 22 as i64
    v1 = load p+0 as i64
    v2 = load hi+0 as i64
    u1 = call @munmap(hi, 1048576)
    q = call @mmap(0, 1048576, 3, 34, -1, 0)
    same1 = eq q, hi
    v3 = load p+0 as i64
    v4 = load q+0 as i64
    u2 = call @munmap(q, 1048576)
    u3 = call @munmap(p, 1048576)
    r = call @mmap(0, 2097152, 3, 34, -1, 0)
    same2 = eq r, p
    u4 = call @munmap(r, 2097152)
    a = call @mmap(0, 1048576, 3, 34, -1, 0)
    b = call @mmap(0, 524288, 3, 34, -1, 0)
    c = call @mmap(0, 524288, 3, 34, -1, 0)
    eb = add r, 1048576
    ec = add r, 1572864
    same3 = eq a, r
    same4 = eq b, eb
    same5 = eq c, ec
    u5 = call @munmap(a, 1048576)
    u6 = call @munmap(a, 1048576)
    e1 = call @sa_wasm_last_errno()
    d = call @mmap(0, 4096, 3, 34, -1, 0)
    same6 = eq d, a
    e2 = call @sa_wasm_last_errno()
    store d+16, 77 as i64
    u7 = call @munmap(d, 4096)
    e3 = call @sa_wasm_last_errno()
    stale = load d+16 as i64
    f = call @mmap(0, 4096, 3, 34, -1, 0)
    fresh = load f+16 as i64
    fo = ptr_add f, 0
    mp = call @mprotect(&fo, 4096, 0)
    store f+0, 55 as i64
    v5 = load f+0 as i64
    ok1 = eq e0, 0
    ok2 = eq v1, 11
    ok3 = eq v2, 22
    ok4 = eq u1, 0
    ok5 = eq same1, 1
    ok6 = eq v3, 11
    ok7 = eq v4, 0
    ok8 = eq same2, 1
    ok9 = eq same3, 1
    ok10 = eq same4, 1
    ok11 = eq same5, 1
    ok12 = eq u6, -1
    ok13 = eq e1, 22
    ok14 = eq same6, 1
    ok15 = eq e2, 22
    ok16 = eq e3, 22
    ok17 = eq stale, 77
    ok18 = eq fresh, 0
    ok19 = eq mp, 0
    ok20 = eq v5, 55
    sum = add ok1, ok2
    sum = add sum, ok3
    sum = add sum, ok4
    sum = add sum, ok5
    sum = add sum, ok6
    sum = add sum, ok7
    sum = add sum, ok8
    sum = add sum, ok9
    sum = add sum, ok10
    sum = add sum, ok11
    sum = add sum, ok12
    sum = add sum, ok13
    sum = add sum, ok14
    sum = add sum, ok15
    sum = add sum, ok16
    sum = add sum, ok17
    sum = add sum, ok18
    sum = add sum, ok19
    sum = add sum, ok20
    ok = eq sum, 20
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_host'],"
     ^ "{gcReserveMiB:128});"
     ^ "console.log(api.instance.exports.main()+','"
     ^ "+api.memoryPages())")
    "42,33";
  (* Cluster 30 (lion #5): absurd caps clamp, semantics same. *)
  Unix.putenv "SA_WASM_COALESCE_MAX_SLOTS" "100000000";
  Unix.putenv "SA_WASM_INLINE_MAX_BODY" "100000000";
  check_run "caps absurd env clamped same semantics" caps_src
    "console.log(e.main().toString())" "20401";
  Unix.putenv "SA_WASM_COALESCE_MAX_SLOTS" "128";
  Unix.putenv "SA_WASM_INLINE_MAX_BODY" "256";
  (* Cluster 30 (lion #6): real fetch failure rejects loud
     (connection refused, no seed, no fake success). *)
  check_glue "web http real fetch failure rejects"
    {|
@main() -> i32:
L_ENTRY:
    return 42
|}
    ("const api=await instantiateSaWasm(bytes,{},['cap_net'],"
     ^ "{webHost:true});"
     ^ "let e1='';try{await api.httpSendAsync("
     ^ "'http://127.0.0.1:18093/x')}catch(e){e1=String(e)}"
     ^ "let e2='';try{await api.prefetchHttp("
     ^ "'http://127.0.0.1:18093/x')}catch(e){e2=String(e)}"
     ^ "console.log(api.instance.exports.main()+','"
     ^ "+(e1.length>0)+','+(e2.length>0))")
    "42,true,true";
  (* Cluster 30 (lion #6): authorized flush write failure
     rejects loud and dirty state survives for a retry. *)
  check_glue "authorized flush write failure retry"
    auth_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const handle=mkFile('hello.txt','hello-web');"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authfail',indexedDB:idb});"
     ^ "await api.fsAuthorizeFile("
     ^ "{picker:async()=>[handle],path:'notes/hello.txt'});"
     ^ "api.instance.exports.write_v2();"
     ^ "const orig=handle.createWritable;"
     ^ "handle.createWritable=async()=>{"
     ^ "throw new Error('disk full')};"
     ^ "let err='';try{await api.fsFlushAuthorized()}"
     ^ "catch(e){err=e.message}"
     ^ "handle.createWritable=orig;"
     ^ "const retry=await api.fsFlushAuthorized();"
     ^ "console.log(err+','+retry.length+','+handle._get())")
    "disk full,1,hello-v2!";
  (* Cluster 30 (lion #7): slim (face-filtered) glue bytes
     for the cluster-29 web e2e shape, recorded in docs. *)
  let e2e_src = {|
@const P = utf8:"notes/hello.txt"
@const DATA = utf8:"hello-web"
@const URL = utf8:"http://example.test/x"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@extern sa_fs_read_file(&path: ptr, path_len: u64, max_bytes: u64) -> u64!
@extern sa_fs_read_buffer_len(buffer: u64) -> u64
@extern sa_fs_read_buffer_data(buffer: u64) -> &ptr
@extern sa_http_fetch_bytes(&url: ptr, url_len: u64, &buf: ptr, cap: u64, &out_len: ptr) -> u32
@extern mmap(addr: ptr, len: u64, prot: i32, flags: i32, fd: i32, offset: u64) -> ptr
@extern munmap(addr: ptr, len: u64) -> i32
@main() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&P, 15, &DATA, 9)
    h = call @sa_fs_read_file(&P, 15, 1024)
    v = ? h
    n = call @sa_fs_read_buffer_len(v)
    d = call @sa_fs_read_buffer_data(v)
    buf = stack_alloc 64
    lslot = stack_alloc 8
    store lslot+0, 0 as u64
    bo = ptr_add buf, 0
    lo = ptr_add lslot, 0
    fst = call @sa_http_fetch_bytes(&URL, 21, &bo, 64, &lo)
    p = call @mmap(0, 1048576, 3, 34, -1, 0)
    u = call @munmap(p, 1048576)
    sum = add st, fst
    sum = add sum, u
    ok = eq sum, 0
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|} in
  let e2e_glue = glue_of e2e_src in
  let e2e_chunk =
    match Emit_wasm.emit_authfs_chunk
            (Flattener.parse_string e2e_src) with
    | Some c -> c | None -> "" in
  report "glue slim e2e shape bytes recorded"
    (* cluster 31: 60497 -> 38932; cluster 32 authorized-fs
       lazy chunk takes the picker/IDB/flush segments out of
       the main glue (stub + dynamic import only); cluster
       53 sync fsStat/fsChmod + mode metadata in main glue
       (35347 recorded); cluster 54 sync fsWatch in main
       glue (38901 recorded); cluster 55 watch
       coalesce/fold + symlink core in main glue
       (47734 recorded, bound 49000) *)
    (String.length e2e_glue > 15000
     && String.length e2e_glue < 49000
     && glue_has e2e_glue "authOverlay"
     && glue_has e2e_glue "loadAuthFs"
     && glue_has e2e_glue "sa-authfs.mjs"
     && not (glue_has e2e_glue "showOpenFilePicker")
     && not (glue_has e2e_glue "idbOpen")
     && glue_has e2e_chunk "installAuthFs"
     && glue_has e2e_chunk "showOpenFilePicker"
     && glue_has e2e_chunk "ctx.fsFlushAuthorized"
     && String.length e2e_chunk > 10000
     && glue_has e2e_glue "ctx.httpSendAsync"
     && not (glue_has e2e_glue "wsConnect")
     && not (glue_has e2e_glue "ssePost")
     && not (glue_has e2e_glue "descriptorAlloc")
     && not (glue_has e2e_glue "openEntry"))
    (Printf.sprintf "e2e glue %d bytes" (String.length e2e_glue));
  (* Cluster 32: missing authorized-fs chunk fails loud
     (no silent simulated fallback) and stays retryable. *)
  check_glue "authorized-fs chunk load failure loud"
    auth_src
    (shim_js
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authchunk',"
     ^ "authFsModuleUrl:'./no-such-authfs.mjs'});"
     ^ "let e1='';try{await api.fsAuthorizeFile()}"
     ^ "catch(e){e1=e.message}"
     ^ "let e2='';try{await api.fsFlushAuthorized()}"
     ^ "catch(e){e2=e.message}"
     ^ "console.log((e1.includes('authorized-fs chunk'))+','"
     ^ "+(e2.includes('authorized-fs chunk')))")
    "true,true";
  (* Cluster 33 (lion): lazy-chunk load semantics probes.
     A counting probe chunk (top-level delay widens the
     in-flight window) proves concurrent first calls share
     exactly one import+install, and failures (import or
     install) are not cached: a later call retries for real
     and succeeds once the condition recovers. *)
  let probe_chunk =
    "globalThis.__imp=(globalThis.__imp||0)+1;"
    ^ "await new Promise(r=>setTimeout(r,60));"
    ^ "export function installAuthFs(env){"
    ^ "globalThis.__inst=(globalThis.__inst||0)+1;"
    ^ "const f=n=>async()=>n;"
    ^ "return{fsAuthorizeFile:f('A'),fsAuthorizeDirectory:f('D'),"
    ^ "fsFlushAuthorized:f('F'),fsRestoreAuthorized:f('R'),"
    ^ "fsRevokeAuthorized:f('V'),fsClearAuthorized:f('C')}}" in
  let write_probe =
    "fs.writeFileSync(new URL('./probe-authfs.mjs',"
    ^ "import.meta.url),\"" ^ probe_chunk ^ "\");" in
  check_glue "authorized-fs concurrent first load once"
    auth_src
    (shim_js ^ write_probe
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authconc',"
     ^ "authFsModuleUrl:'./probe-authfs.mjs'});"
     ^ "const rs=await Promise.all([api.fsAuthorizeFile(),"
     ^ "api.fsAuthorizeDirectory(),api.fsFlushAuthorized(),"
     ^ "api.fsRestoreAuthorized(),api.fsRevokeAuthorized(),"
     ^ "api.fsClearAuthorized()]);"
     ^ "const again=await api.fsFlushAuthorized();"
     ^ "console.log(rs.join(',')+','+again+','"
     ^ "+globalThis.__imp+','+globalThis.__inst)")
    "A,D,F,R,V,C,F,1,1";
  check_glue "authorized-fs import failure retry succeeds"
    auth_src
    (shim_js
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authretry',"
     ^ "authFsModuleUrl:'./probe-authfs.mjs'});"
     ^ "const settled=await Promise.allSettled("
     ^ "[api.fsAuthorizeFile(),api.fsFlushAuthorized()]);"
     ^ "const loud=settled.map(s=>s.status==='rejected'"
     ^ "&&s.reason.message.includes('authorized-fs chunk'));"
     ^ write_probe
     ^ "const ok=await api.fsAuthorizeFile();"
     ^ "console.log(loud.join(',')+','+ok+','"
     ^ "+globalThis.__imp+','+globalThis.__inst)")
    "true,true,A,1,1";
  check_glue "authorized-fs install failure retry succeeds"
    auth_src
    (shim_js
     ^ "fs.writeFileSync(new URL('./probe-authfs.mjs',"
     ^ "import.meta.url),\""
     ^ "globalThis.__imp=(globalThis.__imp||0)+1;"
     ^ "export function installAuthFs(env){"
     ^ "globalThis.__inst=(globalThis.__inst||0)+1;"
     ^ "if(globalThis.__inst===1)"
     ^ "throw new Error('install boom');"
     ^ "const f=n=>async()=>n;"
     ^ "return{fsAuthorizeFile:f('A'),"
     ^ "fsFlushAuthorized:f('F')}}\");"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authinst',"
     ^ "authFsModuleUrl:'./probe-authfs.mjs'});"
     ^ "let e1='';try{await api.fsAuthorizeFile()}"
     ^ "catch(e){e1=e.message}"
     ^ "const ok=await api.fsAuthorizeFile();"
     ^ "const cached=await api.fsFlushAuthorized();"
     ^ "console.log(e1+','+ok+','+cached+','"
     ^ "+globalThis.__imp+','+globalThis.__inst)")
    "install boom,A,F,1,2";
  (* Cluster 34 (muse 98592): opts getter throw is a
     retryable load failure; partial install side effects
     roll back so retry re-runs install idempotently. *)
  check_glue "authorized-fs opts getter throw retry succeeds"
    auth_src
    (shim_js ^ write_probe
     ^ "let gets=0;"
     ^ "const options={localStorage:shim,fsRoot:'authgetter',"
     ^ "get authFsModuleUrl(){gets++;"
     ^ "if(gets===1)throw new Error('getter boom');"
     ^ "return './probe-authfs.mjs'}};"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "options);"
     ^ "let e1='';try{await api.fsAuthorizeFile()}"
     ^ "catch(e){e1=e.message}"
     ^ "const ok=await api.fsAuthorizeFile();"
     ^ "const cached=await api.fsFlushAuthorized();"
     ^ "console.log(e1+','+ok+','+cached+','+gets+','"
     ^ "+globalThis.__imp+','+globalThis.__inst)")
    "getter boom,A,F,2,1,1";
  check_glue "authorized-fs partial install rollback idempotent"
    auth_src
    (shim_js
     ^ "fs.writeFileSync(new URL('./probe-authfs.mjs',"
     ^ "import.meta.url),\""
     ^ "globalThis.__imp=(globalThis.__imp||0)+1;"
     ^ "export function installAuthFs(env){"
     ^ "globalThis.__inst=(globalThis.__inst||0)+1;"
     ^ "env.ctx.fsAuthorizeFile=async()=>'PARTIAL';"
     ^ "env.ctx.fsOpfsLoad=async()=>'PARTIAL';"
     ^ "if(globalThis.__inst===1)"
     ^ "throw new Error('partial boom');"
     ^ "const f=n=>async()=>n;"
     ^ "env.ctx.fsAuthorizeFile=f('A');"
     ^ "env.ctx.fsFlushAuthorized=f('F');"
     ^ "return env.ctx}\");"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authpartial',"
     ^ "authFsModuleUrl:'./probe-authfs.mjs'});"
     ^ "let e1='';try{await api.fsAuthorizeFile()}"
     ^ "catch(e){e1=e.message}"
     ^ "const ok=await api.fsAuthorizeFile();"
     ^ "const again=await api.fsFlushAuthorized();"
     ^ "console.log(e1+','+ok+','+again+','"
     ^ "+globalThis.__imp+','+globalThis.__inst)")
    "partial boom,A,F,1,2";
  (* Cluster 34: OPFS large-file layer.  Fake OPFS root
     injected (Node has no navigator.storage); Chrome probe
     uses the real OPFS.  Preload into memory overlay
     (localStorage stays empty), dirty flush writeback,
     created-file flush, estimate, loud unavailable /
     not-loaded / over-cap. *)
  check_glue "opfs load read flush writeback estimate"
    webfs_src
    (shim_js ^ fake_handle_js
     ^ "const hello=mkFile('hello.txt','hello-XXX');"
     ^ "const notes=mkDir('notes',[['hello.txt',hello]]);"
     ^ "const root=mkDir('',[['notes',notes]]);"
     ^ "const sm={getDirectory:async()=>root,"
     ^ "estimate:async()=>({usage:123,quota:456789}),"
     ^ "persisted:async()=>false,"
     ^ "persist:async()=>true};"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'opfs1'});"
     ^ "let e0='';try{await api.fsOpfsFlush()}"
     ^ "catch(e){e0=e.message}"
     ^ "const info=await api.fsOpfsLoad({storageManager:sm});"
     ^ "const r=api.instance.exports.read_it();"
     ^ "const w=api.instance.exports.write_it();"
     ^ "const clean=await api.fsOpfsFlush();"
     ^ "const est=await api.fsStorageEstimate("
     ^ "{storageManager:sm,persist:true});"
     ^ "console.log(e0.includes('no OPFS loaded')+','"
     ^ "+info.files.length+','+info.totalBytes+','+r+','+w"
     ^ "+','+clean.length+','+clean.skippedClean.length"
     ^ "+','+hello._get()+','+store.size"
     ^ "+','+est.usage+','+est.quota+','+est.persisted)")
    "true,1,9,42,0,1,0,hello-web,0,123,456789,true";
  check_glue "opfs created flush and loud caps"
    webfs_src
    (shim_js ^ fake_handle_js
     ^ "const root=mkDir('',[]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'opfs2'});"
     ^ "let e1='';try{await api.fsOpfsLoad()}"
     ^ "catch(e){e1=e.message}"
     ^ "const info=await api.fsOpfsLoad({opfsRoot:root});"
     ^ "const w=api.instance.exports.write_it();"
     ^ "const flushed=await api.fsOpfsFlush();"
     ^ "const made=root._map.get('notes')._map.get('hello.txt');"
     ^ "const big=mkDir('',[['big.bin',mkFile('big.bin','0123456789')]]);"
     ^ "let e2='';try{await api.fsOpfsLoad("
     ^ "{opfsRoot:big,maxFileBytes:4})}"
     ^ "catch(e){e2=e.message}"
     ^ "let e3='';try{await api.fsOpfsLoad("
     ^ "{opfsRoot:big,maxTotalBytes:4})}"
     ^ "catch(e){e3=e.message}"
     ^ "console.log(e1.includes('OPFS unavailable')+','"
     ^ "+info.files.length+','+w+','+flushed.length"
     ^ "+','+flushed.created.join('|')+','+made._get()"
     ^ "+','+(e2==='')+','+e3.includes('over cap')"
     ^ "+','+store.size)")
    (* maxFileBytes skip is listed not fatal (e2 load
       succeeds, file skipped); total cap rejects loud *)
    "true,0,0,1,notes/hello.txt,hello-web,true,true,0";
  (* Cluster 35: web auto-flush on pagehide/hidden.
     Fake EventTarget/document injected; OPFS dirty data
     flushes on pagehide, visible does not trigger,
     uninstall stops it, errors reach onError loud. *)
  check_glue "auto-flush pagehide opfs writeback"
    webfs_src
    (shim_js ^ fake_handle_js
     ^ "const hello=mkFile('hello.txt','hello-XXX');"
     ^ "const notes=mkDir('notes',[['hello.txt',hello]]);"
     ^ "const root=mkDir('',[['notes',notes]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'autoflush1'});"
     ^ "await api.fsOpfsLoad({opfsRoot:root});"
     ^ "const tgt=new EventTarget();"
     ^ "const doc=new EventTarget();"
     ^ "doc.visibilityState='visible';"
     ^ "const errs=[];"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:tgt,document:doc,"
     ^ "onError:(e)=>errs.push(e.message)});"
     ^ "const w=api.instance.exports.write_it();"
     ^ "doc.dispatchEvent(new Event('visibilitychange'));"
     ^ "await new Promise((r)=>setTimeout(r,20));"
     ^ "const before=hello._get();"
     ^ "tgt.dispatchEvent(new Event('pagehide'));"
     ^ "await new Promise((r)=>setTimeout(r,50));"
     ^ "const after=hello._get();"
     ^ "const st=af.stats();"
     ^ "af.uninstall();"
     ^ "tgt.dispatchEvent(new Event('pagehide'));"
     ^ "await new Promise((r)=>setTimeout(r,20));"
     ^ "console.log(w+','+before+','+after+','"
     ^ "+st.triggers+','+st.flushes+','+st.errors+','"
     ^ "+errs.length+','+af.stats().triggers)")
    "0,hello-XXX,hello-web,1,1,0,0,1";
  check_glue "auto-flush error onError and flushNow loud"
    auth_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const handle=mkFile('hello.txt','hello-web');"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'autoflush2',indexedDB:idb});"
     ^ "await api.fsAuthorizeFile("
     ^ "{picker:async()=>[handle],path:'notes/hello.txt'});"
     ^ "api.instance.exports.write_v2();"
     ^ "const orig=handle.createWritable;"
     ^ "handle.createWritable=async()=>{"
     ^ "throw new Error('disk full')};"
     ^ "const tgt=new EventTarget();"
     ^ "const errs=[];"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:tgt,document:null,"
     ^ "onError:(e)=>errs.push(e.message)});"
     ^ "tgt.dispatchEvent(new Event('pagehide'));"
     ^ "await new Promise((r)=>setTimeout(r,50));"
     ^ "let loud='';try{await af.flushNow()}"
     ^ "catch(e){loud=e.message}"
     ^ "handle.createWritable=orig;"
     ^ "await af.flushNow();"
     ^ "console.log(errs.length+','"
     ^ "+errs[0].includes('disk full')+','"
     ^ "+loud.includes('disk full')+','+handle._get()+','"
     ^ "+af.stats().errors)")
    "1,true,true,hello-v2!,2";
  (* Cluster 36: periodic auto-flush + dirty summary +
     beforeunload guard.  Injected fake timer ticks flush
     OPFS dirty data without any page event; dirty()
     reports the path before and clean after; the guard
     preventDefaults only while dirty; bad intervalMs
     rejects loud; uninstall clears the timer. *)
  check_glue "auto-flush interval dirty guard"
    webfs_src
    (shim_js ^ fake_handle_js
     ^ "const hello=mkFile('hello.txt','hello-XXX');"
     ^ "const notes=mkDir('notes',[['hello.txt',hello]]);"
     ^ "const root=mkDir('',[['notes',notes]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'autoflush3'});"
     ^ "await api.fsOpfsLoad({opfsRoot:root});"
     ^ "const tgt=new EventTarget();"
     ^ "let tick=null;let cleared=0;"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:tgt,document:null,intervalMs:1000,"
     ^ "warnOnUnload:true,"
     ^ "setInterval:(f,ms)=>{tick=f;return 7},"
     ^ "clearInterval:(id)=>{if(id===7)cleared++}});"
     ^ "const clean0=af.dirty().total;"
     ^ "api.instance.exports.write_it();"
     ^ "const d=af.dirty();"
     ^ "let prevented=0;"
     ^ "const ev=new Event('beforeunload');"
     ^ "ev.preventDefault=()=>{prevented++};"
     ^ "tgt.dispatchEvent(ev);"
     ^ "tick();"
     ^ "await new Promise((r)=>setTimeout(r,50));"
     ^ "const after=hello._get();"
     ^ "const clean1=af.dirty().total;"
     ^ "let prevented2=0;"
     ^ "const ev2=new Event('beforeunload');"
     ^ "ev2.preventDefault=()=>{prevented2++};"
     ^ "tgt.dispatchEvent(ev2);"
     ^ "let bad='';try{await api.fsInstallAutoFlush("
     ^ "{target:tgt,document:null,intervalMs:0})}"
     ^ "catch(e){bad=e.message}"
     ^ "af.uninstall();"
     ^ "console.log(clean0+','+d.total+','"
     ^ "+d.opfs.dirty.join('|')+','+prevented+','+after+','"
     ^ "+clean1+','+prevented2+','"
     ^ "+bad.includes('intervalMs')+','+cleared+','"
     ^ "+af.stats().intervalTicks)")
    "0,1,notes/hello.txt,1,hello-web,0,0,true,1,1";
  check_glue "auto-flush dirty authorized created"
    auth_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const handle=mkFile('hello.txt','hello-web');"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'autoflush4',indexedDB:idb});"
     ^ "await api.fsAuthorizeFile("
     ^ "{picker:async()=>[handle],path:'notes/hello.txt'});"
     ^ "const tgt=new EventTarget();"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:tgt,document:null});"
     ^ "const clean0=af.dirty().total;"
     ^ "api.instance.exports.write_v2();"
     ^ "const d=af.dirty();"
     ^ "await af.flushNow();"
     ^ "console.log(clean0+','+d.total+','"
     ^ "+d.authorized.dirty.join('|')+','"
     ^ "+d.opfs.dirty.length+','+af.dirty().total+','"
     ^ "+handle._get())")
    "0,1,notes/hello.txt,0,0,hello-v2!";
  (* Cluster 37: external-change check + reload.  Dirty +
     external is a conflict: check reports it without
     mutation, reload refuses (local kept) until explicit
     discardDirty; clean + external reloads freely. *)
  check_glue "external check conflict reload discard"
    auth_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const handle=mkFile('hello.txt','hello-web');"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'ext1',indexedDB:idb});"
     ^ "await api.fsAuthorizeFile("
     ^ "{picker:async()=>[handle],path:'notes/hello.txt'});"
     ^ "api.instance.exports.write_v2();"
     ^ "handle._setData('external!!');"
     ^ "const chk=await api.fsCheckExternal();"
     ^ "const c=chk.conflicts[0]||{};"
     ^ "const ref=await api.fsReloadExternal();"
     ^ "const extAfterRefuse=handle._get();"
     ^ "const chk2=await api.fsCheckExternal();"
     ^ "const dis=await api.fsReloadExternal("
     ^ "{discardDirty:true});"
     ^ "const chk3=await api.fsCheckExternal();"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "handle._setData('hello-web');"
     ^ "const chk4=await api.fsCheckExternal();"
     ^ "const free=await api.fsReloadExternal();"
     ^ "console.log(chk.checked+','+chk.conflicts.length"
     ^ "+','+c.path+','+c.reason+','+c.baseSize"
     ^ "+','+c.localSize+','+c.externalSize"
     ^ "+','+ref.refused.length+','+ref.refused[0].reason"
     ^ "+','+ref.reloaded.length+','+extAfterRefuse"
     ^ "+','+chk2.conflicts.length"
     ^ "+','+dis.reloaded.length+','+dis.reloaded[0].size"
     ^ "+','+dis.reloaded[0].discardedDirty"
     ^ "+','+chk3.conflicts.length+','+chk3.dirty.length"
     ^ "+','+fl.skippedClean.length"
     ^ "+','+chk4.externalChanges.length"
     ^ "+','+free.reloaded.length"
     ^ "+','+free.reloaded[0].discardedDirty"
     ^ "+','+api.instance.exports.read_it())")
    "1,1,notes/hello.txt,external-modified,9,9,10,1,dirty-local,0,external!!,1,1,10,true,0,0,1,1,1,false,42";
  check_glue "external opfs reload missing overcap"
    webfs_src
    (shim_js ^ fake_handle_js
     ^ "const hello=mkFile('hello.txt','hello-XXX');"
     ^ "const notes=mkDir('notes',[['hello.txt',hello]]);"
     ^ "const root=mkDir('',[['notes',notes]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'ext2'});"
     ^ "let e0='';try{await api.fsCheckExternal()}"
     ^ "catch(e){e0=e.message}"
     ^ "await api.fsOpfsLoad({opfsRoot:root});"
     ^ "hello._setData('hello-web');"
     ^ "const chk=await api.fsCheckExternal({opfsOnly:true});"
     ^ "const rel=await api.fsReloadExternal({opfsOnly:true});"
     ^ "const r1=api.instance.exports.read_it();"
     ^ "const origGet=hello.getFile;"
     ^ "hello.getFile=async()=>{throw new Error('gone')};"
     ^ "const chk2=await api.fsCheckExternal({opfsOnly:true});"
     ^ "const rel2=await api.fsReloadExternal("
     ^ "{opfsOnly:true,discardDirty:true});"
     ^ "const r2=api.instance.exports.read_it();"
     ^ "hello.getFile=origGet;"
     ^ "hello._setData('0123456789ABCDEF');"
     ^ "let e1='';try{await api.fsReloadExternal("
     ^ "{opfsOnly:true,maxFileBytes:4})}"
     ^ "catch(e){e1=e.message}"
     ^ "console.log(e0.includes('no authorized handles')"
     ^ "+','+chk.externalChanges.length"
     ^ "+','+chk.conflicts.length+','+rel.reloaded.length"
     ^ "+','+r1+','+chk2.missing.length"
     ^ "+','+chk2.missing[0].reason"
     ^ "+','+rel2.missing.join('|')"
     ^ "+','+rel2.reloaded.length+','+r2"
     ^ "+','+e1.includes('nothing reloaded')"
     ^ "+','+api.instance.exports.read_it()+','+store.size)")
    "true,1,0,1,42,1,missing-external,notes/hello.txt,0,42,true,42,0";
  (* Cluster 38: directory create/delete propagation
     through the parent handle.  mkdir/mkdir_p dirs flush
     shallow-first before created files; rmdir of a
     preloaded dir is a pending delete until confirmDeletes
     (deepest-first non-recursive removeEntry); a dir
     created+removed before flush drops silently. *)
  let dir_src = {|
@const ND = utf8:"new/deep"
@const NF = utf8:"new/deep/f.txt"
@const DEEP = utf8:"deep"
@const OLD = utf8:"old"
@const TMP = utf8:"tmp"
@const MADE = utf8:"made"
@const GONE = utf8:"gone"
@const MX = utf8:"made/x.txt"
@const X = utf8:"x"
@extern sa_fs_mkdir_p(&path: ptr, path_len: u64) -> i32
@extern sa_fs_remove_dir(&path: ptr, path_len: u64) -> i32
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@do_auth() -> i32:
L_ENTRY:
    a = call @sa_fs_mkdir_p(&ND, 8)
    b = call @sa_fs_write_file(&NF, 14, &DEEP, 4)
    c = call @sa_fs_remove_dir(&OLD, 3)
    d = call @sa_fs_mkdir_p(&TMP, 3)
    e = call @sa_fs_remove_dir(&TMP, 3)
    s1 = add a, b
    s2 = add s1, c
    s3 = add s2, d
    s4 = add s3, e
    return s4
@do_opfs() -> i32:
L_ENTRY:
    a = call @sa_fs_mkdir_p(&MADE, 4)
    b = call @sa_fs_write_file(&MX, 10, &X, 1)
    c = call @sa_fs_remove_dir(&GONE, 4)
    s1 = add a, b
    s2 = add s1, c
    return s2
|} in
  check_glue "authorized mkdir rmdir parent flush"
    dir_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',"
     ^ "[['old',mkDir('old',[])],"
     ^ "['keep.txt',mkFile('keep.txt','k')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'authdir',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "const st=api.instance.exports.do_auth();"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:new EventTarget(),document:null});"
     ^ "const d=af.dirty();"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "const deep=dir._map.get('new')._map.get('deep');"
     ^ "const oldAfterFl=dir._map.has('old');"
     ^ "const tmpAfterFl=dir._map.has('tmp');"
     ^ "const conf=await api.fsFlushAuthorized("
     ^ "{confirmDeletes:true});"
     ^ "const again=await api.fsFlushAuthorized();"
     ^ "console.log(st+','+d.total+','"
     ^ "+d.authorized.createdDirs.join('|')+','"
     ^ "+d.authorized.pendingDeleteDirs.join('|')+','"
     ^ "+fl.createdDirs.join('|')+','+fl.created.join('|')+','"
     ^ "+deep._map.get('f.txt')._get()+','"
     ^ "+fl.pendingDeletes.join('|')+','"
     ^ "+fl.pendingDeleteDirs.join('|')+','"
     ^ "+oldAfterFl+','+tmpAfterFl+','"
     ^ "+conf.deleted.join('|')+','+conf.deletedDirs.join('|')+','"
     ^ "+dir._map.has('old')+','+again.createdDirs.length+','"
     ^ "+af.dirty().total+','+store.size)")
    "0,4,new|new/deep,old,new|new/deep,new/deep/f.txt,deep,old,old,true,false,old,old,false,0,0,0";
  check_glue "opfs mkdir rmdir parent flush"
    dir_src
    (shim_js ^ fake_handle_js
     ^ "const root=mkDir('',[['gone',mkDir('gone',[])],"
     ^ "['keep.txt',mkFile('keep.txt','k')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'opfsdir'});"
     ^ "await api.fsOpfsLoad({opfsRoot:root});"
     ^ "const st=api.instance.exports.do_opfs();"
     ^ "const fl=await api.fsOpfsFlush();"
     ^ "const goneAfterFl=root._map.has('gone');"
     ^ "const conf=await api.fsOpfsFlush("
     ^ "{confirmDeletes:true});"
     ^ "console.log(st+','+fl.createdDirs.join('|')+','"
     ^ "+fl.created.join('|')+','"
     ^ "+root._map.get('made')._map.get('x.txt')._get()+','"
     ^ "+fl.pendingDeleteDirs.join('|')+','"
     ^ "+goneAfterFl+','"
     ^ "+conf.deletedDirs.join('|')+','"
     ^ "+root._map.has('gone')+','+store.size)")
    "0,made,made/x.txt,x,gone,true,gone,false,0";
  (* Cluster 39: externally added files/dirs under an
     authorized/OPFS root are discovered by check/reload,
     and flushing a locally-created file onto an external
     same-path addition conflicts loud (nothing written)
     instead of silently overwriting it; force overwrites
     a file collision, reload loads clean additions and
     refuses collisions until discardDirty. *)
  let added_src = {|
@const PK = utf8:"keep.txt"
@const K2 = utf8:"keep2"
@const PC = utf8:"collide.txt"
@const LOC = utf8:"local"
@const PF = utf8:"fresh.txt"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@extern sa_fs_read_file(&path: ptr, path_len: u64, max_bytes: u64) -> u64!
@extern sa_fs_read_buffer_len(buffer: u64) -> u64
@extern sa_fs_read_buffer_data(buffer: u64) -> &ptr
@write_keep2() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&PK, 8, &K2, 5)
    return st
@write_collide() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&PC, 11, &LOC, 5)
    return st
@read_fresh() -> i32:
L_ENTRY:
    h = call @sa_fs_read_file(&PF, 9, 1024)
    v = ? h
    n = call @sa_fs_read_buffer_len(v)
    ok1 = eq n, 5
    d = call @sa_fs_read_buffer_data(v)
    b0 = load d+0 as u8
    w0 = zext b0 as u64
    ok2 = eq w0, 102
    sum = add ok1, ok2
    ok = eq sum, 2
    br ok -> L_YES, L_NO
L_YES:
    return 42
L_NO:
    return 0
|} in
  check_glue "authorized external-added discover collide flush"
    added_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const keep=mkFile('keep.txt','keep');"
     ^ "const dir=mkDir('proj',[['keep.txt',keep]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'added1',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.write_collide();"
     ^ "api.instance.exports.write_keep2();"
     ^ "dir._map.set('collide.txt',"
     ^ "mkFile('collide.txt','external-long'));"
     ^ "dir._map.set('fresh.txt',mkFile('fresh.txt','fresh'));"
     ^ "dir._map.set('freshdir',mkDir('freshdir',[]));"
     ^ "dir._map.set('.git',mkDir('.git',"
     ^ "[['secret',mkFile('secret','s')]]));"
     ^ "const chk=await api.fsCheckExternal();"
     ^ "const rel=await api.fsReloadExternal();"
     ^ "const rf=api.instance.exports.read_fresh();"
     ^ "let fe='';try{await api.fsFlushAuthorized()}"
     ^ "catch(e){fe=e.message}"
     ^ "const keepAfter=keep._get();"
     ^ "const colAfter=dir._map.get('collide.txt')._get();"
     ^ "const fl=await api.fsFlushAuthorized({force:true});"
     ^ "const chk2=await api.fsCheckExternal();"
     ^ "console.log(chk.checked+','"
     ^ "+chk.addedExternal.map(a=>a.path).join('|')+','"
     ^ "+chk.addedExternalDirs.join('|')+','"
     ^ "+chk.conflicts.length+','+chk.conflicts[0].path+','"
     ^ "+chk.conflicts[0].reason+','"
     ^ "+chk.conflicts[0].externalSize+','"
     ^ "+rel.reloaded.map(r=>r.path).join('|')+','"
     ^ "+rel.reloaded[0].added+','"
     ^ "+rel.refused.map(r=>r.path).join('|')+','"
     ^ "+rel.addedDirs.join('|')+','+rf+','"
     ^ "+fe.includes('external-added')+','+keepAfter+','"
     ^ "+colAfter+','+fl.created.join('|')+','"
     ^ "+keep._get()+','+dir._map.get('collide.txt')._get()+','"
     ^ "+dir._map.get('fresh.txt')._get()+','"
     ^ "+chk2.addedExternal.length+','+store.size)")
    "1,collide.txt|fresh.txt,freshdir,1,collide.txt,external-added,13,fresh.txt,true,collide.txt,freshdir,42,true,keep,external-long,collide.txt,keep2,local,fresh,0,0";
  check_glue "opfs external-added scan bound discard"
    added_src
    (shim_js ^ fake_handle_js
     ^ "const keep=mkFile('keep.txt','keep');"
     ^ "const root=mkDir('',[['keep.txt',keep]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'added2'});"
     ^ "await api.fsOpfsLoad({opfsRoot:root});"
     ^ "api.instance.exports.write_collide();"
     ^ "root._map.set('collide.txt',"
     ^ "mkFile('collide.txt','external-long'));"
     ^ "root._map.set('fresh.txt',mkFile('fresh.txt','fresh'));"
     ^ "let be='';try{await api.fsCheckExternal("
     ^ "{opfsOnly:true,maxScanEntries:1})}"
     ^ "catch(e){be=e.message}"
     ^ "const chk=await api.fsCheckExternal({opfsOnly:true});"
     ^ "const rel=await api.fsReloadExternal({opfsOnly:true});"
     ^ "let fe='';try{await api.fsOpfsFlush()}"
     ^ "catch(e){fe=e.message}"
     ^ "const colAfter=root._map.get('collide.txt')._get();"
     ^ "const dis=await api.fsReloadExternal("
     ^ "{opfsOnly:true,discardDirty:true});"
     ^ "const fl=await api.fsOpfsFlush();"
     ^ "console.log(be.includes('maxScanEntries')+','"
     ^ "+chk.addedExternal.map(a=>a.path).join('|')+','"
     ^ "+chk.conflicts.length+','"
     ^ "+rel.reloaded.map(r=>r.path).join('|')+','"
     ^ "+rel.refused.length+','"
     ^ "+api.instance.exports.read_fresh()+','"
     ^ "+fe.includes('external-added')+','+colAfter+','"
     ^ "+dis.reloaded.map(r=>r.path).join('|')+','"
     ^ "+dis.reloaded[0].discardedDirty+','"
     ^ "+fl.skippedClean.length+','"
     ^ "+root._map.get('collide.txt')._get()+','+store.size)")
    "true,collide.txt|fresh.txt,1,fresh.txt,1,42,true,external-long,collide.txt,true,3,external-long,0";
  (* Cluster 40 (lion 98792 four points): folded
     (case/Unicode-normalization) collisions, refused
     parent refuses children, excluded entries do not
     eat the scan bound, TOCTOU recheck + post-create
     size check, tombstone resurrection marking, and
     reload-added dirs locked into the base-dir set. *)
  let lion40_src = {|
@const PC = utf8:"Collide.txt"
@const LOC = utf8:"local"
@const BOX = utf8:"box"
@const PK = utf8:"keep.txt"
@const BACK = utf8:"back"
@const OLD = utf8:"old"
@const FRESH = utf8:"freshdir"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@extern sa_fs_remove_file(&path: ptr, path_len: u64) -> i32
@extern sa_fs_mkdir_p(&path: ptr, path_len: u64) -> i32
@extern sa_fs_remove_dir(&path: ptr, path_len: u64) -> i32
@write_collide() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&PC, 11, &LOC, 5)
    return st
@mkdir_box() -> i32:
L_ENTRY:
    a = call @sa_fs_mkdir_p(&BOX, 3)
    b = call @sa_fs_remove_dir(&BOX, 3)
    s1 = add a, b
    return s1
@remove_old() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_dir(&OLD, 3)
    return st
@resurrect() -> i32:
L_ENTRY:
    a = call @sa_fs_remove_file(&PK, 8)
    b = call @sa_fs_write_file(&PK, 8, &BACK, 4)
    c = call @sa_fs_remove_dir(&OLD, 3)
    d = call @sa_fs_mkdir_p(&OLD, 3)
    s1 = add a, b
    s2 = add s1, c
    s3 = add s2, d
    return s3
@resurrect_clean() -> i32:
L_ENTRY:
    a = call @sa_fs_remove_file(&PK, 8)
    b = call @sa_fs_write_file(&PK, 8, &BACK, 4)
    s1 = add a, b
    return s1
@remove_fresh() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_dir(&FRESH, 8)
    return st
|} in
  check_glue "lion40 folded parent-refused excluded-scan"
    lion40_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion40a',indexedDB:idb,"
     ^ "webFsFiles:{'cafe\\u0301.txt':'sim'}});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.write_collide();"
     ^ "api.instance.exports.mkdir_box();"
     ^ "dir._map.set('collide.txt',"
     ^ "mkFile('collide.txt','external-long'));"
     ^ "dir._map.set('caf\\u00e9.txt',"
     ^ "mkFile('caf\\u00e9.txt','nfc'));"
     ^ "dir._map.set('box',mkDir('box',"
     ^ "[['inner.txt',mkFile('inner.txt','inner')]]));"
     ^ "const git=mkDir('.git',[]);"
     ^ "for(let i=0;i<50;i++)git._map.set('f'+i,mkFile('f'+i,'s'));"
     ^ "dir._map.set('.git',git);"
     ^ "dir._map.set('node_modules',mkDir('node_modules',"
     ^ "[['x',mkFile('x','x')]]));"
     ^ "const chk=await api.fsCheckExternal("
     ^ "{maxScanEntries:5});"
     ^ "const rel=await api.fsReloadExternal();"
     ^ "const dis=await api.fsReloadExternal("
     ^ "{discardDirty:true});"
     ^ "let fe='';try{await api.fsFlushAuthorized({force:true})}"
     ^ "catch(e){fe=e.message}"
     ^ "console.log(chk.scanned+','"
     ^ "+chk.addedExternal.map(a=>a.path).join('|')+','"
     ^ "+chk.addedExternalDirs.join('|')+','"
     ^ "+chk.conflicts.length+','"
     ^ "+chk.conflicts.map(c=>c.reason).join('|')+','"
     ^ "+chk.conflicts[1].foldedWith.length+','"
     ^ "+chk.conflicts[2].foldedWith+','"
     ^ "+rel.reloaded.length+','"
     ^ "+rel.refused.map(r=>r.path).join('|')+','"
     ^ "+rel.refused.map(r=>r.reason).join('|')+','"
     ^ "+dis.reloaded.map(r=>r.path).join('|')+','"
     ^ "+dis.addedDirs.join('|')+','"
     ^ "+dis.refused.map(r=>r.path).join('|')+','"
     ^ "+fe.includes('external-added-folded')+','"
     ^ "+dir._map.get('collide.txt')._get()+','"
     ^ "+dir._map.has('Collide.txt')+','"
     ^ "+dir._map.get('box')._map.get('inner.txt')._get())")
    "5,box/inner.txt|caf\195\169.txt|collide.txt,box,3,external-added|external-added-folded|external-added-folded,9,Collide.txt,0,box|box/inner.txt|caf\195\169.txt|collide.txt,external-added-collides-local|external-added-parent-refused|external-added-folded|external-added-folded,box/inner.txt,box,caf\195\169.txt|collide.txt,true,external-long,false,inner";
  check_glue "lion40 toctou recheck post-create size"
    lion40_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion40b',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.write_collide();"
     ^ "const ogd=dir.getDirectoryHandle.bind(dir);"
     ^ "let inserted=false;"
     ^ "dir.getDirectoryHandle=async(n,o)=>{"
     ^ "try{return await ogd(n,o)}catch(e){"
     ^ "if(n==='Collide.txt'&&!inserted){inserted=true;"
     ^ "dir._map.set('Collide.txt',"
     ^ "mkFile('Collide.txt','raced'))}throw e}};"
     ^ "let e1='';try{await api.fsFlushAuthorized()}"
     ^ "catch(e){e1=e.message+'|'+e.conflicts[0].reason}"
     ^ "const raced=dir._map.get('Collide.txt')._get();"
     ^ "const idb2=mkIdb();"
     ^ "const dir2=mkDir('proj2',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api2=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion40c',indexedDB:idb2});"
     ^ "await api2.fsAuthorizeDirectory({picker:async()=>dir2});"
     ^ "api2.instance.exports.write_collide();"
     ^ "const ogf=dir2.getFileHandle.bind(dir2);"
     ^ "dir2.getFileHandle=async(n,o)=>{"
     ^ "if(n==='Collide.txt'&&o&&o.create"
     ^ "&&!dir2._map.has(n))"
     ^ "dir2._map.set(n,mkFile(n,'raced-two'));"
     ^ "return ogf(n,o)};"
     ^ "let e2='';try{await api2.fsFlushAuthorized()}"
     ^ "catch(e){e2=e.message.includes('appeared during flush')"
     ^ "+'|'+e.conflicts[0].externalSize}"
     ^ "const raced2=dir2._map.get('Collide.txt')._get();"
     ^ "const fl2=await api2.fsFlushAuthorized({force:true});"
     ^ "console.log(e1.includes('appeared during flush')+','"
     ^ "+e1.split('|')[1]+','+raced+','+e2+','+raced2+','"
     ^ "+fl2.created.join('|')+','"
     ^ "+dir2._map.get('Collide.txt')._get())")
    "true,external-added,raced,true|9,raced-two,Collide.txt,local";
  check_glue "lion40 resurrected tombstone marking"
    lion40_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const keep=mkFile('keep.txt','keep');"
     ^ "const dir=mkDir('proj',[['keep.txt',keep],"
     ^ "['old',mkDir('old',[])]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion40d',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "const st=api.instance.exports.resurrect();"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:new EventTarget(),document:null});"
     ^ "const d=af.dirty();"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "const d2=af.dirty();"
     ^ "api.instance.exports.resurrect_clean();"
     ^ "const fl2=await api.fsFlushAuthorized();"
     ^ "console.log(st+','+d.total+','"
     ^ "+d.authorized.resurrected.join('|')+','"
     ^ "+d.authorized.pendingDeletes.length+','"
     ^ "+d.authorized.pendingDeleteDirs.length+','"
     ^ "+fl[0].path+','+fl[0].resurrected+','"
     ^ "+fl.resurrected.join('|')+','"
     ^ "+fl.pendingDeletes.length+','+keep._get()+','"
     ^ "+dir._map.has('old')+','+d2.total+','"
     ^ "+d2.authorized.resurrected.length+','"
     ^ "+fl2.skippedClean.join('|')+','"
     ^ "+fl2.resurrected.join('|')+','+store.size)")
    "0,1,keep.txt|old,0,0,keep.txt,true,keep.txt|old,0,back,true,0,0,keep.txt,keep.txt,0";
  check_glue "lion40 reload dir baseDirs lock"
    lion40_src
    (shim_js ^ fake_handle_js
     ^ "const root=mkDir('',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')],"
     ^ "['old',mkDir('old',[])]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion40e'});"
     ^ "await api.fsOpfsLoad({opfsRoot:root});"
     ^ "api.instance.exports.remove_old();"
     ^ "root._map.get('old')._map.set('new.txt',"
     ^ "mkFile('new.txt','new'));"
     ^ "root._map.set('freshdir',mkDir('freshdir',[]));"
     ^ "const rel=await api.fsReloadExternal("
     ^ "{opfsOnly:true,discardDirty:true});"
     ^ "const st=api.instance.exports.remove_fresh();"
     ^ "const fl=await api.fsOpfsFlush();"
     ^ "const afterFl=root._map.has('freshdir');"
     ^ "const conf=await api.fsOpfsFlush("
     ^ "{confirmDeletes:true});"
     ^ "console.log(rel.addedDirs.join('|')+','"
     ^ "+rel.refused.map(r=>r.path+':'+r.reason).join('|')+','"
     ^ "+st+','"
     ^ "+fl.pendingDeleteDirs.join('|')+','"
     ^ "+afterFl+','"
     ^ "+conf.deletedDirs.join('|')+','"
     ^ "+root._map.has('freshdir')+','+store.size)")
    "freshdir,old/new.txt:external-added-parent-deleted,0,freshdir|old,true,freshdir|old,false,0";
  (* Cluster 41 (lion 98834 follow-up probes): abort
     partial-flush state + retry convergence, exclusion
     by name at any depth, local-local folded pair and
     tombstone-vs-external folded classification with
     delete guard, resurrected consumer contract. *)
  let lion41_src = {|
@const PK = utf8:"keep.txt"
@const BACK = utf8:"back"
@const PA = utf8:"aaa.txt"
@const AAA = utf8:"aaa"
@const ND = utf8:"newdir"
@const PC = utf8:"Collide.txt"
@const PL = utf8:"collide.txt"
@const LOC = utf8:"local"
@const OLD = utf8:"old"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@extern sa_fs_remove_file(&path: ptr, path_len: u64) -> i32
@extern sa_fs_mkdir_p(&path: ptr, path_len: u64) -> i32
@extern sa_fs_remove_dir(&path: ptr, path_len: u64) -> i32
@setup_partial() -> i32:
L_ENTRY:
    a = call @sa_fs_write_file(&PK, 8, &BACK, 4)
    b = call @sa_fs_write_file(&PA, 7, &AAA, 3)
    c = call @sa_fs_mkdir_p(&ND, 6)
    d = call @sa_fs_write_file(&PC, 11, &LOC, 5)
    s1 = add a, b
    s2 = add s1, c
    s3 = add s2, d
    return s3
@write_pair() -> i32:
L_ENTRY:
    a = call @sa_fs_write_file(&PC, 11, &LOC, 5)
    b = call @sa_fs_write_file(&PL, 11, &LOC, 5)
    s1 = add a, b
    return s1
@remove_upper() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_file(&PC, 11)
    return st
@remove_lower() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_file(&PL, 11)
    return st
@resurrect() -> i32:
L_ENTRY:
    a = call @sa_fs_remove_file(&PK, 8)
    b = call @sa_fs_write_file(&PK, 8, &BACK, 4)
    c = call @sa_fs_remove_dir(&OLD, 3)
    d = call @sa_fs_mkdir_p(&OLD, 3)
    s1 = add a, b
    s2 = add s1, c
    s3 = add s2, d
    return s3
|} in
  check_glue "lion41 abort partial retry convergence"
    lion41_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion41a',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.setup_partial();"
     ^ "const ogf=dir.getFileHandle.bind(dir);"
     ^ "let racedOnce=false;"
     ^ "dir.getFileHandle=async(n,o)=>{"
     ^ "if(n==='Collide.txt'&&o&&o.create&&!racedOnce"
     ^ "&&!dir._map.has(n)){racedOnce=true;"
     ^ "dir._map.set(n,mkFile(n,'raced'))}"
     ^ "return ogf(n,o)};"
     ^ "let e=null;try{await api.fsFlushAuthorized()}"
     ^ "catch(x){e=x}"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:new EventTarget(),document:null});"
     ^ "const d=af.dirty();"
     ^ "dir._map.delete('Collide.txt');"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "const d2=af.dirty();"
     ^ "console.log(e.conflicts[0].reason+','"
     ^ "+e.flushed.map(f=>f.path).join('|')+','"
     ^ "+e.createdDirs.join('|')+','"
     ^ "+e.created.join('|')+','"
     ^ "+d.total+','+d.authorized.dirty.join('|')+','"
     ^ "+d.authorized.created.join('|')+','"
     ^ "+d.authorized.createdDirs.length+','"
     ^ "+fl.created.join('|')+','"
     ^ "+fl.skippedClean.join('|')+','"
     ^ "+fl[0].emptyAdoptionPossible+','"
     ^ "+dir._map.get('keep.txt')._get()+','"
     ^ "+dir._map.get('aaa.txt')._get()+','"
     ^ "+dir._map.get('Collide.txt')._get()+','"
     ^ "+dir._map.has('newdir')+','+d2.total)")
    "external-added,keep.txt|aaa.txt,newdir,aaa.txt,1,,Collide.txt,0,Collide.txt,keep.txt|aaa.txt,true,back,aaa,local,true,0";
  check_glue "lion41 exclusion by name any depth"
    lion41_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const sub=mkDir('sub',["
     ^ "['.git',mkDir('.git',[['x',mkFile('x','x')]])],"
     ^ "['node_modules',mkDir('node_modules',"
     ^ "[['y',mkFile('y','y')]])],"
     ^ "['real.txt',mkFile('real.txt','real')]]);"
     ^ "const dir=mkDir('proj',["
     ^ "['keep.txt',mkFile('keep.txt','keep')],"
     ^ "['sub',sub]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion41b',indexedDB:idb});"
     ^ "const info=await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir});"
     ^ "sub._map.get('.git')._map.set('new',"
     ^ "mkFile('new','n'));"
     ^ "sub._map.get('node_modules')._map.set('new2',"
     ^ "mkFile('new2','n'));"
     ^ "sub._map.set('fresh.txt',mkFile('fresh.txt','f'));"
     ^ "dir._map.set('.git',mkDir('.git',"
     ^ "[['top',mkFile('top','t')]]));"
     ^ "const chk=await api.fsCheckExternal();"
     ^ "console.log(info.files.map(f=>f.path).join('|')+','"
     ^ "+info.skipped.map(x=>x.path+':'+x.reason).join('|')"
     ^ "+','+chk.scanned+','+chk.excluded+','"
     ^ "+chk.addedExternal.map(a=>a.path).join('|')+','"
     ^ "+chk.conflicts.length)")
    "keep.txt|sub/real.txt,sub/.git:excluded|sub/node_modules:excluded,4,3,sub/fresh.txt,0";
  check_glue "lion41 local pair tombstone folded delete"
    lion41_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion41c',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.write_pair();"
     ^ "let e1='';try{await api.fsFlushAuthorized()}"
     ^ "catch(e){e1=e.conflicts[0].reason+'|'"
     ^ "+e.conflicts[0].collidesWith}"
     ^ "const neither=!dir._map.has('Collide.txt')"
     ^ "&&!dir._map.has('collide.txt');"
     ^ "api.instance.exports.remove_lower();"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "const idb2=mkIdb();"
     ^ "const dir2=mkDir('proj2',["
     ^ "['Collide.txt',mkFile('Collide.txt','orig')]]);"
     ^ "const api2=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion41d',indexedDB:idb2});"
     ^ "await api2.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir2});"
     ^ "api2.instance.exports.remove_upper();"
     ^ "dir2._map.set('collide.txt',"
     ^ "mkFile('collide.txt','ext'));"
     ^ "const chk=await api2.fsCheckExternal();"
     ^ "let e2='';try{await api2.fsFlushAuthorized("
     ^ "{confirmDeletes:true})}"
     ^ "catch(e){e2=e.conflicts[0].reason+'|'"
     ^ "+e.conflicts[0].foldedName}"
     ^ "const both=dir2._map.has('Collide.txt')"
     ^ "&&dir2._map.has('collide.txt');"
     ^ "dir2._map.delete('collide.txt');"
     ^ "const conf=await api2.fsFlushAuthorized("
     ^ "{confirmDeletes:true});"
     ^ "console.log(e1+','+neither+','"
     ^ "+fl.created.join('|')+','"
     ^ "+chk.conflicts.map(c=>c.path+':'+c.reason+'|'"
     ^ "+c.foldedWith).join(';')+','+e2+','+both+','"
     ^ "+conf.deleted.join('|')+','"
     ^ "+dir2._map.has('Collide.txt'))")
    "local-folded-duplicate|Collide.txt,true,Collide.txt,collide.txt:external-added-folded|Collide.txt,delete-folded-sibling|collide.txt,true,Collide.txt,false";
  check_glue "lion41 resurrected consumer contract"
    lion41_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',["
     ^ "['keep.txt',mkFile('keep.txt','keep')],"
     ^ "['old',mkDir('old',[])]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion41e',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.resurrect();"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:new EventTarget(),document:null});"
     ^ "const d=af.dirty();"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "const d2=af.dirty();"
     ^ "console.log(Array.isArray(d.authorized.resurrected)"
     ^ "+','+d.authorized.resurrected.join('|')+','"
     ^ "+Array.isArray(fl.resurrected)+','"
     ^ "+fl.resurrected.join('|')+','"
     ^ "+fl.find(f=>f.path==='keep.txt').resurrected+','"
     ^ "+fl.pendingDeletes.length+','"
     ^ "+d2.authorized.resurrected.length+','+d2.total)")
    "true,keep.txt|old,true,keep.txt|old,true,0,0,0";
  (* Cluster 42 (lion/komodo probes): emptyAdoption
     lifecycle + createdDirs retry, folded exclusion +
     allowlist + excluded enumeration cap, folded pair
     contents/double-dirty/double-delete, resurrected
     abort retention + cycle dedup + attention union. *)
  let lion42_src = {|
@const PK = utf8:"keep.txt"
@const BACK = utf8:"back"
@const KEEP = utf8:"keep"
@const PA = utf8:"aaa.txt"
@const AAA = utf8:"aaa"
@const ND = utf8:"newdir"
@const ND2 = utf8:"newdir2"
@const PC = utf8:"Collide.txt"
@const PL = utf8:"collide.txt"
@const UP = utf8:"upper-content"
@const LO = utf8:"lower"
@const OLD = utf8:"old"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@extern sa_fs_remove_file(&path: ptr, path_len: u64) -> i32
@extern sa_fs_mkdir_p(&path: ptr, path_len: u64) -> i32
@extern sa_fs_remove_dir(&path: ptr, path_len: u64) -> i32
@setup_adopt() -> i32:
L_ENTRY:
    a = call @sa_fs_write_file(&PA, 7, &AAA, 3)
    b = call @sa_fs_mkdir_p(&ND, 6)
    c = call @sa_fs_mkdir_p(&ND2, 7)
    d = call @sa_fs_write_file(&PC, 11, &UP, 13)
    s1 = add a, b
    s2 = add s1, c
    s3 = add s2, d
    return s3
@write_diff_pair() -> i32:
L_ENTRY:
    a = call @sa_fs_write_file(&PC, 11, &UP, 13)
    b = call @sa_fs_write_file(&PL, 11, &LO, 5)
    s1 = add a, b
    return s1
@remove_both() -> i32:
L_ENTRY:
    a = call @sa_fs_remove_file(&PC, 11)
    b = call @sa_fs_remove_file(&PL, 11)
    s1 = add a, b
    return s1
@remove_lower() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_file(&PL, 11)
    return st
@resurrect_dirty() -> i32:
L_ENTRY:
    a = call @sa_fs_remove_file(&PK, 8)
    b = call @sa_fs_write_file(&PK, 8, &BACK, 4)
    c = call @sa_fs_write_file(&PC, 11, &UP, 13)
    s1 = add a, b
    s2 = add s1, c
    return s2
@cycle() -> i32:
L_ENTRY:
    a = call @sa_fs_remove_file(&PK, 8)
    b = call @sa_fs_write_file(&PK, 8, &KEEP, 4)
    c = call @sa_fs_remove_dir(&OLD, 3)
    d = call @sa_fs_mkdir_p(&OLD, 3)
    s1 = add a, b
    s2 = add s1, c
    s3 = add s2, d
    return s3
|} in
  check_glue "lion42 emptyAdoption lifecycle createdDirs retry"
    lion42_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion42a',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.setup_adopt();"
     ^ "const ogf=dir.getFileHandle.bind(dir);"
     ^ "let raced=false;"
     ^ "dir.getFileHandle=async(n,o)=>{"
     ^ "if(n==='Collide.txt'&&o&&o.create&&!raced){raced=true;"
     ^ "dir._map.set(n,mkFile(n,'raced'))}"
     ^ "return ogf(n,o)};"
     ^ "let e=null;try{await api.fsFlushAuthorized()}"
     ^ "catch(x){e=x}"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:new EventTarget(),document:null});"
     ^ "const d=af.dirty();"
     ^ "dir._map.delete('Collide.txt');"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "const d2=af.dirty();"
     ^ "console.log(e.conflicts[0].reason+','"
     ^ "+e.createdDirs.join('|')+','"
     ^ "+e.emptyAdoptionPossible.join('|')+','"
     ^ "+d.authorized.emptyAdoptionPossible.join('|')+','"
     ^ "+d.authorized.createdDirs.length+','"
     ^ "+d.authorized.created.join('|')+','"
     ^ "+fl.createdDirs.join('|')+','"
     ^ "+fl.emptyAdoptionPossible.join('|')+','"
     ^ "+fl.skippedClean.join('|')+','"
     ^ "+dir._map.has('newdir')+','"
     ^ "+dir._map.has('newdir2')+','"
     ^ "+dir._map.get('Collide.txt')._get()+','"
     ^ "+d2.authorized.emptyAdoptionPossible.length+','"
     ^ "+d2.attentionTotal)")
    "external-added,newdir|newdir2,aaa.txt,aaa.txt,0,Collide.txt,,aaa.txt|Collide.txt,keep.txt|aaa.txt,true,true,upper-content,0,0";
  check_glue "lion42 folded exclusion allowlist enum cap"
    lion42_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const nm=mkDir('node_modules',["
     ^ "['keep.txt',mkFile('keep.txt','k')],"
     ^ "['other.txt',mkFile('other.txt','o')]]);"
     ^ "const dir=mkDir('proj',["
     ^ "['keep.txt',mkFile('keep.txt','keep')],"
     ^ "['.git',mkFile('.git','gitfile')],"
     ^ "['.GIT',mkDir('.GIT',[['x',mkFile('x','x')]])],"
     ^ "['Node_Modules',mkDir('Node_Modules',"
     ^ "[['y',mkFile('y','y')]])],"
     ^ "['node_modules',nm]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion42b',indexedDB:idb});"
     ^ "const info=await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir,"
     ^ "allowPaths:['node_modules/keep.txt'],"
     ^ "maxSkippedPaths:2});"
     ^ "dir._map.set('TARGET',mkDir('TARGET',"
     ^ "[['z',mkFile('z','z')]]));"
     ^ "dir._map.set('dist',mkDir('dist',"
     ^ "[['w',mkFile('w','w')]]));"
     ^ "const chk=await api.fsCheckExternal("
     ^ "{allowPaths:['node_modules/keep.txt'],"
     ^ "maxExcludedPaths:2});"
     ^ "console.log(info.files.map(f=>f.path).join('|')+','"
     ^ "+info.skipped.map(x=>x.path).join('|')+','"
     ^ "+info.skippedTruncated+','"
     ^ "+chk.excluded+','+chk.excludedPaths.join('|')+','"
     ^ "+chk.excludedTruncated+','"
     ^ "+chk.addedExternal.length)")
    "keep.txt|node_modules/keep.txt,.git|.GIT,2,6,.git|.GIT,4,0";
  check_glue "lion42 folded pair contents double dirty delete"
    lion42_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion42c',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.write_diff_pair();"
     ^ "let e1=null;try{await api.fsFlushAuthorized()}"
     ^ "catch(e){e1=e.conflicts[0]}"
     ^ "const snap=api.fsOverlayFiles();"
     ^ "api.instance.exports.remove_lower();"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "const idb2=mkIdb();"
     ^ "const dir2=mkDir('proj2',["
     ^ "['Collide.txt',mkFile('Collide.txt','origU')],"
     ^ "['collide.txt',mkFile('collide.txt','origL')]]);"
     ^ "const api2=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion42d',indexedDB:idb2});"
     ^ "await api2.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir2});"
     ^ "api2.instance.exports.write_diff_pair();"
     ^ "let e2=null;try{await api2.fsFlushAuthorized()}"
     ^ "catch(e){e2=e.conflicts[0]}"
     ^ "const untouched=dir2._map.get('Collide.txt')._get()"
     ^ "+'|'+dir2._map.get('collide.txt')._get();"
     ^ "api2.instance.exports.remove_both();"
     ^ "const conf=await api2.fsFlushAuthorized("
     ^ "{confirmDeletes:true});"
     ^ "console.log(e1.reason+','+e1.localSize+','"
     ^ "+e1.collidesSize+','+e1.contentsDiffer+','"
     ^ "+new TextDecoder().decode(snap['Collide.txt'])"
     ^ "+','+new TextDecoder().decode(snap['collide.txt'])"
     ^ "+','"
     ^ "+fl.created.join('|')+','"
     ^ "+dir._map.get('Collide.txt')._get()+','"
     ^ "+e2.reason+','+e2.contentsDiffer+','+untouched+','"
     ^ "+conf.deleted.join('|')+','"
     ^ "+dir2._map.has('Collide.txt')+','"
     ^ "+dir2._map.has('collide.txt'))")
    "local-folded-duplicate,5,13,true,upper-content,lower,Collide.txt,upper-content,local-folded-duplicate,true,origU|origL,Collide.txt|collide.txt,false,false";
  check_glue "lion42 resurrected abort retention cycle attention"
    lion42_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',["
     ^ "['keep.txt',mkFile('keep.txt','keep')],"
     ^ "['old',mkDir('old',[])]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion42e',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.cycle();"
     ^ "api.instance.exports.cycle();"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:new EventTarget(),document:null});"
     ^ "const d0=af.dirty();"
     ^ "api.instance.exports.resurrect_dirty();"
     ^ "const ogf=dir.getFileHandle.bind(dir);"
     ^ "let raced=false;"
     ^ "dir.getFileHandle=async(n,o)=>{"
     ^ "if(n==='Collide.txt'&&o&&o.create&&!raced){raced=true;"
     ^ "dir._map.set(n,mkFile(n,'raced'))}"
     ^ "return ogf(n,o)};"
     ^ "let e=null;try{await api.fsFlushAuthorized()}"
     ^ "catch(x){e=x}"
     ^ "const d=af.dirty();"
     ^ "dir._map.delete('Collide.txt');"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "const d2=af.dirty();"
     ^ "console.log(d0.authorized.resurrected.join('|')+','"
     ^ "+d0.total+','+d0.attentionPaths.join('|')+','"
     ^ "+e.resurrected.join('|')+','"
     ^ "+d.authorized.resurrected.join('|')+','"
     ^ "+fl.resurrected.join('|')+','"
     ^ "+dir._map.get('keep.txt')._get()+','"
     ^ "+d2.authorized.resurrected.length+','"
     ^ "+d2.attentionTotal)")
    "keep.txt|old,0,keep.txt|old,keep.txt|old,old|keep.txt,old|keep.txt,back,0,0";
  (* Cluster 43 (lion 98986 five probe groups): marker
     stale/scope cleanup, truncation count contract +
     boolean companions + cap validation, allowPaths
     folded normalization, identical folded pair +
     bounded overlay snapshot + confirmDeletes partial
     abort, dirty attention cap + dedup. *)
  let lion43_src = {|
@const PK = utf8:"keep.txt"
@const PO = utf8:"other.txt"
@const KEEP = utf8:"keep"
@const BACK = utf8:"back"
@const OLD = utf8:"old"
@const PA = utf8:"aaa.txt"
@const PB = utf8:"bbb.txt"
@const AAA = utf8:"aaa"
@const BBB = utf8:"bbb"
@const PC = utf8:"Collide.txt"
@const PL = utf8:"collide.txt"
@const SAME = utf8:"same"
@const PG = utf8:"gone.txt"
@const PM = utf8:"mod.txt"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@extern sa_fs_remove_file(&path: ptr, path_len: u64) -> i32
@extern sa_fs_mkdir_p(&path: ptr, path_len: u64) -> i32
@extern sa_fs_remove_dir(&path: ptr, path_len: u64) -> i32
@cycle_keep() -> i32:
L_ENTRY:
    a = call @sa_fs_remove_file(&PK, 8)
    b = call @sa_fs_write_file(&PK, 8, &KEEP, 4)
    c = call @sa_fs_remove_dir(&OLD, 3)
    d = call @sa_fs_mkdir_p(&OLD, 3)
    s1 = add a, b
    s2 = add s1, c
    s3 = add s2, d
    return s3
@cycle_other() -> i32:
L_ENTRY:
    a = call @sa_fs_remove_file(&PO, 9)
    b = call @sa_fs_write_file(&PO, 9, &KEEP, 4)
    s1 = add a, b
    return s1
@remove_keep() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_file(&PK, 8)
    return st
@write_keep_back() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&PK, 8, &BACK, 4)
    return st
@write_same_pair() -> i32:
L_ENTRY:
    a = call @sa_fs_write_file(&PC, 11, &SAME, 4)
    b = call @sa_fs_write_file(&PL, 11, &SAME, 4)
    s1 = add a, b
    return s1
@remove_lower() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_file(&PL, 11)
    return st
@remove_both() -> i32:
L_ENTRY:
    a = call @sa_fs_remove_file(&PC, 11)
    b = call @sa_fs_remove_file(&PL, 11)
    s1 = add a, b
    return s1
@remove_gone() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_file(&PG, 8)
    return st
@remove_mod() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_file(&PM, 7)
    return st
@write_aaa_bbb() -> i32:
L_ENTRY:
    a = call @sa_fs_write_file(&PA, 7, &AAA, 3)
    b = call @sa_fs_write_file(&PB, 7, &BBB, 3)
    s1 = add a, b
    return s1
|} in
  check_glue "lion43 marker stale scope cleanup"
    lion43_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',["
     ^ "['keep.txt',mkFile('keep.txt','keep')],"
     ^ "['old',mkDir('old',[])]]);"
     ^ "const root=mkDir('opfs',"
     ^ "[['other.txt',mkFile('other.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion43a',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "await api.fsOpfsLoad({opfsRoot:root});"
     ^ "api.instance.exports.cycle_keep();"
     ^ "api.instance.exports.cycle_other();"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:new EventTarget(),document:null});"
     ^ "const d=af.dirty();"
     ^ "api.instance.exports.remove_keep();"
     ^ "const d2=af.dirty();"
     ^ "const idb2=mkIdb();"
     ^ "const dir2=mkDir('proj2',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api2=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion43a2',indexedDB:idb2});"
     ^ "await api2.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir2});"
     ^ "api2.instance.exports.cycle_keep();"
     ^ "dir2._map.get('keep.txt')._setData('external-long');"
     ^ "const rl=await api2.fsReloadExternal("
     ^ "{discardDirty:true});"
     ^ "const af2=await api2.fsInstallAutoFlush("
     ^ "{target:new EventTarget(),document:null});"
     ^ "const d3=af2.dirty();"
     ^ "console.log(d.authorized.resurrected.join('|')+','"
     ^ "+d.opfs.resurrected.join('|')+','"
     ^ "+d2.authorized.resurrected.join('|')+','"
     ^ "+d2.opfs.resurrected.join('|')+','"
     ^ "+d2.authorized.pendingDeletes.join('|')+','"
     ^ "+rl.reloaded.map(r=>r.path).join('|')+','"
     ^ "+d3.authorized.resurrected.join('|')+','"
     ^ "+d3.attentionTotal)")
    "keep.txt|old,other.txt,old,other.txt,keep.txt,keep.txt,,1";
  check_glue "lion43 truncation count contract cap validation"
    lion43_src
    (shim_js ^ fake_handle_js
     ^ "const mk=async(root,opts)=>{"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:root,indexedDB:mkIdb()});"
     ^ "const dir=mkDir('proj',["
     ^ "['keep.txt',mkFile('keep.txt','keep')],"
     ^ "['.git',mkDir('.git',[])],"
     ^ "['node_modules',mkDir('node_modules',[])],"
     ^ "['target',mkDir('target',[])]]);"
     ^ "return{api,dir,info:await api.fsAuthorizeDirectory("
     ^ "Object.assign({picker:async()=>dir},opts))}};"
     ^ "let seen=null;"
     ^ "const a=await mk('lion43b',{maxSkippedPaths:1,"
     ^ "confirmPreload:async s=>{seen=s;return true}});"
     ^ "const b=await mk('lion43b2',{maxSkippedPaths:0});"
     ^ "const bad=[];"
     ^ "for(const v of[-1,1.5,NaN]){"
     ^ "try{await mk('lion43bx',{maxSkippedPaths:v});"
     ^ "bad.push('no')}catch(e){"
     ^ "bad.push(String(e.message).includes("
     ^ "'non-negative integer'))}}"
     ^ "const chk=await a.api.fsCheckExternal("
     ^ "{maxExcludedPaths:1});"
     ^ "let bad2='';try{await a.api.fsCheckExternal("
     ^ "{maxExcludedPaths:-1})}catch(e){"
     ^ "bad2=String(e.message).includes("
     ^ "'non-negative integer')}"
     ^ "console.log(a.info.skipped.length+','"
     ^ "+a.info.skippedTruncated+','"
     ^ "+typeof a.info.skippedTruncated+','"
     ^ "+a.info.hasSkippedTruncated+','"
     ^ "+seen.skippedTruncated+','"
     ^ "+b.info.skipped.length+','"
     ^ "+b.info.skippedTruncated+','"
     ^ "+b.info.hasSkippedTruncated+','"
     ^ "+bad.join('|')+','"
     ^ "+chk.excluded+','+chk.excludedPaths.length+','"
     ^ "+chk.excludedTruncated+','"
     ^ "+typeof chk.excludedTruncated+','"
     ^ "+chk.hasExcludedTruncated+','+bad2)")
    "1,2,number,true,2,0,3,true,true|true|true,3,1,2,number,true,true";
  check_glue "lion43 allowPaths folded normalization"
    lion43_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',["
     ^ "['keep.txt',mkFile('keep.txt','keep')],"
     ^ "['.GIT',mkDir('.GIT',"
     ^ "[['config',mkFile('config','c')],"
     ^ "['other',mkFile('other','o')]])],"
     ^ "['node_modules',mkDir('node_modules',["
     ^ "['keep.txt',mkFile('keep.txt','k')],"
     ^ "['other.txt',mkFile('other.txt','o')]])],"
     ^ "['node_modules2',mkDir('node_modules2',"
     ^ "[['x.txt',mkFile('x.txt','x')]])]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion43c',indexedDB:idb});"
     ^ "const info=await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir,allowPaths:["
     ^ "'/.git/./config/',"
     ^ "'NODE_MODULES\\\\keep.txt']});"
     ^ "const bad=[];"
     ^ "for(const p of['../escape','','/','a/../../b']){"
     ^ "const api2=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'lion43cx',"
     ^ "indexedDB:mkIdb()});"
     ^ "try{await api2.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir,allowPaths:[p]});"
     ^ "bad.push('no')}catch(e){"
     ^ "bad.push(String(e.message).includes("
     ^ "'allowPaths entry'))}}"
     ^ "console.log(info.files.map(f=>f.path).sort()"
     ^ ".join('|')+','"
     ^ "+info.skipped.map(x=>x.path).sort().join('|')+','"
     ^ "+bad.join('|'))")
    ".GIT/config|keep.txt|node_modules/keep.txt|node_modules2/x.txt,.GIT/other|node_modules/other.txt,true|true|true|true";
  check_glue "lion43 identical pair overlay bounds delete abort"
    lion43_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion43d',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.write_same_pair();"
     ^ "let e1=null;try{await api.fsFlushAuthorized()}"
     ^ "catch(e){e1=e.conflicts[0]}"
     ^ "const neither=!dir._map.has('Collide.txt')"
     ^ "&&!dir._map.has('collide.txt');"
     ^ "const one=api.fsOverlayFiles("
     ^ "{paths:['Collide.txt']});"
     ^ "one['Collide.txt'][0]=88;"
     ^ "const again=new TextDecoder().decode("
     ^ "api.fsOverlayFiles({paths:['Collide.txt']})"
     ^ "['Collide.txt']);"
     ^ "const bad=[];"
     ^ "for(const o of[{maxTotalBytes:3},"
     ^ "{maxTotalBytes:-1},{paths:['../x']}]){"
     ^ "try{api.fsOverlayFiles(o);bad.push('no')}"
     ^ "catch(e){bad.push('loud')}}"
     ^ "api.instance.exports.remove_lower();"
     ^ "const withDel=api.fsOverlayFiles("
     ^ "{includeDeleted:true});"
     ^ "const fl=await api.fsFlushAuthorized();"
     ^ "const dir2=mkDir('proj2',["
     ^ "['Collide.txt',mkFile('Collide.txt','origU')],"
     ^ "['collide.txt',mkFile('collide.txt','origL')],"
     ^ "['gone.txt',mkFile('gone.txt','g')],"
     ^ "['mod.txt',mkFile('mod.txt','m')]]);"
     ^ "const api2=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion43d2',"
     ^ "indexedDB:mkIdb()});"
     ^ "await api2.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir2});"
     ^ "api2.instance.exports.remove_both();"
     ^ "const ore=dir2.removeEntry.bind(dir2);"
     ^ "let raced=false;"
     ^ "dir2.removeEntry=async n=>{await ore(n);"
     ^ "if(n==='Collide.txt'&&!raced){raced=true;"
     ^ "dir2._map.set('COLLIDE.txt',"
     ^ "mkFile('COLLIDE.txt','ext'))}};"
     ^ "let e2=null;try{await api2.fsFlushAuthorized("
     ^ "{confirmDeletes:true})}catch(e){e2=e}"
     ^ "const mid=dir2._map.has('collide.txt')"
     ^ "&&dir2._map.has('COLLIDE.txt')"
     ^ "&&!dir2._map.has('Collide.txt');"
     ^ "dir2._map.delete('COLLIDE.txt');"
     ^ "const conf=await api2.fsFlushAuthorized("
     ^ "{confirmDeletes:true});"
     ^ "api2.instance.exports.remove_gone();"
     ^ "dir2._map.delete('gone.txt');"
     ^ "const conf2=await api2.fsFlushAuthorized("
     ^ "{confirmDeletes:true});"
     ^ "api2.instance.exports.remove_mod();"
     ^ "dir2._map.get('mod.txt')._setData('modified-long');"
     ^ "let e3=null;try{await api2.fsFlushAuthorized("
     ^ "{confirmDeletes:true})}catch(e){e3=e}"
     ^ "const stillMod=dir2._map.has('mod.txt');"
     ^ "const conf3=await api2.fsFlushAuthorized("
     ^ "{confirmDeletes:true,force:true});"
     ^ "console.log(e1.reason+','+e1.identicalContents+','"
     ^ "+e1.contentsDiffer+','+e1.resolution+','+neither+','"
     ^ "+Object.keys(one).join('|')+','+again+','"
     ^ "+bad.join('|')+','"
     ^ "+(withDel['collide.txt']===null)+','"
     ^ "+fl.created.join('|')+','"
     ^ "+e2.conflicts[0].reason+','"
     ^ "+e2.deleted.join('|')+','"
     ^ "+e2.pendingDeletes.join('|')+','+mid+','"
     ^ "+conf.deleted.join('|')+','"
     ^ "+conf2.deleted.join('|')+','"
     ^ "+conf2.alreadyMissing.join('|')+','"
     ^ "+e3.conflicts[0].reason+','+stillMod+','"
     ^ "+conf3.deleted.join('|')+','"
     ^ "+dir2._map.has('mod.txt'))")
    "local-folded-duplicate,true,false,delete-one-side,true,Collide.txt,same,loud|loud|loud,true,Collide.txt,delete-folded-sibling,Collide.txt,collide.txt,true,collide.txt,gone.txt,gone.txt,delete-external-modified,true,mod.txt,false";
  check_glue "lion43 dirty attention cap dedup"
    lion43_src
    (shim_js ^ fake_handle_js
     ^ "const idb=mkIdb();"
     ^ "const dir=mkDir('proj',["
     ^ "['keep.txt',mkFile('keep.txt','keep')],"
     ^ "['old',mkDir('old',[])]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},['cap_fs'],"
     ^ "{localStorage:shim,fsRoot:'lion43e',indexedDB:idb});"
     ^ "await api.fsAuthorizeDirectory({picker:async()=>dir});"
     ^ "api.instance.exports.cycle_keep();"
     ^ "api.instance.exports.write_keep_back();"
     ^ "api.instance.exports.write_aaa_bbb();"
     ^ "const af=await api.fsInstallAutoFlush("
     ^ "{target:new EventTarget(),document:null});"
     ^ "const d=af.dirty();"
     ^ "const cap2=af.dirty({maxAttentionPaths:2});"
     ^ "const cap0=af.dirty({maxAttentionPaths:0});"
     ^ "const bad=[];"
     ^ "for(const v of[-1,1.5,NaN]){"
     ^ "try{af.dirty({maxAttentionPaths:v});"
     ^ "bad.push('no')}catch(e){"
     ^ "bad.push(String(e.message).includes("
     ^ "'non-negative integer'))}}"
     ^ "console.log(d.total+','+d.attentionTotal+','"
     ^ "+d.attentionPaths.length+','"
     ^ "+d.attentionTruncated+','"
     ^ "+d.authorized.dirty.join('|')+','"
     ^ "+d.authorized.created.join('|')+','"
     ^ "+d.authorized.resurrected.join('|')+','"
     ^ "+cap2.attentionPaths.length+','"
     ^ "+cap2.attentionTruncated+','"
     ^ "+cap2.attentionTotal+','"
     ^ "+cap2.authorized.created.length+','"
     ^ "+cap0.attentionPaths.length+','"
     ^ "+cap0.attentionTruncated+','"
     ^ "+cap0.attentionTotal+','+bad.join('|'))")
    "3,4,4,0,keep.txt,aaa.txt|bbb.txt,keep.txt|old,2,2,4,2,0,4,4,true|true|true";
  (* Cluster 44: cross-tab coordination.  Two tabs share
     one authorized dir; tab A flushExclusive under a Web
     Lock announces on BroadcastChannel, tab B auto-checks
     external changes and reloads dirty-safe.  Missing
     BroadcastChannel / requireLock without locks are
     loud; unlocked fallback is counted, not claimed. *)
  let xt44_src = {|
@const PK = utf8:"keep.txt"
@const LONG = utf8:"back-long"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@write_keep_long() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&PK, 8, &LONG, 9)
    return st
|} in
  let fake_bc_js =
    "const bus={subs:new Set()};"
    ^ "class FakeBC{constructor(n){this.name=n;"
    ^ "this._ls=new Set();bus.subs.add(this)}"
    ^ "postMessage(m){for(const o of bus.subs)"
    ^ "if(o!==this&&o.name===this.name)"
    ^ "for(const f of o._ls)"
    ^ "queueMicrotask(()=>f({data:m}))}"
    ^ "addEventListener(t,f){this._ls.add(f)}"
    ^ "removeEventListener(t,f){this._ls.delete(f)}"
    ^ "close(){bus.subs.delete(this)}}"
    ^ "const tick=()=>new Promise(r=>setTimeout(r,20));"
  in
  check_glue "xt44 cross-tab announce auto-check reload"
    xt44_src
    (shim_js ^ fake_handle_js ^ fake_bc_js
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const mk=async(root)=>{"
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:root,"
     ^ "indexedDB:mkIdb()});"
     ^ "await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir});return api};"
     ^ "const api1=await mk('xt44a');"
     ^ "const api2=await mk('xt44b');"
     ^ "let got=null;"
     ^ "const ct2=await api2.fsInstallCrossTab("
     ^ "{id:'tab-b',BroadcastChannel:FakeBC,"
     ^ "onExternal:(m,c)=>{got={m,c}}});"
     ^ "const lockNames=[];"
     ^ "let chain=Promise.resolve();"
     ^ "const locks={request:(n,cb)=>{lockNames.push(n);"
     ^ "const run=chain.then(cb);"
     ^ "chain=run.catch(()=>{});return run}};"
     ^ "const ct1=await api1.fsInstallCrossTab("
     ^ "{id:'tab-a',BroadcastChannel:FakeBC,locks});"
     ^ "api1.instance.exports.write_keep_long();"
     ^ "const res=await ct1.flushExclusive();"
     ^ "await tick();"
     ^ "const rl=await api2.fsReloadExternal({});"
     ^ "const ov=await api2.fsOverlayFiles("
     ^ "{paths:['keep.txt']});"
     ^ "console.log(res.authorized.map(e=>e.path).join('|')+','"
     ^ "+lockNames.join('|')+','"
     ^ "+ct1.stats().lockedFlushes+','"
     ^ "+ct1.stats().sent+','+ct1.stats().received+','"
     ^ "+got.m.scope+','+got.m.paths.join('|')+','"
     ^ "+got.c.externalChanges.map(x=>x.path).join('|')"
     ^ "+','+ct2.stats().received+','"
     ^ "+ct2.stats().checks+','"
     ^ "+rl.reloaded.map(r=>r.path).join('|')+','"
     ^ "+new TextDecoder().decode(ov['keep.txt']))")
    "keep.txt,sa-wasm-fs-flush,1,1,0,authorized,keep.txt,keep.txt,1,1,keep.txt,back-long";
  check_glue "xt44 missing channel require-lock unlocked"
    xt44_src
    (shim_js ^ fake_handle_js ^ fake_bc_js
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'xt44c',"
     ^ "indexedDB:mkIdb()});"
     ^ "await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir});"
     ^ "let e1='';try{await api.fsInstallCrossTab("
     ^ "{BroadcastChannel:null})}catch(e){e1=e.message}"
     ^ "let e2='';try{await api.fsInstallCrossTab("
     ^ "{channel:{}})}catch(e){e2=e.message}"
     ^ "const ct=await api.fsInstallCrossTab("
     ^ "{id:'tab-c',BroadcastChannel:FakeBC,"
     ^ "locks:null,requireLock:true});"
     ^ "let e3='';try{await ct.flushExclusive()}"
     ^ "catch(e){e3=e.message}"
     ^ "const ct2=await api.fsInstallCrossTab("
     ^ "{id:'tab-d',BroadcastChannel:FakeBC,locks:null});"
     ^ "api.instance.exports.write_keep_long();"
     ^ "const res=await ct2.flushExclusive();"
     ^ "console.log(e1.includes('needs BroadcastChannel')"
     ^ "+','+e2.includes('postMessage')+','"
     ^ "+e3.includes('requireLock')+','"
     ^ "+ct.stats().errors+','"
     ^ "+res.authorized.map(e=>e.path).join('|')+','"
     ^ "+ct2.stats().unlockedFlushes+','"
     ^ "+ct2.stats().lockedFlushes)")
    "true,true,true,1,keep.txt,1,0";
  check_glue "xt44 foreign ignored onerror uninstall"
    xt44_src
    (shim_js ^ fake_handle_js ^ fake_bc_js
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'xt44e',"
     ^ "indexedDB:mkIdb()});"
     ^ "await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir});"
     ^ "let errs=0;"
     ^ "const ct=await api.fsInstallCrossTab("
     ^ "{id:'tab-e',BroadcastChannel:FakeBC,"
     ^ "autoCheck:false,"
     ^ "onExternal:()=>{throw new Error('boom')},"
     ^ "onError:()=>{errs++}});"
     ^ "const raw=new FakeBC('sa-wasm-fs');"
     ^ "raw.postMessage({type:'other',id:'x'});"
     ^ "raw.postMessage({type:'sa-wasm-fs-flushed',"
     ^ "id:'tab-e',scope:'authorized',paths:[]});"
     ^ "raw.postMessage({type:'sa-wasm-fs-flushed',"
     ^ "id:'tab-z',scope:'authorized',"
     ^ "paths:['keep.txt']});"
     ^ "await tick();"
     ^ "const s1=ct.stats();"
     ^ "ct.uninstall();"
     ^ "raw.postMessage({type:'sa-wasm-fs-flushed',"
     ^ "id:'tab-z',scope:'authorized',paths:[]});"
     ^ "await tick();"
     ^ "const s2=ct.stats();"
     ^ "console.log(s1.received+','+s1.ignored+','"
     ^ "+s1.errors+','+errs+','+s1.checks+','"
     ^ "+s2.received+','+s2.ignored)")
    "1,2,1,1,0,1,2";
  (* Cluster 45: drag-drop / file-input import + export.
     Import preflights whole-batch (caps, escapes,
     duplicates incl. folded, existing targets) before
     reading; into an authorized root it lands dirty in
     the overlay and flush writes it back; export gives
     bytes+Blob, download clicks an anchor, drop import
     wires dragover/drop with stats. *)
  let imp45_js =
    "const mkUp=(name,text,rel)=>({name,"
    ^ "webkitRelativePath:rel||'',"
    ^ "size:new TextEncoder().encode(text).length,"
    ^ "arrayBuffer:async()=>new TextEncoder()"
    ^ ".encode(text).buffer});"
  in
  check_glue "imp45 simulated import refusals overwrite"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp45a'});"
     ^ "const r=await api.fsImportFiles("
     ^ "[mkUp('a.txt','alpha'),"
     ^ "mkUp('b.txt','beta','sub/b.txt')],{into:'in'});"
     ^ "const wf=api.webFsFiles();"
     ^ "const errs=[];"
     ^ "const attempt=async(f,o)=>{try{await api"
     ^ ".fsImportFiles(f,o);errs.push('no')}"
     ^ "catch(e){errs.push(e.message)}};"
     ^ "await attempt([mkUp('a.txt','x')],{into:'in'});"
     ^ "await attempt([mkUp('A.txt','x'),"
     ^ "mkUp('a.txt','y')],{into:'other'});"
     ^ "await attempt([mkUp('../esc.txt','x')],{});"
     ^ "await attempt([mkUp('big.bin','12345')],"
     ^ "{maxFileBytes:4});"
     ^ "const r2=await api.fsImportFiles("
     ^ "[mkUp('a.txt','ALPHA2')],"
     ^ "{into:'in',overwrite:true});"
     ^ "const wf2=api.webFsFiles();"
     ^ "console.log(r.imported.join('|')+','+r.totalBytes"
     ^ "+','+new TextDecoder().decode(wf['in/a.txt'])"
     ^ "+','+new TextDecoder().decode(wf['in/sub/b.txt'])"
     ^ "+','+errs.map(e=>e.includes('already exists')"
     ^ "||e.includes('duplicate')||e.includes('escapes')"
     ^ "||e.includes('maxFileBytes')).join('|')"
     ^ "+','+('other/A.txt' in wf2)+','+('esc.txt' in wf2)"
     ^ "+','+r2.overwritten.join('|')+','"
     ^ "+new TextDecoder().decode(wf2['in/a.txt']))")
    "in/a.txt|in/sub/b.txt,9,alpha,beta,true|true|true|true,false,false,in/a.txt,ALPHA2";
  check_glue "imp45 authorized root import flush"
    xt44_src
    (shim_js ^ fake_handle_js ^ imp45_js
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp45b',"
     ^ "indexedDB:mkIdb()});"
     ^ "await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir});"
     ^ "const r=await api.fsImportFiles("
     ^ "[mkUp('new.txt','dropped'),"
     ^ "mkUp('deep.txt','deep','sub/deep.txt')]);"
     ^ "const lsKeys=[...store.keys()]"
     ^ ".filter(k=>k.includes('new.txt')).length;"
     ^ "const fl=await api.fsFlushAuthorized({});"
     ^ "console.log(r.imported.join('|')+','+lsKeys+','"
     ^ "+fl.map(e=>e.path).join('|')+','"
     ^ "+dir._map.get('new.txt')._get()+','"
     ^ "+dir._map.get('sub')._map.get('deep.txt')"
     ^ "._get())")
    "new.txt|sub/deep.txt,0,new.txt|sub/deep.txt,dropped,deep";
  check_glue "imp45 export download drop"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp45c'});"
     ^ "await api.fsImportFiles([mkUp('out.txt','bye')]);"
     ^ "const exp=await api.fsExportFile('out.txt');"
     ^ "let e1='';try{await api.fsExportFile('nope.txt')}"
     ^ "catch(e){e1=e.message}"
     ^ "let clicked=null;"
     ^ "const doc={body:{appendChild:()=>{}},"
     ^ "createElement:()=>({click(){clicked=this.download},"
     ^ "remove(){}})};"
     ^ "const dl=await api.fsDownloadFile('out.txt',"
     ^ "{document:doc,URL:{createObjectURL:()=>'blob:x',"
     ^ "revokeObjectURL:()=>{}}});"
     ^ "const tgt=new EventTarget();"
     ^ "let imported=null;"
     ^ "const drop=await api.fsInstallDropImport(tgt,"
     ^ "{into:'dropped',onImport:r=>{imported=r}});"
     ^ "const ev=new Event('drop');"
     ^ "ev.dataTransfer={files:[mkUp('d.txt','dropdata')]};"
     ^ "tgt.dispatchEvent(ev);"
     ^ "await new Promise(r=>setTimeout(r,30));"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(exp.name+','+exp.size+','"
     ^ "+new TextDecoder().decode(exp.bytes)+','"
     ^ "+(exp.blob&&exp.blob.size)+','"
     ^ "+e1.includes('no such file')+','+clicked+','"
     ^ "+dl.size+','+drop.stats().drops+','"
     ^ "+drop.stats().imported+','"
     ^ "+imported.imported.join('|')+','"
     ^ "+new TextDecoder().decode(wf['dropped/d.txt']))")
    "out.txt,3,bye,3,true,out.txt,3,1,1,dropped/d.txt,dropdata";
  (* Cluster 46: lion 99121 seven probe groups on the
     cluster-45 import/export face.  External-added /
     external-modified import targets conflict at flush
     (overwrite import never silently covers external
     content); partial import reports imported/remaining
     and {resume:true} converges; caps recheck actual
     bytes serially; relative-path boundaries + NFC
     storage; export copy/mime-guess flag; download name
     sanitized + delayed revoke + anchor cleanup; drop
     files-only, once-only, uninstall detaches. *)
  check_glue "imp46 external conflict partial resume"
    xt44_src
    (shim_js ^ fake_handle_js ^ imp45_js
     ^ "const dir=mkDir('proj',"
     ^ "[['keep.txt',mkFile('keep.txt','keep')]]);"
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp46a',"
     ^ "indexedDB:mkIdb()});"
     ^ "await api.fsAuthorizeDirectory("
     ^ "{picker:async()=>dir});"
     ^ "dir._map.set('ext.txt',"
     ^ "mkFile('ext.txt','external'));"
     ^ "let e1='';try{await api.fsImportFiles("
     ^ "[mkUp('ext.txt','mine')])}"
     ^ "catch(e){e1=e.message}"
     ^ "const r=await api.fsImportFiles("
     ^ "[mkUp('ext.txt','mine')],{overwrite:true});"
     ^ "let e2='';try{await api.fsFlushAuthorized({})}"
     ^ "catch(e){e2=e.message}"
     ^ "const extBefore=dir._map.get('ext.txt')._get();"
     ^ "await api.fsFlushAuthorized({force:true});"
     ^ "dir._map.get('keep.txt')._setData('keep-ext-long');"
     ^ "const r2=await api.fsImportFiles("
     ^ "[mkUp('keep.txt','mine2')],{overwrite:true});"
     ^ "let e3='';try{await api.fsFlushAuthorized({})}"
     ^ "catch(e){e3=e.message}"
     ^ "const api2=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp46b'});"
     ^ "let boom=true;"
     ^ "const flaky={name:'f2.txt',size:2,"
     ^ "arrayBuffer:async()=>{if(boom)throw new Error("
     ^ "'read boom');return new TextEncoder()"
     ^ ".encode('f2').buffer}};"
     ^ "let perr=null;try{await api2.fsImportFiles("
     ^ "[mkUp('f1.txt','f1'),flaky,mkUp('f3.txt','f3')])}"
     ^ "catch(e){perr=e}"
     ^ "boom=false;"
     ^ "const rr=await api2.fsImportFiles("
     ^ "[mkUp('f1.txt','f1'),flaky,mkUp('f3.txt','f3')],"
     ^ "{resume:true});"
     ^ "const api3=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'q46',"
     ^ "fsQuotaBytes:50});"
     ^ "let qerr=null;try{await api3.fsImportFiles("
     ^ "[mkUp('a.txt','0123456789'),"
     ^ "mkUp('b.txt','0123456789')])}catch(e){qerr=e}"
     ^ "const wf3=api3.webFsFiles();"
     ^ "console.log(e1.includes('externally')+','"
     ^ "+r.externalConflicts.map(c=>c.reason).join('|')"
     ^ "+','+e2.includes('external-added')+','+extBefore"
     ^ "+','+dir._map.get('ext.txt')._get()+','"
     ^ "+r2.externalConflicts.map(c=>c.reason).join('|')"
     ^ "+','+e3.includes('conflict')+','"
     ^ "+dir._map.get('keep.txt')._get()+','"
     ^ "+perr.imported.join('|')+','"
     ^ "+perr.remaining.join('|')+','+perr.failed+','"
     ^ "+rr.skipped.join('|')+','+rr.imported.join('|')"
     ^ "+','+qerr.imported.join('|')+','"
     ^ "+('a.txt' in wf3)+','+('b.txt' in wf3))")
    "true,external-added,true,external,mine,external-modified,true,keep-ext-long,f1.txt,f2.txt|f3.txt,f2.txt,f1.txt,f2.txt|f3.txt,a.txt,true,false";
  check_glue "imp46 caps actual bytes path bounds nfc"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp46c'});"
     ^ "const lie={name:'lie.bin',size:1,"
     ^ "arrayBuffer:async()=>new TextEncoder()"
     ^ ".encode('123456').buffer};"
     ^ "let lerr=null;try{await api.fsImportFiles("
     ^ "[mkUp('ok.txt','ok'),lie],{maxFileBytes:4})}"
     ^ "catch(e){lerr=e}"
     ^ "const errs=[];"
     ^ "const attempt=async(f)=>{try{await api"
     ^ ".fsImportFiles(f);errs.push('no')}"
     ^ "catch(e){errs.push(e.message)}};"
     ^ "await attempt([{name:'nan.bin',size:NaN,"
     ^ "arrayBuffer:async()=>new ArrayBuffer(0)}]);"
     ^ "await attempt([mkUp('b.txt','x','a/../b.txt')]);"
     ^ "await attempt([mkUp('abs.txt','x','/abs.txt')]);"
     ^ "await attempt([mkUp('dir','', 'dir/')]);"
     ^ "const nfd='cafe\\u0301.txt';"
     ^ "const rn=await api.fsImportFiles("
     ^ "[mkUp(nfd,'cafe'),mkUp('zero.bin','')]);"
     ^ "await attempt([mkUp('caf\\u00e9.txt','x')]);"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(lerr.imported.join('|')+','"
     ^ "+lerr.message.includes('actual bytes')+','"
     ^ "+('lie.bin' in wf)+','"
     ^ "+errs.map(e=>e.includes('invalid size')"
     ^ "||e.includes('relative file path')"
     ^ "||e.includes('already exists')).join('|')+','"
     ^ "+rn.imported.join('|')+','"
     ^ "+Object.keys(wf).sort().join('|'))")
    "ok.txt,true,false,true|true|true|true|true,caf\195\169.txt|zero.bin,caf\195\169.txt|ok.txt|zero.bin";
  check_glue "imp46 export mime copy download sanitize"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp46d'});"
     ^ "await api.fsImportFiles([mkUp('a.md','hello'),"
     ^ "mkUp('b.xyz','zz')]);"
     ^ "const exp=await api.fsExportFile('a.md');"
     ^ "exp.bytes[0]=88;"
     ^ "const blobText=await exp.blob.text();"
     ^ "const exp2=await api.fsExportFile('a.md');"
     ^ "const exp3=await api.fsExportFile('b.xyz');"
     ^ "const exp4=await api.fsExportFile('a.md',"
     ^ "{type:'text/x-custom'});"
     ^ "let revoked=0,timerCb=null,removed=0,clicked=null;"
     ^ "const doc={body:{appendChild:()=>{}},"
     ^ "createElement:()=>({click(){clicked=this.download},"
     ^ "remove(){removed++}})};"
     ^ "const dl=await api.fsDownloadFile('a.md',"
     ^ "{name:'../../evil?.txt',document:doc,"
     ^ "URL:{createObjectURL:()=>'blob:x',"
     ^ "revokeObjectURL:()=>{revoked++}},"
     ^ "setTimeout:(cb,ms)=>{timerCb=cb;return{}}});"
     ^ "const revokedBefore=revoked;"
     ^ "timerCb();"
     ^ "let derr='';const doc2={body:{appendChild:()=>{}},"
     ^ "createElement:()=>({click(){throw new Error("
     ^ "'click boom')},remove(){removed++}})};"
     ^ "try{await api.fsDownloadFile('a.md',"
     ^ "{document:doc2,URL:{createObjectURL:()=>'blob:y',"
     ^ "revokeObjectURL:()=>{revoked++}},"
     ^ "setTimeout:(cb)=>{timerCb=cb;return{}}})}"
     ^ "catch(e){derr=e.message}"
     ^ "console.log(exp.type+','+exp.typeGuessed+','"
     ^ "+blobText+','"
     ^ "+new TextDecoder().decode(exp2.bytes)+','"
     ^ "+exp3.type+','+exp3.typeGuessed+','"
     ^ "+exp4.type+','+exp4.typeGuessed+','"
     ^ "+dl.name+','+clicked+','+revokedBefore+','"
     ^ "+revoked+','+derr+','+removed)")
    "text/markdown,true,hello,hello,application/octet-stream,false,text/x-custom,false,evil_.txt,evil_.txt,0,1,click boom,2";
  check_glue "imp46 drop files only once uninstall"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp46e'});"
     ^ "const tgt=new EventTarget();"
     ^ "const d1=await api.fsInstallDropImport(tgt,"
     ^ "{into:'drop'});"
     ^ "const d2=await api.fsInstallDropImport(tgt,"
     ^ "{into:'drop'});"
     ^ "const overText=new Event('dragover',"
     ^ "{cancelable:true});"
     ^ "overText.dataTransfer={types:['text/plain']};"
     ^ "tgt.dispatchEvent(overText);"
     ^ "const overFiles=new Event('dragover',"
     ^ "{cancelable:true});"
     ^ "overFiles.dataTransfer={types:['Files']};"
     ^ "tgt.dispatchEvent(overFiles);"
     ^ "const dropText=new Event('drop');"
     ^ "dropText.dataTransfer={types:['text/plain']};"
     ^ "tgt.dispatchEvent(dropText);"
     ^ "const dropEv=new Event('drop');"
     ^ "dropEv.dataTransfer={types:['Files'],"
     ^ "files:[mkUp('d.txt','dropdata')]};"
     ^ "tgt.dispatchEvent(dropEv);"
     ^ "await new Promise(r=>setTimeout(r,40));"
     ^ "d1.uninstall();d2.uninstall();"
     ^ "const dropEv2=new Event('drop');"
     ^ "dropEv2.dataTransfer={types:['Files'],"
     ^ "files:[mkUp('e.txt','edata')]};"
     ^ "tgt.dispatchEvent(dropEv2);"
     ^ "await new Promise(r=>setTimeout(r,40));"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(overText.defaultPrevented+','"
     ^ "+overFiles.defaultPrevented+','"
     ^ "+(d1.stats().ignored+d2.stats().ignored)+','"
     ^ "+(d1.stats().drops+d2.stats().drops)+','"
     ^ "+(d1.stats().imported+d2.stats().imported)+','"
     ^ "+(d1.stats().errors+d2.stats().errors)+','"
     ^ "+('drop/d.txt' in wf)+','+('drop/e.txt' in wf))")
    "false,true,1,1,1,0,true,false";
  (* Cluster 47: webkitGetAsEntry directory-drop
     recursion (cluster 45/46 disclosed residual).
     Entries win over dt.files, readEntries loops until
     an empty batch, empty dirs are preserved, entry /
     depth caps and traversal errors refuse the whole
     batch before anything is written. *)
  let entry47_js =
    "const mkEntryFile=(full,text)=>({isFile:true,"
    ^ "isDirectory:false,name:full.split('/').pop(),"
    ^ "fullPath:'/'+full,file:(ok)=>ok(mkUp("
    ^ "full.split('/').pop(),text))});"
    ^ "const mkEntryDir=(full,kids)=>({isFile:false,"
    ^ "isDirectory:true,name:full.split('/').pop(),"
    ^ "fullPath:'/'+full,createReader:()=>{"
    ^ "let i=0;return{readEntries:(ok)=>{"
    ^ "const b=kids.slice(i,i+1);i+=1;ok(b)}}}});"
  in
  check_glue "imp47 entry dir recursion empty dirs"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp47a'});"
     ^ "const tree=mkEntryDir('proj',["
     ^ "mkEntryFile('proj/a.txt','alpha'),"
     ^ "mkEntryDir('proj/sub',"
     ^ "[mkEntryFile('proj/sub/b.txt','beta')]),"
     ^ "mkEntryDir('proj/empty',[])]);"
     ^ "const dt={types:['Files'],"
     ^ "files:[mkUp('a.txt','DUPE')],"
     ^ "items:[{kind:'file',"
     ^ "webkitGetAsEntry:()=>tree},"
     ^ "{kind:'string',getAsString:()=>{}}]};"
     ^ "const r=await api.fsImportFiles(dt,{into:'in'});"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(r.imported.join('|')+','"
     ^ "+r.directories.join('|')+','"
     ^ "+new TextDecoder().decode(wf['in/proj/a.txt'])"
     ^ "+','+new TextDecoder().decode("
     ^ "wf['in/proj/sub/b.txt'])+','"
     ^ "+await (async()=>{try{await api"
     ^ ".fsExportFile('in/proj/empty');return false}"
     ^ "catch(e){return e.message"
     ^ ".includes('is a directory')}})()+','"
     ^ "+('in/a.txt' in wf))")
    "in/proj/a.txt|in/proj/sub/b.txt,in/proj|in/proj/empty|in/proj/sub,alpha,beta,true,false";
  check_glue "imp47 entry caps errors refuse batch"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp47b'});"
     ^ "const errs=[];"
     ^ "const attempt=async(f,o)=>{try{await api"
     ^ ".fsImportFiles(f,o);errs.push('no')}"
     ^ "catch(e){errs.push(e.message)}};"
     ^ "const tree=mkEntryDir('proj',["
     ^ "mkEntryFile('proj/a.txt','alpha'),"
     ^ "mkEntryFile('proj/b.txt','beta')]);"
     ^ "await attempt([tree],{maxEntries:2});"
     ^ "await attempt([tree],{maxDepth:1});"
     ^ "const bad={isFile:true,isDirectory:false,"
     ^ "name:'x.txt',fullPath:'/x.txt',"
     ^ "file:(ok,err)=>err(new Error('gone'))};"
     ^ "await attempt([mkEntryFile('ok.txt','ok'),bad],{});"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(errs.map(e=>e.includes('maxEntries')"
     ^ "||e.includes('maxDepth')"
     ^ "||e.includes('entry file() failed')).join('|')"
     ^ "+','+Object.keys(wf).length)")
    "true|true|true,0";
  check_glue "imp47 drop entry tree once"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp47c'});"
     ^ "const tgt=new EventTarget();"
     ^ "let imported=null;"
     ^ "const drop=await api.fsInstallDropImport(tgt,"
     ^ "{into:'dropped',onImport:r=>{imported=r}});"
     ^ "const tree=mkEntryDir('folder',["
     ^ "mkEntryFile('folder/d.txt','dropdata')]);"
     ^ "const ev=new Event('drop');"
     ^ "ev.dataTransfer={types:['Files'],"
     ^ "files:[mkUp('d.txt','DUPE')],"
     ^ "items:[{kind:'file',"
     ^ "webkitGetAsEntry:()=>tree}]};"
     ^ "tgt.dispatchEvent(ev);"
     ^ "await new Promise(r=>setTimeout(r,40));"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(drop.stats().drops+','"
     ^ "+drop.stats().imported+','"
     ^ "+drop.stats().errors+','"
     ^ "+imported.imported.join('|')+','"
     ^ "+new TextDecoder().decode("
     ^ "wf['dropped/folder/d.txt']))")
    "1,1,0,dropped/folder/d.txt,dropdata";
  (* Cluster 48 (lion 99225): mixed items -- an item
     whose webkitGetAsEntry() is null but getAsFile()
     yields a File must not vanish when a sibling item
     carries an entry; a file item yielding neither
     refuses loudly; same-name root directories merge
     disjoint files, duplicate targets still refuse. *)
  check_glue "imp48 mixed items fallback file"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp48a'});"
     ^ "const tree=mkEntryDir('proj',"
     ^ "[mkEntryFile('proj/a.txt','alpha')]);"
     ^ "const dt={types:['Files'],files:[],items:["
     ^ "{kind:'file',webkitGetAsEntry:()=>tree},"
     ^ "{kind:'file',webkitGetAsEntry:()=>null,"
     ^ "getAsFile:()=>mkUp('loose.txt','loose')},"
     ^ "{kind:'file',webkitGetAsEntry:()=>{"
     ^ "throw new Error('no entry')},"
     ^ "getAsFile:()=>mkUp('thrown.txt','thrown')},"
     ^ "{kind:'string',getAsString:()=>{}}]};"
     ^ "const r=await api.fsImportFiles(dt,{into:'in'});"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(r.imported.join('|')+','"
     ^ "+r.fallbackFiles.join('|')+','"
     ^ "+new TextDecoder().decode(wf['in/loose.txt'])"
     ^ "+','+new TextDecoder().decode("
     ^ "wf['in/thrown.txt']))")
    "in/proj/a.txt|in/loose.txt|in/thrown.txt,loose.txt|thrown.txt,loose,thrown";
  check_glue "imp48 unreadable item refuses batch"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp48b'});"
     ^ "const tree=mkEntryDir('proj',"
     ^ "[mkEntryFile('proj/a.txt','alpha')]);"
     ^ "let err='';try{await api.fsImportFiles("
     ^ "{types:['Files'],files:[],items:["
     ^ "{kind:'file',webkitGetAsEntry:()=>tree},"
     ^ "{kind:'file',webkitGetAsEntry:()=>null,"
     ^ "getAsFile:()=>null}]},{into:'in'})}"
     ^ "catch(e){err=e.message}"
     ^ "console.log(err.includes('neither entry nor File')"
     ^ "+','+Object.keys(api.webFsFiles()).length)")
    "true,0";
  check_glue "imp48 same-name roots merge dup refuses"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp48c'});"
     ^ "const t1=mkEntryDir('proj',"
     ^ "[mkEntryFile('proj/a.txt','alpha')]);"
     ^ "const t2=mkEntryDir('proj',"
     ^ "[mkEntryFile('proj/b.txt','beta'),"
     ^ "mkEntryDir('proj/empty',[])]);"
     ^ "const r=await api.fsImportFiles([t1,t2],"
     ^ "{into:'in'});"
     ^ "let err='';try{await api.fsImportFiles(["
     ^ "mkEntryDir('dup',[mkEntryFile('dup/x.txt','1')]),"
     ^ "mkEntryDir('dup',[mkEntryFile('dup/x.txt','2')])],"
     ^ "{into:'in2'})}catch(e){err=e.message}"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(r.imported.join('|')+','"
     ^ "+r.mergedDirectories.join('|')+','"
     ^ "+r.directories.join('|')+','"
     ^ "+err.includes('duplicate target')+','"
     ^ "+('in2/dup/x.txt' in wf))")
    "in/proj/a.txt|in/proj/b.txt,in/proj,in/proj|in/proj/empty,true,false";
  (* Cluster 49 (lion 99311 B/C/D): folded directory
     spellings canonicalize (existing wins, else
     first-seen) so proj/Proj truly merge; batch-internal
     file-vs-directory and parent-is-batch-file refuse
     whole-batch; empty/non-file items fall back to
     dt.files; depth cap covers fallback paths. *)
  check_glue "imp49 folded dirs canonical merge"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp49a'});"
     ^ "const r=await api.fsImportFiles(["
     ^ "mkEntryDir('proj',[mkEntryFile('proj/a.txt','alpha')]),"
     ^ "mkEntryDir('Proj',[mkEntryFile('Proj/b.txt','beta'),"
     ^ "mkEntryDir('Proj/empty',[])])],{into:'in'});"
     ^ "await api.fsImportFiles([mkEntryDir('Data',"
     ^ "[mkEntryFile('Data/x.txt','x')])],{into:'in'});"
     ^ "const r2=await api.fsImportFiles([mkEntryDir('data',"
     ^ "[mkEntryFile('data/y.txt','y')])],{into:'in'});"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(r.imported.join('|')+','"
     ^ "+r.directories.join('|')+','"
     ^ "+r.mergedDirectories.join('|')+','"
     ^ "+r2.imported.join('|')+','"
     ^ "+('in/Proj/b.txt' in wf)+','"
     ^ "+('in/data/y.txt' in wf))")
    "in/proj/a.txt|in/proj/b.txt,in/proj|in/proj/empty,in/proj,in/Data/y.txt,false,false";
  check_glue "imp49 batch file-vs-dir refuses empty items"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'imp49b'});"
     ^ "const errs=[];"
     ^ "const attempt=async(f,o)=>{try{await api"
     ^ ".fsImportFiles(f,o);errs.push('no')}"
     ^ "catch(e){errs.push(e.message)}};"
     ^ "await attempt([mkEntryFile('proj','f'),"
     ^ "mkEntryDir('proj',[mkEntryFile('proj/x.txt','x')])],"
     ^ "{into:'a'});"
     ^ "await attempt([mkUp('a','1'),"
     ^ "mkUp('b.txt','2','a/b.txt')],{into:'b'});"
     ^ "await attempt([mkUp('c.txt','3','x/y/c.txt')],"
     ^ "{into:'c',maxDepth:2});"
     ^ "await attempt({types:['Files'],files:[],items:["
     ^ "{kind:'file',webkitGetAsEntry:()=>null,"
     ^ "getAsFile:()=>mkUp('deep.txt','d','x/y/deep.txt')}]},"
     ^ "{into:'d',maxDepth:2});"
     ^ "const r1=await api.fsImportFiles({types:['Files'],"
     ^ "items:[],files:[mkUp('loose.txt','loose')]},"
     ^ "{into:'e'});"
     ^ "const r2=await api.fsImportFiles({types:['Files'],"
     ^ "items:[{kind:'string',getAsString:()=>{}}],"
     ^ "files:[mkUp('loose2.txt','loose2')]},"
     ^ "{into:'e'});"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(errs.map(e=>e.includes('directory in this batch')"
     ^ "||e.includes('file in this batch')"
     ^ "||e.includes('maxDepth')).join('|')+','"
     ^ "+r1.imported.join('|')+','+r2.imported.join('|')+','"
     ^ "+Object.keys(wf).filter(k=>k.startsWith('a/')"
     ^ "||k.startsWith('b/')||k.startsWith('c/')"
     ^ "||k.startsWith('d/')).length)")
    "true|true|true|true,e/loose.txt,e/loose2.txt,0";
  (* Cluster 49: ZIP whole-directory export/import.
     Stored write with CRC + UTF-8 names; stored/deflate
     read, size+CRC verified before import, zip-slip /
     symlink / corrupt refuse whole-archive; import
     reuses fsImportFiles preflight. *)
  let zip49_js = {|
const crc49=(bytes)=>{let c=0xffffffff;
 for(let i=0;i<bytes.length;i++){c^=bytes[i];
  for(let k=0;k<8;k++)c=c&1?0xedb88320^(c>>>1):c>>>1;}
 return (c^0xffffffff)>>>0;};
const mkZip49=async(list)=>{
 const enc=new TextEncoder();const chunks=[];
 const central=[];let offset=0;
 for(const e of list){
  const name=enc.encode(e.name);
  const raw=typeof e.data==='string'
    ?enc.encode(e.data):(e.data||new Uint8Array(0));
  let comp=raw;const method=e.method||0;
  if(method===8){const st=new Blob([raw]).stream()
    .pipeThrough(new CompressionStream('deflate-raw'));
   comp=new Uint8Array(await new Response(st)
    .arrayBuffer());}
  const crc=e.crc!==undefined?e.crc:crc49(raw);
  const local=new DataView(new ArrayBuffer(30));
  local.setUint32(0,0x04034b50,true);
  local.setUint16(4,20,true);
  local.setUint16(6,0x0800,true);
  local.setUint16(8,method,true);
  local.setUint32(14,crc,true);
  local.setUint32(18,comp.length,true);
  local.setUint32(22,raw.length,true);
  local.setUint16(26,name.length,true);
  chunks.push(new Uint8Array(local.buffer),name,comp);
  const cen=new DataView(new ArrayBuffer(46));
  cen.setUint32(0,0x02014b50,true);
  cen.setUint16(4,0x0314,true);
  cen.setUint16(6,20,true);
  cen.setUint16(8,0x0800,true);
  cen.setUint16(10,method,true);
  cen.setUint32(16,crc,true);
  cen.setUint32(20,comp.length,true);
  cen.setUint32(24,raw.length,true);
  cen.setUint16(28,name.length,true);
  cen.setUint32(38,(((e.mode!==undefined?e.mode:0o100644))<<16),true);
  cen.setUint32(42,offset,true);
  central.push(new Uint8Array(cen.buffer),name);
  offset+=30+name.length+comp.length;}
 let cs=0;for(const c of central)cs+=c.length;
 const end=new DataView(new ArrayBuffer(22));
 end.setUint32(0,0x06054b50,true);
 end.setUint16(8,list.length,true);
 end.setUint16(10,list.length,true);
 end.setUint32(12,cs,true);
 end.setUint32(16,offset,true);
 const out=new Uint8Array(offset+cs+22);let at=0;
 for(const c of chunks.concat(central)){
  out.set(c,at);at+=c.length;}
 out.set(new Uint8Array(end.buffer),at);
 return out;};
|} in
  check_glue "zip49 export import roundtrip download"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js ^ zip49_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'zip49a'});"
     ^ "await api.fsImportFiles([mkEntryDir('proj',["
     ^ "mkEntryFile('proj/a.txt','alpha'),"
     ^ "mkEntryDir('proj/sub',"
     ^ "[mkEntryFile('proj/sub/b.txt','beta')]),"
     ^ "mkEntryDir('proj/empty',[])])],{into:'in'});"
     ^ "const z=await api.fsExportZip('in/proj');"
     ^ "const z2=await api.fsExportZip('in/proj',"
     ^ "{includeRoot:false});"
     ^ "const r=await api.fsImportZip(z.bytes,"
     ^ "{into:'restored'});"
     ^ "let dlName='';let clicked='';"
     ^ "const dl=await api.fsDownloadZip('in/proj',{"
     ^ "document:{createElement:()=>({click(){"
     ^ "clicked=this.download},remove(){}}),"
     ^ "body:{appendChild(){}}},"
     ^ "URL:{createObjectURL:()=>'blob:x',"
     ^ "revokeObjectURL(){}},"
     ^ "setTimeout:(cb)=>({})});"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(z.name+','+z.type+','"
     ^ "+z.files.join('|')+','"
     ^ "+z.directories.join('|')+','+z.totalBytes+','"
     ^ "+z2.files.join('|')+','"
     ^ "+r.imported.join('|')+','+r.zipEntries+','"
     ^ "+new TextDecoder().decode("
     ^ "wf['restored/proj/sub/b.txt'])+','"
     ^ "+dl.name+','+clicked+','+dl.files)")
    "proj.zip,application/zip,proj/a.txt|proj/sub/b.txt,proj|proj/empty|proj/sub,9,a.txt|sub/b.txt,restored/proj/a.txt|restored/proj/sub/b.txt,5,beta,proj.zip,proj.zip,2";
  check_glue "zip49 deflate slip symlink corrupt refuse"
    xt44_src
    (shim_js ^ imp45_js ^ zip49_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'zip49b'});"
     ^ "const def=await mkZip49([{name:'d.txt',"
     ^ "data:'hello deflate hello deflate',method:8},"
     ^ "{name:'s.txt',data:'stored'}]);"
     ^ "const r=await api.fsImportZip(def,{into:'z'});"
     ^ "const errs=[];"
     ^ "const attempt=async(z,o)=>{try{await api"
     ^ ".fsImportZip(z,o);errs.push('no')}"
     ^ "catch(e){errs.push(e.message)}};"
     ^ "await attempt(await mkZip49([{name:'../evil.txt',"
     ^ "data:'x'}]),{into:'z2'});"
     ^ "await attempt(await mkZip49([{name:'/abs.txt',"
     ^ "data:'x'}]),{into:'z2'});"
     ^ "await attempt(await mkZip49([{name:'link',"
     ^ "data:'../../etc/passwd',mode:0o120777}]),{into:'z2'});"
     ^ "await attempt(await mkZip49([{name:'bad.txt',"
     ^ "data:'data',crc:12345}]),{into:'z2'});"
     ^ "await attempt(new Uint8Array([1,2,3]),{});"
     ^ "await attempt(def,{into:'z3',maxTotalBytes:4});"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(r.imported.join('|')+','"
     ^ "+new TextDecoder().decode(wf['z/d.txt'])+','"
     ^ "+errs.map(e=>e.includes('zip-slip')"
     ^ "||e.includes('symlink')||e.includes('CRC-32')"
     ^ "||e.includes('too small')"
     ^ "||e.includes('maxTotalBytes')).join('|')+','"
     ^ "+Object.keys(wf).filter(k=>k.startsWith('z2/')"
     ^ "||k.startsWith('z3/')).length)")
    "z/d.txt|z/s.txt,hello deflate hello deflate,true|true|true|true|true|true,0";
  (* Cluster 51: streaming inflate count-as-you-read
     (komodo 99372 declared-small / actual-huge peak),
     ZIP export {compress:true}, import cap validation. *)
  let zip51_js = {|
const mkZip51=async(list)=>{
 const enc=new TextEncoder();const chunks=[];
 const central=[];let offset=0;
 for(const e of list){
  const name=enc.encode(e.name);
  const raw=typeof e.data==='string'
    ?enc.encode(e.data):(e.data||new Uint8Array(0));
  let comp=raw;const method=e.method||0;
  if(method===8){const st=new Blob([raw]).stream()
    .pipeThrough(new CompressionStream('deflate-raw'));
   comp=new Uint8Array(await new Response(st)
    .arrayBuffer());}
  const declared=e.declared!==undefined
    ?e.declared:raw.length;
  const crc=e.crc!==undefined?e.crc:crc49(raw);
  const local=new DataView(new ArrayBuffer(30));
  local.setUint32(0,0x04034b50,true);
  local.setUint16(4,20,true);
  local.setUint16(6,0x0800,true);
  local.setUint16(8,method,true);
  local.setUint32(14,crc,true);
  local.setUint32(18,comp.length,true);
  local.setUint32(22,declared,true);
  local.setUint16(26,name.length,true);
  chunks.push(new Uint8Array(local.buffer),name,comp);
  const cen=new DataView(new ArrayBuffer(46));
  cen.setUint32(0,0x02014b50,true);
  cen.setUint16(4,0x0314,true);
  cen.setUint16(6,20,true);
  cen.setUint16(8,0x0800,true);
  cen.setUint16(10,method,true);
  cen.setUint32(16,crc,true);
  cen.setUint32(20,comp.length,true);
  cen.setUint32(24,declared,true);
  cen.setUint16(28,name.length,true);
  cen.setUint32(38,((e.mode||0o100644)<<16),true);
  cen.setUint32(42,offset,true);
  central.push(new Uint8Array(cen.buffer),name);
  offset+=30+name.length+comp.length;}
 let cs=0;for(const c of central)cs+=c.length;
 const end=new DataView(new ArrayBuffer(22));
 end.setUint32(0,0x06054b50,true);
 end.setUint16(8,list.length,true);
 end.setUint16(10,list.length,true);
 end.setUint32(12,cs,true);
 end.setUint32(16,offset,true);
 const out=new Uint8Array(offset+cs+22);let at=0;
 for(const c of chunks.concat(central)){
  out.set(c,at);at+=c.length;}
 out.set(new Uint8Array(end.buffer),at);
 return out;};
|} in
  check_glue "zip51 streaming abort declared-small huge"
    xt44_src
    (shim_js ^ imp45_js ^ zip49_js ^ zip51_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'zip51a'});"
     ^ "const huge=new Uint8Array(4194304);"
     ^ "const lie=await mkZip51([{name:'bomb.bin',"
     ^ "data:huge,method:8,declared:10}]);"
     ^ "let err='';try{await api.fsImportZip(lie,"
     ^ "{into:'z'})}catch(e){err=e.message}"
     ^ "const m=err.match(/streaming abort at (\\d+)"
     ^ " bytes seen/);"
     ^ "const seen=m?Number(m[1]):-1;"
     ^ "const storedLie=await mkZip51([{name:'s.bin',"
     ^ "data:'0123456789abcdef',declared:4}]);"
     ^ "let err2='';try{await api.fsImportZip(storedLie,"
     ^ "{into:'z'})}catch(e){err2=e.message}"
     ^ "const okZip=await mkZip51([{name:'ok.txt',"
     ^ "data:'streaming crc ok streaming crc ok',"
     ^ "method:8}]);"
     ^ "const r=await api.fsImportZip(okZip,{into:'z'});"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(err.includes('past declared 10')"
     ^ "+','+(seen>10&&seen<1048576)+','"
     ^ "+err2.includes('past declared 4')+','"
     ^ "+r.imported.join('|')+','"
     ^ "+new TextDecoder().decode(wf['z/ok.txt'])+','"
     ^ "+Object.keys(wf).filter(k=>k.includes('bomb')"
     ^ "||k.includes('s.bin')).length)")
    "true,true,true,z/ok.txt,streaming crc ok streaming crc ok,0";
  check_glue "zip51 export compress roundtrip download"
    xt44_src
    (shim_js ^ imp45_js ^ entry47_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'zip51b'});"
     ^ "const big='abcdefgh'.repeat(16384);"
     ^ "await api.fsImportFiles([mkEntryDir('proj',["
     ^ "mkEntryFile('proj/big.txt',big),"
     ^ "mkEntryFile('proj/tiny.txt','x')])],{into:'in'});"
     ^ "const stored=await api.fsExportZip('in/proj');"
     ^ "const z=await api.fsExportZip('in/proj',"
     ^ "{compress:true});"
     ^ "const r=await api.fsImportZip(z.bytes,"
     ^ "{into:'restored'});"
     ^ "let clicked='';"
     ^ "const dl=await api.fsDownloadZip('in/proj',{"
     ^ "compress:true,"
     ^ "document:{createElement:()=>({click(){"
     ^ "clicked=this.download},remove(){}}),"
     ^ "body:{appendChild(){}}},"
     ^ "URL:{createObjectURL:()=>'blob:x',"
     ^ "revokeObjectURL(){}},"
     ^ "setTimeout:(cb)=>({})});"
     ^ "const wf=api.webFsFiles();"
     ^ "const back=new TextDecoder().decode("
     ^ "wf['restored/proj/big.txt']);"
     ^ "console.log(stored.compressedFiles+','"
     ^ "+z.compressedFiles+','+(z.size*4<stored.size)"
     ^ "+','+r.imported.join('|')+','+(back===big)"
     ^ "+','+dl.name+','+clicked+','"
     ^ "+dl.compressedFiles)")
    "0,1,true,restored/proj/big.txt|restored/proj/tiny.txt,true,proj.zip,proj.zip,1";
  check_glue "zip51 import caps validated crc stream"
    xt44_src
    (shim_js ^ imp45_js ^ zip49_js ^ zip51_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'zip51c'});"
     ^ "const good=await mkZip51([{name:'a.txt',"
     ^ "data:'hello',method:8}]);"
     ^ "const errs=[];"
     ^ "const attempt=async(z,o)=>{try{await api"
     ^ ".fsImportZip(z,o);errs.push('no')}"
     ^ "catch(e){errs.push(e.message)}};"
     ^ "await attempt(good,{maxFileBytes:NaN});"
     ^ "await attempt(good,{maxTotalBytes:-1});"
     ^ "await attempt(good,{maxFiles:1.5});"
     ^ "await attempt(await mkZip51([{name:'b.txt',"
     ^ "data:'hello deflate hello',method:8,crc:999}]),"
     ^ "{into:'z'});"
     ^ "const trunc=good.slice();"
     ^ "trunc[40]^=0xff;"
     ^ "await attempt(trunc,{into:'z'});"
     ^ "const wf=api.webFsFiles();"
     ^ "console.log(errs.map(e=>e.includes("
     ^ "'non-negative integer')||e.includes('CRC-32')"
     ^ "||e.includes('nothing imported')).join('|')"
     ^ "+','+Object.keys(wf).length)")
    "true|true|true|true|true,0";
  (* Cluster 52: mtime preservation -- import keeps
     File.lastModified (simulated format stays readable
     for pre-52 values), export/zip carry it back,
     resume converges metadata, invalid stamps ignored. *)
  check_glue "mt52 import preserve export old-format"
    xt44_src
    (shim_js ^ imp45_js
     ^ "shim.setItem('sa-fs:mt52a|old.txt',"
     ^ "'f:'+btoa('old'));"
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'mt52a'});"
     ^ "const T=1700000000000;"
     ^ "const r=await api.fsImportFiles([Object.assign("
     ^ "mkUp('a.txt','alpha'),{lastModified:T})],"
     ^ "{into:'in'});"
     ^ "const exp=api.fsExportFile('in/a.txt');"
     ^ "const old=api.fsExportFile('old.txt');"
     ^ "await api.fsImportFiles([Object.assign("
     ^ "mkUp('b.txt','beta'),{lastModified:T})],"
     ^ "{into:'in',preserveMtime:false});"
     ^ "const expB=api.fsExportFile('in/b.txt');"
     ^ "console.log((r.mtimes['in/a.txt']===T)+','"
     ^ "+exp.lastModified+','"
     ^ "+(exp.file&&exp.file.lastModified)+','"
     ^ "+old.lastModified+','"
     ^ "+new TextDecoder().decode(old.bytes)+','"
     ^ "+(expB.lastModified>T))")
    "true,1700000000000,1700000000000,null,old,true";
  check_glue "mt52 zip mtime roundtrip date override"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'mt52b'});"
     ^ "const T=new Date(2020,0,2,3,4,6).getTime();"
     ^ "await api.fsImportFiles([Object.assign("
     ^ "mkUp('a.txt','alpha'),{lastModified:T})],"
     ^ "{into:'proj'});"
     ^ "const z=await api.fsExportZip('proj');"
     ^ "const r=await api.fsImportZip(z.bytes,"
     ^ "{into:'restored'});"
     ^ "const back=api.fsExportFile("
     ^ "'restored/proj/a.txt');"
     ^ "const D=new Date(2021,5,7,8,9,10);"
     ^ "const z2=await api.fsExportZip('proj',"
     ^ "{date:D});"
     ^ "await api.fsImportZip(z2.bytes,{into:'r2'});"
     ^ "const back2=api.fsExportFile('r2/proj/a.txt');"
     ^ "console.log((r.mtimes['restored/proj/a.txt']"
     ^ "===T)+','+(back.lastModified===T)+','"
     ^ "+(back2.lastModified===D.getTime()))")
    "true,true,true";
  check_glue "mt52 resume converge invalid stamp"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'mt52c'});"
     ^ "const T1=1600000000000,T2=1700000000000;"
     ^ "await api.fsImportFiles([Object.assign("
     ^ "mkUp('a.txt','alpha'),{lastModified:T1})],"
     ^ "{into:'in'});"
     ^ "const r=await api.fsImportFiles([Object.assign("
     ^ "mkUp('a.txt','alpha'),{lastModified:T2})],"
     ^ "{into:'in',resume:true});"
     ^ "const exp=api.fsExportFile('in/a.txt');"
     ^ "const r2=await api.fsImportFiles([Object.assign("
     ^ "mkUp('bad.txt','x'),{lastModified:NaN}),"
     ^ "Object.assign(mkUp('neg.txt','y'),"
     ^ "{lastModified:-5})],{into:'in'});"
     ^ "const bad=api.fsExportFile('in/bad.txt');"
     ^ "console.log(r.skipped.join('|')+','"
     ^ "+r.mtimeUpdated.join('|')+','"
     ^ "+exp.lastModified+','"
     ^ "+Object.keys(r2.mtimes).length+','"
     ^ "+(bad.lastModified>T2))")
    "in/a.txt,in/a.txt,1700000000000,0,true";
  (* Cluster 53: unix mode preservation -- import keeps
     File.mode (zip external attrs), simulated f2:/d2:
     values stay readable alongside pre-53 shapes,
     fsStat/fsChmod faces, resume converges mode. *)
  check_glue "md53 import mode stat chmod old-format"
    xt44_src
    (shim_js ^ imp45_js
     ^ "shim.setItem('sa-fs:md53a|old.txt',"
     ^ "'f:'+btoa('old'));"
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'md53a',"
     ^ "webFsFiles:{'seed.sh':{text:'#!/bin/sh',"
     ^ "mode:0o755}}});"
     ^ "const r=await api.fsImportFiles([Object.assign("
     ^ "mkUp('run.sh','echo hi'),{mode:0o751})],"
     ^ "{into:'in'});"
     ^ "const st=api.fsStat('in/run.sh');"
     ^ "const exp=api.fsExportFile('in/run.sh');"
     ^ "const ch=api.fsChmod('in/run.sh',0o600);"
     ^ "await api.fsImportFiles([Object.assign("
     ^ "mkUp('b.sh','x'),{mode:0o777})],"
     ^ "{into:'in',preserveMode:false});"
     ^ "await api.fsImportFiles([Object.assign("
     ^ "mkUp('bad.sh','y'),{mode:99999})],{into:'in'});"
     ^ "let chmodErr='';try{api.fsChmod('in/run.sh',-1)}"
     ^ "catch(e){chmodErr=e.message}"
     ^ "console.log((r.modes['in/run.sh']===0o751)+','"
     ^ "+st.mode.toString(8)+','+st.executable+','"
     ^ "+exp.mode.toString(8)+','"
     ^ "+ch.appliedTo+','+ch.flushApplies+','"
     ^ "+api.fsStat('in/run.sh').mode.toString(8)+','"
     ^ "+api.fsStat('in/b.sh').mode+','"
     ^ "+api.fsStat('in/bad.sh').mode+','"
     ^ "+api.fsStat('old.txt').mode+','"
     ^ "+api.fsStat('seed.sh').mode.toString(8)+','"
     ^ "+api.fsStat('nope.txt')+','"
     ^ "+chmodErr.includes('0..0o7777'))")
    "true,751,true,751,simulated,true,600,null,null,null,755,null,true";
  check_glue "md53 zip mode roundtrip dir dos-null"
    xt44_src
    (shim_js ^ imp45_js ^ zip49_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'md53b'});"
     ^ "const z=await mkZip49(["
     ^ "{name:'proj/',data:'',mode:0o40750},"
     ^ "{name:'proj/run.sh',data:'echo',mode:0o100755},"
     ^ "{name:'proj/doc.txt',data:'doc',mode:0o100640}]);"
     ^ "const r=await api.fsImportZip(z,{into:'in'});"
     ^ "const z2=await api.fsExportZip('in');"
     ^ "await api.fsImportZip(z2.bytes,{into:'restored'});"
     ^ "const dos=await mkZip49([{name:'dos.txt',"
     ^ "data:'d',mode:0}]);"
     ^ "await api.fsImportZip(dos,{into:'dos'});"
     ^ "console.log(api.fsStat('in/proj').mode.toString(8)"
     ^ "+','+api.fsStat('in/proj/run.sh')"
     ^ ".mode.toString(8)+','"
     ^ "+(r.modes['in/proj/run.sh']===0o755)+','"
     ^ "+api.fsStat('restored/in/proj').mode.toString(8)"
     ^ "+','+api.fsStat('restored/in/proj/run.sh')"
     ^ ".mode.toString(8)+','"
     ^ "+api.fsStat('restored/in/proj/doc.txt')"
     ^ ".mode.toString(8)+','"
     ^ "+api.fsStat('dos/dos.txt').mode)")
    "750,755,true,750,755,640,null";
  check_glue "md53 resume converge mode invalid"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'md53c'});"
     ^ "await api.fsImportFiles([Object.assign("
     ^ "mkUp('a.sh','echo'),{mode:0o644})],{into:'in'});"
     ^ "const r=await api.fsImportFiles([Object.assign("
     ^ "mkUp('a.sh','echo'),{mode:0o755})],"
     ^ "{into:'in',resume:true});"
     ^ "const r2=await api.fsImportFiles([Object.assign("
     ^ "mkUp('a.sh','echo'),{mode:0o755})],"
     ^ "{into:'in',resume:true});"
     ^ "console.log(r.skipped.join('|')+','"
     ^ "+r.modeUpdated.join('|')+','"
     ^ "+api.fsStat('in/a.sh').mode.toString(8)+','"
     ^ "+r2.modeUpdated.length)")
    "in/a.sh,in/a.sh,755,0";
  (* Cluster 54: fsWatch -- in-page create/modify/
     chmod/delete events from import + program write,
     path/recursive filtering, throwing-callback
     isolation, unsubscribe, cross-tab storage events. *)
  check_glue "wt54 watch import chmod program-write delete"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'wt54a'});"
     ^ "const ev=[];"
     ^ "const h=api.fsWatch(e=>ev.push(e.type+':'+e.path"
     ^ "+':'+e.source+':'+e.size));"
     ^ "await api.fsImportFiles([mkUp('a.txt','alpha'),"
     ^ "mkUp('b.txt','beta','sub/b.txt')],{into:'in'});"
     ^ "api.fsChmod('in/a.txt',0o600);"
     ^ "api.instance.exports.write_keep_long();"
     ^ "api.instance.exports.write_keep_long();"
     ^ "await api.fsImportFiles([mkUp('a.txt','ALPHA!')],"
     ^ "{into:'in',overwrite:true});"
     ^ "console.log(ev.join('|'))")
    ("create:in:local:0|create:in/a.txt:local:5"
     ^ "|create:in/sub:local:0|create:in/sub/b.txt:local:4"
     ^ "|chmod:in/a.txt:local:5"
     ^ "|create:keep.txt:local:9|modify:keep.txt:local:9"
     ^ "|modify:in/a.txt:local:6");
  check_glue "wt54 watch filter errors unsubscribe escape"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'wt54b'});"
     ^ "const ev=[];"
     ^ "const bad=api.fsWatch(()=>{throw new Error('x')});"
     ^ "const sub=api.fsWatch(e=>ev.push(e.type+':'+e.path),"
     ^ "{path:'in/sub',storageEvents:false});"
     ^ "const exact=api.fsWatch(e=>ev.push('E:'+e.path),"
     ^ "{path:'in',recursive:false,storageEvents:false});"
     ^ "await api.fsImportFiles([mkUp('a.txt','a'),"
     ^ "mkUp('b.txt','b','sub/b.txt')],{into:'in'});"
     ^ "const un1=sub.unsubscribe(),un2=sub.unsubscribe();"
     ^ "await api.fsImportFiles([mkUp('c.txt','c')],"
     ^ "{into:'in/sub'});"
     ^ "let esc='';try{api.fsWatch(()=>{},{path:'../x'})}"
     ^ "catch(e){esc=e.message}"
     ^ "let nocb='';try{api.fsWatch(1)}"
     ^ "catch(e){nocb=e.message}"
     ^ "console.log(ev.join('|')+','+bad.errors+','"
     ^ "+un1+','+un2+','+esc.includes('escapes')+','"
     ^ "+nocb.includes('callback'))")
    ("E:in|create:in/sub|create:in/sub/b.txt,5,true,false,true,true");
  check_glue "wt54 watch storage cross-tab quota-silent"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const ls=new Set();"
     ^ "const target={addEventListener:(t,f)=>ls.add(f),"
     ^ "removeEventListener:(t,f)=>ls.delete(f)};"
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'wt54c',"
     ^ "fsQuotaBytes:200});"
     ^ "const ev=[];"
     ^ "const h=api.fsWatch(e=>ev.push(e.type+':'+e.path"
     ^ "+':'+e.source),{eventTarget:target});"
     ^ "const fire=(key,oldValue,newValue)=>"
     ^ "ls.forEach(f=>f({key,oldValue,newValue}));"
     ^ "fire('sa-fs:wt54c|other.txt',null,'f:'+btoa('hi'));"
     ^ "fire('sa-fs:wt54c|other.txt','f:'+btoa('hi'),"
     ^ "'f:'+btoa('hello'));"
     ^ "fire('sa-fs:wt54c|other.txt','f:'+btoa('hello'),null);"
     ^ "fire('sa-fs:other|nope.txt',null,'f:'+btoa('x'));"
     ^ "let quota='';try{await api.fsImportFiles("
     ^ "[mkUp('big.txt','x'.repeat(500))],{into:'in'})}"
     ^ "catch(e){quota=e.message}"
     ^ "h.unsubscribe();"
     ^ "fire('sa-fs:wt54c|late.txt',null,'f:'+btoa('y'));"
     ^ "console.log(ev.join('|')+','+ls.size+','"
     ^ "+quota.includes('quota'))")
    ("create:other.txt:storage|modify:other.txt:storage"
     ^ "|delete:other.txt:storage|create:in:local,0,true");
  (* Cluster 55: lion 99556 watch three points
     (rename single event, folded/nonexistent path
     filter, opt-in coalesce + per-subscription
     errors) and symlink simulated layer + zip
     roundtrip. *)
  let wt55_src = {|
@const A = utf8:"Proj/a.txt"
@const B = utf8:"Proj/b.txt"
@const T = utf8:"tmp.txt"
@extern sa_fs_rename(&from: ptr, from_len: u64, &to: ptr, to_len: u64) -> i32
@extern sa_fs_remove_file(&path: ptr, path_len: u64) -> i32
@rename_it() -> i32:
L_ENTRY:
    st = call @sa_fs_rename(&A, 10, &B, 10)
    return st
@remove_tmp() -> i32:
L_ENTRY:
    st = call @sa_fs_remove_file(&T, 7)
    return st
|} in
  check_glue "wt55 watch rename fold nonexist coalesce"
    wt55_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'wt55a'});"
     ^ "const ev=[];let both='';"
     ^ "const h=api.fsWatch(e=>{ev.push(e.type+':'+e.path"
     ^ "+(e.oldPath?'<'+e.oldPath:''));"
     ^ "if(e.type==='rename')both="
     ^ "(api.fsStat('Proj/a.txt')===null)+','"
     ^ "+(api.fsStat('Proj/b.txt')!==null)},"
     ^ "{path:'PROJ',storageEvents:false});"
     ^ "await api.fsImportFiles([mkUp('a.txt','alpha')],"
     ^ "{into:'Proj'});"
     ^ "const rc=api.instance.exports.rename_it();"
     ^ "const cev=[];"
     ^ "const ch=api.fsWatch(e=>cev.push(e.type+':'+e.path),"
     ^ "{coalesceMs:60000,storageEvents:false});"
     ^ "await api.fsImportFiles([mkUp('tmp.txt','t')],{});"
     ^ "api.instance.exports.remove_tmp();"
     ^ "await api.fsImportFiles([mkUp('c.txt','1')],{});"
     ^ "await api.fsImportFiles([mkUp('c.txt','22')],"
     ^ "{overwrite:true});"
     ^ "api.fsChmod('c.txt',0o600);"
     ^ "const pend=ch.pending,coal=ch.coalesced;"
     ^ "const flushed=ch.flush();"
     ^ "const bad1=api.fsWatch(()=>{throw new Error('x')},"
     ^ "{storageEvents:false});"
     ^ "const bad2=api.fsWatch(()=>{throw new Error('y')},"
     ^ "{storageEvents:false});"
     ^ "api.fsChmod('c.txt',0o644);bad1.unsubscribe();"
     ^ "api.fsChmod('c.txt',0o600);"
     ^ "console.log(ev.join('|')+','+both+','+rc+','"
     ^ "+cev.join('|')+','+pend+','+coal+','+flushed"
     ^ "+','+bad1.errors+','+bad2.errors)")
    ("create:Proj|create:Proj/a.txt"
     ^ "|rename:Proj/b.txt<Proj/a.txt,true,true,0,"
     ^ "create:c.txt,1,3,1,1,2");
  let lk55_src = {|
@const P = utf8:"d/link"
@const DATA = utf8:"DATA2"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@write_link() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&P, 6, &DATA, 5)
    return st
|} in
  check_glue "lk55 symlink follow lstat write-through loop"
    lk55_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'lk55a'});"
     ^ "await api.fsImportFiles([mkUp('real.txt','data')],"
     ^ "{into:'d'});"
     ^ "api.fsSymlink('real.txt','d/link');"
     ^ "api.fsSymlink('d','dlink');"
     ^ "api.fsSymlink('nowhere.txt','dangling');"
     ^ "api.fsSymlink('loop2','loop1');"
     ^ "api.fsSymlink('loop1','loop2');"
     ^ "const exp=api.fsExportFile('d/link');"
     ^ "const viaDir=api.fsExportFile('dlink/real.txt');"
     ^ "const rl=api.fsReadlink('d/link');"
     ^ "const lst=api.fsLstat('d/link').symlink;"
     ^ "const fst=api.fsStat('d/link').symlink;"
     ^ "api.instance.exports.write_link();"
     ^ "const through=new TextDecoder().decode("
     ^ "api.fsExportFile('d/real.txt').bytes);"
     ^ "const stillLink=api.fsLstat('d/link').symlink;"
     ^ "await api.fsImportFiles([mkUp('link','DATA3')],"
     ^ "{into:'d',overwrite:true});"
     ^ "let esc='';try{api.fsSymlink('../x','e')}"
     ^ "catch(e){esc=e.message}"
     ^ "let abs='';try{api.fsSymlink('/etc/passwd','e2')}"
     ^ "catch(e){abs=e.message}"
     ^ "let notlink='';try{api.fsReadlink('d/real.txt')}"
     ^ "catch(e){notlink=e.message}"
     ^ "console.log(rl+','+lst+','+fst+','"
     ^ "+new TextDecoder().decode(exp.bytes)+','"
     ^ "+exp.symlink+','+exp.target+','"
     ^ "+new TextDecoder().decode(viaDir.bytes)+','"
     ^ "+through+','+stillLink+','"
     ^ "+new TextDecoder().decode("
     ^ "api.fsExportFile('d/link').bytes)+','"
     ^ "+api.fsLstat('d/link').symlink+','"
     ^ "+new TextDecoder().decode("
     ^ "api.fsExportFile('d/real.txt').bytes)+','"
     ^ "+(api.fsStat('dangling')===null)+','"
     ^ "+api.fsLstat('dangling').target+','"
     ^ "+(api.fsStat('loop1')===null)+','"
     ^ "+esc.includes('escapes')+','"
     ^ "+abs.includes('relative')+','"
     ^ "+notlink.includes('not a symlink'))")
    ("real.txt,true,false,data,true,real.txt,data,"
     ^ "DATA2,true,DATA3,false,DATA2,true,nowhere.txt,"
     ^ "true,true,true,true");
  check_glue "lk55 zip symlink roundtrip resume"
    xt44_src
    (shim_js ^ imp45_js
     ^ "const api=await instantiateSaWasm(bytes,{},"
     ^ "['cap_fs'],{localStorage:shim,fsRoot:'lk55b'});"
     ^ "await api.fsImportFiles([mkUp('real.txt','data')],"
     ^ "{into:'proj'});"
     ^ "api.fsSymlink('real.txt','proj/link');"
     ^ "const z=api.fsExportZip('proj');"
     ^ "const r=await api.fsImportZip(z.bytes,"
     ^ "{into:'restored'});"
     ^ "const r2=await api.fsImportZip(z.bytes,"
     ^ "{into:'restored',resume:true});"
     ^ "console.log(z.files.join('|')+','"
     ^ "+r.imported.join('|')+','"
     ^ "+api.fsReadlink('restored/proj/link')+','"
     ^ "+new TextDecoder().decode("
     ^ "api.fsExportFile('restored/proj/link').bytes)"
     ^ "+','+r2.skipped.join('|'))")
    ("proj/link|proj/real.txt,"
     ^ "restored/proj/link|restored/proj/real.txt,"
     ^ "real.txt,data,"
     ^ "restored/proj/link|restored/proj/real.txt");
  (* Cluster 31: per-face segment probes.  Fetch-only keeps the
     sync+async fetch chain, drops fs/authorized/ws/ocaml-rt;
     fs-only keeps simulated+authorized fs, drops http/ws;
     mmap-only no longer drags the authorized overlay in. *)
  let g_fetch = glue_of {|
@const URL = utf8:"http://example.test/x"
@extern sa_http_fetch_bytes(&url: ptr, url_len: u64, &buf: ptr, cap: u64, &out_len: ptr) -> u32
@main() -> i32:
L_ENTRY:
    buf = stack_alloc 64
    lslot = stack_alloc 8
    bo = ptr_add buf, 0
    lo = ptr_add lslot, 0
    fst = call @sa_http_fetch_bytes(&URL, 21, &bo, 64, &lo)
    return fst
|} in
  report "glue slim fetch-only segments"
    (glue_has g_fetch "function httpSend"
     && glue_has g_fetch "ctx.httpSendAsync"
     && not (glue_has g_fetch "authOverlay")
     && not (glue_has g_fetch "wsConnect")
     && not (glue_has g_fetch "ssePost")
     && not (glue_has g_fetch "openEntry")
     && not (glue_has g_fetch "descriptorAlloc")
     && String.length g_fetch < 20000)
    (Printf.sprintf "fetch glue %d bytes" (String.length g_fetch));
  let g_fs = glue_of {|
@const P = utf8:"notes/hello.txt"
@const DATA = utf8:"hello-web"
@extern sa_fs_write_file(&path: ptr, path_len: u64, &buf: ptr, len: u64) -> i32
@main() -> i32:
L_ENTRY:
    st = call @sa_fs_write_file(&P, 15, &DATA, 9)
    return st
|} in
  report "glue slim fs-only segments"
    (glue_has g_fs "authOverlay"
     && glue_has g_fs "ctx.fsAuthorizeFile"
     && glue_has g_fs "ctx.webFsFiles"
     && not (glue_has g_fs "wsConnect")
     && not (glue_has g_fs "function httpSend")
     && not (glue_has g_fs "descriptorAlloc")
     && not (glue_has g_fs "openEntry")
     && String.length g_fs < 45000)
    (Printf.sprintf "fs glue %d bytes" (String.length g_fs));
  let g_mmap = glue_of {|
@extern mmap(addr: ptr, len: u64, prot: i32, flags: i32, fd: i32, offset: u64) -> ptr
@extern munmap(addr: ptr, len: u64) -> i32
@main() -> i32:
L_ENTRY:
    p = call @mmap(0, 1048576, 3, 34, -1, 0)
    u = call @munmap(p, 1048576)
    return u
|} in
  report "glue slim mmap-only no authorized overlay"
    (* mmap/munmap are builtin-runtime faces: no default host *)
    (glue_has g_mmap "defaultHostExterns = []"
     && not (glue_has g_mmap "saDefaultHost")
     && not (glue_has g_mmap "authOverlay")
     && not (glue_has g_mmap "fsAuthorizeFile")
     && not (glue_has g_mmap "function httpSend")
     && String.length g_mmap < 15000)
    (Printf.sprintf "mmap glue %d bytes" (String.length g_mmap));
  Printf.printf "%d passed; %d failed\n" !passed !failed;
  if !failed > 0 then exit 1
