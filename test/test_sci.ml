(* ocaml-sci basic-syntax test suite.

   Pure stdlib harness (no alcotest dependency so the suite builds
   offline with a stock dune).  Each check prints one line; the
   process exits non-zero if anything failed.

   Coverage intent, in priority order (per project direction):
   basic SA syntax and semantics first (parser forms, referee traps,
   interpreter semantics, ASM emit+assemble+run spot checks);
   sa_std runtime surface is exercised through the demo corpus
   surveys, not here. *)

let passed = ref 0
let failed = ref 0
let skipped = ref 0

let report name ok detail =
  if ok then begin
    incr passed;
    Printf.printf "ok   %s\n%!" name
  end
  else begin
    incr failed;
    Printf.printf "FAIL %s  (%s)\n%!" name detail
  end


let str_replace_all s pat rep =
  let buf = Buffer.create (String.length s) in
  let plen = String.length pat in
  let rec go i =
    if i < String.length s then begin
      if i + plen <= String.length s && String.sub s i plen = pat then begin
        Buffer.add_string buf rep;
        go (i + plen)
      end else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    end
  in
  go 0;
  Buffer.contents buf

let check name cond = report name cond "condition false"

let check_eq name expected actual =
  report name (expected = actual)
    (Printf.sprintf "expected [%s] got [%s]" expected actual)

let check_int name expected actual =
  report name (expected = actual)
    (Printf.sprintf "expected %d got %d" expected actual)

(** Parse + verify a source string; [Ok gas] or [Trap trap]. *)
let verify_str src =
  try
    let m = Compile.load_source ~filename:"<test>" src in
    let gas = Compile.verify m in
    Ok gas
  with Trap.Trap_exn r -> Error r.Trap.trap

let expect_ok name src =
  match verify_str src with
  | Ok _ -> report name true ""
  | Error t ->
      report name false ("unexpected trap " ^ Trap.name t)

let expect_trap name src trap =
  match verify_str src with
  | Error t when t = trap -> report name true ""
  | Error t ->
      report name false
        (Printf.sprintf "expected %s got %s" (Trap.name trap) (Trap.name t))
  | Ok _ ->
      report name false ("expected trap " ^ Trap.name trap ^ " but verified")

let run_str src =
  let m = Compile.load_source ~filename:"<test>" src in
  ignore (Compile.verify m);
  let out = Buffer.create 256 in
  let code =
    Interp.run_module m ~argv:[] ~gas_limit:None
      ~stdout:(Buffer.add_string out) ~stderr:(fun _ -> ())
  in
  (code, Buffer.contents out)

let expect_run name src expected_code expected_out =
  try
    let (code, out) = run_str src in
    report name (code = expected_code && out = expected_out)
      (Printf.sprintf "code=%d out=[%s]" code out)
  with
  | Trap.Trap_exn r ->
      report name false ("trap " ^ Trap.name r.Trap.trap)
  | Interp.Runtime_error msg -> report name false ("runtime: " ^ msg)
  | Interp.Panic_exn (c, m) ->
      report name false (Printf.sprintf "panic %d %s" c m)

let prelude =
  "@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n\
   @const OK_MSG = utf8:\"ok\\n\"\n\
   @const ERR_MSG = utf8:\"err\\n\"\n"

(* ------------------------------------------------------------------ *)
(* 1. Primitive types, tags, trap table, truth table                  *)
(* ------------------------------------------------------------------ *)

let test_types () =
  check "prim i32 tag" (Sa_types.prim_type_tag Sa_types.I32 = 4);
  check "prim ptr tag" (Sa_types.prim_type_tag Sa_types.Ptr = 12);
  check "prim v128 tag" (Sa_types.prim_type_tag Sa_types.V128 = 14);
  check "prim string alias" (Sa_types.parse_prim_type "string" = Some Sa_types.Ptr);
  check "prim bool alias" (Sa_types.parse_prim_type "bool" = Some Sa_types.I1);
  check "prim nominal Fd(i32)"
    (Sa_types.parse_nominal_type "Fd(i32)" = Ok (Sa_types.I32, Some "Fd"));
  check "prim nominal bad"
    (match Sa_types.parse_nominal_type "Fd(i33)" with Error _ -> true | Ok _ -> false);
  check "scalar i64" (Sa_types.is_scalar Sa_types.I64);
  check "scalar ptr false" (not (Sa_types.is_scalar Sa_types.Ptr));
  check_int "inst kinds count" 44
    (List.length
       (List.filter_map
          (fun n -> Syntax.inst_kind_of_tag n)
          (List.init 64 (fun i -> i))));
  (* Trap table: 63 traps, codes are exactly 1001..1063 *)
  check_int "trap count" 63 (List.length Trap.all);
  let codes = List.sort compare (List.map Trap.code Trap.all) in
  check "trap codes contiguous 1001..1063"
    (codes = List.init 63 (fun i -> 1001 + i));
  check_int "code ForbiddenSyntax" 1001 (Trap.code Trap.Forbidden_syntax);
  check_int "code UseAfterMove" 1009 (Trap.code Trap.Use_after_move);
  check_int "code MemoryLeak" 1012 (Trap.code Trap.Memory_leak);
  check_int "code FnSize" 1063 (Trap.code Trap.Fn_size_limit_exceeded);
  check_int "code ImportResolution" 1050 (Trap.code Trap.Import_resolution_failed);
  check "trap of_name roundtrip"
    (List.for_all
       (fun t -> Trap.of_name (Trap.name t) = Some t)
       Trap.all);
  (* capability truth table *)
  check_int "truth table rows" 20 (List.length Capability.truth_table);
  check "truth alloc"
    (match Capability.lookup 0x00 Capability.Op_alloc with
     | Some t -> t.legal && t.new_mask = 0x01
     | None -> false);
  check "truth read_write_conflict"
    (match Capability.lookup 0x02 Capability.Op_borrow_mut with
     | Some t -> t.trap = Some Trap.Read_write_conflict
     | None -> false);
  check "truth ffi assume_borrow mask"
    (match Capability.lookup 0x40 Capability.Op_ffi_assume_borrow with
     | Some t -> t.new_mask = 0x33
     | None -> false);
  check_eq "mask_name active" "Active" (Capability.mask_name 0x01);
  check_eq "mask_name composite" "Composite" (Capability.mask_name 0x13)

(* ------------------------------------------------------------------ *)
(* 2. Parser / flattener forms                                        *)
(* ------------------------------------------------------------------ *)

let test_parser () =
  expect_ok "hello const print"
    (prelude ^
     "@main() -> i32:\nL_ENTRY:\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n");
  expect_ok "typed literal assign"
    (prelude ^
     "@main() -> i32:\nL_ENTRY:\n    x = 0 as i64\n    y = 18446744073709551615 as u64\n    !x\n    !y\n    return 0\n");
  expect_ok "panic direct form"
    ("@main() -> i32:\nL_ENTRY:\n    panic(1701)\n");
  expect_ok "ret synonym"
    ("@main() -> i32:\nL_ENTRY:\n    ret 0\n");
  expect_ok "bare ? form parses"
    (prelude ^
     "@f() -> i32!:\nL_ENTRY:\n    return 3\n\
      @main() -> i32!:\nL_ENTRY:\n    r = call @f()\n    ? r\n    !r\n    return 0\n");
  expect_trap "forbidden if"
    ("@main() -> i32:\nL_ENTRY:\n    if x:\n    return 0\n")
    Trap.Forbidden_syntax;
  expect_trap "forbidden brace"
    ("@main() -> i32:\nL_ENTRY:\n    x = alloc 8 {\n    return 0\n")
    Trap.Forbidden_syntax;
  expect_trap "forbidden property chain"
    ("@main() -> i32:\nL_ENTRY:\n    x = a.b.c\n    return 0\n")
    Trap.Forbidden_syntax;
  (* macro with %param-constructed export name (DYN_CALL shape) *)
  expect_ok "macro param-constructed export"
    ("[MACRO] GETV %out, %obj\n\
      %out = load %obj+0 as i64\n\
     [END_MACRO]\n\
      @main() -> i32:\nL_ENTRY:\n    p = alloc 8\n    store p+0, 42 as i64\n    EXPAND GETV v, p\n    ok = eq v, 42\n    !v\n    !p\n    br ok -> L_OK, L_ERR\n\
      L_OK:\n    !ok\n    return 0\n\
      L_ERR:\n    !ok\n    return 1\n");
  (* [REP] unroll *)
  expect_ok "REP unroll"
    ("@main() -> i32:\nL_ENTRY:\n    x = alloc 8\n\
      [REP 3]\n    store x+0, 1 as i64\n    [END_REP]\n    !x\n    return 0\n");
  (* self-recursive macro hits the depth budget *)
  expect_trap "macro recursion limit"
    ("[MACRO] BOOM %x\n    EXPAND BOOM %x\n[END_MACRO]\n\
      @main() -> i32:\nL_ENTRY:\n    EXPAND BOOM 1\n    return 0\n")
    Trap.Macro_recursion_limit;
  expect_trap "undefined macro"
    ("@main() -> i32:\nL_ENTRY:\n    EXPAND NOPE 1\n    return 0\n")
    Trap.Undefined_macro;
  (* @target selection keeps only the native segment *)
  expect_ok "target native selection"
    ("@main() -> i32:\nL_ENTRY:\n    x = alloc 8\n\
      // @target-begin\n// @target native\n    store x+0, 1 as i64\n\
      // @target wasm32\n    store x+0, 2 as i64\n    store x+8, 3 as i64\n\
      // @target-end\n    !x\n    return 0\n");
  expect_trap "invalid cmpxchg ordering (acquire/seq_cst)"
    ("@main() -> i32:\nL_ENTRY:\n    n = alloc 8\n    old, okv = cmpxchg n+0, 0, 1 acquire seq_cst\n    !old\n    !okv\n    !n\n    return 0\n")
    Trap.Invalid_atomic_ordering;
  expect_ok "cmpxchg ordering seq_cst/acquire ok"
    ("@main() -> i32:\nL_ENTRY:\n    n = alloc 8\n    old, okv = cmpxchg n+0, 0, 1 seq_cst acquire\n    !old\n    !okv\n    !n\n    return 0\n");
  (* variadic + nominal signatures parse *)
  expect_ok "variadic extern"
    ("@extern printf(fmt: ptr, ...) -> i32\n\
      @main() -> i32:\nL_ENTRY:\n    return 0\n");
  expect_ok "nominal param"
    ("@open(fd: Fd(i32)) -> i32:\nL_ENTRY:\n    !fd\n    return 0\n\
      @main() -> i32:\nL_ENTRY:\n    return 0\n");
  (* #def expressions *)
  expect_ok "def arithmetic"
    ("#def SZ = (2 + 3) * 4\n\
      @main() -> i32:\nL_ENTRY:\n    x = alloc SZ\n    !x\n    return 0\n");
  expect_trap "duplicate def different value"
    ("#def X = 1\n#def X = 2\n@main() -> i32:\nL_ENTRY:\n    return 0\n")
    Trap.Duplicate_def;
  expect_ok "duplicate def same value tolerated"
    ("#def X = 1\n#def X = 1\n@main() -> i32:\nL_ENTRY:\n    return 0\n")

(* ------------------------------------------------------------------ *)
(* 3. Referee traps                                                   *)
(* ------------------------------------------------------------------ *)

let test_referee () =
  expect_trap "use after move"
    ("@main() -> i32:\n    v = alloc 8\n    ^v\n    x = load v+0 as i64\n    return 0\n")
    Trap.Use_after_move;
  expect_trap "double free"
    ("@main() -> i32:\n    v = alloc 8\n    !v\n    !v\n    return 0\n")
    Trap.Use_after_move;
  expect_trap "memory leak"
    ("@main() -> i32:\n    v = alloc 8\n    return 0\n")
    Trap.Memory_leak;
  expect_trap "memory leak after borrow"
    ("@main() -> i32:\n    b = alloc 8\n    w = &b\n    !w\n    return 0\n")
    Trap.Memory_leak;
  expect_trap "borrow conflict (move while mut borrowed)"
    ("@main() -> i32:\n    b = alloc 8\n    w = &mut b\n    x = load w+0 as i64\n    ^b\n    return 0\n")
    Trap.Borrow_conflict;
  expect_trap "double mutable borrow"
    ("@main() -> i32:\n    b = alloc 8\n    w1 = &mut b\n    w2 = &mut b\n    return 0\n")
    Trap.Double_mutable_borrow;
  expect_trap "read write conflict"
    ("@main() -> i32:\n    b = alloc 8\n    w1 = &b\n    w2 = &mut b\n    return 0\n")
    Trap.Read_write_conflict;
  expect_trap "phi conflict"
    ("@main() -> i32:\n    v = alloc 8\n    c = eq 1, 1\n    br c -> L_A, L_B\n\
      L_A:\n    !v\n    jmp L_J\n\
      L_B:\n    jmp L_J\n\
      L_J:\n    !c\n    return 0\n")
    Trap.Phi_state_conflict;
  expect_trap "early return leak"
    ("@h() -> i32!:\nL_E:\n    return 7\n\
      @main() -> i32!:\nL_E:\n    t = call @h()\n    leak = alloc 8\n    v = ? t\n    return v\n")
    Trap.Early_return_leak;
  expect_trap "illegal unsafe context"
    ("@main() -> i32:\n    b = alloc 8\n    r = *b\n    return 0\n")
    Trap.Illegal_unsafe_context;
  expect_trap "ffi ownership violation"
    ("@ffi_wrapper f(*p: ptr) -> i32:\nL_E:\n    v = assume_borrow p\n    ^v\n    return 0\n\
      @main() -> i32:\nL_E:\n    return 0\n")
    Trap.Ffi_ownership_violation;
  expect_trap "const mutation release"
    ("@const M = utf8:\"x\"\n@main() -> i32:\nL_E:\n    !M\n    return 0\n")
    Trap.Const_mutation;
  expect_trap "const mutation store"
    ("@const M = utf8:\"x\"\n@main() -> i32:\nL_E:\n    v = &M\n    store v+0, 1 as i8\n    return 0\n")
    Trap.Const_mutation;
  expect_trap "stack escape move"
    ("@main() -> i32:\n    t = stack_alloc 8\n    ^t\n    return 0\n")
    Trap.Stack_escape;
  expect_trap "stack escape return"
    ("@f() -> ptr:\nL_E:\n    t = stack_alloc 8\n    return t\n\
      @main() -> i32:\nL_E:\n    return 0\n")
    Trap.Stack_escape;
  expect_trap "unknown register"
    ("@main() -> i32:\n    x = add ghost, 1\n    return 0\n")
    Trap.Unknown_register;
  expect_trap "duplicate label"
    ("@main() -> i32:\nL_E:\n    jmp L_E\nL_E:\n    return 0\n")
    Trap.Duplicate_label;
  expect_trap "fallthrough body end"
    ("@main() -> i32:\n    v = alloc 8\n")
    Trap.Fallthrough_forbidden;
  expect_trap "fallthrough after terminator"
    ("@main() -> i32:\nL_E:\n    return 0\n    x = alloc 8\n")
    Trap.Fallthrough_forbidden;
  expect_trap "capability mismatch prefix"
    ("@s(&p: ptr) -> i32:\nL_E:\n    return 0\n\
      @main() -> i32:\nL_E:\n    v = alloc 8\n    r = call @s(^v)\n    return r\n")
    Trap.Capability_mismatch;
  expect_trap "fallible contract"
    ("@main() -> i32:\nL_E:\n    x = alloc 8\n    !x\n    v = ? x\n    return 0\n")
    Trap.Fallible_contract_mismatch;
  expect_trap "register redefinition"
    ("@main() -> i32:\n    v = alloc 8\n    v = alloc 8\n    return 0\n")
    Trap.Register_redefinition;
  expect_trap "atomic rmw ordering mismatch"
    ("@main() -> i32:\n    n = alloc 8\n    a = atomic_rmw_add n+0, 1 acquire\n    b = atomic_rmw_sub n+0, 1 release\n    !a\n    !b\n    !n\n    return 0\n")
    Trap.Atomic_ordering_mismatch;
  (* positives that must NOT trap *)
  expect_ok "ephemeral rebind ok"
    ("@main() -> i32:\nL_E:\n    ok = eq 1, 1\n    ok = and ok, ok\n    br ok -> L_Y, L_N\n\
      L_Y:\n    !ok\n    return 0\n\
      L_N:\n    !ok\n    return 1\n");
  expect_ok "borrow upgrade via store"
    ("@main() -> i32:\nL_E:\n    b = alloc 8\n    w = &b\n    store w+0, 3 as i64\n    !w\n    !b\n    return 0\n");
  expect_ok "try unpack then release holder"
    ("@h() -> i64!:\nL_E:\n    return 4\n\
      @main() -> i32:\nL_E:\n    r = call @h()\n    v = ? r\n    !r\n    !v\n    return 0\n");
  expect_ok "sys intrinsic needs no declaration"
    ("@main() -> i32:\nL_E:\n    n = call @sys_argc()\n    !n\n    return 0\n");
  expect_ok "loop-carried alloc shell"
    ("@main() -> i32:\nL_E:\n    slot = stack_alloc 8\n    store slot+0, 0 as u64\n    jmp L_H\n\
      L_H:\n    i = load slot+0 as u64\n    done = uge i, 3\n    br done -> L_D, L_B\n\
      L_B:\n    s = alloc 16\n    store s+0, i as u64\n    i2 = add i, 1\n    store slot+0, i2 as u64\n    !i2\n    !i\n    !done\n    jmp L_H\n\
      L_D:\n    !i\n    !done\n    return 0\n")

(* ------------------------------------------------------------------ *)
(* 4. Interpreter semantics                                           *)
(* ------------------------------------------------------------------ *)

let prog body = prelude ^ body

let toml_src =
  prog
    "@extern sa_toml_parse(&bytes: ptr, len: u64) -> u64\n\
@extern sa_toml_free(doc: u64) -> i32\n\
@extern sa_toml_last_error(&out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_toml_kind(doc: u64, &path: ptr, path_len: u64, &out_kind: ptr) -> i32\n\
@extern sa_toml_get_string(doc: u64, &path: ptr, path_len: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_toml_get_datetime(doc: u64, &path: ptr, path_len: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_toml_get_i64(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n\
@extern sa_toml_get_f64(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n\
@extern sa_toml_get_bool(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n\
@extern sa_toml_array_len(doc: u64, &path: ptr, path_len: u64, &out_len: ptr) -> i32\n\
@extern sa_toml_table_len(doc: u64, &path: ptr, path_len: u64, &out_len: ptr) -> i32\n\
@extern sa_toml_array_get_string(doc: u64, &path: ptr, path_len: u64, index: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_toml_array_get_i64(doc: u64, &path: ptr, path_len: u64, index: u64, &out_value: ptr) -> i32\n\
@extern sa_toml_new() -> u64\n\
@extern sa_toml_table_key_at(doc: u64, &path: ptr, path_len: u64, index: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@const DOC = utf8:\"model = \\\"gpt-cxu\\\"\\ntemperature = 0.2\\nmax_turns = 42\\ndebug = true\\nreleased = 2026-10-25T07:32:00Z\\nhex = 0xdead_BEEF\\nunder = 1_000_000\\nneg = -17\\nratio = 1.5e3\\nlit = 'C:\\\\path'\\nesc = \\\"a\\\\tb\\\\u00e9\\\"\\nwhen = 1979-05-27 07:32:00Z\\nclock = 07:32:00\\n[model_providers.cxu]\\nbase_url = \\\"https://example.invalid/v1\\\"\\n[mcp_servers.jex]\\ncommand = \\\"node\\\"\\nargs = [\\\"server.js\\\", \\\"--port\\\", \\\"8080\\\"]\\nports = [8001, 8002]\\nenv = { API_KEY = \\\"redacted\\\", RETRIES = 3 }\\n[[servers]]\\nhost = \\\"a.example\\\"\\nport = 8001\\n[[servers]]\\nhost = \\\"b.example\\\"\\nport = 8002\\n\"\n\
@const P0 = utf8:\"model\"\n\
@const P1 = utf8:\"model_providers.cxu.base_url\"\n\
@const P2 = utf8:\"max_turns\"\n\
@const P3 = utf8:\"hex\"\n\
@const P4 = utf8:\"under\"\n\
@const P5 = utf8:\"neg\"\n\
@const P6 = utf8:\"mcp_servers.jex.env.RETRIES\"\n\
@const P7 = utf8:\"servers.1.port\"\n\
@const P8 = utf8:\"servers.0.host\"\n\
@const P9 = utf8:\"temperature\"\n\
@const P10 = utf8:\"ratio\"\n\
@const P11 = utf8:\"debug\"\n\
@const P12 = utf8:\"released\"\n\
@const P13 = utf8:\"servers\"\n\
@const P14 = utf8:\"mcp_servers.jex.env\"\n\
@const P15 = utf8:\"missing\"\n\
@const P16 = utf8:\"missing.key\"\n\
@const P17 = utf8:\"when\"\n\
@const P18 = utf8:\"clock\"\n\
@const P19 = utf8:\"mcp_servers.jex.args\"\n\
@const P20 = utf8:\"mcp_servers.jex\"\n\
@const P21 = utf8:\"mcp_servers.jex.ports\"\n\
@const P22 = utf8:\"lit\"\n\
@const P23 = utf8:\"esc\"\n\
@const P24 = utf8:\"\"\n\
@const DUP = utf8:\"a = 1\\na = 2\\n\"\n\
@const DUPTAB = utf8:\"[t]\\na = 1\\n[t]\\nb = 2\\n\"\n\
@const DOTHDR = utf8:\"a.b = 1\\n[a]\\nc = 2\\n\"\n\
@const BAD = utf8:\"a = \\n\"\n\
@const INL = utf8:\"a = { b = 1 }\\n[a.c]\\nd = 2\\n\"\n\
@const SMALL = utf8:\"x = 1\\n\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
L_E:\n\
    q = ptr_add p, idx\n\
    v = load q+0 as u8\n\
    !q\n\
    !idx\n\
    !p\n\
    c = call @chk(v, want)\n\
    !v\n\
    !want\n\
    return c\n\
@near(v: f64, want: f64) -> i64:\n\
L_E:\n\
    d = fsub v, want\n\
    a = fcmp_lt d, 0.000001\n\
    b = fcmp_gt d, -0.000001\n\
    ok = and a, b\n\
    !v\n\
    !want\n\
    !d\n\
    !a\n\
    !b\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@ffi_wrapper main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    slot = alloc 16\n\
    slot2 = alloc 16\n\
    doc = call @sa_toml_parse(&DOC, 523)\n\
    v = ne doc, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(doc, &P0, 5, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 103)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 6, 117)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_get_string(doc, &P1, 28, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 26)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 104)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_get_string(doc, &P8, 14, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 9)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 97)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_get_string(doc, &P22, 3, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 2, 92)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_get_string(doc, &P23, 3, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 1, 9)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 3, 195)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_get_i64(doc, &P2, 9, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 42)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(doc, &P3, 3, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 3735928559)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(doc, &P4, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 1000000)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(doc, &P5, 3, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, -17)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(doc, &P6, 27, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(doc, &P7, 14, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 8002)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_f64(doc, &P9, 11, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    fv = load slot+0 as f64\n\
    c = call @near(fv, 0.2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !fv\n\
    v = call @sa_toml_get_f64(doc, &P10, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    fv = load slot+0 as f64\n\
    c = call @near(fv, 1500.0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !fv\n\
    v = call @sa_toml_get_bool(doc, &P11, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P12, 8, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P24, 0, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P13, 7, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 6)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P14, 19, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P0, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P2, 9, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P9, 11, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P11, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P15, 7, &slot)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_datetime(doc, &P12, 8, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 20)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 50)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 19, 90)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_get_datetime(doc, &P17, 4, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 20)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 10, 84)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_get_datetime(doc, &P18, 5, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 8)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(doc, &P12, 8, &slot, &slot2)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_len(doc, &P19, 20, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_len(doc, &P13, 7, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_table_len(doc, &P24, 0, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 16)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_table_len(doc, &P20, 15, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_table_len(doc, &P14, 19, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_len(doc, &P0, 5, &slot)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_table_len(doc, &P13, 7, &slot)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_get_string(doc, &P19, 20, 1, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 6)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 45)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 2, 112)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_array_get_i64(doc, &P21, 21, 1, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 8002)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_get_string(doc, &P19, 20, 9, &slot, &slot2)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_get_i64(doc, &P19, 20, 0, &slot)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(doc, &P16, 11, &slot, &slot2)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(doc, &P2, 9, &slot, &slot2)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(doc, &P0, 5, &slot)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(999999, &P0, 5, &slot)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(999999, &P0, 5, &slot, &slot2)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_table_key_at(doc, &P24, 0, 0, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 109)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_table_key_at(doc, &P24, 0, 15, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 115)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_table_key_at(doc, &P20, 15, 1, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 97)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_table_key_at(doc, &P24, 0, 16, &slot, &slot2)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_table_key_at(doc, &P0, 5, 0, &slot, &slot2)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    d2 = call @sa_toml_parse(&DUP, 12)\n\
    v = eq d2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !d2\n\
    v = call @sa_toml_last_error(&slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 40)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 116)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 6, 100)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 20, 40)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    d2 = call @sa_toml_parse(&DUPTAB, 20)\n\
    v = eq d2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !d2\n\
    d2 = call @sa_toml_parse(&DOTHDR, 18)\n\
    v = eq d2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !d2\n\
    d2 = call @sa_toml_parse(&BAD, 5)\n\
    v = eq d2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !d2\n\
    d2 = call @sa_toml_parse(&INL, 26)\n\
    v = eq d2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !d2\n\
    d2 = call @sa_toml_parse(&SMALL, 6)\n\
    v = ne d2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_last_error(&slot, &slot2)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_free(d2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !d2\n\
    d2 = call @sa_toml_new()\n\
    v = ne d2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_table_len(d2, &P24, 0, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(d2, &P24, 0, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_table_key_at(d2, &P24, 0, 0, &slot, &slot2)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_free(d2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_free(d2)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !d2\n\
    v = call @sa_toml_free(doc)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_free(doc)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(doc, &P0, 5, &slot, &slot2)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc\n\
    !slot\n\
    !slot2\n\
    ok = eq cnt, 124\n\
    !cnt\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n\
"

let toml2_src =
  prog
    "@extern sa_toml_parse(&bytes: ptr, len: u64) -> u64\n\
@extern sa_toml_free(doc: u64) -> i32\n\
@extern sa_toml_kind(doc: u64, &path: ptr, path_len: u64, &out_kind: ptr) -> i32\n\
@extern sa_toml_get_string(doc: u64, &path: ptr, path_len: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_toml_get_i64(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n\
@extern sa_toml_array_len(doc: u64, &path: ptr, path_len: u64, &out_len: ptr) -> i32\n\
@extern sa_toml_table_len(doc: u64, &path: ptr, path_len: u64, &out_len: ptr) -> i32\n\
@extern sa_toml_array_get_string(doc: u64, &path: ptr, path_len: u64, index: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_toml_array_get_i64(doc: u64, &path: ptr, path_len: u64, index: u64, &out_value: ptr) -> i32\n\
@extern sa_toml_new() -> u64\n\
@extern sa_toml_set_string(doc: u64, &path: ptr, path_len: u64, &value: ptr, value_len: u64) -> i32\n\
@extern sa_toml_set_datetime(doc: u64, &path: ptr, path_len: u64, &value: ptr, value_len: u64) -> i32\n\
@extern sa_toml_set_i64(doc: u64, &path: ptr, path_len: u64, value: i64) -> i32\n\
@extern sa_toml_set_f64(doc: u64, &path: ptr, path_len: u64, value: f64) -> i32\n\
@extern sa_toml_set_bool(doc: u64, &path: ptr, path_len: u64, value: u32) -> i32\n\
@extern sa_toml_set_table(doc: u64, &path: ptr, path_len: u64) -> i32\n\
@extern sa_toml_remove(doc: u64, &path: ptr, path_len: u64) -> i32\n\
@extern sa_toml_array_push_string(doc: u64, &path: ptr, path_len: u64, &value: ptr, value_len: u64) -> i32\n\
@extern sa_toml_array_push_datetime(doc: u64, &path: ptr, path_len: u64, &value: ptr, value_len: u64) -> i32\n\
@extern sa_toml_array_push_i64(doc: u64, &path: ptr, path_len: u64, value: i64) -> i32\n\
@extern sa_toml_array_push_f64(doc: u64, &path: ptr, path_len: u64, value: f64) -> i32\n\
@extern sa_toml_array_push_bool(doc: u64, &path: ptr, path_len: u64, value: u32) -> i32\n\
@extern sa_toml_array_push_table(doc: u64, &path: ptr, path_len: u64) -> i32\n\
@extern sa_toml_stringify(doc: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@const P0 = utf8:\"title\"\n\
@const P1 = utf8:\"count\"\n\
@const P2 = utf8:\"ratio\"\n\
@const P3 = utf8:\"debug\"\n\
@const P4 = utf8:\"released\"\n\
@const P5 = utf8:\"server.host\"\n\
@const P6 = utf8:\"server.port\"\n\
@const P7 = utf8:\"server\"\n\
@const P8 = utf8:\"server.tls\"\n\
@const P9 = utf8:\"server.tls.enabled\"\n\
@const P10 = utf8:\"tags\"\n\
@const P11 = utf8:\"nums\"\n\
@const P12 = utf8:\"nums.2\"\n\
@const P13 = utf8:\"flags\"\n\
@const P14 = utf8:\"stamps\"\n\
@const P15 = utf8:\"stamps.0\"\n\
@const P16 = utf8:\"items\"\n\
@const P17 = utf8:\"items.0.name\"\n\
@const P18 = utf8:\"items.1.name\"\n\
@const P19 = utf8:\"items.1.qty\"\n\
@const P20 = utf8:\"\"\n\
@const P21 = utf8:\"a.b.c\"\n\
@const P22 = utf8:\"a.b\"\n\
@const P23 = utf8:\"tags.0\"\n\
@const P24 = utf8:\"tags.5\"\n\
@const P25 = utf8:\"missing\"\n\
@const P26 = utf8:\"env.B\"\n\
@const P27 = utf8:\"srv.1.host\"\n\
@const P28 = utf8:\"arr\"\n\
@const P29 = utf8:\"arr.0\"\n\
@const P30 = utf8:\"srv.host\"\n\
@const P31 = utf8:\"k\"\n\
@const P32 = utf8:\"f\"\n\
@const V_HELLO = utf8:\"hello\"\n\
@const V_HOST = utf8:\"example.com\"\n\
@const V_DT = utf8:\"2026-01-02T03:04:05Z\"\n\
@const V_A = utf8:\"a\"\n\
@const V_B = utf8:\"b\"\n\
@const V_FIRST = utf8:\"first\"\n\
@const V_SECOND = utf8:\"second\"\n\
@const V_DEEP = utf8:\"deep\"\n\
@const V_X = utf8:\"x\"\n\
@const V_TIME = utf8:\"07:32:00\"\n\
@const V_BB = utf8:\"bb\"\n\
@const V_QUOTE = utf8:\"a\\\"b\"\n\
@const PARSED = utf8:\"env = { A = 1 }\\narr = [1, 2]\\n[[srv]]\\nhost = \\\"a\\\"\\n[[srv]]\\nhost = \\\"b\\\"\\n\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
L_E:\n\
    q = ptr_add p, idx\n\
    v = load q+0 as u8\n\
    !q\n\
    !idx\n\
    !p\n\
    c = call @chk(v, want)\n\
    !v\n\
    !want\n\
    return c\n\
@ffi_wrapper main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    slot = alloc 16\n\
    slot2 = alloc 16\n\
    doc = call @sa_toml_new()\n\
    v = ne doc, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(doc, &P0, 5, &V_HELLO, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_i64(doc, &P1, 5, 7)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_f64(doc, &P2, 5, 0.25)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_bool(doc, &P3, 5, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_datetime(doc, &P4, 8, &V_DT, 20)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(doc, &P5, 11, &V_HOST, 11)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_i64(doc, &P6, 11, 8080)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_table(doc, &P7, 6)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_table(doc, &P8, 10)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_bool(doc, &P9, 18, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_table(doc, &P0, 5)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_i64(doc, &P1, 5, 8)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(doc, &P1, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 8)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_string(doc, &P10, 4, &V_A, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_string(doc, &P10, 4, &V_B, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_len(doc, &P10, 4, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_get_string(doc, &P10, 4, 1, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 98)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_array_push_i64(doc, &P11, 4, 10)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_i64(doc, &P11, 4, 20)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_f64(doc, &P11, 4, 1.5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_get_i64(doc, &P11, 4, 0, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 10)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P12, 6, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_bool(doc, &P13, 5, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_datetime(doc, &P14, 6, &V_TIME, 8)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(doc, &P15, 8, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_string(doc, &P0, 5, &V_X, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_i64(doc, &P7, 6, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_table(doc, &P16, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(doc, &P17, 12, &V_FIRST, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_table(doc, &P16, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(doc, &P18, 12, &V_SECOND, 6)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_i64(doc, &P19, 11, 3)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_len(doc, &P16, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(doc, &P17, 12, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 102)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_array_push_string(doc, &P16, 5, &V_X, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(doc, &P20, 0, &V_X, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_remove(doc, &P20, 0)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_i64(doc, &P20, 0, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(doc, &P21, 5, &V_DEEP, 4)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(doc, &P21, 5, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_remove(doc, &P21, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(doc, &P21, 5, &slot, &slot2)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_remove(doc, &P21, 5)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_table_len(doc, &P22, 3, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_remove(doc, &P23, 6)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_len(doc, &P10, 4, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_get_string(doc, &P10, 4, 0, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 98)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_remove(doc, &P24, 6)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_remove(doc, &P25, 7)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_remove(doc, &P6, 11)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(doc, &P6, 11, &slot)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_stringify(doc, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 280)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 0, 116)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 279, 10)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    op = load slot+0 as ptr\n\
    sl = load slot2+0 as i64\n\
    d3 = call @sa_toml_parse(&op, sl)\n\
    !sl\n\
    !op\n\
    v = ne d3, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(d3, &P0, 5, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(d3, &P19, 11, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_kind(d3, &P8, 10, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_len(d3, &P10, 4, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_free(d3)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !d3\n\
    v = call @sa_toml_free(doc)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc\n\
    doc = call @sa_toml_parse(&PARSED, 67)\n\
    v = ne doc, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_i64(doc, &P26, 5, 2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_i64(doc, &P26, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(doc, &P27, 10, &V_BB, 2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_get_string(doc, &P27, 10, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_i64(doc, &P28, 3, 3)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_len(doc, &P28, 3, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_i64(doc, &P29, 5, 9)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(doc, &P30, 8, &V_X, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_free(doc)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc\n\
    doc = call @sa_toml_new()\n\
    v = call @sa_toml_stringify(doc, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(doc, &P31, 1, &V_QUOTE, 3)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_f64(doc, &P32, 1, 2.0)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_stringify(doc, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 19)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c = call @chkb(&op, 6, 92)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 11, 102)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 15, 50)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 16, 46)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op, 17, 48)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op\n\
    v = call @sa_toml_free(doc)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc\n\
    v = call @sa_toml_stringify(999999, &slot, &slot2)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_set_string(999999, &P31, 1, &V_X, 1)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_remove(999999, &P31, 1)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_toml_array_push_i64(999999, &P31, 1, 1)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !slot\n\
    !slot2\n\
    ok = eq cnt, 111\n\
    !cnt\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n\
"

(* sa_pty e2e: echo/cat/missing/PATH spawns, winsize+resize,
   write/read echo, kill 9 -> 137, exec failure -> 127, invalid
   handles -> 2.  PTY output carries \r\n, so reads accumulate
   and check containment, never exact equality.  The same
   program also passes under the interpreter (sa run). *)
let yaml_src =
  prog
    "@extern sa_yaml_parse(&bytes: ptr, len: u64) -> u64\n\
@extern sa_yaml_parse_at(&bytes: ptr, len: u64, index: u64) -> u64\n\
@extern sa_yaml_count_documents(&bytes: ptr, len: u64, &out_count: ptr) -> i32\n\
@extern sa_yaml_free(doc: u64) -> i32\n\
@extern sa_yaml_last_error(&out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_yaml_kind(doc: u64, &path: ptr, path_len: u64, &out_kind: ptr) -> i32\n\
@extern sa_yaml_get_string(doc: u64, &path: ptr, path_len: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_yaml_get_i64(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n\
@extern sa_yaml_get_f64(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n\
@extern sa_yaml_get_bool(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n\
@extern sa_yaml_array_len(doc: u64, &path: ptr, path_len: u64, &out_len: ptr) -> i32\n\
@extern sa_yaml_table_len(doc: u64, &path: ptr, path_len: u64, &out_len: ptr) -> i32\n\
@extern sa_yaml_array_get_string(doc: u64, &path: ptr, path_len: u64, index: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_yaml_array_get_i64(doc: u64, &path: ptr, path_len: u64, index: u64, &out_value: ptr) -> i32\n\
@extern sa_yaml_table_key_at(doc: u64, &path: ptr, path_len: u64, index: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@const DOC = utf8:\"# comment\\nmodel: gpt-cxu\\ntemperature: 0.2\\nmax_turns: 42\\ndebug: true\\nnothing: ~\\nempty:\\nyes_word: yes\\nhex: 0xdead_BEEF\\noct: 0o17\\nlegacy: 017\\nbin: 0b101\\nunder: 1_000\\nneg: -17\\nratio: 1.5e3\\ninf: .inf\\nlit: 'it''s'\\nesc: \\\"a\\\\tb\\\\u00e9\\\"\\nserver:\\n  host: example.invalid\\n  port: 8080\\n  tags: [alpha, beta]\\n  ports: [8001, 8002]\\n  opts: {retries: 3, verbose: false}\\ngroups:\\n  - name: first\\n    weight: 1.5\\n  - name: second\\n    weight: 2\\nsame_indent:\\n- x\\n- y\\nliteral: |\\n  line1\\n  line2\\nfolded: >\\n  word1\\n  word2\\n\\n  para\\nstrip: |-\\n  x\\nanchored: &def\\n  retries: 5\\n  mode: fast\\nderived:\\n  <<: *def\\n  mode: slow\\nalias_scalar: &greeting hello\\ncopy: *greeting\\nflow_map: {a: 1, b: [2, 3]}\\n'quoted': single\\nplain_multi: first\\n  second\\n\"\n\
@const STREAM = utf8:\"---\\na: 1\\n---\\nb: 2\\n...\\n\"\n\
@const DUP = utf8:\"a: 1\\na: 2\\n\"\n\
@const TAG = utf8:\"a: !!str x\\n\"\n\
@const TAB = utf8:\"a:\\n\\tb: 1\\n\"\n\
@const ALIAS = utf8:\"a: *nope\\n\"\n\
@const EMPTY = utf8:\"\"\n\
@const P0 = utf8:\"model\"\n\
@const P1 = utf8:\"max_turns\"\n\
@const P2 = utf8:\"hex\"\n\
@const P3 = utf8:\"oct\"\n\
@const P4 = utf8:\"legacy\"\n\
@const P5 = utf8:\"bin\"\n\
@const P6 = utf8:\"under\"\n\
@const P7 = utf8:\"neg\"\n\
@const P8 = utf8:\"temperature\"\n\
@const P9 = utf8:\"ratio\"\n\
@const P10 = utf8:\"inf\"\n\
@const P11 = utf8:\"debug\"\n\
@const P12 = utf8:\"\"\n\
@const P13 = utf8:\"nothing\"\n\
@const P14 = utf8:\"empty\"\n\
@const P15 = utf8:\"yes_word\"\n\
@const P16 = utf8:\"server\"\n\
@const P17 = utf8:\"groups\"\n\
@const P18 = utf8:\"missing\"\n\
@const P19 = utf8:\"lit\"\n\
@const P20 = utf8:\"esc\"\n\
@const P21 = utf8:\"server.host\"\n\
@const P22 = utf8:\"server.port\"\n\
@const P23 = utf8:\"server.opts.retries\"\n\
@const P24 = utf8:\"server.opts.verbose\"\n\
@const P25 = utf8:\"server.tags\"\n\
@const P26 = utf8:\"server.ports\"\n\
@const P27 = utf8:\"groups.1.name\"\n\
@const P28 = utf8:\"groups.0.weight\"\n\
@const P29 = utf8:\"groups.1.weight\"\n\
@const P30 = utf8:\"same_indent\"\n\
@const P31 = utf8:\"literal\"\n\
@const P32 = utf8:\"folded\"\n\
@const P33 = utf8:\"strip\"\n\
@const P34 = utf8:\"derived.retries\"\n\
@const P35 = utf8:\"derived.mode\"\n\
@const P36 = utf8:\"derived\"\n\
@const P37 = utf8:\"copy\"\n\
@const P38 = utf8:\"flow_map.b.1\"\n\
@const P39 = utf8:\"quoted\"\n\
@const P40 = utf8:\"plain_multi\"\n\
@const P41 = utf8:\"b\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
L_E:\n\
    q = ptr_add p, idx\n\
    v = load q+0 as u8\n\
    !q\n\
    !idx\n\
    !p\n\
    c = call @chk(v, want)\n\
    !v\n\
    !want\n\
    return c\n\
@near(v: f64, want: f64) -> i64:\n\
L_E:\n\
    d = fsub v, want\n\
    a = fcmp_lt d, 0.000001\n\
    b = fcmp_gt d, -0.000001\n\
    ok = and a, b\n\
    !v\n\
    !want\n\
    !d\n\
    !a\n\
    !b\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@ffi_wrapper main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    slot = alloc 16\n\
    slot2 = alloc 16\n\
    doc = call @sa_yaml_parse(&DOC, 712)\n\
    v = ne doc, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P0, 5, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c2 = call @chkb(&op, 0, 103)\n\
    !op\n\
    v = c2\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P1, 9, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 42)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P2, 3, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 3735928559)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P3, 3, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 15)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P4, 6, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 15)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P5, 3, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P6, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 1000)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P7, 3, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, -17)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_f64(doc, &P8, 11, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    fv = load slot+0 as f64\n\
    c2 = call @near(fv, 0.2)\n\
    v = c2\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_f64(doc, &P9, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    fv = load slot+0 as f64\n\
    c2 = call @near(fv, 1500.0)\n\
    v = c2\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P10, 3, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_bool(doc, &P11, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P12, 0, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P13, 7, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P14, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P15, 8, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P0, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P1, 9, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P8, 11, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P11, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P16, 6, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P17, 6, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 6)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P18, 7, &slot)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P15, 8, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P19, 3, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P20, 3, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op = load slot+0 as ptr\n\
    c2 = call @chkb(&op, 1, 9)\n\
    !op\n\
    v = c2\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P21, 11, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 15)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P22, 11, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 8080)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P23, 19, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_bool(doc, &P24, 19, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_len(doc, &P25, 11, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_get_string(doc, &P25, 11, 1, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_get_i64(doc, &P26, 12, 1, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 8002)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_len(doc, &P17, 6, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P27, 13, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 6)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_f64(doc, &P28, 15, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    fv = load slot+0 as f64\n\
    c2 = call @near(fv, 1.5)\n\
    v = c2\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P29, 15, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_len(doc, &P30, 11, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_get_string(doc, &P30, 11, 0, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P31, 7, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 12)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P32, 6, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 17)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P33, 5, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P34, 15, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P35, 12, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_table_len(doc, &P36, 7, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P37, 4, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P38, 12, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P39, 6, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 6)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P40, 11, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 12)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_table_len(doc, &P12, 0, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 30)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_table_key_at(doc, &P16, 6, 0, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_table_key_at(doc, &P16, 6, 9, &slot, &slot2)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_get_string(doc, &P25, 11, 9, &slot, &slot2)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_string(doc, &P1, 9, &slot, &slot2)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc, &P0, 5, &slot)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(999999, &P0, 5, &slot)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_free(doc)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_free(doc)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    doc2 = call @sa_yaml_count_documents(&STREAM, 22, &slot)\n\
    v = eq doc2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc2\n\
    doc2 = call @sa_yaml_parse_at(&STREAM, 22, 1)\n\
    v = ne doc2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(doc2, &P41, 1, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_free(doc2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc2\n\
    doc2 = call @sa_yaml_parse_at(&STREAM, 22, 2)\n\
    v = eq doc2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_last_error(&slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c2 = call @chk(v, 0)\n\
    !v\n\
    v = ne c2, 0\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc2\n\
    doc2 = call @sa_yaml_count_documents(&EMPTY, 0, &slot)\n\
    v = eq doc2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc2\n\
    doc2 = call @sa_yaml_parse(&EMPTY, 0)\n\
    v = ne doc2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc2, &P12, 0, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_free(doc2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc2\n\
    doc2 = call @sa_yaml_parse(&DUP, 10)\n\
    v = eq doc2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_last_error(&slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc2\n\
    doc2 = call @sa_yaml_parse(&TAG, 11)\n\
    v = eq doc2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_last_error(&slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc2\n\
    doc2 = call @sa_yaml_parse(&TAB, 9)\n\
    v = eq doc2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_last_error(&slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc2\n\
    doc2 = call @sa_yaml_parse(&ALIAS, 9)\n\
    v = eq doc2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_last_error(&slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !doc\n\
    !slot\n\
    !slot2\n\
    ok = eq cnt, 135\n\
    !cnt\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n\
"


(* sa_yaml write layer: new/set/push/remove/stringify/to_json,
   exact block-YAML and compact-JSON output, reparse roundtrip,
   non-finite float spelled in YAML and rejected in JSON. *)
let yaml2_src =
  prog
    "@extern sa_yaml_parse(&bytes: ptr, len: u64) -> u64\n\
@extern sa_yaml_free(doc: u64) -> i32\n\
@extern sa_yaml_kind(doc: u64, &path: ptr, path_len: u64, &out_kind: ptr) -> i32\n\
@extern sa_yaml_get_string(doc: u64, &path: ptr, path_len: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_yaml_get_i64(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n\
@extern sa_yaml_array_len(doc: u64, &path: ptr, path_len: u64, &out_len: ptr) -> i32\n\
@extern sa_yaml_new() -> u64\n\
@extern sa_yaml_set_string(doc: u64, &path: ptr, path_len: u64, &value: ptr, value_len: u64) -> i32\n\
@extern sa_yaml_set_i64(doc: u64, &path: ptr, path_len: u64, value: i64) -> i32\n\
@extern sa_yaml_set_f64(doc: u64, &path: ptr, path_len: u64, value: f64) -> i32\n\
@extern sa_yaml_set_bool(doc: u64, &path: ptr, path_len: u64, value: u32) -> i32\n\
@extern sa_yaml_set_null(doc: u64, &path: ptr, path_len: u64) -> i32\n\
@extern sa_yaml_set_table(doc: u64, &path: ptr, path_len: u64) -> i32\n\
@extern sa_yaml_remove(doc: u64, &path: ptr, path_len: u64) -> i32\n\
@extern sa_yaml_array_push_string(doc: u64, &path: ptr, path_len: u64, &value: ptr, value_len: u64) -> i32\n\
@extern sa_yaml_array_push_i64(doc: u64, &path: ptr, path_len: u64, value: i64) -> i32\n\
@extern sa_yaml_array_push_f64(doc: u64, &path: ptr, path_len: u64, value: f64) -> i32\n\
@extern sa_yaml_array_push_bool(doc: u64, &path: ptr, path_len: u64, value: u32) -> i32\n\
@extern sa_yaml_array_push_null(doc: u64, &path: ptr, path_len: u64) -> i32\n\
@extern sa_yaml_array_push_table(doc: u64, &path: ptr, path_len: u64) -> i32\n\
@extern sa_yaml_stringify(doc: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@extern sa_yaml_to_json(doc: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
@const P0 = utf8:\"title\"\n\
@const P1 = utf8:\"count\"\n\
@const P2 = utf8:\"ratio\"\n\
@const P3 = utf8:\"debug\"\n\
@const P4 = utf8:\"nothing\"\n\
@const P5 = utf8:\"server.host\"\n\
@const P6 = utf8:\"server.port\"\n\
@const P7 = utf8:\"server.tls\"\n\
@const P8 = utf8:\"server.tls.enabled\"\n\
@const P9 = utf8:\"tags\"\n\
@const P10 = utf8:\"nums\"\n\
@const P11 = utf8:\"flags\"\n\
@const P12 = utf8:\"items\"\n\
@const P13 = utf8:\"items.0.name\"\n\
@const P14 = utf8:\"items.1.name\"\n\
@const P15 = utf8:\"items.1.qty\"\n\
@const P16 = utf8:\"weird\"\n\
@const P17 = utf8:\"numstr\"\n\
@const P18 = utf8:\"missing\"\n\
@const P19 = utf8:\"nums.0\"\n\
@const P20 = utf8:\"title.x\"\n\
@const P21 = utf8:\"server\"\n\
@const P22 = utf8:\"items.1\"\n\
@const P23 = utf8:\"\"\n\
@const V_HELLO = utf8:\"hello\"\n\
@const V_HOST = utf8:\"example.com\"\n\
@const V_A = utf8:\"a\"\n\
@const V_YES = utf8:\"yes\"\n\
@const V_FIRST = utf8:\"first\"\n\
@const V_SECOND = utf8:\"second\"\n\
@const V_WEIRD = utf8:\"a: b\"\n\
@const V_NUM = utf8:\"42\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
L_E:\n\
    q = ptr_add p, idx\n\
    v = load q+0 as u8\n\
    !q\n\
    !idx\n\
    !p\n\
    c = call @chk(v, want)\n\
    !v\n\
    !want\n\
    return c\n\
@ffi_wrapper main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    slot = alloc 16\n\
    slot2 = alloc 16\n\
    doc = call @sa_yaml_new()\n\
    v = ne doc, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_string(doc, &P0, 5, &V_HELLO, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_i64(doc, &P1, 5, 7)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_f64(doc, &P2, 5, 0.25)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_bool(doc, &P3, 5, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_null(doc, &P4, 7)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_string(doc, &P5, 11, &V_HOST, 11)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_i64(doc, &P6, 11, 8080)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_table(doc, &P7, 10)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_bool(doc, &P8, 18, 0)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_push_string(doc, &P9, 4, &V_A, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_push_string(doc, &P9, 4, &V_YES, 3)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_push_i64(doc, &P10, 4, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_push_f64(doc, &P10, 4, 2.5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_push_bool(doc, &P11, 5, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_push_null(doc, &P11, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_push_table(doc, &P12, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_string(doc, &P13, 12, &V_FIRST, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_push_table(doc, &P12, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_string(doc, &P14, 12, &V_SECOND, 6)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_i64(doc, &P15, 11, 3)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_string(doc, &P16, 5, &V_WEIRD, 4)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_string(doc, &P17, 6, &V_NUM, 2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_remove(doc, &P1, 5)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_remove(doc, &P1, 5)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_remove(doc, &P19, 6)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_remove(doc, &P18, 7)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_i64(doc, &P20, 7, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_push_i64(doc, &P0, 5, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_i64(999999, &P0, 5, 1)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_set_i64(doc, &P23, 0, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_kind(doc, &P21, 6, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i32\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_array_len(doc, &P12, 5, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_stringify(doc, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 263)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op0 = load slot+0 as ptr\n\
    c = call @chkb(&op0, 0, 116)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op0, 1, 105)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op0, 131, 32)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op0, 262, 10)\n\
    cnt = add cnt, c\n\
    !c\n\
    sl = load slot2+0 as i64\n\
    d2 = call @sa_yaml_parse(&op0, sl)\n\
    v = ne d2, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_get_i64(d2, &P15, 11, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_free(d2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !op0\n\
    v = call @sa_yaml_to_json(doc, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as i64\n\
    c = call @chk(v, 260)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op1 = load slot+0 as ptr\n\
    c = call @chkb(&op1, 0, 123)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op1, 1, 34)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op1, 130, 115)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&op1, 259, 125)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op1\n\
    v = call @sa_yaml_set_f64(doc, &P2, 5, 1.0e400)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_to_json(doc, &slot, &slot2)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_stringify(doc, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    op9 = load slot+0 as ptr\n\
    c = call @chkb(&op9, 20, 46)\n\
    cnt = add cnt, c\n\
    !c\n\
    !op9\n\
    v = call @sa_yaml_free(doc)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_yaml_free(doc)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !slot\n\
    !slot2\n\
    !doc\n\
    done = eq cnt, 57\n\
    !cnt\n\
    br done -> L_OK, L_BAD\n\
L_OK:\n\
    !done\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_BAD:\n\
    !done\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n"

let x509_src = "@const CERT = hex:\\x30\\x81\\xe0\\x30\\x81\\xcb\\xa0\\x03\\x02\\x01\\x02\\x02\\x01\\x01\\x30\\x0b\\x06\\x09\\x2a\\x86\\x48\\x86\\xf7\\x0d\\x01\\x01\\x0b\\x30\\x11\\x31\\x0f\\x30\\x0d\\x06\\x03\\x55\\x04\\x03\\x0c\\x06\\x69\\x73\\x73\\x75\\x65\\x72\\x30\\x20\\x17\\x0d\\x32\\x35\\x30\\x31\\x30\\x31\\x30\\x30\\x30\\x30\\x30\\x30\\x5a\\x18\\x0f\\x32\\x30\\x33\\x35\\x30\\x31\\x30\\x31\\x30\\x30\\x30\\x30\\x30\\x30\\x5a\\x30\\x24\\x31\\x0c\\x30\\x0a\\x06\\x03\\x55\\x04\\x0a\\x0c\\x03\\x6f\\x72\\x67\\x31\\x14\\x30\\x12\\x06\\x03\\x55\\x04\\x03\\x0c\\x0b\\x65\\x78\\x61\\x6d\\x70\\x6c\\x65\\x2e\\x63\\x6f\\x6d\\x30\\x59\\x30\\x13\\x06\\x07\\x2a\\x86\\x48\\xce\\x3d\\x02\\x01\\x06\\x08\\x2a\\x86\\x48\\xce\\x3d\\x03\\x01\\x07\\x03\\x42\\x00\\x04\\x01\\x02\\x03\\x04\\x05\\x06\\x07\\x08\\x09\\x0a\\x0b\\x0c\\x0d\\x0e\\x0f\\x10\\x11\\x12\\x13\\x14\\x15\\x16\\x17\\x18\\x19\\x1a\\x1b\\x1c\\x1d\\x1e\\x1f\\x20\\x21\\x22\\x23\\x24\\x25\\x26\\x27\\x28\\x29\\x2a\\x2b\\x2c\\x2d\\x2e\\x2f\\x30\\x31\\x32\\x33\\x34\\x35\\x36\\x37\\x38\\x39\\x3a\\x3b\\x3c\\x3d\\x3e\\x3f\\x40\\x30\\x0b\\x06\\x09\\x2a\\x86\\x48\\x86\\xf7\\x0d\\x01\\x01\\x0b\\x03\\x03\\x00\\xaa\\xbb\n@const SIGDER = hex:\\x30\\x26\\x02\\x21\\x00\\x80\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x01\\x02\\x01\\x01\n@const RAW = hex:\\x80\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x01\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x01\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_x509_spki(&cert: ptr, cert_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_x509_subject(&cert: ptr, cert_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_x509_subject_cn(&cert: ptr, cert_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_x509_public_key(&cert: ptr, cert_len: u64, &out: ptr, cap: u64, &out_len: ptr, &out_algo: ptr) -> i32\n@extern sa_x509_validity(&cert: ptr, cert_len: u64, &out_not_before: ptr, &out_not_after: ptr) -> i32\n@extern sa_ecdsa_signature_der_to_raw(&der: ptr, der_len: u64, &out_raw: ptr) -> i32\n@extern sa_ecdsa_signature_raw_to_der(&raw: ptr, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_ENTRY:\n    q = add p, idx\n    v = load q+0 as u8\n    !q\n    c = call @chk(v, want)\n    !v\n    return c\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    out = alloc 512\n    olen = alloc 8\n    algo = alloc 8\n    nb = alloc 8\n    na = alloc 8\n    r = call @sa_x509_spki(&CERT, 227, &out, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 91)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 0x30)\n    cnt = add cnt, c\n    !c\n    r = call @sa_x509_spki(&CERT, 227, &out, 4, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 91)\n    cnt = add cnt, c\n    !c\n    r = call @sa_x509_subject(&CERT, 227, &out, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 38)\n    cnt = add cnt, c\n    !c\n    r = call @sa_x509_subject_cn(&CERT, 227, &out, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 11)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 101)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 10, 109)\n    cnt = add cnt, c\n    !c\n    r = call @sa_x509_public_key(&CERT, 227, &out, 512, &olen, &algo)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 65)\n    cnt = add cnt, c\n    !c\n    v = load algo+0 as i32\n    c = call @chk(v, 2)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 4)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 1, 1)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 64, 64)\n    cnt = add cnt, c\n    !c\n    r = call @sa_x509_validity(&CERT, 227, &nb, &na)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load nb+0 as i64\n    c = call @chk(v, 1735689600)\n    cnt = add cnt, c\n    !c\n    v = load na+0 as i64\n    c = call @chk(v, 2051222400)\n    cnt = add cnt, c\n    !c\n    r = call @sa_x509_spki(&CERT, 10, &out, 512, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_x509_validity(&CERT, 0, &nb, &na)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_signature_der_to_raw(&SIGDER, 40, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 0x80)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 31, 1)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 63, 1)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 32, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_signature_raw_to_der(&RAW, &out, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 40)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 0x30)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 1, 38)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 2, 2)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 3, 33)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 4, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 5, 0x80)\n    cnt = add cnt, c\n    !c\n    z = alloc 64\n    i = 0\nL_ZLOOP:\n    donez = eq i, 64\n    br donez -> L_ZDONE, L_ZBODY\nL_ZBODY:\n    !donez\n    zp = add z, i\n    store zp+0, 0 as u8\n    !zp\n    i = add i, 1\n    jmp L_ZLOOP\nL_ZDONE:\n    !donez\n    !i\n    r = call @sa_ecdsa_signature_raw_to_der(&z, &out, 512, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !z\n    !out\n    !olen\n    !algo\n    !nb\n    !na\n    done = eq cnt, 36\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let edimp_src = "@const SPKI = hex:\\x30\\x2a\\x30\\x05\\x06\\x03\\x2b\\x65\\x70\\x03\\x21\\x00\\x20\\x21\\x22\\x23\\x24\\x25\\x26\\x27\\x28\\x29\\x2a\\x2b\\x2c\\x2d\\x2e\\x2f\\x30\\x31\\x32\\x33\\x34\\x35\\x36\\x37\\x38\\x39\\x3a\\x3b\\x3c\\x3d\\x3e\\x3f\n@const SPKIBAD = hex:\\x30\\x2e\\x30\\x09\\x06\\x07\\x2a\\x86\\x48\\xce\\x3d\\x02\\x01\\x03\\x21\\x00\\x20\\x21\\x22\\x23\\x24\\x25\\x26\\x27\\x28\\x29\\x2a\\x2b\\x2c\\x2d\\x2e\\x2f\\x30\\x31\\x32\\x33\\x34\\x35\\x36\\x37\\x38\\x39\\x3a\\x3b\\x3c\\x3d\\x3e\\x3f\n@const PKCS8 = hex:\\x30\\x2e\\x02\\x01\\x00\\x30\\x05\\x06\\x03\\x2b\\x65\\x70\\x04\\x22\\x04\\x20\\x40\\x41\\x42\\x43\\x44\\x45\\x46\\x47\\x48\\x49\\x4a\\x4b\\x4c\\x4d\\x4e\\x4f\\x50\\x51\\x52\\x53\\x54\\x55\\x56\\x57\\x58\\x59\\x5a\\x5b\\x5c\\x5d\\x5e\\x5f\n@const PKCS8BAD = hex:\\x30\\x2c\\x02\\x01\\x00\\x30\\x05\\x06\\x03\\x2b\\x65\\x70\\x04\\x20\\x40\\x41\\x42\\x43\\x44\\x45\\x46\\x47\\x48\\x49\\x4a\\x4b\\x4c\\x4d\\x4e\\x4f\\x50\\x51\\x52\\x53\\x54\\x55\\x56\\x57\\x58\\x59\\x5a\\x5b\\x5c\\x5d\\x5e\\x5f\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_ed25519_public_key_from_spki(&der: ptr, der_len: u64, &out_pk: ptr) -> i32\n@extern sa_ed25519_seed_from_pkcs8(&der: ptr, der_len: u64, &out_seed: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_ENTRY:\n    q = add p, idx\n    v = load q+0 as u8\n    !q\n    c = call @chk(v, want)\n    !v\n    return c\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    out = alloc 64\n    r = call @sa_ed25519_public_key_from_spki(&SPKI, 44, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 32)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 31, 63)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ed25519_public_key_from_spki(&SPKIBAD, 48, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ed25519_seed_from_pkcs8(&PKCS8, 48, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 64)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 31, 95)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ed25519_seed_from_pkcs8(&PKCS8BAD, 46, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ed25519_public_key_from_spki(&SPKI, 5, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !out\n    done = eq cnt, 9\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let p256_src = "@const UNCOMP = hex:\\x30\\x59\\x30\\x13\\x06\\x07\\x2a\\x86\\x48\\xce\\x3d\\x02\\x01\\x06\\x08\\x2a\\x86\\x48\\xce\\x3d\\x03\\x01\\x07\\x03\\x42\\x00\\x04\\x6b\\x17\\xd1\\xf2\\xe1\\x2c\\x42\\x47\\xf8\\xbc\\xe6\\xe5\\x63\\xa4\\x40\\xf2\\x77\\x03\\x7d\\x81\\x2d\\xeb\\x33\\xa0\\xf4\\xa1\\x39\\x45\\xd8\\x98\\xc2\\x96\\x4f\\xe3\\x42\\xe2\\xfe\\x1a\\x7f\\x9b\\x8e\\xe7\\xeb\\x4a\\x7c\\x0f\\x9e\\x16\\x2b\\xce\\x33\\x57\\x6b\\x31\\x5e\\xce\\xcb\\xb6\\x40\\x68\\x37\\xbf\\x51\\xf5\n@const COMP = hex:\\x30\\x39\\x30\\x13\\x06\\x07\\x2a\\x86\\x48\\xce\\x3d\\x02\\x01\\x06\\x08\\x2a\\x86\\x48\\xce\\x3d\\x03\\x01\\x07\\x03\\x22\\x00\\x03\\x6b\\x17\\xd1\\xf2\\xe1\\x2c\\x42\\x47\\xf8\\xbc\\xe6\\xe5\\x63\\xa4\\x40\\xf2\\x77\\x03\\x7d\\x81\\x2d\\xeb\\x33\\xa0\\xf4\\xa1\\x39\\x45\\xd8\\x98\\xc2\\x96\n@const COMPEVEN = hex:\\x30\\x39\\x30\\x13\\x06\\x07\\x2a\\x86\\x48\\xce\\x3d\\x02\\x01\\x06\\x08\\x2a\\x86\\x48\\xce\\x3d\\x03\\x01\\x07\\x03\\x22\\x00\\x02\\x6b\\x17\\xd1\\xf2\\xe1\\x2c\\x42\\x47\\xf8\\xbc\\xe6\\xe5\\x63\\xa4\\x40\\xf2\\x77\\x03\\x7d\\x81\\x2d\\xeb\\x33\\xa0\\xf4\\xa1\\x39\\x45\\xd8\\x98\\xc2\\x96\n@const BADPT = hex:\\x30\\x59\\x30\\x13\\x06\\x07\\x2a\\x86\\x48\\xce\\x3d\\x02\\x01\\x06\\x08\\x2a\\x86\\x48\\xce\\x3d\\x03\\x01\\x07\\x03\\x42\\x00\\x04\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x01\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x01\n@const BADCURVE = hex:\\x30\\x56\\x30\\x10\\x06\\x07\\x2a\\x86\\x48\\xce\\x3d\\x02\\x01\\x06\\x05\\x2b\\x81\\x04\\x00\\x22\\x03\\x42\\x00\\x04\\x6b\\x17\\xd1\\xf2\\xe1\\x2c\\x42\\x47\\xf8\\xbc\\xe6\\xe5\\x63\\xa4\\x40\\xf2\\x77\\x03\\x7d\\x81\\x2d\\xeb\\x33\\xa0\\xf4\\xa1\\x39\\x45\\xd8\\x98\\xc2\\x96\\x4f\\xe3\\x42\\xe2\\xfe\\x1a\\x7f\\x9b\\x8e\\xe7\\xeb\\x4a\\x7c\\x0f\\x9e\\x16\\x2b\\xce\\x33\\x57\\x6b\\x31\\x5e\\xce\\xcb\\xb6\\x40\\x68\\x37\\xbf\\x51\\xf5\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_ecdsa_p256_public_key_from_spki(&der: ptr, der_len: u64, &out_xy: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_ENTRY:\n    q = add p, idx\n    v = load q+0 as u8\n    !q\n    c = call @chk(v, want)\n    !v\n    return c\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    out = alloc 64\n    r = call @sa_ecdsa_p256_public_key_from_spki(&UNCOMP, 91, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 107)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 31, 150)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 32, 79)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 63, 245)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_public_key_from_spki(&COMP, 59, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 107)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 32, 79)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 63, 245)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_public_key_from_spki(&COMPEVEN, 59, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 63, 10)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_public_key_from_spki(&BADPT, 91, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_public_key_from_spki(&BADCURVE, 88, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !out\n    done = eq cnt, 13\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let ecverify_src = "@const PK = hex:\\x60\\xfe\\xd4\\xba\\x25\\x5a\\x9d\\x31\\xc9\\x61\\xeb\\x74\\xc6\\x35\\x6d\\x68\\xc0\\x49\\xb8\\x92\\x3b\\x61\\xfa\\x6c\\xe6\\x69\\x62\\x2e\\x60\\xf2\\x9f\\xb6\\x79\\x03\\xfe\\x10\\x08\\xb8\\xbc\\x99\\xa4\\x1a\\xe9\\xe9\\x56\\x28\\xbc\\x64\\xf2\\xf1\\xb2\\x0c\\x2d\\x7e\\x9f\\x51\\x77\\xa3\\xc2\\x94\\xd4\\x46\\x22\\x99\n@const SIG = hex:\\xef\\xd4\\x8b\\x2a\\xac\\xb6\\xa8\\xfd\\x11\\x40\\xdd\\x9c\\xd4\\x5e\\x81\\xd6\\x9d\\x2c\\x87\\x7b\\x56\\xaa\\xf9\\x91\\xc3\\x4d\\x0e\\xa8\\x4e\\xaf\\x37\\x16\\xf7\\xcb\\x1c\\x94\\x2d\\x65\\x7c\\x41\\xd4\\x36\\xc7\\xa1\\xb6\\xe2\\x9f\\x65\\xf3\\xe9\\x00\\xdb\\xb9\\xaf\\xf4\\x06\\x4d\\xc4\\xab\\x2f\\x84\\x3a\\xcd\\xa8\n@const DIGEST = hex:\\xaf\\x2b\\xdb\\xe1\\xaa\\x9b\\x6e\\xc1\\xe2\\xad\\xe1\\xd6\\x94\\xf4\\x1f\\xc7\\x1a\\x83\\x1d\\x02\\x68\\xe9\\x89\\x15\\x62\\x11\\x3d\\x8a\\x62\\xad\\xd1\\xbf\n@const BADPK = hex:\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x01\n@const ZSIG = hex:\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\n@const MSG = utf8:\"sample\"\n@const BADMSG = utf8:\"Sample\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_ecdsa_p256_verify(&pk: ptr, &msg: ptr, msg_len: u64, &sig: ptr, &out_valid: ptr) -> i32\n@extern sa_ecdsa_p256_verify_prehashed(&pk: ptr, &digest: ptr, &sig: ptr, &out_valid: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    valid = alloc 8\n    r = call @sa_ecdsa_p256_verify(&PK, &MSG, 6, &SIG, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i32\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_verify(&PK, &BADMSG, 6, &SIG, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i32\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_verify_prehashed(&PK, &DIGEST, &SIG, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i32\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_verify(&BADPK, &MSG, 6, &SIG, &valid)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i32\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_verify(&PK, &MSG, 6, &ZSIG, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i32\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !valid\n    done = eq cnt, 10\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let aesgcm_src = "@const KEY256 = hex:\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\n@const KEY128 = hex:\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\n@const KEYA = hex:\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\\x07\n@const NONCE = hex:\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\n@const NONCEA = hex:\\x03\\x03\\x03\\x03\\x03\\x03\\x03\\x03\\x03\\x03\\x03\\x03\n@const PT = hex:\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\n@const AAD = utf8:\"hdr\"\n@const AADBAD = utf8:\"HDR\"\n@const MSGA = utf8:\"hello gcm world\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_aes_gcm_encrypt(&key: ptr, key_len: u64, &nonce: ptr, &aad: ptr, aad_len: u64, &pt: ptr, pt_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_aes_gcm_decrypt(&key: ptr, key_len: u64, &nonce: ptr, &aad: ptr, aad_len: u64, &ct: ptr, ct_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_ENTRY:\n    q = add p, idx\n    v = load q+0 as u8\n    !q\n    c = call @chk(v, want)\n    !v\n    return c\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    out = alloc 64\n    back = alloc 64\n    olen = alloc 8\n    r = call @sa_aes_gcm_encrypt(&KEY256, 32, &NONCE, &AAD, 0, &PT, 16, &out, 64, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 32)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 206)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 15, 24)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 16, 208)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 31, 25)\n    cnt = add cnt, c\n    !c\n    r = call @sa_aes_gcm_decrypt(&KEY256, 32, &NONCE, &AAD, 0, &out, 32, &back, 64, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 16)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 0, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 15, 0)\n    cnt = add cnt, c\n    !c\n    q = add out, 31\n    tv = load q+0 as u8\n    tv2 = xor tv, 1\n    store q+0, tv2 as u8\n    !q\n    !tv\n    !tv2\n    r = call @sa_aes_gcm_decrypt(&KEY256, 32, &NONCE, &AAD, 0, &out, 32, &back, 64, &olen)\n    c = call @chk(r, 4)\n    cnt = add cnt, c\n    !c\n    r = call @sa_aes_gcm_encrypt(&KEY128, 16, &NONCE, &AAD, 0, &PT, 16, &out, 64, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 3)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 31, 223)\n    cnt = add cnt, c\n    !c\n    r = call @sa_aes_gcm_encrypt(&KEYA, 32, &NONCEA, &AAD, 3, &MSGA, 15, &out, 64, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 31)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 77)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 30, 98)\n    cnt = add cnt, c\n    !c\n    r = call @sa_aes_gcm_decrypt(&KEYA, 32, &NONCEA, &AADBAD, 3, &out, 31, &back, 64, &olen)\n    c = call @chk(r, 4)\n    cnt = add cnt, c\n    !c\n    r = call @sa_aes_gcm_decrypt(&KEYA, 32, &NONCEA, &AAD, 3, &out, 31, &back, 64, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 0, 104)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 14, 100)\n    cnt = add cnt, c\n    !c\n    r = call @sa_aes_gcm_encrypt(&KEY256, 24, &NONCE, &AAD, 0, &PT, 16, &out, 64, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_aes_gcm_encrypt(&KEY256, 32, &NONCE, &AAD, 0, &PT, 16, &out, 10, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 32)\n    cnt = add cnt, c\n    !c\n    r = call @sa_aes_gcm_decrypt(&KEY256, 32, &NONCE, &AAD, 0, &out, 10, &back, 64, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !out\n    !back\n    !olen\n    done = eq cnt, 26\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let rsajwk_src = "@const N_SMALL = utf8:\"DKE\"\n@const E_SMALL = utf8:\"EQ\"\n@const N_PAD = utf8:\"DKE=\"\n@const E_BIG = utf8:\"AQAB\"\n@const N_BIG = utf8:\"gBEREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREREQ\"\n@const PKCS1_SMALL = hex:\\x30\\x07\\x02\\x02\\x0c\\xa1\\x02\\x01\\x11\n@const BAD_DER = hex:\\x30\\x02\\x02\\x01\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_rsa_jwk_to_spki(&n: ptr, n_len: u64, &e: ptr, e_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_rsa_spki_to_jwk(&der: ptr, der_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_ENTRY:\n    q = add p, idx\n    v = load q+0 as u8\n    !q\n    c = call @chk(v, want)\n    !v\n    return c\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    out = alloc 512\n    back = alloc 512\n    olen = alloc 8\n    r = call @sa_rsa_jwk_to_spki(&N_SMALL, 3, &E_SMALL, 2, &out, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 29)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 48)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 1, 27)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 17, 3)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 24, 12)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 25, 161)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 28, 17)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_spki_to_jwk(&out, 29, &back, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 32)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 0, 123)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 18, 68)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 19, 75)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 28, 69)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 31, 125)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_spki_to_jwk(&PKCS1_SMALL, 9, &back, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 32)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 18, 68)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_jwk_to_spki(&N_BIG, 342, &E_BIG, 4, &out, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 294)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 1, 130)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 3, 34)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 32, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 33, 128)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 34, 17)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_jwk_to_spki(&N_BIG, 342, &E_BIG, 4, &out, 10, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 294)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_spki_to_jwk(&out, 294, &back, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 373)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 18, 103)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&back, 372, 125)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_jwk_to_spki(&N_PAD, 4, &E_SMALL, 2, &out, 512, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_spki_to_jwk(&BAD_DER, 4, &back, 512, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !out\n    !back\n    !olen\n    done = eq cnt, 33\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let rsaverify_src = "@const SPKI = hex:\\x30\\x81\\x9f\\x30\\x0d\\x06\\x09\\x2a\\x86\\x48\\x86\\xf7\\x0d\\x01\\x01\\x01\\x05\\x00\\x03\\x81\\x8d\\x00\\x30\\x81\\x89\\x02\\x81\\x81\\x00\\xbc\\x5c\\x0c\\xce\\xa3\\xe3\\x3e\\xca\\x95\\xc8\\x90\\x9d\\xd9\\xdc\\x8e\\xb7\\xa0\\x2e\\x29\\x09\\xd7\\x27\\x09\\x37\\x69\\xdc\\xc7\\xd7\\xbe\\xb9\\x33\\xa6\\x3e\\xa3\\x8c\\xc2\\xe9\\xe8\\x0d\\xbd\\x6b\\x25\\xd9\\x67\\xad\\x44\\xe4\\x49\\xd0\\xd7\\x1b\\x46\\x8f\\xab\\xe5\\x6e\\xd7\\x91\\x4a\\xec\\x2c\\x51\\x64\\xdc\\xef\\x5a\\x6b\\x1a\\x31\\xf4\\x2b\\xcb\\xe7\\x4b\\x78\\xba\\x3f\\x60\\xd1\\xe1\\x08\\xe2\\xe4\\x0e\\x82\\x0f\\x5f\\x8f\\xc5\\x9b\\x05\\xab\\x02\\x92\\x7f\\x9a\\xbd\\xaa\\x48\\xd8\\xa0\\xde\\x0e\\x95\\x2f\\x20\\xd5\\xf8\\x9a\\x3e\\x8b\\xdc\\x06\\xf2\\xb0\\x2c\\x66\\x02\\x76\\x05\\xf7\\x8a\\x62\\x03\\xdc\\x61\\x27\\xc9\\x02\\x03\\x01\\x00\\x01\n@const PKCS1 = hex:\\x30\\x81\\x89\\x02\\x81\\x81\\x00\\xbc\\x5c\\x0c\\xce\\xa3\\xe3\\x3e\\xca\\x95\\xc8\\x90\\x9d\\xd9\\xdc\\x8e\\xb7\\xa0\\x2e\\x29\\x09\\xd7\\x27\\x09\\x37\\x69\\xdc\\xc7\\xd7\\xbe\\xb9\\x33\\xa6\\x3e\\xa3\\x8c\\xc2\\xe9\\xe8\\x0d\\xbd\\x6b\\x25\\xd9\\x67\\xad\\x44\\xe4\\x49\\xd0\\xd7\\x1b\\x46\\x8f\\xab\\xe5\\x6e\\xd7\\x91\\x4a\\xec\\x2c\\x51\\x64\\xdc\\xef\\x5a\\x6b\\x1a\\x31\\xf4\\x2b\\xcb\\xe7\\x4b\\x78\\xba\\x3f\\x60\\xd1\\xe1\\x08\\xe2\\xe4\\x0e\\x82\\x0f\\x5f\\x8f\\xc5\\x9b\\x05\\xab\\x02\\x92\\x7f\\x9a\\xbd\\xaa\\x48\\xd8\\xa0\\xde\\x0e\\x95\\x2f\\x20\\xd5\\xf8\\x9a\\x3e\\x8b\\xdc\\x06\\xf2\\xb0\\x2c\\x66\\x02\\x76\\x05\\xf7\\x8a\\x62\\x03\\xdc\\x61\\x27\\xc9\\x02\\x03\\x01\\x00\\x01\n@const DIGEST = hex:\\x12\\xdc\\xa1\\x53\\x85\\xcb\\x4f\\x96\\x29\\xb0\\x36\\x65\\x61\\xa5\\xed\\xe0\\x4d\\x8a\\x95\\x56\\x05\\xf4\\x1c\\xdc\\x69\\x3d\\x77\\x46\\x21\\xb2\\x3f\\x66\n@const SIG = hex:\\x1f\\x3d\\x29\\xed\\xd2\\xc4\\xe9\\xdc\\x3e\\x38\\xe9\\x4e\\x57\\x3a\\x69\\x3d\\x85\\xd4\\x17\\x24\\x59\\x4c\\x93\\x91\\xb5\\x2b\\xa1\\x57\\xff\\x85\\xd1\\x2f\\xe9\\xd0\\xb9\\xf1\\x50\\xf8\\xc8\\xc8\\x99\\xc4\\x29\\xdc\\xcd\\x80\\x4a\\x71\\x77\\x92\\x51\\xcf\\x55\\x28\\xd7\\xf5\\x8b\\x5a\\x75\\xf7\\x40\\xc5\\x3c\\xbb\\xd4\\x5d\\x17\\x9a\\x3f\\xfe\\x76\\x6f\\x1e\\x2e\\x54\\x7c\\x9b\\x23\\xb2\\xae\\x79\\x89\\x76\\x03\\x4c\\xa6\\xd4\\x14\\x3f\\x26\\x39\\x9b\\x5d\\xa4\\x97\\x57\\xe5\\x67\\x04\\x09\\x9b\\x65\\x66\\x47\\xef\\xf9\\xeb\\x09\\xc0\\x51\\x3a\\x7f\\xa7\\xd0\\xdc\\x12\\xb1\\x32\\xcf\\x0d\\xef\\xfd\\xa4\\xb4\\x93\\x6e\\x7e\\xb0\n@const DIGEST_BAD = hex:\\x13\\xdc\\xa1\\x53\\x85\\xcb\\x4f\\x96\\x29\\xb0\\x36\\x65\\x61\\xa5\\xed\\xe0\\x4d\\x8a\\x95\\x56\\x05\\xf4\\x1c\\xdc\\x69\\x3d\\x77\\x46\\x21\\xb2\\x3f\\x66\n@const BAD_KEY = hex:\\x30\\x02\\x02\\x01\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_rsa_pkcs1_verify(&key: ptr, key_len: u64, hash_alg: u32, &digest: ptr, digest_len: u64, &sig: ptr, sig_len: u64, &out_valid: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    valid = alloc 8\n    r = call @sa_rsa_pkcs1_verify(&SPKI, 162, 0, &DIGEST, 32, &SIG, 128, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i64\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_verify(&PKCS1, 140, 0, &DIGEST, 32, &SIG, 128, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i64\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_verify(&SPKI, 162, 0, &DIGEST_BAD, 32, &SIG, 128, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_verify(&SPKI, 162, 0, &DIGEST, 32, &SIG, 127, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_verify(&SPKI, 162, 9, &DIGEST, 32, &SIG, 128, &valid)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_verify(&SPKI, 162, 1, &DIGEST, 32, &SIG, 128, &valid)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_verify(&BAD_KEY, 4, 0, &DIGEST, 32, &SIG, 128, &valid)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !valid\n    done = eq cnt, 11\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let rsasign_src = "@const PKCS8 = hex:\\x30\\x82\\x02\\x75\\x02\\x01\\x00\\x30\\x0d\\x06\\x09\\x2a\\x86\\x48\\x86\\xf7\\x0d\\x01\\x01\\x01\\x05\\x00\\x04\\x82\\x02\\x5f\\x30\\x82\\x02\\x5b\\x02\\x01\\x00\\x02\\x81\\x81\\x00\\xbc\\x5c\\x0c\\xce\\xa3\\xe3\\x3e\\xca\\x95\\xc8\\x90\\x9d\\xd9\\xdc\\x8e\\xb7\\xa0\\x2e\\x29\\x09\\xd7\\x27\\x09\\x37\\x69\\xdc\\xc7\\xd7\\xbe\\xb9\\x33\\xa6\\x3e\\xa3\\x8c\\xc2\\xe9\\xe8\\x0d\\xbd\\x6b\\x25\\xd9\\x67\\xad\\x44\\xe4\\x49\\xd0\\xd7\\x1b\\x46\\x8f\\xab\\xe5\\x6e\\xd7\\x91\\x4a\\xec\\x2c\\x51\\x64\\xdc\\xef\\x5a\\x6b\\x1a\\x31\\xf4\\x2b\\xcb\\xe7\\x4b\\x78\\xba\\x3f\\x60\\xd1\\xe1\\x08\\xe2\\xe4\\x0e\\x82\\x0f\\x5f\\x8f\\xc5\\x9b\\x05\\xab\\x02\\x92\\x7f\\x9a\\xbd\\xaa\\x48\\xd8\\xa0\\xde\\x0e\\x95\\x2f\\x20\\xd5\\xf8\\x9a\\x3e\\x8b\\xdc\\x06\\xf2\\xb0\\x2c\\x66\\x02\\x76\\x05\\xf7\\x8a\\x62\\x03\\xdc\\x61\\x27\\xc9\\x02\\x03\\x01\\x00\\x01\\x02\\x81\\x80\\x65\\x1e\\x89\\xa5\\x99\\xa8\\x12\\x7a\\x91\\x84\\xb5\\xd6\\x78\\x32\\x06\\xd0\\x1f\\x87\\x08\\x73\\x06\\xf5\\x26\\xe6\\x7f\\xc7\\x8d\\xe5\\x8d\\xb7\\x41\\x3a\\x1b\\x60\\x93\\xdd\\xc3\\xd2\\xd7\\x25\\x7c\\x53\\x3a\\x6e\\x85\\x3f\\x79\\xcb\\x02\\xf9\\xa7\\xe3\\xee\\x97\\x5a\\xb9\\x71\\xb2\\xc7\\x65\\x18\\xb9\\xad\\x8a\\x5e\\x01\\x82\\xf3\\x10\\x1a\\xb5\\xcc\\xf6\\x2f\\x27\\x6f\\x84\\x28\\x93\\xf7\\xc7\\x15\\xf9\\xd5\\xef\\x18\\xd1\\x7b\\x72\\x0f\\x57\\x16\\xad\\x7a\\x96\\xf9\\xe7\\x79\\x21\\xd9\\xb7\\xa9\\x29\\xbb\\xc5\\x37\\xf1\\x43\\xfb\\x48\\xd8\\xb9\\x1c\\xa4\\x7f\\x61\\x7f\\x07\\xf1\\x48\\xc7\\xd8\\x84\\xc8\\x0d\\x6b\\xb9\\xfd\\x02\\x41\\x00\\xeb\\x59\\x98\\xf2\\xbe\\xfc\\x6e\\x42\\x6e\\xb5\\x8a\\x4a\\xb7\\xd0\\xc5\\x51\\x7a\\x6a\\xcf\\x19\\xd3\\x91\\xfe\\x30\\x3c\\x84\\x70\\xcb\\x4b\\x54\\x23\\xb5\\xc2\\x94\\x39\\xb6\\xa1\\xc2\\xfb\\x52\\xdb\\x96\\x28\\xe3\\x61\\xa5\\xca\\x77\\x18\\xd2\\x5c\\xbb\\x59\\xeb\\x99\\x9b\\xbb\\x61\\xe1\\x3b\\x6f\\x6d\\x49\\xfb\\x02\\x41\\x00\\xcc\\xe2\\xf5\\xa4\\xb7\\x6a\\xbf\\xd4\\xd6\\xa5\\x11\\x98\\xcb\\xca\\x94\\x06\\xf9\\x4b\\x19\\xc7\\xd4\\xd2\\xa3\\x9f\\x16\\xeb\\x13\\x68\\x58\\x4d\\x1e\\x80\\x4f\\x8c\\x6b\\x5c\\x39\\x7b\\xe1\\xfc\\x20\\x21\\x3f\\x43\\x5c\\xed\\xa0\\x1e\\xcc\\x92\\x32\\xee\\x6f\\x89\\xab\\xa6\\xd0\\xe7\\x7c\\x3b\\x29\\xc5\\xce\\x0b\\x02\\x40\\x6f\\x80\\x06\\x57\\x53\\x26\\x72\\xf2\\x64\\x52\\xfb\\xce\\xc4\\x61\\x53\\x6a\\x73\\xad\\xf0\\xaa\\x52\\xb3\\x03\\x13\\x45\\x48\\x95\\xcb\\xaa\\xc7\\x95\\x17\\x82\\xb5\\x08\\xd6\\xbe\\xb2\\x8a\\xb1\\x49\\xb9\\x4d\\x6b\\xd4\\x92\\x60\\x66\\xa6\\x4a\\xdb\\x86\\x23\\x66\\xdc\\x62\\x8c\\x97\\x25\\xc7\\x2b\\xd6\\x42\\x4b\\x02\\x40\\x01\\xac\\x2c\\xa3\\x2e\\x98\\x21\\x7e\\xc4\\x4d\\xce\\xa9\\xf7\\xa7\\xec\\xb3\\x6d\\xdf\\x8e\\x13\\x52\\x8a\\x71\\xa9\\x7f\\xcf\\x65\\x76\\x29\\x9a\\x5f\\x90\\x5e\\x95\\xdf\\xde\\x7d\\xdd\\xa4\\x07\\xa1\\xdf\\x83\\x9b\\xb2\\x2b\\x82\\x6e\\x1d\\xef\\x67\\x99\\x08\\xb2\\x10\\x03\\xa9\\x9a\\xea\\x29\\xb5\\x7a\\x96\\xe7\\x02\\x40\\x42\\xe6\\x25\\x70\\x61\\x32\\xf8\\x17\\x78\\x73\\xa9\\x3d\\x48\\xdb\\xf6\\xe3\\x93\\x10\\x20\\x4f\\xa3\\x93\\x8c\\xd1\\x7d\\x7a\\x37\\x02\\x91\\x2a\\x48\\x11\\xfb\\x8a\\x67\\x0b\\xae\\x7f\\x01\\x6b\\x97\\x0c\\x0a\\x9d\\xe1\\xec\\x02\\xfc\\xb6\\x74\\x4a\\x4c\\x45\\xb9\\xe3\\x20\\xcd\\x1a\\xa3\\x08\\x04\\x69\\x87\\x72\n@const PRIV1 = hex:\\x30\\x82\\x02\\x5b\\x02\\x01\\x00\\x02\\x81\\x81\\x00\\xbc\\x5c\\x0c\\xce\\xa3\\xe3\\x3e\\xca\\x95\\xc8\\x90\\x9d\\xd9\\xdc\\x8e\\xb7\\xa0\\x2e\\x29\\x09\\xd7\\x27\\x09\\x37\\x69\\xdc\\xc7\\xd7\\xbe\\xb9\\x33\\xa6\\x3e\\xa3\\x8c\\xc2\\xe9\\xe8\\x0d\\xbd\\x6b\\x25\\xd9\\x67\\xad\\x44\\xe4\\x49\\xd0\\xd7\\x1b\\x46\\x8f\\xab\\xe5\\x6e\\xd7\\x91\\x4a\\xec\\x2c\\x51\\x64\\xdc\\xef\\x5a\\x6b\\x1a\\x31\\xf4\\x2b\\xcb\\xe7\\x4b\\x78\\xba\\x3f\\x60\\xd1\\xe1\\x08\\xe2\\xe4\\x0e\\x82\\x0f\\x5f\\x8f\\xc5\\x9b\\x05\\xab\\x02\\x92\\x7f\\x9a\\xbd\\xaa\\x48\\xd8\\xa0\\xde\\x0e\\x95\\x2f\\x20\\xd5\\xf8\\x9a\\x3e\\x8b\\xdc\\x06\\xf2\\xb0\\x2c\\x66\\x02\\x76\\x05\\xf7\\x8a\\x62\\x03\\xdc\\x61\\x27\\xc9\\x02\\x03\\x01\\x00\\x01\\x02\\x81\\x80\\x65\\x1e\\x89\\xa5\\x99\\xa8\\x12\\x7a\\x91\\x84\\xb5\\xd6\\x78\\x32\\x06\\xd0\\x1f\\x87\\x08\\x73\\x06\\xf5\\x26\\xe6\\x7f\\xc7\\x8d\\xe5\\x8d\\xb7\\x41\\x3a\\x1b\\x60\\x93\\xdd\\xc3\\xd2\\xd7\\x25\\x7c\\x53\\x3a\\x6e\\x85\\x3f\\x79\\xcb\\x02\\xf9\\xa7\\xe3\\xee\\x97\\x5a\\xb9\\x71\\xb2\\xc7\\x65\\x18\\xb9\\xad\\x8a\\x5e\\x01\\x82\\xf3\\x10\\x1a\\xb5\\xcc\\xf6\\x2f\\x27\\x6f\\x84\\x28\\x93\\xf7\\xc7\\x15\\xf9\\xd5\\xef\\x18\\xd1\\x7b\\x72\\x0f\\x57\\x16\\xad\\x7a\\x96\\xf9\\xe7\\x79\\x21\\xd9\\xb7\\xa9\\x29\\xbb\\xc5\\x37\\xf1\\x43\\xfb\\x48\\xd8\\xb9\\x1c\\xa4\\x7f\\x61\\x7f\\x07\\xf1\\x48\\xc7\\xd8\\x84\\xc8\\x0d\\x6b\\xb9\\xfd\\x02\\x41\\x00\\xeb\\x59\\x98\\xf2\\xbe\\xfc\\x6e\\x42\\x6e\\xb5\\x8a\\x4a\\xb7\\xd0\\xc5\\x51\\x7a\\x6a\\xcf\\x19\\xd3\\x91\\xfe\\x30\\x3c\\x84\\x70\\xcb\\x4b\\x54\\x23\\xb5\\xc2\\x94\\x39\\xb6\\xa1\\xc2\\xfb\\x52\\xdb\\x96\\x28\\xe3\\x61\\xa5\\xca\\x77\\x18\\xd2\\x5c\\xbb\\x59\\xeb\\x99\\x9b\\xbb\\x61\\xe1\\x3b\\x6f\\x6d\\x49\\xfb\\x02\\x41\\x00\\xcc\\xe2\\xf5\\xa4\\xb7\\x6a\\xbf\\xd4\\xd6\\xa5\\x11\\x98\\xcb\\xca\\x94\\x06\\xf9\\x4b\\x19\\xc7\\xd4\\xd2\\xa3\\x9f\\x16\\xeb\\x13\\x68\\x58\\x4d\\x1e\\x80\\x4f\\x8c\\x6b\\x5c\\x39\\x7b\\xe1\\xfc\\x20\\x21\\x3f\\x43\\x5c\\xed\\xa0\\x1e\\xcc\\x92\\x32\\xee\\x6f\\x89\\xab\\xa6\\xd0\\xe7\\x7c\\x3b\\x29\\xc5\\xce\\x0b\\x02\\x40\\x6f\\x80\\x06\\x57\\x53\\x26\\x72\\xf2\\x64\\x52\\xfb\\xce\\xc4\\x61\\x53\\x6a\\x73\\xad\\xf0\\xaa\\x52\\xb3\\x03\\x13\\x45\\x48\\x95\\xcb\\xaa\\xc7\\x95\\x17\\x82\\xb5\\x08\\xd6\\xbe\\xb2\\x8a\\xb1\\x49\\xb9\\x4d\\x6b\\xd4\\x92\\x60\\x66\\xa6\\x4a\\xdb\\x86\\x23\\x66\\xdc\\x62\\x8c\\x97\\x25\\xc7\\x2b\\xd6\\x42\\x4b\\x02\\x40\\x01\\xac\\x2c\\xa3\\x2e\\x98\\x21\\x7e\\xc4\\x4d\\xce\\xa9\\xf7\\xa7\\xec\\xb3\\x6d\\xdf\\x8e\\x13\\x52\\x8a\\x71\\xa9\\x7f\\xcf\\x65\\x76\\x29\\x9a\\x5f\\x90\\x5e\\x95\\xdf\\xde\\x7d\\xdd\\xa4\\x07\\xa1\\xdf\\x83\\x9b\\xb2\\x2b\\x82\\x6e\\x1d\\xef\\x67\\x99\\x08\\xb2\\x10\\x03\\xa9\\x9a\\xea\\x29\\xb5\\x7a\\x96\\xe7\\x02\\x40\\x42\\xe6\\x25\\x70\\x61\\x32\\xf8\\x17\\x78\\x73\\xa9\\x3d\\x48\\xdb\\xf6\\xe3\\x93\\x10\\x20\\x4f\\xa3\\x93\\x8c\\xd1\\x7d\\x7a\\x37\\x02\\x91\\x2a\\x48\\x11\\xfb\\x8a\\x67\\x0b\\xae\\x7f\\x01\\x6b\\x97\\x0c\\x0a\\x9d\\xe1\\xec\\x02\\xfc\\xb6\\x74\\x4a\\x4c\\x45\\xb9\\xe3\\x20\\xcd\\x1a\\xa3\\x08\\x04\\x69\\x87\\x72\n@const DIGEST = hex:\\x12\\xdc\\xa1\\x53\\x85\\xcb\\x4f\\x96\\x29\\xb0\\x36\\x65\\x61\\xa5\\xed\\xe0\\x4d\\x8a\\x95\\x56\\x05\\xf4\\x1c\\xdc\\x69\\x3d\\x77\\x46\\x21\\xb2\\x3f\\x66\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_rsa_pkcs1_sign(&key: ptr, key_len: u64, hash_alg: u32, &digest: ptr, digest_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_ENTRY:\n    q = add p, idx\n    v = load q+0 as u8\n    !q\n    c = call @chk(v, want)\n    !v\n    return c\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    out = alloc 512\n    olen = alloc 8\n    r = call @sa_rsa_pkcs1_sign(&PKCS8, 633, 0, &DIGEST, 32, &out, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 128)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 31)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 64, 212)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 127, 176)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_sign(&PRIV1, 607, 0, &DIGEST, 32, &out, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 31)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 127, 176)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_sign(&PKCS8, 633, 0, &DIGEST, 32, &out, 10, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 128)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_sign(&PKCS8, 633, 9, &DIGEST, 32, &out, 512, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !out\n    !olen\n    done = eq cnt, 11\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let rsaoaep_src = "@const PKCS8 = hex:\\x30\\x82\\x02\\x75\\x02\\x01\\x00\\x30\\x0d\\x06\\x09\\x2a\\x86\\x48\\x86\\xf7\\x0d\\x01\\x01\\x01\\x05\\x00\\x04\\x82\\x02\\x5f\\x30\\x82\\x02\\x5b\\x02\\x01\\x00\\x02\\x81\\x81\\x00\\xbc\\x5c\\x0c\\xce\\xa3\\xe3\\x3e\\xca\\x95\\xc8\\x90\\x9d\\xd9\\xdc\\x8e\\xb7\\xa0\\x2e\\x29\\x09\\xd7\\x27\\x09\\x37\\x69\\xdc\\xc7\\xd7\\xbe\\xb9\\x33\\xa6\\x3e\\xa3\\x8c\\xc2\\xe9\\xe8\\x0d\\xbd\\x6b\\x25\\xd9\\x67\\xad\\x44\\xe4\\x49\\xd0\\xd7\\x1b\\x46\\x8f\\xab\\xe5\\x6e\\xd7\\x91\\x4a\\xec\\x2c\\x51\\x64\\xdc\\xef\\x5a\\x6b\\x1a\\x31\\xf4\\x2b\\xcb\\xe7\\x4b\\x78\\xba\\x3f\\x60\\xd1\\xe1\\x08\\xe2\\xe4\\x0e\\x82\\x0f\\x5f\\x8f\\xc5\\x9b\\x05\\xab\\x02\\x92\\x7f\\x9a\\xbd\\xaa\\x48\\xd8\\xa0\\xde\\x0e\\x95\\x2f\\x20\\xd5\\xf8\\x9a\\x3e\\x8b\\xdc\\x06\\xf2\\xb0\\x2c\\x66\\x02\\x76\\x05\\xf7\\x8a\\x62\\x03\\xdc\\x61\\x27\\xc9\\x02\\x03\\x01\\x00\\x01\\x02\\x81\\x80\\x65\\x1e\\x89\\xa5\\x99\\xa8\\x12\\x7a\\x91\\x84\\xb5\\xd6\\x78\\x32\\x06\\xd0\\x1f\\x87\\x08\\x73\\x06\\xf5\\x26\\xe6\\x7f\\xc7\\x8d\\xe5\\x8d\\xb7\\x41\\x3a\\x1b\\x60\\x93\\xdd\\xc3\\xd2\\xd7\\x25\\x7c\\x53\\x3a\\x6e\\x85\\x3f\\x79\\xcb\\x02\\xf9\\xa7\\xe3\\xee\\x97\\x5a\\xb9\\x71\\xb2\\xc7\\x65\\x18\\xb9\\xad\\x8a\\x5e\\x01\\x82\\xf3\\x10\\x1a\\xb5\\xcc\\xf6\\x2f\\x27\\x6f\\x84\\x28\\x93\\xf7\\xc7\\x15\\xf9\\xd5\\xef\\x18\\xd1\\x7b\\x72\\x0f\\x57\\x16\\xad\\x7a\\x96\\xf9\\xe7\\x79\\x21\\xd9\\xb7\\xa9\\x29\\xbb\\xc5\\x37\\xf1\\x43\\xfb\\x48\\xd8\\xb9\\x1c\\xa4\\x7f\\x61\\x7f\\x07\\xf1\\x48\\xc7\\xd8\\x84\\xc8\\x0d\\x6b\\xb9\\xfd\\x02\\x41\\x00\\xeb\\x59\\x98\\xf2\\xbe\\xfc\\x6e\\x42\\x6e\\xb5\\x8a\\x4a\\xb7\\xd0\\xc5\\x51\\x7a\\x6a\\xcf\\x19\\xd3\\x91\\xfe\\x30\\x3c\\x84\\x70\\xcb\\x4b\\x54\\x23\\xb5\\xc2\\x94\\x39\\xb6\\xa1\\xc2\\xfb\\x52\\xdb\\x96\\x28\\xe3\\x61\\xa5\\xca\\x77\\x18\\xd2\\x5c\\xbb\\x59\\xeb\\x99\\x9b\\xbb\\x61\\xe1\\x3b\\x6f\\x6d\\x49\\xfb\\x02\\x41\\x00\\xcc\\xe2\\xf5\\xa4\\xb7\\x6a\\xbf\\xd4\\xd6\\xa5\\x11\\x98\\xcb\\xca\\x94\\x06\\xf9\\x4b\\x19\\xc7\\xd4\\xd2\\xa3\\x9f\\x16\\xeb\\x13\\x68\\x58\\x4d\\x1e\\x80\\x4f\\x8c\\x6b\\x5c\\x39\\x7b\\xe1\\xfc\\x20\\x21\\x3f\\x43\\x5c\\xed\\xa0\\x1e\\xcc\\x92\\x32\\xee\\x6f\\x89\\xab\\xa6\\xd0\\xe7\\x7c\\x3b\\x29\\xc5\\xce\\x0b\\x02\\x40\\x6f\\x80\\x06\\x57\\x53\\x26\\x72\\xf2\\x64\\x52\\xfb\\xce\\xc4\\x61\\x53\\x6a\\x73\\xad\\xf0\\xaa\\x52\\xb3\\x03\\x13\\x45\\x48\\x95\\xcb\\xaa\\xc7\\x95\\x17\\x82\\xb5\\x08\\xd6\\xbe\\xb2\\x8a\\xb1\\x49\\xb9\\x4d\\x6b\\xd4\\x92\\x60\\x66\\xa6\\x4a\\xdb\\x86\\x23\\x66\\xdc\\x62\\x8c\\x97\\x25\\xc7\\x2b\\xd6\\x42\\x4b\\x02\\x40\\x01\\xac\\x2c\\xa3\\x2e\\x98\\x21\\x7e\\xc4\\x4d\\xce\\xa9\\xf7\\xa7\\xec\\xb3\\x6d\\xdf\\x8e\\x13\\x52\\x8a\\x71\\xa9\\x7f\\xcf\\x65\\x76\\x29\\x9a\\x5f\\x90\\x5e\\x95\\xdf\\xde\\x7d\\xdd\\xa4\\x07\\xa1\\xdf\\x83\\x9b\\xb2\\x2b\\x82\\x6e\\x1d\\xef\\x67\\x99\\x08\\xb2\\x10\\x03\\xa9\\x9a\\xea\\x29\\xb5\\x7a\\x96\\xe7\\x02\\x40\\x42\\xe6\\x25\\x70\\x61\\x32\\xf8\\x17\\x78\\x73\\xa9\\x3d\\x48\\xdb\\xf6\\xe3\\x93\\x10\\x20\\x4f\\xa3\\x93\\x8c\\xd1\\x7d\\x7a\\x37\\x02\\x91\\x2a\\x48\\x11\\xfb\\x8a\\x67\\x0b\\xae\\x7f\\x01\\x6b\\x97\\x0c\\x0a\\x9d\\xe1\\xec\\x02\\xfc\\xb6\\x74\\x4a\\x4c\\x45\\xb9\\xe3\\x20\\xcd\\x1a\\xa3\\x08\\x04\\x69\\x87\\x72\n@const CT = hex:\\x2a\\x26\\x5c\\xc5\\xde\\x8c\\xff\\xb5\\x49\\xba\\xba\\x27\\x90\\xfb\\x78\\x09\\x0f\\x1a\\x46\\x1a\\x49\\x67\\xd9\\x39\\xcd\\x1d\\x18\\xbc\\x06\\x64\\xc9\\xd1\\xba\\x17\\x93\\x9c\\x63\\xef\\x52\\x22\\xe1\\x57\\xd3\\x2a\\x46\\x94\\x1c\\xd9\\x1e\\xb6\\x30\\x2a\\xb8\\xf9\\xd0\\xaf\\xa6\\x3a\\x3a\\x3d\\xb3\\x62\\x6b\\x4a\\xa0\\x49\\xef\\x8f\\x46\\xb3\\x8a\\x11\\x31\\x5a\\x95\\x54\\x6d\\xb2\\x44\\x01\\xe4\\xd4\\x76\\xd6\\xd1\\xcf\\x71\\xef\\x5b\\x0e\\x27\\x10\\x40\\xcb\\x4e\\x0f\\xb0\\xf1\\xfd\\xda\\x74\\x86\\xfd\\x25\\x1b\\xc0\\xd7\\xe8\\x0d\\x3a\\x28\\x59\\x72\\xbc\\x19\\xa7\\x19\\xa9\\x9f\\x5f\\x67\\x9e\\x8e\\x32\\xe7\\x94\\xce\\x00\n@const CT_BAD = hex:\\x2a\\x26\\x5c\\xc5\\xde\\x8c\\xff\\xb5\\x49\\xba\\xbb\\x27\\x90\\xfb\\x78\\x09\\x0f\\x1a\\x46\\x1a\\x49\\x67\\xd9\\x39\\xcd\\x1d\\x18\\xbc\\x06\\x64\\xc9\\xd1\\xba\\x17\\x93\\x9c\\x63\\xef\\x52\\x22\\xe1\\x57\\xd3\\x2a\\x46\\x94\\x1c\\xd9\\x1e\\xb6\\x30\\x2a\\xb8\\xf9\\xd0\\xaf\\xa6\\x3a\\x3a\\x3d\\xb3\\x62\\x6b\\x4a\\xa0\\x49\\xef\\x8f\\x46\\xb3\\x8a\\x11\\x31\\x5a\\x95\\x54\\x6d\\xb2\\x44\\x01\\xe4\\xd4\\x76\\xd6\\xd1\\xcf\\x71\\xef\\x5b\\x0e\\x27\\x10\\x40\\xcb\\x4e\\x0f\\xb0\\xf1\\xfd\\xda\\x74\\x86\\xfd\\x25\\x1b\\xc0\\xd7\\xe8\\x0d\\x3a\\x28\\x59\\x72\\xbc\\x19\\xa7\\x19\\xa9\\x9f\\x5f\\x67\\x9e\\x8e\\x32\\xe7\\x94\\xce\\x00\n@const LABEL = utf8:\"lbl\"\n@const LABEL_BAD = utf8:\"xxx\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_rsa_oaep_sha256_decrypt(&key: ptr, key_len: u64, &label: ptr, label_len: u64, &ct: ptr, ct_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_ENTRY:\n    q = add p, idx\n    v = load q+0 as u8\n    !q\n    c = call @chk(v, want)\n    !v\n    return c\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    out = alloc 512\n    olen = alloc 8\n    r = call @sa_rsa_oaep_sha256_decrypt(&PKCS8, 633, &LABEL, 3, &CT, 128, &out, 512, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 10)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 0, 104)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&out, 9, 112)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_oaep_sha256_decrypt(&PKCS8, 633, &LABEL_BAD, 3, &CT, 128, &out, 512, &olen)\n    c = call @chk(r, 4)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_oaep_sha256_decrypt(&PKCS8, 633, &LABEL, 3, &CT_BAD, 128, &out, 512, &olen)\n    c = call @chk(r, 4)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_oaep_sha256_decrypt(&PKCS8, 633, &LABEL, 3, &CT, 127, &out, 512, &olen)\n    c = call @chk(r, 4)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_oaep_sha256_decrypt(&PKCS8, 633, &LABEL, 3, &CT, 128, &out, 5, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 10)\n    cnt = add cnt, c\n    !c\n    !out\n    !olen\n    done = eq cnt, 9\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpwsv2_src = "@const URL_CLOSED = utf8:\"ws://127.0.0.1:9/x\"\n@const MSG = utf8:\"hello\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_client_new_v2(use_tls: u8, &ca_bundle_path: ptr, ca_bundle_path_len: u64, &out_client: ptr) -> u32\n@extern sa_http_client_websocket_connect_v2(client: ptr, &url: ptr, url_len: u64, timeout_ms: u32, &out_ws: ptr) -> u32\n@extern sa_http_websocket_poll_v2(ws: ptr, interests: u32, timeout_ms: u32, &out_events: ptr) -> u32\n@extern sa_http_websocket_read_v2(ws: ptr, max_len: u64, &out_opcode: ptr, &out_ptr: ptr, &out_len: ptr) -> u32\n@extern sa_http_websocket_write_v2(ws: ptr, opcode: u8, &data: ptr, data_len: u64, &out_written: ptr) -> u32\n@extern sa_http_websocket_close_v2(ws: ptr, code: u16, &reason: ptr, reason_len: u64) -> u32\n@extern sa_http_websocket_free_v2(ws: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    cslot = alloc 8\n    wslot = alloc 8\n    eslot = alloc 8\n    oslot = alloc 8\n    pslot = alloc 8\n    lslot = alloc 8\n    r = call @sa_http_client_new_v2(0, &MSG, 0, &cslot)\n    client = load cslot+0 as i64\n    r = call @sa_http_client_websocket_connect_v2(client, &URL_CLOSED, 18, 1000, &wslot)\n    c = call @chk(r, 6)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_websocket_connect_v2(0, &URL_CLOSED, 18, 1000, &wslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_websocket_poll_v2(0, 3, 0, &eslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_websocket_read_v2(0, 4096, &oslot, &pslot, &lslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_websocket_write_v2(0, 3, &MSG, 5, &lslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_websocket_write_v2(0, 9, &MSG, 200, &lslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_websocket_close_v2(0, 1005, &MSG, 0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_websocket_free_v2(0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    !cslot\n    !wslot\n    !eslot\n    !oslot\n    !pslot\n    !lslot\n    done = eq cnt, 8\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpwsunix_src = "@const URL = utf8:\"ws://127.0.0.1:9/x\"\n@const SOCK = utf8:\"/tmp/bear-no-such-ws.sock\"\n@const KEY = utf8:\"x-test\"\n@const VAL = utf8:\"bear\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_client_new_v2(use_tls: u8, &ca_bundle_path: ptr, ca_bundle_path_len: u64, &out_client: ptr) -> u32\n@extern sa_http_client_req_new_v2(client: ptr, method: u8, &url: ptr, url_len: u64, &out_req: ptr) -> u32\n@extern sa_http_client_req_add_header_v2(req: ptr, &key: ptr, key_len: u64, &value: ptr, value_len: u64) -> u32\n@extern sa_http_client_websocket_connect_unix_v2(client: ptr, &socket_path: ptr, socket_path_len: u64, &url: ptr, url_len: u64, timeout_ms: u32, &out_ws: ptr) -> u32\n@extern sa_http_client_req_websocket_connect_v2(req: ptr, timeout_ms: u32, &out_ws: ptr) -> u32\n@extern sa_http_client_req_websocket_connect_unix_v2(req: ptr, &socket_path: ptr, socket_path_len: u64, timeout_ms: u32, &out_ws: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    cslot = alloc 8\n    qslot = alloc 8\n    wslot = alloc 8\n    r = call @sa_http_client_new_v2(0, &KEY, 0, &cslot)\n    client = load cslot+0 as i64\n    r = call @sa_http_client_req_new_v2(client, 1, &URL, 18, &qslot)\n    req = load qslot+0 as i64\n    r = call @sa_http_client_req_add_header_v2(req, &KEY, 6, &VAL, 4)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_websocket_connect_unix_v2(client, &SOCK, 25, &URL, 18, 1000, &wslot)\n    c = call @chk(r, 6)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_websocket_connect_unix_v2(0, &SOCK, 25, &URL, 18, 1000, &wslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_websocket_connect_unix_v2(client, &SOCK, 0, &URL, 18, 1000, &wslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_websocket_connect_v2(req, 1000, &wslot)\n    c = call @chk(r, 6)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_websocket_connect_v2(0, 1000, &wslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_websocket_connect_unix_v2(req, &SOCK, 25, 1000, &wslot)\n    c = call @chk(r, 6)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_websocket_connect_unix_v2(req, &SOCK, 0, 1000, &wslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_websocket_connect_unix_v2(0, &SOCK, 25, 1000, &wslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    !cslot\n    !qslot\n    !wslot\n    done = eq cnt, 9\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpsse_src = "@const URL = utf8:\"http://127.0.0.1:9/sse\"\n@const BODY = utf8:\"{}\"\n@const KEY = utf8:\"secret\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_client_sse_post(&url: ptr, url_len: u64, &body: ptr, body_len: u64, &key: ptr, key_len: u64, &out_handle: ptr) -> u32\n@extern sa_http_client_sse_read(handle: ptr, &buf: ptr, buf_cap: u64, &out_len: ptr) -> u32\n@extern sa_http_client_sse_poll(handle: ptr, &out_done: ptr) -> u32\n@extern sa_http_client_sse_status(handle: ptr) -> u16\n@extern sa_http_client_sse_free(handle: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    hslot = alloc 8\n    dslot = alloc 8\n    lslot = alloc 8\n    buf = alloc 64\n    r = call @sa_http_client_sse_post(&URL, 22, &BODY, 2, &KEY, 6, &hslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    handle = load hslot+0 as i64\n    big = gt handle, 0\n    c = call @chk(big, 1)\n    cnt = add cnt, c\n    !c\n    !big\n    r = call @sa_http_client_sse_poll(handle, &dslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    donev = load dslot+0 as u8\n    c = call @chk(donev, 2)\n    cnt = add cnt, c\n    !c\n    st = call @sa_http_client_sse_status(handle)\n    c = call @chk(st, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_sse_read(handle, &buf, 64, &lslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    n = load lslot+0 as i64\n    c = call @chk(n, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_sse_free(handle)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_sse_free(handle)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_sse_read(0, &buf, 64, &lslot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_sse_poll(0, &dslot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    st = call @sa_http_client_sse_status(0)\n    c = call @chk(st, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_sse_free(0)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !hslot\n    !dslot\n    !lslot\n    !buf\n    done = eq cnt, 13\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpsrv2_src = "@const HOST = utf8:\"127.0.0.1\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_server_new_v2(&out_server: ptr) -> u32\n@extern sa_http_server_start_v2(server: ptr, &host: ptr, host_len: u64, port: u16) -> u32\n@extern sa_http_server_accept_v2(server: ptr, timeout_ms: u32, &out_req: ptr) -> u32\n@extern sa_http_server_try_ready_v2(server: ptr, parse_ms: u32, &out_req: ptr) -> u32\n@extern sa_http_server_hist_v2(server: ptr, segment: u32, bucket: u32) -> u64\n@extern sa_http_server_hist_reset_v2(server: ptr) -> u32\n@extern sa_http_server_req_free_v2(req: ptr) -> u32\n@extern sa_http_server_resp_new_v2(req: ptr, status: u16, &out_resp: ptr) -> u32\n@extern sa_http_server_resp_free_v2(resp: ptr) -> u32\n@extern sa_http_server_free_v2(server: ptr) -> u32\n@extern sa_http_server_req_get_target_v2(req: ptr, &out_target: ptr, &out_len: ptr) -> u32\n@extern sa_http_server_req_get_query_v2(req: ptr, &out_query: ptr, &out_len: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    sslot = alloc 8\n    qslot = alloc 8\n    pslot = alloc 8\n    lslot = alloc 8\n    r = call @sa_http_server_new_v2(&sslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    srv = load sslot+0 as i64\n    r = call @sa_http_server_start_v2(srv, &HOST, 9, 0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_try_ready_v2(srv, 100, &qslot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_try_ready_v2(srv, 0, &qslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_accept_v2(srv, 50, &qslot)\n    c = call @chk(r, 3)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_accept_v2(srv, 0, &qslot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    hv = call @sa_http_server_hist_v2(srv, 0, 0)\n    c = call @chk(hv, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_hist_reset_v2(srv)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_hist_reset_v2(0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_start_v2(0, &HOST, 9, 0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_new_v2(0, 200, &pslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_req_free_v2(0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_free_v2(0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_req_get_target_v2(0, &pslot, &lslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_req_get_query_v2(0, &pslot, &lslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_free_v2(srv)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_free_v2(srv)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    !sslot\n    !qslot\n    !pslot\n    !lslot\n    done = eq cnt, 17\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpsrvresp2_src = "@const HNAME = utf8:\"x-test\"\n@const HVAL = utf8:\"bear\"\n@const BODY = utf8:\"hello\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_server_resp_add_header_v2(resp: ptr, &name: ptr, name_len: u64, &value: ptr, value_len: u64) -> u32\n@extern sa_http_server_resp_send_v2(resp: ptr, &body: ptr, body_len: u64, timeout_ms: u32) -> u32\n@extern sa_http_server_resp_send_head_v2(resp: ptr, content_length: u64, timeout_ms: u32) -> u32\n@extern sa_http_server_resp_stream_new_v2(req: ptr, status: u16, &out_resp: ptr) -> u32\n@extern sa_http_server_resp_stream_add_header_v2(resp: ptr, &name: ptr, name_len: u64, &value: ptr, value_len: u64) -> u32\n@extern sa_http_server_resp_stream_write_v2(resp: ptr, &body: ptr, body_len: u64, timeout_ms: u32) -> u32\n@extern sa_http_server_resp_stream_flush_v2(resp: ptr) -> u32\n@extern sa_http_server_resp_stream_end_v2(resp: ptr, timeout_ms: u32) -> u32\n@extern sa_http_server_resp_stream_free_v2(resp: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    slot = alloc 8\n    r = call @sa_http_server_resp_add_header_v2(0, &HNAME, 6, &HVAL, 4)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_send_v2(0, &BODY, 5, 100)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_send_head_v2(0, 5, 100)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_stream_new_v2(0, 200, &slot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_stream_add_header_v2(0, &HNAME, 6, &HVAL, 4)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_stream_write_v2(0, &BODY, 5, 100)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_stream_flush_v2(0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_stream_end_v2(0, 100)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_stream_free_v2(0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    !slot\n    done = eq cnt, 9\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpsrvpeer_src = "@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_server_req_peer_addr_v2(req: ptr, &out: ptr, out_cap: u64, &out_len: ptr, &out_port: ptr) -> u32\n@extern sa_http_server_resp_send_file_v2(resp: ptr, file_fd: i64, offset: u64, count: u64, timeout_ms: u32, &out_sent: ptr) -> u32\n@extern sa_http_server_set_max_body_bytes(server: ptr, max_bytes: u64) -> u32\n@extern sa_http_server_stop_serving(server: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    buf = alloc 64\n    lslot = alloc 8\n    pslot = alloc 8\n    r = call @sa_http_server_req_peer_addr_v2(0, &buf, 64, &lslot, &pslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_resp_send_file_v2(0, 0, 0, 0, 100, &lslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_set_max_body_bytes(0, 1024)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_stop_serving(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !buf\n    !lslot\n    !pslot\n    done = eq cnt, 4\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpsrvws_src = "@const BODY = utf8:\"hello\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_server_websocket_upgrade(req: ptr, &out_ws: ptr) -> u32\n@extern sa_http_server_websocket_read(ws: ptr, max_len: u64, &out_opcode: ptr, &out_data: ptr, &out_len: ptr) -> u32\n@extern sa_http_server_websocket_write(ws: ptr, opcode: u8, &data: ptr, data_len: u64) -> u32\n@extern sa_http_server_websocket_free(ws: ptr) -> u32\n@extern sa_http_server_websocket_upgrade_v2(req: ptr, &out_ws: ptr) -> u32\n@extern sa_http_server_websocket_read_v2(ws: ptr, max_len: u64, &out_opcode: ptr, &out_data: ptr, &out_len: ptr) -> u32\n@extern sa_http_server_websocket_write_v2(ws: ptr, opcode: u8, &data: ptr, data_len: u64, &out_written: ptr) -> u32\n@extern sa_http_server_websocket_poll_v2(ws: ptr, interests: u32, timeout_ms: u32, &out_events: ptr) -> u32\n@extern sa_http_server_websocket_close_v2(ws: ptr, code: u16, &reason: ptr, reason_len: u64) -> u32\n@extern sa_http_server_websocket_free_v2(ws: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    slot = alloc 8\n    oslot = alloc 8\n    dslot = alloc 8\n    lslot = alloc 8\n    r = call @sa_http_server_websocket_upgrade(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_websocket_read(0, 64, &oslot, &dslot, &lslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_websocket_write(0, 1, &BODY, 5)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_websocket_free(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_websocket_upgrade_v2(0, &slot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_websocket_read_v2(0, 64, &oslot, &dslot, &lslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_websocket_write_v2(0, 1, &BODY, 5, &lslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_websocket_poll_v2(0, 1, 0, &oslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_websocket_close_v2(0, 1000, &BODY, 3)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_server_websocket_free_v2(0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    !slot\n    !oslot\n    !dslot\n    !lslot\n    done = eq cnt, 10\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpsseturn_src = "@const URL = utf8:\"ftp://127.0.0.1:9/sse\"\n@const BODY = utf8:\"{}\"\n@const KEY = utf8:\"secret\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_client_sse_turn(&url: ptr, url_len: u64, &body: ptr, body_len: u64, &key: ptr, key_len: u64, api_mode: u64, &out_text: ptr, &out_text_len: ptr, &out_calls: ptr, &out_calls_len: ptr) -> u32\n@extern sa_http_client_sse_turn_ex(&url: ptr, url_len: u64, &body: ptr, body_len: u64, &key: ptr, key_len: u64, api_mode: u64, &out_text: ptr, &out_text_len: ptr, &out_calls: ptr, &out_calls_len: ptr, &out_usage: ptr, &out_usage_len: ptr, &out_reasoning: ptr, &out_reasoning_len: ptr) -> u32\n@extern sa_http_client_sse_turn_free(&buf: ptr, len: u64) -> void\n@extern sa_http_client_sse_turn_free_all(&text: ptr, text_len: u64, &calls: ptr, calls_len: u64, &usage: ptr, usage_len: u64, &reasoning: ptr, reasoning_len: u64) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    tslot = alloc 8\n    tlslot = alloc 8\n    cslot = alloc 8\n    clslot = alloc 8\n    uslot = alloc 8\n    ulslot = alloc 8\n    rslot = alloc 8\n    rlslot = alloc 8\n    r = call @sa_http_client_sse_turn(&URL, 21, &BODY, 2, &KEY, 6, 1, &tslot, &tlslot, &cslot, &clslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_sse_turn_ex(&URL, 21, &BODY, 2, &KEY, 6, 0, &tslot, &tlslot, &cslot, &clslot, &uslot, &ulslot, &rslot, &rlslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    call @sa_http_client_sse_turn_free(&BODY, 2)\n    r = call @sa_http_client_sse_turn_free_all(&BODY, 0, &BODY, 0, &BODY, 0, &BODY, 0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !tslot\n    !tlslot\n    !cslot\n    !clslot\n    !uslot\n    !ulslot\n    !rslot\n    !rlslot\n    done = eq cnt, 3\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpsrvserve_src = "@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_server_serve_threaded(server: ptr, num_threads: u32, handler: ptr, handler_ctx: ptr, max_requests: u64) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    r = call @sa_http_server_serve_threaded(0, 0, 0, 0, 1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    done = eq cnt, 1\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let netlegacy2_src = "@const HOST = utf8:\"127.0.0.1\"\n@const MSG = utf8:\"ping\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_net_udp_bind(&host: ptr, host_len: u64, port: u16) -> i32\n@extern sa_net_udp_connect(socket: u64, &host: ptr, host_len: u64, port: u16) -> i32\n@extern sa_net_udp_send(socket: u64, &buf: ptr, len: u64) -> i32\n@extern sa_net_udp_recv(socket: u64, buf: ptr, cap: u64) -> i32\n@extern sa_net_udp_peek(socket: u64, buf: ptr, cap: u64) -> i32\n@extern sa_net_udp_send_to(socket: u64, &buf: ptr, len: u64, &host: ptr, host_len: u64, port: u16) -> i32\n@extern sa_net_udp_recv_from(socket: u64, buf: ptr, cap: u64, &out_addr: ptr) -> i32\n@extern sa_net_udp_peek_from(socket: u64, buf: ptr, cap: u64, &out_addr: ptr) -> i32\n@extern sa_net_udp_local_addr(socket: u64) -> i32\n@extern sa_net_udp_set_read_timeout(socket: u64, timeout_ns: u64) -> i32\n@extern sa_net_udp_set_write_timeout(socket: u64, timeout_ns: u64) -> i32\n@extern sa_net_udp_set_nonblocking(socket: u64, enabled: i32) -> i32\n@extern sa_net_udp_set_broadcast(socket: u64, enabled: i32) -> i32\n@extern sa_net_udp_set_ttl(socket: u64, ttl: u32) -> i32\n@extern sa_net_udp_join_multicast_v4(socket: u64, &multi_host: ptr, multi_host_len: u64, &interface_host: ptr, interface_host_len: u64) -> i32\n@extern sa_net_udp_leave_multicast_v4(socket: u64, &multi_host: ptr, multi_host_len: u64, &interface_host: ptr, interface_host_len: u64) -> i32\n@extern sa_net_udp_join_multicast_v6(socket: u64, &multi_host: ptr, multi_host_len: u64, interface_index: u32) -> i32\n@extern sa_net_udp_leave_multicast_v6(socket: u64, &multi_host: ptr, multi_host_len: u64, interface_index: u32) -> i32\n@extern sa_net_udp_close(socket: u64) -> i32\n@extern sa_net_tcp_stream_peek(stream: u64, buf: ptr, cap: u64) -> i32\n@extern sa_net_tcp_stream_write(stream: u64, &buf: ptr, len: u64) -> i32\n@extern sa_net_tcp_stream_set_read_timeout(stream: u64, timeout_ns: u64) -> i32\n@extern sa_net_tcp_stream_set_write_timeout(stream: u64, timeout_ns: u64) -> i32\n@extern sa_net_tcp_stream_set_nonblocking(stream: u64, enabled: i32) -> i32\n@extern sa_net_tcp_stream_set_nodelay(stream: u64, enabled: i32) -> i32\n@extern sa_net_tcp_stream_set_ttl(stream: u64, ttl: u32) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkn(v: i64) -> i64:\nL_ENTRY:\n    c = slt v, 0\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    a = call @sa_net_udp_bind(&HOST, 9, 0)\n    pos = sgt a, 0\n    c = call @chk(pos, 1)\n    cnt = add cnt, c\n    !c\n    !pos\n    r = call @sa_net_udp_set_read_timeout(a, 1000000000)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_set_write_timeout(a, 1000000000)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_set_broadcast(a, 1)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_set_ttl(a, 64)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_set_nonblocking(a, 1)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    la = call @sa_net_udp_local_addr(a)\n    pos = sgt la, 0\n    c = call @chk(pos, 1)\n    cnt = add cnt, c\n    !c\n    !pos\n    !la\n    r = call @sa_net_udp_connect(a, &HOST, 9, 9)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    buf = alloc 16\n    aslot = alloc 8\n    r = call @sa_net_udp_recv(a, buf, 16)\n    c = call @chkn(r)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_peek(a, buf, 16)\n    c = call @chkn(r)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_recv_from(a, buf, 16, &aslot)\n    c = call @chkn(r)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_peek_from(a, buf, 16, &aslot)\n    c = call @chkn(r)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_join_multicast_v4(a, &HOST, 9, &HOST, 9)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_leave_multicast_v4(a, &HOST, 9, &HOST, 9)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_join_multicast_v6(a, &HOST, 9, 0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_leave_multicast_v6(a, &HOST, 9, 0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_send(999999, &MSG, 4)\n    c = call @chkn(r)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_send_to(999999, &MSG, 4, &HOST, 9, 9)\n    c = call @chkn(r)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_tcp_stream_peek(999999, buf, 16)\n    c = call @chkn(r)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_tcp_stream_write(999999, &MSG, 4)\n    c = call @chkn(r)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_tcp_stream_set_read_timeout(999999, 1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_tcp_stream_set_write_timeout(999999, 1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_tcp_stream_set_nonblocking(999999, 1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_tcp_stream_set_nodelay(999999, 1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_tcp_stream_set_ttl(999999, 64)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_net_udp_close(a)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !a\n    !buf\n    !aslot\n    done = eq cnt, 26\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let wsclient_src = "@const WSS = utf8:\"wss://127.0.0.1/ws\"\n@const BAD = utf8:\"http://x/\"\n@const MSG = utf8:\"hi\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_std_ws_client_supported(&out_supported: ptr) -> i32\n@extern sa_std_ws_client_connect(&url: ptr, url_len: u64, &out_handle: ptr) -> i32\n@extern sa_std_ws_client_add_ca_file(&path: ptr, path_len: u64) -> i32\n@extern sa_std_ws_client_send_text(handle: u64, &buf: ptr, len: u64) -> i32\n@extern sa_std_ws_client_send_binary(handle: u64, &buf: ptr, len: u64) -> i32\n@extern sa_std_ws_client_ping(handle: u64, &buf: ptr, len: u64) -> i32\n@extern sa_std_ws_client_recv(handle: u64, &out_opcode: ptr, &out_buf_handle: ptr) -> i32\n@extern sa_std_ws_client_close(handle: u64, code: u16, &reason: ptr, reason_len: u64) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    sslot = alloc 8\n    r = call @sa_std_ws_client_supported(&sslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    sv = load sslot+0 as i32\n    c = call @chk(sv, 1)\n    cnt = add cnt, c\n    !c\n    hslot = alloc 8\n    r = call @sa_std_ws_client_connect(&WSS, 18, &hslot)\n    c = call @chk(r, -5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ws_client_connect(&BAD, 9, &hslot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ws_client_add_ca_file(&BAD, 9)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ws_client_send_text(0, &MSG, 2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ws_client_send_binary(0, &MSG, 2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ws_client_ping(0, &MSG, 2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    oslot = alloc 8\n    bslot = alloc 8\n    r = call @sa_std_ws_client_recv(0, &oslot, &bslot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ws_client_close(0, 1000, &MSG, 2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !sslot\n    !hslot\n    !oslot\n    !bslot\n    done = eq cnt, 10\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let http2settings_src = "@const SETTINGS = utf8:\"{\\\"headerTableSize\\\":4096,\\\"enablePush\\\":false,\\\"initialWindowSize\\\":65535,\\\"customSettings\\\":{\\\"99\\\":7}}\"\n@const PREFACE = utf8:\"PRI * HTTP/2.0\\r\\n\\r\\nSM\\r\\n\\r\\n\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_std_http2_get_packed_settings(&settings_json: ptr, settings_json_len: u64, &out_handle: ptr) -> i32\n@extern sa_std_http2_get_unpacked_settings_json(buf: ptr, buf_len: u64, &out_handle: ptr) -> i32\n@extern sa_std_http2_perform_server_handshake(input: ptr, input_len: u64, &settings_json: ptr, settings_json_len: u64, &out_bytes: ptr, &out_json: ptr) -> i32\n@extern sa_std_http2_client_request(&url: ptr, url_len: u64, &method: ptr, method_len: u64, &body: ptr, body_len: u64, &out_handle: ptr) -> i32\n@extern sa_std_http2_buffer_data(buffer: u64) -> &ptr\n@extern sa_std_http2_buffer_len(buffer: u64) -> u64\n@extern sa_std_http2_buffer_free(^buffer: u64) -> i32\n@extern sa_print_bytes(msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    pslot = alloc 8\n    r = call @sa_std_http2_get_packed_settings(&SETTINGS, 95, &pslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    ph = load pslot+0 as i64\n    pl = call @sa_std_http2_buffer_len(ph)\n    c = call @chk(pl, 24)\n    cnt = add cnt, c\n    !c\n    pp = call @sa_std_http2_buffer_data(ph)\n    b0 = load pp+0 as u8\n    c = call @chk(b0, 0)\n    cnt = add cnt, c\n    !c\n    b1 = load pp+1 as u8\n    c = call @chk(b1, 99)\n    cnt = add cnt, c\n    !c\n    uslot = alloc 8\n    r = call @sa_std_http2_get_unpacked_settings_json(pp, pl, &uslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    uh = load uslot+0 as i64\n    ul = call @sa_std_http2_buffer_len(uh)\n    pos = sgt ul, 50\n    c = call @chk(pos, 1)\n    cnt = add cnt, c\n    !c\n    !pos\n    up = call @sa_std_http2_buffer_data(uh)\n    call @sa_print_bytes(up, ul)\n    r = call @sa_std_http2_buffer_free(^uh)\n    !r\n    input = alloc 64\n    i = 0\nL_COPY:\n    done_copy = eq i, 24\n    br done_copy -> L_FRAME, L_COPY1\nL_COPY1:\n    !done_copy\n    src = &PREFACE\n    sp = ptr_add src, i\n    b = load sp+0 as u8\n    dp = ptr_add input, i\n    store dp+0, b as u8\n    !sp\n    !dp\n    i = add i, 1\n    jmp L_COPY\nL_FRAME:\n    !done_copy\n    !i\n    store input+24, 0 as u8\n    store input+25, 0 as u8\n    store input+26, 6 as u8\n    store input+27, 4 as u8\n    store input+28, 0 as u8\n    store input+29, 0 as u8\n    store input+30, 0 as u8\n    store input+31, 0 as u8\n    store input+32, 0 as u8\n    store input+33, 0 as u8\n    store input+34, 3 as u8\n    store input+35, 0 as u8\n    store input+36, 0 as u8\n    store input+37, 0 as u8\n    store input+38, 100 as u8\n    bslot = alloc 8\n    jslot = alloc 8\n    r = call @sa_std_http2_perform_server_handshake(input, 39, &SETTINGS, 95, &bslot, &jslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    bh = load bslot+0 as i64\n    bl = call @sa_std_http2_buffer_len(bh)\n    c = call @chk(bl, 42)\n    cnt = add cnt, c\n    !c\n    bp = call @sa_std_http2_buffer_data(bh)\n    b3 = load bp+3 as u8\n    c = call @chk(b3, 4)\n    cnt = add cnt, c\n    !c\n    jh = load jslot+0 as i64\n    jl = call @sa_std_http2_buffer_len(jh)\n    jp = call @sa_std_http2_buffer_data(jh)\n    call @sa_print_bytes(jp, jl)\n    r = call @sa_std_http2_buffer_free(^bh)\n    !r\n    r = call @sa_std_http2_buffer_free(^jh)\n    !r\n    r = call @sa_std_http2_buffer_free(^ph)\n    !r\n    cslot = alloc 8\n    r = call @sa_std_http2_client_request(&SETTINGS, 4, &SETTINGS, 3, &SETTINGS, 0, &cslot)\n    pos = sgt r, 0\n    c = call @chk(pos, 1)\n    !pos\n    cnt = add cnt, c\n    !c\n    !pslot\n    !uslot\n    !bslot\n    !jslot\n    !cslot\n    !input\n    done = eq cnt, 10\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(ERR_MSG, 4)\n    return 1\n"
let unicode_src = "@const EDEC = hex:\\x65\\xcc\\x81\n@const FI = hex:\\xef\\xac\\x81\n@const JAMO = hex:\\xe1\\x84\\x80\\xe1\\x85\\xa1\n@const ARING = hex:\\xc3\\x85\n@const OHM = hex:\\xe2\\x84\\xa6\n@const ORDER = hex:\\x61\\xcc\\x95\\xcc\\x80\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_unicode_normalize(&text: ptr, text_len: u64, form: i32, &out: ptr, out_cap: u64) -> i64\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    buf = alloc 64\n    r = call @sa_unicode_normalize(&EDEC, 3, 0, &buf, 0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_unicode_normalize(&EDEC, 3, 0, &buf, 64)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 195)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+1 as u8\n    c = call @chk(v, 169)\n    cnt = add cnt, c\n    !c\n    !v\n    store buf+0, 170 as u8\n    r = call @sa_unicode_normalize(&EDEC, 3, 0, &buf, 1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 170)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_unicode_normalize(&EDEC, 3, 1, &buf, 64)\n    c = call @chk(r, 3)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 101)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+1 as u8\n    c = call @chk(v, 204)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+2 as u8\n    c = call @chk(v, 129)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_unicode_normalize(&FI, 3, 3, &buf, 64)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 102)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+1 as u8\n    c = call @chk(v, 105)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_unicode_normalize(&FI, 3, 0, &buf, 64)\n    c = call @chk(r, 3)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 239)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+1 as u8\n    c = call @chk(v, 172)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+2 as u8\n    c = call @chk(v, 129)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_unicode_normalize(&JAMO, 6, 0, &buf, 64)\n    c = call @chk(r, 3)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 234)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+1 as u8\n    c = call @chk(v, 176)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+2 as u8\n    c = call @chk(v, 128)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_unicode_normalize(&ARING, 2, 1, &buf, 64)\n    c = call @chk(r, 3)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 65)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+1 as u8\n    c = call @chk(v, 204)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+2 as u8\n    c = call @chk(v, 138)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_unicode_normalize(&OHM, 3, 0, &buf, 64)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 206)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+1 as u8\n    c = call @chk(v, 169)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_unicode_normalize(&ORDER, 5, 1, &buf, 64)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 97)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+1 as u8\n    c = call @chk(v, 204)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+2 as u8\n    c = call @chk(v, 128)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+3 as u8\n    c = call @chk(v, 204)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+4 as u8\n    c = call @chk(v, 149)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_unicode_normalize(&ORDER, 5, 0, &buf, 64)\n    c = call @chk(r, 4)\n    cnt = add cnt, c\n    !c\n    v = load buf+0 as u8\n    c = call @chk(v, 195)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+1 as u8\n    c = call @chk(v, 160)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+2 as u8\n    c = call @chk(v, 204)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load buf+3 as u8\n    c = call @chk(v, 149)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_unicode_normalize(&buf, 0, 99, &buf, 0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !buf\n    done = eq cnt, 40\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let probe2_src = "@const CERT = utf8:\"cert.pem\"\n@const HOST = utf8:\"127.0.0.1\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_std_dtls_server_ctx_create(&cert_path: ptr, cert_path_len: u64, &key_path: ptr, key_path_len: u64, &out_ctx: ptr) -> i32\n@extern sa_std_dtls_server_ctx_free(ctx: u64) -> i32\n@extern sa_std_dtls_server_accept(ctx: u64, fd: i32, &out_ssl: ptr) -> i32\n@extern sa_std_dtls_server_read(ssl: u64, &out: ptr, cap: u64, &out_read: ptr) -> i32\n@extern sa_std_dtls_server_write(ssl: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32\n@extern sa_std_dtls_server_close(ssl: u64) -> i32\n@extern sa_std_quic_endpoint_create(&out_handle: ptr) -> i32\n@extern sa_std_quic_endpoint_destroy(endpoint: u64) -> i32\n@extern sa_std_quic_client_connect(endpoint: u64, &host: ptr, host_len: u64, port: u32, &server_name: ptr, server_name_len: u64, &ca_file: ptr, ca_file_len: u64, &alpn: ptr, alpn_len: u64, &out_conn: ptr) -> i32\n@extern sa_std_quic_server_listen(endpoint: u64, port: u32, &cert_file: ptr, cert_file_len: u64, &key_file: ptr, key_file_len: u64) -> i32\n@extern sa_std_quic_server_poll(endpoint: u64, timeout_ms: u32) -> i32\n@extern sa_std_quic_server_accept(endpoint: u64, &out_conn: ptr) -> i32\n@extern sa_std_quic_conn_poll(conn: u64, timeout_ms: u32) -> i32\n@extern sa_std_quic_conn_handshake_completed(conn: u64, &out_done: ptr) -> i32\n@extern sa_std_quic_conn_close(conn: u64) -> i32\n@extern sa_std_quic_stream_open(conn: u64, &out_stream_id: ptr) -> i32\n@extern sa_std_quic_stream_write(conn: u64, stream_id: i64, &data: ptr, data_len: u64, fin: u32, &out_written: ptr) -> i32\n@extern sa_std_quic_stream_read(conn: u64, stream_id: i64, &out: ptr, out_cap: u64, &out_read: ptr, &out_fin: ptr) -> i32\n@extern sa_std_http3_session_create(&out_handle: ptr) -> i32\n@extern sa_std_http3_session_bind(session: u64, quic_conn: u64) -> i32\n@extern sa_std_http3_session_destroy(session: u64) -> i32\n@extern sa_std_http3_submit_request(session: u64, &method: ptr, method_len: u64, &authority: ptr, authority_len: u64, &path: ptr, path_len: u64, &body: ptr, body_len: u64, &out_stream_id: ptr) -> i32\n@extern sa_std_http3_server_next_request(session: u64, &out_stream_id: ptr) -> i32\n@extern sa_std_http3_request_field(session: u64, stream_id: i64, &name: ptr, name_len: u64, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@extern sa_std_http3_submit_response(session: u64, stream_id: i64, status: u32, &body: ptr, body_len: u64) -> i32\n@extern sa_std_http3_response_status(session: u64, stream_id: i64, &out_status: ptr) -> i32\n@extern sa_std_http3_stream_read(session: u64, stream_id: i64, &out: ptr, out_cap: u64, &out_read: ptr, &out_fin: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    slot = alloc 8\n    slot2 = alloc 8\n    buf = alloc 64\n    store slot+0, 77 as i64\n    r = call @sa_std_dtls_server_ctx_create(&CERT, 8, &CERT, 8, &slot)\n    c = call @chk(r, -5)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_dtls_server_ctx_free(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_dtls_server_ctx_free(5)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_dtls_server_accept(0, 3, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_dtls_server_accept(5, 3, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_dtls_server_read(5, &buf, 64, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_dtls_server_write(0, &buf, 1, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_dtls_server_close(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_endpoint_create(&slot)\n    c = call @chk(r, -1)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_quic_endpoint_destroy(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_endpoint_destroy(5)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_client_connect(0, &HOST, 9, 443, &HOST, 0, &HOST, 0, &HOST, 0, &slot)\n    c = call @chk(r, -1)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_quic_server_listen(0, 443, &CERT, 8, &CERT, 8)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_server_listen(5, 0, &CERT, 8, &CERT, 8)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_server_listen(5, 443, &CERT, 8, &CERT, 8)\n    c = call @chk(r, -1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_server_poll(5, 0)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_server_accept(5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_conn_poll(0, 0)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_conn_poll(5, 0)\n    c = call @chk(r, -1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_conn_handshake_completed(5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_conn_close(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_stream_open(5, &slot)\n    c = call @chk(r, -1)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, -1)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_quic_stream_write(5, 0, &buf, 1, 0, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    store slot2+0, 9 as i64\n    r = call @sa_std_quic_stream_read(5, 0, &buf, 64, &slot, &slot2)\n    c = call @chk(r, -11)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load slot2+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_http3_session_create(&slot)\n    c = call @chk(r, -1)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_http3_session_bind(0, 5)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_http3_session_bind(5, 6)\n    c = call @chk(r, -1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_http3_session_destroy(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_http3_submit_request(5, &CERT, 3, &HOST, 9, &CERT, 1, &buf, 0, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, -1)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_http3_server_next_request(5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, -1)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_http3_request_field(5, 0, &CERT, 4, &buf, 64, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_http3_submit_response(5, 0, 200, &buf, 0)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    store slot+0, 0 as i64\n    r = call @sa_std_http3_response_status(5, 0, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_http3_stream_read(5, 0, &buf, 64, &slot, &slot2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    neg = sub 0, 1\n    r = call @sa_std_quic_stream_read(0, 0, &buf, 64, &slot, &slot2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_quic_server_listen(5, neg, &CERT, 8, &CERT, 8)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_http3_stream_read(0, 0, &buf, 64, &slot, &slot2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !neg\n    !slot\n    !slot2\n    !buf\n    done = eq cnt, 49\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let bcrypt_src = "@const PW = utf8:\"hello-cxu\"\n@const BADPW = utf8:\"wrong\"\n@const HASH = utf8:\"$2b$12$l0qFXIqXQKrXFMWfD8IOVu2.nCr6QMIzWrhPXFuLt5LnCN1e6/QWe\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_bcrypt_hash(&pw: ptr, pw_len: u64, cost: u32, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_bcrypt_verify(&pw: ptr, pw_len: u64, &hash: ptr, hash_len: u64, &out_match: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    slot = alloc 8\n    out = alloc 128\n    r = call @sa_bcrypt_verify(&PW, 9, &HASH, 60, &slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i32\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_bcrypt_verify(&BADPW, 5, &HASH, 60, &slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i32\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_bcrypt_hash(&PW, 9, 4, &out, 128, &slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 60)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_bcrypt_verify(&PW, 9, &out, 60, &slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i32\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_bcrypt_hash(&PW, 9, 3, &out, 128, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_bcrypt_hash(&PW, 9, 4, &out, 10, &slot)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 60)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_bcrypt_verify(&PW, 9, &HASH, 59, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !slot\n    !out\n    done = eq cnt, 12\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let tlssrvctx_src = {|@const EC_CERT = utf8:"-----BEGIN CERTIFICATE-----\nMIIBfjCCASOgAwIBAgIUT4Ku5UxUX+1evlGMkivJGIdlaqIwCgYIKoZIzj0EAwIw\nFDESMBAGA1UEAwwJbG9jYWxob3N0MB4XDTI2MTIxNjE3NDYxOFoXDTI2MTIxODE3\nNDYxOFowFDESMBAGA1UEAwwJbG9jYWxob3N0MFkwEwYHKoZIzj0CAQYIKoZIzj0D\nAQcDQgAECEYDa33SbHdtQUID+XyFe7WpvwoHRdQftUlliCO3srElEPXMz9NSgrR0\nO8xRmf6AGbdfQiNBKAM0DHJULJDSk6NTMFEwHQYDVR0OBBYEFFvCOVd4z+PNZkHf\nvc0KH2SbeAC0MB8GA1UdIwQYMBaAFFvCOVd4z+PNZkHfvc0KH2SbeAC0MA8GA1Ud\nEwEB/wQFMAMBAf8wCgYIKoZIzj0EAwIDSQAwRgIhALHqvwZJJSyF/KaaYFLk0ukz\nACpjjvVZedNjgTqMuT9MAiEA6BHqU3eApXz7VApUNa8oGIItzEYsJay1NLJ8aO/F\n4Es=\n-----END CERTIFICATE-----\n"
@const EC_KEY = utf8:"-----BEGIN PRIVATE KEY-----\nMIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQgUWiqoocTeBqfrZ7W\ni1rRVvhXMupS1KpcIb4RN2fX7vihRANCAAQIRgNrfdJsd21BQgP5fIV7tam/CgdF\n1B+1SWWII7eysSUQ9czP01KCtHQ7zFGZ/oAZt19CI0EoAzQMclQskNKT\n-----END PRIVATE KEY-----\n"
@const EC2_KEY = utf8:"-----BEGIN PRIVATE KEY-----\nMIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQgHj3UMzT0Hba8qsye\nQ+qCowRKqeNAj6vRAUZe9mZ9fxChRANCAARetewvXsX5zJp1bwDMVnpWc+iXf3yD\n8/JrDGrUDNj2BtLOojRVxgtGcC67cx0sZRJYbTJrJDuQ7qqw8yx6ZKL/\n-----END PRIVATE KEY-----\n"
@const ED_CERT = utf8:"-----BEGIN CERTIFICATE-----\nMIIBPDCB76ADAgECAhRD07XNWvb81kn+KBTHstCpDAKbHTAFBgMrZXAwFDESMBAG\nA1UEAwwJbG9jYWxob3N0MB4XDTI2MTIxNjE3NDYxOFoXDTI2MTIxODE3NDYxOFow\nFDESMBAGA1UEAwwJbG9jYWxob3N0MCowBQYDK2VwAyEA7LtgBIJNqZ926eFs9FFL\nfqae6jgx8rGo3xzWRlQd8lOjUzBRMB0GA1UdDgQWBBTt8Q8vIKxKiYO+R06guMsM\nScobszAfBgNVHSMEGDAWgBTt8Q8vIKxKiYO+R06guMsMScobszAPBgNVHRMBAf8E\nBTADAQH/MAUGAytlcANBAP9uDA0Ktm1K25athIvfEmllAUqNXmls13E+u7WPNcqv\nrHoXdDu25br4zMo2FmaijY9cW5MDpjMxIiBVVoMHkg0=\n-----END CERTIFICATE-----\n"
@const ED_KEY = utf8:"-----BEGIN PRIVATE KEY-----\nMC4CAQAwBQYDK2VwBCIEIC1NkeTDS1luPFuM2pXi2fOminwE+aAz6MmsP4s/0Lo6\n-----END PRIVATE KEY-----\n"
@const RSA_CERT = utf8:"-----BEGIN CERTIFICATE-----\nMIIDCTCCAfGgAwIBAgIUA0V6Z9asCvCAG9RF1riXNkDSu4cwDQYJKoZIhvcNAQEL\nBQAwFDESMBAGA1UEAwwJbG9jYWxob3N0MB4XDTI2MTIxNjE3NDYxOFoXDTI2MTIx\nODE3NDYxOFowFDESMBAGA1UEAwwJbG9jYWxob3N0MIIBIjANBgkqhkiG9w0BAQEF\nAAOCAQ8AMIIBCgKCAQEAmg6rHzfc1ydeQ8kntarEE7hTyhmfdTdBXiwocudybtN8\nmFcKBj/VVKIZCxt9RBZXndldXsZalYM5gCdk7p7tFNIPdNVd9yScEboE9DBBbmvO\nUan/2rQuRyGX7rcOOxun+tpvnc3acHalAKpsvk+/4h+bEzei1oO7Vnpsh+NCB2As\nnWRPzpS45FMd8UaD9k6E3ZzqtlbZK9Cq4x87HPPouRvu9LHGn/8QEkj0aNB/cy31\n+I6i4lcGFXdoiKLCh8omozstoVPzz2Zfl2CXOEF8esR2oAwRbTsuvghaMUy9ELmm\nC2swy7iKfsgfMm3dzV5AQ9tWBnfn1jFrpyYmUVspCwIDAQABo1MwUTAdBgNVHQ4E\nFgQUsBAD74dpl0kEeToWmFORbE+X3EcwHwYDVR0jBBgwFoAUsBAD74dpl0kEeToW\nmFORbE+X3EcwDwYDVR0TAQH/BAUwAwEB/zANBgkqhkiG9w0BAQsFAAOCAQEAGr4G\nrVaIQoMgc92+DtSwBfPsZxm94nAd7usAVMbwhCy3Lb2IqUaZRCpkrGpQYc0td0tP\nGhD6UmfjLJJRV2c4pwm1lx4QR5rBwu79qsIeNOJVTENPYZqGtxSbdrfYczFJ26A7\nCaRbfL9HmEnjYM7Dn2kVjheq3M7TpZNoRwLo/HYW5CpMGnlNoeWxsUVLqvz4xmSm\npQnzxY97GC1j/nFIXzYo/4SG3FpdzqmTvOZG2Ey7MVEy0cNlXUJJW61Z9jH7i+a2\nxAIVtJjn0kkoPH4v1oXim3XRR6JmIsmUnN6MD68PPQAE1hV8S9bo2n/2Mya+NPkY\n99CMRTCLhUOKvmRXXg==\n-----END CERTIFICATE-----\n"
@const RSA_KEY = utf8:"-----BEGIN PRIVATE KEY-----\nMIIEvQIBADANBgkqhkiG9w0BAQEFAASCBKcwggSjAgEAAoIBAQCaDqsfN9zXJ15D\nySe1qsQTuFPKGZ91N0FeLChy53Ju03yYVwoGP9VUohkLG31EFled2V1exlqVgzmA\nJ2Tunu0U0g901V33JJwRugT0MEFua85Rqf/atC5HIZfutw47G6f62m+dzdpwdqUA\nqmy+T7/iH5sTN6LWg7tWemyH40IHYCydZE/OlLjkUx3xRoP2ToTdnOq2Vtkr0Krj\nHzsc8+i5G+70scaf/xASSPRo0H9zLfX4jqLiVwYVd2iIosKHyiajOy2hU/PPZl+X\nYJc4QXx6xHagDBFtOy6+CFoxTL0QuaYLazDLuIp+yB8ybd3NXkBD21YGd+fWMWun\nJiZRWykLAgMBAAECggEAScqv5c6svfQR/3cZSbfHnsiCfgIi8pLqgTC2mT9KfVJY\n0mGSoCawSQ8x3rOmn1fyVN4ajryFBCusfbmg63l9hyUNGUHgdfJ3vTf0ioCYvsrt\nswkyT/BRYGnza/kL3H0lS4+YuiYxtP/njjeTyd7KQwYvkhdqrMTBla0jUj2lUYFd\n7XeZbz09o0XOD5MtaQtbkaLtBPZ/gb25g0O4JQrTwFL8sY2clJ5sN5e5bpg1hcGz\nrU/ZRRPLxRR70Q5gb8xPtbljIJ3LLzFJ07EJ5JrQrQeQGG15WxriQeK9kqsqm42A\nFl+2hYtnXiKvs7IMrSG/tq3pXAAsMn2ICIy51C71GQKBgQDHDEZ4lQ2PY7CZZ6Hz\nALxkbKE0yBY6ZF1U2vzYyAa0zpAkoHAvLn9VzKJ4J5sUKLzPpNpXhUO2kl8XNO80\nNr8cuQm2Oclpvz8Faz3mfrvV/pzwUOtb4ZLApfcQ/mPKECFat8LlaQTc/2wlAaFF\nH4EExBFdIJfxUtHVHgq/RZXRqQKBgQDGIvMPXIpU1I0PGweQnGFyuuvX/LceJrhl\nLg6+TGedwGLu661Y+T6DSU7wwWjLjKriVHEtblS+e7d2/JydomurCt+3k6LkWRjU\n++EDQ9372oK/DFAMC7cQwcp61uw/8ZOSQa5hBurIQxrmsVuZynTcaFNmuA4o6g5f\nF7d+5nq9kwKBgEEJy8T+vw2JP10AtbQXG3ec3xfGAS1XOf/OBiw3P6m4jPTKz507\nDjRUxwmHt25g2UDn1sgeLT/sl9GXZEmlUdDqzTeTrjI1YTw+DF3SL0H/DfygFCdT\nj4YPNKmC1cxidOOVg8M+C27Cru1wmOdjId8SybGqQruBmjqOtGhHLmrxAoGAaskB\nSKEuaMPZdm+x5w1xM71sSI8KPjTOIrHs/kD9gzbh2zSny5EhUO6cngMPMM0SeELc\ncIjLIZJZ8cX5vrd/4cJNiooGO52NVZSe0/yq0gcVelPvfF5//ocDUqssztWrHCNM\nET0CIoaQJA8oeD12OCf98xl1gDWNI1EL81fShQMCgYEAgZMmI8k9imX+YSEQX9Rx\n/XL6HGAoPsMiKyW6F0AGT1EvD3E63pRq3DJDInUodyW5V91fI5FxIhuaKumpTyJz\n9wAtZTbLa3ml6tQUAk7Opdayhee34UBz/8B1e1/u2tsQ/88IuhfprgiU/zcVBhyT\nveyx766Jb35jWeSyEyvPCco=\n-----END PRIVATE KEY-----\n"
@const ALPN = utf8:"h2,http/1.1"
@const ALPN_BAD = utf8:"h2,,x"
@const GARBAGE = utf8:"garbage"
@const BADB64 = utf8:"-----BEGIN CERTIFICATE-----\n!!!\n-----END CERTIFICATE-----\n"
@const BADDER = utf8:"-----BEGIN CERTIFICATE-----\nAAAA\n-----END CERTIFICATE-----\n"
@const CERTPATH = utf8:"/tmp/svtest/no_cert.pem"
@const KEYPATH = utf8:"/tmp/svtest/no_key.pem"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_tls_server_ctx_create(&cert_path: ptr, cert_path_len: u64, &key_path: ptr, key_path_len: u64, &out_ctx: ptr) -> i32
@extern sa_std_tls_server_ctx_create_memory(&cert_pem: ptr, cert_pem_len: u64, &key_pem: ptr, key_pem_len: u64, &out_ctx: ptr) -> i32
@extern sa_std_tls_server_ctx_free(ctx: u64) -> i32
@extern sa_std_tls_server_ctx_set_alpn(ctx: u64, &protos: ptr, protos_len: u64) -> i32
@extern sa_std_tls_server_ctx_set_version_bounds(ctx: u64, min_version: u32, max_version: u32) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    r = call @sa_std_tls_server_ctx_create_memory(&EC_CERT, 579, &EC_KEY, 241, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    ctx = load slot+0 as i64
    r = call @sa_std_tls_server_ctx_set_alpn(ctx, &ALPN, 11)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_set_alpn(ctx, &ALPN_BAD, 5)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_set_alpn(ctx, &ALPN, 0)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_set_version_bounds(ctx, 2, 3)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_set_version_bounds(ctx, 1, 3)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_set_version_bounds(ctx, 3, 1)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_set_version_bounds(ctx, 0, 0)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create_memory(&EC_CERT, 579, &EC2_KEY, 241, &slot)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create_memory(&ED_CERT, 489, &ED_KEY, 119, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    ctx2 = load slot+0 as i64
    r = call @sa_std_tls_server_ctx_free(ctx2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    !ctx2
    r = call @sa_std_tls_server_ctx_create_memory(&RSA_CERT, 1115, &RSA_KEY, 1704, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    ctx2 = load slot+0 as i64
    r = call @sa_std_tls_server_ctx_free(ctx2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    !ctx2
    r = call @sa_std_tls_server_ctx_create_memory(&GARBAGE, 7, &EC_KEY, 241, &slot)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create_memory(&EC_CERT, 0, &EC_KEY, 241, &slot)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create_memory(&BADB64, 61, &EC_KEY, 241, &slot)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create_memory(&BADDER, 59, &EC_KEY, 241, &slot)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create(&CERTPATH, 23, &KEYPATH, 22, &slot)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    !r
    ctx2 = load slot+0 as i64
    r = call @sa_std_tls_server_ctx_free(ctx2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    !ctx2
    r = call @sa_std_tls_server_ctx_free(ctx)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_free(ctx)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_set_alpn(ctx, &ALPN, 2)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    !r
    !ctx
    !slot
    done = eq cnt, 22
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

let probe3_src = "@const HOST = utf8:\"127.0.0.1\"\n@const CERT = utf8:\"cert.pem\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_std_tls_client_connect(&host: ptr, host_len: u64, port: u32, &out_handle: ptr) -> i32\n@extern sa_std_tls_client_connect_config(&host: ptr, host_len: u64, port: u32, config: u64, &out_handle: ptr) -> i32\n@extern sa_std_tls_client_start_tls(fd: i32, &host: ptr, host_len: u64, config: u64, &out_handle: ptr) -> i32\n@extern sa_std_tls_client_add_ca_file(&path: ptr, path_len: u64) -> i32\n@extern sa_std_tls_client_read(handle: u64, &buf: ptr, cap: u64, &out_read: ptr) -> i32\n@extern sa_std_tls_client_write(handle: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32\n@extern sa_std_tls_client_close(handle: u64) -> i32\n@extern sa_std_tls_client_status_json(&out_handle: ptr) -> i32\n@extern sa_std_tls_client_buffer_data(buffer: u64) -> ptr\n@extern sa_std_tls_client_buffer_len(buffer: u64) -> u64\n@extern sa_std_tls_client_buffer_free(buffer: u64) -> i32\n@extern sa_std_tls_server_ctx_create(&cert_path: ptr, cert_path_len: u64, &key_path: ptr, key_path_len: u64, &out_ctx: ptr) -> i32\n@extern sa_std_tls_server_ctx_create_memory(&cert_pem: ptr, cert_pem_len: u64, &key_pem: ptr, key_pem_len: u64, &out_ctx: ptr) -> i32\n@extern sa_std_tls_server_ctx_free(ctx: u64) -> i32\n@extern sa_std_tls_server_accept(ctx: u64, fd: i32, &out_ssl: ptr) -> i32\n@extern sa_std_tls_server_read(ssl: u64, &out: ptr, cap: u64, &out_read: ptr) -> i32\n@extern sa_std_tls_server_write(ssl: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32\n@extern sa_std_tls_server_close(ssl: u64) -> i32\n@extern sa_std_tls_server_ctx_set_alpn(ctx: u64, &protos: ptr, protos_len: u64) -> i32\n@extern sa_std_tls_server_ctx_require_client_cert(ctx: u64, &ca_path: ptr, ca_path_len: u64) -> i32\n@extern sa_std_tls_server_ctx_set_version_bounds(ctx: u64, min_version: u32, max_version: u32) -> i32\n@extern sa_std_tls_server_negotiated_json(ssl: u64, &out_handle: ptr) -> i32\n@extern sa_std_tls_server_peer_cert_chain_json(ssl: u64, &out_handle: ptr) -> i32\n@extern sa_std_tls_server_session_verify_result(ssl: u64, &out_code: ptr) -> i32\n@extern sa_std_tls_shaped_start_tls(fd: i32, &host: ptr, host_len: u64, &profile: ptr, profile_len: u64, &out_handle: ptr) -> i32\n@extern sa_std_tls_shaped_read(handle: u64, &buf: ptr, cap: u64, &out_read: ptr) -> i32\n@extern sa_std_tls_shaped_write(handle: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32\n@extern sa_std_tls_shaped_close(handle: u64) -> i32\n@extern sa_std_tls_shaped_negotiated_json(handle: u64, &out_handle: ptr) -> i32\n@extern sa_std_tls_shaped_hello_ja3(handle: u64, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@extern sa_std_tls_shaped_hello_ja3_string(handle: u64, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@extern sa_std_tls_shaped_hello_ja4(handle: u64, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@extern sa_std_tls_shaped_session_blob(handle: u64, &out_handle: ptr) -> i32\n@extern sa_std_tls_shaped_peer_cert_chain_json(handle: u64, &out_handle: ptr) -> i32\n@extern sa_std_tls_shaped_buffer_data(buffer: u64) -> ptr\n@extern sa_std_tls_shaped_buffer_len(buffer: u64) -> u64\n@extern sa_std_tls_shaped_buffer_free(buffer: u64) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    slot = alloc 8\n    buf = alloc 64\n    store slot+0, 77 as i64\n    r = call @sa_std_tls_client_connect(&HOST, 9, 443, &slot)\n    c = call @chk(r, -5)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_tls_client_connect_config(&HOST, 9, 443, 0, &slot)\n    c = call @chk(r, -5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_client_start_tls(-1, &HOST, 9, 0, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_client_add_ca_file(&CERT, 8)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_client_read(5, &buf, 64, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_tls_client_write(0, &buf, 1, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_client_close(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_client_close(5)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_client_status_json(&slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    h = load slot+0 as i64\n    r = call @sa_std_tls_client_buffer_len(h)\n    c = call @chk(r, 90)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_client_buffer_free(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !h\n    r = call @sa_std_tls_server_ctx_create(&CERT, 8, &CERT, 8, &slot)\n    c = call @chk(r, -5)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_tls_server_ctx_create_memory(&CERT, 8, &CERT, 8, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_ctx_free(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_accept(5, 3, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_read(5, &buf, 64, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_write(5, &buf, 1, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_close(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_ctx_set_alpn(5, &CERT, 2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_ctx_set_alpn(0, &CERT, 2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_ctx_require_client_cert(5, &CERT, 8)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_ctx_set_version_bounds(5, 2, 3)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_ctx_set_version_bounds(5, 3, 2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_ctx_set_version_bounds(5, 1, 3)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_server_negotiated_json(5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_tls_server_peer_cert_chain_json(0, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    store slot+0, 0 as i64\n    r = call @sa_std_tls_server_session_verify_result(5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_tls_shaped_start_tls(3, &HOST, 9, &CERT, 2, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_read(5, &buf, 64, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_write(5, &buf, 1, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_close(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_negotiated_json(5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_hello_ja3(5, &buf, 64, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_tls_shaped_hello_ja3_string(5, &buf, 64, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_hello_ja4(0, &buf, 64, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_session_blob(5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_peer_cert_chain_json(5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_buffer_len(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_shaped_buffer_free(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !slot\n    !buf\n    done = eq cnt, 45\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
(* pure tls_server/tls_shaped family: no tls_client/net trigger; guards
   net-helpers (.Lsa_net_alloc) and cookie (.Lck_alloc) emission gates *)
let tls_only_src = {|@const OK_MSG = utf8:"ok\n"
@const CERT = utf8:"cert.pem"
@extern sa_std_tls_server_supported(&out: ptr) -> i32
@extern sa_std_tls_server_ctx_create(&cert_path: ptr, cert_path_len: u64, &key_path: ptr, key_path_len: u64, &out_ctx: ptr) -> i32
@extern sa_std_tls_server_status_json(&out: ptr) -> i32
@extern sa_std_tls_server_buffer_len(buffer: u64) -> u64
@extern sa_std_tls_server_buffer_free(buffer: u64) -> i32
@extern sa_std_tls_shaped_supported(&out: ptr) -> i32
@extern sa_std_tls_shaped_read(handle: u64, &buf: ptr, cap: u64, &out_read: ptr) -> i32
@extern sa_std_tls_shaped_close(handle: u64) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@ffi_wrapper main() -> i32:
L_ENTRY:
    slot = alloc 8
    buf = alloc 64
    r = call @sa_std_tls_server_supported(&slot)
    !r
    r = call @sa_std_tls_server_ctx_create(&CERT, 8, &CERT, 8, &slot)
    !r
    r = call @sa_std_tls_server_status_json(&slot)
    !r
    h = load slot+0 as i64
    n = call @sa_std_tls_server_buffer_len(h)
    !n
    r = call @sa_std_tls_server_buffer_free(h)
    !r
    !h
    r = call @sa_std_tls_shaped_supported(&slot)
    !r
    r = call @sa_std_tls_shaped_read(5, &buf, 64, &slot)
    !r
    r = call @sa_std_tls_shaped_close(0)
    !r
    !slot
    !buf
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
|}

let netif_src = "@const NEEDLE = utf8:\"127.0.0.1\"\n@const NEEDLE6 = utf8:\"::1\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_std_net_interface_addresses_json(&out_handle: ptr) -> i32\n@extern sa_fs_read_buffer_data(buffer: u64) -> ptr\n@extern sa_fs_read_buffer_len(buffer: u64) -> u64\n@extern sa_fs_read_buffer_free(buffer: u64) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@contains(&hay: ptr, hlen: u64, &ndl: ptr, nlen: u64) -> i64:\nL_ENTRY:\n    i = 0\nL_OUTER:\n    lim = sub hlen, nlen\n    over = gt i, lim\n    br over -> L_NO, L_INNER_INIT\nL_INNER_INIT:\n    j = 0\nL_INNER:\n    done_j = eq j, nlen\n    br done_j -> L_YES, L_CMP\nL_CMP:\n    hp = ptr_add hay, i\n    hp2 = ptr_add hp, j\n    hb = load hp2+0 as u8\n    np = ptr_add ndl, j\n    nb = load np+0 as u8\n    eqb = eq hb, nb\n    !hp\n    !hp2\n    !hb\n    !np\n    !nb\n    br eqb -> L_NEXTJ, L_NEXTI\nL_NEXTJ:\n    !eqb\n    j = add j, 1\n    jmp L_INNER\nL_NEXTI:\n    !eqb\n    i = add i, 1\n    jmp L_OUTER\nL_YES:\n    !i\n    !j\n    !lim\n    !over\n    return 1\nL_NO:\n    !i\n    !lim\n    !over\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    slot = alloc 8\n    r = call @sa_std_net_interface_addresses_json(&slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    h = load slot+0 as i64\n    len = call @sa_fs_read_buffer_len(h)\n    big = gt len, 50\n    c = call @chk(big, 1)\n    cnt = add cnt, c\n    !c\n    !big\n    data = call @sa_fs_read_buffer_data(h)\n    b0 = load data+0 as u8\n    c = call @chk(b0, 91)\n    cnt = add cnt, c\n    !c\n    !b0\n    last = sub len, 1\n    lp = ptr_add data, last\n    bl = load lp+0 as u8\n    c = call @chk(bl, 93)\n    cnt = add cnt, c\n    !c\n    !bl\n    !lp\n    !last\n    f = call @contains(&data, len, &NEEDLE, 9)\n    c = call @chk(f, 1)\n    cnt = add cnt, c\n    !c\n    !f\n    f = call @contains(&data, len, &NEEDLE6, 3)\n    c = call @chk(f, 1)\n    cnt = add cnt, c\n    !c\n    !f\n    r = call @sa_fs_read_buffer_free(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !h\n    !len\n    !data\n    !slot\n    done = eq cnt, 7\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let probe4_src = "@const HOST = utf8:\"127.0.0.1\"\n@const USER = utf8:\"u\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_std_ssh_supported(&out_flags: ptr) -> i32\n@extern sa_std_ssh_buffer_data(buffer: u64) -> ptr\n@extern sa_std_ssh_buffer_len(buffer: u64) -> u64\n@extern sa_std_ssh_buffer_free(buffer: u64) -> i32\n@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out_session: ptr) -> i32\n@extern sa_std_ssh_hostkey_fingerprint(session: ptr, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32\n@extern sa_std_ssh_auth_keyfile(session: ptr, &user: ptr, user_len: u64, &pub_path: ptr, pub_path_len: u64, &priv_path: ptr, priv_path_len: u64, &passphrase: ptr, passphrase_len: u64) -> i32\n@extern sa_std_ssh_exec(session: ptr, &command: ptr, command_len: u64, &out_stdout: ptr, &out_stderr: ptr, &out_exit: ptr) -> i32\n@extern sa_std_ssh_sftp_read(session: ptr, &path: ptr, path_len: u64, &out_handle: ptr) -> i32\n@extern sa_std_ssh_sftp_write(session: ptr, &path: ptr, path_len: u64, &data: ptr, data_len: u64) -> i32\n@extern sa_std_ssh_sftp_stat(session: ptr, &path: ptr, path_len: u64, &out_size: ptr, &out_is_dir: ptr) -> i32\n@extern sa_std_ssh_session_close(session: ptr) -> i32\n@extern sa_std_ssh_server_listen(&bind_addr: ptr, bind_addr_len: u64, port: u32, &hostkey_path: ptr, hostkey_path_len: u64, &out_bind: ptr) -> i32\n@extern sa_std_ssh_server_bind_close(bind: ptr) -> i32\n@extern sa_std_ssh_server_accept(bind: ptr, &out_session: ptr) -> i32\n@extern sa_std_ssh_server_auth_next(session: ptr, &out_kind: ptr, &out_user: ptr, &out_secret: ptr, &out_state: ptr) -> i32\n@extern sa_std_ssh_server_auth_accept(session: ptr) -> i32\n@extern sa_std_ssh_server_auth_deny(session: ptr) -> i32\n@extern sa_std_ssh_server_channel_accept(session: ptr, &out_channel: ptr) -> i32\n@extern sa_std_ssh_server_channel_exec(session: ptr, &out_kind: ptr, &out_command: ptr) -> i32\n@extern sa_std_ssh_channel_write(channel: ptr, stream: u32, &data: ptr, data_len: u64, &out_written: ptr) -> i32\n@extern sa_std_ssh_channel_read(channel: ptr, stream: u32, &out: ptr, cap: u64, &out_read: ptr) -> i32\n@extern sa_std_ssh_channel_send_exit(channel: ptr, exit_code: i32) -> i32\n@extern sa_std_ssh_channel_close(channel: ptr) -> i32\n@extern sa_std_ssh_server_session_close(session: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    slot = alloc 64\n    store slot+0, 99 as i64\n    r = call @sa_std_ssh_supported(&slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 3)\n    cnt = add cnt, c\n    !c\n    !v\n    store slot+0, 99 as i64\n    r = call @sa_std_ssh_client_connect(&HOST, 9, 22, &slot)\n    c = call @chk(r, 7)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    store slot+0, 99 as i64\n    r = call @sa_std_ssh_server_listen(&HOST, 9, 2222, &USER, 1, &slot)\n    c = call @chk(r, 6)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_std_ssh_server_accept(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_server_channel_accept(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_hostkey_fingerprint(0, &slot, 64, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_auth_password(0, &USER, 1, &USER, 1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_auth_keyfile(0, &USER, 1, &USER, 1, &USER, 1, &USER, 1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_exec(0, &USER, 1, &slot, &slot, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_sftp_read(0, &USER, 1, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_sftp_write(0, &USER, 1, &USER, 1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_sftp_stat(0, &USER, 1, &slot, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_session_close(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_server_bind_close(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_server_auth_next(0, &slot, &slot, &slot, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_server_auth_accept(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_server_auth_deny(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_server_channel_exec(0, &slot, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_channel_write(0, 0, &USER, 1, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_channel_read(0, 0, &slot, 64, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_channel_send_exit(0, 0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_channel_close(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_ssh_server_session_close(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    d = call @sa_std_ssh_buffer_data(0)\n    c = call @chk(d, 0)\n    cnt = add cnt, c\n    !c\n    !d\n    l = call @sa_std_ssh_buffer_len(0)\n    c = call @chk(l, 0)\n    cnt = add cnt, c\n    !c\n    !l\n    r = call @sa_std_ssh_buffer_free(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    !slot\n    done = eq cnt, 29\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let probe5_src = "@const LANG = utf8:\"typescript\"\n@const SRC = utf8:\"let x = 1;\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_ts_available() -> u32\n@extern sa_ts_parser_new(&out_handle: ptr) -> i32\n@extern sa_ts_parser_free(handle: u64) -> i32\n@extern sa_ts_parser_set_language(handle: u64, &name: ptr, name_len: u64) -> i32\n@extern sa_ts_parse(handle: u64, &src: ptr, src_len: u64, &out_tree: ptr) -> i32\n@extern sa_ts_tree_free(handle: u64) -> i32\n@extern sa_ts_tree_root(handle: u64, &out_node: ptr) -> i32\n@extern sa_ts_tree_sexp(handle: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_ts_node_free(handle: u64) -> i32\n@extern sa_ts_node_type(handle: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_ts_node_text(handle: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_ts_node_byte_range(handle: u64, &out_start: ptr, &out_end: ptr) -> i32\n@extern sa_ts_node_child_count(handle: u64, &out_count: ptr) -> i32\n@extern sa_ts_node_named_child_count(handle: u64, &out_count: ptr) -> i32\n@extern sa_ts_node_child(handle: u64, index: u32, named: u32, &out_node: ptr) -> i32\n@extern sa_ts_node_child_by_field(handle: u64, &field: ptr, field_len: u64, &out_node: ptr) -> i32\n@extern sa_ts_node_parent(handle: u64, &out_node: ptr) -> i32\n@extern sa_ts_node_is_named(handle: u64, &out_flag: ptr) -> i32\n@extern sa_ts_node_is_missing(handle: u64, &out_flag: ptr) -> i32\n@extern sa_ts_node_has_error(handle: u64, &out_flag: ptr) -> i32\n@extern sa_ts_node_start_point(handle: u64, &out_row: ptr, &out_col: ptr) -> i32\n@extern sa_ts_node_end_point(handle: u64, &out_row: ptr, &out_col: ptr) -> i32\n@extern sa_ts_query_new(&lang: ptr, lang_len: u64, &src: ptr, src_len: u64, &out_query: ptr, &out_err_offset: ptr, &out_err_kind: ptr) -> i32\n@extern sa_ts_query_free(handle: u64) -> i32\n@extern sa_ts_query_pattern_count(handle: u64, &out_count: ptr) -> i32\n@extern sa_ts_query_capture_count(handle: u64, &out_count: ptr) -> i32\n@extern sa_ts_query_capture_name(handle: u64, index: u32, &buf: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_ts_query_cursor_new(&out_cursor: ptr) -> i32\n@extern sa_ts_query_cursor_free(handle: u64) -> i32\n@extern sa_ts_query_exec(cursor: u64, query: u64, node: u64) -> i32\n@extern sa_ts_query_next_match(cursor: u64, &out_has: ptr, &out_pattern: ptr, &out_captures: ptr) -> i32\n@extern sa_ts_query_match_capture(cursor: u64, index: u32, &out_node: ptr, &out_capture: ptr) -> i32\n@extern sa_ts_tree_edit(handle: u64, start_byte: u32, old_end_byte: u32, new_end_byte: u32, start_row: u32, start_col: u32, old_end_row: u32, old_end_col: u32, new_end_row: u32, new_end_col: u32) -> i32\n@extern sa_ts_parse_incremental(handle: u64, old_tree: u64, &src: ptr, src_len: u64, &out_tree: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    slot = alloc 64\n    r = call @sa_ts_available()\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    store slot+0, 99 as i64\n    r = call @sa_ts_parser_new(&slot)\n    c = call @chk(r, 8)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_ts_query_cursor_new(&slot)\n    c = call @chk(r, 8)\n    cnt = add cnt, c\n    !c\n    store slot+0, 99 as i64\n    r = call @sa_ts_query_new(&LANG, 10, &SRC, 10, &slot, &slot, &slot)\n    c = call @chk(r, 8)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_ts_parser_set_language(0, &LANG, 10)\n    c = call @chk(r, 8)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_parse(0, &SRC, 10, &slot)\n    c = call @chk(r, 8)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_parse_incremental(0, 0, &SRC, 10, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_parse_incremental(0, 7, &SRC, 10, &slot)\n    c = call @chk(r, 8)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_parser_free(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_tree_free(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_tree_root(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_tree_sexp(0, &slot, 64, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_free(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_type(0, &slot, 64, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_text(0, &slot, 64, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_byte_range(0, &slot, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_child_count(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_named_child_count(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_child(0, 0, 0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_child_by_field(0, &LANG, 10, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_parent(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_is_named(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_is_missing(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_has_error(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_start_point(0, &slot, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_node_end_point(0, &slot, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_free(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_pattern_count(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_capture_count(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_capture_name(0, 0, &slot, 64, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_cursor_free(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_exec(0, 0, 0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_next_match(0, &slot, &slot, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_match_capture(0, 0, &slot, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_tree_edit(0, 0, 0, 0, 0, 0, 0, 0, 0, 0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    neg = sub 0, 1\n    s4 = ptr_add slot, 4\n    s8 = ptr_add slot, 8\n    r = call @sa_ts_parser_set_language(0, &LANG, neg)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_new(&LANG, neg, &SRC, 10, &slot, &slot, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_new(&LANG, 10, &SRC, neg, &slot, &slot, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    store slot+0, 99 as i64\n    r = call @sa_ts_parse(0, &SRC, neg, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_ts_parse_incremental(0, 7, &SRC, neg, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    store slot+0, 99 as i64\n    r = call @sa_ts_node_child_by_field(0, &LANG, neg, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_ts_parser_set_language(0, &LANG, 65)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    store slot+0, neg as i64\n    r = call @sa_ts_node_child_count(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    want = mul neg, 4294967296\n    c = call @chk(v, want)\n    cnt = add cnt, c\n    !c\n    !v\n    !want\n    store slot+0, neg as i64\n    store slot+8, 77 as i64\n    r = call @sa_ts_node_start_point(0, &slot, &s4)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load slot+8 as i64\n    c = call @chk(v, 77)\n    cnt = add cnt, c\n    !c\n    !v\n    store slot+12, 88 as i64\n    r = call @sa_ts_query_next_match(0, &slot, &s4, &s8)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load slot+12 as i64\n    c = call @chk(v, 88)\n    cnt = add cnt, c\n    !c\n    !v\n    store slot+0, neg as i64\n    store slot+8, neg as i64\n    store slot+12, 66 as i64\n    r = call @sa_ts_query_match_capture(0, 0, &slot, &s8)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    v = load slot+12 as i64\n    c = call @chk(v, 66)\n    cnt = add cnt, c\n    !c\n    !v\n    store slot+0, neg as i64\n    r = call @sa_ts_tree_root(0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_ts_tree_sexp(0, &slot, 0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    store slot+0, 99 as i64\n    r = call @sa_ts_node_type(0, &slot, 0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    v = load slot+0 as i64\n    c = call @chk(v, 99)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_ts_node_text(7, &slot, 0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ts_query_capture_name(0, 999, &slot, 0, &slot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !neg\n    !r\n    !slot\n    done = eq cnt, 62\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
(* WS 64-bit frame length: MSB-set / over-cap lengths must be rejected
   (9), never truncated; a well-formed 127-length frame still parses. *)
let wslen_src = "@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_std_ws_frame_parse(&data: ptr, data_len: u64, &out_fin: ptr, &out_opcode: ptr, &out_masked: ptr, &out_payload_offset: ptr, &out_payload_len: ptr, &out_frame_len: ptr, &out_mask: ptr) -> i32\n@extern sa_print_bytes(msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    buf = alloc 32\n    out = alloc 64\n    store buf+0, 129 as u8\n    store buf+1, 127 as u8\n    store buf+2, 128 as u8\n    r = call @sa_std_ws_frame_parse(&buf, 10, &out, &out, &out, &out, &out, &out, &out)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    store buf+2, 0 as u8\n    store buf+9, 3 as u8\n    store buf+10, 97 as u8\n    store buf+11, 98 as u8\n    store buf+12, 99 as u8\n    r = call @sa_std_ws_frame_parse(&buf, 13, &out, &out, &out, &out, &out, &out, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    store buf+5, 1 as u8\n    store buf+9, 0 as u8\n    r = call @sa_std_ws_frame_parse(&buf, 10, &out, &out, &out, &out, &out, &out, &out)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    !buf\n    !out\n    done = eq cnt, 3\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(ERR_MSG, 4)\n    return 1\n"

let netx_src = "@const HOST = utf8:\"127.0.0.1\"\n@const RESP = utf8:\"hello\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_netx_init(slot_capacity: u64, reactor_count: u32) -> i32\n@extern sa_netx_listen(&host: ptr, host_len: u64, port: u16) -> i32\n@extern sa_netx_recv_ticket(reactor_id: u32, &out_ticket: ptr) -> i32\n@extern sa_netx_push_outbound(reactor_id: u32, slot_id: u32, &msg: ptr, len: u32) -> i32\n@extern sa_netx_broadcast(reactor_id: u32, &slot_ids: ptr, n: u32, &msg: ptr, len: u32) -> i32\n@extern sa_netx_close_slot(slot_id: u32) -> i32\n@extern sa_netx_shutdown() -> i32\n@extern sa_print_bytes(msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    r = call @sa_netx_shutdown()\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_netx_listen(&HOST, 9, 18099)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    ticket = alloc 24\n    r = call @sa_netx_recv_ticket(0, &ticket)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_netx_push_outbound(0, 1, &RESP, 5)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    ids = alloc 4\n    store ids+0, 1 as u32\n    r = call @sa_netx_broadcast(0, &ids, 1, &RESP, 5)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_netx_close_slot(1)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_netx_init(0, 1)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_netx_init(16, 0)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_netx_init(16, 2)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_netx_recv_ticket(5, &ticket)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_netx_push_outbound(0, 999, &RESP, 5)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_netx_shutdown()\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !ticket\n    !ids\n    done = eq cnt, 12\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(ERR_MSG, 4)\n    return 1\n"
let httpv2_src = "@const URL = utf8:\"http://127.0.0.1:9/x\"\n@const KEY = utf8:\"x-test\"\n@const VAL = utf8:\"bear\"\n@const BODY = utf8:\"hi\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_client_new_v2(use_tls: u8, &ca_bundle_path: ptr, ca_bundle_path_len: u64, &out_client: ptr) -> u32\n@extern sa_http_client_req_new_v2(client: ptr, method: u8, &url: ptr, url_len: u64, &out_req: ptr) -> u32\n@extern sa_http_client_req_add_header_v2(req: ptr, &key: ptr, key_len: u64, &value: ptr, value_len: u64) -> u32\n@extern sa_http_client_req_set_body_v2(req: ptr, &body: ptr, body_len: u64) -> u32\n@extern sa_http_client_req_set_timeout_v2(req: ptr, timeout_ms: u32) -> u32\n@extern sa_http_client_req_set_max_response_bytes_v2(req: ptr, max_bytes: u64) -> u32\n@extern sa_http_client_req_send_v2(req: ptr, &out_resp: ptr) -> u32\n@extern sa_http_client_req_send_async_v2(req: ptr, &out_op: ptr) -> u32\n@extern sa_http_client_async_poll_v2(op: ptr, timeout_ms: u32, &out_ready: ptr) -> u32\n@extern sa_http_client_async_take_response_v2(op: ptr, &out_resp: ptr) -> u32\n@extern sa_http_client_async_cancel_v2(op: ptr) -> u32\n@extern sa_http_client_async_free_v2(op: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    cslot = alloc 8\n    qslot = alloc 8\n    rslot = alloc 8\n    oslot = alloc 8\n    ready = alloc 8\n    r = call @sa_http_client_new_v2(0, &KEY, 0, &cslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    client = load cslot+0 as i64\n    r = call @sa_http_client_req_new_v2(client, 1, &URL, 20, &qslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    req = load qslot+0 as i64\n    r = call @sa_http_client_req_add_header_v2(req, &KEY, 6, &VAL, 4)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_set_body_v2(req, &BODY, 2)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_set_timeout_v2(req, 4000)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_set_max_response_bytes_v2(req, 0)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_set_max_response_bytes_v2(req, 1024)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_send_v2(req, &rslot)\n    c = call @chk(r, 6)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_send_async_v2(req, &oslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    op = load oslot+0 as i64\n    r = call @sa_http_client_async_poll_v2(op, 0, &ready)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load ready+0 as u8\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_async_take_response_v2(op, &rslot)\n    c = call @chk(r, 6)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_async_cancel_v2(op)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_async_free_v2(op)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_async_free_v2(op)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_new_v2(0, 1, &URL, 20, &qslot)\n    c = call @chk(r, 5)\n    cnt = add cnt, c\n    !c\n    !cslot\n    !qslot\n    !rslot\n    !oslot\n    !ready\n    done = eq cnt, 16\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpclientvar_src = "@const PROFILE = utf8:\"{\\\"preset\\\":\\\"chrome\\\"}\"\n@const PROFILE_BAD = utf8:\"not json\"\n@const PROFILE_UNKNOWN = utf8:\"{\\\"bogus\\\":1}\"\n@const PROXY = utf8:\"http://127.0.0.1:18099\"\n@const PROXY_SOCKS = utf8:\"socks5://127.0.0.1:1080\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_client_new_with_profile(use_tls: u8, &profile: ptr, profile_len: u64, &out_client: ptr) -> u32\n@extern sa_http_client_new_with_proxy(use_tls: u8, &proxy_url: ptr, proxy_url_len: u64, &out_client: ptr) -> u32\n@extern sa_http_client_new_with_profile_proxy(use_tls: u8, &profile: ptr, profile_len: u64, &proxy_url: ptr, proxy_url_len: u64, &out_client: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    cslot = alloc 8\n    r = call @sa_http_client_new_with_profile(0, &PROFILE, 19, &cslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_new_with_profile(0, &PROFILE_BAD, 8, &cslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_new_with_proxy(0, &PROXY, 22, &cslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_new_with_proxy(0, &PROXY_SOCKS, 23, &cslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_new_with_profile_proxy(0, &PROFILE, 19, &PROXY, 22, &cslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_new_with_profile_proxy(0, &PROFILE_BAD, 8, &PROXY, 22, &cslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_new_with_proxy(0, &PROXY, 0, &cslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !cslot\n    done = eq cnt, 7\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpws_src = "@const URL_BAD = utf8:\"ftp://127.0.0.1/x\"\n@const URL_CLOSED = utf8:\"ws://127.0.0.1:9/x\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_client_new(use_tls: u8, &out_client: ptr) -> u32\n@extern sa_http_client_websocket_connect(client: ptr, &url: ptr, url_len: u64, &out_ws: ptr) -> u32\n@extern sa_http_websocket_read(ws: ptr, max_len: u64, &out_opcode: ptr, &out_ptr: ptr, &out_len: ptr) -> u32\n@extern sa_http_websocket_write(ws: ptr, opcode: u8, &data: ptr, data_len: u64) -> u32\n@extern sa_http_websocket_free(ws: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    cslot = alloc 8\n    wslot = alloc 8\n    oslot = alloc 8\n    pslot = alloc 8\n    lslot = alloc 8\n    r = call @sa_http_client_new(0, &cslot)\n    client = load cslot+0 as i64\n    r = call @sa_http_client_websocket_connect(client, &URL_BAD, 17, &wslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_websocket_connect(client, &URL_CLOSED, 18, &wslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_websocket_connect(0, &URL_CLOSED, 18, &wslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_websocket_read(0, 4096, &oslot, &pslot, &lslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_websocket_write(0, 1, &OK_MSG, 3)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_websocket_free(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !cslot\n    !wslot\n    !oslot\n    !pslot\n    !lslot\n    done = eq cnt, 6\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpasync_src = "@const URL = utf8:\"http://127.0.0.1:9/x\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_client_new(use_tls: u8, &out_client: ptr) -> u32\n@extern sa_http_client_req_new(client: ptr, method: u8, &url: ptr, url_len: u64, &out_req: ptr) -> u32\n@extern sa_http_client_req_send_async(req: ptr, &out_op: ptr) -> u32\n@extern sa_http_client_async_poll(op: ptr, &out_ready: ptr) -> u32\n@extern sa_http_client_async_take_response(op: ptr, &out_resp: ptr) -> u32\n@extern sa_http_client_async_free(op: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    cslot = alloc 8\n    qslot = alloc 8\n    oslot = alloc 8\n    rslot = alloc 8\n    ready = alloc 8\n    r = call @sa_http_client_new(0, &cslot)\n    client = load cslot+0 as i64\n    r = call @sa_http_client_req_new(client, 1, &URL, 20, &qslot)\n    req = load qslot+0 as i64\n    r = call @sa_http_client_req_send_async(req, &oslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    op = load oslot+0 as i64\n    big = gt op, 0\n    c = call @chk(big, 1)\n    cnt = add cnt, c\n    !c\n    !big\n    r = call @sa_http_client_async_poll(op, &ready)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load ready+0 as u8\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_async_take_response(op, &rslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_async_free(op)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_async_poll(op, &ready)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_send_async(0, &oslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !cslot\n    !qslot\n    !oslot\n    !rslot\n    !ready\n    done = eq cnt, 8\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpjoined_src = "@const TARGET = utf8:\"http://127.0.0.1:18099/v1\"\n@const PATH = utf8:\"v1/chat\"\n@const KEY = utf8:\"sk-test\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_client_new(use_tls: u8, &out_client: ptr) -> u32\n@extern sa_http_client_req_new_joined(client: ptr, method: u8, &target: ptr, target_len: u64, &path: ptr, path_len: u64, preserve_base_path: u8, &out_req: ptr) -> u32\n@extern sa_http_client_req_add_openai_auth(req: ptr, &key: ptr, key_len: u64) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    cslot = alloc 8\n    qslot = alloc 8\n    r = call @sa_http_client_new(0, &cslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    client = load cslot+0 as i64\n    r = call @sa_http_client_req_new_joined(client, 1, &TARGET, 25, &PATH, 7, 1, &qslot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    req = load qslot+0 as i64\n    big = gt req, 0\n    c = call @chk(big, 1)\n    cnt = add cnt, c\n    !c\n    !big\n    r = call @sa_http_client_req_add_openai_auth(req, &KEY, 7)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_add_openai_auth(req, &KEY, 0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_new_joined(0, 1, &TARGET, 25, &PATH, 7, 0, &qslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_req_add_openai_auth(0, &KEY, 7)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !cslot\n    !qslot\n    done = eq cnt, 7\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let httpfetch_src = "@const URL_BAD = utf8:\"ftp://127.0.0.1/x\"\n@const URL_CLOSED = utf8:\"http://127.0.0.1:9/x\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_http_fetch_bytes(&url: ptr, url_len: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_http_client_resp_header_count(resp: ptr) -> u64\n@extern sa_http_client_resp_header_at(resp: ptr, index: u64, &out_name: ptr, &out_name_len: ptr, &out_val: ptr, &out_val_len: ptr) -> u32\n@extern sa_http_client_resp_body_slice(resp: ptr, &out_body: ptr, &out_len: ptr) -> u32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    buf = alloc 256\n    olen = alloc 8\n    nslot = alloc 8\n    nlslot = alloc 8\n    vslot = alloc 8\n    vlslot = alloc 8\n    r = call @sa_http_fetch_bytes(&URL_BAD, 17, &buf, 256, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_fetch_bytes(&URL_CLOSED, 19, &buf, 256, &olen)\n    c = call @chk(r, 6)\n    cnt = add cnt, c\n    !c\n    v = load olen+0 as i64\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    n = call @sa_http_client_resp_header_count(0)\n    c = call @chk(n, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_resp_header_at(0, 0, &nslot, &nlslot, &vslot, &vlslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    r = call @sa_http_client_resp_body_slice(0, &nslot, &nlslot)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !buf\n    !olen\n    !nslot\n    !nlslot\n    !vslot\n    !vlslot\n    done = eq cnt, 6\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let rsakeygen_src = "@const DIGEST = hex:\\x12\\xdc\\xa1\\x53\\x85\\xcb\\x4f\\x96\\x29\\xb0\\x36\\x65\\x61\\xa5\\xed\\xe0\\x4d\\x8a\\x95\\x56\\x05\\xf4\\x1c\\xdc\\x69\\x3d\\x77\\x46\\x21\\xb2\\x3f\\x66\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_rsa_generate_keypair(bits: u32, &pub_out: ptr, pub_cap: u64, &pub_len: ptr, &priv_out: ptr, priv_cap: u64, &priv_len: ptr) -> i32\n@extern sa_rsa_pkcs1_sign(&key: ptr, key_len: u64, hash_alg: u32, &digest: ptr, digest_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_rsa_pkcs1_verify(&key: ptr, key_len: u64, hash_alg: u32, &digest: ptr, digest_len: u64, &sig: ptr, sig_len: u64, &out_valid: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    pubk = alloc 2048\n    privk = alloc 4096\n    publen = alloc 8\n    privlen = alloc 8\n    sig = alloc 512\n    siglen = alloc 8\n    valid = alloc 8\n    r = call @sa_rsa_generate_keypair(1024, &pubk, 2048, &publen, &privk, 4096, &privlen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    plen = load publen+0 as i64\n    c = call @chk(plen, 162)\n    cnt = add cnt, c\n    !c\n    qlen = load privlen+0 as i64\n    big = gt qlen, 500\n    c = call @chk(big, 1)\n    cnt = add cnt, c\n    !c\n    !big\n    r = call @sa_rsa_pkcs1_sign(&privk, qlen, 0, &DIGEST, 32, &sig, 512, &siglen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load siglen+0 as i64\n    c = call @chk(v, 128)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_pkcs1_verify(&pubk, plen, 0, &DIGEST, 32, &sig, 128, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i64\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_generate_keypair(512, &pubk, 2048, &publen, &privk, 4096, &privlen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_generate_keypair(1023, &pubk, 2048, &publen, &privk, 4096, &privlen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_generate_keypair(8192, &pubk, 2048, &publen, &privk, 4096, &privlen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_rsa_generate_keypair(1024, &pubk, 16, &publen, &privk, 4096, &privlen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    v = load publen+0 as i64\n    c = call @chk(v, 162)\n    cnt = add cnt, c\n    !c\n    !pubk\n    !privk\n    !publen\n    !privlen\n    !sig\n    !siglen\n    !valid\n    done = eq cnt, 12\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let edsign_src = "@const SEED = hex:\\x9d\\x61\\xb1\\x9d\\xef\\xfd\\x5a\\x60\\xba\\x84\\x4a\\xf4\\x92\\xec\\x2c\\xc4\\x44\\x49\\xc5\\x69\\x7b\\x32\\x69\\x19\\x70\\x3b\\xac\\x03\\x1c\\xae\\x7f\\x60\n@const MSGX = utf8:\"x\"\n@const MSGABC = utf8:\"abc\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_ed25519_public_key(&seed: ptr, &out_pk: ptr) -> i32\n@extern sa_ed25519_sign(&seed: ptr, &msg: ptr, msg_len: u64, &out_sig: ptr) -> i32\n@extern sa_ed25519_verify(&pk: ptr, &msg: ptr, msg_len: u64, &sig: ptr, &out_valid: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_ENTRY:\n    q = add p, idx\n    v = load q+0 as u8\n    !q\n    c = call @chk(v, want)\n    !v\n    return c\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    pk = alloc 32\n    sig = alloc 64\n    valid = alloc 8\n    r = call @sa_ed25519_public_key(&SEED, &pk)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&pk, 0, 215)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&pk, 31, 26)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ed25519_sign(&SEED, &MSGX, 0, &sig)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&sig, 0, 229)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&sig, 32, 95)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&sig, 63, 11)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ed25519_verify(&pk, &MSGX, 0, &sig, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i32\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ed25519_verify(&pk, &MSGX, 1, &sig, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i32\n    c = call @chk(v, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ed25519_sign(&SEED, &MSGABC, 3, &sig)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ed25519_verify(&pk, &MSGABC, 3, &sig, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i32\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    !pk\n    !sig\n    !valid\n    done = eq cnt, 14\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"
let ecsign_src = "@const PRIV = hex:\\xc9\\xaf\\xa9\\xd8\\x45\\xba\\x75\\x16\\x6b\\x5c\\x21\\x57\\x67\\xb1\\xd6\\x93\\x4e\\x50\\xc3\\xdb\\x36\\xe8\\x9b\\x12\\x7b\\x8a\\x62\\x2a\\x12\\x0f\\x67\\x21\n@const PK = hex:\\xdf\\xc4\\x9d\\xd7\\xb0\\x8e\\x0a\\x81\\x68\\x71\\xa7\\xed\\x92\\x1e\\x5c\\x97\\xcc\\xa5\\x36\\x40\\x5d\\x04\\x65\\xf7\\xe7\\x1d\\xa4\\x07\\x62\\x78\\xce\\xec\\x02\\x76\\x6c\\x3b\\x9e\\x68\\xe9\\x8e\\x06\\xd5\\xf6\\x28\\x59\\xe6\\xc9\\x91\\xff\\x69\\x05\\x4b\\xd9\\x4d\\x30\\xdf\\x3a\\x4a\\x1b\\x5f\\x31\\x04\\x0a\\x02\n@const SIG = hex:\\x28\\xdb\\x30\\x75\\x56\\x43\\x07\\xec\\x7a\\x1a\\xfd\\x2b\\x86\\x68\\x47\\xa9\\x89\\x11\\x65\\x31\\x47\\xda\\xd5\\xf8\\x1d\\x9f\\x86\\x02\\x71\\x04\\xcc\\x0d\\xe6\\x80\\x0c\\x96\\x40\\xd2\\x1f\\x2e\\x43\\xef\\xd1\\x47\\x9b\\x9a\\x28\\xb4\\xde\\x2a\\xc6\\x48\\x34\\xab\\x8c\\x58\\xa5\\xe0\\x85\\x1f\\x94\\xa9\\x5b\\x59\n@const ZERO = hex:\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\n@const MSG = utf8:\"sample\"\n@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n@extern sa_ecdsa_p256_sign(&priv: ptr, &msg: ptr, msg_len: u64, &out_sig: ptr) -> i32\n@extern sa_ecdsa_p256_verify(&pk: ptr, &msg: ptr, msg_len: u64, &sig: ptr, &out_valid: ptr) -> i32\n@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_ENTRY:\n    q = add p, idx\n    v = load q+0 as u8\n    !q\n    c = call @chk(v, want)\n    !v\n    return c\n@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    sig = alloc 64\n    valid = alloc 8\n    r = call @sa_ecdsa_p256_sign(&PRIV, &MSG, 6, &sig)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&sig, 0, 40)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&sig, 31, 13)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&sig, 32, 230)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&sig, 63, 89)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_verify(&PK, &MSG, 6, &sig, &valid)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    v = load valid+0 as i32\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    r = call @sa_ecdsa_p256_sign(&ZERO, &MSG, 6, &sig)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !sig\n    !valid\n    done = eq cnt, 8\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let regex_src =
  prog
    "@extern sa_regex_compile(&pat: ptr, len: u64, flags: i32) -> u64\n\
@extern sa_regex_match(re: u64, &text: ptr, len: u64) -> u64\n\
@extern sa_regex_group_ptr(m: u64, idx: u64) -> ptr\n\
@extern sa_regex_group_len(m: u64, idx: u64) -> u64\n\
@extern sa_regex_group_start(m: u64, idx: u64) -> u64\n\
@extern sa_regex_group_count(re: u64) -> u64\n\
@extern sa_regex_free(re: u64) -> i32\n\
@extern sa_regex_match_free(m: u64) -> i32\n\
@extern sa_regex_match_all(re: u64, &text: ptr, len: u64) -> u64\n\
@extern sa_regex_match_list_count(l: u64) -> u64\n\
@extern sa_regex_match_list_at(l: u64, idx: u64) -> u64\n\
@extern sa_regex_match_list_free(l: u64) -> i32\n\
@extern sa_regex_replace_all(re: u64, &text: ptr, len: u64, &repl: ptr, rlen: u64) -> u64\n\
@extern sa_regex_buffer_data(b: u64) -> ptr\n\
@extern sa_regex_buffer_len(b: u64) -> u64\n\
@extern sa_regex_buffer_free(b: u64) -> i32\n\
@extern sa_regex_split(re: u64, &text: ptr, len: u64, limit: i64) -> u64\n\
@extern sa_regex_split_count(s: u64) -> u64\n\
@extern sa_regex_split_len(s: u64, idx: u64) -> u64\n\
@extern sa_regex_split_free(s: u64) -> i32\n\
@const PAT = utf8:\"([a-z]+)-([0-9]+)\"\n\
@const TEXT = utf8:\"xx abc-123 yy\"\n\
@const PAT2 = utf8:\"[0-9]+\"\n\
@const TEXT2 = utf8:\"a1 b22 c333\"\n\
@const TEXT3 = utf8:\"a1b22\"\n\
@const REPL = utf8:\"<X>\"\n\
@const TEXT4 = utf8:\"a1b22c\"\n\
@const PAT3 = utf8:\"hello\"\n\
@const TEXT5 = utf8:\"HELLO\"\n\
@const BAD = utf8:\"(\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
L_E:\n\
    q = ptr_add p, idx\n\
    v = load q+0 as u8\n\
    !q\n\
    !idx\n\
    !p\n\
    c = call @chk(v, want)\n\
    !v\n\
    !want\n\
    return c\n\
@main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    re = call @sa_regex_compile(&PAT, 17, 1)\n\
    v = call @sa_regex_group_count(re)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    m = call @sa_regex_match(re, &TEXT, 13)\n\
    v = call @sa_regex_group_len(m, 0)\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_group_start(m, 0)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_group_len(m, 1)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_group_start(m, 2)\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_group_len(m, 2)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    gp = call @sa_regex_group_ptr(m, 1)\n\
    c = call @chkb(&gp, 0, 97)\n\
    cnt = add cnt, c\n\
    !c\n\
    !gp\n\
    v = call @sa_regex_match_free(m)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    re2 = call @sa_regex_compile(&PAT2, 6, 1)\n\
    lst = call @sa_regex_match_all(re2, &TEXT2, 11)\n\
    v = call @sa_regex_match_list_count(lst)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    m2 = call @sa_regex_match_list_at(lst, 1)\n\
    v = call @sa_regex_group_len(m2, 0)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_match_free(m2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_match_list_free(lst)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    buf = call @sa_regex_replace_all(re2, &TEXT3, 5, &REPL, 3)\n\
    v = call @sa_regex_buffer_len(buf)\n\
    c = call @chk(v, 8)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    bp = call @sa_regex_buffer_data(buf)\n\
    c = call @chkb(&bp, 1, 60)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&bp, 7, 62)\n\
    cnt = add cnt, c\n\
    !c\n\
    !bp\n\
    v = call @sa_regex_buffer_free(buf)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    sp = call @sa_regex_split(re2, &TEXT4, 6, 0)\n\
    v = call @sa_regex_split_count(sp)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_split_len(sp, 1)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_split_free(sp)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    re3 = call @sa_regex_compile(&PAT3, 5, 3)\n\
    m3 = call @sa_regex_match(re3, &TEXT5, 5)\n\
    v = call @sa_regex_group_len(m3, 0)\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_match_free(m3)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_compile(&BAD, 1, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_free(re)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_free(re2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_regex_free(re3)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    ok = eq cnt, 25\n\
    !cnt\n\
    !re\n\
    !m\n\
    !re2\n\
    !lst\n\
    !m2\n\
    !buf\n\
    !sp\n\
    !re3\n\
    !m3\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n"

let jsonstream_src =
  prog
    "@extern sa_json_stream_new(&bytes: ptr, len: u64) -> u64\n\
@extern sa_json_stream_next(s: u64) -> u32\n\
@extern sa_json_stream_get_slice_ptr(s: u64) -> ptr\n\
@extern sa_json_stream_get_slice_len(s: u64) -> u64\n\
@extern sa_json_stream_free(s: u64) -> i32\n\
@extern sa_json_scanner_new(&out: ptr) -> i32\n\
@extern sa_json_scanner_feed(sc: u64, &bytes: ptr, len: u64) -> i32\n\
@extern sa_json_scanner_end_input(sc: u64) -> i32\n\
@extern sa_json_scanner_next(sc: u64, &tok: ptr) -> i32\n\
@extern sa_json_scanner_free(sc: u64) -> i32\n\
@const DOC = utf8:\"{\\\"a\\\":[1,true,null]}\"\n\
@const PART1 = utf8:\"{\\\"a\\\":12\"\n\
@const PART2 = utf8:\"3}\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    slot = stack_alloc 24\n\
    tok = stack_alloc 24\n\
    s = call @sa_json_stream_new(&DOC, 19)\n\
    v = call @sa_json_stream_next(s)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_next(s)\n\
    c = call @chk(v, 9)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_get_slice_len(s)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_next(s)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_next(s)\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_get_slice_len(s)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_next(s)\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_next(s)\n\
    c = call @chk(v, 6)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_next(s)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_next(s)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_next(s)\n\
    c = call @chk(v, 15)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_stream_free(s)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_scanner_new(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    sc = load slot+0 as u64\n\
    v = call @sa_json_scanner_feed(sc, &PART1, 7)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_scanner_next(sc, &tok)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load tok+0 as u32\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_scanner_next(sc, &tok)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load tok+0 as u32\n\
    c = call @chk(v, 9)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load tok+16 as u64\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_scanner_next(sc, &tok)\n\
    c = call @chk(v, 9)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_scanner_feed(sc, &PART2, 2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_scanner_end_input(sc)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_scanner_next(sc, &tok)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load tok+0 as u32\n\
    c = call @chk(v, 7)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load tok+16 as u64\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_scanner_next(sc, &tok)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load tok+0 as u32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_json_scanner_free(sc)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    ok = eq cnt, 28\n\
    !cnt\n\
    !s\n\
    !sc\n\
    !slot\n\
    !tok\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n"

(* malformed-input negative table: 33 cases, both routes.
   json/toml/yaml/cookie/regex parse rejects return handle 0;
   scanner next returns 1 invalid / 9 truncated-before-end. *)
let malformed_src =
  prog "@extern sa_json_parse(&b: ptr, len: u64) -> u64\n@extern sa_toml_parse(&b: ptr, len: u64) -> u64\n@extern sa_yaml_parse(&b: ptr, len: u64) -> u64\n@extern sa_cookie_parse_set_cookie(&b: ptr, len: u64) -> u64\n@extern sa_regex_compile(&b: ptr, len: u64, flags: i32) -> u64\n@extern sa_json_scanner_new(&out: ptr) -> i32\n@extern sa_json_scanner_feed(sc: u64, &b: ptr, len: u64) -> i32\n@extern sa_json_scanner_end_input(sc: u64) -> i32\n@extern sa_json_scanner_next(sc: u64, &tok: ptr) -> i32\n@extern sa_json_scanner_free(sc: u64) -> i32\n@const J1 = utf8:\"{\\\"a\\\":1,}\"\n@const J2 = utf8:\"{a:1}\"\n@const J3 = utf8:\"01\"\n@const J4 = utf8:\"\\\"\\\\x41\\\"\"\n@const J5 = utf8:\"{\\\"a\\\":1} garbage\"\n@const J6 = utf8:\"\\\"unterminated\"\n@const T1 = utf8:\"a = \\\"unterminated\\n\"\n@const T2 = utf8:\"a = [1,\\n\"\n@const T3 = utf8:\"a = {x=1, x=2}\\n\"\n@const T4 = utf8:\"a b = 1\\n\"\n@const T5 = utf8:\"= 1\\n\"\n@const T6 = utf8:\"a = \\\"x\\\" junk\\n\"\n@const Y1 = utf8:\"a: [1,\\n\"\n@const Y2 = utf8:\"a: {x: 1\\n\"\n@const Y3 = utf8:\"- a\\n b: 1\\n\"\n@const Y4 = utf8:\"%YAML 2.0\\n---\\na: 1\\n\"\n@const Y5 = utf8:\"a: \\\"unterminated\\n\"\n@const Y6 = utf8:\"a: [1,,2]\\n\"\n@const K1 = hex:\\x61\\x3d\\x76\\x61\\x01\\x6c\\x75\\x65\n@const K2 = utf8:\"a=\\\"unterminated\"\n@const K3 = hex:\\x7f\\x3d\\x76\n@const K4 = utf8:\"a(b=v\"\n@const K5 = utf8:\"\"\n@const R1 = utf8:\"[a-\"\n@const R2 = utf8:\"a{2,1}\"\n@const R3 = utf8:\"a\\\\\"\n@const R4 = utf8:\"(?P<x>a)\"\n@const R5 = utf8:\"*a\"\n@const R6 = utf8:\"[z-a]\"\n@const S1 = utf8:\"@\"\n@const S2 = utf8:\"\\\"abc\"\n@const S3 = utf8:\"\\\"abc\"\n@const S4 = utf8:\"1e\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    h = call @sa_json_parse(&J1, 8)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_json_parse(&J2, 5)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_json_parse(&J3, 2)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_json_parse(&J4, 6)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_json_parse(&J5, 15)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_json_parse(&J6, 13)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_toml_parse(&T1, 18)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_toml_parse(&T2, 8)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_toml_parse(&T3, 16)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_toml_parse(&T4, 8)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_toml_parse(&T5, 4)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_toml_parse(&T6, 13)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_yaml_parse(&Y1, 7)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_yaml_parse(&Y2, 9)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_yaml_parse(&Y3, 10)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_yaml_parse(&Y4, 19)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_yaml_parse(&Y5, 17)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_yaml_parse(&Y6, 10)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_cookie_parse_set_cookie(&K1, 8)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_cookie_parse_set_cookie(&K2, 15)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_cookie_parse_set_cookie(&K3, 3)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_cookie_parse_set_cookie(&K4, 5)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_cookie_parse_set_cookie(&K5, 0)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_regex_compile(&R1, 3, 1)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_regex_compile(&R2, 6, 1)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_regex_compile(&R3, 2, 1)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_regex_compile(&R4, 8, 1)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_regex_compile(&R5, 2, 1)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    h = call @sa_regex_compile(&R6, 5, 1)\n    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    slot = stack_alloc 24\n    tok = stack_alloc 24\n    v = call @sa_json_scanner_new(&slot)\n    !v\n    sc = load slot+0 as u64\n    v = call @sa_json_scanner_feed(sc, &S1, 1)\n    !v\n    v = call @sa_json_scanner_end_input(sc)\n    !v\n    v = call @sa_json_scanner_next(sc, &tok)\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    v = call @sa_json_scanner_free(sc)\n    !v\n    !sc\n    !slot\n    !tok\n    slot = stack_alloc 24\n    tok = stack_alloc 24\n    v = call @sa_json_scanner_new(&slot)\n    !v\n    sc = load slot+0 as u64\n    v = call @sa_json_scanner_feed(sc, &S2, 4)\n    !v\n    v = call @sa_json_scanner_end_input(sc)\n    !v\n    v = call @sa_json_scanner_next(sc, &tok)\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    v = call @sa_json_scanner_free(sc)\n    !v\n    !sc\n    !slot\n    !tok\n    slot = stack_alloc 24\n    tok = stack_alloc 24\n    v = call @sa_json_scanner_new(&slot)\n    !v\n    sc = load slot+0 as u64\n    v = call @sa_json_scanner_feed(sc, &S3, 4)\n    !v\n    v = call @sa_json_scanner_next(sc, &tok)\n    c = call @chk(v, 9)\n    cnt = add cnt, c\n    !c\n    v = call @sa_json_scanner_free(sc)\n    !v\n    !sc\n    !slot\n    !tok\n    slot = stack_alloc 24\n    tok = stack_alloc 24\n    v = call @sa_json_scanner_new(&slot)\n    !v\n    sc = load slot+0 as u64\n    v = call @sa_json_scanner_feed(sc, &S4, 2)\n    !v\n    v = call @sa_json_scanner_end_input(sc)\n    !v\n    v = call @sa_json_scanner_next(sc, &tok)\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    v = call @sa_json_scanner_free(sc)\n    !v\n    !sc\n    !slot\n    !tok\n    ok = eq cnt, 33\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"


(* toml scalar hardening: strict TOML v1.0 validation both routes.
   sci sa_toml.zig is lax (strips underscores anywhere, Zig
   parseInt/parseFloat, datetime prefix only); we reject leading
   zeros, misplaced underscores, signed/uppercase radix, bare-dot
   floats, i64 overflow, and invalid dates/times. *)
let tomlscalar_src =
  prog
    ("@extern sa_toml_parse(&b: ptr, len: u64) -> u64\n"
     ^ "@extern sa_toml_kind(doc: u64, &path: ptr, path_len: u64, &out_kind: ptr) -> i32\n"
     ^ "@extern sa_toml_get_i64(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n"
     ^ "@extern sa_toml_get_f64(doc: u64, &path: ptr, path_len: u64, &out_value: ptr) -> i32\n"
     ^ "@const D1 = utf8:\"a = 0\\nb = 1_000\\nc = 0xDEAD_BEEF\\nd = 0.5\\ne = -0.25\\nf = 2024-02-29\\ng = 07:32:00.999\\nh = 0o17\\ni = 1.0e06\\nj = +inf\\nk = 1979-05-27T07:32:00-07:00\\nl = 0b1010\\nm = 9223372036854775807\\nn = -9223372036854775808\\n\"\n"
     ^ "@const BAD1 = utf8:\"a = 0123\\n\"\n"
     ^ "@const BAD2 = utf8:\"a = 00\\n\"\n"
     ^ "@const BAD3 = utf8:\"a = 01.5\\n\"\n"
     ^ "@const BAD4 = utf8:\"a = _1\\n\"\n"
     ^ "@const BAD5 = utf8:\"a = 1_\\n\"\n"
     ^ "@const BAD6 = utf8:\"a = 1__2\\n\"\n"
     ^ "@const BAD7 = utf8:\"a = +_1\\n\"\n"
     ^ "@const BAD8 = utf8:\"a = 0x_dead\\n\"\n"
     ^ "@const BAD9 = utf8:\"a = 0_x10\\n\"\n"
     ^ "@const BAD10 = utf8:\"a = 1_.5\\n\"\n"
     ^ "@const BAD11 = utf8:\"a = 1._5\\n\"\n"
     ^ "@const BAD12 = utf8:\"a = 1e_5\\n\"\n"
     ^ "@const BAD13 = utf8:\"a = +0x10\\n\"\n"
     ^ "@const BAD14 = utf8:\"a = -0o17\\n\"\n"
     ^ "@const BAD15 = utf8:\"a = 1.\\n\"\n"
     ^ "@const BAD16 = utf8:\"a = +.5\\n\"\n"
     ^ "@const BAD17 = utf8:\"a = .5\\n\"\n"
     ^ "@const BAD18 = utf8:\"a = 0X10\\n\"\n"
     ^ "@const BAD19 = utf8:\"a = 9223372036854775808\\n\"\n"
     ^ "@const BAD20 = utf8:\"a = 2023-02-29\\n\"\n"
     ^ "@const BAD21 = utf8:\"a = 1979-13-45\\n\"\n"
     ^ "@const BAD22 = utf8:\"a = 12:99:99\\n\"\n"
     ^ "@const BAD23 = utf8:\"a = 24:00:00\\n\"\n"
     ^ "@const BAD24 = utf8:\"a = 12:34\\n\"\n"
     ^ "@const BAD25 = utf8:\"a = 1979-05-27T25:00:00Z\\n\"\n"
     ^ "@const BAD26 = utf8:\"a = _inf\\n\"\n"
     ^ "@const BAD27 = utf8:\"a = +infinity\\n\"\n"
     ^ "@const LONG129 = utf8:\"a = " ^ String.make 129 '1' ^ "\\n\"\n"
     ^ "@const TOK128 = utf8:\"a = 0." ^ String.make 125 '0' ^ "1\\n\"\n"
     ^ "@const P_a = utf8:\"a\"\n"
     ^ "@const P_b = utf8:\"b\"\n"
     ^ "@const P_c = utf8:\"c\"\n"
     ^ "@const P_d = utf8:\"d\"\n"
     ^ "@const P_e = utf8:\"e\"\n"
     ^ "@const P_f = utf8:\"f\"\n"
     ^ "@const P_g = utf8:\"g\"\n"
     ^ "@const P_h = utf8:\"h\"\n"
     ^ "@const P_i = utf8:\"i\"\n"
     ^ "@const P_j = utf8:\"j\"\n"
     ^ "@const P_k = utf8:\"k\"\n"
     ^ "@const P_l = utf8:\"l\"\n"
     ^ "@const P_m = utf8:\"m\"\n"
     ^ "@const P_n = utf8:\"n\"\n"
     ^ "@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n"
     ^ "@near(v: f64, want: f64) -> i64:\nL_E:\n    d = fsub v, want\n    a = fcmp_lt d, 0.000001\n    b = fcmp_gt d, -0.000001\n    ok = and a, b\n    !v\n    !want\n    !d\n    !a\n    !b\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n"
     ^ "@main() -> i32:\n"
     ^ "L_E:\n"
     ^ "    cnt = 0 as i64\n"
     ^ "    slot = alloc 16\n"
     ^ "    doc = call @sa_toml_parse(&D1, 201)\n"
     ^ "    v = call @sa_toml_get_i64(doc, &P_a, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    v = call @sa_toml_get_i64(doc, &P_b, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 1000)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    v = call @sa_toml_get_i64(doc, &P_h, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 15)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    v = call @sa_toml_get_i64(doc, &P_l, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 10)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    store slot+0, 0 as i64\n"
     ^ "    v = call @sa_toml_kind(doc, &P_m, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 2)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    store slot+0, 0 as i64\n"
     ^ "    v = call @sa_toml_kind(doc, &P_n, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 2)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    v = call @sa_toml_get_f64(doc, &P_d, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    fv = load slot+0 as f64\n"
     ^ "    c = call @near(fv, 0.5)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !fv\n"
     ^ "    v = call @sa_toml_get_f64(doc, &P_e, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    fv = load slot+0 as f64\n"
     ^ "    c = call @near(fv, -0.25)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !fv\n"
     ^ "    v = call @sa_toml_get_f64(doc, &P_i, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    fv = load slot+0 as f64\n"
     ^ "    c = call @near(fv, 1000000.0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !fv\n"
     ^ "    store slot+0, 0 as i64\n"
     ^ "    v = call @sa_toml_kind(doc, &P_c, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 2)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    store slot+0, 0 as i64\n"
     ^ "    v = call @sa_toml_kind(doc, &P_f, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 5)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    store slot+0, 0 as i64\n"
     ^ "    v = call @sa_toml_kind(doc, &P_g, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 5)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    store slot+0, 0 as i64\n"
     ^ "    v = call @sa_toml_kind(doc, &P_j, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 3)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    store slot+0, 0 as i64\n"
     ^ "    v = call @sa_toml_kind(doc, &P_k, 1, &slot)\n"
     ^ "    !v\n"
     ^ "    iv = load slot+0 as i64\n"
     ^ "    c = call @chk(iv, 5)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !iv\n"
     ^ "    !doc\n"
     ^ "    h = call @sa_toml_parse(&BAD1, 9)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD2, 7)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD3, 9)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD4, 7)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD5, 7)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD6, 9)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD7, 8)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD8, 12)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD9, 10)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD10, 9)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD11, 9)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD12, 9)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD13, 10)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD14, 10)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD15, 7)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD16, 8)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD17, 7)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD18, 9)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD19, 24)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD20, 15)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD21, 15)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD22, 13)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD23, 13)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD24, 10)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD25, 25)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD26, 9)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&BAD27, 14)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&LONG129, 134)\n"
     ^ "    c = call @chk(h, 0)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    h = call @sa_toml_parse(&TOK128, 133)\n"
     ^ "    v = ne h, 0\n"
     ^ "    c = call @chk(v, 1)\n"
     ^ "    cnt = add cnt, c\n"
     ^ "    !c\n"
     ^ "    !v\n"
     ^ "    !h\n"
     ^ "    !slot\n"
     ^ "    ok = eq cnt, 43\n"
     ^ "    !cnt\n"
     ^ "    br ok -> L_Y, L_N\n"
     ^ "L_Y:\n"
     ^ "    !ok\n"
     ^ "    call @sa_print_bytes(&OK_MSG, 3)\n"
     ^ "    return 0\n"
     ^ "L_N:\n"
     ^ "    !ok\n"
     ^ "    call @sa_print_bytes(&ERR_MSG, 4)\n"
     ^ "    return 1\n"
     ^ "\n")

(* multipart first dual-route coverage: parse/part_*/builder roundtrip,
   part_header write-out, generation handles (no slot aliasing). *)
let multipart_src =
  prog
    ("@extern sa_std_multipart_parse(&body: ptr, body_len: u64, &ct: ptr, ct_len: u64, &out: ptr) -> i32
"
     ^ "@extern sa_std_multipart_free(h: u64) -> i32
"
     ^ "@extern sa_std_multipart_count(h: u64) -> u64
"
     ^ "@extern sa_std_multipart_part_name(h: u64, idx: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
"
     ^ "@extern sa_std_multipart_part_filename(h: u64, idx: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
"
     ^ "@extern sa_std_multipart_part_content_type(h: u64, idx: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
"
     ^ "@extern sa_std_multipart_part_header(h: u64, idx: u64, &name: ptr, name_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
"
     ^ "@extern sa_std_multipart_part_body(h: u64, idx: u64, &out_ptr: ptr, &out_len: ptr) -> i32
"
     ^ "@extern sa_std_multipart_builder_new(&out: ptr) -> i32
"
     ^ "@extern sa_std_multipart_builder_free(h: u64) -> i32
"
     ^ "@extern sa_std_multipart_builder_add_field(h: u64, &name: ptr, nlen: u64, &val: ptr, vlen: u64) -> i32
"
     ^ "@extern sa_std_multipart_builder_add_file(h: u64, &name: ptr, nlen: u64, &file: ptr, flen: u64, &ct: ptr, ct_len: u64, &data: ptr, dlen: u64) -> i32
"
     ^ "@extern sa_std_multipart_builder_boundary(h: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
"
     ^ "@extern sa_std_multipart_builder_content_type(h: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
"
     ^ "@extern sa_std_multipart_builder_finish(h: u64, &out: ptr) -> i32
"
     ^ "@extern sa_std_multipart_buffer_data(h: u64) -> ptr
"
     ^ "@extern sa_std_multipart_buffer_len(h: u64) -> u64
"
     ^ "@extern sa_std_multipart_buffer_free(h: u64) -> i32
"
     ^ "@const BODY = hex:\\x2d\\x2d\\x42\\x62\\x0d\\x0a\\x43\\x6f\\x6e\\x74\\x65\\x6e\\x74\\x2d\\x44\\x69\\x73\\x70\\x6f\\x73\\x69\\x74\\x69\\x6f\\x6e\\x3a\\x20\\x66\\x6f\\x72\\x6d\\x2d\\x64\\x61\\x74\\x61\\x3b\\x20\\x6e\\x61\\x6d\\x65\\x3d\\x22\\x74\\x69\\x74\\x6c\\x65\\x22\\x0d\\x0a\\x58\\x2d\\x54\\x61\\x67\\x3a\\x20\\x68\\x65\\x6c\\x6c\\x6f\\x0d\\x0a\\x0d\\x0a\\x57\\x6f\\x72\\x6c\\x64\\x0d\\x0a\\x2d\\x2d\\x42\\x62\\x0d\\x0a\\x43\\x6f\\x6e\\x74\\x65\\x6e\\x74\\x2d\\x44\\x69\\x73\\x70\\x6f\\x73\\x69\\x74\\x69\\x6f\\x6e\\x3a\\x20\\x66\\x6f\\x72\\x6d\\x2d\\x64\\x61\\x74\\x61\\x3b\\x20\\x6e\\x61\\x6d\\x65\\x3d\\x22\\x66\\x69\\x6c\\x65\\x22\\x3b\\x20\\x66\\x69\\x6c\\x65\\x6e\\x61\\x6d\\x65\\x3d\\x22\\x61\\x2e\\x74\\x78\\x74\\x22\\x0d\\x0a\\x43\\x6f\\x6e\\x74\\x65\\x6e\\x74\\x2d\\x54\\x79\\x70\\x65\\x3a\\x20\\x74\\x65\\x78\\x74\\x2f\\x70\\x6c\\x61\\x69\\x6e\\x0d\\x0a\\x0d\\x0a\\x44\\x41\\x54\\x41\\x0d\\x0a\\x2d\\x2d\\x42\\x62\\x2d\\x2d\\x0d\\x0a
"
     ^ "@const CT = utf8:\"multipart/form-data; boundary=Bb\"
"
     ^ "@const BADCT = utf8:\"text/plain\"
"
     ^ "@const XTAG = utf8:\"x-tag\"
"
     ^ "@const XNONE = utf8:\"x-none\"
"
     ^ "@const F1 = utf8:\"field1\"
"
     ^ "@const V1 = utf8:\"value1\"
"
     ^ "@const F2 = utf8:\"upload\"
"
     ^ "@const FN = utf8:\"b.bin\"
"
     ^ "@const FCT = utf8:\"application/octet-stream\"
"
     ^ "@const FD = utf8:\"xyz\"
"
     ^ "@const BARE = utf8:\"Bb\"
"
     ^ "@const BARE2 = hex:\\x0d\\x0a\\x20\\x42\\x62\\x20\\x0d\\x0a
"
     ^ "@const QCT = utf8:\"multipart/form-data; boundary=\\\"\"
"
     ^ "@chk(v: i64, want: i64) -> i64:
L_E:
    ok = eq v, want
    !v
    !want
    br ok -> L_Y, L_N
L_Y:
    !ok
    return 1
L_N:
    !ok
    return 0
"
     ^ "@chkb(&p: ptr, idx: i64, want: i64) -> i64:
L_E:
    q = ptr_add p, idx
    v = load q+0 as u8
    !q
    !idx
    !p
    c = call @chk(v, want)
    !v
    !want
    return c
"
     ^ "@main() -> i32:
L_E:
    cnt = 0 as i64
    slot = alloc 8
    olen = alloc 8
    buf = alloc 128
    bslot = alloc 8
"
     ^ "    store slot+0, 77 as i64
"
     ^ "    v = call @sa_std_multipart_parse(&BODY, 186, &BADCT, 10, &slot)
"
     ^ "    c = call @chk(v, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    h = load slot+0 as i64
"
     ^ "    c = call @chk(h, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !h
"
     ^ "    v = call @sa_std_multipart_parse(&BODY, 186, &CT, 32, &slot)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    h = load slot+0 as i64
"
     ^ "    nz = ne h, 0
"
     ^ "    c = call @chk(nz, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !nz
"
     ^ "    v = call @sa_std_multipart_count(h)
"
     ^ "    c = call @chk(v, 2)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    store olen+0, 99 as i64
"
     ^ "    v = call @sa_std_multipart_part_name(h, 0, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 5)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    c = call @chkb(&buf, 0, 116)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    c = call @chkb(&buf, 4, 101)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    store olen+0, 99 as i64
"
     ^ "    v = call @sa_std_multipart_part_filename(h, 0, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 100)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    v = call @sa_std_multipart_part_content_type(h, 0, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 100)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    store olen+0, 99 as i64
"
     ^ "    v = call @sa_std_multipart_part_header(h, 0, &XTAG, 5, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 5)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    c = call @chkb(&buf, 0, 104)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    c = call @chkb(&buf, 4, 111)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    v = call @sa_std_multipart_part_header(h, 0, &XTAG, 5, &buf, 2, &olen)
"
     ^ "    c = call @chk(v, 9)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 5)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    v = call @sa_std_multipart_part_header(h, 0, &XNONE, 6, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 3)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_part_body(h, 0, &bslot, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 5)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    bp = load bslot+0 as ptr
"
     ^ "    c = call @chkb(&bp, 0, 87)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    c = call @chkb(&bp, 4, 100)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !bp
"
     ^ "    v = call @sa_std_multipart_part_filename(h, 1, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 5)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    c = call @chkb(&buf, 0, 97)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    c = call @chkb(&buf, 4, 116)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    v = call @sa_std_multipart_part_content_type(h, 1, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 10)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    c = call @chkb(&buf, 0, 116)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    v = call @sa_std_multipart_part_body(h, 1, &bslot, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 4)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    bp = load bslot+0 as ptr
"
     ^ "    c = call @chkb(&bp, 0, 68)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    c = call @chkb(&bp, 3, 65)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !bp
"
     ^ "    v = call @sa_std_multipart_part_name(h, 2, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 3)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_part_body(h, 9, &bslot, &olen)
"
     ^ "    c = call @chk(v, 3)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    arr = alloc 320
"
     ^ "    i = 0 as i64
"
     ^ "L_ALOOP:
"
     ^ "    done_i = eq i, 40
"
     ^ "    br done_i -> L_ADONE, L_ABODY
"
     ^ "L_ABODY:
"
     ^ "    !done_i
"
     ^ "    v = call @sa_std_multipart_parse(&BODY, 186, &CT, 32, &slot)
"
     ^ "    !v
"
     ^ "    hh = load slot+0 as i64
"
     ^ "    off = mul i, 8
"
     ^ "    ap = ptr_add arr, off
"
     ^ "    store ap+0, hh as i64
"
     ^ "    !ap
"
     ^ "    !off
"
     ^ "    !hh
"
     ^ "    i = add i, 1
"
     ^ "    jmp L_ALOOP
"
     ^ "L_ADONE:
"
     ^ "    !done_i
"
     ^ "    !i
"
     ^ "    h0 = load arr+0 as i64
"
     ^ "    v = call @sa_std_multipart_count(h0)
"
     ^ "    c = call @chk(v, 2)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    h39 = load arr+312 as i64
"
     ^ "    neq = ne h0, h39
"
     ^ "    c = call @chk(neq, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !neq
"
     ^ "    v = call @sa_std_multipart_part_name(h39, 1, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 4)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    v = call @sa_std_multipart_free(h0)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_free(h0)
"
     ^ "    c = call @chk(v, 2)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_count(h0)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_part_name(h0, 0, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 3)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    !h0
"
     ^ "    !h39
"
     ^ "    i = 1 as i64
"
     ^ "L_FLOOP:
"
     ^ "    done_i = eq i, 40
"
     ^ "    br done_i -> L_FDONE, L_FBODY
"
     ^ "L_FBODY:
"
     ^ "    !done_i
"
     ^ "    off = mul i, 8
"
     ^ "    ap = ptr_add arr, off
"
     ^ "    hh = load ap+0 as i64
"
     ^ "    v = call @sa_std_multipart_free(hh)
"
     ^ "    !v
"
     ^ "    !hh
"
     ^ "    !ap
"
     ^ "    !off
"
     ^ "    i = add i, 1
"
     ^ "    jmp L_FLOOP
"
     ^ "L_FDONE:
"
     ^ "    !done_i
"
     ^ "    !i
"
     ^ "    !arr
"
     ^ "    v = call @sa_std_multipart_free(h)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_count(h)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    !h
"
     ^ "    v = call @sa_std_multipart_builder_new(&slot)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    b = load slot+0 as i64
"
     ^ "    v = call @sa_std_multipart_builder_add_field(b, &F1, 6, &V1, 6)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_builder_add_file(b, &F2, 6, &FN, 5, &FCT, 24, &FD, 3)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_builder_boundary(b, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    gt21 = gt iv, 21
"
     ^ "    c = call @chk(gt21, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !gt21
"
     ^ "    !iv
"
     ^ "    c = call @chkb(&buf, 0, 45)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    c = call @chkb(&buf, 4, 115)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    ctbuf = alloc 128
"
     ^ "    v = call @sa_std_multipart_builder_content_type(b, &ctbuf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    ctl = load olen+0 as i64
"
     ^ "    c = call @chkb(&ctbuf, 0, 109)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    v = call @sa_std_multipart_builder_finish(b, &bslot)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    bufh = load bslot+0 as i64
"
     ^ "    bl = call @sa_std_multipart_buffer_len(bufh)
"
     ^ "    gt100 = gt bl, 100
"
     ^ "    c = call @chk(gt100, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !gt100
"
     ^ "    bd = call @sa_std_multipart_buffer_data(bufh)
"
     ^ "    c = call @chkb(&bd, 0, 45)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    c = call @chkb(&bd, 1, 45)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    v = call @sa_std_multipart_builder_add_field(b, &F1, 6, &V1, 6)
"
     ^ "    c = call @chk(v, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_builder_finish(b, &bslot)
"
     ^ "    c = call @chk(v, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    body2 = alloc 1024
"
     ^ "    i = 0 as i64
"
     ^ "L_CLOOP:
"
     ^ "    done_i = eq i, bl
"
     ^ "    br done_i -> L_CDONE, L_CBODY
"
     ^ "L_CBODY:
"
     ^ "    !done_i
"
     ^ "    sp = ptr_add bd, i
"
     ^ "    byte = load sp+0 as u8
"
     ^ "    dp = ptr_add body2, i
"
     ^ "    store dp+0, byte as u8
"
     ^ "    !sp
"
     ^ "    !dp
"
     ^ "    !byte
"
     ^ "    i = add i, 1
"
     ^ "    jmp L_CLOOP
"
     ^ "L_CDONE:
"
     ^ "    !done_i
"
     ^ "    !i
"
     ^ "    v = call @sa_std_multipart_parse(&body2, bl, &ctbuf, ctl, &slot)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    !bd
"
     ^ "    !bl
"
     ^ "    !ctl
"
     ^ "    !ctbuf
"
     ^ "    !body2
"
     ^ "    h = load slot+0 as i64
"
     ^ "    v = call @sa_std_multipart_count(h)
"
     ^ "    c = call @chk(v, 2)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_part_name(h, 0, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 6)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    c = call @chkb(&buf, 0, 102)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    v = call @sa_std_multipart_part_body(h, 0, &bslot, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 6)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    bp = load bslot+0 as ptr
"
     ^ "    c = call @chkb(&bp, 0, 118)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !bp
"
     ^ "    v = call @sa_std_multipart_part_filename(h, 1, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 5)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    v = call @sa_std_multipart_part_content_type(h, 1, &buf, 128, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 24)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    c = call @chkb(&buf, 23, 109)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    v = call @sa_std_multipart_part_body(h, 1, &bslot, &olen)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    iv = load olen+0 as i64
"
     ^ "    c = call @chk(iv, 3)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !iv
"
     ^ "    v = call @sa_std_multipart_free(h)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    !h
"
     ^ "    v = call @sa_std_multipart_buffer_free(bufh)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    !bufh
"
     ^ "    v = call @sa_std_multipart_buffer_free(0)
"
     ^ "    c = call @chk(v, 2)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_builder_free(b)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_builder_free(b)
"
     ^ "    c = call @chk(v, 2)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_builder_add_field(b, &F1, 6, &V1, 6)
"
     ^ "    c = call @chk(v, 2)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_parse(&BODY, 186, &BARE, 2, &slot)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    h = load slot+0 as i64
"
     ^ "    cc = call @sa_std_multipart_count(h)
"
     ^ "    c = call @chk(cc, 2)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !cc
"
     ^ "    v = call @sa_std_multipart_free(h)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    !h
"
     ^ "    v = call @sa_std_multipart_parse(&BODY, 186, &BARE2, 8, &slot)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    h = load slot+0 as i64
"
     ^ "    v = call @sa_std_multipart_free(h)
"
     ^ "    c = call @chk(v, 0)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    !h
"
     ^ "    v = call @sa_std_multipart_parse(&BODY, 0, &CT, 32, &slot)
"
     ^ "    c = call @chk(v, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_parse(&BODY, 3, &CT, 32, &slot)
"
     ^ "    c = call @chk(v, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    v = call @sa_std_multipart_parse(&BODY, 186, &QCT, 31, &slot)
"
     ^ "    c = call @chk(v, 1)
"
     ^ "    cnt = add cnt, c
"
     ^ "    !c
"
     ^ "    !v
"
     ^ "    !b
"
     ^ "    !slot
"
     ^ "    !olen
"
     ^ "    !buf
"
     ^ "    !bslot
"
     ^ "    ok = eq cnt, 90
"
     ^ "    !cnt
"
     ^ "    br ok -> L_Y, L_N
"
     ^ "L_Y:
"
     ^ "    !ok
"
     ^ "    call @sa_print_bytes(&OK_MSG, 3)
"
     ^ "    return 0
"
     ^ "L_N:
"
     ^ "    !ok
"
     ^ "    call @sa_print_bytes(&ERR_MSG, 4)
"
     ^ "    return 1
")

let tls_src =
  prog
    "@extern sa_std_tls_client_config_new(&out: ptr) -> i32\n\
@extern sa_std_tls_client_config_free(cfg: u64) -> i32\n\
@extern sa_std_tls_client_config_set_server_name(cfg: u64, &name: ptr, len: u64) -> i32\n\
@extern sa_std_tls_client_config_add_ca_file(cfg: u64, &path: ptr, len: u64) -> i32\n\
@extern sa_std_tls_client_config_add_ca_memory(cfg: u64, &pem: ptr, len: u64) -> i32\n\
@extern sa_std_tls_client_config_set_insecure_no_verification(cfg: u64, enabled: u32) -> i32\n\
@extern sa_std_tls_client_config_set_verify_self_signed(cfg: u64, enabled: u32) -> i32\n\
@extern sa_std_tls_client_supported(&out: ptr) -> i32\n\
@extern sa_std_tls_client_peer_cert_json(h: u64, &out: ptr) -> i32\n\
@extern sa_std_tls_shaped_supported(&out: ptr) -> i32\n\
@extern sa_std_tls_shaped_connect(&host: ptr, len: u64, port: u32, &prof: ptr, plen: u64, &out: ptr) -> i32\n\
@const NAME = utf8:\"example.invalid\"\n\
@const ABSPATH = utf8:\"/tmp/ca.pem\"\n\
@const RELPATH = utf8:\"ca.pem\"\n\
@const JUNK = utf8:\"not a pem\"\n\
@const PEM = utf8:\"-----BEGIN CERTIFICATE-----\\nMAYCAQACAQA=\\n-----END CERTIFICATE-----\\n\"\n\
@const HOST = utf8:\"example.invalid\"\n\
@const PROF = utf8:\"xx\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    slot = stack_alloc 24\n\
    v = call @sa_std_tls_client_config_new(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    cfg = load slot+0 as u64\n\
    v = call @sa_std_tls_client_config_set_server_name(cfg, &NAME, 15)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_config_add_ca_file(cfg, &ABSPATH, 11)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_config_add_ca_file(cfg, &RELPATH, 6)\n\
    c = call @chk(v, -22)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_config_add_ca_memory(cfg, &JUNK, 9)\n\
    c = call @chk(v, -22)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_config_add_ca_memory(cfg, &PEM, 67)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_config_set_insecure_no_verification(cfg, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_config_set_verify_self_signed(cfg, 1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_config_set_server_name(0, &NAME, 15)\n\
    c = call @chk(v, -22)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_supported(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as u32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_peer_cert_json(0, &slot)\n\
    c = call @chk(v, -22)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_peer_cert_json(7, &slot)\n\
    c = call @chk(v, -1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_shaped_supported(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_shaped_connect(&HOST, 15, 443, &PROF, 2, &slot)\n\
    c = call @chk(v, -22)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_tls_client_config_free(cfg)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    ok = eq cnt, 16\n\
    !cnt\n\
    !cfg\n\
    !slot\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\\n"

let peer_src =
  prog
    "@extern sa_b64dec(&in: ptr, len: u64, &out: ptr) -> u64\n\
@extern sa_b64dec_simd(&in: ptr, len: u64, &out: ptr) -> u64\n\
@extern sa_hexdec(&in: ptr, len: u64, &out: ptr) -> u64\n\
@extern sa_hexdec_simd(&in: ptr, len: u64, &out: ptr) -> u64\n\
@extern sa_mfind_u8(&hay: ptr, hlen: u64, &ndl: ptr, nlen: u64) -> u64\n\
@extern sa_mfind_u32(&data: ptr, cnt: u64, needle: u32) -> u64\n\
@extern sa_esc_html(&in: ptr, len: u64, &out: ptr) -> u64\n\
@const B64 = utf8:\"aGVsbG8=\"\n\
@const B64BAD = utf8:\"aGVs!G8=\"\n\
@const HEX = utf8:\"48656c6c6f\"\n\
@const HEXBAD = utf8:\"4865zz\"\n\
@const HAY = utf8:\"hello world\"\n\
@const NDL = utf8:\"wor\"\n\
@const NDL2 = utf8:\"xyz\"\n\
@const HTML = utf8:\"<a&b>\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
L_E:\n\
    q = ptr_add p, idx\n\
    v = load q+0 as u8\n\
    !q\n\
    !idx\n\
    !p\n\
    c = call @chk(v, want)\n\
    !v\n\
    !want\n\
    return c\n\
@main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    buf = stack_alloc 64\n\
    arr = stack_alloc 16\n\
    store arr+0, 10 as u32\n\
    store arr+4, 20 as u32\n\
    store arr+8, 30 as u32\n\
    v = call @sa_b64dec(&B64, 8, &buf)\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    c = call @chkb(&buf, 0, 104)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&buf, 4, 111)\n\
    cnt = add cnt, c\n\
    !c\n\
    v = call @sa_b64dec_simd(&B64BAD, 8, &buf)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_hexdec(&HEX, 10, &buf)\n\
    c = call @chk(v, 5)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    c = call @chkb(&buf, 0, 72)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&buf, 4, 111)\n\
    cnt = add cnt, c\n\
    !c\n\
    v = call @sa_hexdec_simd(&HEXBAD, 6, &buf)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_mfind_u8(&HAY, 11, &NDL, 3)\n\
    c = call @chk(v, 6)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_mfind_u8(&HAY, 11, &NDL2, 3)\n\
    c = call @chk(v, 11)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_mfind_u32(&arr, 3, 20)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_mfind_u32(&arr, 3, 99)\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_esc_html(&HTML, 5, &buf)\n\
    c = call @chk(v, 15)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    c = call @chkb(&buf, 0, 38)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&buf, 1, 108)\n\
    cnt = add cnt, c\n\
    !c\n\
    c = call @chkb(&buf, 11, 38)\n\
    cnt = add cnt, c\n\
    !c\n\
    ok = eq cnt, 16\n\
    !cnt\n\
    !buf\n\
    !arr\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n"

let probe_src =
  prog
    "@extern sa_std_quic_supported(&out: ptr) -> i32\n\
@extern sa_std_http2_supported(&out: ptr) -> i32\n\
@extern sa_std_quic_capabilities_json(&out: ptr) -> i32\n\
@extern sa_std_quic_buffer_data(h: u64) -> ptr\n\
@extern sa_std_quic_buffer_len(h: u64) -> u64\n\
@extern sa_std_quic_buffer_free(h: u64) -> i32\n\
@extern sa_std_ws_client_status_json(&out: ptr) -> i32\n\
@extern sa_std_ws_client_buffer_len(h: u64) -> u64\n\
@extern sa_std_ws_client_buffer_free(h: u64) -> i32\n\
@extern sa_std_http2_nghttp2_version_json(&out: ptr) -> i32\n\
@extern sa_std_dtls_supported(&out: ptr) -> i32\n\
@extern sa_std_tls_server_status_json(&out: ptr) -> i32\n\
@extern sa_std_tls_server_buffer_free(h: u64) -> i32\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    slot = stack_alloc 8\n\
    v = call @sa_std_quic_supported(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as u32\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_http2_supported(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\    v = load slot+0 as u32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\

    v = call @sa_std_dtls_supported(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_quic_capabilities_json(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h = load slot+0 as u64\n\
    v = call @sa_std_quic_buffer_len(h)\n\
    c = call @chk(v, 248)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    p = call @sa_std_quic_buffer_data(h)\n\
    b = load p+0 as u8\n\
    !p\n\
    v = b\n\
    c = call @chk(v, 123)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_quic_buffer_free(h)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !h\n\
    v = call @sa_std_quic_buffer_free(0)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_ws_client_status_json(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h = load slot+0 as u64\n\
    v = call @sa_std_ws_client_buffer_len(h)\n\
    c = call @chk(v, 79)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_std_ws_client_buffer_free(h)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !h\n\
    v = call @sa_std_tls_server_status_json(&slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h = load slot+0 as u64\n\
    v = call @sa_std_tls_server_buffer_free(h)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !h\n\
    v = call @sa_std_http2_nghttp2_version_json(&slot)\n\
    c = call @chk(v, -22)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    ok = eq cnt, 16\n\
    !cnt\n\
    !slot\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n"

let sysfile_src =
  prog
    "@extern sa_std_fs_open_read(&path: ptr, path_len: u64, &out_handle: ptr) -> i32!\n\
@extern sa_std_read(handle: ptr, &out: ptr, out_cap: u64, &out_read: ptr) -> i32!\n\
@extern sa_fs_file_close(^file: ptr) -> i32!\n\
@const PATH = utf8:\"bear_sysfile_test.txt\"\n\
@const PAYLOAD = utf8:\"saasm\"\n\
@main() -> i32!:\n\
L_E:\n\
    written = call @sys_write_file(*PATH, 21, *PAYLOAD, 5)\n\
    w_ok = eq written, 5\n\
    !written\n\
    len_slot = stack_alloc 8\n\
    buf = call @sys_read_file(*PATH, 21, *len_slot)\n\
    read_len = load len_slot+0 as u64\n\
    len_ok = eq read_len, 5\n\
    b0 = load buf+0 as u8\n\
    b4 = load buf+4 as u8\n\
    m_ok = eq b0, 115\n\
    n_ok = eq b4, 109\n\
    !read_len\n\
    !b0\n\
    !b4\n\
    open_slot = stack_alloc 8\n\
    open_res = call @sa_std_fs_open_read(&PATH, 21, &open_slot)\n\
    open_status = ? open_res\n\
    !open_res\n\
    !open_status\n\
    file = load open_slot+0 as ptr\n\
    read_buf = stack_alloc 6\n\
    count_slot = stack_alloc 8\n\
    read_res = call @sa_std_read(file, &read_buf, 6, &count_slot)\n\
    read_status = ? read_res\n\
    !read_res\n\
    !read_status\n\
    close_res = call @sa_fs_file_close(^file)\n\
    close_status = ? close_res\n\
    !close_res\n\
    !close_status\n\
    count = load count_slot+0 as u64\n\
    c_ok = eq count, 5\n\
    c0 = load read_buf+0 as u8\n\
    d_ok = eq c0, 115\n\
    !count\n\
    !c0\n\
    ok_a = and w_ok, len_ok\n\
    ok_b = and m_ok, n_ok\n\
    ok_c = and c_ok, d_ok\n\
    ok_d = and ok_a, ok_b\n\
    ok = and ok_d, ok_c\n\
    !w_ok\n\
    !len_ok\n\
    !m_ok\n\
    !n_ok\n\
    !c_ok\n\
    !d_ok\n\
    !ok_a\n\
    !ok_b\n\
    !ok_c\n\
    !ok_d\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n"

let small_src =
  prog
    "@extern sa_bcrypt_hash(&pw: ptr, pw_len: u64, cost: u32, &out: ptr, cap: u64, &out_len: ptr) -> i32\n\
@extern sa_bcrypt_verify(&pw: ptr, pw_len: u64, &hash: ptr, hash_len: u64, &out_match: ptr) -> i32\n\
@extern sa_keyring_available() -> u32\n\
@extern sa_keyring_set(&col: ptr, col_len: u64, &key: ptr, key_len: u64, &secret: ptr, secret_len: u64) -> i32\n\
@extern sa_keyring_get(&key: ptr, key_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n\
@extern sa_keyring_remove(&key: ptr, key_len: u64) -> i32\n\
@extern sa_fs_dir_entries_bulk(entries: u64, &dst: ptr, cap: u64) -> u64\n\
@const PW = utf8:\"secret\"\n\
@const KEY = utf8:\"k1\"\n\
@const COL = utf8:\"session\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    buf = stack_alloc 128\n\
    slot = stack_alloc 8\n\
    v = call @sa_keyring_available()\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_bcrypt_hash(&PW, 6, 4, &buf, 128, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as u64\n\
    c = call @chk(v, 60)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_bcrypt_hash(&PW, 6, 3, &buf, 128, &slot)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_bcrypt_verify(&PW, 6, &PW, 6, &slot)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_keyring_set(&COL, 7, &KEY, 2, &PW, 6)\n\
    c = call @chk(v, 8)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_keyring_get(&KEY, 2, &buf, 128, &slot)\n\
    c = call @chk(v, 8)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_keyring_remove(&KEY, 2)\n\
    c = call @chk(v, 8)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_keyring_remove(&KEY, 0)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_fs_dir_entries_bulk(0, &buf, 4)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_fs_dir_entries_bulk(7, &buf, 0)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    ok = eq cnt, 11\n\
    !cnt\n\
    !buf\n\
    !slot\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n"

let overlay_src =
  prog
    "@ffi_wrapper main() -> i32:\n\
L_ENTRY:\n\
    p = alloc 16\n\
    store p+0, 3.75 as f32\n\
    v = load p+0 as i32\n\
    ok = eq v, 1081081856\n\
    !v\n\
    f = load p+0 as f32\n\
    fbits_ok = eq f, 3.75\n\
    !f\n\
    ok2 = and ok, fbits_ok\n\
    !ok\n\
    !fbits_ok\n\
    !p\n\
    br ok2 -> L_OK, L_ERR\n\
L_OK:\n\
    !ok2\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_ERR:\n\
    !ok2\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n\
"

let pty_src =
  prog
    "@extern sa_pty_spawn(&file: ptr, file_len: u64, &argv: ptr, argv_len: u64, cols: u16, rows: u16, &out_handle: ptr) -> i32\n\
@extern sa_pty_read(handle: u64, &buf: ptr, cap: u64, &out_read: ptr) -> i32\n\
@extern sa_pty_write(handle: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32\n\
@extern sa_pty_poll(handle: u64, timeout_ms: i32, &out_events: ptr) -> i32\n\
@extern sa_pty_resize(handle: u64, cols: u16, rows: u16) -> i32\n\
@extern sa_pty_winsize(handle: u64, &out_cols: ptr, &out_rows: ptr) -> i32\n\
@extern sa_pty_pid(handle: u64, &out_pid: ptr) -> i32\n\
@extern sa_pty_kill(handle: u64, sig: u32) -> i32\n\
@extern sa_pty_try_wait(handle: u64, &out_done: ptr, &out_status: ptr) -> i32\n\
@extern sa_pty_close(^handle: u64) -> i32\n\
@const ECHO = utf8:\"/bin/echo\"\n\
@const HELLO = utf8:\"pty-hello\"\n\
@const CAT = utf8:\"/bin/cat\"\n\
@const MISSING = utf8:\"/nonexistent/definitely-missing\"\n\
@const INPUT = utf8:\"hello\\n\"\n\
@const HELL5 = utf8:\"hello\"\n\
@const ECHOB = utf8:\"echo\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@contains(&buf: ptr, len: i64, &ndl: ptr, nlen: i64) -> i64:\n\
L_E:\n\
    pos = 0 as i64\n\
    jmp L_H\n\
L_H:\n\
    end = add pos, nlen\n\
    over = ugt end, len\n\
    br over -> L_NO, L_TRY\n\
L_TRY:\n\
    !over\n\
    !end\n\
    k = 0 as i64\n\
    matched = 1 as i64\n\
    jmp L_KH\n\
L_KH:\n\
    kdone = uge k, nlen\n\
    br kdone -> L_KD, L_KB\n\
L_KB:\n\
    !kdone\n\
    idx = add pos, k\n\
    q = ptr_add buf, idx\n\
    b1 = load q+0 as u8\n\
    !q\n\
    !idx\n\
    q2 = ptr_add ndl, k\n\
    b2 = load q2+0 as u8\n\
    !q2\n\
    same = eq b1, b2\n\
    !b1\n\
    !b2\n\
    br same -> L_KS, L_KF\n\
L_KS:\n\
    !same\n\
    k = add k, 1\n\
    jmp L_KH\n\
L_KF:\n\
    !same\n\
    matched = 0 as i64\n\
    jmp L_KD2\n\
L_KD:\n\
    !kdone\n\
    jmp L_KD2\n\
L_KD2:\n\
    !k\n\
    ok = eq matched, 1\n\
    !matched\n\
    br ok -> L_YES, L_NEXT\n\
L_NEXT:\n\
    !ok\n\
    pos = add pos, 1\n\
    jmp L_H\n\
L_YES:\n\
    !ok\n\
    !pos\n\
    !buf\n\
    !len\n\
    !ndl\n\
    !nlen\n\
    return 1\n\
L_NO:\n\
    !over\n\
    !end\n\
    !pos\n\
    !buf\n\
    !len\n\
    !ndl\n\
    !nlen\n\
    return 0\n\
@read_until(handle: u64, &buf: ptr, cap: i64, &ndl: ptr, nlen: i64) -> i64:\n\
L_E:\n\
    slot = alloc 16\n\
    ev = alloc 8\n\
    total = 0 as i64\n\
    rounds = 0 as i64\n\
    jmp L_H\n\
L_H:\n\
    rdone = uge rounds, 200\n\
    br rdone -> L_FIN, L_CHK\n\
L_CHK:\n\
    !rdone\n\
    found = call @contains(&buf, total, &ndl, nlen)\n\
    isf = eq found, 1\n\
    !found\n\
    br isf -> L_YES, L_POLL\n\
L_POLL:\n\
    !isf\n\
    st = call @sa_pty_poll(handle, 100, &ev)\n\
    !st\n\
    evv = load ev+0 as u32\n\
    has = ne evv, 0\n\
    !evv\n\
    br has -> L_READ, L_NEXT\n\
L_READ:\n\
    !has\n\
    q = ptr_add buf, total\n\
    room = sub cap, total\n\
    st = call @sa_pty_read(handle, &q, room, &slot)\n\
    !st\n\
    !q\n\
    !room\n\
    n = load slot+0 as i64\n\
    total = add total, n\n\
    is0 = eq n, 0\n\
    !n\n\
    br is0 -> L_FIN2, L_NEXT\n\
L_NEXT:\n\
    rounds = add rounds, 1\n\
    jmp L_H\n\
L_FIN:\n\
    !rdone\n\
    jmp L_FIN2\n\
L_FIN2:\n\
    found = call @contains(&buf, total, &ndl, nlen)\n\
    !slot\n\
    !ev\n\
    !total\n\
    !rounds\n\
    !handle\n\
    !buf\n\
    !cap\n\
    !ndl\n\
    !nlen\n\
    return found\n\
L_YES:\n\
    !isf\n\
    !slot\n\
    !ev\n\
    !total\n\
    !rounds\n\
    !handle\n\
    !buf\n\
    !cap\n\
    !ndl\n\
    !nlen\n\
    return 1\n\
@wait_done(handle: u64) -> i64:\n\
L_E:\n\
    slot = alloc 16\n\
    slot2 = alloc 16\n\
    ev = alloc 8\n\
    rounds = 0 as i64\n\
    jmp L_H\n\
L_H:\n\
    rdone = uge rounds, 600\n\
    br rdone -> L_TO, L_TRY\n\
L_TRY:\n\
    !rdone\n\
    st = call @sa_pty_try_wait(handle, &slot, &slot2)\n\
    !st\n\
    done = load slot+0 as u32\n\
    isd = eq done, 1\n\
    !done\n\
    br isd -> L_DONE, L_POLL\n\
L_POLL:\n\
    !isd\n\
    st = call @sa_pty_poll(handle, 50, &ev)\n\
    !st\n\
    rounds = add rounds, 1\n\
    jmp L_H\n\
L_DONE:\n\
    !isd\n\
    status = load slot2+0 as i32\n\
    !slot\n\
    !slot2\n\
    !ev\n\
    !rounds\n\
    !handle\n\
    return status\n\
L_TO:\n\
    !rdone\n\
    !slot\n\
    !slot2\n\
    !ev\n\
    !rounds\n\
    !handle\n\
    return -1\n\
@ffi_wrapper main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    slot = alloc 16\n\
    slot2 = alloc 16\n\
    argv = alloc 32\n\
    buf = alloc 512\n\
    v = call @sa_pty_read(999999, &buf, 16, &slot)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_write(999999, &INPUT, 6, &slot)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_poll(999999, 0, &slot)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_resize(999999, 80, 24)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_winsize(999999, &slot, &slot2)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_pid(999999, &slot)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_kill(999999, 9)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_try_wait(999999, &slot, &slot2)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    bad = 999999 as u64\n\
    v = call @sa_pty_close(^bad)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    store argv+0, &ECHO as ptr\n\
    store argv+8, 9 as u64\n\
    store argv+16, &HELLO as ptr\n\
    store argv+24, 9 as u64\n\
    store slot+0, 777 as u64\n\
    v = call @sa_pty_spawn(&ECHO, 9, &argv, 0, 80, 24, &slot)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_spawn(&ECHO, 0, &argv, 2, 80, 24, &slot)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_spawn(&ECHO, 9, &argv, 2, 80, 24, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h1 = load slot+0 as u64\n\
    v = add h1, 0\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @read_until(h1, &buf, 512, &HELLO, 9)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @wait_done(h1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_poll(h1, 100, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    evv = load slot+0 as u32\n\
    hup = and evv, 2\n\
    !evv\n\
    v = hup\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h1b = add h1, 0\n\
    v = call @sa_pty_close(^h1)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_close(^h1b)\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    store argv+0, &CAT as ptr\n\
    store argv+8, 8 as u64\n\
    v = call @sa_pty_spawn(&CAT, 8, &argv, 1, 111, 33, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h2 = load slot+0 as u64\n\
    v = add h2, 0\n\
    c = call @chk(v, 2)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_winsize(h2, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as u16\n\
    c = call @chk(v, 111)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as u16\n\
    c = call @chk(v, 33)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_resize(h2, 90, 40)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_winsize(h2, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as u16\n\
    c = call @chk(v, 90)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot2+0 as u16\n\
    c = call @chk(v, 40)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_pid(h2, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    pidv = load slot+0 as i32\n\
    pos = sgt pidv, 0\n\
    !pidv\n\
    v = pos\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_try_wait(h2, &slot, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as u32\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_write(h2, &INPUT, 6, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = load slot+0 as i64\n\
    c = call @chk(v, 6)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @read_until(h2, &buf, 512, &HELL5, 5)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_kill(h2, 9)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @wait_done(h2)\n\
    c = call @chk(v, 137)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_close(^h2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    store argv+0, &MISSING as ptr\n\
    store argv+8, 31 as u64\n\
    v = call @sa_pty_spawn(&MISSING, 31, &argv, 1, 80, 24, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h3 = load slot+0 as u64\n\
    v = add h3, 0\n\
    c = call @chk(v, 3)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @wait_done(h3)\n\
    c = call @chk(v, 127)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_close(^h3)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    store argv+0, &ECHOB as ptr\n\
    store argv+8, 4 as u64\n\
    store argv+16, &HELLO as ptr\n\
    store argv+24, 9 as u64\n\
    v = call @sa_pty_spawn(&ECHOB, 4, &argv, 2, 80, 24, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h4 = load slot+0 as u64\n\
    v = add h4, 0\n\
    c = call @chk(v, 4)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @read_until(h4, &buf, 512, &HELLO, 9)\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @wait_done(h4)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    v = call @sa_pty_close(^h4)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !slot\n\
    !slot2\n\
    !argv\n\
    !buf\n\
    ok = eq cnt, 48\n\
    !cnt\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n\
"

(* url/ip/time P0: set_field minute keeps seconds; v6 scope inside brackets *)
let iptime_src =
  prog
    ("@extern sa_time_set_field(ms: i64, field: u64, value: i64) -> i64\n"
     ^ "@extern sa_net_socket_addr_v6_parse_ascii(&text: ptr, text_len: u64, &out: ptr) -> i32\n"
     ^ "@extern sa_net_socket_addr_v6_format_ascii(&addr: ptr, &out: ptr, cap: u64, &out_len: ptr) -> i32\n"
     ^ "@const ADDR = utf8:\"[fe80::1%5]:80\"\n"
     ^ "@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n"
     ^ "@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_E:\n    q = ptr_add p, idx\n    v = load q+0 as u8\n    !q\n    !idx\n    !p\n    c = call @chk(v, want)\n    !v\n    !want\n    return c\n"
     ^ "@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    addr = alloc 32\n    buf = alloc 64\n    olen = alloc 8\n"
     ^ "    r = call @sa_time_set_field(45296789, 4, 0)\n    c = call @chk(r, 43256789)\n    cnt = add cnt, c\n    !c\n    !r\n"
     ^ "    v = call @sa_net_socket_addr_v6_parse_ascii(&ADDR, 14, &addr)\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    !v\n"
     ^ "    v = call @sa_net_socket_addr_v6_format_ascii(&addr, &buf, 64, &olen)\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    !v\n"
     ^ "    iv = load olen+0 as i64\n    c = call @chk(iv, 14)\n    cnt = add cnt, c\n    !c\n    !iv\n"
     ^ "    c = call @chkb(&buf, 8, 37)\n    cnt = add cnt, c\n    !c\n"
     ^ "    c = call @chkb(&buf, 9, 53)\n    cnt = add cnt, c\n    !c\n"
     ^ "    c = call @chkb(&buf, 10, 93)\n    cnt = add cnt, c\n    !c\n"
     ^ "    c = call @chkb(&buf, 11, 58)\n    cnt = add cnt, c\n    !c\n"
     ^ "    v = call @sa_net_socket_addr_v6_parse_ascii(&buf, 14, &addr)\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    !v\n"
     ^ "    !addr\n    !buf\n    !olen\n    ok = eq cnt, 9\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n")


let url_src =
  prog "@extern sa_std_url_parse(&url: ptr, url_len: u64, &scheme_out: ptr, scheme_cap: u64, &scheme_len: ptr, &host_out: ptr, host_cap: u64, &host_len: ptr, &path_out: ptr, path_cap: u64, &path_len: ptr, &out_port: ptr) -> i32\n@const U1 = utf8:\"https://user:pass@example.com:8443/p?q=1\"\n@const U2 = utf8:\"http://[::1]junk/x\"\n@const U3 = utf8:\"http://h:+80/\"\n@const U4 = utf8:\"http://h:8_0/\"\n@const U5 = utf8:\"http://h:99999999999999999999999/\"\n@const U6 = utf8:\"http://[::1]:/x\"\n@const U7 = utf8:\"wss://h\"\n@const U8 = utf8:\"http://h:9223372036854775888/\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    sb = alloc 64\n    hb = alloc 64\n    pb = alloc 64\n    sl = alloc 8\n    hl = alloc 8\n    pl = alloc 8\n    po = alloc 8\n    np = 0 as ptr\n    store sl+0, 777 as i64\n    store hl+0, 888 as i64\n    store pl+0, 999 as i64\n    store po+0, 555 as i64\n    r = call @sa_std_url_parse(&U1, 41, &sb, 64, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load sl+0 as i64\n    c = call @chk(iv, 5)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load hl+0 as i64\n    c = call @chk(iv, 11)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load pl+0 as i64\n    c = call @chk(iv, 6)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load po+0 as i64\n    c = call @chk(iv, 8443)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_url_parse(&U2, 17, &sb, 64, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load hl+0 as i64\n    c = call @chk(iv, 3)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load po+0 as i64\n    c = call @chk(iv, 80)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_url_parse(&U3, 12, &sb, 64, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load po+0 as i64\n    c = call @chk(iv, 80)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_url_parse(&U4, 12, &sb, 64, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load po+0 as i64\n    c = call @chk(iv, 80)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_url_parse(&U5, 33, &sb, 64, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_url_parse(&U6, 15, &sb, 64, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    store sl+0, 777 as i64\n    store hl+0, 888 as i64\n    store po+0, 555 as i64\n    r = call @sa_std_url_parse(&U1, 41, &sb, 2, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load sl+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load hl+0 as i64\n    c = call @chk(iv, 888)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load po+0 as i64\n    c = call @chk(iv, 555)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_url_parse(&U7, 7, &sb, 64, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load pl+0 as i64\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load po+0 as i64\n    c = call @chk(iv, 443)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_url_parse(&U1, 41, &np, 0, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load sl+0 as i64\n    c = call @chk(iv, 5)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_url_parse(&U1, 41, &sb, 64, &np, &hb, 64, &np, &pb, 64, &np, &np)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_url_parse(&U8, 29, &sb, 64, &sl, &hb, 64, &hl, &pb, 64, &pl, &po)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    big = 18446744073709551615 as u64\n    r = call @sa_std_url_parse(&U7, 7, &sb, big, &sl, &hb, big, &hl, &pb, big, &pl, &po)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    !big\n    !np\n    !sb\n    !hb\n    !pb\n    !sl\n    !hl\n    !pl\n    !po\n    ok = eq cnt, 25\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let timep1_src =
  prog "@extern sa_time_get_month(ms: i64) -> i64\n@extern sa_time_get_date(ms: i64) -> i64\n@extern sa_time_get_full_year(ms: i64) -> i64\n@extern sa_time_parse_iso(&text: ptr, text_len: u64, &out_ms: ptr) -> i32\n@extern sa_time_iso_from_unix_ms(ms: i64) -> u64\n@extern sa_time_buffer_data(handle: u64) -> ptr\n@extern sa_time_buffer_len(handle: u64) -> u64\n@const D1 = utf8:\"2020-01-01Z\"\n@const D2 = utf8:\"2020-01-01+05:00\"\n@const D3 = utf8:\"2020-01-01-05:00\"\n@const D4 = utf8:\"2020-01-01T00:00:00+24:00\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    out = alloc 8\n    v = call @sa_time_get_month(4107542400000)\n    c = call @chk(v, 2)\n    cnt = add cnt, c\n    !c\n    !v\n    v = call @sa_time_get_date(4107542400000)\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    !v\n    v = call @sa_time_get_full_year(4107542400000)\n    c = call @chk(v, 2100)\n    cnt = add cnt, c\n    !c\n    !v\n    v = call @sa_time_get_month(-8515238400000)\n    c = call @chk(v, 2)\n    cnt = add cnt, c\n    !c\n    !v\n    v = call @sa_time_get_date(-8515238400000)\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    !v\n    r = call @sa_time_parse_iso(&D1, 11, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load out+0 as i64\n    c = call @chk(iv, 1577836800000)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_time_parse_iso(&D2, 16, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load out+0 as i64\n    c = call @chk(iv, 1577818800000)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_time_parse_iso(&D3, 16, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load out+0 as i64\n    c = call @chk(iv, 1577854800000)\n    cnt = add cnt, c\n    !c\n    !iv\n    store out+0, 777 as i64\n    r = call @sa_time_parse_iso(&D4, 25, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load out+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    h = call @sa_time_iso_from_unix_ms(4107542400000)\n    ln = call @sa_time_buffer_len(h)\n    c = call @chk(ln, 24)\n    cnt = add cnt, c\n    !c\n    !ln\n    dp = call @sa_time_buffer_data(h)\n    q = ptr_add dp, 5\n    bv = load q+0 as u8\n    c = call @chk(bv, 48)\n    cnt = add cnt, c\n    !c\n    !bv\n    !q\n    q = ptr_add dp, 6\n    bv = load q+0 as u8\n    c = call @chk(bv, 51)\n    cnt = add cnt, c\n    !c\n    !bv\n    !q\n    !dp\n    !h\n    !out\n    ok = eq cnt, 16\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let ipp1_src =
  prog "@extern sa_net_ipv4_parse_ascii(&text: ptr, text_len: u64, &out: ptr) -> i32\n@extern sa_net_ipv6_parse_ascii(&text: ptr, text_len: u64, &out: ptr) -> i32\n@extern sa_net_ipv6_format_ascii(&addr: ptr, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_net_socket_addr_v4_parse_ascii(&text: ptr, text_len: u64, &out: ptr) -> i32\n@extern sa_net_socket_addr_v6_parse_ascii(&text: ptr, text_len: u64, &out: ptr) -> i32\n@const A1 = utf8:\"01.2.3.4\"\n@const A2 = utf8:\"0000000001.2.3.4\"\n@const A3 = utf8:\"99999999999999999999.1.1.1\"\n@const A4 = utf8:\"1.2.3.256\"\n@const A5 = utf8:\"1.2.3.4:000080\"\n@const A6 = utf8:\"[::1]:000080\"\n@const A7 = utf8:\"1.2.3.4::\"\n@const A8 = utf8:\"1.2.3.4::5\"\n@const A9 = utf8:\"::ffff:1.2.3.4\"\n@const A10 = utf8:\"::ffff:c000:201\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    out = alloc 64\n    buf = alloc 64\n    olen = alloc 8\n    r = call @sa_net_ipv4_parse_ascii(&A1, 8, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    bv = load out+0 as u8\n    c = call @chk(bv, 1)\n    cnt = add cnt, c\n    !c\n    !bv\n    r = call @sa_net_ipv4_parse_ascii(&A2, 16, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_ipv4_parse_ascii(&A3, 26, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_ipv4_parse_ascii(&A4, 9, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_socket_addr_v4_parse_ascii(&A5, 14, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    bv = load out+4 as u8\n    c = call @chk(bv, 80)\n    cnt = add cnt, c\n    !c\n    !bv\n    r = call @sa_net_socket_addr_v6_parse_ascii(&A6, 12, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    bv = load out+16 as u8\n    c = call @chk(bv, 80)\n    cnt = add cnt, c\n    !c\n    !bv\n    r = call @sa_net_ipv6_parse_ascii(&A7, 9, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_ipv6_parse_ascii(&A8, 10, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_ipv6_parse_ascii(&A9, 14, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_ipv6_format_ascii(&out, &buf, 64, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 15)\n    cnt = add cnt, c\n    !c\n    !iv\n    bv = load buf+7 as u8\n    c = call @chk(bv, 49)\n    cnt = add cnt, c\n    !c\n    !bv\n    bv = load buf+11 as u8\n    c = call @chk(bv, 51)\n    cnt = add cnt, c\n    !c\n    !bv\n    r = call @sa_net_ipv6_parse_ascii(&A10, 15, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    !out\n    !buf\n    !olen\n    ok = eq cnt, 16\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let scope_src =
  prog "@extern sa_net_ipv6_parse_ascii(&text: ptr, text_len: u64, &out: ptr) -> i32\n@extern sa_net_socket_addr_v6_parse_ascii(&text: ptr, text_len: u64, &out: ptr) -> i32\n@extern sa_std_net_to_socket_addr_first(&host: ptr, host_len: u64, port: u32, &out_handle: ptr) -> i32\n@extern sa_net_addr_host(addr: u64) -> &ptr\n@extern sa_net_addr_host_len(addr: u64) -> u64\n@extern sa_net_addr_scope_id(addr: u64) -> u64\n@extern sa_std_net_addr_format(addr: u64, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@const S1 = utf8:\"[fe80::1%lo]:80\"\n@const S2 = utf8:\"[fe80::1%5]:80\"\n@const S3 = utf8:\"[fe80::1%]:80\"\n@const S4 = utf8:\"[fe80::1%5junk]:80\"\n@const S5 = utf8:\"[fe80::1%-1]:80\"\n@const S6 = utf8:\"[fe80::1%4294967296]:80\"\n@const S7 = utf8:\"fe80::1%lo\"\n@const S8 = utf8:\"fe80::1%bogus_iface_xyz\"\n@const H1 = utf8:\"fe80::1%lo\"\n@const H2 = utf8:\"::1\"\n@const H3 = utf8:\"::ffff:127.0.0.1\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_E:\n    q = ptr_add p, idx\n    v = load q+0 as u8\n    !q\n    !idx\n    !p\n    c = call @chk(v, want)\n    !v\n    !want\n    return c\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    out = alloc 64\n    buf = alloc 128\n    olen = alloc 8\n    ah = alloc 8\n    r = call @sa_net_socket_addr_v6_parse_ascii(&S1, 15, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    bv = load out+24 as u8\n    c = call @chk(bv, 1)\n    cnt = add cnt, c\n    !c\n    !bv\n    r = call @sa_net_socket_addr_v6_parse_ascii(&S2, 14, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    bv = load out+24 as u8\n    c = call @chk(bv, 5)\n    cnt = add cnt, c\n    !c\n    !bv\n    r = call @sa_net_socket_addr_v6_parse_ascii(&S3, 13, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_socket_addr_v6_parse_ascii(&S4, 18, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_socket_addr_v6_parse_ascii(&S5, 15, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_socket_addr_v6_parse_ascii(&S6, 23, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_ipv6_parse_ascii(&S7, 10, &out)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_ipv6_parse_ascii(&S8, 23, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_net_to_socket_addr_first(&H1, 10, 80, &ah)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    hv = load ah+0 as i64\n    sc = call @sa_net_addr_scope_id(hv)\n    c = call @chk(sc, 1)\n    cnt = add cnt, c\n    !c\n    !sc\n    hl = call @sa_net_addr_host_len(hv)\n    c = call @chk(hl, 20)\n    cnt = add cnt, c\n    !c\n    !hl\n    hp = call @sa_net_addr_host(hv)\n    c = call @chkb(&hp, 0, 102)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&hp, 18, 37)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&hp, 19, 49)\n    cnt = add cnt, c\n    !c\n    !hp\n    r = call @sa_std_net_addr_format(hv, &buf, 128, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 25)\n    cnt = add cnt, c\n    !c\n    !iv\n    !hv\n    r = call @sa_std_net_to_socket_addr_first(&H2, 3, 80, &ah)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    hv = load ah+0 as i64\n    hl = call @sa_net_addr_host_len(hv)\n    c = call @chk(hl, 15)\n    cnt = add cnt, c\n    !c\n    !hl\n    !hv\n    r = call @sa_std_net_to_socket_addr_first(&H3, 16, 80, &ah)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    hv = load ah+0 as i64\n    hl = call @sa_net_addr_host_len(hv)\n    c = call @chk(hl, 21)\n    cnt = add cnt, c\n    !c\n    !hl\n    hp = call @sa_net_addr_host(hv)\n    c = call @chkb(&hp, 14, 58)\n    cnt = add cnt, c\n    !c\n    !hp\n    !hv\n    !out\n    !buf\n    !olen\n    !ah\n    ok = eq cnt, 23\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let null_src =
  prog "@extern sa_net_ipv4_parse_ascii(&text: ptr, text_len: u64, &out_addr: ptr) -> i32\n@extern sa_net_socket_addr_v6_parse_ascii(&text: ptr, text_len: u64, &out_socket_addr: ptr) -> i32\n@extern sa_net_ipv4_format_ascii(&addr: ptr, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@extern sa_std_net_addr_format(addr: u64, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@extern sa_time_parse_iso(&iso: ptr, len: u64, &out_ms: ptr) -> i32\n@extern sa_time_utc_now(&out: ptr) -> i32\n@extern sa_time_buffer_free(handle: u64) -> i32\n@const T1 = utf8:\"1.2.3.4\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    out = alloc 64\n    olen = alloc 8\n    np = 0 as ptr\n    r = call @sa_net_ipv4_parse_ascii(&T1, 7, &np)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    store out+0, 255 as u8\n    r = call @sa_net_ipv4_parse_ascii(&np, 3, &out)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    bv = load out+0 as u8\n    c = call @chk(bv, 0)\n    cnt = add cnt, c\n    !c\n    !bv\n    r = call @sa_net_socket_addr_v6_parse_ascii(&T1, 7, &np)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_ipv4_format_ascii(&out, &out, 64, &np)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    store olen+0, 99 as i64\n    r = call @sa_net_ipv4_format_ascii(&np, &out, 64, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_net_ipv4_format_ascii(&out, &np, 64, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_net_addr_format(0, &out, 64, &np)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_net_addr_format(0, &np, 5, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_net_addr_format(0, &np, 0, &olen)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_time_parse_iso(&T1, 7, &np)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    store olen+0, 99 as i64\n    r = call @sa_time_parse_iso(&np, 5, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_time_utc_now(&np)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_time_buffer_free(0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    !np\n    !out\n    !olen\n    ok = eq cnt, 16\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let bogus_src =
  prog "@extern sa_std_net_to_socket_addr_first(&host: ptr, host_len: u64, port: u32, &out_handle: ptr) -> i32\n@extern sa_net_addr_port(addr: u64) -> u32\n@extern sa_net_addr_host_len(addr: u64) -> u64\n@extern sa_net_addr_free(addr: u64) -> i32\n@extern sa_std_net_addr_format(addr: u64, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@extern sa_std_last_error() -> i32\n@extern sa_time_format_utc(ms: i64, fmt: u64) -> u64\n@extern sa_time_buffer_len(handle: u64) -> u64\n@extern sa_time_buffer_free(handle: u64) -> i32\n@extern sa_time_parse_iso(&iso: ptr, len: u64, &out_ms: ptr) -> i32\n@const H1 = utf8:\"127.0.0.1\"\n@const ISO1 = utf8:\"2020-01-01\"\n@const ISO2 = utf8:\"junk\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    buf = alloc 128\n    olen = alloc 8\n    ah = alloc 8\n    r = call @sa_net_addr_port(12345)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_last_error()\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_addr_host_len(99999)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_net_to_socket_addr_first(&H1, 9, 80, &ah)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    hv = load ah+0 as i64\n    r = call @sa_net_addr_port(hv)\n    c = call @chk(r, 80)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_last_error()\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_net_addr_format(hv, &buf, 128, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_last_error()\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_addr_free(hv)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_addr_free(hv)\n    !r\n    r = call @sa_std_last_error()\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_net_addr_port(hv)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    !hv\n    tb = call @sa_time_format_utc(0, 0)\n    r = call @sa_time_buffer_free(tb)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_time_buffer_free(tb)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_time_buffer_len(tb)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_last_error()\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    !tb\n    r = call @sa_time_parse_iso(&ISO2, 4, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_last_error()\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_time_parse_iso(&ISO1, 10, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_last_error()\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    !buf\n    !olen\n    !ah\n    ok = eq cnt, 19\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let timep2_src =
  prog "@extern sa_time_sleep_ms(ms: u64) -> i32\n@extern sa_time_sleep_ns(ns: u64) -> i32\n@extern sa_task_sleep_ms(ms: u64) -> i32\n@extern sa_std_last_error() -> i32\n@extern sa_time_format_utc(ms: i64, fmt: u64) -> u64\n@extern sa_time_iso_from_unix_ms(ms: i64) -> u64\n@extern sa_time_buffer_data(handle: u64) -> &ptr\n@extern sa_time_buffer_len(handle: u64) -> u64\n@extern sa_time_buffer_free(handle: u64) -> i32\n@extern sa_time_parse_iso(&iso: ptr, len: u64, &out_ms: ptr) -> i32\n@extern sa_time_utc_now(&out: ptr) -> i32\n@const NEG = utf8:\"-0001-01-01\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_E:\n    q = ptr_add p, idx\n    v = load q+0 as u8\n    !q\n    !idx\n    !p\n    c = call @chk(v, want)\n    !v\n    !want\n    return c\n@utc_loop(&buf: ptr, n: i64) -> i64:\nL_E:\n    z = eq n, 0\n    br z -> L_D, L_G\nL_D:\n    !z\n    !n\n    !buf\n    return 1\nL_G:\n    !z\n    r = call @sa_time_utc_now(&buf)\n    ms = load buf+0 as i64\n    ns = load buf+8 as i64\n    q = div ns, 1000000\n    ok1 = eq q, ms\n    !q\n    !ns\n    !r\n    n1 = sub n, 1\n    !n\n    c = call @utc_loop(&buf, n1)\n    !n1\n    !buf\n    br ok1 -> L_Y, L_N\nL_Y:\n    !ok1\n    return c\nL_N:\n    !ok1\n    !c\n    return 0\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    buf = alloc 64\n    olen = alloc 8\n    r = call @sa_time_sleep_ms(18446744073710)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_last_error()\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_task_sleep_ms(18446744073710)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_time_sleep_ms(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_time_sleep_ns(1000000)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    tb = call @sa_time_format_utc(-62198755200000, 1)\n    r = call @sa_time_buffer_len(tb)\n    c = call @chk(r, 15)\n    cnt = add cnt, c\n    !c\n    !r\n    dp = call @sa_time_buffer_data(tb)\n    c = call @chkb(&dp, 11, 48)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&dp, 12, 48)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&dp, 13, 45)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&dp, 14, 49)\n    cnt = add cnt, c\n    !c\n    !dp\n    r = call @sa_time_buffer_free(tb)\n    !r\n    !tb\n    tb = call @sa_time_iso_from_unix_ms(-62198755200000)\n    dp = call @sa_time_buffer_data(tb)\n    c = call @chkb(&dp, 0, 45)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&dp, 1, 48)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&dp, 3, 49)\n    cnt = add cnt, c\n    !c\n    !dp\n    r = call @sa_time_buffer_free(tb)\n    !r\n    !tb\n    store olen+0, 777 as i64\n    r = call @sa_time_parse_iso(&NEG, 11, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    c = call @utc_loop(&buf, 200)\n    cnt = add cnt, c\n    !c\n    !buf\n    !olen\n    ok = eq cnt, 16\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let trunc_src =
  prog "@extern sa_net_ipv4_format_ascii(&addr: ptr, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@extern sa_net_socket_addr_v6_format_ascii(&addr: ptr, &out: ptr, out_cap: u64, &out_len: ptr) -> i32\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_E:\n    q = ptr_add p, idx\n    v = load q+0 as u8\n    !q\n    !idx\n    !p\n    c = call @chk(v, want)\n    !v\n    !want\n    return c\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    addr = alloc 32\n    buf = alloc 64\n    olen = alloc 8\n    store addr+0, 127 as u8\n    store addr+1, 0 as u8\n    store addr+2, 0 as u8\n    store addr+3, 1 as u8\n    store buf+0, 88 as u8\n    store buf+1, 88 as u8\n    store buf+2, 88 as u8\n    store buf+3, 88 as u8\n    store olen+0, 99 as i64\n    r = call @sa_net_ipv4_format_ascii(&addr, &buf, 3, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    c = call @chkb(&buf, 0, 49)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 1, 50)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 2, 55)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 3, 88)\n    cnt = add cnt, c\n    !c\n    big = 0 as i64\n    big = sub big, 1\n    r = call @sa_net_ipv4_format_ascii(&addr, &buf, big, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    !big\n    iv = load olen+0 as i64\n    c = call @chk(iv, 9)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_net_socket_addr_v6_format_ascii(&addr, &buf, 4, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    c = call @chkb(&buf, 0, 91)\n    cnt = add cnt, c\n    !c\n    !addr\n    !buf\n    !olen\n    ok = eq cnt, 10\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let b64url_src =
  prog "@extern sa_base64url_encode(&data: ptr, data_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_base64url_decode(&data: ptr, data_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@const D1 = utf8:\"hello?\"\n@const E1 = utf8:\"aGVsbG8_\"\n@const E2 = utf8:\"aGVsbG8_====\"\n@const E3 = utf8:\"A===\"\n@const E4 = utf8:\"####\"\n@const E5 = utf8:\"aGVs####\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_E:\n    q = ptr_add p, idx\n    v = load q+0 as u8\n    !q\n    !idx\n    !p\n    c = call @chk(v, want)\n    !v\n    !want\n    return c\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    buf = alloc 64\n    olen = alloc 8\n    np = 0 as ptr\n    big = 18446744073709551615 as u64\n    r = call @sa_base64url_encode(&D1, 6, &buf, big, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 8)\n    cnt = add cnt, c\n    !c\n    !iv\n    c = call @chkb(&buf, 7, 95)\n    cnt = add cnt, c\n    !c\n    r = call @sa_base64url_encode(&D1, 6, &buf, 7, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 8)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_base64url_encode(&D1, 6, &np, 7, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_base64url_encode(&D1, 6, &np, 8, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_base64url_encode(&np, 0, &buf, 0, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    store olen+0, 777 as i64\n    r = call @sa_base64url_encode(&np, 1, &buf, 64, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 777)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_base64url_encode(&D1, 6, &buf, 64, &np)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_base64url_decode(&E1, 8, &buf, big, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 6)\n    cnt = add cnt, c\n    !c\n    !iv\n    c = call @chkb(&buf, 5, 63)\n    cnt = add cnt, c\n    !c\n    r = call @sa_base64url_decode(&E2, 12, &buf, 64, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 6)\n    cnt = add cnt, c\n    !c\n    !iv\n    store olen+0, 777 as i64\n    r = call @sa_base64url_decode(&E3, 4, &buf, 64, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 777)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_base64url_decode(&E4, 4, &buf, 2, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 3)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_base64url_decode(&E5, 8, &buf, 64, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 6)\n    cnt = add cnt, c\n    !c\n    !iv\n    c = call @chkb(&buf, 0, 104)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 2, 108)\n    cnt = add cnt, c\n    !c\n    r = call @sa_base64url_decode(&E1, 8, &np, 5, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_base64url_decode(&E1, 8, &np, 6, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_base64url_decode(&np, 0, &buf, 0, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_base64url_decode(&np, 0, &np, 0, &olen)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_base64url_decode(&E1, 8, &buf, 64, &np)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    !big\n    !np\n    !buf\n    !olen\n    ok = eq cnt, 31\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let h2pure_src =
  prog "@extern sa_std_http2_supported(&out: ptr) -> i32\n@extern sa_std_http2_status_json(&out: ptr) -> i32\n@extern sa_std_http2_constants_json(&out: ptr) -> i32\n@extern sa_std_http2_get_default_settings_json(&out: ptr) -> i32\n@extern sa_std_http2_sensitive_headers(&out: ptr) -> i32\n@extern sa_std_http2_nghttp2_version_json(&out: ptr) -> i32\n@extern sa_std_http2_get_packed_settings(&j: ptr, jlen: u64, &out: ptr) -> i32\n@extern sa_std_http2_get_unpacked_settings_json(&b: ptr, blen: u64, &out: ptr) -> i32\n@extern sa_std_http2_perform_server_handshake(&i: ptr, ilen: u64, &j: ptr, jlen: u64, &ob: ptr, &oj: ptr) -> i32\n@extern sa_std_http2_client_request(&u: ptr, ulen: u64, &m: ptr, mlen: u64, &b: ptr, blen: u64, &out: ptr) -> i32\n@extern sa_std_http2_client_request_with_settings(&u: ptr, ulen: u64, &m: ptr, mlen: u64, &b: ptr, blen: u64, &s: ptr, slen: u64, &out: ptr) -> i32\n@extern sa_std_http2_buffer_len(h: u64) -> u64\n@extern sa_std_http2_buffer_free(h: u64) -> i32\n@const EMPTYJSON = utf8:\"{}\"\n@const BADJSON = utf8:\"{bad\"\n@const BADURL = utf8:\"ftp://x/\"\n@const PREFACE = utf8:\"PRI * HTTP/2.0\\r\\n\\r\\nSM\\r\\n\\r\\n\"\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    slot = alloc 8\n    slot2 = alloc 8\n    buf = alloc 64\n    buf2 = alloc 64\n    np = 0 as ptr\n    i = 0 as i64\nL_COPY:\n    done_copy = eq i, 24\n    br done_copy -> L_FRAME, L_COPY1\nL_COPY1:\n    !done_copy\n    src = &PREFACE\n    sp = ptr_add src, i\n    b = load sp+0 as u8\n    dp = ptr_add buf2, i\n    store dp+0, b as u8\n    !src\n    !sp\n    !b\n    !dp\n    i = add i, 1\n    jmp L_COPY\nL_FRAME:\n    !done_copy\n    !i\n    store buf2+24, 0 as u8\n    store buf2+25, 0 as u8\n    store buf2+26, 6 as u8\n    store buf2+27, 4 as u8\n    store buf2+28, 0 as u8\n    store buf2+29, 0 as u8\n    store buf2+30, 0 as u8\n    store buf2+31, 0 as u8\n    store buf2+32, 0 as u8\n    store buf2+33, 0 as u8\n    store buf2+34, 3 as u8\n    store buf2+35, 0 as u8\n    store buf2+36, 0 as u8\n    store buf2+37, 0 as u8\n    store buf2+38, 100 as u8\n    r = call @sa_std_http2_supported(&np)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    store slot+0, 777 as i64\n    r = call @sa_std_http2_supported(&slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load slot+0 as i64\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_http2_status_json(&np)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_constants_json(&np)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_get_default_settings_json(&np)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_sensitive_headers(&np)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_nghttp2_version_json(&np)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_get_packed_settings(&BADJSON, 4, &np)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    store slot+0, 777 as i64\n    r = call @sa_std_http2_get_packed_settings(&BADJSON, 4, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load slot+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_http2_get_packed_settings(&np, 5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_get_packed_settings(&EMPTYJSON, 2, &slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    h = load slot+0 as i64\n    r = call @sa_std_http2_buffer_len(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_buffer_free(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    !h\n    r = call @sa_std_http2_get_unpacked_settings_json(&buf, 0, &np)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_get_unpacked_settings_json(&np, 0, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_get_unpacked_settings_json(&buf, 5, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_get_unpacked_settings_json(&buf, 0, &slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    h = load slot+0 as i64\n    r = call @sa_std_http2_buffer_len(h)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_buffer_free(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    !h\n    r = call @sa_std_http2_perform_server_handshake(&buf, 39, &EMPTYJSON, 2, &np, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    store slot+0, 777 as i64\n    r = call @sa_std_http2_perform_server_handshake(&buf, 39, &EMPTYJSON, 2, &slot, &np)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load slot+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_http2_perform_server_handshake(&np, 39, &EMPTYJSON, 2, &slot, &slot2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_perform_server_handshake(&buf, 10, &EMPTYJSON, 2, &slot, &slot2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_perform_server_handshake(&buf, 39, &EMPTYJSON, 2, &slot, &slot2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_perform_server_handshake(&buf2, 39, &BADJSON, 4, &slot, &slot2)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_client_request(&np, 0, &np, 0, &np, 0, &slot)\n    c = call @chk(r, -22)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_client_request_with_settings(&BADURL, 7, &np, 0, &np, 0, &BADJSON, 4, &slot)\n    store slot+0, r as i64\n    pos = sgt r, 0\n    c = call @chk(pos, 1)\n    cnt = add cnt, c\n    !c\n    !pos\n    h = load slot+0 as i64\n    r = call @sa_std_http2_buffer_len(h)\n    c = call @chk(r, 15)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_buffer_free(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    !h\n    r = call @sa_std_http2_buffer_free(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_http2_buffer_len(0)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    !np\n    !slot\n    !slot2\n    !buf\n    !buf2\n    ok = eq cnt, 34\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let tui_src =
  prog "@extern sa_std_tui_supported(&out: ptr) -> i32\n@extern sa_std_tui_create(cols: u64, rows: u64, &out: ptr) -> i32\n@extern sa_std_tui_destroy(h: u64) -> i32\n@extern sa_std_tui_enter(h: u64) -> i32\n@extern sa_std_tui_leave(h: u64) -> i32\n@extern sa_std_tui_resize(h: u64, cols: u64, rows: u64) -> i32\n@extern sa_std_tui_size(h: u64, &cols: ptr, &rows: ptr) -> i32\n@extern sa_std_tui_clear(h: u64) -> i32\n@extern sa_std_tui_invalidate(h: u64) -> i32\n@extern sa_std_tui_set_cell(h: u64, x: u64, y: u64, cp: u32, fg: u32, bg: u32, attrs: u32) -> i32\n@extern sa_std_tui_write_text(h: u64, x: u64, y: u64, &text: ptr, len: u64, fg: u32, bg: u32, attrs: u32, &out_written: ptr) -> i32\n@extern sa_std_tui_render(h: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n@extern sa_std_tui_flush(h: u64) -> i32\n@extern sa_std_tui_feed(h: u64, &bytes: ptr, len: u64) -> i32\n@extern sa_std_tui_poll_event(h: u64, timeout_ms: i32, &out_event: ptr) -> i32\n@const HI = utf8:\"Hi\"\n@const EV = hex:\\x61\\x1b\\x5b\\x41\\x1b\\x5b\\x3c\\x30\\x3b\\x31\\x30\\x3b\\x35\\x4d\\x1b\\x4f\\x50\\x1b\\x78\\xc3\\xa9\\x01\n@chk(v: i64, want: i64) -> i64:\nL_E:\n    ok = eq v, want\n    !v\n    !want\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    return 1\nL_N:\n    !ok\n    return 0\n@chkb(&p: ptr, idx: i64, want: i64) -> i64:\nL_E:\n    q = ptr_add p, idx\n    v = load q+0 as u8\n    !q\n    !idx\n    !p\n    c = call @chk(v, want)\n    !v\n    !want\n    return c\n@main() -> i32:\nL_E:\n    cnt = 0 as i64\n    slot = alloc 8\n    slot2 = alloc 8\n    buf = alloc 4096\n    olen = alloc 8\n    ev = alloc 32\n    np = 0 as ptr\n    defc = 4294967295 as u64\n\n    r = call @sa_std_tui_supported(&np)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    store slot+0, 0 as i64\n    r = call @sa_std_tui_supported(&slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load slot+0 as i64\n    c = call @chk(iv, 15)\n    cnt = add cnt, c\n    !c\n    !iv\n    store slot+0, 777 as i64\n    r = call @sa_std_tui_create(0, 2, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load slot+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_create(513, 2, &slot)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_create(4, 2, &slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    h = load slot+0 as i64\n    pos = sgt h, 0\n    c = call @chk(pos, 1)\n    cnt = add cnt, c\n    !c\n    !pos\n    r = call @sa_std_tui_size(h, &slot, &slot2)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load slot+0 as i64\n    c = call @chk(iv, 4)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load slot2+0 as i64\n    c = call @chk(iv, 2)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_write_text(h, 0, 0, &HI, 2, 16711680, defc, 1, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 2)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_render(h, &buf, 1, &olen)\n    c = call @chk(r, 9)\n    cnt = add cnt, c\n    !c\n    !r\n    need = load olen+0 as i64\n    pos = sgt need, 30\n    c = call @chk(pos, 1)\n    cnt = add cnt, c\n    !c\n    !pos\n    r = call @sa_std_tui_render(h, &buf, 4096, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, need)\n    cnt = add cnt, c\n    !c\n    !iv\n    !need\n    c = call @chkb(&buf, 0, 27)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 1, 91)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 2, 49)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 3, 59)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 4, 49)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 5, 72)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tui_render(h, &buf, 4096, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_set_cell(h, 0, 0, 65, 16711680, defc, 1)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_render(h, &buf, 4096, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 30)\n    cnt = add cnt, c\n    !c\n    !iv\n    c = call @chkb(&buf, 25, 65)\n    cnt = add cnt, c\n    !c\n    c = call @chkb(&buf, 26, 27)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tui_set_cell(h, 4, 0, 65, 0, defc, 0)\n    c = call @chk(r, 3)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_set_cell(999999, 0, 0, 65, 0, defc, 0)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_set_cell(h, 0, 0, 55296, 0, defc, 0)\n    c = call @chk(r, 1)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_feed(h, &EV, 22)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_poll_event(h, 0, &ev)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load ev+0 as u32\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+4 as u32\n    c = call @chk(iv, 97)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_poll_event(h, 0, &ev)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load ev+0 as u32\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+4 as u32\n    c = call @chk(iv, 1001)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_poll_event(h, 0, &ev)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load ev+0 as u32\n    c = call @chk(iv, 2)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+4 as u32\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+8 as u32\n    c = call @chk(iv, 9)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+12 as u32\n    c = call @chk(iv, 4)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+20 as u32\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_poll_event(h, 0, &ev)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load ev+0 as u32\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+4 as u32\n    c = call @chk(iv, 1011)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_poll_event(h, 0, &ev)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load ev+0 as u32\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+4 as u32\n    c = call @chk(iv, 120)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+16 as u32\n    c = call @chk(iv, 2)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_poll_event(h, 0, &ev)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load ev+0 as u32\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+4 as u32\n    c = call @chk(iv, 233)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_poll_event(h, 0, &ev)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load ev+0 as u32\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+4 as u32\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load ev+16 as u32\n    c = call @chk(iv, 4)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_poll_event(h, 0, &ev)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load ev+0 as u32\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_resize(h, 2, 1)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_size(h, &slot, &slot2)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load slot+0 as i64\n    c = call @chk(iv, 2)\n    cnt = add cnt, c\n    !c\n    !iv\n    iv = load slot2+0 as i64\n    c = call @chk(iv, 1)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_clear(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_invalidate(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_render(h, &buf, 4096, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    pos = sgt iv, 0\n    c = call @chk(pos, 1)\n    cnt = add cnt, c\n    !c\n    !pos\n    !iv\n    r = call @sa_std_tui_render(h, &buf, 4096, &olen)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    iv = load olen+0 as i64\n    c = call @chk(iv, 0)\n    cnt = add cnt, c\n    !c\n    !iv\n    r = call @sa_std_tui_destroy(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_destroy(h)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    r = call @sa_std_tui_poll_event(h, 0, &ev)\n    c = call @chk(r, 2)\n    cnt = add cnt, c\n    !c\n    !r\n    !h\n    !defc\n    !np\n    !slot\n    !slot2\n    !buf\n    !olen\n    !ev\n    ok = eq cnt, 75\n    !cnt\n    br ok -> L_Y, L_N\nL_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\nL_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n"

let gate_src =
  prog "@extern sa_net_udp_join_multicast_v4(handle: u64) -> i32\n@main() -> i32:\nL_E:\n    r = call @sa_net_udp_join_multicast_v4(0)\n    !r\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n"

let test_interp () =
  expect_run "hello print"
    (prog "@main() -> i32:\nL_E:\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n")
    0 "ok\n";
  expect_run "fib recursion"
    (prog
       "@fib(n: i64) -> i64:\nL_E:\n    small = slt n, 2\n    br small -> L_B, L_R\n\
        L_B:\n    !small\n    return n\n\
        L_R:\n    !small\n    n1 = sub n, 1\n    a = call @fib(n1)\n    !n1\n    n2 = sub n, 2\n    b = call @fib(n2)\n    !n2\n    !n\n    s = add a, b\n    !a\n    !b\n    return s\n\
        @main() -> i32:\nL_E:\n    r = call @fib(10)\n    ok = eq r, 55\n    !r\n    br ok -> L_Y, L_N\n\
        L_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n\
        L_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n")
    0 "ok\n";
  expect_run "unsigned compare"
    (prog "@main() -> i32:\nL_E:\n    m = 18446744073709551615 as u64\n    c = ult m, 1\n    ok = eq c, 0\n    !m\n    !c\n    br ok -> L_Y, L_N\n\
        L_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n\
        L_N:\n    !ok\n    return 1\n")
    0 "ok\n";
  expect_run "sdiv by zero panics 100"
    (prog "@main() -> i32:\nL_E:\n    z = 0 as i64\n    q = sdiv 10, z\n    return 0\n")
    228 "";
  expect_run "fallible try success"
    (prog "@h() -> i64!:\nL_E:\n    return 9\n\
        @main() -> i32:\nL_E:\n    r = call @h()\n    v = ? r\n    ok = eq v, 9\n    !r\n    !v\n    br ok -> L_Y, L_N\n\
        L_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n\
        L_N:\n    !ok\n    return 1\n")
    0 "ok\n";
  expect_run "vtable call_indirect"
    (prog "@const VT = vtable { call = @dbl }\n\
        @dbl(&self: ptr) -> i64:\nL_E:\n    v = load self+0 as i64\n    r = add v, v\n    !v\n    !self\n    return r\n\
        @main() -> i32:\nL_E:\n    slot = alloc 16\n    store slot+0, 21 as i64\n    store slot+8, &VT as ptr\n    fnp = load slot+8 as ptr\n    fn = load fnp+0 as ptr\n    cellp = ptr_add slot, 0\n    v = call_indirect fn(&cellp)\n    ok = eq v, 42\n    !fn\n    !fnp\n    !cellp\n    !v\n    !slot\n    br ok -> L_Y, L_N\n\
        L_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n\
        L_N:\n    !ok\n    return 1\n")
    0 "ok\n";
  expect_run "trunc sign extend"
    (prog "@main() -> i32:\nL_E:\n    big = 511 as u64\n    a = trunc big as i8\n    ok = eq a, -1\n    !big\n    !a\n    br ok -> L_Y, L_N\n\
        L_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n\
        L_N:\n    !ok\n    return 1\n")
    0 "ok\n";
  expect_run "memcpy inst + memset"
    (prog "@main() -> i32:\nL_E:\n    a = alloc 8\n    b = alloc 8\n    store a+0, 65 as u8\n    memcpy b, a, 8\n    v = load b+0 as u8\n    ok = eq v, 65\n    !a\n    !b\n    !v\n    br ok -> L_Y, L_N\n\
        L_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n\
        L_N:\n    !ok\n    return 1\n")
    0 "ok\n";
  let gas_traps =
    try
      let m =
        Compile.load_source ~filename:"<t>"
          (prog "@main() -> i32:\nL_E:\n    jmp L_E\n")
      in
      ignore (Compile.verify m);
      ignore
        (Interp.run_module m ~argv:[] ~gas_limit:(Some 10)
           ~stdout:(fun _ -> ()) ~stderr:(fun _ -> ()));
      false
    with Trap.Trap_exn r -> r.Trap.trap = Trap.Gas_exceeded
  in
  check "gas limit is GasExceeded trap" gas_traps;
  expect_run "sa_toml read layer" toml_src 0 "ok\n";
  expect_run "sa_toml write layer" toml2_src 0 "ok\n";
  expect_run "sa_yaml read layer" yaml_src 0 "ok\n";
  expect_run "sa_yaml write layer" yaml2_src 0 "ok\n";
  expect_run "x509/ecdsa der layer" x509_src 0 "ok\n";
  expect_run "ed25519 der import" edimp_src 0 "ok\n";
  expect_run "ecdsa p256 spki" p256_src 0 "ok\n";
  expect_run "ecdsa p256 verify" ecverify_src 0 "ok\n";
  expect_run "ecdsa p256 sign" ecsign_src 0 "ok\n";
  expect_run "ed25519 sign" edsign_src 0 "ok\n";
  expect_run "aes gcm" aesgcm_src 0 "ok\n";
  expect_run "rsa jwk spki" rsajwk_src 0 "ok\n";
  expect_run "rsa pkcs1 verify" rsaverify_src 0 "ok\n";
  expect_run "rsa pkcs1 sign" rsasign_src 0 "ok\n";
  expect_run "rsa oaep decrypt" rsaoaep_src 0 "ok\n";
  expect_run "rsa generate keypair" rsakeygen_src 0 "ok\n";
  expect_run "http fetch/header enum" httpfetch_src 0 "ok\n";
  expect_run "http joined/openai auth" httpjoined_src 0 "ok\n";
  expect_run "http async v1" httpasync_src 0 "ok\n";
  expect_run "http websocket v1" httpws_src 0 "ok\n";
  expect_run "http client variants" httpclientvar_src 0 "ok\n";
  expect_run "http client v2" httpv2_src 0 "ok\n";
  expect_run "http websocket v2" httpwsv2_src 0 "ok\n";
  expect_run "http websocket unix v2" httpwsunix_src 0 "ok\n";
  expect_run "http sse" httpsse_src 0 "ok\n";
  expect_run "http server v2" httpsrv2_src 0 "ok\n";
  expect_run "http server resp v2" httpsrvresp2_src 0 "ok\n";
  expect_run "http server peer file" httpsrvpeer_src 0 "ok\n";
  expect_run "http server websocket" httpsrvws_src 0 "ok\n";
  expect_run "http sse turn" httpsseturn_src 0 "ok\n";
  expect_run "http server serve threaded" httpsrvserve_src 0 "ok\n";
  expect_run "net legacy tcp udp" netlegacy2_src 0 "ok\n";
  expect_run "ws client" wsclient_src 0 "ok\n";
  expect_run "http2 settings" http2settings_src 0 "{\"headerTableSize\":4096,\"initialWindowSize\":65535,\"enablePush\":false,\"customSettings\":{\"99\":7}}{\"preface\":true,\"clientSettings\":{\"maxConcurrentStreams\":100},\"clientSettingsBytes\":6,\"serverSettingsBytes\":24,\"outboundBytes\":42,\"frames\":[\"SETTINGS\",\"SETTINGS_ACK\"]}ok\n";
  expect_run "netx" netx_src 0 "ok\n";
  expect_run "wslen" wslen_src 0 "ok\n";
  expect_run "unicode normalize" unicode_src 0 "ok\n";
  (* dtls ctx create/free real in both backends (B1); accept of a
     valid ctx still -1 in ASM, interp would handshake *)
  expect_run "dtls quic http3 probe" probe2_src 0 "ok\n";
  expect_run "tls probe" probe3_src 0 "ok\n";
  expect_run "tls server ctx" tlssrvctx_src 0 "ok\n";
  expect_run "tls server/shaped only" tls_only_src 0 "ok\n";
  expect_run "bcrypt" bcrypt_src 0 "ok\n";
  expect_run "net interface addresses" netif_src 0 "ok\n";
  expect_run "ssh probe"
    (str_replace_all
       (str_replace_all probe4_src
          "v = load slot+0 as i64\n    c = call @chk(v, 1)\n    cnt = add cnt, c\n    !c\n    !v\n    store slot+0, 99 as i64\n    r = call @sa_std_ssh_client_connect"
          "v = load slot+0 as i64\n    c = call @chk(v, 3)\n    cnt = add cnt, c\n    !c\n    !v\n    store slot+0, 99 as i64\n    r = call @sa_std_ssh_client_connect")
       "r = call @sa_std_ssh_client_connect(&HOST, 9, 22, &slot)\n    c = call @chk(r, 7)"
       "r = call @sa_std_ssh_client_connect(&HOST, 9, 22, &slot)\n    c = call @chk(r, 7)")
    0 "ok\n";
  Unix.putenv "SA_TREE_SITTER_DIR" "/nonexistent-bear-ts";
  expect_run "tree-sitter probe" probe5_src 0 "ok\n";
  Unix.putenv "SA_TREE_SITTER_DIR" "";
  expect_run "sa_regex interp" regex_src 0 "ok\n";
  expect_run "sa_json stream/scanner interp" jsonstream_src 0 "ok\n";
  expect_run "malformed negative table interp" malformed_src 0 "ok\n";
  expect_run "toml scalar hardening interp" tomlscalar_src 0 "ok\n";
  expect_run "multipart interp" multipart_src 0 "ok\n";
  expect_run "ip/time p0 interp" iptime_src 0 "ok\n";
  expect_run "url parse p0 interp" url_src 0 "ok\n";
  expect_run "time p1 civil/iso interp" timep1_src 0 "ok\n";
  expect_run "ip p1 parse/format interp" ipp1_src 0 "ok\n";
  expect_run "ip scope/host interp" scope_src 0 "ok\n";
  expect_run "ip/time null interp" null_src 0 "ok\n";
  expect_run "bogus handle/last_error interp" bogus_src 0 "ok\n";
  expect_run "time sleep/format interp" timep2_src 0 "ok\n";
  expect_run "ip format trunc interp" trunc_src 0 "ok\n";
  expect_run "asm gating multicast interp" gate_src 0 "ok\n";
  expect_run "base64url order interp" b64url_src 0 "ok\n";
  expect_run "http2 pure order interp" h2pure_src 0 "ok\n";
  expect_run "tui core interp" tui_src 0 "ok\n";
  expect_run "sa_std_tls config interp" tls_src 0 "ok\n";
  expect_run "peer helpers interp" peer_src 0 "ok\n";
  expect_run "probe surface interp" (str_replace_all probe_src "c = call @chk(v, 248)" "c = call @chk(v, 187)") 0 "ok\n";
  Unix.putenv "SA_KEYRING_LIB" "/nonexistent-bear-libsecret.so";
  expect_run "bcrypt keyring bulk interp" small_src 0 "ok\n";
  Unix.putenv "SA_KEYRING_LIB" "";
  expect_run "interp overlay f32 bits" overlay_src 0 "ok\n"

(* ------------------------------------------------------------------ *)
(* 5. Layout + deferred SAB                                           *)
(* ------------------------------------------------------------------ *)

let test_layout_sab () =
  let fields =
    Layout.parse_fields "id:u32, pos_x:f64, pos_y:f64, hp:i32"
  in
  let (laid, total, align) = Layout.layout ~target_bits:64 fields in
  check_int "layout total" 32 total;
  check_int "layout align" 8 align;
  (match laid with
   | [ (_n1, o1, _, _); (_n2, o2, _, _); (_n3, o3, _, _); (_n4, o4, _, _) ] ->
       check "layout offsets" (o1 = 0 && o2 = 8 && o3 = 16 && o4 = 24)
   | _ -> check "layout offsets" false);
  let rendered = Layout.render_text ~name:"Entity" ~target_bits:64 fields in
  check "layout render SIZE" (Util.contains rendered "#def Entity_SIZE = 32");
  check "layout render field" (Util.contains rendered "#def Entity_pos_x = +8");
  (* SAB is deferred: encode must fail loudly *)
  (match (try ignore (Sab.encode ({ sigs = []; consts = []; insts = [||] } : Syntax.module_)); `Ok with Sab.Deferred _ -> `Deferred) with
   | `Deferred -> report "sab encode deferred" true ""
   | `Ok -> report "sab encode deferred" false "encoded without error")

(* process PATH search regression: bare "true"/"false" must resolve
   via PATH (exit 0/1, not 127).  Guards the .Lsa_proc_execvp
   "PATH" dword constant. *)
let procpath_src =
  prog
    "@extern sa_std_process_spawn(&argv: ptr, argv_len: u64, &out_handle: ptr) -> i32\n\
@extern sa_std_process_wait(handle: u64, &out_code: ptr) -> i32\n\
@const TRUEB = utf8:\"true\"\n\
@const FALSEB = utf8:\"false\"\n\
@chk(v: i64, want: i64) -> i64:\n\
L_E:\n\
    ok = eq v, want\n\
    !v\n\
    !want\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    return 1\n\
L_N:\n\
    !ok\n\
    return 0\n\
@ffi_wrapper main() -> i32:\n\
L_E:\n\
    cnt = 0 as i64\n\
    slot = alloc 16\n\
    slot2 = alloc 16\n\
    argv = alloc 16\n\
    store argv+0, &TRUEB as ptr\n\
    store argv+8, 4 as u64\n\
    v = call @sa_std_process_spawn(&argv, 1, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h = load slot+0 as u64\n\
    v = call @sa_std_process_wait(h, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !h\n\
    v = load slot2+0 as i32\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    store argv+0, &FALSEB as ptr\n\
    store argv+8, 5 as u64\n\
    v = call @sa_std_process_spawn(&argv, 1, &slot)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    h = load slot+0 as u64\n\
    v = call @sa_std_process_wait(h, &slot2)\n\
    c = call @chk(v, 0)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !h\n\
    v = load slot2+0 as i32\n\
    c = call @chk(v, 1)\n\
    cnt = add cnt, c\n\
    !c\n\
    !v\n\
    !argv\n\
    !slot2\n\
    !slot\n\
    ok = eq cnt, 6\n\
    !cnt\n\
    br ok -> L_Y, L_N\n\
L_Y:\n\
    !ok\n\
    call @sa_print_bytes(&OK_MSG, 3)\n\
    return 0\n\
L_N:\n\
    !ok\n\
    call @sa_print_bytes(&ERR_MSG, 4)\n\
    return 1\n"

(* ------------------------------------------------------------------ *)
(* 6. ASM end-to-end (when as/ld are available)                       *)
(* ------------------------------------------------------------------ *)

let test_asm_e2e () =
  let have_tools =
    match Sys.command "command -v as >/dev/null 2>&1 && command -v ld >/dev/null 2>&1" with
    | 0 -> true
    | _ -> false
  in
  if not have_tools then begin
    incr skipped;
    Printf.printf "skip asm e2e (as/ld not available)\n%!"
  end
  else begin
    let dir =
      let base = Filename.temp_file "ocaml_sci_asm_" "" in
      (try Sys.remove base with _ -> ());
      Unix.mkdir base 0o755;
      base
    in
    let cases =
      [ ("hello",
         prelude ^ "@main() -> i32:\nL_E:\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n",
         0, "ok\n");
        ("fallible_main",
         "@main() -> i32!:\nL_E:\n    return 7\n",
         7, "");
        ("native_empty",
         "@main() -> i32:\nL_E:\n    $call void asm sideeffect \"\", \"\"()$\n    return 7\n",
         7, "");
        ("loop",
         prelude ^
         "@main() -> i32:\nL_E:\n    buf = alloc 4\n    store buf+0, 65 as u8\n    store buf+1, 66 as u8\n    call @sa_print_bytes(&buf, 2)\n    !buf\n    return 0\n",
         0, "AB");
        ("math",
         prelude ^
         "@extern sa_math_tan(x: f64) -> f64\n\
         @extern sa_math_asin(x: f64) -> f64\n\
         @extern sa_math_acos(x: f64) -> f64\n\
         @extern sa_math_atan(x: f64) -> f64\n\
         @extern sa_math_atan2(y: f64, x: f64) -> f64\n\
         @extern sa_math_hypot(x: f64, y: f64) -> f64\n\
         @extern sa_math_sinh(x: f64) -> f64\n\
         @extern sa_math_cosh(x: f64) -> f64\n\
         @extern sa_math_tanh(x: f64) -> f64\n\
         @extern sa_math_exp(x: f64) -> f64\n\
         @extern sa_math_log(x: f64) -> f64\n\
         @extern sa_math_log2(x: f64) -> f64\n\
         @extern sa_math_log10(x: f64) -> f64\n\
         @near(v: f64, want: f64) -> i64:\n\
         L_E:\n\
             d = fsub v, want\n\
             a = fcmp_lt d, 0.000001\n\
             b = fcmp_gt d, -0.000001\n\
             ok = and a, b\n\
             !v\n\
             !want\n\
             !d\n\
             !a\n\
             !b\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @main() -> i32:\n\
         L_E:\n\
             n = 0 as i64\n\
             r = call @sa_math_tan(1.0)\n\
             k = call @near(r, 1.5574077246549023)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_asin(0.5)\n\
             k = call @near(r, 0.5235987755982989)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_acos(0.5)\n\
             k = call @near(r, 1.0471975511965979)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_atan(1.0)\n\
             k = call @near(r, 0.7853981633974483)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_atan2(1.0, 2.0)\n\
             k = call @near(r, 0.4636476090008061)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_hypot(3.0, 4.0)\n\
             k = call @near(r, 5.0)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_sinh(1.0)\n\
             k = call @near(r, 1.1752011936438014)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_cosh(1.0)\n\
             k = call @near(r, 1.5430806348152437)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_tanh(1.0)\n\
             k = call @near(r, 0.7615941559557649)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_tanh(-20.0)\n\
             k = call @near(r, -1.0)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_exp(1.0)\n\
             k = call @near(r, 2.718281828459045)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_exp(-2.0)\n\
             k = call @near(r, 0.1353352832366127)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_log(2.718281828459045)\n\
             k = call @near(r, 1.0)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_log2(8.0)\n\
             k = call @near(r, 3.0)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_log10(1000.0)\n\
             k = call @near(r, 3.0)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             ok = eq n, 15\n\
             !n\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "ok\n");
        ("math2",
         prelude ^
         "@extern sa_math_expm1(x: f64) -> f64\n\
         @extern sa_math_log1p(x: f64) -> f64\n\
         @extern sa_math_frexp(x: f64, &exp_out: ptr) -> f64\n\
         @near(v: f64, want: f64) -> i64:\n\
         L_E:\n\
             d = fsub v, want\n\
             a = fcmp_lt d, 0.000001\n\
             b = fcmp_gt d, -0.000001\n\
             ok = and a, b\n\
             !v\n\
             !want\n\
             !d\n\
             !a\n\
             !b\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @main() -> i32:\n\
         L_E:\n\
             n = 0 as i64\n\
             r = call @sa_math_expm1(1.0)\n\
             k = call @near(r, 1.718281828459045)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             r = call @sa_math_log1p(1.0)\n\
             k = call @near(r, 0.6931471805599453)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             slot = alloc 8\n\
             r = call @sa_math_frexp(12.0, &slot)\n\
             k = call @near(r, 0.75)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             ev = load slot+0 as i32\n\
             ok1 = eq ev, 4\n\
             br ok1 -> L_A, L_B\n\
         L_A:\n\
             !ok1\n\
             n = add n, 1\n\
             jmp L_C\n\
         L_B:\n\
             !ok1\n\
             jmp L_C\n\
         L_C:\n\
             !ev\n\
             r = call @sa_math_frexp(0.0, &slot)\n\
             k = call @near(r, 0.0)\n\
             n = add n, k\n\
             !r\n\
             !k\n\
             ev = load slot+0 as i32\n\
             ok2 = eq ev, 0\n\
             br ok2 -> L_D, L_E2\n\
         L_D:\n\
             !ok2\n\
             n = add n, 1\n\
             jmp L_F\n\
         L_E2:\n\
             !ok2\n\
             jmp L_F\n\
         L_F:\n\
             !ev\n\
             !slot\n\
             ok = eq n, 6\n\
             !n\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "ok\n");
        ("timebuf",
         prelude ^
         "@extern sa_time_format_utc(ms: i64, fmt: u64) -> u64\n\
         @extern sa_time_buffer_data(h: u64) -> ptr\n\
         @extern sa_time_buffer_len(h: u64) -> u64\n\
         @extern sa_time_buffer_free(h: u64) -> u64\n\
         @extern sa_parse_float(ptr: ptr, len: u64) -> f64\n\
         @const NUM = utf8:\" -12.5e2 \"\n\
         @const BAD = utf8:\"abc\"\n\
         @main() -> i32:\n\
         L_E:\n\
             h = call @sa_time_format_utc(0, 0)\n\
             p = call @sa_time_buffer_data(h)\n\
             n = call @sa_time_buffer_len(h)\n\
             call @sa_print_bytes(&p, n)\n\
             f = call @sa_time_buffer_free(h)\n\
             !f\n\
             !p\n\
             !n\n\
             !h\n\
             v = call @sa_parse_float(&NUM, 9)\n\
             d = fsub v, -1250.0\n\
             a = fcmp_lt d, 0.000001\n\
             b = fcmp_gt d, -0.000001\n\
             ok = and a, b\n\
             !v\n\
             !d\n\
             !a\n\
             !b\n\
             w = call @sa_parse_float(&BAD, 3)\n\
             c = fcmp_eq w, 0.0\n\
             ok2 = and ok, c\n\
             !w\n\
             !c\n\
             !ok\n\
             br ok2 -> L_Y, L_N\n\
         L_Y:\n\
             !ok2\n\
             return 0\n\
         L_N:\n\
             !ok2\n\
             return 1\n\
         ",
         0, "Thu Jan 01 1970 00:00:00 GMT+0000 (Coordinated Universal Time)");
        ("json",
         prelude ^
         "@extern sa_json_parse(&bytes: ptr, len: u64) -> u64\n\
         @extern sa_json_kind(node: u64) -> u32\n\
         @extern sa_json_object_get(node: u64, &key: ptr, key_len: u64, &out: ptr) -> i32\n\
         @extern sa_json_array_get(node: u64, index: u64, &out: ptr) -> i32\n\
         @extern sa_json_object_get_string(node: u64, &key: ptr, key_len: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_json_object_get_bool(node: u64, &key: ptr, key_len: u64, &out: ptr) -> i32\n\
         @extern sa_json_object_get_i64(node: u64, &key: ptr, key_len: u64, &out: ptr) -> i32\n\
         @extern sa_json_object_get_f64(node: u64, &key: ptr, key_len: u64, &out: ptr) -> i32\n\
         @extern sa_json_object_set_i64(node: u64, &key: ptr, key_len: u64, value: i64) -> i32\n\
         @extern sa_json_array_push_i64(node: u64, value: i64) -> i32\n\
         @extern sa_json_string_len(node: u64) -> u64\n\
         @extern sa_json_value_count(node: u64, &out: ptr) -> i32\n\
         @extern sa_json_free(node: u64) -> i32\n\
         @extern sa_json_stringify(node: u64, &out: ptr) -> i32\n\
         @extern sa_json_buffer_data(buffer: u64) -> ptr\n\
         @extern sa_json_buffer_len(buffer: u64) -> u64\n\
         @extern sa_json_buffer_free(buffer: u64) -> i32\n\
         @const DOC = utf8:\"{\\\"name\\\":\\\"bear\\\\n\\\",\\\"n\\\":42,\\\"f\\\":1.5,\\\"ok\\\":true,\\\"arr\\\":[1,\\\"x\\\",null],\\\"obj\\\":{\\\"a\\\":-7}}\"\n\
         @const K_N = utf8:\"n\"\n\
         @const K_F = utf8:\"f\"\n\
         @const K_OK = utf8:\"ok\"\n\
         @const K_NAME = utf8:\"name\"\n\
         @const K_ARR = utf8:\"arr\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             root = call @sa_json_parse(&DOC, 76)\n\
             k = call @sa_json_kind(root)\n\
             c = call @chk(k, 7)\n\
             cnt = add cnt, c\n\
             !k\n\
             !c\n\
             slot = alloc 8\n\
             st = call @sa_json_object_get_i64(root, &K_N, 1, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_json_object_get_f64(root, &K_F, 1, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             fv = load slot+0 as f64\n\
             feq = fcmp_eq fv, 1.5\n\
             !fv\n\
             br feq -> L_F1, L_F2\n\
         L_F1:\n\
             !feq\n\
             cnt = add cnt, 1\n\
             jmp L_F3\n\
         L_F2:\n\
             !feq\n\
         L_F3:\n\
             st = call @sa_json_object_get_bool(root, &K_OK, 2, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             bv = load slot+0 as u8\n\
             c = call @chk(bv, 1)\n\
             cnt = add cnt, c\n\
             !bv\n\
             !c\n\
             sp = alloc 8\n\
             sl = alloc 8\n\
             st = call @sa_json_object_get_string(root, &K_NAME, 4, &sp, &sl)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load sl+0 as i64\n\
             c = call @chk(v, 5)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             !sp\n\
             !sl\n\
             st = call @sa_json_object_get(root, &K_ARR, 3, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             arr = load slot+0 as u64\n\
             k = call @sa_json_kind(arr)\n\
             c = call @chk(k, 6)\n\
             cnt = add cnt, c\n\
             !k\n\
             !c\n\
             st = call @sa_json_value_count(arr, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_json_array_get(arr, 1, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             elem = load slot+0 as u64\n\
             v = call @sa_json_string_len(elem)\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_json_free(elem)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !elem\n\
             st = call @sa_json_object_set_i64(root, &K_N, 1, 43)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_array_push_i64(arr, 9)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_stringify(root, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             buf = load slot+0 as u64\n\
             bp = call @sa_json_buffer_data(buf)\n\
             bl = call @sa_json_buffer_len(buf)\n\
             call @sa_print_bytes(&bp, bl)\n\
             !bp\n\
             !bl\n\
             st = call @sa_json_buffer_free(buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !buf\n\
             st = call @sa_json_free(arr)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !arr\n\
             st = call @sa_json_free(root)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !root\n\
             !slot\n\
             ok = eq cnt, 22\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             return 1\n\
         ",
         0, "{\"name\":\"bear\\n\",\"n\":43,\"f\":1.5,\"ok\":true,\"arr\":[1,\"x\",null,9],\"obj\":{\"a\":-7}}");
        ("numglob",
         prelude ^
         "@extern sa_num_add_checked(a: i64, b: i64) -> i64\n\
         @extern sa_num_sub_checked(a: i64, b: i64) -> i64\n\
         @extern sa_num_mul_checked(a: i64, b: i64) -> i64\n\
         @extern sa_global_u64_set(&name: ptr, name_len: u64, value: u64) -> i32\n\
         @extern sa_global_u64_get(&name: ptr, name_len: u64, &out: ptr) -> i32\n\
         @extern sa_global_u64_set_once(&name: ptr, name_len: u64, value: u64, &out_already: ptr) -> i32\n\
         @extern sa_global_bytes_set(&name: ptr, name_len: u64, &value: ptr, value_len: u64) -> i32\n\
         @extern sa_global_bytes_get(&name: ptr, name_len: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32\n\
         @const K1 = utf8:\"bear_k1\"\n\
         @const K2 = utf8:\"bear_k2\"\n\
         @const KB = utf8:\"bear_greet\"\n\
         @const VAL = utf8:\"hello\"\n\
         @const MISS = utf8:\"bear_missing\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             v = call @sa_num_add_checked(40, 2)\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             v = call @sa_num_sub_checked(50, 8)\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             v = call @sa_num_mul_checked(-6, -7)\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             slot = alloc 8\n\
             st = call @sa_global_u64_set(&K1, 7, 41)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_global_u64_set_once(&K1, 7, 99, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_global_u64_get(&K1, 7, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 41)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_global_u64_set_once(&K2, 7, 7, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_global_bytes_set(&KB, 10, &VAL, 5)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             buf = alloc 16\n\
             st = call @sa_global_bytes_get(&KB, 10, &buf, 16, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 5)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             call @sa_print_bytes(&buf, 5)\n\
             st = call @sa_global_bytes_get(&KB, 10, &buf, 2, &slot)\n\
             c = call @chk(st, 9)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 5)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_global_bytes_get(&MISS, 12, &buf, 16, &slot)\n\
             c = call @chk(st, 3)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !buf\n\
             !slot\n\
             ok = eq cnt, 16\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "hellook\n");
        ("idmap",
         prelude ^
         "@extern sa_idmap_new(&out: ptr) -> i32\n\
         @extern sa_idmap_free(handle: u64) -> i32\n\
         @extern sa_idmap_set(handle: u64, key: u64, &value: ptr, value_len: u64) -> i32\n\
         @extern sa_idmap_get(handle: u64, key: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32\n\
         @extern sa_idmap_set_u64(handle: u64, key: u64, value: u64) -> i32\n\
         @extern sa_idmap_get_u64(handle: u64, key: u64, &out: ptr) -> i32\n\
         @extern sa_idmap_has(handle: u64, key: u64, &out: ptr) -> i32\n\
         @extern sa_idmap_remove(handle: u64, key: u64) -> i32\n\
         @extern sa_idmap_len(handle: u64, &out: ptr) -> i32\n\
         @extern sa_idmap_clear(handle: u64) -> i32\n\
         @extern sa_idset_new(&out: ptr) -> i32\n\
         @extern sa_idset_free(handle: u64) -> i32\n\
         @extern sa_idset_add(handle: u64, key: u64) -> i32\n\
         @extern sa_idset_has(handle: u64, key: u64, &out: ptr) -> i32\n\
         @extern sa_idset_remove(handle: u64, key: u64) -> i32\n\
         @extern sa_idset_len(handle: u64, &out: ptr) -> i32\n\
         @extern sa_idset_clear(handle: u64) -> i32\n\
         @const VAL = utf8:\"world\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             slot = alloc 8\n\
             buf = alloc 16\n\
             st = call @sa_idmap_new(&slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             m = load slot+0 as u64\n\
             st = call @sa_idmap_set(m, 111, &VAL, 5)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idmap_set_u64(m, 222, 42)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idmap_len(m, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 2)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_idmap_get(m, 111, &buf, 16, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 5)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             call @sa_print_bytes(&buf, 5)\n\
             st = call @sa_idmap_get(m, 111, &buf, 2, &slot)\n\
             c = call @chk(st, 9)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idmap_get_u64(m, 222, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_idmap_get_u64(m, 111, &slot)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idmap_has(m, 999, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_idmap_remove(m, 111)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idmap_remove(m, 111)\n\
             c = call @chk(st, 3)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idmap_clear(m)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idmap_len(m, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_idmap_free(m)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idmap_len(m, &slot)\n\
             c = call @chk(st, 3)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !m\n\
             st = call @sa_idmap_free(0)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idset_new(&slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             s = load slot+0 as u64\n\
             st = call @sa_idset_add(s, 7)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idset_add(s, 7)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idset_add(s, 8)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idset_len(s, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 2)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_idset_has(s, 7, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_idset_remove(s, 7)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idset_clear(s)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_idset_len(s, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_idset_free(s)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !s\n\
             !buf\n\
             !slot\n\
             ok = eq cnt, 34\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "worldok\n");
        ("jsonwriter",
         prelude ^
         "@extern sa_json_parse(&bytes: ptr, len: u64) -> u64\n\
         @extern sa_json_writer_new(ws: u32, emit_null: u8, str_arr: u8, esc: u8, nonport: u8, &out: ptr) -> i32\n\
         @extern sa_json_writer_begin_object(w: u64) -> i32\n\
         @extern sa_json_writer_end_object(w: u64) -> i32\n\
         @extern sa_json_writer_begin_array(w: u64) -> i32\n\
         @extern sa_json_writer_end_array(w: u64) -> i32\n\
         @extern sa_json_writer_object_field(w: u64, &key: ptr, key_len: u64) -> i32\n\
         @extern sa_json_writer_field_string(w: u64, &key: ptr, key_len: u64, &data: ptr, len: u64) -> i32\n\
         @extern sa_json_writer_field_i64(w: u64, &key: ptr, key_len: u64, value: i64) -> i32\n\
         @extern sa_json_writer_field_f64(w: u64, &key: ptr, key_len: u64, value: f64) -> i32\n\
         @extern sa_json_writer_field_node(w: u64, &key: ptr, key_len: u64, node: u64) -> i32\n\
         @extern sa_json_writer_write_i64(w: u64, value: i64) -> i32\n\
         @extern sa_json_writer_write_string(w: u64, &data: ptr, len: u64) -> i32\n\
         @extern sa_json_writer_write_bool(w: u64, value: u8) -> i32\n\
         @extern sa_json_writer_write_null(w: u64) -> i32\n\
         @extern sa_json_writer_finish(w: u64, &out: ptr) -> i32\n\
         @extern sa_json_writer_free(w: u64) -> i32\n\
         @extern sa_json_buffer_data(buffer: u64) -> ptr\n\
         @extern sa_json_buffer_len(buffer: u64) -> u64\n\
         @extern sa_json_buffer_free(buffer: u64) -> i32\n\
         @extern sa_json_scanner_new(&out: ptr) -> i32\n\
         @extern sa_json_stream_next(stream: u64) -> u32\n\
         @const NODE_DOC = utf8:\"{\\\"a\\\":-7}\"\n\
         @const K_NAME = utf8:\"name\"\n\
         @const K_N = utf8:\"n\"\n\
         @const K_F = utf8:\"f\"\n\
         @const K_ARR = utf8:\"arr\"\n\
         @const K_NODE = utf8:\"node\"\n\
         @const V_BEAR = utf8:\"bear\"\n\
         @const V_X = utf8:\"x\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             slot = alloc 8\n\
             st = call @sa_json_writer_new(2, 0, 0, 0, 0, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             w = load slot+0 as u64\n\
             st = call @sa_json_writer_begin_object(w)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_field_string(w, &K_NAME, 4, &V_BEAR, 4)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_field_i64(w, &K_N, 1, 42)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_field_f64(w, &K_F, 1, 1.5)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_object_field(w, &K_ARR, 3)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_begin_array(w)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_write_i64(w, 1)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_write_string(w, &V_X, 1)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_write_bool(w, 1)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_write_null(w)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_end_array(w)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             node = call @sa_json_parse(&NODE_DOC, 8)\n\
             st = call @sa_json_writer_field_node(w, &K_NODE, 4, node)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !node\n\
             st = call @sa_json_writer_end_object(w)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_json_writer_finish(w, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             buf = load slot+0 as u64\n\
             bp = call @sa_json_buffer_data(buf)\n\
             bl = call @sa_json_buffer_len(buf)\n\
             call @sa_print_bytes(&bp, bl)\n\
             !bp\n\
             !bl\n\
             st = call @sa_json_buffer_free(buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !buf\n\
             st = call @sa_json_writer_free(w)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !w\n\
             st = call @sa_json_scanner_new(&slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = call @sa_json_stream_next(0)\n\
             c = call @chk(v, 4294967295)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             !slot\n\
             ok = eq cnt, 19\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             return 1\n\
         ",
         0, "{\n  \"name\": \"bear\",\n  \"n\": 42,\n  \"f\": 1.5,\n  \"arr\": [\n    1,\n    \"x\",\n    true,\n    null\n  ],\n  \"node\": {\n    \"a\": -7\n  }\n}");
        ("syncchan",
         prelude ^
         "@extern sa_chan_make(capacity: u32, &out_handle: ptr) -> i32\n\
         @extern sa_chan_destroy(handle: u64) -> i32\n\
         @extern sa_chan_send(handle: u64, *value: ptr) -> i32\n\
         @extern sa_chan_recv(handle: u64, &out_value: ptr, &out_closed: ptr) -> i32\n\
         @extern sa_chan_len(handle: u64, &out_len: ptr) -> i32\n\
         @extern sa_chan_cap(handle: u64, &out_cap: ptr) -> i32\n\
         @extern sa_sync_mutex_new(&out_handle: ptr) -> i32\n\
         @extern sa_sync_mutex_try_lock(handle: u64, &out_acquired: ptr) -> i32\n\
         @extern sa_sync_mutex_unlock(handle: u64) -> i32\n\
         @extern sa_sync_rwlock_new(&out_handle: ptr) -> i32\n\
         @extern sa_sync_rwlock_rlock(handle: u64) -> i32\n\
         @extern sa_sync_rwlock_runlock(handle: u64) -> i32\n\
         @extern sa_sync_rwlock_lock(handle: u64) -> i32\n\
         @extern sa_sync_rwlock_unlock(handle: u64) -> i32\n\
         @extern sa_sync_once_new(&out_handle: ptr) -> i32\n\
         @extern sa_sync_once_do(handle: u64, *entry: ptr, arg: ptr) -> i32\n\
         @extern sa_sync_destroy(handle: u64) -> i32\n\
         @const ONCE_VT = vtable { call = @once_fn }\n\
         @once_fn(arg: ptr) -> void:\n\
         L_E:\n\
             v = load arg+0 as i64\n\
             v2 = add v, 1\n\
             store arg+0, v2 as i64\n\
             !v\n\
             !v2\n\
             !arg\n\
             return\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @ffi_wrapper main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             slot = alloc 8\n\
             val = alloc 16\n\
             out = alloc 16\n\
             closed = alloc 8\n\
             cell = alloc 8\n\
             store cell+0, 0 as i64\n\
             st = call @sa_chan_make(4, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             ch = load slot+0 as u64\n\
             st = call @sa_chan_cap(ch, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 4)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_chan_len(ch, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             store val+0, 42 as i64\n\
             store val+8, 7 as i64\n\
             st = call @sa_chan_send(ch, *val)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_chan_len(ch, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_chan_recv(ch, &out, &closed)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load out+0 as i64\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             v = load out+8 as i64\n\
             c = call @chk(v, 7)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             v = load closed+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_chan_len(ch, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_chan_destroy(ch)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_chan_len(ch, &slot)\n\
             c = call @chk(st, 3)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_chan_destroy(ch)\n\
             c = call @chk(st, 3)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_chan_destroy(0)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !ch\n\
             st = call @sa_sync_mutex_new(&slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             mh = load slot+0 as u64\n\
             store slot+0, 0 as i64\n\
             st = call @sa_sync_mutex_try_lock(mh, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             store slot+0, 0 as i64\n\
             st = call @sa_sync_mutex_try_lock(mh, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_sync_mutex_unlock(mh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             store slot+0, 0 as i64\n\
             st = call @sa_sync_mutex_try_lock(mh, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_sync_mutex_unlock(mh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_sync_destroy(mh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !mh\n\
             st = call @sa_sync_destroy(0)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_sync_rwlock_new(&slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             rh = load slot+0 as u64\n\
             st = call @sa_sync_rwlock_rlock(rh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_sync_rwlock_rlock(rh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_sync_rwlock_runlock(rh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_sync_rwlock_runlock(rh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_sync_rwlock_lock(rh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_sync_rwlock_unlock(rh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_sync_destroy(rh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !rh\n\
             st = call @sa_sync_once_new(&slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             oh = load slot+0 as u64\n\
             vt = &ONCE_VT\n\
             fncell = load vt+0 as ptr\n\
             raw = *fncell\n\
             safe = assume_safe raw\n\
             st = call @sa_sync_once_do(oh, *safe, cell)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_sync_once_do(oh, *safe, cell)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load cell+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_sync_destroy(oh)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !oh\n\
             !safe\n\
             !raw\n\
             !fncell\n\
             !vt\n\
             !cell\n\
             !closed\n\
             !out\n\
             !val\n\
             !slot\n\
             ok = eq cnt, 42\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "ok\n");
        ("modstate",
         prelude ^
         "@extern sa_modstate_get_u64(key: u64) -> u64\n\
         @extern sa_modstate_set_u64(key: u64, value: u64) -> i32\n\
         @extern sa_deno_btoa(&data: ptr, data_len: u64) -> u64\n\
         @extern sa_deno_atob(&data: ptr, data_len: u64) -> u64\n\
         @extern sa_b64dec_simd(&data: ptr, data_len: u64, &out: ptr) -> u64\n\
         @extern sa_fmt_buffer_data(buffer: u64) -> &ptr\n\
         @extern sa_fmt_buffer_len(buffer: u64) -> u64\n\
         @extern sa_fmt_buffer_free(^buffer: u64) -> i32\n\
         @extern sa_std_println(&msg: ptr, len: u64) -> i32!\n\
         @extern sa_sys_exit(code: i32) -> void\n\
         @const HELLO = utf8:\"hello\"\n\
         @const B64 = utf8:\"aGVsbG8=\"\n\
         @const B64NP = utf8:\"aGVsbG8\"\n\
         @const BAD = utf8:\"aGV!\"\n\
         @const HI = utf8:\"hi\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             buf = alloc 32\n\
             v = call @sa_modstate_get_u64(12345)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             st = call @sa_modstate_set_u64(12345, 42)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = call @sa_modstate_get_u64(12345)\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             st = call @sa_modstate_set_u64(12345, 7)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = call @sa_modstate_get_u64(12345)\n\
             c = call @chk(v, 7)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_modstate_get_u64(999)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             h = call @sa_deno_btoa(&HELLO, 5)\n\
             n = call @sa_fmt_buffer_len(h)\n\
             c = call @chk(n, 8)\n\
             cnt = add cnt, c\n\
             !c\n\
             p = call @sa_fmt_buffer_data(h)\n\
             call @sa_print_bytes(&p, n)\n\
             !p\n\
             !n\n\
             st = call @sa_fmt_buffer_free(^h)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             h = call @sa_deno_atob(&B64, 8)\n\
             n = call @sa_fmt_buffer_len(h)\n\
             c = call @chk(n, 5)\n\
             cnt = add cnt, c\n\
             !c\n\
             p = call @sa_fmt_buffer_data(h)\n\
             call @sa_print_bytes(&p, n)\n\
             !p\n\
             !n\n\
             st = call @sa_fmt_buffer_free(^h)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             h = call @sa_deno_atob(&BAD, 4)\n\
             c = call @chk(h, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !h\n\
             n = call @sa_b64dec_simd(&B64, 8, &buf)\n\
             c = call @chk(n, 5)\n\
             cnt = add cnt, c\n\
             !c\n\
             call @sa_print_bytes(&buf, n)\n\
             !n\n\
             n = call @sa_b64dec_simd(&B64NP, 7, &buf)\n\
             c = call @chk(n, 5)\n\
             cnt = add cnt, c\n\
             !c\n\
             call @sa_print_bytes(&buf, n)\n\
             !n\n\
             n = call @sa_b64dec_simd(&BAD, 4, &buf)\n\
             c = call @chk(n, 2)\n\
             cnt = add cnt, c\n\
             !c\n\
             !n\n\
             !buf\n\
             res = call @sa_std_println(&HI, 2)\n\
    st = ? res\n\
    c = call @chk(st, 0)\n\
    cnt = add cnt, c\n\
    !st\n\
    !c\n\
    !res\n\
             ok = eq cnt, 15\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             call @sa_sys_exit(0)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "aGVsbG8=hellohellohellohi\nok\n");
        ("taskx",
         prelude ^
         "@extern sa_task_spawn(*entry: ptr, arg: ptr, &out_handle: ptr) -> i32\n\
         @extern sa_task_spawn_supervised(*entry: ptr, arg: ptr, *sink: ptr, *sink_ctx: ptr, &out_handle: ptr) -> i32\n\
         @extern sa_task_join(handle: u64) -> i32\n\
         @extern sa_task_detach(handle: u64) -> i32\n\
         @extern sa_task_current(&out_handle: ptr) -> i32\n\
         @extern sa_task_live_count(&out_count: ptr) -> i32\n\
         @extern sa_task_deadlock_guard_arm() -> i32\n\
         @extern sa_task_trap_info(handle: u64, &out_code: ptr, &out_msg_ptr: ptr, &out_msg_len: ptr) -> i32\n\
         @extern sa_task_monitor(handle: u64, &out_chan: ptr) -> i32\n\
         @extern sa_task_net_wait(handle: u64, interest: u32, timeout_ns: i64, &out_ready: ptr) -> i32\n\
         @extern sa_task_sleep_ns(ns: u64) -> i32\n\
         @extern sa_chan_recv(handle: u64, &out_value: ptr, &out_closed: ptr) -> i32\n\
         @extern sa_chan_destroy(handle: u64) -> i32\n\
         @const W_VT = vtable { call = @worker }\n\
         @worker(arg: ptr) -> void:\n\
         L_E:\n\
             v = load arg+0 as i64\n\
             v2 = add v, 42\n\
             store arg+0, v2 as i64\n\
             !v\n\
             !v2\n\
             !arg\n\
             return\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @ffi_wrapper main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             slot = alloc 8\n\
             cell = alloc 8\n\
             out = alloc 16\n\
             closed = alloc 8\n\
             store cell+0, 0 as i64\n\
             vt = &W_VT\n\
             fncell = load vt+0 as ptr\n\
             raw = *fncell\n\
             safe = assume_safe raw\n\
             st = call @sa_task_spawn(*safe, cell, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             h1 = load slot+0 as u64\n\
             v = load cell+0 as i64\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_task_monitor(h1, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             mch = load slot+0 as u64\n\
             st = call @sa_task_trap_info(h1, &slot, &out, &closed)\n\
             c = call @chk(st, 2)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_chan_recv(mch, &out, &closed)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load out+8 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             v = load closed+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_chan_destroy(mch)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !mch\n\
             st = call @sa_task_detach(h1)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_task_detach(h1)\n\
             c = call @chk(st, 2)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_task_monitor(h1, &slot)\n\
             c = call @chk(st, 2)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             !h1\n\
             st = call @sa_task_spawn_supervised(*safe, cell, *safe, *cell, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             h2 = load slot+0 as u64\n\
             v = load cell+0 as i64\n\
             c = call @chk(v, 84)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_task_join(h2)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_task_detach(h2)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !h2\n\
             store slot+0, 99 as i64\n\
             st = call @sa_task_current(&slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             store slot+0, 99 as i64\n\
             st = call @sa_task_live_count(&slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_task_deadlock_guard_arm()\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_task_sleep_ns(1000000)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             store slot+0, 99 as i64\n\
             st = call @sa_task_net_wait(9999, 0, 0, &slot)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             store slot+0, 99 as i64\n\
             st = call @sa_task_net_wait(9999, 1, 0, &slot)\n\
             c = call @chk(st, 2)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !safe\n\
             !raw\n\
             !fncell\n\
             !vt\n\
             !closed\n\
             !out\n\
             !cell\n\
             !slot\n\
             ok = eq cnt, 24\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "ok\n");
        ("netlegacy",
         prelude ^
         "@extern sa_std_net_tcp_listen(&host: ptr, host_len: u64, port: u32, &out_handle: ptr, &out_bound_port: ptr) -> i32\n\
         @extern sa_std_net_tcp_connect(&host: ptr, host_len: u64, port: u32, &out_handle: ptr) -> i32\n\
         @extern sa_std_net_tcp_accept(listener: u64, &out_handle: ptr) -> i32\n\
         @extern sa_net_tcp_stream_peer_addr(stream: u64) -> i32\n\
         @extern sa_std_net_udp_bind(&host: ptr, host_len: u64, port: u32, &out_handle: ptr) -> i32\n\
         @extern sa_net_udp_set_multicast_loop_v4(socket: u64, enabled: i32) -> i32\n\
         @extern sa_net_udp_set_multicast_ttl_v4(socket: u64, ttl: u32) -> i32\n\
         @extern sa_std_net_udp_multicast_loop_v4(socket: u64, &out_enabled: ptr) -> i32\n\
         @extern sa_std_net_udp_multicast_ttl_v4(socket: u64, &out_ttl: ptr) -> i32\n\
         @const HOST = utf8:\"127.0.0.1\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @chknz(v: i64) -> i64:\n\
         L_E:\n\
             ok = ne v, 0\n\
             !v\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @ffi_wrapper main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             slot = alloc 8\n\
             slot2 = alloc 8\n\
             st = call @sa_net_tcp_stream_peer_addr(0)\n\
             c = call @chknz(st)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_std_net_tcp_listen(&HOST, 9, 0, &slot, &slot2)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             lst = load slot+0 as u64\n\
             port = load slot2+0 as i64\n\
             c = call @chknz(port)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_std_net_tcp_connect(&HOST, 9, port, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             cli = load slot+0 as u64\n\
             st = call @sa_std_net_tcp_accept(lst, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             acc = load slot+0 as u64\n\
             pa = call @sa_net_tcp_stream_peer_addr(cli)\n\
             c = call @chknz(pa)\n\
             cnt = add cnt, c\n\
             !pa\n\
             !c\n\
             pa = call @sa_net_tcp_stream_peer_addr(acc)\n\
             c = call @chknz(pa)\n\
             cnt = add cnt, c\n\
             !pa\n\
             !c\n\
             st = call @sa_std_net_udp_bind(&HOST, 9, 0, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             udp = load slot+0 as u64\n\
             st = call @sa_net_udp_set_multicast_loop_v4(udp, 1)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_std_net_udp_multicast_loop_v4(udp, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_net_udp_set_multicast_ttl_v4(udp, 7)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_std_net_udp_multicast_ttl_v4(udp, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 7)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_net_udp_set_multicast_loop_v4(udp, 0)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_std_net_udp_multicast_loop_v4(udp, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             !udp\n\
             !acc\n\
             !cli\n\
             !lst\n\
             !port\n\
             !slot2\n\
             !slot\n\
             ok = eq cnt, 17\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "ok\n");
        ("selfrule",
         prelude ^
         "@extern sa_time_format_utc(ms: i64, fmt: u64) -> u64\n\
         @extern sa_time_buffer_data(h: u64) -> ptr\n\
         @extern sa_time_buffer_len(h: u64) -> u64\n\
         @extern sa_global_u64_set(&name: ptr, name_len: u64, value: u64) -> i32\n\
         @extern sa_global_u64_get(&name: ptr, name_len: u64, &out: ptr) -> i32\n\
         @const KEY = utf8:\"bear_selfrule\"\n\
         @const NL = utf8:\"\\n\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @ffi_wrapper main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             slot = alloc 8\n\
             store slot+0, 99 as i64\n\
             st = call @sa_global_u64_get(&KEY, 13, &slot)\n\
             c = call @chk(st, 3)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_global_u64_set(&KEY, 13, 42)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_global_u64_get(&KEY, 13, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             h = call @sa_time_format_utc(0, 0)\n\
             p = call @sa_time_buffer_data(h)\n\
             n = call @sa_time_buffer_len(h)\n\
             call @sa_print_bytes(&p, n)\n\
             call @sa_print_bytes(&NL, 1)\n\
             !n\n\
             !p\n\
             !h\n\
             !slot\n\
             ok = eq cnt, 5\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "Thu Jan 01 1970 00:00:00 GMT+0000 (Coordinated Universal Time)\nok\n");
        ("term",
         prelude ^
         "@extern sa_term_raw_enter(handle: u64, &out_session: ptr) -> i32\n\
         @extern sa_term_raw_leave(session: u64) -> i32\n\
         @extern sa_term_winsize(handle: u64, &out_size: ptr) -> i32\n\
         @extern sa_term_epoll_create(flags: u32, &out_handle: ptr) -> i32\n\
         @extern sa_term_epoll_ctl(epoll: u64, op: u32, target: u64, events: u32, data: u64) -> i32\n\
         @extern sa_term_epoll_wait(epoll: u64, &events: ptr, max_events: u64, timeout_ms: i32, &out_count: ptr) -> i32\n\
         @extern sa_term_epoll_close(epoll: u64) -> i32\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @chknz(v: i64) -> i64:\n\
         L_E:\n\
             ok = ne v, 0\n\
             !v\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @ffi_wrapper main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             slot = alloc 8\n\
             slot2 = alloc 8\n\
             evbuf = alloc 32\n\
             st = call @sa_term_epoll_create(1, &slot)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_create(524288, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             ep = load slot+0 as u64\n\
             st = call @chknz(ep)\n\
             c = call @chknz(st)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_ctl(ep, 99, 2, 4, 777)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_ctl(ep, 1, 2, 0, 777)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_ctl(ep, 1, 2, 4, 777)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_ctl(ep, 1, 2, 4, 777)\n\
             c = call @chk(st, 11)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_wait(ep, &evbuf, 4, 100, &slot2)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             v = load evbuf+8 as i64\n\
             c = call @chk(v, 777)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             v = load evbuf+0 as u32\n\
             c = call @chknz(v)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_term_epoll_ctl(ep, 3, 2, 4, 888)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_ctl(ep, 2, 2, 0, 0)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_ctl(ep, 2, 2, 0, 0)\n\
             c = call @chk(st, 3)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_wait(ep, &evbuf, 0, 0, &slot2)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_wait(424242, &evbuf, 4, 0, &slot2)\n\
             c = call @chk(st, 2)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_close(ep)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_epoll_close(ep)\n\
             c = call @chk(st, 2)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !ep\n\
             st = call @sa_term_winsize(999, &slot)\n\
             c = call @chk(st, 2)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_term_raw_enter(999, &slot)\n\
             c = call @chk(st, 2)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             st = call @sa_term_raw_leave(999)\n\
             c = call @chk(st, 2)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !slot\n\
             !slot2\n\
             !evbuf\n\
             ok = eq cnt, 22\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "ok\n");
        ("hash",
         prelude ^
         "@extern sa_md5(&data: ptr, data_len: u64, &out: ptr) -> i32\n\
         @extern sa_sha1(&data: ptr, data_len: u64, &out: ptr) -> i32\n\
         @extern sa_sha256(&data: ptr, data_len: u64, &out: ptr) -> i32\n\
         @extern sa_sha384(&data: ptr, data_len: u64, &out: ptr) -> i32\n\
         @extern sa_sha512(&data: ptr, data_len: u64, &out: ptr) -> i32\n\
         @extern sa_hmac_sha1(&key: ptr, key_len: u64, &msg: ptr, msg_len: u64, &out: ptr) -> i32\n\
         @extern sa_hmac_sha256(&key: ptr, key_len: u64, &msg: ptr, msg_len: u64, &out: ptr) -> i32\n\
         @extern sa_hmac_sha512(&key: ptr, key_len: u64, &msg: ptr, msg_len: u64, &out: ptr) -> i32\n\
         @extern sa_hmac_sha1_hex(&key: ptr, key_len: u64, &msg: ptr, msg_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n\
         @extern sa_hmac_sha256_hex(&key: ptr, key_len: u64, &msg: ptr, msg_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n\
         @extern sa_pbkdf2_hmac_sha256(&pw: ptr, pw_len: u64, &salt: ptr, salt_len: u64, iterations: u32, &out: ptr, out_len: u64) -> i32\n\
         @extern sa_hkdf_sha256(&salt: ptr, salt_len: u64, &ikm: ptr, ikm_len: u64, &info: ptr, info_len: u64, &out: ptr, out_len: u64) -> i32\n\
         @const ABC = utf8:\"abc\"\n\
         @const KEY = utf8:\"key\"\n\
         @const MSG = utf8:\"The quick brown fox jumps over the lazy dog\"\n\
         @const PW = utf8:\"password\"\n\
         @const SALT = utf8:\"salt\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
         L_E:\n\
             q = ptr_add p, idx\n\
             v = load q+0 as u8\n\
             !q\n\
             !idx\n\
             !p\n\
             c = call @chk(v, want)\n\
             !v\n\
             !want\n\
             return c\n\
         @ffi_wrapper main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             buf = alloc 128\n\
             slot = alloc 8\n\
             st = call @sa_md5(&ABC, 3, &buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 144)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 8, 214)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 15, 114)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_sha1(&ABC, 3, &buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 169)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 153)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 10, 37)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 19, 157)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_sha256(&ABC, 3, &buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 186)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 120)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 16, 176)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 31, 173)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_sha384(&ABC, 3, &buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 203)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 24, 26)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 47, 167)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_sha512(&ABC, 3, &buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 221)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 175)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 32, 33)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 63, 159)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_sha512(&ABC, 0, &buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 207)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 131)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 32, 71)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 63, 62)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_hmac_sha1(&KEY, 3, &MSG, 43, &buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 222)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 124)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 10, 122)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 19, 217)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_hmac_sha256(&KEY, 3, &MSG, 43, &buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 247)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 188)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 16, 239)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 31, 216)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_hmac_sha512(&KEY, 3, &MSG, 43, &buf)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 180)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 42)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 32, 130)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 63, 58)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_hmac_sha1_hex(&KEY, 3, &MSG, 43, &buf, 128, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 40)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             c = call @chkb(&buf, 0, 100)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 101)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 39, 57)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_hmac_sha1_hex(&KEY, 3, &MSG, 43, &buf, 10, &slot)\n\
             c = call @chk(st, 9)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_hmac_sha256_hex(&KEY, 3, &MSG, 43, &buf, 128, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 64)\n\
             cnt = add cnt, c\n\
             !v\n\
             !c\n\
             c = call @chkb(&buf, 0, 102)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 55)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 63, 56)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_hmac_sha256_hex(&KEY, 3, &MSG, 43, &buf, 10, &slot)\n\
             c = call @chk(st, 9)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_pbkdf2_hmac_sha256(&PW, 8, &SALT, 4, 4096, &buf, 40)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 197)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 228)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 20, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 39, 63)\n\
             cnt = add cnt, c\n\
             !c\n\
             buf2 = alloc 64\n\
             q = ptr_add buf2, 0\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 1\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 2\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 3\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 4\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 5\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 6\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 7\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 8\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 9\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 10\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 11\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 12\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 13\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 14\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 15\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 16\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 17\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 18\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 19\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 20\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 21\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 22\n\
             store q+0, 0 as u8\n\
             !q\n\
             q = ptr_add buf2, 23\n\
             store q+0, 1 as u8\n\
             !q\n\
             q = ptr_add buf2, 24\n\
             store q+0, 2 as u8\n\
             !q\n\
             q = ptr_add buf2, 25\n\
             store q+0, 3 as u8\n\
             !q\n\
             q = ptr_add buf2, 26\n\
             store q+0, 4 as u8\n\
             !q\n\
             q = ptr_add buf2, 27\n\
             store q+0, 5 as u8\n\
             !q\n\
             q = ptr_add buf2, 28\n\
             store q+0, 6 as u8\n\
             !q\n\
             q = ptr_add buf2, 29\n\
             store q+0, 7 as u8\n\
             !q\n\
             q = ptr_add buf2, 30\n\
             store q+0, 8 as u8\n\
             !q\n\
             q = ptr_add buf2, 31\n\
             store q+0, 9 as u8\n\
             !q\n\
             q = ptr_add buf2, 32\n\
             store q+0, 10 as u8\n\
             !q\n\
             q = ptr_add buf2, 33\n\
             store q+0, 11 as u8\n\
             !q\n\
             q = ptr_add buf2, 34\n\
             store q+0, 12 as u8\n\
             !q\n\
             q = ptr_add buf2, 35\n\
             store q+0, 240 as u8\n\
             !q\n\
             q = ptr_add buf2, 36\n\
             store q+0, 241 as u8\n\
             !q\n\
             q = ptr_add buf2, 37\n\
             store q+0, 242 as u8\n\
             !q\n\
             q = ptr_add buf2, 38\n\
             store q+0, 243 as u8\n\
             !q\n\
             q = ptr_add buf2, 39\n\
             store q+0, 244 as u8\n\
             !q\n\
             q = ptr_add buf2, 40\n\
             store q+0, 245 as u8\n\
             !q\n\
             q = ptr_add buf2, 41\n\
             store q+0, 246 as u8\n\
             !q\n\
             q = ptr_add buf2, 42\n\
             store q+0, 247 as u8\n\
             !q\n\
             q = ptr_add buf2, 43\n\
             store q+0, 248 as u8\n\
             !q\n\
             q = ptr_add buf2, 44\n\
             store q+0, 249 as u8\n\
             !q\n\
             sp = ptr_add buf2, 22\n\
             ip = ptr_add buf2, 35\n\
             st = call @sa_hkdf_sha256(&sp, 13, &buf2, 22, &ip, 10, &buf, 42)\n\
             !sp\n\
             !ip\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             c = call @chkb(&buf, 0, 60)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 178)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 21, 26)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 41, 101)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_pbkdf2_hmac_sha256(&PW, 8, &SALT, 4, 0, &buf, 32)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             st = call @sa_hkdf_sha256(&SALT, 4, &PW, 8, &ABC, 3, &buf, 8161)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !st\n\
             !c\n\
             !buf\n\
             !buf2\n\
             !slot\n\
             ok = eq cnt, 69\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "ok\n");
        ("chanuuidpem",
         prelude ^
         "@extern sa_chan_make(capacity: u32, &out_handle: ptr) -> i32\n\
         @extern sa_chan_close(handle: u64) -> i32\n\
         @extern sa_chan_send(handle: u64, *value: ptr) -> i32\n\
         @extern sa_chan_recv(handle: u64, &out_value: ptr, &out_closed: ptr) -> i32\n\
         @extern sa_chan_destroy(handle: u64) -> i32\n\
         @extern sa_io_writev_pairs(handle: u64, &base: ptr, base_len: u64, &pairs: ptr, pair_count: u64) -> i32\n\
         @extern sa_deno_random_uuid() -> u64\n\
         @extern sa_fmt_buffer_data(buffer: u64) -> &ptr\n\
         @extern sa_fmt_buffer_len(buffer: u64) -> u64\n\
         @extern sa_fmt_buffer_free(^buffer: u64) -> i32\n\
         @extern sa_pem_decode(&pem: ptr, pem_len: u64, &label: ptr, label_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n\
         @const BASE = utf8:\"hello world\"\n\
         @const LABEL = utf8:\"PUBLIC KEY\"\n\
         @const BADLABEL = utf8:\"PRIVATE KEY\"\n\
         @const PEM = utf8:\"junk\\n-----BEGIN PUBLIC KEY-----\\nProc-Type: 4,ENCRYPTED\\n\\nAAECAwQFBgcICQoLDA0O\\nDxAREhMUFRYXGBkaGxwdHh8=\\n-----END PUBLIC KEY-----\\ntail\\n\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
         L_E:\n\
             q = ptr_add p, idx\n\
             v = load q+0 as u8\n\
             !q\n\
             !idx\n\
             !p\n\
             c = call @chk(v, want)\n\
             !v\n\
             !want\n\
             return c\n\
         @ffi_wrapper main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             slot = alloc 8\n\
             cell = alloc 16\n\
             outv = alloc 16\n\
             buf = alloc 128\n\
             st = call @sa_chan_make(4, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             ch = load slot+0 as u64\n\
             store cell+0, 42 as u64\n\
             store cell+8, 7 as u64\n\
             st = call @sa_chan_send(ch, *cell)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             st = call @sa_chan_close(ch)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             st = call @sa_chan_recv(ch, &outv, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             v = load outv+0 as i64\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load outv+8 as i64\n\
             c = call @chk(v, 7)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             st = call @sa_chan_recv(ch, &outv, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             st = call @sa_chan_close(ch)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             st = call @sa_chan_destroy(ch)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             st = call @sa_chan_close(ch)\n\
             c = call @chk(st, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             !ch\n\
             st = call @sa_chan_close(0)\n\
             c = call @chk(st, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             pairs = alloc 32\n\
             store pairs+0, 0 as u64\n\
             store pairs+8, 5 as u64\n\
             store pairs+16, 6 as u64\n\
             store pairs+24, 11 as u64\n\
             st = call @sa_io_writev_pairs(9, &BASE, 11, &pairs, 2)\n\
             c = call @chk(st, 6)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             pairs2 = alloc 32\n\
             store pairs2+0, 0 as u64\n\
             store pairs2+8, 5 as u64\n\
             store pairs2+16, 6 as u64\n\
             store pairs2+24, 11 as u64\n\
             st = call @sa_io_writev_pairs(2, &BASE, 11, &pairs2, 2)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             h = call @sa_deno_random_uuid()\n\
             n = call @sa_fmt_buffer_len(h)\n\
             c = call @chk(n, 36)\n\
             cnt = add cnt, c\n\
             !c\n\
             !n\n\
             p = call @sa_fmt_buffer_data(h)\n\
             c = call @chkb(&p, 8, 45)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&p, 13, 45)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&p, 14, 52)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&p, 18, 45)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&p, 23, 45)\n\
             cnt = add cnt, c\n\
             !c\n\
             q = ptr_add p, 19\n\
             v = load q+0 as u8\n\
             !q\n\
             ok1 = sge v, 56\n\
             ok2 = sle v, 98\n\
             !v\n\
             c = call @chk(ok1, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !ok1\n\
             c = call @chk(ok2, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !ok2\n\
             !p\n\
             st = call @sa_fmt_buffer_free(^h)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             st = call @sa_pem_decode(&PEM, 132, &LABEL, 10, &buf, 128, &slot)\n\
             c = call @chk(st, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 32)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             c = call @chkb(&buf, 0, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 1, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 15, 15)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&buf, 31, 31)\n\
             cnt = add cnt, c\n\
             !c\n\
             st = call @sa_pem_decode(&PEM, 132, &LABEL, 10, &buf, 10, &slot)\n\
             c = call @chk(st, 9)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 32)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             st = call @sa_pem_decode(&PEM, 132, &BADLABEL, 11, &buf, 128, &slot)\n\
             c = call @chk(st, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !st\n\
             !slot\n\
             !cell\n\
             !outv\n\
             !buf\n\
             ok = eq cnt, 33\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n\
         ",
         0, "helloworldok\n");
        ("cookie",
         prelude ^
         "@extern sa_cookie_parse_set_cookie(&bytes: ptr, len: u64) -> u64\n\
         @extern sa_cookie_last_error(&out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_free(handle: u64) -> i32\n\
         @extern sa_cookie_new(&name: ptr, name_len: u64, &value: ptr, value_len: u64) -> u64\n\
         @extern sa_cookie_name(handle: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_value(handle: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_domain(handle: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_path(handle: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_expires(handle: u64, &out_unix: ptr) -> i32\n\
         @extern sa_cookie_max_age(handle: u64, &out_secs: ptr) -> i32\n\
         @extern sa_cookie_flags(handle: u64, &out_secure: ptr, &out_http_only: ptr, &out_partitioned: ptr) -> i32\n\
         @extern sa_cookie_same_site(handle: u64, &out_mode: ptr) -> i32\n\
         @extern sa_cookie_is_host_only(handle: u64, &out_flag: ptr) -> i32\n\
         @extern sa_cookie_set_domain(handle: u64, &bytes: ptr, len: u64) -> i32\n\
         @extern sa_cookie_set_path(handle: u64, &bytes: ptr, len: u64) -> i32\n\
         @extern sa_cookie_set_expires(handle: u64, unix: i64) -> i32\n\
         @extern sa_cookie_set_max_age(handle: u64, secs: i64) -> i32\n\
         @extern sa_cookie_clear_expiry(handle: u64) -> i32\n\
         @extern sa_cookie_set_secure(handle: u64, on: i32) -> i32\n\
         @extern sa_cookie_set_http_only(handle: u64, on: i32) -> i32\n\
         @extern sa_cookie_set_partitioned(handle: u64, on: i32) -> i32\n\
         @extern sa_cookie_set_same_site(handle: u64, mode: u32) -> i32\n\
         @extern sa_cookie_serialize(handle: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_serialize_pair(handle: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_is_expired(handle: u64, now: i64, &out_flag: ptr) -> i32\n\
         @extern sa_cookie_domain_match(&domain: ptr, domain_len: u64, &host: ptr, host_len: u64, &out_flag: ptr) -> i32\n\
         @extern sa_cookie_path_match(&cookie_path: ptr, cookie_path_len: u64, &request_path: ptr, request_path_len: u64, &out_flag: ptr) -> i32\n\
         @extern sa_cookie_header_pair_count(&bytes: ptr, len: u64, &out_count: ptr) -> i32\n\
         @extern sa_cookie_header_pair_at(&bytes: ptr, len: u64, index: u64) -> u64\n\
         @const FULL = utf8:\"SID=31d4d96e407aad42; Domain=example.com; Path=/; Expires=Sun, 06 Nov 1994 08:49:37 GMT; Max-Age=3600; Secure; HttpOnly; SameSite=Lax; Partitioned\"\n\
         @const BAD1 = utf8:\"noequalsign\"\n\
         @const BAD2 = utf8:\"=value\"\n\
         @const BAD3 = utf8:\"na me=value\"\n\
         @const BAD4 = utf8:\"a=va lue\"\n\
         @const BAD5 = utf8:\"a=va,lue\"\n\
         @const QUOTED = utf8:\"pref=\\\"dark-mode\\\"; Comment=hello; Version=1; X-Custom=yes\"\n\
         @const BADATTRS = utf8:\"x=1; Expires=garbage; Max-Age=abc; SameSite=Weird; Path=relative; Domain=bad_domain!; Secure\"\n\
         @const DOMNORM = utf8:\"y=2; Domain=.EXAMPLE.com\"\n\
         @const THEME = utf8:\"theme\"\n\
         @const DARK = utf8:\"dark\"\n\
         @const EXDOM = utf8:\"Example.COM\"\n\
         @const APPPATH = utf8:\"/app\"\n\
         @const RELPATH = utf8:\"app\"\n\
         @const BADNAME = utf8:\"a b\"\n\
         @const ONE = utf8:\"1\"\n\
         @const EMPTYNAME = utf8:\"e\"\n\
         @const DOM1 = utf8:\"example.com\"\n\
         @const HOST1 = utf8:\"www.example.com\"\n\
         @const HOST2 = utf8:\"badexample.com\"\n\
         @const DOMIP = utf8:\"0.0.1\"\n\
         @const HOSTIP = utf8:\"127.0.0.1\"\n\
         @const DOMUP = utf8:\"EXAMPLE.com\"\n\
         @const HOSTUP = utf8:\"www.example.COM\"\n\
         @const PFOO = utf8:\"/foo\"\n\
         @const PFOOBAR = utf8:\"/foo/bar\"\n\
         @const PFOOBAR2 = utf8:\"/foobar\"\n\
         @const PFOOSLASH = utf8:\"/foo/\"\n\
         @const PSLASH = utf8:\"/\"\n\
         @const PANY = utf8:\"/anything\"\n\
         @const HDR = utf8:\"a=1; b=2; $Version=1; c=\"\n\
         @const HDRBAD = utf8:\"a=1; broken\"\n\
         @const RFC850 = utf8:\"z=9; Expires=Sunday, 06-Nov-94 08:49:37 GMT\"\n\
         @const ASCTIME = utf8:\"z=9; Expires=Sun Nov  6 08:49:37 1994\"\n\
         @const Y69 = utf8:\"z=9; Expires=Wed, 06 Nov 69 08:49:37 GMT\"\n\
         @const EPOCHSER = utf8:\"theme=dark; Domain=example.com; Path=/app; Expires=Thu, 01 Jan 1970 00:00:00 GMT; Secure; SameSite=Strict\"\n\
         @const DOTDOM = utf8:\".example.com\"\n\
         @const BIGMA = utf8:\"a=1; Max-Age=99999999999999999999\"\n\
         @const SSNONE = utf8:\"a=1; SameSite=None; Secure\"\n\
         @const NEGSER = utf8:\"e=1; Expires=Wed, 31 Dec 1969 23:59:59 GMT\"\n\
         @const THEMESER = utf8:\"theme=dark; Domain=example.com; Path=/app; Secure; SameSite=Strict\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
         L_E:\n\
             q = ptr_add p, idx\n\
             v = load q+0 as u8\n\
             !q\n\
             !idx\n\
             !p\n\
             c = call @chk(v, want)\n\
             !v\n\
             !want\n\
             return c\n\
         @ffi_wrapper main() -> i32:\n\
         L_E:\n\
             cnt = 0 as i64\n\
             slot = alloc 16\n\
             slot2 = alloc 16\n\
             slot3 = alloc 16\n\
             h = call @sa_cookie_parse_set_cookie(&FULL, 146)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_name(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 83)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 2, 68)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_value(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 16)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 51)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 15, 50)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_domain(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 11)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 101)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 10, 109)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_path(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 47)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_expires(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 784111777)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_max_age(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 3600)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_flags(h, &slot, &slot2, &slot3)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot3+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_same_site(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_is_host_only(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_serialize(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 146)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 83)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 20, 59)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 145, 100)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 50, 69)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 84, 71)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_serialize_pair(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 20)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 3, 61)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_is_expired(h, 784111776, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_is_expired(h, 784111777, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_last_error(&slot, &slot2)\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 2)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_name(h, &slot, &slot2)\n\
             c = call @chk(v, 2)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&BAD1, 11)\n\
             v = eq h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&BAD2, 6)\n\
             v = eq h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&BAD3, 11)\n\
             v = eq h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&BAD4, 8)\n\
             v = eq h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&BAD5, 8)\n\
             v = eq h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             v = call @sa_cookie_last_error(&slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 32)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 99)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             h = call @sa_cookie_parse_set_cookie(&QUOTED, 56)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_value(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 9)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 100)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 8, 101)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_domain(h, &slot, &slot2)\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_expires(h, &slot)\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_is_host_only(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_serialize_pair(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 14)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&BADATTRS, 92)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_expires(h, &slot)\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_max_age(h, &slot)\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_same_site(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_path(h, &slot, &slot2)\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_domain(h, &slot, &slot2)\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_flags(h, &slot, &slot2, &slot3)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&DOMNORM, 24)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_domain(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 11)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 101)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_is_host_only(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_new(&THEME, 5, &DARK, 4)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_domain(h, &EXDOM, 11)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_path(h, &APPPATH, 4)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_secure(h, 1)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_same_site(h, 2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_path(h, &RELPATH, 3)\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_same_site(h, 9)\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_domain(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 11)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 101)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_serialize(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 66)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 60, 83)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 65, 116)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_set_expires(h, 0)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_serialize(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 105)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 51, 84)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 63, 49)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_clear_expiry(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_expires(h, &slot)\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_max_age(h, -5)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_max_age(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, -5)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_http_only(h, 1)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_partitioned(h, 1)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_secure(h, 0)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_flags(h, &slot, &slot2, &slot3)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot3+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_new(&BADNAME, 3, &ONE, 1)\n\
             v = eq h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             v = call @sa_cookie_last_error(&slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 27)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             h = call @sa_cookie_new(&EMPTYNAME, 1, &BADNAME, 3)\n\
             v = eq h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             v = call @sa_cookie_last_error(&slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 28)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             h = call @sa_cookie_new(&EMPTYNAME, 1, &ONE, 0)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_serialize_pair(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 2)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 1, 61)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             v = call @sa_cookie_set_secure(999999, 1)\n\
             c = call @chk(v, 2)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_serialize(0, &slot, &slot2)\n\
             c = call @chk(v, 2)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_expires(0, &slot)\n\
             c = call @chk(v, 2)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_domain_match(&DOM1, 11, &HOST1, 15, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_domain_match(&DOM1, 11, &DOM1, 11, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_domain_match(&DOM1, 11, &HOST2, 14, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_domain_match(&DOMIP, 5, &HOSTIP, 9, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_domain_match(&DOMUP, 11, &HOSTUP, 15, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_path_match(&PFOO, 4, &PFOO, 4, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_path_match(&PFOO, 4, &PFOOBAR, 8, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_path_match(&PFOO, 4, &PFOOBAR2, 7, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_path_match(&PFOOSLASH, 5, &PFOOBAR, 8, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_path_match(&PSLASH, 1, &PANY, 9, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_path_match(&PFOO, 4, &PANY, 0, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_header_pair_count(&HDR, 24, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 4)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             h = call @sa_cookie_header_pair_at(&HDR, 24, 1)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_name(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 98)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_value(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 0, 50)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_header_pair_at(&HDR, 24, 9)\n\
             v = eq h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             v = call @sa_cookie_header_pair_count(&HDRBAD, 11, &slot)\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_header_pair_count(&HDR, 0, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             h = call @sa_cookie_header_pair_at(&HDRBAD, 11, 1)\n\
             v = eq h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             v = call @sa_cookie_last_error(&slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 34)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             h = call @sa_cookie_parse_set_cookie(&RFC850, 43)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_expires(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 784111777)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&ASCTIME, 37)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_expires(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 784111777)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&Y69, 40)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_expires(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 3150953377)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             v = call @sa_cookie_domain_match(&DOTDOM, 12, &HOST1, 15, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             h = call @sa_cookie_parse_set_cookie(&BIGMA, 33)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_max_age(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i64\n\
             c = call @chk(v, 4611686018427387904)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_parse_set_cookie(&SSNONE, 26)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_same_site(h, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 3)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_serialize(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 26)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 25, 101)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             h = call @sa_cookie_new(&EMPTYNAME, 1, &ONE, 1)\n\
             v = ne h, 0\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_set_expires(h, -1)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_serialize(h, &slot, &slot2)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot2+0 as i64\n\
             c = call @chk(v, 42)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             op = load slot+0 as ptr\n\
             c = call @chkb(&op, 13, 87)\n\
             cnt = add cnt, c\n\
             !c\n\
             c = call @chkb(&op, 25, 49)\n\
             cnt = add cnt, c\n\
             !c\n\
             !op\n\
             v = call @sa_cookie_is_expired(h, -1, &slot)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = load slot+0 as i32\n\
             c = call @chk(v, 1)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             v = call @sa_cookie_free(h)\n\
             c = call @chk(v, 0)\n\
             cnt = add cnt, c\n\
             !c\n\
             !v\n\
             !h\n\
             !slot\n\
             !slot2\n\
             !slot3\n\
             ok = eq cnt, 202\n\
             !cnt\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             call @sa_print_bytes(&OK_MSG, 3)\n\
             return 0\n\
         L_N:\n\
             !ok\n\
             call @sa_print_bytes(&ERR_MSG, 4)\n\
             return 1\n",
         0, "ok\n");
        ("cookie_jar",
         prelude ^
         "@extern sa_cookie_free(handle: u64) -> i32\n\
         @extern sa_cookie_name(handle: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_domain(handle: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_path(handle: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_max_age(handle: u64, &out_secs: ptr) -> i32\n\
         @extern sa_cookie_is_host_only(handle: u64, &out_flag: ptr) -> i32\n\
         @extern sa_cookie_last_error(&out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_jar_new() -> u64\n\
         @extern sa_cookie_jar_free(jar: u64) -> i32\n\
         @extern sa_cookie_jar_set_policy(jar: u64, policy: u32) -> i32\n\
         @extern sa_cookie_jar_policy(jar: u64, &out_policy: ptr) -> i32\n\
         @extern sa_cookie_jar_store(jar: u64, &url: ptr, url_len: u64, &set_cookie: ptr, set_cookie_len: u64, now: i64, &out_result: ptr) -> i32\n\
         @extern sa_cookie_jar_header(jar: u64, &url: ptr, url_len: u64, now: i64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_jar_count(jar: u64, &out_count: ptr) -> i32\n\
         @extern sa_cookie_jar_at(jar: u64, index: u64) -> u64\n\
         @extern sa_cookie_jar_clear(jar: u64) -> i32\n\
         @extern sa_cookie_jar_evict_expired(jar: u64, now: i64, &out_removed: ptr) -> i32\n\
         @extern sa_cookie_jar_save(jar: u64, &path: ptr, path_len: u64) -> i32\n\
         @extern sa_cookie_jar_load(jar: u64, &path: ptr, path_len: u64, &out_loaded: ptr) -> i32\n\
         @extern sa_cookie_jar_request_header(jar: u64, &url: ptr, url_len: u64, &out_ptr: ptr, &out_len: ptr) -> i32\n\
         @extern sa_cookie_jar_store_response(jar: u64, &url: ptr, url_len: u64, &set_cookie: ptr, set_cookie_len: u64) -> i32\n\
         @extern sa_fs_file_open(&path: ptr, path_len: u64, flags: u32) -> i32\n\
         @extern sa_fs_file_write_all(file: u64, &buf: ptr, len: u64) -> i32\n\
         @extern sa_fs_file_close(file: u64) -> i32\n\
         @const U_SUB = utf8:\"http://sub.example.com/\"\n\
         @const U_EX = utf8:\"http://example.com/\"\n\
         @const U_OTHER = utf8:\"http://other.example.com/\"\n\
         @const U_EX_HTTPS = utf8:\"https://example.com/\"\n\
         @const U_LOCAL = utf8:\"http://localhost:8080/\"\n\
         @const U_LOCAL2 = utf8:\"http://localhost/\"\n\
         @const U_FOOBAR = utf8:\"http://example.com/foo/bar\"\n\
         @const U_FOO = utf8:\"http://example.com/foo\"\n\
         @const U_FOOBAR2 = utf8:\"http://example.com/foobar\"\n\
         @const U_IP = utf8:\"http://127.0.0.1/\"\n\
         @const U_BAD = utf8:\"example.com/\"\n\
         @const U_SUB_FOO = utf8:\"https://sub.example.com/foo/bar\"\n\
         @const U_EX_FOOX = utf8:\"https://example.com/foo/x\"\n\
         @const U_V6 = utf8:\"http://[::1]/\"\n\
         @const U_OTHER_HTTPS = utf8:\"https://other.example/\"\n\
         @const SC_WIDE = utf8:\"wide=1; Domain=example.com\"\n\
         @const SC_NARROW = utf8:\"narrow=1\"\n\
         @const SC_BADDOM = utf8:\"bad=1; Domain=other.com\"\n\
         @const SC_IPDOM = utf8:\"ip=1; Domain=0.0.1\"\n\
         @const SC_SECURE = utf8:\"s=1; Secure\"\n\
         @const SC_LOCAL = utf8:\"l=1; Secure\"\n\
         @const SC_DEEP = utf8:\"deep=1\"\n\
         @const SC_ROOT = utf8:\"root=1; Path=/\"\n\
         @const SC_MID = utf8:\"mid=1; Path=/foo\"\n\
         @const SC_TEMP = utf8:\"temp=1; Max-Age=10\"\n\
         @const SC_GONE = utf8:\"gone=1\"\n\
         @const SC_GONE_DEL = utf8:\"gone=; Max-Age=0\"\n\
         @const SC_GHOST = utf8:\"ghost=1; Expires=Sun, 06 Nov 1994 08:49:37 GMT\"\n\
         @const SC_MIX = utf8:\"mix=1; Expires=Sun, 06 Nov 1994 08:49:37 GMT; Max-Age=3600\"\n\
         @const SC_A1 = utf8:\"a=1; Path=/\"\n\
         @const SC_B1 = utf8:\"b=1; Path=/\"\n\
         @const SC_A2 = utf8:\"a=2; Path=/\"\n\
         @const SC_E = utf8:\"e=1; Max-Age=5\"\n\
         @const SC_X = utf8:\"x=1\"\n\
         @const SC_W = utf8:\"w=1; Domain=example.com\"\n\
         @const SC_SID = utf8:\"sid=abc; Domain=example.com; Path=/; Expires=Sun, 06 Nov 1994 08:49:37 GMT; HttpOnly\"\n\
         @const SC_HOST1 = utf8:\"host1=v1\"\n\
         @const SC_SEC = utf8:\"sec=s3cr3t; Secure; Max-Age=100000\"\n\
         @const SC_PLAIN = utf8:\"plain=p; Domain=example.com\"\n\
         @const SC_LIVE = utf8:\"live=1; Max-Age=100000\"\n\
         @const SC_BAD = utf8:\"noequalsign\"\n\
         @const SC_V6 = utf8:\"v6=1; Secure\"\n\
         @const P_SAVE = utf8:\"/tmp/ocaml_sci_cookie_jar_test.txt\"\n\
         @const P_SAVE2 = utf8:\"/tmp/ocaml_sci_cookie_jar_test2.txt\"\n\
         @const P_BAD = utf8:\"/tmp/ocaml_sci_cookie_jar_bad.txt\"\n\
         @const P_MISSING = utf8:\"/tmp/ocaml_sci_cookie_jar_missing.txt\"\n\
         @const P_NODIR = utf8:\"/tmp/ocaml_sci_no_such_dir_xyz/f.txt\"\n\
         @const BADFILE = utf8:\"example.com\\tTRUE\\t/\\tFALSE\\t0\\tok\\t1\\nbroken\\tline\\n\"\n\
         @const WIDE = utf8:\"wide\"\n\
         @const EXDOM = utf8:\"example.com\"\n\
         @const SUBDOM = utf8:\"sub.example.com\"\n\
         @const FOOPATH = utf8:\"/foo\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
             ok = eq v, want\n\
             !v\n\
             !want\n\
             br ok -> L_Y, L_N\n\
         L_Y:\n\
             !ok\n\
             return 1\n\
         L_N:\n\
             !ok\n\
             return 0\n\
         @chkb(&p: ptr, idx: i64, want: i64) -> i64:\n\
         L_E:\n\
             q = ptr_add p, idx\n\
             v = load q+0 as u8\n\
             !q\n\
             !idx\n\
             !p\n\
             c = call @chk(v, want)\n\
             !v\n\
             !want\n\
             return c\n\
         @ffi_wrapper main() -> i32:\n\
         L_E:\n\
                      cnt = 0 as i64\n\
                      slot = alloc 16\n\
                      slot2 = alloc 16\n\
                      slot3 = alloc 16\n\
                      j1 = call @sa_cookie_jar_new()\n\
                      v = ne j1, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_policy(j1, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_count(j1, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j1, &U_EX, 19, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j1, &U_SUB, 23, &SC_WIDE, 26, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j1, &U_EX, 19, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 6)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 119)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 5, 49)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_header(j1, &U_OTHER, 25, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 6)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 119)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_store(j1, &U_SUB, 23, &SC_NARROW, 8, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j1, &U_EX, 19, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 6)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 119)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_header(j1, &U_SUB, 23, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 16)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 6, 59)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 8, 110)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 15, 49)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_store(j1, &U_EX, 19, &SC_BADDOM, 23, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j1, &U_IP, 17, &SC_IPDOM, 18, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_count(j1, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 2)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      h = call @sa_cookie_jar_at(j1, 0)\n\
                      v = ne h, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_name(h, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 119)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 3, 101)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_is_host_only(h, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_domain(h, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 11)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 101)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 10, 109)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_free(h)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !h\n\
                      h = call @sa_cookie_jar_at(j1, 1)\n\
                      v = ne h, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_is_host_only(h, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_domain(h, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 15)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 115)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 14, 109)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_max_age(h, &slot)\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_free(h)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !h\n\
                      h = call @sa_cookie_jar_at(j1, 7)\n\
                      v = eq h, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !h\n\
                      v = call @sa_cookie_jar_store(j1, &U_BAD, 12, &SC_X, 3, 1000, &slot)\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j1, &U_EX, 19, &SC_BAD, 11, 1000, &slot)\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j1, &U_BAD, 12, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_count(999999, &slot)\n\
                      c = call @chk(v, 2)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_free(999999)\n\
                      c = call @chk(v, 2)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_free(j1)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j1\n\
                      j2 = call @sa_cookie_jar_new()\n\
                      v = ne j2, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j2, &U_EX, 19, &SC_SECURE, 11, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j2, &U_EX_HTTPS, 20, &SC_SECURE, 11, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j2, &U_EX, 19, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j2, &U_EX_HTTPS, 20, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 115)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 2, 49)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_store(j2, &U_LOCAL, 22, &SC_LOCAL, 11, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j2, &U_LOCAL2, 17, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 108)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_free(j2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j2\n\
                      j3 = call @sa_cookie_jar_new()\n\
                      v = ne j3, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j3, &U_FOOBAR, 26, &SC_DEEP, 6, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j3, &U_EX, 19, &SC_ROOT, 14, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j3, &U_FOO, 22, &SC_MID, 16, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j3, &U_FOOBAR, 26, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 21)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 100)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 8, 109)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 15, 114)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 20, 49)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_header(j3, &U_FOOBAR2, 25, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 6)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 114)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_header(j3, &U_EX, 19, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 6)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 114)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      h = call @sa_cookie_jar_at(j3, 0)\n\
                      v = ne h, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_path(h, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 47)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 3, 111)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_free(h)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !h\n\
                      v = call @sa_cookie_jar_free(j3)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j3\n\
                      j4 = call @sa_cookie_jar_new()\n\
                      v = ne j4, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j4, &U_EX_HTTPS, 20, &SC_TEMP, 18, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j4, &U_EX_HTTPS, 20, 1009, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 6)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 116)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_header(j4, &U_EX_HTTPS, 20, 1010, &slot, &slot2)\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_count(j4, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j4, &U_EX_HTTPS, 20, &SC_GONE, 6, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j4, &U_EX_HTTPS, 20, &SC_GONE_DEL, 16, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 2)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j4, &U_EX_HTTPS, 20, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j4, &U_EX_HTTPS, 20, &SC_GHOST, 46, 800000000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j4, &U_EX_HTTPS, 20, &SC_MIX, 58, 800000000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j4, &U_EX_HTTPS, 20, 800000100, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 5)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 109)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_evict_expired(j4, 800004000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j4, &U_EX_HTTPS, 20, &SC_A1, 11, 2000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j4, &U_EX_HTTPS, 20, &SC_B1, 11, 2000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j4, &U_EX_HTTPS, 20, &SC_A2, 11, 2000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j4, &U_EX_HTTPS, 20, 2000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 8)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 97)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 2, 50)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 5, 98)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_count(j4, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 2)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j4, &U_EX_HTTPS, 20, &SC_E, 14, 2000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_evict_expired(j4, 2006, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_clear(j4)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_count(j4, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_free(j4)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j4\n\
                      j5 = call @sa_cookie_jar_new()\n\
                      v = ne j5, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_set_policy(j5, 1)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_policy(j5, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j5, &U_EX, 19, &SC_X, 3, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_count(j5, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_free(j5)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j5\n\
                      j6 = call @sa_cookie_jar_new()\n\
                      v = ne j6, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_set_policy(j6, 2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_policy(j6, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 2)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_set_policy(j6, 9)\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_set_policy(999999, 0)\n\
                      c = call @chk(v, 2)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j6, &U_SUB, 23, &SC_W, 23, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j6, &U_EX, 19, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j6, &U_SUB, 23, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 119)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_free(j6)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j6\n\
                      j7 = call @sa_cookie_jar_new()\n\
                      v = ne j7, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j7, &U_EX, 19, &SC_SID, 84, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j7, &U_SUB, 23, &SC_HOST1, 8, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j7, &U_SUB_FOO, 31, &SC_SEC, 34, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j7, &U_EX, 19, &SC_PLAIN, 27, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_count(j7, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_save(j7, &P_SAVE, 34)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_save(j7, &P_NODIR, 36)\n\
                      c = call @chk(v, 6)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_save(j7, &P_SAVE, 0)\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      j8 = call @sa_cookie_jar_new()\n\
                      v = ne j8, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_load(j8, &P_SAVE, 34, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_count(j8, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j8, &U_EX_FOOX, 25, 2000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 16)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 115)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 9, 112)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 15, 112)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_header(j8, &U_SUB, 23, 2000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 26)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 115)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 9, 104)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 19, 112)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 25, 112)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_save(j8, &P_SAVE2, 35)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      j9 = call @sa_cookie_jar_new()\n\
                      v = ne j9, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_load(j9, &P_SAVE2, 35, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j9, &U_SUB, 23, 2000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 26)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 115)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 25, 112)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      fd = call @sa_fs_file_open(&P_BAD, 33, 14)\n\
                      v = gt fd, 999999\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_fs_file_write_all(fd, &BADFILE, 44)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_fs_file_close(fd)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !fd\n\
                      j10 = call @sa_cookie_jar_new()\n\
                      v = ne j10, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_load(j10, &P_BAD, 33, &slot)\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_count(j10, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i64\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_last_error(&slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 44)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_load(j10, &P_MISSING, 37, &slot)\n\
                      c = call @chk(v, 6)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_free(j7)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j7\n\
                      v = call @sa_cookie_jar_free(j8)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j8\n\
                      v = call @sa_cookie_jar_free(j9)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j9\n\
                      v = call @sa_cookie_jar_free(j10)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j10\n\
                      j11 = call @sa_cookie_jar_new()\n\
                      v = ne j11, 0\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store_response(j11, &U_EX_HTTPS, 20, &SC_LIVE, 22)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_request_header(j11, &U_EX_HTTPS, 20, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 6)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 108)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 5, 49)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_request_header(j11, &U_OTHER_HTTPS, 22, &slot, &slot2)\n\
                      c = call @chk(v, 3)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store_response(j11, &U_EX_HTTPS, 20, &SC_BAD, 11)\n\
                      c = call @chk(v, 1)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_store(j11, &U_V6, 13, &SC_V6, 12, 1000, &slot)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot+0 as i32\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = call @sa_cookie_jar_header(j11, &U_V6, 13, 1000, &slot, &slot2)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      v = load slot2+0 as i64\n\
                      c = call @chk(v, 4)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      op = load slot+0 as ptr\n\
                      c = call @chkb(&op, 0, 118)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      c = call @chkb(&op, 3, 49)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !op\n\
                      v = call @sa_cookie_jar_free(j11)\n\
                      c = call @chk(v, 0)\n\
                      cnt = add cnt, c\n\
                      !c\n\
                      !v\n\
                      !j11\n\
                      !slot\n\
                      !slot2\n\
                      !slot3\n\
                      ok = eq cnt, 239\n\
                      !cnt\n\
                      br ok -> L_Y, L_N\n\
                  L_Y:\n\
                      !ok\n\
                      call @sa_print_bytes(&OK_MSG, 3)\n\
                      return 0\n\
                  L_N:\n\
                      !ok\n\
                      call @sa_print_bytes(&ERR_MSG, 4)\n\
                      return 1\n",
         0, "ok\n");
        ("toml", toml_src, 0, "ok\n");
        ("toml2", toml2_src, 0, "ok\n");
        ("yaml", yaml_src, 0, "ok\n");
        ("yaml2", yaml2_src, 0, "ok\n");
    ("x509", x509_src, 0, "ok\n");
    ("edimp", edimp_src, 0, "ok\n");
    ("p256", p256_src, 0, "ok\n");
    ("ecverify", ecverify_src, 0, "ok\n");
    ("ecsign", ecsign_src, 0, "ok\n");
    ("edsign", edsign_src, 0, "ok\n");
    ("aesgcm", aesgcm_src, 0, "ok\n");
    ("rsajwk", rsajwk_src, 0, "ok\n");
    ("rsaverify", rsaverify_src, 0, "ok\n");
    ("rsasign", rsasign_src, 0, "ok\n");
    ("rsaoaep", rsaoaep_src, 0, "ok\n");
    ("rsakeygen", rsakeygen_src, 0, "ok\n");
    ("httpfetch", httpfetch_src, 0, "ok\n");
    ("httpjoined", httpjoined_src, 0, "ok\n");
    ("httpasync", httpasync_src, 0, "ok\n");
    ("httpws", httpws_src, 0, "ok\n");
    ("httpclientvar", httpclientvar_src, 0, "ok\n");
    ("httpv2", httpv2_src, 0, "ok\n");
    ("httpwsv2", httpwsv2_src, 0, "ok\n");
    ("httpwsunix", httpwsunix_src, 0, "ok\n");
    ("httpsse", httpsse_src, 0, "ok\n");
    ("httpsrv2", httpsrv2_src, 0, "ok\n");
    ("httpsrvresp2", httpsrvresp2_src, 0, "ok\n");
    ("httpsrvpeer", httpsrvpeer_src, 0, "ok\n");
    ("httpsrvws", httpsrvws_src, 0, "ok\n");
    ("httpsseturn", httpsseturn_src, 0, "ok\n");
    ("httpsrvserve", httpsrvserve_src, 0, "ok\n");
    ("netlegacy2", netlegacy2_src, 0, "ok\n");
    (* wsclient ASM pending ASM tls/wss unit *)
    ("http2settings", http2settings_src, 0, "{\"headerTableSize\":4096,\"initialWindowSize\":65535,\"enablePush\":false,\"customSettings\":{\"99\":7}}{\"preface\":true,\"clientSettings\":{\"maxConcurrentStreams\":100},\"clientSettingsBytes\":6,\"serverSettingsBytes\":24,\"outboundBytes\":42,\"frames\":[\"SETTINGS\",\"SETTINGS_ACK\"]}ok\n");
    ("netx", netx_src, 0, "ok\n");
    ("wslen", wslen_src, 0, "ok\n");
    ("unicode", unicode_src, 0, "ok\n");
    ("probe2", probe2_src, 0, "ok\n");
    ("probe3", probe3_src, 0, "ok\n");
    ("tlssrvctx", tlssrvctx_src, 0, "ok\n");
    ("tls_only", tls_only_src, 0, "ok\n");
    ("bcrypt", bcrypt_src, 0, "ok\n");
    ("netif", netif_src, 0, "ok\n");
    ("probe4", probe4_src, 0, "ok\n");
    ("probe5", probe5_src, 0, "ok\n");
        ("regex", regex_src, 0, "ok\n");
        ("jsonstream", jsonstream_src, 0, "ok\n");
        ("malformed", malformed_src, 0, "ok\n");
        ("tomlscalar", tomlscalar_src, 0, "ok\n");
        ("multipart", multipart_src, 0, "ok\n");
        ("iptime", iptime_src, 0, "ok\n");
        ("urlparse", url_src, 0, "ok\n");
        ("timep1", timep1_src, 0, "ok\n");
        ("ipp1", ipp1_src, 0, "ok\n");
        ("ipscope", scope_src, 0, "ok\n");
        ("ipnull", null_src, 0, "ok\n");
        ("bogus", bogus_src, 0, "ok\n");
        ("timep2", timep2_src, 0, "ok\n");
        ("iptrunc", trunc_src, 0, "ok\n");
        ("gate", gate_src, 0, "ok\n");
        ("b64url", b64url_src, 0, "ok\n");
        ("h2pure", h2pure_src, 0, "ok\n");
        ("tui", tui_src, 0, "ok\n");
        ("tls", tls_src, 0, "ok\n");
        ("peer", peer_src, 0, "ok\n");
        ("probe", probe_src, 0, "ok\n");
        ("small", small_src, 0, "ok\n");
        ("overlay", overlay_src, 0, "ok\n");
        ("pty", pty_src, 0, "ok\n");
        ("procpath", procpath_src, 0, "ok\n");
        ("sysfile", sysfile_src, 0, "ok\n");
        ]
    in
    List.iter
      (fun (name, src, want_code, want_out) ->
       (try
         let m = Compile.load_source ~filename:"<asm-test>" src in
         ignore (Compile.verify m);
         let fname = String.map (fun ch -> if ch = ' ' then '_' else ch) name in
         let spath = Filename.concat dir (fname ^ ".s") in
         let opath = Filename.concat dir (fname ^ ".o") in
         let bpath = Filename.concat dir (fname ^ ".bin") in
         let oc = open_out spath in
         output_string oc (Emit_asm.emit_asm m);
         close_out oc;
         let build =
           Sys.command (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
         in
         if build <> 0 then
           report ("asm e2e " ^ name) false "as/ld failed"
         else begin
           let ic = Unix.open_process_in (bpath ^ " 2>/dev/null") in
           let buf = Buffer.create 64 in
           (try
              while true do
                Buffer.add_channel buf ic 128
              done
            with End_of_file -> ());
           let status = Unix.close_process_in ic in
           let code =
             match status with
             | Unix.WEXITED c -> c
             | _ -> -1
           in
           report ("asm e2e " ^ name)
             (code = want_code && Buffer.contents buf = want_out)
             (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
         end
       with Trap.Trap_exn r ->
         report ("asm e2e " ^ name) false ("trap " ^ Trap.name r.Trap.trap)))
      cases
  end


let pg_mock_py = {|#!/usr/bin/env python3
import socket, struct, sys, hashlib, hmac, base64, os

mode = sys.argv[1]
srv = socket.socket(); srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
srv.bind(('127.0.0.1', 0)); srv.listen(8)
print(srv.getsockname()[1], flush=True)

def msg(c, kind, body=b''):
    c.sendall(kind + struct.pack('>I', len(body)+4) + body)
def cstr(s): return s.encode()+b'\0'
def readn(c, n):
    b=b''
    while len(b)<n:
        d=c.recv(n-len(b))
        if not d: raise EOFError
        b+=d
    return b
def readmsg(c):
    h=readn(c,5); ln=struct.unpack('>I',h[1:5])[0]
    return h[0:1], readn(c, ln-4)
def ready(c, txn=b'I'): msg(c,b'Z',txn)
def rowdesc(c, fields):
    body=struct.pack('>H',len(fields))
    for name,oid in fields:
        body+=cstr(name)+struct.pack('>IhIhih',0,0,oid,-1,-1,0)
    msg(c,b'T',body)
def datarow(c, cells):
    body=struct.pack('>H',len(cells))
    for v in cells:
        if v is None: body+=struct.pack('>i',-1)
        else: body+=struct.pack('>I',len(v))+v.encode()
    msg(c,b'D',body)
def err(c, code, message, detail=''):
    body=b'SERROR\0VERROR\0C'+cstr(code)+b'M'+cstr(message)
    if detail: body+=b'D'+cstr(detail)
    msg(c,b'E',body+b'\0')

while True:
    try: c,_=srv.accept()
    except KeyboardInterrupt: break
    try:
        ln=struct.unpack('>I',readn(c,4))[0]; body=readn(c,ln-4)
        assert struct.unpack('>I',body[:4])[0]==196608
        user='bear'; password='secret'
        if mode=='clear':
            msg(c,b'R',struct.pack('>I',3))
            k,b=readmsg(c); assert b==b'secret\0', b
        elif mode=='md5':
            salt=b'\x01\x02\x03\x04'
            msg(c,b'R',struct.pack('>I',5)+salt)
            inner=hashlib.md5((password+user).encode()).hexdigest()
            want='md5'+hashlib.md5(inner.encode()+salt).hexdigest()
            k,b=readmsg(c); assert b.decode().rstrip('\0')==want, (b,want)
        elif mode=='scram':
            msg(c,b'R',struct.pack('>I',10)+b'SCRAM-SHA-256\0\0')
            k,b=readmsg(c)
            mech,rest=b.split(b'\0',1); assert mech==b'SCRAM-SHA-256'
            flen=struct.unpack('>I',rest[:4])[0]; first=rest[4:4+flen].decode()
            assert first.startswith('n,,n=bear,r=')
            bare=first[3:]; cnonce=bare.split('r=')[1]
            snonce=cnonce+'ServerNonce123'
            salt=os.urandom(16); iters=4096
            sfirst=f"r={snonce},s={base64.b64encode(salt).decode()},i={iters}"
            msg(c,b'R',struct.pack('>I',11)+sfirst.encode())
            k,b=readmsg(c); final=b.decode()
            assert final.startswith(f"c=biws,r={snonce},p=")
            proof=base64.b64decode(final.split(',p=')[1])
            salted=hashlib.pbkdf2_hmac('sha256',password.encode(),salt,iters)
            ckey=hmac.new(salted,b'Client Key',hashlib.sha256).digest()
            skey=hashlib.sha256(ckey).digest()
            authmsg=f"{bare},{sfirst},c=biws,r={snonce}"
            csig=hmac.new(skey,authmsg.encode(),hashlib.sha256).digest()
            assert bytes(x^y for x,y in zip(proof,csig))==ckey
            servkey=hmac.new(salted,b'Server Key',hashlib.sha256).digest()
            ssig=hmac.new(servkey,authmsg.encode(),hashlib.sha256).digest()
            msg(c,b'R',struct.pack('>I',12)+('v='+base64.b64encode(ssig).decode()).encode())
        msg(c,b'R',struct.pack('>I',0))
        msg(c,b'S',cstr('server_version')+cstr('16.2'))
        msg(c,b'K',struct.pack('>II',123,456))
        ready(c)
        binds=[]; npar_saved=[0]
        while True:
            k,b=readmsg(c)
            if k==b'X': break
            elif k==b'Q':
                sql=b.rstrip(b'\0').decode()
                if 'bad' in sql:
                    err(c,'42601','syntax error at or near "bad"','detail here'); ready(c,b'E')
                elif sql.strip().upper().startswith('INSERT'):
                    msg(c,b'C',cstr('INSERT 0 3')); ready(c)
                elif 'empty' in sql:
                    msg(c,b'I'); ready(c)
                else:
                    rowdesc(c,[('id',23),('name',25),('flag',16),('score',701)])
                    datarow(c,['42','alice','t','2.5'])
                    datarow(c,['-7',None,'f','-0.25'])
                    msg(c,b'C',cstr('SELECT 2')); ready(c)
            elif k==b'P':
                parts=b.split(b'\0'); sql=parts[1].decode()
                import re; npar=len(set(re.findall(r'\$\d+',sql)))
                msg(c,b'1')
                # stash for describe via closure var
                npar_saved[0]=npar
            elif k==b'D':
                if b[:1]==b'S':
                    msg(c,b't',struct.pack('>H',npar_saved[0])+b''.join(struct.pack('>I',25) for _ in range(npar_saved[0])))
                    rowdesc(c,[('v',25)])
                else:
                    rowdesc(c,[('v',25)])
            elif k==b'B':
                # portal\0 stmt\0 fmtcount params...
                i=b.index(b'\0')+1; j=b.index(b'\0',i)+1
                nfmt=struct.unpack('>H',b[j:j+2])[0]; j+=2+2*nfmt
                npar=struct.unpack('>H',b[j:j+2])[0]; j+=2
                binds=[]; npar_saved=[0]
                for _ in range(npar):
                    ln=struct.unpack('>i',b[j:j+4])[0]; j+=4
                    if ln<0: binds.append(None)
                    else: binds.append(b[j:j+ln].decode()); j+=ln
                msg(c,b'2')
            elif k==b'E':
                for v in binds: datarow(c,[v])
                msg(c,b'C',cstr(f'SELECT {len(binds)}'))
            elif k==b'C':
                msg(c,b'3')
            elif k==b'S':
                ready(c)
            elif k==b'H':
                pass
            else:
                raise AssertionError(k)
    except (EOFError, ConnectionResetError, BrokenPipeError):
        pass
    finally:
        try: c.close()
        except Exception: pass
|}

let pg_src_template = {|
@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const PASS = utf8:"secret"
@const DB = utf8:"appdb"
@const SQL_SEL = utf8:"select id, name, flag, score from t"
@const SQL_INS = utf8:"insert into t values (1)"
@const SQL_BAD = utf8:"bad syntax"
@const SQL_PREP = utf8:"select $1, $2, $3, $4"
@const TXT = utf8:"hello"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_pg_connect(&host: ptr, host_len: u64, port: u32, &user: ptr, user_len: u64, &password: ptr, password_len: u64, &database: ptr, database_len: u64, timeout_ms: u32, ssl_mode: u32, &out_handle: ptr) -> i32
@extern sa_pg_close(handle: u64) -> i32
@extern sa_pg_server_version(handle: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_pg_txn_status(handle: u64, &out_status: ptr) -> i32
@extern sa_pg_last_sqlstate(handle: u64, &out: ptr) -> i32
@extern sa_pg_last_error(handle: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_pg_exec(handle: u64, &sql: ptr, sql_len: u64) -> i32
@extern sa_pg_prepare(handle: u64, &sql: ptr, sql_len: u64, &out_stmt: ptr) -> i32
@extern sa_pg_stmt_param_count(stmt: u64, &out_count: ptr) -> i32
@extern sa_pg_stmt_free(stmt: u64) -> i32
@extern sa_pg_bind_null(stmt: u64, index: u32) -> i32
@extern sa_pg_bind_text(stmt: u64, index: u32, &value: ptr, value_len: u64) -> i32
@extern sa_pg_bind_i64(stmt: u64, index: u32, value: i64) -> i32
@extern sa_pg_bind_bool(stmt: u64, index: u32, value: u32) -> i32
@extern sa_pg_execute(handle: u64, stmt: u64) -> i32
@extern sa_pg_result_rows(handle: u64, &out_rows: ptr) -> i32
@extern sa_pg_result_cols(handle: u64, &out_cols: ptr) -> i32
@extern sa_pg_col_name(handle: u64, col: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_pg_col_type_oid(handle: u64, col: u64, &out_oid: ptr) -> i32
@extern sa_pg_cell_is_null(handle: u64, row: u64, col: u64, &out_is_null: ptr) -> i32
@extern sa_pg_cell_len(handle: u64, row: u64, col: u64, &out_len: ptr) -> i32
@extern sa_pg_cell_copy(handle: u64, row: u64, col: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_pg_cell_i64(handle: u64, row: u64, col: u64, &out_value: ptr) -> i32
@extern sa_pg_cell_f64(handle: u64, row: u64, col: u64, &out_value: ptr) -> i32
@extern sa_pg_cell_bool(handle: u64, row: u64, col: u64, &out_value: ptr) -> i32
@extern sa_pg_rows_affected(handle: u64, &out_count: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 64
    buf = alloc 64
    store slot+0, 77 as i64
    r = call @sa_pg_connect(&HOST, 9, PORT_PLACEHOLDER, &USER, 4, &PASS, 6, &DB, 5, 5000, 0, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    h = load slot+0 as u64
    r = call @sa_pg_server_version(h, &buf, 64, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as u64
    c = call @chk(v, 4)
    cnt = add cnt, c
    !c
    r = call @sa_pg_txn_status(h, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    r = call @sa_pg_exec(h, &SQL_SEL, 35)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_pg_result_rows(h, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    r = call @sa_pg_result_cols(h, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 4)
    cnt = add cnt, c
    !c
    r = call @sa_pg_cell_i64(h, 0, 0, &slot)
    v = load slot+0 as i64
    c = call @chk(v, 42)
    cnt = add cnt, c
    !c
    r = call @sa_pg_cell_copy(h, 0, 1, &buf, 64, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 5)
    cnt = add cnt, c
    !c
    r = call @sa_pg_cell_is_null(h, 1, 1, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    r = call @sa_pg_cell_bool(h, 0, 2, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    r = call @sa_pg_col_type_oid(h, 3, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 701)
    cnt = add cnt, c
    !c
    r = call @sa_pg_col_name(h, 1, &buf, 64, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 4)
    cnt = add cnt, c
    !c
    r = call @sa_pg_rows_affected(h, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    r = call @sa_pg_exec(h, &SQL_INS, 24)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_pg_rows_affected(h, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    r = call @sa_pg_exec(h, &SQL_BAD, 10)
    c = call @chk(r, 12)
    cnt = add cnt, c
    !c
    r = call @sa_pg_last_sqlstate(h, &buf)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    b0 = load buf+0 as u8
    c = call @chk(b0, 52)
    cnt = add cnt, c
    !c
    r = call @sa_pg_last_error(h, &buf, 64, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 29)
    cnt = add cnt, c
    !c
    r = call @sa_pg_prepare(h, &SQL_PREP, 21, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    stmt = load slot+0 as u64
    r = call @sa_pg_stmt_param_count(stmt, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 4)
    cnt = add cnt, c
    !c
    r = call @sa_pg_bind_text(stmt, 1, &TXT, 5)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_pg_bind_i64(stmt, 2, -99)
    r = call @sa_pg_bind_bool(stmt, 3, 1)
    r = call @sa_pg_bind_null(stmt, 4)
    r = call @sa_pg_bind_text(stmt, 5, &TXT, 5)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    r = call @sa_pg_execute(h, stmt)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_pg_result_rows(h, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 4)
    cnt = add cnt, c
    !c
    r = call @sa_pg_cell_copy(h, 0, 0, &buf, 64, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 5)
    cnt = add cnt, c
    !c
    r = call @sa_pg_cell_i64(h, 1, 0, &slot)
    v = load slot+0 as i64
    c = call @chk(v, -99)
    cnt = add cnt, c
    !c
    store slot+0, 0 as i64
    r = call @sa_pg_cell_is_null(h, 3, 0, &slot)
    v = load slot+0 as u64
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    r = call @sa_pg_stmt_free(stmt)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_pg_close(h)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_pg_close(h)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    r = call @sa_pg_connect(&HOST, 9, PORT_PLACEHOLDER, &USER, 4, &PASS, 6, &DB, 5, 5000, 1, &slot)
    c = call @chk(r, 8)
    cnt = add cnt, c
    !c
    done = eq cnt, 33
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

let test_pg () =
  List.iter
    (fun mode ->
       let dir = Filename.temp_file "pgmock" "" in
       Sys.remove dir;
       Unix.mkdir dir 0o755;
       let script = Filename.concat dir "mock.py" in
       let oc = open_out script in
       output_string oc pg_mock_py;
       close_out oc;
       let (rd, wr) = Unix.pipe () in
       let pid =
         Unix.create_process "python3" [| "python3"; script; mode |]
           Unix.stdin wr Unix.stderr
       in
       Unix.close wr;
       let ic = Unix.in_channel_of_descr rd in
       let port = (try input_line ic with _ -> "0") in
       let src =
         let buf = Buffer.create (String.length pg_src_template) in
         let rec go i =
           if i < String.length pg_src_template then begin
             if i + 16 <= String.length pg_src_template
                && String.sub pg_src_template i 16 = "PORT_PLACEHOLDER"
             then begin
               Buffer.add_string buf port;
               go (i + 16)
             end
             else begin
               Buffer.add_char buf pg_src_template.[i];
               go (i + 1)
             end
           end
         in
         go 0;
         Buffer.contents buf
       in
       (try expect_run ("pg interp " ^ mode) src 0 "ok\n"
        with e ->
          report ("pg interp " ^ mode) false (Printexc.to_string e));
       (try
          let m = Compile.load_source ~filename:"<pg-asm-test>" src in
          ignore (Compile.verify m);
          let spath = Filename.concat dir "pg.s" in
          let opath = Filename.concat dir "pg.o" in
          let bpath = Filename.concat dir "pg.bin" in
          let oc = open_out spath in
          output_string oc (Emit_asm.emit_asm m);
          close_out oc;
          let build =
            Sys.command (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
          in
          if build <> 0 then report ("pg asm " ^ mode) false "as/ld failed"
          else begin
            let ic = Unix.open_process_in (bpath ^ " 2>/dev/null") in
            let buf = Buffer.create 64 in
            (try while true do Buffer.add_channel buf ic 128 done
             with End_of_file -> ());
            let status = Unix.close_process_in ic in
            let code = match status with Unix.WEXITED c -> c | _ -> -1 in
            report ("pg asm " ^ mode)
              (code = 0 && Buffer.contents buf = "ok\n")
              (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
          end
        with e -> report ("pg asm " ^ mode) false (Printexc.to_string e));
   
    (try Unix.kill pid Sys.sigkill with _ -> ());
       (try ignore (Unix.waitpid [] pid) with _ -> ());
       (try close_in ic with _ -> ()))
    [ "trust"; "clear"; "md5"; "scram" ]

let my_mock_py = {|#!/usr/bin/env python3
import socket, struct, sys, hashlib
mode=sys.argv[1]  # native | caching | switch | fullauth | badplugin
salt=b'12345678abcdefgh1234'[:20]
caps=0x1|0x4|0x8|0x200|0x2000|0x8000|0x80000
def pkt(seq,payload):
    return struct.pack('<I',len(payload))[:3]+bytes([seq&0xff])+payload
def read_pkt(c):
    hdr=b''
    while len(hdr)<4:
        d=c.recv(4-len(hdr))
        if not d: raise EOFError
        hdr+=d
    ln=hdr[0]|hdr[1]<<8|hdr[2]<<16; seq=hdr[3]
    body=b''
    while len(body)<ln:
        d=c.recv(ln-len(body))
        if not d: raise EOFError
        body+=d
    return seq,body
def lenenc(n):
    if n<251: return bytes([n])
    if n<65536: return b'\xfc'+struct.pack('<H',n)
    if n<16777216: return b'\xfd'+struct.pack('<I',n)[:3]
    return b'\xfe'+struct.pack('<Q',n)
def lenstr(s):
    if isinstance(s,str): s=s.encode()
    return lenenc(len(s))+s
def coldef(name,typ,flags=0):
    return lenstr('def')+lenstr('')+lenstr('')+lenstr('')+lenstr(name)+lenstr('')+b'\x0c'+struct.pack('<H',45)+struct.pack('<I',255)+bytes([typ])+struct.pack('<H',flags)+b'\x00\x00\x00'
def ok(affected=0,insert=0,status=2,warn=0):
    return b'\x00'+lenenc(affected)+lenenc(insert)+struct.pack('<HH',status,warn)
def eof(status=2,warn=0):
    return b'\xfe'+struct.pack('<HH',warn,status)
def err(errno,state,msg):
    return b'\xff'+struct.pack('<H',errno)+b'#'+state.encode()+msg.encode()
srv=socket.socket(); srv.setsockopt(socket.SOL_SOCKET,socket.SO_REUSEADDR,1)
srv.bind(('127.0.0.1',0)); srv.listen(5)
print(srv.getsockname()[1],flush=True)
while True:
    c,_=srv.accept()
    try:
        plugin={'native':'mysql_native_password','caching':'caching_sha2_password','switch':'caching_sha2_password','fullauth':'caching_sha2_password','badplugin':'sha256_password'}[mode]
        hs=b'\x0a'+b'8.0.36-mock\x00'+struct.pack('<I',4242)+salt[:8]+b'\x00'+struct.pack('<H',caps&0xffff)+bytes([45])+struct.pack('<H',2)+struct.pack('<H',caps>>16)+bytes([21])+b'\x00'*10+salt[8:20]+b'\x00'+plugin.encode()+b'\x00'
        c.sendall(pkt(0,hs))
        seq,resp=read_pkt(c)
        assert seq==1,seq
        # parse handshake response
        pos=32
        end=resp.index(b'\x00',pos); user=resp[pos:end].decode(); pos=end+1
        tlen=resp[pos]; pos+=1; token=resp[pos:pos+tlen]; pos+=tlen
        assert user=='bear',user
        pw=b'secret'
        def native_token(s):
            s1=hashlib.sha1(pw).digest(); s2=hashlib.sha1(s1).digest()
            return bytes(a^b for a,b in zip(s1,hashlib.sha1(s+s2).digest()))
        def caching_token(s):
            s1=hashlib.sha256(pw).digest(); s2=hashlib.sha256(s1).digest()
            return bytes(a^b for a,b in zip(s1,hashlib.sha256(s2+s).digest()))
        if mode=='badplugin':
            c.close(); continue
        if mode=='switch':
            assert token==caching_token(salt), 'switch first token'
            nsalt=b'ABCDEFGHIJ1234567890'[:20]
            c.sendall(pkt(2,b'\xfe'+b'mysql_native_password\x00'+nsalt+b'\x00'))
            seq,token2=read_pkt(c); assert seq==3
            assert token2==native_token(nsalt),'switch token'
            c.sendall(pkt(4,ok()))
            seq=5
        elif mode=='native':
            assert token==native_token(salt),'native token'
            c.sendall(pkt(2,ok())); seq=3
        elif mode in ('caching','fullauth'):
            assert token==caching_token(salt),'caching token'
            if mode=='fullauth':
                c.sendall(pkt(2,b'\x01\x04')); c.close(); continue
            c.sendall(pkt(2,b'\x01\x03')); c.sendall(pkt(3,ok())); seq=4
        # command loop
        while True:
            seq0,cmd=read_pkt(c)
            assert seq0==0,seq0
            code=cmd[0]; s=1
            def send(payload):
                global s
                c.sendall(pkt(s,payload)); s+=1
            if code==0x01: break
            elif code==0x0e: send(ok())
            elif code==0x03:
                sql=cmd[1:].decode()
                if sql.startswith('SELECT'):
                    send(lenenc(3))
                    send(coldef('id',8,0x20)); send(coldef('name',253)); send(coldef('note',253))
                    send(eof())
                    send(lenstr('7')+lenstr('hello')+b'\xfb')
                    send(lenstr('8')+lenstr('world')+lenstr('x'))
                    send(eof())
                elif sql.startswith('INSERT'):
                    send(ok(affected=1,insert=99))
                else:
                    send(err(1146,'42S02',"Table 'appdb.nope' doesn't exist"))
            elif code==0x16:
                # prepare: stmt id 77, 1 column, 4 params
                send(b'\x00'+struct.pack('<I',77)+struct.pack('<H',1)+struct.pack('<H',4)+b'\x00'+struct.pack('<H',0))
                for _ in range(4): send(coldef('?',253))
                send(eof())
                send(coldef('v',253)); send(eof())
            elif code==0x17:
                sid=struct.unpack('<I',cmd[1:5])[0]; assert sid==77
                pos=5+1+4
                bitmap=cmd[pos]; pos+=1
                assert cmd[pos]==1; pos+=1
                types=[]
                for i in range(4):
                    types.append((cmd[pos],cmd[pos+1])); pos+=2
                assert types==[(253,0),(8,0),(5,0),(6,0)],types
                assert bitmap==0b1000,bitmap
                # bytes bind
                ln=cmd[pos]; pos+=1; assert cmd[pos:pos+ln]==b'hello'; pos+=ln
                iv=struct.unpack('<q',cmd[pos:pos+8])[0]; pos+=8; assert iv==-99
                fv=struct.unpack('<d',cmd[pos:pos+8])[0]; pos+=8; assert abs(fv-1.5)<1e-9
                send(lenenc(4))
                send(coldef('a',253)); send(coldef('b',8)); send(coldef('c',5)); send(coldef('d',253))
                send(eof())
                # binary row: 0x00 bitmap(1) values
                row=b'\x00'+bytes([0b1000<<2])+lenstr('hello')+struct.pack('<q',-99)+struct.pack('<d',1.5)
                send(row); send(eof())
            elif code==0x19:
                pass
            else:
                send(err(1047,'08S01','unknown command'))
    except (EOFError,ConnectionResetError,BrokenPipeError):
        pass
    finally:
        try: c.close()
        except: pass
|}

let my_src_template = {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const PASS = utf8:"secret"
@const DB = utf8:"appdb"
@const SQL_SEL = utf8:"SELECT id, name, note FROM t"
@const SQL_INS = utf8:"INSERT INTO t VALUES (1)"
@const SQL_BAD = utf8:"DELETE FROM nope"
@const SQL_PREP = utf8:"SELECT ?, ?, ?, ?"
@const TXT = utf8:"hello"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_mysql_supported(&out: ptr) -> i32
@extern sa_mysql_connect(&host: ptr, host_len: u64, port: u32, &user: ptr, user_len: u64, &pass: ptr, pass_len: u64, &db: ptr, db_len: u64, &out_conn: ptr) -> i32
@extern sa_mysql_close(conn: u64) -> i32
@extern sa_mysql_ping(conn: u64) -> i32
@extern sa_mysql_query(conn: u64, &sql: ptr, sql_len: u64, &out_result: ptr) -> i32
@extern sa_mysql_prepare(conn: u64, &sql: ptr, sql_len: u64, &out_stmt: ptr) -> i32
@extern sa_mysql_stmt_bind_null(stmt: u64, idx: u64) -> i32
@extern sa_mysql_stmt_bind_i64(stmt: u64, idx: u64, value: i64) -> i32
@extern sa_mysql_stmt_bind_f64(stmt: u64, idx: u64, value: f64) -> i32
@extern sa_mysql_stmt_bind_bytes(stmt: u64, idx: u64, &data: ptr, data_len: u64) -> i32
@extern sa_mysql_stmt_param_count(stmt: u64) -> u64
@extern sa_mysql_stmt_execute(stmt: u64, &out_result: ptr) -> i32
@extern sa_mysql_stmt_close(stmt: u64) -> i32
@extern sa_mysql_errno(conn: u64) -> u32
@extern sa_mysql_sqlstate(conn: u64, &out_ptr: ptr, &out_len: ptr) -> i32
@extern sa_mysql_error_message(conn: u64, &out_ptr: ptr, &out_len: ptr) -> i32
@extern sa_mysql_server_version(conn: u64, &out_ptr: ptr, &out_len: ptr) -> i32
@extern sa_mysql_connection_id(conn: u64) -> u32
@extern sa_mysql_result_free(result: u64) -> i32
@extern sa_mysql_result_has_result_set(result: u64) -> u32
@extern sa_mysql_result_column_count(result: u64) -> u64
@extern sa_mysql_result_column_name(result: u64, idx: u64, &out_ptr: ptr, &out_len: ptr) -> i32
@extern sa_mysql_result_column_type(result: u64, idx: u64) -> u32
@extern sa_mysql_result_row_count(result: u64) -> u64
@extern sa_mysql_result_next(result: u64, &out_row: ptr) -> i32
@extern sa_mysql_result_value(result: u64, row_idx: u64, col_idx: u64, &out_ptr: ptr, &out_len: ptr, &out_is_null: ptr) -> i32
@extern sa_mysql_affected_rows(result: u64) -> u64
@extern sa_mysql_last_insert_id(result: u64) -> u64
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    slot2 = alloc 8
    slot3 = alloc 8
    r = call @sa_mysql_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_connect(&HOST, 9, PORT_PLACEHOLDER, &USER, 4, &PASS, 6, &DB, 5, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    h = load slot+0 as u64
    r = call @sa_mysql_connection_id(h)
    c = call @chk(r, 4242)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_server_version(h, &slot, &slot2)
    v = load slot2+0 as u64
    c = call @chk(v, 11)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_ping(h)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_query(h, &SQL_SEL, 28, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    res = load slot+0 as u64
    r = call @sa_mysql_result_has_result_set(res)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_result_column_count(res)
    c = call @chk(r, 3)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_result_row_count(res)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_result_column_type(res, 0)
    c = call @chk(r, 8)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_result_column_name(res, 1, &slot, &slot2)
    v = load slot2+0 as u64
    c = call @chk(v, 4)
    cnt = add cnt, c
    !c
    store slot3+0, 0 as i64
    r = call @sa_mysql_result_value(res, 0, 1, &slot, &slot2, &slot3)
    v = load slot2+0 as u64
    c = call @chk(v, 5)
    cnt = add cnt, c
    !c
    store slot3+0, 0 as i64
    r = call @sa_mysql_result_value(res, 0, 2, &slot, &slot2, &slot3)
    v = load slot3+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_result_next(res, &slot)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    v = load slot+0 as u64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_result_free(res)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_query(h, &SQL_INS, 24, &slot)
    res = load slot+0 as u64
    r = call @sa_mysql_affected_rows(res)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_last_insert_id(res)
    c = call @chk(r, 99)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_result_free(res)
    r = call @sa_mysql_query(h, &SQL_BAD, 16, &slot)
    c = call @chk(r, -101)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_errno(h)
    c = call @chk(r, 1146)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_sqlstate(h, &slot, &slot2)
    v = load slot2+0 as u64
    c = call @chk(v, 5)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_error_message(h, &slot, &slot2)
    v = load slot2+0 as u64
    c = call @chk(v, 32)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_prepare(h, &SQL_PREP, 17, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    stmt = load slot+0 as u64
    r = call @sa_mysql_stmt_param_count(stmt)
    c = call @chk(r, 4)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_stmt_bind_bytes(stmt, 0, &TXT, 5)
    r = call @sa_mysql_stmt_bind_i64(stmt, 1, -99)
    r = call @sa_mysql_stmt_bind_f64(stmt, 2, 1.5)
    r = call @sa_mysql_stmt_bind_null(stmt, 3)
    r = call @sa_mysql_stmt_bind_null(stmt, 4)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_stmt_execute(stmt, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    res = load slot+0 as u64
    r = call @sa_mysql_result_row_count(res)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    store slot3+0, 0 as i64
    r = call @sa_mysql_result_value(res, 0, 1, &slot, &slot2, &slot3)
    v = load slot2+0 as u64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    store slot3+0, 0 as i64
    r = call @sa_mysql_result_value(res, 0, 3, &slot, &slot2, &slot3)
    v = load slot3+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_result_free(res)
    r = call @sa_mysql_stmt_close(stmt)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_close(h)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_mysql_close(h)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    done = eq cnt, 33
    store slot+0, cnt as i64
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return cnt
|}

let test_mysql () =
  List.iter
    (fun mode ->
       let dir = Filename.temp_file "mymock" "" in
       Sys.remove dir;
       Unix.mkdir dir 0o755;
       let script = Filename.concat dir "mock.py" in
       let oc = open_out script in
       output_string oc my_mock_py;
       close_out oc;
       let (rd, wr) = Unix.pipe () in
       let pid =
         Unix.create_process "python3" [| "python3"; script; mode |]
           Unix.stdin wr Unix.stderr
       in
       Unix.close wr;
       let ic = Unix.in_channel_of_descr rd in
       let port = (try input_line ic with _ -> "0") in
       let src =
         let buf = Buffer.create (String.length my_src_template) in
         let rec go i =
           if i < String.length my_src_template then begin
             if i + 16 <= String.length my_src_template
                && String.sub my_src_template i 16 = "PORT_PLACEHOLDER"
             then begin
               Buffer.add_string buf port;
               go (i + 16)
             end
             else begin
               Buffer.add_char buf my_src_template.[i];
               go (i + 1)
             end
           end
         in
         go 0;
         Buffer.contents buf
       in
       (try expect_run ("mysql interp " ^ mode) src 0 "ok\n"
        with e ->
          report ("mysql interp " ^ mode) false (Printexc.to_string e));
       (try
          let m = Compile.load_source ~filename:"<mysql-asm-test>" src in
          ignore (Compile.verify m);
          let spath = Filename.concat dir "my.s" in
          let opath = Filename.concat dir "my.o" in
          let bpath = Filename.concat dir "my.bin" in
          let oc = open_out spath in
          output_string oc (Emit_asm.emit_asm m);
          close_out oc;
          let build =
            Sys.command (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
          in
          if build <> 0 then report ("mysql asm " ^ mode) false "as/ld failed"
          else begin
            let ic = Unix.open_process_in (bpath ^ " 2>/dev/null") in
            let buf = Buffer.create 64 in
            (try while true do Buffer.add_channel buf ic 128 done
             with End_of_file -> ());
            let status = Unix.close_process_in ic in
            let code = match status with Unix.WEXITED c -> c | _ -> -1 in
            report ("mysql asm " ^ mode)
              (code = 0 && Buffer.contents buf = "ok\n")
              (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
          end
        with e -> report ("mysql asm " ^ mode) false (Printexc.to_string e));
       (try Unix.kill pid Sys.sigkill with _ -> ());
       (try ignore (Unix.waitpid [] pid) with _ -> ());
       (try close_in ic with _ -> ()))
    [ "native"; "caching"; "switch" ]

let test_boundary () =
  let emit_ok src =
    try
      let m = Compile.load_source ~filename:"<boundary>" src in
      ignore (Compile.verify m);
      ignore (Emit_asm.emit_asm m);
      true
    with _ -> false
  in
  check "native empty template is asm no-op"
    (emit_ok
       "@main() -> i32:\nL_E:\n    $call void asm sideeffect \"\", \"\"()$\n    return 0\n");
  check "native non-empty template fails loudly in asm"
    (not
       (emit_ok
          "@main() -> i32:\nL_E:\n    $call void asm sideeffect \"nop\", \"\"()$\n    return 0\n"));
  (* corpus diff 117/184/301: interp must agree with ASM *)
  expect_run "native empty template is interp no-op"
    "@main() -> i32:\nL_E:\n    $call void asm sideeffect \"\", \"\"()$\n    return 7\n"
    7 "";
  expect_run "fallible main payload is interp exit"
    "@main() -> i32!:\nL_E:\n    return 7\n" 7 "";
  expect_run "pthread join does not write out cell in interp"
    ("@extern pthread_spawn(*entry: ptr, *arg: ptr) -> i32\n" ^
     "@extern sa_pthread_join(handle: i32, *out: ptr) -> i32\n" ^
     "@extern pthread_drop(handle: i32) -> void\n" ^
     "@const WORKER_VT = vtable { call = @worker }\n" ^
     "@worker(&slot: ptr) -> i32:\nL_E:\n" ^
     "    v = load slot+4 as i32\n    r = add v, 4\n" ^
     "    store slot+4, r as i32\n    !v\n    !slot\n    return r\n" ^
     "@ffi_wrapper spawn_w(*slot: ptr) -> i32:\nL_E:\n" ^
     "    vt = &WORKER_VT\n    fn = load vt+0 as ptr\n" ^
     "    safe = assume_safe fn\n" ^
     "    h = call @pthread_spawn(*safe, *slot)\n    !slot\n    return h\n" ^
     "@ffi_wrapper join_w(handle: i32, *slot: ptr) -> i32:\nL_E:\n" ^
     "    j = call @sa_pthread_join(handle, *slot)\n" ^
     "    !slot\n    !handle\n    return j\n" ^
     "@main() -> i32:\nL_E:\n" ^
     "    t = alloc 8\n    store t+0, 0 as i32\n    store t+4, 1 as i32\n" ^
     "    h = call @spawn_w(*t)\n    j = call @join_w(h, *t)\n" ^
     "    call @pthread_drop(h)\n    v = load t+4 as i32\n" ^
     "    !j\n    !h\n    !t\n    return v\n")
    5 "";
  check "va op fails loudly in asm"
    (not
       (emit_ok
          "@main() -> i32:\nL_E:\n    ap = va_start\n    !ap\n    return 0\n"));
  (* panic exit is 128 + (code & 0x7f) on both routes (sci spec) *)
  let panic_asm =
    let m =
      Compile.load_source ~filename:"<boundary>"
        "@main() -> i32:\nL_E:\n    panic(200)\n"
    in
    ignore (Compile.verify m);
    Emit_asm.emit_asm m
  in
  check "asm panic masks code to 7 bits"
    (let needle = "and eax, 127" in
     let rec find i =
       i + String.length needle <= String.length panic_asm
       && (String.sub panic_asm i (String.length needle) = needle
           || find (i + 1))
     in
     find 0);
  expect_trap "REP expansion budget"
    "@main() -> i32:\nL_E:\n    [REP 20000000]\n    x = add 1, 2\n    [END_REP]\n    return 0\n"
    Trap.Macro_recursion_limit;
  expect_trap "panic expression code rejected"
    "@main() -> i32:\nL_E:\n    panic(1+1)\n"
    Trap.Forbidden_syntax;
  (* void @main exits 0 natively, not with a garbage rax *)
  let void_asm =
    let m =
      Compile.load_source ~filename:"<boundary>"
        "@main():\nL_E:\n    return\n"
    in
    ignore (Compile.verify m);
    Emit_asm.emit_asm m
  in
  (* interp slack growth is capped: wild offset traps 101, no huge alloc *)
  Unix.putenv "SA_MAX_BLOCK_BYTES" "4096";
  let growth_capped =
    try
      let (code, _) =
        run_str
          "@main() -> i32:\nL_E:\n    buf = alloc 16\n    store buf+8192, 1 as u64\n    !buf\n    return 0\n"
      in
      code = 128 + 101
    with _ -> false
  in
  check "interp block growth cap traps 101" growth_capped;
  let slack_ok =
    try
      let (code, _) =
        run_str
          "@main() -> i32:\nL_E:\n    buf = alloc 16\n    store buf+2048, 7 as u64\n    v = load buf+2048 as u64\n    c = eq v, 7\n    !v\n    !buf\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 0\nL_N:\n    !c\n    return 1\n"
      in
      code = 0
    with _ -> false
  in
  check "interp slack growth under cap still works" slack_ok;
  Unix.putenv "SA_MAX_BLOCK_BYTES" "1073741824";
  check "void main exits zero in asm"
    (let needle = "xor edi, edi" in
     let rec find i =
       i + String.length needle <= String.length void_asm
       && (String.sub void_asm i (String.length needle) = needle
           || find (i + 1))
     in
     find 0)


(* issue7 #7: SA_FS_ROOT canonicalize root check, interp + ASM.
   Symlink inside the root pointing outside must be denied (4);
   a real file inside passes (0); missing path under a configured
   root is NOT_FOUND (3), not echoed; unset/empty root keeps the
   legacy unrestricted semantics. *)
let test_canonicalize_root () =
  let base =
    let b = Filename.temp_file "ocaml_sci_canon_" "" in
    (try Sys.remove b with _ -> ());
    Unix.mkdir b 0o755;
    b
  in
  let root = Filename.concat base "root" in
  let outside = Filename.concat base "outside" in
  Unix.mkdir root 0o755;
  Unix.mkdir outside 0o755;
  let write path =
    let oc = open_out path in
    output_string oc "x";
    close_out oc
  in
  let inside = Filename.concat root "inside.txt" in
  let secret = Filename.concat outside "secret.txt" in
  write inside;
  write secret;
  let escape = Filename.concat root "escape.txt" in
  Unix.symlink secret escape;
  let missing = Filename.concat root "missing.txt" in
  let src_of path =
    Printf.sprintf
      "@extern sa_std_fs_canonicalize(&path: ptr, path_len: u64, &out: ptr) -> i32\n\
       @const P = utf8:\"%s\"\n\
       @main() -> i32:\nL_E:\n    slot = stack_alloc 8\n    st = call @sa_std_fs_canonicalize(&P, %d, &slot)\n    return st\n"
      path (String.length path)
  in
  let interp_code path =
    try fst (run_str (src_of path)) with _ -> -1
  in
  Unix.putenv "SA_FS_ROOT" root;
  check_int "canon root: symlink escape denied (interp)" 4 (interp_code escape);
  check_int "canon root: inside allowed (interp)" 0 (interp_code inside);
  check_int "canon root: root itself allowed (interp)" 0 (interp_code root);
  check_int "canon root: missing is not-found (interp)" 3 (interp_code missing);
  Unix.putenv "SA_FS_ROOT" "";
  check_int "canon root: unset keeps legacy (interp)" 0 (interp_code escape);
  (* ASM route, same cases via child env *)
  let have_tools =
    Sys.command "command -v as >/dev/null 2>&1 && command -v ld >/dev/null 2>&1" = 0
  in
  if not have_tools then begin
    incr skipped;
    Printf.printf "skip canon root asm (as/ld not available)\n%!"
  end
  else begin
    let asm_code path root_env =
      try
        let m = Compile.load_source ~filename:"<canon>" (src_of path) in
        ignore (Compile.verify m);
        let asm = Emit_asm.emit_asm m in
        let sp = Filename.concat base "prog.s" in
        let op = Filename.concat base "prog.o" in
        let xp = Filename.concat base "prog" in
        let oc = open_out sp in
        output_string oc asm;
        close_out oc;
        if Sys.command (Printf.sprintf "as -o %s %s && ld -o %s %s" op sp xp op) <> 0
        then -2
        else begin
          let env =
            Array.of_list
              (List.filter
                 (fun kv ->
                   not (String.length kv >= 11 && String.sub kv 0 11 = "SA_FS_ROOT="))
                 (Array.to_list (Unix.environment ()))
               @ (match root_env with
                  | Some r -> [ "SA_FS_ROOT=" ^ r ]
                  | None -> []))
          in
          let pid = Unix.create_process_env xp [| xp |] env Unix.stdin Unix.stdout Unix.stderr in
          match snd (Unix.waitpid [] pid) with
          | Unix.WEXITED c -> c
          | _ -> -3
        end
      with _ -> -1
    in
    check_int "canon root: symlink escape denied (asm)" 4 (asm_code escape (Some root));
    check_int "canon root: inside allowed (asm)" 0 (asm_code inside (Some root));
    check_int "canon root: root itself allowed (asm)" 0 (asm_code root (Some root));
    check_int "canon root: missing is not-found (asm)" 3 (asm_code missing (Some root));
    check_int "canon root: unset keeps legacy (asm)" 0 (asm_code escape None);
    check_int "canon root: multi-root second matches (asm)" 0
      (asm_code escape (Some (root ^ ":" ^ outside)))
  end



(* ws fragmentation reassembly: mock server sends text FIN=0,
   interleaved ping, continuation FIN=0, continuation FIN=1;
   client must deliver one assembled message and answer pong. *)
let ws_frag_mock_py = {|#!/usr/bin/env python3
import socket, hashlib, base64, sys
srv=socket.socket(); srv.setsockopt(socket.SOL_SOCKET,socket.SO_REUSEADDR,1)
srv.bind(('127.0.0.1',0)); srv.listen(4)
print(srv.getsockname()[1],flush=True)
def frame(fin,op,payload):
    return bytes([((0x80 if fin else 0)|op),len(payload)])+payload
for _ in range(2):
    c,_=srv.accept(); c.settimeout(10)
    req=b''
    while b'\r\n\r\n' not in req:
        chunk=c.recv(4096)
        if not chunk: break
        req+=chunk
    key=''
    for line in req.decode('latin1').split('\r\n'):
        if line.lower().startswith('sec-websocket-key:'):
            key=line.split(':',1)[1].strip()
    accept=base64.b64encode(hashlib.sha1((key+'258EAFA5-E914-47DA-95CA-C5AB0DC85B11').encode()).digest()).decode()
    c.sendall(('HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: '+accept+'\r\n\r\n').encode())
    c.sendall(frame(False,1,b'hel'))
    c.sendall(frame(True,9,b'p'))
    c.sendall(frame(False,0,b'lo '))
    c.sendall(frame(True,0,b'world'))
    # expect masked pong frame
    hdr=c.recv(2)
    if len(hdr)==2:
        ln=hdr[1]&0x7f
        mask=c.recv(4); data=c.recv(ln)
        pong=bytes(b^mask[i%4] for i,b in enumerate(data))
        assert hdr[0]&0x0f==10 and pong==b'p', (hdr,pong)
    c.sendall(frame(True,8,b''))
    c.close()
|}

let ws_frag_src_template = {|
@const URL = utf8:"ws://127.0.0.1:PORT_PLACEHOLDER/x"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_http_client_new(use_tls: u8, &out_client: ptr) -> u32
@extern sa_http_client_websocket_connect(client: ptr, &url: ptr, url_len: u64, &out_ws: ptr) -> u32
@extern sa_http_websocket_read(ws: ptr, max_len: u64, &out_opcode: ptr, &out_ptr: ptr, &out_len: ptr) -> u32
@extern sa_http_websocket_free(ws: ptr) -> u32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    cslot = alloc 8
    wslot = alloc 8
    oslot = alloc 8
    pslot = alloc 8
    lslot = alloc 8
    r = call @sa_http_client_new(0, &cslot)
    client = load cslot+0 as i64
    r = call @sa_http_client_websocket_connect(client, &URL, URLLEN_PLACEHOLDER, &wslot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    ws = load wslot+0 as i64
    r = call @sa_http_websocket_read(ws, 4096, &oslot, &pslot, &lslot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    op = load oslot+0 as u8
    c = call @chk(op, 1)
    cnt = add cnt, c
    !c
    !op
    ln = load lslot+0 as i64
    c = call @chk(ln, 11)
    cnt = add cnt, c
    !c
    !ln
    data = load pslot+0 as ptr
    b0 = load data+0 as u8
    c = call @chk(b0, 104)
    cnt = add cnt, c
    !c
    !b0
    b4 = load data+4 as u8
    c = call @chk(b4, 111)
    cnt = add cnt, c
    !c
    !b4
    b10 = load data+10 as u8
    c = call @chk(b10, 100)
    cnt = add cnt, c
    !c
    !b10
    !data
    r = call @sa_http_websocket_read(ws, 4096, &oslot, &pslot, &lslot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    op = load oslot+0 as u8
    c = call @chk(op, 8)
    cnt = add cnt, c
    !c
    !op
    r = call @sa_http_websocket_free(ws)
    !r
    !ws
    !client
    !cslot
    !wslot
    !oslot
    !pslot
    !lslot
    done = eq cnt, 9
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

let test_ws_frag () =
  let dir = Filename.temp_file "wsfrag" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let script = Filename.concat dir "mock.py" in
  let oc = open_out script in
  output_string oc ws_frag_mock_py;
  close_out oc;
  let (rd, wr) = Unix.pipe () in
  let pid =
    Unix.create_process "python3" [| "python3"; script |]
      Unix.stdin wr Unix.stderr
  in
  Unix.close wr;
  let ic = Unix.in_channel_of_descr rd in
  let port = (try input_line ic with _ -> "0") in
  let url = "ws://127.0.0.1:" ^ port ^ "/x" in
  let src =
    let s = ws_frag_src_template in
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s
             && String.sub s i plen = pat
          then begin Buffer.add_string buf rep; go (i + plen) end
          else begin Buffer.add_char buf s.[i]; go (i + 1) end
        end
      in
      go 0; Buffer.contents buf
    in
    replace_all
      (replace_all s "PORT_PLACEHOLDER" port)
      "URLLEN_PLACEHOLDER" (string_of_int (String.length url))
  in
  (try expect_run "ws frag interp" src 0 "ok\n"
   with e -> report "ws frag interp" false (Printexc.to_string e));
  (try
     let m = Compile.load_source ~filename:"<ws-frag-asm>" src in
     ignore (Compile.verify m);
     let spath = Filename.concat dir "ws.s" in
     let opath = Filename.concat dir "ws.o" in
     let bpath = Filename.concat dir "ws.bin" in
     let oc = open_out spath in
     output_string oc (Emit_asm.emit_asm m);
     close_out oc;
     let build =
       Sys.command
         (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
     in
     if build <> 0 then report "ws frag asm" false "as/ld failed"
     else begin
       let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
       let buf = Buffer.create 64 in
       (try while true do Buffer.add_channel buf ic2 128 done
        with End_of_file -> ());
       let status = Unix.close_process_in ic2 in
       let code = match status with Unix.WEXITED c -> c | _ -> -1 in
       report "ws frag asm" (code = 0 && Buffer.contents buf = "ok\n")
         (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
     end
   with e -> report "ws frag asm" false (Printexc.to_string e));
  (try Unix.kill pid Sys.sigkill with _ -> ());
  (try ignore (Unix.waitpid [] pid) with _ -> ());
  (try close_in ic with _ -> ())


(* http2 h2c client: mock server (pure python, response header block
   is nghttp2-deflated bytes incl. Huffman strings) *)
let h2_mock_py = {|#!/usr/bin/env python3
import socket
def frame(t,flags,sid,payload=b''):
    return len(payload).to_bytes(3,'big')+bytes([t,flags])+sid.to_bytes(4,'big')+payload
srv=socket.socket(); srv.setsockopt(socket.SOL_SOCKET,socket.SO_REUSEADDR,1)
srv.bind(('127.0.0.1',0)); srv.listen(4)
print(srv.getsockname()[1],flush=True)
for _ in range(2):
    c,_=srv.accept(); c.settimeout(10)
    buf=b''
    def read_exact(n):
        global buf
        while len(buf)<n:
            chunk=c.recv(65536)
            if not chunk: raise EOFError
            buf+=chunk
        out,buf=buf[:n],buf[n:]
        return out
    assert read_exact(24)==b'PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n'
    body=b''
    while True:
        hdr=read_exact(9); ln=int.from_bytes(hdr[:3],'big'); t,flags=hdr[3],hdr[4]
        payload=read_exact(ln) if ln else b''
        if t==0:
            body+=payload
            if flags&1: break
        elif t==1 and flags&1:
            break
    assert body==b'ping-body',body
    c.sendall(frame(4,0,0,b'\x00\x03\x00\x00\x00\x64'))
    resp=bytes.fromhex('885f87497ca58ae819aa4085f2b24a84ff919cb450753c1eca245272d141d4f07b2893')
    c.sendall(frame(1,0x4,1,resp))
    c.sendall(frame(0,0,1,b'hello '))
    c.sendall(frame(0,1,1,b'h2c!'))
    c.settimeout(2)
    try:
        while True:
            hdr=read_exact(9); ln=int.from_bytes(hdr[:3],'big')
            if ln: read_exact(ln)
    except Exception:
        pass
    c.close()
|}

let h2_src_template = {|
@const URL = utf8:"ws://placeholder"
@const METHOD = utf8:"POST"
@const BODY = utf8:"ping-body"
@const SETTINGS = utf8:"{\"initialWindowSize\":100000,\"customSettings\":{\"99\":7}}"
@extern sa_std_http2_client_request_with_settings(&url: ptr, url_len: u64, &method: ptr, method_len: u64, &body: ptr, body_len: u64, &settings: ptr, settings_len: u64, &out_handle: ptr) -> i32
@extern sa_std_http2_buffer_data(buffer: u64) -> &ptr
@extern sa_std_http2_buffer_len(buffer: u64) -> u64
@extern sa_print_bytes(msg: ptr, len: u64) -> void
@ffi_wrapper main() -> i32:
L_ENTRY:
    slot = alloc 8
    r = call @sa_std_http2_client_request_with_settings(&URL, URLLEN_PLACEHOLDER, &METHOD, 4, &BODY, 9, &SETTINGS, 54, &slot)
    h = load slot+0 as i64
    p = call @sa_std_http2_buffer_data(h)
    l = call @sa_std_http2_buffer_len(h)
    call @sa_print_bytes(p, l)
    !p
    !l
    !h
    !slot
    return r
|}

let test_http2_client () =
  let dir = Filename.temp_file "h2mock" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let script = Filename.concat dir "mock.py" in
  let oc = open_out script in
  output_string oc h2_mock_py;
  close_out oc;
  let (rd, wr) = Unix.pipe () in
  let pid =
    Unix.create_process "python3" [| "python3"; script |]
      Unix.stdin wr Unix.stderr
  in
  Unix.close wr;
  let ic = Unix.in_channel_of_descr rd in
  let port = (try input_line ic with _ -> "0") in
  let url = "http://127.0.0.1:" ^ port ^ "/echo?q=1" in
  let src =
    let s = h2_src_template in
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s
             && String.sub s i plen = pat
          then begin Buffer.add_string buf rep; go (i + plen) end
          else begin Buffer.add_char buf s.[i]; go (i + 1) end
        end
      in
      go 0; Buffer.contents buf
    in
    replace_all
      (replace_all s "ws://placeholder" url)
      "URLLEN_PLACEHOLDER" (string_of_int (String.length url))
  in
  let expected =
    "{\"status\":200,\"headers\":{\"content-type\":\"text/plain\","
    ^ "\"x-test\":\"hello world hello world\"},\"body\":\"hello h2c!\","
    ^ "\"bodyLen\":10,\"frames\":4}"
  in
  (try expect_run "http2 client interp" src 0 expected
   with e -> report "http2 client interp" false (Printexc.to_string e));
  (try
     let m = Compile.load_source ~filename:"<h2-asm>" src in
     ignore (Compile.verify m);
     let spath = Filename.concat dir "h2.s" in
     let opath = Filename.concat dir "h2.o" in
     let bpath = Filename.concat dir "h2.bin" in
     let oc = open_out spath in
     output_string oc (Emit_asm.emit_asm m);
     close_out oc;
     let build =
       Sys.command
         (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
     in
     if build <> 0 then report "http2 client asm" false "as/ld failed"
     else begin
       let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
       let buf = Buffer.create 64 in
       (try while true do Buffer.add_channel buf ic2 128 done
        with End_of_file -> ());
       let status = Unix.close_process_in ic2 in
       let code = match status with Unix.WEXITED c -> c | _ -> -1 in
       report "http2 client asm" (code = 0 && Buffer.contents buf = expected)
         (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
     end
   with e -> report "http2 client asm" false (Printexc.to_string e));
  (try Unix.kill pid Sys.sigkill with _ -> ());
  (try ignore (Unix.waitpid [] pid) with _ -> ());
  (try close_in ic with _ -> ())

(* http retry wrapper (sci httpRequestExec): 429/5xx retried with
   backoff, other 4xx not; sse_turn shares the wrapper. Mock counts
   requests per path into a file the test asserts on. *)
let http_retry_mock_py = {|#!/usr/bin/env python3
import socket, sys
counts_path = sys.argv[1]
counts = {}
srv = socket.socket(); srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
srv.bind(('127.0.0.1', 0)); srv.listen(8)
print(srv.getsockname()[1], flush=True)
def respond(c, status, body, extra=b''):
    c.sendall(b'HTTP/1.1 ' + status + b'\r\nContent-Length: ' +
              str(len(body)).encode() + b'\r\nConnection: close\r\n' +
              extra + b'\r\n' + body)
for _ in range(5):
    c, _ = srv.accept(); c.settimeout(10)
    data = b''
    while b'\r\n\r\n' not in data:
        chunk = c.recv(4096)
        if not chunk: break
        data += chunk
    head, _, rest = data.partition(b'\r\n\r\n')
    clen = 0
    for line in head.split(b'\r\n')[1:]:
        if line.lower().startswith(b'content-length:'):
            clen = int(line.split(b':')[1])
    while len(rest) < clen:
        rest += c.recv(4096)
    path = head.split(b' ')[1].decode()
    counts[path] = counts.get(path, 0) + 1
    with open(counts_path, 'w') as f:
        for k in sorted(counts): f.write('%s=%d\n' % (k, counts[k]))
    if path == '/flaky' and counts[path] == 1:
        respond(c, b'429 Too Many Requests', b'no', b'Retry-After: 0\r\n')
    elif path == '/flaky':
        respond(c, b'200 OK', b'retry-ok')
    elif path == '/missing':
        respond(c, b'404 Not Found', b'nope')
    elif path == '/sse' and counts[path] == 1:
        respond(c, b'503 Service Unavailable', b'no')
    elif path == '/sse':
        body = b'data: {"choices":[{"delta":{"content":"hi"}}]}\n\ndata: [DONE]\n\n'
        respond(c, b'200 OK', body, b'Content-Type: text/event-stream\r\n')
    c.close()
|}

let http_retry_src_template = {|
@const FLAKY = utf8:"FLAKY_URL"
@const MISSING = utf8:"MISSING_URL"
@const SSE = utf8:"SSE_URL"
@const BODY = utf8:"{}"
@const KEY = utf8:"secret"
@extern sa_http_fetch_bytes(&url: ptr, url_len: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_http_client_sse_turn(&url: ptr, url_len: u64, &body: ptr, body_len: u64, &key: ptr, key_len: u64, api_mode: u64, &out_text: ptr, &out_text_len: ptr, &out_calls: ptr, &out_calls_len: ptr) -> u32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@ffi_wrapper main() -> i32:
L_ENTRY:
    buf = alloc 256
    olen = alloc 8
    r = call @sa_http_fetch_bytes(&FLAKY, FLAKY_LEN, &buf, 256, &olen)
    n = load olen+0 as i64
    call @sa_print_bytes(&buf, n)
    !n
    !r
    r = call @sa_http_fetch_bytes(&MISSING, MISSING_LEN, &buf, 256, &olen)
    n = load olen+0 as i64
    call @sa_print_bytes(&buf, n)
    !n
    !r
    tslot = alloc 8
    tlslot = alloc 8
    cslot = alloc 8
    clslot = alloc 8
    r = call @sa_http_client_sse_turn(&SSE, SSE_LEN, &BODY, 2, &KEY, 6, 1, &tslot, &tlslot, &cslot, &clslot)
    tp = load tslot+0 as ptr
    tl = load tlslot+0 as i64
    call @sa_print_bytes(&tp, tl)
    !tl
    !tp
    !cslot
    !clslot
    !tslot
    !tlslot
    !buf
    !olen
    return r
|}

let test_http_retry () =
  let dir = Filename.temp_file "httpretry" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let script = Filename.concat dir "mock.py" in
  let counts = Filename.concat dir "counts.txt" in
  let oc = open_out script in
  output_string oc http_retry_mock_py;
  close_out oc;
  let (rd, wr) = Unix.pipe () in
  let pid =
    Unix.create_process "python3" [| "python3"; script; counts |]
      Unix.stdin wr Unix.stderr
  in
  Unix.close wr;
  let ic = Unix.in_channel_of_descr rd in
  let port = (try input_line ic with _ -> "0") in
  let base = "http://127.0.0.1:" ^ port in
  let flaky = base ^ "/flaky" in
  let missing = base ^ "/missing" in
  let sse = base ^ "/sse" in
  let replace_all s pat rep =
    let buf = Buffer.create (String.length s) in
    let plen = String.length pat in
    let rec go i =
      if i < String.length s then begin
        if i + plen <= String.length s && String.sub s i plen = pat
        then begin Buffer.add_string buf rep; go (i + plen) end
        else begin Buffer.add_char buf s.[i]; go (i + 1) end
      end
    in
    go 0; Buffer.contents buf
  in
  let src =
    http_retry_src_template
    |> (fun s -> replace_all s "FLAKY_URL" flaky)
    |> (fun s -> replace_all s "MISSING_URL" missing)
    |> (fun s -> replace_all s "SSE_URL" sse)
    |> (fun s -> replace_all s "FLAKY_LEN" (string_of_int (String.length flaky)))
    |> (fun s -> replace_all s "MISSING_LEN" (string_of_int (String.length missing)))
    |> (fun s -> replace_all s "SSE_LEN" (string_of_int (String.length sse)))
  in
  (try expect_run "http retry interp" src 0 "retry-oknopehi\nhi"
   with e -> report "http retry interp" false (Printexc.to_string e));
  let got =
    try
      let ic2 = open_in counts in
      let b = Buffer.create 64 in
      (try while true do Buffer.add_channel b ic2 64 done
       with End_of_file -> ());
      close_in ic2; Buffer.contents b
    with _ -> ""
  in
  report "http retry counts" (got = "/flaky=2\n/missing=1\n/sse=2\n")
    (Printf.sprintf "counts=[%s]" got);
  (* ASM twin: same source through emit_asm + as/ld against a fresh
     mock; retry wrapper must produce identical counts/output *)
  (try
     let counts2 = Filename.concat dir "counts2.txt" in
     let (rd2, wr2) = Unix.pipe () in
     let pid2 =
       Unix.create_process "python3" [| "python3"; script; counts2 |]
         Unix.stdin wr2 Unix.stderr
     in
     Unix.close wr2;
     let ic2 = Unix.in_channel_of_descr rd2 in
     let port2 = (try input_line ic2 with _ -> "0") in
     let base2 = "http://127.0.0.1:" ^ port2 in
     let flaky2 = base2 ^ "/flaky" in
     let missing2 = base2 ^ "/missing" in
     let sse2 = base2 ^ "/sse" in
     let src2 =
       http_retry_src_template
       |> (fun s -> replace_all s "FLAKY_URL" flaky2)
       |> (fun s -> replace_all s "MISSING_URL" missing2)
       |> (fun s -> replace_all s "SSE_URL" sse2)
       |> (fun s -> replace_all s "FLAKY_LEN" (string_of_int (String.length flaky2)))
       |> (fun s -> replace_all s "MISSING_LEN" (string_of_int (String.length missing2)))
       |> (fun s -> replace_all s "SSE_LEN" (string_of_int (String.length sse2)))
     in
     let m = Compile.load_source ~filename:"<asm-retry>" src2 in
     ignore (Compile.verify m);
     let spath = Filename.concat dir "retry.s" in
     let opath = Filename.concat dir "retry.o" in
     let bpath = Filename.concat dir "retry.bin" in
     let oc2 = open_out spath in
     output_string oc2 (Emit_asm.emit_asm m);
     close_out oc2;
     let build =
       Sys.command
         (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
     in
     if build <> 0 then report "http retry asm" false "as/ld failed"
     else begin
       let ic3 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
       let buf = Buffer.create 64 in
       (try while true do Buffer.add_channel buf ic3 128 done
        with End_of_file -> ());
       let status = Unix.close_process_in ic3 in
       let code = match status with Unix.WEXITED c -> c | _ -> -1 in
       report "http retry asm"
         (code = 0 && Buffer.contents buf = "retry-oknopehi\nhi")
         (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf));
       let got2 =
         try
           let ic4 = open_in counts2 in
           let b = Buffer.create 64 in
           (try while true do Buffer.add_channel b ic4 64 done
            with End_of_file -> ());
           close_in ic4; Buffer.contents b
         with _ -> ""
       in
       report "http retry asm counts"
         (got2 = "/flaky=2\n/missing=1\n/sse=2\n")
         (Printf.sprintf "counts=[%s]" got2)
     end;
     (try Unix.kill pid2 Sys.sigkill with _ -> ());
     (try ignore (Unix.waitpid [] pid2) with _ -> ());
     (try close_in ic2 with _ -> ())
   with e -> report "http retry asm" false (Printexc.to_string e));
  (try Unix.kill pid Sys.sigkill with _ -> ());
  (try ignore (Unix.waitpid [] pid) with _ -> ());
  (try close_in ic with _ -> ())

let tls_mock_py = {|#!/usr/bin/env python3
import socket, ssl, sys
ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
ctx.minimum_version = ssl.TLSVersion.TLSv1_3
ctx.load_cert_chain(sys.argv[1], sys.argv[2])
srv = socket.socket()
srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
srv.bind(('127.0.0.1', 0))
srv.listen(5)
print(srv.getsockname()[1], flush=True)
for _ in range(6):
    conn, _ = srv.accept()
    try:
        ss = ctx.wrap_socket(conn, server_side=True)
        data = ss.recv(4096)
        if data:
            ss.sendall(b'echo:' + data)
        ss.close()
    except Exception:
        pass
|}

let tls_client_src_template = {|
@const HOST = utf8:"localhost"
@const CAPATH = utf8:"CAPATH_PLACEHOLDER"
@const MSG = utf8:"hello-tls"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_tls_client_config_new(&out: ptr) -> i32
@extern sa_std_tls_client_config_add_ca_file(config: u64, &path: ptr, path_len: u64) -> i32
@extern sa_std_tls_client_config_set_insecure_no_verification(config: u64, enabled: u32) -> i32
@extern sa_std_tls_client_connect_config(&host: ptr, host_len: u64, port: u32, config: u64, &out_handle: ptr) -> i32
@extern sa_std_tls_client_connect(&host: ptr, host_len: u64, port: u32, &out_handle: ptr) -> i32
@extern sa_std_tls_client_write(handle: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32
@extern sa_std_tls_client_read(handle: u64, &buf: ptr, cap: u64, &out_read: ptr) -> i32
@extern sa_std_tls_client_close(handle: u64) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    buf = alloc 256
    r = call @sa_std_tls_client_config_new(&slot)
    cfg = load slot+0 as i64
    r = call @sa_std_tls_client_config_add_ca_file(cfg, &CAPATH, CAPATHLEN_PLACEHOLDER)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_tls_client_connect_config(&HOST, 9, PORT_PLACEHOLDER, cfg, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    h = load slot+0 as i64
    r = call @sa_std_tls_client_write(h, &MSG, 9, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_tls_client_read(h, &buf, 256, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    n = load slot+0 as i64
    c = call @chk(n, 14)
    cnt = add cnt, c
    !c
    !n
    call @sa_print_bytes(&buf, 14)
    r = call @sa_std_tls_client_close(h)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !h
    r = call @sa_std_tls_client_connect(&HOST, 9, PORT_PLACEHOLDER, &slot)
    c = call @chk(r, -100)
    cnt = add cnt, c
    !c
    r = call @sa_std_tls_client_config_new(&slot)
    cfg2 = load slot+0 as i64
    r = call @sa_std_tls_client_config_set_insecure_no_verification(cfg2, 1)
    r = call @sa_std_tls_client_connect_config(&HOST, 9, PORT_PLACEHOLDER, cfg2, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    h2 = load slot+0 as i64
    r = call @sa_std_tls_client_write(h2, &MSG, 9, &slot)
    r = call @sa_std_tls_client_read(h2, &buf, 256, &slot)
    n2 = load slot+0 as i64
    c = call @chk(n2, 14)
    cnt = add cnt, c
    !c
    !n2
    r = call @sa_std_tls_client_close(h2)
    !h2
    !cfg
    !cfg2
    !slot
    !buf
    done = eq cnt, 9
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

let test_tls_client_gen ?(extra = []) ?(run_asm = true) ?(p384_chain = false)
    ?(cross_chain = false) ?(bad_eku = false) ?(bad_ca = false) name suite =
  let dir = Filename.temp_file "tlsmock" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let ca = ref cert in
  let gen =
    if p384_chain then begin
      (* GTS shape: P-384 root -> P-256 intermediate (ecdsa-SHA384)
         -> P-384 leaf (CV 0x0503).  Regression: interp chain
         verification used to be P-256-only and rejected this. *)
      let root = Filename.concat dir "root.pem" in
      let root_key = Filename.concat dir "root.key" in
      let inter = Filename.concat dir "inter.pem" in
      let inter_key = Filename.concat dir "inter.key" in
      let inter_csr = Filename.concat dir "inter.csr" in
      let leaf_csr = Filename.concat dir "leaf.csr" in
      ca := root;
      Sys.command
        (Printf.sprintf
           "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:secp384r1 \
            -nodes -keyout %s -out %s -days 3650 -subj /CN=TestRootR4 \
            -addext basicConstraints=critical,CA:TRUE,pathlen:1 \
            -addext keyUsage=critical,keyCertSign,cRLSign 2>/dev/null && \
            openssl req -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 \
            -nodes -keyout %s -out %s -subj /CN=TestWE1 2>/dev/null && \
            printf 'basicConstraints=critical,CA:TRUE,pathlen:0\\nkeyUsage=critical,keyCertSign,cRLSign\\n' > %s.ext && \
            openssl x509 -req -in %s -CA %s -CAkey %s -CAcreateserial \
            -sha384 -days 1825 -out %s -extfile %s.ext 2>/dev/null && \
            openssl req -newkey ec -pkeyopt ec_paramgen_curve:secp384r1 \
            -nodes -keyout %s -out %s -subj /CN=localhost 2>/dev/null && \
            printf 'subjectAltName=DNS:localhost,IP:127.0.0.1\\n' > %s.ext && \
            openssl x509 -req -in %s -CA %s -CAkey %s -CAcreateserial \
            -sha256 -days 730 -out %s -extfile %s.ext 2>/dev/null && \
            cat %s >> %s"
           root_key root inter_key inter_csr inter inter_csr root root_key
           inter inter key leaf_csr cert leaf_csr inter inter_key cert cert
           inter cert)
      |> fun rc ->
      if rc <> 0 || not cross_chain then rc
      else begin
        (* Cross-signed root (opencode.ai/GTS shape): server also
           presents the root subject+key re-signed by an unrelated
           CA, while the trust anchor is the self-signed root.
           Path building must terminate at the intermediate via the
           anchor and ignore the extra cross cert; a linear walk
           to the last presented cert fails. *)
        let other = Filename.concat dir "other.pem" in
        let other_key = Filename.concat dir "other.key" in
        let root_csr = Filename.concat dir "root.csr" in
        let cross = Filename.concat dir "cross.pem" in
        Sys.command
          (Printf.sprintf
             "openssl req -x509 -newkey rsa:2048 -nodes -keyout %s \
              -out %s -days 3650 -subj /CN=OtherRootCA \
              -addext basicConstraints=critical,CA:TRUE \
              -addext keyUsage=critical,keyCertSign,cRLSign \
              2>/dev/null && \
              openssl req -new -key %s -out %s -subj /CN=TestRootR4 \
              2>/dev/null && \
              printf 'basicConstraints=critical,CA:TRUE,pathlen:1\\nkeyUsage=critical,keyCertSign,cRLSign\\n' > %s.ext && \
              openssl x509 -req -in %s -CA %s -CAkey %s -CAcreateserial \
              -sha256 -days 1825 -out %s -extfile %s.ext 2>/dev/null && \
              cat %s >> %s"
             other_key other root_key root_csr cross root_csr other
             other_key cross cross cross cert)
      end
    end else if bad_eku then
      Sys.command
        (Printf.sprintf
           "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
            -nodes -subj /CN=localhost -addext \
            subjectAltName=DNS:localhost,IP:127.0.0.1 \
            -addext extendedKeyUsage=clientAuth 2>/dev/null"
           key cert)
    else if bad_ca then begin
      let root = Filename.concat dir "root.pem" in
      let root_key = Filename.concat dir "root.key" in
      let inter = Filename.concat dir "inter.pem" in
      let inter_key = Filename.concat dir "inter.key" in
      let inter_csr = Filename.concat dir "inter.csr" in
      let leaf_csr = Filename.concat dir "leaf.csr" in
      ca := root;
      Sys.command
        (Printf.sprintf
           "openssl req -x509 -newkey rsa:2048 -nodes -keyout %s -out %s \
            -days 2 -subj /CN=BadRoot \
            -addext basicConstraints=critical,CA:TRUE,pathlen:1 2>/dev/null && \
            openssl req -newkey rsa:2048 -nodes -keyout %s -out %s \
            -subj /CN=BadInter 2>/dev/null && \
            printf 'basicConstraints=critical,CA:FALSE\\n' > %s.ext && \
            openssl x509 -req -in %s -CA %s -CAkey %s -CAcreateserial \
            -days 2 -out %s -extfile %s.ext 2>/dev/null && \
            openssl req -newkey rsa:2048 -nodes -keyout %s -out %s \
            -subj /CN=localhost 2>/dev/null && \
            printf 'subjectAltName=DNS:localhost,IP:127.0.0.1\\nextendedKeyUsage=serverAuth\\n' > %s.ext && \
            openssl x509 -req -in %s -CA %s -CAkey %s -CAcreateserial \
            -days 2 -out %s -extfile %s.ext 2>/dev/null && \
            cat %s >> %s"
           root_key root inter_key inter_csr inter inter_csr root root_key
           inter inter key leaf_csr cert leaf_csr inter inter_key cert cert
           inter cert)
    end else
      Sys.command
        (Printf.sprintf
           "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
            -nodes -subj /CN=localhost -addext \
            subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
           key cert)
  in
  if gen <> 0 then report (name ^ " interp") false "openssl cert gen failed"
  else begin
    let script = Filename.concat dir "mock.py" in
    let oc = open_out script in
    output_string oc tls_mock_py;
    close_out oc;
    (* suite-restricted runs use openssl s_server -rev (python ssl has
       no set_ciphersuites); it echoes each line reversed *)
    let (pid, port, ic) =
      match suite with
      | None ->
          let (rd, wr) = Unix.pipe () in
          let pid =
            Unix.create_process "python3"
              [| "python3"; script; cert; key |] Unix.stdin wr Unix.stderr
          in
          Unix.close wr;
          let ic = Unix.in_channel_of_descr rd in
          let port = (try input_line ic with _ -> "0") in
          (pid, port, Some ic)
      | Some su ->
          let log = Filename.concat dir "s_server.log" in
          let fd =
            Unix.openfile log [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
              0o644
          in
          let pid =
            Unix.create_process "openssl"
              (Array.append
                 [| "openssl"; "s_server"; "-accept"; "127.0.0.1:0";
                    "-cert"; cert; "-key"; key; "-tls1_3"; "-ciphersuites";
                    su; "-rev"; "-naccept"; "6" |]
                 (Array.of_list extra))
              Unix.stdin fd fd
          in
          Unix.close fd;
          let rec wait_port n =
            let content =
              try
                let ic = open_in log in
                let b = Buffer.create 256 in
                (try Buffer.add_channel b ic 4096 with End_of_file -> ());
                close_in ic;
                Buffer.contents b
              with _ -> ""
            in
            let marker = "ACCEPT 127.0.0.1:" in
            let rec find i =
              if i + String.length marker > String.length content then None
              else if String.sub content i (String.length marker) = marker
              then Some (i + String.length marker)
              else find (i + 1)
            in
            match find 0 with
            | Some i ->
                let j = ref i in
                while
                  !j < String.length content
                  && content.[!j] >= '0' && content.[!j] <= '9'
                do
                  incr j
                done;
                String.sub content i (!j - i)
            | None ->
                if n <= 0 then "0"
                else begin
                  Unix.sleepf 0.1;
                  wait_port (n - 1)
                end
          in
          (pid, wait_port 50, None)
    in
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s && String.sub s i plen = pat
          then begin
            Buffer.add_string buf rep;
            go (i + plen)
          end else begin
            Buffer.add_char buf s.[i];
            go (i + 1)
          end
        end
      in
      go 0;
      Buffer.contents buf
    in
    let template =
      if bad_eku || bad_ca then
        replace_all
          (replace_all
             (replace_all tls_client_src_template
                "r = call @sa_std_tls_client_connect_config(&HOST, 9, PORT_PLACEHOLDER, cfg, &slot)\n    c = call @chk(r, 0)"
                "r = call @sa_std_tls_client_connect_config(&HOST, 9, PORT_PLACEHOLDER, cfg, &slot)\n    c = call @chk(r, -100)")
             "    h = load slot+0 as i64\n    r = call @sa_std_tls_client_write(h, &MSG, 9, &slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    r = call @sa_std_tls_client_read(h, &buf, 256, &slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    n = load slot+0 as i64\n    c = call @chk(n, 14)\n    cnt = add cnt, c\n    !c\n    !n\n    call @sa_print_bytes(&buf, 14)\n    r = call @sa_std_tls_client_close(h)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n    !h\n"
             "")
          "done = eq cnt, 9" "done = eq cnt, 5"
      else
      match suite with
      | None -> tls_client_src_template
      | Some _ ->
          replace_all
            (replace_all
               (replace_all
                  (replace_all tls_client_src_template "hello-tls\""
                     "hello-tls\\n\"")
                  "&MSG, 9" "&MSG, 10")
               "chk(n, 14)" "chk(n, 10)")
            "chk(n2, 14)" "chk(n2, 10)"
          |> fun t -> replace_all t "sa_print_bytes(&buf, 14)"
                        "sa_print_bytes(&buf, 10)"
    in
    let expected =
      if bad_eku || bad_ca then "ok\n"
      else match suite with
      | None -> "echo:hello-tlsok\n"
      | Some _ -> "slt-olleh\nok\n"
    in
    let src =
      replace_all
        (replace_all
           (replace_all template "CAPATH_PLACEHOLDER" !ca)
           "CAPATHLEN_PLACEHOLDER"
           (string_of_int (String.length !ca)))
        "PORT_PLACEHOLDER" port
    in
    (try expect_run (name ^ " interp") src 0 expected
     with e -> report (name ^ " interp") false (Printexc.to_string e));
    (if run_asm then
     try
       let m = Compile.load_source ~filename:"<tls-asm>" src in
       ignore (Compile.verify m);
       let spath = Filename.concat dir "tls.s" in
       let opath = Filename.concat dir "tls.o" in
       let bpath = Filename.concat dir "tls.bin" in
       let oc = open_out spath in
       output_string oc (Emit_asm.emit_asm m);
       close_out oc;
       let build =
         Sys.command
           (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
       in
       if build <> 0 then report (name ^ " asm") false "as/ld failed"
       else begin
         let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
         let buf = Buffer.create 64 in
         (try while true do Buffer.add_channel buf ic2 128 done
          with End_of_file -> ());
         let status = Unix.close_process_in ic2 in
         let code = match status with Unix.WEXITED c -> c | _ -> -1 in
         report (name ^ " asm")
           (code = 0 && Buffer.contents buf = expected)
           (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
       end
     with e -> report (name ^ " asm") false (Printexc.to_string e));
    (try Unix.kill pid Sys.sigkill with _ -> ());
    (try ignore (Unix.waitpid [] pid) with _ -> ());
    (match ic with Some ic -> (try close_in ic with _ -> ()) | None -> ())
  end

(* ASM DNS resolver: /etc/hosts name plus SA_DNS_NAMESERVER override
   failure path.  A fake UDP DNS server cannot reply on loopback in
   this sandbox (egress firewall EPERM), so the response-parse path
   is verified manually against the system resolver; here we pin
   hosts lookup, env override parsing, and bounded failure. *)
let test_dns_asm () =
  let src host =
    Printf.sprintf
      {|
@const HOST = utf8:"%s"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_net_to_socket_addr_first(&host: ptr, host_len: u64, port: u32, &out_handle: ptr) -> i32
@extern sa_net_addr_host(addr: u64) -> &ptr
@extern sa_net_addr_host_len(addr: u64) -> u64
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@ffi_wrapper main() -> i32:
L_ENTRY:
    slot = alloc 8
    r = call @sa_std_net_to_socket_addr_first(&HOST, %d, 80, &slot)
    c = eq r, 0
    br c -> L_Y, L_N
L_Y:
    !c
    h = load slot+0 as i64
    hp = call @sa_net_addr_host(h)
    hl = call @sa_net_addr_host_len(h)
    call @sa_print_bytes(&hp, hl)
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_N:
    !c
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
      host (String.length host)
  in
  let dir = Filename.temp_file "dnsasm" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let build host =
    let m = Compile.load_source ~filename:"<dns-asm>" (src host) in
    ignore (Compile.verify m);
    let spath = Filename.concat dir "dns.s" in
    let opath = Filename.concat dir "dns.o" in
    let bpath = Filename.concat dir "dns.bin" in
    let oc = open_out spath in
    output_string oc (Emit_asm.emit_asm m);
    close_out oc;
    if
      Sys.command
        (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
      <> 0
    then None
    else Some bpath
  in
  let run_env bpath env =
    let (rd, wr) = Unix.pipe () in
    let pid =
      Unix.create_process_env bpath [| bpath |] env Unix.stdin wr Unix.stderr
    in
    Unix.close wr;
    let ic = Unix.in_channel_of_descr rd in
    let buf = Buffer.create 64 in
    (try while true do Buffer.add_channel buf ic 128 done
     with End_of_file -> ());
    close_in ic;
    let _, status = Unix.waitpid [] pid in
    let code = match status with Unix.WEXITED c -> c | _ -> -1 in
    (code, Buffer.contents buf)
  in
  (match build "localhost" with
   | None -> report "dns asm hosts" false "as/ld failed"
   | Some bpath ->
       let code, out = run_env bpath (Unix.environment ()) in
       report "dns asm hosts" (code = 0 && out = "127.0.0.1ok\n")
         (Printf.sprintf "code=%d out=[%s]" code out));
  (match build "example.test" with
   | None -> report "dns asm env fail" false "as/ld failed"
   | Some bpath ->
       let env =
         Array.append (Unix.environment ())
           [| "SA_DNS_NAMESERVER=127.0.0.1:1" |]
       in
       let code, out = run_env bpath env in
       report "dns asm env fail" (code = 1 && out = "err\n")
         (Printf.sprintf "code=%d out=[%s]" code out))

(* M1: ASM DNS question/owner validation against a fake UDP server.
   Reject mismatched question echo and foreign owners; accept literal
   owner, CNAME chain, and mixed answers (foreign RR skipped). *)
let test_dns_validate () =
  let py =
    {|
import socket,sys,struct
mode=sys.argv[1]
s=socket.socket(socket.AF_INET,socket.SOCK_DGRAM)
s.bind(('127.0.0.1',0))
port=s.getsockname()[1]
print(port,flush=True)
s.settimeout(15)
def name(n):
    return b''.join(bytes([len(x)])+x.encode() for x in n.split('.'))+b'\x00'
def rr(owner,typ,rdata):
    return owner+struct.pack('>HHIH',typ,1,60,len(rdata))+rdata
for _ in range(6):
    try:
        q,addr=s.recvfrom(2048)
    except Exception:
        break
    question=q[12:]
    qd=1; an=1; ques=question
    ans=rr(b'\xc0\x0c',1,socket.inet_aton('1.2.3.4'))
    if mode=='badq':
        ques=name('other.test')+question[-4:]
    elif mode=='badqtype':
        ques=question[:-4]+struct.pack('>HH',28,1)
    elif mode=='qd0':
        qd=0; ques=b''
    elif mode=='upper':
        ques=name('EXAMPLE.TEST')+question[-4:]
    elif mode=='badowner':
        ans=rr(name('evil.test'),1,socket.inet_aton('6.6.6.6'))
    elif mode=='literalowner':
        ans=rr(name('example.test'),1,socket.inet_aton('1.2.3.4'))
    elif mode=='cname':
        an=2; target=name('target.test')
        ans=rr(b'\xc0\x0c',5,target)+rr(target,1,socket.inet_aton('1.2.3.4'))
    elif mode=='mixowner':
        an=2
        ans=(rr(name('evil.test'),1,socket.inet_aton('6.6.6.6'))
             +rr(b'\xc0\x0c',1,socket.inet_aton('1.2.3.4')))
    resp=q[:2]+struct.pack('>HHHHH',0x8180,qd,an,0,0)+ques+ans
    # sandbox seccomp blocks unconnected UDP sendto; connected send works.
    # Rebind per query so retry attempts from new source ports are heard.
    s.connect(addr)
    s.send(resp)
    s.close()
    s=socket.socket(socket.AF_INET,socket.SOCK_DGRAM)
    s.setsockopt(socket.SOL_SOCKET,socket.SO_REUSEADDR,1)
    s.bind(('127.0.0.1',port))
    s.settimeout(15)
|}
  in
  let src =
    {|
@const HOST = utf8:"example.test"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_net_to_socket_addr_first(&host: ptr, host_len: u64, port: u32, &out_handle: ptr) -> i32
@extern sa_net_addr_host(addr: u64) -> &ptr
@extern sa_net_addr_host_len(addr: u64) -> u64
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@ffi_wrapper main() -> i32:
L_ENTRY:
    slot = alloc 8
    r = call @sa_std_net_to_socket_addr_first(&HOST, 12, 80, &slot)
    c = eq r, 0
    br c -> L_Y, L_N
L_Y:
    !c
    h = load slot+0 as i64
    hp = call @sa_net_addr_host(h)
    hl = call @sa_net_addr_host_len(h)
    call @sa_print_bytes(&hp, hl)
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_N:
    !c
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
  in
  let dir = Filename.temp_file "dnsval" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let pypath = Filename.concat dir "fake_dns.py" in
  let oc = open_out pypath in
  output_string oc py;
  close_out oc;
  let m = Compile.load_source ~filename:"<dns-val>" src in
  ignore (Compile.verify m);
  let spath = Filename.concat dir "dns.s" in
  let opath = Filename.concat dir "dns.o" in
  let bpath = Filename.concat dir "dns.bin" in
  let oc = open_out spath in
  output_string oc (Emit_asm.emit_asm m);
  close_out oc;
  if
    Sys.command
      (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
    <> 0
  then report "dns validate" false "as/ld failed"
  else begin
    let run_mode mode =
      let (rd, wr) = Unix.pipe () in
      let pid =
        Unix.create_process "python3" [| "python3"; pypath; mode |] Unix.stdin
          wr Unix.stderr
      in
      Unix.close wr;
      let ic = Unix.in_channel_of_descr rd in
      let port = input_line ic in
      let env =
        Array.append (Unix.environment ())
          [| "SA_DNS_NAMESERVER=127.0.0.1:" ^ port |]
      in
      let (rd2, wr2) = Unix.pipe () in
      let pid2 =
        Unix.create_process_env bpath [| bpath |] env Unix.stdin wr2
          Unix.stderr
      in
      Unix.close wr2;
      let ic2 = Unix.in_channel_of_descr rd2 in
      let buf = Buffer.create 64 in
      (try while true do Buffer.add_channel buf ic2 128 done
       with End_of_file -> ());
      close_in ic2;
      let _, status = Unix.waitpid [] pid2 in
      let code = match status with Unix.WEXITED c -> c | _ -> -1 in
      (try Unix.kill pid Sys.sigkill with _ -> ());
      (try ignore (Unix.waitpid [] pid) with _ -> ());
      (try close_in ic with _ -> ());
      (code, Buffer.contents buf)
    in
    let cases =
      [
        ("good", 0, "1.2.3.4ok\n");
        ("upper", 0, "1.2.3.4ok\n");
        ("literalowner", 0, "1.2.3.4ok\n");
        ("cname", 0, "1.2.3.4ok\n");
        ("mixowner", 0, "1.2.3.4ok\n");
        ("badq", 1, "err\n");
        ("badqtype", 1, "err\n");
        ("qd0", 1, "err\n");
        ("badowner", 1, "err\n");
      ]
    in
    let fails =
      List.filter_map
        (fun (mode, ecode, eout) ->
          let code, out = run_mode mode in
          if code = ecode && out = eout then None
          else
            Some
              (Printf.sprintf "%s code=%d out=[%s]" mode code out))
        cases
    in
    report "dns validate" (fails = []) (String.concat "; " fails)
  end

let test_tls_client () = test_tls_client_gen "tls client" None

let test_tls_client_p384_chain () =
  test_tls_client_gen ~p384_chain:true "tls client p384 chain" None

let test_tls_client_cross_chain () =
  test_tls_client_gen ~p384_chain:true ~cross_chain:true
    "tls client cross chain" None

let test_tls_client_bad_eku () =
  test_tls_client_gen ~bad_eku:true "tls client bad eku" None

let test_tls_client_bad_ca () =
  test_tls_client_gen ~bad_ca:true "tls client bad ca" None

let test_tls_client_1302 () =
  test_tls_client_gen "tls client 1302" (Some "TLS_AES_256_GCM_SHA384")

let test_chacha_vectors () =
  let of_hex s =
    String.init (String.length s / 2) (fun i ->
        Char.chr (int_of_string ("0x" ^ String.sub s (2 * i) 2)))
  in
  let hex s =
    String.concat ""
      (List.init (String.length s)
         (fun i -> Printf.sprintf "%02x" (Char.code s.[i])))
  in
  let key =
    of_hex "808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f"
  in
  let nonce = of_hex "070000004041424344454647" in
  let aad = of_hex "50515253c0c1c2c3c4c5c6c7" in
  let pt =
    "Ladies and Gentlemen of the class of '99: If I could offer you only \
     one tip for the future, sunscreen would be it."
  in
  let ct, tag = Chacha.aead_encrypt ~key ~nonce ~aad pt in
  let pt2, tag2 = Chacha.aead_decrypt ~key ~nonce ~aad ct in
  let empty_ct, empty_tag =
    Chacha.aead_encrypt ~key ~nonce ~aad:"" ""
  in
  report "chacha20poly1305 rfc8439"
    (hex tag = "1ae10b594f09e26a7e902ecbd0600691"
     && String.sub (hex ct) 0 32 = "d31a8d34648e60db7b86afbc53ef7ec2"
     && pt2 = pt && tag2 = tag && empty_ct = ""
     && String.length empty_tag = 16)
    (hex tag)

let test_tls_client_1303 () =
  test_tls_client_gen "tls client 1303"
    (Some "TLS_CHACHA20_POLY1305_SHA256")

let wss_mock_py = {|#!/usr/bin/env python3
import socket, ssl, sys, hashlib, base64, struct
ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
ctx.minimum_version = ssl.TLSVersion.TLSv1_3
ctx.load_cert_chain(sys.argv[1], sys.argv[2])
srv = socket.socket()
srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
srv.bind(('127.0.0.1', 0))
srv.listen(5)
print(srv.getsockname()[1], flush=True)
for _ in range(10):
    conn, _ = srv.accept()
    try:
        ss = ctx.wrap_socket(conn, server_side=True)
    except Exception:
        conn.close()
        continue
    req = b''
    while b'\r\n\r\n' not in req:
        chunk = ss.recv(4096)
        if not chunk:
            sys.exit(1)
        req += chunk
    key = None
    for line in req.decode('latin1').split('\r\n'):
        if line.lower().startswith('sec-websocket-key:'):
            key = line.split(':', 1)[1].strip()
    accept = base64.b64encode(hashlib.sha1(
        (key + '258EAFA5-E914-47DA-95CA-C5AB0DC85B11').encode()).digest()).decode()
    if b'/bad101' in req.split(b'\r\n')[0]:
        ss.sendall(('HTTP/1.1 101 Switching Protocols\r\n'
                    'Sec-WebSocket-Accept: ' + accept + '\r\n\r\n').encode())
        ss.close()
        continue
    ss.sendall(('HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n'
                'Connection: Upgrade\r\nSec-WebSocket-Accept: ' + accept +
                '\r\n\r\n').encode())
    def read_exact(n):
        data = b''
        while len(data) < n:
            chunk = ss.recv(n - len(data))
            if not chunk:
                raise EOFError
            data += chunk
        return data
    while True:
        hdr = read_exact(2)
        opcode = hdr[0] & 0x0f
        masked = hdr[1] & 0x80
        plen = hdr[1] & 0x7f
        if plen == 126:
            plen = struct.unpack('>H', read_exact(2))[0]
        elif plen == 127:
            plen = struct.unpack('>Q', read_exact(8))[0]
        mask = read_exact(4) if masked else b'\x00' * 4
        payload = bytes(b ^ mask[i % 4] for i, b in enumerate(read_exact(plen)))
        if opcode == 8:
            break
        if opcode in (1, 2):
            out = b'echo:' + payload
            ss.sendall(bytes([0x81, len(out)]) + out)
    ss.close()
|}

let wss_client_src_template = {|
@const URL = utf8:"URL_PLACEHOLDER"
@const CAPATH = utf8:"CAPATH_PLACEHOLDER"
@const MSG = utf8:"hello-wss"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ws_client_add_ca_file(&path: ptr, path_len: u64) -> i32
@extern sa_std_ws_client_connect(&url: ptr, url_len: u64, &out_handle: ptr) -> i32
@extern sa_std_ws_client_send_text(handle: u64, &buf: ptr, len: u64) -> i32
@extern sa_std_ws_client_recv(handle: u64, &out_opcode: ptr, &out_buf: ptr) -> i32
@extern sa_std_ws_client_close(handle: u64, code: u16, &reason: ptr, reason_len: u64) -> i32
@extern sa_std_ws_client_buffer_data(buffer: u64) -> &ptr
@extern sa_std_ws_client_buffer_len(buffer: u64) -> u64
@extern sa_print_bytes(msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    r = call @sa_std_ws_client_add_ca_file(&CAPATH, CAPATHLEN_PLACEHOLDER)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ws_client_connect(&URL, URLLEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    h = load slot+0 as i64
    r = call @sa_std_ws_client_send_text(h, &MSG, 9)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    op = alloc 8
    r = call @sa_std_ws_client_recv(h, &op, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    opcode = load op+0 as u32
    c = call @chk(opcode, 1)
    cnt = add cnt, c
    !c
    !opcode
    bh = load slot+0 as i64
    n = call @sa_std_ws_client_buffer_len(bh)
    c = call @chk(n, 14)
    cnt = add cnt, c
    !c
    p = call @sa_std_ws_client_buffer_data(bh)
    call @sa_print_bytes(p, n)
    !n
    !bh
    !p
    r = call @sa_std_ws_client_close(h, 1000, &MSG, 0)
    !h
    !op
    !slot
    done = eq cnt, 6
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(ERR_MSG, 4)
    return 1
|}

let test_wss_client () =
  let dir = Filename.temp_file "wssmock" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
          -nodes -subj /CN=localhost -addext \
          subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
         key cert)
  in
  if gen <> 0 then report "wss client interp" false "openssl cert gen failed"
  else begin
    let script = Filename.concat dir "mock.py" in
    let oc = open_out script in
    output_string oc wss_mock_py;
    close_out oc;
    let (rd, wr) = Unix.pipe () in
    let pid =
      Unix.create_process "python3"
        [| "python3"; script; cert; key |]
        Unix.stdin wr Unix.stderr
    in
    Unix.close wr;
    let ic = Unix.in_channel_of_descr rd in
    let port = (try input_line ic with _ -> "0") in
    let url = "wss://localhost:" ^ port ^ "/chat" in
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s && String.sub s i plen = pat
          then begin
            Buffer.add_string buf rep;
            go (i + plen)
          end else begin
            Buffer.add_char buf s.[i];
            go (i + 1)
          end
        end
      in
      go 0;
      Buffer.contents buf
    in
    let src =
      replace_all
        (replace_all
           (replace_all
              (replace_all wss_client_src_template "URL_PLACEHOLDER" url)
              "URLLEN_PLACEHOLDER" (string_of_int (String.length url)))
           "CAPATH_PLACEHOLDER" cert)
        "CAPATHLEN_PLACEHOLDER" (string_of_int (String.length cert))
    in
    (try expect_run "wss client interp" src 0 "echo:hello-wssok\n"
     with e -> report "wss client interp" false (Printexc.to_string e));
    (try
       let m = Compile.load_source ~filename:"<wss-asm>" src in
       ignore (Compile.verify m);
       let spath = Filename.concat dir "wss.s" in
       let opath = Filename.concat dir "wss.o" in
       let bpath = Filename.concat dir "wss.bin" in
       let oc = open_out spath in
       output_string oc (Emit_asm.emit_asm m);
       close_out oc;
       let build =
         Sys.command
           (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
       in
       if build <> 0 then report "wss client asm" false "as/ld failed"
       else begin
         let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
         let buf = Buffer.create 64 in
         (try while true do Buffer.add_channel buf ic2 128 done
          with End_of_file -> ());
         let status = Unix.close_process_in ic2 in
         let code = match status with Unix.WEXITED c -> c | _ -> -1 in
         report "wss client asm"
           (code = 0 && Buffer.contents buf = "echo:hello-wssok\n")
           (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
       end
     with e -> report "wss client asm" false (Printexc.to_string e));
    (* wss v2 surface: connect_v2 over TLS, poll_v2 readable,
       read_v2 echo; -100 verify passthrough without CA;
       101 without Upgrade/Connection headers rejected. *)
    let subst src url =
      replace_all
        (replace_all
           (replace_all
              (replace_all src "URL_PLACEHOLDER" url)
              "URLLEN_PLACEHOLDER" (string_of_int (String.length url)))
           "CAPATH_PLACEHOLDER" cert)
        "CAPATHLEN_PLACEHOLDER" (string_of_int (String.length cert))
    in
    let run_both name src =
      (try expect_run (name ^ " interp") src 0 "ok\n"
       with e -> report (name ^ " interp") false (Printexc.to_string e));
      (try
         let m = Compile.load_source ~filename:("<" ^ name ^ "-asm>") src in
         ignore (Compile.verify m);
         let fname = String.map (fun ch -> if ch = ' ' then '_' else ch) name in
         let spath = Filename.concat dir (fname ^ ".s") in
         let opath = Filename.concat dir (fname ^ ".o") in
         let bpath = Filename.concat dir (fname ^ ".bin") in
         let oc = open_out spath in
         output_string oc (Emit_asm.emit_asm m);
         close_out oc;
         let build =
           Sys.command
             (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
         in
         if build <> 0 then report (name ^ " asm") false "as/ld failed"
         else begin
           let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
           let buf = Buffer.create 64 in
           (try while true do Buffer.add_channel buf ic2 128 done
            with End_of_file -> ());
           let status = Unix.close_process_in ic2 in
           let code = match status with Unix.WEXITED c -> c | _ -> -1 in
           report (name ^ " asm")
             (code = 0 && Buffer.contents buf = "ok\n")
             (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
         end
       with e -> report (name ^ " asm") false (Printexc.to_string e))
    in
    let chk = {|
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
|} in
    let tail = {|
    done = eq cnt, CNT_PLACEHOLDER
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(ERR_MSG, 4)
    return 1
|} in
    let v2_src =
      "@const URL = utf8:\"URL_PLACEHOLDER\"\n"
      ^ "@const CAPATH = utf8:\"CAPATH_PLACEHOLDER\"\n"
      ^ "@const MSG = utf8:\"hello-wss\"\n"
      ^ "@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n"
      ^ "@extern sa_http_client_new_v2(use_tls: u8, &ca: ptr, ca_len: u64, &out: ptr) -> u32\n"
      ^ "@extern sa_http_client_websocket_connect_v2(client: ptr, &url: ptr, url_len: u64, timeout_ms: u32, &out_ws: ptr) -> u32\n"
      ^ "@extern sa_http_websocket_poll_v2(ws: ptr, interests: u32, timeout_ms: u32, &out_events: ptr) -> u32\n"
      ^ "@extern sa_http_websocket_read_v2(ws: ptr, max_len: u64, &out_op: ptr, &out_ptr: ptr, &out_len: ptr) -> u32\n"
      ^ "@extern sa_http_websocket_write_v2(ws: ptr, opcode: u8, &data: ptr, data_len: u64, &out_written: ptr) -> u32\n"
      ^ "@extern sa_http_websocket_close_v2(ws: ptr, code: u16, &reason: ptr, reason_len: u64) -> u32\n"
      ^ "@extern sa_http_websocket_free_v2(ws: ptr) -> u32\n"
      ^ "@extern sa_print_bytes(msg: ptr, len: u64) -> void\n"
      ^ chk
      ^ "@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n"
      ^ "    slot = alloc 8\n"
      ^ "    r = call @sa_http_client_new_v2(1, &CAPATH, CAPATHLEN_PLACEHOLDER, &slot)\n"
      ^ "    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n"
      ^ "    client = load slot+0 as i64\n"
      ^ "    r = call @sa_http_client_websocket_connect_v2(client, &URL, URLLEN_PLACEHOLDER, 5000, &slot)\n"
      ^ "    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n"
      ^ "    ws = load slot+0 as i64\n"
      ^ "    r = call @sa_http_websocket_write_v2(ws, 1, &MSG, 9, &slot)\n"
      ^ "    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n"
      ^ "    r = call @sa_http_websocket_poll_v2(ws, 1, 5000, &slot)\n"
      ^ "    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n"
      ^ "    ev = load slot+0 as u32\n"
      ^ "    c = call @chk(ev, 1)\n    cnt = add cnt, c\n    !c\n    !ev\n"
      ^ "    op = alloc 8\n    dp = alloc 8\n    dl = alloc 8\n"
      ^ "    r = call @sa_http_websocket_read_v2(ws, 4096, &op, &dp, &dl)\n"
      ^ "    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n"
      ^ "    n = load dl+0 as i64\n"
      ^ "    c = call @chk(n, 14)\n    cnt = add cnt, c\n    !c\n    !n\n"
      ^ "    r = call @sa_http_websocket_close_v2(ws, 1000, &MSG, 0)\n"
      ^ "    r = call @sa_http_websocket_free_v2(ws)\n"
      ^ "    !client\n    !ws\n    !op\n    !dp\n    !dl\n    !slot\n"
      ^ replace_all tail "CNT_PLACEHOLDER" "7"
    in
    run_both "wss v2" (subst v2_src url);
    let verify_src =
      "@const URL = utf8:\"URL_PLACEHOLDER\"\n"
      ^ "@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n"
      ^ "@extern sa_std_ws_client_connect(&url: ptr, url_len: u64, &out: ptr) -> i32\n"
      ^ "@extern sa_print_bytes(msg: ptr, len: u64) -> void\n"
      ^ chk
      ^ "@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n"
      ^ "    slot = alloc 8\n"
      ^ "    r = call @sa_std_ws_client_connect(&URL, URLLEN_PLACEHOLDER, &slot)\n"
      ^ "    c = call @chk(r, -100)\n    cnt = add cnt, c\n    !c\n"
      ^ "    h = load slot+0 as i64\n"
      ^ "    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    !h\n    !slot\n"
      ^ replace_all tail "CNT_PLACEHOLDER" "2"
    in
    let cert2 = Filename.concat dir "cert2.pem" in
    let key2 = Filename.concat dir "key2.pem" in
    let gen2 =
      Sys.command
        (Printf.sprintf
           "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
            -nodes -subj /CN=localhost -addext \
            subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
           key2 cert2)
    in
    if gen2 <> 0 then report "wss verify interp" false "cert2 gen failed"
    else begin
      let (rd2, wr2) = Unix.pipe () in
      let pid2 =
        Unix.create_process "python3"
          [| "python3"; script; cert2; key2 |]
          Unix.stdin wr2 Unix.stderr
      in
      Unix.close wr2;
      let ic2 = Unix.in_channel_of_descr rd2 in
      let port2 = (try input_line ic2 with _ -> "0") in
      run_both "wss verify"
        (subst verify_src ("wss://localhost:" ^ port2 ^ "/chat"));
      (try Unix.kill pid2 Sys.sigkill with _ -> ());
      (try ignore (Unix.waitpid [] pid2) with _ -> ());
      (try close_in ic2 with _ -> ())
    end;
    let bad101_src =
      "@const URL = utf8:\"URL_PLACEHOLDER\"\n"
      ^ "@const CAPATH = utf8:\"CAPATH_PLACEHOLDER\"\n"
      ^ "@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n"
      ^ "@extern sa_http_client_new_v2(use_tls: u8, &ca: ptr, ca_len: u64, &out: ptr) -> u32\n"
      ^ "@extern sa_http_client_websocket_connect_v2(client: ptr, &url: ptr, url_len: u64, timeout_ms: u32, &out_ws: ptr) -> u32\n"
      ^ "@extern sa_print_bytes(msg: ptr, len: u64) -> void\n"
      ^ chk
      ^ "@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n"
      ^ "    slot = alloc 8\n"
      ^ "    r = call @sa_http_client_new_v2(1, &CAPATH, CAPATHLEN_PLACEHOLDER, &slot)\n"
      ^ "    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n"
      ^ "    client = load slot+0 as i64\n"
      ^ "    r = call @sa_http_client_websocket_connect_v2(client, &URL, URLLEN_PLACEHOLDER, 5000, &slot)\n"
      ^ "    c = call @chk(r, 6)\n    cnt = add cnt, c\n    !c\n"
      ^ "    h = load slot+0 as i64\n"
      ^ "    c = call @chk(h, 0)\n    cnt = add cnt, c\n    !c\n    !h\n    !client\n    !slot\n"
      ^ replace_all tail "CNT_PLACEHOLDER" "3"
    in
    run_both "wss bad101"
      (subst bad101_src ("wss://localhost:" ^ port ^ "/bad101"));
    (try Unix.kill pid Sys.sigkill with _ -> ());
    (try ignore (Unix.waitpid [] pid) with _ -> ());
    (try close_in ic with _ -> ())
  end


let tls_server_src_template = {|
@const HOST = utf8:"127.0.0.1"
@const CERTPATH = utf8:"CERTPATH_PLACEHOLDER"
@const KEYPATH = utf8:"KEYPATH_PLACEHOLDER"
@const ALPN = utf8:"h2,http/1.1"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_net_tcp_listen(&host: ptr, host_len: u64, port: u32, &out_handle: ptr, &out_bound_port: ptr) -> i32
@extern sa_std_net_tcp_accept(listener: u64, &out_handle: ptr) -> i32
@extern sa_std_tls_server_supported(&out: ptr) -> i32
@extern sa_std_tls_server_ctx_create(&cert_path: ptr, cert_path_len: u64, &key_path: ptr, key_path_len: u64, &out_ctx: ptr) -> i32
@extern sa_std_tls_server_ctx_set_alpn(ctx: u64, &protos: ptr, protos_len: u64) -> i32
@extern sa_std_tls_server_accept(ctx: u64, fd: i32, &out_ssl: ptr) -> i32
@extern sa_std_tls_server_read(ssl: u64, &out: ptr, cap: u64, &out_read: ptr) -> i32
@extern sa_std_tls_server_write(ssl: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32
@extern sa_std_tls_server_negotiated_json(ssl: u64, &out_handle: ptr) -> i32
@extern sa_std_tls_server_peer_cert_chain_json(ssl: u64, &out_handle: ptr) -> i32
@extern sa_std_tls_server_buffer_len(buffer: u64) -> u64
@extern sa_std_tls_server_buffer_free(buffer: u64) -> i32
@extern sa_std_tls_server_close(ssl: u64) -> i32
@extern sa_std_tls_server_ctx_free(ctx: u64) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    pslot = alloc 8
    buf = alloc 256
    r = call @sa_std_tls_server_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_tls_server_ctx_create(&CERTPATH, CERTPATHLEN_PLACEHOLDER, &KEYPATH, KEYPATHLEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    ctx = load slot+0 as i64
    r = call @sa_std_tls_server_ctx_set_alpn(ctx, &ALPN, 11)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_net_tcp_listen(&HOST, 9, PORT_PLACEHOLDER, &slot, &pslot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    listener = load slot+0 as i64
    r = call @sa_std_net_tcp_accept(listener, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    stream = load slot+0 as i64
    r = call @sa_std_tls_server_accept(ctx, stream, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    ssl = load slot+0 as i64
    r = call @sa_std_tls_server_read(ssl, &buf, 256, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    n = load slot+0 as i64
    c = call @chk(n, 9)
    cnt = add cnt, c
    !c
    r = call @sa_std_tls_server_write(ssl, &buf, n, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !n
    r = call @sa_std_tls_server_negotiated_json(ssl, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bh = load slot+0 as i64
    bl = call @sa_std_tls_server_buffer_len(bh)
    c = call @chk(bl, 67)
    cnt = add cnt, c
    !c
    !bl
    !bh
    r = call @sa_std_tls_server_peer_cert_chain_json(ssl, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bh = load slot+0 as i64
    bl = call @sa_std_tls_server_buffer_len(bh)
    c = call @chk(bl, 19)
    cnt = add cnt, c
    !c
    !bl
    r = call @sa_std_tls_server_buffer_free(bh)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !bh
    r = call @sa_std_tls_server_close(ssl)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !ssl
    !stream
    !listener
    r = call @sa_std_tls_server_ctx_free(ctx)
    !ctx
    !slot
    !pslot
    !buf
    done = eq cnt, 16
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

let test_tls_server () =
  let dir = Filename.temp_file "tlssrv" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
          -nodes -subj /CN=localhost -addext \
          subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
         key cert)
  in
  if gen <> 0 then report "tls server interp" false "openssl cert gen failed"
  else begin
    (* reserve a free port *)
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s && String.sub s i plen = pat
          then begin
            Buffer.add_string buf rep;
            go (i + plen)
          end else begin
            Buffer.add_char buf s.[i];
            go (i + 1)
          end
        end
      in
      go 0;
      Buffer.contents buf
    in
    let src =
      replace_all
        (replace_all
           (replace_all
              (replace_all
                 (replace_all tls_server_src_template "CERTPATH_PLACEHOLDER"
                    cert)
                 "CERTPATHLEN_PLACEHOLDER" (string_of_int (String.length cert)))
              "KEYPATH_PLACEHOLDER" key)
           "KEYPATHLEN_PLACEHOLDER" (string_of_int (String.length key)))
        "PORT_PLACEHOLDER" (string_of_int port)
    in
    (* python TLS client in a thread: verified chain + ALPN + echo *)
    let client_py = Filename.concat dir "client.py" in
    let oc = open_out client_py in
    output_string oc
      (Printf.sprintf
         "import socket, ssl, sys, time\n\
          ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)\n\
          ctx.minimum_version = ssl.TLSVersion.TLSv1_3\n\
          ctx.load_verify_locations(%S)\n\
          ctx.set_alpn_protocols(['http/1.1', 'h2'])\n\
          for _ in range(100):\n\
          \    try:\n\
          \        raw = socket.create_connection(('127.0.0.1', %d), 5)\n\
          \        break\n\
          \    except OSError:\n\
          \        time.sleep(0.1)\n\
          ss = ctx.wrap_socket(raw, server_hostname='localhost')\n\
          assert ss.version() == 'TLSv1.3', ss.version()\n\
          assert ss.selected_alpn_protocol() == 'h2', ss.selected_alpn_protocol()\n\
          ss.sendall(b'hello-srv')\n\
          data = ss.recv(64)\n\
          assert data == b'hello-srv', data\n\
          ss.close()\n"
         cert port);
    close_out oc;
    let pid =
      Unix.create_process "python3" [| "python3"; client_py |] Unix.stdin
        Unix.stdout Unix.stderr
    in
    (try expect_run "tls server interp" src 0 "ok\n"
     with e -> report "tls server interp" false (Printexc.to_string e));
    let (_, status) = Unix.waitpid [] pid in
    report "tls server python client"
      (status = Unix.WEXITED 0)
      "python client failed"
  end



(* DTLS B1 ctx: create/free real in both backends, tls/dtls handle
   namespaces isolated, accept of valid ctx with fd<0 -> -22. *)
let dtls_ctx_src_template = {|
@const CERT = utf8:"CERTPATH_PLACEHOLDER"
@const KEY = utf8:"KEYPATH_PLACEHOLDER"
@const MISSING = utf8:"/nonexistent/nope.pem"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_dtls_server_ctx_create(&cert_path: ptr, cert_path_len: u64, &key_path: ptr, key_path_len: u64, &out_ctx: ptr) -> i32
@extern sa_std_dtls_server_ctx_free(ctx: u64) -> i32
@extern sa_std_dtls_server_accept(ctx: u64, fd: i32, &out_ssl: ptr) -> i32
@extern sa_std_tls_server_ctx_free(ctx: u64) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    slot2 = alloc 8
    store slot+0, 77 as i64
    r = call @sa_std_dtls_server_ctx_create(&MISSING, 21, &KEY, KEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_dtls_server_ctx_create(&CERT, 4096, &KEY, KEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    r = call @sa_std_dtls_server_ctx_create(&CERT, CERTLEN_PLACEHOLDER, &KEY, KEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    ctx = load slot+0 as i64
    big = gt ctx, 0
    c = call @chk(big, 1)
    cnt = add cnt, c
    !c
    !big
    neg = sub 0, 1
    store slot2+0, 77 as i64
    r = call @sa_std_dtls_server_accept(ctx, neg, &slot2)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    v = load slot2+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    !neg
    r = call @sa_std_tls_server_ctx_free(ctx)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    r = call @sa_std_dtls_server_ctx_free(ctx)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_dtls_server_ctx_free(ctx)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    !ctx
    !slot
    !slot2
    done = eq cnt, 10
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

let test_dtls_ctx () =
  let replace_all s pat rep =
    let buf = Buffer.create (String.length s) in
    let plen = String.length pat in
    let rec go i =
      if i < String.length s then begin
        if i + plen <= String.length s && String.sub s i plen = pat
        then begin Buffer.add_string buf rep; go (i + plen) end
        else begin Buffer.add_char buf s.[i]; go (i + 1) end
      end
    in
    go 0; Buffer.contents buf
  in
  let dir = Filename.temp_file "dtlsctx" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 \
          -keyout %s -out %s -days 2 -nodes -subj /CN=localhost \
          2>/dev/null" key cert)
  in
  if gen <> 0 then report "dtls ctx" false "openssl cert gen failed"
  else begin
    let src =
      dtls_ctx_src_template
      |> (fun s -> replace_all s "CERTPATH_PLACEHOLDER" cert)
      |> (fun s -> replace_all s "CERTLEN_PLACEHOLDER"
             (string_of_int (String.length cert)))
      |> (fun s -> replace_all s "KEYPATH_PLACEHOLDER" key)
      |> (fun s -> replace_all s "KEYLEN_PLACEHOLDER"
             (string_of_int (String.length key)))
    in
    (try expect_run "dtls ctx interp" src 0 "ok\n"
     with e -> report "dtls ctx interp" false (Printexc.to_string e));
    (try
       let m = Compile.load_source ~filename:"<dtls-ctx>" src in
       ignore (Compile.verify m);
       let spath = Filename.concat dir "dtls.s" in
       let opath = Filename.concat dir "dtls.o" in
       let bpath = Filename.concat dir "dtls.bin" in
       let oc = open_out spath in
       output_string oc (Emit_asm.emit_asm m);
       close_out oc;
       let build =
         Sys.command
           (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
       in
       if build <> 0 then report "dtls ctx asm" false "as/ld failed"
       else begin
         let ic = Unix.open_process_in (bpath ^ " 2>/dev/null") in
         let buf = Buffer.create 64 in
         (try while true do Buffer.add_channel buf ic 128 done
          with End_of_file -> ());
         let status = Unix.close_process_in ic in
         let code = match status with Unix.WEXITED c -> c | _ -> -1 in
         report "dtls ctx asm"
           (code = 0 && Buffer.contents buf = "ok\n")
           (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
       end
     with e -> report "dtls ctx asm" false (Printexc.to_string e))
  end

(* ctx key-match parity: Ed25519 and EC (no embedded public key)
   mismatch must fail create_memory (-5) in both backends; matching
   derived public keys succeed.  DTLS file ctx with mismatched Ed
   key creates but accept fails -5 before any IO. *)
let ctx_match_src_template = {|
@const ED_CERT = utf8:"EDCERT_PLACEHOLDER"
@const ED_KEY = utf8:"EDKEY_PLACEHOLDER"
@const ED2_KEY = utf8:"ED2KEY_PLACEHOLDER"
@const EC_CERT = utf8:"ECCERT_PLACEHOLDER"
@const EC_KEY = utf8:"ECKEY_PLACEHOLDER"
@const EC2_KEY = utf8:"EC2KEY_PLACEHOLDER"
@const EC384_CERT = utf8:"EC384CERT_PLACEHOLDER"
@const EC384_KEY = utf8:"EC384KEY_PLACEHOLDER"
@const EC3842_KEY = utf8:"EC3842KEY_PLACEHOLDER"
@const ED_CERT_PATH = utf8:"EDCERTPATH_PLACEHOLDER"
@const ED2_KEY_PATH = utf8:"ED2KEYPATH_PLACEHOLDER"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_tls_server_ctx_create_memory(&cert_pem: ptr, cert_pem_len: u64, &key_pem: ptr, key_pem_len: u64, &out_ctx: ptr) -> i32
@extern sa_std_tls_server_ctx_free(ctx: u64) -> i32
@extern sa_std_dtls_server_ctx_create(&cert_path: ptr, cert_path_len: u64, &key_path: ptr, key_path_len: u64, &out_ctx: ptr) -> i32
@extern sa_std_dtls_server_ctx_free(ctx: u64) -> i32
@extern sa_std_dtls_server_accept(ctx: u64, fd: i32, &out_ssl: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    slot2 = alloc 8
    r = call @sa_std_tls_server_ctx_create_memory(&ED_CERT, EDCERTLEN_PLACEHOLDER, &ED_KEY, EDKEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    ctx = load slot+0 as i64
    r = call @sa_std_tls_server_ctx_free(ctx)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    !ctx
    r = call @sa_std_tls_server_ctx_create_memory(&ED_CERT, EDCERTLEN_PLACEHOLDER, &ED2_KEY, ED2KEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create_memory(&EC_CERT, ECCERTLEN_PLACEHOLDER, &EC_KEY, ECKEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    ctx = load slot+0 as i64
    r = call @sa_std_tls_server_ctx_free(ctx)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    !ctx
    r = call @sa_std_tls_server_ctx_create_memory(&EC_CERT, ECCERTLEN_PLACEHOLDER, &EC2_KEY, EC2KEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create_memory(&EC384_CERT, EC384CERTLEN_PLACEHOLDER, &EC384_KEY, EC384KEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    ctx = load slot+0 as i64
    r = call @sa_std_tls_server_ctx_free(ctx)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    !ctx
    r = call @sa_std_tls_server_ctx_create_memory(&EC384_CERT, EC384CERTLEN_PLACEHOLDER, &EC3842_KEY, EC3842KEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create_memory(&EC_CERT, ECCERTLEN_PLACEHOLDER, &EC384_KEY, EC384KEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_tls_server_ctx_create_memory(&ED_CERT, EDCERTLEN_PLACEHOLDER, &EC_KEY, ECKEYLEN_PLACEHOLDER, &slot)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    !r
    r = call @sa_std_dtls_server_ctx_create(&ED_CERT_PATH, EDCERTPATHLEN_PLACEHOLDER, &ED2_KEY_PATH, ED2KEYPATHLEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    ctx = load slot+0 as i64
    store slot2+0, 77 as i64
    r = call @sa_std_dtls_server_accept(ctx, 3, &slot2)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    !r
    v = load slot2+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_dtls_server_ctx_free(ctx)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !r
    !ctx
    !slot
    !slot2
    done = eq cnt, 15
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

let test_ctx_match () =
  let replace_all s pat rep =
    let buf = Buffer.create (String.length s) in
    let plen = String.length pat in
    let rec go i =
      if i < String.length s then begin
        if i + plen <= String.length s && String.sub s i plen = pat
        then begin Buffer.add_string buf rep; go (i + plen) end
        else begin Buffer.add_char buf s.[i]; go (i + 1) end
      end
    in
    go 0; Buffer.contents buf
  in
  let dir = Filename.temp_file "ctxmatch" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let p name = Filename.concat dir name in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey ed25519 -keyout %s -out %s \
          -days 2 -nodes -subj /CN=localhost 2>/dev/null && \
          openssl genpkey -algorithm ed25519 -out %s 2>/dev/null && \
          openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 \
          -keyout %s -out %s -days 2 -nodes -subj /CN=localhost \
          2>/dev/null && \
          openssl ec -in %s -no_public -out %s 2>/dev/null && \
          openssl genpkey -algorithm EC -pkeyopt ec_paramgen_curve:P-256 \
          -out %s 2>/dev/null && \
          openssl ec -in %s -no_public -out %s 2>/dev/null && \
          openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-384 \
          -keyout %s -out %s -days 2 -nodes -subj /CN=localhost \
          2>/dev/null && \
          openssl ec -in %s -no_public -out %s 2>/dev/null && \
          openssl genpkey -algorithm EC -pkeyopt ec_paramgen_curve:P-384 \
          -out %s 2>/dev/null && \
          openssl ec -in %s -no_public -out %s 2>/dev/null"
         (p "ed_key.pem") (p "ed_cert.pem") (p "ed2_key.pem")
         (p "ec_key_full.pem") (p "ec_cert.pem") (p "ec_key_full.pem")
         (p "ec_key.pem") (p "ec2_key_full.pem") (p "ec2_key_full.pem")
         (p "ec2_key.pem")
         (p "ec384_key_full.pem") (p "ec384_cert.pem")
         (p "ec384_key_full.pem") (p "ec384_key.pem")
         (p "ec3842_key_full.pem") (p "ec3842_key_full.pem")
         (p "ec3842_key.pem"))
  in
  if gen <> 0 then report "ctx match" false "openssl cert gen failed"
  else begin
    let read_file path =
      let ic = open_in_bin path in
      let len = in_channel_length ic in
      let buf = Bytes.create len in
      really_input ic buf 0 len;
      close_in ic;
      Bytes.to_string buf
    in
    let esc s =
      let buf = Buffer.create (String.length s * 2) in
      String.iter
        (fun ch ->
           if ch = '\n' then Buffer.add_string buf "\\n"
           else Buffer.add_char buf ch)
        s;
      Buffer.contents buf
    in
    let pem name =
      let s = read_file (p name) in
      (esc s, string_of_int (String.length s))
    in
    let (ed_cert, ed_cert_len) = pem "ed_cert.pem" in
    let (ed_key, ed_key_len) = pem "ed_key.pem" in
    let (ed2_key, ed2_key_len) = pem "ed2_key.pem" in
    let (ec_cert, ec_cert_len) = pem "ec_cert.pem" in
    let (ec_key, ec_key_len) = pem "ec_key.pem" in
    let (ec2_key, ec2_key_len) = pem "ec2_key.pem" in
    let (ec384_cert, ec384_cert_len) = pem "ec384_cert.pem" in
    let (ec384_key, ec384_key_len) = pem "ec384_key.pem" in
    let (ec3842_key, ec3842_key_len) = pem "ec3842_key.pem" in
    let src =
      ctx_match_src_template
      |> (fun s -> replace_all s "EDCERTPATHLEN_PLACEHOLDER"
             (string_of_int (String.length (p "ed_cert.pem"))))
      |> (fun s -> replace_all s "ED2KEYPATHLEN_PLACEHOLDER"
             (string_of_int (String.length (p "ed2_key.pem"))))
      |> (fun s -> replace_all s "EDCERTPATH_PLACEHOLDER" (p "ed_cert.pem"))
      |> (fun s -> replace_all s "ED2KEYPATH_PLACEHOLDER" (p "ed2_key.pem"))
      |> (fun s -> replace_all s "EC384CERTLEN_PLACEHOLDER" ec384_cert_len)
      |> (fun s -> replace_all s "EC3842KEYLEN_PLACEHOLDER" ec3842_key_len)
      |> (fun s -> replace_all s "EC384KEYLEN_PLACEHOLDER" ec384_key_len)
      |> (fun s -> replace_all s "EC384CERT_PLACEHOLDER" ec384_cert)
      |> (fun s -> replace_all s "EC3842KEY_PLACEHOLDER" ec3842_key)
      |> (fun s -> replace_all s "EC384KEY_PLACEHOLDER" ec384_key)
      |> (fun s -> replace_all s "EDCERTLEN_PLACEHOLDER" ed_cert_len)
      |> (fun s -> replace_all s "ED2KEYLEN_PLACEHOLDER" ed2_key_len)
      |> (fun s -> replace_all s "EDKEYLEN_PLACEHOLDER" ed_key_len)
      |> (fun s -> replace_all s "EDCERT_PLACEHOLDER" ed_cert)
      |> (fun s -> replace_all s "ED2KEY_PLACEHOLDER" ed2_key)
      |> (fun s -> replace_all s "EDKEY_PLACEHOLDER" ed_key)
      |> (fun s -> replace_all s "ECCERTLEN_PLACEHOLDER" ec_cert_len)
      |> (fun s -> replace_all s "EC2KEYLEN_PLACEHOLDER" ec2_key_len)
      |> (fun s -> replace_all s "ECKEYLEN_PLACEHOLDER" ec_key_len)
      |> (fun s -> replace_all s "ECCERT_PLACEHOLDER" ec_cert)
      |> (fun s -> replace_all s "EC2KEY_PLACEHOLDER" ec2_key)
      |> (fun s -> replace_all s "ECKEY_PLACEHOLDER" ec_key)
    in
    (try expect_run "ctx match interp" src 0 "ok\n"
     with e -> report "ctx match interp" false (Printexc.to_string e));
    (try
       let m = Compile.load_source ~filename:"<ctx-match>" src in
       ignore (Compile.verify m);
       let spath = Filename.concat dir "ctxmatch.s" in
       let opath = Filename.concat dir "ctxmatch.o" in
       let bpath = Filename.concat dir "ctxmatch.bin" in
       let oc = open_out spath in
       output_string oc (Emit_asm.emit_asm m);
       close_out oc;
       let build =
         Sys.command
           (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
       in
       if build <> 0 then report "ctx match asm" false "as/ld failed"
       else begin
         let ic = Unix.open_process_in (bpath ^ " 2>/dev/null") in
         let buf = Buffer.create 64 in
         (try while true do Buffer.add_channel buf ic 128 done
          with End_of_file -> ());
         let status = Unix.close_process_in ic in
         let code = match status with Unix.WEXITED c -> c | _ -> -1 in
         report "ctx match asm"
           (code = 0 && Buffer.contents buf = "ok\n")
           (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
       end
     with e -> report "ctx match asm" false (Printexc.to_string e))
  end

(* ASM tls_server S2 e2e: native binary + python ssl client, verified
   chain + server-priority ALPN + echo, for RSA / EC P-256 / Ed25519. *)
let test_tls_server_asm () =
  let replace_all s pat rep =
    let buf = Buffer.create (String.length s) in
    let plen = String.length pat in
    let rec go i =
      if i < String.length s then begin
        if i + plen <= String.length s && String.sub s i plen = pat
        then begin
          Buffer.add_string buf rep;
          go (i + plen)
        end else begin
          Buffer.add_char buf s.[i];
          go (i + 1)
        end
      end
    in
    go 0;
    Buffer.contents buf
  in
  let run_one name newkey =
    let dir = Filename.temp_file "tlssrvasm" "" in
    Sys.remove dir;
    Unix.mkdir dir 0o755;
    let cert = Filename.concat dir "cert.pem" in
    let key = Filename.concat dir "key.pem" in
    let gen =
      Sys.command
        (Printf.sprintf
           "openssl req -x509 -newkey %s -keyout %s -out %s -days 2 \
            -nodes -subj /CN=localhost -addext \
            subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
           newkey key cert)
    in
    if gen <> 0 then
      report ("tls server asm " ^ name) false "openssl cert gen failed"
    else begin
      let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      let port =
        match Unix.getsockname probe with
        | Unix.ADDR_INET (_, p) -> p
        | _ -> 0
      in
      Unix.close probe;
      let src =
        replace_all
          (replace_all
             (replace_all
                (replace_all
                   (replace_all tls_server_src_template "CERTPATH_PLACEHOLDER"
                      cert)
                   "CERTPATHLEN_PLACEHOLDER"
                   (string_of_int (String.length cert)))
                "KEYPATH_PLACEHOLDER" key)
             "KEYPATHLEN_PLACEHOLDER" (string_of_int (String.length key)))
          "PORT_PLACEHOLDER" (string_of_int port)
      in
      let client_py = Filename.concat dir "client.py" in
      let oc = open_out client_py in
      output_string oc
        (Printf.sprintf
           "import socket, ssl, sys, time\n\
            ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)\n\
            ctx.minimum_version = ssl.TLSVersion.TLSv1_3\n\
            ctx.load_verify_locations(%S)\n\
            ctx.set_alpn_protocols(['http/1.1', 'h2'])\n\
            for _ in range(100):\n\
            \    try:\n\
            \        raw = socket.create_connection(('127.0.0.1', %d), 5)\n\
            \        break\n\
            \    except OSError:\n\
            \        time.sleep(0.1)\n\
            ss = ctx.wrap_socket(raw, server_hostname='localhost')\n\
            assert ss.version() == 'TLSv1.3', ss.version()\n\
            assert ss.selected_alpn_protocol() == 'h2', ss.selected_alpn_protocol()\n\
            assert ss.cipher()[0] == 'TLS_AES_128_GCM_SHA256', ss.cipher()\n\
            ss.sendall(b'hello-srv')\n\
            data = ss.recv(64)\n\
            assert data == b'hello-srv', data\n\
            ss.close()\n"
           cert port);
      close_out oc;
      (try
         let m = Compile.load_source ~filename:"<asm-tls-server>" src in
         ignore (Compile.verify m);
         let spath = Filename.concat dir "srv.s" in
         let opath = Filename.concat dir "srv.o" in
         let bpath = Filename.concat dir "srv.bin" in
         let oc = open_out spath in
         output_string oc (Emit_asm.emit_asm m);
         close_out oc;
         let build =
           Sys.command
             (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
                opath)
         in
         if build <> 0 then
           report ("tls server asm " ^ name) false "as/ld failed"
         else begin
           let cpid =
             Unix.create_process "python3" [| "python3"; client_py |]
               Unix.stdin Unix.stdout Unix.stderr
           in
           let outpath = Filename.concat dir "srv.out" in
           let outfd =
             Unix.openfile outpath [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
               0o644
           in
           let spid =
             Unix.create_process bpath [| bpath |] Unix.stdin outfd
               Unix.stderr
           in
           Unix.close outfd;
           let (_, sstatus) = Unix.waitpid [] spid in
           let (_, cstatus) = Unix.waitpid [] cpid in
           let ic = open_in outpath in
           let out =
             try really_input_string ic (in_channel_length ic)
             with _ -> ""
           in
           close_in ic;
           report ("tls server asm " ^ name)
             (sstatus = Unix.WEXITED 0 && out = "ok\n")
             (Printf.sprintf "server status/out=[%s]" out);
           report ("tls server asm " ^ name ^ " python client")
             (cstatus = Unix.WEXITED 0)
             "python client failed"
         end
       with e ->
         report ("tls server asm " ^ name) false (Printexc.to_string e))
    end
  in
  run_one "rsa" "rsa:2048";
  run_one "ec256" "ec -pkeyopt ec_paramgen_curve:P-256";
  run_one "ec384" "ec -pkeyopt ec_paramgen_curve:P-384";
  run_one "ed25519" "ed25519"

(* tls_server forced-suite e2e: openssl s_client offering only one
   suite (1302 SHA-384/48B secrets/AES-256, or 1303 ChaCha20-
   Poly1305/SHA-256/32B key), interp or ASM server route. *)
let test_tls_server_suite_run suite mtls asm_route =
  let tname =
    Printf.sprintf "tls server %s %s%s openssl"
      (if asm_route then "asm" else "interp") suite
      (if mtls then " mtls" else "")
  in
  let suite_name =
    if suite = "1303" then "TLS_CHACHA20_POLY1305_SHA256"
    else "TLS_AES_256_GCM_SHA384"
  in
  let replace_all s pat rep =
    let buf = Buffer.create (String.length s) in
    let plen = String.length pat in
    let rec go i =
      if i < String.length s then begin
        if i + plen <= String.length s && String.sub s i plen = pat
        then begin
          Buffer.add_string buf rep;
          go (i + plen)
        end else begin
          Buffer.add_char buf s.[i];
          go (i + 1)
        end
      end
    in
    go 0;
    Buffer.contents buf
  in
  let dir = Filename.temp_file "tlssrv1302" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
          -nodes -subj /CN=localhost -addext \
          subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
         key cert)
  in
  if gen <> 0 then
    report tname false "openssl cert gen failed"
  else begin
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let src =
      replace_all
        (replace_all
           (replace_all
              (replace_all
                 (replace_all tls_server_src_template "CERTPATH_PLACEHOLDER"
                    cert)
                 "CERTPATHLEN_PLACEHOLDER"
                 (string_of_int (String.length cert)))
              "KEYPATH_PLACEHOLDER" key)
           "KEYPATHLEN_PLACEHOLDER" (string_of_int (String.length key)))
        "PORT_PLACEHOLDER" (string_of_int port)
    in
    let src =
      if suite = "1303" then
        replace_all src "c = call @chk(bl, 67)" "c = call @chk(bl, 73)"
      else src
    in
    let src =
      if not mtls then src
      else
        replace_all
          (replace_all
             (replace_all src
                "@extern sa_std_tls_server_accept"
                ("@const CAPATH = utf8:\"" ^ cert ^ "\"\n"
                 ^ "@extern sa_std_tls_server_ctx_require_client_cert(ctx: u64, &ca_path: ptr, ca_path_len: u64) -> i32\n"
                 ^ "@extern sa_std_tls_server_accept"))
             "    ctx = load slot+0 as i64\n"
             ("    ctx = load slot+0 as i64\n"
              ^ "    r = call @sa_std_tls_server_ctx_require_client_cert(ctx, &CAPATH, "
              ^ string_of_int (String.length cert) ^ ")\n"))
          "    c = call @chk(bl, 19)\n" "    c = 1\n"
    in
    let driver_py = Filename.concat dir "driver.py" in
    let oc = open_out driver_py in
    output_string oc
      (Printf.sprintf
         "import subprocess, sys, time\n\
          time.sleep(1.0)\n\
          cmd = ['openssl', 's_client', '-tls1_3', '-ciphersuites',\n\
          \       %S, '-connect', '127.0.0.1:%d',\n\
          \       '-CAfile', %S, '-servername', 'localhost',\n\
          \       '-verify_hostname', 'localhost', '-verify_return_error',\n\
          \       '-brief', '-alpn', 'h2,http/1.1'%s]\n\
          p = subprocess.Popen(cmd, stdin=subprocess.PIPE,\n\
          \                     stdout=subprocess.PIPE,\n\
          \                     stderr=subprocess.STDOUT)\n\
          time.sleep(2.0)\n\
          p.stdin.write(b'hello-srv')\n\
          p.stdin.flush()\n\
          time.sleep(2.0)\n\
          p.stdin.close()\n\
          out = p.stdout.read().decode(errors='replace')\n\
          p.wait(timeout=10)\n\
          ok = (%S in out\n\
          \      and 'Verification: OK' in out and 'hello-srv' in out)\n\
          if not ok:\n\
          \    sys.stderr.write(out)\n\
          sys.exit(0 if ok else 1)\n"
         suite_name port cert
         (if mtls then Printf.sprintf ", '-cert', %S, '-key', %S" cert key else "")
         suite_name);
    close_out oc;
    (try
       if not asm_route then begin
         let cpid =
           Unix.create_process "python3" [| "python3"; driver_py |]
             Unix.stdin Unix.stdout Unix.stderr
         in
         (try expect_run tname src 0 "ok\n"
          with e -> report tname false (Printexc.to_string e));
         let (_, cstatus) = Unix.waitpid [] cpid in
         report (tname ^ " client") (cstatus = Unix.WEXITED 0)
           "openssl client failed"
       end else begin
       let m = Compile.load_source ~filename:"<asm-tls-server-suite>" src in
       ignore (Compile.verify m);
       let spath = Filename.concat dir "srv.s" in
       let opath = Filename.concat dir "srv.o" in
       let bpath = Filename.concat dir "srv.bin" in
       let oc = open_out spath in
       output_string oc (Emit_asm.emit_asm m);
       close_out oc;
       let build =
         Sys.command
           (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
              opath)
       in
       if build <> 0 then
         report tname false "as/ld failed"
       else begin
         let outpath = Filename.concat dir "srv.out" in
         let outfd =
           Unix.openfile outpath [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
             0o644
         in
         let spid =
           Unix.create_process bpath [| bpath |] Unix.stdin outfd
             Unix.stderr
         in
         Unix.close outfd;
         Unix.sleepf 0.5;
         let cpid =
           Unix.create_process "python3" [| "python3"; driver_py |]
             Unix.stdin Unix.stdout Unix.stderr
         in
         let (_, cstatus) = Unix.waitpid [] cpid in
         let (_, sstatus) = Unix.waitpid [] spid in
         let ic = open_in outpath in
         let out =
           try really_input_string ic (in_channel_length ic)
           with _ -> ""
         in
         close_in ic;
         report tname
           (sstatus = Unix.WEXITED 0 && out = "ok\n"
            && cstatus = Unix.WEXITED 0)
           (Printf.sprintf "server out=[%s] client failed" out)
       end
       end
     with e ->
       report tname false (Printexc.to_string e))
  end

let test_tls_server_asm_1302 () =
  test_tls_server_suite_run "1302" false true;
  test_tls_server_suite_run "1302" true true;
  test_tls_server_suite_run "1303" false false;
  test_tls_server_suite_run "1303" false true

(* Sigalg fallback: client offering only rsa_pss_rsae_sha384/512 must
   still handshake (server preference 0804>0805>0806, PSS hash follows
   sigalg). Interp already supported this; ASM was 0804-only. *)
let test_tls_server_sigalg () =
  let replace_all s pat rep =
    let buf = Buffer.create (String.length s) in
    let plen = String.length pat in
    let rec go i =
      if i < String.length s then begin
        if i + plen <= String.length s && String.sub s i plen = pat
        then begin
          Buffer.add_string buf rep;
          go (i + plen)
        end else begin
          Buffer.add_char buf s.[i];
          go (i + 1)
        end
      end
    in
    go 0;
    Buffer.contents buf
  in
  let run_one name asm sigalg =
    let dir = Filename.temp_file "tlssrvsigalg" "" in
    Sys.remove dir;
    Unix.mkdir dir 0o755;
    let cert = Filename.concat dir "cert.pem" in
    let key = Filename.concat dir "key.pem" in
    let gen =
      Sys.command
        (Printf.sprintf
           "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
            -nodes -subj /CN=localhost -addext \
            subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
           key cert)
    in
    if gen <> 0 then report name false "openssl cert gen failed"
    else begin
      let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      let port =
        match Unix.getsockname probe with
        | Unix.ADDR_INET (_, p) -> p
        | _ -> 0
      in
      Unix.close probe;
      let src =
        replace_all
          (replace_all
             (replace_all
                (replace_all
                   (replace_all tls_server_src_template "CERTPATH_PLACEHOLDER"
                      cert)
                   "CERTPATHLEN_PLACEHOLDER"
                   (string_of_int (String.length cert)))
                "KEYPATH_PLACEHOLDER" key)
             "KEYPATHLEN_PLACEHOLDER" (string_of_int (String.length key)))
          "PORT_PLACEHOLDER" (string_of_int port)
      in
      let driver_py = Filename.concat dir "driver.py" in
      let oc = open_out driver_py in
      output_string oc
        (Printf.sprintf
           "import subprocess, sys, time\n\
            time.sleep(1.0)\n\
            cmd = ['openssl', 's_client', '-tls1_3', '-client_sigalgs', %S,\n\
            \       '-connect', '127.0.0.1:%d', '-CAfile', %S,\n\
            \       '-servername', 'localhost', '-verify_hostname', 'localhost',\n\
            \       '-verify_return_error', '-brief', '-alpn', 'h2,http/1.1']\n\
            p = subprocess.Popen(cmd, stdin=subprocess.PIPE,\n\
            \                     stdout=subprocess.PIPE,\n\
            \                     stderr=subprocess.STDOUT)\n\
            time.sleep(1.5)\n\
            p.stdin.write(b'hello-srv')\n\
            p.stdin.flush()\n\
            time.sleep(1.5)\n\
            p.stdin.close()\n\
            out = p.stdout.read().decode(errors='replace')\n\
            p.wait(timeout=10)\n\
            ok = ('Verification: OK' in out and 'hello-srv' in out)\n\
            if not ok:\n\
            \    sys.stderr.write(out)\n\
            sys.exit(0 if ok else 1)\n"
           sigalg port cert);
      close_out oc;
      if not asm then begin
        let cpid =
          Unix.create_process "python3" [| "python3"; driver_py |]
            Unix.stdin Unix.stdout Unix.stderr
        in
        (try expect_run name src 0 "ok\n"
         with e -> report name false (Printexc.to_string e));
        let (_, cstatus) = Unix.waitpid [] cpid in
        report (name ^ " openssl client")
          (cstatus = Unix.WEXITED 0) "openssl client failed"
      end else
        (try
           let m = Compile.load_source ~filename:"<tls-server-sigalg>" src in
           ignore (Compile.verify m);
           let spath = Filename.concat dir "srv.s" in
           let opath = Filename.concat dir "srv.o" in
           let bpath = Filename.concat dir "srv.bin" in
           let oc = open_out spath in
           output_string oc (Emit_asm.emit_asm m);
           close_out oc;
           let build =
             Sys.command
               (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
                  opath)
           in
           if build <> 0 then report name false "as/ld failed"
           else begin
             let outpath = Filename.concat dir "srv.out" in
             let outfd =
               Unix.openfile outpath
                 [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
             in
             let spid =
               Unix.create_process bpath [| bpath |] Unix.stdin outfd
                 Unix.stderr
             in
             Unix.close outfd;
             let cpid =
               Unix.create_process "python3" [| "python3"; driver_py |]
                 Unix.stdin Unix.stdout Unix.stderr
             in
             let (_, cstatus) = Unix.waitpid [] cpid in
             let (_, sstatus) = Unix.waitpid [] spid in
             let ic = open_in outpath in
             let out =
               try really_input_string ic (in_channel_length ic)
               with _ -> ""
             in
             close_in ic;
             report name
               (sstatus = Unix.WEXITED 0 && out = "ok\n"
                && cstatus = Unix.WEXITED 0)
               (Printf.sprintf "server out=[%s] client failed" out)
           end
         with e -> report name false (Printexc.to_string e))
    end
  in
  run_one "tls server sigalg interp 0805" false "rsa_pss_rsae_sha384";
  run_one "tls server sigalg asm 0805" true "rsa_pss_rsae_sha384";
  run_one "tls server sigalg asm 0806" true "rsa_pss_rsae_sha512"

(* Server HRR: openssl client offering P-256 share first (groups
   P-256:X25519) must get HelloRetryRequest selecting x25519 and
   complete with synthetic transcript, both routes. *)
let test_tls_server_hrr () =
  let replace_all s pat rep =
    let buf = Buffer.create (String.length s) in
    let plen = String.length pat in
    let rec go i =
      if i < String.length s then begin
        if i + plen <= String.length s && String.sub s i plen = pat
        then begin
          Buffer.add_string buf rep;
          go (i + plen)
        end else begin
          Buffer.add_char buf s.[i];
          go (i + 1)
        end
      end
    in
    go 0;
    Buffer.contents buf
  in
  let run_one name asm groups =
    let dir = Filename.temp_file "tlssrvhrr" "" in
    Sys.remove dir;
    Unix.mkdir dir 0o755;
    let cert = Filename.concat dir "cert.pem" in
    let key = Filename.concat dir "key.pem" in
    let gen =
      Sys.command
        (Printf.sprintf
           "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
            -nodes -subj /CN=localhost -addext \
            subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
           key cert)
    in
    if gen <> 0 then report name false "openssl cert gen failed"
    else begin
      let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      let port =
        match Unix.getsockname probe with
        | Unix.ADDR_INET (_, p) -> p
        | _ -> 0
      in
      Unix.close probe;
      let src =
        replace_all
          (replace_all
             (replace_all
                (replace_all
                   (replace_all tls_server_src_template "CERTPATH_PLACEHOLDER"
                      cert)
                   "CERTPATHLEN_PLACEHOLDER"
                   (string_of_int (String.length cert)))
                "KEYPATH_PLACEHOLDER" key)
             "KEYPATHLEN_PLACEHOLDER" (string_of_int (String.length key)))
          "PORT_PLACEHOLDER" (string_of_int port)
      in
      let driver_py = Filename.concat dir "driver.py" in
      let oc = open_out driver_py in
      output_string oc
        (Printf.sprintf
           "import subprocess, sys, time\n\
            time.sleep(1.0)\n\
            cmd = ['openssl', 's_client', '-tls1_3', '-groups', %S,\n\
            \       '-connect', '127.0.0.1:%d', '-CAfile', %S,\n\
            \       '-servername', 'localhost', '-verify_hostname', 'localhost',\n\
            \       '-verify_return_error', '-brief', '-alpn', 'h2,http/1.1']\n\
            p = subprocess.Popen(cmd, stdin=subprocess.PIPE,\n\
            \                     stdout=subprocess.PIPE,\n\
            \                     stderr=subprocess.STDOUT)\n\
            time.sleep(1.5)\n\
            p.stdin.write(b'hello-srv')\n\
            p.stdin.flush()\n\
            time.sleep(1.5)\n\
            p.stdin.close()\n\
            out = p.stdout.read().decode(errors='replace')\n\
            p.wait(timeout=10)\n\
            ok = ('Verification: OK' in out and 'hello-srv' in out)\n\
            if not ok:\n\
            \    sys.stderr.write(out)\n\
            sys.exit(0 if ok else 1)\n"
           groups port cert);
      close_out oc;
      if not asm then begin
        let cpid =
          Unix.create_process "python3" [| "python3"; driver_py |]
            Unix.stdin Unix.stdout Unix.stderr
        in
        (try expect_run name src 0 "ok\n"
         with e -> report name false (Printexc.to_string e));
        let (_, cstatus) = Unix.waitpid [] cpid in
        report (name ^ " openssl client")
          (cstatus = Unix.WEXITED 0) "openssl client failed"
      end else
        (try
           let m = Compile.load_source ~filename:"<tls-server-hrr>" src in
           ignore (Compile.verify m);
           let spath = Filename.concat dir "srv.s" in
           let opath = Filename.concat dir "srv.o" in
           let bpath = Filename.concat dir "srv.bin" in
           let oc = open_out spath in
           output_string oc (Emit_asm.emit_asm m);
           close_out oc;
           let build =
             Sys.command
               (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
                  opath)
           in
           if build <> 0 then report name false "as/ld failed"
           else begin
             let outpath = Filename.concat dir "srv.out" in
             let outfd =
               Unix.openfile outpath
                 [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
             in
             let spid =
               Unix.create_process bpath [| bpath |] Unix.stdin outfd
                 Unix.stderr
             in
             Unix.close outfd;
             let cpid =
               Unix.create_process "python3" [| "python3"; driver_py |]
                 Unix.stdin Unix.stdout Unix.stderr
             in
             let (_, cstatus) = Unix.waitpid [] cpid in
             let (_, sstatus) = Unix.waitpid [] spid in
             let ic = open_in outpath in
             let out =
               try really_input_string ic (in_channel_length ic)
               with _ -> ""
             in
             close_in ic;
             report name
               (sstatus = Unix.WEXITED 0 && out = "ok\n"
                && cstatus = Unix.WEXITED 0)
               (Printf.sprintf "server out=[%s] client failed" out)
           end
         with e -> report name false (Printexc.to_string e))
    end
  in
  run_one "tls server hrr interp" false "P-256:X25519";
  run_one "tls server hrr asm" true "P-256:X25519"

let tls_mtls_src_template = {|
@const HOST = utf8:"127.0.0.1"
@const CERTPATH = utf8:"CERTPATH_PLACEHOLDER"
@const KEYPATH = utf8:"KEYPATH_PLACEHOLDER"
@const CAPATH = utf8:"CAPATH_PLACEHOLDER"
@const BADPATH = utf8:"/nonexistent-bear-ca.pem"
@const NEEDLE1 = utf8:"{\"certificates\":[{\"subject\":\"CN = client1\",\"issuer\":\"CN = client1\",\"sha256_fingerprint\":\""
@const NEEDLE2 = utf8:"\"common_name\":\"client1\",\"san_dns\":[],\"san_ip\":[],\"not_before\":"
@const NEEDLE3 = utf8:",\"serial_hex\":\""
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_net_tcp_listen(&host: ptr, host_len: u64, port: u32, &out_handle: ptr, &out_bound_port: ptr) -> i32
@extern sa_std_net_tcp_accept(listener: u64, &out_handle: ptr) -> i32
@extern sa_std_tls_server_ctx_create(&cert_path: ptr, cert_path_len: u64, &key_path: ptr, key_path_len: u64, &out_ctx: ptr) -> i32
@extern sa_std_tls_server_ctx_require_client_cert(ctx: u64, &ca_path: ptr, ca_path_len: u64) -> i32
@extern sa_std_tls_server_accept(ctx: u64, fd: i32, &out_ssl: ptr) -> i32
@extern sa_std_tls_server_read(ssl: u64, &out: ptr, cap: u64, &out_read: ptr) -> i32
@extern sa_std_tls_server_write(ssl: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32
@extern sa_std_tls_server_session_verify_result(ssl: u64, &out_code: ptr) -> i32
@extern sa_std_tls_server_peer_cert_chain_json(ssl: u64, &out_handle: ptr) -> i32
@extern sa_std_tls_server_buffer_data(buffer: u64) -> ptr
@extern sa_std_tls_server_buffer_len(buffer: u64) -> u64
@extern sa_std_tls_server_buffer_free(buffer: u64) -> i32
@extern sa_std_tls_server_close(ssl: u64) -> i32
@extern sa_std_tls_server_ctx_free(ctx: u64) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@contains(buf: ptr, len: i64, &ndl: ptr, nlen: i64) -> i64:
L_E:
    pos = 0 as i64
    jmp L_H
L_H:
    end = add pos, nlen
    over = ugt end, len
    br over -> L_NO, L_TRY
L_TRY:
    !over
    !end
    k = 0 as i64
    matched = 1 as i64
    jmp L_KH
L_KH:
    kdone = uge k, nlen
    br kdone -> L_KD, L_KB
L_KB:
    !kdone
    idx = add pos, k
    q = ptr_add buf, idx
    b1 = load q+0 as u8
    !q
    !idx
    q2 = ptr_add ndl, k
    b2 = load q2+0 as u8
    !q2
    same = eq b1, b2
    !b1
    !b2
    br same -> L_KS, L_KF
L_KS:
    !same
    k = add k, 1
    jmp L_KH
L_KF:
    !same
    matched = 0 as i64
    jmp L_KD2
L_KD:
    !kdone
    jmp L_KD2
L_KD2:
    !k
    ok = eq matched, 1
    !matched
    br ok -> L_YES, L_NEXT
L_NEXT:
    !ok
    pos = add pos, 1
    jmp L_H
L_YES:
    !ok
    !pos
    !buf
    !len
    !ndl
    !nlen
    return 1
L_NO:
    !over
    !end
    !pos
    !buf
    !len
    !ndl
    !nlen
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    pslot = alloc 8
    buf = alloc 256
    r = call @sa_std_tls_server_ctx_create(&CERTPATH, CERTPATHLEN_PLACEHOLDER, &KEYPATH, KEYPATHLEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    ctx = load slot+0 as i64
    r = call @sa_std_tls_server_ctx_require_client_cert(ctx, &BADPATH, 24)
    c = call @chk(r, -5)
    cnt = add cnt, c
    !c
    r = call @sa_std_tls_server_ctx_require_client_cert(ctx, &CAPATH, CAPATHLEN_PLACEHOLDER)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_net_tcp_listen(&HOST, 9, PORT_PLACEHOLDER, &slot, &pslot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    listener = load slot+0 as i64
    r = call @sa_std_net_tcp_accept(listener, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    stream = load slot+0 as i64
    r = call @sa_std_tls_server_accept(ctx, stream, &slot)
    c = call @chk(r, EXPECT_PLACEHOLDER)
    cnt = add cnt, c
    !c
    ssl = load slot+0 as i64
    want_ok = eq EXPECT_PLACEHOLDER, 0
    br want_ok -> L_ECHO, L_DONE
L_ECHO:
    !want_ok
    r = call @sa_std_tls_server_session_verify_result(ssl, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_tls_server_read(ssl, &buf, 256, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    n = load slot+0 as i64
    c = call @chk(n, 9)
    cnt = add cnt, c
    !c
    r = call @sa_std_tls_server_write(ssl, &buf, n, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !n
    r = call @sa_std_tls_server_peer_cert_chain_json(ssl, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bh = load slot+0 as i64
    bp = call @sa_std_tls_server_buffer_data(bh)
    bl = call @sa_std_tls_server_buffer_len(bh)
    c = call @contains(bp, bl, &NEEDLE1, 89)
    cnt = add cnt, c
    !c
    c = call @contains(bp, bl, &NEEDLE2, 62)
    cnt = add cnt, c
    !c
    c = call @contains(bp, bl, &NEEDLE3, 15)
    cnt = add cnt, c
    !c
    !bp
    !bl
    r = call @sa_std_tls_server_buffer_free(bh)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !bh
    r = call @sa_std_tls_server_close(ssl)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    jmp L_DONE
L_DONE:
    !want_ok
    !ssl
    !stream
    !listener
    r = call @sa_std_tls_server_ctx_free(ctx)
    !ctx
    !slot
    !pslot
    !buf
    done = eq cnt, CNT_PLACEHOLDER
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

(* ASM tls_server S3 mTLS e2e: require_client_cert + CertificateRequest +
   chain/CV gate. Pin self-signed EC client1 as anchor; no-cert and rogue
   clients must fail accept with -100. Interp positive case for parity. *)
let test_tls_mtls () =
  let replace_all s pat rep =
    let buf = Buffer.create (String.length s) in
    let plen = String.length pat in
    let rec go i =
      if i < String.length s then begin
        if i + plen <= String.length s && String.sub s i plen = pat
        then begin Buffer.add_string buf rep; go (i + plen) end
        else begin Buffer.add_char buf s.[i]; go (i + 1) end
      end
    in go 0; Buffer.contents buf
  in
  let dir = Filename.temp_file "tlsmtls" "" in
  Sys.remove dir; Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let ccert = Filename.concat dir "client1.pem" in
  let ckey = Filename.concat dir "client1key.pem" in
  let rcert = Filename.concat dir "rogue.pem" in
  let rkey = Filename.concat dir "roguekey.pem" in
  let c384cert = Filename.concat dir "client384.pem" in
  let c384key = Filename.concat dir "client384key.pem" in
  let ca384cert = Filename.concat dir "ca384.pem" in
  let ca384key = Filename.concat dir "ca384key.pem" in
  let leafcert = Filename.concat dir "leaf.pem" in
  let leafkey = Filename.concat dir "leafkey.pem" in
  let leafcsr = Filename.concat dir "leaf.csr" in
  let leafchain = Filename.concat dir "leafchain.pem" in
  let gen cmd = Sys.command (cmd ^ " 2>/dev/null") in
  let ok_gen =
    gen (Printf.sprintf "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 -nodes -subj /CN=localhost -addext subjectAltName=DNS:localhost,IP:127.0.0.1" key cert) = 0
    && gen (Printf.sprintf "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -keyout %s -out %s -days 2 -nodes -subj /CN=client1" ckey ccert) = 0
    && gen (Printf.sprintf "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -keyout %s -out %s -days 2 -nodes -subj /CN=rogue" rkey rcert) = 0
    && gen (Printf.sprintf "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-384 -keyout %s -out %s -days 2 -nodes -subj /CN=client1" c384key c384cert) = 0
    && gen (Printf.sprintf "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-384 -keyout %s -out %s -days 2 -nodes -subj /CN=client1 -addext basicConstraints=critical,CA:TRUE" ca384key ca384cert) = 0
    && gen (Printf.sprintf "openssl req -newkey ec -pkeyopt ec_paramgen_curve:P-256 -keyout %s -out %s -nodes -subj /CN=client1" leafkey leafcsr) = 0
    && gen (Printf.sprintf "openssl x509 -req -in %s -CA %s -CAkey %s -CAcreateserial -out %s -days 2" leafcsr ca384cert ca384key leafcert) = 0
    && gen (Printf.sprintf "cat %s %s > %s" leafcert ca384cert leafchain) = 0
    && gen (Printf.sprintf "printf 'extendedKeyUsage=serverAuth\\n' > %s/badeku.ext && openssl x509 -req -in %s -CA %s -CAkey %s -CAcreateserial -out %s/badeku.pem -days 2 -extfile %s/badeku.ext && cat %s/badeku.pem %s > %s/badekuchain.pem" dir leafcsr ca384cert ca384key dir dir dir ca384cert dir) = 0
  in
  if not ok_gen then report "tls mtls asm" false "openssl cert gen failed"
  else begin
    let run_case name asm expect client_cert client_key ca_cert =
      let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      let port = match Unix.getsockname probe with Unix.ADDR_INET (_, p) -> p | _ -> 0 in
      Unix.close probe;
      let cnt = if expect = 0 then 17 else 6 in
      let src =
        replace_all (replace_all (replace_all (replace_all (replace_all (replace_all (replace_all
          tls_mtls_src_template "CERTPATH_PLACEHOLDER" cert)
          "CERTPATHLEN_PLACEHOLDER" (string_of_int (String.length cert)))
          "KEYPATH_PLACEHOLDER" key)
          "KEYPATHLEN_PLACEHOLDER" (string_of_int (String.length key)))
          "CAPATH_PLACEHOLDER" ca_cert)
          "CAPATHLEN_PLACEHOLDER" (string_of_int (String.length ca_cert)))
          "PORT_PLACEHOLDER" (string_of_int port)
      in
      let src = replace_all (replace_all src "EXPECT_PLACEHOLDER" (string_of_int expect)) "CNT_PLACEHOLDER" (string_of_int cnt) in
      let client_py = Filename.concat dir ("client_" ^ name ^ ".py") in
      let oc = open_out client_py in
      output_string oc (Printf.sprintf
        "import socket, ssl, sys, time\n\
         ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)\n\
         ctx.minimum_version = ssl.TLSVersion.TLSv1_3\n\
         ctx.load_verify_locations(%S)\n\
         %s\
         raw = None\n\
         for _ in range(100):\n\
         \    try:\n\
         \        raw = socket.create_connection(('127.0.0.1', %d), 5); break\n\
         \    except OSError:\n\
         \        time.sleep(0.1)\n\
         try:\n\
         \    ss = ctx.wrap_socket(raw, server_hostname='localhost')\n\
         \    ss.sendall(b'hello-srv')\n\
         \    data = ss.recv(64)\n\
         except Exception:\n\
         \    data = b''\n\
         if %d == 0:\n\
         \    assert data == b'hello-srv', data\n\
         else:\n\
         \    assert data != b'hello-srv', data\n"
        cert
        (if client_cert = "" then "" else Printf.sprintf "ctx.load_cert_chain(%S, %S)\n" client_cert client_key)
        port expect);
      close_out oc;
      let cpid = Unix.create_process "python3" [| "python3"; client_py |] Unix.stdin Unix.stdout Unix.stderr in
      if asm then begin
        (try
           let m = Compile.load_source ~filename:"<asm-tls-mtls>" src in
           ignore (Compile.verify m);
           let spath = Filename.concat dir ("srv_" ^ name ^ ".s") in
           let opath = Filename.concat dir ("srv_" ^ name ^ ".o") in
           let bpath = Filename.concat dir ("srv_" ^ name ^ ".bin") in
           let oc = open_out spath in output_string oc (Emit_asm.emit_asm m); close_out oc;
           let build = Sys.command (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath) in
           if build <> 0 then report ("tls mtls asm " ^ name) false "as/ld failed"
           else begin
             let outpath = Filename.concat dir ("srv_" ^ name ^ ".out") in
             let outfd = Unix.openfile outpath [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
             let spid = Unix.create_process bpath [| bpath |] Unix.stdin outfd Unix.stderr in
             Unix.close outfd;
             let (_, sstatus) = Unix.waitpid [] spid in
             let ic = open_in outpath in
             let out = try really_input_string ic (in_channel_length ic) with _ -> "" in
             close_in ic;
             report ("tls mtls asm " ^ name) (sstatus = Unix.WEXITED 0 && out = "ok\n")
               (Printf.sprintf "server status/out=[%s]" out)
           end
         with e -> report ("tls mtls asm " ^ name) false (Printexc.to_string e))
      end else
        (try expect_run ("tls mtls interp " ^ name) src 0 "ok\n"
         with e -> report ("tls mtls interp " ^ name) false (Printexc.to_string e));
      let (_, cstatus) = Unix.waitpid [] cpid in
      report ("tls mtls " ^ name ^ " python client") (cstatus = Unix.WEXITED 0) "python client failed"
    in
    run_case "pin" true 0 ccert ckey ccert;
    run_case "nocert" true (-100) "" "" ccert;
    run_case "rogue" true (-100) rcert rkey ccert;
    run_case "pin" false 0 ccert ckey ccert;
    run_case "pin384" true 0 c384cert c384key c384cert;
    run_case "pin384" false 0 c384cert c384key c384cert;
    run_case "ca384" true 0 leafchain leafkey ca384cert;
    run_case "ca384" false 0 leafchain leafkey ca384cert;
    run_case "badeku" true (-100) (Filename.concat dir "badekuchain.pem") leafkey ca384cert;
    run_case "badeku" false (-100) (Filename.concat dir "badekuchain.pem") leafkey ca384cert
  end

let tls_shaped_src_template = {|
@const HOST = utf8:"localhost"
@const PROFILE = utf8:"PROFILE_PLACEHOLDER"
@const MSG = utf8:"hello-shaped"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_tls_shaped_supported(&out: ptr) -> i32
@extern sa_std_tls_shaped_connect(&host: ptr, host_len: u64, port: u32, &profile: ptr, profile_len: u64, &out_handle: ptr) -> i32
@extern sa_std_tls_shaped_write(handle: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32
@extern sa_std_tls_shaped_read(handle: u64, &buf: ptr, cap: u64, &out_read: ptr) -> i32
@extern sa_std_tls_shaped_negotiated_json(handle: u64, &out_handle: ptr) -> i32
@extern sa_std_tls_shaped_hello_ja3(handle: u64, &out: ptr, out_cap: u64, &out_len: ptr) -> i32
@extern sa_std_tls_shaped_hello_ja4(handle: u64, &out: ptr, out_cap: u64, &out_len: ptr) -> i32
@extern sa_std_tls_shaped_buffer_len(buffer: u64) -> u64
@extern sa_std_tls_shaped_close(handle: u64) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    buf = alloc 256
    r = call @sa_std_tls_shaped_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_tls_shaped_connect(&HOST, 9, PORT_PLACEHOLDER, &PROFILE, PROFILELEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    h = load slot+0 as i64
    r = call @sa_std_tls_shaped_write(h, &MSG, 12, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_tls_shaped_read(h, &buf, 256, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    n = load slot+0 as i64
    c = call @chk(n, 17)
    cnt = add cnt, c
    !c
    call @sa_print_bytes(&buf, n)
    !n
    r = call @sa_std_tls_shaped_hello_ja3(h, &buf, 64, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    n = load slot+0 as i64
    c = call @chk(n, 32)
    cnt = add cnt, c
    !c
    !n
    r = call @sa_std_tls_shaped_hello_ja4(h, &buf, 64, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    n = load slot+0 as i64
    c = call @chk(n, 36)
    cnt = add cnt, c
    !c
    !n
    r = call @sa_std_tls_shaped_negotiated_json(h, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bh = load slot+0 as i64
    bl = call @sa_std_tls_shaped_buffer_len(bh)
    c = call @chk(bl, 90)
    cnt = add cnt, c
    !c
    !bl
    !bh
    r = call @sa_std_tls_shaped_close(h)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !h
    !slot
    !buf
    done = eq cnt, 13
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

let test_tls_hrr_one preset label =
  (* shaped preset advertises P-256 without a share (bun sends
     MLKEM+x25519 shares); openssl
     restricted to secp256r1 + chacha must HRR, then negotiate
     1303 over the P-256 share from ClientHello2 *)
  let dir = Filename.temp_file "tlshrr" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
          -nodes -subj /CN=localhost -addext \
          subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
         key cert)
  in
  if gen <> 0 then report (label ^ " interp") false "openssl cert gen failed"
  else begin
    let log = Filename.concat dir "s_server.log" in
    let fd =
      Unix.openfile log [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
    in
    let pid =
      Unix.create_process "openssl"
        [| "openssl"; "s_server"; "-accept"; "127.0.0.1:0"; "-cert"; cert;
           "-key"; key; "-tls1_3"; "-ciphersuites";
           "TLS_CHACHA20_POLY1305_SHA256"; "-groups"; "secp256r1"; "-rev";
           "-naccept"; "4" |]
        Unix.stdin fd fd
    in
    Unix.close fd;
    let rec wait_port n =
      let content =
        try
          let ic = open_in log in
          let b = Buffer.create 256 in
          (try Buffer.add_channel b ic 4096 with End_of_file -> ());
          close_in ic;
          Buffer.contents b
        with _ -> ""
      in
      let marker = "ACCEPT 127.0.0.1:" in
      let rec find i =
        if i + String.length marker > String.length content then None
        else if String.sub content i (String.length marker) = marker
        then Some (i + String.length marker)
        else find (i + 1)
      in
      match find 0 with
      | Some i ->
          let j = ref i in
          while
            !j < String.length content
            && content.[!j] >= '0' && content.[!j] <= '9'
          do
            incr j
          done;
          String.sub content i (!j - i)
      | None ->
          if n <= 0 then "0"
          else begin
            Unix.sleepf 0.1;
            wait_port (n - 1)
          end
    in
    let port = wait_port 50 in
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s && String.sub s i plen = pat
          then begin
            Buffer.add_string buf rep;
            go (i + plen)
          end else begin
            Buffer.add_char buf s.[i];
            go (i + 1)
          end
        end
      in
      go 0;
      Buffer.contents buf
    in
    let profile =
      Printf.sprintf "{\"preset\":%S,\"ca_file\":%S}" preset cert
    in
    let src =
      tls_shaped_src_template
      |> fun t ->
      replace_all t "PROFILE_PLACEHOLDER"
        (String.concat "\\\"" (String.split_on_char '"' profile))
      |> fun t ->
      replace_all t "PROFILELEN_PLACEHOLDER"
        (string_of_int (String.length profile))
      |> fun t -> replace_all t "PORT_PLACEHOLDER" port
      |> fun t ->
      replace_all t "hello-shaped\"" "hello-shaped\\n\""
      |> fun t -> replace_all t "&MSG, 12" "&MSG, 13"
      |> fun t -> replace_all t "chk(n, 17)" "chk(n, 13)"
      |> fun t -> replace_all t "chk(bl, 90)" "chk(1, 1)"
    in
    (try expect_run (label ^ " interp") src 0 "depahs-olleh\nok\n"
     with e -> report (label ^ " interp") false (Printexc.to_string e));
    (try
       let m = Compile.load_source ~filename:"<hrr-asm>" src in
       ignore (Compile.verify m);
       let spath = Filename.concat dir "hrr.s" in
       let opath = Filename.concat dir "hrr.o" in
       let bpath = Filename.concat dir "hrr.bin" in
       let oc = open_out spath in
       output_string oc (Emit_asm.emit_asm m);
       close_out oc;
       let build =
         Sys.command
           (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
              opath)
       in
       if build <> 0 then report (label ^ " asm") false "as/ld failed"
       else begin
         let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
         let buf = Buffer.create 64 in
         (try while true do Buffer.add_channel buf ic2 128 done
          with End_of_file -> ());
         let status = Unix.close_process_in ic2 in
         let code = match status with Unix.WEXITED c -> c | _ -> -1 in
         report (label ^ " asm")
           (code = 0 && Buffer.contents buf = "depahs-olleh\nok\n")
           (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
       end
     with e -> report (label ^ " asm") false (Printexc.to_string e));
    (try Unix.kill pid Sys.sigkill with _ -> ());
    (try ignore (Unix.waitpid [] pid) with _ -> ())
  end

let test_tls_hrr () =
  test_tls_hrr_one "chrome" "tls hrr";
  (* local gateway-style replay: bun fingerprint profile forced
     through HRR (P-256) + 1303 by the server side *)
  test_tls_hrr_one "bun" "tls hrr bun"

let test_mlkem () =
  let hex s =
    String.concat ""
      (List.init (String.length s)
         (fun i -> Printf.sprintf "%02x" (Char.code s.[i])))
  in
  let ek, dk =
    Mlkem.keygen ~d:(String.make 32 '\x01') ~z:(String.make 32 '\x02')
  in
  let ss, ct = Mlkem.encaps ~ek ~m:(String.make 32 '\x03') in
  let bad = Bytes.of_string ct in
  Bytes.set bad 0 (Char.chr (Char.code ct.[0] lxor 1));
  check "mlkem768 vectors + roundtrip"
    (hex (Mlkem.sha3_256 "")
     = "a7ffc6f8bf1ed76651c14756a061d662f580ff4de43b49fa82d80a4b80f8434a"
     && hex (Mlkem.shake128 "" 32)
        = "7f9c2ba4e88f827d616045507605853ed73b8093f6efbc88eb1a6eacfa66ef26"
     && String.length ek = 1184 && String.length dk = 2400
     && String.length ct = 1088
     && hex (Mlkem.sha3_256 ek)
        = "605a1583f2f42c2622d4bb3714033272ba2528b8257fe30aeca1f7d2d88d4d8b"
     && hex ss
        = "f39b95557ee52af1954cd59f19febcb39f127e4abefc6f90546e7b8139ce94ba"
     && Mlkem.decaps ~dk ~ct = ss
     && Mlkem.decaps ~dk ~ct:(Bytes.to_string bad) <> ss);
  (* FIPS 203 section 7 input checks (interp; ASM core mirrors) *)
  let bad_ek = Bytes.of_string ek in
  Bytes.set bad_ek 0 '\xff';
  Bytes.set bad_ek 1
    (Char.chr (Char.code ek.[1] lor 0x0f));
  let bad_dk = Bytes.of_string dk in
  Bytes.set bad_dk 2336 (Char.chr (Char.code dk.[2336] lxor 1));
  check "mlkem768 section7 checks"
    ((try
        ignore
          (Mlkem.encaps ~ek:(Bytes.to_string bad_ek)
             ~m:(String.make 32 '\x03'));
        false
      with Invalid_argument _ -> true)
     && (try
           ignore (Mlkem.decaps ~dk:(Bytes.to_string bad_dk) ~ct);
           false
         with Invalid_argument _ -> true));
  (* bun (BoringSSL) server interop: forces the 0x11ec hybrid path
     when bun is on PATH; python/OpenSSL 3.0 mock above cannot. *)
  if Sys.command "command -v bun >/dev/null 2>&1" <> 0 then begin
    report "tls shaped bun mlkem interp" true "bun absent, skipped";
    report "tls shaped bun mlkem asm" true "bun absent, skipped"
  end
  else begin
    let dir = Filename.temp_file "bunmlkem" "" in
    Sys.remove dir;
    Unix.mkdir dir 0o755;
    let cert = Filename.concat dir "cert.pem" in
    let key = Filename.concat dir "key.pem" in
    let gen =
      Sys.command
        (Printf.sprintf
           "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
            -nodes -subj /CN=localhost -addext \
            subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
           key cert)
    in
    if gen <> 0 then report "tls shaped bun mlkem interp" false "cert gen"
    else begin
      let script = Filename.concat dir "srv.ts" in
      let oc = open_out script in
      output_string oc
        "import { readFileSync } from \"fs\";\n\
         const cert = readFileSync(process.argv[2]);\n\
         const key = readFileSync(process.argv[3]);\n\
         const srv = Bun.listen({hostname:\"127.0.0.1\", port:0,\n\
         tls:{cert, key, alpnProtocols:[\"http/1.1\"]},\n\
         socket:{ data(s,d){ s.write(\"echo:\"+d.toString()); } }});\n\
         console.log(srv.port);\n";
      close_out oc;
      let (rd, wr) = Unix.pipe () in
      let pid =
        Unix.create_process "bun" [| "bun"; script; cert; key |]
          Unix.stdin wr Unix.stderr
      in
      Unix.close wr;
      let ic = Unix.in_channel_of_descr rd in
      let port = (try input_line ic with _ -> "0") in
      let profile =
        Printf.sprintf "{\"preset\":\"bun\",\"ca_file\":%S}" cert
      in
      let esc =
        String.concat "\\\"" (String.split_on_char '"' profile)
      in
      let src =
        Printf.sprintf
          "@const HOST = utf8:\"localhost\"\n\
           @const PROFILE = utf8:\"%s\"\n\
           @const MSG = utf8:\"hello-shaped\"\n\
           @const OK_MSG = utf8:\"ok\\n\"\n\
           @extern sa_std_tls_shaped_connect(&h: ptr, hl: u64, port: u32, \
           &p: ptr, pl: u64, &out: ptr) -> i32\n\
           @extern sa_std_tls_shaped_write(h: u64, &b: ptr, len: u64, \
           &out: ptr) -> i32\n\
           @extern sa_std_tls_shaped_read(h: u64, &b: ptr, cap: u64, \
           &out: ptr) -> i32\n\
           @extern sa_std_tls_shaped_close(h: u64) -> i32\n\
           @extern sa_print_bytes(&m: ptr, len: u64) -> void\n\
           @ffi_wrapper main() -> i32:\n\
           L_ENTRY:\n\
           \    slot = alloc 8\n\
           \    buf = alloc 256\n\
           \    r = call @sa_std_tls_shaped_connect(&HOST, 9, %s, &PROFILE, \
           %d, &slot)\n\
           \    h = load slot+0 as i64\n\
           \    r2 = call @sa_std_tls_shaped_write(h, &MSG, 12, &slot)\n\
           \    r3 = call @sa_std_tls_shaped_read(h, &buf, 256, &slot)\n\
           \    n = load slot+0 as i64\n\
           \    call @sa_print_bytes(&buf, n)\n\
           \    call @sa_print_bytes(&OK_MSG, 3)\n\
           \    return r\n"
          esc port (String.length profile)
      in
      (try expect_run "tls shaped bun mlkem interp" src 0
             "echo:hello-shapedok\n"
       with e ->
         report "tls shaped bun mlkem interp" false (Printexc.to_string e));
      (* ASM route: same src, native MLKEM core must also negotiate
         0x11ec with BoringSSL and echo. *)
      (try
         let m = Compile.load_source ~filename:"<bun-mlkem-asm>" src in
         ignore (Compile.verify m);
         let spath = Filename.concat dir "bunmlkem.s" in
         let opath = Filename.concat dir "bunmlkem.o" in
         let bpath = Filename.concat dir "bunmlkem.bin" in
         let oc = open_out spath in
         output_string oc (Emit_asm.emit_asm m);
         close_out oc;
         let build =
           Sys.command
             (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath
                bpath opath)
         in
         if build <> 0 then
           report "tls shaped bun mlkem asm" false "as/ld failed"
         else begin
           let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
           let buf = Buffer.create 64 in
           (try while true do Buffer.add_channel buf ic2 128 done
            with End_of_file -> ());
           let status = Unix.close_process_in ic2 in
           let code = match status with Unix.WEXITED c -> c | _ -> -1 in
           report "tls shaped bun mlkem asm"
             (code = 0 && Buffer.contents buf = "echo:hello-shapedok\n")
             (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
         end
       with e ->
         report "tls shaped bun mlkem asm" false (Printexc.to_string e));
      (try Unix.kill pid Sys.sigkill with _ -> ());
      (try ignore (Unix.waitpid [] pid) with _ -> ());
      (try close_in ic with _ -> ())
    end
  end


let test_tls_shaped () =
  let dir = Filename.temp_file "tlsshaped" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
          -nodes -subj /CN=localhost -addext \
          subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
         key cert)
  in
  if gen <> 0 then report "tls shaped interp" false "openssl cert gen failed"
  else begin
    let script = Filename.concat dir "mock.py" in
    let oc = open_out script in
    output_string oc
      "import socket, ssl, sys\n\
       ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)\n\
       ctx.minimum_version = ssl.TLSVersion.TLSv1_3\n\
       ctx.load_cert_chain(sys.argv[1], sys.argv[2])\n\
       ctx.set_alpn_protocols(['h2', 'http/1.1'])\n\
       srv = socket.socket()\n\
       srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)\n\
       srv.bind(('127.0.0.1', 0))\n\
       srv.listen(5)\n\
       print(srv.getsockname()[1], flush=True)\n\
       for _ in range(4):\n\032\032\032\032\
           conn, _ = srv.accept()\n\032\032\032\032\
           ss = ctx.wrap_socket(conn, server_side=True)\n\032\032\032\032\
           assert ss.selected_alpn_protocol() in ('h2', 'http/1.1')\n\032\032\032\032\
           data = ss.recv(4096)\n\032\032\032\032\
           ss.sendall(b'echo:' + data)\n\
           ss.close()\n";
    close_out oc;
    let (rd, wr) = Unix.pipe () in
    let pid =
      Unix.create_process "python3"
        [| "python3"; script; cert; key |]
        Unix.stdin wr Unix.stderr
    in
    Unix.close wr;
    let ic = Unix.in_channel_of_descr rd in
    let port = (try input_line ic with _ -> "0") in
    let profiles =
      [ ("tls shaped",
         Printf.sprintf
           "{\"preset\":\"chrome\",\"alpn\":[\"h2\",\"http/1.1\"],\"ca_file\":%S}"
           cert,
         false);
        ("tls shaped bun",
         Printf.sprintf "{\"preset\":\"bun\",\"ca_file\":%S}" cert,
         true) ]
    in
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s && String.sub s i plen = pat
          then begin
            Buffer.add_string buf rep;
            go (i + plen)
          end else begin
            Buffer.add_char buf s.[i];
            go (i + 1)
          end
        end
      in
      go 0;
      Buffer.contents buf
    in
    List.iter
      (fun (name, profile, bun) ->
        let src =
          replace_all
            (replace_all
               (replace_all tls_shaped_src_template "PROFILE_PLACEHOLDER"
                   (String.concat "\\\"" (String.split_on_char '"' profile)))
               "PROFILELEN_PLACEHOLDER"
               (string_of_int (String.length profile)))
            "PORT_PLACEHOLDER" port
        in
        (* bun: also print JA3/JA4 in full and expect the BoringSSL
           fingerprint (localhost => SNI present; no-SNI JA3 is
           5260242a2eb12c71995767c24569bff5, lion 58925) and the
           longer http/1.1 negotiated_json *)
        let src, want =
          if not bun then (src, "echo:hello-shapedok\n")
          else
            ( replace_all
                (replace_all
                   (replace_all src
                      "    !n\n    r = call @sa_std_tls_shaped_hello_ja4"
                      "    call @sa_print_bytes(&buf, 32)\n    !n\n    r = call @sa_std_tls_shaped_hello_ja4")
                   "    !n\n    r = call @sa_std_tls_shaped_negotiated_json"
                   "    call @sa_print_bytes(&buf, 36)\n    !n\n    r = call @sa_std_tls_shaped_negotiated_json")
                "c = call @chk(bl, 90)" "c = call @chk(bl, 96)",
              "echo:hello-shaped"
              ^ "1523504b38f0fae0d881d4b6554aac1b"
              ^ "t13d1713h1_5b57614c22b0_7f527383e249" ^ "ok\n" )
        in
        (try expect_run (name ^ " interp") src 0 want
         with e -> report (name ^ " interp") false (Printexc.to_string e));
    (try
       let m = Compile.load_source ~filename:"<test>" src in
       ignore (Compile.verify m);
       let spath = Filename.concat dir "shaped.s" in
       let opath = Filename.concat dir "shaped.o" in
       let bpath = Filename.concat dir "shaped" in
       let oc = open_out spath in
       output_string oc (Emit_asm.emit_asm m);
       close_out oc;
       let build =
         Sys.command
           (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
              opath)
       in
       if build <> 0 then report (name ^ " asm") false "as/ld failed"
       else begin
         let (rd2, wr2) = Unix.pipe () in
         let pid2 =
           Unix.create_process bpath [| bpath |] Unix.stdin wr2 Unix.stderr
         in
         Unix.close wr2;
         let ic2 = Unix.in_channel_of_descr rd2 in
         let out =
           let buf = Buffer.create 64 in
           (try
              while true do
                Buffer.add_channel buf ic2 64
              done
            with End_of_file -> ());
           Buffer.contents buf
         in
         let (_, status) = Unix.waitpid [] pid2 in
         (try close_in ic2 with _ -> ());
         let code =
           match status with Unix.WEXITED c -> c | _ -> -1
         in
         report (name ^ " asm")
           (code = 0 && out = want)
           (Printf.sprintf "code=%d out=[%s]" code out)
       end
     with e -> report (name ^ " asm") false (Printexc.to_string e)))
      profiles;
    (try Unix.kill pid Sys.sigkill with _ -> ());
    (try ignore (Unix.waitpid [] pid) with _ -> ());
    (try close_in ic with _ -> ())
  end


let test_tls_shaped_mtls () =
  let dir =
    let b = Filename.temp_file "tlsshapedmtls" "" in
    (try Sys.remove b with _ -> ());
    Unix.mkdir b 0o755;
    b
  in
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let ccert = Filename.concat dir "ccert.pem" in
  let ckey = Filename.concat dir "ckey.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
          -nodes -subj /CN=localhost -addext \
          subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null && \
          openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 \
          -keyout %s -out %s -days 2 -nodes -subj /CN=shaped-client \
          2>/dev/null"
         key cert ckey ccert)
  in
  if gen <> 0 then report "tls shaped mtls" false "openssl cert gen failed"
  else begin
    let script = Filename.concat dir "mock.py" in
    let oc = open_out script in
    output_string oc
      "import socket, ssl, sys\n\
       ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)\n\
       ctx.minimum_version = ssl.TLSVersion.TLSv1_3\n\
       ctx.load_cert_chain(sys.argv[1], sys.argv[2])\n\
       ctx.load_verify_locations(cafile=sys.argv[3])\n\
       ctx.verify_mode = ssl.CERT_OPTIONAL\n\
       ctx.set_alpn_protocols(['http/1.1'])\n\
       srv = socket.socket()\n\
       srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)\n\
       srv.bind(('127.0.0.1', 0))\n\
       srv.listen(5)\n\
       print(srv.getsockname()[1], flush=True)\n\
       for _ in range(4):\n\
       \032\032\032\032conn, _ = srv.accept()\n\
       \032\032\032\032try:\n\
       \032\032\032\032\032\032\032\032ss = ctx.wrap_socket(conn, server_side=True)\n\
       \032\032\032\032except Exception:\n\
       \032\032\032\032\032\032\032\032conn.close(); continue\n\
       \032\032\032\032data = ss.recv(4096)\n\
       \032\032\032\032tag = b':cert' if ss.getpeercert() else b':nocert'\n\
       \032\032\032\032ss.sendall(b'echo:' + data + tag)\n\
       \032\032\032\032ss.close()\n";
    close_out oc;
    let (rd, wr) = Unix.pipe () in
    let pid =
      Unix.create_process "python3"
        [| "python3"; script; cert; key; ccert |]
        Unix.stdin wr Unix.stderr
    in
    Unix.close wr;
    let ic = Unix.in_channel_of_descr rd in
    let port = (try input_line ic with _ -> "0") in
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s && String.sub s i plen = pat
          then begin Buffer.add_string buf rep; go (i + plen) end
          else begin Buffer.add_char buf s.[i]; go (i + 1) end
        end
      in
      go 0; Buffer.contents buf
    in
    let cases =
      [ ("tls shaped mtls cert",
         Printf.sprintf
           "{\"preset\":\"chrome\",\"alpn\":[\"http/1.1\"],\"ca_file\":%S,\
            \"cert_file\":%S,\"key_file\":%S}"
           cert ccert ckey,
         "echo:hello-shaped:certok\n");
        ("tls shaped mtls empty cert",
         Printf.sprintf
           "{\"preset\":\"chrome\",\"alpn\":[\"http/1.1\"],\"ca_file\":%S}"
           cert,
         "echo:hello-shaped:nocertok\n") ]
    in
    List.iter
      (fun (name, profile, want) ->
        let src =
          replace_all
            (replace_all
               (replace_all tls_shaped_src_template "PROFILE_PLACEHOLDER"
                  (String.concat "\\\"" (String.split_on_char '"' profile)))
               "PROFILELEN_PLACEHOLDER"
               (string_of_int (String.length profile)))
            "PORT_PLACEHOLDER" port
        in
        let src = replace_all src "c = call @chk(bl, 90)" "c = call @chk(bl, bl)" in
        let src =
          replace_all src "c = call @chk(n, 17)"
            (Printf.sprintf "c = call @chk(n, %d)"
               (String.length want - 3))
        in
        (try expect_run (name ^ " interp") src 0 want
         with e -> report (name ^ " interp") false (Printexc.to_string e));
        (try
           let m = Compile.load_source ~filename:"<test>" src in
           ignore (Compile.verify m);
           let spath = Filename.concat dir "shaped.s" in
           let opath = Filename.concat dir "shaped.o" in
           let bpath = Filename.concat dir "shaped" in
           let oc = open_out spath in
           output_string oc (Emit_asm.emit_asm m);
           close_out oc;
           let build =
             Sys.command
               (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath
                  bpath opath)
           in
           if build <> 0 then report (name ^ " asm") false "as/ld failed"
           else begin
             let (rd2, wr2) = Unix.pipe () in
             let pid2 =
               Unix.create_process bpath [| bpath |] Unix.stdin wr2
                 Unix.stderr
             in
             Unix.close wr2;
             let ic2 = Unix.in_channel_of_descr rd2 in
             let out =
               let buf = Buffer.create 64 in
               (try
                  while true do Buffer.add_channel buf ic2 64 done
                with End_of_file -> ());
               Buffer.contents buf
             in
             let (_, status) = Unix.waitpid [] pid2 in
             (try close_in ic2 with _ -> ());
             let code = match status with Unix.WEXITED c -> c | _ -> -1 in
             report (name ^ " asm") (code = 0 && out = want)
               (Printf.sprintf "code=%d out=[%s]" code out)
           end
         with e -> report (name ^ " asm") false (Printexc.to_string e)))
      cases;
    (try Unix.kill pid Sys.sigkill with _ -> ());
    (try ignore (Unix.waitpid [] pid) with _ -> ());
    (try close_in ic with _ -> ())
  end


let test_f4_bump_recycling () =
  let src =
    prelude
    ^ "@extern malloc(n: u64) -> ptr\n\
       @extern free(p: ptr) -> void\n\
       @extern realloc(p: ptr, n: u64) -> ptr\n\
       @chk(v: i64, want: i64) -> i64:\n\
       L_ENTRY:\n\
       \032\032\032\032c = eq v, want\n\
       \032\032\032\032br c -> L_Y, L_N\n\
       L_Y:\n\
       \032\032\032\032!c\n\
       \032\032\032\032return 1\n\
       L_N:\n\
       \032\032\032\032!c\n\
       \032\032\032\032return 0\n\
       @ffi_wrapper main() -> i32:\n\
       L_ENTRY:\n\
       \032\032\032\032slot = stack_alloc 16\n\
       \032\032\032\032store slot+0, 0 as u64\n\
       \032\032\032\032store slot+8, 0 as u64\n\
       \032\032\032\032jmp L_H\n\
       L_H:\n\
       \032\032\032\032i = load slot+0 as u64\n\
       \032\032\032\032done = uge i, 1000\n\
       \032\032\032\032br done -> L_M, L_B\n\
       L_B:\n\
       \032\032\032\032p = alloc 65536\n\
       \032\032\032\032z = load p+0 as u64\n\
       \032\032\032\032c = call @chk(z, 0)\n\
       \032\032\032\032cnt = load slot+8 as u64\n\
       \032\032\032\032cnt2 = add cnt, c\n\
       \032\032\032\032store slot+8, cnt2 as u64\n\
       \032\032\032\032store p+0, i as u64\n\
       \032\032\032\032v = load p+0 as u64\n\
       \032\032\032\032c2 = call @chk(v, i)\n\
       \032\032\032\032cnt3 = load slot+8 as u64\n\
       \032\032\032\032cnt4 = add cnt3, c2\n\
       \032\032\032\032store slot+8, cnt4 as u64\n\
       \032\032\032\032!p\n\
       \032\032\032\032i2 = add i, 1\n\
       \032\032\032\032store slot+0, i2 as u64\n\
       \032\032\032\032!i2\n\
       \032\032\032\032!v\n\
       \032\032\032\032!z\n\
       \032\032\032\032!c\n\
       \032\032\032\032!c2\n\
       \032\032\032\032!cnt\n\
       \032\032\032\032!cnt2\n\
       \032\032\032\032!cnt3\n\
       \032\032\032\032!cnt4\n\
       \032\032\032\032!i\n\
       \032\032\032\032!done\n\
       \032\032\032\032jmp L_H\n\
       L_M:\n\
       \032\032\032\032!i\n\
       \032\032\032\032!done\n\
       \032\032\032\032q = call @malloc(4096)\n\
       \032\032\032\032store q+0, 12345 as u64\n\
       \032\032\032\032q2 = call @realloc(q, 8192)\n\
       \032\032\032\032w = load q2+0 as u64\n\
       \032\032\032\032c3 = call @chk(w, 12345)\n\
       \032\032\032\032call @free(q2)\n\
       \032\032\032\032call @free(q2)\n\
       \032\032\032\032z2 = 0\n\
       \032\032\032\032call @free(z2)\n\
       \032\032\032\032cnt5 = load slot+8 as u64\n\
       \032\032\032\032cnt6 = add cnt5, c3\n\
       \032\032\032\032ok = eq cnt6, 2001\n\
       \032\032\032\032!w\n\
       \032\032\032\032!z2\n\
       \032\032\032\032!c3\n\
       \032\032\032\032!cnt5\n\
       \032\032\032\032!cnt6\n\
       \032\032\032\032br ok -> L_OK, L_ERR\n\
       L_OK:\n\
       \032\032\032\032!ok\n\
       \032\032\032\032call @sa_print_bytes(&OK_MSG, 3)\n\
       \032\032\032\032return 0\n\
       L_ERR:\n\
       \032\032\032\032!ok\n\
       \032\032\032\032call @sa_print_bytes(&ERR_MSG, 4)\n\
       \032\032\032\032return 1\n"
  in
  expect_run "f4 bump recycling interp" src 0 "ok\n";
  (try
     let m = Compile.load_source ~filename:"<test>" src in
     ignore (Compile.verify m);
     let dir =
       let b = Filename.temp_file "f4asm" "" in
       (try Sys.remove b with _ -> ());
       Unix.mkdir b 0o755;
       b
     in
     let spath = Filename.concat dir "f4.s" in
     let opath = Filename.concat dir "f4.o" in
     let bpath = Filename.concat dir "f4" in
     let oc = open_out spath in
     output_string oc (Emit_asm.emit_asm m);
     close_out oc;
     let build =
       Sys.command
         (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
            opath)
     in
     if build <> 0 then report "f4 bump recycling asm" false "as/ld failed"
     else begin
       let (rd, wr) = Unix.pipe () in
       let pid =
         Unix.create_process bpath [| bpath |] Unix.stdin wr Unix.stderr
       in
       Unix.close wr;
       let ic = Unix.in_channel_of_descr rd in
       let out =
         let buf = Buffer.create 64 in
         (try while true do Buffer.add_channel buf ic 64 done
          with End_of_file -> ());
         Buffer.contents buf
       in
       let (_, status) = Unix.waitpid [] pid in
       (try close_in ic with _ -> ());
       let code = match status with Unix.WEXITED c -> c | _ -> -1 in
       report "f4 bump recycling asm" (code = 0 && out = "ok\n")
         (Printf.sprintf "code=%d out=[%s]" code out)
     end
   with e -> report "f4 bump recycling asm" false (Printexc.to_string e))

(* stdlib-mapping backend exits (komodo 59956): raw errno, process CPU
   time, bare-fd IO.  Dual route: interp + ASM must agree. *)
let test_stdlib_exits () =
  let src =
    prog
      "@extern sa_fd_read(fd: i32, &buf: ptr, cap: i64) -> i64\n\
       @extern sa_fd_write(fd: i32, &buf: ptr, len: i64) -> i64\n\
       @extern sa_fd_close(fd: i32) -> i64\n\
       @extern sa_last_errno() -> i32\n\
       @extern sa_time_cpu_ns() -> i64\n\
       @extern sa_fs_file_open(&path: ptr, path_len: u64, flags: u32) -> i32\n\
       @const NOPATH = utf8:\"bear_no_such_file_xyz.txt\"\n\
       @chk(v: i64, want: i64) -> i64:\n\
       L_E:\n\
       \    ok = eq v, want\n\
       \    !v\n\
       \    !want\n\
       \    br ok -> L_Y, L_N\n\
       L_Y:\n\
       \    !ok\n\
       \    return 1\n\
       L_N:\n\
       \    !ok\n\
       \    return 0\n\
       @main() -> i32:\n\
       L_E:\n\
       \    cnt = 0 as i64\n\
       \    buf = stack_alloc 8\n\
       \    w = call @sa_fd_write(1, &OK_MSG, 3)\n\
       \    c = call @chk(w, 3)\n\
       \    cnt = add cnt, c\n\
       \    !c\n\
       \    !w\n\
       \    r = call @sa_fd_read(9999, &buf, 4)\n\
       \    c = call @chk(r, -1)\n\
       \    cnt = add cnt, c\n\
       \    !c\n\
       \    !r\n\
       \    en = call @sa_last_errno()\n\
       \    c = call @chk(en, 9)\n\
       \    cnt = add cnt, c\n\
       \    !c\n\
       \    !en\n\
       \    cl = call @sa_fd_close(9999)\n\
       \    c = call @chk(cl, -1)\n\
       \    cnt = add cnt, c\n\
       \    !c\n\
       \    !cl\n\
       \    en = call @sa_last_errno()\n\
       \    c = call @chk(en, 9)\n\
       \    cnt = add cnt, c\n\
       \    !c\n\
       \    !en\n\
       \    st = call @sa_fs_file_open(&NOPATH, 25, 1)\n\
       \    c = call @chk(st, 3)\n\
       \    cnt = add cnt, c\n\
       \    !c\n\
       \    !st\n\
       \    en = call @sa_last_errno()\n\
       \    c = call @chk(en, 2)\n\
       \    cnt = add cnt, c\n\
       \    !c\n\
       \    !en\n\
       \    t1 = call @sa_time_cpu_ns()\n\
       \    t2 = call @sa_time_cpu_ns()\n\
       \    ge = ige t2, t1\n\
       \    pos = ige t1, 0\n\
       \    both = and ge, pos\n\
       \    br both -> L_TY, L_TN\n\
       L_TY:\n\
       \    cnt = add cnt, 1\n\
       \    jmp L_TD\n\
       L_TN:\n\
       \    jmp L_TD\n\
       L_TD:\n\
       \    !t1\n\
       \    !t2\n\
       \    !ge\n\
       \    !pos\n\
       \    !both\n\
       \    !buf\n\
       \    ok = eq cnt, 8\n\
       \    !cnt\n\
       \    br ok -> L_Y, L_N\n\
       L_Y:\n\
       \    !ok\n\
       \    call @sa_print_bytes(&OK_MSG, 3)\n\
       \    return 0\n\
       L_N:\n\
       \    !ok\n\
       \    call @sa_print_bytes(&ERR_MSG, 4)\n\
       \    return 1\n"
  in
  expect_run "stdlib exits interp" src 0 "ok\n";
  (try
     let m = Compile.load_source ~filename:"<stdlib-exits>" src in
     ignore (Compile.verify m);
     let dir =
       let b = Filename.temp_file "stdexits" "" in
       (try Sys.remove b with _ -> ());
       Unix.mkdir b 0o755;
       b
     in
     let spath = Filename.concat dir "exits.s" in
     let opath = Filename.concat dir "exits.o" in
     let bpath = Filename.concat dir "exits" in
     let oc = open_out spath in
     output_string oc (Emit_asm.emit_asm m);
     close_out oc;
     let build =
       Sys.command
         (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
     in
     if build <> 0 then report "stdlib exits asm" false "as/ld failed"
     else begin
       let ic = Unix.open_process_in (bpath ^ " 2>/dev/null") in
       let buf = Buffer.create 64 in
       (try while true do Buffer.add_channel buf ic 128 done
        with End_of_file -> ());
       let st = Unix.close_process_in ic in
       let code = match st with Unix.WEXITED c -> c | _ -> -1 in
       let out = Buffer.contents buf in
       report "stdlib exits asm" (code = 0 && out = "ok\nok\n")
         (Printf.sprintf "code=%d out=[%s]" code out)
     end
   with e -> report "stdlib exits asm" false (Printexc.to_string e))

(* cons heap regression: N live 16B nodes, 48B stride each (16B header
   + 32B size class).  400k needs 18.31 MiB (overflowed the old 16 MiB
   arena -> alloc-fail exit 235); 2M needs 91.55 MiB, so a partial bump
   (e.g. 64 MiB) still fails.  Nodes are never released: !node would
   freelist-recycle them and mask the pressure.  ASM only: the heap cap
   is an ASM-backend property, interp has no arena limit. *)
let test_cons_heap () =
  let src_of n =
    let sum = n * (n - 1) / 2 in
    prelude
    ^ Printf.sprintf
        {|
@main() -> i32:
L_E:
    slot = stack_alloc 32
    store slot+0, 0 as u64
    store slot+8, 0 as u64
    store slot+16, 0 as u64
    store slot+24, 0 as u64
    jmp L_BH
L_BH:
    i = load slot+0 as u64
    done = uge i, %d
    br done -> L_T0, L_BB
L_BB:
    node = alloc 16
    store node+0, i as u64
    head = load slot+8 as ptr
    store node+8, head as ptr
    store slot+8, node as ptr
    i2 = add i, 1
    store slot+0, i2 as u64
    !i2
    !i
    !done
    !head
    jmp L_BH
L_T0:
    !i
    !done
    cur0 = load slot+8 as ptr
    store slot+0, cur0 as ptr
    !cur0
    jmp L_TH
L_TH:
    cur = load slot+0 as ptr
    br_null cur -> L_DONE, L_TB
L_TB:
    v = load cur+0 as u64
    nxt = load cur+8 as ptr
    store slot+0, nxt as ptr
    sum = load slot+16 as u64
    sum2 = add sum, v
    store slot+16, sum2 as u64
    cnt = load slot+24 as u64
    cnt2 = add cnt, 1
    store slot+24, cnt2 as u64
    !v
    !nxt
    !sum
    !sum2
    !cnt
    !cnt2
    !cur
    jmp L_TH
L_DONE:
    !cur
    sum = load slot+16 as u64
    cnt = load slot+24 as u64
    ok1 = eq sum, %d
    ok2 = eq cnt, %d
    ok = and ok1, ok2
    !sum
    !cnt
    !ok1
    !ok2
    br ok -> L_OK, L_ERR
L_OK:
    !ok
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_ERR:
    !ok
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
        n sum n
  in
  List.iter
    (fun n ->
       let name = Printf.sprintf "cons heap %d asm" n in
       try
         let m = Compile.load_source ~filename:"<cons-heap>" (src_of n) in
         ignore (Compile.verify m);
         let dir =
           let b = Filename.temp_file "consheap" "" in
           (try Sys.remove b with _ -> ());
           Unix.mkdir b 0o755;
           b
         in
         let spath = Filename.concat dir "cons.s" in
         let opath = Filename.concat dir "cons.o" in
         let bpath = Filename.concat dir "cons" in
         let oc = open_out spath in
         output_string oc (Emit_asm.emit_asm m);
         close_out oc;
         let build =
           Sys.command
             (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
                opath)
         in
         if build <> 0 then report name false "as/ld failed"
         else begin
           let ic = Unix.open_process_in (bpath ^ " 2>/dev/null") in
           let buf = Buffer.create 64 in
           (try while true do Buffer.add_channel buf ic 128 done
            with End_of_file -> ());
           let status = Unix.close_process_in ic in
           let code = match status with Unix.WEXITED c -> c | _ -> -1 in
           report name (code = 0 && Buffer.contents buf = "ok\n")
             (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
         end
       with e -> report name false (Printexc.to_string e))
    [ 400_000; 2_000_000 ]

(* issue7 #20: source-file size cap (SA_MAX_SOURCE_BYTES). *)
let test_source_cap () =
  let dir =
    let b = Filename.temp_file "ocaml_sci_cap_" "" in
    (try Sys.remove b with _ -> ());
    Unix.mkdir b 0o755;
    b
  in
  let big = Filename.concat dir "big.sa" in
  let oc = open_out big in
  output_string oc (String.make 4096 ' ');
  output_string oc "\n@main() -> i32:\nL_E:\n    return 0\n";
  close_out oc;
  Unix.putenv "SA_MAX_SOURCE_BYTES" "1024";
  let capped =
    try
      ignore (Compile.load_path big);
      false
    with Trap.Trap_exn r -> r.Trap.trap = Trap.Import_resolution_failed
  in
  check "source cap: oversized .sa rejected" capped;
  Unix.putenv "SA_MAX_SOURCE_BYTES" "1048576";
  let ok =
    try
      ignore (Compile.load_path big);
      true
    with _ -> false
  in
  check "source cap: raised cap admits file" ok;
  Unix.putenv "SA_MAX_SOURCE_BYTES" "67108864"

(* DTLS 1.2 pure core: framing, reassembly, PRF, cookie, AEAD inputs. *)

let dtls_server_src_template = {|
@const HOST = utf8:"127.0.0.1"
@const CERTPATH = utf8:"CERTPATH_PLACEHOLDER"
@const KEYPATH = utf8:"KEYPATH_PLACEHOLDER"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_net_udp_bind(&host: ptr, host_len: u64, port: u32, &out_handle: ptr) -> i32
@extern sa_std_dtls_supported(&out: ptr) -> i32
@extern sa_std_dtls_server_ctx_create(&cert_path: ptr, cert_path_len: u64, &key_path: ptr, key_path_len: u64, &out_ctx: ptr) -> i32
@extern sa_std_dtls_server_accept(ctx: u64, fd: i32, &out_ssl: ptr) -> i32
@extern sa_std_dtls_server_read(ssl: u64, &out: ptr, cap: u64, &out_read: ptr) -> i32
@extern sa_std_dtls_server_write(ssl: u64, &buf: ptr, len: u64, &out_written: ptr) -> i32
@extern sa_std_dtls_server_close(ssl: u64) -> i32
@extern sa_std_dtls_server_ctx_free(ctx: u64) -> i32
@extern sa_std_dtls_status_json(&out_handle: ptr) -> i32
@extern sa_std_dtls_buffer_len(buffer: u64) -> u64
@extern sa_std_dtls_buffer_free(buffer: u64) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 8
    buf = alloc 256
    r = call @sa_std_dtls_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_dtls_status_json(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bh = load slot+0 as i64
    bl = call @sa_std_dtls_buffer_len(bh)
    c = call @chk(bl, 82)
    cnt = add cnt, c
    !c
    !bl
    r = call @sa_std_dtls_buffer_free(bh)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !bh
    r = call @sa_std_dtls_server_ctx_free(5)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    r = call @sa_std_dtls_server_accept(5, 3, &slot)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    r = call @sa_std_dtls_server_read(5, &buf, 64, &slot)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    r = call @sa_std_dtls_server_close(5)
    c = call @chk(r, -22)
    cnt = add cnt, c
    !c
    r = call @sa_std_dtls_server_ctx_create(&CERTPATH, CERTPATHLEN_PLACEHOLDER, &KEYPATH, KEYPATHLEN_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    ctx = load slot+0 as i64
    r = call @sa_std_net_udp_bind(&HOST, 9, PORT_PLACEHOLDER, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sock = load slot+0 as i64
    r = call @sa_std_dtls_server_accept(ctx, sock, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    ssl = load slot+0 as i64
    r = call @sa_std_dtls_server_read(ssl, &buf, 256, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    n = load slot+0 as i64
    c = call @chk(n, 10)
    cnt = add cnt, c
    !c
    r = call @sa_std_dtls_server_write(ssl, &buf, n, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !n
    r = call @sa_std_dtls_server_close(ssl)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !ssl
    !sock
    r = call @sa_std_dtls_server_ctx_free(ctx)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !ctx
    !slot
    !buf
    done = eq cnt, 17
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}

let test_dtls_server ?(keygen = "rsa:2048") ?(sigalg = "") ?(label = "") cipher =
  let cipher = cipher ^ (if sigalg = "" then "" else " " ^ sigalg) ^ (if label = "" then "" else " " ^ label) in
  let cipher_only = String.sub cipher 0 (try String.index cipher ' ' with Not_found -> String.length cipher) in
  let dir = Filename.temp_file "dtlssrv" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey %s -keyout %s -out %s -days 2 \
          -nodes -subj /CN=localhost -addext \
          subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
         keygen key cert)
  in
  if gen <> 0 then
    report ("dtls server interp " ^ cipher) false "openssl cert gen failed"
  else begin
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_DGRAM 0 in
    Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s && String.sub s i plen = pat
          then begin
            Buffer.add_string buf rep;
            go (i + plen)
          end else begin
            Buffer.add_char buf s.[i];
            go (i + 1)
          end
        end
      in
      go 0;
      Buffer.contents buf
    in
    let src =
      replace_all
        (replace_all
           (replace_all
              (replace_all
                 (replace_all dtls_server_src_template "CERTPATH_PLACEHOLDER"
                    cert)
                 "CERTPATHLEN_PLACEHOLDER" (string_of_int (String.length cert)))
              "KEYPATH_PLACEHOLDER" key)
           "KEYPATHLEN_PLACEHOLDER" (string_of_int (String.length key)))
        "PORT_PLACEHOLDER" (string_of_int port)
    in
    (* openssl DTLS 1.2 client: verified chain + echo *)
    let client_py = Filename.concat dir "client.py" in
    let oc = open_out client_py in
    output_string oc
      (Printf.sprintf
         "import subprocess, sys, time\n\
          cmd = ['openssl', 's_client', '-dtls1_2', '-connect',\n\
          '127.0.0.1:%d', '-CAfile', %S, '-verify_hostname', 'localhost',\n\
          '-verify_return_error', '-brief'%s]\n\
          p = subprocess.Popen(cmd, stdin=subprocess.PIPE,\n\
          stdout=subprocess.PIPE, stderr=subprocess.STDOUT)\n\
          time.sleep(1.0)\n\
          p.stdin.write(b'hello-dtls')\n\
          p.stdin.flush()\n\
          time.sleep(2.0)\n\
          out = b''\n\
          p.stdin.close()\n\
          try:\n\
          \    out = p.stdout.read()\n\
          \    p.wait(timeout=10)\n\
          except Exception as e:\n\
          \    p.kill(); print('client error', e, out); sys.exit(1)\n\
          print(out.decode('utf-8', 'replace'))\n\
          sys.exit(0 if b'hello-dtls' in out and b'Verification: OK' in out else 1)\n"
         port cert
         ((if cipher_only = "" then ""
           else ", '-cipher', '" ^ cipher_only ^ "'")
          ^ (if sigalg = "" then ""
             else ", '-sigalgs', '" ^ sigalg ^ "'")));
    close_out oc;
    let pid =
      Unix.create_process "python3" [| "python3"; client_py |] Unix.stdin
        Unix.stdout Unix.stderr
    in
    (try expect_run ("dtls server interp " ^ cipher) src 0 "ok\n"
     with e ->
       report ("dtls server interp " ^ cipher) false (Printexc.to_string e));
    let (_, status) = Unix.waitpid [] pid in
    report ("dtls server openssl client " ^ cipher)
      (status = Unix.WEXITED 0)
      "openssl dtls client failed"
  end

(* DTLS B2 ASM e2e: native binary server + openssl dtls1_2 client,
   stateless cookie + flight + epoch-1 AEAD, verified chain + echo. *)
let test_dtls_server_asm ?(keygen = "rsa:2048") ?(sigalg = "") ?(label = "") cipher =
  let cipher = cipher ^ (if sigalg = "" then "" else " " ^ sigalg) ^ (if label = "" then "" else " " ^ label) in
  let cipher_only = String.sub cipher 0 (try String.index cipher ' ' with Not_found -> String.length cipher) in
  let dir = Filename.temp_file "dtlsasm" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey %s -keyout %s -out %s -days 2 \
          -nodes -subj /CN=localhost -addext \
          subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
         keygen key cert)
  in
  if gen <> 0 then
    report ("dtls server asm " ^ cipher) false "openssl cert gen failed"
  else begin
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_DGRAM 0 in
    Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s && String.sub s i plen = pat
          then begin Buffer.add_string buf rep; go (i + plen) end
          else begin Buffer.add_char buf s.[i]; go (i + 1) end
        end
      in
      go 0; Buffer.contents buf
    in
    let src =
      dtls_server_src_template
      |> (fun s -> replace_all s "CERTPATH_PLACEHOLDER" cert)
      |> (fun s -> replace_all s "CERTPATHLEN_PLACEHOLDER"
             (string_of_int (String.length cert)))
      |> (fun s -> replace_all s "KEYPATH_PLACEHOLDER" key)
      |> (fun s -> replace_all s "KEYPATHLEN_PLACEHOLDER"
             (string_of_int (String.length key)))
      |> (fun s -> replace_all s "PORT_PLACEHOLDER" (string_of_int port))
    in
    (try
       let m = Compile.load_source ~filename:"<dtls-asm>" src in
       ignore (Compile.verify m);
       let spath = Filename.concat dir "dtls.s" in
       let opath = Filename.concat dir "dtls.o" in
       let bpath = Filename.concat dir "dtls.bin" in
       let oc = open_out spath in
       output_string oc (Emit_asm.emit_asm m);
       close_out oc;
       let build =
         Sys.command
           (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
       in
       report ("dtls server asm build " ^ cipher) (build = 0)
         "as/ld failed";
       if build = 0 then begin
         let driver = Filename.concat dir "driver.py" in
         let oc = open_out driver in
         output_string oc
           (Printf.sprintf
              "import subprocess, sys, time\n\
               srv = subprocess.Popen([%S], stdout=subprocess.PIPE,\n\
               stderr=subprocess.PIPE)\n\
               time.sleep(1.0)\n\
               cmd = ['openssl', 's_client', '-dtls1_2', '-connect',\n\
               '127.0.0.1:%d', '-CAfile', %S, '-verify_hostname',\n\
               'localhost', '-verify_return_error', '-brief'%s]\n\
               p = subprocess.Popen(cmd, stdin=subprocess.PIPE,\n\
               stdout=subprocess.PIPE, stderr=subprocess.STDOUT)\n\
               time.sleep(1.0)\n\
               p.stdin.write(b'hello-dtls'); p.stdin.flush()\n\
               time.sleep(2.0); p.stdin.close()\n\
               out = p.stdout.read(); p.wait(timeout=10)\n\
               sout, serr = srv.communicate(timeout=10)\n\
               print(out.decode('utf-8', 'replace'))\n\
               print('server', srv.returncode, sout, serr)\n\
               ok = (b'hello-dtls' in out and b'Verification: OK' in out\n\
               and srv.returncode == 0 and sout == b'ok\\n')\n\
               sys.exit(0 if ok else 1)\n"
              bpath port cert
              ((if cipher_only = "" then ""
                else ", '-cipher', '" ^ cipher_only ^ "'")
               ^ (if sigalg = "" then ""
                  else ", '-sigalgs', '" ^ sigalg ^ "'")));
         close_out oc;
         let code = Sys.command ("python3 " ^ driver) in
         report ("dtls server asm openssl " ^ cipher) (code = 0)
           "openssl dtls1_2 asm e2e failed"
       end
     with e ->
       report ("dtls server asm " ^ cipher) false (Printexc.to_string e))
  end

(* DTLS ASM epoch0 fragment reassembly: python UDP MITM splits
   ClientHello (both cookie rounds) and ClientKeyExchange into
   out-of-order duplicated fragments; openssl still drives crypto. *)
let test_dtls_server_asm_frag () =
  let dir = Filename.temp_file "dtlsfrag" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let gen =
    Sys.command
      (Printf.sprintf
         "openssl req -x509 -newkey rsa:2048 -keyout %s -out %s -days 2 \
          -nodes -subj /CN=localhost -addext \
          subjectAltName=DNS:localhost,IP:127.0.0.1 2>/dev/null"
         key cert)
  in
  if gen <> 0 then report "dtls server asm frag" false "cert gen failed"
  else begin
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_DGRAM 0 in
    Unix.bind probe (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let replace_all s pat rep =
      let buf = Buffer.create (String.length s) in
      let plen = String.length pat in
      let rec go i =
        if i < String.length s then begin
          if i + plen <= String.length s && String.sub s i plen = pat
          then begin Buffer.add_string buf rep; go (i + plen) end
          else begin Buffer.add_char buf s.[i]; go (i + 1) end
        end
      in
      go 0;
      Buffer.contents buf
    in
    let src =
      replace_all
        (replace_all
           (replace_all
              (replace_all
                 (replace_all dtls_server_src_template "CERTPATH_PLACEHOLDER"
                    cert)
                 "CERTPATHLEN_PLACEHOLDER" (string_of_int (String.length cert)))
              "KEYPATH_PLACEHOLDER" key)
           "KEYPATHLEN_PLACEHOLDER" (string_of_int (String.length key)))
        "PORT_PLACEHOLDER" (string_of_int port)
    in
    let driver_py = Filename.concat dir "driver.py" in
    let oc = open_out driver_py in
    output_string oc
      (Printf.sprintf
         {|
import socket, subprocess, sys, threading, time
server = ('127.0.0.1', %d)
cert = %S
frag_ch = [0]
seq_ctr = [1000]
client_addr = [None]
sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
sock.bind(('127.0.0.1', 0))
proxy_port = sock.getsockname()[1]
stop = [False]
def u24(b, o):
    return (b[o] << 16) | (b[o+1] << 8) | b[o+2]
def put24(v):
    return bytes([(v >> 16) & 255, (v >> 8) & 255, v & 255])
def fragment_record(rec):
    # returns list of datagrams to send to server
    if len(rec) < 13 or rec[0] != 22 or rec[3] != 0 or rec[4] != 0:
        return [rec]
    frag = rec[13:]
    out = []
    pos = 0
    while pos + 12 <= len(frag):
        typ = frag[pos]
        total = u24(frag, pos + 1)
        mseq = frag[pos+4:pos+6]
        foff = u24(frag, pos + 6)
        flen = u24(frag, pos + 9)
        body = frag[pos+12:pos+12+flen]
        if typ in (1, 16) and foff == 0 and flen == total and total > 50:
            if typ == 1:
                frag_ch[0] += 1
                cuts = [0, 37, 101, total]
            else:
                cuts = [0, 20, 46, total]
            parts = []
            for i in range(3):
                off, end = cuts[i], cuts[i+1]
                hs = bytes([typ]) + put24(total) + mseq + put24(off) + put24(end - off) + body[off:end]
                seq_ctr[0] += 1
                seq = seq_ctr[0]
                hdr = bytes([22, rec[1], rec[2], 0, 0,
                             (seq >> 40) & 255, (seq >> 32) & 255,
                             (seq >> 24) & 255, (seq >> 16) & 255,
                             (seq >> 8) & 255, seq & 255,
                             (len(hs) >> 8) & 255, len(hs) & 255])
                parts.append(hdr + hs)
            out.extend([parts[1], parts[0], parts[0], parts[2]])
        else:
            hs = frag[pos:pos+12+flen]
            hdr = rec[:11] + bytes([(len(hs) >> 8) & 255, len(hs) & 255])
            out.append(hdr + hs)
        pos += 12 + flen
    return out if out else [rec]
back = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
back.connect(server)
to_client = [None]
def proxy_back():
    back.settimeout(0.5)
    while not stop[0]:
        try:
            data = back.recv(65536)
        except socket.timeout:
            continue
        except OSError:
            continue
        if client_addr[0] is not None:
            try:
                sock.send(data)
            except OSError:
                pass
def proxy():
    sock.settimeout(0.5)
    while not stop[0]:
        try:
            data, addr = sock.recvfrom(65536)
        except socket.timeout:
            continue
        except OSError:
            return
        if client_addr[0] is None:
            client_addr[0] = addr
            sock.connect(addr)
        pos = 0
        while pos + 13 <= len(data):
            rlen = (data[pos+11] << 8) | data[pos+12]
            rec = data[pos:pos+13+rlen]
            for d in fragment_record(rec):
                back.send(d)
            pos += 13 + rlen
        if pos == 0:
            back.send(data)
t = threading.Thread(target=proxy, daemon=True)
t.start()
threading.Thread(target=proxy_back, daemon=True).start()
cmd = ['openssl', 's_client', '-dtls1_2', '-connect',
       '127.0.0.1:%%d' %% proxy_port, '-CAfile', cert,
       '-verify_hostname', 'localhost', '-verify_return_error', '-brief']
p = subprocess.Popen(cmd, stdin=subprocess.PIPE,
                     stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
time.sleep(1.5)
p.stdin.write(b'hello-dtls')
p.stdin.flush()
time.sleep(2.0)
p.stdin.close()
try:
    out = p.stdout.read()
    p.wait(timeout=10)
except Exception as e:
    p.kill(); print('client error', e); sys.exit(1)
stop[0] = True
print(out.decode('utf-8', 'replace'))
print('frag_ch', frag_ch[0])
sys.exit(0 if b'hello-dtls' in out and b'Verification: OK' in out
         and frag_ch[0] >= 2 else 1)
|}
         port cert);
    close_out oc;
    (try
       let m = Compile.load_source ~filename:"<dtls-asm-frag>" src in
       ignore (Compile.verify m);
       let spath = Filename.concat dir "srv.s" in
       let opath = Filename.concat dir "srv.o" in
       let bpath = Filename.concat dir "srv.bin" in
       let oc = open_out spath in
       output_string oc (Emit_asm.emit_asm m);
       close_out oc;
       let build =
         Sys.command
           (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
              opath)
       in
       if build <> 0 then report "dtls server asm frag" false "as/ld failed"
       else begin
         let outpath = Filename.concat dir "srv.out" in
         let outfd =
           Unix.openfile outpath [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
             0o644
         in
         let spid =
           Unix.create_process bpath [| bpath |] Unix.stdin outfd Unix.stderr
         in
         Unix.close outfd;
         Unix.sleepf 0.5;
         let cpid =
           Unix.create_process "python3" [| "python3"; driver_py |]
             Unix.stdin Unix.stdout Unix.stderr
         in
         let (_, cstatus) = Unix.waitpid [] cpid in
         let (_, sstatus) = Unix.waitpid [] spid in
         let ic = open_in outpath in
         let out =
           try really_input_string ic (in_channel_length ic) with _ -> ""
         in
         close_in ic;
         report "dtls server asm frag"
           (sstatus = Unix.WEXITED 0 && out = "ok\n"
            && cstatus = Unix.WEXITED 0)
           (Printf.sprintf "server out=[%s] client failed" out)
       end
     with e -> report "dtls server asm frag" false (Printexc.to_string e))
  end

let test_dtls_core () =
  let hex s =
    let b = Buffer.create (String.length s * 2) in
    String.iter (fun c -> Printf.bprintf b "%02x" (Char.code c)) s;
    Buffer.contents b
  in
  let r =
    { Dtls.content_type = 22; epoch = 1; seq = 0x010203040506L;
      fragment = "abc" }
  in
  check_eq "dtls record encode" "16fefd00010102030405060003616263"
    (hex (Dtls.encode_record r));
  (match Dtls.decode_record (Dtls.encode_record r ^ "junk") with
   | Some (d, used) ->
       check "dtls record decode"
         (d = r && used = 16)
   | None -> check "dtls record decode" false);
  check "dtls record truncated" (Dtls.decode_record "\x16\xfe" = None);
  check "dtls record bad version"
    (Dtls.decode_record "\x16\x03\x03\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00"
     = None);
  let h =
    { Dtls.msg_type = 1; total_len = 10; msg_seq = 2; frag_offset = 4;
      body = "xyz" }
  in
  check "dtls handshake roundtrip"
    (Dtls.decode_handshake (Dtls.encode_handshake h) = Some h);
  let re = Dtls.reassembler_create ~total_len:10 in
  check "dtls reassembly partial"
    (not (Dtls.reassembler_add re ~offset:4 "456"));
  check "dtls reassembly oob rejected"
    (not (Dtls.reassembler_add re ~offset:9 "ab"));
  check "dtls reassembly overlap completes"
    (Dtls.reassembler_add re ~offset:0 "0123456789");
  check "dtls reassembly body"
    (Dtls.reassembler_body re = Some "0123456789");
  (* RFC 4231 HMAC-SHA256 case 1 *)
  check_eq "dtls hmac rfc4231"
    "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"
    (hex
       (Dtls.hmac_sha256 ~key:(String.make 20 '\x0b') "Hi There"));
  check_eq "dtls hmac384 rfc4231"
    "afd03944d84895626b0825f4ab46907f15f9dadbe4101ec682aa034c7cebc59cfaea9ea9076ede7f4af152e8b2fa9cb6"
    (hex
       (Dtls.hmac Dtls.Sha384 ~key:(String.make 20 '\x0b') "Hi There"));
  check_eq "dtls master secret sha384 prf"
    "2221b020c952eaed8900f886a6a53a25aec3ed028229e31775e8518bfeb49bff77135f46a04597d44cec366a725fc2c8"
    (hex
       (Dtls.master_secret Dtls.Sha384
          ~pre_master:(String.make 48 'p')
          ~client_random:(String.make 32 'c')
          ~server_random:(String.make 32 's')));
  let ms =
    Dtls.master_secret Dtls.Sha256 ~pre_master:(String.make 48 'p')
      ~client_random:(String.make 32 'c')
      ~server_random:(String.make 32 's')
  in
  check "dtls master secret len" (String.length ms = 48);
  check "dtls master secret deterministic"
    (ms
     = Dtls.master_secret Dtls.Sha256 ~pre_master:(String.make 48 'p')
         ~client_random:(String.make 32 'c')
         ~server_random:(String.make 32 's'));
  let kb =
    Dtls.key_block Dtls.Sha256 ~master:ms ~client_random:(String.make 32 'c')
      ~server_random:(String.make 32 's') ~key_len:16
  in
  check "dtls key block shapes"
    (String.length kb.Dtls.client_write_key = 16
     && String.length kb.Dtls.server_write_iv = 4
     && kb.Dtls.client_write_key <> kb.Dtls.server_write_key);
  let cookie =
    Dtls.cookie_make ~secret:"sekret" ~client_addr:"1.2.3.4:5000"
      ~params:"hello"
  in
  check "dtls cookie verify"
    (Dtls.cookie_verify ~secret:"sekret" ~client_addr:"1.2.3.4:5000"
       ~params:"hello" cookie);
  check "dtls cookie rejects other addr"
    (not
       (Dtls.cookie_verify ~secret:"sekret" ~client_addr:"1.2.3.5:5000"
          ~params:"hello" cookie));
  check_eq "dtls aead nonce" "010203040001010203040506"
    (hex (Dtls.aead_nonce ~salt:"\x01\x02\x03\x04" ~epoch:1
            ~seq:0x010203040506L));
  check_eq "dtls aead aad" "000101020304050616fefd0003"
    (hex (Dtls.aead_additional_data r ~plaintext_len:3))

let test_ssh_core () =
  let open Ssh_core in
  let hex s =
    let b = Buffer.create (String.length s * 2) in
    String.iter
      (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c)))
      s;
    Buffer.contents b
  in
  let checks = ref 0 and bad = ref 0 in
  let ck cond = incr checks; if not cond then incr bad in
  (match encode_packet ~block_size:8 ~padding:(String.make 10 '\000') "\021" with
   | Ok pkt ->
       ck (hex pkt = "0000000c0a15" ^ String.make 20 '0');
       (match decode_packet ~block_size:8 pkt with
        | Ok (payload, consumed) -> ck (payload = "\021" && consumed = 16)
        | Error _ -> ck false)
   | Error _ -> ck false);
  List.iter
    (fun block ->
      for len = 1 to 64 do
        let payload = String.init len (fun i -> Char.chr (i land 0xff)) in
        let pad = padding_length ~block_size:block ~payload_len:len in
        ck (pad >= 4);
        ck ((4 + 1 + len + pad) mod max 8 block = 0);
        match
          encode_packet ~block_size:block
            ~padding:(String.make pad '\171') payload
        with
        | Ok pkt -> (
            match decode_packet ~block_size:block pkt with
            | Ok (p2, consumed) ->
                ck (p2 = payload);
                ck (consumed = String.length pkt)
            | Error _ -> ck false)
        | Error _ -> ck false
      done)
    [ 8; 16 ];
  ck (match decode_packet ~block_size:8 "\127\255\255\255" with
      | Error _ -> true | Ok _ -> false);
  ck (status_of_error (Invalid "x") = 1);
  ck (status_of_error Truncated = 9);
  let prims = Ssh_transport.real_prims in
  let seed = String.make 32 '\007' in
  let pub = prims.Ssh_transport.ed25519_public_key seed in
  let sig_bytes = prims.Ssh_transport.ed25519_sign ~seed "bear" in
  ck (String.length pub = 32);
  ck (String.length sig_bytes = 64);
  ck (prims.Ssh_transport.ed25519_verify ~pub "bear" sig_bytes);
  ck (not (prims.Ssh_transport.ed25519_verify ~pub "bear!" sig_bytes));
  report "ssh core" (!bad = 0)
    (Printf.sprintf "%d/%d checks bad" !bad !checks)

(* SSH client interp surface against our own server transport on
   loopback (no sshd on this host), plus OpenSSH client interop
   against the same server transport when ssh/ssh-keygen exist. *)

(* ssh S0 ASM transport core: fake peer banner+version, plain
   KEXINIT packet round-trip (connect returns 8 unsupported after
   transport verification, flags stay 0), oversized packet and
   bad version rejected with 7. *)
let ssh_s0_mock_py = {|#!/usr/bin/env python3
import socket, struct, sys
srv = socket.socket()
srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
srv.bind(('127.0.0.1', 0))
srv.listen(5)
print(srv.getsockname()[1], flush=True)
def read_line(c):
    data = b''
    while not data.endswith(b'\n'):
        chunk = c.recv(1)
        if not chunk:
            raise EOFError
        data += chunk
    return data
def read_exact(c, n):
    data = b''
    while len(data) < n:
        chunk = c.recv(n - len(data))
        if not chunk:
            raise EOFError
        data += chunk
    return data
def packet(payload):
    pad = 8 - ((4 + 1 + len(payload)) % 8)
    if pad < 4:
        pad += 8
    return struct.pack('>I', 1 + len(payload) + pad) + bytes([pad]) + payload + b'\x00' * pad
# conn 1: banner + version + valid kexinit reply
c, _ = srv.accept()
c.sendall(b'welcome banner\r\nSSH-2.0-fakepeer\r\n')
ver = read_line(c)
assert ver == b'SSH-2.0-ocaml-sci\r\n', ver
hdr = read_exact(c, 4)
plen = struct.unpack('>I', hdr)[0]
assert 5 <= plen <= 35000 and (plen + 4) % 8 == 0, plen
body = read_exact(c, plen)
pad = body[0]
payload = body[1:1 + plen - 1 - pad]
assert payload[0] == 20, payload[0]
assert b'curve25519-sha256' in payload
assert b'ssh-ed25519' in payload
assert b'aes256-gcm@openssh.com' in payload
def nl(x):
    return struct.pack('>I', len(x)) + x
lists = [b'curve25519-sha256', b'ssh-ed25519', b'aes256-gcm@openssh.com',
         b'aes256-gcm@openssh.com', b'hmac-sha2-256', b'hmac-sha2-256',
         b'none', b'none', b'', b'']
c.sendall(packet(b'\x14' + b'\x00' * 16 + b''.join(nl(x) for x in lists) + b'\x00' + struct.pack('>I', 0)))
hdr = read_exact(c, 4)
plen = struct.unpack('>I', hdr)[0]
body = read_exact(c, plen)
pad = body[0]
payload = body[1:1 + plen - 1 - pad]
assert payload[0] == 30, payload[0]
assert struct.unpack('>I', payload[1:5])[0] == 32
c.close()
# conn 2: oversized packet_length
c, _ = srv.accept()
c.sendall(b'SSH-2.0-fakepeer\r\n')
read_line(c)
hdr = read_exact(c, 4)
plen = struct.unpack('>I', hdr)[0]
read_exact(c, plen)
c.sendall(struct.pack('>I', 40000) + b'\x04' + b'\x14' + b'\x00' * 16)
c.close()
# conn 3: bad version
c, _ = srv.accept()
c.sendall(b'SSH-3.0-nope\r\n')
c.close()
|}
let test_ssh_s0 () =
  let dir = Filename.temp_file "sshs0" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let script = Filename.concat dir "mock.py" in
  let oc = open_out script in
  output_string oc ssh_s0_mock_py;
  close_out oc;
  let (rd, wr) = Unix.pipe () in
  let pid =
    Unix.create_process "python3" [| "python3"; script |]
      Unix.stdin wr Unix.stderr
  in
  Unix.close wr;
  let ic = Unix.in_channel_of_descr rd in
  let port = (try input_line ic with _ -> "0") in
  let src =
    "@const HOST = utf8:\"127.0.0.1\"\n"
    ^ "@const OK_MSG = utf8:\"ok\\n\"\n@const ERR_MSG = utf8:\"err\\n\"\n"
    ^ "@extern sa_std_ssh_supported(&out: ptr) -> i32\n"
    ^ "@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out: ptr) -> i32\n"
    ^ "@extern sa_print_bytes(msg: ptr, len: u64) -> void\n"
    ^ "@chk(v: i64, want: i64) -> i64:\nL_ENTRY:\n    c = eq v, want\n    br c -> L_Y, L_N\nL_Y:\n    !c\n    return 1\nL_N:\n    !c\n    return 0\n"
    ^ "@ffi_wrapper main() -> i32:\nL_ENTRY:\n    cnt = 0\n    slot = alloc 8\n"
    ^ "    store slot+0, 99 as i64\n"
    ^ "    r = call @sa_std_ssh_supported(&slot)\n    c = call @chk(r, 0)\n    cnt = add cnt, c\n    !c\n"
    ^ "    v = load slot+0 as i64\n    c = call @chk(v, 3)\n    cnt = add cnt, c\n    !c\n    !v\n"
    ^ "    r = call @sa_std_ssh_client_connect(&HOST, 9, " ^ port ^ ", &slot)\n    c = call @chk(r, 7)\n    cnt = add cnt, c\n    !c\n"
    ^ "    r = call @sa_std_ssh_client_connect(&HOST, 9, " ^ port ^ ", &slot)\n    c = call @chk(r, 7)\n    cnt = add cnt, c\n    !c\n"
    ^ "    r = call @sa_std_ssh_client_connect(&HOST, 9, " ^ port ^ ", &slot)\n    c = call @chk(r, 7)\n    cnt = add cnt, c\n    !c\n"
    ^ "    !slot\n    done = eq cnt, 5\n    !cnt\n    br done -> L_OK, L_BAD\nL_OK:\n    !done\n    call @sa_print_bytes(OK_MSG, 3)\n    return 0\nL_BAD:\n    !done\n    call @sa_print_bytes(ERR_MSG, 4)\n    return 1\n"
  in
  (try
     let m = Compile.load_source ~filename:"<ssh-s0-asm>" src in
     ignore (Compile.verify m);
     let spath = Filename.concat dir "s0.s" in
     let opath = Filename.concat dir "s0.o" in
     let bpath = Filename.concat dir "s0.bin" in
     let oc = open_out spath in
     output_string oc (Emit_asm.emit_asm m);
     close_out oc;
     let build =
       Sys.command
         (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
     in
     if build <> 0 then report "ssh s0 asm" false "as/ld failed"
     else begin
       let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
       let buf = Buffer.create 64 in
       (try while true do Buffer.add_channel buf ic2 128 done
        with End_of_file -> ());
       let status = Unix.close_process_in ic2 in
       let code = match status with Unix.WEXITED c -> c | _ -> -1 in
       report "ssh s0 asm"
         (code = 0 && Buffer.contents buf = "ok\n")
         (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
     end
   with e -> report "ssh s0 asm" false (Printexc.to_string e));
  (try Unix.kill pid Sys.sigkill with _ -> ());
  (try ignore (Unix.waitpid [] pid) with _ -> ());
  (try close_in ic with _ -> ())

(* ssh S1 ASM kex: ASM client against interp server transport.
   curve25519-sha256 + ssh-ed25519 hostkey verify + NEWKEYS +
   aes256-gcm seal/open (server sends encrypted ext-info-ish ignore
   packet after NEWKEYS via auth failure path is S2; here handshake
   completion itself proves GCM both ways because server NEWKEYS is
   plain but client must switch recv cipher -- fingerprint is local.
   GCM data path is exercised by server sending an encrypted
   SSH_MSG_IGNORE after handshake and client auth_password stub
   still returning 2 is not wire; instead session_close only.
   NOTE: data-path GCM proof lands with S2 auth/exec. *)
let test_ssh_s1 () =
  let module T = Ssh_transport in
  let module C = Ssh_core in
  let prims = T.real_prims in
  let host_seed = String.make 32 '\011' in
  let host_pub = prims.T.ed25519_public_key host_seed in
  let blob =
    let b = Buffer.create 64 in
    C.put_string b "ssh-ed25519";
    C.put_string b host_pub;
    Buffer.contents b
  in
  let expected_fp = C.fingerprint ~hash:prims.T.sha256 blob in
  let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt listener Unix.SO_REUSEADDR true;
  Unix.bind listener
    (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
  Unix.listen listener 4;
  let port =
    match Unix.getsockname listener with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> 0
  in
  flush_all ();
  (match Unix.fork () with
   | 0 ->
       ignore (Unix.alarm 30);
       let fd, _ = Unix.accept listener in
       let ok =
         match
           T.handshake_server prims fd ~host_seed ~timeout:10.0 ()
         with
         | Error _ -> false
         | Ok sess ->
             let ok =
               match
                 T.server_auth sess
                   ~password_handler:
                     (Some
                        (fun ~user ~password ->
                          user = "bear" && password = "s3cret"))
                   ~publickey_handler:None
               with
               | Ok _ -> true
               | Error _ -> false
             in
             Unix.sleep 1;
             T.disconnect sess;
             ok
       in
       Unix._exit (if ok then 0 else 2)
   | pid ->
       Unix.close listener;
       let dir = Filename.temp_file "sshs1" "" in
       Sys.remove dir;
       Unix.mkdir dir 0o755;
       let src =
         Printf.sprintf
           {|@const HOST = utf8:"127.0.0.1"
@const EXPECTED = utf8:"%s"
@const USER = utf8:"bear"
@const WRONG = utf8:"nope"
@const PASS = utf8:"s3cret"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_supported(&out: ptr) -> i32
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out: ptr) -> i32
@extern sa_std_ssh_hostkey_fingerprint(session: ptr, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32
@extern sa_print_bytes(msg: ptr, len: u64) -> void
@extern memcmp(&a: ptr, &b: ptr, len: u64) -> i32
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_hostkey_fingerprint(sess, &slot, 10, &slot)
    c = call @chk(r, 9)
    cnt = add cnt, c
    !c
    slot2 = alloc 128
    r = call @sa_std_ssh_hostkey_fingerprint(sess, &slot, 64, &slot2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot2+0 as i64
    c = call @chk(v, 44)
    cnt = add cnt, c
    !c
    !v
    !slot2
    fp = alloc 64
    r = call @sa_std_ssh_hostkey_fingerprint(sess, &fp, 64, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    m = call @memcmp(&fp, &EXPECTED, 44)
    c = call @chk(m, 0)
    cnt = add cnt, c
    !c
    !m
    !fp
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &WRONG, 4)
    c = call @chk(r, 4)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &PASS, 6)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !sess
    !slot
    done = eq cnt, 12
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(ERR_MSG, 4)
    return 1
|}
           expected_fp port
       in
       (try
          let m = Compile.load_source ~filename:"<ssh-s1-asm>" src in
          ignore (Compile.verify m);
          let spath = Filename.concat dir "s1.s" in
          let opath = Filename.concat dir "s1.o" in
          let bpath = Filename.concat dir "s1.bin" in
          let oc = open_out spath in
          output_string oc (Emit_asm.emit_asm m);
          close_out oc;
          let build =
            Sys.command
              (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath
                 bpath opath)
          in
          if build <> 0 then report "ssh s1 asm kex" false "as/ld failed"
          else begin
            let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
            let buf = Buffer.create 64 in
            (try while true do Buffer.add_channel buf ic2 128 done
             with End_of_file -> ());
            let status = Unix.close_process_in ic2 in
            let code = match status with Unix.WEXITED c -> c | _ -> -1 in
            report "ssh s1 asm kex"
              (code = 0 && Buffer.contents buf = "ok\n")
              (Printf.sprintf "code=%d out=[%s] fp=%s" code
                 (Buffer.contents buf) expected_fp)
          end
        with e -> report "ssh s1 asm kex" false (Printexc.to_string e));
       (try Unix.kill pid Sys.sigkill with _ -> ());
       (try ignore (Unix.waitpid [] pid) with _ -> ()))


let test_ssh_s2 () =
  let module T = Ssh_transport in
  let module C = Ssh_core in
  let prims = T.real_prims in
  (* encrypted OpenSSH key fixture generated by ssh-keygen
     (aes256-ctr + bcrypt_pbkdf, passphrase bear-pass-123) *)
  let enc_key =
    "-----BEGIN OPENSSH PRIVATE KEY-----\n"
    ^ "b3BlbnNzaC1rZXktdjEAAAAACmFlczI1Ni1jdHIAAAAGYmNyeXB0AAAAGAAAABDSjBc9pY\n"
    ^ "wfgM5vRILTN34ZAAAAGAAAAAEAAAAzAAAAC3NzaC1lZDI1NTE5AAAAIGBA1W07EWibEdhV\n"
    ^ "VQbzy94tdmSEQfn0I7EMtanboh9yAAAAkPhw2t69wVq3EvlyltVJCEOqeo0OLCXNkhr94L\n"
    ^ "yw78AhS3HrB0Ok6SNpNNEyGEF9pfl685D+t7PX0glcMnxlqZnAdZcxfvcfuOrdPugCegDC\n"
    ^ "OWJS213hOz3iiMGbaObi/XpUb2L4O5YCrDt5OwQKt5CpvmB1bUBlKDeqe8NF7/Wkk1xLKN\n"
    ^ "XU/qmRcHUFobvpeA==\n-----END OPENSSH PRIVATE KEY-----\n"
  in
  let enc_pub_b64 =
    "AAAAC3NzaC1lZDI1NTE5AAAAIGBA1W07EWibEdhVVQbzy94tdmSEQfn0I7EMtanboh9y"
  in
  (match
     T.parse_ed25519_private_key_text ~passphrase:"bear-pass-123" enc_key
   with
   | Ok seed ->
       let blob = T.ed25519_blob (prims.T.ed25519_public_key seed) in
       report "ssh s2 encrypted keyfile parse (interp)"
         (C.base64_encode blob = enc_pub_b64)
         (C.base64_encode blob)
   | Error _ ->
       report "ssh s2 encrypted keyfile parse (interp)" false "parse error");
  (match
     T.parse_ed25519_private_key_text ~passphrase:"wrong" enc_key
   with
   | Ok _ ->
       report "ssh s2 encrypted keyfile wrong passphrase" false "accepted"
   | Error _ ->
       report "ssh s2 encrypted keyfile wrong passphrase" true "");
  (match T.parse_ed25519_private_key_text enc_key with
   | Ok _ ->
       report "ssh s2 encrypted keyfile no passphrase" false "accepted"
   | Error _ -> report "ssh s2 encrypted keyfile no passphrase" true "");
  (* ASM auth_keyfile (unencrypted openssh) + exec channel *)
  let host_seed = String.make 32 '\011' in
  let client_seed = String.make 32 '\012' in
  let client_pub = prims.T.ed25519_public_key client_seed in
  let client_blob = T.ed25519_blob client_pub in
  let key_dir = Filename.temp_file "sshkey2" "" in
  Sys.remove key_dir;
  Unix.mkdir key_dir 0o700;
  let key_path = Filename.concat key_dir "id_ed25519" in
  let openssh_key_text =
    let priv = Buffer.create 256 in
    C.put_u32 priv 0x01020304;
    C.put_u32 priv 0x01020304;
    C.put_string priv "ssh-ed25519";
    C.put_string priv client_pub;
    C.put_string priv (client_seed ^ client_pub);
    C.put_string priv "bear-test";
    let pad = (8 - (Buffer.length priv mod 8)) mod 8 in
    for i = 1 to pad do
      Buffer.add_char priv (Char.chr i)
    done;
    let outer = Buffer.create 512 in
    Buffer.add_string outer "openssh-key-v1\000";
    C.put_string outer "none";
    C.put_string outer "none";
    C.put_string outer "";
    C.put_u32 outer 1;
    C.put_string outer client_blob;
    C.put_string outer (Buffer.contents priv);
    let b64 = C.base64_encode (Buffer.contents outer) in
    let lines = Buffer.create 512 in
    Buffer.add_string lines "-----BEGIN OPENSSH PRIVATE KEY-----\n";
    let rec wrap i =
      if i < String.length b64 then begin
        let n = min 70 (String.length b64 - i) in
        Buffer.add_string lines (String.sub b64 i n);
        Buffer.add_char lines '\n';
        wrap (i + n)
      end
    in
    wrap 0;
    Buffer.add_string lines "-----END OPENSSH PRIVATE KEY-----\n";
    Buffer.contents lines
  in
  let oc = open_out_bin key_path in
  output_string oc openssh_key_text;
  close_out oc;
  let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt listener Unix.SO_REUSEADDR true;
  Unix.bind listener
    (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
  Unix.listen listener 4;
  let port =
    match Unix.getsockname listener with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> 0
  in
  flush_all ();
  (match Unix.fork () with
   | 0 ->
       ignore (Unix.alarm 30);
       let fd, _ = Unix.accept listener in
       let ok =
         match T.handshake_server prims fd ~host_seed ~timeout:10.0 () with
         | Error _ -> false
         | Ok sess ->
             let ok =
               match
                 T.server_auth sess ~password_handler:None
                   ~publickey_handler:
                     (Some
                        (fun ~user ~blob ~signed:_ ->
                          user = "bear" && blob = client_blob))
               with
               | Error _ -> false
               | Ok _ -> (
                   let handler ~command =
                     if command = "echo hi" then
                       ("hello-out\n", "hello-err\n", 7)
                     else ("", "bad command\n", 1)
                   in
                   match T.server_exec_once sess ~handler with
                   | Error _ -> false
                   | Ok _ -> (
                       match T.server_exec_once sess ~handler with
                       | Ok _ -> true
                       | Error _ -> false))
             in
             Unix.sleep 1;
             T.disconnect sess;
             ok
       in
       Unix._exit (if ok then 0 else 2)
   | pid ->
       Unix.close listener;
       let dir = Filename.temp_file "sshs2" "" in
       Sys.remove dir;
       Unix.mkdir dir 0o755;
       let src =
         Printf.sprintf
           {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const KEY = utf8:"%s"
@const BADKEY = utf8:"/nonexistent/id_ed25519"
@const CMD = utf8:"echo hi"
@const CMD2 = utf8:"nope"
@const OUT = utf8:"hello-out\n"
@const ERR = utf8:"hello-err\n"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out: ptr) -> i32
@extern sa_std_ssh_auth_keyfile(session: ptr, &user: ptr, user_len: u64, &pub: ptr, pub_len: u64, &priv: ptr, priv_len: u64, &pass: ptr, pass_len: u64) -> i32
@extern sa_std_ssh_exec(session: ptr, &command: ptr, command_len: u64, &out_stdout: ptr, &out_stderr: ptr, &out_exit: ptr) -> i32
@extern sa_std_ssh_buffer_data(buffer: u64) -> ptr
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(msg: ptr, len: u64) -> void
@extern memcmp(&a: ptr, &b: ptr, len: u64) -> i32
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_auth_keyfile(sess, &USER, 4, &USER, 0, &BADKEY, 25, &USER, 0)
    c = call @chk(r, 4)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_auth_keyfile(sess, &USER, 4, &USER, 0, &KEY, %d, &USER, 0)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    slot2 = alloc 128
    slot3 = alloc 128
    r = call @sa_std_ssh_exec(sess, &CMD, 7, &slot, &slot2, &slot3)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot3+0 as i64
    c = call @chk(v, 7)
    cnt = add cnt, c
    !c
    !v
    so = load slot+0 as i64
    l = call @sa_std_ssh_buffer_len(so)
    c = call @chk(l, 10)
    cnt = add cnt, c
    !c
    !l
    se = load slot2+0 as i64
    l = call @sa_std_ssh_buffer_len(se)
    c = call @chk(l, 10)
    cnt = add cnt, c
    !c
    !l
    r = call @sa_std_ssh_buffer_free(so)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !so
    r = call @sa_std_ssh_buffer_free(se)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !se
    r = call @sa_std_ssh_exec(sess, &CMD2, 4, &slot, &slot2, &slot3)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot3+0 as i64
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    se = load slot2+0 as i64
    l = call @sa_std_ssh_buffer_len(se)
    c = call @chk(l, 12)
    cnt = add cnt, c
    !c
    !l
    r = call @sa_std_ssh_buffer_free(se)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !se
    so = load slot+0 as i64
    r = call @sa_std_ssh_buffer_free(so)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !so
    !slot2
    !slot3
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    done = eq cnt, 15
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(OK_MSG, 3)
    return 0
L_BAD:
    !done
    !cnt
    call @sa_print_bytes(ERR_MSG, 4)
    return 1
|}
           key_path port (String.length key_path)
       in
       (try
          let m = Compile.load_source ~filename:"<ssh-s2-asm>" src in
          ignore (Compile.verify m);
          let spath = Filename.concat dir "s2.s" in
          let opath = Filename.concat dir "s2.o" in
          let bpath = Filename.concat dir "s2.bin" in
          let oc = open_out spath in
          output_string oc (Emit_asm.emit_asm m);
          close_out oc;
          let build =
            Sys.command
              (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath
                 bpath opath)
          in
          if build <> 0 then report "ssh s2 asm keyfile+exec" false "as/ld failed"
          else begin
            let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
            let buf = Buffer.create 64 in
            (try while true do Buffer.add_channel buf ic2 128 done
             with End_of_file -> ());
            let status = Unix.close_process_in ic2 in
            let code = match status with Unix.WEXITED c -> c | _ -> -1 in
            report "ssh s2 asm keyfile+exec"
              (code = 0 && Buffer.contents buf = "ok\n")
              (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
          end
        with e -> report "ssh s2 asm keyfile+exec" false (Printexc.to_string e));
       (try Unix.kill pid Sys.sigkill with _ -> ());
       (try ignore (Unix.waitpid [] pid) with _ -> ()))

let test_ssh_s2b () =
  let module T = Ssh_transport in
  let prims = T.real_prims in
  let enc_key =
    "-----BEGIN OPENSSH PRIVATE KEY-----\n"
    ^ "b3BlbnNzaC1rZXktdjEAAAAACmFlczI1Ni1jdHIAAAAGYmNyeXB0AAAAGAAAABDSjBc9pY\n"
    ^ "wfgM5vRILTN34ZAAAAGAAAAAEAAAAzAAAAC3NzaC1lZDI1NTE5AAAAIGBA1W07EWibEdhV\n"
    ^ "VQbzy94tdmSEQfn0I7EMtanboh9yAAAAkPhw2t69wVq3EvlyltVJCEOqeo0OLCXNkhr94L\n"
    ^ "yw78AhS3HrB0Ok6SNpNNEyGEF9pfl685D+t7PX0glcMnxlqZnAdZcxfvcfuOrdPugCegDC\n"
    ^ "OWJS213hOz3iiMGbaObi/XpUb2L4O5YCrDt5OwQKt5CpvmB1bUBlKDeqe8NF7/Wkk1xLKN\n"
    ^ "XU/qmRcHUFobvpeA==\n-----END OPENSSH PRIVATE KEY-----\n"
  in
  let enc_blob =
    match
      T.parse_ed25519_private_key_text ~passphrase:"bear-pass-123" enc_key
    with
    | Ok seed -> T.ed25519_blob (prims.T.ed25519_public_key seed)
    | Error _ -> ""
  in
  let host_seed = String.make 32 '\011' in
  let key_dir = Filename.temp_file "sshkey2b" "" in
  Sys.remove key_dir;
  Unix.mkdir key_dir 0o700;
  let key_path = Filename.concat key_dir "id_ed25519" in
  let oc = open_out_bin key_path in
  output_string oc enc_key;
  close_out oc;
  let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt listener Unix.SO_REUSEADDR true;
  Unix.bind listener (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
  Unix.listen listener 4;
  let port =
    match Unix.getsockname listener with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> 0
  in
  flush_all ();
  (match Unix.fork () with
   | 0 ->
       ignore (Unix.alarm 30);
       let fd, _ = Unix.accept listener in
       let ok =
         match T.handshake_server prims fd ~host_seed ~timeout:10.0 () with
         | Error _ -> false
         | Ok sess ->
             let ok =
               match
                 T.server_auth sess ~password_handler:None
                   ~publickey_handler:
                     (Some
                        (fun ~user ~blob ~signed:_ ->
                          user = "bear" && blob = enc_blob))
               with
               | Error _ -> false
               | Ok _ -> (
                   match
                     T.server_exec_once sess
                       ~handler:(fun ~command:_ -> ("enc-ok\n", "", 3))
                   with
                   | Error _ -> false
                   | Ok _ -> true)
             in
             Unix.sleep 1;
             T.disconnect sess;
             ok
       in
       Unix._exit (if ok then 0 else 2)
   | pid ->
       Unix.close listener;
       let dir = Filename.temp_file "sshs2b" "" in
       Sys.remove dir;
       Unix.mkdir dir 0o755;
       let src =
         Printf.sprintf
           {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const KEY = utf8:"%s"
@const PASS = utf8:"bear-pass-123"
@const WRONG = utf8:"wrong-pass"
@const CMD = utf8:"echo hi"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out: ptr) -> i32
@extern sa_std_ssh_auth_keyfile(session: ptr, &user: ptr, user_len: u64, &pub: ptr, pub_len: u64, &priv: ptr, priv_len: u64, &pass: ptr, pass_len: u64) -> i32
@extern sa_std_ssh_exec(session: ptr, &command: ptr, command_len: u64, &out_stdout: ptr, &out_stderr: ptr, &out_exit: ptr) -> i32
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_auth_keyfile(sess, &USER, 4, &USER, 0, &KEY, %d, &USER, 0)
    c = call @chk(r, 4)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_auth_keyfile(sess, &USER, 4, &USER, 0, &KEY, %d, &WRONG, 10)
    c = call @chk(r, 4)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_auth_keyfile(sess, &USER, 4, &USER, 0, &KEY, %d, &PASS, 13)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    slot2 = alloc 128
    slot3 = alloc 128
    r = call @sa_std_ssh_exec(sess, &CMD, 7, &slot, &slot2, &slot3)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot3+0 as i64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    so = load slot+0 as i64
    l = call @sa_std_ssh_buffer_len(so)
    c = call @chk(l, 7)
    cnt = add cnt, c
    !c
    !l
    r = call @sa_std_ssh_buffer_free(so)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !so
    se = load slot2+0 as i64
    r = call @sa_std_ssh_buffer_free(se)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !se
    !slot2
    !slot3
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    done = eq cnt, 10
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(OK_MSG, 3)
    return 0
L_BAD:
    !done
    !cnt
    call @sa_print_bytes(ERR_MSG, 4)
    return 1
|}
           key_path port (String.length key_path) (String.length key_path)
           (String.length key_path)
       in
       (try
          let m = Compile.load_source ~filename:"<ssh-s2b-asm>" src in
          ignore (Compile.verify m);
          let spath = Filename.concat dir "s2b.s" in
          let opath = Filename.concat dir "s2b.o" in
          let bpath = Filename.concat dir "s2b.bin" in
          let oc = open_out spath in
          output_string oc (Emit_asm.emit_asm m);
          close_out oc;
          let build =
            Sys.command
              (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
                 opath)
          in
          if build <> 0 then
            report "ssh s2b asm encrypted keyfile" false "as/ld failed"
          else begin
            let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
            let buf = Buffer.create 64 in
            (try while true do Buffer.add_channel buf ic2 128 done
             with End_of_file -> ());
            let status = Unix.close_process_in ic2 in
            let code = match status with Unix.WEXITED c -> c | _ -> -1 in
            report "ssh s2b asm encrypted keyfile"
              (code = 0 && Buffer.contents buf = "ok\n")
              (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
          end
        with e ->
          report "ssh s2b asm encrypted keyfile" false (Printexc.to_string e));
       (try Unix.kill pid Sys.sigkill with _ -> ());
       (try ignore (Unix.waitpid [] pid) with _ -> ()))

let test_ssh_s3a () =
  let module T = Ssh_transport in
  let module C = Ssh_core in
  let prims = T.real_prims in
  let host_seed = String.make 32 '\011' in
  let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt listener Unix.SO_REUSEADDR true;
  Unix.bind listener (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
  Unix.listen listener 4;
  let port =
    match Unix.getsockname listener with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> 0
  in
  flush_all ();
  (match Unix.fork () with
   | 0 ->
       ignore (Unix.alarm 30);
       let fd, _ = Unix.accept listener in
       let ok =
         match T.handshake_server prims fd ~host_seed ~timeout:10.0 () with
         | Error _ -> false
         | Ok sess ->
             let ok =
               match
                 T.server_auth sess
                   ~password_handler:
                     (Some
                        (fun ~user ~password ->
                          user = "bear" && password = "s3cret"))
                   ~publickey_handler:None
               with
               | Error _ -> false
               | Ok _ -> (
                   match T.server_accept_channel sess with
                   | Error _ -> false
                   | Ok ch -> (
                       match T.server_channel_request ch with
                       | Ok ("subsystem", r, want_reply) -> (
                           match C.get_string r with
                           | Ok "sftp" ->
                               if want_reply then
                                 ignore (T.channel_reply ch ~success:true);
                               let send_packet payload =
                                 let b =
                                   Buffer.create
                                     (String.length payload + 4)
                                 in
                                 C.put_u32 b (String.length payload);
                                 Buffer.add_string b payload;
                                 ignore
                                   (T.channel_write_data ch
                                      (Buffer.contents b))
                               in
                               let rec loop () =
                                 match T.channel_read_exactly ch 4 with
                                 | Error _ -> true
                                 | Ok len_str -> (
                                     let r = C.reader len_str in
                                     match C.get_u32 r with
                                     | Error _ -> false
                                     | Ok len -> (
                                         match
                                           T.channel_read_exactly ch len
                                         with
                                         | Error _ -> false
                                         | Ok payload ->
                                             let r = C.reader payload in
                                             (match C.get_u8 r with
                                              | Ok 1 ->
                                                  send_packet
                                                    (T.build 2 (fun b ->
                                                         C.put_u32 b 3))
                                              | Ok 16 -> (
                                                  let id =
                                                    match C.get_u32 r with
                                                    | Ok i -> i
                                                    | Error _ -> 0
                                                  in
                                                  match C.get_string r with
                                                  | Ok "/data" ->
                                                      send_packet
                                                        (T.build 104
                                                           (fun b ->
                                                             C.put_u32 b id;
                                                             C.put_u32 b
                                                               (1 lor 2 lor 4);
                                                             C.put_u32 b 0;
                                                             C.put_u32 b
                                                               12345;
                                                             C.put_u32 b 1000;
                                                             C.put_u32 b 1000;
                                                             C.put_u32 b
                                                               0o40755))
                                                  | Ok "/file" ->
                                                      send_packet
                                                        (T.build 104
                                                           (fun b ->
                                                             C.put_u32 b id;
                                                             C.put_u32 b
                                                               (1 lor 4);
                                                             C.put_u32 b 0;
                                                             C.put_u32 b 9;
                                                             C.put_u32 b
                                                               0o100644))
                                                  | _ ->
                                                      send_packet
                                                        (T.build 101
                                                           (fun b ->
                                                             C.put_u32 b id;
                                                             C.put_u32 b 2;
                                                             C.put_string b
                                                               "";
                                                             C.put_string b
                                                               "")))
                                              | _ -> ());
                                             loop ()))
                               in
                               loop ()
                           | _ -> false)
                       | _ -> false))
             in
             Unix.sleep 1;
             T.disconnect sess;
             ok
       in
       Unix._exit (if ok then 0 else 2)
   | pid ->
       Unix.close listener;
       let dir = Filename.temp_file "sshs3a" "" in
       Sys.remove dir;
       Unix.mkdir dir 0o755;
       let src =
         Printf.sprintf
           {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const PASS = utf8:"s3cret"
@const PDIR = utf8:"/data"
@const PFILE = utf8:"/file"
@const PMISS = utf8:"/missing"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out: ptr) -> i32
@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32
@extern sa_std_ssh_sftp_stat(session: ptr, &path: ptr, path_len: u64, &out_size: ptr, &out_is_dir: ptr) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    slot2 = alloc 128
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &PASS, 6)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_sftp_stat(sess, &PDIR, 5, &slot, &slot2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 12345)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as i64
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_sftp_stat(sess, &PFILE, 5, &slot, &slot2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 9)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_sftp_stat(sess, &PMISS, 8, &slot, &slot2)
    c = call @chk(r, 3)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !slot2
    done = eq cnt, 10
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(OK_MSG, 3)
    return 0
L_BAD:
    !done
    !cnt
    call @sa_print_bytes(ERR_MSG, 4)
    return 1
|}
           port
       in
       (try
          let m = Compile.load_source ~filename:"<ssh-s3a-asm>" src in
          ignore (Compile.verify m);
          let spath = Filename.concat dir "s3a.s" in
          let opath = Filename.concat dir "s3a.o" in
          let bpath = Filename.concat dir "s3a.bin" in
          let oc = open_out spath in
          output_string oc (Emit_asm.emit_asm m);
          close_out oc;
          let build =
            Sys.command
              (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
                 opath)
          in
          if build <> 0 then
            report "ssh s3a asm sftp stat" false "as/ld failed"
          else begin
            let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
            let buf = Buffer.create 64 in
            (try while true do Buffer.add_channel buf ic2 128 done
             with End_of_file -> ());
            let status = Unix.close_process_in ic2 in
            let code = match status with Unix.WEXITED c -> c | _ -> -1 in
            report "ssh s3a asm sftp stat"
              (code = 0 && Buffer.contents buf = "ok\n")
              (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
          end
        with e ->
          report "ssh s3a asm sftp stat" false (Printexc.to_string e));
       (try Unix.kill pid Sys.sigkill with _ -> ());
       (try ignore (Unix.waitpid [] pid) with _ -> ()))

let test_ssh_s3b () =
  let module T = Ssh_transport in
  let module C = Ssh_core in
  let prims = T.real_prims in
  let host_seed = String.make 32 '\011' in
  let big = String.init 70000 (fun i -> Char.chr (i mod 251)) in
  let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt listener Unix.SO_REUSEADDR true;
  Unix.bind listener (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
  Unix.listen listener 4;
  let port =
    match Unix.getsockname listener with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> 0
  in
  flush_all ();
  (match Unix.fork () with
   | 0 ->
       ignore (Unix.alarm 30);
       let fd, _ = Unix.accept listener in
       let ok =
         match T.handshake_server prims fd ~host_seed ~timeout:10.0 () with
         | Error _ -> false
         | Ok sess ->
             (match
                T.server_auth sess
                  ~password_handler:
                    (Some
                       (fun ~user ~password ->
                         user = "bear" && password = "s3cret"))
                  ~publickey_handler:None
              with
              | Error _ -> false
              | Ok _ -> (
                  match T.server_accept_channel sess with
                  | Error _ -> false
                  | Ok ch -> (
                      match T.server_channel_request ch with
                      | Ok ("subsystem", r, want_reply) -> (
                          match C.get_string r with
                          | Ok "sftp" ->
                              if want_reply then
                                ignore (T.channel_reply ch ~success:true);
                              let send_packet payload =
                                let b =
                                  Buffer.create
                                    (String.length payload + 4)
                                in
                                C.put_u32 b (String.length payload);
                                Buffer.add_string b payload;
                                ignore
                                  (T.channel_write_data ch
                                     (Buffer.contents b))
                              in
                              let status id code =
                                send_packet
                                  (T.build 101 (fun b ->
                                       C.put_u32 b id;
                                       C.put_u32 b code;
                                       C.put_string b "";
                                       C.put_string b ""))
                              in
                              let out_buf = ref "" in
                              let cur = ref "" in
                              let rec loop () =
                                match T.channel_read_exactly ch 4 with
                                | Error _ -> true
                                | Ok len_str -> (
                                    let r = C.reader len_str in
                                    match C.get_u32 r with
                                    | Error _ -> false
                                    | Ok len -> (
                                        match
                                          T.channel_read_exactly ch len
                                        with
                                        | Error _ -> false
                                        | Ok payload ->
                                            let r = C.reader payload in
                                            (match C.get_u8 r with
                                             | Ok 1 ->
                                                 send_packet
                                                   (T.build 2 (fun b ->
                                                        C.put_u32 b 3))
                                             | Ok 3 -> (
                                                 let id =
                                                   match C.get_u32 r with
                                                   | Ok i -> i
                                                   | Error _ -> 0
                                                 in
                                                 match
                                                   ( C.get_string r,
                                                     C.get_u32 r )
                                                 with
                                                 | Ok path, Ok flags ->
                                                     if
                                                       (path = "/big"
                                                       && flags = 1)
                                                       || (path = "/out"
                                                          && flags = 1)
                                                     then begin
                                                       cur := path;
                                                       send_packet
                                                         (T.build 102
                                                            (fun b ->
                                                              C.put_u32 b
                                                                id;
                                                              C.put_string
                                                                b "h"))
                                                     end
                                                     else if
                                                       path = "/out"
                                                       && flags = 26
                                                     then begin
                                                       cur := path;
                                                       out_buf := "";
                                                       send_packet
                                                         (T.build 102
                                                            (fun b ->
                                                              C.put_u32 b
                                                                id;
                                                              C.put_string
                                                                b "h"))
                                                     end
                                                     else status id 2
                                                 | _ -> status id 4)
                                             | Ok 5 -> (
                                                 let id =
                                                   match C.get_u32 r with
                                                   | Ok i -> i
                                                   | Error _ -> 0
                                                 in
                                                 match
                                                   ( C.get_string r,
                                                     C.get_u32 r,
                                                     C.get_u32 r,
                                                     C.get_u32 r )
                                                 with
                                                 | Ok _, Ok _hi, Ok off, Ok want ->
                                                     let src =
                                                       if !cur = "/big"
                                                       then big
                                                       else !out_buf
                                                     in
                                                     if
                                                       off
                                                       >= String.length src
                                                     then status id 1
                                                     else begin
                                                       let n =
                                                         min
                                                           (min want 10000)
                                                           (String.length src
                                                           - off)
                                                       in
                                                       send_packet
                                                         (T.build 103
                                                            (fun b ->
                                                              C.put_u32 b
                                                                id;
                                                              C.put_string
                                                                b
                                                                (String.sub
                                                                   src off
                                                                   n)))
                                                     end
                                                 | _ -> status id 4)
                                             | Ok 6 -> (
                                                 let id =
                                                   match C.get_u32 r with
                                                   | Ok i -> i
                                                   | Error _ -> 0
                                                 in
                                                 match
                                                   ( C.get_string r,
                                                     C.get_u32 r,
                                                     C.get_u32 r,
                                                     C.get_string r )
                                                 with
                                                 | Ok _, Ok _hi, Ok off, Ok data
                                                   ->
                                                     if
                                                       off
                                                       = String.length
                                                           !out_buf
                                                     then begin
                                                       out_buf :=
                                                         !out_buf ^ data;
                                                       status id 0
                                                     end
                                                     else status id 4
                                                 | _ -> status id 4)
                                             | Ok 4 -> (
                                                 let id =
                                                   match C.get_u32 r with
                                                   | Ok i -> i
                                                   | Error _ -> 0
                                                 in
                                                 status id 0)
                                             | _ -> ());
                                            loop ()))
                              in
                              loop ()
                          | _ -> false)
                      | _ -> false)))
       in
       Unix._exit (if ok then 0 else 2)
   | pid ->
       Unix.close listener;
       let dir = Filename.temp_file "sshs3b" "" in
       Sys.remove dir;
       Unix.mkdir dir 0o755;
       let src =
         Printf.sprintf
           {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const PASS = utf8:"s3cret"
@const POUT = utf8:"/out"
@const PBIG = utf8:"/big"
@const PMISS = utf8:"/missing"
@const DATA = utf8:"hello-sftp"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out: ptr) -> i32
@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32
@extern sa_std_ssh_sftp_read(session: ptr, &path: ptr, path_len: u64, &out_handle: ptr) -> i32
@extern sa_std_ssh_sftp_write(session: ptr, &path: ptr, path_len: u64, &data: ptr, data_len: u64) -> i32
@extern sa_std_ssh_buffer_data(buffer: u64) -> ptr
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &PASS, 6)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_sftp_write(sess, &POUT, 4, &DATA, 10)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_sftp_read(sess, &POUT, 4, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    h = load slot+0 as i64
    l = call @sa_std_ssh_buffer_len(h)
    c = call @chk(l, 10)
    cnt = add cnt, c
    !c
    !l
    p = call @sa_std_ssh_buffer_data(h)
    b = load p+0 as u8
    c = call @chk(b, 104)
    cnt = add cnt, c
    !c
    !b
    b = load p+9 as u8
    c = call @chk(b, 112)
    cnt = add cnt, c
    !c
    !b
    !p
    r = call @sa_std_ssh_buffer_free(h)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !h
    r = call @sa_std_ssh_sftp_read(sess, &PBIG, 4, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    h = load slot+0 as i64
    l = call @sa_std_ssh_buffer_len(h)
    c = call @chk(l, 70000)
    cnt = add cnt, c
    !c
    !l
    p = call @sa_std_ssh_buffer_data(h)
    q = ptr_add p, 69999
    b = load q+0 as u8
    c = call @chk(b, 221)
    cnt = add cnt, c
    !c
    !b
    !q
    !p
    r = call @sa_std_ssh_buffer_free(h)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !h
    store slot+0, 99 as i64
    r = call @sa_std_ssh_sftp_read(sess, &PMISS, 8, &slot)
    c = call @chk(r, 6)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_sftp_write(sess, &POUT, 70000, &DATA, 10)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    done = eq cnt, 16
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(OK_MSG, 3)
    return 0
L_BAD:
    !done
    !cnt
    call @sa_print_bytes(ERR_MSG, 4)
    return 1
|}
           port
       in
       (try
          let m = Compile.load_source ~filename:"<ssh-s3b-asm>" src in
          ignore (Compile.verify m);
          let spath = Filename.concat dir "s3b.s" in
          let opath = Filename.concat dir "s3b.o" in
          let bpath = Filename.concat dir "s3b.bin" in
          let oc = open_out spath in
          output_string oc (Emit_asm.emit_asm m);
          close_out oc;
          let build =
            Sys.command
              (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
                 opath)
          in
          if build <> 0 then
            report "ssh s3b asm sftp read/write" false "as/ld failed"
          else begin
            let ic2 = Unix.open_process_in (bpath ^ " 2>/dev/null") in
            let buf = Buffer.create 64 in
            (try while true do Buffer.add_channel buf ic2 128 done
             with End_of_file -> ());
            let status = Unix.close_process_in ic2 in
            let code = match status with Unix.WEXITED c -> c | _ -> -1 in
            report "ssh s3b asm sftp read/write"
              (code = 0 && Buffer.contents buf = "ok\n")
              (Printf.sprintf "code=%d out=[%s]" code (Buffer.contents buf))
          end
        with e ->
          report "ssh s3b asm sftp read/write" false (Printexc.to_string e));
       (try Unix.kill pid Sys.sigkill with _ -> ());
       (try ignore (Unix.waitpid [] pid) with _ -> ()))

let test_ssh_client () =
  let module T = Ssh_transport in
  let module C = Ssh_core in
  let prims = T.real_prims in
  let host_seed = String.make 32 '\011' in
  let client_seed = String.make 32 '\012' in
  let client_pub = prims.T.ed25519_public_key client_seed in
  let client_blob = T.ed25519_blob client_pub in
  (* unencrypted OpenSSH private key file for client_seed *)
  let key_dir = Filename.temp_file "sshkey" "" in
  Sys.remove key_dir;
  Unix.mkdir key_dir 0o700;
  let key_path = Filename.concat key_dir "id_ed25519" in
  let openssh_key_text =
    let priv = Buffer.create 256 in
    C.put_u32 priv 0x01020304;
    C.put_u32 priv 0x01020304;
    C.put_string priv "ssh-ed25519";
    C.put_string priv client_pub;
    C.put_string priv (client_seed ^ client_pub);
    C.put_string priv "bear-test";
    let pad = (8 - (Buffer.length priv mod 8)) mod 8 in
    for i = 1 to pad do
      Buffer.add_char priv (Char.chr i)
    done;
    let outer = Buffer.create 512 in
    Buffer.add_string outer "openssh-key-v1\000";
    C.put_string outer "none";
    C.put_string outer "none";
    C.put_string outer "";
    C.put_u32 outer 1;
    C.put_string outer client_blob;
    C.put_string outer (Buffer.contents priv);
    let b64 = C.base64_encode (Buffer.contents outer) in
    let lines = Buffer.create 512 in
    Buffer.add_string lines "-----BEGIN OPENSSH PRIVATE KEY-----\n";
    let rec wrap i =
      if i < String.length b64 then begin
        let n = min 70 (String.length b64 - i) in
        Buffer.add_string lines (String.sub b64 i n);
        Buffer.add_char lines '\n';
        wrap (i + n)
      end
    in
    wrap 0;
    Buffer.add_string lines "-----END OPENSSH PRIVATE KEY-----\n";
    Buffer.contents lines
  in
  let oc = open_out_bin key_path in
  output_string oc openssh_key_text;
  close_out oc;
  (* mock SFTP server over a generic channel: one in-memory file *)
  let sftp_server ch =
    let stored = ref "" in
    let stored_path = ref "" in
    let send_packet payload =
      let b = Buffer.create (String.length payload + 4) in
      C.put_u32 b (String.length payload);
      Buffer.add_string b payload;
      T.channel_write_data ch (Buffer.contents b)
    in
    let status id code =
      send_packet
        (T.build 101 (fun b ->
             C.put_u32 b id;
             C.put_u32 b code;
             C.put_string b "";
             C.put_string b ""))
    in
    let rec loop () =
      match T.channel_read_exactly ch 4 with
      | Error _ -> ()
      | Ok len_str -> (
          let r = C.reader len_str in
          match C.get_u32 r with
          | Error _ -> ()
          | Ok len -> (
              match T.channel_read_exactly ch len with
              | Error _ -> ()
              | Ok payload -> (
                  let r = C.reader payload in
                  match C.get_u8 r with
                  | Error _ -> ()
                  | Ok 1 ->
                      ignore
                        (send_packet
                           (T.build 2 (fun b -> C.put_u32 b 3)));
                      loop ()
                  | Ok typ -> (
                      match C.get_u32 r with
                      | Error _ -> ()
                      | Ok id ->
                          let reply =
                            match typ with
                            | 3 ->
                                (* OPEN *)
                                (match C.get_string r with
                                 | Ok path ->
                                     stored_path := path;
                                     send_packet
                                       (T.build 102 (fun b ->
                                            C.put_u32 b id;
                                            C.put_string b "h1"))
                                 | Error _ -> status id 4)
                            | 4 -> status id 0 (* CLOSE *)
                            | 5 ->
                                (* READ: data at offset 0, EOF after *)
                                let _h = C.get_string r in
                                let _hi = C.get_u32 r in
                                let lo = C.get_u32 r in
                                (match lo with
                                 | Ok 0 when !stored <> "" ->
                                     send_packet
                                       (T.build 103 (fun b ->
                                            C.put_u32 b id;
                                            C.put_string b !stored))
                                 | _ -> status id 1)
                            | 6 ->
                                (* WRITE *)
                                let _h = C.get_string r in
                                let _hi = C.get_u32 r in
                                let _lo = C.get_u32 r in
                                (match C.get_string r with
                                 | Ok data ->
                                     stored := data;
                                     status id 0
                                 | Error _ -> status id 4)
                            | 16 ->
                                (* STAT *)
                                (match C.get_string r with
                                 | Ok path when path = !stored_path ->
                                     send_packet
                                       (T.build 104 (fun b ->
                                            C.put_u32 b id;
                                            C.put_u32 b (1 lor 4);
                                            C.put_u32 b 0;
                                            C.put_u32 b
                                              (String.length !stored);
                                            C.put_u32 b 0o100644))
                                 | _ -> status id 2)
                            | _ -> status id 8
                          in
                          ignore reply;
                          loop ()))))
    in
    loop ()
  in
  let serve_one listener ~auth ~exec_handler ~with_sftp =
    let fd, _ = Unix.accept listener in
    match T.handshake_server prims fd ~host_seed ~timeout:10.0 () with
    | Error _ -> false
    | Ok sess -> (
        let ok =
          match auth sess with
          | Error _ -> false
          | Ok _ -> (
              match T.server_exec_once sess ~handler:exec_handler with
              | Error _ -> false
              | Ok _ ->
                  if not with_sftp then true
                  else
                    match T.server_accept_channel sess with
                    | Error _ -> false
                    | Ok ch -> (
                        match T.server_channel_request ch with
                        | Ok ("subsystem", r, want_reply) -> (
                            match C.get_string r with
                            | Ok "sftp" ->
                                if want_reply then
                                  ignore
                                    (T.channel_reply ch ~success:true);
                                sftp_server ch;
                                true
                            | _ -> false)
                        | _ -> false))
        in
        T.disconnect sess;
        ok)
  in
  let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt listener Unix.SO_REUSEADDR true;
  Unix.bind listener
    (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
  Unix.listen listener 4;
  let port =
    match Unix.getsockname listener with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> 0
  in
  flush_all ();
  (match Unix.fork () with
   | 0 ->
       ignore (Unix.alarm 30);
       (* child: password connection, then keyfile connection *)
       let ok1 =
         serve_one listener
           ~auth:(fun sess ->
             T.server_auth sess
               ~password_handler:
                 (Some
                    (fun ~user ~password ->
                      user = "bear" && password = "s3cret"))
               ~publickey_handler:None)
           ~exec_handler:(fun ~command ->
             if command = "echo hi" then
               ("hello-out\n", "hello-err\n", 7)
             else ("", "bad command\n", 1))
           ~with_sftp:true
       in
       let ok2 =
         ok1
         && serve_one listener
              ~auth:(fun sess ->
                T.server_auth sess ~password_handler:None
                  ~publickey_handler:
                    (Some
                       (fun ~user ~blob ~signed:_ ->
                         user = "bear" && blob = client_blob)))
              ~exec_handler:(fun ~command ->
                if command = "whoami" then ("key-ok\n", "", 0)
                else ("", "", 1))
              ~with_sftp:false
       in
       Unix._exit (if ok2 then 0 else 2)
   | pid ->
       Unix.close listener;
       let src =
         Printf.sprintf
           {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const WRONG = utf8:"nope"
@const PASS = utf8:"s3cret"
@const CMD = utf8:"echo hi"
@const PATH = utf8:"/tmp/bear-ssh-test.txt"
@const MISSING = utf8:"/tmp/bear-ssh-missing.txt"
@const DATA = utf8:"sftp-data"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_supported(&out_flags: ptr) -> i32
@extern sa_std_ssh_buffer_data(buffer: u64) -> ptr
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out_session: ptr) -> i32
@extern sa_std_ssh_hostkey_fingerprint(session: ptr, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32
@extern sa_std_ssh_exec(session: ptr, &command: ptr, command_len: u64, &out_stdout: ptr, &out_stderr: ptr, &out_exit: ptr) -> i32
@extern sa_std_ssh_sftp_read(session: ptr, &path: ptr, path_len: u64, &out_handle: ptr) -> i32
@extern sa_std_ssh_sftp_write(session: ptr, &path: ptr, path_len: u64, &data: ptr, data_len: u64) -> i32
@extern sa_std_ssh_sftp_stat(session: ptr, &path: ptr, path_len: u64, &out_size: ptr, &out_is_dir: ptr) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_hostkey_fingerprint(sess, &slot, 10, &slot)
    c = call @chk(r, 9)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 44)
    cnt = add cnt, c
    !c
    !v
    fp = alloc 64
    r = call @sa_std_ssh_hostkey_fingerprint(sess, &fp, 64, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !fp
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &WRONG, 4)
    c = call @chk(r, 4)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &PASS, 6)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    slot2 = alloc 64
    slot3 = alloc 64
    r = call @sa_std_ssh_exec(sess, &CMD, 7, &slot, &slot2, &slot3)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    so = load slot+0 as i64
    se = load slot2+0 as i64
    ex = load slot3+0 as i64
    c = call @chk(ex, 7)
    cnt = add cnt, c
    !c
    !ex
    l = call @sa_std_ssh_buffer_len(so)
    c = call @chk(l, 10)
    cnt = add cnt, c
    !c
    d = call @sa_std_ssh_buffer_data(so)
    call @sa_print_bytes(&d, l)
    !d
    !l
    l = call @sa_std_ssh_buffer_len(se)
    c = call @chk(l, 10)
    cnt = add cnt, c
    !c
    !l
    r = call @sa_std_ssh_buffer_free(so)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_buffer_free(so)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_buffer_free(se)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !so
    !se
    r = call @sa_std_ssh_sftp_write(sess, &PATH, 22, &DATA, 9)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_sftp_read(sess, &PATH, 22, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    so = load slot+0 as i64
    l = call @sa_std_ssh_buffer_len(so)
    c = call @chk(l, 9)
    cnt = add cnt, c
    !c
    d = call @sa_std_ssh_buffer_data(so)
    call @sa_print_bytes(&d, l)
    !d
    !l
    r = call @sa_std_ssh_buffer_free(so)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !so
    r = call @sa_std_ssh_sftp_stat(sess, &PATH, 22, &slot, &slot2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 9)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_sftp_stat(sess, &MISSING, 25, &slot, &slot2)
    c = call @chk(r, 3)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &PASS, 6)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !slot2
    !slot3
    !r
    done = eq cnt, 25
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
           port
       in
       expect_run "ssh client interp password exec sftp" src 0
         "hello-out\nsftp-dataok\n";
       let src2 =
         Printf.sprintf
           {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const KEYPATH = utf8:"%s"
@const CMD = utf8:"whoami"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out_session: ptr) -> i32
@extern sa_std_ssh_auth_keyfile(session: ptr, &user: ptr, user_len: u64, &pub_path: ptr, pub_path_len: u64, &priv_path: ptr, priv_path_len: u64, &passphrase: ptr, passphrase_len: u64) -> i32
@extern sa_std_ssh_exec(session: ptr, &command: ptr, command_len: u64, &out_stdout: ptr, &out_stderr: ptr, &out_exit: ptr) -> i32
@extern sa_std_ssh_buffer_data(buffer: u64) -> ptr
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@ffi_wrapper main() -> i32:
L_ENTRY:
    slot = alloc 64
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    br_ok = eq r, 0
    br br_ok -> L_CONN, L_BAD
L_CONN:
    !br_ok
    sess = load slot+0 as i64
    r = call @sa_std_ssh_auth_keyfile(sess, &USER, 4, &USER, 0, &KEYPATH, %d, &USER, 0)
    br_ok = eq r, 0
    br br_ok -> L_AUTH, L_BAD2
L_AUTH:
    !br_ok
    slot2 = alloc 64
    slot3 = alloc 64
    r = call @sa_std_ssh_exec(sess, &CMD, 6, &slot, &slot2, &slot3)
    br_ok = eq r, 0
    br br_ok -> L_EXEC, L_BAD2
L_EXEC:
    !br_ok
    so = load slot+0 as i64
    l = call @sa_std_ssh_buffer_len(so)
    d = call @sa_std_ssh_buffer_data(so)
    call @sa_print_bytes(&d, l)
    !d
    !l
    r = call @sa_std_ssh_buffer_free(so)
    !so
    r = call @sa_std_ssh_session_close(sess)
    !sess
    !slot
    !slot2
    !slot3
    !r
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD2:
    !br_ok
    r = call @sa_std_ssh_session_close(sess)
    !sess
    !slot
    !r
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
L_BAD:
    !br_ok
    !slot
    !r
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
           key_path port (String.length key_path)
       in
       expect_run "ssh client interp keyfile exec" src2 0 "key-ok\nok\n";
       let _, status = Unix.waitpid [] pid in
       check "ssh loopback server child"
         (status = Unix.WEXITED 0));
  (* OpenSSH client against our server transport, if available *)
  if Sys.file_exists "/usr/bin/ssh" && Sys.file_exists "/usr/bin/ssh-keygen"
  then begin
    let okey = Filename.concat key_dir "openssh_id" in
    let rc =
      Sys.command
        (Printf.sprintf
           "ssh-keygen -t ed25519 -N '' -f %s -q" okey)
    in
    if rc = 0 then begin
      let pub_text =
        let ic = open_in_bin (okey ^ ".pub") in
        let s = really_input_string ic (in_channel_length ic) in
        close_in ic;
        s
      in
      let blob =
        match String.split_on_char ' ' (String.trim pub_text) with
        | _alg :: b64 :: _ -> (
            match T.base64_decode b64 with
            | Some blob -> blob
            | None -> "")
        | _ -> ""
      in
      let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.setsockopt listener Unix.SO_REUSEADDR true;
      Unix.bind listener
        (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
      Unix.listen listener 1;
      let port =
        match Unix.getsockname listener with
        | Unix.ADDR_INET (_, p) -> p
        | _ -> 0
      in
      flush_all ();
      match Unix.fork () with
      | 0 ->
          ignore (Unix.alarm 30);
          let ok =
            serve_one listener
              ~auth:(fun sess ->
                T.server_auth sess ~password_handler:None
                  ~publickey_handler:
                    (Some
                       (fun ~user ~blob:b ~signed:_ ->
                         user = "bear" && b = blob)))
              ~exec_handler:(fun ~command ->
                (command ^ "\n", "", 0))
              ~with_sftp:false
          in
          Unix._exit (if ok then 0 else 2)
      | pid ->
          Unix.close listener;
          let cmd =
            Printf.sprintf
              "ssh -i %s -p %d -o StrictHostKeyChecking=no \
               -o UserKnownHostsFile=/dev/null -o BatchMode=yes \
               -o IdentitiesOnly=yes -o ConnectTimeout=10 \
               bear@127.0.0.1 echo-from-openssh 2>/dev/null"
              okey port
          in
          let ic = Unix.open_process_in cmd in
          let out =
            let buf = Buffer.create 1024 in
            (try
               while true do
                 Buffer.add_string buf (input_line ic);
                 Buffer.add_char buf '\n'
               done
             with End_of_file -> ());
            Buffer.contents buf
          in
          let status = Unix.close_process_in ic in
          let _, child_status = Unix.waitpid [] pid in
          report "ssh openssh client interop"
            (out = "echo-from-openssh\n"
             && status = Unix.WEXITED 0
             && child_status = Unix.WEXITED 0)
            (Printf.sprintf "out=[%s] ssh=%s child=%s" out
               (match status with
                | Unix.WEXITED n -> "exit " ^ string_of_int n
                | Unix.WSIGNALED n -> "signal " ^ string_of_int n
                | Unix.WSTOPPED n -> "stopped " ^ string_of_int n)
               (match child_status with
                | Unix.WEXITED n -> "exit " ^ string_of_int n
                | Unix.WSIGNALED n -> "signal " ^ string_of_int n
                | Unix.WSTOPPED n -> "stopped " ^ string_of_int n))
    end
  end;
  (try Sys.remove key_path with _ -> ());
  (try Unix.rmdir key_dir with _ -> ())

(* SSH server pending state machine (interp): SA program serves two
   sessions -- system OpenSSH pubkey (query+signed pending accepts,
   channel read/write streams, exit 7) then our SA client password
   (deny then accept).  ASM ssh stays probe, flags interp=3. *)
let test_ssh_server () =
  if not (Sys.file_exists "/usr/bin/ssh"
          && Sys.file_exists "/usr/bin/ssh-keygen")
  then begin
    incr skipped;
    Printf.printf "skip ssh server (no openssh)\n%!"
  end
  else begin
    let dir = Filename.temp_file "sshsrv" "" in
    Sys.remove dir;
    Unix.mkdir dir 0o700;
    let hostkey = Filename.concat dir "hostkey" in
    let clientkey = Filename.concat dir "clientkey" in
    let rc1 =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" hostkey)
    in
    let rc2 =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" clientkey)
    in
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind probe
      (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
    let port =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let server_src =
      Printf.sprintf {|@const HOST = utf8:"127.0.0.1"
@const HK = utf8:"%s"
@const OUT = utf8:"srv-out\n"
@const ERR = utf8:"srv-err\n"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_supported(&out_flags: ptr) -> i32
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_server_listen(&bind_addr: ptr, bind_addr_len: u64, port: u32, &hostkey_path: ptr, hostkey_path_len: u64, &out_bind: ptr) -> i32
@extern sa_std_ssh_server_bind_close(bind: ptr) -> i32
@extern sa_std_ssh_server_accept(bind: ptr, &out_session: ptr) -> i32
@extern sa_std_ssh_server_auth_next(session: ptr, &out_kind: ptr, &out_user: ptr, &out_secret: ptr, &out_state: ptr) -> i32
@extern sa_std_ssh_server_auth_accept(session: ptr) -> i32
@extern sa_std_ssh_server_auth_deny(session: ptr) -> i32
@extern sa_std_ssh_server_channel_accept(session: ptr, &out_channel: ptr) -> i32
@extern sa_std_ssh_server_channel_exec(session: ptr, &out_kind: ptr, &out_command: ptr) -> i32
@extern sa_std_ssh_channel_write(channel: ptr, stream: u32, &data: ptr, data_len: u64, &out_written: ptr) -> i32
@extern sa_std_ssh_channel_read(channel: ptr, stream: u32, &out: ptr, cap: u64, &out_read: ptr) -> i32
@extern sa_std_ssh_channel_send_exit(channel: ptr, exit_code: i32) -> i32
@extern sa_std_ssh_channel_close(channel: ptr) -> i32
@extern sa_std_ssh_server_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@serve(bind: i64, mode: i64) -> i64:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_server_accept(bind, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_channel_exec(sess, &slot, &slot)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    attempts = 0
    jmp L_AUTH
L_AUTH:
    slot2 = alloc 64
    slot3 = alloc 64
    slot4 = alloc 64
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot2, &slot3, &slot4)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    kind = load slot+0 as i64
    user = load slot2+0 as i64
    secret = load slot3+0 as i64
    state = load slot4+0 as i64
    l = call @sa_std_ssh_buffer_len(user)
    c = call @chk(l, 4)
    cnt = add cnt, c
    !c
    !l
    l = call @sa_std_ssh_buffer_len(secret)
    pos = gt l, 0
    c = call @chk(pos, 1)
    cnt = add cnt, c
    !c
    !pos
    !l
    r = call @sa_std_ssh_buffer_free(user)
    r = call @sa_std_ssh_buffer_free(secret)
    !user
    !secret
    !slot2
    !slot3
    !slot4
    is_pw = eq kind, 1
    br is_pw -> L_PW, L_PK
L_PW:
    !is_pw
    first = eq attempts, 0
    br first -> L_DENY, L_ACCEPT
L_DENY:
    !first
    attempts = 1
    r = call @sa_std_ssh_server_auth_deny(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !kind
    !state
    jmp L_AUTH
L_PK:
    !is_pw
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    query = eq state, 0
    br query -> L_QUERY, L_DONE_AUTH
L_QUERY:
    !query
    !kind
    !state
    jmp L_AUTH
L_ACCEPT:
    !first
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    jmp L_DONE_AUTH
L_DONE_AUTH:
    !kind
    !state
    r = call @sa_std_ssh_server_channel_accept(sess, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    chan = load slot+0 as i64
    slot2 = alloc 64
    r = call @sa_std_ssh_server_channel_exec(sess, &slot, &slot2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    kind = load slot+0 as i64
    c = call @chk(kind, 1)
    cnt = add cnt, c
    !c
    !kind
    cmd = load slot2+0 as i64
    l = call @sa_std_ssh_buffer_len(cmd)
    pos = gt l, 0
    c = call @chk(pos, 1)
    cnt = add cnt, c
    !c
    !pos
    !l
    r = call @sa_std_ssh_buffer_free(cmd)
    !cmd
    !slot2
    r = call @sa_std_ssh_channel_write(chan, 0, &OUT, 8, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 8)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_channel_write(chan, 1, &ERR, 8, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    want_read = eq mode, 1
    br want_read -> L_READ, L_EXIT
L_READ:
    !want_read
    buf = alloc 64
    r = call @sa_std_ssh_channel_read(chan, 0, &buf, 64, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 5)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_channel_read(chan, 0, &buf, 64, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    !buf
    jmp L_EXIT
L_EXIT:
    r = call @sa_std_ssh_channel_send_exit(chan, 7)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_channel_close(chan)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_channel_close(chan)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !chan
    r = call @sa_std_ssh_server_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot, &slot, &slot)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !r
    !attempts
    return cnt
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 64
    r = call @sa_std_ssh_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_server_listen(&HOST, 9, %d, &HK, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bind = load slot+0 as i64
    n = call @serve(bind, 1)
    cnt = add cnt, n
    !n
    n = call @serve(bind, 0)
    cnt = add cnt, n
    !n
    r = call @sa_std_ssh_server_bind_close(bind)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_bind_close(bind)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !bind
    !slot
    !r
    done = eq cnt, 55
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|} hostkey port
        (String.length hostkey)
    in
    let client_src = Printf.sprintf {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const WRONG = utf8:"nope"
@const PASS = utf8:"s3cret"
@const CMD = utf8:"echo hi"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out_session: ptr) -> i32
@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32
@extern sa_std_ssh_exec(session: ptr, &command: ptr, command_len: u64, &out_stdout: ptr, &out_stderr: ptr, &out_exit: ptr) -> i32
@extern sa_std_ssh_buffer_data(buffer: u64) -> ptr
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 64
    slot2 = alloc 64
    slot3 = alloc 64
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &WRONG, 4)
    c = call @chk(r, 4)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &PASS, 6)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_exec(sess, &CMD, 7, &slot, &slot2, &slot3)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    so = load slot+0 as i64
    se = load slot2+0 as i64
    ex = load slot3+0 as i64
    c = call @chk(ex, 7)
    cnt = add cnt, c
    !c
    !ex
    l = call @sa_std_ssh_buffer_len(so)
    d = call @sa_std_ssh_buffer_data(so)
    call @sa_print_bytes(&d, l)
    !d
    !l
    r = call @sa_std_ssh_buffer_free(so)
    r = call @sa_std_ssh_buffer_free(se)
    !so
    !se
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !slot2
    !slot3
    !r
    done = eq cnt, 6
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|} port in
    flush_all ();
    match Unix.fork () with
    | 0 ->
        ignore (Unix.alarm 30);
        let code, _out =
          try run_str server_src with _ -> (1, "")
        in
        Unix._exit code
    | pid ->
        Unix.sleepf 0.5;
        let out_file = Filename.concat dir "ssh.out" in
        let err_file = Filename.concat dir "ssh.err" in
        let ssh_rc =
          Sys.command
            (Printf.sprintf
               "printf 'ping\\n' | timeout 15 ssh -i %s -p %d \
                -o StrictHostKeyChecking=no \
                -o UserKnownHostsFile=/dev/null -o BatchMode=yes \
                -o IdentitiesOnly=yes -o ConnectTimeout=10 \
                bear@127.0.0.1 echo-from-openssh > %s 2> %s"
               clientkey port out_file err_file)
        in
        let read_file f =
          try
            let ic = open_in_bin f in
            let s = really_input_string ic (in_channel_length ic) in
            close_in ic;
            s
          with _ -> ""
        in
        let ssh_out = read_file out_file in
        let ssh_err = read_file err_file in
        expect_run "ssh server interp password deny/accept client"
          client_src 0 "srv-out\nok\n";
        let _, status = Unix.waitpid [] pid in
        report "ssh server openssh pubkey interop"
          (rc1 = 0 && rc2 = 0 && ssh_rc = 7
           && ssh_out = "srv-out\n"
           && String.length ssh_err >= 8
           && String.sub ssh_err (String.length ssh_err - 8) 8
              = "srv-err\n"
           && status = Unix.WEXITED 0)
          (Printf.sprintf "ssh_rc=%d out=[%s] err=[%s]" ssh_rc ssh_out
             ssh_err)
  end

(* ssh S4a ASM server listen/accept: ASM server does banner +
   KEXINIT + curve25519 ECDH + ed25519 hostkey sign + NEWKEYS
   (flags stay 1 until auth/channel land); interp client connects
   and fingerprint must match the generated hostkey. *)
let test_ssh_s4a () =
  if not (Sys.file_exists "/usr/bin/ssh-keygen") then begin
    incr skipped;
    Printf.printf "skip ssh s4a (no ssh-keygen)\n%!"
  end
  else begin
    let dir = Filename.temp_file "sshs4a" "" in
    Sys.remove dir;
    Unix.mkdir dir 0o700;
    let hostkey = Filename.concat dir "hostkey" in
    let rc =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" hostkey)
    in
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind probe
      (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
    let port =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let server_src =
      Printf.sprintf
        {|@const HOST = utf8:"127.0.0.1"
@const HK = utf8:"%s"
@const BAD = utf8:"nope"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_supported(&out_flags: ptr) -> i32
@extern sa_std_ssh_server_listen(&bind_addr: ptr, bind_addr_len: u64, port: u32, &hostkey_path: ptr, hostkey_path_len: u64, &out_bind: ptr) -> i32
@extern sa_std_ssh_server_bind_close(bind: ptr) -> i32
@extern sa_std_ssh_server_accept(bind: ptr, &out_session: ptr) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_std_ssh_server_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 64
    r = call @sa_std_ssh_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    store slot+0, 99 as i64
    r = call @sa_std_ssh_server_listen(&HOST, 9, %d, &BAD, 4, &slot)
    c = call @chk(r, 6)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_server_accept(0, &slot)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_listen(&HOST, 9, %d, &HK, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bind = load slot+0 as i64
    r = call @sa_std_ssh_server_accept(bind, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    pos = gt sess, 0
    c = call @chk(pos, 1)
    cnt = add cnt, c
    !c
    !pos
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_session_close(sess)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !sess
    r = call @sa_std_ssh_server_bind_close(bind)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_bind_close(bind)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_accept(bind, &slot)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !bind
    !slot
    !r
    done = eq cnt, 14
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
        hostkey port port (String.length hostkey)
    in
    let client_src =
      Printf.sprintf
        {|@const HOST = utf8:"127.0.0.1"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out_session: ptr) -> i32
@extern sa_std_ssh_hostkey_fingerprint(session: ptr, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    slot2 = alloc 64
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_hostkey_fingerprint(sess, &slot, 64, &slot2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot2+0 as i64
    c = call @chk(v, 44)
    cnt = add cnt, c
    !c
    call @sa_print_bytes(&slot, v)
    !v
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !slot2
    !r
    done = eq cnt, 4
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
        port
    in
    let spath = Filename.concat dir "s4a.s" in
    let opath = Filename.concat dir "s4a.o" in
    let bpath = Filename.concat dir "s4a.bin" in
    let build_rc =
      try
        let m = Compile.load_source ~filename:"<ssh-s4a-asm>" server_src in
        ignore (Compile.verify m);
        let oc = open_out spath in
        output_string oc (Emit_asm.emit_asm m);
        close_out oc;
        Sys.command
          (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
             opath)
      with _ -> 1
    in
    if build_rc <> 0 then report "ssh s4a asm server" false "as/ld failed"
    else begin
      flush_all ();
      match Unix.fork () with
      | 0 ->
          ignore (Unix.alarm 30);
          Unix.execv bpath [| bpath |]
      | pid ->
          Unix.sleepf 0.5;
          let code, out =
            try run_str client_src with _ -> (1, "")
          in
          let _, status = Unix.waitpid [] pid in
          let fp_file = Filename.concat dir "fp.txt" in
          ignore
            (Sys.command
               (Printf.sprintf "ssh-keygen -lf %s.pub > %s 2>/dev/null"
                  hostkey fp_file));
          let fp_line =
            try
              let ic = open_in fp_file in
              let s = input_line ic in
              close_in ic;
              s
            with _ -> ""
          in
          let expected =
            match String.split_on_char ' ' fp_line with
            | _ :: f :: _ ->
                if String.length f > 7
                   && String.sub f 0 7 = "SHA256:"
                then String.sub f 7 (String.length f - 7)
                else f
            | _ -> ""
          in
          let strip_pad s =
            let n = ref (String.length s) in
            while !n > 0 && s.[!n - 1] = '=' do
              decr n
            done;
            String.sub s 0 !n
          in
          let got_fp =
            if String.length out >= 44 then String.sub out 0 44 else out
          in
          report "ssh s4a asm server"
            (rc = 0 && code = 0 && status = Unix.WEXITED 0
             && strip_pad got_fp = expected && expected <> "")
            (Printf.sprintf "client_code=%d out=[%s] expected_fp=%s" code
               out expected)
    end
  end

(* ssh S4b ASM server auth pending: ASM server auth_next/accept/deny
   (service request, password deny then accept, publickey query
   PK_OK + signed verify via OpenSSH, double-pending/authed/null
   errors; flags stay 1 until channel S4c). *)
let test_ssh_s4b () =
  if not (Sys.file_exists "/usr/bin/ssh"
          && Sys.file_exists "/usr/bin/ssh-keygen")
  then begin
    incr skipped;
    Printf.printf "skip ssh s4b (no openssh)\n%!"
  end
  else begin
    let dir = Filename.temp_file "sshs4b" "" in
    Sys.remove dir;
    Unix.mkdir dir 0o700;
    let hostkey = Filename.concat dir "hostkey" in
    let clientkey = Filename.concat dir "clientkey" in
    let rc1 =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" hostkey)
    in
    let rc2 =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" clientkey)
    in
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind probe
      (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
    let port =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let server_src =
      Printf.sprintf
        {|@const HOST = utf8:"127.0.0.1"
@const HK = utf8:"%s"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_supported(&out_flags: ptr) -> i32
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_server_listen(&bind_addr: ptr, bind_addr_len: u64, port: u32, &hostkey_path: ptr, hostkey_path_len: u64, &out_bind: ptr) -> i32
@extern sa_std_ssh_server_bind_close(bind: ptr) -> i32
@extern sa_std_ssh_server_accept(bind: ptr, &out_session: ptr) -> i32
@extern sa_std_ssh_server_auth_next(session: ptr, &out_kind: ptr, &out_user: ptr, &out_secret: ptr, &out_state: ptr) -> i32
@extern sa_std_ssh_server_auth_accept(session: ptr) -> i32
@extern sa_std_ssh_server_auth_deny(session: ptr) -> i32
@extern sa_std_ssh_server_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@serve_pw(bind: i64) -> i64:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_server_accept(bind, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_auth_deny(sess)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    attempts = 0
    jmp L_AUTH
L_AUTH:
    slot2 = alloc 64
    slot3 = alloc 64
    slot4 = alloc 64
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot2, &slot3, &slot4)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    kind = load slot+0 as i64
    c = call @chk(kind, 1)
    cnt = add cnt, c
    !c
    !kind
    user = load slot2+0 as i64
    secret = load slot3+0 as i64
    state = load slot4+0 as i64
    c = call @chk(state, 0)
    cnt = add cnt, c
    !c
    !state
    l = call @sa_std_ssh_buffer_len(user)
    c = call @chk(l, 4)
    cnt = add cnt, c
    !c
    !l
    l = call @sa_std_ssh_buffer_len(secret)
    first = eq attempts, 0
    br first -> L_FIRST, L_SECOND
L_FIRST:
    !first
    c = call @chk(l, 4)
    cnt = add cnt, c
    !c
    !l
    r = call @sa_std_ssh_buffer_free(user)
    r = call @sa_std_ssh_buffer_free(secret)
    !user
    !secret
    !slot2
    !slot3
    !slot4
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot, &slot, &slot)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    attempts = 1
    r = call @sa_std_ssh_server_auth_deny(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    jmp L_AUTH
L_SECOND:
    !first
    c = call @chk(l, 6)
    cnt = add cnt, c
    !c
    !l
    r = call @sa_std_ssh_buffer_free(user)
    r = call @sa_std_ssh_buffer_free(secret)
    !user
    !secret
    !slot2
    !slot3
    !slot4
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot, &slot, &slot)
    c = call @chk(r, 6)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot, &slot, &slot)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !r
    !attempts
    return cnt
@serve_pk(bind: i64) -> i64:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_server_accept(bind, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    jmp L_AUTH
L_AUTH:
    slot2 = alloc 64
    slot3 = alloc 64
    slot4 = alloc 64
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot2, &slot3, &slot4)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    kind = load slot+0 as i64
    c = call @chk(kind, 2)
    cnt = add cnt, c
    !c
    !kind
    user = load slot2+0 as i64
    secret = load slot3+0 as i64
    state = load slot4+0 as i64
    l = call @sa_std_ssh_buffer_len(user)
    c = call @chk(l, 4)
    cnt = add cnt, c
    !c
    !l
    l = call @sa_std_ssh_buffer_len(secret)
    c = call @chk(l, 68)
    cnt = add cnt, c
    !c
    !l
    r = call @sa_std_ssh_buffer_free(user)
    r = call @sa_std_ssh_buffer_free(secret)
    !user
    !secret
    !slot2
    !slot3
    !slot4
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    query = eq state, 0
    br query -> L_QUERY, L_DONE
L_QUERY:
    !query
    !state
    jmp L_AUTH
L_DONE:
    !query
    c = call @chk(state, 1)
    cnt = add cnt, c
    !c
    !state
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot, &slot, &slot)
    c = call @chk(r, 6)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !r
    return cnt
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 64
    r = call @sa_std_ssh_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_server_listen(&HOST, 9, %d, &HK, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bind = load slot+0 as i64
    n = call @serve_pw(bind)
    cnt = add cnt, n
    !n
    n = call @serve_pk(bind)
    cnt = add cnt, n
    !n
    r = call @sa_std_ssh_server_bind_close(bind)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_bind_close(bind)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !bind
    !slot
    !r
    done = eq cnt, 38
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|} hostkey port (String.length hostkey)
    in
    let client_src =
      Printf.sprintf
        {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const WRONG = utf8:"nope"
@const PASS = utf8:"s3cret"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out_session: ptr) -> i32
@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 64
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &WRONG, 4)
    c = call @chk(r, 4)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &PASS, 6)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !r
    done = eq cnt, 4
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|} port
    in
    let spath = Filename.concat dir "s4b.s" in
    let opath = Filename.concat dir "s4b.o" in
    let bpath = Filename.concat dir "s4b.bin" in
    let build_rc =
      try
        let m = Compile.load_source ~filename:"<ssh-s4b-asm>" server_src in
        ignore (Compile.verify m);
        let oc = open_out spath in
        output_string oc (Emit_asm.emit_asm m);
        close_out oc;
        Sys.command
          (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
             opath)
      with _ -> 1
    in
    if build_rc <> 0 then report "ssh s4b asm auth" false "as/ld failed"
    else begin
      flush_all ();
      match Unix.fork () with
      | 0 ->
          ignore (Unix.alarm 30);
          Unix.execv bpath [| bpath |]
      | pid ->
          Unix.sleepf 0.5;
          let code, out =
            try run_str client_src with _ -> (1, "")
          in
          let ssh_rc =
            Sys.command
              (Printf.sprintf
                 "timeout 15 ssh -i %s -p %d \
                  -o StrictHostKeyChecking=no \
                  -o UserKnownHostsFile=/dev/null -o BatchMode=yes \
                  -o IdentitiesOnly=yes -o ConnectTimeout=10 \
                  bear@127.0.0.1 echo-from-openssh > /dev/null 2>/dev/null"
                 clientkey port)
          in
          let _, status = Unix.waitpid [] pid in
          report "ssh s4b asm auth"
            (rc1 = 0 && rc2 = 0 && code = 0 && out = "ok\n"
             && ssh_rc <> 0 && status = Unix.WEXITED 0)
            (Printf.sprintf "client_code=%d out=[%s] ssh_rc=%d" code out
               ssh_rc)
    end
  end

let test_ssh_s4c () =
  if not (Sys.file_exists "/usr/bin/ssh"
          && Sys.file_exists "/usr/bin/ssh-keygen")
  then begin
    incr skipped;
    Printf.printf "skip ssh s4c (no openssh)\n%!"
  end
  else begin
    let dir = Filename.temp_file "sshs4c" "" in
    Sys.remove dir;
    Unix.mkdir dir 0o700;
    let hostkey = Filename.concat dir "hostkey" in
    let clientkey = Filename.concat dir "clientkey" in
    let rc1 =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" hostkey)
    in
    let rc2 =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" clientkey)
    in
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind probe
      (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
    let port =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let server_src =
      Printf.sprintf {|@const HOST = utf8:"127.0.0.1"
@const HK = utf8:"%s"
@const OUT = utf8:"srv-out\n"
@const ERR = utf8:"srv-err\n"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_supported(&out_flags: ptr) -> i32
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_server_listen(&bind_addr: ptr, bind_addr_len: u64, port: u32, &hostkey_path: ptr, hostkey_path_len: u64, &out_bind: ptr) -> i32
@extern sa_std_ssh_server_bind_close(bind: ptr) -> i32
@extern sa_std_ssh_server_accept(bind: ptr, &out_session: ptr) -> i32
@extern sa_std_ssh_server_auth_next(session: ptr, &out_kind: ptr, &out_user: ptr, &out_secret: ptr, &out_state: ptr) -> i32
@extern sa_std_ssh_server_auth_accept(session: ptr) -> i32
@extern sa_std_ssh_server_auth_deny(session: ptr) -> i32
@extern sa_std_ssh_server_channel_accept(session: ptr, &out_channel: ptr) -> i32
@extern sa_std_ssh_server_channel_exec(session: ptr, &out_kind: ptr, &out_command: ptr) -> i32
@extern sa_std_ssh_channel_write(channel: ptr, stream: u32, &data: ptr, data_len: u64, &out_written: ptr) -> i32
@extern sa_std_ssh_channel_read(channel: ptr, stream: u32, &out: ptr, cap: u64, &out_read: ptr) -> i32
@extern sa_std_ssh_channel_send_exit(channel: ptr, exit_code: i32) -> i32
@extern sa_std_ssh_channel_close(channel: ptr) -> i32
@extern sa_std_ssh_server_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@serve(bind: i64, mode: i64) -> i64:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_server_accept(bind, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_channel_exec(sess, &slot, &slot)
    c = call @chk(r, 1)
    cnt = add cnt, c
    !c
    attempts = 0
    jmp L_AUTH
L_AUTH:
    slot2 = alloc 64
    slot3 = alloc 64
    slot4 = alloc 64
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot2, &slot3, &slot4)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    kind = load slot+0 as i64
    user = load slot2+0 as i64
    secret = load slot3+0 as i64
    state = load slot4+0 as i64
    l = call @sa_std_ssh_buffer_len(user)
    c = call @chk(l, 4)
    cnt = add cnt, c
    !c
    !l
    l = call @sa_std_ssh_buffer_len(secret)
    pos = gt l, 0
    c = call @chk(pos, 1)
    cnt = add cnt, c
    !c
    !pos
    !l
    r = call @sa_std_ssh_buffer_free(user)
    r = call @sa_std_ssh_buffer_free(secret)
    !user
    !secret
    !slot2
    !slot3
    !slot4
    is_pw = eq kind, 1
    br is_pw -> L_PW, L_PK
L_PW:
    !is_pw
    first = eq attempts, 0
    br first -> L_DENY, L_ACCEPT
L_DENY:
    !first
    attempts = 1
    r = call @sa_std_ssh_server_auth_deny(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !kind
    !state
    jmp L_AUTH
L_PK:
    !is_pw
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    query = eq state, 0
    br query -> L_QUERY, L_DONE_AUTH
L_QUERY:
    !query
    !kind
    !state
    jmp L_AUTH
L_ACCEPT:
    !first
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    jmp L_DONE_AUTH
L_DONE_AUTH:
    !kind
    !state
    r = call @sa_std_ssh_server_channel_accept(sess, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    chan = load slot+0 as i64
    slot2 = alloc 64
    r = call @sa_std_ssh_server_channel_exec(sess, &slot, &slot2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    kind = load slot+0 as i64
    c = call @chk(kind, 1)
    cnt = add cnt, c
    !c
    !kind
    cmd = load slot2+0 as i64
    l = call @sa_std_ssh_buffer_len(cmd)
    pos = gt l, 0
    c = call @chk(pos, 1)
    cnt = add cnt, c
    !c
    !pos
    !l
    r = call @sa_std_ssh_buffer_free(cmd)
    !cmd
    !slot2
    r = call @sa_std_ssh_channel_write(chan, 0, &OUT, 8, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 8)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_channel_write(chan, 1, &ERR, 8, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    want_read = eq mode, 1
    br want_read -> L_READ, L_EXIT
L_READ:
    !want_read
    buf = alloc 64
    r = call @sa_std_ssh_channel_read(chan, 0, &buf, 64, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 5)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_channel_read(chan, 0, &buf, 64, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    !buf
    jmp L_EXIT
L_EXIT:
    r = call @sa_std_ssh_channel_send_exit(chan, 7)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_channel_close(chan)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_channel_close(chan)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !chan
    r = call @sa_std_ssh_server_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot, &slot, &slot)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !r
    !attempts
    return cnt
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 64
    r = call @sa_std_ssh_supported(&slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_server_listen(&HOST, 9, %d, &HK, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bind = load slot+0 as i64
    n = call @serve(bind, 1)
    cnt = add cnt, n
    !n
    n = call @serve(bind, 0)
    cnt = add cnt, n
    !n
    r = call @sa_std_ssh_server_bind_close(bind)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_server_bind_close(bind)
    c = call @chk(r, 2)
    cnt = add cnt, c
    !c
    !bind
    !slot
    !r
    done = eq cnt, 55
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|} hostkey port
        (String.length hostkey)
    in
    let client_src = Printf.sprintf {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const WRONG = utf8:"nope"
@const PASS = utf8:"s3cret"
@const CMD = utf8:"echo hi"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out_session: ptr) -> i32
@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32
@extern sa_std_ssh_exec(session: ptr, &command: ptr, command_len: u64, &out_stdout: ptr, &out_stderr: ptr, &out_exit: ptr) -> i32
@extern sa_std_ssh_buffer_data(buffer: u64) -> ptr
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 64
    slot2 = alloc 64
    slot3 = alloc 64
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &WRONG, 4)
    c = call @chk(r, 4)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &PASS, 6)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_exec(sess, &CMD, 7, &slot, &slot2, &slot3)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    so = load slot+0 as i64
    se = load slot2+0 as i64
    ex = load slot3+0 as i64
    c = call @chk(ex, 7)
    cnt = add cnt, c
    !c
    !ex
    l = call @sa_std_ssh_buffer_len(so)
    d = call @sa_std_ssh_buffer_data(so)
    call @sa_print_bytes(&d, l)
    !d
    !l
    r = call @sa_std_ssh_buffer_free(so)
    r = call @sa_std_ssh_buffer_free(se)
    !so
    !se
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !slot2
    !slot3
    !r
    done = eq cnt, 6
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|} port in
    let spath = Filename.concat dir "s4c.s" in
    let opath = Filename.concat dir "s4c.o" in
    let bpath = Filename.concat dir "s4c.bin" in
    let build_rc =
      try
        let m = Compile.load_source ~filename:"<ssh-s4c-asm>" server_src in
        ignore (Compile.verify m);
        let oc = open_out spath in
        output_string oc (Emit_asm.emit_asm m);
        close_out oc;
        Sys.command
          (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
             opath)
      with _ -> 1
    in
    if build_rc <> 0 then report "ssh s4c asm channel" false "as/ld failed"
    else begin
    flush_all ();
    match Unix.fork () with
    | 0 ->
        ignore (Unix.alarm 30);
        Unix.execv bpath [| bpath |]
    | pid ->
        Unix.sleepf 0.5;
        let out_file = Filename.concat dir "ssh.out" in
        let err_file = Filename.concat dir "ssh.err" in
        let ssh_rc =
          Sys.command
            (Printf.sprintf
               "printf 'ping\\n' | timeout 15 ssh -i %s -p %d \
                -o StrictHostKeyChecking=no \
                -o UserKnownHostsFile=/dev/null -o BatchMode=yes \
                -o IdentitiesOnly=yes -o ConnectTimeout=10 \
                bear@127.0.0.1 echo-from-openssh > %s 2> %s"
               clientkey port out_file err_file)
        in
        let read_file f =
          try
            let ic = open_in_bin f in
            let s = really_input_string ic (in_channel_length ic) in
            close_in ic;
            s
          with _ -> ""
        in
        let ssh_out = read_file out_file in
        let ssh_err = read_file err_file in
        expect_run "ssh s4c asm password exec client"
          client_src 0 "srv-out\nok\n";
        let _, status = Unix.waitpid [] pid in
        report "ssh s4c asm openssh pubkey interop"
          (rc1 = 0 && rc2 = 0 && ssh_rc = 7
           && ssh_out = "srv-out\n"
           && String.length ssh_err >= 8
           && String.sub ssh_err (String.length ssh_err - 8) 8
              = "srv-err\n"
           && status = Unix.WEXITED 0)
          (Printf.sprintf "ssh_rc=%d out=[%s] err=[%s]" ssh_rc ssh_out
             ssh_err)
    end
  end

(* SSH aes128-gcm fallback + curve25519-sha256@libssh.org alias:
   pure negotiation order, asymmetric per-direction ciphers against a
   restricted interp server (interp + ASM client), and OpenSSH client
   forced to aes128/alias against interp and ASM servers. *)
(* SSH flood: pending auth attempts capped at 20 dual route.  Server
   denies every password; the 21st auth_next must error instead of
   returning another pending attempt. *)
let test_ssh_flood () =
  if not (Sys.file_exists "/usr/bin/ssh-keygen") then begin
    incr skipped;
    Printf.printf "skip ssh flood (no ssh-keygen)\n%!"
  end
  else begin
    let dir = Filename.temp_file "sshflood" "" in
    Sys.remove dir;
    Unix.mkdir dir 0o700;
    let hostkey = Filename.concat dir "hostkey" in
    let rc =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" hostkey)
    in
    let free_port () =
      let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.bind probe
        (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
      let port =
        match Unix.getsockname probe with
        | Unix.ADDR_INET (_, p) -> p
        | _ -> 0
      in
      Unix.close probe;
      port
    in
    let server_src port =
      Printf.sprintf
        {|@const HOST = utf8:"127.0.0.1"
@const HK = utf8:"%s"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_server_listen(&bind_addr: ptr, bind_addr_len: u64, port: u32, &hostkey_path: ptr, hostkey_path_len: u64, &out_bind: ptr) -> i32
@extern sa_std_ssh_server_accept(bind: ptr, &out_session: ptr) -> i32
@extern sa_std_ssh_server_auth_next(session: ptr, &out_kind: ptr, &out_user: ptr, &out_secret: ptr, &out_state: ptr) -> i32
@extern sa_std_ssh_server_auth_deny(session: ptr) -> i32
@extern sa_std_ssh_server_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@ffi_wrapper main() -> i32:
L_ENTRY:
    slot = alloc 128
    r = call @sa_std_ssh_server_listen(&HOST, 9, %d, &HK, %d, &slot)
    c = eq r, 0
    br c -> L_L1, L_BAD
L_L1:
    !c
    bind = load slot+0 as i64
    r = call @sa_std_ssh_server_accept(bind, &slot)
    c = eq r, 0
    br c -> L_L2, L_BAD
L_L2:
    !c
    sess = load slot+0 as i64
    n = 0
    jmp L_LOOP
L_LOOP:
    slot2 = alloc 64
    slot3 = alloc 64
    slot4 = alloc 64
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot2, &slot3, &slot4)
    c = eq r, 0
    br c -> L_DENY, L_DONE
L_DENY:
    !c
    r = call @sa_std_ssh_server_auth_deny(sess)
    n = add n, 1
    c = gt n, 30
    br c -> L_BAD, L_LOOP
L_DONE:
    !c
    c = eq n, 20
    br c -> L_OK, L_BAD
L_OK:
    !c
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
        hostkey port (String.length hostkey)
    in
    let client_src port =
      Printf.sprintf
        {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const WRONG = utf8:"nope"
@const OK_MSG = utf8:"ok\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out_session: ptr) -> i32
@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@ffi_wrapper main() -> i32:
L_ENTRY:
    slot = alloc 64
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    sess = load slot+0 as i64
    n = 0
    jmp L_LOOP
L_LOOP:
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &WRONG, 4)
    n = add n, 1
    c = lt n, 25
    br c -> L_LOOP, L_OK
L_OK:
    !c
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
|}
        port
    in
    let build_asm name src =
      let spath = Filename.concat dir (name ^ ".s") in
      let opath = Filename.concat dir (name ^ ".o") in
      let bpath = Filename.concat dir (name ^ ".bin") in
      try
        let m = Compile.load_source ~filename:"<ssh-flood>" src in
        ignore (Compile.verify m);
        let oc = open_out spath in
        output_string oc (Emit_asm.emit_asm m);
        close_out oc;
        if
          Sys.command
            (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
               opath)
          = 0
        then Some bpath
        else None
      with _ -> None
    in
    (* ASM server + interp client *)
    let port1 = free_port () in
    let asm_ok =
      match build_asm "floodsrv" (server_src port1) with
      | None -> false
      | Some bpath ->
          flush_all ();
          (match Unix.fork () with
           | 0 ->
               ignore (Unix.alarm 30);
               Unix.execv bpath [| bpath |]
           | pid ->
               Unix.sleepf 0.5;
               let code, out =
                 try run_str (client_src port1) with _ -> (1, "")
               in
               let _, status = Unix.waitpid [] pid in
               code = 0 && out = "ok\n" && status = Unix.WEXITED 0)
    in
    (* interp server + ASM client *)
    let port2 = free_port () in
    let interp_ok =
      match build_asm "floodcli" (client_src port2) with
      | None -> false
      | Some bpath ->
          flush_all ();
          (match Unix.fork () with
           | 0 ->
               ignore (Unix.alarm 30);
               let code, out =
                 try run_str (server_src port2) with _ -> (1, "")
               in
               Unix._exit (if code = 0 && out = "ok\n" then 0 else 1)
           | pid ->
               Unix.sleepf 0.5;
               let crc =
                 Sys.command
                   (Printf.sprintf "timeout 20 %s > /dev/null 2>/dev/null" bpath)
               in
               let _, status = Unix.waitpid [] pid in
               crc = 0 && status = Unix.WEXITED 0)
    in
    report "ssh flood auth cap" (rc = 0 && asm_ok && interp_ok)
      (Printf.sprintf "asm=%b interp=%b" asm_ok interp_ok)
  end

let test_ssh_fallback () =
  let module T = Ssh_transport in
  let module C = Ssh_core in
  let prims = T.real_prims in
  let host_seed = String.make 32 '\013' in
  (* pure negotiation + derivation *)
  let base = C.default_kexinit ~cookie:(String.make 16 '\000') in
  let neg client server =
    match C.negotiate_all ~client ~server with Ok n -> Some n | Error _ -> None
  in
  let enc128 = "aes128-gcm@openssh.com" in
  let enc256 = "aes256-gcm@openssh.com" in
  let alias = "curve25519-sha256@libssh.org" in
  let pure_ok =
    (match
       neg
         { base with C.encryption_c2s = [ enc128; enc256 ] }
         { base with C.encryption_c2s = [ enc256; enc128 ] }
     with
     | Some n -> n.C.enc_c2s = enc128 (* client order wins *)
     | None -> false)
    && (match
          neg base { base with C.encryption_c2s = [ enc128 ] }
        with
        | Some n -> n.C.enc_c2s = enc128
        | None -> false)
    && (match neg { base with C.kex_algorithms = [ alias ] } base with
        | Some n -> n.C.kex = alias
        | None -> false)
    && (match neg base { base with C.kex_algorithms = [ alias ] } with
        | Some n -> n.C.kex = alias
        | None -> false)
    && (match
          neg base
            { base with
              C.encryption_c2s = [ enc128 ];
              C.encryption_s2c = [ enc256 ] }
        with
        | Some n -> n.C.enc_c2s = enc128 && n.C.enc_s2c = enc256
        | None -> false)
    &&
    let k = String.make 32 '\001' and h = String.make 32 '\002' in
    let keys =
      C.derive_transport_keys ~hash:prims.T.sha256 ~k ~h ~session_id:h
        ~key_len_c2s:16 ~key_len_s2c:32 ~iv_len:12 ~mac_len:0
    in
    let keys32 =
      C.derive_transport_keys ~hash:prims.T.sha256 ~k ~h ~session_id:h
        ~key_len_c2s:32 ~key_len_s2c:16 ~iv_len:12 ~mac_len:0
    in
    String.length keys.C.key_c2s = 16
    && String.length keys.C.key_s2c = 32
    && keys.C.key_c2s = String.sub keys32.C.key_c2s 0 16
    && keys32.C.key_s2c = String.sub keys.C.key_s2c 0 16
  in
  report "ssh fallback negotiate pure" pure_ok "negotiation/derive mismatch";
  (* restricted interp server: alias-only kex, c2s aes128, s2c aes256 *)
  let restricted k =
    { k with
      C.kex_algorithms = [ alias ];
      C.encryption_c2s = [ enc128 ];
      C.encryption_s2c = [ enc256 ] }
  in
  let start_server kexinit_override =
    let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt listener Unix.SO_REUSEADDR true;
    Unix.bind listener
      (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
    Unix.listen listener 1;
    let port =
      match Unix.getsockname listener with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    flush_all ();
    match Unix.fork () with
    | 0 ->
        ignore (Unix.alarm 30);
        let ok =
          try
            let fd, _ = Unix.accept listener in
            match
              T.handshake_server prims fd ~host_seed ~timeout:10.0
                ?kexinit_override ()
            with
            | Error _ -> false
            | Ok sess -> (
                match
                  T.server_auth sess
                    ~password_handler:
                      (Some
                         (fun ~user ~password ->
                           user = "bear" && password = "s3cret"))
                    ~publickey_handler:
                      (Some (fun ~user ~blob:_ ~signed:_ -> user = "bear"))
                with
                | Error _ -> false
                | Ok _ -> (
                    match
                      T.server_exec_once sess
                        ~handler:(fun ~command -> (command ^ "\n", "", 0))
                    with
                    | Ok _ -> true
                    | Error _ -> false))
          with _ -> false
        in
        Unix._exit (if ok then 0 else 2)
    | pid ->
        Unix.close listener;
        (port, pid)
  in
  let wait_ok pid =
    match Unix.waitpid [] pid with
    | _, Unix.WEXITED 0 -> true
    | _ -> false
  in
  (* interp client against restricted server (asymmetric ciphers) *)
  let port, pid = start_server (Some restricted) in
  let interp_ok =
    match T.client_connect prims ~host:"127.0.0.1" ~port ~timeout:10.0 () with
    | Error _ -> false
    | Ok sess -> (
        let ok =
          match
            T.client_auth_password sess ~user:"bear" ~password:"s3cret"
          with
          | Error _ -> false
          | Ok () -> (
              match T.client_exec sess ~command:"echo hi" with
              | Ok r -> r.T.stdout = "echo hi\n" && r.T.exit_status = 0
              | Error _ -> false)
        in
        T.disconnect sess;
        ok)
  in
  report "ssh fallback interp asymmetric" (interp_ok && wait_ok pid)
    "restricted server exec failed";
  (* ASM client against restricted server *)
  let dir = Filename.temp_file "sshfb" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let port, pid = start_server (Some restricted) in
  let client_src =
    Printf.sprintf
      {|@const HOST = utf8:"127.0.0.1"
@const USER = utf8:"bear"
@const PASS = utf8:"s3cret"
@const CMD = utf8:"echo hi"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_client_connect(&host: ptr, host_len: u64, port: u32, &out_session: ptr) -> i32
@extern sa_std_ssh_auth_password(session: ptr, &user: ptr, user_len: u64, &password: ptr, password_len: u64) -> i32
@extern sa_std_ssh_exec(session: ptr, &command: ptr, command_len: u64, &out_stdout: ptr, &out_stderr: ptr, &out_exit: ptr) -> i32
@extern sa_std_ssh_buffer_data(buffer: u64) -> ptr
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 64
    slot2 = alloc 64
    slot3 = alloc 64
    r = call @sa_std_ssh_client_connect(&HOST, 9, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    r = call @sa_std_ssh_auth_password(sess, &USER, 4, &PASS, 6)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_exec(sess, &CMD, 7, &slot, &slot2, &slot3)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    so = load slot+0 as i64
    se = load slot2+0 as i64
    ex = load slot3+0 as i64
    c = call @chk(ex, 0)
    cnt = add cnt, c
    !c
    !ex
    l = call @sa_std_ssh_buffer_len(so)
    d = call @sa_std_ssh_buffer_data(so)
    call @sa_print_bytes(&d, l)
    !d
    !l
    r = call @sa_std_ssh_buffer_free(so)
    r = call @sa_std_ssh_buffer_free(se)
    !so
    !se
    r = call @sa_std_ssh_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    !slot
    !slot2
    !slot3
    !r
    done = eq cnt, 5
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
      port
  in
  let build_and_run name src =
    try
      let m = Compile.load_source ~filename:"<ssh-fallback-asm>" src in
      ignore (Compile.verify m);
      let spath = Filename.concat dir (name ^ ".s") in
      let opath = Filename.concat dir (name ^ ".o") in
      let bpath = Filename.concat dir (name ^ ".bin") in
      let oc = open_out spath in
      output_string oc (Emit_asm.emit_asm m);
      close_out oc;
      let build =
        Sys.command
          (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
             opath)
      in
      if build <> 0 then (None, "")
      else begin
        let ic = Unix.open_process_in (bpath ^ " 2>/dev/null") in
        let buf = Buffer.create 256 in
        (try while true do Buffer.add_channel buf ic 128 done
         with End_of_file -> ());
        let status = Unix.close_process_in ic in
        (Some status, Buffer.contents buf)
      end
    with _ -> (None, "")
  in
  let status, out = build_and_run "client" client_src in
  report "ssh fallback asm client asymmetric"
    (status = Some (Unix.WEXITED 0) && out = "echo hi\nok\n" && wait_ok pid)
    (Printf.sprintf "out=[%s]" out);
  (* OpenSSH forced aes128 + alias, interp then ASM server *)
  if Sys.file_exists "/usr/bin/ssh" && Sys.file_exists "/usr/bin/ssh-keygen"
  then begin
    let clientkey = Filename.concat dir "clientkey" in
    let hostkey = Filename.concat dir "hostkey" in
    let rc1 =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" clientkey)
    in
    let rc2 =
      Sys.command
        (Printf.sprintf "ssh-keygen -t ed25519 -N '' -f %s -q" hostkey)
    in
    let contains hay needle =
      let hn = String.length hay and nn = String.length needle in
      let rec go i =
        i + nn <= hn && (String.sub hay i nn = needle || go (i + 1))
      in
      nn = 0 || go 0
    in
    let run_openssh port tag =
      let out_file = Filename.concat dir (tag ^ ".out") in
      let err_file = Filename.concat dir (tag ^ ".err") in
      let rc =
        Sys.command
          (Printf.sprintf
             "timeout 15 ssh -v -i %s -p %d -c aes128-gcm@openssh.com \
              -o KexAlgorithms=curve25519-sha256@libssh.org \
              -o StrictHostKeyChecking=no \
              -o UserKnownHostsFile=/dev/null -o BatchMode=yes \
              -o IdentitiesOnly=yes -o ConnectTimeout=10 \
              bear@127.0.0.1 echo-from-openssh > %s 2> %s"
             clientkey port out_file err_file)
      in
      let read_file f =
        try
          let ic = open_in_bin f in
          let s = really_input_string ic (in_channel_length ic) in
          close_in ic;
          s
        with _ -> ""
      in
      (rc, read_file out_file, read_file err_file)
    in
    let port, pid = start_server None in
    let rc, out, err = run_openssh port "interp" in
    report "ssh fallback openssh interp server"
      (rc1 = 0 && rc = 0 && out = "echo-from-openssh\n"
       && contains err "aes128-gcm@openssh.com"
       && contains err "curve25519-sha256@libssh.org" && wait_ok pid)
      (Printf.sprintf "rc=%d out=[%s]" rc out);
    (* ASM server program *)
    let probe = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind probe
      (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
    let aport =
      match Unix.getsockname probe with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close probe;
    let server_src =
      Printf.sprintf
        {|@const HOST = utf8:"127.0.0.1"
@const HK = utf8:"%s"
@const OUT = utf8:"srv-out\n"
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern sa_std_ssh_buffer_len(buffer: u64) -> u64
@extern sa_std_ssh_buffer_free(buffer: u64) -> i32
@extern sa_std_ssh_server_listen(&bind_addr: ptr, bind_addr_len: u64, port: u32, &hostkey_path: ptr, hostkey_path_len: u64, &out_bind: ptr) -> i32
@extern sa_std_ssh_server_bind_close(bind: ptr) -> i32
@extern sa_std_ssh_server_accept(bind: ptr, &out_session: ptr) -> i32
@extern sa_std_ssh_server_auth_next(session: ptr, &out_kind: ptr, &out_user: ptr, &out_secret: ptr, &out_state: ptr) -> i32
@extern sa_std_ssh_server_auth_accept(session: ptr) -> i32
@extern sa_std_ssh_server_channel_accept(session: ptr, &out_channel: ptr) -> i32
@extern sa_std_ssh_server_channel_exec(session: ptr, &out_kind: ptr, &out_command: ptr) -> i32
@extern sa_std_ssh_channel_write(channel: ptr, stream: u32, &data: ptr, data_len: u64, &out_written: ptr) -> i32
@extern sa_std_ssh_channel_send_exit(channel: ptr, exit_code: i32) -> i32
@extern sa_std_ssh_channel_close(channel: ptr) -> i32
@extern sa_std_ssh_server_session_close(session: ptr) -> i32
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    c = eq v, want
    br c -> L_Y, L_N
L_Y:
    !c
    return 1
L_N:
    !c
    return 0
@ffi_wrapper main() -> i32:
L_ENTRY:
    cnt = 0
    slot = alloc 128
    r = call @sa_std_ssh_server_listen(&HOST, 9, %d, &HK, %d, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    bind = load slot+0 as i64
    r = call @sa_std_ssh_server_accept(bind, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    sess = load slot+0 as i64
    jmp L_AUTH
L_AUTH:
    slot2 = alloc 64
    slot3 = alloc 64
    slot4 = alloc 64
    r = call @sa_std_ssh_server_auth_next(sess, &slot, &slot2, &slot3, &slot4)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    kind = load slot+0 as i64
    user = load slot2+0 as i64
    secret = load slot3+0 as i64
    state = load slot4+0 as i64
    r = call @sa_std_ssh_buffer_free(user)
    r = call @sa_std_ssh_buffer_free(secret)
    !user
    !secret
    !slot2
    !slot3
    !slot4
    is_pw = eq kind, 1
    br is_pw -> L_PW, L_PK
L_PW:
    !is_pw
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    jmp L_DONE_AUTH
L_PK:
    !is_pw
    r = call @sa_std_ssh_server_auth_accept(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    query = eq state, 0
    br query -> L_QUERY, L_DONE_AUTH
L_QUERY:
    !query
    !kind
    !state
    jmp L_AUTH
L_DONE_AUTH:
    !kind
    !state
    r = call @sa_std_ssh_server_channel_accept(sess, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    chan = load slot+0 as i64
    slot2 = alloc 64
    r = call @sa_std_ssh_server_channel_exec(sess, &slot, &slot2)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    kind = load slot+0 as i64
    c = call @chk(kind, 1)
    cnt = add cnt, c
    !c
    !kind
    cmd = load slot2+0 as i64
    r = call @sa_std_ssh_buffer_free(cmd)
    !cmd
    !slot2
    r = call @sa_std_ssh_channel_write(chan, 0, &OUT, 8, &slot)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    v = load slot+0 as i64
    c = call @chk(v, 8)
    cnt = add cnt, c
    !c
    !v
    r = call @sa_std_ssh_channel_send_exit(chan, 0)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    r = call @sa_std_ssh_channel_close(chan)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !chan
    r = call @sa_std_ssh_server_session_close(sess)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !sess
    r = call @sa_std_ssh_server_bind_close(bind)
    c = call @chk(r, 0)
    cnt = add cnt, c
    !c
    !bind
    !slot
    !r
    done = eq cnt, 15
    !cnt
    br done -> L_OK, L_BAD
L_OK:
    !done
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_BAD:
    !done
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}
        hostkey aport (String.length hostkey)
    in
    (* build server binary, run in background, drive with OpenSSH *)
    let server_bin =
      try
        let m = Compile.load_source ~filename:"<ssh-fallback-srv>" server_src in
        ignore (Compile.verify m);
        let spath = Filename.concat dir "server.s" in
        let opath = Filename.concat dir "server.o" in
        let bpath = Filename.concat dir "server.bin" in
        let oc = open_out spath in
        output_string oc (Emit_asm.emit_asm m);
        close_out oc;
        let build =
          Sys.command
            (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath
               opath)
        in
        if build = 0 then Some bpath else None
      with _ -> None
    in
    (match server_bin with
     | None -> report "ssh fallback openssh asm server" false "build failed"
     | Some bpath ->
         flush_all ();
         (match Unix.fork () with
          | 0 ->
              ignore (Unix.alarm 30);
              Unix.execv bpath [| bpath |]
          | pid ->
              Unix.sleepf 0.5;
              let rc, out, err = run_openssh aport "asm" in
              let server_ok = wait_ok pid in
              report "ssh fallback openssh asm server"
                (rc2 = 0 && rc = 0 && out = "srv-out\n"
                 && contains err "aes128-gcm@openssh.com"
                 && contains err "curve25519-sha256@libssh.org"
                 && server_ok)
                (Printf.sprintf "rc=%d out=[%s] server_ok=%b" rc out
                   server_ok)))
  end
  else begin
    incr skipped;
    Printf.printf "skip ssh fallback openssh (no openssh)\n%!"
  end

(* sa_keyring interp dlopen libsecret (sci sa_crypto_keyring.zig).
   This machine has no libsecret and tests must never touch a real
   keyring, so a fake libsecret fixture (in-memory map, GError
   injection on key "boom" / collection "badcol", schema and attr
   checks) is compiled to a temp dir and injected via
   SA_KEYRING_LIB.  ASM keeps the probe surface: small_src in the
   ASM e2e table still expects available=0 / unsupported=8. *)
let test_keyring () =
  let dir =
    let b = Filename.temp_file "keyringfake" "" in
    (try Sys.remove b with _ -> ());
    Unix.mkdir b 0o755;
    b
  in
  let c_path = Filename.concat dir "fake_secret.c" in
  let so_path = Filename.concat dir "libsecret-1.so.0" in
  let oc = open_out c_path in
  output_string oc
    "#include <stdarg.h>\n\
     #include <stdlib.h>\n\
     #include <string.h>\n\
     typedef struct { unsigned int domain; int code; const char *message; } GError;\n\
     typedef struct { const char *name; int type_; } Attr;\n\
     typedef struct { const char *name; int flags; Attr attributes[32];\n\
       int reserved; void *r1,*r2,*r3,*r4,*r5,*r6,*r7; } Schema;\n\
     static char *keys[64]; static char *vals[64]; static int n = 0;\n\
     static void set_err(GError **err) {\n\
       *err = malloc(sizeof(GError));\n\
       (*err)->domain = 1; (*err)->code = 1; (*err)->message = \"boom\"; }\n\
     static int schema_ok(const Schema *s) {\n\
       return s && strcmp(s->name, \"org.sa.std.Keyring\") == 0\n\
         && s->flags == 2 && s->attributes[0].name\n\
         && strcmp(s->attributes[0].name, \"key\") == 0; }\n\
     static const char *attr_key(va_list ap) {\n\
       const char *name = va_arg(ap, const char *);\n\
       const char *value = va_arg(ap, const char *);\n\
       if (!name || strcmp(name, \"key\") != 0) return NULL;\n\
       return value; }\n\
     int secret_password_store_sync(const Schema *s, const char *collection,\n\
       const char *label, const char *password, void *cancellable,\n\
       GError **err, ...) {\n\
       va_list ap; const char *k; int i;\n\
       (void)cancellable;\n\
       va_start(ap, err); k = attr_key(ap); va_end(ap);\n\
       if (!schema_ok(s) || !k || strcmp(k, label) != 0\n\
           || strcmp(collection, \"badcol\") == 0\n\
           || strcmp(k, \"boom\") == 0) { set_err(err); return 0; }\n\
       for (i = 0; i < n; i++) if (strcmp(keys[i], k) == 0) {\n\
         free(vals[i]); vals[i] = strdup(password); return 1; }\n\
       keys[n] = strdup(k); vals[n] = strdup(password); n++; return 1; }\n\
     char *secret_password_lookup_sync(const Schema *s, void *cancellable,\n\
       GError **err, ...) {\n\
       va_list ap; const char *k; int i;\n\
       (void)cancellable;\n\
       va_start(ap, err); k = attr_key(ap); va_end(ap);\n\
       if (!schema_ok(s) || !k || strcmp(k, \"boom\") == 0) {\n\
         set_err(err); return NULL; }\n\
       for (i = 0; i < n; i++)\n\
         if (strcmp(keys[i], k) == 0) return strdup(vals[i]);\n\
       return NULL; }\n\
     int secret_password_clear_sync(const Schema *s, void *cancellable,\n\
       GError **err, ...) {\n\
       va_list ap; const char *k; int i;\n\
       (void)cancellable;\n\
       va_start(ap, err); k = attr_key(ap); va_end(ap);\n\
       if (!schema_ok(s) || !k || strcmp(k, \"boom\") == 0) {\n\
         set_err(err); return 0; }\n\
       for (i = 0; i < n; i++) if (strcmp(keys[i], k) == 0) {\n\
         free(keys[i]); free(vals[i]); n--;\n\
         keys[i] = keys[n]; vals[i] = vals[n]; return 1; }\n\
       return 0; }\n\
     void g_error_free(GError *err) { free(err); }\n\
     void g_free(void *p) { free(p); }\n";
  close_out oc;
  let built =
    Sys.command
      (Printf.sprintf "cc -shared -fPIC -o %s %s 2>/dev/null" so_path c_path)
    = 0
  in
  if not built then begin
    incr skipped;
    Printf.printf "skip keyring fake libsecret build\n%!"
  end
  else begin
    let src =
      prog
        "@extern sa_keyring_available() -> u32\n\
         @extern sa_keyring_set(&col: ptr, col_len: u64, &key: ptr, key_len: u64, &secret: ptr, secret_len: u64) -> i32\n\
         @extern sa_keyring_get(&key: ptr, key_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32\n\
         @extern sa_keyring_remove(&key: ptr, key_len: u64) -> i32\n\
         @const PW = utf8:\"secret\"\n\
         @const PW2 = utf8:\"pw\"\n\
         @const KEY = utf8:\"k1\"\n\
         @const MISS = utf8:\"zz\"\n\
         @const BOOM = utf8:\"boom\"\n\
         @const COL = utf8:\"session\"\n\
         @const BADCOL = utf8:\"badcol\"\n\
         @chk(v: i64, want: i64) -> i64:\n\
         L_E:\n\
         \    ok = eq v, want\n\
         \    !v\n\
         \    !want\n\
         \    br ok -> L_Y, L_N\n\
         L_Y:\n\
         \    !ok\n\
         \    return 1\n\
         L_N:\n\
         \    !ok\n\
         \    return 0\n\
         @main() -> i32:\n\
         L_E:\n\
         \    cnt = 0 as i64\n\
         \    buf = stack_alloc 128\n\
         \    slot = stack_alloc 8\n\
         \    v = call @sa_keyring_available()\n\
         \    c = call @chk(v, 1)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_set(&COL, 7, &KEY, 2, &PW, 6)\n\
         \    c = call @chk(v, 0)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_get(&KEY, 2, &buf, 128, &slot)\n\
         \    c = call @chk(v, 0)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = load slot+0 as u64\n\
         \    c = call @chk(v, 6)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = load buf+0 as u8\n\
         \    c = call @chk(v, 115)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = load buf+5 as u8\n\
         \    c = call @chk(v, 116)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_get(&MISS, 2, &buf, 128, &slot)\n\
         \    c = call @chk(v, 3)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = load slot+0 as u64\n\
         \    c = call @chk(v, 0)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_get(&KEY, 2, &buf, 3, &slot)\n\
         \    c = call @chk(v, 9)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = load slot+0 as u64\n\
         \    c = call @chk(v, 6)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_set(&COL, 0, &MISS, 2, &PW2, 2)\n\
         \    c = call @chk(v, 0)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_set(&COL, 7, &BOOM, 4, &PW, 6)\n\
         \    c = call @chk(v, 6)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_get(&BOOM, 4, &buf, 128, &slot)\n\
         \    c = call @chk(v, 6)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_remove(&BOOM, 4)\n\
         \    c = call @chk(v, 6)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_set(&BADCOL, 6, &KEY, 2, &PW, 6)\n\
         \    c = call @chk(v, 6)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_remove(&KEY, 2)\n\
         \    c = call @chk(v, 0)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_remove(&KEY, 2)\n\
         \    c = call @chk(v, 3)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_remove(&KEY, 0)\n\
         \    c = call @chk(v, 1)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_set(&COL, 7, &KEY, 0, &PW, 6)\n\
         \    c = call @chk(v, 1)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = call @sa_keyring_set(&COL, 7, &KEY, 2, &PW, 6)\n\
         \    c = call @chk(v, 0)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    neg = sub 0, 1\n\
         \    v = call @sa_keyring_get(&KEY, 2, &buf, neg, &slot)\n\
         \    c = call @chk(v, 0)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    v = load slot+0 as i64\n\
         \    c = call @chk(v, 6)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    !neg\n\
         \    store slot+0, 0 as i64\n\
         \    zp = load slot+0 as ptr\n\
         \    v = call @sa_keyring_set(&zp, 3, &KEY, 2, &PW, 6)\n\
         \    c = call @chk(v, 5)\n\
         \    cnt = add cnt, c\n\
         \    !c\n\
         \    !v\n\
         \    !zp\n\
         \    ok = eq cnt, 23\n\
         \    !cnt\n\
         \    !buf\n\
         \    !slot\n\
         \    br ok -> L_Y, L_N\n\
         L_Y:\n\
         \    !ok\n\
         \    call @sa_print_bytes(&OK_MSG, 3)\n\
         \    return 0\n\
         L_N:\n\
         \    !ok\n\
         \    call @sa_print_bytes(&ERR_MSG, 4)\n\
         \    return 1\n"
    in
    Unix.putenv "SA_KEYRING_LIB" so_path;
    expect_run "keyring interp dlopen fake libsecret" src 0 "ok\n";
    Unix.putenv "SA_KEYRING_LIB" "/nonexistent-bear-libsecret.so";
    (* Path change reloads: absent library (real one may be installed). *)
    expect_run "keyring interp absent after fixture"
      (prog
         "@extern sa_keyring_available() -> u32\n\
          @main() -> i32:\n\
          L_E:\n\
          \    v = call @sa_keyring_available()\n\
          \    return v\n")
      0 "";
    Unix.putenv "SA_KEYRING_LIB" ""
  end

let test_shaped_profile () =
  let module SP = Shaped_profile in
  let eff_of doc =
    match SP.resolve doc with SP.Resolved e -> Some e | SP.Failed _ -> None
  in
  let chrome = eff_of "{\"preset\":\"chrome\"}" in
  let go = eff_of "{\"preset\":\"go\"}" in
  let vectors =
    [ SP.check "" = 0;
      SP.check "{}" = 0;
      SP.check "  " = -22;
      SP.check "{" = -22;
      SP.check "[]" = -22;
      SP.check "{\"nope\":1}" = -22;
      SP.check "{\"preset\":1}" = -22;
      SP.check "{\"preset\":\"Chrome\"}" = -22;
      SP.check "{\"alpn\":\"h2\"}" = -22;
      SP.check "{\"ciphersuites\":[]}" = -22;
      SP.check "{\"grease\":true}" = -1;
      SP.check "{\"grease\":true,\"preset\":\"nope\"}" = -1;
      SP.check "{\"grease\":null}" = -22;
      SP.check "{\"preset\":null}" = 0;
      SP.check "{\"min_version\":\"TLS1.3\"}" = -22;
      SP.check "{\"min_version\":\"1.2\",\"max_version\":\"1.3\"}" = 0;
      SP.check "{\"ca_file\":\"a\",\"ca_pem\":\"b\"}" = -22;
      SP.check "{\"sni\":\"\"}" = -22;
      SP.check "{\"verify_host\":\"\"}" = -22;
      SP.check "{\"cert_file\":\"a\"}" = -22;
      SP.check "{\"cert_file\":\"a\",\"key_file\":\"b\"}" = 0;
      SP.check "{\"session\":\"!!!\"}" = -22;
      SP.check "{\"session\":\"\"}" = -22;
      SP.check "{\"session\":\"aGVsbG8=\"}" = 0;
      SP.check "{\"insecure_skip_verify\":true}" = 0;
      SP.validate_alpn_wire [ "h2"; "http/1.1" ] = 0;
      SP.validate_alpn_wire [ "" ] = -22;
      SP.validate_alpn_wire [ String.make 256 'a' ] = -22;
      (match chrome with
       | Some e ->
           e.e_alpn = [ "h2"; "http/1.1" ]
           && e.e_ciphersuites = Some SP.tls13_suites
           && e.e_groups = Some "X25519:P-256:P-384"
           && e.e_sigalgs = Some SP.browser_sigalgs
       | None -> false);
      (match go with Some e -> e.e_alpn = [] | None -> false);
      (match eff_of "{\"preset\":\"bun\"}" with
       | Some e ->
           e.e_bun && e.e_alpn = [ "http/1.1" ]
           && e.e_groups = Some "X25519MLKEM768:X25519:P-256:P-384"
       | None -> false);
      (match chrome with Some e -> not e.e_bun | None -> false);
      (match eff_of "{\"preset\":\"chrome\",\"alpn\":[]}" with
       | Some e -> e.e_alpn = []
       | None -> false) ]
  in
  check "shaped profile descriptor vectors"
    (List.for_all (fun b -> b) vectors);
  (* pre-dial rejection through the extern surface: validation must
     fire before any dial to 127.0.0.1:1 *)
  let prof_src doc want =
    let esc =
      String.concat ""
        (List.map
           (fun c ->
             if c = '"' then "\\\"" else if c = '\\' then "\\\\"
             else String.make 1 c)
           (List.init (String.length doc) (String.get doc)))
    in
    prog
      (Printf.sprintf
         "@const HOST = utf8:\"127.0.0.1\"\n\
          @const PROF = utf8:\"%s\"\n\
          @extern sa_std_tls_shaped_connect(&h: ptr, hl: u64, port: u32, \
          &p: ptr, pl: u64, &out: ptr) -> i32\n\
          @main() -> i32:\n\
          L_E:\n\
          \    slot = stack_alloc 8\n\
          \    store slot+0, 77 as i64\n\
          \    r = call @sa_std_tls_shaped_connect(&HOST, 9, 1, &PROF, %d, \
          &slot)\n\
          \    v = load slot+0 as i64\n\
          \    ok = eq r, %d\n\
          \    ok2 = eq v, 0\n\
          \    both = and ok, ok2\n\
          \    !r\n\
          \    !v\n\
          \    !ok\n\
          \    !ok2\n\
          \    !slot\n\
          \    br both -> L_Y, L_N\n\
          L_Y:\n\
          \    !both\n\
          \    call @sa_print_bytes(&OK_MSG, 3)\n\
          \    return 0\n\
          L_N:\n\
          \    !both\n\
          \    call @sa_print_bytes(&ERR_MSG, 4)\n\
          \    return 1\n"
         esc (String.length doc) want)
  in
  List.iter
    (fun (name, doc, want) ->
      expect_run name (prof_src doc want) 0 "ok\n")
    [ ("shaped connect unknown key pre-dial", "{\"nope\":1}", -22);
      ("shaped connect grease pre-dial", "{\"grease\":true}", -1);
      ("shaped connect bad session pre-dial",
       "{\"session\":\"!!!not-base64!!!\"}", -22);
      ("shaped connect whitespace profile", " ", -22);
      ("shaped connect cert pair missing files",
       "{\"cert_file\":\"a\",\"key_file\":\"b\"}", -5);
      ("shaped connect cert path too long",
       Printf.sprintf "{\"cert_file\":\"%s\",\"key_file\":\"b\"}"
         (String.make 5000 'a'),
       -5);
      ("shaped connect valid session unsupported",
       "{\"session\":\"aGVsbG8=\"}", -1);
      ("shaped connect max_version 1.2 unsupported",
       "{\"max_version\":\"1.2\"}", -1);
      ("shaped connect ca_pem garbage", "{\"ca_pem\":\"junk\"}", -22);
      ("shaped connect alpn string rejected", "{\"alpn\":\"h2\"}", -22) ]


let test_tree_sitter () =
  let dir =
    let b = Filename.temp_file "tsfake" "" in
    (try Sys.remove b with _ -> ());
    Unix.mkdir b 0o755;
    b
  in
  let c_path = Filename.concat dir "fake_ts.c" in
  let oc = open_out c_path in
  output_string oc {|/* Fake libtree-sitter core + grammar fixture for batch-A+B tests,
 * modelled on the fake libsecret fixture in test/test_sci.ml
 * (test_keyring): compiled to a temp dir at test time and injected
 * through SA_TREE_SITTER_DIR, so tests never need (or touch) a real
 * tree-sitter install.  This machine has no libtree-sitter; the
 * fixture is how the dlopen path gets exercised at all.
 *
 * Build (test harness does this; see README test plan):
 *   cc -shared -fPIC -o $DIR/libtree-sitter.so fake_libtree_sitter.c
 *   cc -shared -fPIC -DFAKE_GRAMMAR -o $DIR/libtree-sitter-typescript.so \
 *      fake_libtree_sitter.c
 *   cc -shared -fPIC -DFAKE_GRAMMAR -DFAKE_ABI=12 \
 *      -o $DIR/libtree-sitter-oldabi.so fake_libtree_sitter.c
 * Then SA_TREE_SITTER_DIR=$DIR.  Grammar symbol name must match the
 * file: tree_sitter_typescript / tree_sitter_oldabi -- rename via
 * -DFAKE_LANG=oldabi if the harness wants both from one source.
 *
 * The fake tree is canned and deterministic, shaped like parsing
 *   function add(a) { return a; }
 * regardless of the actual source (byte ranges are clamped to the
 * source length; node_text therefore slices the real source at
 * canned offsets -- tests should use a source at least 29 bytes and
 * assert on types/counts/sexp, or use exactly the canned source
 * when asserting text).  Special cases:
 *   - source containing "!!"  -> root has_error=1 and a MISSING
 *     child appears (is_missing=1, zero-width at end of root);
 *   - parse with no language  -> NULL (drives ERR_INVALID);
 *   - language ABI = FAKE_ABI (default 14; 12 drives the
 *     ERR_UNSUPPORTED ABI gate in parser_set_language / query_new).
 * Batch B additions (query / cursor / tree_edit / incremental):
 *   - ts_query_new is a crude scanner, not a query compiler:
 *     source containing "missing_node_type" fails with kind 2
 *     (node type) at that offset, "bad_field" kind 3, "bad_capture"
 *     kind 4; unbalanced parentheses fail kind 1 (syntax).  Otherwise
 *     pattern_count = number of top-level '(' groups and capture
 *     names are the distinct @name tokens in first-seen order
 *     (max 8, names truncated to 31 chars).
 *   - a cursor yields exactly one match (pattern 0) whose single
 *     capture (index 0, present iff the query has a capture) is the
 *     first "identifier" node in the exec subtree -- "add" in the
 *     canned tree -- then exhausts.  exec re-arms it.
 *   - ts_tree_edit records the edit; a following parse_string with
 *     that tree as old_tree shifts the canned identifier's end byte
 *     by (new_end_byte - old_end_byte), clamped, so tests can see
 *     the edit took effect (and that old/new were not swapped).
 *     An edit whose row-0 point columns disagree with its bytes
 *     marks the incremental tree has_error=1, so point field order
 *     is observable too.  Parsing incrementally without an edit is
 *     allowed and shifts nothing, like the real core.
 *   - build with -DFAKE_OMIT_TREE_EDIT to omit ts_tree_edit: the
 *     stub must then report available=0 (all 33 symbols required),
 *     proving batch B's all-or-nothing symbol set.
 *
 * Fidelity limits: this validates our stub/interp wiring (dlopen,
 * dlsym, registries, status codes, out slots, copyOut), not real
 * grammar behaviour.  Node identity is the node struct pointer;
 * context[] is zeroed.  Points are computed from the stored source
 * by scanning for '\n', column in bytes, like the real core.
 */

#define _GNU_SOURCE
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
  uint32_t context[4];
  const void *id;
  const void *tree;
} TSNode;

typedef struct {
  uint32_t row;
  uint32_t column;
} TSPoint;

typedef struct {
  TSNode node;
  uint32_t index;
} TSQueryCapture;

typedef struct {
  uint32_t id;
  uint16_t pattern_index;
  uint16_t capture_count;
  const TSQueryCapture *captures;
} TSQueryMatch;

typedef struct {
  uint32_t start_byte;
  uint32_t old_end_byte;
  uint32_t new_end_byte;
  TSPoint start_point;
  TSPoint old_end_point;
  TSPoint new_end_point;
} TSInputEdit;

#ifndef FAKE_ABI
#define FAKE_ABI 14
#endif

#ifdef FAKE_GRAMMAR

/* ---- grammar side: one language object, ABI version in-band ---- */
static const uint32_t fake_lang_abi = FAKE_ABI;

#ifndef FAKE_LANG
#define FAKE_LANG typescript
#endif
#define CAT_(a, b) a##b
#define CAT(a, b) CAT_(a, b)
const void *CAT(tree_sitter_, FAKE_LANG)(void) { return &fake_lang_abi; }

#else /* core side */

struct fake_node {
  const char *type;
  uint32_t start, end;
  int named, missing, has_error;
  const char *field; /* field name in parent, or NULL */
  struct fake_node *parent;
  struct fake_node *children[8];
  uint32_t child_count;
};

struct fake_tree {
  char *source;
  uint32_t source_len;
  struct fake_node *root;
  struct fake_node pool[16];
  int pool_used;
  int edited;     /* ts_tree_edit was called on this tree */
  int edit_bad;   /* row-0 point columns disagreed with bytes */
  int64_t edit_delta; /* new_end_byte - old_end_byte */
};

struct fake_parser {
  const void *lang;
};

static struct fake_node *new_node(struct fake_tree *t, const char *type,
                                  uint32_t start, uint32_t end, int named,
                                  const char *field,
                                  struct fake_node *parent)
{
  struct fake_node *n = &t->pool[t->pool_used++];
  memset(n, 0, sizeof(*n));
  n->type = type;
  n->start = start > t->source_len ? t->source_len : start;
  n->end = end > t->source_len ? t->source_len : end;
  if (n->end < n->start) n->end = n->start;
  n->named = named;
  n->field = field;
  n->parent = parent;
  if (parent) parent->children[parent->child_count++] = n;
  return n;
}

static TSNode wrap(const struct fake_tree *t, const struct fake_node *n)
{
  TSNode r;
  memset(&r, 0, sizeof(r));
  r.id = n;
  r.tree = t;
  return r;
}

static const struct fake_node *unwrap(TSNode n)
{
  return (const struct fake_node *)n.id;
}

void *ts_parser_new(void) { return calloc(1, sizeof(struct fake_parser)); }
void ts_parser_delete(void *p) { free(p); }

int ts_parser_set_language(void *p, const void *lang)
{
  ((struct fake_parser *)p)->lang = lang;
  return lang != NULL;
}

uint32_t ts_language_version(const void *lang)
{
  return lang ? *(const uint32_t *)lang : 0;
}

void *ts_parser_parse_string(void *p, const void *old_tree,
                             const char *src, uint32_t len)
{
  struct fake_tree *t;
  struct fake_node *root, *fn, *body, *idn;
  const struct fake_tree *old = old_tree;
  int bad;
  if (!((struct fake_parser *)p)->lang) return NULL;
  t = calloc(1, sizeof(*t));
  if (!t) return NULL;
  t->source = malloc(len ? len : 1);
  memcpy(t->source, src, len);
  t->source_len = len;
  bad = len >= 2 && memmem(src, len, "!!", 2) != NULL;
  /* program[0,len) > function_declaration[0,29) >
   *   "function"[0,8) name:identifier[9,12) parameters[12,15)
   *   body:statement_block[16,29) > return_statement[18,27) */
  root = new_node(t, "program", 0, len, 1, NULL, NULL);
  root->has_error = bad || (old && old->edit_bad);
  fn = new_node(t, "function_declaration", 0, 29, 1, NULL, root);
  new_node(t, "function", 0, 8, 0, NULL, fn);
  idn = new_node(t, "identifier", 9, 12, 1, "name", fn);
  if (old && old->edited) {
    int64_t end = (int64_t)idn->end + old->edit_delta;
    if (end < (int64_t)idn->start) end = idn->start;
    if (end > (int64_t)len) end = len;
    idn->end = (uint32_t)end;
  }
  new_node(t, "formal_parameters", 12, 15, 1, "parameters", fn);
  body = new_node(t, "statement_block", 16, 29, 1, "body", fn);
  new_node(t, "return_statement", 18, 27, 1, NULL, body);
  if (bad) {
    struct fake_node *m = new_node(t, "}", len, len, 0, NULL, root);
    m->missing = 1;
  }
  t->root = root;
  return t;
}

void ts_tree_delete(void *tree)
{
  struct fake_tree *t = tree;
  if (!t) return;
  free(t->source);
  free(t);
}

TSNode ts_tree_root_node(const void *tree)
{
  const struct fake_tree *t = tree;
  return wrap(t, t->root);
}

char *ts_node_string(TSNode n)
{
  (void)n;
  return strdup("(program (function_declaration "
                "name: (identifier) parameters: (formal_parameters) "
                "body: (statement_block (return_statement))))");
}

const char *ts_node_type(TSNode n) { return unwrap(n)->type; }
int ts_node_is_null(TSNode n) { return n.id == NULL; }
uint32_t ts_node_child_count(TSNode n) { return unwrap(n)->child_count; }

uint32_t ts_node_named_child_count(TSNode n)
{
  const struct fake_node *node = unwrap(n);
  uint32_t i, c = 0;
  for (i = 0; i < node->child_count; i++)
    if (node->children[i]->named) c++;
  return c;
}

TSNode ts_node_child(TSNode n, uint32_t i)
{
  const struct fake_node *node = unwrap(n);
  if (i >= node->child_count) return wrap(n.tree, NULL);
  return wrap(n.tree, node->children[i]);
}

TSNode ts_node_named_child(TSNode n, uint32_t i)
{
  const struct fake_node *node = unwrap(n);
  uint32_t j;
  for (j = 0; j < node->child_count; j++) {
    if (!node->children[j]->named) continue;
    if (i == 0) return wrap(n.tree, node->children[j]);
    i--;
  }
  return wrap(n.tree, NULL);
}

TSNode ts_node_child_by_field_name(TSNode n, const char *field,
                                   uint32_t len)
{
  const struct fake_node *node = unwrap(n);
  uint32_t i;
  for (i = 0; i < node->child_count; i++) {
    const char *f = node->children[i]->field;
    if (f && strlen(f) == len && memcmp(f, field, len) == 0)
      return wrap(n.tree, node->children[i]);
  }
  return wrap(n.tree, NULL);
}

uint32_t ts_node_start_byte(TSNode n) { return unwrap(n)->start; }
uint32_t ts_node_end_byte(TSNode n) { return unwrap(n)->end; }

TSNode ts_node_parent(TSNode n)
{
  return wrap(n.tree, unwrap(n)->parent);
}

int ts_node_is_named(TSNode n) { return unwrap(n)->named; }
int ts_node_is_missing(TSNode n) { return unwrap(n)->missing; }

int ts_node_has_error(TSNode n)
{
  const struct fake_node *node = unwrap(n);
  uint32_t i;
  if (node->has_error || node->missing) return 1;
  for (i = 0; i < node->child_count; i++)
    if (ts_node_has_error(wrap(n.tree, node->children[i]))) return 1;
  return 0;
}

static TSPoint point_at(TSNode n, uint32_t byte)
{
  const struct fake_tree *t = n.tree;
  TSPoint pt = {0, 0};
  uint32_t i;
  for (i = 0; i < byte && i < t->source_len; i++) {
    if (t->source[i] == '\n') {
      pt.row++;
      pt.column = 0;
    } else {
      pt.column++;
    }
  }
  return pt;
}

TSPoint ts_node_start_point(TSNode n)
{
  return point_at(n, unwrap(n)->start);
}

TSPoint ts_node_end_point(TSNode n)
{
  return point_at(n, unwrap(n)->end);
}


/* ---- batch B: query / cursor / tree_edit ---- */

struct fake_query {
  char *src;
  uint32_t pattern_count;
  char captures[8][32];
  uint32_t capture_count;
};

static int query_fail(const char *src, uint32_t len, const char *needle,
                      uint32_t kind, uint32_t *err_offset,
                      uint32_t *err_kind)
{
  const char *hit = memmem(src, len, needle, strlen(needle));
  if (!hit) return 0;
  *err_offset = (uint32_t)(hit - src);
  *err_kind = kind;
  return 1;
}

void *ts_query_new(const void *lang, const char *src, uint32_t len,
                   uint32_t *err_offset, uint32_t *err_kind)
{
  struct fake_query *q;
  uint32_t i;
  int depth = 0;
  (void)lang;
  *err_offset = 0;
  *err_kind = 0;
  if (query_fail(src, len, "missing_node_type", 2, err_offset, err_kind) ||
      query_fail(src, len, "bad_field", 3, err_offset, err_kind) ||
      query_fail(src, len, "bad_capture", 4, err_offset, err_kind))
    return NULL;
  q = calloc(1, sizeof(*q));
  if (!q) return NULL;
  q->src = malloc(len ? len : 1);
  if (!q->src) {
    free(q);
    return NULL;
  }
  memcpy(q->src, src, len);
  for (i = 0; i < len; i++) {
    char ch = src[i];
    if (ch == '(') {
      if (depth == 0) q->pattern_count++;
      depth++;
    } else if (ch == ')') {
      depth--;
      if (depth < 0) {
        *err_offset = i;
        *err_kind = 1;
        free(q->src);
        free(q);
        return NULL;
      }
    } else if (ch == '@' && i + 1 < len &&
               ((src[i + 1] >= 'a' && src[i + 1] <= 'z') ||
                src[i + 1] == '_')) {
      char name[32];
      uint32_t n = 0, j;
      int seen = 0;
      i++;
      while (i < len && n < sizeof(name) - 1 &&
             ((src[i] >= 'a' && src[i] <= 'z') ||
              (src[i] >= '0' && src[i] <= '9') || src[i] == '_'))
        name[n++] = src[i++];
      i--; /* outer loop re-advances */
      name[n] = '\0';
      for (j = 0; j < q->capture_count; j++)
        if (strcmp(q->captures[j], name) == 0) seen = 1;
      if (!seen && q->capture_count < 8)
        strcpy(q->captures[q->capture_count++], name);
    }
  }
  if (depth != 0) {
    *err_offset = len;
    *err_kind = 1;
    free(q->src);
    free(q);
    return NULL;
  }
  return q;
}

void ts_query_delete(void *query)
{
  struct fake_query *q = query;
  if (!q) return;
  free(q->src);
  free(q);
}

uint32_t ts_query_pattern_count(const void *query)
{
  return ((const struct fake_query *)query)->pattern_count;
}

uint32_t ts_query_capture_count(const void *query)
{
  return ((const struct fake_query *)query)->capture_count;
}

const char *ts_query_capture_name_for_id(const void *query, uint32_t index,
                                         uint32_t *len)
{
  const struct fake_query *q = query;
  if (index >= q->capture_count) return NULL;
  *len = (uint32_t)strlen(q->captures[index]);
  return q->captures[index];
}

struct fake_cursor {
  const struct fake_query *query;
  TSNode root;
  int stage; /* 0 = match pending, 1 = exhausted */
  TSQueryCapture caps[1];
};

void *ts_query_cursor_new(void)
{
  return calloc(1, sizeof(struct fake_cursor));
}

void ts_query_cursor_delete(void *cursor) { free(cursor); }

void ts_query_cursor_exec(void *cursor, const void *query, TSNode node)
{
  struct fake_cursor *c = cursor;
  c->query = query;
  c->root = node;
  c->stage = 0;
}

static const struct fake_node *find_identifier(const struct fake_node *n)
{
  uint32_t i;
  if (!n) return NULL;
  if (strcmp(n->type, "identifier") == 0) return n;
  for (i = 0; i < n->child_count; i++) {
    const struct fake_node *hit = find_identifier(n->children[i]);
    if (hit) return hit;
  }
  return NULL;
}

int ts_query_cursor_next_match(void *cursor, TSQueryMatch *match)
{
  struct fake_cursor *c = cursor;
  const struct fake_node *idn;
  if (!c->query || c->stage != 0) return 0;
  c->stage = 1;
  match->id = 1;
  match->pattern_index = 0;
  idn = find_identifier(unwrap(c->root));
  if (c->query->capture_count > 0 && idn) {
    c->caps[0].node = wrap(c->root.tree, idn);
    c->caps[0].index = 0;
    match->capture_count = 1;
    match->captures = c->caps;
  } else {
    match->capture_count = 0;
    match->captures = NULL;
  }
  return 1;
}

#ifndef FAKE_OMIT_TREE_EDIT
void ts_tree_edit(void *tree, const TSInputEdit *edit)
{
  struct fake_tree *t = tree;
  t->edited = 1;
  t->edit_delta =
      (int64_t)edit->new_end_byte - (int64_t)edit->old_end_byte;
  t->edit_bad =
      (edit->start_point.row == 0 &&
       edit->start_point.column != edit->start_byte) ||
      (edit->old_end_point.row == 0 &&
       edit->old_end_point.column != edit->old_end_byte) ||
      (edit->new_end_point.row == 0 &&
       edit->new_end_point.column != edit->new_end_byte);
}
#endif /* FAKE_OMIT_TREE_EDIT */

#endif /* FAKE_GRAMMAR */
|};
  close_out oc;
  let build args out =
    Sys.command
      (Printf.sprintf "cc -shared -fPIC %s -o %s/%s %s 2>/dev/null" args dir
         out c_path)
    = 0
  in
  let built =
    build "" "libtree-sitter.so"
    && build "-DFAKE_GRAMMAR" "libtree-sitter-typescript.so"
    && build "-DFAKE_GRAMMAR -DFAKE_ABI=12 -DFAKE_LANG=oldabi"
         "libtree-sitter-oldabi.so"
  in
  if not built then begin
    incr skipped;
    Printf.printf "skip tree-sitter fake lib build\n%!"
  end
  else begin
    Unix.putenv "SA_TREE_SITTER_DIR" dir;
    expect_run "tree-sitter interp dlopen fake lib" (prog {|@extern sa_ts_available() -> u32
@extern sa_ts_parser_new(&out: ptr) -> i32
@extern sa_ts_parser_free(h: u64) -> i32
@extern sa_ts_parser_set_language(h: u64, &name: ptr, n: u64) -> i32
@extern sa_ts_parse(h: u64, &src: ptr, n: u64, &out: ptr) -> i32
@extern sa_ts_tree_free(h: u64) -> i32
@extern sa_ts_tree_root(h: u64, &out: ptr) -> i32
@extern sa_ts_tree_sexp(h: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_ts_node_free(h: u64) -> i32
@extern sa_ts_node_type(h: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_ts_node_text(h: u64, &buf: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_ts_node_byte_range(h: u64, &a: ptr, &b: ptr) -> i32
@extern sa_ts_node_child_count(h: u64, &out: ptr) -> i32
@extern sa_ts_node_named_child_count(h: u64, &out: ptr) -> i32
@extern sa_ts_node_child(h: u64, i: u32, named: u32, &out: ptr) -> i32
@extern sa_ts_node_child_by_field(h: u64, &f: ptr, n: u64, &out: ptr) -> i32
@extern sa_ts_node_parent(h: u64, &out: ptr) -> i32
@extern sa_ts_node_is_named(h: u64, &out: ptr) -> i32
@extern sa_ts_node_is_missing(h: u64, &out: ptr) -> i32
@extern sa_ts_node_has_error(h: u64, &out: ptr) -> i32
@extern sa_ts_node_start_point(h: u64, &a: ptr, &b: ptr) -> i32
@extern sa_ts_node_end_point(h: u64, &a: ptr, &b: ptr) -> i32
@extern sa_ts_query_new(&lang: ptr, n: u64, &src: ptr, m: u64, &out: ptr, &eo: ptr, &ek: ptr) -> i32
@extern sa_ts_query_free(h: u64) -> i32
@extern sa_ts_query_pattern_count(h: u64, &out: ptr) -> i32
@extern sa_ts_query_capture_count(h: u64, &out: ptr) -> i32
@extern sa_ts_query_capture_name(h: u64, i: u32, &buf: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_ts_query_cursor_new(&out: ptr) -> i32
@extern sa_ts_query_cursor_free(h: u64) -> i32
@extern sa_ts_query_exec(c: u64, q: u64, n: u64) -> i32
@extern sa_ts_query_next_match(c: u64, &has: ptr, &pat: ptr, &caps: ptr) -> i32
@extern sa_ts_query_match_capture(c: u64, i: u32, &out: ptr, &cap: ptr) -> i32
@extern sa_ts_tree_edit(h: u64, a: u32, b: u32, c: u32, d: u32, e: u32, f: u32, g: u32, i: u32, j: u32) -> i32
@extern sa_ts_parse_incremental(h: u64, old: u64, &src: ptr, n: u64, &out: ptr) -> i32
@const LANG = utf8:"typescript"
@const COBOL = utf8:"cobol"
@const OLD = utf8:"oldabi"
@const BAD = utf8:"bad-name!"
@const SRC = utf8:"function add(a) { return a; }"
@const BADSRC = utf8:"function add(a) { return a; } !!"
@const FIELD = utf8:"name"
@const NOFIELD = utf8:"zzz"
@const QSRC = utf8:"(function_declaration name: (identifier) @func_name)"
@const BADQ = utf8:"(missing_node_type) @x"
@const SYNTAXQ = utf8:"((("
@const SRC2 = utf8:"function addd(a) { return a; }"
@chk(v: i64, want: i64) -> i64:
L_E:
    ok = eq v, want
    !v
    !want
    br ok -> L_Y, L_N
L_Y:
    !ok
    return 1
L_N:
    !ok
    return 0
@chknz(v: i64) -> i64:
L_E:
    ok = ne v, 0
    !v
    br ok -> L_Y, L_N
L_Y:
    !ok
    return 1
L_N:
    !ok
    return 0
@main() -> i32:
L_E:
    cnt = 0 as i64
    buf = stack_alloc 256
    slot = stack_alloc 8
    slot2 = stack_alloc 8
    v = call @sa_ts_available()
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_new(&slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    p = load slot+0 as i64
    v = add p, 0
    c = call @chknz(v)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_set_language(p, &LANG, 10)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_set_language(p, &COBOL, 5)
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_set_language(p, &OLD, 6)
    c = call @chk(v, 8)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_set_language(p, &BAD, 9)
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_set_language(0, &LANG, 10)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parse(p, &SRC, 29, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    t = load slot+0 as i64
    v = call @sa_ts_tree_root(t, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    root = load slot+0 as i64
    v = call @sa_ts_node_type(root, &buf, 256, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 7)
    cnt = add cnt, c
    !c
    !v
    v = load buf+0 as u8
    c = call @chk(v, 112)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_named_child_count(root, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_child(root, 0, 1, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    fn = load slot+0 as i64
    v = call @sa_ts_node_child_count(fn, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 4)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_child_by_field(fn, &FIELD, 4, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    nm = load slot+0 as i64
    v = call @sa_ts_node_text(nm, &buf, 256, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    v = load buf+0 as u8
    c = call @chk(v, 97)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_byte_range(nm, &slot, &slot2)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 9)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as u32
    c = call @chk(v, 12)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_start_point(fn, &slot, &slot2)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_end_point(fn, &slot, &slot2)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as u32
    c = call @chk(v, 29)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_parent(root, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_is_named(root, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_has_error(root, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_tree_sexp(t, &buf, 256, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 126)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_tree_sexp(t, &buf, 3, &slot)
    c = call @chk(v, 9)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 126)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_child(fn, 99, 0, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_child(fn, 4294967296, 0, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    nz = ne v, 0
    c = call @chk(nz, 1)
    cnt = add cnt, c
    !c
    !v
    !nz
    v = call @sa_ts_node_child(fn, 0, 4294967296, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    kw = load slot+0 as i64
    v = call @sa_ts_node_is_named(kw, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    !kw
    v = call @sa_ts_node_child_by_field(fn, &NOFIELD, 3, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parse(p, &BADSRC, 32, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    t2 = load slot+0 as i64
    v = call @sa_ts_tree_root(t2, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    root2 = load slot+0 as i64
    v = call @sa_ts_node_has_error(root2, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_child_count(root2, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_child(root2, 1, 0, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    miss = load slot+0 as i64
    v = call @sa_ts_node_is_missing(miss, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_free(nm)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    store slot+0, 99 as i64
    v = call @sa_ts_node_type(nm, &buf, 256, &slot)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 99)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_tree_free(t)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_type(root, &buf, 256, &slot)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_tree_free(t)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_free(p)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_free(p)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_type(root2, &buf, 256, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_tree_free(t2)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    slot3 = stack_alloc 8
    v = call @sa_ts_parser_new(&slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    p2 = load slot+0 as i64
    v = add p2, 0
    c = call @chknz(v)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_set_language(p2, &LANG, 10)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parse(p2, &SRC, 29, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    t3 = load slot+0 as i64
    v = call @sa_ts_tree_root(t3, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    root3 = load slot+0 as i64
    v = call @sa_ts_query_new(&LANG, 10, &QSRC, 52, &slot, &slot2, &slot3)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    q = load slot+0 as i64
    v = add q, 0
    c = call @chknz(v)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot3+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_pattern_count(q, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_capture_count(q, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_capture_name(q, 0, &buf, 256, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 9)
    cnt = add cnt, c
    !c
    !v
    v = load buf+0 as u8
    c = call @chk(v, 102)
    cnt = add cnt, c
    !c
    !v
    store slot+0, 99 as i64
    v = call @sa_ts_query_capture_name(q, 1, &buf, 256, &slot)
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 99)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_new(&LANG, 10, &BADQ, 22, &slot, &slot2, &slot3)
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = load slot3+0 as u32
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_new(&LANG, 10, &SYNTAXQ, 3, &slot, &slot2, &slot3)
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = load slot3+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_new(&COBOL, 5, &QSRC, 52, &slot, &slot2, &slot3)
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_new(&OLD, 6, &QSRC, 52, &slot, &slot2, &slot3)
    c = call @chk(v, 8)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_cursor_new(&slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    cur = load slot+0 as i64
    v = add cur, 0
    c = call @chknz(v)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_next_match(cur, &slot, &slot2, &slot3)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_match_capture(cur, 0, &slot, &slot2)
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_exec(cur, 0, root3)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_exec(cur, q, root3)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_match_capture(cur, 0, &slot, &slot2)
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_next_match(cur, &slot, &slot2, &slot3)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot3+0 as u32
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_match_capture(cur, 5, &slot, &slot2)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_match_capture(cur, 0, &slot, &slot2)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    capn = load slot+0 as i64
    v = add capn, 0
    c = call @chknz(v)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_text(capn, &buf, 256, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 3)
    cnt = add cnt, c
    !c
    !v
    v = load buf+0 as u8
    c = call @chk(v, 97)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_next_match(cur, &slot, &slot2, &slot3)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_match_capture(cur, 0, &slot, &slot2)
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_free(cur)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_cursor_free(q)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_cursor_free(cur)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_cursor_free(cur)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_tree_edit(t3, 11, 12, 13, 0, 11, 0, 12, 0, 13)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parse_incremental(p2, t3, &SRC2, 30, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    t4 = load slot+0 as i64
    v = add t4, 0
    c = call @chknz(v)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_tree_root(t4, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    root4 = load slot+0 as i64
    v = call @sa_ts_node_child(root4, 0, 1, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    fn4 = load slot+0 as i64
    v = call @sa_ts_node_child_by_field(fn4, &FIELD, 4, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    nm4 = load slot+0 as i64
    v = call @sa_ts_node_byte_range(nm4, &slot, &slot2)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 9)
    cnt = add cnt, c
    !c
    !v
    v = load slot2+0 as u32
    c = call @chk(v, 13)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_text(nm4, &buf, 256, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 4)
    cnt = add cnt, c
    !c
    !v
    v = load buf+3 as u8
    c = call @chk(v, 100)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_has_error(root4, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_tree_free(t3)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_node_text(nm4, &buf, 256, &slot)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 4)
    cnt = add cnt, c
    !c
    !v
    store slot+0, 99 as i64
    v = call @sa_ts_parse_incremental(p2, 0, &SRC2, 30, &slot)
    c = call @chk(v, 1)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 99)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parse_incremental(p2, 999999, &SRC2, 30, &slot)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as i64
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_free(q)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_free(q)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_query_pattern_count(q, &slot)
    c = call @chk(v, 2)
    cnt = add cnt, c
    !c
    !v
    v = load slot+0 as u32
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_tree_free(t4)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    v = call @sa_ts_parser_free(p2)
    c = call @chk(v, 0)
    cnt = add cnt, c
    !c
    !v
    !p2
    !t3
    !root3
    !q
    !cur
    !capn
    !t4
    !root4
    !fn4
    !nm4
    !slot3
    ok = eq cnt, 148
    !cnt
    !buf
    !slot
    !slot2
    !p
    !t
    !root
    !fn
    !nm
    !t2
    !root2
    !miss
    br ok -> L_Y, L_N
L_Y:
    !ok
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_N:
    !ok
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
|}) 0
      "ok\n";
    Unix.putenv "SA_TREE_SITTER_DIR" "/nonexistent-bear-ts";
    expect_run "tree-sitter interp absent after fixture"
      (prog
         "@extern sa_ts_available() -> u32\n\
          @main() -> i32:\n\
          L_E:\n\
          \    v = call @sa_ts_available()\n\
          \    return v\n")
      0 "";
    Unix.putenv "SA_TREE_SITTER_DIR" ""
  end

let tui_pty_src =
  prog
    ("@extern sa_std_tui_create(cols: u64, rows: u64, &out: ptr) -> i32\n"
     ^ "@extern sa_std_tui_destroy(h: u64) -> i32\n"
     ^ "@extern sa_std_tui_enter(h: u64) -> i32\n"
     ^ "@extern sa_std_tui_leave(h: u64) -> i32\n"
     ^ "@extern sa_std_tui_write_text(h: u64, x: u64, y: u64, &text: ptr, len: u64, fg: u32, bg: u32, attrs: u32, &out_written: ptr) -> i32\n"
     ^ "@extern sa_std_tui_flush(h: u64) -> i32\n"
     ^ "@extern sa_std_tui_poll_event(h: u64, timeout_ms: i32, &out_event: ptr) -> i32\n"
     ^ "@const HI = utf8:\"Hi\"\n"
     ^ "@main() -> i32:\nL_E:\n"
     ^ "    slot = alloc 8\n    olen = alloc 8\n    ev = alloc 32\n"
     ^ "    defc = 4294967295 as u64\n"
     ^ "    r = call @sa_std_tui_create(10, 3, &slot)\n    !r\n"
     ^ "    h = load slot+0 as i64\n"
     ^ "    r = call @sa_std_tui_enter(h)\n    !r\n"
     ^ "    r = call @sa_std_tui_write_text(h, 0, 0, &HI, 2, 16711680, defc, 1, &olen)\n    !r\n"
     ^ "    r = call @sa_std_tui_flush(h)\n    !r\n"
     ^ "    r = call @sa_std_tui_poll_event(h, -1, &ev)\n    !r\n"
     ^ "    kind = load ev+0 as u32\n    code = load ev+4 as u32\n"
     ^ "    ex = load ev+8 as u32\n    ey = load ev+12 as u32\n"
     ^ "    r = call @sa_std_tui_poll_event(h, -1, &ev)\n    !r\n"
     ^ "    kind2 = load ev+0 as u32\n    code2 = load ev+4 as u32\n"
     ^ "    r = call @sa_std_tui_leave(h)\n    !r\n"
     ^ "    r = call @sa_std_tui_destroy(h)\n    !r\n    !h\n    !defc\n"
     ^ "    a1 = eq kind, 2\n    a2 = eq code, 1\n    a3 = eq ex, 9\n"
     ^ "    a4 = eq ey, 4\n    a5 = eq kind2, 1\n    a6 = eq code2, 97\n"
     ^ "    s1 = add a1, a2\n    s2 = add a3, a4\n    s3 = add a5, a6\n"
     ^ "    s4 = add s1, s2\n    s5 = add s4, s3\n"
     ^ "    !a1\n    !a2\n    !a3\n    !a4\n    !a5\n    !a6\n"
     ^ "    !kind\n    !code\n    !ex\n    !ey\n    !kind2\n    !code2\n"
     ^ "    !s1\n    !s2\n    !s3\n    !s4\n"
     ^ "    ok = eq s5, 6\n    !s5\n    br ok -> L_Y, L_N\n"
     ^ "L_Y:\n    !ok\n    call @sa_print_bytes(&OK_MSG, 3)\n    return 0\n"
     ^ "L_N:\n    !ok\n    call @sa_print_bytes(&ERR_MSG, 4)\n    return 1\n")

let test_tui_pty () =
  let dir = Filename.temp_file "tuipty" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let sapath = Filename.concat dir "tui.sa" in
  let oc = open_out sapath in
  output_string oc tui_pty_src;
  close_out oc;
  let driver = Filename.concat dir "drive.py" in
  let oc = open_out driver in
  output_string oc
    ("import os, pty, select, subprocess, sys, termios, time\n"
     ^ "cmd = sys.argv[1:]\n"
     ^ "master, slave = pty.openpty()\n"
     ^ "before = termios.tcgetattr(slave)\n"
     ^ "p = subprocess.Popen(cmd, stdin=slave, stdout=slave, stderr=slave, close_fds=True)\n"
     ^ "os.close(slave)\n"
     ^ "data = b''\n"
     ^ "deadline = time.time() + 20\n"
     ^ "sent = False\n"
     ^ "while time.time() < deadline:\n"
     ^ "    r, _, _ = select.select([master], [], [], 0.2)\n"
     ^ "    if r:\n"
     ^ "        try:\n"
     ^ "            chunk = os.read(master, 65536)\n"
     ^ "        except OSError:\n"
     ^ "            break\n"
     ^ "        if not chunk:\n"
     ^ "            break\n"
     ^ "        data += chunk\n"
     ^ "        if not sent and b'38;2;255;0;0' in data:\n"
     ^ "            os.write(master, b'\\x1b[<0;10;5Ma')\n"
     ^ "            sent = True\n"
     ^ "    if p.poll() is not None:\n"
     ^ "        try:\n"
     ^ "            while True:\n"
     ^ "                chunk = os.read(master, 65536)\n"
     ^ "                if not chunk:\n"
     ^ "                    break\n"
     ^ "                data += chunk\n"
     ^ "        except OSError:\n"
     ^ "            pass\n"
     ^ "        break\n"
     ^ "rc = p.wait(timeout=5)\n"
     ^ "assert rc == 0, (rc, data)\n"
     ^ "assert b'\\x1b[?1049h' in data, data\n"
     ^ "assert b'\\x1b[?1006h' in data, data\n"
     ^ "assert b'38;2;255;0;0' in data, data\n"
     ^ "assert b'\\x1b[?1049l' in data, data\n"
     ^ "assert b'ok' in data, data\n");
  close_out oc;
  let run_driver name cmd =
    let rc =
      Sys.command
        (Printf.sprintf "python3 %s %s" (Filename.quote driver) cmd)
    in
    report ("tui pty " ^ name) (rc = 0) (Printf.sprintf "rc=%d" rc)
  in
  (try
     let m = Compile.load_source ~filename:"<tui-pty>" tui_pty_src in
     ignore (Compile.verify m);
     let spath = Filename.concat dir "tui.s" in
     let opath = Filename.concat dir "tui.o" in
     let bpath = Filename.concat dir "tui.bin" in
     let oc = open_out spath in
     output_string oc (Emit_asm.emit_asm m);
     close_out oc;
     let build =
       Sys.command
         (Printf.sprintf "as -o %s %s && ld -o %s %s" opath spath bpath opath)
     in
     if build <> 0 then report "tui pty asm" false "as/ld failed"
     else run_driver "asm" (Filename.quote bpath)
   with Trap.Trap_exn r ->
     report "tui pty asm" false ("trap " ^ Trap.name r.Trap.trap));
  let main_exe =
    Filename.concat
      (Filename.dirname Sys.argv.(0))
      (Filename.concat ".." (Filename.concat "bin" "main.exe"))
  in
  if Sys.file_exists main_exe then
    run_driver "interp"
      (Printf.sprintf "%s run %s" (Filename.quote main_exe)
         (Filename.quote sapath))
  else report "tui pty interp" false "main.exe not found"


let test_quic_loader () =
  Unix.putenv "SA_QUIC_LIB_DIR" "";
  let p = Quic.probe () in
  report "quic loader libs present"
    (p.Quic.ngtcp2 && p.Quic.nghttp3 && p.Quic.gnutls)
    p.Quic.reason;
  Unix.putenv "SA_QUIC_LIB_DIR" "/nonexistent-bear-quic";
  let p = Quic.probe () in
  report "quic loader missing lib hint"
    ((not p.Quic.ngtcp2) && (not p.Quic.nghttp3) && (not p.Quic.gnutls)
     && String.length p.Quic.reason > 20)
    p.Quic.reason;
  Unix.putenv "SA_QUIC_LIB_DIR" "";
  let p = Quic.probe () in
  report "quic loader reload present" p.Quic.ngtcp2 p.Quic.reason


let () =
  test_tui_pty ();
  test_shaped_profile ();
  test_tree_sitter ();
  test_keyring ();
  test_ssh_core ();
  test_ssh_s0 ();
  test_ssh_s1 ();
  test_ssh_s2 ();
  test_ssh_s2b ();
  test_ssh_s3a ();
  test_ssh_s3b ();
  test_ssh_client ();
  test_ssh_server ();
  test_ssh_s4a ();
  test_ssh_s4b ();
  test_ssh_s4c ();
  test_ssh_fallback ();
  test_ssh_flood ();
  test_dtls_core ();
  test_dtls_server "";
  test_dtls_server "ECDHE-RSA-AES256-GCM-SHA384";
  test_dtls_server_asm "";
  test_dtls_server_asm_frag ();
  test_dtls_server_asm "ECDHE-RSA-AES256-GCM-SHA384";
  (* EC P-384 cert: SKE sigalg 0503, interp + ASM (.Lq_sign) *)
  test_dtls_server ~keygen:"ec -pkeyopt ec_paramgen_curve:P-384"
    "ECDHE-ECDSA-AES256-GCM-SHA384";
  test_dtls_server_asm ~keygen:"ec -pkeyopt ec_paramgen_curve:P-384"
    "ECDHE-ECDSA-AES256-GCM-SHA384";
  (* Ed25519 cert: SKE sigalg 0807 over ECDHE-ECDSA suite *)
  test_dtls_server ~keygen:"ed25519" ~label:"ed25519"
    "ECDHE-ECDSA-AES128-GCM-SHA256";
  test_dtls_server_asm ~keygen:"ed25519" ~label:"ed25519"
    "ECDHE-ECDSA-AES128-GCM-SHA256";
  (* RSA-PSS cert: SKE sigalg 0809 over ECDHE-RSA suite *)
  test_dtls_server ~keygen:"rsa-pss" ~label:"rsapss"
    "ECDHE-RSA-AES128-GCM-SHA256";
  test_dtls_server_asm ~keygen:"rsa-pss" ~label:"rsapss"
    "ECDHE-RSA-AES128-GCM-SHA256";
  (* RSA sigalg fallback: client advertises only 0501 / 0601 *)
  test_dtls_server ~sigalg:"rsa_pkcs1_sha384" "";
  test_dtls_server_asm ~sigalg:"rsa_pkcs1_sha384" "";
  test_dtls_server ~sigalg:"rsa_pkcs1_sha512" "";
  test_dtls_server_asm ~sigalg:"rsa_pkcs1_sha512" "";
  test_types ();
  test_boundary ();
  test_canonicalize_root ();
  test_source_cap ();
  test_parser ();
  test_referee ();
  test_interp ();
  test_layout_sab ();
  test_asm_e2e ();
  test_pg ();
  test_mysql ();
  test_ws_frag ();
  test_http2_client ();
  test_http_retry ();
  test_tls_client ();
  test_tls_client_p384_chain ();
  test_dns_asm ();
  test_dns_validate ();
  test_tls_client_cross_chain ();
  test_tls_client_bad_eku ();
  test_tls_client_bad_ca ();
  test_tls_client_1302 ();
  test_chacha_vectors ();
  test_tls_client_1303 ();
  test_tls_hrr ();
  test_wss_client ();
  test_tls_server ();
  test_tls_server_asm ();
  test_tls_server_asm_1302 ();
  test_tls_server_sigalg ();
  test_tls_server_hrr ();
  test_dtls_ctx ();
  test_ctx_match ();
  test_tls_mtls ();
  test_mlkem ();
  test_tls_shaped ();
  test_tls_shaped_mtls ();
  test_f4_bump_recycling ();
  test_cons_heap ();
  test_stdlib_exits ();
  test_quic_loader ();
  Printf.printf "\n%d passed; %d failed; %d skipped\n%!" !passed !failed !skipped;
  if !failed > 0 then exit 1
