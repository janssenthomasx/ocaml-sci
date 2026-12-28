(* Probe for Sla_def_cache layer 1 (split/hash/graph/closure +
   both STORE backends).  Synthetic source only; the lowering
   splice is a later layer and is not exercised here. *)

open Sla_def_cache

let passed = ref 0
let failed = ref 0

let check name cond =
  if cond then incr passed
  else begin
    incr failed;
    Printf.printf "FAIL: %s\n%!" name
  end

let check_eq name show expected actual =
  if expected = actual then incr passed
  else begin
    incr failed;
    Printf.printf "FAIL: %s\n  expected: %s\n  actual:   %s\n%!"
      name (show expected) (show actual)
  end

let show_list xs = "[" ^ String.concat "; " xs ^ "]"
let names defs = List.map (fun d -> d.name) defs
let kinds defs = List.map (fun d -> kind_name d.kind) defs

let has_edge edges src dst ekind =
  List.exists
    (fun e -> e.src = src && e.dst = dst && e.ekind = ekind)
    edges

let replace_once s old_ new_ =
  let n = String.length s and m = String.length old_ in
  let rec find i =
    if i + m > n then failwith ("replace_once: not found: " ^ old_)
    else if String.sub s i m = old_ then i
    else find (i + 1)
  in
  let i = find 0 in
  String.sub s 0 i ^ new_ ^ String.sub s (i + m) (n - i - m)

let remove_line_containing s marker =
  String.split_on_char '\n' s
  |> List.filter (fun line ->
         let rec has i =
           i + String.length marker <= String.length line
           && (String.sub line i (String.length marker) = marker
               || has (i + 1))
         in
         not (has 0))
  |> String.concat "\n"

let source_v1 =
  String.concat "\n"
    [ "// preamble: fn fake() { } and a \"quoted } fn nope\"";
      "@import \"std/io.sla\";";
      "const LIMIT: i32 = 40;";
      "struct Point { x: i32, y: i32 }";
      "enum Shape { Dot, Circle(Point) }";
      "type Alias = Point;";
      "trait Drawable { fn draw(self: Point) -> i32; }";
      "impl Point { fn norm(self: Point) -> i32 { return self.x + LIMIT; } }";
      "macro twice(v) { return v + v; }";
      "extern fn sa_abs(n: i64) -> i64;";
      "fn helper(p: Point) -> i32 { let s = \"} fn ghost() {\"; \
       let t = `v=${LIMIT} } fn phantom`; return p.norm() + LIMIT; }";
      "pub fn main() -> i32 { let p: Point = Point { x: 1, y: 2 }; \
       return helper(p) + twice(1); }";
      "@test \"main works\" () { let r = main(); }";
      "" ]

let expected_names =
  [ "__preamble__"; "@import:std/io.sla"; "LIMIT"; "Point"; "Shape";
    "Alias"; "Drawable"; "impl:Point"; "twice"; "sa_abs"; "helper";
    "main"; "@test:main works" ]

let () =
  (* --- splitting: partition, names, kinds --- *)
  let defs = split_definitions source_v1 in
  check "partition byte-identical" (reassemble defs = source_v1);
  check_eq "definition names" show_list expected_names (names defs);
  check_eq "definition kinds" show_list
    [ "preamble"; "import"; "const"; "struct"; "enum"; "type";
      "trait"; "impl"; "macro"; "extern"; "func"; "func"; "test" ]
    (kinds defs);
  check "offsets ascend from 0"
    (match defs with
     | d :: _ -> d.offset = 0
     | [] -> false);
  (* cap-extern AD: stacked @capability/@fails sections are the
     annotated definition itself (extern/func name+kind, hash
     covering the annotation), never an anonymous other. *)
  let cap_src =
    "@capability(fs) @fails(io) extern fn ext_read(x: i32) -> i32;\n\
     @capability(fs) fn main() -> i32 { return ext_read(1); }\n"
  in
  let cap_defs = split_definitions cap_src in
  check_eq "capability extern/func section names" show_list
    [ "ext_read"; "main" ] (names cap_defs);
  check_eq "capability extern/func section kinds" show_list
    [ "extern"; "func" ] (kinds cap_defs);
  check "capability section partition byte-identical"
    (reassemble cap_defs = cap_src);
  let cap_net_src =
    replace_once cap_src "@capability(fs) @fails"
      "@capability(net) @fails"
  in
  check "capability change rehashes extern section"
    ((List.hd cap_defs).hash
     <> (List.hd (split_definitions cap_net_src)).hash);
  check "empty source splits to nothing" (split_definitions "" = []);
  let pre = split_definitions "// only a comment\n" in
  check_eq "preamble-only source" show_list [ "__preamble__" ]
    (names pre);
  check "preamble-only partition"
    (reassemble pre = "// only a comment\n");
  let crlf = "fn a() -> i32 { return 1; }\r\nfn b() -> i32 { return a(); }" in
  check "CRLF/no-trailing-newline partition"
    (reassemble (split_definitions crlf) = crlf);
  check_eq "CRLF names" show_list [ "a"; "b" ]
    (names (split_definitions crlf));
  let same_line =
    "struct A { x: i32 } struct B { a: A } fn main() -> i32 { return 0; }"
  in
  check_eq "same-line definitions" show_list [ "A"; "B"; "main" ]
    (names (split_definitions same_line));
  check "same-line partition"
    (reassemble (split_definitions same_line) = same_line);

  (* duplicate impls: #n disambiguation, method edge to the right one *)
  let dup =
    String.concat "\n"
      [ "struct T { x: i32 }";
        "impl T { fn a(self: T) -> i32 { return 1; } }";
        "impl T { fn b(self: T) -> i32 { return 2; } }";
        "fn main() -> i32 { let t: T = T { x: 0 }; return t.b(); }" ]
  in
  let dup_defs = split_definitions dup in
  check_eq "duplicate impl names" show_list
    [ "T"; "impl:T"; "impl:T#2"; "main" ] (names dup_defs);
  let dup_edges = extract_edges dup_defs in
  check "method edge to second impl"
    (has_edge dup_edges "main" "impl:T#2" Method);
  check "no method edge to first impl"
    (not (has_edge dup_edges "main" "impl:T" Method));

  (* --- hash stability --- *)
  let defs2 = split_definitions source_v1 in
  check "hash stable across re-split"
    (List.map (fun d -> (d.name, d.hash)) defs
     = List.map (fun d -> (d.name, d.hash)) defs2);
  let source_helper_changed =
    replace_once source_v1 "return p.norm() + LIMIT;"
      "return p.norm() + LIMIT + 1;"
  in
  let changed_defs = split_definitions source_helper_changed in
  let hash_of defs n =
    (List.find (fun d -> d.name = n) defs).hash
  in
  check "changed def hash differs"
    (hash_of defs "helper" <> hash_of changed_defs "helper");
  check "unchanged def hashes identical"
    (List.for_all
       (fun d -> d.name = "helper" || hash_of changed_defs d.name = d.hash)
       defs);

  (* --- reference graph --- *)
  let edges = extract_edges defs in
  check "main -> helper call" (has_edge edges "main" "helper" Call);
  check "main -> Point ref" (has_edge edges "main" "Point" Ref);
  check "main -> twice call (macro)" (has_edge edges "main" "twice" Call);
  check "helper -> LIMIT ref" (has_edge edges "helper" "LIMIT" Ref);
  check "helper -> impl:Point method"
    (has_edge edges "helper" "impl:Point" Method);
  check "impl:Point -> LIMIT ref"
    (has_edge edges "impl:Point" "LIMIT" Ref);
  check "impl:Point -> Point ref"
    (has_edge edges "impl:Point" "Point" Ref);
  check "Shape -> Point ref" (has_edge edges "Shape" "Point" Ref);
  check "Alias -> Point ref" (has_edge edges "Alias" "Point" Ref);
  check "test -> main call"
    (has_edge edges "@test:main works" "main" Call);
  check "every def -> import global"
    (has_edge edges "main" "@import:std/io.sla" Global
     && has_edge edges "helper" "@import:std/io.sla" Global);
  check "every def -> preamble global"
    (has_edge edges "main" "__preamble__" Global);
  check "no self edges"
    (List.for_all (fun e -> e.src <> e.dst) edges);
  check "string/comment mentions do not edge"
    (not (List.exists (fun e -> e.dst = "ghost" || e.dst = "fake") edges));

  (* --- invalidation closure --- *)
  let stored = List.map (fun d -> (d.name, d.hash)) defs in
  let cold = plan ~stored:[] ~stored_edges:[] source_v1 in
  check_eq "cold: everything changed" show_list expected_names
    cold.changed;
  check_eq "cold: closure is all" show_list expected_names cold.closure;
  check_eq "cold: nothing reused" show_list [] cold.reused;

  let hot = plan ~stored ~stored_edges:edges source_v1 in
  check_eq "hot: nothing changed" show_list [] hot.changed;
  check_eq "hot: closure empty" show_list [] hot.closure;
  check_eq "hot: all reused" show_list expected_names hot.reused;

  let leaf =
    plan ~stored ~stored_edges:edges source_helper_changed
  in
  check_eq "leaf change: changed" show_list [ "helper" ] leaf.changed;
  check_eq "leaf change: closure" show_list
    [ "helper"; "main"; "@test:main works" ] leaf.closure;
  check "leaf change: impl reused"
    (List.mem "impl:Point" leaf.reused);

  let const_changed =
    replace_once source_v1 "const LIMIT: i32 = 40;"
      "const LIMIT: i32 = 41;"
  in
  let cp = plan ~stored ~stored_edges:edges const_changed in
  check_eq "const change: closure" show_list
    [ "LIMIT"; "impl:Point"; "helper"; "main"; "@test:main works" ]
    cp.closure;

  (* deletion: main still mentions helper, so only the stored
     edge can invalidate it -- union(stored, current) at work *)
  let deleted_source = remove_line_containing source_v1 "fn helper" in
  let dp = plan ~stored ~stored_edges:edges deleted_source in
  check_eq "delete: deleted" show_list [ "helper" ] dp.deleted;
  check_eq "delete: changed empty" show_list [] dp.changed;
  check_eq "delete: closure via stored edges" show_list
    [ "main"; "@test:main works" ] dp.closure;

  let import_changed =
    replace_once source_v1 "@import \"std/io.sla\";"
      "@import \"std/io2.sla\";"
  in
  let ip = plan ~stored ~stored_edges:edges import_changed in
  check_eq "import change: deleted old import" show_list
    [ "@import:std/io.sla" ] ip.deleted;
  check_eq "import change: closure is all current" show_list
    (names ip.defs) ip.closure;
  check_eq "import change: nothing reused" show_list [] ip.reused;

  (* --- both stores agree --- *)
  let exercise (module S : STORE) =
    let dir =
      let f = Filename.temp_file "sla_defcache_test" "" in
      Sys.remove f;
      Unix.mkdir f 0o755;
      f
    in
    let st = S.open_store dir in
    S.store st ~defs ~edges ~deleted:[];
    S.set_meta st [ ("envtag", "probe-envtag") ];
    S.close st;
    let st = S.open_store dir in
    let hs = List.sort compare (S.hashes st) in
    check_eq (S.name ^ " store: hashes roundtrip") show_list
      (List.sort compare expected_names)
      (List.sort compare (List.map fst hs));
    check (S.name ^ " store: hash values match")
      (hs = List.sort compare stored);
    let fetched = S.fetch st [ "helper"; "main"; "nope" ] in
    check_eq (S.name ^ " store: fetch names") show_list
      [ "helper"; "main" ]
      (List.sort compare (List.map fst fetched));
    check (S.name ^ " store: fetched section exact")
      (List.assoc "helper" fetched
       = (List.find (fun d -> d.name = "helper") defs).section);
    check (S.name ^ " store: reverse dependents of helper")
      (List.mem "main" (S.reverse_dependents st [ "helper" ]));
    check (S.name ^ " store: meta roundtrip")
      (S.get_meta st "envtag" = Some "probe-envtag");
    (* delete helper: its row goes, the edge into it stays *)
    S.store st ~defs:[] ~edges:[] ~deleted:[ "helper" ];
    S.close st;
    let st = S.open_store dir in
    check (S.name ^ " store: deleted def gone")
      (not (List.mem_assoc "helper" (S.hashes st)));
    check (S.name ^ " store: edge into deleted def kept")
      (List.mem "main" (S.reverse_dependents st [ "helper" ]));
    S.close st;
    List.sort compare (List.map fst hs)
  in
  let duck_names = exercise (module Duck_store) in
  let file_names = exercise (module File_store) in
  check_eq "duck and file stores agree" show_list duck_names file_names;

  (* layer 2a: SA section renumbering *)
  let sec =
    "@foo() -> i64:\nL_ENTRY:\n    sla_t3 = const 1\n"
    ^ "    sla_t10 = add sla_t3, sla_t3\n"
    ^ "L_SLA_IF_2:\n    br sla_t10 -> L_SLA_IF_2, L_SLA_LOOP_END_7\n"
    ^ "    sla_t4 = call @__sla_macro2_bar(&SLA_STR_1)\n"
    ^ "    xsla_t3 = const 0\n    sla_tx = const 0\n"
    ^ "    sla_t5 = const \"sla_t3 L_SLA_IF_2 SLA_STR_1\"\n"
  in
  check_eq "shift zero delta identity" (fun s -> s) sec
    (shift_sa_section ~from:zero_counters ~into:zero_counters sec);
  check_eq "shift all families" (fun s -> s)
    ("@foo() -> i64:\nL_ENTRY:\n    sla_t13 = const 1\n"
     ^ "    sla_t20 = add sla_t13, sla_t13\n"
     ^ "L_SLA_IF_5:\n    br sla_t20 -> L_SLA_IF_5, L_SLA_LOOP_END_10\n"
     ^ "    sla_t14 = call @__sla_macro6_bar(&SLA_STR_3)\n"
     ^ "    xsla_t3 = const 0\n    sla_tx = const 0\n"
     ^ "    sla_t15 = const \"sla_t3 L_SLA_IF_2 SLA_STR_1\"\n")
    (shift_sa_section
       ~from:{ reg = 2; label = 1; str_const = 0; macro_ = 1 }
       ~into:{ reg = 12; label = 4; str_const = 2; macro_ = 5 } sec);
  check_eq "shift reg only leaves others" (fun s -> s)
    "sla_t9 L_SLA_IF_2 &SLA_STR_1 @__sla_macro2_bar\n"
    (shift_sa_section ~from:zero_counters
       ~into:{ zero_counters with reg = 6 }
       "sla_t3 L_SLA_IF_2 &SLA_STR_1 @__sla_macro2_bar\n");

  check_eq "shift local and macro suffixes by reg delta"
    (fun s -> s)
    "    x_15 = __sla_macro6_out_19\n    sla_t21 = call @foo_1(x_15)\n"
    (shift_sa_section ~from:zero_counters
       ~into:{ zero_counters with reg = 10; macro_ = 2 }
       "    x_5 = __sla_macro4_out_9\n    sla_t11 = call @foo_1(x_5)\n");

  (* layer 2b step 1: tail requirements scan *)
  let show_tail rs =
    String.concat ","
      (List.map
         (function Helper h -> "H:" ^ h | Str_const k -> "S:" ^ string_of_int k)
         rs)
  in
  check_eq "tail reqs order+dedup" (fun s -> s)
    "H:__sla_deepcopy_Bag,S:2,H:__sla_str_eq,H:__sla_move_48"
    (show_tail
       (tail_requirements
          ("    sla_t1 = call @__sla_deepcopy_Bag(&SLA_STR_2)\n"
           ^ "    sla_t2 = call @__sla_str_eq(&SLA_STR_2, &SLA_STR_2)\n"
           ^ "    call @__sla_macro3_bar()\n"
           ^ "    sla_t3 = const \"__sla_release_X SLA_STR_9\"\n"
           ^ "    x__sla_str_cmp = const 0\n"
           ^ "    call @__sla_move_48()\n"
           ^ "    call @__sla_deepcopy_Bag()\n")));
  check_eq "tail reqs empty" (fun s -> s) ""
    (show_tail (tail_requirements "@foo():\n    sla_t1 = const 1\n"));
  check_eq "tail reqs str only" (fun s -> s) "S:10,S:3"
    (show_tail (tail_requirements "&SLA_STR_10 &SLA_STR_3 &SLA_STR_10\n"));

  (* layer 2b step 2: tail helper classification *)
  let show_flags = function
    | None -> "NONE"
    | Some fs -> String.concat "," fs
  in
  check_eq "tail flags order+dedup" (fun s -> s)
    "need_str_eq_helper,need_str_build,need_print_i64"
    (show_flags
       (tail_head_flags
          ("call @__sla_str_eq()\ncall @__sla_copy_bytes()\n"
           ^ "call @__sla_write_u64()\ncall @__sla_print_i64_mag()\n"
           ^ "call @__sla_deepcopy_Bag()\ncall @__sla_vgrow()\n"
           ^ "&SLA_STR_1\n")));
  check_eq "tail flags body only" (fun s -> s) ""
    (show_flags
       (tail_head_flags
          "call @__sla_release_Bag()\ncall @__sla_move_48()\n"));
  check_eq "tail flags unknown falls back" (fun s -> s) "NONE"
    (show_flags (tail_head_flags "call @__sla_wat_thing()\n"));
  check_eq "tail flags method def is not tail" (fun s -> s) ""
    (show_flags (tail_head_flags "call @__sla_m_Bag_get()\n"));
  check_eq "tail reqs bare generated local ignored" (fun s -> s) ""
    (show_tail
       (tail_requirements
          "    __sla_place_old = const 0\n    __sla_opt_payload = __sla_place_old\n"));
  check_eq "classify vcopy family" (fun s -> s) "vcopy"
    (match classify_helper "__sla_vcopy_i64" with
     | Body_fixpoint f -> f
     | _ -> "other");

  (* layer 2b step 3: skeleton tail plan *)
  let show_plan = function
    | None -> "NONE"
    | Some p ->
        String.concat "|"
          [ String.concat "," p.extern_flags;
            String.concat "," p.head_flags;
            String.concat ","
              (List.map
                 (fun (f, hs) -> f ^ ":" ^ String.concat "+" hs)
                 p.body_helpers);
            String.concat "," (List.map string_of_int p.str_consts);
            String.concat "," p.implied_consts ]
  in
  check_eq "plan fixed head order + implied extern/consts" (fun s -> s)
    "need_print_extern|need_str_eq_helper,need_print_i64,need_str_build|deepcopy:__sla_deepcopy_Bag,move:__sla_move_48|1,3|0123456789,-,true,false"
    (show_plan
       (skeleton_plan
          [ "call @__sla_copy_bytes() &SLA_STR_3\n";
            "call @__sla_print_i64() call @__sla_str_eq() &SLA_STR_1\n";
            "call @__sla_move_48() call @__sla_deepcopy_Bag() &SLA_STR_3\n" ]));
  check_eq "plan direct externs, quoted ignored" (fun s -> s)
    "need_print_extern,need_fmt_f64||||"
    (show_plan
       (skeleton_plan
          [ "call @sa_print_bytes() call @sa_fmt_f64_shortest_into()\n";
            "x = const \"sa_print_bytes sa_fmt_f64_shortest_into\"\n" ]));
  check_eq "plan bool implies digits? no, true/false only" (fun s -> s)
    "need_print_extern|need_print_bool|||true,false"
    (show_plan (skeleton_plan [ "call @__sla_print_bool()\n" ]));
  check_eq "plan unknown falls back" (fun s -> s) "NONE"
    (show_plan (skeleton_plan [ "call @__sla_wat_thing()\n" ]));
  check_eq "plan method def ignored, not unknown" (fun s -> s) "||||"
    (show_plan (skeleton_plan [ "call @__sla_m_Bag_get()\n" ]));
  check_eq "plan empty" (fun s -> s) "||||"
    (show_plan (skeleton_plan [ "@foo():\n    sla_t1 = const 1\n" ]));

  (* layer 2b step 4: SA output split + plan audit *)
  let whole =
    "// generated by ocaml-sci sla frontend unit 7 (sla -> sa)\n"
    ^ "@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n\n"
    ^ "@const SLA_STR_1 = utf8:\"hi\"\n"
    ^ "@const SLA_STR_2 = utf8:\"0123456789\"\n"
    ^ "@const SLA_STR_3 = utf8:\"-\"\n\n"
    ^ "@__sla_str_eq(&a: ptr) -> i32:\nL_ENTRY:\n    return 0\n\n"
    ^ "@__sla_print_i64(v: i64) -> void:\nL_ENTRY:\n"
    ^ "    call @sa_print_bytes(&SLA_STR_2, 10)\n    return\n\n"
    ^ "@__sla_print_i64_mag(v: i64) -> void:\nL_ENTRY:\n    return\n\n"
    ^ "@main() -> i64:\nL_ENTRY:\n"
    ^ "    sla_t1 = call @__sla_str_eq(&SLA_STR_1)\n"
    ^ "    call @__sla_print_i64(sla_t1)\n"
    ^ "    sla_t2 = call @__sla_deepcopy_Bag(sla_t1)\n"
    ^ "    sla_t3 = call @__sla_vcopy_i64(sla_t2)\n"
    ^ "    return sla_t3\n\n"
    ^ "@__sla_deepcopy_Bag(dst: ptr, src: ptr) -> void:\nL_ENTRY:\n    return\n\n"
    ^ "@__sla_vcopy_i64(dst: ptr, src: ptr) -> void:\nL_ENTRY:\n    return\n\n"
  in
  check_eq "sa split partitions byte-for-byte" (fun s -> s) whole
    (String.concat "" (List.map (fun it -> it.sa_text)
                          (split_sa_output whole)));
  check_eq "audit clean whole" (fun s -> s) ""
    (String.concat ";" (audit_skeleton_plan whole));
  check "audit flags missing head helper"
    (audit_skeleton_plan
       (whole ^ "@other() -> void:\n    call @__sla_str_cmp()\n")
     <> []);
  check "audit flags extra const"
    (List.exists
       (fun s -> String.length s > 7 && String.sub s 0 7 = "consts:")
       (audit_skeleton_plan
          ("@const SLA_STR_1 = utf8:\"zzz\"\n"
           ^ "@main() -> i64:\n    return 0\n")));
  check "audit flags body helper outside closure"
    (audit_skeleton_plan
       (whole ^ "@__sla_release_Zzz(dst: ptr) -> void:\n    return\n")
     <> []);
  check "audit flags unknown inside helper body"
    (audit_skeleton_plan
       ("@main() -> i64:\n    call @__sla_deepcopy_Bag()\n    return 0\n\n"
        ^ "@__sla_deepcopy_Bag(dst: ptr, src: ptr) -> void:\n"
        ^ "    call @__sla_wat_thing()\n    return\n")
     <> []);
  check_eq "audit empty program" (fun s -> s) ""
    (String.concat ";"
       (audit_skeleton_plan
          "// generated\n@main() -> i64:\nL_ENTRY:\n    return 0\n"));

  (* layer 2b step 5: audit against real [lower_program] output.
     Sources are known positives lifted from test_sla.ml; each
     entry also names output tokens that must be present, so a
     corpus entry cannot silently stop triggering the tail
     family it is there to cover. *)
  let contains hay needle =
    let n = String.length hay and m = String.length needle in
    let rec go i =
      i + m <= n && (String.sub hay i m = needle || go (i + 1))
    in
    go 0
  in
  let corpus =
    [ ("plain", "fn main() -> i32 { return 0; }", [ "@main" ]);
      ("println string",
       "fn main() -> i32 { println(\"hello world\"); return 0; }",
       [ "sa_print_bytes"; "\"hello world\\x00\"" ]);
      ("print i64 negative",
       "fn main() -> i32 { println(\"{}\", -(2 + 3)); return 0; }",
       [ "__sla_print_i64"; "\"0123456789\\x00\""; "\"-\\x00\"" ]);
      ("print u64 max",
       "fn main() -> i32 { let x: u64 = 18446744073709551615; \
        println(\"{}\", x); return 0; }",
       [ "__sla_print_u64"; "\"0123456789\\x00\"" ]);
      ("print bool",
       "fn main() -> i32 { println(\"{}\", 5 > 3); \
        println(\"{}\", 5 == 3); return 0; }",
       [ "__sla_print_bool"; "\"true\\x00\""; "\"false\\x00\"" ]);
      ("float format",
       "fn main() -> i32 { println(\"{}\", 1.5); return 0; }",
       [ "sa_fmt_f64_shortest_into" ]);
      ("format value bool+negative",
       "fn main() -> i32 { println(format(\"b={} {}\", true, false)); \
        if !str_eq(format(\"{}\", 0 - 42), \"-42\") { return 1; }; \
        return 0; }",
       [ "__sla_copy_bytes"; "__sla_write_bool"; "__sla_write_i64";
         "\"true\\x00\""; "\"false\\x00\"" ]);
      ("str_eq",
       "fn main() -> i32 { let a = \"same\"; let b = \"same\"; \
        if str_eq(a, b) { return 7; }; return 0; }",
       [ "__sla_str_eq" ]);
      ("string relational",
       "fn main() -> i32 { let s = \"mid\"; let r = 0; \
        if s > \"abc\" { r = r + 1; }; if s < \"zzz\" { r = r + 2; }; \
        return r; }",
       [ "__sla_str_cmp" ]);
      ("vec push+print",
       "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
        let i = 0; while i < 40 { v.push(i); i += 1; } \
        println(\"{}\", len(v)); return 0; }",
       [ "__sla_vgrow"; "__sla_print_i64" ]);
      ("vec copy isolation",
       "fn main() -> i32 { let a: Vec<i32> = Vec::new(); a.push(1); \
        let b = a; b.push(2); \
        if len(a) != 1 { return 1; }; if len(b) != 2 { return 2; }; \
        return 0; }",
       [ "__sla_vcopy_" ]);
      ("nested vec",
       "fn main() -> i32 { let outer: Vec<Vec<i32>> = Vec::new(); \
        let inner: Vec<i32> = Vec::new(); \
        inner.push(1); inner.push(2); outer.push(inner); \
        println(\"{},{}\", len(outer), len(outer[0])); return 0; }",
       [ "__sla_vcopy_"; "__sla_relelems_" ]);
      ("owned agg array deepcopy",
       "struct W { vs: Vec<i32>, n: i32 } \
        fn make() -> W { let vs: Vec<i32> = Vec::new(); vs.push(7); \
        return W { vs: vs, n: 1 }; } \
        fn main() -> i32 { let a = [make(); 2]; \
        a[0] = W { vs: Vec::new(), n: 5 }; \
        return a[0].n + a[1].vs[0]; }",
       [ "__sla_deepcopy_"; "__sla_move_" ]);
      ("struct vec field release",
       "struct W { n: i32, vs: Vec<i32> } \
        fn make() -> W { let vs: Vec<i32> = Vec::new(); vs.push(7); \
        return W { n: 1, vs: vs }; } \
        fn main() -> i32 { let a = make(); let b = a; \
        a = make(); return b.n + b.vs[0] + a.vs[0]; }",
       [ "__sla_release_" ]);
      ("vec of owned struct",
       "struct W { n: i32, vs: Vec<i32> } \
        fn main() -> i32 { let v: Vec<W> = Vec::new(); \
        let vs: Vec<i32> = Vec::new(); vs.push(3); \
        v.push(W { n: 1, vs: vs }); let u = v; \
        return u[0].n + u[0].vs[0]; }",
       [ "__sla_deepcopy_"; "__sla_release_"; "__sla_relelems_" ]);
      ("recursive struct vec",
       "struct Node { n: i32, kids: Vec<Node> } \
        fn main() -> i32 { let v: Vec<Node> = Vec::new(); \
        v.push(Node { n: 1, kids: Vec::new() }); let u = v; \
        return u[0].n; }",
       [ "__sla_deepcopy_Node" ]);
      ("impl method",
       "struct C { n: i32 } \
        impl C { fn bump(self) -> i32 { self.n = self.n + 1; \
        return self.n; } } \
        fn main() -> i32 { let a = [C { n: 1 }; 2]; \
        return a[1].bump() * 10 + a[1].n; }",
       [ "__sla_m_C_bump" ]);
      ("struct string field",
       "struct O { s: string, n: i32 } \
        fn main() -> i32 { let o = O { s: \"hi\", n: 1 }; \
        println(\"{}\", o.s); \
        if str_eq(o.s, \"hi\") { return 1; }; return 0; }",
       [ "__sla_str_eq"; "\"hi\\x00\"" ]);
      ("at-test decl",
       "fn main() -> i32 { println(\"hello world\"); return 0; } \
        @test \"main works\" () { if !str_eq(\"hello world\", \
        \"hello world\") { panic(101); }; }",
       [ "__sla_str_eq"; "sa_print_bytes" ]);
      ("extern decl",
       "extern fn sa_abs(n: i64) -> i64; \
        fn main() -> i32 { println(\"{}\", sa_abs(0 - 3)); return 0; }",
       [ "@extern sa_abs"; "__sla_print_i64" ]) ]
  in
  List.iter
    (fun (name, src, must) ->
       let out = Sla_frontend.compile_to_sa src in
       check_eq ("real audit " ^ name) (fun s -> s) ""
         (String.concat ";" (audit_skeleton_plan out));
       check_eq ("real order " ^ name) (fun s -> s) ""
         (String.concat ";" (audit_sa_order out));
       check ("real split partition " ^ name)
         (String.concat ""
            (List.map (fun it -> it.sa_text) (split_sa_output out))
          = out);
       (* layer 2b step 7: phase-reversed shuffle (relative
          order inside each phase kept, as replay requires for
          phase 4 / same-group helpers) reassembles byte-exact *)
       check ("real replay byte-exact " ^ name)
         (let items = split_sa_output out in
          let shuffled =
            List.stable_sort
              (fun a b ->
                 let pa, _, _ = sa_item_rank a.sa_kind in
                 let pb, _, _ = sa_item_rank b.sa_kind in
                 compare pb pa)
              items
          in
          reassemble_canonical shuffled = Some out);
       (* layer 2b step 9: counter order of cached bodies *)
       check_eq ("real counter order " ^ name) (fun s -> s) ""
         (match partition_sa_output out with
          | Some (body, _) ->
              String.concat ";" (audit_counter_order body)
          | None -> "partition None");
       (* layer 2b step 10: splice_changed identity on the
          last cached body reproduces the whole lowering *)
       check ("real splice_changed identity " ^ name)
         (match partition_sa_output out with
          | None -> false
          | Some (body, tail) ->
              let index = List.length body - 1 in
              splice_changed ~body ~index
                ~fresh:(List.nth body index) ~tail = Some out);
       (* layer 2b step 8: partition into cached body + tail,
          splice back with the tail phase-reversed, byte-exact *)
       check ("real splice byte-exact " ^ name)
         (match partition_sa_output out with
          | None -> false
          | Some (body, tail) ->
              let shuffled_tail =
                List.stable_sort
                  (fun a b ->
                     let pa, _, _ = sa_item_rank a.sa_kind in
                     let pb, _, _ = sa_item_rank b.sa_kind in
                     compare pb pa)
                  tail
              in
              splice_cached ~body ~tail:shuffled_tail = Some out);
       List.iter
         (fun tok ->
            check ("real corpus trigger " ^ name ^ " " ^ tok)
              (contains out tok))
         must)
    corpus;

  (* layer 2b step 6: emission-order audit negatives *)
  check_eq "order clean whole" (fun s -> s) ""
    (String.concat ";" (audit_sa_order whole));
  check "order flags const after func"
    (audit_sa_order
       ("@main() -> i64:\n    return 0\n\n\
         @const SLA_STR_1 = utf8:\"x\"\n")
     <> []);
  check "order flags head helpers out of flag order"
    (audit_sa_order
       ("@__sla_print_bool(v: i1) -> void:\n    return\n\n\
         @__sla_str_eq(&a: ptr) -> i32:\n    return 0\n\n\
         @main() -> i64:\n    return 0\n")
     <> []);
  check "order flags body helper before func"
    (audit_sa_order
       ("@__sla_vgrow(h: ptr) -> void:\n    return\n\n\
         @main() -> i64:\n    return 0\n")
     <> []);
  check "order flags move before deepcopy group closes"
    (audit_sa_order
       ("@main() -> i64:\n    return 0\n\n\
         @__sla_move_8(dst: ptr, src: ptr) -> void:\n    return\n\n\
         @__sla_deepcopy_Bag(dst: ptr, src: ptr) -> void:\n\
         \    return\n")
     <> []);
  check_eq "order allows deepcopy/vcopy alternation" (fun s -> s) ""
    (String.concat ";"
       (audit_sa_order
          ("@main() -> i64:\n    return 0\n\n\
            @__sla_deepcopy_Bag(dst: ptr, src: ptr) -> void:\n\
            \    return\n\n\
            @__sla_vcopy_i64(dst: ptr, src: ptr) -> void:\n\
            \    return\n\n\
            @__sla_deepcopy_Box(dst: ptr, src: ptr) -> void:\n\
            \    return\n")));
  check "order flags duplicate func"
    (audit_sa_order
       ("@main() -> i64:\n    return 0\n\n\
         @main() -> i64:\n    return 1\n")
     <> []);

  (* layer 2b step 7: canonical replay reassembly *)
  check "replay shuffled whole byte-exact"
    (let items = split_sa_output whole in
     let shuffled =
       List.stable_sort
         (fun a b ->
            let pa, _, _ = sa_item_rank a.sa_kind in
            let pb, _, _ = sa_item_rank b.sa_kind in
            compare pb pa)
         items
     in
     reassemble_canonical shuffled = Some whole);
  check "replay identity whole"
    (reassemble_canonical (split_sa_output whole) = Some whole);
  check "replay rejects duplicate func"
    (reassemble_canonical
       (split_sa_output
          ("@main() -> i64:\n    return 0\n\n\
            @main() -> i64:\n    return 1\n"))
     = None);
  check "replay rejects duplicate const number"
    (reassemble_canonical
       (split_sa_output
          ("@const SLA_STR_1 = utf8:\"a\"\n\
            @const SLA_STR_1 = utf8:\"b\"\n\
            @main() -> i64:\n    return 0\n"))
     = None);
  check "replay rejects two preambles"
    (reassemble_canonical
       [ { sa_kind = Sa_preamble; sa_text = "// a\n" };
         { sa_kind = Sa_preamble; sa_text = "// b\n" };
         { sa_kind = Sa_func "main";
           sa_text = "@main() -> i64:\n    return 0\n" } ]
     = None);
  check "replay sorts consts and head helpers by rank"
    (reassemble_canonical
       (split_sa_output
          ("@main() -> i64:\n    return 0\n\n\
            @__sla_print_i64(v: i64) -> void:\n    return\n\n\
            @__sla_str_eq(&a: ptr) -> i32:\n    return 0\n\n\
            @const SLA_STR_2 = utf8:\"b\"\n\
            @const SLA_STR_1 = utf8:\"a\"\n"))
     = Some
         ("@const SLA_STR_1 = utf8:\"a\"\n\
           @const SLA_STR_2 = utf8:\"b\"\n\
           @__sla_str_eq(&a: ptr) -> i32:\n    return 0\n\n\
           @__sla_print_i64(v: i64) -> void:\n    return\n\n\
           @main() -> i64:\n    return 0\n\n"));
  check "replay keeps body declaration order"
    (reassemble_canonical
       (split_sa_output
          ("@zeta() -> i64:\n    return 1\n\n\
            @alpha() -> i64:\n    return 2\n\n\
            @const SLA_STR_1 = utf8:\"a\"\n"))
     = Some
         ("@const SLA_STR_1 = utf8:\"a\"\n\
           @zeta() -> i64:\n    return 1\n\n\
           @alpha() -> i64:\n    return 2\n\n"));

  (* layer 2b step 8: splice supply negatives *)
  check "splice whole partition byte-exact"
    (match partition_sa_output whole with
     | Some (body, tail) -> splice_cached ~body ~tail = Some whole
     | None -> false);
  check "partition rejects unaudited output"
    (partition_sa_output
       "@main() -> i64:\n    call @__sla_str_cmp()\n    return 0\n"
     = None);
  check "splice rejects empty body"
    (splice_cached ~body:[] ~tail:[] = None);
  check "splice rejects const in body supply"
    (splice_cached
       ~body:[ "@const SLA_STR_1 = utf8:\"a\"\n";
               "@main() -> i64:\n    return 0\n" ]
       ~tail:[]
     = None);
  check "splice rejects two items in one body section"
    (splice_cached
       ~body:[ "@a() -> i64:\n    return 1\n\n@main() -> i64:\n    return 0\n" ]
       ~tail:[]
     = None);
  check "splice rejects generated extern in body supply"
    (splice_cached
       ~body:[ "@extern sa_print_bytes(&m: ptr, len: u64) -> void\n\n";
               "@main() -> i64:\n    return 0\n" ]
       ~tail:[]
     = None);
  check "splice rejects func in tail supply"
    (splice_cached
       ~body:[ "@main() -> i64:\n    return 0\n" ]
       ~tail:(split_sa_output "@other() -> i64:\n    return 1\n")
     = None);
  check "splice rejects tail missing predicted helper"
    (match partition_sa_output whole with
     | Some (body, tail) ->
         splice_cached ~body
           ~tail:(List.filter
                    (fun it -> it.sa_kind <> Sa_head_helper "__sla_str_eq")
                    tail)
         = None
     | None -> false);
  check "splice rejects tail with unpredicted const"
    (splice_cached
       ~body:[ "@main() -> i64:\n    return 0\n" ]
       ~tail:(split_sa_output "@const SLA_STR_1 = utf8:\"zzz\"\n")
     = None);
  check "splice accepts user extern in body supply"
    (splice_cached
       ~body:[ "@extern sa_abs(n: i64) -> i64\n\n";
               "@main() -> i64:\n    return 0\n" ]
       ~tail:[]
     = Some
         ("@extern sa_abs(n: i64) -> i64\n\n"
          ^ "@main() -> i64:\n    return 0\n"));

  (* layer 2b step 9: counter-order / align synthetics *)
  check "counter order gaps inside section ok"
    (audit_counter_order
       [ "@a() -> i64:\n    sla_t2 = 1\n    sla_t9 = sla_t2\n\
          L_SLA_IF_3:\n    return sla_t9\n";
         "@b() -> i64:\n    sla_t10 = &SLA_STR_1\n\
          L_SLA_IF_20:\n    return sla_t10\n" ]
     = []);
  check "counter order quoted counters ignored"
    (audit_counter_order
       [ "@a() -> i64:\n    sla_t1 = \"sla_t99 SLA_STR_9\"\n\
          return sla_t1\n" ]
     = []);
  check "counter order rejects reg jump"
    (audit_counter_order
       [ "@a() -> i64:\n    sla_t1 = 1\n    return sla_t1\n";
         "@b() -> i64:\n    sla_t3 = 1\n    return sla_t3\n" ]
     <> []);
  check "counter order rejects label overlap"
    (audit_counter_order
       [ "@a() -> i64:\nL_SLA_IF_5:\n    return 0\n";
         "@b() -> i64:\nL_SLA_IF_5:\n    return 0\n" ]
     <> []);
  check "counter order rejects str introduction gap"
    (audit_counter_order
       [ "@a() -> i64:\n    sla_t1 = &SLA_STR_2\n    return sla_t1\n" ]
     <> []);
  check "counter order str reuse ok"
    (audit_counter_order
       [ "@a() -> i64:\n    sla_t1 = &SLA_STR_1\n    return sla_t1\n";
         "@b() -> i64:\n    sla_t2 = &SLA_STR_1\n\
          sla_t3 = &SLA_STR_2\n    return sla_t2\n" ]
     = []);
  check "counter order rejects macro not one based"
    (audit_counter_order
       [ "@a() -> i64:\n    __sla_macro2_twice = 1\n    return 0\n" ]
     <> []
     && audit_counter_order
          [ "@a() -> i64:\n    __sla_macro1_twice = 1\n    return 0\n" ]
        = []);
  check "align delta by minima"
    (counter_align_delta
       ~cached:"@b() -> i64:\n    sla_t10 = 1\nL_SLA_IF_20:\n\
                __sla_macro2_twice = sla_t10\n    return sla_t10\n"
       ~fresh:"@b() -> i64:\n    sla_t2 = 1\nL_SLA_IF_1:\n\
               __sla_macro0_twice = sla_t2\n    return sla_t2\n"
     = Some { reg = 8; label = 19; str_const = 0; macro_ = 2 });
  check "align delta shifted section byte-exact"
    (let cached =
       "@b() -> i64:\n    sla_t10 = 1\n    sla_t12 = sla_t10\n\
        L_SLA_IF_20:\n    return sla_t12\n" in
     let fresh =
       "@b() -> i64:\n    sla_t2 = 1\n    sla_t4 = sla_t2\n\
        L_SLA_IF_1:\n    return sla_t4\n" in
     match counter_align_delta ~cached ~fresh with
     | Some delta ->
         shift_sa_section ~from:zero_counters ~into:delta fresh
         = cached
     | None -> false);
  check "align delta rejects str set mismatch"
    (counter_align_delta
       ~cached:"@b() -> i64:\n    sla_t5 = &SLA_STR_2\n\
                return sla_t5\n"
       ~fresh:"@b() -> i64:\n    sla_t1 = &SLA_STR_1\n\
               return sla_t1\n"
     = None);
  check "align delta rejects family presence mismatch"
    (counter_align_delta
       ~cached:"@b() -> i64:\nL_SLA_IF_7:\n    return 0\n"
       ~fresh:"@b() -> i64:\n    return 0\n"
     = None);

  (* layer 2b step 10: splice_changed synthetics *)
  let body3 =
    [ "@a() -> i64:\n    sla_t1 = 1\n    sla_t2 = sla_t1\n\
       return sla_t2\n\n";
      "@b() -> i64:\n    sla_t3 = 2\n    sla_t4 = sla_t3\n\
       L_SLA_IF_5:\n    return sla_t4\n\n";
      "@main() -> i64:\n    sla_t5 = 3\n    return sla_t5\n\n" ]
  in
  check "splice_changed aligns fresh onto cached slot"
    (splice_changed ~body:body3 ~index:1
       ~fresh:"@b() -> i64:\n    sla_t1 = 9\n    sla_t2 = sla_t1\n\
               L_SLA_IF_1:\n    return sla_t2\n\n"
       ~tail:[]
     = Some
         ("@a() -> i64:\n    sla_t1 = 1\n    sla_t2 = sla_t1\n\
           return sla_t2\n\n"
          ^ "@b() -> i64:\n    sla_t3 = 9\n    sla_t4 = sla_t3\n\
             L_SLA_IF_5:\n    return sla_t4\n\n"
          ^ "@main() -> i64:\n    sla_t5 = 3\n    return sla_t5\n\n"));
  check "splice_changed rejects wider fresh span"
    (splice_changed ~body:body3 ~index:1
       ~fresh:"@b() -> i64:\n    sla_t1 = 9\n    sla_t2 = sla_t1\n\
               sla_t3 = sla_t2\nL_SLA_IF_1:\n    return sla_t3\n\n"
       ~tail:[]
     = None);
  check "splice_changed rejects str set mismatch"
    (splice_changed ~body:body3 ~index:1
       ~fresh:"@b() -> i64:\n    sla_t1 = &SLA_STR_1\n\
               sla_t2 = sla_t1\nL_SLA_IF_1:\n    return sla_t2\n\n"
       ~tail:[]
     = None);
  check "splice_changed rejects out of range index"
    (splice_changed ~body:body3 ~index:3
       ~fresh:(List.nth body3 1) ~tail:[]
     = None);
  check "splice_changed rejects unaudited previous body"
    (splice_changed
       ~body:[ "@a() -> i64:\n    sla_t1 = 1\n    return sla_t1\n\n";
               "@main() -> i64:\n    sla_t9 = 3\n    return sla_t9\n\n" ]
       ~index:1
       ~fresh:"@main() -> i64:\n    sla_t1 = 3\n    return sla_t1\n\n"
       ~tail:[]
     = None);

  (* layer 2b step 11: skeleton-lower one changed def from
     source (single-def program), splice into previous whole
     lowering, byte-diff against new whole lowering *)
  let whole_v1 =
    Sla_frontend.compile_to_sa
      "fn helper() -> i32 { return 40; } \
       fn main() -> i32 { return helper() + 2; }"
  in
  let whole_v2 =
    Sla_frontend.compile_to_sa
      "fn helper() -> i32 { return 41; } \
       fn main() -> i32 { return helper() + 2; }"
  in
  let fresh_helper41 =
    Sla_frontend.compile_to_sa "fn helper() -> i32 { return 41; }"
  in
  check "single changed const byte-exact vs whole"
    (splice_single_changed ~prev_out:whole_v1 ~name:"helper"
       ~fresh_out:fresh_helper41
     = Some whole_v2);
  check "fresh section extracted from single lowering"
    (match fresh_section_of_single ~out:fresh_helper41 ~name:"helper" with
     | Some section -> contains section "@helper" && contains section "41"
     | None -> false);
  check "fresh section rejects wrong name"
    (fresh_section_of_single ~out:fresh_helper41 ~name:"main" = None);
  check "fresh section rejects multi-def lowering"
    (fresh_section_of_single ~out:whole_v2 ~name:"helper" = None);
  check "splice single rejects unknown name"
    (splice_single_changed ~prev_out:whole_v1 ~name:"nope"
       ~fresh_out:fresh_helper41
     = None);
  (* middle definition: counter continuation on both sides *)
  let mid_v1 =
    Sla_frontend.compile_to_sa
      "fn a() -> i32 { return 1; } \
       fn b() -> i32 { return 40; } \
       fn main() -> i32 { return a() + b(); }"
  in
  let mid_v2 =
    Sla_frontend.compile_to_sa
      "fn a() -> i32 { return 1; } \
       fn b() -> i32 { return 41; } \
       fn main() -> i32 { return a() + b(); }"
  in
  check "single changed middle def byte-exact vs whole"
    (splice_single_changed ~prev_out:mid_v1 ~name:"b"
       ~fresh_out:
         (Sla_frontend.compile_to_sa "fn b() -> i32 { return 41; }")
     = Some mid_v2);
  (* changed def needing a tail the previous lowering lacks:
     print-bool head helper + consts -> None, fall back *)
  check "single changed needing new tail falls back"
    (splice_single_changed ~prev_out:whole_v1 ~name:"helper"
       ~fresh_out:
         (Sla_frontend.compile_to_sa
            "fn helper() -> i32 { println(\"{}\", true); return 41; }")
     = None);
  (* string const renumbered by skeleton (cached slot is
     SLA_STR_2, fresh single is SLA_STR_1) -> None *)
  let str_v1 =
    Sla_frontend.compile_to_sa
      "fn a() -> i32 { println(\"first\"); return 1; } \
       fn helper() -> i32 { println(\"second\"); return 40; } \
       fn main() -> i32 { return a() + helper(); }"
  in
  check "single changed str renumber falls back"
    (splice_single_changed ~prev_out:str_v1 ~name:"helper"
       ~fresh_out:
         (Sla_frontend.compile_to_sa
            "fn helper() -> i32 { println(\"second\"); return 41; }")
     = None);

  (* layer 2b step 12: skeleton with sibling signatures,
     types and consts; changed def references all three *)
  let skel_src_v1 =
    "const LIMIT: i32 = 40; struct Point { x: i32, y: i32 } \
     fn helper(p: Point) -> i32 { return p.x + LIMIT; } \
     fn main() -> i32 { let q = Point { x: 1, y: 2 }; \
     return helper(q) + 2; }"
  in
  let skel_src_v2 =
    "const LIMIT: i32 = 40; struct Point { x: i32, y: i32 } \
     fn helper(p: Point) -> i32 { return p.x + LIMIT; } \
     fn main() -> i32 { let q = Point { x: 1, y: 2 }; \
     return helper(q) + 3; }"
  in
  let skel_fresh =
    match
      skeleton_program (Sla_parser.parse_source skel_src_v2)
        ~name:"main"
    with
    | Some prog -> Some (Sla_lower.lower_program prog)
    | None -> None
  in
  check "skeleton program built for changed main"
    (skel_fresh <> None);
  check "skeleton changed main byte-exact vs whole"
    (match skel_fresh with
     | Some fresh_out ->
         splice_skeleton_changed
           ~prev_out:(Sla_frontend.compile_to_sa skel_src_v1)
           ~name:"main" ~fresh_out
         = Some (Sla_frontend.compile_to_sa skel_src_v2)
     | None -> false);
  check "skeleton fresh section is the changed func"
    (match skel_fresh with
     | Some fresh_out -> (
         match
           fresh_section_of_skeleton ~out:fresh_out ~name:"main"
         with
         | Some section ->
             contains section "@main" && contains section "helper"
         | None -> false)
     | None -> false);
  check "skeleton rejects unknown changed name"
    (skeleton_program (Sla_parser.parse_source skel_src_v2)
       ~name:"nope"
     = None);
  check "skeleton fresh rejects whole lowering"
    (fresh_section_of_skeleton
       ~out:(Sla_frontend.compile_to_sa skel_src_v2) ~name:"main"
     = None);
  (* changed middle def referencing a later sibling + const *)
  let mid2_v1 =
    "const K: i32 = 10; fn a() -> i32 { return 1; } \
     fn b() -> i32 { return a() + K + 40; } \
     fn main() -> i32 { return b(); }"
  in
  let mid2_v2 =
    "const K: i32 = 10; fn a() -> i32 { return 1; } \
     fn b() -> i32 { return a() + K + 41; } \
     fn main() -> i32 { return b(); }"
  in
  check "skeleton changed middle def byte-exact vs whole"
    (match
       skeleton_program (Sla_parser.parse_source mid2_v2) ~name:"b"
     with
     | Some prog ->
         splice_skeleton_changed
           ~prev_out:(Sla_frontend.compile_to_sa mid2_v1) ~name:"b"
           ~fresh_out:(Sla_lower.lower_program prog)
         = Some (Sla_frontend.compile_to_sa mid2_v2)
     | None -> false);

  (* layer 2b step 13: source end-to-end entry with fallback
     reasons; positives byte-exact vs whole lowering *)
  check "source e2e changed main byte-exact vs whole"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa skel_src_v1)
       ~name:"main" ~source:skel_src_v2
     = Ok (Sla_frontend.compile_to_sa skel_src_v2));
  check "source e2e changed middle def byte-exact vs whole"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa mid2_v1) ~name:"b"
       ~source:mid2_v2
     = Ok (Sla_frontend.compile_to_sa mid2_v2));
  check "source e2e unknown changed falls back with reason"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa skel_src_v1)
       ~name:"nope" ~source:skel_src_v2
     = Error (Unknown_changed "nope"));
  check "source e2e generic sibling falls back with reason"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa skel_src_v1)
       ~name:"main"
       ~source:
         ("fn id<T>(x: T) -> T { return x; } " ^ skel_src_v2)
     = Error (Generic_sibling "id"));
  check "source e2e duplicate changed falls back with reason"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa skel_src_v1)
       ~name:"main"
       ~source:(skel_src_v2 ^ " fn main() -> i32 { return 0; }")
     = Error (Duplicate_changed "main"));
  check "source e2e parse failure falls back with reason"
    (match
       splice_source_changed
         ~prev_out:(Sla_frontend.compile_to_sa skel_src_v1)
         ~name:"main" ~source:"fn main( -> i32 { return 3; }"
     with
     | Error (Parse_failed _) -> true
     | _ -> false);
  (* changed def needing a tail the previous lowering lacks *)
  check "source e2e splice rejected falls back with reason"
    (splice_source_changed ~prev_out:whole_v1 ~name:"helper"
       ~source:
         "fn helper() -> i32 { println(\"{}\", true); \
          return 41; } fn main() -> i32 { return helper() + 2; }"
     = Error Splice_rejected);
  check "fallback reason names are stable"
    (fallback_reason_name (Generic_sibling "id")
     = "generic_sibling: id"
     && fallback_reason_name Splice_rejected = "splice_rejected");

  (* layer 2b step 14: caller entry behind a flag; whole is
     a caller-owned thunk, run only when disabled/fallback *)
  let whole_calls = ref 0 in
  let whole_v2 () =
    incr whole_calls;
    Sla_frontend.compile_to_sa skel_src_v2
  in
  check "caller disabled runs whole once, byte-exact"
    (compile_changed_or_whole ~enabled:false
       ~prev_out:(Sla_frontend.compile_to_sa skel_src_v1)
       ~name:"main" ~source:skel_src_v2 ~whole:whole_v2
     = (Sla_frontend.compile_to_sa skel_src_v2, Whole_disabled)
     && !whole_calls = 1);
  check "caller enabled splices without running whole"
    (compile_changed_or_whole ~enabled:true
       ~prev_out:(Sla_frontend.compile_to_sa skel_src_v1)
       ~name:"main" ~source:skel_src_v2 ~whole:whole_v2
     = (Sla_frontend.compile_to_sa skel_src_v2, Spliced)
     && !whole_calls = 1);
  check "caller enabled fallback runs whole once with reason"
    (compile_changed_or_whole ~enabled:true
       ~prev_out:(Sla_frontend.compile_to_sa skel_src_v1)
       ~name:"nope" ~source:skel_src_v2 ~whole:whole_v2
     = ( Sla_frontend.compile_to_sa skel_src_v2,
         Whole_fallback (Unknown_changed "nope") )
     && !whole_calls = 2);
  check "caller outcome names are stable"
    (compile_outcome_name Spliced = "spliced"
     && compile_outcome_name Whole_disabled = "whole_disabled"
     && compile_outcome_name
          (Whole_fallback (Unknown_changed "nope"))
        = "whole_fallback: unknown_changed: nope");
  check "flag value defaults on, explicit off only"
    (enabled_of_flag_value (Some "1")
     && enabled_of_flag_value (Some "true")
     && enabled_of_flag_value (Some "on")
     && enabled_of_flag_value None
     && not (enabled_of_flag_value (Some "0"))
     && not (enabled_of_flag_value (Some "false"))
     && not (enabled_of_flag_value (Some "off"))
     && not (enabled_of_flag_value (Some "yes"))
     && not (enabled_of_flag_value (Some "")));

  (* layer 2b step 15: single-change detection from the
     previous source, plus the prev-pair caller entry *)
  check "detect single changed func"
    (single_changed_def ~prev_source:mid2_v1 ~source:mid2_v2
     = Ok "b");
  check "detect no change falls back"
    (single_changed_def ~prev_source:mid2_v1 ~source:mid2_v1
     = Error No_change);
  check "detect multiple changed falls back with names"
    (single_changed_def ~prev_source:mid2_v1
       ~source:
         "const K: i32 = 10; fn a() -> i32 { return 2; } \
          fn b() -> i32 { return a() + K + 41; } \
          fn main() -> i32 { return b(); }"
     = Error (Multiple_changed [ "a"; "b" ]));
  check "detect lone const change falls back"
    (single_changed_def ~prev_source:mid2_v1
       ~source:
         "const K: i32 = 11; fn a() -> i32 { return 1; } \
          fn b() -> i32 { return a() + K + 40; } \
          fn main() -> i32 { return b(); }"
     = Error (Non_func_changed "K"));
  check "detect added def is structure change"
    (single_changed_def ~prev_source:mid2_v1
       ~source:(mid2_v2 ^ " fn extra() -> i32 { return 0; }")
     = Error Structure_changed);
  let prev_calls = ref 0 in
  let whole_mid2 () =
    incr prev_calls;
    Sla_frontend.compile_to_sa mid2_v2
  in
  check "prev-pair enabled splices detected def, no whole"
    (compile_prev_or_whole ~enabled:true ~prev_source:mid2_v1
       ~prev_out:(Sla_frontend.compile_to_sa mid2_v1)
       ~source:mid2_v2 ~whole:whole_mid2
     = (Sla_frontend.compile_to_sa mid2_v2, Spliced)
     && !prev_calls = 0);
  check "prev-pair enabled multiple runs whole once"
    (match
       compile_prev_or_whole ~enabled:true ~prev_source:mid2_v1
         ~prev_out:(Sla_frontend.compile_to_sa mid2_v1)
         ~source:
           "const K: i32 = 10; fn a() -> i32 { return 2; } \
            fn b() -> i32 { return a() + K + 41; } \
            fn main() -> i32 { return b(); }"
         ~whole:whole_mid2
     with
     | _, Whole_fallback (Multiple_changed [ "a"; "b" ]) ->
         !prev_calls = 1
     | _ -> false);
  check "prev-pair disabled runs whole once"
    (compile_prev_or_whole ~enabled:false ~prev_source:mid2_v1
       ~prev_out:(Sla_frontend.compile_to_sa mid2_v1)
       ~source:mid2_v2 ~whole:whole_mid2
     = (Sla_frontend.compile_to_sa mid2_v2, Whole_disabled)
     && !prev_calls = 2);
  (* layer 2b step 17: exact no-change returns prev_out,
     whole (which would lower mid2_v2 here) never runs *)
  check "prev-pair exact no-change returns prev_out, no whole"
    (compile_prev_or_whole ~enabled:true ~prev_source:mid2_v1
       ~prev_out:(Sla_frontend.compile_to_sa mid2_v1)
       ~source:mid2_v1 ~whole:whole_mid2
     = (Sla_frontend.compile_to_sa mid2_v1, Cached_no_change)
     && !prev_calls = 2
     && compile_outcome_name Cached_no_change
        = "cached_no_change");
  check "detection reason names are stable"
    (fallback_reason_name No_change = "no_change"
     && fallback_reason_name (Multiple_changed [ "a"; "b" ])
        = "multiple_changed: a,b"
     && fallback_reason_name (Non_func_changed "K")
        = "non_func_changed: K"
     && fallback_reason_name Structure_changed
        = "structure_changed");

  (* layer 2b step 21: lone single-method impl change
     splices byte-exact; multi-method / duplicate impls
     refuse and run whole once *)
  let impl_v1 =
    "struct C { n: i32 } \
     impl C { fn bump(self) -> i32 { self.n = self.n + 1; \
     return self.n; } } \
     fn main() -> i32 { let a = C { n: 1 }; \
     return a.bump() * 10 + a.n; }"
  in
  let impl_v2 =
    "struct C { n: i32 } \
     impl C { fn bump(self) -> i32 { self.n = self.n + 2; \
     return self.n; } } \
     fn main() -> i32 { let a = C { n: 1 }; \
     return a.bump() * 10 + a.n; }"
  in
  check "detect single changed impl"
    (single_changed_def ~prev_source:impl_v1 ~source:impl_v2
     = Ok "impl:C.bump");
  check "source e2e changed impl method byte-exact vs whole"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa impl_v1)
       ~name:"impl:C" ~source:impl_v2
     = Ok (Sla_frontend.compile_to_sa impl_v2));
  let impl_calls = ref 0 in
  let whole_impl () =
    incr impl_calls;
    Sla_frontend.compile_to_sa impl_v2
  in
  check "prev-pair impl splices detected def, no whole"
    (compile_prev_or_whole ~enabled:true ~prev_source:impl_v1
       ~prev_out:(Sla_frontend.compile_to_sa impl_v1)
       ~source:impl_v2 ~whole:whole_impl
     = (Sla_frontend.compile_to_sa impl_v2, Spliced)
     && !impl_calls = 0);
  let multi_v1 =
    "struct C { n: i32 } \
     impl C { fn bump(self) -> i32 { return self.n + 1; } \
     fn get(self) -> i32 { return self.n; } } \
     fn main() -> i32 { let a = C { n: 1 }; \
     return a.bump() + a.get(); }"
  in
  let multi_v2 =
    "struct C { n: i32 } \
     impl C { fn bump(self) -> i32 { return self.n + 2; } \
     fn get(self) -> i32 { return self.n; } } \
     fn main() -> i32 { let a = C { n: 1 }; \
     return a.bump() + a.get(); }"
  in
  check "multi-method impl change refuses splice"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa multi_v1)
       ~name:"impl:C" ~source:multi_v2
     = Error Splice_rejected);
  (* layer 2b step 22: detection pinpoints the one changed
     method of a multi-method impl; named splice byte-exact,
     two changed methods refuse as multiple *)
  check "detect changed method in multi-method impl"
    (single_changed_def ~prev_source:multi_v1 ~source:multi_v2
     = Ok "impl:C.bump");
  check "named method splice byte-exact vs whole"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa multi_v1)
       ~name:"impl:C.bump" ~source:multi_v2
     = Ok (Sla_frontend.compile_to_sa multi_v2));
  let multi_calls = ref 0 in
  let whole_multi () =
    incr multi_calls;
    Sla_frontend.compile_to_sa multi_v2
  in
  check "prev-pair multi-method impl splices, no whole"
    (compile_prev_or_whole ~enabled:true ~prev_source:multi_v1
       ~prev_out:(Sla_frontend.compile_to_sa multi_v1)
       ~source:multi_v2 ~whole:whole_multi
     = (Sla_frontend.compile_to_sa multi_v2, Spliced)
     && !multi_calls = 0);
  let multi_v3 =
    "struct C { n: i32 } \
     impl C { fn bump(self) -> i32 { return self.n + 2; } \
     fn get(self) -> i32 { return self.n + 3; } } \
     fn main() -> i32 { let a = C { n: 1 }; \
     return a.bump() + a.get(); }"
  in
  check "two changed methods refuse as multiple"
    (single_changed_def ~prev_source:multi_v1 ~source:multi_v3
     = Error (Multiple_changed [ "impl:C.bump"; "impl:C.get" ]));
  check "unknown named method refuses with reason"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa multi_v1)
       ~name:"impl:C.nope" ~source:multi_v2
     = Error (Unknown_changed "impl:C.nope"));
  let dup_v1 =
    "struct C { n: i32 } \
     impl C { fn bump(self) -> i32 { return self.n + 1; } } \
     impl C { fn get(self) -> i32 { return self.n; } } \
     fn main() -> i32 { let a = C { n: 1 }; \
     return a.bump() + a.get(); }"
  in
  let dup_v2 =
    "struct C { n: i32 } \
     impl C { fn bump(self) -> i32 { return self.n + 1; } } \
     impl C { fn get(self) -> i32 { return self.n + 2; } } \
     fn main() -> i32 { let a = C { n: 1 }; \
     return a.bump() + a.get(); }"
  in
  check "duplicate impl change refuses with reason"
    (single_changed_def ~prev_source:dup_v1 ~source:dup_v2
     = Ok "impl:C#2"
     && splice_source_changed
          ~prev_out:(Sla_frontend.compile_to_sa dup_v1)
          ~name:"impl:C#2" ~source:dup_v2
        = Error (Duplicate_changed "impl:C#2"));
  check "impl change with generic sibling falls back"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa impl_v1)
       ~name:"impl:C"
       ~source:("fn id<T>(x: T) -> T { return x; } " ^ impl_v2)
     = Error (Generic_sibling "id"));

  (* layer 2b step 16: prev-pair persistence + gated entry +
     compile_to_sa wiring behind SLA_DEFCACHE *)
  Unix.putenv "SLA_DEFCACHE" "";
  let cache_dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "sla-defcache-probe-%d" (Unix.getpid ()))
  in
  let write_file path data =
    let oc = open_out_bin path in
    output_string oc data;
    close_out oc
  in
  save_prev_pair ~dir:cache_dir ~key:"/probe/a.sla"
    ~source:"fn a() {}\n\000tail" ~out:"out\nbytes\000";
  check "prev pair persistence roundtrip byte-exact"
    (load_prev_pair ~dir:cache_dir ~key:"/probe/a.sla"
     = Ok
         { prev_source = "fn a() {}\n\000tail";
           prev_out = "out\nbytes\000" });
  check "prev pair missing falls back with reason"
    (load_prev_pair ~dir:cache_dir ~key:"/probe/absent.sla"
     = Error Prev_missing);
  let pair_path = prev_pair_path ~dir:cache_dir ~key:"/probe/a.sla" in
  write_file pair_path "garbage without header";
  check "prev pair garbage is corrupt"
    (match load_prev_pair ~dir:cache_dir ~key:"/probe/a.sla" with
     | Error (Prev_corrupt _) -> true
     | _ -> false);
  save_prev_pair ~dir:cache_dir ~key:"/probe/a.sla" ~source:"src"
    ~out:"out";
  let ic = open_in_bin pair_path in
  let saved = really_input_string ic (in_channel_length ic) in
  close_in ic;
  write_file pair_path
    (String.sub saved 0 (String.length saved - 1) ^ "X");
  check "prev pair flipped payload byte is corrupt"
    (match load_prev_pair ~dir:cache_dir ~key:"/probe/a.sla" with
     | Error (Prev_corrupt _) -> true
     | _ -> false);
  write_file pair_path
    (String.sub saved 0 (String.length saved - 2));
  check "prev pair truncated is corrupt"
    (match load_prev_pair ~dir:cache_dir ~key:"/probe/a.sla" with
     | Error (Prev_corrupt _) -> true
     | _ -> false);
  write_file pair_path
    ("sla-defcache-prev 999 0.0\n3 3 "
    ^ Digest.to_hex (Digest.string "srcout") ^ "\nsrcout");
  check "prev pair foreign version falls back with reason"
    (match load_prev_pair ~dir:cache_dir ~key:"/probe/a.sla" with
     | Error (Prev_version _) -> true
     | _ -> false);
  let cached_calls = ref 0 in
  let b_pair_ino = ref 0 in
  let whole_of src () =
    incr cached_calls;
    Sla_frontend.compile_to_sa src
  in
  check "cached disabled runs whole once, writes no cache"
    (compile_cached_or_whole ~enabled:false ~dir:cache_dir
       ~key:"/probe/b.sla" ~source:mid2_v1
       ~whole:(whole_of mid2_v1)
     = (Sla_frontend.compile_to_sa mid2_v1, Whole_disabled)
     && !cached_calls = 1
     && not
          (Sys.file_exists
             (prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla")));
  check "cached enabled first run whole fallback prev_missing"
    (compile_cached_or_whole ~enabled:true ~dir:cache_dir
       ~key:"/probe/b.sla" ~source:mid2_v1
       ~whole:(whole_of mid2_v1)
     = ( Sla_frontend.compile_to_sa mid2_v1,
         Whole_fallback Prev_missing )
     && !cached_calls = 2);
  b_pair_ino :=
    (Unix.stat
       (prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla"))
      .Unix.st_ino;
  check "cached enabled same source cached_no_change, no whole"
    (compile_cached_or_whole ~enabled:true ~dir:cache_dir
       ~key:"/probe/b.sla" ~source:mid2_v1
       ~whole:(whole_of mid2_v1)
     = (Sla_frontend.compile_to_sa mid2_v1, Cached_no_change)
     && !cached_calls = 2);
  (* layer 2b step 18: cached_no_change skips the pair
     rewrite, so the file identity (inode) is untouched;
     the splice below still refreshes via tmp+rename, whose
     inode coexisted with the old file and so must differ *)
  check "cached pair unchanged after cached_no_change, no rewrite"
    ((Unix.stat
        (prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla"))
       .Unix.st_ino
     = !b_pair_ino
     &&
     match load_prev_pair ~dir:cache_dir ~key:"/probe/b.sla" with
     | Ok pair ->
         pair.prev_source = mid2_v1
         && pair.prev_out = Sla_frontend.compile_to_sa mid2_v1
     | Error _ -> false);
  check "cached enabled single change splices, no whole"
    (compile_cached_or_whole ~enabled:true ~dir:cache_dir
       ~key:"/probe/b.sla" ~source:mid2_v2
       ~whole:(whole_of mid2_v2)
     = (Sla_frontend.compile_to_sa mid2_v2, Spliced)
     && !cached_calls = 2);
  check "cached pair refreshed after splice"
    ((Unix.stat
        (prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla"))
       .Unix.st_ino
     <> !b_pair_ino
     &&
     match load_prev_pair ~dir:cache_dir ~key:"/probe/b.sla" with
     | Ok pair ->
         pair.prev_source = mid2_v2
         && pair.prev_out = Sla_frontend.compile_to_sa mid2_v2
     | Error _ -> false);
  write_file
    (prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla")
    "corrupt";
  check "cached enabled corrupt cache whole once, then healed"
    (match
       compile_cached_or_whole ~enabled:true ~dir:cache_dir
         ~key:"/probe/b.sla" ~source:mid2_v2
         ~whole:(whole_of mid2_v2)
     with
     | out, Whole_fallback (Prev_corrupt _) ->
         out = Sla_frontend.compile_to_sa mid2_v2
         && !cached_calls = 3
         && (match
               load_prev_pair ~dir:cache_dir ~key:"/probe/b.sla"
             with
             | Ok pair -> pair.prev_source = mid2_v2
             | Error _ -> false)
     | _ -> false);
  (* layer 2b step 19: per-process temp file.  A stale shared
     [.tmp] (another writer's, or a crashed old version's) is
     neither read nor clobbered by a save, the pair still
     round-trips, and no pid temp is left behind. *)
  let stale_tmp =
    prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla" ^ ".tmp"
  in
  write_file stale_tmp "stale-shared-tmp";
  save_prev_pair ~dir:cache_dir ~key:"/probe/b.sla"
    ~source:mid2_v1 ~out:(Sla_frontend.compile_to_sa mid2_v1);
  check "save ignores stale shared tmp, leaves no pid tmp"
    (let ic = open_in_bin stale_tmp in
     let stale = really_input_string ic (in_channel_length ic) in
     close_in ic;
     stale = "stale-shared-tmp"
     && not
          (Sys.file_exists
             (Printf.sprintf "%s.tmp.%d"
                (prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla")
                (Unix.getpid ())))
     && (match load_prev_pair ~dir:cache_dir ~key:"/probe/b.sla" with
         | Ok pair -> pair.prev_source = mid2_v1
         | Error _ -> false));
  (* layer 2b step 20: canonical cache key.  Spellings of
     one file share one prev pair; a clean absolute key is
     unchanged (old pairs keep hitting); distinct files and
     root-clamped [..] stay distinct/correct. *)
  check "canonical key: dot and dotdot spellings share pair"
    (prev_pair_path ~dir:cache_dir ~key:"/probe/./b.sla"
     = prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla"
     && prev_pair_path ~dir:cache_dir ~key:"/probe/sub/../b.sla"
        = prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla"
     && prev_pair_path ~dir:cache_dir ~key:"//probe//b.sla"
        = prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla");
  check "canonical key: relative spellings share pair"
    (prev_pair_path ~dir:cache_dir ~key:"rel20.sla"
     = prev_pair_path ~dir:cache_dir ~key:"./rel20.sla"
     && prev_pair_path ~dir:cache_dir ~key:"rel20.sla"
        = prev_pair_path ~dir:cache_dir
            ~key:(Filename.concat (Sys.getcwd ()) "rel20.sla"));
  check "canonical key: distinct files, root clamp"
    (prev_pair_path ~dir:cache_dir ~key:"/probe/c.sla"
     <> prev_pair_path ~dir:cache_dir ~key:"/probe/b.sla"
     && prev_pair_path ~dir:cache_dir ~key:"/../../b.sla"
        = prev_pair_path ~dir:cache_dir ~key:"/b.sla"
     && canonical_key "/probe/b.sla" = "/probe/b.sla");
  check "has_import detects import definitions only"
    (has_import "@import \"x.sla\";\nfn main() -> i32 { return 0; }"
     && not (has_import mid2_v1));
  check "persistence reason names are stable"
    (fallback_reason_name Prev_missing = "prev_missing"
     && fallback_reason_name (Prev_corrupt "x") = "prev_corrupt: x"
     && fallback_reason_name (Prev_version "v") = "prev_version: v");
  (* real call site: compile_to_sa with a filename, gated *)
  let wire_dir = cache_dir ^ "-wire" in
  Unix.putenv "SLA_DEFCACHE_DIR" wire_dir;
  Unix.putenv "SLA_DEFCACHE" "1";
  let wire_file = "/probe/wired.sla" in
  check "wired compile_to_sa first run byte-exact, pair saved"
    (Sla_frontend.compile_to_sa ~filename:wire_file mid2_v1
     = Sla_frontend.compile_to_sa mid2_v1
     && Sys.file_exists (prev_pair_path ~dir:wire_dir ~key:wire_file));
  check "wired compile_to_sa same source byte-exact vs whole"
    (Sla_frontend.compile_to_sa ~filename:wire_file mid2_v1
     = Sla_frontend.compile_to_sa mid2_v1
     && (match load_prev_pair ~dir:wire_dir ~key:wire_file with
         | Ok pair ->
             pair.prev_source = mid2_v1
             && pair.prev_out
                = Sla_frontend.compile_to_sa mid2_v1
         | Error _ -> false));
  check "wired compile_to_sa single change byte-exact vs whole"
    (Sla_frontend.compile_to_sa ~filename:wire_file mid2_v2
     = Sla_frontend.compile_to_sa mid2_v2
     && (match load_prev_pair ~dir:wire_dir ~key:wire_file with
         | Ok pair -> pair.prev_source = mid2_v2
         | Error _ -> false));
  Unix.putenv "SLA_DEFCACHE" "";
  let off_dir = cache_dir ^ "-off" in
  Unix.putenv "SLA_DEFCACHE_DIR" off_dir;
  check "wired compile_to_sa disabled byte-exact, no cache written"
    (Sla_frontend.compile_to_sa ~filename:wire_file mid2_v1
     = Sla_frontend.compile_to_sa mid2_v1
     && not (Sys.file_exists off_dir));

  (* layer 2b step 23: trait/macro section splice audit.
     Lone macro/trait section change -> Non_func_changed
     whole fallback; macro-calling function change splices
     byte-exact (skeleton keeps the macro decl, macro
     counter audit aligns the fresh span even when an
     earlier sibling expanded the same macro); expansion
     growth before a later macro user refuses.  Trait
     decls are textual only in the current parser subset:
     whole lowering rejects them, so no persisted prev
     pair can exist for a trait source (the "prev" below
     is hand-fed to prove the entry still never splices);
     detection names the changed function, the entry
     refuses Parse_failed, whole runs exactly as whole. *)
  let macro_v1 =
    "macro twice(out: i32, v) { out = v + v; } \
     fn a() -> i32 { return twice(3); } \
     fn main() -> i32 { return a() + twice(4); }"
  in
  let macro_def_v2 =
    "macro twice(out: i32, v) { out = v + v + 1; } \
     fn a() -> i32 { return twice(3); } \
     fn main() -> i32 { return a() + twice(4); }"
  in
  check "detect lone macro change falls back"
    (single_changed_def ~prev_source:macro_v1 ~source:macro_def_v2
     = Error (Non_func_changed "twice"));
  let macro_calls = ref 0 in
  check "prev-pair macro change runs whole once, byte-exact"
    (compile_prev_or_whole ~enabled:true ~prev_source:macro_v1
       ~prev_out:(Sla_frontend.compile_to_sa macro_v1)
       ~source:macro_def_v2
       ~whole:(fun () ->
          incr macro_calls;
          Sla_frontend.compile_to_sa macro_def_v2)
     = ( Sla_frontend.compile_to_sa macro_def_v2,
         Whole_fallback (Non_func_changed "twice") )
     && !macro_calls = 1
     && Sla_frontend.compile_to_sa macro_v1
        <> Sla_frontend.compile_to_sa macro_def_v2);
  check "macro name itself never splices"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa macro_v1)
       ~name:"twice" ~source:macro_def_v2
     = Error (Unknown_changed "twice"));
  let macro_fn_v2 =
    "macro twice(out: i32, v) { out = v + v; } \
     fn a() -> i32 { return twice(3); } \
     fn main() -> i32 { return a() + twice(5); }"
  in
  check "detect macro-calling func change"
    (single_changed_def ~prev_source:macro_v1 ~source:macro_fn_v2
     = Ok "main");
  check "macro-calling func splice byte-exact vs whole"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa macro_v1)
       ~name:"main" ~source:macro_fn_v2
     = Ok (Sla_frontend.compile_to_sa macro_fn_v2));
  let macro_fn_calls = ref 0 in
  check "prev-pair macro-calling func splices, no whole"
    (compile_prev_or_whole ~enabled:true ~prev_source:macro_v1
       ~prev_out:(Sla_frontend.compile_to_sa macro_v1)
       ~source:macro_fn_v2
       ~whole:(fun () ->
          incr macro_fn_calls;
          Sla_frontend.compile_to_sa macro_fn_v2)
     = (Sla_frontend.compile_to_sa macro_fn_v2, Spliced)
     && !macro_fn_calls = 0);
  let macro_grow_v1 =
    "macro twice(out: i32, v) { out = v + v; } \
     fn a() -> i32 { return twice(3); } \
     fn main() -> i32 { return a() + twice(4); } \
     fn z() -> i32 { return twice(9); }"
  in
  let macro_grow_v2 =
    "macro twice(out: i32, v) { out = v + v; } \
     fn a() -> i32 { return twice(3); } \
     fn main() -> i32 { return a() + twice(4) + twice(5); } \
     fn z() -> i32 { return twice(9); }"
  in
  check "macro expansion growth refuses splice, whole exact"
    (match
       compile_prev_or_whole ~enabled:true
         ~prev_source:macro_grow_v1
         ~prev_out:(Sla_frontend.compile_to_sa macro_grow_v1)
         ~source:macro_grow_v2
         ~whole:(fun () -> Sla_frontend.compile_to_sa macro_grow_v2)
     with
     | out, Whole_fallback Splice_rejected ->
         out = Sla_frontend.compile_to_sa macro_grow_v2
     | _ -> false);
  (* same reg-suffix family, plain local: step 23 audit
     found this silently mis-spliced (x_4 for x_5) *)
  check "local-home suffix splice byte-exact vs whole"
    (splice_source_changed
       ~prev_out:(Sla_frontend.compile_to_sa
                    "fn a() -> i32 { return 1; } \
                     fn main() -> i32 { let x = a() + 1; \
                     return x * 2; }")
       ~name:"main"
       ~source:"fn a() -> i32 { return 1; } \
                fn main() -> i32 { let x = a() + 2; \
                return x * 2; }"
     = Ok (Sla_frontend.compile_to_sa
             "fn a() -> i32 { return 1; } \
              fn main() -> i32 { let x = a() + 2; \
              return x * 2; }"));
  let trait_v1 =
    "struct Point { x: i32, y: i32 } \
     trait Drawable { fn draw(self: Point) -> i32; } \
     fn main() -> i32 { return 1; }"
  in
  let trait_def_v2 =
    "struct Point { x: i32, y: i32 } \
     trait Drawable { fn draw(self: Point) -> i32; \
     fn area(self: Point) -> i32; } \
     fn main() -> i32 { return 1; }"
  in
  check "detect lone trait change falls back"
    (single_changed_def ~prev_source:trait_v1 ~source:trait_def_v2
     = Error (Non_func_changed "Drawable"));
  let trait_calls = ref 0 in
  check "prev-pair trait change runs whole once"
    (compile_prev_or_whole ~enabled:true ~prev_source:trait_v1
       ~prev_out:"prev" ~source:trait_def_v2
       ~whole:(fun () -> incr trait_calls; "whole")
     = ("whole", Whole_fallback (Non_func_changed "Drawable"))
     && !trait_calls = 1);
  let trait_fn_v2 =
    "struct Point { x: i32, y: i32 } \
     trait Drawable { fn draw(self: Point) -> i32; } \
     fn main() -> i32 { return 2; }"
  in
  check "detect func change in trait source"
    (single_changed_def ~prev_source:trait_v1 ~source:trait_fn_v2
     = Ok "main");
  check "trait source func change refuses splice"
    (match
       splice_source_changed ~prev_out:"prev" ~name:"main"
         ~source:trait_fn_v2
     with
     | Error (Parse_failed _) -> true
     | _ -> false);
  let trait_fn_calls = ref 0 in
  check "prev-pair trait source runs whole once with reason"
    (match
       compile_prev_or_whole ~enabled:true ~prev_source:trait_v1
         ~prev_out:"prev" ~source:trait_fn_v2
         ~whole:(fun () -> incr trait_fn_calls; "whole")
     with
     | "whole", Whole_fallback (Parse_failed _) ->
         !trait_fn_calls = 1
     | _ -> false);
  let whole_trait_error src =
    try
      ignore (Sla_frontend.compile_to_sa src);
      None
    with Sla_error.Error (_, msg) -> Some msg
  in
  check "whole lowering rejects trait source identically"
    (match
       (whole_trait_error trait_v1, whole_trait_error trait_fn_v2)
     with
     | Some a, Some b -> a = b
     | _ -> false);

  (* layer 2b step 24: wider local-home suffix corpus.
     closure_<name>_<reg>, <name>_slot_<reg> (for), parameter
     homes (bare names in SA), and prefix-colliding local
     names (L_ prefix, sla_t, SLA_STR_ prefix) in the
     changed middle definition, with an earlier sibling
     (nonzero delta) and a later sibling (far-side audit).
     Span-preserving changes must splice byte-exact vs the
     v2 whole lowering and via prev-pair with no whole run.
     Step 24 audit found real bugs here: [L_x_<reg>] homes
     were excluded from shift and span as if labels and
     silently mis-spliced; [sla_t_<reg>]/[SLA_STR_x_<reg>]
     homes shifted but were span-invisible, false-rejecting
     on a phantom reg gap. *)
  let splice_diff name ~changed v1 v2 =
    check (name ^ " splice byte-exact vs whole")
      (splice_source_changed
         ~prev_out:(Sla_frontend.compile_to_sa v1)
         ~name:changed ~source:v2
       = Ok (Sla_frontend.compile_to_sa v2)
       && Sla_frontend.compile_to_sa v1
          <> Sla_frontend.compile_to_sa v2);
    let calls = ref 0 in
    check (name ^ " prev-pair splices, no whole")
      (compile_prev_or_whole ~enabled:true ~prev_source:v1
         ~prev_out:(Sla_frontend.compile_to_sa v1) ~source:v2
         ~whole:(fun () ->
            incr calls;
            Sla_frontend.compile_to_sa v2)
       = (Sla_frontend.compile_to_sa v2, Spliced)
       && !calls = 0)
  in
  (* closure_<name>_<reg> is allocated but never emitted
     (calls inline): at a section start it leaves a reg gap
     and the exact-continuation audit refuses the splice --
     whole fallback byte-exact, never a guessed delta.
     After an emitted local the gap is section-internal and
     the same shape splices byte-exact. *)
  let closure_v1 =
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let f = |x: int| x + 1; return f(41); } \
     fn z() -> i32 { return a() + 3; }"
  in
  let closure_v2 =
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let f = |x: int| x + 2; return f(41); } \
     fn z() -> i32 { return a() + 3; }"
  in
  check "closure-at-start splice refuses, whole exact"
    (match
       compile_prev_or_whole ~enabled:true
         ~prev_source:closure_v1
         ~prev_out:(Sla_frontend.compile_to_sa closure_v1)
         ~source:closure_v2
         ~whole:(fun () -> Sla_frontend.compile_to_sa closure_v2)
     with
     | out, Whole_fallback Splice_rejected ->
         out = Sla_frontend.compile_to_sa closure_v2
         && Sla_frontend.compile_to_sa closure_v1 <> out
     | _ -> false);
  splice_diff "closure home after local" ~changed:"main"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let y = a() + 40; \
     let f = |x: int| x + 1; return f(y); } \
     fn z() -> i32 { return a() + 3; }"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let y = a() + 40; \
     let f = |x: int| x + 2; return f(y); } \
     fn z() -> i32 { return a() + 3; }";
  splice_diff "for slot home" ~changed:"main"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let s = 0; for i in 0..10 { s = s + i; } \
     return s; } \
     fn z() -> i32 { return a() + 3; }"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let s = 0; for i in 0..10 { s = s - i; } \
     return s; } \
     fn z() -> i32 { return a() + 3; }";
  splice_diff "param homes" ~changed:"mid"
    "fn a() -> i32 { return 1; } \
     fn mid(p: i32, q: i32) -> i32 { let r = p + q; return r * 2; } \
     fn z() -> i32 { return mid(a(), 3); }"
    "fn a() -> i32 { return 1; } \
     fn mid(p: i32, q: i32) -> i32 { let r = p + q; return r * 3; } \
     fn z() -> i32 { return mid(a(), 3); }";
  splice_diff "for+closure capture homes" ~changed:"main"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let s = 0; \
     for i in 0..3 { let f = |x: int| x + i; s = s + f(1); } \
     return s; } \
     fn z() -> i32 { return a() + 3; }"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let s = 0; \
     for i in 0..3 { let f = |x: int| x - i; s = s + f(1); } \
     return s; } \
     fn z() -> i32 { return a() + 3; }";
  splice_diff "L_ local home" ~changed:"main"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let L_x = a() + 1; return L_x * 2; } \
     fn z() -> i32 { return a() + 3; }"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let L_x = a() + 2; return L_x * 2; } \
     fn z() -> i32 { return a() + 3; }";
  splice_diff "L_ for slot home" ~changed:"main"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let s = 0; \
     for L_i in 0..10 { s = s + L_i; } return s; } \
     fn z() -> i32 { return a() + 3; }"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let s = 0; \
     for L_i in 0..10 { s = s - L_i; } return s; } \
     fn z() -> i32 { return a() + 3; }";
  splice_diff "L_ param home" ~changed:"mid"
    "fn a() -> i32 { return 1; } \
     fn mid(L_p: i32) -> i32 { return L_p * 2 + a(); } \
     fn z() -> i32 { return mid(3); }"
    "fn a() -> i32 { return 1; } \
     fn mid(L_p: i32) -> i32 { return L_p * 3 + a(); } \
     fn z() -> i32 { return mid(3); }";
  splice_diff "sla_t local home" ~changed:"main"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let sla_t = 1; return sla_t + a(); } \
     fn z() -> i32 { return a() + 3; }"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let sla_t = 2; return sla_t + a(); } \
     fn z() -> i32 { return a() + 3; }";
  splice_diff "SLA_STR_ local home" ~changed:"main"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let SLA_STR_x = 1; return SLA_STR_x + a(); } \
     fn z() -> i32 { return a() + 3; }"
    "fn a() -> i32 { return 1; } \
     fn main() -> i32 { let SLA_STR_x = 2; return SLA_STR_x + a(); } \
     fn z() -> i32 { return a() + 3; }";
  check_eq "shift L_ home but not L_ENTRY/L_SLA_ label"
    (fun s -> s)
    "L_ENTRY:\n    L_x_15 = add L_i_slot_16, sla_t21\n\
     L_SLA_IF_5:\n    br L_x_15 -> L_SLA_IF_5, L_SLA_IF_5\n"
    (shift_sa_section ~from:zero_counters
       ~into:{ zero_counters with reg = 10; label = 3 }
       "L_ENTRY:\n    L_x_5 = add L_i_slot_6, sla_t11\n\
        L_SLA_IF_2:\n    br L_x_5 -> L_SLA_IF_2, L_SLA_IF_2\n");

  (* layer 2b step 25: edit adds/removes an unemitted
     closure allocation at the changed section start *)
  let gap_cases = [
    ("closure added at middle start",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y + 1; } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let f = |x: int| x + 1; let y = a() + 40; return f(y); } fn z() -> i32 { return a() + 3; }");
    ("closure removed at middle start",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let f = |x: int| x + 1; let y = a() + 40; return f(y); } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y + 1; } fn z() -> i32 { return a() + 3; }");
    ("unused closure added at middle start",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y + 1; } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let f = |x: int| x + 1; let y = a() + 40; return y + 1; } fn z() -> i32 { return a() + 3; }");
    ("unused closure added at first start",
     "fn main() -> i32 { let y = 40; return y + 1; } fn z() -> i32 { return 3; }",
     "fn main() -> i32 { let f = |x: int| x + 1; let y = 40; return y + 1; } fn z() -> i32 { return 3; }");
    ("closure added at first start",
     "fn main() -> i32 { let y = 40; return y + 1; } fn z() -> i32 { return 3; }",
     "fn main() -> i32 { let f = |x: int| x + 1; let y = 40; return f(y); } fn z() -> i32 { return 3; }");
  ] in
  List.iter (fun (nm, v1, v2) ->
    let calls = ref 0 in
    check (nm ^ " refuses splice, whole exact")
      (match
         compile_prev_or_whole ~enabled:true ~prev_source:v1
           ~prev_out:(Sla_frontend.compile_to_sa v1) ~source:v2
           ~whole:(fun () ->
              incr calls;
              Sla_frontend.compile_to_sa v2)
       with
       | out, Whole_fallback Splice_rejected ->
           out = Sla_frontend.compile_to_sa v2 && !calls = 1
       | _ -> false)) gap_cases;
  check "param count change refuses splice, whole exact"
    (match
       compile_prev_or_whole ~enabled:true
         ~prev_source:"fn a() -> i32 { return 1; } fn mid(p: i32) -> i32 { let r = p + a(); return r * 2; } fn z() -> i32 { return a() + 3; }"
         ~prev_out:(Sla_frontend.compile_to_sa "fn a() -> i32 { return 1; } fn mid(p: i32) -> i32 { let r = p + a(); return r * 2; } fn z() -> i32 { return a() + 3; }")
         ~source:"fn a() -> i32 { return 1; } fn mid(p: i32, q: i32) -> i32 { let r = p + q + a(); return r * 2; } fn z() -> i32 { return a() + 3; }"
         ~whole:(fun () -> Sla_frontend.compile_to_sa "fn a() -> i32 { return 1; } fn mid(p: i32, q: i32) -> i32 { let r = p + q + a(); return r * 2; } fn z() -> i32 { return a() + 3; }")
     with
     | out, Whole_fallback Splice_rejected ->
         out = Sla_frontend.compile_to_sa "fn a() -> i32 { return 1; } fn mid(p: i32, q: i32) -> i32 { let r = p + q + a(); return r * 2; } fn z() -> i32 { return a() + 3; }"
     | _ -> false);

  (* layer 2b step 26: allocation-total proof.  Unemitted
     allocations anywhere in the changed definition (not
     just before its first emitted name) shift later
     sections; the sentinel minima must match exactly. *)
  let total_cases = [
    ("unused closure at end",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; let f = |x: int| x + 1; return y; } fn z() -> i32 { return a() + 3; }");
    ("unused macro at start",
     "macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { return twice(9); }",
     "macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() -> i32 { let u = twice(3); let y = a() + 40; return y; } fn z() -> i32 { return twice(9); }");
    ("noop macro at end",
     "macro noop(out: i32, v) { } macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { return twice(9); }",
     "macro noop(out: i32, v) { } macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; let u = noop(3); return y; } fn z() -> i32 { return twice(9); }");
    ("noop macro at start",
     "macro noop(out: i32, v) { } macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { return twice(9); }",
     "macro noop(out: i32, v) { } macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() -> i32 { let u = noop(3); let y = a() + 40; return y; } fn z() -> i32 { return twice(9); }");
    ("macro-if unused at end",
     "macro pick(out: i32, v) { if v > 0 { out = 1; } else { out = 2; } } fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }",
     "macro pick(out: i32, v) { if v > 0 { out = 1; } else { out = 2; } } fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; let u = pick(3); return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }");
    ("label width growth",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; if y > 0 { y = y + 1; } return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; if y > 0 { y = y + 1; } if y > 1 { y = y + 2; } return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }");
    ("unused if at end",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; let u = 0; if y > 0 { u = 1; } return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }");
    ("void unused closure at end",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; let f = |x: int| x + 1; } fn z() -> i32 { return a() + 3; }");
    ("const if unused",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; if true { y = y + 1; } return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }");
    ("short-circuit unused at end",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; let u = y > 0 && y < 99; return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }");
    ("void only unused closure (empty reg span)",
     "fn a() -> i32 { return 1; } fn main() { } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() { let f = |x: int| x + 1; } fn z() -> i32 { return a() + 3; }");
    ("macro inside unused closure at void end",
     "macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() { let y = a() + 40; } fn z() -> i32 { return twice(9); }",
     "macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() { let y = a() + 40; let f = |x: int| twice(x); } fn z() -> i32 { return twice(9); }");
    ("label inside unused closure at void end",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; let f = |x: int| if x > 0 { 1 } else { 2 }; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }");
    ("two unused closures at void end",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; let f = |x: int| x + 1; let g = |x: int| x + 2; } fn z() -> i32 { return a() + 3; }");
    ("unused closure removed at void end",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; let f = |x: int| x + 1; } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; } fn z() -> i32 { return a() + 3; }");
    ("unused string at void end",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() { let y = a() + 40; let u = \"hi\"; } fn z() -> i32 { return a() + 3; }");
  ] in
  List.iter (fun (nm, v1, v2) ->
    check (nm ^ " refuses splice, whole exact")
      (match
         compile_prev_or_whole ~enabled:true ~prev_source:v1
           ~prev_out:(Sla_frontend.compile_to_sa v1) ~source:v2
           ~whole:(fun () -> Sla_frontend.compile_to_sa v2)
       with
       | out, Whole_fallback Splice_rejected ->
           out = Sla_frontend.compile_to_sa v2
       | _ -> false)) total_cases;
  let total_ok_cases = [
    ("dead closure after return",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; let f = |x: int| x + 1; } fn z() -> i32 { return a() + 3; }");
    ("dead macro after return",
     "macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { return twice(9); }",
     "macro twice(out: i32, v) { out = v + v; } fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; let u = twice(3); } fn z() -> i32 { return twice(9); }");
    ("dead if after return",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; } fn z() -> i32 { if a() > 0 { return 1; } return 2; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y; if y > 0 { y = y + 1; } } fn z() -> i32 { if a() > 0 { return 1; } return 2; }");
    ("legit constant change",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 40; return y + 1; } fn z() -> i32 { return a() + 3; }",
     "fn a() -> i32 { return 1; } fn main() -> i32 { let y = a() + 41; return y + 1; } fn z() -> i32 { return a() + 3; }");
  ] in
  List.iter (fun (nm, v1, v2) ->
    check (nm ^ " splices byte exact")
      (match
         compile_prev_or_whole ~enabled:true ~prev_source:v1
           ~prev_out:(Sla_frontend.compile_to_sa v1) ~source:v2
           ~whole:(fun () -> Sla_frontend.compile_to_sa v2)
       with
       | out, Spliced ->
           out = Sla_frontend.compile_to_sa v2
       | _ -> false)) total_ok_cases;

  (* layer 2b step 27: impl-method shapes against the
     allocation-total sentinel proof.  A void method (or a
     pinpointed method of a multi-method impl) gaining an
     unemitted allocation shifts every later section, so
     it must refuse; a dead allocation after return and a
     plain constant change must still splice byte-exact. *)
  let impl_total_cases = [
    ("impl void method unused closure at end",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; let f = |x: int| x + 1; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }");
    ("impl void method unused closure removed",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; let f = |x: int| x + 1; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }");
    ("multi impl first void method unused closure",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; } fn get(self) -> i32 { return self.n; } } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return a.get(); }",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; let f = |x: int| x + 1; } fn get(self) -> i32 { return self.n; } } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return a.get(); }");
    ("multi impl second void method unused closure",
     "struct C { n: i32 } impl C { fn get(self) -> i32 { return self.n; } fn touch(self) { let y = self.n + 1; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return a.get() + z(); }",
     "struct C { n: i32 } impl C { fn get(self) -> i32 { return self.n; } fn touch(self) { let y = self.n + 1; let f = |x: int| x + 1; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return a.get() + z(); }");
    ("impl method macro inside unused closure",
     "macro twice(out: i32, v) { out = v + v; } struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; } } fn z() -> i32 { return twice(9); } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }",
     "macro twice(out: i32, v) { out = v + v; } struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; let f = |x: int| twice(x); } } fn z() -> i32 { return twice(9); } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }");
    ("impl method label inside unused closure",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; } } fn z() -> i32 { if 1 > 0 { return 1; } return 2; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; let f = |x: int| if x > 0 { 1 } else { 2 }; } } fn z() -> i32 { if 1 > 0 { return 1; } return 2; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }");
    ("impl void method unused string at end",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }",
     "struct C { n: i32 } impl C { fn touch(self) { let y = self.n + 1; let u = \"hi\"; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return z(); }");
    ("impl method gains used closure",
     "struct C { n: i32 } impl C { fn get(self) -> i32 { let y = self.n + 1; return y; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; return a.get() + z(); }",
     "struct C { n: i32 } impl C { fn get(self) -> i32 { let y = self.n + 1; let f = |x: int| x + 1; return f(y); } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; return a.get() + z(); }");
  ] in
  List.iter (fun (nm, v1, v2) ->
    check (nm ^ " refuses splice, whole exact")
      (match
         compile_prev_or_whole ~enabled:true ~prev_source:v1
           ~prev_out:(Sla_frontend.compile_to_sa v1) ~source:v2
           ~whole:(fun () -> Sla_frontend.compile_to_sa v2)
       with
       | out, Whole_fallback Splice_rejected ->
           out = Sla_frontend.compile_to_sa v2
       | _ -> false)) impl_total_cases;
  let impl_total_ok_cases = [
    ("impl method dead closure after return",
     "struct C { n: i32 } impl C { fn get(self) -> i32 { let y = self.n + 1; return y; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; return a.get() + z(); }",
     "struct C { n: i32 } impl C { fn get(self) -> i32 { let y = self.n + 1; return y; let f = |x: int| x + 1; } } fn z() -> i32 { return 3; } fn main() -> i32 { let a = C { n: 1 }; return a.get() + z(); }");
    ("multi impl method constant change",
     "struct C { n: i32 } impl C { fn get(self) -> i32 { return self.n + 1; } fn touch(self) { let y = self.n + 1; } } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return a.get(); }",
     "struct C { n: i32 } impl C { fn get(self) -> i32 { return self.n + 2; } fn touch(self) { let y = self.n + 1; } } fn main() -> i32 { let a = C { n: 1 }; a.touch(); return a.get(); }");
  ] in
  List.iter (fun (nm, v1, v2) ->
    check (nm ^ " splices byte exact")
      (match
         compile_prev_or_whole ~enabled:true ~prev_source:v1
           ~prev_out:(Sla_frontend.compile_to_sa v1) ~source:v2
           ~whole:(fun () -> Sla_frontend.compile_to_sa v2)
       with
       | out, Spliced ->
           out = Sla_frontend.compile_to_sa v2
       | _ -> false)) impl_total_ok_cases;

  (* layer 2b step 28: import manifest / eligibility /
     expanded fingerprint (design groundwork, no wiring). *)
  check_eq "import_paths source order duplicates kept" show_list
    [ "a/b.sla"; "c.sai"; "a/b.sla" ]
    (import_paths
       "@import \"a/b.sla\"; @import \"c.sai\"; @import \"a/b.sla\"; fn main() -> i32 { return 0; }");
  check "import_paths empty without imports"
    (import_paths "fn main() -> i32 { return 0; }" = []);
  check "eligibility no import"
    (import_eligibility "fn main() -> i32 { return 0; }" = No_import);
  check "eligibility sla only"
    (import_eligibility
       "@import \"a.sla\"; @import \"d/e.sla\"; fn main() -> i32 { return 0; }"
     = Sla_only);
  check "eligibility refuses sai/sa/sal/extensionless by name"
    (import_eligibility
       "@import \"a.sla\"; @import \"b.sai\"; @import \"c.sa\"; @import \"d.sal\"; @import \"e\"; fn main() -> i32 { return 0; }"
     = Refused_imports [ "b.sai"; "c.sa"; "d.sal"; "e" ]);
  check "eligibility refuses bare .sla name"
    (import_eligibility "@import \".sla\"; fn main() -> i32 { return 0; }"
     = Refused_imports [ ".sla" ]);
  let fp_root = "@import \"a.sla\"; fn main() -> i32 { return 0; }" in
  let fp_deps = [ ("a.sla", "fn a() -> i32 { return 1; }");
                  ("b.sla", "fn b() -> i32 { return 2; }") ] in
  check "fingerprint order independent"
    (expanded_fingerprint ~root:fp_root ~deps:fp_deps
     = expanded_fingerprint ~root:fp_root ~deps:(List.rev fp_deps));
  check "fingerprint dep content sensitive"
    (expanded_fingerprint ~root:fp_root ~deps:fp_deps
     <> expanded_fingerprint ~root:fp_root
          ~deps:[ ("a.sla", "fn a() -> i32 { return 9; }");
                  ("b.sla", "fn b() -> i32 { return 2; }") ]);
  check "fingerprint dep path sensitive"
    (expanded_fingerprint ~root:fp_root ~deps:fp_deps
     <> expanded_fingerprint ~root:fp_root
          ~deps:[ ("x/a.sla", "fn a() -> i32 { return 1; }");
                  ("b.sla", "fn b() -> i32 { return 2; }") ]);
  check "fingerprint root sensitive"
    (expanded_fingerprint ~root:fp_root ~deps:fp_deps
     <> expanded_fingerprint
          ~root:"@import \"a.sla\"; fn main() -> i32 { return 1; }"
          ~deps:fp_deps);
  check "fingerprint added dep sensitive"
    (expanded_fingerprint ~root:fp_root ~deps:fp_deps
     <> expanded_fingerprint ~root:fp_root
          ~deps:(("c.sla", "") :: fp_deps));
  check "fingerprint empty deps is root only, stable"
    (expanded_fingerprint ~root:fp_root ~deps:[]
     = expanded_fingerprint ~root:fp_root ~deps:[]);

  (* layer 2b step 29: textual-expansion equivalence audit. *)
  let audit_root =
    "@import \"a.sla\"; fn main() -> i32 { return a(); }" in
  let audit_dep = "fn a() -> i32 { return 1; }" in
  check "audit clean sla-only candidate"
    (textual_expansion_audit ~root:audit_root
       ~deps:[ ("a.sla", audit_dep) ] = Textual_candidate);
  check "audit no import no deps candidate"
    (textual_expansion_audit
       ~root:"fn main() -> i32 { return 0; }" ~deps:[]
     = Textual_candidate);
  check "audit non-sla refused by name"
    (textual_expansion_audit
       ~root:"@import \"b.sai\"; fn main() -> i32 { return 0; }"
       ~deps:[ ("b.sai", audit_dep) ]
     = Textual_refused [ Non_sla_import "b.sai" ]);
  check "audit duplicate import refused (diamond dedup)"
    (textual_expansion_audit
       ~root:"@import \"a.sla\"; @import \"a.sla\"; fn main() -> i32 { return a(); }"
       ~deps:[ ("a.sla", audit_dep) ]
     = Textual_refused [ Duplicate_import "a.sla" ]);
  check "audit missing dep refused"
    (textual_expansion_audit ~root:audit_root ~deps:[]
     = Textual_refused [ Missing_dep "a.sla" ]);
  check "audit extra dep refused"
    (textual_expansion_audit ~root:audit_root
       ~deps:[ ("a.sla", audit_dep); ("c.sla", "fn c() -> i32 { return 3; }") ]
     = Textual_refused [ Extra_dep "c.sla" ]);
  check "audit duplicate dep refused"
    (textual_expansion_audit ~root:audit_root
       ~deps:[ ("a.sla", audit_dep); ("a.sla", audit_dep) ]
     = Textual_refused [ Duplicate_dep "a.sla"; Name_collision "a" ]);
  check "audit nested import refused"
    (textual_expansion_audit ~root:audit_root
       ~deps:[ ("a.sla", "@import \"d.sla\"; " ^ audit_dep) ]
     = Textual_refused [ Nested_import "a.sla" ]);
  check "audit imported test refused, root test kept apart"
    (textual_expansion_audit
       ~root:(audit_root ^ " @test \"t\"() { }")
       ~deps:[ ("a.sla", audit_dep ^ " @test fn u() { }") ]
     = Textual_refused [ Imported_test "a.sla" ]);
  check "audit import after decls refused (surface union)"
    (textual_expansion_audit
       ~root:"fn main() -> i32 { return a(); } @import \"a.sla\";"
       ~deps:[ ("a.sla", audit_dep) ]
     = Textual_refused [ Import_after_decls ]);
  check "audit name collision root vs dep refused"
    (textual_expansion_audit ~root:audit_root
       ~deps:[ ("a.sla", "fn main() -> i32 { return 1; }") ]
     = Textual_refused [ Name_collision "main" ]);
  check "audit dep naming root type refused (surface union)"
    (textual_expansion_audit
       ~root:"@import \"a.sla\"; struct P { n: i32 } fn main() -> i32 { return a(); }"
       ~deps:[ ("a.sla", "fn a(p: P) -> i32 { return p.n; }") ]
     = Textual_refused [ Surface_union_use "P" ]);
  check "audit dep naming sibling type refused (surface union)"
    (textual_expansion_audit
       ~root:"@import \"a.sla\"; @import \"b.sla\"; fn main() -> i32 { return a(); }"
       ~deps:[ ("a.sla", "fn a(p: Q) -> i32 { return p.n; }");
               ("b.sla", "struct Q { n: i32 }") ]
     = Textual_refused [ Surface_union_use "Q" ]);
  check "audit dep own type and root use after import candidate"
    (textual_expansion_audit
       ~root:"@import \"a.sla\"; fn main() -> i32 { let p = P { n: 1 }; return a(p); }"
       ~deps:[ ("a.sla", "struct P { n: i32 } fn a(p: P) -> i32 { return p.n; }") ]
     = Textual_candidate);
  check "audit multiple blockers accumulate in order"
    (textual_expansion_audit
       ~root:"fn main() -> i32 { return 0; } @import \"a.sla\"; @import \"a.sla\";"
       ~deps:[]
     = Textual_refused
         [ Duplicate_import "a.sla"; Missing_dep "a.sla";
           Import_after_decls ]);

  (* layer 2b step 30: candidate-shape byte-equivalence probe
     against expand_source lowering on a temp .sla graph. *)
  check_eq "expansion replaces import in place, root verbatim"
    (function Some x -> x | None -> "<none>")
    (Some (audit_dep ^ "\nfn main() -> i32 { return a(); }"))
    (textual_expansion ~root:audit_root
       ~deps:[ ("a.sla", audit_dep) ]);
  check "expansion refused shape is None"
    (textual_expansion ~root:audit_root ~deps:[] = None);
  check "first diff offset none/equal-prefix/mid"
    (first_diff_offset "abc" "abc" = None
     && first_diff_offset "abc" "abcd" = Some 3
     && first_diff_offset "abc" "axc" = Some 1);
  let probe_dir =
    Filename.concat (Filename.get_temp_dir_name ())
      ("sla_defcache_probe_" ^ string_of_int (Unix.getpid ()))
  in
  (try Unix.mkdir probe_dir 0o755 with Unix.Unix_error _ -> ());
  let write_file name content =
    let oc = open_out_bin (Filename.concat probe_dir name) in
    output_string oc content;
    close_out oc
  in
  let probe_shape name root deps =
    List.iter (fun (path, content) -> write_file path content) deps;
    write_file "root.sla" root;
    let expanded_sa =
      Sla_frontend.compile_to_sa
        ~filename:(Filename.concat probe_dir "root.sla") root
    in
    check name
      (textual_byte_probe ~root ~deps ~expanded_sa
         ~compile_textual:(fun text -> Sla_frontend.compile_to_sa text)
       = Probe_byte_equal)
  in
  probe_shape "probe byte-equal single dep fn" audit_root
    [ ("a.sla", audit_dep) ];
  probe_shape "probe byte-equal dep struct+fn, root uses both"
    "@import \"a.sla\"; fn main() -> i32 { let p = P { n: 1 }; return a(p); }"
    [ ("a.sla", "struct P { n: i32 } fn a(p: P) -> i32 { return p.n; }") ];
  probe_shape "probe byte-equal two deps in import order"
    "@import \"a.sla\"; @import \"b.sla\"; fn main() -> i32 { return a() + b(); }"
    [ ("a.sla", audit_dep); ("b.sla", "fn b() -> i32 { return 2; }") ];
  probe_shape "probe byte-equal root test kept"
    (audit_root ^ " @test \"t\"() { }")
    [ ("a.sla", audit_dep) ];
  let refused_compiled = ref false in
  check "probe refused shape never compiles"
    (textual_byte_probe ~root:audit_root ~deps:[] ~expanded_sa:""
       ~compile_textual:(fun _ -> refused_compiled := true; "")
     = Probe_refused [ Missing_dep "a.sla" ]
     && not !refused_compiled);
  check "probe byte diff names first offset"
    (textual_byte_probe ~root:audit_root
       ~deps:[ ("a.sla", audit_dep) ] ~expanded_sa:"abc"
       ~compile_textual:(fun _ -> "axc")
     = Probe_byte_diff 1);
  check "probe compiler exception is error, never equal"
    (match
       textual_byte_probe ~root:audit_root
         ~deps:[ ("a.sla", audit_dep) ] ~expanded_sa:""
         ~compile_textual:(fun _ -> failwith "boom")
     with Probe_error _ -> true | _ -> false);

  (* layer 2b step 31: widen probed shapes + entry gate. *)
  probe_shape "probe byte-equal dep const+enum, root uses both"
    "@import \"a.sla\"; fn main() -> i32 { let e = E::A; return LIMIT; }"
    [ ("a.sla", "const LIMIT: i32 = 40; enum E { A, B }") ];
  probe_shape "probe byte-equal dep preamble comment"
    audit_root
    [ ("a.sla", "// dep note\n" ^ audit_dep) ];
  probe_shape "probe byte-equal dep impl method, root calls it"
    "@import \"a.sla\"; fn main() -> i32 { let p = P { n: 3 }; return p.get(); }"
    [ ("a.sla",
       "struct P { n: i32 } impl P { fn get(self) -> i32 { return self.n; } }") ];
  let entry =
    textual_cache_entry ~root:audit_root
      ~deps:[ ("a.sla", audit_dep) ] ~expanded_sa:"sa"
      ~compile_textual:(fun _ -> "sa")
  in
  check "entry minted only on byte-equal, reusable same graph"
    (match entry with
     | Some e ->
         textual_entry_reusable e ~root:audit_root
           ~deps:[ ("a.sla", audit_dep) ]
     | None -> false);
  check "entry not reusable after dep edit (fingerprint)"
    (match entry with
     | Some e ->
         not
           (textual_entry_reusable e ~root:audit_root
              ~deps:[ ("a.sla", "fn a() -> i32 { return 9; }") ])
     | None -> false);
  check "entry not minted on diff/refused/error"
    (textual_cache_entry ~root:audit_root
       ~deps:[ ("a.sla", audit_dep) ] ~expanded_sa:"abc"
       ~compile_textual:(fun _ -> "axc") = None
     && textual_cache_entry ~root:audit_root ~deps:[]
          ~expanded_sa:"" ~compile_textual:(fun _ -> "") = None
     && textual_cache_entry ~root:audit_root
          ~deps:[ ("a.sla", audit_dep) ] ~expanded_sa:""
          ~compile_textual:(fun _ -> failwith "boom") = None);

  (* layer 2b step 32: entry persist/reload round-trip. *)
  check "entry encode/decode round-trip, reusable after reload"
    (match entry with
     | Some e ->
         let e2 = textual_entry_decode (textual_entry_encode e) in
         e2 = Some e
         && (match e2 with
             | Some x ->
                 textual_entry_reusable x ~root:audit_root
                   ~deps:[ ("a.sla", audit_dep) ]
                 && not
                      (textual_entry_reusable x ~root:audit_root
                         ~deps:
                           [ ("a.sla", "fn a() -> i32 { return 9; }") ])
             | None -> false)
     | None -> false);
  check "entry decode preserves newlines and length-like source"
    (let e =
       { entry_fingerprint = "fp123";
         entry_source = "12\nfn a() {}\nSLATXE1\n0\n" }
     in
     textual_entry_decode (textual_entry_encode e) = Some e);
  check "entry decode rejects corrupt/truncated/trailing"
    (textual_entry_decode "" = None
     && textual_entry_decode "SLATXE1\n" = None
     && textual_entry_decode "SLATXE2\n2\nfp0\n" = None
     && textual_entry_decode "SLATXE1\nx\nfp0\n" = None
     && textual_entry_decode "SLATXE1\n02\nfp0\n" = None
     && textual_entry_decode "SLATXE1\n0\n0\n" = None
     && textual_entry_decode "SLATXE1\n2\nfp5\nabc" = None
     && textual_entry_decode "SLATXE1\n2\nfp1\naXYZ" = None);
  check "entry store meta save/load round-trip (File_store)"
    (match entry with
     | Some e ->
         let module ES = Textual_entry_store (File_store) in
         let dir =
           Filename.concat (Filename.get_temp_dir_name ())
             ("sla_defcache_entry_" ^ string_of_int (Unix.getpid ()))
         in
         let st = File_store.open_store dir in
         let empty = ES.load st = None in
         ES.save st e;
         let loaded = ES.load st in
         File_store.close st;
         let st2 = File_store.open_store dir in
         let reloaded = ES.load st2 in
         File_store.close st2;
         empty && loaded = Some e && reloaded = Some e
     | None -> false);

  (* layer 2b step 33: wiring decision + Duck_store witness. *)
  check "decision: no entry falls back whole"
    (textual_entry_decision None ~root:audit_root
       ~deps:[ ("a.sla", audit_dep) ]
     = Fallback_whole No_persisted_entry);
  check "decision: reusable entry uses textual source"
    (match entry with
     | Some e ->
         textual_entry_decision (Some e) ~root:audit_root
           ~deps:[ ("a.sla", audit_dep) ]
         = Use_textual e.entry_source
     | None -> false);
  check "decision: stale entry after dep edit falls back whole"
    (match entry with
     | Some e ->
         textual_entry_decision (Some e) ~root:audit_root
           ~deps:[ ("a.sla", "fn a() -> i32 { return 9; }") ]
         = Fallback_whole Entry_not_reusable
     | None -> false);
  check "decision: forged source with right fingerprint falls back"
    (match entry with
     | Some e ->
         textual_entry_decision
           (Some { e with entry_source = "fn evil() {}" })
           ~root:audit_root ~deps:[ ("a.sla", audit_dep) ]
         = Fallback_whole Entry_not_reusable
     | None -> false);
  check "entry store round-trip + decision (Duck_store, reopen)"
    (match entry with
     | Some e ->
         let module ES = Textual_entry_store (Duck_store) in
         let dir =
           Filename.concat (Filename.get_temp_dir_name ())
             ("sla_defcache_entry_duck_"
              ^ string_of_int (Unix.getpid ()))
         in
         let st = Duck_store.open_store dir in
         let empty = ES.load st = None in
         ES.save st e;
         Duck_store.close st;
         let st2 = Duck_store.open_store dir in
         let reloaded = ES.load st2 in
         let decision =
           textual_entry_decision reloaded ~root:audit_root
             ~deps:[ ("a.sla", audit_dep) ]
         in
         (* corrupt the persisted meta: load must yield None and
            the decision must fall back whole, never partial *)
         Duck_store.set_meta st2 [ (ES.meta_key, "SLATXE1\n9\nshort") ];
         let corrupt = ES.load st2 in
         let corrupt_decision =
           textual_entry_decision corrupt ~root:audit_root
             ~deps:[ ("a.sla", audit_dep) ]
         in
         Duck_store.close st2;
         empty && reloaded = Some e
         && decision = Use_textual e.entry_source
         && corrupt = None
         && corrupt_decision = Fallback_whole No_persisted_entry
     | None -> false);

  (* layer 2b step 34: assemble entry wiring. *)
  check "assemble: reusable entry compiles textual, whole untouched"
    (match entry with
     | Some e ->
         let whole_calls = ref 0 in
         let out, outcome =
           compile_textual_or_whole (Some e) ~root:audit_root
             ~deps:[ ("a.sla", audit_dep) ]
             ~compile_textual:(fun src -> "T:" ^ src)
             ~whole:(fun () -> incr whole_calls; "W")
         in
         out = "T:" ^ e.entry_source
         && outcome = Assembled_textual && !whole_calls = 0
     | None -> false);
  check "assemble: no/stale entry runs whole, textual untouched"
    (match entry with
     | Some e ->
         let textual_calls = ref 0 in
         let compile_textual _ = incr textual_calls; "T" in
         let out1, oc1 =
           compile_textual_or_whole None ~root:audit_root
             ~deps:[ ("a.sla", audit_dep) ] ~compile_textual
             ~whole:(fun () -> "W1")
         in
         let out2, oc2 =
           compile_textual_or_whole (Some e) ~root:audit_root
             ~deps:[ ("a.sla", "fn a() -> i32 { return 9; }") ]
             ~compile_textual ~whole:(fun () -> "W2")
         in
         out1 = "W1" && oc1 = Assembled_whole No_persisted_entry
         && out2 = "W2" && oc2 = Assembled_whole Entry_not_reusable
         && !textual_calls = 0
     | None -> false);
  check "assemble: textual raise falls back whole exactly once"
    (match entry with
     | Some e ->
         let whole_calls = ref 0 in
         let out, outcome =
           compile_textual_or_whole (Some e) ~root:audit_root
             ~deps:[ ("a.sla", audit_dep) ]
             ~compile_textual:(fun _ -> failwith "moved")
             ~whole:(fun () -> incr whole_calls; "W")
         in
         out = "W"
         && outcome = Assembled_whole_after_textual_failure
         && !whole_calls = 1
     | None -> false);
  check "assemble: whole raise propagates (real compile error)"
    (try
       ignore
         (compile_textual_or_whole None ~root:audit_root
            ~deps:[ ("a.sla", audit_dep) ]
            ~compile_textual:(fun _ -> "T")
            ~whole:(fun () -> failwith "real"));
       false
     with Failure msg -> msg = "real");


  (* layer 2b step 35: gather dep texts from disk. *)
  let gather_dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "sla_defcache_gather_%d" (Unix.getpid ()))
  in
  let gather_sub = Filename.concat gather_dir "sub" in
  let write_file path content =
    let oc = open_out_bin path in
    output_string oc content;
    close_out oc
  in
  (try Unix.mkdir gather_dir 0o755 with _ -> ());
  (try Unix.mkdir gather_sub 0o755 with _ -> ());
  write_file (Filename.concat gather_dir "a.sla") audit_dep;
  write_file (Filename.concat gather_sub "b.sla")
    "fn b() -> i32 { return 2; }";
  check "gather: no import gathers empty"
    (gather_import_deps ~dir:gather_sub
       ~root:"fn m() -> i32 { return 0; }" = Some []);
  check "gather: direct dep keyed by literal, content from disk"
    (gather_import_deps ~dir:gather_sub ~root:audit_root
     = Some [ ("a.sla", audit_dep) ]);
  check "gather: ancestor resolution mirrors expander"
    (gather_import_deps ~dir:gather_sub
       ~root:"@import \"a.sla\"; @import \"b.sla\"; fn m() -> i32 { return a() + b(); }"
     = Some
         [ ("a.sla", audit_dep);
           ("b.sla", "fn b() -> i32 { return 2; }") ]);
  check "gather: missing dep is None (whole raises FileNotFound)"
    (gather_import_deps ~dir:gather_sub
       ~root:"@import \"nope.sla\"; fn m() -> i32 { return 0; }"
     = None);
  check "gather: non-sla import refused"
    (gather_import_deps ~dir:gather_sub
       ~root:"@import \"a.sai\"; fn m() -> i32 { return 0; }"
     = None);
  check "gather: duplicate literal refused"
    (gather_import_deps ~dir:gather_sub
       ~root:"@import \"a.sla\"; @import \"a.sla\"; fn m() -> i32 { return a(); }"
     = None);
  check "gather: two literals, one canonical file, refused"
    (gather_import_deps ~dir:gather_sub
       ~root:"@import \"a.sla\"; @import \"../a.sla\"; fn m() -> i32 { return a(); }"
     = None);
  check "gather: gathered deps feed audit candidate"
    (match gather_import_deps ~dir:gather_sub ~root:audit_root with
     | Some deps ->
         textual_expansion_audit ~root:audit_root ~deps
         = Textual_candidate
     | None -> false);

  (* layer 2b step 36: frontend import-path wiring
     (gather + decision + mint, keyed per root).  audit_dep
     is on disk as gather_dir/a.sla from step 35. *)
  let import_cache =
    Filename.concat gather_dir "cache36" in
  let import_key = Filename.concat gather_dir "root.sla" in
  let run_import ?(enabled = true) ?(cache_dir = import_cache)
      ?(key = import_key) ?(root = audit_root)
      ?(compile_textual = fun _ -> "SA") whole_calls =
    compile_import_or_whole ~expand_prog:None ~enabled ~cache_dir
      ~source_dir:gather_dir ~key ~root ~compile_textual
      ~whole:(fun () -> incr whole_calls; "SA")
  in
  check "import: disabled runs whole, creates no cache dir"
    (let wc = ref 0 in
     let out, oc = run_import ~enabled:false wc in
     out = "SA" && oc = Import_disabled && !wc = 1
     && not (Sys.file_exists import_cache));
  check "import: first enabled run whole + mints entry"
    (let wc = ref 0 in
     let out, oc = run_import wc in
     out = "SA" && !wc = 1
     && oc
        = Import_assembled
            (Assembled_whole No_persisted_entry, None, true));
  check "import: second run textual hit, whole untouched"
    (let wc = ref 0 in
     let seen = ref "" in
     let out, oc =
       run_import
         ~compile_textual:(fun text -> seen := text; "SA") wc
     in
     out = "SA" && !wc = 0
     && oc
        = Import_assembled
            ( Assembled_textual,
              Some (Whole_fallback Prev_missing),
              false )
     && String.length !seen > String.length audit_root);
  check "import: other root key does not hit this entry"
    (let wc = ref 0 in
     let _, oc =
       run_import
         ~key:(Filename.concat gather_dir "other.sla") wc
     in
     !wc = 1
     && oc
        = Import_assembled
            (Assembled_whole No_persisted_entry, None, true));
  check "import: dep edit on disk refuses entry, re-mints"
    (write_file (Filename.concat gather_dir "a.sla")
       "fn a() -> i32 { return 9; }";
     let wc = ref 0 in
     let _, oc = run_import wc in
     write_file (Filename.concat gather_dir "a.sla") audit_dep;
     !wc = 1
     && oc
        = Import_assembled
            (Assembled_whole Entry_not_reusable, None, true));
  check "import: gather refusal runs whole, mints nothing"
    (let wc = ref 0 in
     let out, oc =
       run_import
         ~root:"@import \"nope.sla\"; fn m() -> i32 { return 0; }"
         wc
     in
     out = "SA" && !wc = 1 && oc = Import_gather_refused);
  check "import: byte-diff probe mints nothing, stays whole"
    (let cache2 = Filename.concat gather_dir "cache36diff" in
     let wc = ref 0 in
     let _, oc1 =
       run_import ~cache_dir:cache2
         ~compile_textual:(fun _ -> "XX") wc
     in
     let _, oc2 =
       run_import ~cache_dir:cache2
         ~compile_textual:(fun _ -> "XX") wc
     in
     !wc = 2
     && oc1
        = Import_assembled
            (Assembled_whole No_persisted_entry, None, false)
     && oc2
        = Import_assembled
            (Assembled_whole No_persisted_entry, None, false));
  check "import: store unavailable still runs whole"
    (let blocker = Filename.concat gather_dir "blocker36" in
     write_file blocker "x";
     let wc = ref 0 in
     let out, oc =
       run_import ~cache_dir:(Filename.concat blocker "sub") wc
     in
     out = "SA" && !wc = 1 && oc = Import_store_unavailable);

  (* layer 2b step 37: textual hit through prev-pair splice *)
  let cache37 = Filename.concat gather_dir "cache37" in
  let textual_calls = ref 0 in
  let counting_textual _ = incr textual_calls; "SA" in
  check "import37: mint run has no splice outcome"
    (let wc = ref 0 in
     let _, oc =
       run_import ~cache_dir:cache37
         ~compile_textual:counting_textual wc
     in
     !wc = 1
     && oc
        = Import_assembled
            (Assembled_whole No_persisted_entry, None, true));
  check "import37: first hit full textual, pair saved"
    (let wc = ref 0 in
     textual_calls := 0;
     let out, oc =
       run_import ~cache_dir:cache37
         ~compile_textual:counting_textual wc
     in
     out = "SA" && !wc = 0 && !textual_calls = 1
     && oc
        = Import_assembled
            ( Assembled_textual,
              Some (Whole_fallback Prev_missing),
              false ));
  check "import37: unchanged hit cached, textual untouched"
    (let wc = ref 0 in
     textual_calls := 0;
     let out, oc =
       run_import ~cache_dir:cache37
         ~compile_textual:counting_textual wc
     in
     out = "SA" && !wc = 0 && !textual_calls = 0
     && oc
        = Import_assembled
            (Assembled_textual, Some Cached_no_change, false));
  check "import37: dep edit whole+remint, next hit not cached"
    (write_file (Filename.concat gather_dir "a.sla")
       "fn a() -> i32 { return 9; }";
     let wc = ref 0 in
     let _, oc1 =
       run_import ~cache_dir:cache37
         ~compile_textual:counting_textual wc
     in
     textual_calls := 0;
     let out, oc2 =
       run_import ~cache_dir:cache37
         ~compile_textual:counting_textual wc
     in
     write_file (Filename.concat gather_dir "a.sla") audit_dep;
     out = "SA" && !wc = 1
     && oc1
        = Import_assembled
            (Assembled_whole Entry_not_reusable, None, true)
     && (match oc2 with
         | Import_assembled
             (Assembled_textual, Some (Whole_fallback _), false)
         | Import_assembled (Assembled_textual, Some Spliced, false)
           ->
             true
         | _ -> false));

  (* layer 2b step 70: nested-import graph (audit-refused)
     mints whole-SA, warm hit skips whole, dep edit re-mints *)
  let nested_dir = Filename.concat gather_dir "nested70" in
  (try Unix.mkdir nested_dir 0o755 with _ -> ());
  write_file (Filename.concat nested_dir "b.sla")
    "fn b() -> i32 { return 2; }";
  write_file (Filename.concat nested_dir "a.sla")
    "@import \"b.sla\"; fn a() -> i32 { return b(); }";
  let nested_root =
    "@import \"a.sla\"; fn m() -> i32 { return a(); }" in
  let nested_cache = Filename.concat nested_dir "cache70" in
  let run_nested wc =
    compile_import_or_whole ~expand_prog:None ~enabled:true
      ~cache_dir:nested_cache ~source_dir:nested_dir
      ~key:(Filename.concat nested_dir "root.sla")
      ~root:nested_root
      ~compile_textual:(fun _ -> "XX")
      ~whole:(fun () -> incr wc; "SA70")
  in
  check "import70: nested graph mints whole-SA"
    (let wc = ref 0 in
     let out, oc = run_nested wc in
     out = "SA70" && !wc = 1 && oc = Import_whole_sa_minted true);
  check "import70: warm hit skips whole"
    (let wc = ref 0 in
     let out, oc = run_nested wc in
     out = "SA70" && !wc = 0 && oc = Import_whole_sa_hit);
  check "import70: transitive dep edit re-mints"
    (write_file (Filename.concat nested_dir "b.sla")
       "fn b() -> i32 { return 3; }";
     let wc = ref 0 in
     let out, oc = run_nested wc in
     out = "SA70" && !wc = 1
     && oc = Import_whole_sa_minted true);

  (* layer 2b step 38: end-to-end frontend differential,
     SLA_DEFCACHE on vs off through the real compile_to_sa on
     real files (import root + dep, and a no-import file):
     mint run, textual-hit run and cached run must all be
     byte-identical to the cache-off output, before and after
     a dep edit. *)
  let e2e_dir = Filename.concat gather_dir "e2e38" in
  (try Unix.mkdir e2e_dir 0o755 with _ -> ());
  let e2e_root = Filename.concat e2e_dir "root.sla" in
  let e2e_dep = Filename.concat e2e_dir "a.sla" in
  let e2e_cache = Filename.concat e2e_dir "cache38" in
  write_file e2e_dep audit_dep;
  write_file e2e_root audit_root;
  Unix.putenv "SLA_DEFCACHE_DIR" e2e_cache;
  Unix.putenv "SLA_DEFCACHE" "0";
  let e2e_off =
    Sla_frontend.compile_to_sa ~filename:e2e_root audit_root in
  check "e2e38: cache off creates no cache dir"
    (not (Sys.file_exists e2e_cache));
  Unix.putenv "SLA_DEFCACHE" "1";
  let e2e_run () =
    Sla_frontend.compile_to_sa ~filename:e2e_root audit_root in
  check "e2e38: import mint/textual/cached runs byte-equal off"
    (e2e_run () = e2e_off && e2e_run () = e2e_off
     && e2e_run () = e2e_off);
  write_file e2e_dep "fn a() -> i32 { return 9; }";
  Unix.putenv "SLA_DEFCACHE" "0";
  let e2e_off2 =
    Sla_frontend.compile_to_sa ~filename:e2e_root audit_root in
  Unix.putenv "SLA_DEFCACHE" "1";
  check "e2e38: dep edit changes output, on-runs byte-equal off"
    (e2e_off2 <> e2e_off && e2e_run () = e2e_off2
     && e2e_run () = e2e_off2 && e2e_run () = e2e_off2);
  write_file e2e_dep audit_dep;
  let plain_path = Filename.concat e2e_dir "plain.sla" in
  let plain_src = "fn main() -> i32 { return 42; }" in
  write_file plain_path plain_src;
  Unix.putenv "SLA_DEFCACHE" "0";
  let plain_off =
    Sla_frontend.compile_to_sa ~filename:plain_path plain_src in
  Unix.putenv "SLA_DEFCACHE" "1";
  let plain_run () =
    Sla_frontend.compile_to_sa ~filename:plain_path plain_src in
  check "e2e38: no-import on-runs byte-equal off"
    (plain_run () = plain_off && plain_run () = plain_off
     && plain_run () = plain_off);
  Unix.putenv "SLA_DEFCACHE" "0";

  (* layer 2b step 39: multi-dep, nested-import and root-edit
     end-to-end differentials through real compile_to_sa.
     Multi-dep root must mint/hit/cache byte-equal off and
     track a second-dep edit; nested import (dep itself
     importing) is refused by the textual audit, so every
     on-run must still be whole byte-equal off, including
     after editing the innermost file; a root-body edit with
     imports present must byte-equal off on every on-run. *)
  let e2e39_dir = Filename.concat gather_dir "e2e39" in
  (try Unix.mkdir e2e39_dir 0o755 with _ -> ());
  let multi_root_path = Filename.concat e2e39_dir "root.sla" in
  let multi_a = Filename.concat e2e39_dir "a.sla" in
  let multi_b = Filename.concat e2e39_dir "b.sla" in
  let multi_cache = Filename.concat e2e39_dir "cache39" in
  let multi_src =
    "@import \"a.sla\"; @import \"b.sla\"; \
     fn main() -> i32 { return a() + b(); }"
  in
  write_file multi_a audit_dep;
  write_file multi_b "fn b() -> i32 { return 2; }";
  write_file multi_root_path multi_src;
  Unix.putenv "SLA_DEFCACHE_DIR" multi_cache;
  Unix.putenv "SLA_DEFCACHE" "0";
  let multi_off =
    Sla_frontend.compile_to_sa ~filename:multi_root_path multi_src
  in
  Unix.putenv "SLA_DEFCACHE" "1";
  let multi_run src =
    Sla_frontend.compile_to_sa ~filename:multi_root_path src
  in
  check "e2e39: multi-dep mint/textual/cached byte-equal off"
    (multi_run multi_src = multi_off
     && multi_run multi_src = multi_off
     && multi_run multi_src = multi_off);
  write_file multi_b "fn b() -> i32 { return 20; }";
  Unix.putenv "SLA_DEFCACHE" "0";
  let multi_off2 =
    Sla_frontend.compile_to_sa ~filename:multi_root_path multi_src
  in
  Unix.putenv "SLA_DEFCACHE" "1";
  check "e2e39: second-dep edit on-runs byte-equal new off"
    (multi_off2 <> multi_off && multi_run multi_src = multi_off2
     && multi_run multi_src = multi_off2
     && multi_run multi_src = multi_off2);
  let multi_src2 =
    "@import \"a.sla\"; @import \"b.sla\"; \
     fn main() -> i32 { return a() + b() + 100; }"
  in
  write_file multi_root_path multi_src2;
  Unix.putenv "SLA_DEFCACHE" "0";
  let multi_off3 =
    Sla_frontend.compile_to_sa ~filename:multi_root_path multi_src2
  in
  Unix.putenv "SLA_DEFCACHE" "1";
  check "e2e39: root edit with imports on-runs byte-equal off"
    (multi_off3 <> multi_off2 && multi_run multi_src2 = multi_off3
     && multi_run multi_src2 = multi_off3
     && multi_run multi_src2 = multi_off3);
  let nested_dir = Filename.concat e2e39_dir "nested" in
  (try Unix.mkdir nested_dir 0o755 with _ -> ());
  let nested_root_path = Filename.concat nested_dir "root.sla" in
  let nested_cache = Filename.concat nested_dir "cache39" in
  let nested_src =
    "@import \"a.sla\"; fn main() -> i32 { return a(); }"
  in
  write_file (Filename.concat nested_dir "c.sla")
    "fn c() -> i32 { return 3; }";
  write_file (Filename.concat nested_dir "a.sla")
    "@import \"c.sla\"; fn a() -> i32 { return c(); }";
  write_file nested_root_path nested_src;
  Unix.putenv "SLA_DEFCACHE_DIR" nested_cache;
  Unix.putenv "SLA_DEFCACHE" "0";
  let nested_off =
    Sla_frontend.compile_to_sa ~filename:nested_root_path nested_src
  in
  Unix.putenv "SLA_DEFCACHE" "1";
  let nested_run () =
    Sla_frontend.compile_to_sa ~filename:nested_root_path nested_src
  in
  check "e2e39: nested import on-runs byte-equal off"
    (nested_run () = nested_off && nested_run () = nested_off
     && nested_run () = nested_off);
  write_file (Filename.concat nested_dir "c.sla")
    "fn c() -> i32 { return 30; }";
  Unix.putenv "SLA_DEFCACHE" "0";
  let nested_off2 =
    Sla_frontend.compile_to_sa ~filename:nested_root_path nested_src
  in
  Unix.putenv "SLA_DEFCACHE" "1";
  check "e2e39: innermost edit on-runs byte-equal new off"
    (nested_off2 <> nested_off && nested_run () = nested_off2
     && nested_run () = nested_off2
     && nested_run () = nested_off2);
  Unix.putenv "SLA_DEFCACHE" "0";

  (* layer 2b step 40: error parity end-to-end.  A missing
     or deleted dep, and a dep with a syntax error, must
     raise exactly what the cache-off compile raises --
     in particular a warm cache must never serve a stale
     success after its dep is deleted -- and restoring
     the dep must return to byte-equal success. *)
  let e2e40_dir = Filename.concat gather_dir "e2e40" in
  (try Unix.mkdir e2e40_dir 0o755 with _ -> ());
  let err_root_path = Filename.concat e2e40_dir "root.sla" in
  let err_dep_path = Filename.concat e2e40_dir "a40only.sla" in
  let err_cache = Filename.concat e2e40_dir "cache40" in
  let err_src =
    "@import \"a40only.sla\"; fn main() -> i32 { return a(); }"
  in
  write_file err_root_path err_src;
  (try Unix.unlink err_dep_path with _ -> ());
  Unix.putenv "SLA_DEFCACHE_DIR" err_cache;
  let try_compile () =
    try
      Ok
        (Sla_frontend.compile_to_sa ~filename:err_root_path
           err_src)
    with e -> Error (Printexc.to_string e)
  in
  Unix.putenv "SLA_DEFCACHE" "0";
  let missing_off = try_compile () in
  Unix.putenv "SLA_DEFCACHE" "1";
  (* dep name is unique to this dir: import resolution
     walks ancestors, and gather_dir itself holds an
     a.sla, so a plain a.sla here would never be missing.
     Parity is full result equality, Ok or Error alike. *)
  check "e2e40: missing dep on result same as off"
    (try_compile () = missing_off
     && try_compile () = missing_off);
  write_file err_dep_path audit_dep;
  Unix.putenv "SLA_DEFCACHE" "0";
  let err_off = try_compile () in
  Unix.putenv "SLA_DEFCACHE" "1";
  check "e2e40: dep restored mint/hit byte-equal off"
    (match err_off with
     | Ok _ -> try_compile () = err_off && try_compile () = err_off
     | Error _ -> false);
  Unix.unlink err_dep_path;
  Unix.putenv "SLA_DEFCACHE" "0";
  let deleted_off = try_compile () in
  Unix.putenv "SLA_DEFCACHE" "1";
  check "e2e40: dep deleted warm cache same as off, no stale"
    (deleted_off <> err_off
     && try_compile () = deleted_off
     && try_compile () = deleted_off);
  write_file err_dep_path audit_dep;
  Unix.putenv "SLA_DEFCACHE" "1";
  check "e2e40: dep restored again byte-equal off"
    (try_compile () = err_off && try_compile () = err_off);
  write_file err_dep_path "fn a( -> i32 { return 1; }";
  Unix.putenv "SLA_DEFCACHE" "0";
  let syntax_off = try_compile () in
  Unix.putenv "SLA_DEFCACHE" "1";
  check "e2e40: dep syntax error on raises same as off"
    (match syntax_off with
     | Error _ ->
         try_compile () = syntax_off
         && try_compile () = syntax_off
     | Ok _ -> false);
  write_file err_dep_path audit_dep;
  Unix.putenv "SLA_DEFCACHE" "1";
  check "e2e40: dep fixed after syntax error byte-equal off"
    (try_compile () = err_off && try_compile () = err_off);
  Unix.putenv "SLA_DEFCACHE" "0";

  (* layer 2b step 41: cache corruption fallback parity
     end-to-end.  A garbage/truncated/empty duck store, a
     corrupted prev pair, or a cache dir path that is a
     regular file must never change the compile result:
     every doubt falls back to whole lowering, byte-equal
     to cache-off, and a later run recovers. *)
  let e2e41_dir = Filename.concat gather_dir "e2e41" in
  (try Unix.mkdir e2e41_dir 0o755 with _ -> ());
  let cor_root_path = Filename.concat e2e41_dir "root.sla" in
  let cor_dep_path = Filename.concat e2e41_dir "a41only.sla" in
  let cor_cache = Filename.concat e2e41_dir "cache41" in
  let cor_src =
    "@import \"a41only.sla\"; fn main() -> i32 { return a(); }"
  in
  write_file cor_root_path cor_src;
  write_file cor_dep_path audit_dep;
  Unix.putenv "SLA_DEFCACHE_DIR" cor_cache;
  Unix.putenv "SLA_DEFCACHE" "0";
  let cor_off =
    Sla_frontend.compile_to_sa ~filename:cor_root_path cor_src
  in
  Unix.putenv "SLA_DEFCACHE" "1";
  let cor_run () =
    Sla_frontend.compile_to_sa ~filename:cor_root_path cor_src
  in
  check "e2e41: warm mint/hit byte-equal off"
    (cor_run () = cor_off && cor_run () = cor_off);
  let duck_path = Filename.concat cor_cache "sla_defcache.duck" in
  check "e2e41: duck store persisted"
    (Sys.file_exists duck_path);
  write_file duck_path "garbage-not-a-duck-store\x00\x01\x02";
  check "e2e41: garbage duck falls back byte-equal off"
    (cor_run () = cor_off && cor_run () = cor_off);
  (try Unix.unlink duck_path with _ -> ());
  check "e2e41: duck removed re-mints byte-equal off"
    (cor_run () = cor_off && cor_run () = cor_off
     && Sys.file_exists duck_path);
  let duck_bytes =
    let ic = open_in_bin duck_path in
    let d = really_input_string ic (in_channel_length ic) in
    close_in ic; d
  in
  write_file duck_path
    (String.sub duck_bytes 0 (String.length duck_bytes / 2));
  check "e2e41: truncated duck falls back byte-equal off"
    (cor_run () = cor_off && cor_run () = cor_off);
  write_file duck_path "";
  check "e2e41: empty duck falls back byte-equal off"
    (cor_run () = cor_off && cor_run () = cor_off);
  (try Unix.unlink duck_path with _ -> ());
  ignore (cor_run ());
  let prev_files =
    Sys.readdir cor_cache |> Array.to_list
    |> List.filter (fun f -> Filename.check_suffix f ".prev")
  in
  check "e2e41: prev pair persisted" (prev_files <> []);
  List.iter
    (fun f ->
      write_file (Filename.concat cor_cache f) "torn-prev-pair")
    prev_files;
  check "e2e41: corrupt prev falls back and recovers"
    (cor_run () = cor_off && cor_run () = cor_off
     && cor_run () = cor_off);
  let file_cache = Filename.concat e2e41_dir "cache-as-file" in
  write_file file_cache "not a directory";
  Unix.putenv "SLA_DEFCACHE_DIR" file_cache;
  check "e2e41: cache dir is a file falls back byte-equal off"
    (cor_run () = cor_off && cor_run () = cor_off);
  Unix.putenv "SLA_DEFCACHE_DIR" cor_cache;
  Unix.putenv "SLA_DEFCACHE" "0";

  (* layer 2b step 42: larger multi-def file, timing of
     whole (off) vs mint vs warm hit vs one-def-edit
     splice, all byte-equal to cache-off.  Times are
     printed for the record, never asserted (wall clock
     on a shared box is not a correctness gate). *)
  let e2e42_dir = Filename.concat gather_dir "e2e42" in
  (try Unix.mkdir e2e42_dir 0o755 with _ -> ());
  let big_path = Filename.concat e2e42_dir "big.sla" in
  let big_cache = Filename.concat e2e42_dir "cache42" in
  let big_src edit =
    let b = Buffer.create 16384 in
    for i = 0 to 399 do
      Printf.bprintf b "fn f%d() -> i32 { return %d; }\n" i
        (if i = 200 then edit else i)
    done;
    Buffer.add_string b
      "fn main() -> i32 { return f0() + f200() + f399(); }\n";
    Buffer.contents b
  in
  let src42 = big_src 200 in
  write_file big_path src42;
  Unix.putenv "SLA_DEFCACHE_DIR" big_cache;
  let timed label f =
    let t0 = Unix.gettimeofday () in
    let r = f () in
    Printf.printf "e2e42 timing %s: %.3fs\n%!" label
      (Unix.gettimeofday () -. t0);
    r
  in
  Unix.putenv "SLA_DEFCACHE" "0";
  let big_off =
    timed "whole-off" (fun () ->
      Sla_frontend.compile_to_sa ~filename:big_path src42)
  in
  Unix.putenv "SLA_DEFCACHE" "1";
  let big_mint =
    timed "mint" (fun () ->
      Sla_frontend.compile_to_sa ~filename:big_path src42)
  in
  let big_hit =
    timed "warm-hit" (fun () ->
      Sla_frontend.compile_to_sa ~filename:big_path src42)
  in
  check "e2e42: 400-def mint/hit byte-equal whole-off"
    (big_mint = big_off && big_hit = big_off);
  let src42e = big_src 777 in
  write_file big_path src42e;
  Unix.putenv "SLA_DEFCACHE" "0";
  let big_edit_off =
    timed "edited-whole-off" (fun () ->
      Sla_frontend.compile_to_sa ~filename:big_path src42e)
  in
  Unix.putenv "SLA_DEFCACHE" "1";
  let big_splice =
    timed "one-def-edit-splice" (fun () ->
      Sla_frontend.compile_to_sa ~filename:big_path src42e)
  in
  let big_splice_hit =
    timed "edited-warm-hit" (fun () ->
      Sla_frontend.compile_to_sa ~filename:big_path src42e)
  in
  check "e2e42: one-def edit splice/hit byte-equal edited-off"
    (big_edit_off <> big_off && big_splice = big_edit_off
     && big_splice_hit = big_edit_off);
  Unix.putenv "SLA_DEFCACHE" "0";

  (* layer 2b step 43: profile the splice fixed overhead
     found at step 42 (one-def splice slower than whole at
     400 trivial defs).  Repeated component timings on the
     same 400-def sources, printed never asserted: split /
     detect, parse, whole parse+lower, and direct splice.
     Correctness asserted: detect names f200 and every
     direct splice is byte-equal to the edited whole-off. *)
  let reps43 = 30 in
  let bench43 label f =
    let t0 = Unix.gettimeofday () in
    let acc = ref 0 in
    for _ = 1 to reps43 do
      acc := !acc + f ()
    done;
    Printf.printf "e2e43 timing %s: %.4fs total, %.5fs/rep (acc %d)\n%!"
      label (Unix.gettimeofday () -. t0)
      ((Unix.gettimeofday () -. t0) /. float_of_int reps43) !acc
  in
  bench43 "split_definitions" (fun () ->
    List.length (split_definitions src42e));
  bench43 "single_changed_def" (fun () ->
    match single_changed_def ~prev_source:src42 ~source:src42e with
    | Ok n -> String.length n
    | Error _ -> 0);
  bench43 "parse_source" (fun () ->
    List.length (Sla_parser.parse_source src42e).Sla_ast.decls);
  bench43 "whole_parse_lower" (fun () ->
    String.length
      (Sla_lower.lower_program (Sla_parser.parse_source src42e)));
  let splice43_ok = ref true in
  bench43 "splice_source_changed" (fun () ->
    match
      splice_source_changed ~prev_out:big_off ~name:"f200"
        ~source:src42e
    with
    | Ok out ->
        if out <> big_edit_off then splice43_ok := false;
        String.length out
    | Error _ ->
        splice43_ok := false;
        0);
  check "e2e43: detect names f200"
    (single_changed_def ~prev_source:src42 ~source:src42e
     = Ok "f200");
  check "e2e43: direct splice x30 byte-equal edited-off"
    !splice43_ok;

  (* layer 2b step 44: cut splice fixed overhead found at
     step 43 -- section_mentions compares only at ident
     starts (no substring per byte), skeleton_plan folds
     both extern mentions in one pass, split_sa_output
     bounds are linear.  Semantics unchanged: audits clean
     on the 400-def output, split items reassemble
     byte-equal, direct splice x30 byte-equal edited-off,
     timing printed never asserted. *)
  check "e2e44: audits clean on 400-def output"
    (audit_sa_order big_edit_off = []
     && audit_skeleton_plan big_edit_off = []);
  check "e2e44: split items reassemble byte-equal"
    (String.concat ""
       (List.map (fun it -> it.sa_text)
          (split_sa_output big_edit_off))
     = big_edit_off);
  let splice44_ok = ref true in
  bench43 "splice44_source_changed" (fun () ->
    match
      splice_source_changed ~prev_out:big_off ~name:"f200"
        ~source:src42e
    with
    | Ok out ->
        if out <> big_edit_off then splice44_ok := false;
        String.length out
    | Error _ ->
        splice44_ok := false;
        0);
  check "e2e44: direct splice x30 byte-equal edited-off"
    !splice44_ok;

  (* layer 2b step 45: dedupe repeated whole-output audits
     in the splice path -- partition splits once for both
     audits and the partition, reassemble/splice audit the
     sorted items when split-stable and keep the whole-text
     audit otherwise.  Semantics unchanged: items audits
     equal whole-text audits, a tail item embedding a second
     item is still refused via the fallback, a body section
     without trailing newline still splices, direct splice
     x30 byte-equal edited-off, timing printed. *)
  check "e2e45: items audits equal whole-text audits"
    (audit_sa_order_items (split_sa_output big_edit_off)
     = audit_sa_order big_edit_off
     && audit_skeleton_plan_items (split_sa_output big_edit_off)
        = audit_skeleton_plan big_edit_off);
  check "e2e45: splice rejects tail item embedding a func"
    (splice_cached
       ~body:[ "@main() -> i64:\n    return 0\n" ]
       ~tail:[ { sa_kind = Sa_const (1, "zzz");
                 sa_text =
                   "@const SLA_STR_1 = utf8:\"zzz\"\n\
                    @evil() -> i64:\n    return 1\n" } ]
     = None);
  check "e2e45: splice accepts body without trailing newline"
    (splice_cached ~body:[ "@main() -> i64:\n    return 0" ] ~tail:[]
     = Some "@main() -> i64:\n    return 0");
  let splice45_ok = ref true in
  bench43 "splice45_source_changed" (fun () ->
    match
      splice_source_changed ~prev_out:big_off ~name:"f200"
        ~source:src42e
    with
    | Ok out ->
        if out <> big_edit_off then splice45_ok := false;
        String.length out
    | Error _ ->
        splice45_ok := false;
        0);
  check "e2e45: direct splice x30 byte-equal edited-off"
    !splice45_ok;

  (* layer 2b step 46: per-section scan memo in
     skeleton_plan -- the splice chain plans twice over
     nearly the same sections (prev partition audit, final
     splice audit), each plan rescanning every section.
     Semantics unchanged: repeated plans equal, mentions
     and unknown-helper refusal survive the memo, direct
     splice x30 byte-equal edited-off, timing printed. *)
  let plan46_sections =
    [ "call @__sla_print_bool()\n"; "call @sa_print_bytes()\n";
      "x = SLA_STR_3\n"; "call @sa_fmt_f64_shortest_into()\n" ]
  in
  check "e2e46: repeated skeleton_plan equal (memo hit)"
    (skeleton_plan plan46_sections = skeleton_plan plan46_sections);
  check "e2e46: memoized mentions keep extern flags"
    (match skeleton_plan plan46_sections with
     | Some plan ->
         plan.extern_flags = [ "need_print_extern"; "need_fmt_f64" ]
         && plan.str_consts = [ 3 ]
     | None -> false);
  check "e2e46: unknown helper still refused on repeat"
    (skeleton_plan [ "call @__sla_wat_thing()\n" ] = None
     && skeleton_plan [ "call @__sla_wat_thing()\n" ] = None);
  check "e2e46: audit repeated equal on 400-def output"
    (audit_skeleton_plan big_edit_off = []
     && audit_skeleton_plan big_edit_off = []);
  let splice46_ok = ref true in
  bench43 "splice46_source_changed" (fun () ->
    match
      splice_source_changed ~prev_out:big_off ~name:"f200"
        ~source:src42e
    with
    | Ok out ->
        if out <> big_edit_off then splice46_ok := false;
        String.length out
    | Error _ ->
        splice46_ok := false;
        0);
  check "e2e46: direct splice x30 byte-equal edited-off"
    !splice46_ok;

  (* layer 2b step 47: profile where splice time remains
     after the step-46 scan memo (flat vs step 45).  Split
     the 400-def output once and time each splice-chain
     component on it: split, order audit, skeleton audit
     (plan + closure + compares), plan alone, and the
     parse+skeleton-lower fresh section.  Printed, never
     asserted; correctness asserted: audits clean, plan
     present, fresh skeleton lowers, splice x30 byte-equal. *)
  let items47 = split_sa_output big_edit_off in
  let sections47 =
    List.filter_map
      (fun it ->
         match it.sa_kind with Sa_func _ -> Some it.sa_text | _ -> None)
      items47
  in
  bench43 "split_sa_output47" (fun () ->
    List.length (split_sa_output big_edit_off));
  bench43 "audit_order_items47" (fun () ->
    List.length (audit_sa_order_items items47));
  bench43 "audit_skeleton_items47" (fun () ->
    List.length (audit_skeleton_plan_items items47));
  bench43 "skeleton_plan47" (fun () ->
    match skeleton_plan sections47 with
    | Some plan -> List.length plan.str_consts
    | None -> -1);
  bench43 "parse_skeleton_lower47" (fun () ->
    let prog = Sla_parser.parse_source src42e in
    match skeleton_program prog ~name:"f200" with
    | Some skeleton ->
        String.length (Sla_lower.lower_program skeleton)
    | None -> -1);
  check "e2e47: component audits clean, plan present"
    (audit_sa_order_items items47 = []
     && audit_skeleton_plan_items items47 = []
     && skeleton_plan sections47 <> None);
  let splice47_ok = ref true in
  bench43 "splice47_source_changed" (fun () ->
    match
      splice_source_changed ~prev_out:big_off ~name:"f200"
        ~source:src42e
    with
    | Ok out ->
        if out <> big_edit_off then splice47_ok := false;
        String.length out
    | Error _ ->
        splice47_ok := false;
        0);
  check "e2e47: direct splice x30 byte-equal edited-off"
    !splice47_ok;

  (* layer 2b step 48: concurrent same-cache compiles.
     Four forked children compile the same 400-def file
     against the same cache dir/key five times each
     (mint/splice/hit races on one prev pair).  Every
     child output must byte-equal the cache-off whole
     lowering, the surviving pair must load clean with
     the edited source, and no pid temp may be left
     behind: pid-suffixed temps + atomic rename (step 19)
     keep last-writer-wins whole, never torn. *)
  Unix.putenv "SLA_DEFCACHE_DIR" big_cache;
  Unix.putenv "SLA_DEFCACHE" "1";
  flush stdout;
  let child_result i =
    Filename.concat e2e42_dir
      (Printf.sprintf "child48_%d.txt" i)
  in
  let spawn48 i =
    match Unix.fork () with
    | 0 ->
        let ok = ref true in
        (try
           for _ = 1 to 5 do
             let out =
               Sla_frontend.compile_to_sa ~filename:big_path
                 src42e
             in
             if out <> big_edit_off then ok := false
           done
         with _ -> ok := false);
        let oc = open_out_bin (child_result i) in
        output_string oc (if !ok then "ok" else "bad");
        close_out oc;
        Unix._exit (if !ok then 0 else 1)
    | pid -> pid
  in
  let pids48 = List.map spawn48 [ 0; 1; 2; 3 ] in
  let exits48 =
    List.map
      (fun pid ->
         match snd (Unix.waitpid [] pid) with
         | Unix.WEXITED 0 -> true
         | _ -> false)
      pids48
  in
  Unix.putenv "SLA_DEFCACHE" "0";
  let read_small path =
    try
      let ic = open_in_bin path in
      let data =
        really_input_string ic (in_channel_length ic)
      in
      close_in ic;
      data
    with _ -> ""
  in
  check "e2e48: 4 concurrent children exit clean"
    (List.for_all (fun b -> b) exits48);
  check "e2e48: every concurrent output byte-equal off"
    (List.for_all
       (fun i -> read_small (child_result i) = "ok")
       [ 0; 1; 2; 3 ]);
  check "e2e48: surviving pair loads, edited source"
    (match load_prev_pair ~dir:big_cache ~key:big_path with
     | Ok pair ->
         pair.prev_source = src42e
         && pair.prev_out = big_edit_off
     | Error _ -> false);
  check "e2e48: no pid temp left in cache dir"
    (Sys.readdir big_cache |> Array.to_list
     |> List.for_all (fun f ->
            let rec has_tmp i =
              i + 5 <= String.length f
              && (String.sub f i 5 = ".tmp."
                  || has_tmp (i + 1))
            in
            not (has_tmp 0)));

  (* layer 2b step 49: referenced-only sibling protos.
     Skeleton lowering was 84% of splice cost at step 47
     (monomorphization walks every empty proto); now only
     siblings named by the changed body/signature or const
     initialisers keep a proto, with macro/duplicate/exotic-
     signature guards falling back to the full skeleton.
     Differential: every splice byte-equal cache-off whole,
     guard shapes keep the full skeleton or the old error. *)
  let skel_len49 src name =
    match skeleton_program (Sla_parser.parse_source src) ~name with
    | Some prog -> List.length prog.Sla_ast.decls
    | None -> -1
  in
  let splice_eq49 prev name next =
    splice_source_changed
      ~prev_out:(Sla_frontend.compile_to_sa prev) ~name ~source:next
    = Ok (Sla_frontend.compile_to_sa next)
  in
  let unused49 =
    "fn u1() -> i32 { return 1; } fn u2() -> i32 { return 2; } \
     fn helper() -> i32 { return 40; } "
  in
  check "e2e49: referenced sibling kept, unused dropped"
    (skel_len49 (unused49 ^ "fn main() -> i32 { return helper() + 2; }")
       "main"
     = 2);
  check "e2e49: referenced splice byte-equal whole"
    (splice_eq49
       (unused49 ^ "fn main() -> i32 { return helper() + 1; }")
       "main"
       (unused49 ^ "fn main() -> i32 { return helper() + 2; }"));
  check "e2e49: no-reference splice byte-equal whole"
    (splice_eq49
       (unused49 ^ "fn main() -> i32 { return 1; }") "main"
       (unused49 ^ "fn main() -> i32 { return 2; }"));
  check "e2e49: closure ref splice byte-equal whole"
    (splice_eq49
       (unused49
       ^ "fn main() -> i32 { let y = 1; \
          let f = |x: int| x + helper(); return f(y); }")
       "main"
       (unused49
       ^ "fn main() -> i32 { let y = 2; \
          let f = |x: int| x + helper(); return f(y); }"));
  check "e2e49: while-cond ref splice byte-equal whole"
    (splice_eq49
       (unused49
       ^ "fn main() -> i32 { let s = 0; \
          while s < helper() { s = s + 41; } return s; }")
       "main"
       (unused49
       ^ "fn main() -> i32 { let s = 0; \
          while s < helper() { s = s + 42; } return s; }"));
  check "e2e49: shadowed sibling name splice byte-equal whole"
    (splice_eq49
       (unused49
       ^ "fn main() -> i32 { let helper = 1; return helper + 1; }")
       "main"
       (unused49
       ^ "fn main() -> i32 { let helper = 1; return helper + 2; }"));
  check "e2e49: string const splice byte-equal whole"
    (splice_eq49
       (unused49
       ^ "fn main() -> i32 { println(\"hi49\"); return 1; }")
       "main"
       (unused49
       ^ "fn main() -> i32 { println(\"hi49\"); return 2; }"));
  let macro49 =
    "macro twice(out: i32, v) { out = v + v; } " ^ unused49
    ^ "fn main() -> i32 { return twice(1); }"
  in
  (* Step 74 supersedes the step-49 macro guard: macro
     bodies are walked for references, so a macro no
     longer forces the full skeleton. *)
  check "e2e74: macro present drops unused siblings"
    (skel_len49 macro49 "main" = 2);
  check "e2e49: macro splice byte-equal whole"
    (splice_eq49 macro49 "main"
       ("macro twice(out: i32, v) { out = v + v; } " ^ unused49
       ^ "fn main() -> i32 { return twice(2); }"));
  let macro74 =
    "macro addh(out: i32, v) { out = v + helper(); } " ^ unused49
    ^ "fn main() -> i32 { return addh(1); }"
  in
  check "e2e74: macro-body sibling reference kept"
    (skel_len49 macro74 "main" = 3);
  check "e2e74: macro-body reference splice byte-equal whole"
    (splice_eq49 macro74 "main"
       ("macro addh(out: i32, v) { out = v + helper(); } "
       ^ unused49 ^ "fn main() -> i32 { return addh(2); }"));
  let macro74n =
    "macro inner(out: i32, v) { out = v + helper(); } \
     macro outer(out: i32, v) { out = inner(v); } " ^ unused49
    ^ "fn main() -> i32 { return outer(1); }"
  in
  check "e2e74: nested macro splice byte-equal whole"
    (splice_eq49 macro74n "main"
       ("macro inner(out: i32, v) { out = v + helper(); } \
         macro outer(out: i32, v) { out = inner(v); } "
       ^ unused49 ^ "fn main() -> i32 { return outer(2); }"));
  check "e2e74: macro/fn name collision keeps full skeleton"
    (skel_len49
       ("macro helper(out: i32, v) { out = v; } " ^ unused49
       ^ "fn main() -> i32 { return 1; }")
       "main"
     = 5);
  check "e2e49: duplicate sibling still errors, not spliced"
    (match
       splice_source_changed
         ~prev_out:(Sla_frontend.compile_to_sa
                      (unused49
                      ^ "fn main() -> i32 { return 1; }"))
         ~name:"main"
         ~source:(unused49
                 ^ "fn u1() -> i32 { return 9; } \
                    fn main() -> i32 { return 2; }")
     with
     | Error (Lower_failed _) -> true
     | _ -> false);
  let exotic49 =
    "fn m(x: Option<i32>) -> i32 { return 0; } "
    ^ unused49 ^ "fn main() -> i32 { return 2; }"
  in
  check "e2e49: exotic sibling signature keeps full skeleton"
    (skel_len49 exotic49 "main" = 5);
  check "e2e49: exotic sibling splice byte-equal whole"
    (splice_eq49
       ("fn m(x: Option<i32>) -> i32 { return 0; } " ^ unused49
       ^ "fn main() -> i32 { return 1; }")
       "main" exotic49);
  check "e2e49: impl-method change drops unused, byte-equal"
    (splice_eq49
       (unused49
       ^ "struct C { n: i32 } \
          impl C { fn bump(self) -> i32 { self.n = self.n + 1; \
          return self.n; } } \
          fn main() -> i32 { let c = C { n: 1 }; return c.bump(); }")
       "impl:C.bump"
       (unused49
       ^ "struct C { n: i32 } \
          impl C { fn bump(self) -> i32 { self.n = self.n + 2; \
          return self.n; } } \
          fn main() -> i32 { let c = C { n: 1 }; return c.bump(); }"));
  let adds49_prev = unused49 ^ "fn main() -> i32 { return 1; }" in
  let adds49_next =
    unused49 ^ "fn main() -> i32 { return helper() + 2; }"
  in
  check "e2e49: edit adding sibling call splices byte-equal"
    (compile_changed_or_whole ~enabled:true
       ~prev_out:(Sla_frontend.compile_to_sa adds49_prev)
       ~name:"main" ~source:adds49_next
       ~whole:(fun () -> Sla_frontend.compile_to_sa adds49_next)
     = (Sla_frontend.compile_to_sa adds49_next, Spliced));
  check "e2e49: edit removing sibling call splices byte-equal"
    (compile_changed_or_whole ~enabled:true
       ~prev_out:(Sla_frontend.compile_to_sa adds49_next)
       ~name:"main" ~source:adds49_prev
       ~whole:(fun () -> Sla_frontend.compile_to_sa adds49_prev)
     = (Sla_frontend.compile_to_sa adds49_prev, Spliced));
  check "e2e49: 400-def skeleton is changed def only"
    (skel_len49 src42e "f200" = 1);
  bench43 "parse_skeleton_lower49" (fun () ->
    let prog = Sla_parser.parse_source src42e in
    match skeleton_program prog ~name:"f200" with
    | Some skeleton ->
        String.length (Sla_lower.lower_program skeleton)
    | None -> -1);
  let splice49_ok = ref true in
  bench43 "splice49_source_changed" (fun () ->
    match
      splice_source_changed ~prev_out:big_off ~name:"f200"
        ~source:src42e
    with
    | Ok out ->
        if out <> big_edit_off then splice49_ok := false;
        String.length out
    | Error _ ->
        splice49_ok := false;
        0);
  check "e2e49: direct splice x30 byte-equal edited-off"
    !splice49_ok;

  (* layer 2b step 50: referenced-only impl methods, same
     eligibility as step 49; op_* overloads always kept
     (implicit binary-operator dispatch), empty impls drop. *)
  let methods50 src name =
    match skeleton_program (Sla_parser.parse_source src) ~name with
    | Some prog ->
        List.fold_left
          (fun acc -> function
            | Sla_ast.Impl im ->
                acc + List.length im.Sla_ast.imethods
            | _ -> acc)
          0 prog.Sla_ast.decls
    | None -> -1
  in
  let base50 main_body =
    "struct C { n: i32 } \
     impl C { fn bump(self) -> i32 { return self.n + 1; } \
     fn unused1(self) -> i32 { return 11; } \
     fn unused2(self) -> i32 { return 12; } } \
     struct D { n: i32 } \
     impl D { fn zap(self) -> i32 { return 13; } } \
     fn main() -> i32 { " ^ main_body ^ " }"
  in
  check "e2e50: referenced method kept, unused impl dropped"
    (methods50
       (base50 "let c = C { n: 1 }; return c.bump();")
       "main"
     = 1
    && skel_len49
         (base50 "let c = C { n: 1 }; return c.bump();")
         "main"
       = 4);
  check "e2e50: method-call splice byte-equal whole"
    (splice_eq49
       (base50 "let c = C { n: 1 }; return c.bump();")
       "main"
       (base50 "let c = C { n: 2 }; return c.bump();"));
  check "e2e50: no method ref drops all impls, byte-equal"
    (methods50 (base50 "return 1;") "main" = 0
    && splice_eq49 (base50 "return 1;") "main"
         (base50 "return 2;"));
  let assoc50 n =
    "struct C { n: i32 } \
     impl C { fn make() -> C { return C { n: 3 }; } \
     fn unused1(self) -> i32 { return 11; } } \
     fn main() -> i32 { let c = C::make(); return c.n + "
    ^ n ^ "; }"
  in
  check "e2e50: assoc-call splice byte-equal whole"
    (methods50 (assoc50 "3") "main" = 1
    && splice_eq49 (assoc50 "3") "main" (assoc50 "4"));
  let op50 k =
    "struct Vec2 { x: i32, y: i32, } \
     @overload Vec2 { fn +(self: Vec2, other: Vec2) -> Vec2 \
     { return Vec2 { x: self.x + other.x, \
     y: self.y + other.y }; } } \
     impl Vec2 { fn unused1(self) -> i32 { return 11; } } \
     fn main() -> i32 { let a = Vec2 { x: " ^ k
    ^ ", y: 3 }; let b = Vec2 { x: 5, y: 7 }; \
       let c = a + b; return c.x + c.y; }"
  in
  check "e2e50: op_add kept implicitly, splice byte-equal"
    (methods50 (op50 "2") "main" = 1
    && splice_eq49 (op50 "2") "main" (op50 "4"));
  let sib50 k =
    "struct C { n: i32 } \
     impl C { fn bump(self) -> i32 { return self.helper() + "
    ^ k
    ^ "; } fn helper(self) -> i32 { return self.n; } \
       fn unused1(self) -> i32 { return 11; } } \
       fn main() -> i32 { let c = C { n: 1 }; \
       return c.bump(); }"
  in
  check "e2e50: changed method keeps sibling it calls"
    (methods50 (sib50 "1") "impl:C.bump" = 2
    && splice_eq49 (sib50 "1") "impl:C.bump" (sib50 "2"));
  let big50 =
    let buf = Buffer.create 8192 in
    Buffer.add_string buf "struct C { n: i32 } impl C { ";
    for i = 0 to 399 do
      Buffer.add_string buf
        (Printf.sprintf
           "fn m%d(self) -> i32 { return self.n + %d; } " i i)
    done;
    Buffer.add_string buf
      "} fn main() -> i32 { let c = C { n: 1 }; \
       return c.m7(); }";
    Buffer.contents buf
  in
  check "e2e50: 400-method skeleton keeps referenced only"
    (methods50 big50 "main" = 1);
  bench43 "parse_skeleton_lower50_400methods" (fun () ->
    let prog = Sla_parser.parse_source big50 in
    match skeleton_program prog ~name:"main" with
    | Some skeleton ->
        String.length (Sla_lower.lower_program skeleton)
    | None -> -1);
  (* same shape with a macro decl forces the full skeleton
     (step 49 guard): parse + lowering all 400 protos *)
  let big50_full =
    "macro twice(out: i32, v) { out = v + v; } " ^ big50
  in
  bench43 "parse_skeleton_lower50_full400methods" (fun () ->
    let prog = Sla_parser.parse_source big50_full in
    match skeleton_program prog ~name:"main" with
    | Some skeleton ->
        String.length (Sla_lower.lower_program skeleton)
    | None -> -1);

  (* layer 2b step 51: compile_prev_or_whole threads the
     current source's already-parsed program (and skeleton)
     from the start-gap proof into the splice, and the
     sentinel parse is a lazy constant: cur parses once.
     Byte output and fallback reasons unchanged. *)
  let prev_eq51 prev next =
    compile_prev_or_whole ~enabled:true ~prev_source:prev
      ~prev_out:(Sla_frontend.compile_to_sa prev) ~source:next
      ~whole:(fun () -> Sla_frontend.compile_to_sa next)
    = (Sla_frontend.compile_to_sa next, Spliced)
  in
  check "e2e51: prev ordinary edit splices byte-equal whole"
    (prev_eq51
       "fn helper() -> i32 { return 40; } \
        fn main() -> i32 { return helper() + 1; }"
       "fn helper() -> i32 { return 40; } \
        fn main() -> i32 { return helper() + 2; }");
  check "e2e51: prev macro-call edit splices byte-equal whole"
    (prev_eq51
       "macro twice(out: i32, v) { out = v + v; } \
        fn main() -> i32 { return twice(3); }"
       "macro twice(out: i32, v) { out = v + v; } \
        fn main() -> i32 { return twice(4); }");
  check "e2e51: prev impl-method edit splices byte-equal whole"
    (prev_eq51 (sib50 "1") (sib50 "2"));
  (* fallback: unparseable cur still falls back (whole runs),
     sentinel-name collision still refuses the splice *)
  let fb51_calls = ref 0 in
  check "e2e51: prev unparseable cur falls back to whole"
    (match
       compile_prev_or_whole ~enabled:true
         ~prev_source:"fn main() -> i32 { return 1; }"
         ~prev_out:"prev" ~source:"fn main() -> i32 { return ; }"
         ~whole:(fun () ->
            incr fb51_calls;
            "whole-out")
     with
     | "whole-out", Whole_fallback _ -> !fb51_calls = 1
     | _ -> false);
  check "e2e51: prev sentinel collision falls back to whole"
    (compile_prev_or_whole ~enabled:true
       ~prev_source:
         "fn sla_defcache_sentinel_fn() -> i32 { return 1; } \
          fn main() -> i32 { return 1; }"
       ~prev_out:"prev"
       ~source:
         "fn sla_defcache_sentinel_fn() -> i32 { return 1; } \
          fn main() -> i32 { return 2; }"
       ~whole:(fun () -> "whole-out")
     = ("whole-out", Whole_fallback Splice_rejected));
  let prev51_ok = ref true in
  bench43 "compile_prev51_400def" (fun () ->
    match
      compile_prev_or_whole ~enabled:true ~prev_source:src42
        ~prev_out:big_off ~source:src42e
        ~whole:(fun () -> big_edit_off)
    with
    | out, Spliced ->
        if out <> big_edit_off then prev51_ok := false;
        String.length out
    | _ ->
        prev51_ok := false;
        0);
  check "e2e51: prev 400-def splice x30 byte-equal edited-off"
    !prev51_ok;

  (* layer 2b step 52: in-process 2-entry proof memo.
     Successive compiles reuse last round's cur proof as
     this round's prev proof (exact name+source key). *)
  let chain52 =
    [ "fn helper() -> i32 { return 40; } fn main() -> i32 { return helper() + 1; }";
      "fn helper() -> i32 { return 40; } fn main() -> i32 { return helper() + 2; }";
      "fn helper() -> i32 { return 41; } fn main() -> i32 { return helper() + 2; }";
      "fn helper() -> i32 { return 41; } fn main() -> i32 { return helper() + 3; }" ]
  in
  let chain52_ok = ref true in
  let rec run_chain52 = function
    | prev :: (next :: _ as rest) ->
        if not (prev_eq51 prev next) then chain52_ok := false;
        run_chain52 rest
    | _ -> ()
  in
  run_chain52 chain52;
  check "e2e52: successive edit chain splices byte-equal whole"
    !chain52_ok;
  (* same source under a different changed name must not
     reuse the other name's proof/skeleton *)
  check "e2e52: name switch after memo prime byte-equal"
    (prev_eq51
       "fn a() -> i32 { return 1; } fn b() -> i32 { return 2; } fn main() -> i32 { return a() + b(); }"
       "fn a() -> i32 { return 1; } fn b() -> i32 { return 3; } fn main() -> i32 { return a() + b(); }"
     && prev_eq51
          "fn a() -> i32 { return 1; } fn b() -> i32 { return 3; } fn main() -> i32 { return a() + b(); }"
          "fn a() -> i32 { return 9; } fn b() -> i32 { return 3; } fn main() -> i32 { return a() + b(); }");
  (* memoized refuse/defer proofs keep the same fallback *)
  let fb52 () =
    compile_prev_or_whole ~enabled:true
      ~prev_source:
        "fn sla_defcache_sentinel_fn() -> i32 { return 1; } fn main() -> i32 { return 1; }"
      ~prev_out:"prev"
      ~source:
        "fn sla_defcache_sentinel_fn() -> i32 { return 1; } fn main() -> i32 { return 2; }"
      ~whole:(fun () -> "whole-out")
  in
  check "e2e52: sentinel collision fallback stable on memo hit"
    (fb52 () = ("whole-out", Whole_fallback Splice_rejected)
     && fb52 () = ("whole-out", Whole_fallback Splice_rejected));
  let bad52 () =
    compile_prev_or_whole ~enabled:true
      ~prev_source:"fn main() -> i32 { return 1; }"
      ~prev_out:"prev" ~source:"fn main() -> i32 { return ; }"
      ~whole:(fun () -> "whole-out")
  in
  check "e2e52: unparseable cur fallback stable on memo hit"
    (match (bad52 (), bad52 ()) with
     | ("whole-out", Whole_fallback _),
       ("whole-out", Whole_fallback _) -> true
     | _ -> false);
  (* successive-edit timing: each rep's prev is the previous
     rep's cur (distinct edit every rep), so prev proof hits
     the memo and cur proof is computed fresh *)
  let chain52_srcs =
    List.init 31 (fun i -> big_src (1000 + i))
  in
  let chain52_offs =
    List.map Sla_frontend.compile_to_sa chain52_srcs
  in
  let chain52_pairs =
    let rec go srcs offs acc =
      match (srcs, offs) with
      | p :: (c :: _ as srcs'), po :: (co :: _ as offs') ->
          go srcs' offs' ((p, po, c, co) :: acc)
      | _ -> List.rev acc
    in
    go chain52_srcs chain52_offs []
  in
  let chain52_idx = ref 0 in
  let chain52_bench_ok = ref true in
  bench43 "compile_prev52_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain52_pairs !chain52_idx
    in
    incr chain52_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain52_bench_ok := false;
        String.length out
    | _ ->
        chain52_bench_ok := false;
        0);
  check "e2e52: 400-def successive chain x30 byte-equal off"
    !chain52_bench_ok;

  (* layer 2b step 53: partition memo primed by splice.
     Successive chain stays byte-equal, the partition of a
     spliced output equals the partition computed from its
     split items, and a corrupt prev_out still refuses
     after other outputs were primed. *)
  let chain53_ok = ref true in
  let rec run_chain53 = function
    | prev :: (next :: _ as rest) ->
        if not (prev_eq51 prev next) then chain53_ok := false;
        run_chain53 rest
    | _ -> ()
  in
  run_chain53 chain52;
  check "e2e53: successive chain byte-equal with partition memo"
    !chain53_ok;
  check "e2e53: primed partition equals split classification"
    (match partition_sa_output big_edit_off with
     | Some (body, tail) ->
         List.length body
         = List.length
             (List.filter
                (fun it ->
                   match it.sa_kind with
                   | Sa_func _ -> true
                   | Sa_extern n -> not (generated_extern n)
                   | _ -> false)
                (split_sa_output big_edit_off))
         && String.concat ""
              (List.map (fun it -> it.sa_text)
                 (split_sa_output big_edit_off))
            = big_edit_off
         && List.for_all
              (fun it ->
                 match it.sa_kind with Sa_func _ -> false | _ -> true)
              tail
     | None -> false);
  check "e2e53: corrupt prev_out still refuses after priming"
    (match
       splice_source_changed
         ~prev_out:
           "@f() -> i64:\n    return 1\n@f() -> i64:\n    return 2\n"
         ~name:"f200" ~source:src42e
     with
     | Error _ ->
         partition_sa_output
           "@f() -> i64:\n    return 1\n@f() -> i64:\n    return 2\n"
         = None
     | Ok _ -> false);
  let chain53_srcs = List.init 31 (fun i -> big_src (2000 + i)) in
  let chain53_offs =
    List.map Sla_frontend.compile_to_sa chain53_srcs
  in
  let chain53_pairs =
    let rec go srcs offs acc =
      match (srcs, offs) with
      | p :: (c :: _ as srcs'), po :: (co :: _ as offs') ->
          go srcs' offs' ((p, po, c, co) :: acc)
      | _ -> List.rev acc
    in
    go chain53_srcs chain53_offs []
  in
  let chain53_idx = ref 0 in
  let chain53_bench_ok = ref true in
  bench43 "compile_prev53_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain53_idx
    in
    incr chain53_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain53_bench_ok := false;
        String.length out
    | _ ->
        chain53_bench_ok := false;
        0);
  check "e2e53: 400-def successive chain x30 byte-equal off"
    !chain53_bench_ok;

  (* layer2b-54: counter-span memo -- repeated audits of
     the same sections (splice_changed audits body and
     body') must give identical verdicts, a corrupt body
     must still report problems on the memo-hit pass, and
     the successive chain stays byte-equal. *)
  check "e2e54: audit_counter_order stable across memo hits"
    (match partition_sa_output big_edit_off with
     | Some (body, _) ->
         let first = audit_counter_order body in
         first = [] && audit_counter_order body = first
         && audit_counter_order (List.rev body) <> []
         && audit_counter_order (List.rev body)
            = audit_counter_order (List.rev body)
     | None -> false);
  let chain54_idx = ref 0 in
  let chain54_bench_ok = ref true in
  bench43 "compile_prev54_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain54_idx
    in
    incr chain54_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain54_bench_ok := false;
        String.length out
    | _ ->
        chain54_bench_ok := false;
        0);
  check "e2e54: 400-def successive chain x30 byte-equal off"
    !chain54_bench_ok;

  (* layer2b-55: single-item fast path must agree with the
     split-based acceptance on every shape: user func and
     user extern accepted with text unchanged; empty,
     preamble-only, preamble+func, two funcs, generated
     extern, const and helper sections rejected. *)
  let item55 section =
    match body_item_of_section section with
    | Some it -> Some it.sa_text
    | None -> None
  in
  check "e2e55: func section accepted verbatim"
    (item55 "@f() -> i64:\n    return 1\n"
     = Some "@f() -> i64:\n    return 1\n");
  check "e2e55: user extern accepted, generated rejected"
    (item55 "@extern my_ext(i64) -> i64\n" <> None
     && item55 "@extern sa_print_bytes(i64, i64) -> i64\n" = None);
  check "e2e55: empty/preamble/multi-item rejected"
    (item55 "" = None && item55 "; preamble\n" = None
     && item55 "; preamble\n@f() -> i64:\n    return 1\n" = None
     && item55 "@f() -> i64:\n    return 1\n@g() -> i64:\n    return 2\n"
        = None);
  check "e2e55: const/helper sections rejected, indented @ kept"
    (item55 "@const SLA_STR_1 = \"x\"\n" = None
     && item55 "@f() -> i64:\n    @not_a_section\n" <> None);
  let chain55_idx = ref 0 in
  let chain55_bench_ok = ref true in
  bench43 "compile_prev55_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain55_idx
    in
    incr chain55_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain55_bench_ok := false;
        String.length out
    | _ ->
        chain55_bench_ok := false;
        0);
  check "e2e55: 400-def successive chain x30 byte-equal off"
    !chain55_bench_ok;

  (* layer2b-56: the proof-lowered changed section threaded
     to the splice must be byte-identical to the section a
     skeleton-only lowering yields, across plain, string,
     macro, label, extern and impl shapes; the successive
     chain (which now splices from the threaded section)
     stays byte-equal. *)
  let fresh56_eq name source sa_name =
    let _, pp = allocation_spans_of_source ~name source in
    let threaded =
      match pp with
      | Some { pp_fresh_section = Some s; _ } -> Some s
      | _ -> None
    in
    let skeleton_only =
      try
        match
          skeleton_program (Sla_parser.parse_source source) ~name
        with
        | Some skeleton ->
            fresh_section_of_skeleton
              ~out:(Sla_lower.lower_program skeleton) ~name:sa_name
        | None -> None
      with _ -> None
    in
    threaded <> None && threaded = skeleton_only
  in
  check "e2e56: proof section = skeleton section, plain"
    (fresh56_eq "f"
       "fn f() -> i32 { return 1; }\n\
        fn g() -> i32 { return f(); }\n"
       "f");
  check "e2e56: proof section = skeleton section, string"
    (fresh56_eq "f"
       "fn f() -> i32 { println(\"hi there\"); return 1; }\n\
        fn g() -> i32 { return f(); }\n"
       "f");
  check "e2e56: proof section = skeleton section, macro"
    (fresh56_eq "f"
       "macro twice(out: i32, v) { out = v + v; }\n\
        fn f() -> i32 { let s = twice(21); return s; }\n"
       "f");
  check "e2e56: proof section = skeleton section, labels"
    (fresh56_eq "f"
       "fn f(n: i32) -> i32 { if n > 0 { return n; } \
        return 0 - n; }\nfn g() -> i32 { return f(3); }\n"
       "f");
  check "e2e56: proof section = skeleton section, extern"
    (fresh56_eq "f"
       "extern fn sa_abs(n: i64) -> i64;\n\
        fn f() -> i64 { return sa_abs(0 - 3); }\n"
       "f");
  check "e2e56: proof section = skeleton section, impl"
    (fresh56_eq "impl:C.bump"
       "struct C { n: i32 } \
        impl C { fn bump(self) -> i32 { return self.n + 1; } \
        fn get(self) -> i32 { return self.n; } } \
        fn main() -> i32 { let a = C { n: 1 }; \
        return a.bump(); }"
       "__sla_m_C_bump");
  let chain56_idx = ref 0 in
  let chain56_bench_ok = ref true in
  bench43 "compile_prev56_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain56_idx
    in
    incr chain56_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain56_bench_ok := false;
        String.length out
    | _ ->
        chain56_bench_ok := false;
        0);
  check "e2e56: 400-def successive chain x30 byte-equal off"
    !chain56_bench_ok;

  (* layer2b-57: split_definitions two-entry exact-text memo.
     A hit returns the identical list; a different text never
     hits; after two other sources evict an entry the split
     recomputes to an equal (not identical) list; duplicate
     names keep their #n suffixes through the memo. *)
  let src57a =
    "fn f() -> i32 { return 1; }\nfn f() -> i32 { return 2; }\n"
  in
  let src57b = "fn g() -> i32 { return 3; }\n" in
  let src57c = "fn h() -> i32 { return 4; }\n" in
  let defs57a = split_definitions src57a in
  check "e2e57: memo hit is identical list"
    (split_definitions src57a == defs57a);
  check "e2e57: duplicate names keep suffixes"
    (List.map (fun d -> d.name) defs57a = [ "f"; "f#2" ]);
  check "e2e57: different text does not hit"
    (split_definitions src57b != defs57a
     && List.map (fun d -> d.name) (split_definitions src57b)
        = [ "g" ]);
  ignore (split_definitions src57c);
  let defs57a' = split_definitions src57a in
  check "e2e57: evicted entry recomputes equal"
    (defs57a' != defs57a
     && List.map (fun d -> (d.name, d.hash, d.section, d.offset))
          defs57a'
        = List.map
            (fun d -> (d.name, d.hash, d.section, d.offset))
            defs57a);
  check "e2e57: empty and preamble-only splits stable"
    (split_definitions "" = []
     && List.map (fun d -> d.name)
          (split_definitions "// just a comment\n")
        = [ "__preamble__" ]);
  let chain57_idx = ref 0 in
  let chain57_bench_ok = ref true in
  bench43 "compile_prev57_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain57_idx
    in
    incr chain57_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain57_bench_ok := false;
        String.length out
    | _ ->
        chain57_bench_ok := false;
        0);
  check "e2e57: 400-def successive chain x30 byte-equal off"
    !chain57_bench_ok;

  (* layer2b-58: splice_changed skips the second whole-body
     audit only when the shifted span equals the cached span.
     A narrower span must still be rejected by the full audit
     (the following section no longer continues exactly), and
     a wider span in the last section, where no continuation
     follows, must still be accepted by that audit. *)
  let body58 =
    [ "@a() -> i64:\n    sla_t1 = 1\n    sla_t2 = sla_t1\n\
       return sla_t2\n\n";
      "@b() -> i64:\n    sla_t3 = 2\n    sla_t4 = sla_t3\n\
       L_SLA_IF_5:\n    return sla_t4\n\n";
      "@main() -> i64:\n    sla_t5 = 3\n    return sla_t5\n\n" ]
  in
  check "e2e58: same-span splice accepted"
    (splice_changed ~body:body58 ~index:1
       ~fresh:"@b() -> i64:\n    sla_t1 = 9\n    sla_t2 = sla_t1\n\
               L_SLA_IF_1:\n    return sla_t2\n\n"
       ~tail:[]
     = Some
         ("@a() -> i64:\n    sla_t1 = 1\n    sla_t2 = sla_t1\n\
           return sla_t2\n\n"
          ^ "@b() -> i64:\n    sla_t3 = 9\n    sla_t4 = sla_t3\n\
             L_SLA_IF_5:\n    return sla_t4\n\n"
          ^ "@main() -> i64:\n    sla_t5 = 3\n    return sla_t5\n\n"));
  check "e2e58: narrower span still rejected by full audit"
    (splice_changed ~body:body58 ~index:1
       ~fresh:"@b() -> i64:\n    sla_t1 = 9\n\
               L_SLA_IF_1:\n    return sla_t1\n\n"
       ~tail:[]
     = None);
  check "e2e58: wider last-section span accepted by full audit"
    (splice_changed ~body:body58 ~index:2
       ~fresh:"@main() -> i64:\n    sla_t1 = 3\n\
               sla_t2 = sla_t1\n    return sla_t2\n\n"
       ~tail:[]
     = Some
         ("@a() -> i64:\n    sla_t1 = 1\n    sla_t2 = sla_t1\n\
           return sla_t2\n\n"
          ^ "@b() -> i64:\n    sla_t3 = 2\n    sla_t4 = sla_t3\n\
             L_SLA_IF_5:\n    return sla_t4\n\n"
          ^ "@main() -> i64:\n    sla_t5 = 3\n\
             sla_t6 = sla_t5\n    return sla_t6\n\n"));
  check "e2e58: label-only span diff still audited"
    (splice_changed ~body:body58 ~index:1
       ~fresh:"@b() -> i64:\n    sla_t1 = 9\n    sla_t2 = sla_t1\n\
               L_SLA_IF_1:\nL_SLA_ELSE_2:\n    return sla_t2\n\n"
       ~tail:[]
     <> None);
  let chain58_idx = ref 0 in
  let chain58_bench_ok = ref true in
  bench43 "compile_prev58_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain58_idx
    in
    incr chain58_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain58_bench_ok := false;
        String.length out
    | _ ->
        chain58_bench_ok := false;
        0);
  check "e2e58: 400-def successive chain x30 byte-equal off"
    !chain58_bench_ok;

  (* layer2b-59: per-section body-item classification is
     memoized by exact text.  A repeated splice of the same
     body must reassemble byte-identically, and memoized
     rejections (generated extern, two items in one
     section, preamble, empty) must stay rejections on the
     second, memo-hit call. *)
  let splice59_first = splice_cached ~body:body58 ~tail:[] in
  check "e2e59: repeated splice_cached byte-identical"
    (splice59_first <> None
     && splice_cached ~body:body58 ~tail:[] = splice59_first);
  let reject59 name section =
    check name
      (splice_cached ~body:[ section ] ~tail:[] = None
       && splice_cached ~body:[ section ] ~tail:[] = None)
  in
  reject59 "e2e59: generated extern section stays rejected"
    "@extern sa_print_bytes(&msg: ptr, len: u64) -> void\n\n";
  reject59 "e2e59: two items in one section stays rejected"
    "@a() -> i64:\n    return 1\n\n@b() -> i64:\n    return 2\n\n";
  reject59 "e2e59: preamble section stays rejected"
    "preamble\n@a() -> i64:\n    return 1\n\n";
  reject59 "e2e59: empty section stays rejected" "";
  let chain59_idx = ref 0 in
  let chain59_bench_ok = ref true in
  bench43 "compile_prev59_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain59_idx
    in
    incr chain59_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain59_bench_ok := false;
        String.length out
    | _ ->
        chain59_bench_ok := false;
        0);
  check "e2e59: 400-def successive chain x30 byte-equal off"
    !chain59_bench_ok;

  (* layer2b-60: per-item split-stability verdict is
     memoized by exact text.  A repeated reassemble of the
     same items must be byte-identical, and memoized
     rejections (wrong claimed kind, interior line-start
     [@], empty text) must stay rejections on the second,
     memo-hit call; a right-kind claim on the same text
     the wrong-kind claim rejected must still pass. *)
  let item60 =
    { sa_kind = Sa_func "a60";
      sa_text = "@a60() -> i64:\n    return 1\n\n" }
  in
  check "e2e60: split_stable hit stays true"
    (split_stable [ item60 ] && split_stable [ item60 ]);
  check "e2e60: wrong claimed kind stays rejected"
    (not
       (split_stable
          [ { item60 with sa_kind = Sa_func "other60" } ])
     && not
          (split_stable
             [ { item60 with sa_kind = Sa_const (1, "x") } ])
     && split_stable [ item60 ]);
  let reject60 name it =
    check name
      (not (split_stable [ it ]) && not (split_stable [ it ]))
  in
  reject60 "e2e60: interior line-start @ stays rejected"
    { sa_kind = Sa_func "a60";
      sa_text =
        "@a60() -> i64:\n    return 1\n\n@b60() -> i64:\n\
        \    return 2\n\n" };
  reject60 "e2e60: empty text stays rejected"
    { sa_kind = Sa_preamble; sa_text = "" };
  let reasm60_first =
    reassemble_canonical (split_sa_output big_edit_off)
  in
  check "e2e60: repeated reassemble byte-identical"
    (reasm60_first = Some big_edit_off
     && reassemble_canonical (split_sa_output big_edit_off)
        = reasm60_first);
  let chain60_idx = ref 0 in
  let chain60_bench_ok = ref true in
  bench43 "compile_prev60_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain60_idx
    in
    incr chain60_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain60_bench_ok := false;
        String.length out
    | _ ->
        chain60_bench_ok := false;
        0);
  check "e2e60: 400-def successive chain x30 byte-equal off"
    !chain60_bench_ok;

  (* layer2b-61: prev-decl reuse.  The current program is
     stood up from the prev decls plus a seeded re-parse of
     the changed [fn] section only; lowering it must be
     byte-identical to lowering the full parse, across
     struct-literal / enum-variant / macro shapes whose
     parsing depends on the type-surface seed.  Doubtful
     shapes (trait present, generic sibling, duplicate
     name, keyword word in a comment, impl change, changed
     fn turning generic) must bail to the full parse. *)
  let reuse61 prev next name =
    try
      reuse_prev_prog ~prev_source:prev
        ~prev_prog:(Sla_parser.parse_source prev) ~source:next
        ~name
    with _ -> None
  in
  let reuse61_eq prev next name =
    match reuse61 prev next name with
    | Some prog ->
        Sla_lower.lower_program prog
        = Sla_lower.lower_program (Sla_parser.parse_source next)
    | None -> false
  in
  check "e2e61: struct/const/helper reuse lowering byte-equal"
    (reuse61_eq skel_src_v1 skel_src_v2 "main");
  check "e2e61: enum variant reuse lowering byte-equal"
    (reuse61_eq
       "enum Color { R, G } fn main() -> i32 { \
        let c = Color::G; return 1; }"
       "enum Color { R, G } fn main() -> i32 { \
        let c = Color::G; return 2; }"
       "main");
  check "e2e61: macro reuse lowering byte-equal"
    (reuse61_eq
       "macro twice(out: i32, v) { out = v + v; } \
        fn main() -> i32 { let s = twice(21); return s + 1; }"
       "macro twice(out: i32, v) { out = v + v; } \
        fn main() -> i32 { let s = twice(21); return s + 2; }"
       "main");
  check "e2e61: trait present bails (prev unparseable)"
    (reuse61 trait_v1 trait_fn_v2 "main" = None);
  check "e2e61: generic sibling bails"
    (reuse61
       "fn id<T>(x: T) -> T { return x; } \
        fn main() -> i32 { return 1; }"
       "fn id<T>(x: T) -> T { return x; } \
        fn main() -> i32 { return 2; }"
       "main"
     = None);
  check "e2e61: duplicate name bails"
    (reuse61
       "fn a() -> i32 { return 1; } fn a() -> i32 { return 2; } \
        fn main() -> i32 { return 1; }"
       "fn a() -> i32 { return 1; } fn a() -> i32 { return 2; } \
        fn main() -> i32 { return 2; }"
       "main"
     = None);
  check "e2e61: keyword word in comment bails"
    (reuse61 "// struct fake\nfn main() -> i32 { return 1; }"
       "// struct fake\nfn main() -> i32 { return 2; }" "main"
     = None);
  check "e2e61: impl change bails"
    (reuse61
       "struct Point { x: i32, y: i32 } \
        impl Point { fn get(self) -> i32 { return self.x; } } \
        fn main() -> i32 { return 1; }"
       "struct Point { x: i32, y: i32 } \
        impl Point { fn get(self) -> i32 { return self.x + 1; } } \
        fn main() -> i32 { return 1; }"
       "Point.get"
     = None);
  check "e2e61: changed fn turning generic bails"
    (reuse61 "fn main() -> i32 { return 1; }"
       "fn main<T>(x: T) -> i32 { return 2; }" "main"
     = None);
  let chain61_idx = ref 0 in
  let chain61_bench_ok = ref true in
  bench43 "compile_prev61_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain61_idx
    in
    incr chain61_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain61_bench_ok := false;
        String.length out
    | _ ->
        chain61_bench_ok := false;
        0);
  check "e2e61: 400-def successive chain x30 byte-equal off"
    !chain61_bench_ok;

  (* layer 2b step 62: rank pair + decorated sort in
     reassemble, lazy labels in the order audit.  Profile:
     splice_cached ~0.00051 of the ~0.00165 s/rep chain,
     reassemble ~0.00030, sort key recomputation (label
     allocation per comparison) ~0.00015.  Rank values and
     audit messages pinned literally; shuffled reassembly
     and the chain stay byte-equal. *)
  let rank62_cases =
    [ (Sa_preamble, (0, 0, "preamble"));
      (Sa_extern "sa_print_bytes", (1, 0, "extern:sa_print_bytes"));
      ( Sa_extern "sa_fmt_f64_shortest_into",
        (1, 1, "extern:sa_fmt_f64_shortest_into") );
      (Sa_const (3, "x"), (2, 3, "const:3"));
      (Sa_extern "user_ext", (4, 0, "extern:user_ext"));
      (Sa_func "main", (4, 0, "func:main"));
      ( Sa_body_helper ("deepcopy", "__sla_dc"),
        (5, 0, "body:__sla_dc") );
      (Sa_body_helper ("move", "__sla_mv"), (5, 1, "body:__sla_mv"));
      ( Sa_body_helper ("reldup", "__sla_rd"),
        (5, 4, "body:__sla_rd") );
      ( Sa_body_helper ("wat", "__sla_w"),
        (5, 5, "body:__sla_w") ) ]
  in
  check "e2e62: rank pair and label pinned per kind"
    (List.for_all
       (fun (kind, (phase, sub, label)) ->
          sa_item_rank_pair kind = (phase, sub)
          && sa_item_rank kind = (phase, sub, label))
       rank62_cases);
  check "e2e62: head helper rank pair matches label rank"
    (List.for_all
       (fun h ->
          let kind = Sa_head_helper h in
          let phase, sub, label = sa_item_rank kind in
          sa_item_rank_pair kind = (phase, sub)
          && label = "head:" ^ h && phase = 3)
       [ "__sla_print_i64"; "__sla_print_i64_mag";
         "__sla_copy_bytes"; "__sla_u64_len"; "__sla_write_bool";
         "__sla_no_such_helper" ]);
  let item62 kind text = { sa_kind = kind; sa_text = text } in
  check "e2e62: order audit messages unchanged"
    (audit_sa_order_items
       [ item62 (Sa_func "main") "@main() -> i64:\n    return 0\n";
         item62 (Sa_const (1, "x")) "SLA_STR_1 = \"x\"\n";
         item62 (Sa_func "main") "@main() -> i64:\n    return 1\n" ]
     = [ "order:const:1 after func:main";
         "order:duplicate main" ]);
  check "e2e62: shuffled reassemble byte-equal canonical"
    (reassemble_canonical
       [ item62 (Sa_func "main") "@main() -> i64:\n    return 0\n";
         item62 Sa_preamble "// pre\n";
         item62 (Sa_const (1, "x")) "SLA_STR_1 = \"x\"\n" ]
     = Some "// pre\nSLA_STR_1 = \"x\"\n@main() -> i64:\n    return 0\n");
  let chain62_idx = ref 0 in
  let chain62_bench_ok = ref true in
  bench43 "compile_prev62_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain62_idx
    in
    incr chain62_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain62_bench_ok := false;
        String.length out
    | _ ->
        chain62_bench_ok := false;
        0);
  check "e2e62: 400-def successive chain x30 byte-equal off"
    !chain62_bench_ok;

  (* layer2b-63: body_index_of_func via the memoized
     body_item_of_section; verdicts pinned against the
     step-62 split-based definition over a section corpus
     (func/extern/const/preamble/empty/multi-item/helper),
     first duplicate wins, chain stays byte-equal. *)
  let body63 =
    [ "@alpha() -> i64:\n    return 1\n";
      "@extern user_ext(i64) -> i64\n";
      "@const SLA_STR_1 = \"x\"\n";
      "// preamble\n";
      "";
      "@beta() -> i64:\n    return 2\n@gamma() -> i64:\n    return 3\n";
      "@__sla_print_i64(x: i64) -> void:\n    return\n";
      "pre\n@delta() -> i64:\n    return 4\n";
      "@alpha() -> i64:\n    return 9\n";
      "@omega() -> i64:\n    x = \"a@b\"\n    return 5\n" ]
  in
  let body_index63_old ~body ~name =
    let rec go i = function
      | [] -> None
      | section :: rest -> (
          match split_sa_output section with
          | [ { sa_kind = Sa_func n; _ } ] when n = name -> Some i
          | _ -> go (i + 1) rest)
    in
    go 0 body
  in
  check "e2e63: body index matches split definition on corpus"
    (List.for_all
       (fun name ->
          body_index_of_func ~body:body63 ~name
          = body_index63_old ~body:body63 ~name)
       [ "alpha"; "beta"; "gamma"; "delta"; "omega"; "user_ext";
         "__sla_print_i64"; "missing"; "" ]);
  check "e2e63: body index first duplicate and positions pinned"
    (body_index_of_func ~body:body63 ~name:"alpha" = Some 0
     && body_index_of_func ~body:body63 ~name:"omega" = Some 9
     && body_index_of_func ~body:body63 ~name:"beta" = None
     && body_index_of_func ~body:[] ~name:"alpha" = None);
  check "e2e63: body index memo hit stable on repeat"
    (body_index_of_func ~body:body63 ~name:"omega" = Some 9
     && body_index_of_func ~body:body63 ~name:"alpha" = Some 0);
  let chain63_idx = ref 0 in
  let chain63_bench_ok = ref true in
  bench43 "compile_prev63_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain63_idx
    in
    incr chain63_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain63_bench_ok := false;
        String.length out
    | _ ->
        chain63_bench_ok := false;
        0);
  check "e2e63: 400-def successive chain x30 byte-equal off"
    !chain63_bench_ok;

  (* layer2b-64: count_struct_enum_fn single pass vs the
     old three count_word scans, over boundary/overlap
     corpus (ident-glued, punctuation-glued, at start/end,
     adjacent words, partial prefixes, empty). *)
  let count_word64_old s word =
    let n = String.length s and m = String.length word in
    let rec matches i j =
      j >= m || (s.[i + j] = word.[j] && matches i (j + 1))
    in
    let rec go i acc =
      if i + m > n then acc
      else if
        s.[i] = word.[0] && matches i 1
        && (i = 0 || not (is_ident_char s.[i - 1]))
        && (i + m = n || not (is_ident_char s.[i + m]))
      then go (i + m) (acc + 1)
      else go (i + 1) acc
    in
    go 0 0
  in
  let corpus64 =
    [ ""; "struct"; "enum"; "fn"; "struct enum fn";
      "fn fn fn"; "xstruct structx _struct struct_";
      "struct{enum}fn()"; "structenum fnfn enumstruct";
      "stru structt sstruct eenum ffn fnn";
      "fn struct enum fn struct enum";
      "// struct in comment\nfn real() { }";
      "\"enum\" 'fn' struct"; "a fn,b enum;c struct d";
      "struct\nstruct\tenum\rfn"; "9fn fn9 _fn fn_";
      "st struct en enum f fn s e f" ]
  in
  check "e2e64: single-pass counts match three old scans"
    (List.for_all
       (fun s ->
          count_struct_enum_fn s
          = ( count_word64_old s "struct",
              count_word64_old s "enum",
              count_word64_old s "fn" ))
       corpus64);
  check "e2e64: pinned counts"
    (count_struct_enum_fn "struct enum fn fn" = (1, 1, 2)
     && count_struct_enum_fn "xstruct fnx" = (0, 0, 0)
     && count_struct_enum_fn "" = (0, 0, 0));
  let chain64_idx = ref 0 in
  let chain64_bench_ok = ref true in
  bench43 "compile_prev64_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain64_idx
    in
    incr chain64_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain64_bench_ok := false;
        String.length out
    | _ ->
        chain64_bench_ok := false;
        0);
  check "e2e64: 400-def successive chain x30 byte-equal off"
    !chain64_bench_ok;

  (* layer2b-65: shape_changed single walk vs old shape-list
     + combine/mapi/filter_map, over synthetic def lists
     (empty, equal, hash changes at head/mid/tail/all, name
     and kind mismatch, length mismatch both ways). *)
  let mk65 name kind hash =
    { name; kind; hash; section = ""; offset = 0 }
  in
  let old65 prev cur =
    let shape defs = List.map (fun d -> (d.name, d.kind)) defs in
    if shape prev <> shape cur then None
    else
      Some
        (List.combine prev cur
         |> List.mapi (fun i (a, b) ->
                if a.hash = b.hash then None else Some (i, a, b))
         |> List.filter_map Fun.id)
  in
  let base65 =
    [ mk65 "a" Func "h1"; mk65 "b" Struct "h2";
      mk65 "c" Func "h3"; mk65 "d" Enum "h4" ]
  in
  let variants65 =
    [ []; base65;
      mk65 "a" Func "H1" :: List.tl base65;
      [ mk65 "a" Func "h1"; mk65 "b" Struct "H2";
        mk65 "c" Func "h3"; mk65 "d" Enum "H4" ];
      List.map (fun d -> { d with hash = d.hash ^ "x" }) base65;
      mk65 "z" Func "h1" :: List.tl base65;
      mk65 "a" Struct "h1" :: List.tl base65;
      List.tl base65; base65 @ [ mk65 "e" Func "h5" ] ]
  in
  check "e2e65: shape_changed matches old two-pass"
    (List.for_all
       (fun cur -> shape_changed base65 cur = old65 base65 cur)
       variants65
     && shape_changed [] [] = Some []
     && shape_changed [] base65 = None);
  check "e2e65: pinned changed indices"
    (match
       shape_changed base65
         [ mk65 "a" Func "h1"; mk65 "b" Struct "H2";
           mk65 "c" Func "h3"; mk65 "d" Enum "H4" ]
     with
     | Some [ (1, _, _); (3, _, _) ] -> true
     | _ -> false);
  let chain65_idx = ref 0 in
  let chain65_bench_ok = ref true in
  bench43 "compile_prev65_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain65_idx
    in
    incr chain65_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain65_bench_ok := false;
        String.length out
    | _ ->
        chain65_bench_ok := false;
        0);
  check "e2e65: 400-def successive chain x30 byte-equal off"
    !chain65_bench_ok;

  (* layer2b-66: signatures_match single walk vs old
     map/exists/filter_map/map-compare, over synthetic prev
     defs (preamble drop, import/test/impl prefix strips,
     struct/enum, None-signature kinds, malformed prefixes)
     and decl lists (match, name/kind mismatch, short/long). *)
  let mk66 name kind = { name; kind; hash = ""; section = ""; offset = 0 } in
  let sp66 = Sla_error.dummy_span in
  let decls66 =
    [ Sla_ast.Import ("p.sla", sp66);
      Sla_ast.Struct
        { Sla_ast.sname = "S"; stparams = []; sfields = [];
          sopaque = false; sunion = false; sspan = sp66 };
      Sla_ast.Enum
        { Sla_ast.ename = "E"; etparams = []; evariants = []; espan = sp66 };
      Sla_ast.Impl
        { Sla_ast.itype = "S"; itype_args = []; imethods = []; ispan = sp66 };
      Sla_ast.Test { Sla_ast.tname = "t1"; tbody = { Sla_ast.stmts = []; tail = None }; tspan = sp66 } ]
  in
  let prev66 =
    [ mk66 "" Preamble; mk66 "@import:p.sla" Import; mk66 "S" Struct;
      mk66 "E" Enum; mk66 "impl:S" Impl; mk66 "@test:t1" Test ]
  in
  let old66 prev decls =
    let signatures = List.map split_signature prev in
    (not (List.exists (fun x -> x = None) signatures))
    && List.map decl_signature decls
       = List.filter_map (function Some sig_ -> sig_ | None -> None)
           signatures
  in
  let prev_variants66 =
    [ []; prev66; List.tl prev66;
      mk66 "x" Other :: prev66;
      mk66 "alias" Type_alias :: prev66;
      mk66 "noprefix" Import :: prev66;
      mk66 "@import:" Import :: prev66;
      [ mk66 "" Preamble ]; [ mk66 "" Preamble; mk66 "" Preamble ];
      prev66 @ [ mk66 "Z" Struct ];
      [ mk66 "S" Struct; mk66 "E" Enum ] ]
  in
  let decl_variants66 =
    [ []; decls66; List.tl decls66;
      decls66 @ [ Sla_ast.Import ("q.sla", sp66) ];
      [ Sla_ast.Struct
          { Sla_ast.sname = "X"; stparams = []; sfields = [];
            sopaque = false; sunion = false; sspan = sp66 } ] ]
  in
  check "e2e66: signatures_match matches old three-list"
    (List.for_all
       (fun prev ->
         List.for_all
           (fun decls -> signatures_match prev decls = old66 prev decls)
           decl_variants66)
       prev_variants66);
  check "e2e66: pinned match and preamble-only"
    (signatures_match prev66 decls66
     && signatures_match [ mk66 "" Preamble ] []
     && not (signatures_match prev66 (List.tl decls66)));
  check "e2e66: decl_index_before matches old mapi/filter"
    (List.for_all
       (fun def_idx ->
         decl_index_before prev66 def_idx
         = (List.map split_signature prev66
            |> List.mapi (fun i x -> (i, x))
            |> List.filter (fun (i, x) -> i < def_idx && x <> Some None)
            |> List.length))
       [ 0; 1; 2; 5; 6; 99 ]);
  let chain66_idx = ref 0 in
  let chain66_bench_ok = ref true in
  bench43 "compile_prev66_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain66_idx
    in
    incr chain66_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain66_bench_ok := false;
        String.length out
    | _ ->
        chain66_bench_ok := false;
        0);
  check "e2e66: 400-def successive chain x30 byte-equal off"
    !chain66_bench_ok;

  (* layer2b-67: decl_stats_seed single fold vs old seven
     scans (exists generic, three count_decl, impl-method
     fold, seed filter_map/filter_map/concat_map), over
     parsed decl lists: empty, func-only, struct/enum with
     unit/tuple/struct variants in order, impl methods,
     generic func, generic impl method. *)
  let old67 decls =
    let generic =
      List.exists
        (function
          | Sla_ast.Func f -> f.Sla_ast.ftparams <> []
          | Sla_ast.Impl im ->
              List.exists
                (fun (m, _) -> m.Sla_ast.ftparams <> [])
                im.Sla_ast.imethods
          | _ -> false)
        decls
    in
    let count_decl pred =
      List.fold_left
        (fun acc d -> if pred d then acc + 1 else acc)
        0 decls
    in
    let fn_expected =
      count_decl (function Sla_ast.Func _ -> true | _ -> false)
      + List.fold_left
          (fun acc -> function
            | Sla_ast.Impl im ->
                acc + List.length im.Sla_ast.imethods
            | _ -> acc)
          0 decls
    in
    ( generic,
      count_decl (function Sla_ast.Struct _ -> true | _ -> false),
      count_decl (function Sla_ast.Enum _ -> true | _ -> false),
      fn_expected,
      ( List.filter_map
          (function
            | Sla_ast.Struct s -> Some s.Sla_ast.sname | _ -> None)
          decls,
        List.filter_map
          (function
            | Sla_ast.Enum e -> Some e.Sla_ast.ename | _ -> None)
          decls,
        [],
        List.concat_map
          (function
            | Sla_ast.Enum e ->
                List.map
                  (fun v ->
                     ( e.Sla_ast.ename,
                       v.Sla_ast.vname,
                       if v.Sla_ast.vtuple then `Tuple
                       else if v.Sla_ast.vfields <> [] then `Struct
                       else `Unit ))
                  e.Sla_ast.evariants
            | _ -> [])
          decls ) )
  in
  let decls67 src = (Sla_parser.parse_source src).Sla_ast.decls in
  let variants67 =
    [ [];
      decls67 "fn a() -> i32 { return 1; } fn b() -> i32 { return 2; }";
      decls67
        "struct P { x: i32 } enum E { U, T(i32), S { y: i32 } } \
         struct Q { z: i32 } enum F { V, W(P) } \
         fn a() -> i32 { return 1; }";
      decls67
        "struct P { x: i32 } impl P { fn m(self) -> i32 { return self.x; } \
         fn n(self) -> i32 { return 2; } } fn a() -> i32 { return 1; }";
      decls67 "fn id<T>(x: T) -> T { return x; } fn a() -> i32 { return 1; }";
      (* generic impl method: parser rejects, build by hand *)
      [ Sla_ast.Impl
          { Sla_ast.itype = "P"; itype_args = [];
            imethods =
              [ ( { Sla_ast.fname = "m"; ftparams = [ "T" ];
                    params = []; ret_ty = Sla_ast.Prim Sa_types.I32;
                    ret_borrow_origin = None;
                    body = { Sla_ast.stmts = []; tail = None };
                    fpub = false;
                    is_extern = false; is_proto = false; fno_mangle = false;
                    is_variadic = false; va_name = None;
                    fcaps = None; ffails = None; is_async = false;
                    fspan = Sla_error.dummy_span },
                  Sla_ast.Self_copy ) ];
            ispan = Sla_error.dummy_span } ];
      decls67 "@test \"t1\"() { } fn a() -> i32 { return 1; }" ]
  in
  check "e2e67: decl_stats_seed matches old seven scans"
    (List.for_all (fun d -> decl_stats_seed d = old67 d) variants67);
  check "e2e67: pinned counts and seed order"
    (let g, ns, ne, nfn, (ss, es, mid, vs) =
       decl_stats_seed (List.nth variants67 2)
     in
     (not g) && ns = 2 && ne = 2 && nfn = 1
     && ss = [ "P"; "Q" ] && es = [ "E"; "F" ] && mid = []
     && vs
        = [ ("E", "U", `Unit); ("E", "T", `Tuple);
            ("E", "S", `Struct); ("F", "V", `Unit);
            ("F", "W", `Tuple) ]);
  let chain67_idx = ref 0 in
  let chain67_bench_ok = ref true in
  bench43 "compile_prev67_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain67_idx
    in
    incr chain67_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain67_bench_ok := false;
        String.length out
    | _ ->
        chain67_bench_ok := false;
        0);
  check "e2e67: 400-def successive chain x30 byte-equal off"
    !chain67_bench_ok;


  (* layer2b-68: envtag + .defcache.lock (BEAR alignment).
     Switch/build change changes tag; lock-timeout switch is
     excluded from the tag; forged-tag pair refused whole and
     healed; foreign-held lock times out to whole with no
     cache read/write; nested lock re-enters; disabled path
     creates no lock file. *)
  check "e2e68env: switch or build change changes envtag"
    (envtag_of_pairs ~build:"b1" [ ("SLA_MOVE", Some "0") ]
     <> envtag_of_pairs ~build:"b1" [ ("SLA_MOVE", Some "1") ]
     && envtag_of_pairs ~build:"b1" [ ("SLA_MOVE", None) ]
        <> envtag_of_pairs ~build:"b2" [ ("SLA_MOVE", None) ]
     && envtag_of_pairs ~build:"b1" [ ("SLA_MOVE", None) ]
        = envtag_of_pairs ~build:"b1" [ ("SLA_MOVE", None) ]);
  check "e2e68env: lock timeout excluded, codegen switches in"
    (List.mem "SLA_DEFCACHE_LOCK_TIMEOUT_MS" envtag_excluded
     && not (List.mem "SLA_DEFCACHE_LOCK_TIMEOUT_MS" envtag_switches)
     && List.mem "SLA_MOVE" envtag_switches
     && List.mem "SLA_DC_HELPER" envtag_switches);
  check "e2e68env: lock timeout parsing default 5000"
    (lock_timeout_ms_of_value None = 5000
     && lock_timeout_ms_of_value (Some "250") = 250
     && lock_timeout_ms_of_value (Some "0") = 0
     && lock_timeout_ms_of_value (Some "junk") = 5000
     && lock_timeout_ms_of_value (Some "-5") = 5000);
  let env68_dir = cache_dir ^ "-env68" in
  save_prev_pair ~dir:env68_dir ~key:"/probe/env68.sla"
    ~source:mid2_v1 ~out:(Sla_frontend.compile_to_sa mid2_v1);
  let env68_path =
    prev_pair_path ~dir:env68_dir ~key:"/probe/env68.sla"
  in
  let env68_saved =
    let ic = open_in_bin env68_path in
    let d = really_input_string ic (in_channel_length ic) in
    close_in ic; d
  in
  let env68_nl = String.index env68_saved '\n' in
  write_file env68_path
    (Printf.sprintf "sla-defcache-prev %d %s %s%s"
       prev_format_version Sys.ocaml_version
       (String.make 32 '0')
       (String.sub env68_saved env68_nl
          (String.length env68_saved - env68_nl)));
  check "e2e68env: forged envtag pair refused"
    (match load_prev_pair ~dir:env68_dir ~key:"/probe/env68.sla" with
     | Error (Prev_envtag _) -> true
     | _ -> false);
  check "e2e68env: envtag mismatch whole fallback then healed"
    (match
       compile_cached_or_whole ~enabled:true ~dir:env68_dir
         ~key:"/probe/env68.sla" ~source:mid2_v1
         ~whole:(fun () -> Sla_frontend.compile_to_sa mid2_v1)
     with
     | out, Whole_fallback (Prev_envtag _) ->
         out = Sla_frontend.compile_to_sa mid2_v1
         && (match
               load_prev_pair ~dir:env68_dir
                 ~key:"/probe/env68.sla"
             with
             | Ok pair -> pair.prev_source = mid2_v1
             | Error _ -> false)
     | _ -> false);
  (* AG: envtag carries an explicit [sla_version=] field.
     A version change alone (same exe, same switches) changes
     the tag; a pair/manifest minted under an older version's
     exact tag is refused (no false hit on poisoned stale
     output), falls back to whole, and is re-minted under the
     current tag. *)
  check "ag-envtag: fingerprint carries sla_version= field"
    (contains (build_fingerprint ()) ("sla_version=" ^ sla_version)
     && envtag_sla () = envtag_sla_with_version sla_version);
  check "ag-envtag: version change alone changes envtag"
    (envtag_sla_with_version "0.0.0-ag-old" <> envtag_sla ()
     && envtag_sla_with_version "999.0.0-ag-future"
        <> envtag_sla ()
     && envtag_sla_with_version sla_version
        = envtag_sla_with_version sla_version);
  let ag_dir = cache_dir ^ "-ag-envtag" in
  save_prev_pair ~dir:ag_dir ~key:"/probe/ag.sla"
    ~source:mid2_v1 ~out:"STALE-OLD-VERSION-OUT";
  let ag_path = prev_pair_path ~dir:ag_dir ~key:"/probe/ag.sla" in
  let ag_saved =
    let ic = open_in_bin ag_path in
    let d = really_input_string ic (in_channel_length ic) in
    close_in ic; d
  in
  let ag_nl = String.index ag_saved '\n' in
  let ag_old_tag = envtag_sla_with_version "0.0.0-ag-old" in
  write_file ag_path
    (Printf.sprintf "sla-defcache-prev %d %s %s%s"
       prev_format_version Sys.ocaml_version ag_old_tag
       (String.sub ag_saved ag_nl
          (String.length ag_saved - ag_nl)));
  check "ag-envtag: old-version pair refused, not false-hit"
    (match load_prev_pair ~dir:ag_dir ~key:"/probe/ag.sla" with
     | Error (Prev_envtag tag) -> tag = ag_old_tag
     | _ -> false);
  check "ag-envtag: version mismatch whole fallback + remint"
    (match
       compile_cached_or_whole ~enabled:true ~dir:ag_dir
         ~key:"/probe/ag.sla" ~source:mid2_v1
         ~whole:(fun () -> Sla_frontend.compile_to_sa mid2_v1)
     with
     | out, Whole_fallback (Prev_envtag tag) ->
         tag = ag_old_tag
         && out = Sla_frontend.compile_to_sa mid2_v1
         && out <> "STALE-OLD-VERSION-OUT"
         && (match load_prev_pair ~dir:ag_dir ~key:"/probe/ag.sla" with
             | Ok pair ->
                 pair.prev_source = mid2_v1 && pair.prev_out = out
             | Error _ -> false)
     | _ -> false);
  check "ag-envtag: reminted pair no longer version-refused"
    (match
       compile_cached_or_whole ~enabled:true ~dir:ag_dir
         ~key:"/probe/ag.sla" ~source:mid2_v1
         ~whole:(fun () -> Sla_frontend.compile_to_sa mid2_v1)
     with
     | _out, Whole_fallback (Prev_envtag _) -> false
     | out, _ -> out = Sla_frontend.compile_to_sa mid2_v1);
  save_graph_manifest ~cache_dir:ag_dir ~key:"/probe/ag.sla"
    ~root:mid2_v1 ~deps:[] ~surface:Surface_unknown;
  let ag_gm_path =
    graph_manifest_path ~cache_dir:ag_dir ~key:"/probe/ag.sla"
  in
  let ag_gm_saved =
    let ic = open_in_bin ag_gm_path in
    let d = really_input_string ic (in_channel_length ic) in
    close_in ic; d
  in
  let ag_gm_nl = String.index ag_gm_saved '\n' in
  write_file ag_gm_path
    (Printf.sprintf "sla-defcache-graphprev 1 %s %s%s"
       Sys.ocaml_version ag_old_tag
       (String.sub ag_gm_saved ag_gm_nl
          (String.length ag_gm_saved - ag_gm_nl)));
  check "ag-envtag: old-version graph manifest refused"
    (load_graph_manifest ~cache_dir:ag_dir ~key:"/probe/ag.sla"
     = None);
  (* Epoch (bear 90994 / muse 91008): same [sla_version],
     only the cache epoch differing, must change the envtag;
     persisted headers carry the plaintext [sla=<v>+epoch<n>]
     stamp and a pair/manifest minted under an older epoch
     (exact old tag, old stamp, or stamp missing) is refused
     and re-minted, never false-hit. *)
  check "epoch: fingerprint+tag carry version+epoch"
    (contains (build_fingerprint ())
       ("sla_version=" ^ sla_version ^ " sla_epoch="
        ^ string_of_int sla_cache_epoch)
     && sla_cache_tag
        = sla_version ^ "+epoch"
          ^ string_of_int sla_cache_epoch
     && envtag_sla ()
        = envtag_sla_with_version_epoch sla_version
            sla_cache_epoch);
  check "epoch: epoch change alone changes envtag"
    (envtag_sla_with_version_epoch sla_version
       (sla_cache_epoch - 1)
     <> envtag_sla ()
     && envtag_sla_with_version_epoch sla_version
          (sla_cache_epoch + 998)
        <> envtag_sla ()
     && envtag_sla_with_version_epoch sla_version
          sla_cache_epoch
        = envtag_sla ());
  let ep_dir = cache_dir ^ "-epoch91008" in
  save_prev_pair ~dir:ep_dir ~key:"/probe/epoch.sla"
    ~source:mid2_v1 ~out:"STALE-OLD-EPOCH-OUT";
  let ep_path = prev_pair_path ~dir:ep_dir ~key:"/probe/epoch.sla" in
  let ep_saved =
    let ic = open_in_bin ep_path in
    let d = really_input_string ic (in_channel_length ic) in
    close_in ic; d
  in
  check "epoch: prev header carries plaintext stamp"
    (contains ep_saved (" sla=" ^ sla_cache_tag ^ "\n"));
  let ep_nl = String.index ep_saved '\n' in
  let ep_old_tag =
    envtag_sla_with_version_epoch sla_version
      (sla_cache_epoch - 1)
  in
  let ep_tail =
    String.sub ep_saved ep_nl
      (String.length ep_saved - ep_nl)
  in
  write_file ep_path
    (Printf.sprintf "sla-defcache-prev %d %s %s sla=%s%s"
       prev_format_version Sys.ocaml_version ep_old_tag
       (sla_cache_tag_of sla_version (sla_cache_epoch - 1))
       ep_tail);
  check "epoch: old-epoch pair refused, not false-hit"
    (match load_prev_pair ~dir:ep_dir ~key:"/probe/epoch.sla" with
     | Error (Prev_envtag _) -> true
     | _ -> false);
  check "epoch: mismatch whole fallback + remint stamped"
    (match
       compile_cached_or_whole ~enabled:true ~dir:ep_dir
         ~key:"/probe/epoch.sla" ~source:mid2_v1
         ~whole:(fun () -> Sla_frontend.compile_to_sa mid2_v1)
     with
     | out, Whole_fallback (Prev_envtag _) ->
         out = Sla_frontend.compile_to_sa mid2_v1
         && out <> "STALE-OLD-EPOCH-OUT"
         && (match load_prev_pair ~dir:ep_dir
                   ~key:"/probe/epoch.sla" with
             | Ok pair ->
                 pair.prev_source = mid2_v1
                 && pair.prev_out = out
             | Error _ -> false)
     | _ -> false);
  (* Stamp missing (pre-epoch header shape, current tag):
     refused too, so an interrupted upgrade cannot slip a
     stamp-less pair past the gate. *)
  save_prev_pair ~dir:ep_dir ~key:"/probe/epoch.sla"
    ~source:mid2_v1 ~out:"STALE-NO-STAMP-OUT";
  let ep_saved2 =
    let ic = open_in_bin ep_path in
    let d = really_input_string ic (in_channel_length ic) in
    close_in ic; d
  in
  let ep_nl2 = String.index ep_saved2 '\n' in
  write_file ep_path
    (Printf.sprintf "sla-defcache-prev %d %s %s%s"
       prev_format_version Sys.ocaml_version (envtag_sla ())
       (String.sub ep_saved2 ep_nl2
          (String.length ep_saved2 - ep_nl2)));
  check "epoch: stamp-less pair refused"
    (match load_prev_pair ~dir:ep_dir ~key:"/probe/epoch.sla" with
     | Error (Prev_envtag _) -> true
     | _ -> false);
  save_graph_manifest ~cache_dir:ep_dir ~key:"/probe/epoch.sla"
    ~root:mid2_v1 ~deps:[] ~surface:Surface_unknown;
  let ep_gm_path =
    graph_manifest_path ~cache_dir:ep_dir ~key:"/probe/epoch.sla"
  in
  let ep_gm_saved =
    let ic = open_in_bin ep_gm_path in
    let d = really_input_string ic (in_channel_length ic) in
    close_in ic; d
  in
  check "epoch: graph header carries plaintext stamp"
    (contains ep_gm_saved (" sla=" ^ sla_cache_tag ^ "\n"));
  let ep_gm_nl = String.index ep_gm_saved '\n' in
  write_file ep_gm_path
    (Printf.sprintf "sla-defcache-graphprev 1 %s %s sla=%s%s"
       Sys.ocaml_version ep_old_tag
       (sla_cache_tag_of sla_version (sla_cache_epoch - 1))
       (String.sub ep_gm_saved ep_gm_nl
          (String.length ep_gm_saved - ep_gm_nl)));
  check "epoch: old-epoch graph manifest refused"
    (load_graph_manifest ~cache_dir:ep_dir
       ~key:"/probe/epoch.sla"
     = None);
  check "e2e68lock: nested lock re-enters same dir"
    (with_defcache_lock ~dir:env68_dir ~timeout_ms:1000 (fun () ->
       with_defcache_lock ~dir:env68_dir ~timeout_ms:1000
         (fun () -> 42))
     = Ok (Ok 42));
  let lock68_dir = cache_dir ^ "-lock68" in
  ensure_dir_p lock68_dir;
  (match Unix.fork () with
   | 0 ->
       let fd =
         Unix.openfile
           (Filename.concat lock68_dir ".defcache.lock")
           [ Unix.O_CREAT; Unix.O_RDWR ] 0o644
       in
       Unix.lockf fd Unix.F_LOCK 0;
       Unix.sleepf 2.0;
       Unix._exit 0
   | pid ->
       Unix.sleepf 0.2;
       let t0 = Unix.gettimeofday () in
       let timed_out =
         with_defcache_lock ~dir:lock68_dir ~timeout_ms:200
           (fun () -> 1)
         = Error Lock_timeout
       in
       let elapsed = Unix.gettimeofday () -. t0 in
       Unix.putenv "SLA_DEFCACHE_LOCK_TIMEOUT_MS" "200";
       let lock68_whole =
         compile_cached_or_whole ~enabled:true ~dir:lock68_dir
           ~key:"/probe/lock68.sla" ~source:mid2_v1
           ~whole:(fun () -> Sla_frontend.compile_to_sa mid2_v1)
       in
       Unix.putenv "SLA_DEFCACHE_LOCK_TIMEOUT_MS" "5000";
       ignore (Unix.waitpid [] pid);
       check "e2e68lock: foreign lock times out, whole, no write"
         (timed_out && elapsed < 1.5
          && lock68_whole
             = ( Sla_frontend.compile_to_sa mid2_v1,
                 Whole_fallback Lock_timeout )
          && not
               (Sys.file_exists
                  (prev_pair_path ~dir:lock68_dir
                     ~key:"/probe/lock68.sla"))));
  let lock68_off_dir = cache_dir ^ "-lock68off" in
  check "e2e68lock: disabled creates no lock file"
    (compile_cached_or_whole ~enabled:false ~dir:lock68_off_dir
       ~key:"/probe/off.sla" ~source:mid2_v1
       ~whole:(fun () -> "whole68")
     = ("whole68", Whole_disabled)
     && not (Sys.file_exists lock68_off_dir));

  (* flock mutual-exclusion negatives + mint distribution
     (xiaomao-side defcache debt): nesting a different dir
     must not drop the outer lock, spelling variants are
     one lock, the import path under a foreign-held lock
     runs whole and writes nothing, and N concurrent cold
     compiles mint exactly once (rest hit), all outputs
     byte-equal whole. *)
  let locknest_a = cache_dir ^ "-locknest-a" in
  let locknest_b = cache_dir ^ "-locknest-b" in
  let foreign_can_lock dir =
    match Unix.fork () with
    | 0 ->
        let fd =
          Unix.openfile
            (Filename.concat dir ".defcache.lock")
            [ Unix.O_CREAT; Unix.O_RDWR ] 0o644
        in
        let got =
          try
            Unix.lockf fd Unix.F_TLOCK 0;
            true
          with Unix.Unix_error _ -> false
        in
        Unix._exit (if got then 0 else 1)
    | pid -> (
        match Unix.waitpid [] pid with
        | _, Unix.WEXITED 0 -> true
        | _ -> false)
  in
  check "flockneg: nested other dir keeps outer exclusion"
    (with_defcache_lock ~dir:locknest_a ~timeout_ms:1000
       (fun () ->
         let inner =
           with_defcache_lock ~dir:locknest_b ~timeout_ms:1000
             (fun () -> 7)
         in
         let respelled =
           with_defcache_lock ~dir:(locknest_a ^ "/.")
             ~timeout_ms:1000 (fun () -> 8)
         in
         inner = Ok 7 && respelled = Ok 8
         && not (foreign_can_lock locknest_a)
         && foreign_can_lock locknest_b)
     = Ok true
     && foreign_can_lock locknest_a);
  let lockimp_dir = cache_dir ^ "-lockimp" in
  ensure_dir_p lockimp_dir;
  (match Unix.fork () with
   | 0 ->
       let fd =
         Unix.openfile
           (Filename.concat lockimp_dir ".defcache.lock")
           [ Unix.O_CREAT; Unix.O_RDWR ] 0o644
       in
       Unix.lockf fd Unix.F_LOCK 0;
       Unix.sleepf 2.0;
       Unix._exit 0
   | pid ->
       Unix.sleepf 0.2;
       Unix.putenv "SLA_DEFCACHE_LOCK_TIMEOUT_MS" "200";
       let wc = ref 0 in
       let out, oc = run_import ~cache_dir:lockimp_dir wc in
       Unix.putenv "SLA_DEFCACHE_LOCK_TIMEOUT_MS" "5000";
       ignore (Unix.waitpid [] pid);
       check "flockneg: import foreign lock whole, no mint"
         (out = "SA" && !wc = 1 && oc = Import_store_unavailable
          && Sys.readdir lockimp_dir = [| ".defcache.lock" |]));
  let mint_dir = cache_dir ^ "-mintdist" in
  let mint_n = 6 in
  let mint_pids =
    List.init mint_n (fun i ->
        match Unix.fork () with
        | 0 ->
            let out, oc =
              compile_cached_or_whole ~enabled:true ~dir:mint_dir
                ~key:"/probe/mintdist.sla" ~source:mid2_v1
                ~whole:(fun () ->
                  Sla_frontend.compile_to_sa mid2_v1)
            in
            let oc_file =
              Filename.concat mint_dir
                (Printf.sprintf "outcome-%d" i)
            in
            let oc_ch = open_out_bin oc_file in
            output_string oc_ch
              (compile_outcome_name oc ^ "\n" ^ out);
            close_out oc_ch;
            Unix._exit 0
        | pid -> pid)
  in
  List.iter (fun pid -> ignore (Unix.waitpid [] pid)) mint_pids;
  let mint_outcomes =
    List.init mint_n (fun i ->
        let ic =
          open_in_bin
            (Filename.concat mint_dir
               (Printf.sprintf "outcome-%d" i))
        in
        let d = really_input_string ic (in_channel_length ic) in
        close_in ic;
        d)
  in
  let mint_whole = Sla_frontend.compile_to_sa mid2_v1 in
  let count_prefix p =
    List.length
      (List.filter
         (fun d ->
           String.length d >= String.length p
           && String.sub d 0 (String.length p) = p)
         mint_outcomes)
  in
  check "mintdist: concurrent cold compiles mint exactly once"
    (count_prefix "whole_fallback" = 1
     && count_prefix "cached_no_change" = mint_n - 1
     && List.for_all
          (fun d ->
            let nl = String.index d '\n' in
            String.sub d (nl + 1) (String.length d - nl - 1)
            = mint_whole)
          mint_outcomes
     && (match
           load_prev_pair ~dir:mint_dir
             ~key:"/probe/mintdist.sla"
         with
         | Ok pair ->
             pair.prev_source = mid2_v1
             && pair.prev_out = mint_whole
         | Error _ -> false));

  (* layer2b-69 profile: split/hash/count text scans on
     400-def source, printed never asserted. *)
  let src69 =
    let b = Buffer.create 16384 in
    for i = 0 to 399 do
      Printf.bprintf b "fn f%d() -> i32 { return %d; }\n" i i
    done;
    Buffer.add_string b "fn main() -> i32 { return f0(); }\n";
    Buffer.contents b
  in
  bench43 "profile69_split_uncached" (fun () ->
    List.length (split_definitions_uncached src69));
  bench43 "profile69_split_memo_hit" (fun () ->
    List.length (split_definitions src69));
  bench43 "profile69_hash_sections" (fun () ->
    List.fold_left (fun a (d : def) -> a + String.length (Sla_def_cache.hash_of d.section)) 0
      (split_definitions src69));
  bench43 "profile69_count_struct_enum_fn" (fun () ->
    let a,b,c = count_struct_enum_fn src69 in a+b+c);
  check "e2e69profile: counts sane"
    (count_struct_enum_fn src69 = (0,0,401));


  let tricky69 =
    "pub async fn a() -> i32 { let s = \"fn fake() { }\"; return 1; }\n"
    ^ "// fn commented() { }\n"
    ^ "struct S { x: i32 } enum E { A }\n"
    ^ "extern fn ext() -> i32;\n"
    ^ "impl S { fn m(self) -> i32 { return self.x; } }\n"
    ^ "fn b() -> i32 { let t = `x ${a()} fn nope`; return a(); }\n"
  in
  let defs69 = split_definitions_uncached tricky69 in
  check "e2e69: split names/kinds unchanged on tricky source"
    (List.map (fun (d : def) -> (d.name, d.kind)) defs69
     = [ ("a", Func); ("S", Struct); ("E", Enum);
         ("ext", Extern); ("impl:S", Impl); ("b", Func) ]
     && reassemble defs69 = tricky69
     && List.for_all
          (fun (d : def) ->
             d.hash = Sla_def_cache.hash_of d.section)
          defs69);
  let chain69_idx = ref 0 in
  let chain69_ok = ref true in
  bench43 "compile_prev69_chain400def" (fun () ->
    let prev, prev_out, cur, cur_off =
      List.nth chain53_pairs !chain69_idx
    in
    incr chain69_idx;
    match
      compile_prev_or_whole ~enabled:true ~prev_source:prev
        ~prev_out ~source:cur ~whole:(fun () -> cur_off)
    with
    | out, Spliced ->
        if out <> cur_off then chain69_ok := false;
        String.length out
    | _ -> chain69_ok := false; 0);
  check "e2e69: 400-def successive chain x30 byte-equal off"
    !chain69_ok;


  (* layer 2b step 71: eviction caps/LRU/keep, per-root
     whole-SA retention, modelled .sai content fingerprint
     via SA_STD_PATH (external edit re-mints), hit touch. *)
  check "evict71: default limits 1024MiB/10000"
    (evict_limits_of_values ~max_mb:None ~max_entries:None
     = (1024 * 1024 * 1024, 10000));
  check "evict71: 0 unlimited, junk/negative fall back"
    (evict_limits_of_values ~max_mb:(Some "0")
       ~max_entries:(Some "junk")
     = (0, 10000)
     && evict_limits_of_values ~max_mb:(Some "-3")
          ~max_entries:(Some "7")
        = (1024 * 1024 * 1024, 7));
  check "evict71: whole-SA keep default 2, 0 unlimited"
    (whole_sa_keep_of_value None = 2
     && whole_sa_keep_of_value (Some "0") = 0
     && whole_sa_keep_of_value (Some "5") = 5);
  let dir71 =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "sla-defcache71-%d" (Unix.getpid ()))
  in
  let wf71 path data =
    let oc = open_out_bin path in
    output_string oc data; close_out oc
  in
  let age71 path t = Unix.utimes path t t in
  (try Unix.mkdir dir71 0o755 with _ -> ());
  let p71 n = Filename.concat dir71 n in
  wf71 (p71 "sla_defcache.duck") "duck";
  wf71 (p71 ".defcache.lock") "";
  List.iter
    (fun (n, t) ->
       wf71 (p71 n) (String.make 100 'x'); age71 (p71 n) t)
    [ ("a.prev", 1000.); ("b.prev", 2000.);
      ("c.prev", 3000.); ("d.prev", 4000.) ];
  check "evict71: entries cap evicts coldest, duck/lock kept"
    (evict_cache_dir ~dir:dir71 ~max_bytes:0 ~max_entries:2
       ~keep:None
     = (2, 200)
     && not (Sys.file_exists (p71 "a.prev"))
     && not (Sys.file_exists (p71 "b.prev"))
     && Sys.file_exists (p71 "c.prev")
     && Sys.file_exists (p71 "d.prev")
     && Sys.file_exists (p71 "sla_defcache.duck")
     && Sys.file_exists (p71 ".defcache.lock"));
  check "evict71: under cap is a no-op"
    (evict_cache_dir ~dir:dir71 ~max_bytes:0 ~max_entries:2
       ~keep:None
     = (0, 0));
  wf71 (p71 "e.prev.tmp.42") (String.make 100 'y');
  age71 (p71 "e.prev.tmp.42") 9000.;
  check "evict71: stale tmp evicted before colder entry"
    (evict_cache_dir ~dir:dir71 ~max_bytes:0 ~max_entries:2
       ~keep:None
     = (1, 100)
     && not (Sys.file_exists (p71 "e.prev.tmp.42"))
     && Sys.file_exists (p71 "c.prev"));
  check "evict71: bytes cap never evicts keep"
    (evict_cache_dir ~dir:dir71 ~max_bytes:50 ~max_entries:0
       ~keep:(Some (p71 "c.prev"))
     = (1, 100)
     && Sys.file_exists (p71 "c.prev")
     && not (Sys.file_exists (p71 "d.prev")));
  Unix.putenv "SLA_DEFCACHE_MAX_MB" "0";
  Unix.putenv "SLA_DEFCACHE_MAX_ENTRIES" "1";
  Unix.putenv "SLA_DEFCACHE_EVICT_INTERVAL_S" "0";
  wf71 (p71 "f.prev") "zz"; age71 (p71 "f.prev") 5000.;
  maybe_evict_cache ~dir:dir71 ~keep:(Some (p71 "f.prev"));
  check "evict71: env-gated maybe_evict enforces cap"
    (Sys.file_exists (p71 "f.prev")
     && not (Sys.file_exists (p71 "c.prev")));
  Unix.putenv "SLA_DEFCACHE_MAX_ENTRIES" "0";
  Unix.putenv "SLA_DEFCACHE_EVICT_INTERVAL_S" "60";
  (* per-root retention, unit level *)
  let wdir71 = Filename.concat dir71 "whole_sa" in
  (try Unix.mkdir wdir71 0o755 with _ -> ());
  List.iter
    (fun (n, t) ->
       wf71 (Filename.concat wdir71 n) "SA";
       age71 (Filename.concat wdir71 n) t)
    [ ("aaaa_1.sa", 1000.); ("aaaa_2.sa", 2000.);
      ("aaaa_3.sa", 3000.); ("bbbb_1.sa", 500.) ];
  check "evict71: prune keeps newest N of root, other root safe"
    (prune_whole_sa_versions ~cache_dir:dir71
       ~keep_path:(Filename.concat wdir71 "aaaa_3.sa")
       ~keep_n:2
     = 1
     && not (Sys.file_exists (Filename.concat wdir71 "aaaa_1.sa"))
     && Sys.file_exists (Filename.concat wdir71 "aaaa_2.sa")
     && Sys.file_exists (Filename.concat wdir71 "bbbb_1.sa"));
  (* .sai surface via SA_STD_PATH: mint, hit, external edit
     re-mints, per-root versions bounded, hit touches *)
  let src71 = Filename.concat dir71 "src" in
  let std71 = Filename.concat dir71 "std" in
  let std_sa71 = Filename.concat std71 "sa_std" in
  List.iter
    (fun d -> try Unix.mkdir d 0o755 with _ -> ())
    [ src71; std71; std_sa71 ];
  wf71 (Filename.concat std_sa71 "x.sai") "extern fn x() -> i32;";
  wf71 (Filename.concat src71 "a.sla")
    "@import \"sa_std/x.sai\"; fn a() -> i32 { return x(); }";
  let root71 =
    "@import \"a.sla\"; fn m() -> i32 { return a(); }"
  in
  let cache71 = Filename.concat dir71 "cache" in
  let prev_std71 = Sys.getenv_opt "SA_STD_PATH" in
  Unix.putenv "SA_STD_PATH" std71;
  Unix.putenv "SLA_DEFCACHE_WHOLE_SA_KEEP" "2";
  let run71 wc =
    compile_import_or_whole ~expand_prog:None ~enabled:true ~cache_dir:cache71
      ~source_dir:src71
      ~key:(Filename.concat src71 "root.sla") ~root:root71
      ~compile_textual:(fun _ -> "XX")
      ~whole:(fun () -> incr wc; "SA71")
  in
  check "sai71: nested+.sai graph mints whole-SA"
    (let wc = ref 0 in
     let out, oc = run71 wc in
     out = "SA71" && !wc = 1
     && oc = Import_whole_sa_minted true);
  check "sai71: warm hit skips whole"
    (let wc = ref 0 in
     let out, oc = run71 wc in
     out = "SA71" && !wc = 0 && oc = Import_whole_sa_hit);
  wf71 (Filename.concat std_sa71 "x.sai")
    "extern fn x() -> i32; extern fn y() -> i32;";
  check "sai71: external .sai edit re-mints"
    (let wc = ref 0 in
     let out, oc = run71 wc in
     out = "SA71" && !wc = 1
     && oc = Import_whole_sa_minted true);
  wf71 (Filename.concat std_sa71 "x.sai")
    "extern fn x() -> i64;";
  check "sai71: second .sai edit re-mints, versions bounded"
    (let wc = ref 0 in
     let _, oc = run71 wc in
     let wdir = Filename.concat cache71 "whole_sa" in
     let sas =
       Sys.readdir wdir |> Array.to_list
       |> List.filter (fun n -> Filename.check_suffix n ".sa")
     in
     !wc = 1 && oc = Import_whole_sa_minted true
     && List.length sas = 2);
  check "sai71: hit touches mtime (LRU recency)"
    (let wdir = Filename.concat cache71 "whole_sa" in
     let sas =
       Sys.readdir wdir |> Array.to_list
       |> List.filter (fun n -> Filename.check_suffix n ".sa")
       |> List.map (Filename.concat wdir)
     in
     List.iter (fun p -> age71 p 1000.) sas;
     let wc = ref 0 in
     let _, oc = run71 wc in
     oc = Import_whole_sa_hit
     && List.exists
          (fun p -> (Unix.stat p).Unix.st_mtime > 1000.)
          sas);
  Unix.putenv "SA_STD_PATH"
    (Option.value prev_std71 ~default:"");
  Unix.putenv "SLA_DEFCACHE_WHOLE_SA_KEEP" "0";

  (* layer 2b step 72: Duck/textual eviction (same caps/LRU
     as step 71): stamp on save, throttled touch on hit,
     coldest-first entries/bytes caps, keep protection,
     legacy unstamped coldest, non-textual meta untouched,
     orphan companion cleanup, env-gated maybe_evict,
     persistence across close/reopen. *)
  let dir72 =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "sla-defcache72-%d" (Unix.getpid ()))
  in
  (try Unix.mkdir dir72 0o755 with _ -> ());
  Unix.putenv "SLA_DEFCACHE_EVICT_INTERVAL_S" "60";
  let module ES72 = Textual_entry_store (Duck_store) in
  let entry72 src =
    { entry_fingerprint = "fp72"; entry_source = src }
  in
  let st72 = Duck_store.open_store dir72 in
  ES72.save_keyed st72 "rootA" (entry72 "srcA");
  ES72.save_keyed st72 "rootB" (entry72 "srcB");
  ES72.save_keyed st72 "rootC" (entry72 "srcC");
  Duck_store.set_meta st72 [ ("envtag", "keepme") ];
  check "duck72: save stamps lru companion"
    (Duck_store.get_meta st72
       (ES72.lru_key_of (ES72.meta_key_for "rootA"))
     <> None);
  let age72 root ts =
    Duck_store.set_meta st72
      [ (ES72.lru_key_of (ES72.meta_key_for root), ts) ]
  in
  age72 "rootA" "1000.000";
  age72 "rootB" "2000.000";
  age72 "rootC" "3000.000";
  check "duck72: entries cap evicts coldest, meta kept"
    (let evicted, freed =
       ES72.evict st72 ~max_bytes:0 ~max_entries:2 ~keep:None
     in
     evicted = 1 && freed > 0
     && ES72.load_keyed st72 "rootA" = None
     && Duck_store.get_meta st72
          (ES72.lru_key_of (ES72.meta_key_for "rootA"))
        = None
     && Duck_store.get_meta st72 "envtag" = Some "keepme");
  check "duck72: under cap is a no-op"
    (ES72.evict st72 ~max_bytes:0 ~max_entries:2 ~keep:None
     = (0, 0));
  check "duck72: keep survives, next coldest evicted"
    (let evicted, _ =
       ES72.evict st72 ~max_bytes:0 ~max_entries:1
         ~keep:(Some (ES72.meta_key_for "rootB"))
     in
     evicted = 1
     && Duck_store.get_meta st72 (ES72.meta_key_for "rootB")
        <> None
     && Duck_store.get_meta st72 (ES72.meta_key_for "rootC")
        = None);
  (* legacy entry without companion = coldest *)
  Duck_store.set_meta st72
    [ (ES72.meta_key_for "rootLegacy",
       textual_entry_encode (entry72 "srcL")) ];
  check "duck72: legacy unstamped evicted before stamped"
    (let evicted, _ =
       ES72.evict st72 ~max_bytes:0 ~max_entries:1 ~keep:None
     in
     evicted = 1
     && Duck_store.get_meta st72
          (ES72.meta_key_for "rootLegacy")
        = None
     && Duck_store.get_meta st72 (ES72.meta_key_for "rootB")
        <> None);
  (* hit touch: stale stamp refreshed, fresh stamp left *)
  age72 "rootB" "1000.000";
  check "duck72: hit refreshes stale stamp"
    (ES72.load_keyed st72 "rootB" <> None
     && (match
           Duck_store.get_meta st72
             (ES72.lru_key_of (ES72.meta_key_for "rootB"))
         with
         | Some txt ->
             (match float_of_string_opt txt with
              | Some ts -> ts > 1000.
              | None -> false)
         | None -> false));
  let fresh72 =
    Printf.sprintf "%.3f" (Unix.gettimeofday () -. 10.)
  in
  age72 "rootB" fresh72;
  check "duck72: hit inside interval does not rewrite stamp"
    (ES72.load_keyed st72 "rootB" <> None
     && Duck_store.get_meta st72
          (ES72.lru_key_of (ES72.meta_key_for "rootB"))
        = Some fresh72);
  (* bytes cap + orphan companion cleanup *)
  ES72.save_keyed st72 "rootD"
    (entry72 (String.make 500 'd'));
  age72 "rootD" "4000.000";
  Duck_store.set_meta st72
    [ (ES72.meta_key_for "rootGone" ^ "#lru", "500.000") ];
  check "duck72: bytes cap evicts coldest, orphan cleaned"
    (let evicted, _ =
       ES72.evict st72 ~max_bytes:400 ~max_entries:0
         ~keep:(Some (ES72.meta_key_for "rootD"))
     in
     evicted = 1
     && Duck_store.get_meta st72 (ES72.meta_key_for "rootB")
        = None
     && Duck_store.get_meta st72
          (ES72.meta_key_for "rootGone" ^ "#lru")
        = None
     && Duck_store.get_meta st72 (ES72.meta_key_for "rootD")
        <> None);
  (* env-gated maybe_evict + persistence *)
  Unix.putenv "SLA_DEFCACHE_MAX_MB" "0";
  Unix.putenv "SLA_DEFCACHE_MAX_ENTRIES" "1";
  Unix.putenv "SLA_DEFCACHE_EVICT_INTERVAL_S" "0";
  ES72.save_keyed st72 "rootE" (entry72 "srcE");
  age72 "rootE" "5000.000";
  ES72.maybe_evict st72 ~dir:dir72
    ~keep:(Some (ES72.meta_key_for "rootE"));
  check "duck72: env-gated maybe_evict enforces cap"
    (Duck_store.get_meta st72 (ES72.meta_key_for "rootD")
     = None
     && Duck_store.get_meta st72 (ES72.meta_key_for "rootE")
        <> None);
  Duck_store.close st72;
  let st72b = Duck_store.open_store dir72 in
  check "duck72: eviction persists across reopen"
    (ES72.load_keyed st72b "rootD" = None
     && ES72.load_keyed st72b "rootE" <> None
     && Duck_store.get_meta st72b "envtag" = Some "keepme");
  Duck_store.close st72b;
  Unix.putenv "SLA_DEFCACHE_MAX_MB" "1024";
  Unix.putenv "SLA_DEFCACHE_MAX_ENTRIES" "10000";
  Unix.putenv "SLA_DEFCACHE_EVICT_INTERVAL_S" "60";

  (* layer 2b step 73a: unified cross-layer budget.  Each
     layer alone fits the entries cap (4 files, 2 textual,
     cap 3 for files alone would evict 1 -- combined 6
     evicts the 3 globally coldest across layers,
     including a .graphprev manifest); keep protections;
     under combined cap no-op; env-gated unified sweep. *)
  let dir73 =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "sla-defcache73-%d" (Unix.getpid ()))
  in
  (try Unix.mkdir dir73 0o755 with _ -> ());
  let wf73 path data =
    let oc = open_out_bin path in
    output_string oc data; close_out oc
  in
  let age73 path t = Unix.utimes path t t in
  let p73 n = Filename.concat dir73 n in
  (try Unix.mkdir (p73 "whole_sa") 0o755 with _ -> ());
  List.iter
    (fun (n, t) ->
       wf73 (p73 n) (String.make 100 'x'); age73 (p73 n) t)
    [ ("x.graphprev", 500.); ("a.prev", 1000.);
      ("whole_sa/c.sa", 2000.); ("b.prev", 3000.) ];
  let module ES73 = Textual_entry_store (Duck_store) in
  let st73 = Duck_store.open_store dir73 in
  let entry73 src =
    { entry_fingerprint = "fp73"; entry_source = src }
  in
  ES73.save_keyed st73 "rootA" (entry73 "srcA");
  ES73.save_keyed st73 "rootB" (entry73 "srcB");
  Duck_store.set_meta st73
    [ (ES73.lru_key_of (ES73.meta_key_for "rootA"), "1500.000");
      (ES73.lru_key_of (ES73.meta_key_for "rootB"), "2500.000") ];
  check "unified73: combined cap evicts globally coldest"
    (let evicted, _ =
       ES73.evict_unified st73 ~dir:dir73 ~max_bytes:0
         ~max_entries:3 ~keep_files:[] ~keep_key:None
     in
     evicted = 3
     && not (Sys.file_exists (p73 "x.graphprev"))
     && not (Sys.file_exists (p73 "a.prev"))
     && ES73.load_keyed st73 "rootA" = None
     && Sys.file_exists (p73 "whole_sa/c.sa")
     && Sys.file_exists (p73 "b.prev")
     && Duck_store.get_meta st73 (ES73.meta_key_for "rootB")
        <> None);
  check "unified73: under combined cap is a no-op"
    (ES73.evict_unified st73 ~dir:dir73 ~max_bytes:0
       ~max_entries:3 ~keep_files:[] ~keep_key:None
     = (0, 0));
  check "unified73: keep file+key survive, next coldest goes"
    (let evicted, _ =
       ES73.evict_unified st73 ~dir:dir73 ~max_bytes:0
         ~max_entries:2
         ~keep_files:[ p73 "whole_sa/c.sa" ]
         ~keep_key:(Some (ES73.meta_key_for "rootB"))
     in
     evicted = 1
     && Sys.file_exists (p73 "whole_sa/c.sa")
     && not (Sys.file_exists (p73 "b.prev"))
     && Duck_store.get_meta st73 (ES73.meta_key_for "rootB")
        <> None);
  Unix.putenv "SLA_DEFCACHE_MAX_MB" "0";
  Unix.putenv "SLA_DEFCACHE_MAX_ENTRIES" "1";
  Unix.putenv "SLA_DEFCACHE_EVICT_INTERVAL_S" "0";
  ES73.maybe_evict_unified st73 ~dir:dir73
    ~marker_name:".defcache.evict-duck" ~keep_files:[]
    ~keep_key:(Some (ES73.meta_key_for "rootB"));
  check "unified73: env-gated unified sweep enforces cap"
    (not (Sys.file_exists (p73 "whole_sa/c.sa"))
     && Duck_store.get_meta st73 (ES73.meta_key_for "rootB")
        <> None);
  Duck_store.close st73;
  Unix.putenv "SLA_DEFCACHE_MAX_MB" "1024";
  Unix.putenv "SLA_DEFCACHE_MAX_ENTRIES" "10000";
  Unix.putenv "SLA_DEFCACHE_EVICT_INTERVAL_S" "60";

  (* layer 2b step 73b: dep-edit splice on an
     audit-refused (nested import) graph.  Body-only
     single-fn dep edit splices byte-equal without whole;
     allocation-changing / const / two-def / two-file
     edits and a corrupt manifest re-mint whole. *)
  let src73 = Filename.concat dir73 "src" in
  (try Unix.mkdir src73 0o755 with _ -> ());
  let b73_v1 =
    "const K73: i32 = 7; \
     fn b() -> i32 { let x = 2; return x + K73; } \
     fn b2() -> i32 { return 10; }"
  in
  wf73 (Filename.concat src73 "b.sla") b73_v1;
  wf73 (Filename.concat src73 "a.sla")
    "@import \"b.sla\"; fn a() -> i32 { return b() + b2(); }";
  let root73 =
    "@import \"a.sla\"; fn m() -> i32 { return a(); }"
  in
  let cache73 = Filename.concat dir73 "cache" in
  let key73 = Filename.concat src73 "root.sla" in
  let expected73 () =
    Sla_lower.lower_program
      (Sla_import.expand_source ~dir:src73 root73)
  in
  let run73 wc =
    compile_import_or_whole
      ~expand_prog:
        (Some
           (fun () ->
             Sla_import.expand_source ~dir:src73 root73))
      ~enabled:true ~cache_dir:cache73 ~source_dir:src73
      ~key:key73 ~root:root73
      ~compile_textual:(fun t ->
        Sla_lower.lower_program (Sla_parser.parse_source t))
      ~whole:(fun () -> incr wc; expected73 ())
  in
  check "depsplice73: nested graph mints + manifest"
    (let wc = ref 0 in
     let out, oc = run73 wc in
     out = expected73 () && !wc = 1
     && oc = Import_whole_sa_minted true
     && load_graph_manifest ~cache_dir:cache73 ~key:key73
        <> None);
  check "depsplice74: mint manifest surface unknown (lazy)"
    (match load_graph_manifest ~cache_dir:cache73 ~key:key73 with
     | Some gm -> gm.gm_surface = Surface_unknown
     | None -> false);
  check "depsplice73: warm hit skips whole"
    (let wc = ref 0 in
     let out, oc = run73 wc in
     out = expected73 () && !wc = 0
     && oc = Import_whole_sa_hit);
  wf73 (Filename.concat src73 "b.sla")
    (replace_once b73_v1 "let x = 2" "let x = 5");
  check "depsplice73: body-only dep edit splices, byte-equal"
    (let wc = ref 0 in
     let out, oc = run73 wc in
     out = expected73 () && !wc = 0
     && oc = Import_whole_sa_spliced true);
  check "depsplice74: splice stores graph surface"
    (match load_graph_manifest ~cache_dir:cache73 ~key:key73 with
     | Some gm -> (
         match gm.gm_surface with Surface _ -> true | _ -> false)
     | None -> false);
  check "depsplice73: spliced version warm-hits"
    (let wc = ref 0 in
     let out, oc = run73 wc in
     out = expected73 () && !wc = 0
     && oc = Import_whole_sa_hit);
  wf73 (Filename.concat src73 "b.sla")
    "const K73: i32 = 7; \
     fn b() -> i32 { let x = 5; let y = 9; return x + K73; } \
     fn b2() -> i32 { return 10; }";
  check "depsplice73: allocation-changing edit re-mints whole"
    (let wc = ref 0 in
     let out, oc = run73 wc in
     out = expected73 () && !wc = 1
     && oc = Import_whole_sa_minted true);
  wf73 (Filename.concat src73 "b.sla")
    "const K73: i32 = 8; \
     fn b() -> i32 { let x = 5; let y = 9; return x + K73; } \
     fn b2() -> i32 { return 10; }";
  check "depsplice73: const edit re-mints whole"
    (let wc = ref 0 in
     let out, oc = run73 wc in
     out = expected73 () && !wc = 1
     && oc = Import_whole_sa_minted true);
  wf73 (Filename.concat src73 "b.sla")
    "const K73: i32 = 8; \
     fn b() -> i32 { let x = 6; let y = 9; return x + K73; } \
     fn b2() -> i32 { return 11; }";
  check "depsplice73: two-def edit re-mints whole"
    (let wc = ref 0 in
     let out, oc = run73 wc in
     out = expected73 () && !wc = 1
     && oc = Import_whole_sa_minted true);
  wf73 (Filename.concat src73 "b.sla")
    "const K73: i32 = 8; \
     fn b() -> i32 { let x = 7; let y = 9; return x + K73; } \
     fn b2() -> i32 { return 11; }";
  wf73 (graph_manifest_path ~cache_dir:cache73 ~key:key73)
    "corrupt";
  check "depsplice73: corrupt manifest re-mints whole"
    (let wc = ref 0 in
     let out, oc = run73 wc in
     out = expected73 () && !wc = 1
     && oc = Import_whole_sa_minted true
     && load_graph_manifest ~cache_dir:cache73 ~key:key73
        <> None);
  (* step 73 regression: a string-literal content edit
     keeps every counter total and the SLA_STR set, but
     the previous tail's const content is stale; the
     allocation proof now compares skeleton const tables
     and refuses instead of mis-splicing *)
  check "const73: literal content edit does not mis-splice"
    (let prev =
       "fn f() -> string { return \"aaa\"; } \
        fn g() -> string { return f(); }"
     in
     let cur =
       "fn f() -> string { return \"bbb\"; } \
        fn g() -> string { return f(); }"
     in
     let prev_out =
       Sla_lower.lower_program (Sla_parser.parse_source prev)
     in
     let cur_out =
       Sla_lower.lower_program (Sla_parser.parse_source cur)
     in
     let out, oc =
       compile_prev_or_whole ~enabled:true ~prev_source:prev
         ~prev_out ~source:cur ~whole:(fun () -> cur_out)
     in
     out = cur_out
     && (match oc with Whole_fallback _ -> true | _ -> false));

  (* AX seed-path parse/verify skip: diff-localized split
     construction differentially equals the uncached split,
     shapes it cannot prove return [None] for the full
     detection, seed-complete parse equals seeded parse,
     and a successive-edit chain stays byte-equal to whole
     with the counter verdict primed between rounds. *)
  let defs_sig defs =
    List.map
      (fun d -> (d.name, kind_name d.kind, d.hash, d.section,
                 d.offset))
      defs
  in
  let ax_split_ok prev cur =
    match split_definitions_of_edit ~prev_source:prev ~source:cur with
    | Some _ ->
        defs_sig (split_definitions cur)
        = defs_sig (split_definitions_uncached cur)
    | None -> false
  in
  let ax_prev1 =
    "fn axa() -> i32 { return 1; }\n\
     fn axb() -> i32 { return 2; }\n\
     fn axc() -> i32 { return axa() + axb(); }\n"
  in
  check "ax: body edit split equals uncached"
    (ax_split_ok ax_prev1
       "fn axa() -> i32 { return 1; }\n\
        fn axb() -> i32 { return 2222; }\n\
        fn axc() -> i32 { return axa() + axb(); }\n");
  check "ax: string edit split equals uncached"
    (ax_split_ok
       "fn axs() -> string { return \"aaa\"; }\n\
        fn axt() -> i32 { return 1; }\n"
       "fn axs() -> string { return \"aaaaaaa } fn fake() {\"; }\n\
        fn axt() -> i32 { return 1; }\n");
  check "ax: comment edit split equals uncached"
    (ax_split_ok
       "fn axm() -> i32 { return 1; } // tail\n\
        fn axn() -> i32 { return 2; }\n"
       "fn axm() -> i32 { return 1; } // } fn fake() { longer\n\
        fn axn() -> i32 { return 2; }\n");
  check "ax: added def inside section refused"
    (split_definitions_of_edit ~prev_source:ax_prev1
       ~source:
         "fn axa() -> i32 { return 1; }\n\
          fn axb() -> i32 { return 2; }\n\
          fn axnew() -> i32 { return 3; }\n\
          fn axc() -> i32 { return axa() + axb(); }\n"
     = None);
  check "ax: unbalanced edit refused"
    (split_definitions_of_edit ~prev_source:ax_prev1
       ~source:
         "fn axa() -> i32 { return 1; }\n\
          fn axb() -> i32 { return 2;\n\
          fn axc() -> i32 { return axa() + axb(); }\n"
     = None);
  check "ax: rename at section start refused"
    (split_definitions_of_edit ~prev_source:ax_prev1
       ~source:
         "fn axa() -> i32 { return 1; }\n\
          fn axbb() -> i32 { return 2; }\n\
          fn axc() -> i32 { return axa() + axb(); }\n"
     = None);
  check "ax: struct edit refused"
    (split_definitions_of_edit
       ~prev_source:
         "struct AxP { x: i32 }\nfn axf() -> i32 { return 1; }\n"
       ~source:
         "struct AxP { x: i64 }\nfn axf() -> i32 { return 1; }\n"
     = None);
  check "ax: identical refused"
    (split_definitions_of_edit ~prev_source:ax_prev1
       ~source:ax_prev1
     = None);
  check "ax: single_changed_def still names edited fn"
    (single_changed_def ~prev_source:ax_prev1
       ~source:
         "fn axa() -> i32 { return 1; }\n\
          fn axb() -> i32 { return 99; }\n\
          fn axc() -> i32 { return axa() + axb(); }\n"
     = Ok "axb");
  let ax_seed =
    ([ "AxP" ], [ "AxE" ], [],
     [ ("AxE", "AxV", `Tuple) ])
  in
  let ax_section =
    "fn axg(p: AxP) -> i32 { let e = AxE::AxV(3); \
     return p.x; }\n"
  in
  check "ax: seed-complete parse equals seeded parse"
    (Marshal.to_string
       (Sla_parser.parse_source ~seed:ax_seed ax_section) []
     = Marshal.to_string
         (Sla_parser.parse_source ~seed:ax_seed
            ~seed_complete:true ax_section)
         []);
  check "ax: generic section still bails after seed-complete"
    (match
       (try
          Some
            (Sla_parser.parse_source ~seed:ax_seed
               ~seed_complete:true
               "fn axh<T>(x: T) -> T { return x; }\n")
        with _ -> None)
     with
     | Some { Sla_ast.decls = [ Sla_ast.Func f ]; _ } ->
         f.Sla_ast.ftparams <> []
     | _ -> true);
  let ax_chain_src edit =
    let b = Buffer.create 4096 in
    for i = 0 to 49 do
      Printf.bprintf b "fn axf%d() -> i32 { return %d; }\n" i
        (if i = 25 then edit else i)
    done;
    Buffer.add_string b
      "fn main() -> i32 { return axf0() + axf25(); }\n";
    Buffer.contents b
  in
  let ax_whole src =
    Sla_lower.lower_program (Sla_parser.parse_source src)
  in
  let ax_prev = ref (ax_chain_src 25) in
  let ax_prev_out = ref (ax_whole !ax_prev) in
  let ax_chain_ok = ref true in
  let ax_primed = ref false in
  for edit = 100 to 109 do
    let cur = ax_chain_src edit in
    if counter_clean_primed !ax_prev_out then
      ax_primed := true;
    let out, oc =
      compile_prev_or_whole ~enabled:true
        ~prev_source:!ax_prev ~prev_out:!ax_prev_out
        ~source:cur ~whole:(fun () -> ax_whole cur)
    in
    if out <> ax_whole cur || oc <> Spliced then
      ax_chain_ok := false;
    ax_prev := cur;
    ax_prev_out := out
  done;
  check "ax: successive chain spliced byte-equal whole"
    !ax_chain_ok;
  check "ax: counter verdict primed between rounds" !ax_primed;
  check "ax: generic sibling fallback reason unchanged"
    (let prev =
       "fn axgen<T>(x: T) -> T { return x; }\n\
        fn axuse() -> i32 { return 1; }\n"
     in
     let cur =
       "fn axgen<T>(x: T) -> T { return x; }\n\
        fn axuse() -> i32 { return 2; }\n"
     in
     let _, oc =
       compile_prev_or_whole ~enabled:true ~prev_source:prev
         ~prev_out:(ax_whole prev) ~source:cur
         ~whole:(fun () -> ax_whole cur)
     in
     oc = Whole_fallback (Generic_sibling "axgen"));
  let ax_bench label f =
    let t0 = Unix.gettimeofday () in
    let acc = ref 0 in
    for _ = 1 to 30 do
      acc := !acc + f ()
    done;
    Printf.printf
      "ax timing %s: %.4fs total, %.5fs/rep (acc %d)\n%!" label
      (Unix.gettimeofday () -. t0)
      ((Unix.gettimeofday () -. t0) /. 30.0)
      !acc
  in
  let ax_src776 = ax_chain_src 776 in
  let ax_src777 = ax_chain_src 777 in
  ax_bench "split_uncached50" (fun () ->
    List.length (split_definitions_uncached ax_src777));
  ax_bench "split_of_edit50" (fun () ->
    match
      split_definitions_of_edit ~prev_source:ax_src776
        ~source:ax_src777
    with
    | Some n -> String.length n
    | None -> 0);

  (* AL: version + cache epoch single source.  The literal
     lives only in [Compiler_version]; defcache aliases and
     every label/stamp derive from it, the epoch is the
     mainline epoch (13 at AL merge, never reset), and the
     environment cannot override the version. *)
  check "al-single-source: defcache aliases derive"
    (sla_version = Compiler_version.version
     && sla_cache_epoch = Compiler_version.cache_epoch
     && sla_cache_epoch >= 13
     && sla_cache_tag = Compiler_version.cache_tag
     && sla_cache_tag_of sla_version sla_cache_epoch
        = Compiler_version.cache_tag);
  check "al-single-source: labels and stamp derive"
    (Compiler_version.sla_version_label
       = "sla_version=" ^ Compiler_version.version
     && Compiler_version.sla_epoch_label
        = "sla_epoch="
          ^ string_of_int Compiler_version.cache_epoch
     && Compiler_version.sa_version_label
        = "sa_version=" ^ Compiler_version.version
     && Compiler_version.sa_epoch_label
        = "sa_epoch="
          ^ string_of_int Compiler_version.cache_epoch
     && Compiler_version.sla_cache_stamp
        = "sla=" ^ Compiler_version.cache_tag
     && Compiler_version.version_string
        = "ocaml-sci " ^ Compiler_version.version);
  check "al-single-source: env cannot override version"
    (let before = envtag_sla () in
     Unix.putenv "SLA_VERSION" "999.0.0-al-env";
     Unix.putenv "SA_VERSION" "999.0.0-al-env";
     Unix.putenv "SLA_EPOCH" "999";
     Unix.putenv "SLA_CACHE_EPOCH" "999";
     envtag_sla () = before
     && sla_version = Compiler_version.version
     && sla_cache_epoch = Compiler_version.cache_epoch);

  Printf.printf "sla_def_cache_test: %d passed, %d failed\n%!"
    !passed !failed;
  if !failed > 0 then exit 1
