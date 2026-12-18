(* ocaml-sci SLA frontend tests (units 1-7).

   Pure stdlib harness in the same style as test_sci.ml.  Coverage:
   lexer parity with the referee lexer tests (numeric separators,
   scientific notation, malformed exponents), parser acceptance and
   loud rejection outside the subset, lowering through the real
   Flattener+Referee, and end-to-end runs whose expected values come
   from the referee SLA corpus (demos/basic 02/03/07 @test bodies).

   Modes:
     test_sla.exe                  run the unit suite
     test_sla.exe --run-file F     compile F, run @main (if any) and
                                   every @test, exit non-zero on
                                   failure (differential driver)
     test_sla.exe --lex-file F     print one token tag per line *)

let passed = ref 0
let failed = ref 0

let report name ok detail =
  if ok then begin
    incr passed;
    Printf.printf "ok   %s\n%!" name
  end else begin
    incr failed;
    Printf.printf "FAIL %s  (%s)\n%!" name detail
  end

let check name cond = report name cond "condition false"

let tags src = List.map Sla_lexer.tag_name (Sla_lexer.tokenize src)

let lexemes src =
  List.map (fun t -> t.Sla_lexer.lexeme) (Sla_lexer.tokenize src)

let expect_sla_error name src needle =
  match (try ignore (Sla_frontend.compile_to_sa src); `Ok
         with Sla_error.Error (_, msg) -> `Err msg) with
  | `Err msg ->
      report name
        (let rec contains i =
           i + String.length needle <= String.length msg
           && (String.sub msg i (String.length needle) = needle
               || contains (i + 1))
         in
         contains 0)
        ("error was: " ^ msg)
  | `Ok -> report name false "compiled but an error was expected"

let expect_run name src expected_code =
  try
    let (code, _out) = Sla_frontend.run_main src in
    report name (code = expected_code)
      (Printf.sprintf "exit code %d, expected %d" code expected_code)
  with
  | Sla_error.Error (span, msg) ->
      report name false
        (Sla_error.format ~filename:"<test>" (span, msg))
  | Trap.Trap_exn r ->
      report name false ("SA referee trap " ^ Trap.name r.Trap.trap)
  | Interp.Panic_exn (c, m) ->
      report name false (Printf.sprintf "panic %d %s" c m)
  | Interp.Runtime_error m -> report name false ("runtime: " ^ m)

let expect_run_stdout name src expected_code expected_out =
  try
    let (code, out) = Sla_frontend.run_main src in
    report name (code = expected_code && out = expected_out)
      (Printf.sprintf "exit code %d (expected %d), stdout %S (expected %S)"
         code expected_code out expected_out)
  with
  | Sla_error.Error (span, msg) ->
      report name false
        (Sla_error.format ~filename:"<test>" (span, msg))
  | Trap.Trap_exn r ->
      report name false ("SA referee trap " ^ Trap.name r.Trap.trap)
  | Interp.Panic_exn (c, m) ->
      report name false (Printf.sprintf "panic %d %s" c m)
  | Interp.Runtime_error m -> report name false ("runtime: " ^ m)

let expect_panic name src expected_code =
  try
    let (code, _out) = Sla_frontend.run_main src in
    (* a panic escaping main surfaces as exit code 128 + panic code *)
    report name (code = 128 + expected_code)
      (Printf.sprintf "exit code %d, expected panic %d" code expected_code)
  with
  | Interp.Panic_exn (c, m) ->
      report name (c = expected_code)
        (Printf.sprintf "panic %d %s, expected %d" c m expected_code)
  | Sla_error.Error (span, msg) ->
      report name false
        (Sla_error.format ~filename:"<test>" (span, msg))
  | Trap.Trap_exn r ->
      report name false ("SA referee trap " ^ Trap.name r.Trap.trap)
  | Interp.Runtime_error m -> report name false ("runtime: " ^ m)

let expect_tests_pass name src expected_count =
  try
    let m = Sla_frontend.compile_and_verify src in
    let tests =
      List.filter
        (fun (s : Syntax.func_sig) -> s.Syntax.fkind = Sa_types.Test_func)
        m.Syntax.sigs
    in
    let ok_count = ref 0 in
    List.iter
      (fun (s : Syntax.func_sig) ->
         try
           ignore
             (Interp.call_named m s.Syntax.fname [] ~stdout:(fun _ -> ())
                ~stderr:(fun _ -> ()) ~gas_limit:None);
           incr ok_count
         with Interp.Panic_exn _ | Interp.Runtime_error _ -> ())
      tests;
    report name
      (List.length tests = expected_count && !ok_count = expected_count)
      (Printf.sprintf "%d/%d sla tests passed" !ok_count (List.length tests))
  with
  | Sla_error.Error (span, msg) ->
      report name false (Sla_error.format ~filename:"<test>" (span, msg))
  | Trap.Trap_exn r ->
      report name false ("SA referee trap " ^ Trap.name r.Trap.trap)

(* ------------------------------------------------------------------ *)
(* Lexer parity with the referee lexer tests                          *)
(* ------------------------------------------------------------------ *)

let test_lexer () =
  check "lex basic struct"
    (tags "struct Option<T> { has_value: bool, value: T }"
     = [ "keyword_struct"; "identifier"; "less_than"; "identifier";
         "greater_than"; "l_brace"; "identifier"; "colon"; "identifier";
         "comma"; "identifier"; "colon"; "identifier"; "r_brace"; "eof" ]);
  check "lex numeric separators"
    (tags "1_000 7_000.5 0xFF_FF 1_000..2"
     = [ "int_literal"; "float_literal"; "int_literal"; "int_literal";
         "range"; "int_literal"; "eof" ]);
  check "lex separator lexemes"
    (lexemes "1_000 0xFF_FF" = [ "1_000"; "0xFF_FF"; "" ]);
  check "lex trailing underscore splits"
    (tags "1_ " = [ "int_literal"; "identifier"; "eof" ]);
  List.iter
    (fun src ->
       check ("lex exponent " ^ src)
         (tags src = [ "float_literal"; "eof" ] && lexemes src = [ src; "" ]))
    [ "1.0e10"; "1e5"; "1.5e-3"; "1.0E10"; "3.5e38"; "1e+7" ];
  check "lex malformed exponent 1.0e"
    (tags "1.0e" = [ "float_literal"; "identifier"; "eof" ]);
  check "lex malformed exponent 1e+"
    (tags "1e+" = [ "int_literal"; "plus"; "eof" ]
     && lexemes "1e+" = [ "1e"; "+"; "" ]);
  check "lex malformed exponent 1.0e+ x"
    (tags "1.0e+ x"
     = [ "float_literal"; "identifier"; "plus"; "identifier"; "eof" ]);
  check "lex operators"
    (tags "a?.b ??= c <=> d .. e -> f => g"
     = [ "identifier"; "question_dot"; "identifier";
         "question_question_equal"; "identifier"; "spaceship";
         "identifier"; "range"; "identifier"; "arrow"; "identifier";
         "fat_arrow"; "identifier"; "eof" ]);
  check "lex ternary question dot digit"
    (tags "a?.5:0"
     = [ "identifier"; "question_mark"; "dot"; "int_literal"; "colon";
         "int_literal"; "eof" ]);
  check "lex template"
    (tags "`hi ${x} bye`"
     = [ "template_start"; "template_string"; "template_interp";
         "identifier"; "r_brace"; "template_string"; "template_end";
         "eof" ]);
  check "lex unterminated string invalid"
    (tags "\"abc" = [ "invalid"; "eof" ]);
  check "lex comments skipped"
    (tags "// note\nfn // x\nmain" = [ "keyword_fn"; "identifier"; "eof" ])

(* ------------------------------------------------------------------ *)
(* Parser + lowering: referee-corpus arithmetic                       *)
(* ------------------------------------------------------------------ *)

let arith_src =
  "fn arith_values() -> i32 {\n\
  \    let a = 2 + 3 * 4;\n\
  \    let b = (20 - 8) / 3;\n\
  \    let c = 17 % 5;\n\
  \    let d = -(2 + 3);\n\
  \    return a + b * 10 + c * 100 + d;\n\
   }\n\
   fn main() -> i32 { return arith_values(); }\n\
   @test \"basic 02 arith precedence\"() {\n\
  \    if 2 + 3 * 4 != 14 { panic(201); };\n\
  \    if (20 - 8) / 3 != 4 { panic(202); };\n\
  \    if 17 % 5 != 2 { panic(203); };\n\
  \    if -(2 + 3) != -5 { panic(204); };\n\
  \    if arith_values() != 14 + 40 + 200 - 5 { panic(205); };\n\
   }\n"

let max_src =
  "fn max(a: i32, b: i32) -> i32 {\n\
  \    if a > b { a } else { b }\n\
   }\n\
   fn main() -> i32 { return max(7, 42) + max(-3, -9); }\n\
   @test \"basic 03 max branches\"() {\n\
  \    if max(7, 42) != 42 { panic(301); };\n\
  \    if max(-3, -9) != -3 { panic(302); };\n\
  \    if max(5, 5) != 5 { panic(303); };\n\
   }\n"

let fact_src =
  "fn fact(n: i32) -> i32 {\n\
  \    if n <= 1 {\n\
  \        return 1;\n\
  \    } else {\n\
  \        return n * fact(n - 1);\n\
  \    };\n\
   }\n\
   fn add(a: i32, b: i32) -> i32 { return a + b; }\n\
   fn main() -> i32 { return fact(5) + add(40, 2); }\n\
   @test \"basic 07 functions recursion\"() {\n\
  \    if fact(5) != 120 { panic(701); };\n\
  \    if fact(0) != 1 { panic(702); };\n\
  \    if add(40, 2) != 42 { panic(703); };\n\
   }\n"

let test_frontend () =
  expect_run "arith main returns 249" arith_src 249;
  expect_tests_pass "arith @test passes" arith_src 1;
  expect_run "max main returns 39" max_src 39;
  expect_tests_pass "max @test passes" max_src 1;
  expect_run "fact main returns 162" fact_src 162;
  expect_tests_pass "fact @test passes" fact_src 1;
  expect_run "i32 wrap on overflow"
    "fn main() -> i32 { let x: i32 = 2147483647; return x + 1; }"
    (-2147483648);
  expect_run "i32 min literal"
    "fn main() -> i32 { return -2147483648; }" (-2147483648);
  expect_run "u32 unsigned compare"
    "fn main() -> i32 { let x: u32 = 4000000000; if x > 3 { return 7; }; return 1; }"
    7;
  expect_run "hex and separators"
    "fn main() -> i32 { return 0xFF + 1_000; }" 1255;
  expect_run "logical short circuit"
    "fn boom() -> bool { panic(9); }\n\
     fn main() -> i32 { if false && boom() { return 1; }; return 5; }"
    5;
  expect_run "else if chain"
    "fn grade(n: i32) -> i32 { if n >= 90 { return 3; } else if n >= 60 { return 2; } else { return 1; }; }\n\
     fn main() -> i32 { return grade(75); }"
    2;
  expect_run "compound assign and shadowing"
    "fn main() -> i32 { let x = 10; x += 5; let r = 0; \
     if x == 15 { let x = x * 2; r = x; }; return r; }"
    30;
  expect_run "shifts and bitwise"
    "fn main() -> i32 { return (1 << 5) | (12 & 10) ^ (256 >> 4); }"
    ((1 lsl 5) lor (12 land 10) lxor (256 lsr 4));
  expect_run "void helper call"
    "fn sink(n: i32) -> void { if n == 0 { panic(1); }; return; }\n\
     fn main() -> i32 { sink(3); return 11; }"
    11;
  expect_run "extern decl lowers"
    "extern fn sa_abs(n: i64) -> i64;\n\
     fn main() -> i32 { return 3; }"
    3;
  expect_run_stdout "println hello world"
    "fn main() -> i32 { println(\"hello world\"); return 0; }"
    0 "hello world\n";
  expect_run_stdout "println string variable"
    "fn main() -> i32 { let s = \"bound\"; println(s); return 0; }"
    0 "bound\n";
  expect_run_stdout "println escapes"
    "fn main() -> i32 { println(\"a\\tb\"); return 0; }"
    0 "a\tb\n";
  expect_run "str_eq equal literals"
    "fn main() -> i32 { if str_eq(\"ab\", \"ab\") { return 1; }; return 0; }"
    1;
  expect_run "str_eq unequal content"
    "fn main() -> i32 { if str_eq(\"ab\", \"ac\") { return 1; }; return 0; }"
    0;
  expect_run "str_eq unequal length"
    "fn main() -> i32 { if str_eq(\"ab\", \"abc\") { return 1; }; return 0; }"
    0;
  expect_run "str_eq let-bound variables"
    "fn main() -> i32 { let a = \"same\"; let b = \"same\"; if str_eq(a, b) { return 7; }; return 0; }"
    7;
  expect_run "str_eq empty strings"
    "fn main() -> i32 { if str_eq(\"\", \"\") { return 3; }; return 0; }"
    3;
  expect_tests_pass "hello @test str_eq passes"
    "fn main() -> i32 { println(\"hello world\"); return 0; }\n\
     @test \"basic 01 hello world\"() {\n\
    \    if !str_eq(\"hello world\", \"hello world\") { panic(101); };\n\
     }\n"
    1;
  expect_run "struct decl compiles"
    "struct Point { x: i32 } fn main() -> i32 { return 0; }" 0;
  expect_run "while true break"
    "fn main() -> i32 { while true { break; }; return 0; }" 0;
  expect_run "while sum 04"
    "fn while_sum(limit: i32) -> i32 { let t: i32 = 0; let i: i32 = 0; \
     while i < limit { t = t + i; i = i + 1; } return t; } \
     fn main() -> i32 { return while_sum(10); }"
    45;
  expect_run "while zero iterations"
    "fn main() -> i32 { let t = 7; let i = 0; while i < 0 { t = 1; i = i + 1; } return t; }"
    7;
  expect_run "while break continue 32"
    "fn main() -> i32 { let i: i32 = 0; let t: i32 = 0; \
     while true { if i >= 5 { break; }; \
     if i % 2 == 0 { i = i + 1; continue; }; t = t + i; i = i + 1; } \
     return t; }"
    4;
  expect_run "while continue 147"
    "fn main() -> i32 { let i = 0; let t = 0; \
     while i < 10 { i = i + 1; if i % 3 == 0 { continue; }; t = t + i; } \
     return t; }"
    37;
  expect_run "for sum even 05"
    "fn main() -> i32 { let t: i32 = 0; \
     for i in 0..10 { if i % 2 == 0 { t = t + i; }; } return t; }"
    20;
  expect_run "for break 202"
    "fn main() -> i32 { let s = 0; \
     for i in 0..10 { if i == 5 { break; }; s = s + i; } return s; }"
    10;
  expect_run "for continue step runs"
    "fn main() -> i32 { let s = 0; \
     for i in 0..6 { if i % 2 == 0 { continue; }; s = s + i; } return s; }"
    9;
  expect_run "for zero range"
    "fn main() -> i32 { let s = 3; for i in 5..5 { s = 9; } return s; }"
    3;
  expect_run "for negative range"
    "fn main() -> i32 { let s = 0; for i in 0 - 3..2 { s = s + i; } return s; }"
    (-5);
  expect_run "for var assign does not steer iteration"
    "fn main() -> i32 { let s = 0; \
     for i in 0..3 { i = i + 10; s = s + i; } return s; }"
    33;
  expect_run "for var shadows outer"
    "fn main() -> i32 { let i = 100; let s = 0; \
     for i in 0..3 { s = s + i; } return s + i; }"
    103;
  expect_run "nested break 48"
    "fn main() -> i32 { let t: i32 = 0; \
     for i in 0..3 { for j in 0..3 { if j == 1 { break; }; t = t + 1; } } \
     return t; }"
    3;
  expect_run "nested continue 146"
    "fn main() -> i32 { let t = 0; let i = 0; \
     while i < 4 { let j = 0; \
     while j < 4 { if (i + j) % 2 == 0 { j = j + 1; continue; }; \
     t = t + 1; j = j + 1; } i = i + 1; } return t; }"
    8;
  expect_run "deep break 161"
    "fn main() -> i32 { let t = 0; let i = 0; \
     while i < 5 { let j = 0; \
     while j < 5 { let k = 0; \
     while k < 5 { if k == 2 { break; }; t = t + 1; k = k + 1; } \
     if j == 3 { break; }; j = j + 1; } i = i + 1; } return t; }"
    40;
  expect_run "loop carried read after loop"
    "fn main() -> i32 { let i = 0; while i < 7 { i = i + 2; } return i; }"
    8;
  expect_run "loop body let resets each iteration"
    "fn main() -> i32 { let t = 0; let i = 0; \
     while i < 3 { let x = i * 10; t = t + x; i = i + 1; } return t; }"
    30;
  expect_run "return inside loop"
    "fn f() -> i32 { let i = 0; while true { if i == 3 { return i; }; i = i + 1; } return 0; } \
     fn main() -> i32 { return f(); }"
    3;
  expect_run "while compound assign"
    "fn main() -> i32 { let t = 0; let i = 0; \
     while i < 5 { t += i; i += 1; } return t; }"
    10;
  expect_tests_pass "loop @test shape"
    "fn main() -> i32 { return 0; }\n\
     @test \"loops\"() { let s = 0; for i in 0..4 { s = s + i; } \
     if s != 6 { panic(9001); }; }\n"
    1;
  expect_sla_error "reject break outside loop"
    "fn main() -> i32 { break; return 0; }" "break outside a loop";
  expect_sla_error "reject continue outside loop"
    "fn main() -> i32 { continue; return 0; }" "continue outside a loop";
  expect_sla_error "reject do-while loop"
    "fn main() -> i32 { do { } while true; return 0; }"
    "do-while loops";
  expect_sla_error "reject inclusive range"
    "fn main() -> i32 { for i in 0..=3 { } return 0; }"
    "inclusive ranges";
  expect_sla_error "reject for over collection"
    "fn main() -> i32 { for x in xs { } return 0; }"
    "for over collections";
  expect_sla_error "reject while-let"
    "fn main() -> i32 { while let x = 1 { } return 0; }"
    "while-let patterns";
  expect_sla_error "reject loop missing return"
    "fn f() -> i32 { while true { break; } } fn main() -> i32 { return f(); }"
    "without returning";
  expect_sla_error "reject string assign in loop"
    "fn main() -> i32 { let s = \"a\"; while true { s = \"b\"; break; } return 0; }"
    "string variable";
  expect_sla_error "reject for float bounds"
    "fn main() -> i32 { for i in 0.0..3 { } return 0; }"
    "for range bounds must be integers";
  expect_run "float value (unit 9)"
    "fn main() -> i32 { let x = 1.5; if x == 1.5 { return 7; }; \
     return 0; }"
    7;
  expect_sla_error "reject println non-string"
    "fn main() -> i32 { println(42); return 0; }"
    "string";
  expect_sla_error "reject println arg without placeholder"
    "fn main() -> i32 { println(\"a\", \"b\"); return 0; }"
    "placeholder";
  expect_sla_error "reject str_eq non-string"
    "fn main() -> i32 { if str_eq(\"a\", 1) { return 1; }; return 0; }"
    "string";
  (* String concatenation, parameters and returns are unit-7
     positives (see test_unit7). *)
  expect_sla_error "reject string equality operator"
    "fn main() -> i32 { if \"a\" == \"a\" { return 1; }; return 0; }"
    "str_eq";
  expect_sla_error "reject undefined call"
    "fn main() -> i32 { nosuchfn(1); return 0; }"
    "undefined function";
  expect_sla_error "reject missing return"
    "fn main() -> i32 { let x = 1; }" "without returning";
  expect_sla_error "reject malformed exponent program"
    "fn main() -> i32 { let x = 1.0e; return 0; }" "expected";
  expect_sla_error "reject type mismatch"
    "fn main() -> i32 { let x: i32 = true; return x; }" "annotated";
  expect_run "ref scalar param writeback (unit 21 S2)"
    "fn f(&x: i32) -> i32 { x = 42; return x; } \
     fn main() -> i32 { let x = 1; let r = f(&x); return x + r; }"
    84

(* ------------------------------------------------------------------ *)
(* Unit 4: @import resolution and format println                      *)
(* ------------------------------------------------------------------ *)

let test_unit4 () =
  expect_run_stdout "fmt println int"
    "fn main() -> i32 { println(\"{}\", 2 + 3 * 4); return 0; }"
    0 "14\n";
  expect_run_stdout "fmt println negative int"
    "fn main() -> i32 { println(\"{}\", -(2 + 3)); return 0; }"
    0 "-5\n";
  expect_run_stdout "fmt println zero"
    "fn main() -> i32 { println(\"{}\", 0); return 0; }"
    0 "0\n";
  expect_run_stdout "fmt println i32 min"
    "fn main() -> i32 { let x: i32 = -2147483648; println(\"{}\", x); return 0; }"
    0 "-2147483648\n";
  expect_run_stdout "fmt println i64 min"
    "fn main() -> i32 { let x: i64 = -9223372036854775808; println(\"{}\", x); return 0; }"
    0 "-9223372036854775808\n";
  expect_run_stdout "fmt println u32 big"
    "fn main() -> i32 { let x: u32 = 4000000000; println(\"{}\", x); return 0; }"
    0 "4000000000\n";
  expect_run_stdout "fmt println u64 max"
    "fn main() -> i32 { let x: u64 = 18446744073709551615; println(\"{}\", x); return 0; }"
    0 "18446744073709551615\n";
  expect_run_stdout "fmt println bool true false"
    "fn main() -> i32 { println(\"{}\", 5 > 3); println(\"{}\", 5 == 3); return 0; }"
    0 "true\nfalse\n";
  expect_run_stdout "fmt println string arg"
    "fn main() -> i32 { let s = \"hello\"; println(\"{} world\", s); return 0; }"
    0 "hello world\n";
  expect_run_stdout "fmt println mixed text"
    "fn main() -> i32 { println(\"hi {}, n={}!\", \"sa\", 3); return 0; }"
    0 "hi sa, n=3!\n";
  expect_run_stdout "fmt println multi args"
    "fn main() -> i32 { println(\"{},{},{}\", 1, 2, 3); return 0; }"
    0 "1,2,3\n";
  expect_run_stdout "fmt println call args"
    "fn sq(x: i32) -> i32 { return x * x; } \
     fn main() -> i32 { println(\"{}\", sq(9)); return 0; }"
    0 "81\n";
  expect_run_stdout "fmt println escapes"
    "fn main() -> i32 { println(\"{}{{}}\", 7); return 0; }"
    0 "7{}\n";
  expect_run_stdout "fmt println via format call"
    "fn main() -> i32 { let x = 3; let y = 4; \
     println(format(\"sum={}, prod={}\", x + y, x * y)); return 0; }"
    0 "sum=7, prod=12\n";
  expect_run_stdout "fmt println loop accum"
    "fn main() -> i32 { let t = 0; let i = 0; \
     while i < 10 { t = t + i; i = i + 1; } println(\"{}\", t); return 0; }"
    0 "45\n";
  expect_run_stdout "import fmt print resolved"
    "@import \"sa_std/io/print.sai\"\n@import \"sa_std/fmt.sai\"\n\
     fn main() -> i32 { println(\"{}\", 42); return 0; }"
    0 "42\n";
  expect_run_stdout "import string resolved"
    "@import \"sa_std/string.sa\"\n\
     fn main() -> i32 { let s = \"x\"; println(\"{}\", s); return 0; }"
    0 "x\n";
  expect_run_stdout "import duplicate resolved"
    "@import \"sa_std/fmt.sai\"\n@import \"sa_std/fmt.sai\"\n\
     fn main() -> i32 { println(\"{}\", 1); return 0; }"
    0 "1\n";
  expect_run_stdout "ptr annotated string"
    "fn main() -> i32 { let a: ptr = \"hello\"; \
     if !str_eq(a, \"hello\") { return 1; }; println(\"{}\", a); return 0; }"
    0 "hello\n";
  expect_tests_pass "10 strings @test form passes"
    "@import \"sa_std/io/print.sai\"\n@import \"sa_std/fmt.sai\"\n\
     @import \"sa_std/string.sa\"\n\
     fn main() -> i32 { return 0; }\n\
     @test \"basic 10 strings format eq\"() {\n\
    \    let s = \"hello\";\n\
    \    if !str_eq(s, \"hello\") { panic(1001); };\n\
    \    if str_eq(s, \"world\") { panic(1002); };\n\
    \    println(\"{}\", s);\n\
    \    println(\"{} world\", s);\n\
    \    let name = \"sa\";\n\
    \    let n = 3;\n\
    \    println(\"hi {}, n={}!\", name, n);\n\
    \    let a: ptr = \"hello\";\n\
    \    if !str_eq(a, \"hello\") { panic(1003); };\n\
    \    println(\"{}\", a);\n\
     }\n"
    1;
  expect_sla_error "reject unresolved hashmap import"
    "@import \"sa_std/deque.sa\"\nfn main() -> i32 { return 0; }"
    "not resolved";
  expect_sla_error "reject unknown import path"
    "@import \"sa_std/nope.sai\"\nfn main() -> i32 { return 0; }"
    "not resolved";
  expect_sla_error "reject import names path"
    "@import \"sa_std/deque.sa\"\nfn main() -> i32 { return 0; }"
    "sa_std/deque.sa";
  expect_sla_error "reject format too few args"
    "fn main() -> i32 { println(\"{},{}\", 1); return 0; }"
    "placeholder";
  expect_sla_error "reject format too many args"
    "fn main() -> i32 { println(\"{}\", 1, 2); return 0; }"
    "placeholder";
  expect_sla_error "reject format placeholder no args"
    "fn main() -> i32 { println(\"{}\"); return 0; }"
    "placeholder";
  expect_sla_error "reject debug placeholder"
    "fn main() -> i32 { println(\"{:?}\", 1); return 0; }"
    "placeholder";
  expect_sla_error "reject positional placeholder"
    "fn main() -> i32 { println(\"{0}\", 1); return 0; }"
    "placeholder";
  expect_sla_error "reject unterminated brace"
    "fn main() -> i32 { println(\"{\", 1); return 0; }"
    "unterminated";
  expect_sla_error "reject unmatched close brace"
    "fn main() -> i32 { println(\"}\"); return 0; }"
    "unmatched";
  expect_run_stdout "float format arg (unit 9)"
    "fn main() -> i32 { println(\"{}\", 1.5); return 0; }"
    0 "1.5\n";
  (* [format(...)] as a value is a unit-7 positive (see
     test_unit7). *)
  expect_sla_error "reject nonliteral format string"
    "fn main() -> i32 { let f = \"{}\"; println(f, 1); return 0; }"
    "string literal";
  expect_sla_error "reject println no args"
    "fn main() -> i32 { println(); return 0; }"
    "at least one";
  (* Regression (found by unit-4 full-source scan, demos 429/432):
     assignments to outer variables inside if branches / blocks
     must write through; two loop-carried slots initialised from
     the same source must not alias. *)
  expect_run "if branch assign writes through"
    "fn f(n: i32) -> i32 { let m = n; \
     if m % 2 == 0 { m = m / 2; } else { m = 3 * m + 1; }; return m; } \
     fn main() -> i32 { return f(7); }"
    22;
  expect_run "if no-else assign writes through"
    "fn main() -> i32 { let x = 1; if x == 1 { x = 41; }; return x + 1; }"
    42;
  expect_run "block assign writes through"
    "fn main() -> i32 { let x = 1; { x = 9; } return x; }"
    9;
  expect_run "nested if assign writes through"
    "fn main() -> i32 { let x = 0; \
     if x == 0 { if x == 0 { x = 5; }; }; return x; }"
    5;
  expect_run_stdout "collatz peak 429 form"
    "fn collatz_peak(n: i32) -> i32 { let m = n; let peak = n; \
     while m != 1 { if m % 2 == 0 { m = m / 2; } else { m = 3 * m + 1; }; \
     if m > peak { peak = m; }; } return peak; } \
     fn main() -> i32 { println(\"{},{}\", collatz_peak(7), collatz_peak(27)); return 0; }"
    0 "52,9232\n";
  expect_run_stdout "collatz peak recursive 432 form"
    "fn peak_rec_trace(n: i32, peak: i32) -> i32 { \
     if n == 1 { return peak; }; let m = n; \
     if m % 2 == 0 { m = m / 2; } else { m = 3 * m + 1; }; \
     if m > peak { peak = m; }; return peak_rec_trace(m, peak); } \
     fn main() -> i32 { println(\"{}\", peak_rec_trace(27, 27)); return 0; }"
    0 "9232\n";
  expect_run "two carried slots same source"
    "fn f(n: i32) -> i32 { let m = n; let p = n; \
     while m != 1 { m = m - 1; p = p + 1; } return p; } \
     fn main() -> i32 { return f(7); }"
    13


let expect_test_panic name src expected_code =
  try
    let m = Sla_frontend.compile_and_verify src in
    let tests =
      List.filter
        (fun (s : Syntax.func_sig) -> s.Syntax.fkind = Sa_types.Test_func)
        m.Syntax.sigs
    in
    (match tests with
     | [ t ] ->
         (try
            ignore
              (Interp.call_named m t.Syntax.fname []
                 ~stdout:(fun _ -> ()) ~stderr:(fun _ -> ())
                 ~gas_limit:None);
            report name false "test passed, expected a panic"
          with Interp.Panic_exn (c, _) ->
            report name (c = expected_code)
              (Printf.sprintf "panic %d, expected %d" c expected_code))
     | _ -> report name false "expected exactly one @test")
  with
  | Sla_error.Error (span, msg) ->
      report name false (Sla_error.format ~filename:"<test>" (span, msg))
  | Trap.Trap_exn r ->
      report name false ("SA referee trap " ^ Trap.name r.Trap.trap)

(* ------------------------------------------------------------------ *)
(* Unit 5: if-expression values (incl. strings) + fixed arrays       *)
(* ------------------------------------------------------------------ *)

let ternary_src =
  "fn pick(c: i32) -> i32 { return if c > 10 { 100 } else { 200 }; }\n\
   fn pick_chain(c: i32) -> i32 {\n\
  \    return if c > 10 { 100 } else if c > 0 { 200 } else { 300 };\n\
   }\n\
   fn main() -> i32 {\n\
  \    println(\"{}\", pick(7)); println(\"{}\", pick(42));\n\
  \    println(\"{}\", pick_chain(-1)); return 0;\n\
   }\n\
   @test \"basic 06 ternary as if expr\"() {\n\
  \    if pick(7) != 200 { panic(601); };\n\
  \    if pick(42) != 100 { panic(602); };\n\
  \    if pick_chain(42) != 100 { panic(603); };\n\
  \    if pick_chain(5) != 200 { panic(604); };\n\
  \    if pick_chain(-1) != 300 { panic(605); };\n\
   }\n"

let arrays_src =
  "fn array_sum(values: [int; 5]) -> int {\n\
  \    return values[0] + values[1] + values[2] + values[3] + values[4];\n\
   }\n\
   fn main() -> i32 {\n\
  \    let a = [3, 1, 4, 1, 5];\n\
  \    println(\"{}\", len(a)); println(\"{}\", a[0] + a[4]);\n\
  \    a[1] = 9; println(\"{}\", a[1]); return 0;\n\
   }\n\
   @test \"basic 08 fixed array\"() {\n\
  \    let a = [3, 1, 4, 1, 5];\n\
  \    if len(a) != 5 { panic(801); };\n\
  \    if a[0] + a[4] != 8 { panic(802); };\n\
  \    a[1] = 9; if a[1] != 9 { panic(803); };\n\
  \    if array_sum(a) != 3 + 9 + 4 + 1 + 5 { panic(804); };\n\
   }\n"

let test_unit5 () =
  (* 06: if expressions as values *)
  expect_run_stdout "06 ternary main stdout" ternary_src 0 "200\n100\n300\n";
  expect_tests_pass "06 ternary @test passes" ternary_src 1;
  expect_run "if expr let bound"
    "fn main() -> i32 { let x = if 3 > 2 { 10 } else { 20 }; return x; }" 10;
  expect_run "if expr in arithmetic"
    "fn main() -> i32 { return (if 1 > 2 { 10 } else { 20 }) + 1; }" 21;
  expect_run "if expr nested chain let"
    "fn f(c: i32) -> i32 { let r = if c > 10 { 1 } else if c > 0 { 2 } else { 3 }; return r; } \
     fn main() -> i32 { return f(0) * 10 + f(5); }" 32;
  expect_run "if expr bool value"
    "fn main() -> i32 { let b = if 2 > 1 { true } else { false }; if b { return 7; }; return 1; }" 7;
  expect_run "if expr branch stmts"
    "fn main() -> i32 { let x = 0; let r = if x == 0 { x = 5; x + 1 } else { 0 }; return r * 10 + x; }" 65;
  (* 06: string-valued if expressions *)
  expect_run_stdout "string if expr println"
    "fn main() -> i32 { let s = if 1 > 0 { \"yes\" } else { \"no\" }; println(s); return 0; }"
    0 "yes\n";
  expect_run_stdout "string if expr else branch"
    "fn main() -> i32 { let s = if 1 > 2 { \"yes\" } else { \"no\" }; println(s); return 0; }"
    0 "no\n";
  expect_run "string if expr str_eq"
    "fn main() -> i32 { let s = if 3 > 2 { \"abc\" } else { \"de\" }; if str_eq(s, \"abc\") { return 5; }; return 1; }" 5;
  expect_run_stdout "string if expr format arg"
    "fn main() -> i32 { println(\"{}!\", if 0 > 1 { \"a\" } else { \"b\" }); return 0; }"
    0 "b!\n";
  expect_run_stdout "string if expr chained"
    "fn pick(c: i32) -> i32 { let s = if c > 10 { \"big\" } else if c > 0 { \"mid\" } else { \"small\" }; println(s); return 0; } \
     fn main() -> i32 { return pick(5) + pick(-1); }"
    0 "mid\nsmall\n";
  expect_run "string if expr len"
    "fn main() -> i32 { let s = if 1 > 0 { \"abcd\" } else { \"xy\" }; return len(s); }" 4;
  expect_sla_error "reject if expr no else value"
    "fn main() -> i32 { let x = if true { 1 }; return x; }"
    "if expression without else";
  expect_sla_error "reject if expr branch type mismatch"
    "fn main() -> i32 { let x: i32 = if true { 1 } else { true }; return x; }"
    "type mismatch";
  expect_sla_error "reject string if branch int"
    "fn main() -> i32 { let s = if true { \"a\" } else { 3 }; println(s); return 0; }"
    "string";
  (* 08: fixed arrays *)
  expect_run_stdout "08 arrays main stdout" arrays_src 0 "5\n8\n9\n";
  expect_tests_pass "08 arrays @test passes" arrays_src 1;
  expect_run "array runtime index loop sum"
    "fn main() -> i32 { let a = [5, 10, 15, 20]; let s = 0; let i = 0; \
     while i < len(a) { s = s + a[i]; i = i + 1; } return s; }" 50;
  expect_run "array index write runtime"
    "fn main() -> i32 { let a = [0, 0, 0]; let i = 0; \
     while i < 3 { a[i] = i * 10; i = i + 1; } return a[0] + a[1] + a[2]; }" 30;
  expect_run "array compound index assign"
    "fn main() -> i32 { let a: [i32; 3] = [1, 2, 3]; a[0] += 5; let k = 2; a[k] += 10; return a[0] * 100 + a[2]; }" 613;
  expect_run "array oob read zero"
    "fn get(a: [i32; 2], i: i32) -> i32 { return a[i]; } \
     fn main() -> i32 { let a: [i32; 2] = [7, 8]; return get(a, 1) * 10 + get(a, 9) + get(a, -1); }" 80;
  expect_test_panic "array oob write panics 87"
    "@test \"oob write\"() { let a = [1, 2]; let i = 5; a[i] = 9; }\n\
     fn main() -> i32 { return 0; }"
    87;
  expect_run "array param mutation caller visible"
    "fn do_swap(a: [i32; 2]) -> i32 { let t = a[0]; a[0] = a[1]; a[1] = t; return 0; } \
     fn main() -> i32 { let a: [i32; 2] = [1, 2]; do_swap(a); return a[0] * 10 + a[1]; }" 21;
  expect_run "array let copy independent"
    "fn main() -> i32 { let a = [1, 2, 3]; let b = a; b[0] = 99; return a[0] * 100 + b[0]; }" 199;
  expect_run "array whole assign copies"
    "fn main() -> i32 { let a = [1, 2]; let b = [9, 9]; b = a; a[0] = 7; return b[0] * 10 + a[0]; }" 17;
  expect_run "array identity eq"
    "fn main() -> i32 { let a: [i32; 1] = [1]; let b: [i32; 1] = [1]; \
     let r = 0; if a == b { r = r + 1; }; if a == a { r = r + 10; }; \
     if a != b { r = r + 100; }; return r; }" 110;
  expect_run "array bool elements"
    "fn main() -> i32 { let bs = [true, false]; let r = 0; \
     if bs[0] { r = r + 1; }; if bs[1] { r = r + 10; }; return r + len(bs); }" 3;
  expect_run "array i32 wrap store"
    "fn main() -> i32 { let a: [i32; 1] = [2147483647]; a[0] += 1; return a[0]; }"
    (-2147483648);
  expect_run "array i8 sign extend load"
    "fn main() -> i32 { let a: [i8; 2] = [100, 100]; a[0] = a[0] + a[1]; return a[0]; }"
    (-56);
  expect_run "array literal arg"
    "fn sum3(v: [int; 3]) -> int { return v[0] + v[1] + v[2]; } \
     fn main() -> i32 { return sum3([10, 20, 12]); }" 42;
  expect_run "array repeat literal"
    "fn main() -> i32 { let a = [7; 3]; a[1] = 1; return a[0] + a[1] + a[2] + len(a); }" 18;
  expect_run "array empty annotated"
    "fn main() -> i32 { let a: [int; 0] = []; return len(a) + 5; }" 5;
  expect_run "array if expr value"
    "fn main() -> i32 { let a = if 1 > 0 { [1, 2] } else { [9, 9] }; return a[0] * 10 + a[1]; }" 12;
  expect_run "array in loop body reset"
    "fn main() -> i32 { let s = 0; let i = 0; \
     while i < 3 { let a = [i, i * 2]; s = s + a[0] + a[1]; i = i + 1; } return s; }" 9;
  expect_run "array len in bounds check form"
    "fn in_bounds(n: i32, i: i32) -> bool { return 0 <= i && i < n; } \
     fn main() -> i32 { let a = [10, 20, 30]; let n = len(a); \
     let r = 0; if in_bounds(n, 1) { r = r + 1; }; if in_bounds(n, 3) { r = r + 10; }; return r; }" 1;
  expect_run_stdout "array elements format println"
    "fn main() -> i32 { let a: [i32; 3] = [0, 0, 0]; a[0] = 10; a[1] = 20; a[2] = 30; \
     println(\"{},{}\", a[0] + a[1] + a[2], len(a)); return 0; }"
    0 "60,3\n";
  expect_sla_error "reject nested array type"
    "fn main() -> i32 { let a: [[int; 2]; 2] = [[1, 2], [3, 4]]; return 0; }"
    "nested array";
  expect_sla_error "reject nested array literal"
    "fn main() -> i32 { let a = [[1, 2], [3, 4]]; return 0; }"
    "nested arrays";
  expect_run "float array (unit 9)"
    "fn main() -> i32 { let a: [f64; 2] = [1.5, 2.5]; \
     if a[0] + a[1] == 4.0 { return 4; }; return 0; }"
    4;
  (* unit 17 flipped this: string arrays are supported now. *)
  expect_run "string array literal"
    "fn main() -> i32 { let a = [\"x\", \"y\"]; \
     let r = 0; if str_eq(a[1], \"y\") { r = 1; }; return r; }"
    1;
  (* unit 21 slice S1b: struct/enum-element fixed arrays. *)
  expect_run "agg array lit index field (unit 21)"
    "struct P { x: i32, y: i32 } fn main() -> i32 { let a = [P { x: 1, y: 2 }, P { x: 3, y: 4 }]; return a[0].x + a[1].y; }"
    5;
  expect_run "agg array repeat oob zero (unit 21)"
    "struct P { x: i32, y: i32 } fn main() -> i32 { let a = [P { x: 10, y: 20 }; 3]; return a[2].y + a[9].x; }"
    20;
  expect_run "agg array index assign (unit 21)"
    "struct P { x: i32, y: i32 } fn main() -> i32 { let a = [P { x: 1, y: 1 }; 2]; a[1] = P { x: 8, y: 9 }; a[0].x = 5; return a[0].x + a[1].y; }"
    14;
  expect_run "agg array struct field (unit 21)"
    "struct E { tag: [u8; 8], w: i32 } struct L { items: [E; 4], len: u64 } fn main() -> i32 { let l = L { items: [E { tag: [0u8; 8], w: 5 }; 4], len: 2 }; let f = l.items[0]; return f.w + l.items[3].w; }"
    10;
  expect_run "agg array owned deep copy (unit 21)"
    "struct W { vs: Vec<i32>, n: i32 } fn make() -> W { let vs: Vec<i32> = Vec::new(); vs.push(7); return W { vs: vs, n: 1 }; } fn main() -> i32 { let a = [make(); 2]; a[0] = W { vs: Vec::new(), n: 5 }; return a[0].n + a[1].vs[0]; }"
    12;
  expect_run "agg array method receiver (unit 21)"
    "struct C { n: i32 } impl C { fn bump(self) -> i32 { self.n = self.n + 1; return self.n; } } fn main() -> i32 { let a = [C { n: 1 }; 2]; return a[1].bump() * 10 + a[1].n; }"
    21;
  expect_run "agg array param return (unit 21)"
    "struct P { x: i32 } fn mk() -> [P; 2] { return [P { x: 3 }, P { x: 4 }]; } fn sum(a: [P; 2]) -> i32 { return a[0].x + a[1].x; } fn main() -> i32 { return sum(mk()); }"
    7;
  expect_test_panic "agg array oob write panics 87 (unit 21)"
    "@test \"agg oob write\"() { let a = [P { x: 1 }; 1]; let i = 5; a[i] = P { x: 2 }; }\nstruct P { x: i32 }\nfn main() -> i32 { return 0; }"
    87;
  (* unit 21 slice S1c1: plain overload sets. *)
  expect_run "overload by type (unit 21 S1c1)"
    "fn pick(x: i32) -> i32 { return 1; } \
     fn pick(x: f64) -> i32 { return 2; } \
     fn pick(x: u64) -> i32 { return 3; } \
     fn main() -> i32 { let a: i32 = 41; let b: f64 = 2.5; \
     let c: u64 = 7; \
     if pick(a) != 1 { return 1; }; \
     if pick(b) != 2 { return 2; }; \
     if pick(c) != 3 { return 3; }; return 42; }"
    42;
  expect_run "overload by arity (unit 21 S1c1)"
    "fn acc(x: i32) -> i32 { return x; } \
     fn acc(x: i32, y: i32) -> i32 { return x + y; } \
     fn acc(x: i32, y: i32, z: i32) -> i32 { return x + y + z; } \
     fn main() -> i32 { if acc(10) != 10 { return 1; }; \
     if acc(10, 20) != 30 { return 2; }; \
     if acc(10, 20, 12) != 42 { return 3; }; return 42; }"
    42;
  expect_run "overload literal unique (unit 21 S1c1)"
    "fn pick(x: i32) -> i32 { return 1; } \
     fn pick(x: f64) -> i32 { return 2; } \
     fn main() -> i32 { if pick(7) != 1 { return 1; }; \
     if pick(2.5) != 2 { return 2; }; return 42; }"
    42;
  expect_run "overload member symbol (unit 21 S1c1)"
    "fn pick(x: i32) -> i32 { return 1; } \
     fn pick(x: f64) -> i32 { return 2; } \
     fn main() -> i32 { let f = pick__ov_i32; \
     if f(7) != 1 { return 1; }; \
     if pick__ov_f64(2.5) != 2 { return 2; }; return 42; }"
    42;
  expect_run "overload generic stands alone (unit 21 S1c1)"
    "fn solo<T>(x: T) -> i32 { return 3; } \
     fn pick(x: i32) -> i32 { return 1; } \
     fn pick(x: u64) -> i32 { return 2; } \
     fn main() -> i32 { let a: i32 = 7; let b: u64 = 7; \
     return pick(a) + pick(b); }"
    3;
  expect_sla_error "reject overload literal ambiguous (unit 21 S1c1)"
    "fn pick(x: i32) -> i32 { return 1; } \
     fn pick(x: i64) -> i32 { return 2; } \
     fn main() -> i32 { return pick(7); }"
    "AmbiguousCall";
  expect_sla_error "reject overload no match (unit 21 S1c1)"
    "fn pick(x: i32) -> i32 { return 1; } \
     fn pick(x: f64) -> i32 { return 2; } \
     fn main() -> i32 { return pick(true); }"
    "no overload of";
  expect_sla_error "reject overload return only (unit 21 S1c1)"
    "fn pick(x: i32) -> i32 { return 1; } \
     fn pick(x: i32) -> f64 { return 2.0; } \
     fn main() -> i32 { return pick(7); }"
    "may not differ by return type only";
  expect_sla_error "reject overload bare set name (unit 21 S1c1)"
    "fn pick(x: i32) -> i32 { return 1; } \
     fn pick(x: f64) -> i32 { return 2; } \
     fn main() -> i32 { let f = pick; return f(7); }"
    "AmbiguousCall";
  expect_sla_error "reject overload reserved marker (unit 21 S1c1)"
    "fn pick__ov_i32(x: i32) -> i32 { return 1; } \
     fn main() -> i32 { return pick__ov_i32(7); }"
    "reserved";
  (* unit 21 slice S1c2: extern sets, variadic members,
     operator overloads. *)
  expect_tests_pass "overload extern by type (unit 21 S1c2)"
    "extern \"C\" { fn ext_pick(x: i32) -> i32; \
     fn ext_pick(x: f64) -> i32; } \
     @no_mangle pub extern \"C\" fn ext_pick(x: i32) -> i32 \
     { return 1; } \
     @no_mangle pub extern \"C\" fn ext_pick(x: f64) -> i32 \
     { return 2; } \
     @test \"extern by type\"() { let a: i32 = 41; \
     let b: f64 = 2.5; \
     if unsafe { ext_pick(a) } != 1 { panic(801); }; \
     if unsafe { ext_pick(b) } != 2 { panic(802); }; };"
    1;
  expect_tests_pass "overload variadic pair (unit 21 S1c2)"
    "extern \"C\" { fn pick(x: ptr) -> i64; \
     fn pick(x: ptr, ...) -> i64; } \
     @no_mangle pub extern \"C\" fn pick(x: ptr) -> i64 \
     { return 77; } \
     extern \"C\" fn pick(x: ptr, args: ...) -> i64 \
     { let a = va_next_i32(args); return 600 + a as i64; } \
     @test \"pair\"() { let p = stack_alloc(8); \
     if unsafe { pick(p, 5) } != 605 { panic(8808); }; \
     if unsafe { pick(p, 5, 6) } != 605 { panic(8809); }; }"
    1;
  expect_tests_pass "variadic singleton legacy (unit 21 S1c2)"
    "extern \"C\" { fn solo(tag: ptr, ...) -> i64; } \
     extern \"C\" fn solo(tag: ptr, args: ...) -> i64 \
     { let a = va_next_i32(args); let b = va_next_i32(args); \
     return a as i64 + b as i64; } \
     @test \"solo\"() { let p = stack_alloc(8); \
     if unsafe { solo(p, 10, 20) } != 30 { panic(8810); }; }"
    1;
  expect_tests_pass "variadic floor by type (unit 21 S1c2)"
    "extern \"C\" fn vsum2(tag: i32, args: ...) -> i64 \
     { return 2000 + tag as i64; } \
     fn vsum2(cell: ptr) -> i64 { return 3000; } \
     @test \"floor\"() { let p = stack_alloc(8); \
     let seven: i32 = 7; \
     if unsafe { vsum2(seven) } != 2007 { panic(8803); }; \
     if unsafe { vsum2(p) } != 3000 { panic(8804); }; \
     if unsafe { vsum2(seven, 100, 200) } != 2007 \
     { panic(8805); }; }"
    1;
  expect_tests_pass "variadic mixed trailing (unit 21 S1c2)"
    "extern \"C\" fn va_mix(tag: i32, args: ...) -> f64 \
     { let wide = va_next_i64(args); \
     let frac = va_next_f64(args); \
     let small = va_next_i32(args); \
     return wide as f64 + frac + small as f64 + tag as f64; } \
     @test \"mix\"() { \
     let v = unsafe { va_mix(1, 10000000000, 0.25, -2) }; \
     if v != 10000000000.25 - 2.0 + 1.0 { panic(7202); }; }"
    1;
  expect_tests_pass "overload add operator (unit 21 S1c2)"
    "struct Vec2 { x: i32, y: i32, } \
     @overload Vec2 { fn +(self: Vec2, other: Vec2) -> Vec2 \
     { return Vec2 { x: self.x + other.x, \
     y: self.y + other.y }; } } \
     @test \"add\"() { let a = Vec2 { x: 2, y: 3 }; \
     let b = Vec2 { x: 5, y: 7 }; let c = a + b; \
     if c.x != 7 { panic(24100); }; \
     if c.y != 10 { panic(24101); }; };"
    1;
  expect_sla_error "reject overload variadic too few (unit 21 S1c2)"
    "fn tf(code: i32, extra: i32) -> i64 { return 0; } \
     extern \"C\" fn tf(tag: ptr, args: ...) -> i64 \
     { return 0; } \
     fn main() -> i32 { let r = unsafe { tf() }; \
     return r as i32; }"
    "no overload of";
  expect_sla_error "reject bare overload (unit 21 S1c2)"
    "struct Vec2 { x: i32, y: i32, } \
     overload Vec2 { fn +(self: Vec2, other: Vec2) -> Vec2 \
     { return Vec2 { x: 0, y: 0 }; } } \
     fn main() -> i32 { return 0; }"
    "'overload' declarations are not";
  expect_sla_error "reject duplicate extern proto (unit 21 S1c2)"
    "extern \"C\" { fn f(x: i32) -> i32; fn f(x: i32) -> i32; } \
     fn main() -> i32 { return 0; }"
    "Redeclaration";
  expect_sla_error "reject overload generic mix (unit 21 S1c1)"
    "fn pick<T>(x: T) -> i32 { return 1; } \
     fn pick(x: i32) -> i32 { return 2; } \
     fn main() -> i32 { return pick(7); }"
    "GenericOverloadConflict";
  (* FB-025 (unit 21 S1c2): stack_alloc constant sizes use a
     checked i64 fold; MIN / -1 and MIN % -1 abandon to the
     default size instead of trapping. *)
  expect_tests_pass "const fold div rem overflow abandons (unit 21 S1c2)"
    "const FB025_DIV_OK: int = 7 / 2; \
     const FB025_MOD_OK: int = 7 % 2; \
     fn fb025_probe_div() -> int { \
     let temp = stack_alloc((0 - 9223372036854775807 - 1) / (0 - 1)); \
     return 1; } \
     fn fb025_probe_mod() -> int { \
     let temp = stack_alloc((0 - 9223372036854775807 - 1) % (0 - 1)); \
     return 2; } \
     @test \"div abandons\"() { \
     if fb025_probe_div() != 1 { panic(25021); }; } \
     @test \"rem abandons\"() { \
     if fb025_probe_mod() != 2 { panic(25022); }; } \
     @test \"ordinary folds\"() { \
     if FB025_DIV_OK != 3 { panic(25023); }; \
     if FB025_MOD_OK != 1 { panic(25024); }; }"
    3;
  expect_sla_error "reject index non-array"
    "fn main() -> i32 { let x = 5; return x[0]; }"
    "not an array";
  expect_sla_error "reject string index"
    "fn main() -> i32 { let s = \"hi\"; return s[0]; }"
    "not an array";
  expect_sla_error "reject len of int"
    "fn main() -> i32 { return len(5); }"
    "len(...) takes an array, a Vec, a map, a set, or a string";
  expect_run_stdout "array return value"
    "fn f() -> [int; 2] { return [1, 2]; } \
     fn main() -> i32 { let a = f(); println(\"{}\", a[0] + a[1]); return 0; }"
    0 "3\n";
  expect_sla_error "reject empty array no annotation"
    "fn main() -> i32 { let a = []; return 0; }"
    "empty array literal";
  expect_sla_error "reject array count mismatch"
    "fn main() -> i32 { let a: [int; 3] = [1, 2]; return 0; }"
    "array literal has 2";
  expect_sla_error "reject array elem mismatch"
    "fn main() -> i32 { let a = [1, true]; return 0; }"
    "array element has type";
  expect_sla_error "reject slice expr"
    "fn main() -> i32 { let a = [1, 2, 3]; let b = a[0..2]; return 0; }"
    "slice expressions";
  expect_sla_error "reject index assign literal"
    "fn main() -> i32 { [1, 2][0] = 9; return 0; }"
    "rooted at a variable";
  expect_sla_error "reject array format arg"
    "fn main() -> i32 { let a = [1, 2]; println(\"{}\", a); return 0; }"
    "arrays cannot be formatted";
  expect_sla_error "reject array param length mismatch"
    "fn f(v: [int; 3]) -> int { return v[0]; } \
     fn main() -> i32 { let a = [1, 2]; return f(a); }"
    "expected [i64; 3]";
  expect_run "ternary nested grade"
    "fn grade(s: i32) -> i32 { return s >= 90 ? 1 : (s >= 60 ? 2 : 3); } \
     fn main() -> i32 { return grade(95) * 100 + grade(70) * 10 + grade(30); }" 123;
  expect_run_stdout "ternary string value"
    "fn main() -> i32 { println(1 > 0 ? \"y\" : \"n\"); return 0; }" 0 "y\n";
  expect_run_stdout "string if expr nested branch copy"
    "fn main() -> i32 { let s = if 1 > 0 { if 2 > 1 { \"deep\" } else { \"x\" } } else { \"y\" }; println(s); return 0; }"
    0 "deep\n";
  expect_run_stdout "string if expr assign"
    "fn main() -> i32 { let s = \"a\"; s = if 1 > 2 { \"b\" } else { \"c\" }; println(s); return 0; }"
    0 "c\n";
  expect_run "array i32 param stride five"
    "fn sum5(v: [i32; 5]) -> i32 { return v[0] + v[1] + v[2] + v[3] + v[4]; } \
     fn main() -> i32 { let a: [i32; 5] = [10, 20, 30, 40, 50]; return sum5(a); }" 150;
  expect_run "array if expr call arg"
    "fn sum2(v: [int; 2]) -> int { return v[0] + v[1]; } \
     fn main() -> i32 { return sum2(if 1 > 0 { [30, 12] } else { [1, 1] }); }" 42;
  expect_run "array index expr index"
    "fn main() -> i32 { let a = [10, 20, 30]; let i = 1; return a[i + 1] + a[a[0] / 10]; }" 50;
  expect_sla_error "reject array arithmetic"
    "fn main() -> i32 { let a = [1, 2]; let b = [3, 4]; return a + b; }"
    "arithmetic operands must be integers"

(* ------------------------------------------------------------------ *)
(* Differential driver modes                                          *)
(* ------------------------------------------------------------------ *)

let read_file path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

let run_file path =
  let src = read_file path in
  try
    let m = Sla_frontend.compile_and_verify ~filename:path src in
    let failures = ref 0 in
    (match Syntax.find_sig m "main" with
     | Some _ ->
         let out = Buffer.create 256 in
         let code =
           Interp.run_module m ~argv:[ path ] ~gas_limit:None
             ~stdout:(Buffer.add_string out) ~stderr:(fun _ -> ())
         in
         Printf.printf "main exit %d\n%!" code;
         Printf.printf "stdout: %s\n%!"
           (String.escaped (Buffer.contents out))
     | None -> Printf.printf "no main\n%!");
    List.iter
      (fun (s : Syntax.func_sig) ->
         if s.Syntax.fkind = Sa_types.Test_func then begin
           let name =
             let n = s.Syntax.fname in
             if String.length n >= 2 && n.[0] = '"' then
               String.sub n 1 (String.length n - 2)
             else n
           in
           try
             ignore
               (Interp.call_named m s.Syntax.fname [] ~stdout:(fun _ -> ())
                  ~stderr:(fun _ -> ()) ~gas_limit:None);
             Printf.printf "test %s ... ok\n%!" name
           with
           | Interp.Panic_exn (c, _) ->
               incr failures;
               Printf.printf "test %s ... FAILED (panic %d)\n%!" name c
           | Interp.Runtime_error msg ->
               incr failures;
               Printf.printf "test %s ... FAILED (%s)\n%!" name msg
         end)
      m.Syntax.sigs;
    if !failures > 0 then exit 1 else exit 0
  with
  | Sla_error.Error (span, msg) ->
      Printf.eprintf "%s\n%!" (Sla_error.format ~filename:path (span, msg));
      exit 2
  | Trap.Trap_exn r ->
      Printf.eprintf "SA referee trap %s\n%!" (Trap.name r.Trap.trap);
      exit 2

let dump_sa path =
  let src = read_file path in
  try print_string (Sla_frontend.compile_to_sa ~filename:path src)
  with Sla_error.Error (span, msg) ->
    Printf.eprintf "%s\n%!" (Sla_error.format ~filename:path (span, msg));
    exit 2

let lex_file path =
  let src = read_file path in
  List.iter
    (fun t -> Printf.printf "%s\n%!" (Sla_lexer.tag_name t))
    (Sla_lexer.tokenize src)

(* ------------------------------------------------------------------ *)
(* Unit 6: structs, enums, impl, match, switch                        *)
(* ------------------------------------------------------------------ *)

let test_unit6 () =
  (* Referee demo shapes (11/73/74/225 struct fields and params). *)
  expect_run_stdout "struct fields 11"
    "struct Pt { x: i32, y: i32 } \
     fn pt_sum(p: Pt) -> i32 { return p.x + p.y; } \
     fn main() -> i32 { let p = Pt { x: 3, y: 4 }; \
       println(\"{}\", p.x + p.y); p.x = 10; \
       println(\"{}\", p.x * p.y); return pt_sum(p); }"
    14 "7\n40\n";
  expect_run "struct param value semantics 182"
    "struct Ctx { n: i32 } \
     fn bumped(ctx: Ctx) -> i32 { ctx.n += 1; return ctx.n; } \
     fn main() -> i32 { let c = Ctx { n: 10 }; \
       let r = bumped(c); return r * 100 + c.n; }"
    1110;
  expect_run "struct copy independence"
    "struct P { x: i32 } \
     fn main() -> i32 { let a = P { x: 1 }; let b = a; b.x = 9; \
       return a.x * 10 + b.x; }"
    19;
  expect_run "struct literal arg 111"
    "struct Q { x: i32, y: i32 } \
     fn add(o: Q) -> i32 { return o.x + o.y; } \
     fn main() -> i32 { return add(Q { x: 1, y: 2 }) * 10 + add(Q { x: 5, y: 6 }); }"
    41;
  expect_run "struct return factory 183"
    "struct Pint { x: i32 } \
     fn mk() -> Pint { return Pint { x: 41 }; } \
     fn main() -> i32 { return mk().x + 1; }"
    42;
  expect_run "nested struct read/write 79/87/270"
    "struct L3 { v: i32 } struct L2 { mid: L3 } struct L1 { top: L2 } \
     fn main() -> i32 { let o = L1 { top: L2 { mid: L3 { v: 1 } } }; \
       o.top.mid.v = 42; return o.top.mid.v; }"
    42;
  expect_run "nested struct copy independence"
    "struct In { v: i32 } struct Out { inner: In } \
     fn main() -> i32 { let o = Out { inner: In { v: 5 } }; \
       let i2 = o.inner; i2.v = 9; return o.inner.v * 10 + i2.v; }"
    59;
  expect_run "struct bool field 144"
    "struct B { f: bool, n: i32 } \
     fn main() -> i32 { let o = B { f: true, n: 3 }; \
       let r = 0; if o.f { r = o.n; }; return o.n * 10 + r; }"
    33;
  expect_run_stdout "struct string field 132"
    "struct O { s: ptr, v: i32 } \
     fn main() -> i32 { let o = O { s: \"hi\", v: 3 }; \
       println(\"{},{}\", len(o.s), o.v); \
       if str_eq(o.s, \"hi\") { return 1; }; return 0; }"
    1 "2,3\n";
  expect_run "struct string field assign"
    "struct O { s: ptr } \
     fn main() -> i32 { let o = O { s: \"a\" }; o.s = \"abcd\"; \
       return len(o.s); }"
    4;
  expect_run "struct array field"
    "struct W { a: [i32; 3] } \
     fn main() -> i32 { let w = W { a: [10, 20, 30] }; \
       w.a[1] = 99; return w.a[0] + w.a[1] + w.a[2] + len(w.a); }"
    142;
  expect_run "struct update form"
    "struct Position { x: i32, y: i32 } \
     fn shift(old_item: Position) -> Position { \
       return Position { x: old_item.x + 10, ..old_item }; } \
     fn main() -> i32 { let p = Position { x: 1, y: 2 }; \
       let q = shift(p); return q.x * 10 + q.y + p.x; }"
    113;
  expect_run "struct field compound"
    "struct C { n: i32 } \
     fn main() -> i32 { let c = C { n: 5 }; c.n *= 3; c.n -= 2; \
       return c.n; }"
    13;
  expect_run "struct in if value"
    "struct P { x: i32 } \
     fn main() -> i32 { let p = if 1 > 0 { P { x: 7 } } else { P { x: 9 } }; \
       return p.x; }"
    7;
  expect_run "struct loop carried field writes"
    "struct Acc { total: i32 } \
     fn main() -> i32 { let a = Acc { total: 0 }; \
       for i in 1..6 { a.total += i; } return a.total; }"
    15;
  expect_run "struct whole assign copy"
    "struct P { x: i32, y: i32 } \
     fn main() -> i32 { let a = P { x: 1, y: 2 }; \
       let b = P { x: 0, y: 0 }; b = a; b.x = 9; \
       return a.x * 100 + b.x * 10 + b.y; }"
    192;
  expect_run "struct field widths wrap"
    "struct W { a: i8, b: u8 } \
     fn main() -> i32 { let w = W { a: 100, b: 200 }; \
       w.a = w.a + 100; return w.a * 1000 + w.b; }"
    (-55800);
  (* impl: associated functions and value-self methods (12/66/276). *)
  expect_run "impl counter 12"
    "struct Counter { count: i32 } \
     impl Counter { \
       fn new() -> Counter { return Counter { count: 0 }; } \
       fn inc(self) -> Counter { return Counter { count: self.count + 1 }; } \
     } \
     fn main() -> i32 { let c = Counter::new(); \
       c = c.inc(); c = c.inc(); return c.count; }"
    2;
  expect_run "impl method args 276"
    "struct Counter { count: i32 } \
     impl Counter { \
       fn new() -> Counter { return Counter { count: 0 }; } \
       fn add(self, n: i32) -> Counter { \
         return Counter { count: self.count + n }; } \
     } \
     fn main() -> i32 { let c = Counter::new(); \
       c = c.add(5); c = c.add(3); return c.count; }"
    8;
  expect_run "impl read method 66"
    "struct Pair { a: i32, b: i32 } \
     impl Pair { \
       fn new(a: i32, b: i32) -> Pair { return Pair { a: a, b: b }; } \
       fn sum(self) -> i32 { return self.a + self.b; } \
     } \
     fn main() -> i32 { let p = Pair::new(11, 22); return p.sum(); }"
    33;
  expect_run "impl two types same method 93"
    "struct Animal { tag: i32 } \
     impl Animal { fn voice(self) -> i32 { return 1; } } \
     struct Dog { tag: i32 } \
     impl Dog { fn voice(self) -> i32 { return 2; } } \
     fn main() -> i32 { let a = Animal { tag: 0 }; \
       let d = Dog { tag: 0 }; return a.voice() * 10 + d.voice(); }"
    12;
  expect_run "method chained call"
    "struct C { n: i32 } \
     impl C { fn bump(self) -> C { return C { n: self.n + 1 }; } } \
     fn main() -> i32 { let c = C { n: 0 }; return c.bump().bump().n; }"
    2;
  (* Enums, discriminants, match (75/135/149 + referee tests). *)
  expect_run_stdout "enum weekend match 75"
    "enum D { Sun, Mon, Tue, Wed, Thu, Fri, Sat } \
     fn is_weekend(d: D) -> i32 { \
       let r = match d { \
         D::Sun => { 1 }, D::Mon => { 0 }, D::Tue => { 0 }, \
         D::Wed => { 0 }, D::Thu => { 0 }, D::Fri => { 0 }, \
         D::Sat => { 1 }, }; return r; } \
     fn main() -> i32 { \
       println(\"{},{},{}\", is_weekend(D::Sun), is_weekend(D::Mon), is_weekend(D::Sat)); \
       return 0; }"
    0 "1,0,1\n";
  expect_run "enum return match 135"
    "enum E { A, B } \
     fn f() -> E { return E::B; } \
     fn val(e: E) -> i32 { return match e { E::A => { 0 }, E::B => { 1 }, }; } \
     fn main() -> i32 { return val(f()); }"
    1;
  expect_run "enum explicit discriminants"
    "enum Code { Ok, NotFound = 5, Denied } \
     fn code_name(c: Code) -> i32 { \
       return match c { Code::Ok => { 0 }, Code::NotFound => { 5 }, Code::Denied => { 6 }, }; } \
     fn main() -> i32 { return code_name(Code::Denied) * 10 + code_name(Code::NotFound); }"
    65;
  expect_run "enum negative discriminant"
    "enum E { Neg = -3, Zero, Pos } \
     fn v(e: E) -> i32 { return match e { E::Neg => { 1 }, E::Zero => { 2 }, E::Pos => { 3 }, }; } \
     fn main() -> i32 { return v(E::Zero) * 10 + v(E::Pos); }"
    23;
  expect_run "enum struct payload match"
    "enum Message { Quit, Move { x: int, y: int } } \
     fn process_msg(msg: Message) -> int { \
       match msg { Message::Quit => { return 0; }, \
         Message::Move { x, y } => { return x + y; }, }; } \
     fn main() -> i32 { let m = Message::Move { x: 10, y: 20 }; \
       return process_msg(m); }"
    30;
  expect_run "enum tuple payload match"
    "enum Shape { Dot, Seg(i32, i32) } \
     fn len2(s: Shape) -> i32 { \
       return match s { Shape::Dot => { 0 }, Shape::Seg(a, b) => { b - a }, }; } \
     fn main() -> i32 { return len2(Shape::Seg(3, 10)); }"
    7;
  expect_run "match wildcard arm"
    "enum E { A, B, C } \
     fn v(e: E) -> i32 { return match e { E::A => { 1 }, _ => { 9 }, }; } \
     fn main() -> i32 { return v(E::C) * 10 + v(E::A); }"
    91;
  expect_run "match guard"
    "enum Pick { Have { x: i32 }, Lack } \
     fn pick(e: Pick, dflt: i32) -> i32 { \
       return match e { Pick::Have { x } if x > dflt => { x }, \
         Pick::Have { x } => { x + dflt }, Pick::Lack => { dflt }, }; } \
     fn main() -> i32 { return pick(Pick::Have { x: 3 }, 10) * 100 + pick(Pick::Have { x: 30 }, 10); }"
    1330;
  expect_run "match statement arms assign"
    "enum E { A, B } \
     fn main() -> i32 { let e = E::B; let r = 0; \
       match e { E::A => { r = 1; }, E::B => { r = 2; }, }; return r; }"
    2;
  expect_run "match on call result"
    "enum E { A, B } fn g() -> E { return E::A; } \
     fn main() -> i32 { return match g() { E::A => { 5 }, E::B => { 6 }, }; }"
    5;
  expect_run "match string result"
    "enum E { A, B } \
     fn name(e: E) -> i32 { let s = match e { E::A => { \"aa\" }, E::B => { \"bbbb\" }, }; \
       return len(s); } \
     fn main() -> i32 { return name(E::B); }"
    4;
  expect_run "match struct result"
    "enum E { A, B } struct P { x: i32 } \
     fn mk(e: E) -> P { return match e { E::A => { P { x: 1 } }, E::B => { P { x: 2 } }, }; } \
     fn main() -> i32 { return mk(E::B).x; }"
    2;
  expect_run "enum in struct field"
    "enum Color { R, G } struct Light { c: Color, n: i32 } \
     fn main() -> i32 { let l = Light { c: Color::G, n: 4 }; \
       return match l.c { Color::R => { 1 }, Color::G => { l.n }, }; }"
    4;
  expect_run "struct in enum payload"
    "struct Pt { x: i32, y: i32 } enum Wrap { Empty, Has { p: Pt } } \
     fn main() -> i32 { let w = Wrap::Has { p: Pt { x: 3, y: 4 } }; \
       return match w { Wrap::Empty => { 0 }, Wrap::Has { p } => { p.x + p.y }, }; }"
    7;
  expect_run "enum copy independence"
    "enum E { V { x: i32 } } \
     fn main() -> i32 { let a = E::V { x: 1 }; let b = a; \
       return match b { E::V { x } => { x }, }; }"
    1;
  expect_run "enum method impl"
    "enum E { A, B } \
     impl E { fn val(self) -> i32 { return match self { E::A => { 1 }, E::B => { 2 }, }; } } \
     fn main() -> i32 { let e = E::B; return e.val(); }"
    2;
  expect_run "match payload subset binding"
    "enum M { Pair { x: i32, y: i32 } } \
     fn main() -> i32 { let m = M::Pair { x: 3, y: 4 }; \
       return match m { M::Pair { y } => { y }, }; }"
    4;
  (* Switch (13/152/210). *)
  expect_run "switch int 13"
    "fn classify(c: i32) -> i32 { let r: i32 = 0; \
       switch c { 0 => { r = 10; }, 1 => { r = 20; }, default => { r = 30; }, }; \
       return r; } \
     fn main() -> i32 { return classify(1) + classify(2); }"
    50;
  expect_run "switch enum 152"
    "enum E { A = 1, B = 2 } \
     fn val(e: E) -> i32 { let r: i32 = 0; \
       switch e { E::A => { r = 1; }, E::B => { r = 2; }, default => {}, }; \
       return r; } \
     fn main() -> i32 { return val(E::B) * 10 + val(E::A); }"
    21;
  expect_run "switch field scrutinee 210"
    "struct P { v: i32 } \
     fn main() -> i32 { let o = P { v: 2 }; let r = 0; \
       switch o.v { 1 => { r = 1; }, 2 => { r = 2; }, default => {}, }; \
       return r; }"
    2;
  expect_run "switch negative pattern"
    "fn f(c: i32) -> i32 { let r = 0; \
       switch c { -1 => { r = 7; }, default => { r = 1; }, }; return r; } \
     fn main() -> i32 { return f(-1) * 10 + f(3); }"
    71;
  (* String switch (unit 15: 126/180). *)
  expect_run "switch string literal scrutinee"
    "fn main() -> i32 { let r = 0; \
       switch \"a\" { \"a\" => { r = 10; }, \"b\" => { r = 20; }, \
         default => { r = 30; }, }; return r; }"
    10;
  expect_run "switch string bound scrutinee"
    "fn classify(s: ptr) -> i32 { let r = 0; \
       switch s { \"a\" => { r = 1; }, \"bb\" => { r = 2; }, \
         default => { r = 3; }, }; return r; } \
     fn main() -> i32 { return classify(\"bb\") * 10 + classify(\"zz\"); }"
    23;
  expect_sla_error "reject switch duplicate string pattern"
    "fn main() -> i32 { switch \"a\" { \"a\" => { return 1; }, \
       \"a\" => { return 2; }, default => {}, }; return 0; }"
    "duplicate switch pattern";
  expect_sla_error "reject string pattern on int scrutinee"
    "fn main() -> i32 { let x = 1; \
       switch x { \"a\" => { return 1; }, default => {}, }; return 0; }"
    "non-string scrutinee";
  expect_sla_error "reject int pattern on string scrutinee"
    "fn main() -> i32 { switch \"a\" { 1 => { return 1; }, \
       default => {}, }; return 0; }"
    "string scrutinee";
  expect_tests_pass "struct @test shape 11"
    "struct Pt { x: i32, y: i32 } \
     fn pt_sum(p: Pt) -> i32 { return p.x + p.y; } \
     fn main() -> i32 { return 0; } \
     @test \"basic 11 struct fields\"() { \
       let p = Pt { x: 3, y: 4 }; \
       if pt_sum(p) != 7 { panic(1101); }; \
       p.x = 10; \
       if p.x * p.y != 40 { panic(1103); }; }"
    1;
  (* Negative probes. *)
  expect_sla_error "reject unknown field read"
    "struct P { x: i32 } fn main() -> i32 { let p = P { x: 1 }; return p.y; }"
    "has no field 'y'";
  expect_sla_error "reject missing literal field"
    "struct P { x: i32, y: i32 } fn main() -> i32 { let p = P { x: 1 }; return p.x; }"
    "missing field 'y'";
  expect_sla_error "reject duplicate literal field"
    "struct P { x: i32 } fn main() -> i32 { let p = P { x: 1, x: 2 }; return p.x; }"
    "duplicate field 'x'";
  expect_sla_error "reject field on scalar"
    "fn main() -> i32 { let x: i32 = 5; return x.foo; }"
    "only structs have fields";
  expect_sla_error "reject field on enum"
    "enum E { A } fn main() -> i32 { let e = E::A; return e.x; }"
    "have no fields";
  expect_sla_error "reject enum equality"
    "enum E { A, B } fn main() -> i32 { let e = E::A; if e == E::A { return 1; }; return 0; }"
    "match or switch";
  expect_sla_error "reject struct arithmetic"
    "struct P { x: i32 } fn main() -> i32 { let p = P { x: 1 }; return p + 1; }"
    "binary operations";
  expect_sla_error "reject non-exhaustive match"
    "enum E { A, B } fn main() -> i32 { let e = E::A; return match e { E::A => { 1 }, }; }"
    "non-exhaustive match";
  expect_sla_error "reject duplicate match arm"
    "enum E { A, B } fn main() -> i32 { let e = E::A; return match e { E::A => { 1 }, E::A => { 2 }, E::B => { 3 }, }; }"
    "unreachable match arm";
  expect_sla_error "reject guarded-only coverage"
    "enum E { A, B } fn main() -> i32 { let e = E::A; return match e { E::A if true => { 1 }, E::B => { 2 }, }; }"
    "non-exhaustive match";
  expect_sla_error "reject match on int"
    "fn main() -> i32 { let x = 1; return match x { _ => { 1 }, }; }"
    "match scrutinee must be an enum";
  expect_sla_error "reject unknown variant pattern"
    "enum E { A } fn main() -> i32 { let e = E::A; return match e { E::Z => { 1 }, _ => { 2 }, }; }"
    "has no variant 'Z'";
  expect_sla_error "reject payload binding unknown"
    "enum E { V { x: i32 } } fn main() -> i32 { let e = E::V { x: 1 }; return match e { E::V { y } => { y }, }; }"
    "no payload field 'y'";
  expect_sla_error "reject discriminant on payload variant"
    "enum E { V = 3 { x: i32 } }"
    "fieldless";
  expect_sla_error "reject duplicate discriminant"
    "enum E { A, B = 0 }"
    "duplicate discriminant";
  expect_sla_error "reject unknown variant literal"
    "enum E { A } fn main() -> i32 { let e = E::Z; return 0; }"
    "has no variant 'Z'";
  expect_sla_error "reject tuple payload arity"
    "enum E { V(i32, i32) } fn main() -> i32 { let e = E::V(1); return 0; }"
    "payload value(s)";
  expect_sla_error "reject generic struct undeclared type var"
    "struct Box<T> { v: U } fn main() -> i32 { return 0; }"
    "not declared";
  expect_sla_error "reject tuple struct"
    "struct S(i32, i32) fn main() -> i32 { return 0; }"
    "tuple structs";
  expect_sla_error "reject recursive struct"
    "struct Node { next: Node } fn main() -> i32 { return 0; }"
    "contains itself";
  expect_sla_error "reject borrow self"
    "struct C { n: i32 } impl C { fn get(&self) -> i32 { return self.n; } } fn main() -> i32 { return 0; }"
    "borrow/move self";
  expect_sla_error "reject trait impl"
    "struct C { n: i32 } impl Show for C { } fn main() -> i32 { return 0; }"
    "trait impls";
  expect_sla_error "reject unknown method"
    "struct C { n: i32 } fn main() -> i32 { let c = C { n: 1 }; return c.nope(); }"
    "has no method 'nope'";
  expect_sla_error "reject method as assoc"
    "struct C { n: i32 } impl C { fn get(self) -> i32 { return self.n; } } fn main() -> i32 { return C::get(); }"
    "method with a receiver";
  expect_sla_error "reject assoc as method"
    "struct C { n: i32 } impl C { fn make() -> C { return C { n: 1 }; } } fn main() -> i32 { let c = C { n: 0 }; let d = c.make(); return d.n; }"
    "associated function without a receiver";
  expect_sla_error "reject switch missing default"
    "fn main() -> i32 { let x = 1; switch x { 1 => { return 1; }, }; return 0; }"
    "without a default arm";
  expect_sla_error "reject switch duplicate pattern"
    "fn main() -> i32 { let x = 1; switch x { 1 => { return 1; }, 1 => { return 2; }, default => {}, }; return 0; }"
    "duplicate switch pattern";
  expect_sla_error "reject switch as value"
    "fn main() -> i32 { let r = switch 1 { 1 => { 5 }, default => { 6 }, }; return r; }"
    "void";
  expect_sla_error "reject assign to call field"
    "struct P { x: i32 } fn mk() -> P { return P { x: 1 }; } fn main() -> i32 { mk().x = 2; return 0; }"
    "rooted at a variable";
  expect_sla_error "reject struct type mismatch arg"
    "struct A { x: i32 } struct B { x: i32 } fn f(a: A) -> i32 { return a.x; } fn main() -> i32 { return f(B { x: 1 }); }"
    "expected A";
  expect_sla_error "reject extern struct param"
    "struct P { x: i32 } extern fn f(p: P) -> i32; fn main() -> i32 { return 0; }"
    "extern fn struct/enum parameters";
  expect_sla_error "reject array of Vec (unit 21)"
    "fn main() -> i32 { let a: [Vec<i32>; 1] = [Vec::new()]; return 0; }"
    "arrays of Vec";
  expect_sla_error "reject Result constructor"
    "fn main() -> i32 { let r = Ok(5); return 0; }"
    "cannot infer the error type";
  expect_sla_error "reject float field"
    "struct P { x: f64 } fn main() -> i32 { return 0; }"
    "fields of type 'f64'";
  expect_sla_error "reject duplicate struct field decl"
    "struct P { x: i32, x: i32 } fn main() -> i32 { return 0; }"
    "duplicate field 'x'";
  expect_sla_error "reject unknown type name"
    "fn f(x: Nope) -> i32 { return 0; } fn main() -> i32 { return 0; }"
    "not declared";
  expect_sla_error "reject Vec assoc call"
    "@import \"sa_std/io/print.sai\" fn main() -> i32 { let v = Vec::with_capacity(4); return 0; }"
    "no associated function"

(* ------------------------------------------------------------------ *)
(* Unit 7: computed strings (format values, templates, concat,      *)
(* string parameters and returns)                                     *)
(* ------------------------------------------------------------------ *)

let test_unit7 () =
  (* format(...) as a value. *)
  expect_run_stdout "format let bound print"
    "fn main() -> i32 { let s = format(\"n={}\", 42); println(s); return 0; }"
    0 "n=42\n";
  expect_run "format str_eq"
    "fn main() -> i32 { if str_eq(format(\"{}{}\", \"a\", 1), \"a1\") { return 1; }; return 0; }"
    1;
  expect_run "format len"
    "fn main() -> i32 { return len(format(\"x={}\", 123)); }"
    5;
  expect_run_stdout "format bool arg"
    "fn main() -> i32 { println(format(\"b={} {}\", true, false)); return 0; }"
    0 "b=true false\n";
  expect_run "format negative and i64 min"
    "fn main() -> i32 { let m: i64 = 0 - 9223372036854775807 - 1; \
       if !str_eq(format(\"{}\", 0 - 42), \"-42\") { return 1; }; \
       if !str_eq(format(\"{}\", m), \"-9223372036854775808\") { return 2; }; \
       return 0; }"
    0;
  expect_run "format u64 max"
    "fn main() -> i32 { let u: u64 = 18446744073709551615; \
       if str_eq(format(\"{}\", u), \"18446744073709551615\") { return 1; }; \
       return 0; }"
    1;
  expect_run_stdout "format nested computed arg"
    "fn main() -> i32 { println(format(\"[{}]\", format(\"{}\", 7))); return 0; }"
    0 "[7]\n";
  expect_run "format empty and brace escapes"
    "fn main() -> i32 { if len(format(\"\")) != 0 { return 1; }; \
       if !str_eq(format(\"{{}}\"), \"{}\") { return 2; }; return 0; }"
    0;
  expect_run_stdout "format arg evaluation order"
    "fn f() -> i32 { println(\"f\"); return 1; } \
     fn g() -> i32 { println(\"g\"); return 2; } \
     fn main() -> i32 { println(format(\"{}{}\", f(), g())); return 0; }"
    0 "f\ng\n12\n";
  expect_run_stdout "format value in println hole"
    "fn main() -> i32 { println(\"<{}>\", format(\"v{}\", 3)); return 0; }"
    0 "<v3>\n";
  (* Template literals (94_nested_tpl shapes). *)
  expect_run_stdout "template basic 94"
    "fn main() -> i32 { let x = 3; let y = 4; \
       let s = `sum=${x + y} prod=${x * y}`; println(\"{}\", s); \
       println(format(\"sum={}, prod={}\", x + y, x * y)); return 0; }"
    0 "sum=7 prod=12\nsum=7, prod=12\n";
  expect_run "template no interp braces literal"
    "fn main() -> i32 { let s = `plain {text}`; \
       if str_eq(s, \"plain {text}\") { return 1; }; return 0; }"
    1;
  expect_run "template escapes"
    "fn main() -> i32 { let a = `x\\${y}z`; \
       if !str_eq(a, \"x${y}z\") { return 1; }; \
       let b = `p\\`q`; if !str_eq(b, \"p`q\") { return 2; }; \
       let c = `l\\nr`; if len(c) != 3 { return 3; }; return 0; }"
    0;
  expect_run_stdout "template nested"
    "fn main() -> i32 { let x = 3; println(`outer ${`inner ${x}`}`); return 0; }"
    0 "outer inner 3\n";
  expect_run_stdout "template mixed interps"
    "fn main() -> i32 { let s = \"mid\"; println(`[${s}:${true}:${0 - 5}]`); return 0; }"
    0 "[mid:true:-5]\n";
  expect_tests_pass "template test shape 94"
    "@test \"t94\"() { let x = 3; let y = 4; \
       let s = `sum=${x + y} prod=${x * y}`; \
       if !str_eq(s, \"sum=7 prod=12\") { panic(9401); }; \
       if !str_eq(format(\"sum={}, prod={}\", x + y, x * y), \"sum=7, prod=12\") { panic(9402); }; }"
    1;
  (* Concatenation. *)
  expect_run_stdout "concat literals and vars"
    "fn main() -> i32 { let a = \"ab\"; let s = a + \"cd\" + \"ef\"; \
       println(s); return len(s); }"
    6 "abcdef\n";
  expect_run "concat computed and empty"
    "fn main() -> i32 { let s = format(\"{}\", 1) + \"x\" + \"\"; \
       if str_eq(s, \"1x\") { return 1; }; return 0; }"
    1;
  (* String parameters. *)
  expect_run_stdout "string param greet"
    "fn greet(name: string) -> i32 { println(\"hi {}\", name); return len(name); } \
     fn main() -> i32 { return greet(\"bob\"); }"
    3 "hi bob\n";
  expect_run "string param computed arg"
    "fn show(s: string) -> i32 { return len(s); } \
     fn main() -> i32 { return show(format(\"q{}\", 8)); }"
    2;
  expect_run_stdout "string param ptr annotation 175"
    "fn config_error_message(path: ptr) -> String { \
       return format(\"invalid config: {}\", path); } \
     fn main() -> i32 { let err = config_error_message(\"oops\"); \
       println(\"{}\", err); return 0; }"
    0 "invalid config: oops\n";
  (* String returns. *)
  expect_run "string return literal 148"
    "fn get() -> ptr { return \"hi\"; } \
     fn main() -> i32 { if len(get()) != 2 { return 1; }; \
       if !str_eq(get(), \"hi\") { return 2; }; return 0; }"
    0;
  expect_run_stdout "string return computed 69"
    "fn serializer_json() -> String { \
       let json = format(\"{{\\\"id\\\":{}}}\", 7); return json; } \
     fn main() -> i32 { let json = serializer_json(); \
       println(\"{}\", json); return 0; }"
    0 "{\"id\":7}\n";
  expect_run "string return param passthrough"
    "fn id(s: string) -> string { return s; } \
     fn main() -> i32 { if str_eq(id(\"zz\"), \"zz\") { return 1; }; return 0; }"
    1;
  expect_run "string return branches"
    "fn pick(c: bool) -> string { \
       if c { return format(\"y{}\", 1); }; return \"no\"; } \
     fn main() -> i32 { if !str_eq(pick(true), \"y1\") { return 1; }; \
       if !str_eq(pick(false), \"no\") { return 2; }; return 0; }"
    0;
  expect_run "string return tail expr"
    "fn f() -> string { format(\"t{}\", 9) } \
     fn main() -> i32 { if str_eq(f(), \"t9\") { return 1; }; return 0; }"
    1;
  expect_run_stdout "string call result in format hole"
    "fn get() -> string { return format(\"g{}\", 4); } \
     fn main() -> i32 { println(\"<{}>\", get()); return 0; }"
    0 "<g4>\n";
  (* Computed strings in aggregates, branches and loops. *)
  expect_run_stdout "struct string field computed"
    "struct S { msg: string } \
     fn main() -> i32 { let s = S { msg: format(\"m{}\", 5) }; \
       println(s.msg); return 0; }"
    0 "m5\n";
  expect_run "struct returned with computed field"
    "struct S { msg: string } \
     fn mk() -> S { return S { msg: format(\"v{}\", 3) }; } \
     fn main() -> i32 { if str_eq(mk().msg, \"v3\") { return 1; }; return 0; }"
    1;
  expect_run_stdout "if expr computed branch"
    "fn main() -> i32 { let c = true; \
       let s = if c { format(\"a{}\", 1) } else { \"bb\" }; println(s); \
       let t = if !c { format(\"a{}\", 1) } else { \"bb\" }; println(t); \
       return 0; }"
    0 "a1\nbb\n";
  expect_run_stdout "match computed arm"
    "enum E { A, B } \
     fn main() -> i32 { let e = E::B; \
       let s = match e { E::A => { format(\"a{}\", 1) }, E::B => { \"b\" } }; \
       println(s); return 0; }"
    0 "b\n";
  expect_run_stdout "computed string in loop"
    "fn main() -> i32 { let i = 0; \
       while i < 3 { let s = format(\"i={}\", i); println(s); i += 1; } \
       return 0; }"
    0 "i=0\ni=1\ni=2\n";
  expect_run_stdout "computed string aliasing"
    "fn main() -> i32 { let a = format(\"x{}\", 1); let b = format(\"{}\", a); \
       println(a); println(b); \
       if str_eq(a, b) { return 1; }; return 0; }"
    1 "x1\nx1\n";
  expect_run_stdout "impl assoc string return"
    "struct G { n: i32 } \
     impl G { fn mk() -> string { return format(\"g{}\", 1); } } \
     fn main() -> i32 { println(G::mk()); return 0; }"
    0 "g1\n";
  expect_run_stdout "impl method string param return"
    "struct G { n: i32 } \
     impl G { fn greet(self, who: string) -> string { \
       return format(\"hi {}\", who); } } \
     fn main() -> i32 { let g = G { n: 0 }; println(g.greet(\"al\")); \
       return 0; }"
    0 "hi al\n";
  (* Negatives: outside the computed-string subset, loudly. *)
  expect_sla_error "reject format nonliteral fmt as value"
    "fn main() -> i32 { let f = \"{}\"; let s = format(f, 1); return 0; }"
    "string literal";
  expect_sla_error "reject format hole mismatch as value"
    "fn main() -> i32 { let s = format(\"{} {}\", 1); return 0; }"
    "placeholder";
  expect_sla_error "reject format no args"
    "fn main() -> i32 { let s = format(); return 0; }"
    "string literal";
  expect_run_stdout "format float arg as value (unit 9)"
    "fn main() -> i32 { let s = format(\"{}\", 1.5); println(s); \
     return 0; }"
    0 "1.5\n";
  expect_run_stdout "template float interp (unit 9)"
    "fn main() -> i32 { let s = `x=${1.5}`; println(s); return 0; }"
    0 "x=1.5\n";
  expect_sla_error "reject template array interp"
    "fn main() -> i32 { let a = [1, 2]; let s = `x=${a}`; return 0; }"
    "arrays cannot be formatted";
  expect_sla_error "reject format array arg as value"
    "fn main() -> i32 { let a = [1, 2]; let s = format(\"{}\", a); return 0; }"
    "arrays cannot be formatted";
  expect_sla_error "reject format struct arg"
    "struct P { x: i32 } fn main() -> i32 { let p = P { x: 1 }; \
     let s = format(\"{}\", p); return 0; }"
    "cannot be formatted";
  expect_sla_error "reject concat string int"
    "fn main() -> i32 { let s = \"a\" + 1; return 0; }"
    "concatenation needs two strings";
  expect_sla_error "reject concat int string"
    "fn main() -> i32 { let s = 1 + \"a\"; return 0; }"
    "concatenation needs two strings";
  expect_sla_error "reject computed in arithmetic"
    "fn main() -> i32 { let x = format(\"{}\", 1) * 2; return 0; }"
    "arithmetic";
  expect_sla_error "reject computed switch scrutinee"
    "fn main() -> i32 { switch format(\"{}\", 1) { default => { return 1; } } return 0; }"
    "switch scrutinee";
  expect_sla_error "reject computed match scrutinee"
    "fn main() -> i32 { let x = match format(\"{}\", 1) { _ => { 1 } }; return x; }"
    "match scrutinee";
  expect_sla_error "reject extern string param"
    "extern fn f(s: string) -> i32; fn main() -> i32 { return 0; }"
    "extern fn string parameters";
  expect_sla_error "reject extern string return"
    "extern fn f() -> string; fn main() -> i32 { return 0; }"
    "extern fn string return";
  expect_sla_error "reject main string return"
    "fn main() -> string { return \"x\"; }"
    "main must return an integer";
  expect_sla_error "reject string index"
    "fn main() -> i32 { let s = \"abc\"; return s[0]; }"
    "array";
  expect_sla_error "reject computed assign in loop"
    "fn main() -> i32 { let s = \"a\"; let i = 0; \
       while i < 1 { s = format(\"{}\", i); i += 1; } return 0; }"
    "inside a loop";
  expect_sla_error "reject unterminated template"
    "fn main() -> i32 { let s = `abc; return 0; }"
    "unterminated template";
  expect_sla_error "reject template bad escape"
    "fn main() -> i32 { let s = `a\\qb`; return 0; }"
    "unsupported template escape"

(* Unit 8: Vec surface and top-level const                      *)
(* ------------------------------------------------------------------ *)

let test_unit8 () =
  (* Vec basics (09/103/112 shapes). *)
  expect_run_stdout "vec push len sum 09"
    "fn vec_sum(values: Vec<i32>) -> i32 { let t: i32 = 0; \
       let i: i32 = 0; \
       while i < len(values) as i32 { t = t + values[i]; i = i + 1; } \
       return t; } \
     fn main() -> i32 { let a: Vec<i32> = Vec::new(); \
       a.push(1); a.push(2); a.push(3); a.push(4); \
       println(\"{}\", len(a)); println(\"{}\", vec_sum(a)); return 0; }"
    0 "4\n10\n";
  expect_run "vec grow past capacity"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); let i = 0; \
       while i < 40 { v.push(i); i += 1; } \
       if len(v) != 40 { return 1; }; \
       let s = 0; let j = 0; \
       while j < 40 { s += v[j]; j += 1; } \
       if s != 780 { return 2; }; return 0; }"
    0;
  expect_run_stdout "vec index write 248"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       v[0] = 9; v[2] = v[2] + v[0]; \
       println(\"{},{},{}\", v[0], v[1], v[2]); return 0; }"
    0 "9,2,12\n";
  expect_run "vec index compound assign"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(5); \
       v[0] += 3; if v[0] != 8 { return 1; }; return 0; }"
    0;
  expect_run_stdout "vec rebind clear 121"
    "fn main() -> i32 { let a: Vec<i32> = Vec::new(); \
       a.push(1); a.push(2); a.push(3); let n0 = len(a); \
       a = Vec::new(); let n1 = len(a); a.push(9); \
       println(\"{},{},{},{}\", n0, n1, len(a), a[0]); return 0; }"
    0 "3,0,1,9\n";
  expect_run_stdout "vec pop unwrap 141"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); let p = v.pop().unwrap(); \
       println(\"{},{},{}\", p, len(v), v[0]); return 0; }"
    0 "2,1,1\n";
  expect_run "vec pop drain 201"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(5); \
       let s = 0; while len(v) > 0 { s = s + v.pop().unwrap(); } \
       if s != 5 { return 1; }; if len(v) != 0 { return 2; }; return 0; }"
    0;
  expect_run_stdout "vec bool 154"
    "fn main() -> i32 { let v: Vec<bool> = Vec::new(); \
       v.push(true); v.push(false); \
       println(\"{},{},{}\", len(v), v[0], v[1]); return 0; }"
    0 "2,true,false\n";
  expect_run_stdout "vec struct read 223"
    "struct Pt { x: i32, y: i32 } \
     fn main() -> i32 { let v: Vec<Pt> = Vec::new(); \
       v.push(Pt { x: 1, y: 2 }); v.push(Pt { x: 3, y: 4 }); \
       println(\"{},{},{}\", len(v), v[0].x + v[1].y, v[1].x); return 0; }"
    0 "2,5,3\n";
  expect_run "vec struct write 271"
    "struct Pt { x: i32, y: i32 } \
     fn main() -> i32 { let v: Vec<Pt> = Vec::new(); \
       v.push(Pt { x: 1, y: 2 }); v[0].x = 9; \
       if v[0].x != 9 { return 1; }; if v[0].y != 2 { return 2; }; \
       return 0; }"
    0;
  expect_run_stdout "vec enum match 272"
    "enum Color { R = 0, G = 1, B = 2 } \
     fn main() -> i32 { let e: Vec<Color> = Vec::new(); \
       e.push(Color::R); e.push(Color::G); let r = 0; \
       match e[0] { Color::R => { r = 1; }, Color::G => { r = 2; }, \
         Color::B => { r = 3; } }; \
       println(\"{},{}\", len(e), r); return 0; }"
    0 "2,1\n";
  expect_run_stdout "nested vec 229"
    "fn main() -> i32 { let outer: Vec<Vec<i32>> = Vec::new(); \
       let inner: Vec<i32> = Vec::new(); \
       inner.push(1); inner.push(2); outer.push(inner); \
       println(\"{},{},{}\", len(outer), len(outer[0]), \
         outer[0][0] + outer[0][1]); return 0; }"
    0 "1,2,3\n";
  expect_run "nested vec write through"
    "fn main() -> i32 { let outer: Vec<Vec<i32>> = Vec::new(); \
       let inner: Vec<i32> = Vec::new(); inner.push(1); \
       outer.push(inner); outer[0][0] = 9; \
       if outer[0][0] != 9 { return 1; }; \
       if inner[0] != 1 { return 2; }; return 0; }"
    0;
  expect_run "nested vec push isolation"
    "fn main() -> i32 { let outer: Vec<Vec<i32>> = Vec::new(); \
       let inner: Vec<i32> = Vec::new(); inner.push(1); \
       outer.push(inner); inner.push(2); \
       if len(outer[0]) != 1 { return 1; }; \
       if len(inner) != 2 { return 2; }; return 0; }"
    0;
  (* Value semantics: let/assign/param/return copy. *)
  expect_run "vec let copy isolation"
    "fn main() -> i32 { let a: Vec<i32> = Vec::new(); a.push(1); \
       let b = a; b.push(2); \
       if len(a) != 1 { return 1; }; if len(b) != 2 { return 2; }; \
       return 0; }"
    0;
  expect_run "vec assign copy isolation"
    "fn main() -> i32 { let a: Vec<i32> = Vec::new(); a.push(1); \
       let b: Vec<i32> = Vec::new(); b = a; b[0] = 9; \
       if a[0] != 1 { return 1; }; if b[0] != 9 { return 2; }; \
       return 0; }"
    0;
  expect_run "vec param copy isolation"
    "fn grow(v: Vec<i32>) -> i32 { v.push(9); return len(v); } \
     fn main() -> i32 { let a: Vec<i32> = Vec::new(); a.push(1); \
       if grow(a) != 2 { return 1; }; \
       if len(a) != 1 { return 2; }; return 0; }"
    0;
  expect_run_stdout "vec dot param 240"
    "fn vec_dot(a: Vec<i32>, b: Vec<i32>) -> int { let t = 0; \
       for i in 0..len(a) { t = t + a[i] * b[i]; } return t; } \
     fn main() -> i32 { let x: Vec<i32> = Vec::new(); \
       x.push(1); x.push(2); x.push(3); \
       let y: Vec<i32> = Vec::new(); \
       y.push(4); y.push(5); y.push(6); \
       println(\"{}\", vec_dot(x, y)); return 0; }"
    0 "32\n";
  expect_run "vec return value"
    "fn mk() -> Vec<i32> { let v: Vec<i32> = Vec::new(); \
       v.push(7); v.push(8); return v; } \
     fn main() -> i32 { let a = mk(); \
       if len(a) != 2 { return 1; }; if a[1] != 8 { return 2; }; \
       return 0; }"
    0;
  expect_run "vec if expr value"
    "fn main() -> i32 { let c = true; \
       let v = if c { let a: Vec<i32> = Vec::new(); a.push(3); a } \
         else { Vec::new() }; \
       if len(v) != 1 { return 1; }; if v[0] != 3 { return 2; }; \
       return 0; }"
    0;
  expect_run "vec self push read"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(4); \
       v.push(v[0] + 1); \
       if v[1] != 5 { return 1; }; return 0; }"
    0;
  expect_run "vec push pop roundtrip"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(1); \
       v.push(v.pop().unwrap() + 10); \
       if len(v) != 1 { return 1; }; if v[0] != 11 { return 2; }; \
       return 0; }"
    0;
  (* Content equality (RESULT-VEC-EQ). *)
  expect_run "vec content equality"
    "fn main() -> i32 { let a: Vec<i32> = Vec::new(); \
       a.push(1); a.push(2); \
       let b: Vec<i32> = Vec::new(); b.push(1); b.push(2); \
       if a != b { return 1; }; \
       b.push(3); if a == b { return 2; }; \
       let e1: Vec<i32> = Vec::new(); let e2: Vec<i32> = Vec::new(); \
       if e1 != e2 { return 3; }; return 0; }"
    0;
  expect_run "vec nested equality"
    "fn main() -> i32 { \
       let a: Vec<Vec<i32>> = Vec::new(); \
       let i1: Vec<i32> = Vec::new(); i1.push(5); a.push(i1); \
       let b: Vec<Vec<i32>> = Vec::new(); \
       let i2: Vec<i32> = Vec::new(); i2.push(5); b.push(i2); \
       if a != b { return 1; }; \
       b[0].push(6); if a == b { return 2; }; return 0; }"
    0;
  expect_run "vec struct equality"
    "struct Pt { x: i32, y: i32 } \
     fn main() -> i32 { let a: Vec<Pt> = Vec::new(); \
       a.push(Pt { x: 1, y: 2 }); \
       let b: Vec<Pt> = Vec::new(); b.push(Pt { x: 1, y: 2 }); \
       if a != b { return 1; }; \
       b[0].y = 3; if a == b { return 2; }; return 0; }"
    0;
  expect_tests_pass "vec test shape 09"
    "@test \"t09\"() { let a: Vec<i32> = Vec::new(); \
       a.push(1); a.push(2); a.push(3); a.push(4); \
       if len(a) != 4 { panic(901); }; \
       if a[0] + a[3] != 5 { panic(902); }; }"
    1;
  (* Top-level const. *)
  expect_run_stdout "const shift 176"
    "const K: i32 = 3; \
     fn main() -> i32 { println(\"{},{}\", 1 << K, 16 >> K); return 0; }"
    0 "8,2\n";
  expect_run_stdout "const switch case 153"
    "const K: i32 = 3; \
     fn pick(x: i32) -> i32 { let r: i32 = 0; \
       switch x { K => { r = 1; }, default => {} }; return r; } \
     fn main() -> i32 { println(\"{},{}\", pick(3), pick(4)); return 0; }"
    0 "1,0\n";
  expect_run "const arithmetic and reference"
    "const A: i32 = 2 + 3 * 4; const B: i32 = A + 1; \
     const C: i32 = -5; \
     fn main() -> i32 { if A != 14 { return 1; }; \
       if B != 15 { return 2; }; if C + B != 10 { return 3; }; \
       return 0; }"
    0;
  expect_run "const negative switch case"
    "const N: i32 = -2; \
     fn pick(x: i32) -> i32 { let r = 0; \
       switch x { N => { r = 7; }, default => {} }; return r; } \
     fn main() -> i32 { if pick(0 - 2) != 7 { return 1; }; \
       if pick(2) != 0 { return 2; }; return 0; }"
    0;
  expect_run "const bool"
    "const B: bool = 1 < 2; const D: bool = B && false; \
     fn main() -> i32 { if !B { return 1; }; if D { return 2; }; \
       return 0; }"
    0;
  expect_run_stdout "const string"
    "const S: string = \"hi\"; const T: string = S + \"!\"; \
     fn main() -> i32 { println(T); \
       if !str_eq(S, \"hi\") { return 1; }; return len(T); }"
    3 "hi!\n";
  expect_run "const shadowed by local"
    "const K: i32 = 3; \
     fn main() -> i32 { let K = 10; if K != 10 { return 1; }; \
       return 0; }"
    0;
  expect_run "const as index and bound"
    "const N: i32 = 3; \
     fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       for i in 0..N { v.push(i * 2); } \
       if len(v) != 3 { return 1; }; if v[N - 1] != 4 { return 2; }; \
       return 0; }"
    0;
  expect_run "const width wrap"
    "const W: u8 = 200 + 100; \
     fn main() -> i32 { if W != 44 { return 1; }; return 0; }"
    0;
  expect_run_stdout "switch bool 166"
    "fn pick(b: bool) -> i32 { let r: i32 = 9; \
       switch b { true => { r = 1; }, false => { r = 0; }, \
         default => {} }; return r; } \
     fn main() -> i32 { println(\"{},{}\", pick(false), pick(true)); \
       return 0; }"
    0 "0,1\n";
  expect_run_stdout "switch diverging tail 88"
    "fn grade(s: i32) -> i32 { \
       switch s { 90 => { return 1; }, 80 => { return 2; }, \
         default => { return 3; } } } \
     fn main() -> i32 { println(\"{},{},{}\", grade(90), grade(80), \
       grade(70)); return 0; }"
    0 "1,2,3\n";
  expect_run "cast len as i32"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(1); \
       let n: i32 = len(v) as i32; if n != 1 { return 1; }; \
       let u: u64 = 5; let w: i32 = u as i32; \
       if w != 5 { return 2; }; return 0; }"
    0;
  (* Negatives: outside the unit-8 subset, loudly. *)
  expect_sla_error "reject vec clear"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.clear(); \
       return 0; }"
    "no method 'clear'";
  expect_sla_error "reject vec bare pop"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(1); \
       let x = v.pop(); return 0; }"
    "Option";
  expect_run "vec string elem accepted (unit 20 slice C)"
    "fn main() -> i32 { let v: Vec<string> = Vec::new(); \
     v.push(\"hello\"); v.push(\"world!\"); \
     let r = 0; if str_eq(v[0], \"hello\") { r = 1; }; \
     if str_eq(v[1], \"world!\") { r = r + 2; }; return r; }"
    3;
  expect_sla_error "reject vec float elem"
    "fn main() -> i32 { let v: Vec<f64> = Vec::new(); return 0; }"
    "Vec<f64>";
  expect_sla_error "reject vec new unannotated"
    "fn main() -> i32 { let v = Vec::new(); return 0; }"
    "cannot infer";
  expect_sla_error "reject vec push type mismatch"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(true); \
       return 0; }"
    "type mismatch";
  expect_sla_error "reject vec push arg count"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(1, 2); \
       return 0; }"
    "exactly one argument";
  expect_sla_error "reject vec method on int"
    "fn main() -> i32 { let x = 1; x.push(2); return 0; }"
    "methods exist only";
  expect_run "vec field in struct (unit 19)"
    "struct S { v: Vec<i32>, n: i32 } \
     fn main() -> i32 { let s = S { v: Vec::new(), n: 7 }; \
     s.v.push(10); s.v.push(20); \
     if len(s.v) != 2 { return 1; }; \
     if s.v[0] + s.v[1] != 30 { return 2; }; \
     if s.n != 7 { return 3; }; return 7; }"
    7;
  expect_sla_error "reject vec compare nonvec"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       if v == 1 { return 1; }; return 0; }"
    "cannot compare a Vec";
  expect_sla_error "reject vec compare elem mismatch"
    "fn main() -> i32 { let a: Vec<i32> = Vec::new(); \
       let b: Vec<bool> = Vec::new(); \
       if a == b { return 1; }; return 0; }"
    "cannot compare";
  expect_sla_error "reject vec arithmetic"
    "fn main() -> i32 { let a: Vec<i32> = Vec::new(); \
       let b = a + 1; return 0; }"
    "binary operations";
  expect_sla_error "reject const assign"
    "const K: i32 = 3; fn main() -> i32 { K = 4; return 0; }"
    "cannot assign to const";
  expect_sla_error "reject const duplicate"
    "const K: i32 = 3; const K: i32 = 4; \
     fn main() -> i32 { return 0; }"
    "duplicate const";
  expect_run "const float (unit 9)"
    "const P: f64 = 3.5; fn main() -> i32 { if P > 3.0 { return 3; }; \
     return 0; }"
    3;
  expect_sla_error "reject const forward reference"
    "const A: i32 = B + 1; const B: i32 = 2; \
     fn main() -> i32 { return 0; }"
    "not an earlier";
  expect_sla_error "reject const div zero"
    "const A: i32 = 1 / 0; fn main() -> i32 { return 0; }"
    "division by zero";
  expect_sla_error "reject switch nonconst pattern"
    "fn main() -> i32 { let x = 1; \
       switch x { y => { return 1; }, default => {} }; return 0; }"
    "not a top-level const";
  expect_sla_error "reject vec format"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       println(\"{}\", v); return 0; }"
    "cannot be formatted"

(* ------------------------------------------------------------------ *)
(* Unit 9: float surface (f64)                                        *)
(* ------------------------------------------------------------------ *)

let test_unit9 () =
  expect_run_stdout "float arith and cmp"
    "fn main() -> i32 { let a = 7.5; let b = 2.5; \
     println(\"{},{},{},{}\", a + b == 10.0, a - b > 4.9, \
     a * b == 18.75, a / b == 3.0); return 0; }"
    0 "true,true,true,true\n";
  expect_run_stdout "float comparisons all"
    "fn main() -> i32 { let x = 1.5; \
     println(\"{},{},{},{},{},{}\", x == 1.5, x != 1.5, x < 2.0, \
     x <= 1.5, x > 1.0, x >= 1.5); return 0; }"
    0 "true,false,true,true,true,true\n";
  expect_run "float neg"
    "fn main() -> i32 { let x: f64 = 1.5; let y = -x; \
     if y == -1.5 && 1.0 + -x == -0.5 { return 11; }; return 0; }"
    11;
  expect_run "float neg zero sign"
    "fn main() -> i32 { let z = -0.0; \
     if z == 0.0 && 1.0 / z < 0.0 { return 5; }; return 0; }"
    5;
  expect_run "float casts"
    "fn main() -> i32 { let f = 7.9; let g = -7.9; \
     if (f as i32) == 7 && (g as i32) == -7 && (3 as f64) == 3.0 \
     && (1.5 as i32) == 1 { return 9; }; return 0; }"
    9;
  expect_run "float cast unsigned source"
    "fn main() -> i32 { let u: u64 = 18446744073709551615; \
     if (u as f64) > 1.0e19 { return 6; }; return 0; }"
    6;
  expect_run "float param return ternary"
    "fn pick(c: f64) -> f64 { return c >= 0.0 ? c : 0.0; } \
     fn main() -> i32 { if pick(2.5) == 2.5 && pick(-1.0) == 0.0 \
     { return 2; }; return 0; }"
    2;
  expect_run "float while counter"
    "fn main() -> i32 { let n = 0; let i: f64 = 0.0; \
     while i < 3.5 { i = i + 0.5; n = n + 1; } return n; }"
    7;
  expect_run "float if expr value"
    "fn main() -> i32 { let x = if 2.5 > 2.0 { 1.5 } else { 0.5 }; \
     if x == 1.5 { return 15; }; return 0; }"
    15;
  expect_run "float exponent literal"
    "fn main() -> i32 { if 1.5e3 == 1500.0 && 2.5e-1 == 0.25 \
     { return 25; }; return 0; }"
    25;
  expect_run "float ieee division"
    "fn main() -> i32 { let inf = 1.0 / 0.0; let nan = 0.0 / 0.0; \
     if inf > 1.0e308 && nan != nan && !(nan < 1.0) \
     { return 8; }; return 0; }"
    8;
  expect_run "float precision"
    "fn main() -> i32 { if 0.1 + 0.2 != 0.3 { return 3; }; return 0; }"
    3;
  expect_run "float sitofp rounding"
    "fn main() -> i32 { let n: i64 = 9007199254740993; \
     if (n as f64) == 9007199254740992.0 { return 1; }; return 0; }"
    1;
  expect_run "float array ops"
    "fn main() -> i32 { let a = [1.5, -2.5, 1.5, 4.0]; \
     a[1] = 2.5; a[0] += 0.5; \
     if len(a) == 4 && a[0] + a[1] + a[2] + a[3] == 10.0 \
     && a[9] == 0.0 { return 10; }; return 0; }"
    10;
  expect_run "float array param"
    "fn fsum(a: [f64; 3]) -> f64 { return a[0] + a[1] + a[2]; } \
     fn main() -> i32 { let a = [1.5, 2.5, 3.0]; \
     if fsum(a) == 7.0 { return 7; }; return 0; }"
    7;
  expect_run "float compound assign"
    "fn main() -> i32 { let x = 1.5; x += 2.0; x *= 2.0; x -= 1.0; \
     x /= 2.0; if x == 3.0 { return 3; }; return 0; }"
    3;
  expect_run "float const arith"
    "const PI: f64 = 3.14159; const TAU: f64 = PI * 2.0; \
     const THREE: f64 = 3 as f64; const BIG: bool = PI > 3.0; \
     fn main() -> i32 { if TAU > 6.28 && TAU < 6.29 && THREE == 3.0 \
     && BIG { return 6; }; return 0; }"
    6;
  expect_run "float const cast back"
    "const X: f64 = (7.9 as i32) as f64; \
     fn main() -> i32 { if X == 7.0 { return 7; }; return 0; }"
    7;
  expect_run_stdout "float print shortest"
    "fn main() -> i32 { println(\"{},{},{},{}\", 4.5, 10.0, 0.1 + 0.2, \
     -0.0); return 0; }"
    0 "4.5,10.0,0.30000000000000004,-0.0\n";
  expect_run_stdout "float print exponent forms"
    "fn main() -> i32 { println(\"{},{},{}\", 1.0e20, 1.5e-5, \
     123456789.0); return 0; }"
    0 "1e+20,1.5e-05,123456789.0\n";
  expect_run_stdout "float print inf nan"
    "fn main() -> i32 { println(\"{},{},{}\", 1.0 / 0.0, -1.0 / 0.0, \
     0.0 / 0.0); return 0; }"
    0 "inf,-inf,nan\n";
  expect_run_stdout "float format as value"
    "fn main() -> i32 { let s = format(\"x={} y={}\", 2.5, 1.0 / 3.0); \
     println(s); return 0; }"
    0 "x=2.5 y=0.3333333333333333\n";
  expect_tests_pass "float @test surface"
    "fn avg(a: f64, b: f64) -> f64 { return (a + b) / 2.0; } \
     @test \"avg\"() { if avg(1.0, 2.0) != 1.5 { panic(1); }; } \
     @test \"cmp\"() { if !(2.5 > 2.0) { panic(2); }; } \
     fn main() -> i32 { return 0; }"
    2;
  (* negatives *)
  expect_sla_error "reject mixed int float arith"
    "fn main() -> i32 { let x = 1 + 2.5; return 0; }"
    "integer literal";
  expect_sla_error "reject mixed var arith"
    "fn main() -> i32 { let n = 1; let x = n + 2.5; return 0; }"
    "type mismatch";
  expect_sla_error "reject float remainder"
    "fn main() -> i32 { let x = 5.5 % 2.0; return 0; }"
    "remainder";
  expect_sla_error "reject float bitand"
    "fn main() -> i32 { let x = 1.5 & 2.5; return 0; }"
    "bitwise";
  expect_sla_error "reject float shift"
    "fn main() -> i32 { let x = 1.5 << 1; return 0; }"
    "shifts";
  expect_sla_error "reject float to bool cast"
    "fn main() -> i32 { let b = 1.5 as bool; return 0; }"
    "cannot cast";
  expect_sla_error "reject bool to float cast"
    "fn main() -> i32 { let x = true as f64; return 0; }"
    "cannot cast";
  expect_sla_error "reject vec float"
    "fn f(v: Vec<f64>) -> i32 { return 0; } \
     fn main() -> i32 { return 0; }"
    "Vec<f64>";
  expect_sla_error "reject float struct field"
    "struct P { x: f64 } fn main() -> i32 { return 0; }"
    "fields of type";
  expect_sla_error "reject float switch"
    "fn main() -> i32 { let x = 1.5; \
     switch x { 1 => { return 1; }, default => { return 0; } } }"
    "switch scrutinee";
  expect_sla_error "reject float match"
    "fn main() -> i32 { let x = 1.5; return match x { _ => { 1 }, }; }"
    "match scrutinee";
  expect_sla_error "reject f32 param"
    "fn f(x: f32) -> i32 { return 0; } fn main() -> i32 { return 0; }"
    "not in the sla unit 9 subset";
  expect_sla_error "reject f32 annotation"
    "fn main() -> i32 { let x: f32 = 1.5; return 0; }"
    "f32 is not in the sla unit 9 subset";
  expect_sla_error "reject int literal to f64"
    "fn main() -> i32 { let x: f64 = 1; return 0; }"
    "integer literal";
  expect_sla_error "reject float literal to int"
    "fn main() -> i32 { let x: i32 = 1.5; return 0; }"
    "float literal";
  expect_sla_error "reject float condition"
    "fn main() -> i32 { if 1.5 { return 1; }; return 0; }"
    "float literal used where i1";
  expect_sla_error "reject float logical"
    "fn main() -> i32 { if 1.5 && true { return 1; }; return 0; }"
    "float literal used where i1";
  expect_sla_error "reject float const mixed"
    "const X: f64 = 1.5 + 1; fn main() -> i32 { return 0; }"
    "integer literal";
  expect_sla_error "reject float const int literal"
    "const X: f64 = 3; fn main() -> i32 { return 0; }"
    "integer literal";
  expect_sla_error "reject float array mixed elem"
    "fn main() -> i32 { let a = [1.5, 2]; return 0; }"
    "integer literal";
  expect_sla_error "reject len float"
    "fn main() -> i32 { return len(1.5); }"
    "len(...) takes";
  expect_sla_error "reject float method"
    "fn main() -> i32 { let x = 1.5; return x.abs() as i32; }"
    "methods exist only";
  expect_sla_error "reject string float concat"
    "fn main() -> i32 { let s = \"a\" + 1.5; return 0; }"
    "concatenation";
  expect_sla_error "reject float main return"
    "fn main() -> f64 { return 1.5; }"
    "main must return an integer";
  expect_sla_error "reject neg bool"
    "fn main() -> i32 { let x = -true; return 0; }"
    "unary '-' requires";
  expect_sla_error "reject float not"
    "fn main() -> i32 { let b = !1.5; return 0; }"
    "unary '!'"

(* ------------------------------------------------------------------ *)
(* Unit 10: maps and sets (HashMap/BTreeMap/HashSet/BTreeSet)         *)
(* ------------------------------------------------------------------ *)

let test_unit10 () =
  expect_run_stdout "hashmap str getset (101)"
    "@import \"sa_std/hashmap.sa\" @import \"sa_std/core/option.sa\" \
     fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.insert(\"b\", 2); \
     let ga = m.get(\"a\").copied().unwrap_or_default(); \
     let gb = m.get(\"b\").copied().unwrap_or_default(); \
     let gc = m.get(\"c\").copied().unwrap_or_default(); \
     println(\"{},{},{}\", ga + gb, gc, len(m)); return 0; }"
    0 "3,0,2\n";
  expect_run_stdout "hashmap overwrite (102)"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.insert(\"b\", 2); \
     let cur = m.get(\"a\").copied().unwrap_or_default(); \
     m.insert(\"a\", cur + 10); \
     println(\"{},{},{}\", m.get(\"a\").copied().unwrap_or_default(), \
     m.get(\"b\").copied().unwrap_or_default(), len(m)); return 0; }"
    0 "11,2,2\n";
  expect_run_stdout "hashmap insert reads map"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); \
     m.insert(\"a\", m.get(\"a\").copied().unwrap_or_default() + 10); \
     println(\"{}\", m.get(\"a\").copied().unwrap_or_default()); \
     return 0; }"
    0 "11\n";
  expect_run_stdout "hashmap int keys (217)"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(1, 10); m.insert(2, 20); \
     let cur = m.get(1).copied().unwrap_or_default(); \
     m.insert(1, cur + 5); \
     println(\"{},{},{}\", m.get(1).copied().unwrap_or_default(), \
     len(m), m.get(9).copied().unwrap_or_default()); return 0; }"
    0 "15,2,0\n";
  expect_run_stdout "btreemap str (191/222)"
    "fn main() -> i32 { let m = BTreeMap::new(); \
     m.insert(\"a\", 1); m.insert(\"b\", 2); \
     m.insert(\"a\", m.get(\"a\").copied().unwrap_or_default() + 10); \
     println(\"{},{},{}\", m.get(\"a\").copied().unwrap_or_default(), \
     len(m), m.get(\"z\").copied().unwrap_or_default()); return 0; }"
    0 "11,2,0\n";
  expect_run_stdout "unwrap_or hit miss (266)"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); \
     println(\"{},{}\", m.get(\"a\").copied().unwrap_or(7), \
     m.get(\"z\").copied().unwrap_or(7)); return 0; }"
    0 "1,7\n";
  expect_run_stdout "map clear and reinsert (105)"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.clear(); \
     let n0 = len(m); m.insert(\"b\", 3); \
     println(\"{},{},{}\", n0, len(m), \
     m.get(\"b\").copied().unwrap_or_default()); return 0; }"
    0 "0,1,3\n";
  expect_run_stdout "map contains_key"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); \
     println(\"{},{}\", if m.contains_key(\"a\") { 1 } else { 0 }, \
     if m.contains_key(\"z\") { 1 } else { 0 }); return 0; }"
    0 "1,0\n";
  expect_run_stdout "hashset int dedup (268)"
    "fn main() -> i32 { let s = HashSet::new(); \
     s.insert(1); s.insert(2); s.insert(2); \
     println(\"{},{},{}\", if s.contains(1) { 1 } else { 0 }, \
     if s.contains(9) { 1 } else { 0 }, len(s)); return 0; }"
    0 "1,0,2\n";
  expect_run_stdout "hashset str (273)"
    "fn main() -> i32 { let s = HashSet::new(); \
     s.insert(\"a\"); s.insert(\"b\"); s.insert(\"a\"); \
     println(\"{},{}\", if s.contains(\"b\") { 1 } else { 0 }, \
     len(s)); return 0; }"
    0 "1,2\n";
  expect_run_stdout "btreeset str (269)"
    "fn main() -> i32 { let s = BTreeSet::new(); \
     s.insert(\"b\"); s.insert(\"a\"); s.insert(\"a\"); \
     println(\"{},{},{}\", if s.contains(\"a\") { 1 } else { 0 }, \
     if s.contains(\"z\") { 1 } else { 0 }, len(s)); return 0; }"
    0 "1,0,2\n";
  expect_run_stdout "set clear and reinsert"
    "fn main() -> i32 { let s = HashSet::new(); \
     s.insert(1); s.clear(); s.insert(2); \
     println(\"{},{}\", if s.contains(1) { 1 } else { 0 }, \
     len(s)); return 0; }"
    0 "0,1\n";
  expect_run_stdout "get on empty map infers key"
    "fn main() -> i32 { let m = HashMap::new(); \
     let z = m.get(\"x\").copied().unwrap_or(42); \
     m.insert(\"x\", 5); \
     println(\"{},{}\", z, m.get(\"x\").copied().unwrap_or_default()); \
     return 0; }"
    0 "42,5\n";
  expect_run_stdout "computed string key copied"
    "fn main() -> i32 { let m = HashMap::new(); \
     let k = format(\"a{}\", 1); m.insert(k, 5); \
     m.insert(\"a\" + \"b\", 6); \
     println(\"{},{}\", m.get(\"a1\").copied().unwrap_or_default(), \
     m.get(\"ab\").copied().unwrap_or_default()); return 0; }"
    0 "5,6\n";
  expect_run_stdout "map growth int keys loop"
    "fn main() -> i32 { let m = HashMap::new(); let i = 0; \
     while i < 20 { m.insert(i, i * 2); i = i + 1; }; \
     let t: i32 = 0; let j = 0; \
     while j < 20 { t = t + m.get(j).copied().unwrap_or_default(); \
     j = j + 1; }; \
     println(\"{},{}\", t, len(m)); return 0; }"
    0 "380,20\n";
  expect_run_stdout "map growth str keys loop"
    "fn main() -> i32 { let m = HashMap::new(); let i = 0; \
     while i < 10 { m.insert(format(\"k{}\", i), i); i = i + 1; }; \
     println(\"{},{},{}\", m.get(\"k0\").copied().unwrap_or_default(), \
     m.get(\"k9\").copied().unwrap_or_default(), len(m)); return 0; }"
    0 "0,9,10\n";
  expect_run_stdout "map value semantics copy"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); let m2 = m; m2.insert(\"a\", 99); \
     m2.insert(\"b\", 2); \
     println(\"{},{},{}\", m.get(\"a\").copied().unwrap_or_default(), \
     len(m), len(m2)); return 0; }"
    0 "1,1,2\n";
  expect_run_stdout "map assign copy and rebind"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); let m2 = HashMap::new(); \
     m2.insert(\"z\", 9); m2 = m; m2.insert(\"a\", 7); \
     let n1 = len(m2); m2 = HashMap::new(); \
     println(\"{},{},{}\", n1, len(m2), \
     m.get(\"a\").copied().unwrap_or_default()); return 0; }"
    0 "1,0,1\n";
  expect_run_stdout "map if branch value"
    "fn pick(c: bool) -> i32 { let a = HashMap::new(); \
     a.insert(\"x\", 1); let b = HashMap::new(); b.insert(\"x\", 2); \
     let m = if c { a } else { b }; \
     return m.get(\"x\").copied().unwrap_or_default(); } \
     fn main() -> i32 { println(\"{},{}\", pick(true), pick(false)); \
     return 0; }"
    0 "1,2\n";
  expect_run_stdout "map len as int cast"
    "fn probe() -> int { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.clear(); return len(m) as int; } \
     fn main() -> i32 { println(\"{}\", probe()); return 0; }"
    0 "0\n";
  expect_run_stdout "map negative values"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", -5); m.insert(\"a\", -7); \
     println(\"{}\", m.get(\"a\").copied().unwrap_or_default()); \
     return 0; }"
    0 "-7\n";
  expect_run_stdout "set growth loop"
    "fn main() -> i32 { let s = HashSet::new(); let i = 0; \
     while i < 15 { s.insert(i % 5); i = i + 1; }; \
     println(\"{}\", len(s)); return 0; }"
    0 "5\n";
  expect_run_stdout "set insert returns inserted"
    "fn main() -> i32 { let s = HashSet::new(); \
     let a = s.insert(1); let b = s.insert(1); \
     println(\"{},{}\", a, b); return 0; }"
    0 "true,false\n";
  expect_run_stdout "map len method"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.insert(\"a\", 2); m.insert(\"b\", 3); \
     println(\"{},{}\", m.len(), len(m)); return 0; }"
    0 "2,2\n";
  expect_run_stdout "set len method"
    "fn main() -> i32 { let s = BTreeSet::new(); \
     s.insert(\"a\"); s.insert(\"a\"); \
     println(\"{}\", s.len()); return 0; }"
    0 "1\n";
  (* Negatives: outside the unit-10 subset, loudly. *)
  expect_sla_error "reject btreemap int key"
    "fn main() -> i32 { let m = BTreeMap::new(); m.insert(1, 2); \
     return 0; }"
    "B-tree integer keys";
  expect_sla_error "reject btreeset int key"
    "fn main() -> i32 { let s = BTreeSet::new(); s.insert(1); \
     return 0; }"
    "B-tree integer keys";
  expect_sla_error "reject mixed keys"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.insert(2, 3); return 0; }"
    "already fixed";
  expect_sla_error "reject get key mismatch"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); \
     let x = m.get(1).copied().unwrap_or_default(); return x; }"
    "already fixed";
  expect_sla_error "reject float key"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(1.5, 2); return 0; }"
    "str or i32";
  expect_sla_error "reject bool key"
    "fn main() -> i32 { let s = HashSet::new(); s.insert(true); \
     return 0; }"
    "str or i32";
  expect_sla_error "reject i64 value"
    "fn main() -> i32 { let m = HashMap::new(); \
     let x: i64 = 5; m.insert(\"a\", x); return 0; }"
    "map values are i32";
  expect_sla_error "reject bare get"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); let x = m.get(\"a\"); return 0; }"
    "Option";
  expect_sla_error "reject get unwrap"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); \
     let x = m.get(\"a\").copied().unwrap(); return x; }"
    "Option";
  expect_sla_error "reject get copied bare"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); let x = m.get(\"a\").copied(); return 0; }"
    "must end in";
  expect_sla_error "reject map index"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); return m[\"a\"]; }"
    "indexing a map";
  expect_sla_error "reject map equality"
    "fn main() -> i32 { let a = HashMap::new(); \
     a.insert(\"x\", 1); let b = HashMap::new(); \
     b.insert(\"x\", 1); if a == b { return 1; }; return 0; }"
    "binary operators on map/set";
  expect_sla_error "reject map arithmetic"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); let x = m + 1; return 0; }"
    "binary operators on map/set";
  expect_sla_error "reject map remove"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.remove(\"a\"); return 0; }"
    "no method 'remove'";
  expect_sla_error "reject map contains"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); \
     if m.contains(\"a\") { return 1; }; return 0; }"
    "no method 'contains'";
  expect_sla_error "reject set get"
    "fn main() -> i32 { let s = HashSet::new(); s.insert(1); \
     let x = s.get(1).copied().unwrap_or_default(); return x; }"
    "needs a map receiver";
  expect_sla_error "reject map insert arg count"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\"); return 0; }"
    "takes a key and a value";
  expect_sla_error "reject set insert arg count"
    "fn main() -> i32 { let s = HashSet::new(); \
     s.insert(1, 2); return 0; }"
    "exactly one argument";
  expect_sla_error "reject hashmap assoc"
    "fn main() -> i32 { let m = HashMap::with_capacity(4); \
     return 0; }"
    "no associated function";
  expect_sla_error "reject hashmap new args"
    "fn main() -> i32 { let m = HashMap::new(4); return 0; }"
    "takes no arguments";
  expect_sla_error "reject copy uninferred map"
    "fn main() -> i32 { let m = HashMap::new(); \
     let m2 = m; return 0; }"
    "not yet inferred";
  expect_sla_error "reject map field access"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); return m.len; }"
    "no field"

(* ------------------------------------------------------------------ *)
(* Unit 11: borrow parameters (^name) and array return values         *)
(* ------------------------------------------------------------------ *)

let test_unit11 () =
  expect_run_stdout "borrow array sort return (16)"
    "fn sort5(^a: [int; 5]) -> [int; 5] { \
     for i in 1..5 { let k = a[i]; let j = i - 1; \
     while j >= 0 && a[j] > k { a[j + 1] = a[j]; j = j - 1; } \
     a[j + 1] = k; } return a; } \
     fn main() -> i32 { let a = [5, 2, 4, 1, 3]; \
     let s = sort5(^a); \
     println(\"{},{},{},{},{},{}\", s[0], s[1], s[2], s[3], s[4], a[0]); \
     return 0; }"
    0 "1,2,3,4,5,1\n";
  expect_run_stdout "borrow array prefix (36)"
    "fn prefix(^a: [int; 3]) -> [int; 3] { let t = 0; \
     for i in 0..3 { t = t + a[i]; a[i] = t; } return a; } \
     fn main() -> i32 { let a = [2, 4, 6]; let p = prefix(^a); \
     println(\"{},{},{}\", p[0], p[1], p[2]); return 0; }"
    0 "2,6,12\n";
  expect_run_stdout "borrow return is a copy out"
    "fn bump(^a: [int; 2]) -> [int; 2] { a[0] = a[0] + 1; return a; } \
     fn main() -> i32 { let a = [10, 20]; let s = bump(^a); \
     s[0] = 99; \
     println(\"{},{},{}\", a[0], s[0], s[1]); return 0; }"
    0 "11,99,20\n";
  expect_run_stdout "plain param forwards borrow (38)"
    "fn sort5(^a: [int; 5]) -> [int; 5] { \
     for i in 1..5 { let k = a[i]; let j = i - 1; \
     while j >= 0 && a[j] > k { a[j + 1] = a[j]; j = j - 1; } \
     a[j + 1] = k; } return a; } \
     fn median_of5(a: [int; 5]) -> int { let s = sort5(^a); \
     return s[2]; } \
     fn main() -> i32 { let a = [7, 1, 5, 3, 9]; \
     println(\"{}\", median_of5(a)); return 0; }"
    0 "5\n";
  expect_run_stdout "borrow param passed onward"
    "fn set_first(^a: [int; 2], v: int) -> i32 { a[0] = v; return 0; } \
     fn relay(^a: [int; 2]) -> i32 { set_first(a, 7); \
     return set_first(^a, 8); } \
     fn main() -> i32 { let a = [1, 2]; relay(^a); \
     println(\"{},{}\", a[0], a[1]); return 0; }"
    0 "8,2\n";
  expect_run_stdout "array return from local"
    "fn make() -> [int; 3] { let a = [4, 5, 6]; return a; } \
     fn main() -> i32 { let s = make(); \
     println(\"{},{}\", s[0] + s[2], len(s)); return 0; }"
    0 "10,3\n";
  expect_run_stdout "array return tail form"
    "fn make() -> [int; 2] { [3, 4] } \
     fn main() -> i32 { let s = make(); \
     println(\"{}\", s[0] * s[1]); return 0; }"
    0 "12\n";
  expect_run_stdout "array return call indexed"
    "fn make() -> [int; 2] { return [8, 9]; } \
     fn main() -> i32 { println(\"{}\", make()[1]); return 0; }"
    0 "9\n";
  expect_run_stdout "borrow struct field write visible"
    "struct P { x: i32, y: i32 } \
     fn shift(^p: P, d: i32) -> i32 { p.x = p.x + d; return p.x; } \
     fn main() -> i32 { let p = P { x: 1, y: 2 }; \
     let r = shift(^p, 10); \
     println(\"{},{},{}\", r, p.x, p.y); return 0; }"
    0 "11,11,2\n";
  expect_run_stdout "plain struct param still copies (182)"
    "struct P { x: i32, y: i32 } \
     fn shift(p: P, d: i32) -> i32 { p.x = p.x + d; return p.x; } \
     fn main() -> i32 { let p = P { x: 1, y: 2 }; \
     let r = shift(p, 10); \
     println(\"{},{}\", r, p.x); return 0; }"
    0 "11,1\n";
  expect_run_stdout "borrow enum match (enum_match)"
    "enum Message { Quit, Move { x: int, y: int } } \
     fn process_msg(^msg: Message) -> int { \
     match msg { Message::Quit => { return 0; }, \
     Message::Move { x, y } => { return x + y; }, }; } \
     fn main() -> i32 { let msg = Message::Move { x: 10, y: 20 }; \
     let q = Message::Quit; \
     println(\"{},{}\", process_msg(^msg), process_msg(^q)); \
     return 0; }"
    0 "30,0\n";
  expect_run_stdout "borrow vec push visible"
    "fn add_one(^v: Vec<i32>) -> i32 { v.push(9); return len(v); } \
     fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(1); \
     let n = add_one(^v); \
     println(\"{},{},{}\", n, len(v), v[1]); return 0; }"
    0 "2,2,9\n";
  expect_run_stdout "plain vec param still copies"
    "fn add_one(v: Vec<i32>) -> i32 { v.push(9); return len(v); } \
     fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(1); \
     let n = add_one(v); \
     println(\"{},{}\", n, len(v)); return 0; }"
    0 "2,1\n";
  expect_run_stdout "borrow string param"
    "fn shout(^s: string) -> i32 { \
     if str_eq(s, \"hi\") { return 1; }; return 0; } \
     fn main() -> i32 { let s = \"hi\"; \
     println(\"{}\", shout(^s)); return 0; }"
    0 "1\n";
  expect_run_stdout "borrow field place"
    "struct B { arr: [int; 2] } \
     fn zero_first(^a: [int; 2]) -> i32 { a[0] = 0; return 0; } \
     fn main() -> i32 { let b = B { arr: [5, 6] }; \
     zero_first(^b.arr); \
     println(\"{},{}\", b.arr[0], b.arr[1]); return 0; }"
    0 "0,6\n";
  expect_run_stdout "borrow whole-array assign visible"
    "fn reset(^a: [int; 2]) -> i32 { a = [7, 8]; return 0; } \
     fn main() -> i32 { let a = [1, 2]; reset(^a); \
     println(\"{},{}\", a[0], a[1]); return 0; }"
    0 "7,8\n";
  expect_run_stdout "borrow return chained through let"
    "fn sort3(^a: [int; 3]) -> [int; 3] { \
     for i in 1..3 { let k = a[i]; let j = i - 1; \
     while j >= 0 && a[j] > k { a[j + 1] = a[j]; j = j - 1; } \
     a[j + 1] = k; } return a; } \
     fn main() -> i32 { let a = [3, 1, 2]; let s = sort3(^a); \
     let t = sort3(^s); \
     println(\"{},{},{}\", t[0], t[1], t[2]); return 0; }"
    0 "1,2,3\n";
  expect_run_stdout "trailing match statement is the return value"
    "enum Pick { Have { x: i32 }, Lack } \
     fn pick_value(^e: Pick) -> i32 { \
     match e { Pick::Have { x } => { 7 }, \
     Pick::Lack => { -1 }, }; } \
     fn main() -> i32 { let a = Pick::Have { x: 7 }; \
     let b = Pick::Lack; \
     println(\"{},{}\", pick_value(^a), pick_value(^b)); \
     return 0; }"
    0 "7,-1\n";
  expect_run_stdout "trailing match statement with locals"
    "enum E { A, B } \
     fn f(x: i32) -> i32 { let e = E::B; \
     match e { E::A => { x + 1 }, E::B => { x + 2 }, }; } \
     fn main() -> i32 { println(\"{}\", f(40)); return 0; }"
    0 "42\n";
  expect_sla_error "reject plain arg to borrow param"
    "fn f(^a: [int; 2]) -> i32 { return a[0]; } \
     fn main() -> i32 { let a = [1, 2]; return f(a); }"
    "must be a borrow argument";
  expect_sla_error "reject borrow arg to plain param"
    "fn f(a: [int; 2]) -> i32 { return a[0]; } \
     fn main() -> i32 { let a = [1, 2]; return f(^a); }"
    "borrow argument passed to plain parameter";
  expect_sla_error "reject borrow literal arg"
    "fn f(^a: [int; 2]) -> i32 { return a[0]; } \
     fn main() -> i32 { return f(^[1, 2]); }"
    "must be a place";
  expect_sla_error "reject borrow index arg"
    "fn f(^a: [int; 2]) -> i32 { return a[0]; } \
     fn main() -> i32 { let a = [1, 2]; return f(^a[0]); }"
    "must be a place";
  expect_run "consume scalar param (unit 21 S2)"
    "fn f(^x: i32) -> i32 { return x + 1; } \
     fn main() -> i32 { let x = 1; return f(^x); }"
    2;
  expect_sla_error "reject consume scalar reuse (unit 21 S2)"
    "fn f(^x: i32) -> i32 { return x; } \
     fn main() -> i32 { let x = 1; let r = f(^x); return x + r; }"
    "moved";
  expect_sla_error "reject borrow expr outside call arg"
    "fn main() -> i32 { let a = [1, 2]; let b = ^a; return b[0]; }"
    "only supported as call arguments";
  expect_sla_error "reject borrow call result arg"
    "fn make() -> [int; 2] { return [1, 2]; } \
     fn f(^a: [int; 2]) -> i32 { return a[0]; } \
     fn main() -> i32 { return f(^make()); }"
    "must be a place";
  expect_sla_error "reject array return length mismatch"
    "fn make() -> [int; 3] { return [1, 2]; } \
     fn main() -> i32 { return 0; }"
    "return value has type";
  expect_sla_error "reject borrow arg type mismatch"
    "fn f(^a: [int; 3]) -> i32 { return a[0]; } \
     fn main() -> i32 { let a = [1, 2]; return f(^a); }"
    "expected";
  expect_sla_error "reject extern borrow param"
    "extern fn ext(^a: [int; 2]) -> i32; \
     fn main() -> i32 { return 0; }"
    "extern fn borrow parameters";
  expect_sla_error "reject array-returning main"
    "fn main() -> [int; 2] { return [1, 2]; }"
    "array-returning main";
  expect_run "ref array param (unit 21 S2)"
    "fn f(&a: [int; 2]) -> i32 { return a[0] + a[1]; } \
     fn main() -> i32 { let a = [1, 2]; return f(&a); }"
    3

let test_unit12 () =
  expect_run_stdout "closure scalar capture"
    "fn main() -> i32 { let offset = 5; \
     let add_offset = |x: int| x + offset; \
     println(\"{}\", add_offset(10)); return 0; }"
    0 "15\n";
  expect_run_stdout "closure capture sees later assignment"
    "fn main() -> i32 { let offset = 5; \
     let add_offset = |x: int| x + offset; offset = 7; \
     println(\"{}\", add_offset(10)); return 0; }"
    0 "17\n";
  expect_run_stdout "closure zero params and iife"
    "fn main() -> i32 { let answer = || 42; \
     println(\"{},{}\", answer(), (|x: int| x * 2)(21)); \
     return 0; }"
    0 "42,42\n";
  expect_run_stdout "closure bool result in loop"
    "fn main() -> i32 { let a = [3, 12, 7]; \
     let big = |x: int| x > 10; let found = -1; \
     for i in 0..3 { if big(a[i]) { found = i; } } \
     println(\"{}\", found); return 0; }"
    0 "1\n";
  expect_run_stdout "closure multi param"
    "fn main() -> i32 { let add = |left: int, right: int| left + right; \
     println(\"{}\", add(19, 23)); return 0; }"
    0 "42\n";
  expect_run_stdout "closure unannotated param"
    "fn main() -> i32 { let inc = |x| x + 1; \
     println(\"{}\", inc(41)); return 0; }"
    0 "42\n";
  expect_run_stdout "closure array capture"
    "fn main() -> i32 { let a = [1, 2, 3, 4]; \
     let dbl_at = |i: int| a[i] * 2; a[3] = 10; \
     println(\"{}\", dbl_at(3)); return 0; }"
    0 "20\n";
  expect_run_stdout "closure nested iife captures outer param"
    "fn main() -> i32 { \
     println(\"{}\", (|x: int| (|y: int| x + y)(5))(10)); \
     return 0; }"
    0 "15\n";
  expect_run_stdout "closure alias"
    "fn main() -> i32 { let f = |x: int| x + 1; let g = f; \
     println(\"{},{}\", f(1), g(41)); return 0; }"
    0 "2,42\n";
  expect_run_stdout "move closure let"
    "fn main() -> i32 { let f = ^|x: int| x + 1; \
     let g = ^|| 42; println(\"{},{}\", f(1), g()); return 0; }"
    0 "2,42\n";
  expect_run_stdout "closure calls closure"
    "fn main() -> i32 { let inc = |x: int| x + 1; \
     let twice = |x: int| inc(inc(x)); \
     println(\"{}\", twice(40)); return 0; }"
    0 "42\n";
  expect_run_stdout "closure param shadows capture"
    "fn main() -> i32 { let x = 100; let f = |x: int| x + 1; \
     println(\"{},{}\", f(1), x); return 0; }"
    0 "2,100\n";
  expect_run_stdout "closure string param and result"
    "fn main() -> i32 { let shout = |s: string| s + \"!\"; \
     println(\"{}\", shout(\"hi\")); return 0; }"
    0 "hi!\n";
  expect_run_stdout "closure unannotated string param"
    "fn main() -> i32 { let n = |s| len(s); \
     println(\"{}\", n(\"abcd\")); return 0; }"
    0 "4\n";
  expect_run_stdout "closure float"
    "fn main() -> i32 { let dbl = |x: f64| x * 2.0; \
     println(\"{}\", dbl(2.25)); return 0; }"
    0 "4.5\n";
  expect_run_stdout "closure void body"
    "fn main() -> i32 { let p = || println(\"hi\"); p(); \
     return 0; }"
    0 "hi\n";
  expect_run_stdout "closure assigns captured scalar"
    "fn main() -> i32 { let n = 0; \
     let set = |x: int| if x > 0 { n = x; n } else { n }; \
     println(\"{},{}\", set(5), n); return 0; }"
    0 "5,5\n";
  expect_run_stdout "closure in loop captures loop var"
    "fn main() -> i32 { let total = 0; \
     for i in 0..3 { let f = |x: int| x + i; \
     total = total + f(10); } \
     println(\"{}\", total); return 0; }"
    0 "33\n";
  expect_run_stdout "closure defined and called in fn"
    "fn compute() -> i32 { let base = 40; \
     let add = |x: int| x + base; return add(2); } \
     fn main() -> i32 { println(\"{}\", compute()); return 0; }"
    0 "42\n";
  expect_tests_pass "closure in test block"
    "fn main() -> i32 { return 0; } \
     @test \"closure\"() { let f = ^|| 42; \
     if f() != 42 { panic(1); }; };"
    1;
  expect_sla_error "reject closure as argument"
    "fn g(x: i32) -> i32 { return x; } \
     fn main() -> i32 { let f = |x: int| x; return g(f); }"
    "used as a value";
  expect_sla_error "reject closure literal as argument"
    "fn g(x: i32) -> i32 { return x; } \
     fn main() -> i32 { return g(|x: int| x); }"
    "may only appear as a let binding";
  expect_sla_error "reject closure return"
    "fn make() -> i32 { return |x: int| x; } \
     fn main() -> i32 { return 0; }"
    "may only appear as a let binding";
  expect_sla_error "reject bare closure value"
    "fn main() -> i32 { let f = |x: int| x; f; return 0; }"
    "used as a value";
  expect_sla_error "reject closure block body"
    "fn main() -> i32 { let f = |x: int| { x }; return f(1); }"
    "closure block bodies";
  expect_sla_error "reject closure aggregate param"
    "fn main() -> i32 { let f = |a: [int; 2]| a[0]; \
     return 0; }"
    "closure parameters are integer/bool/float/string";
  expect_sla_error "reject closure aggregate result"
    "fn main() -> i32 { let f = || [1, 2]; \
     let a = f(); return a[0]; }"
    "closure result of type";
  expect_sla_error "reject closure arity mismatch"
    "fn main() -> i32 { let f = |x: int| x; \
     return f(1, 2); }"
    "closure expects 1 arguments";
  expect_sla_error "reject closure reassignment"
    "fn main() -> i32 { let f = |x: int| x; \
     f = |x: int| x + 1; return f(1); }"
    "cannot assign to closure binding";
  expect_sla_error "reject closure in array literal"
    "fn main() -> i32 { let a = [|x: int| x]; return 0; }"
    "arrays of";
  expect_sla_error "reject closure annotation"
    "fn main() -> i32 { let f: i32 = |x: int| x; \
     return f(1); }"
    "cannot carry a type annotation";
  expect_sla_error "reject closure duplicate param"
    "fn main() -> i32 { let f = |x: int, x: int| x; \
     return f(1, 2); }"
    "duplicate closure parameter";
  expect_sla_error "reject closure result stored in field"
    "struct B { n: i32 } \
     fn main() -> i32 { let f = |x: int| x; \
     let b = B { n: f }; return b.n; }"
    "used as a value";
  expect_sla_error "reject closure binary operand"
    "fn main() -> i32 { let f = |x: int| x; \
     return f + 1; }"
    "used as a value"

(* ------------------------------------------------------------------ *)
(* Unit 13: generic fn/struct + Option (monomorphized)                *)
(* ------------------------------------------------------------------ *)

let test_unit13 () =
  expect_run_stdout "option match some none"
    "fn opt_or(opt: Option<int>, fallback: int) -> int { \
     let r = match opt { Some(v) => { v + 1 }, \
     None => { fallback }, }; return r; } \
     fn main() -> i32 { let a: Option<int> = Option::Some(41); \
     println(\"{}\", opt_or(a, -1)); \
     let b: Option<int> = Option::None; \
     println(\"{}\", opt_or(b, -1)); return 0; }"
    0 "42\n-1\n";
  expect_run_stdout "option predicates inferred"
    "fn main() -> i32 { let o = Some(5); \
     let n: Option<int> = None; \
     println(\"{},{}\", if o.is_some() { 1 } else { 0 }, \
     if n.is_none() { 1 } else { 0 }); return 0; }"
    0 "1,1\n";
  expect_run_stdout "option unwrap and unwrap_or"
    "fn main() -> i32 { let s: Option<i32> = Some(7); \
     let n: Option<i32> = None; \
     println(\"{},{},{}\", s.unwrap(), s.unwrap_or(9), \
     n.unwrap_or(9)); return 0; }"
    0 "7,7,9\n";
  expect_run_stdout "option none call forms"
    "fn main() -> i32 { let a: Option<i32> = None(); \
     let b: Option<i32> = Option::None(); \
     println(\"{},{}\", a.unwrap_or(3), b.unwrap_or(4)); \
     return 0; }"
    0 "3,4\n";
  expect_run_stdout "option match guard"
    "fn main() -> i32 { let a: Option<i32> = Option::Some(42); \
     let r = match a { Some(v) if v > 100 => { v }, \
     Some(v) => { v + 1 }, None => { -1 }, }; \
     println(\"{}\", r); return 0; }"
    0 "43\n";
  expect_run_stdout "option match void arms"
    "fn main() -> i32 { let a: Option<i32> = Option::Some(1); \
     match a { Some(v) => { println(\"{}\", v); }, \
     None => { println(\"none\"); }, }; return 0; }"
    0 "1\n";
  expect_run_stdout "option struct payload"
    "struct Payload { value: i32 } \
     fn main() -> i32 { \
     let s: Option<Payload> = Some(Payload { value: 11 }); \
     let n: Option<Payload> = None; \
     println(\"{},{}\", s.unwrap().value, \
     if n.is_none() { 1 } else { 0 }); return 0; }"
    0 "11,1\n";
  expect_run_stdout "option string payload"
    "fn main() -> i32 { let s: Option<string> = Some(\"hi\"); \
     let n: Option<string> = None; \
     println(\"{},{}\", s.unwrap(), n.unwrap_or(\"bye\")); \
     return 0; }"
    0 "hi,bye\n";
  expect_run_stdout "option bool payload"
    "fn main() -> i32 { let s: Option<bool> = Some(true); \
     println(\"{}\", if s.unwrap() { 1 } else { 0 }); \
     return 0; }"
    0 "1\n";
  expect_run_stdout "option return value"
    "fn find(x: i32) -> Option<i32> { \
     if x > 0 { return Some(x * 2); } return None; } \
     fn main() -> i32 { \
     println(\"{},{}\", find(21).unwrap_or(-1), \
     find(-1).unwrap_or(-1)); return 0; }"
    0 "42,-1\n";
  expect_run_stdout "option nested"
    "fn main() -> i32 { \
     let o: Option<Option<int>> = Some(Some(7)); \
     let r = match o { Some(inner) => { inner.unwrap_or(-2) }, \
     None => { -1 }, }; \
     println(\"{}\", r); return 0; }"
    0 "7\n";
  expect_run_stdout "option in struct field"
    "struct Wrap { o: Option<int> } \
     fn main() -> i32 { let w = Wrap { o: Some(5) }; \
     println(\"{}\", w.o.unwrap_or(-1)); return 0; }"
    0 "5\n";
  expect_run_stdout "option reassignment"
    "fn main() -> i32 { let o: Option<int> = Some(1); \
     o = None; println(\"{}\", o.unwrap_or(9)); return 0; }"
    0 "9\n";
  expect_run_stdout "option map and_then unwrap_or_else"
    "fn main() -> i32 { let s: Option<i32> = Some(4); \
     let m: Option<i32> = s.map(|value: i32| value + 3); \
     let c: Option<i32> = s.and_then(|value: i32| Some(value + 6)); \
     let n: Option<i32> = None; \
     let skipped: Option<i32> = n.and_then(|value: i32| Some(value + 1)); \
     println(\"{},{},{},{}\", m.unwrap(), c.unwrap(), \
     if skipped.is_none() { 1 } else { 0 }, \
     n.unwrap_or_else(|| 9)); return 0; }"
    0 "7,10,1,9\n";
  expect_run_stdout "option map none stays none"
    "fn main() -> i32 { let n: Option<i32> = None; \
     let m = n.map(|value: i32| value + 3); \
     println(\"{}\", if m.is_none() { 1 } else { 0 }); \
     return 0; }"
    0 "1\n";
  expect_test_panic "option unwrap none panics 17"
    "fn main() -> i32 { return 0; } \
     @test \"unwrap none\"() { let n: Option<i32> = None; \
     if n.unwrap() != 0 { panic(1); }; };"
    17;
  expect_tests_pass "option referee direct tests"
    "@test \"direct\"() { let some: Option<i32> = Some(7); \
     let none: Option<i32> = None; \
     if !some.is_some() { panic(31201); }; \
     if some.is_none() { panic(31202); }; \
     if none.is_some() { panic(31203); }; \
     if !none.is_none() { panic(31204); }; \
     if some.unwrap() != 7 { panic(31205); }; \
     if some.unwrap_or(9) != 7 { panic(31206); }; \
     if none.unwrap_or(9) != 9 { panic(31207); }; }; \
     @test \"assoc\"() { let a: Option<i32> = Option::Some(42); \
     let b: Option<i32> = Option::None; \
     let c: Option<i32> = None; \
     if a.unwrap() != 42 { panic(31211); }; \
     if !b.is_none() { panic(31212); }; \
     if !c.is_none() { panic(31213); }; \
     if b.unwrap_or(5) != 5 { panic(31214); }; };"
    2;
  expect_run_stdout "generic fn explicit"
    "fn id<T>(x: T) -> T { return x; } \
     fn main() -> i32 { \
     println(\"{},{},{}\", id<int>(5), id<bool>(true), id<int>(7)); \
     return 0; }"
    0 "5,true,7\n";
  expect_run_stdout "generic fn inferred"
    "fn id<T>(x: T) -> T { return x; } \
     fn main() -> i32 { \
     println(\"{},{}\", id(7), if id(true) { 1 } else { 0 }); \
     return 0; }"
    0 "7,1\n";
  expect_run_stdout "generic fn two params"
    "fn first<T, U>(a: T, b: U) -> T { return a; } \
     fn main() -> i32 { \
     println(\"{},{}\", first(3, true), first<int, bool>(9, false)); \
     return 0; }"
    0 "3,9\n";
  expect_run_stdout "generic fn option param"
    "fn unwrap_or<T>(o: Option<T>, d: T) -> T { \
     let r = match o { Some(v) => { v }, None => { d }, }; \
     return r; } \
     fn main() -> i32 { \
     println(\"{},{}\", unwrap_or(Some(5), 9), \
     unwrap_or(None, 9)); return 0; }"
    0 "5,9\n";
  expect_run_stdout "generic fn option return"
    "fn some_of<T>(x: T) -> Option<T> { return Some(x); } \
     fn main() -> i32 { \
     println(\"{}\", some_of(41).unwrap_or(-1) + 1); return 0; }"
    0 "42\n";
  expect_run_stdout "generic fn recursion"
    "fn count<T>(x: T, n: i32) -> i32 { \
     if n <= 0 { return 0; } return count(x, n - 1) + 1; } \
     fn main() -> i32 { println(\"{}\", count(true, 5)); \
     return 0; }"
    0 "5\n";
  expect_run_stdout "generic fn nested generic call"
    "fn id<T>(x: T) -> T { return x; } \
     fn wrap<T>(x: T) -> T { return id(x); } \
     fn main() -> i32 { println(\"{}\", wrap(42)); return 0; }"
    0 "42\n";
  expect_run_stdout "generic fn string"
    "fn id<T>(x: T) -> T { return x; } \
     fn main() -> i32 { println(\"{}\", id<string>(\"hi\")); \
     return 0; }"
    0 "hi\n";
  expect_run_stdout "generic struct box"
    "struct Box<T> { v: T } \
     fn main() -> i32 { let a = Box<int> { v: 5 }; \
     let b = Box<bool> { v: true }; \
     println(\"{},{}\", a.v, if b.v { 1 } else { 0 }); \
     return 0; }"
    0 "5,1\n";
  expect_run_stdout "generic struct field write"
    "struct Box<T> { v: T } \
     fn main() -> i32 { let a = Box<int> { v: 5 }; \
     a.v = 6; println(\"{}\", a.v); return 0; }"
    0 "6\n";
  expect_run_stdout "generic struct two params"
    "struct Pair<T, U> { a: T, b: U } \
     fn main() -> i32 { let p = Pair<int, bool> { a: 3, b: true }; \
     println(\"{},{}\", p.a, if p.b { 1 } else { 0 }); \
     return 0; }"
    0 "3,1\n";
  expect_run_stdout "generic struct option field"
    "struct Holder<T> { v: Option<T> } \
     fn main() -> i32 { let h = Holder<int> { v: Some(3) }; \
     println(\"{}\", h.v.unwrap_or(-1)); return 0; }"
    0 "3\n";
  expect_run_stdout "generic fn generic struct param"
    "struct Box<T> { v: T } \
     fn get<T>(b: Box<T>) -> T { return b.v; } \
     fn main() -> i32 { \
     println(\"{}\", get(Box<int> { v: 42 })); return 0; }"
    0 "42\n";
  expect_run_stdout "user generic struct named Option"
    "struct Option<T> { has_value: bool, value: T } \
     fn some_int(v: int) -> Option<int> { \
     let opt = Option<int> { has_value: true, value: v }; \
     return opt; } \
     fn none_int() -> Option<int> { \
     let opt = Option<int> { has_value: false, value: 0 }; \
     return opt; } \
     fn unwrap_or(opt: Option<int>, fallback: int) -> int { \
     if opt.has_value { let v = opt.value; return v; } \
     else { return fallback; }; } \
     fn main() -> i32 { \
     println(\"{},{}\", unwrap_or(some_int(42), 0), \
     unwrap_or(none_int(), 99)); return 0; }"
    0 "42,99\n";
  expect_sla_error "reject Result type"
    "fn main() -> i32 { let r: Result<i32, i32> = Some(1); \
     return 0; }"
    "Option value was expected";
  expect_sla_error "reject Ok constructor"
    "fn main() -> i32 { let r = Ok(1); return 0; }"
    "cannot infer the error type";
  expect_sla_error "reject None without annotation"
    "fn main() -> i32 { let n = None; return 0; }"
    "cannot infer the payload type of None";
  expect_sla_error "reject Some arity"
    "fn main() -> i32 { let o = Some(1, 2); return 0; }"
    "Some takes exactly one argument";
  expect_sla_error "reject Option bogus constructor"
    "fn main() -> i32 { let o: Option<int> = Option::Bogus(1); \
     return 0; }"
    "Option has no constructor";
  expect_sla_error "reject generic fn targ arity"
    "fn id<T>(x: T) -> T { return x; } \
     fn main() -> i32 { return id<int, bool>(5); }"
    "takes 1 type argument";
  expect_sla_error "reject generic fn uninferred targ"
    "fn zero<T>() -> i32 { return 0; } \
     fn main() -> i32 { return zero(); }"
    "cannot infer type argument";
  expect_sla_error "reject generic struct without targs"
    "struct Box<T> { v: T } \
     fn main() -> i32 { let a = Box { v: 5 }; return a.v; }"
    "needs type arguments";
  expect_sla_error "reject plain struct with targs"
    "struct P { v: i32 } \
     fn main() -> i32 { let a: P<int> = P { v: 5 }; return a.v; }"
    "is not generic";
  expect_sla_error "reject Option unknown method"
    "fn main() -> i32 { let o: Option<int> = Some(1); \
     return o.expect(\"x\"); }"
    "Option has no method";
  expect_sla_error "reject map non-closure"
    "fn main() -> i32 { let o: Option<int> = Some(1); \
     let m = o.map(3); return 0; }"
    "must be a closure literal";
  expect_sla_error "reject and_then non-option result"
    "fn main() -> i32 { let o: Option<int> = Some(1); \
     let m = o.and_then(|v: int| v + 1); return 0; }"
    "must return an Option";
  expect_sla_error "reject generic enum"
    "enum E<T> { A(T), B } fn main() -> i32 { return 0; }"
    "generic enums";
  expect_sla_error "reject generic impl"
    "struct Box<T> { v: T } \
     impl Box<T> { fn get(self) -> i32 { return 0; } } \
     fn main() -> i32 { return 0; }"
    "generic impls";
  expect_sla_error "reject uninstantiated generic fn undefined var"
    "fn f<T>(x: T) -> T { return y; } \
     fn main() -> i32 { return 0; }"
    "undefined variable 'y'";
  expect_run "Option vec payload (unit 19)"
    "fn main() -> i32 { let o: Option<Vec<i32>> = None; \
     match o { Some(v) => { return 1; }, None => {} }; \
     let v: Vec<i32> = Vec::new(); v.push(4); \
     let o2: Option<Vec<i32>> = Some(v); \
     match o2 { Some(w) => { if w.len() != 1 { return 2; }; \
     if w[0] != 4 { return 3; }; }, None => { return 4; } }; \
     return 7; }"
    7;
  expect_sla_error "reject Some pattern on enum"
    "enum E { A(i32), B } \
     fn main() -> i32 { let e = E::A(1); \
     let r = match e { Some(v) => { v }, _ => { 0 }, }; \
     return r; }"
    "Option pattern on a scrutinee";
  expect_sla_error "reject duplicate type parameter"
    "fn f<T, T>(x: T) -> T { return x; } \
     fn main() -> i32 { return 0; }"
    "duplicate type parameter";
  expect_sla_error "reject generic call aggregate mismatch"
    "struct Box<T> { v: T } \
     fn id<T>(x: T) -> T { return x; } \
     fn main() -> i32 { \
     let b = id<Box<int>>(5); return b.v; }"
    "struct/enum value"

(* Unit 14: Result (monomorphized)                                     *)
(* ------------------------------------------------------------------ *)

let test_unit14 () =
  expect_run_stdout "result basic 192"
    "fn div(a: i32, b: i32) -> Result<int, int> { \
     if b == 0 { return Err(0 - 1); }; \
     return Ok(a / b); } \
     fn main() -> i32 { let v = 0; \
     if div(7, 2).is_ok() { v = div(7, 2).unwrap(); }; \
     let e = div(7, 0).is_ok(); \
     println(\"{},{}\", v, e); return 0; }"
    0 "3,false\n";
  expect_run_stdout "result or 267"
    "fn div(a: i32, b: i32) -> Result<int, int> { \
     if b == 0 { return Err(0 - 1); }; \
     return Ok(a / b); } \
     fn main() -> i32 { \
     println(\"{},{},{}\", div(7, 2).unwrap_or(9), \
     div(7, 0).unwrap_or(9), \
     if div(7, 0).is_err() { 1 } else { 0 }); return 0; }"
    0 "3,9,1\n";
  expect_tests_pass "result referee direct tests"
    "@test \"direct\"() { let ok: Result<i32, i32> = Ok(11); \
     let err: Result<i32, i32> = Err(5); \
     if !ok.is_ok() { panic(31301); }; \
     if ok.is_err() { panic(31302); }; \
     if err.is_ok() { panic(31303); }; \
     if !err.is_err() { panic(31304); }; \
     if ok.unwrap() != 11 { panic(31305); }; \
     if ok.unwrap_or(3) != 11 { panic(31306); }; \
     if err.unwrap_or(3) != 3 { panic(31307); }; };"
    1;
  expect_run_stdout "result match ok err"
    "fn classify(r: Result<int, int>) -> int { \
     let v = match r { Ok(x) => { x + 1 }, \
     Err(e) => { 0 - e }, }; return v; } \
     fn main() -> i32 { \
     println(\"{},{}\", classify(Ok(41)), classify(Err(7))); \
     return 0; }"
    0 "42,-7\n";
  expect_run_stdout "result assoc constructors"
    "fn main() -> i32 { let a: Result<i32, i32> = Result::Ok(42); \
     let b: Result<i32, i32> = Result::Err(3); \
     println(\"{},{}\", a.unwrap(), b.unwrap_or(5)); \
     return 0; }"
    0 "42,5\n";
  expect_run_stdout "result match assoc patterns"
    "fn main() -> i32 { let a: Result<i32, i32> = Err(9); \
     let r = match a { Result::Ok(v) => { v }, \
     Result::Err(e) => { e * 2 }, }; \
     println(\"{}\", r); return 0; }"
    0 "18\n";
  expect_run_stdout "result struct payload"
    "struct Payload { value: i32 } \
     fn main() -> i32 { \
     let s: Result<Payload, i32> = Ok(Payload { value: 11 }); \
     let e: Result<Payload, i32> = Err(2); \
     println(\"{},{}\", s.unwrap().value, \
     if e.is_err() { 1 } else { 0 }); return 0; }"
    0 "11,1\n";
  expect_run_stdout "result string payload"
    "fn main() -> i32 { let s: Result<string, i32> = Ok(\"hi\"); \
     let e: Result<string, i32> = Err(1); \
     println(\"{},{}\", s.unwrap(), e.unwrap_or(\"bye\")); \
     return 0; }"
    0 "hi,bye\n";
  expect_run_stdout "result reassignment"
    "fn main() -> i32 { let r: Result<int, int> = Ok(1); \
     r = Err(4); println(\"{}\", r.unwrap_or(9)); return 0; }"
    0 "9\n";
  expect_run_stdout "result in struct field"
    "struct Wrap { r: Result<int, int> } \
     fn main() -> i32 { let w = Wrap { r: Ok(5) }; \
     println(\"{}\", w.r.unwrap_or(-1)); return 0; }"
    0 "5\n";
  expect_run_stdout "result nested in option"
    "fn main() -> i32 { \
     let o: Option<Result<int, int>> = Some(Err(6)); \
     let r = match o { Some(inner) => { inner.unwrap_or(-2) }, \
     None => { -1 }, }; \
     println(\"{}\", r); return 0; }"
    0 "-2\n";
  expect_test_panic "result unwrap err panics 17"
    "fn main() -> i32 { return 0; } \
     @test \"unwrap err\"() { let e: Result<i32, i32> = Err(3); \
     if e.unwrap() != 0 { panic(1); }; };"
    17;
  expect_sla_error "reject unannotated Ok"
    "fn main() -> i32 { let r = Ok(1); return r.unwrap(); }"
    "cannot infer the error type";
  expect_sla_error "reject Ok where int expected"
    "fn main() -> i32 { let x: i32 = Ok(1); return x; }"
    "a Result value was expected";
  expect_sla_error "reject Result map method"
    "fn main() -> i32 { let r: Result<i32, i32> = Ok(1); \
     let m = r.map(|v: i32| v + 1); return m.unwrap(); }"
    "Result has no method";
  expect_sla_error "reject Result arity"
    "fn main() -> i32 { let r: Result<int> = Ok(1); return 0; }"
    "exactly two type arguments";
  expect_sla_error "reject Ok pattern on enum"
    "enum E { A(i32), B } \
     fn main() -> i32 { let e = E::A(1); \
     let r = match e { Ok(v) => { v }, _ => { 0 }, }; \
     return r; }"
    "Result pattern on a scrutinee"

(* Unit 16: integer literals past i32 range take i64 (the
   referee reads literals as i64 and its typesEqual treats
   integer widths as interchangeable, so an i32-annotated
   slot accepts and truncates; narrower expectations and
   suffixed overflow still reject loudly, as does a value
   past i64). *)
let test_unit16 () =
  expect_run_stdout "big literal shift 33"
    "fn main() -> i32 { println(\"{}\", 1 << 33); return 0; }"
    0 "8589934592\n";
  expect_run_stdout "big literal add past i32"
    "fn main() -> i32 { println(\"{}\", 2147483647 + 1); return 0; }"
    0 "2147483648\n";
  expect_run_stdout "big literal i32 annotated truncates"
    "fn main() -> i32 { let x: i32 = 2147483648; \
     println(\"{}\", x); return 0; }"
    0 "-2147483648\n";
  expect_run_stdout "big literal negative i64"
    "fn main() -> i32 { println(\"{}\", -2147483649); return 0; }"
    0 "-2147483649\n";
  expect_run_stdout "big literal hex"
    "fn main() -> i32 { println(\"{}\", 0x80000000); return 0; }"
    0 "2147483648\n";
  expect_sla_error "reject suffixed i32 overflow"
    "fn main() -> i32 { let x = 2147483648i32; return 0; }"
    "does not fit in i32";
  expect_sla_error "reject literal past i64"
    "fn main() -> i32 { let x = 99999999999999999999999; return 0; }"
    "is out of range";
  expect_sla_error "reject i8 expectation overflow"
    "fn main() -> i32 { let x: i8 = 200; return 0; }"
    "does not fit in i8"

let test_unit17 () =
  expect_run "bit compound assign or and"
    "fn main() -> i32 { let x: i32 = 10; x += 5; x -= 3; x *= 2; \
     x /= 4; x %= 5; x |= 2; if x != 3 { panic(3106); }; \
     x &= 1; return x; }"
    1;
  expect_run "bit compound assign places"
    "fn main() -> i32 { let a = [8, 0]; a[0] |= 3; a[0] &= 9; \
     return a[0]; }"
    9;
  expect_sla_error "reject float bit compound assign"
    "fn main() -> i32 { let x: f64 = 1.5; x |= 2; return 0; }"
    "bitwise operations need integer operands";
  expect_sla_error "reject bool bit compound assign"
    "fn main() -> i32 { let b = true; b |= false; return 0; }"
    "compound assignment needs an integer or float";
  expect_run "chain assign two targets"
    "fn main() -> i32 { let a = 0; let b = 0; a = b = 5; \
     return a * 10 + b; }"
    55;
  expect_run "chain assign three targets"
    "fn main() -> i32 { let a = 0; let b = 0; let c = 0; \
     a = b = c = 9; return a * 100 + b * 10 + c; }"
    999;
  expect_run "chain assign evaluates value once"
    "fn main() -> i32 { let a = 0; let b = 0; a = b = b + 1; \
     return a * 10 + b; }"
    11;
  expect_run "chain assign index target"
    "fn main() -> i32 { let a = [0, 0]; let b = 0; a[0] = b = 7; \
     return a[0] * 10 + b; }"
    77;
  expect_sla_error "reject chain assign non-place target"
    "fn main() -> i32 { let a = 0; a = 5 = 3; return a; }"
    "assignment target must be";
  expect_sla_error "reject chain assign compound op"
    "fn main() -> i32 { let a = 0; let b = 0; a = b += 1; return a; }"
    "expected ';'";
  expect_run "string array elements"
    "fn main() -> i32 { let f = [\"ab\", \"cd\"]; \
     let r = 0; if str_eq(f[0], \"ab\") { r = 1; }; \
     if str_eq(f[1], \"cd\") { r = r + 10; }; \
     return r * 10 + len(f); }"
    112;
  expect_run "string array element assign"
    "fn main() -> i32 { let f = [\"ab\", \"cd\"]; f[1] = \"xyz\"; \
     let r = 0; if str_eq(f[1], \"xyz\") { r = 1; }; \
     if str_eq(f[0], \"ab\") { r = r + 2; }; return r; }"
    3;
  expect_run "string array from vars"
    "fn main() -> i32 { let a = \"he\"; let f = [a, \"llo\"]; \
     let r = 0; if str_eq(f[0], \"he\") { r = 1; }; \
     if str_eq(f[1], \"llo\") { r = r + 2; }; return r; }"
    3;
  expect_run "string array copy"
    "fn main() -> i32 { let f = [\"ab\", \"cd\"]; let g = f; \
     g[0] = \"zz\"; let r = 0; \
     if str_eq(f[0], \"ab\") { r = 1; }; \
     if str_eq(g[0], \"zz\") { r = r + 2; }; return r; }"
    3;
  expect_run "string array oob read empty"
    "fn main() -> i32 { let f = [\"ab\", \"cd\"]; \
     let r = 0; if str_eq(f[5], \"\") { r = 1; }; return r; }"
    1;
  (* unit 20 slice C: Vec<string> ptr+len pair elements. *)
  expect_run "vec string pop remove eq (unit 20 slice C)"
    "fn main() -> i32 { let v: Vec<string> = Vec::new(); \
     v.push(\"aa\"); v.push(\"bb\"); v.push(\"cc\"); \
     let x: string = v.pop().unwrap(); \
     if !str_eq(x, \"cc\") { return 2; }; \
     let y: string = v.remove(0); \
     if !str_eq(y, \"aa\") { return 3; }; \
     if !str_eq(v[0], \"bb\") { return 4; }; \
     let w: Vec<string> = Vec::new(); w.push(\"bb\"); \
     if v == w { return 42; }; return 5; }"
    42;
  expect_run "vec string index write and copy isolation (unit 20 slice C)"
    "fn main() -> i32 { let v: Vec<string> = Vec::new(); \
     v.push(\"ab\"); v.push(\"cd\"); let w = v; w[0] = \"zz\"; \
     let r = 0; if str_eq(v[0], \"ab\") { r = 1; }; \
     if str_eq(w[0], \"zz\") { r = r + 2; }; \
     if str_eq(w[1], \"cd\") { r = r + 4; }; return r; }"
    7;
  (* unit 20 slice C fix: a push moves an owned String
     binding into the container; pushing the same binding
     twice is UseAfterMove (referee
     test_error_push_element_reuse). *)
  expect_sla_error "reject vec string push reuse (unit 20 slice C)"
    "fn bad(x: string) -> i32 { let v: Vec<string> = Vec::new(); \
     v.push(x); v.push(x); return len(v) as i32; } \
     fn main() -> i32 { return bad(format(\"ab\")); }"
    "UseAfterMove";
  expect_run "vec string push owned binding once (unit 20 slice C)"
    "fn main() -> i32 { let v: Vec<string> = Vec::new(); \
     let s = format(\"ab\"); v.push(s); \
     if str_eq(v[0], \"ab\") { return 42; }; return 1; }"
    42;
  expect_run "vec string struct field (unit 20 slice C)"
    "struct Bag { items: Vec<string> } \
     fn main() -> i32 { let b: Bag = Bag { items: Vec::new() }; \
     b.items.push(\"xy\"); let s: string = b.items[0]; \
     if str_eq(s, \"xy\") { return 42; }; return 1; }"
    42;
  (* unit 17: top-level const arrays (demo 136). *)
  expect_run "top const array cross fn"
    "const SCORES: [i32; 3] = [10, 20, 30]; \
     fn total() -> i32 { return SCORES[0] + SCORES[1] + SCORES[2] \
     + len(SCORES); } \
     fn main() -> i32 { return total(); }"
    63;
  expect_run "top const array copy mutable"
    "const A: [i32; 2] = [7, 8]; \
     fn main() -> i32 { let b = A; b[0] = 1; \
     return A[0] * 100 + b[0] * 10 + b[1]; }"
    718;
  expect_run "top const array repeat and exprs"
    "const K: i32 = 5; const A: [i32; 3] = [K + 1; 3]; \
     fn main() -> i32 { return A[0] + A[2] + len(A); }"
    15;
  expect_run "top const string array"
    "const W: [string; 2] = [\"ab\", \"cd\"]; \
     fn main() -> i32 { let r = 0; \
     if str_eq(W[1], \"cd\") { r = 1; }; return r + len(W); }"
    3;
  expect_sla_error "reject const array element assign"
    "const A: [i32; 2] = [1, 2]; \
     fn main() -> i32 { A[0] = 9; return A[0]; }"
    "cannot assign to const";
  expect_sla_error "reject const array length mismatch"
    "const A: [i32; 3] = [1, 2]; fn main() -> i32 { return A[0]; }"
    "element(s)";
  expect_run "string relational literals"
    "fn main() -> i32 { let r = 0; \
     if \"ab\" < \"abc\" { r = r + 1; }; \
     if \"abc\" > \"ab\" { r = r + 2; }; \
     if \"x\" < \"y\" { r = r + 4; }; \
     if \"y\" > \"x\" { r = r + 8; }; return r; }"
    15;
  expect_run "string relational equal and bounds"
    "fn main() -> i32 { let r = 0; \
     if \"ab\" < \"ab\" { r = r + 100; }; \
     if \"ab\" <= \"ab\" { r = r + 1; }; \
     if \"ab\" >= \"ab\" { r = r + 2; }; \
     if \"b\" >= \"a\" { r = r + 4; }; \
     if \"a\" <= \"b\" { r = r + 8; }; return r; }"
    15;
  expect_run "string relational vars"
    "fn main() -> i32 { let s = \"mid\"; let r = 0; \
     if s > \"abc\" { r = r + 1; }; \
     if s < \"zzz\" { r = r + 2; }; \
     if s <= \"mid\" { r = r + 4; }; \
     if s >= \"mid\" { r = r + 8; }; return r; }"
    15;
  expect_run "string relational empty prefix"
    "fn main() -> i32 { let r = 0; \
     if \"\" < \"a\" { r = r + 1; }; \
     if \"a\" > \"\" { r = r + 2; }; \
     if \"\" <= \"\" { r = r + 4; }; return r; }"
    7;
  expect_sla_error "reject string relational eq operator"
    "fn main() -> i32 { if \"ab\" == \"ab\" { return 1; }; return 0; }"
    "str_eq";
  expect_sla_error "reject string compare non-string"
    "fn main() -> i32 { if \"ab\" < 3 { return 1; }; return 0; }"
    "non-string"

let test_unit18 () =
  expect_sla_error "reject unsigned ge zero"
    "fn f(n: u64) -> bool { return n >= 0; } fn main() -> i32 { return 0; }"
    "unsigned zero comparison is always true";
  expect_sla_error "reject unsigned lt zero"
    "fn f(n: u64) -> bool { return n < 0; } fn main() -> i32 { return 0; }"
    "unsigned zero comparison is always false";
  expect_sla_error "reject unsigned gt zero flipped"
    "fn f(n: u64) -> bool { return 0 > n; } fn main() -> i32 { return 0; }"
    "unsigned zero comparison is always false";
  expect_run "unsigned zero eq legal"
    "fn main() -> i32 { let n: u64 = 5; let r = 0; \
     if n == 0 { r = 1; }; if n > 0 { r = r + 2; }; return r; }"
    2;
  expect_sla_error "reject redeclaration same scope"
    "fn main() -> i32 { let v = 1; let v = 2; return v; }"
    "redeclaration of 'v' in the same scope";
  expect_sla_error "reject duplicate parameter"
    "fn f(v: i32, v: i32) -> i32 { return v; } fn main() -> i32 { return f(1, 2); }"
    "duplicate parameter 'v'";
  expect_sla_error "reject const redeclares function"
    "fn g() -> i32 { return 1; } const g: i32 = 2; fn main() -> i32 { return g(); }"
    "redeclares function";
  expect_run "legal shadowing nested"
    "fn main() -> i32 { let v = 1; let r = 0; \
     if v == 1 { let v = 10; r = v; }; return r + v; }"
    11;
  expect_sla_error "reject generic overload mix"
    "fn pick<T>(x: T) -> i32 { return 1; } \
     fn pick(x: i32) -> i32 { return 2; } fn main() -> i32 { return pick(3); }"
    "generic overload conflict for 'pick'";
  expect_run "generic only legal"
    "fn pick<T>(x: T) -> i32 { return 1; } \
     fn main() -> i32 { if pick(7) != 1 { return 1; }; \
     if pick<int>(9) != 1 { return 2; }; return 7; }"
    7;
  expect_sla_error "reject string let move use after"
    "fn main() -> i32 { let v = format(\"hello\"); let b = v; \
     return len(v); }"
    "error.UseAfterMove";
  expect_sla_error "reject string by-value arg use after"
    "fn take(s: String) -> u64 { return len(s); } \
     fn main() -> i32 { let v = format(\"abc\"); let a = take(v); \
     return len(v); }"
    "error.UseAfterMove";
  expect_run "string borrow reads legal"
    "fn main() -> i32 { let v = format(\"hello\"); \
     if len(v) != 5 { return 1; }; let w = v + \"!\"; \
     if len(w) != 6 { return 3; }; if len(v) != 5 { return 4; }; return 7; }"
    7;
  expect_run "string explicit copy legal"
    "fn take(s: String) -> u64 { return len(s); } \
     fn main() -> i32 { let v = format(\"abc\"); let c = format(\"{}\", v); \
     if take(v) != 3 { return 1; }; if take(c) != 3 { return 2; }; return 7; }"
    7;
  expect_run "string branch move merge legal"
    "fn take(s: String) -> u64 { return len(s); } \
     fn f(s: String, c: bool) -> u64 { \
     if c { let a = take(s); return a; } else { return take(s); }; } \
     fn main() -> i32 { if f(format(\"abcd\"), true) != 4 { return 1; }; \
     if f(format(\"abcd\"), false) != 4 { return 2; }; return 7; }"
    7;
  expect_sla_error "reject string move both branches then use"
    "fn take(s: String) -> u64 { return len(s); } \
     fn f(s: String, c: bool) -> u64 { \
     if c { let a = take(s); } else { let b = take(s); }; return take(s); } \
     fn main() -> i32 { return f(format(\"abcd\"), true); }"
    "error.UseAfterMove"

(* Unit 19: Vec fields, Vec len/clone/remove, aggregate clone        *)
(* ------------------------------------------------------------------ *)

let test_unit19 () =
  expect_run "vec field copy independence"
    "struct Bag { xs: Vec<i32>, n: i32 } \
     fn main() -> i32 { let b = Bag { xs: Vec::new(), n: 7 }; \
     b.xs.push(10); b.xs.push(20); b.xs.push(30); \
     b.xs[1] = 5; \
     if b.xs[0] + b.xs[1] + b.xs[2] != 45 { return 1; }; \
     let c = b; c.xs.push(40); \
     if len(b.xs) != 3 { return 2; }; \
     if len(c.xs) != 4 { return 3; }; \
     if c.xs[3] != 40 { return 4; }; \
     if c.n != 7 { return 5; }; return 7; }"
    7;
  expect_run "vec field by-value return and nested field"
    "struct Bag { xs: Vec<i32> } struct Wrap { bag: Bag } \
     fn take(b: Bag) -> Vec<i32> { return b.xs; } \
     fn main() -> i32 { let b = Bag { xs: Vec::new() }; \
     b.xs.push(1); b.xs.push(2); \
     let v = take(b); v.push(9); \
     if len(b.xs) != 2 { return 1; }; \
     if len(v) != 3 { return 2; }; \
     let w = Wrap { bag: Bag { xs: Vec::new() } }; \
     w.bag.xs.push(11); w.bag.xs.push(22); \
     if w.bag.xs[0] + w.bag.xs[1] != 33 { return 3; }; return 7; }"
    7;
  expect_run "vec field reassign and vec of vec field"
    "struct Nest { rows: Vec<Vec<i32>> } struct Bag { xs: Vec<i32> } \
     fn main() -> i32 { let b = Bag { xs: Vec::new() }; \
     b.xs.push(1); b.xs.push(2); b.xs = Vec::new(); \
     if len(b.xs) != 0 { return 1; }; \
     b.xs.push(9); if b.xs[0] != 9 { return 2; }; \
     let n = Nest { rows: Vec::new() }; \
     n.rows.push(Vec::new()); \
     n.rows[0].push(5); n.rows[0].push(6); \
     if n.rows[0][0] + n.rows[0][1] != 11 { return 3; }; return 7; }"
    7;
  expect_run "vec of struct field access"
    "struct Bag { xs: Vec<i32>, n: i32 } \
     fn main() -> i32 { let bs: Vec<Bag> = Vec::new(); \
     bs.push(Bag { xs: Vec::new(), n: 2 }); \
     bs[0].xs.push(3); bs[0].xs.push(4); \
     if bs[0].xs[0] + bs[0].xs[1] != 7 { return 1; }; \
     if bs[0].n != 2 { return 2; }; return 7; }"
    7;
  expect_run "vec len method and clone independence"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(10); v.push(20); v.push(30); \
     if v.len() != 3 { return 1; }; \
     if len(v) != 3 { return 2; }; \
     let w = v.clone(); w.push(40); w[0] = 99; \
     if v.len() != 3 { return 3; }; \
     if v[0] != 10 { return 4; }; \
     if w.len() != 4 { return 5; }; \
     if v.clone().len() != 3 { return 6; }; return 7; }"
    7;
  expect_run "vec field len and clone"
    "struct Bag { xs: Vec<i32> } \
     fn main() -> i32 { let b = Bag { xs: Vec::new() }; \
     b.xs.push(5); b.xs.push(6); \
     if b.xs.len() != 2 { return 1; }; \
     let c = b.xs.clone(); c.push(7); \
     if b.xs.len() != 2 { return 2; }; \
     if c[0] + c[1] + c[2] != 18 { return 3; }; return 7; }"
    7;
  expect_run "vec nested clone deep copy"
    "fn main() -> i32 { let m: Vec<Vec<i32>> = Vec::new(); \
     let inner: Vec<i32> = Vec::new(); \
     inner.push(1); inner.push(2); m.push(inner); \
     let m2 = m.clone(); m2[0].push(3); \
     if m[0].len() != 2 { return 1; }; \
     if m2[0].len() != 3 { return 2; }; \
     if m2[0][2] != 3 { return 3; }; \
     let e: Vec<i32> = Vec::new(); \
     let e2 = e.clone(); e2.push(42); \
     if e.len() != 0 { return 4; }; \
     if e2[0] != 42 { return 5; }; return 7; }"
    7;
  expect_run "struct clone deep copy"
    "struct Bag { xs: Vec<i32>, n: i32 } \
     struct Outer { b: Bag, ys: Vec<i32> } \
     fn main() -> i32 { let b = Bag { xs: Vec::new(), n: 7 }; \
     b.xs.push(5); b.xs.push(6); \
     let c = b.clone(); c.xs.push(9); c.xs[0] = 99; \
     if c.n != 7 { return 1; }; \
     if b.xs.len() != 2 { return 2; }; \
     if b.xs[0] != 5 { return 3; }; \
     let o = Outer { b: Bag { xs: Vec::new(), n: 1 }, ys: Vec::new() }; \
     o.b.xs.push(11); o.ys.push(22); \
     let o2 = o.clone(); o2.b.xs.push(12); o2.ys.push(23); \
     if o.b.xs.len() != 1 { return 4; }; \
     if o.ys.len() != 1 { return 5; }; \
     if o2.b.xs.len() != 2 { return 6; }; return 7; }"
    7;
  expect_run "enum clone deep copy"
    "enum Shape { Dot, List(Vec<i32>), Pair(i32, Vec<i32>) } \
     fn main() -> i32 { let vs: Vec<i32> = Vec::new(); \
     vs.push(3); vs.push(4); \
     let s = Shape::List(vs); let s2 = s.clone(); \
     match s2 { Shape::List(w) => { w.push(5); \
     if w.len() != 3 { return 1; }; }, _ => { return 2; } }; \
     match s { Shape::List(w) => { \
     if w.len() != 2 { return 3; }; }, _ => { return 4; } }; \
     let d = Shape::Dot; let d2 = d.clone(); \
     match d2 { Shape::Dot => {}, _ => { return 5; } }; \
     let p = Shape::Pair(8, vs); let p2 = p.clone(); \
     match p2 { Shape::Pair(k, w) => { \
     if k != 8 { return 6; }; w.push(6); \
     if w.len() != 3 { return 7; }; }, _ => { return 8; } }; \
     match p { Shape::Pair(k, w) => { \
     if w.len() != 2 { return 9; }; }, _ => { return 10; } }; \
     return 7; }"
    7;
  expect_run "user clone method wins over builtin"
    "struct Counter { n: i32 } \
     impl Counter { fn clone(self) -> Counter { \
     return Counter { n: self.n + 100 }; } } \
     fn main() -> i32 { let c = Counter { n: 5 }; \
     let d = c.clone(); \
     if d.n != 105 { return 1; }; \
     if c.n != 5 { return 2; }; return 7; }"
    7;
  expect_run "option vec clone deep copy"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(1); v.push(2); \
     let o: Option<Vec<i32>> = Some(v); \
     let o2 = o.clone(); \
     match o2 { Some(w) => { w.push(3); \
     if w.len() != 3 { return 1; }; }, None => { return 2; } }; \
     match o { Some(w) => { \
     if w.len() != 2 { return 3; }; }, None => { return 4; } }; \
     return 7; }"
    7;
  expect_run "vec of struct clone deep copy"
    "struct Bag { xs: Vec<i32>, n: i32 } \
     fn main() -> i32 { let b = Bag { xs: Vec::new(), n: 7 }; \
     b.xs.push(5); b.xs.push(6); \
     let e: Vec<Bag> = Vec::new(); e.push(b); \
     let e2 = e.clone(); e2[0].xs.push(77); \
     if e[0].xs.len() != 2 { return 1; }; \
     if e2[0].xs.len() != 3 { return 2; }; \
     if e2[0].n != 7 { return 3; }; return 7; }"
    7;
  expect_run "vec remove scalar shift"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(10); v.push(20); v.push(30); v.push(40); \
     let r = v.remove(1); \
     if r != 20 { return 1; }; \
     if v.len() != 3 { return 2; }; \
     if v[0] != 10 { return 3; }; \
     if v[1] != 30 { return 4; }; \
     if v[2] != 40 { return 5; }; \
     let h = v.remove(0); \
     if h != 10 { return 6; }; \
     if v[0] != 30 { return 7; }; \
     let t = v.remove(1); \
     if t != 40 { return 8; }; \
     if v.len() != 1 { return 9; }; return 7; }"
    7;
  expect_run "vec field remove"
    "struct Bag { xs: Vec<i32> } \
     fn main() -> i32 { let b = Bag { xs: Vec::new() }; \
     b.xs.push(1); b.xs.push(2); b.xs.push(3); \
     let r = b.xs.remove(2); \
     if r != 3 { return 1; }; \
     if b.xs.len() != 2 { return 2; }; \
     if b.xs[1] != 2 { return 3; }; return 7; }"
    7;
  expect_run "vec remove aggregate and nested deep copy"
    "struct Bag { xs: Vec<i32>, n: i32 } \
     fn main() -> i32 { let bags: Vec<Bag> = Vec::new(); \
     let b1 = Bag { xs: Vec::new(), n: 1 }; b1.xs.push(100); \
     let b2 = Bag { xs: Vec::new(), n: 2 }; b2.xs.push(200); \
     bags.push(b1); bags.push(b2); \
     let out = bags.remove(0); \
     if out.n != 1 { return 1; }; \
     if out.xs[0] != 100 { return 2; }; \
     out.xs.push(101); \
     if bags.len() != 1 { return 3; }; \
     if bags[0].xs[0] != 200 { return 4; }; \
     let nest: Vec<Vec<i32>> = Vec::new(); \
     let inner: Vec<i32> = Vec::new(); \
     inner.push(7); inner.push(8); nest.push(inner); \
     let inner2: Vec<i32> = Vec::new(); \
     inner2.push(9); nest.push(inner2); \
     let got = nest.remove(0); \
     if got.len() != 2 { return 5; }; \
     got.push(10); \
     if nest[0].len() != 1 { return 6; }; \
     if nest[0][0] != 9 { return 7; }; return 7; }"
    7;
  expect_panic "vec remove out of bounds panic 86"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(1); v.push(2); let r = v.remove(2); return r; }"
    86;
  expect_panic "vec remove negative panic 86"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(1); let r = v.remove(0 - 1); return r; }"
    86;
  expect_sla_error "reject vec len with argument"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     return v.len(1); }"
    "len takes no arguments";
  expect_sla_error "reject vec clone with argument"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     let w = v.clone(1); return 0; }"
    "clone takes no arguments";
  expect_sla_error "reject vec remove arg count"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     let r = v.remove(); return 0; }"
    "Vec.remove takes exactly one argument";
  expect_sla_error "reject vec remove non-integer index"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     let r = v.remove(true); return 0; }"
    "Vec.remove index must be an integer";
  expect_sla_error "reject vec unknown method"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.clear(); return 0; }"
    "Vec has no method 'clear'";
  expect_sla_error "reject field move use after"
    "struct Holder { data: Vec<i32> } \
     fn consume(v: Vec<i32>) -> u64 { return len(v); } \
     fn main() -> i32 { let h = Holder { data: Vec::new() }; \
     let n = consume(h.data); let m = len(h.data); \
     if n != 0 { return 1; }; if m != 0 { return 1; }; return 0; }"
    "UseAfterMove";
  expect_sla_error "reject field move unmodelled place"
    "struct Holder { data: Vec<i32> } \
     fn make() -> Holder { return Holder { data: Vec::new() }; } \
     fn consume(v: Vec<i32>) -> u64 { return len(v); } \
     fn main() -> i32 { let n = consume(make().data); \
     if n != 0 { return 1; }; return 0; }"
    "temporary";
  expect_sla_error "reject loop consume fill"
    "struct LoopHolder { buf: Vec<i32>, tag: i32 } \
     fn bad(seed: Vec<i32>) -> i32 { \
     let keep: Vec<LoopHolder> = Vec::new(); let i = 0; \
     while i < 2 { let h = LoopHolder { buf: seed, tag: i }; \
     keep.push(h); i = i + 1; } \
     return len(keep) as i32; } \
     fn main() -> i32 { let seed: Vec<i32> = Vec::new(); \
     return bad(seed); }"
    "LoopConditionalConsume";
  expect_sla_error "reject field fill move read after"
    "struct Bag { xs: Vec<i32> } struct Hold { xs: Vec<i32> } \
     fn main() -> i32 { let b = Bag { xs: Vec::new() }; \
     b.xs.push(1); let h = Hold { xs: b.xs }; \
     if len(h.xs) != 1 { return 1; }; \
     if len(b.xs) != 1 { return 2; }; return 0; }"
    "UseAfterMove";
  expect_run "vec field extraction keeps parent live"
    "struct Bag { xs: Vec<i32> } \
     fn main() -> i32 { let b = Bag { xs: Vec::new() }; \
     b.xs.push(5); b.xs.push(6); \
     let p = b.xs; p.push(7); \
     if len(p) != 3 { return 1; }; \
     if len(b.xs) != 2 { return 2; }; \
     if b.xs[1] != 6 { return 3; }; return 7; }"
    7;
  expect_run "vec param by value across loop stays live"
    "fn eq2(left: Vec<i32>, right: Vec<i32>) -> bool { \
     if len(left) != len(right) { return false; }; \
     let i: i64 = 0; let cnt = len(left) as i64; \
     while i < cnt { if left[i] != right[i] { return false; }; \
     i = i + 1; } return true; } \
     fn find(ids: Vec<i32>, cands: Vec<Vec<i32>>) -> i64 { \
     let i: i64 = 0; let cnt = len(cands) as i64; \
     while i < cnt { if eq2(cands[i], ids) { return i; }; \
     i = i + 1; } return -1; } \
     fn main() -> i32 { let ids: Vec<i32> = Vec::new(); \
     ids.push(1); ids.push(2); \
     let cands: Vec<Vec<i32>> = Vec::new(); \
     let a: Vec<i32> = Vec::new(); a.push(9); cands.push(a); \
     let b: Vec<i32> = Vec::new(); b.push(1); b.push(2); \
     cands.push(b); \
     if find(ids, cands) != 1 { return 1; }; return 7; }"
    7;
  expect_run "recursive vec self struct clone independence"
    "struct Node { n: i32, items: Vec<Node> } \
     fn observe(x: Node) -> i32 { \
     return x.n + (len(x.items) as i32); } \
     fn main() -> i32 { let leaf = Node { n: 100, items: Vec::new() }; \
     let mid = Node { n: 10, items: Vec::new() }; \
     mid.items.push(leaf); \
     let root = Node { n: 1, items: Vec::new() }; \
     root.items.push(mid); \
     if observe(root) != 2 { return 1; }; \
     root.items.push(Node { n: 50, items: Vec::new() }); \
     if observe(root) != 3 { return 2; }; \
     let c = root.clone(); c.items[0].items.push(leaf); \
     if len(root.items[0].items) != 1 { return 3; }; \
     if len(c.items[0].items) != 2 { return 4; }; \
     if c.items[0].items[0].n != 100 { return 5; }; return 7; }"
    7;
  expect_run "recursive struct field assigned param"
    "struct Cfg { kind: i32, items: Vec<Cfg> } \
     fn bump(v: Cfg) -> Cfg { v.kind = v.kind + 1; return v; } \
     fn main() -> i32 { let a = Cfg { kind: 5, items: Vec::new() }; \
     a.items.push(Cfg { kind: 9, items: Vec::new() }); \
     let r = bump(a); \
     if r.kind != 6 { return 1; }; \
     if r.items[0].kind != 9 { return 2; }; \
     if a.kind != 5 { return 3; }; return 7; }"
    7;
  expect_sla_error "reject deep literal live binding use after"
    "struct Deep { xs: Vec<u8>, n: i32 } \
     struct Wrap { inner: Deep, tag: i32 } \
     fn bad(d: Deep) -> i32 { \
     let w: Wrap = Wrap { inner: d, tag: 7 }; \
     return d.n + w.tag; } \
     fn main() -> i32 { let xs: Vec<u8> = Vec::new(); \
     let d = Deep { xs: xs, n: 1 }; return bad(d); }"
    "UseAfterMove";
  expect_run "deep literal fill moves binding"
    "struct Deep { xs: Vec<u8>, n: i32 } \
     struct Wrap { inner: Deep, tag: i32 } \
     fn main() -> i32 { let xs: Vec<u8> = Vec::new(); \
     xs.push(3 as u8); let d = Deep { xs: xs, n: 40 }; \
     let w = Wrap { inner: d, tag: 2 }; \
     if w.inner.n + w.tag != 42 { return 1; }; \
     if len(w.inner.xs) != 1 { return 2; }; \
     if w.inner.xs[0] != 3 { return 3; }; return 7; }"
    7;
  expect_run "fixed array ptr struct direct"
    "struct FixedArrayPtrArgs { count: i32, values: [ptr; 4] } \
     fn with1(a0: ptr) -> FixedArrayPtrArgs { \
     return FixedArrayPtrArgs { count: 1, \
     values: [a0, \"\", \"\", \"\"] }; } \
     fn main() -> i32 { let args = with1(\"hello\"); \
     if args.count != 1 { return 1; }; \
     if len(args.values[0]) != 5 { return 2; }; \
     if len(args.values[1]) != 0 { return 3; }; return 7; }"
    7

let test_unit20 () =
  (* unit 20 slice D: Vec iterators (referee
     test_unit_p1_vec_iter_*, test_unit_vec_iter_fold_map,
     text_ownership/rail). *)
  expect_run "vec iter count sum rev skip take (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(1); v.push(2); v.push(3); v.push(4); \
     if v.iter().count() != 4 { return 1; }; \
     if v.iter().sum() != 10 { return 2; }; \
     if v.iter().rev().sum() != 10 { return 3; }; \
     if v.iter().skip(1).take(2).sum() != 5 { return 4; }; \
     if v.iter().skip(9).count() != 0 { return 5; }; \
     return 42; }"
    42;
  expect_run "vec iter find first match and miss (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(5); v.push(8); v.push(8); \
     let f = v.iter().find(|x| x > 6); \
     if f.is_none() { return 1; }; \
     if f.unwrap() != 8 { return 2; }; \
     let m = v.iter().find(|x| x > 100); \
     if m.is_some() { return 3; }; \
     let r = v.iter().rev().find(|x| x > 6); \
     if r.unwrap() != 8 { return 4; }; \
     return 42; }"
    42;
  expect_run "vec iter max empty single negatives (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     let e = v.iter().max(); \
     if e.is_some() { return 1; }; \
     v.push(-7); v.push(9); v.push(3); \
     let mx = v.iter().max(); \
     if mx.is_none() { return 2; }; \
     if mx.unwrap() != 9 { return 3; }; \
     let neg = v.iter().take(1).max(); \
     if neg.unwrap() != -7 { return 4; }; \
     return 42; }"
    42;
  expect_run "vec iter max u64 unsigned order (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<u64> = Vec::new(); \
     v.push(18446744073709551615 as u64); v.push(3 as u64); \
     let mx = v.iter().max(); \
     if mx.unwrap() != 18446744073709551615 as u64 { return 1; }; \
     return 42; }"
    42;
  expect_run "vec iter fold i32 product and i64 (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(2); v.push(3); v.push(4); \
     if v.iter().fold(0, |acc, x| acc + x) != 9 { return 1; }; \
     if v.iter().fold(1, |acc, x| acc * x) != 24 { return 2; }; \
     let w: Vec<i64> = Vec::new(); w.push(10); w.push(20); \
     let s = w.iter().fold(0, |acc, x| acc + x); \
     if s != 30 { return 3; }; \
     let e: Vec<i32> = Vec::new(); \
     if e.iter().fold(7, |acc, x| acc + x) != 7 { return 4; }; \
     return 42; }"
    42;
  expect_run "vec iter fold captures outer let (unit 20 slice D)"
    "fn main() -> i32 { let label: string = \"Rail\"; \
     let amounts: Vec<u64> = Vec::new(); \
     amounts.push(2); amounts.push(7); amounts.push(11); \
     let total = amounts.iter().fold(0 as u64, \
       |acc, n| acc + n + len(label)); \
     if total != 32 { return 1; }; \
     let first = amounts.iter().find(|n| n > len(label)); \
     if first.unwrap() != 7 { return 2; }; \
     if !str_eq(label, \"Rail\") { return 3; }; \
     return 42; }"
    42;
  expect_run "vec iter fold string accumulator (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<string> = Vec::new(); \
     v.push(\"ab\"); v.push(\"cd\"); \
     let s = v.iter().fold(\"\", |acc, x| acc + x); \
     if !str_eq(s, \"abcd\") { return 1; }; \
     return 42; }"
    42;
  expect_run "vec iter map materialize and empty (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(1); v.push(2); v.push(3); \
     let mapped = v.iter().map(|x| x + 1); \
     if mapped.len() != 3 { return 1; }; \
     if mapped[0] != 2 { return 2; }; \
     if mapped[2] != 4 { return 3; }; \
     if v[0] != 1 { return 4; }; \
     let e: Vec<i32> = Vec::new(); \
     let em = e.iter().map(|x| x + 1); \
     if em.len() != 0 { return 5; }; \
     let big = v.iter().map(|x| x as i64 * 10); \
     if big[1] != 20 { return 6; }; \
     return 42; }"
    42;
  expect_run "vec iter map captures outer let (unit 20 slice D)"
    "fn main() -> i32 { let base = 100; \
     let v: Vec<i32> = Vec::new(); v.push(1); v.push(2); \
     let mapped = v.iter().map(|x| x + base); \
     if mapped[0] != 101 { return 1; }; \
     if mapped[1] != 102 { return 2; }; \
     return 42; }"
    42;
  expect_run "vec iter let bound chain (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(1); v.push(2); v.push(3); \
     let it = v.iter().rev(); \
     if it.sum() != 6 { return 1; }; \
     let it2 = v.iter().skip(1); \
     if it2.count() != 2 { return 2; }; \
     return 42; }"
    42;
  expect_sla_error "reject iter fold one-param closure (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     return v.iter().fold(0, |x| x); }"
    "two-parameter closure";
  expect_sla_error "reject iter fold closure returns bool (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     return v.iter().fold(0, |acc, x| acc > x); }"
    "must return";
  expect_sla_error "reject iter map two-param closure (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     let m = v.iter().map(|x, y| x + y); return m.len(); }"
    "one-parameter closure";
  expect_sla_error "reject iter max string elements (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<string> = Vec::new(); \
     let mx = v.iter().max(); \
     if mx.is_some() { return 1; }; return 0; }"
    "max needs integer elements";
  expect_sla_error "reject iter unknown method (unit 20 slice D)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     return v.iter().product(); }"
    "has no method 'product'"

let () =
  match Array.to_list Sys.argv with
  | _ :: "--run-file" :: path :: _ -> run_file path
  | _ :: "--lex-file" :: path :: _ -> lex_file path
  | _ :: "--dump-sa" :: path :: _ -> dump_sa path
  | _ ->
      test_lexer ();
      test_frontend ();
      test_unit4 ();
      test_unit5 ();
      test_unit6 ();
      test_unit7 ();
      test_unit8 ();
      test_unit9 ();
      test_unit10 ();
      test_unit11 ();
      test_unit12 ();
      test_unit13 ();
      test_unit14 ();
      test_unit16 ();
      test_unit17 ();
      test_unit18 ();
      test_unit19 ();
      test_unit20 ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!" !passed !failed 0;
      if !failed > 0 then exit 1
