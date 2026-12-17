(* ocaml-sci SLA frontend unit-1 tests.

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
    "fn main() -> i32 { let x = 10; x += 5; let x = x * 2; return x; }"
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
  expect_sla_error "reject struct decl"
    "struct Point { x: i32 }" "not in the sla unit 5 subset";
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
  expect_sla_error "reject float value"
    "fn main() -> i32 { let x = 1.5; return 0; }"
    "not in the sla unit 5 subset";
  expect_sla_error "reject println non-string"
    "fn main() -> i32 { println(42); return 0; }"
    "string";
  expect_sla_error "reject println arg without placeholder"
    "fn main() -> i32 { println(\"a\", \"b\"); return 0; }"
    "placeholder";
  expect_sla_error "reject str_eq non-string"
    "fn main() -> i32 { if str_eq(\"a\", 1) { return 1; }; return 0; }"
    "string";
  expect_sla_error "reject string concat"
    "fn main() -> i32 { let s = \"a\" + \"b\"; return 0; }"
    "arithmetic";
  expect_sla_error "reject string equality operator"
    "fn main() -> i32 { if \"a\" == \"a\" { return 1; }; return 0; }"
    "str_eq";
  expect_sla_error "reject string parameter"
    "fn f(s: string) -> i32 { return 0; } fn main() -> i32 { return 0; }"
    "not in the sla unit 5 subset";
  expect_sla_error "reject string return"
    "fn f() -> string { return \"x\"; } fn main() -> i32 { return 0; }"
    "not in the sla unit 5 subset";
  expect_sla_error "reject undefined call"
    "fn main() -> i32 { nosuchfn(1); return 0; }"
    "undefined function";
  expect_sla_error "reject missing return"
    "fn main() -> i32 { let x = 1; }" "without returning";
  expect_sla_error "reject malformed exponent program"
    "fn main() -> i32 { let x = 1.0e; return 0; }" "expected";
  expect_sla_error "reject type mismatch"
    "fn main() -> i32 { let x: i32 = true; return x; }" "annotated";
  expect_sla_error "reject borrow param"
    "fn f(&x: i32) -> i32 { return x; } fn main() -> i32 { return 0; }"
    "not in the sla unit 5 subset"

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
  expect_sla_error "reject unresolved vec import"
    "@import \"sa_std/vec.sa\"\nfn main() -> i32 { return 0; }"
    "not resolved";
  expect_sla_error "reject unknown import path"
    "@import \"sa_std/nope.sai\"\nfn main() -> i32 { return 0; }"
    "not resolved";
  expect_sla_error "reject import names path"
    "@import \"sa_std/hashmap.sa\"\nfn main() -> i32 { return 0; }"
    "sa_std/hashmap.sa";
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
  expect_sla_error "reject float format arg"
    "fn main() -> i32 { println(\"{}\", 1.5); return 0; }"
    "not in the sla unit 5 subset";
  expect_sla_error "reject format as value"
    "fn main() -> i32 { if str_eq(format(\"{}\", 1), \"1\") { return 1; }; return 0; }"
    "format(...) as a value";
  expect_sla_error "reject format let bound"
    "fn main() -> i32 { let s = format(\"{}\", 1); println(s); return 0; }"
    "format(...) as a value";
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
  expect_sla_error "reject float array"
    "fn main() -> i32 { let a: [f64; 2] = [1.5, 2.5]; return 0; }"
    "arrays of";
  expect_sla_error "reject string array"
    "fn main() -> i32 { let a = [\"x\", \"y\"]; return 0; }"
    "arrays of";
  expect_sla_error "reject index non-array"
    "fn main() -> i32 { let x = 5; return x[0]; }"
    "not an array";
  expect_sla_error "reject string index"
    "fn main() -> i32 { let s = \"hi\"; return s[0]; }"
    "not an array";
  expect_sla_error "reject len of int"
    "fn main() -> i32 { return len(5); }"
    "len(...) takes an array or a string";
  expect_sla_error "reject array return"
    "fn f() -> [int; 2] { return [1, 2]; } fn main() -> i32 { return 0; }"
    "array return values";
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
    "expected ';'";
  expect_sla_error "reject array format arg"
    "fn main() -> i32 { let a = [1, 2]; println(\"{}\", a); return 0; }"
    "arrays cannot be printed";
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
  try print_string (Sla_frontend.compile_to_sa src)
  with Sla_error.Error (span, msg) ->
    Printf.eprintf "%s\n%!" (Sla_error.format ~filename:path (span, msg));
    exit 2

let lex_file path =
  let src = read_file path in
  List.iter
    (fun t -> Printf.printf "%s\n%!" (Sla_lexer.tag_name t))
    (Sla_lexer.tokenize src)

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
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!" !passed !failed 0;
      if !failed > 0 then exit 1
