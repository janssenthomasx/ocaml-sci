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
    (tags "// note\nfn // x\nmain" = [ "keyword_fn"; "identifier"; "eof" ]);
  (* BS lexer: interned symbol lexemes, keyword dispatch and
     span tracking must match the historical lexer exactly *)
  check "lex bs symbol lexemes"
    (lexemes "+ += -= *= /= %= |= &= - * / % = == != <= >= & && ^ ! | || << >> <=> . ... , ; : :: ( ) { } [ ] < > -> => .. ? ?? ??= ?. @"
     = [ "+"; "+="; "-="; "*="; "/="; "%="; "|="; "&="; "-"; "*"; "/";
         "%"; "="; "=="; "!="; "<="; ">="; "&"; "&&"; "^"; "!"; "|";
         "||"; "<<"; ">>"; "<=>"; "."; "..."; ","; ";"; ":"; "::"; "(";
         ")"; "{"; "}"; "["; "]"; "<"; ">"; "->"; "=>"; ".."; "?"; "??";
         "??="; "?."; "@"; "" ]);
  check "lex bs keyword boundaries"
    (tags "fn fnx select selector as async_"
     = [ "keyword_fn"; "identifier"; "keyword_select"; "identifier";
         "keyword_as"; "identifier"; "eof" ]);
  check "lex bs spans after comment and string newline"
    (let toks = Sla_lexer.tokenize "// c\n  ab \"x\ny\" cd" in
     List.map
       (fun t -> (t.Sla_lexer.lexeme, t.Sla_lexer.span.Sla_error.line,
                  t.Sla_lexer.span.Sla_error.col))
       toks
     = [ ("ab", 2, 3); ("\"x\ny\"", 2, 6); ("cd", 3, 4); ("", 3, 6) ]);
  check "lex bs template lexemes"
    (lexemes "`hi ${x} bye`"
     = [ "`"; "hi "; "${"; "x"; "}"; " bye"; "`"; "" ]);
  check "lex bs qq equal equal splits"
    (tags "a ??== b"
     = [ "identifier"; "question_question"; "equal_equal"; "identifier";
         "eof" ]);
  check "lex bs hex suffix and float tail"
    (lexemes "0x1Fz9 1.5e3x" = [ "0x1Fz9"; "1.5e3"; "x"; "" ])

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
  expect_sla_error "reject for over scalar"
    "fn main() -> i32 { for x in 5 { } return 0; }"
    "has no method 'len' in the slabob subset";
  expect_sla_error "reject while-let"
    "fn main() -> i32 { while let x = 1 { } return 0; }"
    "while-let pattern is not in the sla subset";
  expect_sla_error "reject loop missing return"
    "fn f() -> i32 { while true { break; } } fn main() -> i32 { return f(); }"
    "without returning";
  expect_run_stdout "string assign in loop (S4c)"
    "fn main() -> i32 { let s = \"a\"; while true { s = \"b\"; break; }        println(\"{}\", s); return 0; }"
    0 "b\n";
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
    84;
  expect_run "andmut param writeback (frontend only, SA unchanged)"
    "fn f(r: &mut i32) -> i32 { *r = *r + 1; return *r; } \
     fn main() -> i32 { let x = 41; let y = f(&mut x); return x + y - 42; }"
    42;
  expect_run "andmut local borrow, let stays mutable"
    "fn main() -> i32 { let x = 40; x = x + 1; let r = &mut x; \
     *r = *r + 1; return *r; }"
    42;
  expect_run "andmut temporary deref assignment writes back"
    "fn main() -> i32 { let x = 1; *(&mut x) = 2; return x; }"
    2;
  expect_run "andmut local borrow deref assignment writes back"
    "fn main() -> i32 { let x = 1; { let r = &mut x; *r = 2; } \
     return x; }"
    2;
  expect_sla_error "reject inline repeated RefCell borrow_mut"
    "fn main() -> i32 { let c = RefCell::new(1); \
     return *c.borrow_mut() + *c.borrow_mut(); }"
    "BorrowConflict";
  expect_sla_error "reject inline shared and mutable RefCell borrow"
    "fn main() -> i32 { let c = RefCell::new(1); \
     return *c.borrow() + *c.borrow_mut(); }"
    "BorrowConflict";
  expect_run "allow inline shared RefCell borrows"
    "fn main() -> i32 { let c = RefCell::new(20); \
     return *c.borrow() + *c.borrow() + 2; }"
    42;
  expect_sla_error "reject double andmut"
    "fn main() -> i32 { let x = 1; let a = &mut x; let b = &mut x; \
     return *a + *b; }"
    "BorrowConflict";
  expect_sla_error "reject shared plus andmut"
    "fn main() -> i32 { let x = 1; let a = &x; let b = &mut x; \
     return *a + *b; }"
    "BorrowConflict";
  expect_sla_error "reject frozen original during andmut"
    "fn main() -> i32 { let x = 1; let a = &mut x; let y = x + 1; \
     return *a + y; }"
    "frozen";
  (* &mut batch 2: reborrow chains register against the parent
     origin; the parent freezes while an exclusive child is
     live (lexical scope, block exit thaws). *)
  expect_run "andmut reborrow chain block scoped"
    "fn main() -> i32 { let x = 40; let r = &mut x; \
     { let s = &mut *r; *s = *s + 1; } \
     { let t = &mut *r; *t = *t + 1; } return *r; }"
    42;
  expect_run "andmut shared reborrow reads"
    "fn main() -> i32 { let x = 41; let r = &mut x; let s = &*r; \
     return *s + 1; }"
    42;
  expect_sla_error "reject double andmut reborrow"
    "fn main() -> i32 { let x = 40; let r = &mut x; \
     let s = &mut *r; let t = &mut *r; return *s + *t; }"
    "BorrowConflict";
  expect_sla_error "reject shared plus andmut reborrow"
    "fn main() -> i32 { let x = 40; let r = &mut x; \
     let s = &*r; let t = &mut *r; return *s + *t; }"
    "BorrowConflict";
  expect_sla_error "reject parent read during andmut reborrow"
    "fn main() -> i32 { let x = 40; let r = &mut x; \
     let s = &mut *r; *s = *s + 1; return *r; }"
    "frozen";
  expect_sla_error "reject call double andmut reborrow arg"
    "fn g(a: &mut i32, b: &mut i32) { *a = *a + 1; *b = *b + 1; } \
     fn f(r: &mut i32) -> i32 { g(&mut *r, &mut *r); return *r; } \
     fn main() -> i32 { let x = 40; return f(&mut x); }"
    "BorrowConflict";
  expect_sla_error "reject dynamic-index double andmut"
    "fn main() -> i32 { let a = [1, 2]; let i = 0; let p = &mut a[i]; let q = &mut a[i]; return *p + *q; }"
    "BorrowConflict";
  expect_sla_error "reject dynamic-index shared plus andmut"
    "fn main() -> i32 { let a = [1, 2]; let i = 0; let p = &a[i]; let q = &mut a[i]; return *p + *q; }"
    "BorrowConflict";
  expect_sla_error "reject dynamic-index and literal-index andmut"
    "fn main() -> i32 { let a = [1, 2]; let i = 0; let p = &mut a[i]; let q = &mut a[0]; return *p + *q; }"
    "BorrowConflict";
  expect_sla_error "reject call dynamic-index and literal-index andmut"
    "fn g(a: &mut i32, b: &mut i32) { *a = *a + 1; *b = *b + 1; } fn main() -> i32 { let a = [1, 2]; let i = 0; g(&mut a[i], &mut a[0]); return 0; }"
    "BorrowConflict";
  expect_sla_error "reject Vec push while dynamic element borrowed"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(1); v.push(2); let i = 0; let p = &mut v[i]; v.push(3); return *p; }"
    "BorrowConflict";
  expect_run "distinct constant-index andmut places"
    "fn main() -> i32 { let a = [1, 2]; let p = &mut a[0]; let q = &mut a[1]; *p = 3; *q = 4; return *p + *q; }"
    7;
  (* &mut unified rule (2026-12-26, user): &mut is a parameter
     only and must not escape the call; direct or wrapped
     (struct/generic/container) return of a mutable borrow is
     rejected, never silently downgraded.  These lock the
     escape rejections that already existed in lowering. *)
  expect_run "andmut let annotation stays local"
    "fn main() -> i32 { let x = 40; let r: &mut i32 = &mut x; \
     *r = *r + 2; return *r; }"
    42;
  expect_sla_error "reject andmut direct return"
    "fn f(r: &mut i32) -> &mut i32 { return r; } \
     fn main() -> i32 { let x = 1; let s = f(&mut x); return *s; }"
    "&mut return values are frozen";
  expect_sla_error "reject andmut downgrade return"
    "fn f(r: &mut i32) -> &i32 { return &*r; } \
     fn main() -> i32 { let x = 1; return *f(&mut x); }"
    "does not provably borrow";
  (* slabob r8a: the concrete instantiation [id<&mut i32>]
     is rejected in mono by the &mut-return freeze, earlier
     than lowering's borrow-provenance check; the rejection
     is the same unified-rule escape ban, the message now
     names the freeze (as the direct-return case above). *)
  expect_sla_error "reject andmut generic return"
    "fn id<T>(v: T) -> T { return v; } \
     fn main() -> i32 { let x = 1; let s = id(&mut x); return *s; }"
    "&mut return values are frozen";
  expect_sla_error "reject andmut struct field"
    "struct S { r: &mut i32 } \
     fn main() -> i32 { let x = 1; let s = S { r: &mut x }; \
     return *s.r; }"
    "&mut fields are frozen";
  expect_sla_error "reject andmut enum field"
    "enum E { V(&mut i32), N } \
     fn main() -> i32 { let x = 1; let e = E::V(&mut x); return 0; }"
    "&mut fields are frozen";
  expect_sla_error "reject andmut option return"
    "fn f(r: &mut i32) -> Option<&mut i32> { return Some(r); } \
     fn main() -> i32 { let x = 1; let o = f(&mut x); return 0; }"
    "&mut fields are frozen";
  expect_sla_error "reject andmut result return"
    "fn f(r: &mut i32) -> Result<&mut i32, i32> { return Ok(r); } \
     fn main() -> i32 { let x = 1; let o = f(&mut x); return 0; }"
    "&mut fields are frozen";
  expect_sla_error "reject andmut vec store"
    "fn main() -> i32 { let x = 1; let v: Vec<&mut i32> = Vec::new(); \
     v.push(&mut x); return *v[0]; }"
    "Vec of references";
  expect_sla_error "reject andmut box store"
    "fn main() -> i32 { let x = 1; let b = Box::new(&mut x); \
     return **b; }"
    "Box<&i32>"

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
  expect_run_stdout "import ssh wrap resolved (S4c)"
    "@import \"sa_std/crypto/ssh.sai\"\n@import \"sa_std/ssh.sai\"\n\
     fn main() -> i32 { println(\"{}\", 11); return 0; }"
    0 "11\n";
  expect_run_stdout "import tree_sitter wrap resolved (S4c)"
    "@import \"sa_std/tree_sitter/tree_sitter.sai\"\n\
     @import \"sa_std/tree_sitter.sai\"\n\
     fn main() -> i32 { println(\"{}\", 22); return 0; }"
    0 "22\n";
  expect_run_stdout "import mysql wrap resolved (S4c)"
    "@import \"sa_std/db/core/mysql_client.sai\"\n@import \"sa_std/mysql_client.sai\"\n\
     fn main() -> i32 { println(\"{}\", 33); return 0; }"
    0 "33\n";
  expect_run_stdout "import postgres wrap resolved (S4c)"
    "@import \"sa_std/db/core/postgres.sai\"\n@import \"sa_std/postgres.sai\"\n\
     fn main() -> i32 { println(\"{}\", 44); return 0; }"
    0 "44\n";
  expect_run_stdout "import quic wrap resolved (S4c)"
    "@import \"sa_std/net/quic.sai\"\n@import \"sa_std/quic.sai\"\n\
     fn main() -> i32 { println(\"{}\", 55); return 0; }"
    0 "55\n";
  expect_run_stdout "import compress wrap resolved (S4c)"
    "@import \"sa_std/compress.sai\"\n@import \"sa_std/crypto/encoding/compress.sai\"\n\
     fn main() -> i32 { println(\"{}\", 60); return 0; }"
    0 "60\n";
  expect_run_stdout "import crypto wrap resolved (S4c)"
    "@import \"sa_std/crypto/crypto.sai\"\n@import \"sa_std/crypto.sai\"\n\
     fn main() -> i32 { println(\"{}\", 61); return 0; }"
    0 "61\n";
  expect_run_stdout "import dtls wrap resolved (S4c)"
    "@import \"sa_std/net/dtls.sai\"\n@import \"sa_std/dtls.sai\"\n\
     fn main() -> i32 { println(\"{}\", 62); return 0; }"
    0 "62\n";
  expect_run_stdout "import globals wrap resolved (S4c)"
    "@import \"sa_std/core/runtime/globals.sai\"\n@import \"sa_std/globals.sai\"\n\
     fn main() -> i32 { println(\"{}\", 63); return 0; }"
    0 "63\n";
  expect_run_stdout "import growvec wrap resolved (S4c)"
    "@import \"sa_std/growvec.sai\"\n@import \"sa_std/collections/growvec/growvec.sai\"\n\
     fn main() -> i32 { println(\"{}\", 64); return 0; }"
    0 "64\n";
  expect_run_stdout "import http2 wrap resolved (S4c)"
    "@import \"sa_std/http/http2.sai\"\n@import \"sa_std/http2.sai\"\n\
     fn main() -> i32 { println(\"{}\", 65); return 0; }"
    0 "65\n";
  expect_run_stdout "import http_client wrap resolved (S4c)"
    "@import \"sa_std/http/client/http_client.sai\"\n@import \"sa_std/http_client.sai\"\n\
     fn main() -> i32 { println(\"{}\", 66); return 0; }"
    0 "66\n";
  expect_run_stdout "import http_cookie wrap resolved (S4c)"
    "@import \"sa_std/http/http_cookie.sai\"\n@import \"sa_std/http_cookie.sai\"\n\
     fn main() -> i32 { println(\"{}\", 67); return 0; }"
    0 "67\n";
  expect_run_stdout "import http_server wrap resolved (S4c)"
    "@import \"sa_std/http/server/http_server.sai\"\n@import \"sa_std/http_server.sai\"\n\
     fn main() -> i32 { println(\"{}\", 68); return 0; }"
    0 "68\n";
  expect_run_stdout "import identity wrap resolved (S4c)"
    "@import \"sa_std/core/runtime/identity.sai\"\n@import \"sa_std/identity.sai\"\n\
     fn main() -> i32 { println(\"{}\", 69); return 0; }"
    0 "69\n";
  expect_run_stdout "import multipart wrap resolved (S4c)"
    "@import \"sa_std/http/request/multipart.sai\"\n@import \"sa_std/multipart.sai\"\n\
     fn main() -> i32 { println(\"{}\", 70); return 0; }"
    0 "70\n";
  expect_run_stdout "import net wrap resolved (S4c)"
    "@import \"sa_std/net/socket/net.sai\"\n@import \"sa_std/net.sai\"\n\
     fn main() -> i32 { println(\"{}\", 71); return 0; }"
    0 "71\n";
  expect_run_stdout "import net_info wrap resolved (S4c)"
    "@import \"sa_std/net/net_info.sai\"\n@import \"sa_std/net_info.sai\"\n\
     fn main() -> i32 { println(\"{}\", 72); return 0; }"
    0 "72\n";
  expect_run_stdout "import netx wrap resolved (S4c)"
    "@import \"sa_std/net/netx.sai\"\n@import \"sa_std/netx.sai\"\n\
     fn main() -> i32 { println(\"{}\", 73); return 0; }"
    0 "73\n";
  expect_run_stdout "import task wrap resolved (S4c)"
    "@import \"sa_std/task.sai\"\n\
     fn main() -> i32 { println(\"{}\", 74); return 0; }"
    0 "74\n";
  expect_run_stdout "import thread_local wrap resolved (S4c)"
    "@import \"sa_std/task/spawn/thread_local.sai\"\n@import \"sa_std/thread_local.sai\"\n\
     fn main() -> i32 { println(\"{}\", 75); return 0; }"
    0 "75\n";
  expect_run_stdout "import tls_client wrap resolved (S4c)"
    "@import \"sa_std/net/tls_client.sai\"\n@import \"sa_std/tls_client.sai\"\n\
     fn main() -> i32 { println(\"{}\", 76); return 0; }"
    0 "76\n";
  expect_run_stdout "import tls_server wrap resolved (S4c)"
    "@import \"sa_std/net/tls_server.sai\"\n@import \"sa_std/tls_server.sai\"\n\
     fn main() -> i32 { println(\"{}\", 77); return 0; }"
    0 "77\n";
  expect_run_stdout "import ts_unicode wrap resolved (S4c)"
    "@import \"sa_std/tree_sitter/ts_unicode.sai\"\n@import \"sa_std/ts_unicode.sai\"\n\
     fn main() -> i32 { println(\"{}\", 78); return 0; }"
    0 "78\n";
  expect_run_stdout "import ws_client wrap resolved (S4c)"
    "@import \"sa_std/net/ws_client.sai\"\n@import \"sa_std/ws_client.sai\"\n\
     fn main() -> i32 { println(\"{}\", 79); return 0; }"
    0 "79\n";
  expect_run_stdout "import status app resolved (S4c)"
    "@import \"sa_std/status.sla\"\n\
     fn main() -> i32 { println(\"{}\", SA_STD_ERR_UNKNOWN); return 0; }"
    0 "127\n";
  (* S4c app bodies: canonical bodies embedded verbatim in
     sla_import; both shim and canonical spellings splice
     once. *)
  expect_run_stdout "import redis app resolved (S4c)"
    "@import \"sa_std/redis.sla\"\n@import \"sa_std/db/query/redis.sla\"\n\
     fn main() -> i32 { println(\"{}\", 81); return 0; }"
    0 "81\n";
  expect_run_stdout "import http_proxy app resolved (S4c)"
    "@import \"sa_std/http_proxy.sla\"\n\
     @import \"sa_std/http/client/http_proxy.sla\"\n\
     fn main() -> i32 { println(\"{}\", 82); return 0; }"
    0 "82\n";
  expect_run_stdout "import ip app resolved (S4c)"
    "@import \"sa_std/ip.sla\"\n@import \"sa_std/net/ip.sla\"\n\
     fn main() -> i32 { println(\"{}\", 83); return 0; }"
    0 "83\n";
  expect_run_stdout "import jwt app resolved (S4c)"
    "@import \"sa_std/jwt.sla\"\n@import \"sa_std/db/core/jwt.sla\"\n\
     fn main() -> i32 { println(\"{}\", 84); return 0; }"
    0 "84\n";
  expect_run_stdout "import dns app resolved (S4c)"
    "@import \"sa_std/dns.sla\"\n@import \"sa_std/net/dns/dns.sla\"\n\
     fn main() -> i32 { println(\"{}\", 85); return 0; }"
    0 "85\n";
  expect_run_stdout "import sse app resolved (S4c)"
    "@import \"sa_std/sse.sla\"\n\
     fn main() -> i32 { println(\"{}\", 86); return 0; }"
    0 "86\n";
  expect_run_stdout "import url app resolved (S4c)"
    "@import \"sa_std/url.sla\"\n@import \"sa_std/http/url.sla\"\n\
     fn main() -> i32 { println(\"{}\", 87); return 0; }"
    0 "87\n";
  expect_run_stdout "import smtp app resolved (S4c)"
    "@import \"sa_std/smtp.sla\"\n@import \"sa_std/http/smtp.sla\"\n\
     fn main() -> i32 { println(\"{}\", 88); return 0; }"
    0 "88\n";
  (* S4c language subset: Slice<T> spelling, VEC_AS_SLICE,
     SLICE_GET_* macros, @derive(copy), &[u8; N],
     iter().collect<String>(), string loop assignment,
     PTR_COPY_BYTES, explicit !release. *)
  expect_run "slice type spelling + macros (S4c)"
    "@import \"sa_std/vec.sa\"\n@import \"sa_std/core/slice.sa\"\n\
     fn sl_len(sl: &Slice<u8>) -> u64 { let n: u64 = 0; \
       SLICE_GET_LEN(n, sl); return n; } \
     fn sl_byte(sl: &Slice<u8>, off: u64) -> u8 { let b: u8 = 0; \
       SLICE_GET_U8(b, sl, off); return b; } \
     fn main() -> i32 { let v: Vec<u8> = Vec::new(); \
       v.push(65); v.push(66); v.push(67); \
       let sl: Slice<u8> = VEC_AS_SLICE(v); \
       return (sl_len(&sl) * 100 + sl_byte(&sl, 1) as u64) as i32; }"
    366;
  expect_run "derive copy + array ref (S4c)"
    "@derive(copy)\nstruct Addr { hi: u64, lo: u64 } \
     fn first(buf: &[u8; 4]) -> u8 { return buf[0]; } \
     fn main() -> i32 { let a = Addr { hi: 40, lo: 2 }; \
       let b = a; let arr: [u8; 4] = [7, 0, 0, 0]; \
       return (b.hi + b.lo) as i32 + first(&arr) as i32 - 7; }"
    42;
  expect_run_stdout "collect string + loop assign (S4c)"
    "fn main() -> i32 { let out: String = format(\"\"); \
       let i: u64 = 0; \
       while i < 3 { let arr: [u8; 1] = [97 + i as u8]; \
         let one: String = arr.iter().collect<String>(); \
         out = format(\"{}{}\", out, one); i = i + 1; } \
       println(\"{}\", out); return 0; }"
    0 "abc\n";
  expect_run "ptr copy bytes + release (S4c)"
    "@import \"sa_std/ptr.sa\"\n\
     struct Holder { v: Vec<u8> } \
     fn main() -> i32 { let arr: [u8; 4] = [0, 0, 0, 0]; \
       let p: ptr = unsafe { PTR_BYTE_ADD(&arr, 0) }; \
       unsafe { PTR_COPY_BYTES(p, STR_PTR(\"wxyz\"), 4); }; \
       let h = Holder { v: Vec::new() }; !h; \
       return arr[0] as i32 + arr[3] as i32; }"
    241;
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
  expect_sla_error "reject debug placeholder without debug method"
    "struct P { x: i32 } fn main() -> i32 { let p = P { x: 1 }; \
     println(\"{:?}\", p); return 0; }"
    "needs a debug method";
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
  expect_run "if expr no else value (unit 21 S3a)"
    "fn main() -> i32 { let x = if true { 1 }; return x; }" 1;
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
  (* BI using/@overload/struct-update (referee DEF-E0
     static extensions, restricted @overload block, struct
     update ownership): [mod] functions register as
     [prefix__name], [using] brings the [pub] ones into
     method-call resolution after inherent/builtin methods. *)
  expect_run "using ext primitive chain (BI)"
    "mod score_math { \
       pub fn add_bonus(value: i32, bonus: i32) -> i32 \
       { return value + bonus; } \
       pub fn double(value: i32) -> i32 { return value + value; } } \
     using score_math; \
     fn main() -> i32 { let base: i32 = 10; \
       return base.add_bonus(5).double(); }"
    30;
  expect_run "using ext own struct (BI)"
    "struct Meter { value: i32 } \
     mod meter_ext { \
       pub fn double(m: Meter) -> i32 { return m.value + m.value; } \
       pub fn plus(m: Meter, d: i32) -> i32 { return m.value + d; } } \
     using meter_ext; \
     fn main() -> i32 { let m = Meter { value: 21 }; \
       let m2 = Meter { value: 10 }; \
       return m.double() + m2.plus(5); }"
    57;
  expect_run "using ext inherent wins (BI)"
    "struct NumberBox { value: i32 } \
     impl NumberBox { fn double(self) -> i32 { return 111; } } \
     mod box_ext { pub fn double(b: NumberBox) -> i32 \
       { return 222; } } \
     using box_ext; \
     fn main() -> i32 { let boxed = NumberBox { value: 1 }; \
       return boxed.double(); }"
    111;
  expect_run "using ext scoped in fn (BI)"
    "mod scoped_ext { pub fn triple(value: i32) -> i32 \
       { return value * 3; } } \
     fn main() -> i32 { using scoped_ext; \
       let base: i32 = 14; return base.triple(); }"
    42;
  expect_run "using ext literal receiver (BI)"
    "mod math { pub fn double(x: i32) -> i32 { return x * 2; } } \
     fn main() -> i32 { using math; return 21.double(); }"
    42;
  expect_run "using ext enum receiver (BI)"
    "enum Color { Red, Green, Blue } \
     mod color_ext { pub fn code(c: Color) -> i32 { \
       match c { Color::Red => { return 1; }, \
         Color::Green => { return 2; }, \
         Color::Blue => { return 3; }, } } } \
     using color_ext; \
     fn main() -> i32 { let c = Color::Green; return c.code(); }"
    2;
  expect_run "using ext borrow auto (BI)"
    "mod borrow_ext { pub fn peek_len(v: &Vec<i32>) -> i32 \
       { return v.len() + 50; } } \
     using borrow_ext; \
     fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       return v.peek_len() + v.len(); }"
    56;
  expect_run "using ext borrow explicit (BI)"
    "mod borrow_ext { pub fn peek_len(v: &Vec<i32>) -> i32 \
       { return v.len() + 50; } } \
     using borrow_ext; \
     fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); let r = &v; return r.peek_len(); }"
    52;
  expect_run "using ext std vec receiver (BI)"
    "mod vec_ext { pub fn len_plus(v: Vec<i32>) -> i32 \
       { return v.len() + 100; } } \
     using vec_ext; \
     fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(10); v.push(20); v.push(30); \
       return v.len_plus(); }"
    103;
  expect_run "using ext nested module (BI)"
    "mod outer { mod inner { pub fn quad(value: i32) -> i32 \
       { return value * 4; } } } \
     using outer::inner; \
     fn main() -> i32 { let x: i32 = 10; return x.quad(); }"
    40;
  expect_run "using ext field receiver (BI)"
    "mod math { pub fn double(value: i32) -> i32 \
       { return value + value; } } \
     using math; \
     struct NumberBox { value: i32 } \
     impl NumberBox { fn double(self) -> i32 \
       { return self.value.double(); } } \
     fn main() -> i32 { let b = NumberBox { value: 12 }; \
       return b.double(); }"
    24;
  expect_run "using ext overload set in module (BI)"
    "mod pick_ext { \
       pub fn pick(x: i32) -> i32 { return 1; } \
       pub fn pick(x: i32, y: i32) -> i32 { return 2; } } \
     using pick_ext; \
     fn main() -> i32 { let a: i32 = 41; \
       return a.pick() + a.pick(1); }"
    3;
  expect_sla_error "reject using ext non-pub (BI)"
    "mod hidden_ext { \
       fn secret(value: i32) -> i32 { return value * 10; } \
       pub fn open(value: i32) -> i32 { return value + 1; } } \
     using hidden_ext; \
     fn main() -> i32 { let base: i32 = 4; \
       return base.secret(); }"
    "i32 has no method 'secret' in the slabob subset";
  expect_sla_error "reject using ext ambiguous (BI)"
    "mod a_ext { pub fn double(value: i32) -> i32 \
       { return value * 2; } } \
     mod b_ext { pub fn double(value: i32) -> i32 \
       { return value * 3; } } \
     using a_ext; using b_ext; \
     fn main() -> i32 { let x: i32 = 10; return x.double(); }"
    "Ambiguous static extension call";
  expect_sla_error "reject using ext scope leak (BI)"
    "mod scoped_ext { pub fn triple(value: i32) -> i32 \
       { return value * 3; } } \
     fn helper(x: i32) -> i32 { return x.triple(); } \
     fn main() -> i32 { using scoped_ext; \
       return helper(14); }"
    "i32 has no method 'triple' in the slabob subset";
  expect_run "overload four ops scalar (BI)"
    "struct Vec2 { x: i32, y: i32 } \
     @overload Vec2 { \
       fn +(self: Vec2, other: Vec2) -> Vec2 \
       { return Vec2 { x: self.x + other.x, \
           y: self.y + other.y }; } \
       fn -(self: Vec2, other: Vec2) -> Vec2 \
       { return Vec2 { x: self.x - other.x, \
           y: self.y - other.y }; } \
       fn *(self: Vec2, s: i32) -> Vec2 \
       { return Vec2 { x: self.x * s, y: self.y * s }; } \
       fn /(self: Vec2, s: i32) -> Vec2 \
       { return Vec2 { x: self.x / s, y: self.y / s }; } } \
     fn main() -> i32 { let a = Vec2 { x: 10, y: 20 }; \
       let b = Vec2 { x: 1, y: 2 }; \
       let c = (a + b - b) * 2 / 2; return c.x + c.y; }"
    30;
  expect_run "overload generic target (BI)"
    "struct Box2<T> { v: T } \
     @overload Box2<i32> { \
       fn +(self: Box2<i32>, other: Box2<i32>) -> Box2<i32> \
       { return Box2<i32> { v: self.v + other.v }; } } \
     fn main() -> i32 { let a = Box2<i32> { v: 2 }; \
       let c = a + a; return c.v; }"
    4;
  expect_sla_error "reject overload no matching op (BI)"
    "struct Vec2 { x: i32, y: i32 } \
     @overload Vec2 { fn +(self: Vec2, other: Vec2) -> Vec2 \
       { return Vec2 { x: 1, y: 1 }; } } \
     fn main() -> i32 { let a = Vec2 { x: 2, y: 3 }; \
       let c = a - a; return c.x; }"
    "cannot be used in binary operations";
  expect_run "struct update chained vec field (BI)"
    "struct H { id: i32, items: Vec<i32> } \
     fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(10); v.push(20); \
       let b = H { id: 7, items: v }; \
       let m = H { id: 8, ..b }; \
       let n = H { id: 9, ..m }; \
       return n.id + n.items[0] + n.items[1]; }"
    39;
  expect_run "struct update string field (BI)"
    "struct H { id: i32, name: String } \
     fn bump(base: H) -> H { return H { id: 8, ..base }; } \
     fn main() -> i32 { \
       let b = H { id: 7, name: format(\"hello\") }; \
       let n = bump(b); return n.id + len(n.name); }"
    13;
  expect_run "struct update generic struct (BI)"
    "struct Pair<T> { a: T, b: T } \
     fn main() -> i32 { let p = Pair<i32> { a: 1, b: 2 }; \
       let q = Pair<i32> { a: 10, ..p }; \
       return q.a + q.b; }"
    12;
  expect_sla_error "reject struct update wrong base (BI)"
    "struct P { x: i32, y: i32 } struct Q { x: i32, y: i32 } \
     fn main() -> i32 { let p = Q { x: 1, y: 2 }; \
       let q = P { x: 9, ..p }; return q.x; }"
    "struct update base has type Q, expected P";
  expect_sla_error "reject struct update duplicate field (BI)"
    "struct P { x: i32, y: i32 } \
     fn main() -> i32 { let p = P { x: 1, y: 2 }; \
       let q = P { x: 9, x: 10, ..p }; return q.x; }"
    "duplicate field 'x'";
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
  expect_sla_error "reject slice expr on scalar"
    "fn main() -> i32 { let a = 3; let b = a[0..2]; return 0; }"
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
       println(\"{},{}\", unsafe { len(o.s) }, o.v); \
       if unsafe { str_eq(o.s, \"hi\") } { return 1; }; return 0; }"
    1 "2,3\n";
  expect_run "struct string field assign"
    "struct O { s: ptr } \
     fn main() -> i32 { let o = O { s: \"a\" }; o.s = \"abcd\"; \
       return unsafe { len(o.s) }; }"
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
       unsafe { switch s { \"a\" => { r = 1; }, \"bb\" => { r = 2; }, \
         default => { r = 3; }, }; }; return r; } \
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
  expect_run "slabob tuple struct construct and fields exit42"
    "struct S(i32, i32); fn main() -> i32 { let s = S(40, 2); \
     return s.0 + s.1; }"
    42;
  expect_sla_error "reject recursive struct"
    "struct Node { next: Node } fn main() -> i32 { return 0; }"
    "contains itself";
  (* slabob P0-C: [&self] receivers are accepted now
     (read-only self parameter); this case used to reject. *)
  expect_run "borrow self receiver exit42"
    "struct C { n: i32 } impl C { fn get(&self) -> i32 { return self.n; } } fn main() -> i32 { let c = C { n: 42 }; return c.get(); }"
    42;
  expect_sla_error "reject trait impl"
    "struct C { n: i32 } impl Show for C { } fn main() -> i32 { return 0; }"
    "needs a declared generic trait";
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
  expect_run "slabob float field exit42"
    "struct P { x: f64 } fn main() -> i32 { let mut p = P { x: 1.5 }; \
     p.x = p.x + 0.5; if p.x != 2.0 { return 1; }; return 42; }"
    42;
  (* slabob P0-C: f64 fields are accepted now. *)
  expect_run "float field exit42"
    "struct P { x: f64 } fn main() -> i32 { let p = P { x: 42.0 }; return p.x as i32; }"
    42;
  expect_sla_error "reject duplicate struct field decl"
    "struct P { x: i32, x: i32 } fn main() -> i32 { return 0; }"
    "duplicate field 'x'";
  expect_sla_error "reject unknown type name"
    "fn f(x: Nope) -> i32 { return 0; } fn main() -> i32 { return 0; }"
    "not declared";
  expect_sla_error "reject Vec with_capacity unrefined"
    "@import \"sa_std/io/print.sai\" fn main() -> i32 { let v = Vec::with_capacity(4); return 0; }"
    "cannot infer the Vec element type"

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
       return unsafe { format(\"invalid config: {}\", path) }; } \
     fn main() -> i32 { let err = config_error_message(\"oops\"); \
       println(\"{}\", err); return 0; }"
    0 "invalid config: oops\n";
  (* String returns. *)
  expect_run "string return literal 148"
    "fn get() -> ptr { return \"hi\"; } \
     fn main() -> i32 { if unsafe { len(get()) } != 2 { return 1; }; \
       if !unsafe { str_eq(get(), \"hi\") } { return 2; }; return 0; }"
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
  expect_run_stdout "computed assign in loop (S4c)"
    "fn main() -> i32 { let s = \"a\"; let i = 0; \
       while i < 1 { s = format(\"{}\", i); i += 1; }        println(\"{}\", s); return 0; }"
    0 "0\n";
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
  expect_run "vec pop match Option (S4c)"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); v.push(1); \
       v.push(41); let r = 0; \
       match v.pop() { Some(x) => { r = x; }, None => { r = -1; } }; \
       match v.pop() { Some(x) => { r = r + x; }, None => { r = -2; } }; \
       match v.pop() { Some(x) => { r = -3; }, None => { r = r + 0; } }; \
       return r; }"
    42;
  expect_run "vec string elem accepted (unit 20 slice C)"
    "fn main() -> i32 { let v: Vec<string> = Vec::new(); \
     v.push(\"hello\"); v.push(\"world!\"); \
     let r = 0; if str_eq(v[0], \"hello\") { r = 1; }; \
     if str_eq(v[1], \"world!\") { r = r + 2; }; return r; }"
    3;
  expect_run "vec float elem exit42"
    "fn main() -> i32 { let mut v: Vec<f64> = Vec::new(); v.push(42.0); return v[0] as i32; }"
    42;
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
    "i32 has no method 'push' in the slabob subset";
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
  expect_run "float remainder modelled (slabob)"
    "fn main() -> i32 { let x = 5.5 % 2.0; \
       if x > 1.4 && x < 1.6 { return 42; }; return 1; }"
    42;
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
  expect_run "vec float param exit42"
    "fn f(v: Vec<f64>) -> i32 { return v[0] as i32; } \
     fn main() -> i32 { let mut v: Vec<f64> = Vec::new(); v.push(42.0); return f(v); }"
    42;
  expect_run "float struct field exit42"
    "struct P { x: f64 } fn main() -> i32 { let p = P { x: 42.0 }; return p.x as i32; }"
    42;
  expect_sla_error "reject float switch"
    "fn main() -> i32 { let x = 1.5; \
     switch x { 1 => { return 1; }, default => { return 0; } } }"
    "switch scrutinee";
  expect_sla_error "reject float match"
    "fn main() -> i32 { let x = 1.5; return match x { _ => { 1 }, }; }"
    "match scrutinee";
  expect_run "f32 param exit42"
    "fn f(x: f32) -> i32 { return x as i32; } \
     fn main() -> i32 { return f(42.5); }"
    42;
  expect_run "f32 annotation exit42"
    "fn main() -> i32 { let x: f32 = 42.5; return x as i32; }"
    42;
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
  expect_run "float abs method modelled (slabob)"
    "fn main() -> i32 { let x = -1.5; \
       return x.abs() as i32 + 41; }"
    42;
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
  expect_run_stdout "map remove fused chains"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 7); m.insert(\"b\", 11); m.insert(\"c\", 13); \
     println(\"{},{} {} {} {} {} {}\", \
       m.remove(\"b\").unwrap_or_default(), m.len(), \
       m.get(\"b\").copied().unwrap_or_default(), \
       m.get(\"c\").copied().unwrap_or_default(), \
       m.remove(\"zz\").unwrap_or(99), \
       m.remove(\"a\").unwrap_or_default(), m.len()); \
     m.insert(\"b\", 21); \
     println(\"{},{}\", m.get(\"b\").copied().unwrap_or_default(), \
       m.len()); return 0; }"
    0 "11,2 0 13 99 7 1\n21,2\n";
  expect_run_stdout "map remove int keys last and only"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(1, 10); m.insert(2, 20); \
     println(\"{},{} {} {}\", m.remove(2).unwrap_or_default(), \
       m.len(), m.remove(1).unwrap_or_default(), m.len()); \
     println(\"{}\", m.remove(1).unwrap_or(5)); return 0; }"
    0 "20,1 10 0\n5\n";
  expect_run_stdout "set remove returns present"
    "fn main() -> i32 { let s = HashSet::new(); \
     s.insert(1); s.insert(2); s.insert(3); \
     println(\"{},{},{},{} {}\", s.remove(2), s.remove(9), \
       s.contains(3), s.len(), s.remove(3)); \
     println(\"{},{}\", s.len(), s.contains(1)); return 0; }"
    0 "true,false,true,2 true\n1,true\n";
  expect_run_stdout "set remove string keys"
    "fn main() -> i32 { let s = BTreeSet::new(); \
     s.insert(\"a\"); s.insert(\"b\"); \
     println(\"{},{},{} {}\", s.remove(\"a\"), s.remove(\"a\"), \
       s.contains(\"b\"), s.len()); return 0; }"
    0 "true,false,true 1\n";
  expect_run_stdout "hashmap keys iteration insertion order"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"b\", 2); m.insert(\"a\", 1); m.insert(\"c\", 3); \
     let out = \"\"; let t: i32 = 0; \
     for k in m.keys() { out = format(\"{}{}\", out, k); \
       t = t + m.get(k).copied().unwrap_or_default(); }; \
     println(\"{},{},{}\", out, t, len(m)); return 0; }"
    0 "bac,6,3\n";
  expect_run_stdout "keys free function int map and set"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(3, 30); m.insert(1, 10); m.insert(2, 20); \
     let t: i32 = 0; let n: i32 = 0; \
     for k in keys(m) { t = t + k; n = n + 1; }; \
     let s = HashSet::new(); s.insert(5); s.insert(7); s.insert(5); \
     let u: i32 = 0; for k in keys(s) { u = u + k; }; \
     println(\"{},{},{}\", t, n, u); return 0; }"
    0 "6,3,12\n";
  expect_run_stdout "btree keys iteration sorted"
    "fn main() -> i32 { let m = BTreeMap::new(); \
     m.insert(\"pear\", 3); m.insert(\"apple\", 1); \
     m.insert(\"fig\", 2); m.insert(\"apple\", 9); \
     let out = \"\"; \
     for k in m.keys() { out = format(\"{}{},\", out, k); }; \
     let s = BTreeSet::new(); s.insert(\"z\"); s.insert(\"m\"); \
     s.insert(\"a\"); let out2 = \"\"; \
     for k in keys(s) { out2 = format(\"{}{}\", out2, k); }; \
     println(\"{}{}\", out, out2); return 0; }"
    0 "apple,fig,pear,amz\n";
  expect_run_stdout "keys iteration snapshot mutation"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.insert(\"b\", 2); m.insert(\"c\", 3); \
     let out = \"\"; \
     for k in m.keys() { out = format(\"{}{}\", out, k); \
       m.remove(k).unwrap_or_default(); m.insert(\"z\", 26); }; \
     println(\"{},{},{}\", out, len(m), \
       m.get(\"z\").copied().unwrap_or_default()); return 0; }"
    0 "abc,1,26\n";
  expect_run_stdout "keys iteration break continue empty"
    "fn main() -> i32 { let s = HashSet::new(); \
     s.insert(1); s.insert(2); s.insert(3); s.insert(4); \
     let t: i32 = 0; \
     for k in s.keys() { if k == 2 { continue; }; \
       if k == 4 { break; }; t = t + k; }; \
     let e = HashMap::new(); e.insert(\"x\", 1); e.clear(); \
     let n: i32 = 0; for k in e.keys() { n = n + len(k) as i32; }; \
     println(\"{},{}\", t, n); return 0; }"
    0 "4,0\n";
  expect_run_stdout "keys iteration nested return shadow"
    "fn find() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.insert(\"b\", 2); \
     for k in m.keys() { \
       if str_eq(k, \"b\") { return m.get(k).copied().unwrap_or_default(); }; }; \
     return 0; } \
     fn main() -> i32 { let k = 100; let s = HashSet::new(); \
     s.insert(1); s.insert(2); let t: i32 = 0; \
     for k in s.keys() { for j in keys(s) { t = t + k * j; }; }; \
     println(\"{},{},{}\", find(), t, k); return 0; }"
    0 "2,9,100\n";
  expect_run_stdout "keys iteration borrow spelling and field"
    "@derive(Default) struct M { a: HashMap<string, i32> } \
     fn main() -> i32 { let x = M::default(); \
     x.a.insert(\"b\", 2); x.a.insert(\"a\", 1); \
     let out = \"\"; \
     for k in &x.a.keys() { out = format(\"{}{}\", out, k); }; \
     let out2 = \"\"; \
     for k in &keys(x.a) { out2 = format(\"{}{}\", out2, k); }; \
     println(\"{},{}\", out, out2); return 0; }"
    0 "ba,ba\n";
  expect_run_stdout "keys iteration key reuse and assign"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"aa\", 1); m.insert(\"b\", 2); \
     let t: i32 = 0; \
     for k in m.keys() { let c = k; t = t + len(c) as i32 + len(k) as i32; \
       k = \"zz\"; t = t + len(k) as i32; }; \
     println(\"{}\", t); return 0; }"
    0 "10\n";
  expect_run_stdout "keys break continue keeps outer collections"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"b\", 2); m.insert(\"a\", 1); m.insert(\"c\", 3); \
     let s = HashSet::new(); \
     s.insert(3); s.insert(1); s.insert(2); s.insert(4); \
     let u: i32 = 0; \
     for k in s.keys() { if k == 1 { continue; }; \
       if k == 4 { break; }; u = u + k; }; \
     let snap = \"\"; \
     for k in m.keys() { snap = format(\"{}{}\", snap, k); \
       m.remove(k).unwrap_or_default(); m.insert(\"z\", 26); }; \
     println(\"{},{},{},{}\", u, snap, len(m), len(s)); return 0; }"
    0 "5,bac,1,4\n";
  expect_run "keys method value (face6)"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); let ks = m.keys(); return ks.len(); }"
    1;
  expect_run "keys free bare value (face6)"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); let ks = keys(m); return ks.len(); }"
    1;
  expect_sla_error "reject values iteration"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); let t: i32 = 0; \
     for v in m.values() { t = t + v; }; return t; }"
    "for over values";
  expect_sla_error "reject keys uninferred"
    "fn main() -> i32 { let m = HashMap::new(); \
     for k in m.keys() { println(\"{}\", k); }; return 0; }"
    "not yet inferred";
  expect_sla_error "reject keys non collection"
    "fn main() -> i32 { let xs = 3; \
     for k in xs.keys() { println(\"{}\", k); }; return 0; }"
    "needs a map or set receiver";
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
    "not in the sla unit 10 subset as a value";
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
  expect_sla_error "reject bare map remove"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.remove(\"a\"); return 0; }"
    "remove(k) returns an Option";
  expect_sla_error "reject map contains"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); \
     if m.contains(\"a\") { return 1; }; return 0; }"
    "no method 'contains'";
  expect_sla_error "reject set get"
    "fn main() -> i32 { let s = HashSet::new(); s.insert(1); \
     let x = s.get(1).copied().unwrap_or_default(); return x; }"
    "HashSet has no method 'get' in sla unit 10";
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
  expect_run "borrow expr outside call arg (unit 21 S3a)"
    "fn main() -> i32 { let a = [1, 2]; let b = ^a; return b[0]; }" 1;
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
  (* slabob P0-H: closure block bodies are accepted now. *)
  expect_run "closure block body exit42"
    "fn main() -> i32 { let f = |x: int| { x + 1 }; return f(41); }"
    42;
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
  expect_run_stdout "option unwrap_or_default plain"
    "fn main() -> i32 { let s: Option<i32> = Some(7); \
     let n: Option<i32> = None; \
     let b: Option<bool> = None; \
     let t: Option<string> = Some(\"hi\"); \
     let e: Option<string> = None; \
     println(\"{},{},{}\", s.unwrap_or_default(), \
     n.unwrap_or_default(), if b.unwrap_or_default() { 1 } else { 0 }); \
     println(\"{}\", t.unwrap_or_default()); \
     println(\"len={}\", len(e.unwrap_or_default())); return 0; }"
    0 "7,0,0\nhi\nlen=0\n";
  expect_run_stdout "option copied plain and chained"
    "fn main() -> i32 { let s: Option<i32> = Some(7); \
     let n: Option<i32> = None; \
     let c: Option<i32> = s.copied(); \
     println(\"{},{},{}\", c.unwrap_or_default(), \
     s.copied().unwrap_or_default(), \
     n.copied().unwrap_or_default()); return 0; }"
    0 "7,7,0\n";
  expect_run_stdout "option unwrap_or_default struct payload"
    "struct Payload { value: i32 } \
     fn main() -> i32 { \
     let s: Option<Payload> = Some(Payload { value: 11 }); \
     let n: Option<Payload> = None; \
     println(\"{},{}\", s.unwrap_or_default().value, \
     n.unwrap_or_default().value); return 0; }"
    0 "11,0\n";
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
  expect_run "generic enum decl (unit 21 S4d)"
    "enum E<T> { A(T), B } \
     fn main() -> i32 { let e = E<int>::A(3); \
     match e { E::A(v) => { return v; }, E::B => { return 0; } } }"
    3;
  expect_sla_error "reject generic impl"
    "struct Box<T> { v: T } \
     impl Box<T> { fn get(self) -> i32 { return 0; } } \
     fn main() -> i32 { return 0; }"
    "type 'T' is not declared in this program";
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
  expect_run "vec assign from field in loop no double free c14c"
    "struct Dm { q: Vec<u32>, r: u32 } \
     fn make(n: i64) -> Dm { let q: Vec<u32> = Vec::new(); \
     let i: i64 = 0; \
     while i < n { q.push(1000 + (i as u32)); i = i + 1; } \
     return Dm { q: q, r: 7 }; } \
     fn main() -> i32 { let round: i64 = 0; \
     while round < 20 { let work: Vec<u32> = Vec::new(); \
     let chunks: Vec<u32> = Vec::new(); let iter: i64 = 0; \
     while iter < 84 { let dm: Dm = make(78 - (iter / 2)); \
     chunks.push(dm.r); work = dm.q; \
     let churn: Vec<u32> = Vec::new(); let j: i64 = 0; \
     while j < 128 { churn.push(9999); j = j + 1; } \
     let expect: u64 = 0; let k: i64 = 0; \
     while k < len(work) { expect = expect + 1000 + (k as u64); \
     k = k + 1; } \
     let sum: u64 = 0; let m: i64 = 0; \
     while m < len(work) { sum = sum + (work[m] as u64); \
     m = m + 1; } \
     if sum != expect { return 1; }; iter = iter + 1; } \
     round = round + 1; } return 7; }"
    7;
  expect_run "fixed array indexed owned field copy inside loop"
    "struct LoopRow { data: Vec<i32> } \
     struct LoopCopy { data: Vec<i32> } \
     fn take(v: Vec<i32>) -> u64 { return len(v); } \
     fn main() -> i32 { \
     let a: Vec<i32> = Vec::new(); a.push(10); \
     let b: Vec<i32> = Vec::new(); b.push(20); \
     let rows = [LoopRow { data: a }, LoopRow { data: b }]; \
     let i: i64 = 0; while i < 2 { \
     let copy = LoopCopy { data: rows[i].data }; \
     if take(copy.data) != 1 { return 1; }; \
     if take(rows[i].data) != 1 { return 1; }; \
     i = i + 1; }; \
     if len(rows[0].data) != 1 { return 2; }; \
     if len(rows[1].data) != 1 { return 3; }; return 7; }"
    7;
  expect_sla_error "reject vec indexed field move across loop"
    "struct LoopRow { data: Vec<i32> } \
     fn take(v: Vec<i32>) -> u64 { return len(v); } \
     fn main() -> i32 { let rows: Vec<LoopRow> = Vec::new(); \
     let a: Vec<i32> = Vec::new(); a.push(10); \
     rows.push(LoopRow { data: a }); \
     let b: Vec<i32> = Vec::new(); b.push(20); \
     rows.push(LoopRow { data: b }); \
     let i: i64 = 0; while i < 2 { \
     if take(rows[i].data) != 1 { return 1; }; \
     i = i + 1; }; return 0; }"
    "LoopConditionalConsume";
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
     fn with1(a0: ptr) -> FixedArrayPtrArgs { unsafe { \
     return FixedArrayPtrArgs { count: 1, \
     values: [a0, \"\", \"\", \"\"] }; } } \
     fn main() -> i32 { let args = with1(\"hello\"); \
     if args.count != 1 { return 1; }; \
     if unsafe { len(args.values[0]) } != 5 { return 2; }; \
     if unsafe { len(args.values[1]) } != 0 { return 3; }; return 7; }"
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

(* Unit 21 S4d: @derive minimal subset (@derive(Clone) is
   satisfied by the builtin deep-copy [.clone()]).  Async
   semantics are BA (true suspension, see test_ba_async);
   the two cases below keep the S4d surface shapes under the
   original Zig semantics: an async call constructs a future,
   [.await] in a sync function block-on polls it. *)
let test_s4d () =
  expect_run "s4d async fn with await"
    "async fn add(a: i32, b: i32) -> i32 { return a + b; } \
     async fn main2() -> i32 { let x = add(20, 22).await; \
     return x + 1; } \
     fn main() -> i32 { return main2().await; }"
    43;
  expect_run "s4d pub async fn and async method"
    "struct C { n: i32 } \
     impl C { async fn bump(self) -> i32 { return self.n + 1; } } \
     pub async fn run_go() -> i32 { let c = C { n: 41 }; \
     return c.bump().await; } \
     fn main() -> i32 { return run_go().await; }"
    42;
  expect_run "s4d derive Clone struct deep copy"
    "@derive(Clone) struct Bag { xs: Vec<i32>, n: i32 } \
     fn main() -> i32 { let b = Bag { xs: Vec::new(), n: 7 }; \
     b.xs.push(5); let c = b.clone(); c.xs.push(9); c.xs[0] = 99; \
     if b.xs.len() != 1 { return 1; }; \
     if b.xs[0] != 5 { return 2; }; \
     if c.n != 7 { return 3; }; return 4; }"
    4;
  expect_run "s4d derive Clone pub enum"
    "@derive(Clone) pub enum Shape { Dot, List(Vec<i32>) } \
     fn main() -> i32 { let vs: Vec<i32> = Vec::new(); vs.push(3); \
     let s = Shape::List(vs); let s2 = s.clone(); \
     match s2 { Shape::List(w) => { w.push(5); \
     if w.len() != 2 { return 1; }; }, _ => { return 2; } }; \
     match s { Shape::List(w) => { \
     if w.len() != 1 { return 3; }; }, _ => { return 4; } }; \
     return 5; }"
    5;
  expect_sla_error "s4d await of non-future rejected"
    "fn main() -> i32 { return await 1; }"
    "await of a non-future";
  expect_run "s4d derive PartialEq struct fields"
    "@derive(PartialEq) struct P { x: i32, ok: bool, name: string } \
     fn main() -> i32 { let a = P { x: 3, ok: true, name: \"hi\" }; \
     let b = P { x: 3, ok: true, name: \"hi\" }; \
     let c = P { x: 4, ok: true, name: \"hi\" }; \
     let d = P { x: 3, ok: false, name: \"hi\" }; \
     let e = P { x: 3, ok: true, name: \"yo\" }; \
     if !a.eq(b) { return 1; }; if a.eq(c) { return 2; }; \
     if a.eq(d) { return 3; }; if a.eq(e) { return 4; }; return 5; }"
    5;
  expect_run "s4d derive Debug struct format"
    "@derive(Debug) struct P { x: i32, ok: bool } \
     fn main() -> i32 { let a = P { x: 3, ok: true }; \
     if !str_eq(a.debug(), \"P { x: 3, ok: true }\") { return 1; }; \
     return 2; }"
    2;
  expect_run "s4d derive Clone Debug PartialEq combined nested"
    "@derive(Clone, Debug, PartialEq) struct Inner { n: i32 } \
     @derive(Debug, PartialEq) struct Outer { inner: Inner, tag: i32 } \
     fn main() -> i32 { let a = Outer { inner: Inner { n: 7 }, tag: 1 }; \
     let b = Outer { inner: Inner { n: 7 }, tag: 1 }; \
     if !a.eq(b) { return 1; }; \
     if !str_eq(a.debug(), \"Outer { inner: Inner { n: 7 }, tag: 1 }\") \
       { return 2; }; return 3; }"
    3;
  expect_run "s4d derive PartialEq Debug empty struct"
    "@derive(Debug, PartialEq) struct Unit { } \
     fn main() -> i32 { let a = Unit { }; let b = Unit { }; \
     if !a.eq(b) { return 1; }; \
     if !str_eq(a.debug(), \"Unit {}\") { return 2; }; return 3; }"
    3;
  expect_run "s4d derive Eq Hash Default Copy struct"
    "@derive(Eq, Hash, Default, Copy) struct C { n: i32, ok: bool } \
     fn main() -> i32 { let a = C::default(); \
     if a.n != 0 { return 1; }; if a.ok { return 2; }; \
     let b = C { n: 0, ok: false }; \
     if !a.eq(b) { return 3; }; \
     if a.hash() != b.hash() { return 4; }; \
     let c = C { n: 1, ok: false }; \
     if a.eq(c) { return 5; }; \
     if a.hash() == c.hash() { return 6; }; return 7; }"
    7;
  expect_run "z1 derive Ord native struct ordering"
    "@derive(Ord) struct C { n: i32 } \
     fn main() -> i32 { let a = C { n: 1 }; let b = C { n: 2 }; \
     if a < b && b > a && a <= a && a >= a { return 42; } return 1; }"
    42;
  expect_sla_error "s4d derive Copy Vec field rejected loudly"
    "@derive(Copy) struct C { xs: Vec<i32> } \
     fn main() -> i32 { return 0; }"
    "field 'xs' has a type outside the sla unit 21 S4d derive subset";
  expect_sla_error "s4d derive Copy string field rejected loudly"
    "@derive(Copy) struct C { name: string } \
     fn main() -> i32 { return 0; }"
    "field 'name' has a type outside the sla unit 21 S4d derive subset";
  expect_sla_error "s4d derive Hash float field rejected loudly"
    "@derive(Hash) struct C { o: Option<f64> } \
     fn main() -> i32 { return 0; }"
    "field 'o' has a type outside the sla unit 21 S4d derive subset";
  expect_sla_error "s4d derive Default empty enum rejected loudly"
    "@derive(Default) enum E { } fn main() -> i32 { return 0; }"
    "empty enum has no default variant";
  expect_run "s4d derive Debug PartialEq enum variants"
    "@derive(Debug, PartialEq) struct Inner { n: i32 } \
     @derive(Clone, Debug, PartialEq) \
     enum E { A, B(i32, string), C { x: Inner, ok: bool } } \
     fn main() -> i32 { \
     let a = E::B(3, \"hi\"); let b = E::B(3, \"hi\"); \
     let c = E::B(3, \"yo\"); \
     let d = E::C { x: Inner { n: 7 }, ok: true }; \
     let e = E::C { x: Inner { n: 7 }, ok: true }; \
     if !a.eq(b) { return 1; }; if a.eq(c) { return 2; }; \
     if a.eq(E::A) { return 3; }; if !d.eq(e) { return 4; }; \
     if !str_eq(a.debug(), \"B(3, hi)\") { return 5; }; \
     if !str_eq(d.debug(), \"C { x: Inner { n: 7 }, ok: true }\") \
       { return 6; }; \
     if !str_eq(E::A.debug(), \"A\") { return 7; }; return 8; }"
    8;
  expect_run "s4d derive PartialEq enum struct string payload"
    "@derive(PartialEq) enum E { C { label: string, n: i32 }, D } \
     fn main() -> i32 { \
     let a = E::C { label: \"hi\", n: 1 }; \
     let b = E::C { label: \"hi\", n: 1 }; \
     let c = E::C { label: \"yo\", n: 1 }; \
     if !a.eq(b) { return 1; }; if a.eq(c) { return 2; }; \
     if a.eq(E::D) { return 3; }; return 4; }"
    4;
  expect_run "s4d derive Debug PartialEq generic struct"
    "@derive(Debug, PartialEq) struct Inner { n: i32 } \
     @derive(Clone, Debug, PartialEq) struct Box<T> { v: T, tag: i32 } \
     fn main() -> i32 { \
     let a = Box<int> { v: 5, tag: 1 }; \
     let b = Box<int> { v: 5, tag: 1 }; \
     let c = Box<string> { v: \"hi\", tag: 2 }; \
     let d = Box<string> { v: \"yo\", tag: 2 }; \
     let e = Box<Inner> { v: Inner { n: 7 }, tag: 3 }; \
     if !a.eq(b) { return 1; }; if c.eq(d) { return 2; }; \
     if !str_eq(a.debug(), \"Box { v: 5, tag: 1 }\") { return 3; }; \
     if !str_eq(c.debug(), \"Box { v: hi, tag: 2 }\") { return 4; }; \
     if !str_eq(e.debug(), \"Box { v: Inner { n: 7 }, tag: 3 }\") \
       { return 5; }; return 6; }"
    6;
  expect_run "s4d derive generic struct two params nested field"
    "@derive(Debug, PartialEq) struct Box<T> { v: T } \
     @derive(Debug, PartialEq) struct Pair<T, U> { a: T, b: U } \
     @derive(Debug, PartialEq) struct Wrap { inner: Box<int> } \
     fn main() -> i32 { \
     let p = Pair<int, bool> { a: 3, b: true }; \
     let q = Pair<int, bool> { a: 3, b: false }; \
     if p.eq(q) { return 1; }; \
     if !str_eq(p.debug(), \"Pair { a: 3, b: true }\") { return 2; }; \
     let w = Wrap { inner: Box<int> { v: 9 } }; \
     let w2 = Wrap { inner: Box<int> { v: 9 } }; \
     if !w.eq(w2) { return 3; }; \
     if !str_eq(w.debug(), \"Wrap { inner: Box { v: 9 } }\") \
       { return 4; }; return 5; }"
    5;
  expect_run "s4d derive container enum payloads"
    "@derive(Debug, PartialEq, Hash, Default) \
     enum E { A, B(Vec<string>, Option<i32>), C { xs: Vec<i32> } } \
     fn main() -> i32 { \
     let vs: Vec<string> = Vec::new(); vs.push(\"hi\"); \
     let a = E::B(vs, Some(3)); \
     if !str_eq(a.debug(), \"B([hi], Some(3))\") { return 1; }; \
     let b = E::C { xs: Vec::new() }; \
     if !str_eq(b.debug(), \"C { xs: [] }\") { return 2; }; \
     if !str_eq(E::default().debug(), \"A\") { return 3; }; \
     if a.eq(b) { return 4; }; \
     let a2 = E::B(vs, Some(3)); \
     if !a.eq(a2) { return 5; }; \
     if a.hash() != a2.hash() { return 6; }; \
     if a.hash() == b.hash() { return 7; }; return 8; }"
    8;
  expect_run "s4d derive generic struct container field"
    "@derive(Debug, PartialEq, Hash, Default) \
     struct C<T> { xs: Vec<T>, v: T } \
     fn main() -> i32 { let a = C<int>::default(); \
     if !str_eq(a.debug(), \"C { xs: [], v: 0 }\") { return 1; }; \
     let b = C<string> { xs: Vec::new(), v: \"hi\" }; \
     b.xs.push(\"yo\"); \
     if !str_eq(b.debug(), \"C { xs: [yo], v: hi }\") { return 2; }; \
     let b2 = C<string> { xs: Vec::new(), v: \"hi\" }; \
     b2.xs.push(\"yo\"); \
     if !b.eq(b2) { return 3; }; \
     if b.hash() != b2.hash() { return 4; }; return 5; }"
    5;
  expect_run "s4d derive generic container instantiation"
    "@derive(Debug, PartialEq) struct Box<T> { v: T } \
     fn main() -> i32 { let a = Box<Vec<i32>> { v: Vec::new() }; \
     a.v.push(7); \
     let b = Box<Vec<i32>> { v: Vec::new() }; b.v.push(7); \
     if !a.eq(b) { return 1; }; \
     if !str_eq(a.debug(), \"Box { v: [7] }\") { return 2; }; \
     return 3; }"
    3;
  expect_sla_error "s4d derive generic Hash float instantiation rejected"
    "@derive(Hash) struct Box<T> { v: T } \
     fn main() -> i32 { let a = Box<Option<f64>> { v: None }; \
     return a.hash() as i32; }"
    "field 'v' of instantiation 'Box____sla_opt_f64' has a type outside \
     the sla unit 21 S4d derive subset";
  expect_run "s4d derive container struct fields"
    "@derive(Clone, Debug, PartialEq, Eq, Hash, Default) \
     struct Bag { xs: Vec<i32>, name: string, o: Option<i32>, \
       a: [i32; 2], b: Box<i32>, r: Result<i32, string>, \
       c: RefCell<i32> } \
     fn main() -> i32 { let x = Bag::default(); \
     if !str_eq(x.debug(), \
       \"Bag { xs: [], name: , o: None, a: [0, 0], b: 0, \
         r: Ok(0), c: 0 }\") { return 1; }; \
     let y = Bag { xs: Vec::new(), name: \"hi\", o: Some(5), \
       a: [1, 2], b: Box::new(3), r: Ok(4), c: RefCell::new(6) }; \
     y.xs.push(7); y.xs.push(8); \
     if !str_eq(y.debug(), \
       \"Bag { xs: [7, 8], name: hi, o: Some(5), a: [1, 2], \
         b: 3, r: Ok(4), c: 6 }\") { return 2; }; \
     let z = y.clone(); \
     if y != z { return 3; }; \
     if y.hash() != z.hash() { return 4; }; \
     z.xs.push(9); if y == z { return 5; }; \
     if x == y { return 6; }; \
     if !str_eq(format(\"{:?}\", y), y.debug()) { return 7; }; \
     return 8; }"
    8;
  expect_run "s4d derive nested vec and vec of struct"
    "@derive(Debug, PartialEq, Hash) struct Inner { n: i32 } \
     @derive(Debug, PartialEq, Hash) \
     struct Outer { grid: Vec<Vec<i32>>, items: Vec<Inner> } \
     fn main() -> i32 { \
     let a = Outer { grid: Vec::new(), items: Vec::new() }; \
     let row: Vec<i32> = Vec::new(); row.push(1); row.push(2); \
     a.grid.push(row); a.items.push(Inner { n: 7 }); \
     if !str_eq(a.debug(), \
       \"Outer { grid: [[1, 2]], items: [Inner { n: 7 }] }\") \
       { return 1; }; \
     let b = Outer { grid: Vec::new(), items: Vec::new() }; \
     let row2: Vec<i32> = Vec::new(); row2.push(1); row2.push(2); \
     b.grid.push(row2); b.items.push(Inner { n: 7 }); \
     if a != b { return 2; }; \
     if a.hash() != b.hash() { return 3; }; \
     b.items[0].n = 8; if a == b { return 4; }; return 5; }"
    5;
  expect_run "s4d derive Default nested generic field"
    "@derive(Debug, Default) struct Box<T> { v: T } \
     @derive(Debug, Default) struct Wrap { inner: Box<int>, n: i32 } \
     fn main() -> i32 { let w = Wrap::default(); \
     if !str_eq(w.debug(), \"Wrap { inner: Box { v: 0 }, n: 0 }\") \
       { return 1; }; return 2; }"
    2;
  expect_sla_error "s4d eq sugar without eq method rejected"
    "struct P { x: i32 } fn main() -> i32 { let a = P { x: 1 }; \
     let b = P { x: 1 }; if a == b { return 1; }; return 0; }"
    "cannot be used in binary operations";
  expect_sla_error "s4d debug placeholder Vec rejected"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     println(\"{:?}\", v); return 0; }"
    "is not in the sla unit 21 S4d subset";
  expect_sla_error "s4d derive duplicate rejected"
    "@derive(Clone, Clone) struct C { n: i32 } \
     fn main() -> i32 { return 0; }"
    "duplicate @derive(Clone)";
  expect_sla_error "s4d derive on fn rejected"
    "@derive(Clone) fn main() -> i32 { return 0; }"
    "expected 'struct', 'union' or 'enum' after @derive(...)";
  (* unit 21 S4d batch: generic enum derive + map/set/slice
     field derive. *)
  expect_run_stdout "s4d generic enum derive full"
    "@derive(Clone, Debug, PartialEq, Eq, Hash, Default) \
     enum E<T> { A, B(T, string), C { x: T, ok: bool } } \
     fn main() -> i32 { \
       let a = E<int>::B(3, \"hi\"); \
       let b: E<int> = E::B(3, \"hi\"); \
       let c = E<string>::C { x: \"yo\", ok: true }; \
       println(\"{}\", a.debug()); \
       println(\"{}\", c.debug()); \
       println(\"{}\", E<int>::default().debug()); \
       if !a.eq(b) { return 1; }; \
       if a.hash() != b.hash() { return 2; }; \
       match a { E::B(v, s) => { println(\"{} {}\", v, s); }, \
                 _ => { return 3; } }; \
       match c { E<string>::C { x, ok } => \
                   { println(\"{} {}\", x, ok); }, \
                 _ => { return 4; } }; \
       if a != b { return 5; }; \
       println(\"{:?}\", a); \
       return 6; }"
    6 "B(3, hi)\nC { x: yo, ok: true }\nA\n3 hi\nyo true\nB(3, hi)\n";
  (* Extended match (binder arm) over a struct variant: the
     extraction patterns bind [x; _] / [_; ok], and [_] must
     skip the field in mono arm_env too. *)
  expect_run "s4d struct variant ext match binder arm"
    "enum E { A, C { x: i32, ok: bool } } \
     fn main() -> i32 { let c = E::C { x: 40, ok: true }; \
       return match c { E::C { x, ok } => { if ok { x + 2 } else { 0 } }, \
                        other => { 0 } }; }"
    42;
  expect_run_stdout "s4d generic enum two params nested"
    "@derive(Debug, PartialEq, Hash, Default) \
     enum Pair2<T, U> { Both(T, U), One { v: T }, None2 } \
     @derive(Debug, PartialEq, Default) \
     struct Wrap { e: Pair2<int, string>, n: i32 } \
     @derive(Debug, PartialEq) \
     enum Tree<T> { Leaf(T), Node(Vec<Tree<T>>) } \
     fn id2<T>(x: Pair2<T, int>) -> i32 { \
       match x { Pair2::Both(v, w) => { return v + w; }, \
                 _ => { return 0; } } } \
     fn main() -> i32 { \
       println(\"{}\", Wrap::default().debug()); \
       let a = Pair2<int, string>::Both(3, \"hi\"); \
       let vs: Vec<Pair2<int, string>> = Vec::new(); \
       vs.push(a.clone()); \
       let o: Option<Pair2<int, string>> = Some(a); \
       match o { Some(v) => { println(\"{}\", v.debug()); }, \
                 None => { return 1; } }; \
       println(\"{}\", vs[0].debug()); \
       let t = Tree<int>::Node(Vec::new()); \
       println(\"{}\", t.debug()); \
       if t == Tree<int>::Leaf(7) { return 3; }; \
       println(\"{}\", id2(Pair2<int, int>::Both(20, 22))); \
       return 4; }"
    4
    "Wrap { e: Both(0, ), n: 0 }\nBoth(3, hi)\nBoth(3, hi)\nNode([])\n42\n";
  expect_run_stdout "s4d generic enum copy"
    "@derive(Clone, Copy, Debug, PartialEq) \
     enum E<T> { B(T), A } \
     fn main() -> i32 { let a = E<int>::B(3); let b = a; \
       println(\"{} {}\", a.debug(), b.debug()); \
       if a != b { return 1; }; return 2; }"
    2 "B(3) B(3)\n";
  expect_sla_error "s4d generic enum copy string instantiation rejected"
    "@derive(Copy) enum E<T> { B(T), A } \
     fn main() -> i32 { let a = E<string>::B(\"x\"); return 0; }"
    "instantiation 'E__ptr'";
  expect_sla_error "s4d generic enum hash float instantiation rejected"
    "@derive(Hash) enum E<T> { B(T), A } \
     fn main() -> i32 { let a = E<f64>::B(1.5); return a.hash(); }"
    "instantiation 'E__f64'";
  expect_sla_error "s4d generic enum literal needs type args"
    "@derive(Debug) enum E<T> { B(T), A } \
     fn main() -> i32 { let a = E::B(3); return 0; }"
    "needs type arguments";
  expect_sla_error "s4d generic enum impl rejected"
    "enum E<T> { B(T), A } \
     impl E { fn f(self) -> i32 { return 1; } } \
     fn main() -> i32 { return 0; }"
    "impl for generic enum 'E'";
  expect_sla_error "s4d generic enum arity rejected"
    "enum E<T> { B(T), A } \
     fn main() -> i32 { let a = E<int, string>::B(3); return 0; }"
    "takes 1 type argument(s), got 2";
  expect_sla_error "s4d generic enum pattern mismatch rejected"
    "@derive(Debug) enum E<T> { B(T), A } enum F { C(i32) } \
     fn main() -> i32 { let f = F::C(1); \
       match f { E<int>::B(v) => { return v; }, _ => { return 0; } } }"
    "on a scrutinee of type F";
  expect_run_stdout "s4d map set slice field derive"
    "@derive(Clone, Debug, PartialEq, Eq, Hash, Default) \
     struct Bag { m: HashMap<string, i32>, s: HashSet<i32>, \
                  xs: &[i32], n: i32 } \
     fn mk(xs: &[i32]) -> Bag { \
       let b = Bag { m: HashMap::new(), s: HashSet::new(), \
                     xs: xs, n: 1 }; \
       b.m.insert(\"a\", 1); b.m.insert(\"b\", 2); \
       b.s.insert(7); b.s.insert(8); return b; } \
     fn main() -> i32 { \
       let arr: [i32; 3] = [10, 20, 30]; \
       let a = mk(__slice_view(arr)); \
       println(\"{}\", a.debug()); \
       println(\"{}\", Bag::default().debug()); \
       let c = a.clone(); \
       if a != c { return 1; }; \
       if a.hash() != c.hash() { return 2; }; \
       c.m.insert(\"a\", 99); \
       if a == c { return 3; }; \
       println(\"{} {} {}\", \
         a.m.get(\"a\").copied().unwrap_or_default(), \
         len(a.m), len(a.xs)); \
       let e = Bag { m: HashMap::new(), s: HashSet::new(), \
                     xs: a.xs, n: 1 }; \
       e.m.insert(\"b\", 2); e.m.insert(\"a\", 1); \
       e.s.insert(8); e.s.insert(7); \
       if a != e { return 4; }; \
       if a.hash() != e.hash() { return 5; }; \
       println(\"{}\", e.debug()); \
       return 6; }"
    6
    "Bag { m: {\"a\": 1, \"b\": 2}, s: {7, 8}, xs: [10, 20, 30], n: 1 }\nBag { m: {}, s: {}, xs: [], n: 0 }\n1 2 3\nBag { m: {\"b\": 2, \"a\": 1}, s: {8, 7}, xs: [10, 20, 30], n: 1 }\n";
  expect_run_stdout "s4d map set kinds and enum payload"
    "@derive(Clone, Debug, PartialEq, Hash, Default) \
     struct M { a: BTreeMap<string, i32>, b: HashMap<i32, i32>, \
                c: BTreeSet<string>, \
                d: Option<HashMap<string, i32>> } \
     @derive(Debug, PartialEq, Hash, Default) \
     enum E2 { Has(HashMap<string, i32>), Slice(&[i32]), Empty } \
     fn main() -> i32 { \
       let x = M::default(); \
       x.a.insert(\"k\", 1); x.b.insert(2, 20); x.c.insert(\"s\"); \
       println(\"{}\", x.debug()); \
       let y = x.clone(); y.a.insert(\"k\", 99); \
       if x == y { return 1; }; \
       println(\"{} {}\", \
         x.a.get(\"k\").copied().unwrap_or_default(), \
         y.a.get(\"k\").copied().unwrap_or_default()); \
       let e = E2::Has(HashMap::new()); \
       println(\"{} {}\", e.debug(), E2::default().debug()); \
       match e { E2::Has(m) => { m.insert(\"q\", 5); \
           println(\"{}\", m.get(\"q\").copied().unwrap_or_default()); }, \
         _ => { return 2; } }; \
       return 4; }"
    4
    "M { a: {\"k\": 1}, b: {2: 20}, c: {\"s\"}, d: None }\n1 99\nHas({}) Has({})\n5\n";
  expect_run_stdout "s4d generic struct map field param return"
    "@derive(Debug, PartialEq, Default) \
     struct Box2<T> { v: T } \
     fn take(m: HashMap<string, i32>) -> HashMap<string, i32> { \
       m.insert(\"z\", 26); return m; } \
     fn main() -> i32 { \
       let bx = Box2<HashMap<string, i32>>::default(); \
       println(\"{}\", bx.debug()); \
       bx.v.insert(\"p\", 3); \
       let bx2 = Box2<HashMap<string, i32>> { v: bx.v }; \
       if bx != bx2 { return 3; }; \
       let m2 = take(bx.v); \
       println(\"{} {}\", \
         m2.get(\"z\").copied().unwrap_or_default(), \
         bx.v.contains_key(\"z\")); \
       return 4; }"
    4 "Box2 { v: {} }\n26 false\n";
  expect_run_stdout "s4d map field assign deep copy"
    "@derive(Clone, Debug, PartialEq, Default) \
     struct M { a: HashMap<string, i32> } \
     fn main() -> i32 { \
       let x = M::default(); x.a.insert(\"k\", 1); \
       let y = M::default(); y.a = x.a; y.a.insert(\"k\", 55); \
       println(\"{} {}\", \
         x.a.get(\"k\").copied().unwrap_or_default(), \
         y.a.get(\"k\").copied().unwrap_or_default()); \
       return 4; }"
    4 "1 55\n";
  expect_sla_error "s4d map field copy rejected"
    "@derive(Copy) struct S { m: HashMap<string, i32> } \
     fn main() -> i32 { return 0; }"
    "@derive(Copy) on struct 'S': field 'm'";
  expect_sla_error "s4d btree i32 key field rejected"
    "struct S { m: BTreeMap<i32, i32> } fn main() -> i32 { return 0; }"
    "BTreeMap with i32 keys";
  expect_sla_error "s4d map value non i32 rejected"
    "struct S { m: HashMap<string, string> } \
     fn main() -> i32 { return 0; }"
    "map values are i32";
  expect_run_stdout "s4d slice field copy default elems"
    "@derive(Clone, Copy, Debug, PartialEq, Hash, Default) \
     struct S { xs: &[i32], n: i32 } \
     @derive(Debug, PartialEq, Hash) struct Inner { v: i32 } \
     @derive(Debug, PartialEq, Hash, Default) \
     struct Outer { items: &[Inner], names: &[string] } \
     fn mk(xs: &[i32]) -> S { return S { xs: xs, n: 9 }; } \
     fn mk2(items: &[Inner], names: &[string]) -> Outer { \
       return Outer { items: items, names: names }; } \
     fn main() -> i32 { \
       let s = S::default(); \
       println(\"{}\", s.debug()); \
       let arr: [i32; 2] = [4, 5]; \
       let s2 = mk(__slice_view(arr)); let s3 = s2; \
       println(\"{} {}\", s2.debug(), s3.debug()); \
       if s2 != s3 { return 2; }; \
       let inners = [Inner { v: 1 }, Inner { v: 2 }]; \
       let strs = [\"x\", \"y\"]; \
       let o = mk2(__slice_view(inners), __slice_view(strs)); \
       println(\"{}\", o.debug()); \
       let o2 = Outer::default(); \
       println(\"{}\", o2.debug()); \
       if o == o2 { return 3; }; \
       return 4; }"
    4
    "S { xs: [], n: 0 }\nS { xs: [4, 5], n: 9 } S { xs: [4, 5], n: 9 }\nOuter { items: [Inner { v: 1 }, Inner { v: 2 }], names: [x, y] }\nOuter { items: [], names: [] }\n";
  expect_sla_error "s4d slice eq float elem rejected"
    "@derive(PartialEq, Eq) struct S { xs: &[f64] } \
     fn main() -> i32 { return 0; }"
    "@derive(Eq) on struct 'S': field 'xs'"
(* Unit 21 S4b-4: extern_final sai seeding (net/globals/os-fd/task/http_server).
   Probe P2 showed seeded fallible unannotated lets already match, so this
   slice is modelling-only (no mono ret_ty change). *)
let expect_compile_import name src =
  try
    ignore
      (Sla_frontend.compile_to_sa ~filename:"/tmp/s4b4_probe.sla" src);
    report name true ""
  with Sla_error.Error (span, msg) ->
    report name false (Sla_error.format ~filename:"<test>" (span, msg))

(* BA async: true suspension / future state machine / task /
   executor, original Zig semantics (sa_plugin_sla 0679f0f
   async tests).  Poll counts are the observable contract:
   ready awaits do not suspend, each defer_ready await costs
   one pending poll. *)
let test_ba_async () =
  expect_run "ba async ready await and future type"
    "async fn step_one() -> int { return 1; } \
     async fn run_async() -> int { \
       let value = step_one().await; return value + 1; } \
     fn main() -> i32 { \
       if run_async().await != 2 { return 1; }; \
       let future: future<int> = step_one(); \
       if future.await != 1 { return 2; }; return 42; }"
    42;
  expect_run "ba defer_ready two awaits resume on third poll"
    "async fn await_two() -> i32 { \
       let a = future::defer_ready(20).await; \
       let b = future::defer_ready(22).await; return a + b; } \
     fn main() -> i32 { let task = task::new(await_two()); \
       if task::poll(task) != false { return 1; }; \
       if task::is_ready(task) != false { return 2; }; \
       if task::poll(task) != false { return 3; }; \
       if task::poll(task) != true { return 4; }; \
       if task::is_ready(task) != true { return 5; }; \
       if task::result(task) != 42 { return 6; }; \
       if task::poll(task) != false { return 7; }; \
       if task::result(task) != 42 { return 8; }; return 42; }"
    42;
  expect_run "ba defer_ready three awaits resume on fourth poll"
    "async fn await_three() -> i32 { \
       let a = future::defer_ready(20).await; \
       let b = future::defer_ready(21).await; \
       let c = future::defer_ready(1).await; return c; } \
     fn main() -> i32 { let task = task::new(await_three()); \
       if task::poll(task) { return 1; }; \
       if task::poll(task) { return 2; }; \
       if task::poll(task) { return 3; }; \
       if task::poll(task) != true { return 4; }; \
       return task::result(task) + 41; }"
    42;
  expect_run "ba nested async pending resume"
    "async fn step(x: i32) -> i32 { \
       let value = future::defer_ready(x).await; return value * 2; } \
     async fn run() -> i32 { \
       let first = step(10).await; \
       let second = step(first + 1).await; return second; } \
     fn main() -> i32 { let task = task::new(run()); \
       if task::poll(task) { return 1; }; \
       if task::poll(task) { return 2; }; \
       if task::poll(task) != true { return 3; }; \
       return task::result(task); }"
    42;
  expect_run "ba pending await stays pending"
    "async fn wait_pending() -> i32 { \
       let value = future::pending::<i32>().await; return value + 1; } \
     fn main() -> i32 { let task = task::new(wait_pending()); \
       if task::poll(task) { return 1; }; \
       if task::is_ready(task) { return 2; }; \
       if task::state(task) != 0 { return 3; }; return 42; }"
    42;
  expect_run "ba loop await interleave independent tasks"
    "async fn spin_count(n: i32) -> i32 { let i: i32 = 0; \
       while i < n { \
         let tick: i32 = future::defer_ready(0).await; \
         i = i + 1 + tick; } return i; } \
     fn main() -> i32 { \
       let ta = task::new(spin_count(10)); \
       let tb = task::new(spin_count(50)); \
       let guard: i32 = 0; \
       while task::poll(tb) == false { guard = guard + 1; \
         if guard > 100000 { return 1; }; \
         let step: bool = task::poll(ta); } \
       if task::result(ta) != 10 { return 2; }; \
       if task::result(tb) != 50 { return 3; }; return 42; }"
    42;
  expect_run "ba loop repoll after pending completes"
    "async fn spin_repoll(tag: i32) -> i32 { let i: i32 = 0; \
       while i < 1 { \
         let tick: i32 = future::defer_ready(0).await; \
         i = i + 1 + tick; } return tag; } \
     fn main() -> i32 { let t = task::new(spin_repoll(7)); \
       if task::poll(t) { return 1; }; \
       if task::poll(t) != true { return 2; }; \
       return task::result(t) + 35; }"
    42;
  expect_run "ba future parameter ready and pending"
    "async fn await_param(fut: future<i32>) -> i32 { \
       let value = fut.await; return value + 1; } \
     fn main() -> i32 { \
       let t = task::new(await_param(future::ready(40))); \
       if task::poll(t) != true { return 1; }; \
       if task::result(t) != 41 { return 2; }; \
       let u = task::new(await_param(future::pending::<i32>())); \
       if task::poll(u) { return 3; }; return 42; }"
    42;
  expect_run "ba local future awaits"
    "async fn await_local_two() -> i32 { \
       let left = future::defer_ready(20); let a = left.await; \
       let right = future::defer_ready(22); let b = right.await; \
       return a + b; } \
     fn main() -> i32 { let task = task::new(await_local_two()); \
       if task::poll(task) { return 1; }; \
       if task::poll(task) { return 2; }; \
       if task::poll(task) != true { return 3; }; \
       return task::result(task); }"
    42;
  expect_run "ba branch await and post-bind addend"
    "async fn branch_await(flag: bool) -> i32 { let x: i32 = 0; \
       if flag { x = future::defer_ready(10).await; } \
       else { x = future::defer_ready(20).await; }; return x + 1; } \
     async fn post_addend() -> i32 { \
       let a = future::defer_ready(20).await + 22; return a; } \
     fn main() -> i32 { \
       if branch_await(true).await != 11 { return 1; }; \
       if branch_await(false).await != 21 { return 2; }; \
       return post_addend().await; }"
    42;
  expect_run "ba task ready poll once and state"
    "fn main() -> i32 { \
       let task = task::new(future::ready(41)); \
       if task::state(task) != 0 { return 1; }; \
       if task::poll(task) != true { return 2; }; \
       if task::state(task) != 1 { return 3; }; \
       if task::poll(task) { return 4; }; \
       return task::result(task) + 1; }"
    42;
  expect_run "ba join2 ready pending and awaited pair"
    "async fn joined_sum() -> i32 { \
       let pair = future::join2(future::defer_ready(20), \
                                 future::ready(22)).await; \
       return future::pair_left(pair) + future::pair_right(pair); } \
     fn main() -> i32 { \
       let t = task::new(future::join2(future::ready(11), \
                                        future::ready(31))); \
       if task::poll(t) != true { return 1; }; \
       let pair = task::result(t); \
       if future::pair_left(pair) != 11 { return 2; }; \
       if future::pair_right(pair) != 31 { return 3; }; \
       let u = task::new(future::join2(future::ready(7), \
                                        future::pending::<i32>())); \
       if task::poll(u) { return 4; }; \
       return joined_sum().await; }"
    42;
  expect_run "ba select2 left right pending"
    "fn main() -> i32 { \
       let t = task::new(future::select2(future::ready(13), \
                                          future::pending::<i32>())); \
       if task::poll(t) != true { return 1; }; \
       if future::either_side(task::result(t)) != 1 { return 2; }; \
       if future::either_left(task::result(t)) != 13 { return 3; }; \
       let u = task::new(future::select2(future::pending::<i32>(), \
                                          future::ready(29))); \
       if task::poll(u) != true { return 4; }; \
       if future::either_side(task::result(u)) != 2 { return 5; }; \
       if future::either_right(task::result(u)) != 29 { return 6; }; \
       let v = task::new(future::select2(future::pending::<i32>(), \
                                          future::pending::<i32>())); \
       if task::poll(v) { return 7; }; return 42; }"
    42;
  expect_run "ba poll ready pending value"
    "fn main() -> i32 { let p = poll::ready(42); \
       if poll::is_pending(p) { return 1; }; \
       if poll::is_ready(p) != true { return 2; }; \
       if poll::value(p) != 42 { return 3; }; \
       let q = poll::pending::<i32>(); \
       if poll::is_ready(q) { return 4; }; \
       if poll::is_pending(q) != true { return 5; }; return 42; }"
    42;
  expect_run "ba executor array poll count and one"
    "fn main() -> i32 { \
       let first = task::new(future::ready(1)); \
       let second = task::new(future::ready(2)); \
       let third = task::new(future::ready(3)); \
       let tasks = [first, second, third]; \
       let executor = executor::new(tasks); \
       if executor::poll_ready_count(executor) != 3 { return 1; }; \
       let pending = task::new(future::pending::<i32>()); \
       let ptasks = [pending]; \
       let pexecutor = executor::new(ptasks); \
       if executor::poll_one(pexecutor, 0) { return 2; }; \
       if executor::poll_ready_count(pexecutor) != 0 { return 3; }; \
       return 42; }"
    42;
  expect_run "ba executor vec poll count and one"
    "fn main() -> i32 { \
       let tasks: Vec<Task<i32>> = Vec::new(); \
       tasks.push(task::new(future::ready(7))); \
       tasks.push(task::new(future::pending::<i32>())); \
       let executor = executor::new(tasks); \
       if executor::poll_one(executor, 0) != true { return 1; }; \
       if executor::poll_one(executor, 1) { return 2; }; \
       if executor::poll_ready_count(executor) != 1 { return 3; }; \
       return 42; }"
    42;
  expect_run "ba async method self capture across await"
    "struct C { n: i32 } \
     impl C { async fn bump(self) -> i32 { \
       let v = future::defer_ready(self.n).await; return v + 1; } } \
     fn main() -> i32 { let c = C { n: 41 }; \
       let task = task::new(c.bump()); \
       if task::poll(task) { return 1; }; \
       if task::poll(task) != true { return 2; }; \
       return task::result(task); }"
    42;
  expect_run "ba async not run until polled"
    "async fn side() -> i32 { \
       let v = future::defer_ready(1).await; return v; } \
     fn main() -> i32 { let fut = side(); \
       let task = task::new(fut); \
       if task::is_ready(task) { return 1; }; \
       if task::poll(task) { return 2; }; \
       if task::poll(task) != true { return 3; }; return 42; }"
    42;
  expect_sla_error "ba await non-future rejected"
    "async fn f() -> i32 { let x = 1; return x.await; } \
     fn main() -> i32 { return f().await; }"
    "await of a non-future";
  expect_sla_error "ba string future rejected"
    "async fn f() -> string { return \"hi\"; } \
     fn main() -> i32 { return 0; }"
    "future element type is not in the async subset";
  expect_run "ba generic async unused compiles"
    "async fn id<T>(x: T) -> T { return x; } \
     fn main() -> i32 { return 0; }"
    0

(* BE async continuation: delay_ms timer future, blocking
   thread_sleep/thread::sleep, Vec<future<T>> queue with
   while-let drain, defer across suspension.  Shapes mirror
   the original test_unit_async_await_loop_future,
   test_unit_async_while_let_future_queue_direct,
   test_unit_async_block_on_direct (sleep-in-async part) and
   rosetta 136.  Timing assertions keep the original
   guard-count form (sleep 1ms per repoll, guard floor well
   under the nominal delay) so they are not wall-clock
   exact. *)
let test_be_async () =
  expect_run "be delay_ms first poll pending then ready"
    "@import \"sa_std/timer.sla\"\n\
     @import \"sa_std/time.sla\"\n\
     fn main() -> i32 { \
       let t = task::new(delay_ms(30)); \
       if task::poll(t) { return 1; }; \
       let guard: i32 = 0; \
       while task::poll(t) == false { guard = guard + 1; \
         if guard > 2000 { return 2; }; \
         thread_sleep(Duration::from_millis(1)); } \
       if task::result(t) != 0 { return 3; }; \
       if guard < 5 { return 4; }; \
       let z = task::new(delay_ms(0)); \
       if task::poll(z) != true { return 5; }; return 42; }"
    42;
  expect_run "be delayed_tag task drive and select2 earlier deadline"
    "async fn delayed_tag(ms: u64, tag: i32) -> i32 { \
       let tick: i32 = delay_ms(ms).await; return tag + tick; } \
     fn main() -> i32 { \
       let t = task::new(delayed_tag(30, 100)); \
       let guard: i32 = 0; \
       while task::poll(t) == false { guard = guard + 1; \
         if guard > 2000 { return 1; }; \
         thread_sleep(Duration::from_millis(1)); } \
       if task::result(t) != 100 { return 2; }; \
       let race = future::select2(delayed_tag(30, 100), \
                                   delayed_tag(400, 200)); \
       let rt = task::new(race); guard = 0; \
       while task::poll(rt) == false { guard = guard + 1; \
         if guard > 5000 { return 3; }; \
         thread_sleep(Duration::from_millis(1)); } \
       if future::either_side(task::result(rt)) != 1 { return 4; }; \
       if future::either_left(task::result(rt)) != 100 { return 5; }; \
       let race2 = future::select2(delayed_tag(400, 100), \
                                    delayed_tag(10, 200)); \
       let rt2 = task::new(race2); guard = 0; \
       while task::poll(rt2) == false { guard = guard + 1; \
         if guard > 5000 { return 6; }; \
         thread_sleep(Duration::from_millis(1)); } \
       if future::either_side(task::result(rt2)) != 2 { return 7; }; \
       if future::either_right(task::result(rt2)) != 200 { return 8; }; \
       return 42; }"
    42;
  expect_run "be two sequential delays suspend twice"
    "async fn two_delays() -> i32 { \
       let a: i32 = delay_ms(15).await; \
       let b: i32 = delay_ms(15).await; return a + b + 42; } \
     fn main() -> i32 { \
       let t = task::new(two_delays()); \
       if task::poll(t) { return 1; }; \
       let guard: i32 = 0; \
       while task::poll(t) == false { guard = guard + 1; \
         if guard > 2000 { return 2; }; \
         thread::sleep(Duration::from_millis(1)); } \
       if task::result(t) != 42 { return 3; }; \
       if guard < 10 { return 4; }; return 42; }"
    42;
  expect_run "be thread sleep inside async fn"
    "async fn delayed_ready_value() -> i32 { \
       thread::sleep(Duration::from_millis(0)); return 7; } \
     fn main() -> i32 { \
       let t = task::new(delayed_ready_value()); \
       if task::poll(t) != true { return 1; }; \
       if task::result(t) != 7 { return 2; }; \
       let d = Duration::from_millis(1); thread::sleep(d); \
       return 42; }"
    42;
  expect_run "be vec future queue while let drain lifo"
    "async fn q1() -> i32 { 1 } \
     async fn q2() -> i32 { \
       let v = future::defer_ready(2).await; return v; } \
     async fn q3() -> i32 { 3 } \
     fn main() -> i32 { \
       let queue = vec(q1(), q2(), q3()); \
       let total = 0; \
       while let Some(task) = queue.pop() { \
         let resolved = task.await; \
         total = total * 10 + resolved; } \
       if total != 321 { return 1; }; \
       let queue2: Vec<future<i32>> = Vec::new(); \
       queue2.push(q1()); queue2.push(q3()); \
       let sum = 0; \
       while let Some(task) = queue2.pop() { \
         sum = sum + task.await; } \
       if sum != 4 { return 2; }; return 42; }"
    42;
  expect_run "be while let scalar vec pop continue"
    "fn main() -> i32 { \
       let nums: Vec<i32> = Vec::new(); \
       nums.push(10); nums.push(20); nums.push(12); \
       let sum = 0; \
       while let Some(n) = nums.pop() { \
         if n == 20 { continue; }; sum = sum + n; } \
       if sum != 22 { return 1; }; return 42; }"
    42;
  expect_run "be defer snapshot across suspension"
    "fn check_snapshot(x: i32) -> i32 { \
       if x != 0 { panic(9101); }; return x; } \
     async fn defer_across() -> i32 { \
       let v = 0; defer check_snapshot(v); \
       v = future::defer_ready(41).await; return v + 1; } \
     fn main() -> i32 { return defer_across().await; }"
    42;
  expect_run "be user defined delay_ms wins"
    "fn delay_ms(x: i32) -> i32 { return x + 1; } \
     fn main() -> i32 { return delay_ms(41); }"
    42;
  expect_sla_error "be delay_ms arity rejected"
    "fn main() -> i32 { let t = delay_ms(); return 42; }"
    "delay_ms takes one argument";
  expect_sla_error "be while let non-some pattern rejected"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       while let Ok(x) = v.pop() { return x; } return 42; }"
    "while-let pattern is not in the sla subset";
  expect_sla_error "be async while let drain rejected loud"
    "async fn q1() -> i32 { 1 } \
     async fn drain() -> i32 { \
       let queue = vec(q1()); let total = 0; \
       while let Some(task) = queue.pop() { \
         total = total + task.await; } \
       return total; } \
     fn main() -> i32 { return drain().await + 41; }"
    "await inside an if/match/closure expression"

let test_unit21_s4b4 () =
  expect_compile_import "s4b4 net fallible unannotated let match (P1 direct)"
    "@import \"sa_std/net.sai\"\n@import \"sa_std/string.sa\"\n\
     fn main() -> i32 { \
     let rl = sa_net_tcp_listener_bind(STR_PTR(\"127.0.0.1\"), \
     STR_LEN(\"127.0.0.1\"), 0); \
     let lh: u64 = 0; \
     match rl { Ok(h) => { lh = h; }, Err(e) => { return 1; }, }; \
     let rc = sa_net_tcp_listener_close(lh); \
     match rc { Ok(x) => {}, Err(e) => { return 2; }, }; \
     return 42; }";
  expect_compile_import "s4b4 globals import resolves (P3)"
    "@import \"sa_std/globals.sai\"\n\
     fn main() -> i32 { let x: i32 = 1; return x; }";
  expect_compile_import "s4b4 os/fd task http_server imports resolve"
    "@import \"sa_std/os/fd.sai\"\n@import \"sa_std/task.sai\"\n\
     @import \"sa_std/http_server.sai\"\n\
     fn main() -> i32 { return 42; }";
  expect_compile_import "s4b4 seeded fallible unannotated let match (P2a)"
    "@import \"sa_std/testing/assert.sai\"\n\
     fn main() -> i32 { let r = sa_test_fallible_i32_value(41); \
     match r { Ok(v) => { return v; }, Err(e) => { return 1; }, }; }";
  (* extern_final completion: symbols that lived only in the
     shadowed S4b-4 entries are reachable through the canonical
     entries (alias and canonical import spellings alike). *)
  expect_compile_import "extern_final fd io + errno reachable"
    "@import \"sa_std/os/fd.sai\"\n@import \"sa_std/string.sa\"\n\
     fn main() -> i32 { \
     let n = sa_fd_write(1, STR_PTR(\"hi\"), 2); \
     if n != 2 { return 1; }; \
     let buf: u64 = 0; \
     let m = sa_fd_read(0, &buf, 8); \
     if m < 0 { let e = sa_last_errno(); if e == 0 { return 2; }; }; \
     let rc = sa_fd_close(9); \
     if rc != 0 { return 3; }; \
     return 42; }";
  expect_compile_import "extern_final udp_send_to_addr reachable (alias)"
    "@import \"sa_std/net.sai\"\n@import \"sa_std/string.sa\"\n\
     fn main() -> i32 { \
     let sent: u64 = 0; \
     let rc = sa_std_net_udp_send_to_addr(0, STR_PTR(\"hi\"), 2, 0, &sent); \
     if rc != 0 { return 1; }; \
     return 42; }";
  expect_compile_import "extern_final resp_stream_abort reachable (alias)"
    "@import \"sa_std/http_server.sai\"\n@import \"sa_std/string.sa\"\n\
     fn main() -> i32 { \
     let a = sa_http_server_resp_stream_abort(STR_PTR(\"x\")); \
     let b = sa_http_server_resp_stream_abort_v2(STR_PTR(\"x\")); \
     if a != 0 { return 1; }; \
     if b != 0 { return 2; }; \
     return 42; }";
  expect_compile_import "extern_final globals alias resolves live entry"
    "@import \"sa_std/globals.sai\"\n@import \"sa_std/string.sa\"\n\
     fn main() -> i32 { \
     let out: u64 = 0; \
     let rc = sa_global_u64_get(STR_PTR(\"k\"), 1, &out); \
     if rc != 0 { return 1; }; \
     return 42; }";
  (* str_view_coerce: String -> Str view at call/let/field sites,
     source not consumed (referee seg74 shapes). *)
  expect_run "str_view_coerce call bound string"
    "struct Str { ptr: u64, len: u64 } \
     fn greet(s: Str) -> i32 { return s.len as i32; } \
     fn main() -> i32 { let m: String = format(\"hi{}\", 7); \
       let a = greet(m); if a != 3 { return 1; }; \
       if len(m) != 3 { return 2; }; return 0; }"
    0;
  expect_run "str_view_coerce call literal and computed"
    "struct Str { ptr: u64, len: u64 } \
     fn greet(s: Str) -> i32 { return s.len as i32; } \
     fn main() -> i32 { if greet(\"hi\") != 2 { return 1; }; \
       if greet(format(\"abcd\")) != 4 { return 2; }; return 0; }"
    0;
  expect_run "str_view_coerce let annotated"
    "struct Str { ptr: u64, len: u64 } \
     fn main() -> i32 { let v: Str = \"hello\"; \
       let m: String = format(\"xy{}\", 1); let w: Str = m; \
       if v.len != 5 { return 1; }; if w.len != 3 { return 2; }; \
       if len(m) != 3 { return 3; }; return 0; }"
    0;
  expect_run "str_view_coerce field store"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let h = Holder { s: m }; if h.s.len != 4 { return 1; }; \
       if len(m) != 4 { return 2; }; return 0; }"
    0;
  expect_sla_error "str_view_coerce ref string rejected"
    "struct Str { ptr: u64, len: u64 } \
     fn greet(s: Str) -> i32 { return s.len as i32; } \
     fn main() -> i32 { let m: String = \"hi\"; return greet(&m); }"
    "ref argument";
  (* str_view return/borrow/escape: durable sources escape
     as views, frame-local sources reject BorrowEscape. *)
  expect_run "str_view return param string"
    "struct Str { ptr: u64, len: u64 } \
     fn view(s: String) -> Str { return s; } \
     fn main() -> i32 { let m: String = format(\"hello\"); \
       let v = view(m); if v.len != 5 { return 1; }; return 0; }"
    0;
  expect_run "str_view return literal and tails"
    "struct Str { ptr: u64, len: u64 } \
     fn lit() -> Str { return \"hi\"; } \
     fn view(s: String) -> Str { s } \
     fn main() -> i32 { if lit().len != 2 { return 1; }; \
       let m: String = format(\"abcd\"); \
       if view(m).len != 4 { return 2; }; return 0; }"
    0;
  expect_run "str_view return let view of param"
    "struct Str { ptr: u64, len: u64 } \
     fn view(s: String) -> Str { let v: Str = s; return v; } \
     fn main() -> i32 { let m: String = format(\"xyz\"); \
       if view(m).len != 3 { return 1; }; return 0; }"
    0;
  expect_run "str_view borrow param from string"
    "struct Str { ptr: u64, len: u64 } \
     fn greet(^s: Str) -> i32 { return s.len as i32; } \
     fn relay(^s: Str) -> i32 { return greet(s); } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       if greet(^m) != 4 { return 1; }; \
       if relay(^m) != 4 { return 2; }; \
       let w = Str { ptr: 0, len: 7 }; \
       if greet(^w) != 7 { return 3; }; \
       if len(m) != 4 { return 4; }; return 0; }"
    0;
  expect_sla_error "str_view return local string escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn bad() -> Str { let m: String = format(\"abcd\"); return m; } \
     fn main() -> i32 { return bad().len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view return computed escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn bad() -> Str { return format(\"abcd\"); } \
     fn main() -> i32 { return bad().len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view return let view of local escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn bad() -> Str { let m: String = format(\"abcd\"); \
       let v: Str = m; return v; } \
     fn main() -> i32 { return bad().len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view read after origin moved"
    "struct Str { ptr: u64, len: u64 } \
     fn take(s: String) -> i32 { return len(s) as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let v: Str = m; let n = take(m); \
       if n != 4 { return 1; }; return v.len as i32; }"
    "BorrowUseAfterInvalidation";
  expect_sla_error "str_view borrow of let view escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn greet(^s: Str) -> i32 { return s.len as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let v: Str = m; return greet(^v); }"
    "BorrowEscape";
  (* str_view substring/slice + assignment coercion +
     aggregate escape tracking. *)
  expect_run "str_view substring to Str clamped"
    "struct Str { ptr: u64, len: u64 } \
     fn greet(s: Str) -> i32 { return s.len as i32; } \
     fn main() -> i32 { let m: String = format(\"abcdef\"); \
       let v: Str = m[1..4]; if v.len != 3 { return 1; }; \
       if greet(m[2..]) != 4 { return 2; }; \
       if greet(m[..2]) != 2 { return 3; }; \
       if greet(m[..]) != 6 { return 4; }; \
       let w: Str = m[0 - 5..100]; if w.len != 6 { return 5; }; \
       let u: Str = m[4..2]; if u.len != 0 { return 6; }; \
       if len(m) != 6 { return 7; }; return 0; }"
    0;
  expect_run "str_view substring to owned String"
    "struct Str { ptr: u64, len: u64 } \
     fn main() -> i32 { let m: String = format(\"abcdef\"); \
       let s: String = m[1..4]; \
       if !str_eq(s, \"bcd\") { return 1; }; \
       let t: String = m[10..20]; if len(t) != 0 { return 2; }; \
       if len(m) != 6 { return 3; }; return 0; }"
    0;
  expect_run "str_view slice param to Str"
    "struct Str { ptr: u64, len: u64 } \
     fn f(b: &[u8]) -> i32 { let v: Str = b; return v.len as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       if f(m) != 4 { return 1; }; if f(m[1..3]) != 2 { return 2; }; \
       return 0; }"
    0;
  expect_run "str_view array slice view"
    "fn main() -> i32 { let a = [10, 20, 30, 40]; \
       let b = a[1..3]; return b[0] + b[1]; }"
    50;
  expect_run "str_view assignment coercion"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let v: Str = \"hi\"; v = m; if v.len != 4 { return 1; }; \
       v = m[1..3]; if v.len != 2 { return 2; }; \
       let h = Holder { s: \"hi\" }; h.s = m; \
       if h.s.len != 4 { return 3; }; h.s = v; \
       if h.s.len != 2 { return 4; }; \
       if len(m) != 4 { return 5; }; return 0; }"
    0;
  expect_run "str_view aggregate of param returns"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn ok(m: String) -> Holder { let h = Holder { s: m[1..3] }; \
       return h; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       if ok(m).s.len != 2 { return 1; }; return 0; }"
    0;
  expect_run "str_view aggregate local use"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let v: Str = m; let h = Holder { s: v }; \
       let h2 = h; if h2.s.len != 4 { return 1; }; \
       let w: Str = h.s; if w.len != 4 { return 2; }; return 0; }"
    0;
  expect_sla_error "str_view aggregate return local escapes"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn bad() -> Holder { let m: String = format(\"abcd\"); \
       let h = Holder { s: m }; return h; } \
     fn main() -> i32 { return bad().s.len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view aggregate literal return escapes"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     struct Outer { h: Holder } \
     fn bad() -> Outer { let m: String = format(\"abcd\"); \
       return Outer { h: Holder { s: m } }; } \
     fn main() -> i32 { return bad().h.s.len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view substring return local escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn bad() -> Str { let m: String = format(\"abcdef\"); \
       return m[1..3]; } \
     fn main() -> i32 { return bad().len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view aggregate read after origin moved"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn take(s: String) -> i32 { return len(s) as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let h = Holder { s: m }; let n = take(m); \
       if n != 4 { return 1; }; return h.s.len as i32; }"
    "BorrowUseAfterInvalidation";
  expect_sla_error "str_view assignment read after origin moved"
    "struct Str { ptr: u64, len: u64 } \
     fn take(s: String) -> i32 { return len(s) as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let v: Str = \"hi\"; v = m; let n = take(m); \
       if n != 4 { return 1; }; return v.len as i32; }"
    "BorrowUseAfterInvalidation";
  expect_sla_error "str_view borrow of aggregate view escapes"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn greet(^h: Holder) -> i32 { return h.s.len as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let h = Holder { s: m }; return greet(^h); }"
    "BorrowEscape";
  (* str_view Vec element views + by-value aggregate
     argument escape tracking: element origins register
     under the container place, call/method results inherit
     argument origins, [&out] writeback merges them. *)
  expect_run "str_view vec element view local use"
    "struct Str { ptr: u64, len: u64 } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let v: Vec<Str> = Vec::new(); v.push(m); v.push(\"hi\"); \
       v.push(m[1..3]); \
       if v[0].len != 4 { return 1; }; \
       if v[1].len != 2 { return 2; }; \
       if v[2].len != 2 { return 3; }; \
       v[1] = m; if v[1].len != 4 { return 4; }; \
       if len(m) != 4 { return 5; }; return 0; }"
    0;
  expect_run "str_view vec and aggregate of param return"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn id(h: Holder) -> Holder { return h; } \
     fn ok(m: String) -> Vec<Str> { let v: Vec<Str> = Vec::new(); \
       v.push(m); v.push(\"hi\"); return v; } \
     fn okh(m: String) -> Holder { let h = Holder { s: m }; \
       return id(h); } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let n: String = format(\"wxyz\"); \
       if ok(m)[0].len != 4 { return 1; }; \
       if okh(n).s.len != 4 { return 2; }; return 0; }"
    0;
  expect_run "str_view aggregate argument local use"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn id(h: Holder) -> Holder { return h; } \
     fn total(v: Vec<Str>) -> i32 { return v[0].len as i32; } \
     fn fill(&out: Holder, h: Holder) -> i32 { out = h; return 0; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let h = Holder { s: m }; \
       if id(h).s.len != 4 { return 1; }; \
       let v: Vec<Str> = Vec::new(); v.push(m); \
       if total(v) != 4 { return 2; }; \
       let out = Holder { s: \"hi\" }; let n = fill(&out, h); \
       if out.s.len != 4 { return 3; }; return n; }"
    0;
  expect_run "str_view array element view local use"
    "struct Str { ptr: u64, len: u64 } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let a: [Str; 2] = [m, \"hi\"]; \
       if a[0].len != 4 { return 1; }; \
       if a[1].len != 2 { return 2; }; \
       if len(m) != 4 { return 3; }; return 0; }"
    0;
  expect_sla_error "str_view vec return local escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn bad() -> Vec<Str> { let m: String = format(\"abcd\"); \
       let v: Vec<Str> = Vec::new(); v.push(m); return v; } \
     fn main() -> i32 { return bad()[0].len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view vec holder element return escapes"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     struct Bag { v: Vec<Str> } \
     fn bad() -> Bag { let m: String = format(\"abcd\"); \
       let b = Bag { v: Vec::new() }; b.v.push(m); return b; } \
     fn main() -> i32 { return bad().v[0].len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view vec read after origin moved"
    "struct Str { ptr: u64, len: u64 } \
     fn take(s: String) -> i32 { return len(s) as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let v: Vec<Str> = Vec::new(); v.push(m); \
       let n = take(m); return v[0].len as i32 + n; }"
    "BorrowUseAfterInvalidation";
  expect_sla_error "str_view borrow of vec view escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn greet(^v: Vec<Str>) -> i32 { return v[0].len as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let v: Vec<Str> = Vec::new(); v.push(m); \
       return greet(^v); }"
    "BorrowEscape";
  expect_sla_error "str_view aggregate argument return escapes"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn id(h: Holder) -> Holder { return h; } \
     fn bad() -> Holder { let m: String = format(\"abcd\"); \
       let h = Holder { s: m }; return id(h); } \
     fn main() -> i32 { return bad().s.len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view aggregate argument stored return escapes"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     struct Outer { h: Holder } \
     fn wrap(h: Holder) -> Outer { return Outer { h: h }; } \
     fn bad() -> Outer { let m: String = format(\"abcd\"); \
       return wrap(Holder { s: m }); } \
     fn main() -> i32 { return bad().h.s.len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view call result read after origin moved"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn id(h: Holder) -> Holder { return h; } \
     fn take(s: String) -> i32 { return len(s) as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let h = Holder { s: m }; let h2 = id(h); \
       let n = take(m); return h2.s.len as i32 + n; }"
    "BorrowUseAfterInvalidation";
  expect_sla_error "str_view ref out writeback return escapes"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn fill(&out: Holder, h: Holder) -> i32 { out = h; return 0; } \
     fn bad() -> Holder { let m: String = format(\"abcd\"); \
       let h = Holder { s: m }; let out = Holder { s: \"hi\" }; \
       let n = fill(&out, h); return out; } \
     fn main() -> i32 { return bad().s.len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view vec clone and pop return escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn bad() -> Vec<Str> { let m: String = format(\"abcd\"); \
       let v: Vec<Str> = Vec::new(); v.push(m); \
       return v.clone(); } \
     fn main() -> i32 { return bad()[0].len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view array return local escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn bad() -> [Str; 1] { let m: String = format(\"abcd\"); \
       let a: [Str; 1] = [m]; return a; } \
     fn main() -> i32 { return bad()[0].len as i32; }"
    "BorrowEscape";
  expect_run "str_view vec call result local use"
    "struct Str { ptr: u64, len: u64 } \
     fn ok(m: String) -> Vec<Str> { let v: Vec<Str> = Vec::new(); \
       v.push(m); return v; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       let v = ok(m); return v[0].len as i32 - 4; }"
    0;
  expect_sla_error "str_view vec call result return escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn ok(m: String) -> Vec<Str> { let v: Vec<Str> = Vec::new(); \
       v.push(m); return v; } \
     fn bad() -> Vec<Str> { let m: String = format(\"abcd\"); \
       let v = ok(m); return v; } \
     fn main() -> i32 { return bad()[0].len as i32; }"
    "BorrowEscape";
  expect_sla_error "str_view method result return escapes"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     impl Holder { fn me(self) -> Holder { return self; } } \
     fn bad() -> Holder { let m: String = format(\"abcd\"); \
       let h = Holder { s: m }; return h.me(); } \
     fn main() -> i32 { return bad().s.len as i32; }"
    "BorrowEscape";
  (* Explicit [Str { ptr, len }] construction from raw words
     (the str_util owned-buffer constructor shape) is not a
     coercion of a frame-local String: it returns, and a call
     returning such an owned [Str] returns again. *)
  expect_run "str explicit construction return owned"
    "struct Str { ptr: u64, len: u64 } \
     fn mk() -> Str { return Str { ptr: 0, len: 7 }; } \
     fn relay() -> Str { return mk(); } \
     fn main() -> i32 { return relay().len as i32; }"
    7;
  expect_run "str explicit construction in struct field return"
    "struct Str { ptr: u64, len: u64 } struct Holder { s: Str } \
     fn mk() -> Holder { \
       return Holder { s: Str { ptr: 0, len: 9 } }; } \
     fn main() -> i32 { return mk().s.len as i32; }"
    9;
  (* Return-view summary: an owned-buffer constructor views
     nothing, so feeding it a frame-local String and
     returning the result is clean (the str_from_string
     shape); a callee that views its parameter transfers
     the frame-local origin and still rejects. *)
  expect_run "str owned constructor of frame-local string return"
    "struct Str { ptr: u64, len: u64 } \
     fn mk(s: string) -> Str { return Str { ptr: 0, len: 3 }; } \
     fn relay() -> Str { return mk(format(\"abcd\")); } \
     fn main() -> i32 { return relay().len as i32; }"
    3;
  expect_sla_error "str viewing callee of frame-local string escapes"
    "struct Str { ptr: u64, len: u64 } \
     fn view(s: string) -> Str { return s; } \
     fn bad() -> Str { return view(format(\"abcd\")); } \
     fn main() -> i32 { return bad().len as i32; }"
    "BorrowEscape";
  expect_run "str viewing callee of durable param return"
    "struct Str { ptr: u64, len: u64 } \
     fn view(s: string) -> Str { return s; } \
     fn ok(s: string) -> Str { return view(s); } \
     fn main() -> i32 { return ok(\"hi\").len as i32; }"
    2;
  (* A literal-bound String is a shared const: by-value uses
     do not move it.  A computed String still moves. *)
  expect_run "literal string binding passed by value twice"
    "fn take(s: string) -> i32 { return len(s) as i32; } \
     fn main() -> i32 { let gb: string = \"abcd\"; \
       return take(gb) + take(gb); }"
    8;
  expect_sla_error "computed string binding passed by value twice"
    "fn take(s: string) -> i32 { return len(s) as i32; } \
     fn main() -> i32 { let gb: string = format(\"abcd\"); \
       return take(gb) + take(gb); }"
    "UseAfterMove"

(* Capability contract attributes (muse 84677/84954, bear 85048
   spelling): @capability/@fails/@handle expansion, linear token
   call-site checks, contract registration provenance, and the
   user-macro forgery negatives.  SA-side assume/handle checking
   lives in bear's cap-contract branch; here the emitted SA text
   is asserted byte-wise for the contract lines. *)
let sa_contains name src needles =
  match (try `Ok (Sla_frontend.compile_to_sa src)
         with Sla_error.Error (_, msg) -> `Err msg) with
  | `Err msg -> report name false ("compile error: " ^ msg)
  | `Ok sa ->
      let contains needle =
        let n = String.length needle and m = String.length sa in
        let rec go i =
          i + n <= m && (String.sub sa i n = needle || go (i + 1))
        in
        go 0
      in
      report name (List.for_all contains needles)
        ("SA was:\n" ^ sa)

let sa_excludes name src needles =
  match (try `Ok (Sla_frontend.compile_to_sa src)
         with Sla_error.Error (_, msg) -> `Err msg) with
  | `Err msg -> report name false ("compile error: " ^ msg)
  | `Ok sa ->
      let contains needle =
        let n = String.length needle and m = String.length sa in
        let rec go i =
          i + n <= m && (String.sub sa i n = needle || go (i + 1))
        in
        go 0
      in
      report name (not (List.exists contains needles))
        ("SA was:\n" ^ sa)

let test_cap_contract () =
  sa_contains "capability token param + registration + root assume"
    "@capability(fs) fn read_it() -> i32 { return 7; }\n\
     @capability(fs) fn main() -> i32 { return read_it(); }"
    [ "contract sla_read_it_cap_fs cap_fs line 1";
      "contract sla_main_cap_fs cap_fs line 2";
      "@read_it(__sla_cap_fs: cap_fs(i64), \
       __sla_cap_net_none: cap_net_none(i64)) -> i32:";
      "__sla_cap_fs = assume_cap cap_fs from \
       contract:sla_main_cap_fs:2";
      "call @read_it(__sla_cap_fs, 0)" ];
  sa_contains "capability linear token pass-through"
    "@capability(net) fn ping() -> i32 { return 1; }\n\
     @capability(net) fn mid() -> i32 { return ping(); }\n\
     @capability(net) fn main() -> i32 { return mid(); }"
    [ "@mid(__sla_cap_fs_none: cap_fs_none(i64), \
       __sla_cap_net: cap_net(i64)) -> i32:";
      "call @ping(0, __sla_cap_net)" ];
  sa_contains "capability(none) renounces both"
    "@capability(none) fn pure() -> i32 { return 3; }\n\
     fn main() -> i32 { return pure(); }"
    [ "@pure(__sla_cap_fs_none: cap_fs_none(i64), \
       __sla_cap_net_none: cap_net_none(i64)) -> i32:";
      "call @pure(0, 0)" ];
  sa_contains "fails declaration + handle discharge + registration"
    "@fails(io, net) fn fetch() -> i32 { @handle(io); return 5; }\n\
     fn main() -> i32 { return fetch(); }"
    [ "contract sla_fetch_fails fails line 1";
      "@fetch() -> i32 fails io,net:";
      "handle fails=io from contract:sla_fetch_fails:1" ];
  sa_contains "fails(none) + root handle from entry_policy"
    "@fails(none) fn pure() -> i32 { return 3; }\n\
     fn main() -> i32 { @handle(io); return pure(); }"
    [ "@pure() -> i32 fails none:";
      "handle fails=io from entry_policy" ];
  expect_sla_error "reject token used twice (linear)"
    "@capability(fs) fn a() -> i32 { return 1; }\n\
     @capability(fs) fn b() -> i32 { return a() + a(); }\n\
     fn main() -> i32 { return 0; }"
    "used more than once";
  expect_sla_error "reject unannotated caller laundering cap"
    "@capability(fs) fn a() -> i32 { return 1; }\n\
     fn b() -> i32 { return a(); }\n\
     fn main() -> i32 { return b(); }"
    "does not hold it";
  expect_sla_error "reject caller holding wrong cap"
    "@capability(fs) fn a() -> i32 { return 1; }\n\
     @capability(net) fn b() -> i32 { return a(); }\n\
     fn main() -> i32 { return 0; }"
    "does not hold it";
  expect_sla_error "reject unknown capability kind"
    "@capability(disk) fn a() -> i32 { return 1; }\n\
     fn main() -> i32 { return 0; }"
    "unknown @capability kind";
  expect_sla_error "reject unknown fails kind"
    "@fails(disk) fn a() -> i32 { return 1; }\n\
     fn main() -> i32 { return 0; }"
    "unknown @fails kind";
  expect_sla_error "reject handle of undeclared kind"
    "@fails(io) fn a() -> i32 { @handle(net); return 1; }\n\
     fn main() -> i32 { return a(); }"
    "not declared";
  expect_sla_error "reject handle without @fails"
    "fn a() -> i32 { @handle(io); return 1; }\n\
     fn main() -> i32 { return a(); }"
    "requires an @fails declaration";
  expect_sla_error "reject user macro generating @handle"
    "macro evil() { @handle(io); }\n\
     @fails(io) fn a() -> i32 { evil(); return 1; }\n\
     fn main() -> i32 { return a(); }"
    "user macro cannot generate @handle";
  expect_sla_error "reject user macro named capability"
    "macro capability() { }\nfn main() -> i32 { return 0; }"
    "builtin capability-contract name";
  expect_sla_error "reject calling assume_cap directly"
    "fn main() -> i32 { assume_cap(); return 0; }"
    "builtin capability-contract surface";
  expect_sla_error "reject duplicate @capability"
    "@capability(fs) @capability(net) fn a() -> i32 { return 1; }\n\
     fn main() -> i32 { return 0; }"
    "duplicate @capability";
  (* cap unit2: extern annotated call charging (single +
     block prototype), impl method annotation, indirect
     closure/macro call charging. *)
  sa_contains "extern annotated prototype charged at call site"
    "@capability(fs) extern fn ext_read(x: i32) -> i32;\n\
     @capability(fs) fn main() -> i32 { return ext_read(1); }"
    [ "contract sla_ext_read_cap_fs cap_fs line 1";
      "@extern ext_read(x: i32, __sla_cap_fs: cap_fs(i64), \
       __sla_cap_net_none: cap_net_none(i64)) -> i32";
      "contract sla_main_cap_fs cap_fs line 2";
      "__sla_cap_fs = assume_cap cap_fs from \
       contract:sla_main_cap_fs:2";
      "call @ext_read(1, __sla_cap_fs, 0)" ];
  sa_contains "extern block annotated prototype charged"
    "extern \"C\" { @capability(net) fn ext_ping() -> i32; }\n\
     @capability(net) fn mid() -> i32 { return ext_ping(); }\n\
     @capability(net) fn main() -> i32 { return mid(); }"
    [ "@extern ext_ping(__sla_cap_fs_none: cap_fs_none(i64), \
       __sla_cap_net: cap_net(i64)) -> i32";
      "call @ext_ping(0, __sla_cap_net)" ];
  expect_sla_error "reject unannotated caller of annotated extern"
    "@capability(fs) extern fn ext_read() -> i32;\n\
     fn b() -> i32 { return ext_read(); }\n\
     fn main() -> i32 { return b(); }"
    "does not hold it";
  sa_contains "impl method annotated + charged"
    "struct S { v: i32 }\n\
     impl S { @capability(fs) fn get(self) -> i32 { return self.v; } }\n\
     @capability(fs) fn main() -> i32 { let s = S { v: 7 }; \
       return s.get(); }"
    [ "contract sla___sla_m_S_get_cap_fs cap_fs line 2";
      "@__sla_m_S_get(self: ptr, __sla_cap_fs: cap_fs(i64), \
       __sla_cap_net_none: cap_net_none(i64)) -> i32:";
      "call @__sla_m_S_get(" ];
  expect_sla_error "reject unannotated caller of annotated method"
    "struct S { v: i32 }\n\
     impl S { @capability(fs) fn get(self) -> i32 { return self.v; } }\n\
     fn b() -> i32 { let s = S { v: 7 }; return s.get(); }\n\
     fn main() -> i32 { return b(); }"
    "does not hold it";
  sa_contains "assoc fn annotated + charged"
    "struct S { v: i32 }\n\
     impl S { @capability(net) fn make() -> i32 { return 3; } }\n\
     @capability(net) fn main() -> i32 { return S::make(); }"
    [ "contract sla___sla_m_S_make_cap_net cap_net line 2";
      "call @__sla_m_S_make(0, __sla_cap_net)" ];
  expect_sla_error "reject indirect closure laundering cap"
    "@capability(fs) fn a() -> i32 { return 1; }\n\
     fn b() -> i32 { let f = || a(); return f(); }\n\
     fn main() -> i32 { return b(); }"
    "does not hold it";
  expect_sla_error "reject indirect closure token used twice"
    "@capability(fs) fn a() -> i32 { return 1; }\n\
     @capability(fs) fn b() -> i32 { let f = || a(); \
       return f() + f(); }\n\
     fn main() -> i32 { return 0; }"
    "used more than once";
  expect_sla_error "reject macro expansion laundering cap"
    "@capability(fs) fn a() -> i32 { return 1; }\n\
     macro fetch_it() { let x = a(); }\n\
     fn b() -> i32 { fetch_it(); return 0; }\n\
     fn main() -> i32 { return b(); }"
    "does not hold it";
  (* cap unit2b: @overload method annotation + generic
     annotated fn instantiation. *)
  sa_contains "overload method annotated + charged at operator"
    "struct Vec2 { x: i32, y: i32 }\n\
     @overload Vec2 { @capability(fs) @fails(io) \
       fn +(self: Vec2, other: Vec2) -> Vec2 { @handle(io); \
       return Vec2 { x: self.x + other.x, \
       y: self.y + other.y }; } }\n\
     @capability(fs) fn main() -> i32 { \
       let a = Vec2 { x: 2, y: 3 }; \
       let b = Vec2 { x: 5, y: 7 }; let c = a + b; \
       return c.x; }"
    [ "contract sla___sla_m_Vec2_op_add_cap_fs cap_fs line 2";
      "contract sla___sla_m_Vec2_op_add_fails fails line 2";
      "@__sla_m_Vec2_op_add(__sla_out: ptr, self: ptr, \
       other: ptr, __sla_cap_fs: cap_fs(i64), \
       __sla_cap_net_none: cap_net_none(i64)) -> void fails io:";
      "handle fails=io from \
       contract:sla___sla_m_Vec2_op_add_fails:2";
      "call @__sla_m_Vec2_op_add(" ];
  sa_contains "overload token pass-through annotated caller"
    "struct Vec2 { x: i32, y: i32 }\n\
     @overload Vec2 { @capability(net) \
       fn +(self: Vec2, other: Vec2) -> Vec2 { \
       return Vec2 { x: self.x + other.x, \
       y: self.y + other.y }; } }\n\
     @capability(net) fn mid(a: Vec2, b: Vec2) -> Vec2 { \
       return a + b; }\n\
     @capability(net) fn main() -> i32 { \
       let a = Vec2 { x: 2, y: 3 }; \
       let b = Vec2 { x: 5, y: 7 }; let c = mid(a, b); \
       return c.x; }"
    [ "call @__sla_m_Vec2_op_add(sla_t";
      ", 0, __sla_cap_net)" ];
  expect_sla_error "reject unannotated caller of annotated overload"
    "struct Vec2 { x: i32, y: i32 }\n\
     @overload Vec2 { @capability(fs) \
       fn +(self: Vec2, other: Vec2) -> Vec2 { \
       return Vec2 { x: self.x + other.x, \
       y: self.y + other.y }; } }\n\
     fn b(a: Vec2, c: Vec2) -> Vec2 { return a + c; }\n\
     fn main() -> i32 { return 0; }"
    "does not hold it";
  expect_sla_error "reject overload token used twice (linear)"
    "struct Vec2 { x: i32, y: i32 }\n\
     @overload Vec2 { @capability(fs) \
       fn +(self: Vec2, other: Vec2) -> Vec2 { \
       return Vec2 { x: self.x + other.x, \
       y: self.y + other.y }; } }\n\
     @capability(fs) fn b(a: Vec2, c: Vec2) -> Vec2 { \
       let d = a + c; let e = a + c; return d; }\n\
     fn main() -> i32 { return 0; }"
    "used more than once";
  sa_contains "generic annotated fn two instantiations"
    "@capability(net) @fails(net) fn id<T>(x: T) -> T { \
       @handle(net); return x; }\n\
     @capability(net) fn main() -> i32 { \
       let a: i32 = id<i32>(7); let b: i64 = id<i64>(9); \
       return a; }"
    [ "contract sla_id__i32_cap_net cap_net line 1";
      "contract sla_id__i32_fails fails line 1";
      "contract sla_id__i64_cap_net cap_net line 1";
      "contract sla_id__i64_fails fails line 1";
      "@id__i32(x: i32, __sla_cap_fs_none: cap_fs_none(i64), \
       __sla_cap_net: cap_net(i64)) -> i32 fails net:";
      "@id__i64(x: i64, __sla_cap_fs_none: cap_fs_none(i64), \
       __sla_cap_net: cap_net(i64)) -> i64 fails net:";
      "handle fails=net from contract:sla_id__i32_fails:1";
      "handle fails=net from contract:sla_id__i64_fails:1";
      "call @id__i32(7, 0, __sla_cap_net)";
      "call @id__i64(9, 0, __sla_cap_net)" ];
  sa_contains "generic annotated token pass-through"
    "@capability(fs) fn id<T>(x: T) -> T { return x; }\n\
     @capability(fs) fn mid() -> i32 { return id<i32>(7); }\n\
     @capability(fs) fn main() -> i32 { return mid(); }"
    [ "call @id__i32(7, __sla_cap_fs, 0)" ];
  expect_sla_error "reject unannotated caller of annotated generic"
    "@capability(fs) fn id<T>(x: T) -> T { return x; }\n\
     fn b() -> i32 { return id<i32>(7); }\n\
     fn main() -> i32 { return b(); }"
    "does not hold it";
  expect_sla_error "reject generic token twice across instances"
    "@capability(fs) fn id<T>(x: T) -> T { return x; }\n\
     @capability(fs) fn b() -> i32 { \
       let a: i32 = id<i32>(7); let c: i64 = id<i64>(9); \
       return a; }\n\
     fn main() -> i32 { return 0; }"
    "used more than once";
  (* cap-extern AD: extern holding-cap evidence is explicit in
     the dump (contract registration, root assume binding the
     token register, call passing that register, @extern token
     parameters) and never a literal token for a held cap. *)
  sa_contains "extern both caps explicit evidence chain"
    "@capability(fs, net) @fails(io) extern fn ext_both(x: i32) \
       -> i32;\n\
     @capability(fs, net) fn main() -> i32 { return ext_both(3); }"
    [ "contract sla_ext_both_cap_fs cap_fs line 1";
      "contract sla_ext_both_cap_net cap_net line 1";
      "contract sla_ext_both_fails fails line 1";
      "@extern ext_both(x: i32, __sla_cap_fs: cap_fs(i64), \
       __sla_cap_net: cap_net(i64)) -> i32 fails io";
      "__sla_cap_fs = assume_cap cap_fs from \
       contract:sla_main_cap_fs:2";
      "__sla_cap_net = assume_cap cap_net from \
       contract:sla_main_cap_net:2";
      "call @ext_both(3, __sla_cap_fs, __sla_cap_net)" ];
  sa_excludes "extern held cap never literal token in dump"
    "@capability(fs) extern fn ext_read(x: i32) -> i32;\n\
     @capability(fs) fn main() -> i32 { return ext_read(1); }"
    [ "call @ext_read(1, 0"; "    assume_cap cap_fs from" ];
  sa_contains "extern capability(none) explicit renounce dump"
    "@capability(none) extern fn ext_pure() -> i32;\n\
     fn main() -> i32 { return ext_pure(); }"
    [ "@extern ext_pure(__sla_cap_fs_none: cap_fs_none(i64), \
       __sla_cap_net_none: cap_net_none(i64)) -> i32";
      "call @ext_pure(0, 0)" ];
  sa_contains "extern block both caps via annotated caller"
    "extern \"C\" { @capability(fs, net) fn ext_both() -> i32; }\n\
     @capability(fs, net) fn mid() -> i32 { return ext_both(); }\n\
     @capability(fs, net) fn main() -> i32 { return mid(); }"
    [ "contract sla_ext_both_cap_fs cap_fs line 1";
      "@extern ext_both(__sla_cap_fs: cap_fs(i64), \
       __sla_cap_net: cap_net(i64)) -> i32";
      "call @ext_both(__sla_cap_fs, __sla_cap_net)" ];
  expect_sla_error "reject root holding wrong cap for extern"
    "@capability(fs) extern fn ext_read() -> i32;\n\
     @capability(net) fn main() -> i32 { return ext_read(); }"
    "does not hold it";
  expect_sla_error "reject extern token twice in annotated caller"
    "@capability(fs) extern fn ext_read() -> i32;\n\
     @capability(fs) fn b() -> i32 { \
       return ext_read() + ext_read(); }\n\
     fn main() -> i32 { return 0; }"
    "used more than once";
  (* face8 cap/extern P0: cap-annotated extern prototype +
     definition pair, native sample shape (sla build exit 42
     verified on the face8 samples; here the SA shape and the
     interpreter run lock it).  The definition is the pair
     representative and carries the hidden token parameters;
     the prototype must not re-emit as @extern. *)
  expect_run "face8 cap extern proto+def runs 42"
    "@capability(fs) extern fn ext_read(x: i32) -> i32;\n\
     @capability(fs) extern fn ext_read(x: i32) -> i32 \
       { return x + 1; }\n\
     @capability(fs) fn main() -> i32 { return ext_read(41); }"
    42;
  expect_run "face8 plain extern proto+def runs 42 (control)"
    "extern fn ext_read(x: i32) -> i32;\n\
     extern fn ext_read(x: i32) -> i32 { return x + 1; }\n\
     fn main() -> i32 { return ext_read(41); }"
    42;
  expect_run "face8 capability(none) extern proto+def runs 42"
    "@capability(none) extern fn ext_read(x: i32) -> i32;\n\
     @capability(none) extern fn ext_read(x: i32) -> i32 \
       { return x + 1; }\n\
     fn main() -> i32 { return ext_read(41); }"
    42;
  sa_contains "face8 cap extern pair emits single export with tokens"
    "@capability(fs) extern fn ext_read(x: i32) -> i32;\n\
     @capability(fs) extern fn ext_read(x: i32) -> i32 \
       { return x + 1; }\n\
     @capability(fs) fn main() -> i32 { return ext_read(41); }"
    [ "@export ext_read(x: i32, __sla_cap_fs: cap_fs(i64), \
       __sla_cap_net_none: cap_net_none(i64)) -> i32:";
      "call @ext_read(41, __sla_cap_fs, 0)" ];
  (* face8: a prototype annotation is never silently
     dropped by pairing (was native cap laundering). *)
  expect_sla_error "face8 reject cap proto with plain definition"
    "@capability(fs) extern fn ext_read(x: i32) -> i32;\n\
     extern fn ext_read(x: i32) -> i32 { return x + 1; }\n\
     fn main() -> i32 { return ext_read(41); }"
    "disagree on @capability";
  expect_sla_error "face8 reject plain proto with cap definition"
    "extern fn ext_read(x: i32) -> i32;\n\
     @capability(fs) extern fn ext_read(x: i32) -> i32 \
       { return x + 1; }\n\
     @capability(fs) fn main() -> i32 { return ext_read(41); }"
    "disagree on @capability";
  expect_sla_error "face8 reject cap set mismatch proto vs def"
    "@capability(fs) extern fn ext_read(x: i32) -> i32;\n\
     @capability(net) extern fn ext_read(x: i32) -> i32 \
       { return x + 1; }\n\
     @capability(fs) fn main() -> i32 { return ext_read(41); }"
    "disagree on @capability";
  expect_sla_error "face8 reject fails mismatch proto vs def"
    "@fails(io) extern fn ext_read(x: i32) -> i32;\n\
     extern fn ext_read(x: i32) -> i32 { return x + 1; }\n\
     fn main() -> i32 { return ext_read(41); }"
    "disagree on @fails";
  expect_run "face8 cap set order-insensitive pair runs 42"
    "@capability(fs, net) extern fn ext_read(x: i32) -> i32;\n\
     @capability(net, fs) extern fn ext_read(x: i32) -> i32 \
       { return x + 1; }\n\
     @capability(fs, net) fn main() -> i32 \
       { return ext_read(41); }"
    42;
  (* face8 P1: extern "C-unwind" is a C ABI (referee
     isCAbiName), including variadics and module members. *)
  expect_run "face8 extern C-unwind proto+def runs 42"
    "extern \"C-unwind\" fn ext_read(x: i32) -> i32;\n\
     extern \"C-unwind\" fn ext_read(x: i32) -> i32 \
       { return x + 1; }\n\
     fn main() -> i32 { return ext_read(41); }"
    42;
  expect_run "face8 extern C-unwind variadic runs 42"
    "extern \"C-unwind\" { fn vsum(n: i32, ...) -> i32; }\n\
     extern \"C-unwind\" fn vsum(n: i32, args: ...) -> i32 \
       { return n; }\n\
     fn main() -> i32 { return vsum(42, 1, 2); }"
    42;
  expect_sla_error "face8 reject other extern ABI names"
    "extern \"system\" fn ext_read(x: i32) -> i32;\n\
     fn main() -> i32 { return 0; }"
    "only \"C\" / \"C-unwind\"";
  (* face8 P1: opaque struct handles. *)
  expect_run "face8 opaque handle pass-through runs 42"
    "struct Opaque;\n\
     extern \"C\" fn make_handle() -> *Opaque;\n\
     extern \"C\" fn make_handle() -> *Opaque \
       { return 0 as ptr; }\n\
     extern \"C\" fn use_handle(h: *Opaque) -> i32;\n\
     extern \"C\" fn use_handle(h: *Opaque) -> i32 \
       { return 42; }\n\
     fn main() -> i32 { let h: *Opaque = make_handle(); \
       return use_handle(h); }"
    42;
  expect_run "face8 generic opaque handle runs 42"
    "struct Rc<T>;\n\
     extern fn get() -> *Rc<i32>;\n\
     extern fn get() -> *Rc<i32> { return 0 as ptr; }\n\
     fn main() -> i32 { let h: *Rc<i32> = get(); return 42; }"
    42;
  expect_sla_error "face8 reject opaque construction"
    "struct Opaque;\n\
     fn main() -> i32 { let o = Opaque {}; return 0; }"
    "cannot be constructed";
  expect_sla_error "face8 reject opaque by-value parameter"
    "struct Opaque;\n\
     fn f(o: Opaque) -> i32 { return 0; }\n\
     fn main() -> i32 { return 0; }"
    "cannot be used by value";
  expect_sla_error "face8 reject opaque struct field"
    "struct Opaque;\n\
     struct Wrap { o: Opaque }\n\
     fn main() -> i32 { return 0; }"
    "cannot be used by value";
  expect_sla_error "face8 reject opaque field access"
    "struct Opaque;\n\
     extern fn get() -> *Opaque;\n\
     fn main() -> i32 { let h: *Opaque = get(); \
       return h.x; }"
    "only structs have fields";
  expect_sla_error "face8 reject typed raw pointer to prim"
    "extern fn f(p: *i32) -> i32;\n\
     fn main() -> i32 { return 0; }"
    "typed raw pointers to non-struct types";
  (* contract metadata lines pass the flattener end to end:
     registration + assume_cap grant + token call *)
  expect_run "capability annotated program runs through flattener"
    "@capability(fs) fn read_it() -> i32 { return 7; }\n\
     @capability(fs) fn main() -> i32 { return read_it() + 35; }"
    42;
  expect_run "fails annotated program runs through flattener"
    "@capability(fs) @fails(io) fn fetch() -> i32 { \
       @handle(io); return 5; }\n\
     @capability(fs) fn main() -> i32 { return fetch() + 37; }"
    42;
  expect_run "overload annotated program runs through flattener"
    "struct Vec2 { x: i32, y: i32 }\n\
     @overload Vec2 { @capability(fs) @fails(io) \
       fn +(self: Vec2, other: Vec2) -> Vec2 { @handle(io); \
       return Vec2 { x: self.x + other.x, \
       y: self.y + other.y }; } }\n\
     @capability(fs) fn main() -> i32 { \
       let a = Vec2 { x: 2, y: 3 }; \
       let b = Vec2 { x: 5, y: 7 }; let c = a + b; \
       return c.x + 35; }"
    42


(* BB user-macro semantics: definition / expansion / hygiene
   against the referee surface (typed params, leading-output
   expression form, place vs value parameters, nested calls,
   eval-once, alpha-renamed body binders).  The match-binder
   cases pin the hygiene completion: a payload binder must
   not capture a caller place substituted into the arm when
   the place root shares the binder's written name. *)
let test_bb_macro () =
  expect_run "bb macro hygiene let temp"
    "macro add_one(v) { let temp = 1; v = v + temp; } \
     fn main() -> i32 { let temp = 5; add_one(temp); \
       return temp; }"
    6;
  expect_run "bb macro match some binder hygiene"
    "macro bump_some(x, opt) { \
       let d = match opt { \
         Some(left) => { x = x + left; 0 }, \
         None => { 0 }, }; } \
     fn main() -> i32 { let left = 100;        let opt: Option<i32> = Some(1); bump_some(left, opt); \
       return left; }"
    101;
  expect_run "bb macro match struct binder hygiene"
    "enum Msg { Empty, Pair { left: i32, right: i32 } } \
     macro bump_pair(x) { \
       let d = match Msg::Pair { left: 1, right: 2 } { \
         Msg::Pair { left, right } => \
           { x = x + left + right; 0 }, \
         Msg::Empty => { 0 }, }; } \
     fn main() -> i32 { let left = 100; bump_pair(left); \
       return left; }"
    103;
  expect_run "bb macro match tuple binder hygiene"
    "enum Shape { Dot, Seg(i32, i32) } \
     macro bump_seg(x) { \
       let d = match Shape::Seg(3, 4) { \
         Shape::Seg(left, right) => \
           { x = x + left + right; 0 }, \
         Shape::Dot => { 0 }, }; } \
     fn main() -> i32 { let left = 100; bump_seg(left); \
       return left; }"
    107;
  expect_run "bb macro match guard binder hygiene"
    "enum Pick { Have { x: i32 }, Lack } \
     macro bump_pick(v, floor) { \
       let d = match Pick::Have { x: 30 } { \
         Pick::Have { x } if x > floor => { v = v + x; 0 }, \
         Pick::Have { x } => { v = v + 1; 0 }, \
         Pick::Lack => { 0 }, }; } \
     fn main() -> i32 { let x = 10; let floor = 5; \
       bump_pick(x, floor); return x; }"
    40;
  expect_run "bb macro typed leading output expr"
    "macro doubled(out_result: i32, x: i32) { \
       out_result = x + x; } \
     fn main() -> i32 { let a = doubled(20); \
       let r: i32 = 0; doubled(r, 1); return a + r; }"
    42;
  expect_run "bb macro nested place forwarding"
    "macro inner(v, d) { v = v + d; } \
     macro outer(v, d) { let local = d + 1; \
       inner(v, local); } \
     fn main() -> i32 { let local = 7; outer(local, 2); \
       return local; }"
    10;
  expect_run_stdout "bb macro value arg evaluated once"
    "fn next() -> i32 { println(\"{}\", 9); return 21; } \
     macro twice(out, x) { out = x + x; } \
     fn main() -> i32 { let r = 0; twice(r, next()); \
       println(\"{}\", r); return 0; }"
    0 "9\n42\n";
  expect_run "bb macro place field and index write"
    "struct P { v: i32 } \
     macro set_to(place, x) { place = x; } \
     fn main() -> i32 { let p = P { v: 1 }; \
       let a: [i32; 3] = [1, 2, 3]; \
       set_to(p.v, 40); set_to(a[1], 2); \
       return p.v + a[1]; }"
    42;
  expect_sla_error "bb macro redeclaration rejected"
    "macro m(v) { let r = v + 1; } \
     macro m(v) { let r = v + 2; } \
     fn main() -> i32 { return 0; }"
    "Redeclaration";
  expect_sla_error "bb macro duplicate param rejected"
    "macro m(v, v) { let r = v + 1; } \
     fn main() -> i32 { return 0; }"
    "Redeclaration";
  expect_sla_error "bb macro typed arg mismatch rejected"
    "macro dbl(out: i32, x: i32) { out = x + x; } \
     fn main() -> i32 { let r: i32 = 0; let bad: f64 = 1.5; \
       dbl(r, bad); return r; }"
    "TypeMismatch";
  expect_sla_error "bb macro expr output untyped rejected"
    "macro dbl(out_result, x: i32) { out_result = x + x; } \
     fn main() -> i32 { let y = dbl(3); return y; }"
    "MacroExpressionOutputUntyped";
  expect_sla_error "bb macro arity rejected"
    "macro add2(a: i32, b: i32) { a = a + b; } \
     fn main() -> i32 { let r: i32 = 0; add2(r); return r; }"
    "expects 2 argument"



(* AW lower: emit/fresh-name text built by concat instead of
   Printf.sprintf must keep the exact SA spellings (fresh regs,
   labels, string consts, load/store/br shapes) and ty_name
   error text. *)
let test_aw_lower_concat () =
  sa_contains "aw concat emit shapes"
    "fn main() -> i32 { let v: Vec<i64> = Vec::new();      v.push(40); v.push(2); let s: string = \"hi\";      if v[0] + v[1] == 42 { println(\"{}\", s); return 0; };      return 1; }"
    [ "sla_t"; "L_SLA_"; "SLA_STR_1"; "br "; "jmp L_SLA_" ];
  expect_sla_error "aw ty_name vec spelling"
    "fn f(x: Vec<Vec<i32>>) -> i32 { return x; }      fn main() -> i32 { return 0; }"
    "Vec<Vec<i32>>"



(* BD borrow/drop/defer unit: defer desugar mirroring the
   referee defer_desugar.zig (block-scoped, LIFO, argument
   snapshot, return/break/continue exits, no run on ?), plus
   the element-borrow miss-label fix. *)
let test_bd_defer_borrow () =
  expect_run_stdout "defer lifo at block exits"
    "fn mark(v: i64) { println(\"m{}\", v); } \
     fn order_fn() { defer mark(1); defer mark(2); \
       { defer mark(3); } mark(4); } \
     fn main() -> i32 { order_fn(); return 0; }"
    0 "m3\nm4\nm2\nm1\n";
  expect_run_stdout "defer arguments snapshot at defer statement"
    "fn mark(v: i64) { println(\"m{}\", v); } \
     fn f() { let x: i64 = 5; defer mark(x); x = 9; mark(x); } \
     fn main() -> i32 { f(); return 0; }"
    0 "m9\nm5\n";
  expect_run_stdout "defer runs on early return innermost first"
    "fn mark(v: i64) { println(\"m{}\", v); } \
     fn early(cond: bool) -> i64 { defer mark(7); \
       if cond { defer mark(8); return 1; }; return 2; } \
     fn main() -> i32 { println(\"e{}\", early(true)); \
       println(\"e{}\", early(false)); return 0; }"
    0 "m8\nm7\ne1\nm7\ne2\n";
  expect_run_stdout "defer in loop body runs per iteration and on break"
    "fn mark(v: i64) { println(\"m{}\", v); } \
     fn loop_fn() { let i: i64 = 0; while i < 10 { \
       defer mark(1); mark(2); if i == 2 { break; }; i = i + 1; } \
       mark(9); } \
     fn main() -> i32 { loop_fn(); return 0; }"
    0 "m2\nm1\nm2\nm1\nm2\nm1\nm9\n";
  expect_run_stdout "defer runs on continue"
    "fn mark(v: i64) { println(\"m{}\", v); } \
     fn cont_fn() { let i: i64 = 0; while i < 3 { i = i + 1; \
       defer mark(i); if i < 3 { continue; }; mark(8); } } \
     fn main() -> i32 { cont_fn(); return 0; }"
    0 "m1\nm2\nm8\nm3\n";
  expect_run_stdout "return value evaluates before defers run"
    "fn mark(v: i64) { println(\"m{}\", v); } \
     fn f() -> i64 { defer mark(6); return 42; } \
     fn main() -> i32 { println(\"r{}\", f()); return 0; }"
    0 "m6\nr42\n";
  expect_run_stdout "defer method call and owned vec argument"
    "struct Counter { n: i64 } \
     impl Counter { fn bump(self) { println(\"bump{}\", self.n); } } \
     fn show(v: Vec<i64>) { println(\"vec{} {}\", v.len(), v[0]); } \
     fn owned_fn() { let v: Vec<i64> = Vec::new(); v.push(11); \
       defer show(v); println(\"body{}\", v.len()); } \
     fn main() -> i32 { let c = Counter { n: 7 }; defer c.bump(); \
       owned_fn(); return 0; }"
    0 "body1\nvec1 11\nbump7\n";
  expect_run_stdout "defer does not run on try propagation"
    "fn mark(v: i64) { println(\"m{}\", v); } \
     fn may_fail(flag: bool) -> Option<i64> { \
       if flag { return Some(3); }; return None; } \
     fn try_fn() -> Option<i64> { defer mark(5); \
       let v = may_fail(false)?; mark(6); return Some(v); } \
     fn main() -> i32 { let r = try_fn(); \
       match r { Some(v) => { println(\"some{}\", v); }, \
         None => { println(\"none\"); }, } \
       mark(9); return 0; }"
    0 "none\nm9\n";
  expect_run_stdout "defer in if-expression block runs at block exit"
    "fn mark(v: i64) { println(\"m{}\", v); } \
     fn main() -> i32 { \
       let r = if true { defer mark(1); 10 } else { 20 }; \
       println(\"r{}\", r); return 0; }"
    0 "m1\nr10\n";
  expect_sla_error "reject defer of non-call"
    "fn main() -> i32 { defer 1 + 2; return 0; }"
    "defer operand is not a call expression";
  expect_sla_error "reject defer of immediately-invoked closure"
    "fn main() -> i32 { defer (|x: i32| x + 1)(3); return 0; }"
    "defer operand is not a call expression";
  expect_run_stdout "element borrow reads and writes through"
    "fn main() -> i32 { let v: Vec<i64> = Vec::new(); v.push(41); \
       { let r = &v[0]; *r = 42; println(\"r{}\", *r); } \
       println(\"after{}\", v[0]); return 0; }"
    0 "r42\nafter42\n";
  expect_panic "element borrow out of bounds panics 32"
    "fn main() -> i32 { let v: Vec<i64> = Vec::new(); v.push(41); \
       let r = &v[5]; println(\"r{}\", *r); return 0; }"
    32;
  expect_run_stdout "field move then scope exit drops rest once"
    "struct Pair { a: Vec<i64>, b: Vec<i64> } \
     fn main() -> i32 { let a: Vec<i64> = Vec::new(); a.push(1); \
       let b: Vec<i64> = Vec::new(); b.push(2); \
       let p = Pair { a: a, b: b }; let x = p.a; \
       println(\"x{} {}\", x.len(), x[0]); \
       println(\"pb{}\", p.b[0]); return 0; }"
    0 "x1 1\npb2\n"

(* BM demos: sa_std .sa import surfaces (largest frontend-reject
   class in the BJ corpus sweep: 23 import-unresolved of 126). *)
let test_bm_demos () =
  expect_run "bm array fill via core/mem import"
    "@import \"sa_std/core/mem.sa\"\n\
     fn main() -> i32 { let data = [0u8; 4]; data.fill(7); \
       return data[0] as i32 + data[3] as i32; }"
    14;
  expect_run "bm Cell get/set via core/cell import"
    "@import \"sa_std/core/cell.sa\"\n\
     fn main() -> i32 { let v = Cell::new(10); let a = v.get(); \
       v.set(20); return a + v.get(); }"
    30;
  expect_run "bm Rc clone deref via core/rc import"
    "@import \"sa_std/core/rc.sa\"\n\
     fn main() -> i32 { let v = Rc::new(5); let c = v.clone(); \
       return *v + *c; }"
    10;
  expect_run "bm VecDeque from rotate via vec_deque import"
    "@import \"sa_std/vec_deque.sa\"\n\
     fn main() -> i32 { let q = VecDeque::from([1, 2, 3]); \
       q.rotate_left(1); return q[0] * 100 + q[1] * 10 + q[2]; }"
    231;
  expect_run "bm VecDeque push_back pop_front"
    "@import \"sa_std/vec_deque.sa\"\n\
     fn main() -> i32 { let q = VecDeque::new(); q.push_back(7); \
       q.push_back(9); return q.pop_front().unwrap(); }"
    7;
  expect_run "bm Once get_or_init runs once"
    "@import \"sa_std/sync/once.sa\"\n\
     fn init_42() -> i32 { return 42; } \
     fn init_99() -> i32 { return 99; } \
     fn main() -> i32 { let v = ONCE_NEW(); \
       let a: i32 = ONCE_GET_OR_INIT(v, init_42); \
       let b: i32 = ONCE_GET_OR_INIT(v, init_99); return a + b; }"
    84;
  expect_run "bm thread spawn join unwrap"
    "@import \"sa_std/thread.sa\"\n\
     fn worker(x: i32) -> i32 { return x + 4; } \
     fn main() -> i32 { let h = thread::spawn(|| worker(1)); \
       return h.join().unwrap(); }"
    5;
  expect_run "bm mem forget via mem import"
    "@import \"sa_std/core/box.sa\"\n@import \"sa_std/mem.sa\"\n\
     fn main() -> i32 { let v = Box::new(9); let r = *v; \
       mem::forget(v); return r; }"
    9

(* BQ demos: array/slice iterator chains, string len and
   array as_ptr (next frontend-reject classes after BM:
   array methods, slice iter, ptr len). *)

(* Z1 (2026-12-28, user order: every original Zig feature):
   supertrait inheritance + method resolution, derive
   Ord/PartialOrd completion, union types.  Shapes mirror
   the referee rosetta 110_trait_super_vtable,
   113_union_ffi_types, 160_manually_drop_union and
   syntax_sugar/spaceship_cmp demos. *)
let test_z1 () =
  expect_run "z1 supertrait static and bound dispatch exit42"
    "trait A { fn a(&self) -> i32; } \
     trait B: A { fn b(&self) -> i32; } \
     trait C: B { fn c(&self) -> i32; } \
     struct Item { value: i32 } \
     impl A for Item { fn a(&self) -> i32 { self.value } } \
     impl B for Item { fn b(&self) -> i32 { self.value + 1 } } \
     impl C for Item { fn c(&self) -> i32 { self.value + 2 } } \
     fn total<T: C>(x: T) -> i32 { return x.a() + x.b() + x.c(); } \
     fn main() -> i32 { let item = Item { value: 13 }; \
     return total(item); }"
    42;
  expect_run "z1 supertrait dyn dispatch and upcast exit42"
    "trait A { fn a(&self) -> i32; } \
     trait B: A { fn b(&self) -> i32; } \
     struct Item { value: i32 } \
     impl A for Item { fn a(&self) -> i32 { self.value } } \
     impl B for Item { fn b(&self) -> i32 { self.value + 1 } } \
     fn main() -> i32 { \
       let obj: Rc<dyn B> = Rc::new(Item { value: 20 }); \
       let borrowed: &dyn B = &*obj; \
       let up: &dyn A = borrowed; \
       return borrowed.a() + borrowed.b() + up.a() - 19; }"
    42;
  expect_sla_error "z1 supertrait missing super impl rejected"
    "trait A { fn a(&self) -> i32; } \
     trait B: A { fn b(&self) -> i32; } \
     struct Item { value: i32 } \
     impl B for Item { fn b(&self) -> i32 { self.value } } \
     fn main() -> i32 { return 0; }"
    "requires 'impl A for Item' (supertrait of 'B')";
  expect_sla_error "z1 supertrait unknown rejected"
    "trait B: Nope { fn b(&self) -> i32; } \
     fn main() -> i32 { return 0; }"
    "supertrait 'Nope' of trait 'B' is not declared";
  expect_sla_error "z1 supertrait cycle rejected"
    "trait A: B { fn a(&self) -> i32; } \
     trait B: A { fn b(&self) -> i32; } \
     fn main() -> i32 { return 0; }"
    "supertrait cycle";
  expect_sla_error "z1 trait impl missing method rejected"
    "trait A { fn a(&self) -> i32; } \
     struct Item { value: i32 } \
     impl A for Item { } \
     fn main() -> i32 { return 0; }"
    "missing required method 'a'";
  (* Gapfix B (2026-12-29, RattleDemos 29_supertrait): a
     trait default method body is inherited by an impl
     that omits it; an impl-provided method wins. *)
  expect_run "gapfix-b supertrait default method inherited exit42"
    "trait A { fn a(&self) -> i32; } \
     trait B: A { fn b(&self) -> i32 { self.a() + 2 } } \
     struct S { } \
     impl A for S { fn a(&self) -> i32 { 40 } } \
     impl B for S { } \
     fn main() -> i32 { return S { }.b(); }"
    42;
  expect_run "gapfix-b default method override wins exit42"
    "trait A { fn a(&self) -> i32; } \
     trait B: A { fn b(&self) -> i32 { self.a() + 2 } } \
     struct S { } \
     impl A for S { fn a(&self) -> i32 { 40 } } \
     impl B for S { fn b(&self) -> i32 { 42 } } \
     fn main() -> i32 { return S { }.b(); }"
    42;
  expect_run "gapfix-b dyn default method dispatch exit42"
    "trait A { fn a(&self) -> i32; } \
     trait B: A { fn b(&self) -> i32 { self.a() + 2 } } \
     struct S { } \
     impl A for S { fn a(&self) -> i32 { 40 } } \
     impl B for S { } \
     fn main() -> i32 { \
       let obj: Rc<dyn B> = Rc::new(S { }); \
       let borrowed: &dyn B = &*obj; \
       return borrowed.b(); }"
    42;
  expect_run "z1 derive ord native lexicographic exit42"
    "@derive(ord) struct K { g: i64, o: i64 } \
     fn main() -> i32 { let a = K { g: 1, o: 20 }; \
     let b = K { g: 2, o: 0 }; let c = K { g: 1, o: 20 }; \
     if a < b && b > a && a <= c && a >= c && !(a > c) \
     { return 42; } return 1; }"
    42;
  expect_run "z1 derive PartialOrd string field exit42"
    "@derive(PartialEq, PartialOrd) \
     struct S { name: string, n: i32 } \
     fn main() -> i32 { let a = S { name: \"abc\", n: 9 }; \
     let b = S { name: \"abd\", n: 0 }; \
     if a < b && !(b < a) { return 42; } return 1; }"
    42;
  expect_run "z1 derive PartialOrd enum payload exit42"
    "@derive(PartialEq, PartialOrd) \
     enum E { A(i32), B(i32), C { x: i32 } } \
     fn main() -> i32 { let a = E::A(9); let b = E::B(0); \
     let c = E::B(1); let d = E::C { x: -5 }; \
     if a < b && b < c && c < d && d > a && b <= b \
     { return 42; } return 1; }"
    42;
  expect_run "z1 spaceship cmp Ordering exit42"
    "@import \"sla_std/cmp.sla\" \
     @derive(ord) struct SortKey { group: i64, order: i64 } \
     fn main() -> i32 { \
       let earlier = SortKey { group: 1, order: 20 }; \
       let later = SortKey { group: 2, order: 0 }; \
       let same = SortKey { group: 1, order: 20 }; \
       if !(earlier <=> later).is_lt() { return 1; }; \
       if ordering_value(earlier <=> later) != -1 { return 2; }; \
       if !(earlier <=> same).is_eq() { return 3; }; \
       if !(9 <=> 4).is_gt() { return 4; }; \
       if !((9 <=> 4).reverse().is_lt()) { return 5; }; \
       return 42; }"
    42;
  expect_run "z1 union overlap read write copy exit42"
    "union Payload { i: i32, b: u8, w: u64 } \
     fn main() -> i32 { \
       let p = Payload { i: 4660 }; \
       let lo = unsafe { p.b }; \
       let mut q = Payload { b: 7 }; \
       unsafe { q.i = 35; }; \
       let r = p; \
       if lo != 52 { return 1; }; \
       if unsafe { r.i } != 4660 { return 2; }; \
       return unsafe { q.i } + 7; }"
    42;
  expect_run "z1 union ManuallyDrop exit42"
    "union Slot { a: ManuallyDrop<i32>, b: ManuallyDrop<i32> } \
     fn main() -> i32 { \
       let slot = Slot { a: ManuallyDrop::new(11) }; \
       return unsafe { ManuallyDrop::into_inner(slot.a) } + 31; }"
    42;
  expect_run "z1 union generic nested vec exit42"
    "union Cell<T> { v: T, w: u64 } \
     union Payload { i: i32, b: u8 } \
     struct Holder { p: Payload, n: i32 } \
     fn get(c: Cell<i32>) -> i32 { return unsafe { c.v }; } \
     fn main() -> i32 { \
       let c = Cell<i32> { v: 40 }; \
       let h = Holder { p: Payload { i: 1 }, n: 1 }; \
       return get(c) + unsafe { h.p.i } + h.n; }"
    42;
  expect_sla_error "z1 union field access needs unsafe"
    "union Payload { i: i32, b: u8 } \
     fn main() -> i32 { let p = Payload { i: 36 }; return p.i; }"
    "union field access requires an unsafe block";
  expect_sla_error "z1 union literal exactly one field"
    "union Payload { i: i32, b: u8 } \
     fn main() -> i32 { let p = Payload { i: 36, b: 1 }; \
     return 0; }"
    "Union literal must initialize exactly one field: Payload";
  expect_sla_error "z1 union owning field rejected"
    "union Payload { s: string, i: i32 } \
     fn main() -> i32 { return 0; }"
    "owning type outside the sla union subset";
  expect_sla_error "z1 union derive Eq rejected"
    "@derive(Eq) union Payload { i: i32, b: u8 } \
     fn main() -> i32 { return 0; }"
    "unions derive only Clone/Copy"

let test_bq_demos () =
  expect_run "bq array iter sum"
    "fn main() -> i32 { let values: [i32; 4] = [1, 2, 3, 4]; \
       return values.iter().sum(); }"
    10;
  expect_run "bq array into_iter map sum annotated closure"
    "fn main() -> i32 { \
       let total: i32 = [1, 2, 3].into_iter().map(|x: i32| x * 2).sum(); \
       return total; }"
    12;
  expect_run "bq array into_iter filter sum"
    "fn main() -> i32 { \
       let total: i32 = [1, 2, 3, 4, 5].into_iter() \
         .filter(|x: i32| x % 2 == 0).sum(); \
       return total; }"
    6;
  expect_run "bq array into_iter fold string ptr len"
    "fn main() -> i32 { \
       let total: usize = [\"sa\", \"asm\", \"!!\"].into_iter() \
         .fold(0, |acc: usize, item: ptr| acc + (item.len() as usize)); \
       return total as i32; }"
    7;
  (* slabob r9k: [ptr] annotation (Raw_ptr) vs string element
     (Prim Ptr) are the same surface type at iterator closure
     guards -- map form too; a truly
     wrong annotation stays loud. *)
  expect_run "bq array into_iter map string ptr len"
    "fn main() -> i32 { \
       let total: i32 = [\"sa\", \"asm\"].into_iter() \
         .map(|item: ptr| item.len() as i32).sum(); \
       return total; }"
    5;
  expect_sla_error "bq array into_iter fold wrong annotation loud"
    "fn main() -> i32 { \
       let total: usize = [\"sa\", \"asm\"].into_iter() \
         .fold(0, |acc: usize, item: i32| acc); \
       return total as i32; }"
    "expected ptr";
  expect_run "bq slice window iter sum"
    "fn main() -> i32 { let values: [i32; 4] = [1, 2, 3, 4]; \
       let window_sum: i32 = values[1..3].iter().sum(); \
       return window_sum; }"
    5;
  expect_run "bq slice param iter copied sum via ref arg"
    "fn sum(values: &[i32]) -> i32 { values.iter().copied().sum() } \
     fn main() -> i32 { let values: [i32; 4] = [1, 2, 3, 4]; \
       return sum(&values); }"
    10;
  expect_run "bq string len method"
    "fn main() -> i32 { let word = \"rust\"; \
       return word.len() as i32; }"
    4;
  expect_run "bq array as_ptr add deref"
    "fn main() -> i32 { let data: [i32; 4] = [1, 2, 3, 4]; \
       let third = unsafe { *data.as_ptr().add(2) }; \
       return third; }"
    3;
  (* BV: Vec into_iter consumes its place; iter only borrows. *)
  expect_run "bv vec into_iter sum once"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       return v.into_iter().sum(); }"
    6;
  expect_run "bv vec iter sum then reuse"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       let a: i32 = v.iter().sum(); \
       return a + v.into_iter().sum(); }"
    12;
  expect_sla_error "bv reject vec into_iter reuse"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); let a: i32 = v.into_iter().sum(); \
       return a + v.into_iter().sum(); }"
    "UseAfterMove";
  (* BW: array into_iter consumes owned-element arrays only;
     Copy-element arrays stay reusable, iter only borrows. *)
  expect_run "bw copy array into_iter reuse"
    "fn main() -> i32 { let a: [i32; 3] = [1, 2, 3]; \
       return a.into_iter().sum() + a.into_iter().sum() \
         + a.len() - 3; }"
    12;
  expect_run "bw owned array iter then into_iter"
    "fn main() -> i32 { let a: [ptr; 2] = [\"sa\", \"asm\"]; \
       return a.iter().count() + a.into_iter().count(); }"
    4;
  expect_sla_error "bw reject owned array into_iter reuse"
    "fn main() -> i32 { let a: [ptr; 2] = [\"sa\", \"asm\"]; \
       let x: i32 = a.into_iter().count(); \
       return x + a.into_iter().count(); }"
    "UseAfterMove";
  expect_sla_error "bw reject owned array len after into_iter"
    "fn main() -> i32 { let a: [ptr; 2] = [\"sa\", \"asm\"]; \
       let x: i32 = a.into_iter().count(); \
       return x + a.len(); }"
    "UseAfterMove";
  (* BX: consuming Option methods move owned-payload Options
     only; Copy-payload Options stay reusable, is_some borrows. *)
  expect_run "bx copy option unwrap reuse"
    "fn main() -> i32 { let o: Option<i32> = Some(3); \
       return o.unwrap() * 10 + o.unwrap_or(9) \
         + if o.is_some() { 1 } else { 0 }; }"
    34;
  expect_run_stdout "bx owned option is_some then unwrap"
    "fn main() -> i32 { let s: Option<string> = Some(\"hi\"); \
       println(\"{},{}\", if s.is_some() { 1 } else { 0 }, \
       s.unwrap()); return 0; }"
    0 "1,hi\n";
  expect_sla_error "bx reject owned option unwrap reuse"
    "fn main() -> i32 { let s: Option<string> = Some(\"hi\"); \
       let x: string = s.unwrap(); \
       return if s.is_some() { 1 } else { 0 }; }"
    "UseAfterMove";
  expect_sla_error "bx reject owned option map reuse"
    "fn main() -> i32 { let s: Option<string> = Some(\"hi\"); \
       let m: Option<string> = s.map(|v: string| v); \
       return if s.is_none() { 1 } else { 0 }; }"
    "UseAfterMove";
  (* BY: consuming Result methods move owned-payload Results
     only (ok or err side); Copy-payload Results stay reusable,
     is_ok/is_err borrow. *)
  expect_run "by copy result unwrap reuse"
    "fn main() -> i32 { let r: Result<i32, i32> = Ok(3); \
       return r.unwrap() * 10 + r.unwrap_or(9) \
         + if r.is_ok() { 1 } else { 0 }; }"
    34;
  expect_run_stdout "by owned result is_ok then unwrap"
    "fn main() -> i32 { let r: Result<string, i32> = Ok(\"hi\"); \
       println(\"{},{}\", if r.is_ok() { 1 } else { 0 }, \
       r.unwrap()); return 0; }"
    0 "1,hi\n";
  expect_sla_error "by reject owned-ok result unwrap reuse"
    "fn main() -> i32 { let r: Result<string, i32> = Ok(\"hi\"); \
       let x: string = r.unwrap(); \
       return if r.is_ok() { 1 } else { 0 }; }"
    "UseAfterMove";
  expect_sla_error "by reject owned-ok result unwrap_or reuse"
    "fn main() -> i32 { let r: Result<string, i32> = Ok(\"hi\"); \
       let x: string = r.unwrap_or(\"d\"); \
       return if r.is_err() { 1 } else { 0 }; }"
    "UseAfterMove";
  expect_sla_error "by reject owned-err result unwrap_or reuse"
    "fn main() -> i32 { let r: Result<i32, string> = Err(\"e\"); \
       let x: i32 = r.unwrap_or(7); \
       return if r.is_err() { 1 } else { 0 }; }"
    "UseAfterMove";
  (* BZ: iterator methods take self by value; a named iterator
     is moved by adaptors and terminals alike, while chained
     temporaries and fresh iter() calls stay usable. *)
  expect_run "bz chained iter temporaries still work"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       return v.iter().sum() + v.iter().count(); }"
    9;
  expect_run "bz adaptor result binding consumed once"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       let it = v.iter().skip(1); \
       return it.sum(); }"
    5;
  expect_sla_error "bz reject iter terminal reuse"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); let it = v.iter(); \
       return it.count() + it.count(); }"
    "UseAfterMove";
  expect_sla_error "bz reject iter adaptor reuse"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); let it = v.iter(); \
       let r = it.rev(); \
       return it.count() + r.count(); }"
    "UseAfterMove";
  expect_sla_error "bz reject iter sum after map"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); let it = v.iter(); \
       let m = it.map(|x: i32| x + 1); \
       return it.sum() + m.sum(); }"
    "UseAfterMove";
  (* CA: join(self) consumes the thread handle place;
     clone only borrows, so a cloned handle and the original
     may each join once. *)
  expect_run "ca clone borrows handle both join once"
    "@import \"sa_std/thread.sa\"\n\
     fn worker(x: i32) -> i32 { return x + 4; } \
     fn main() -> i32 { let h = thread::spawn(|| worker(1)); \
       let c = h.clone(); \
       return h.join().unwrap() + c.join().unwrap(); }"
    10;
  expect_run "ca plain join once"
    "@import \"sa_std/thread.sa\"\n\
     fn worker(x: i32) -> i32 { return x + 4; } \
     fn main() -> i32 { let h = thread::spawn(|| worker(1)); \
       return h.join(); }"
    5;
  expect_sla_error "ca reject double join unwrap"
    "@import \"sa_std/thread.sa\"\n\
     fn worker(x: i32) -> i32 { return x + 4; } \
     fn main() -> i32 { let h = thread::spawn(|| worker(1)); \
       return h.join().unwrap() + h.join().unwrap(); }"
    "UseAfterMove";
  expect_sla_error "ca reject plain join after join unwrap"
    "@import \"sa_std/thread.sa\"\n\
     fn worker(x: i32) -> i32 { return x + 4; } \
     fn main() -> i32 { let h = thread::spawn(|| worker(1)); \
       let a: i32 = h.join().unwrap(); return a + h.join(); }"
    "UseAfterMove";
  expect_sla_error "ca reject clone after join"
    "@import \"sa_std/thread.sa\"\n\
     fn worker(x: i32) -> i32 { return x + 4; } \
     fn main() -> i32 { let h = thread::spawn(|| worker(1)); \
       let a: i32 = h.join().unwrap(); \
       let c = h.clone(); return a + c.join().unwrap(); }"
    "UseAfterMove";
  (* CB: a literal-index element is a static place; consuming
     it (into_iter, owned Option unwrap) moves that element
     only, siblings stay usable, Copy elements stay reusable. *)
  expect_run "cb index into_iter siblings both once"
    "fn main() -> i32 { let vv: Vec<Vec<i32>> = Vec::new(); \
       let a: Vec<i32> = Vec::new(); a.push(1); a.push(2); \
       let b: Vec<i32> = Vec::new(); b.push(4); \
       vv.push(a); vv.push(b); \
       return vv[0].into_iter().sum() \
         + vv[1].into_iter().sum(); }"
    7;
  expect_sla_error "cb reject index into_iter reuse"
    "fn main() -> i32 { let vv: Vec<Vec<i32>> = Vec::new(); \
       let a: Vec<i32> = Vec::new(); a.push(1); vv.push(a); \
       return vv[0].into_iter().sum() \
         + vv[0].into_iter().sum(); }"
    "UseAfterMove";
  expect_sla_error "cb reject index option unwrap reuse"
    "fn main() -> i32 { let v: Vec<Option<string>> = \
       Vec::new(); let o: Option<string> = Some(\"hi\"); \
       v.push(o); let x: string = v[0].unwrap(); \
       return if v[0].is_some() { 1 } else { 0 }; }"
    "UseAfterMove";
  expect_run "cb copy index option unwrap reuse"
    "fn main() -> i32 { let v: Vec<Option<i32>> = Vec::new(); \
       let o: Option<i32> = Some(3); v.push(o); \
       return v[0].unwrap() * 10 + v[0].unwrap_or(9); }"
    33;
  expect_sla_error "cb reject index vec len after into_iter"
    "fn main() -> i32 { let vv: Vec<Vec<i32>> = Vec::new(); \
       let a: Vec<i32> = Vec::new(); a.push(1); vv.push(a); \
       let x: i32 = vv[0].into_iter().sum(); \
       return x + vv[0].len(); }"
    "UseAfterMove";
  (* 274check: index extraction copies, collection stays live;
     borrowed-param field extraction copies, siblings stay live;
     a place truly moved by into_iter still rejects extraction. *)
  expect_run "274check index extract then borrow reuse"
    "fn take(v: Vec<i32>) -> i32 { return v.len(); } \
     fn peek(v: &Vec<Vec<i32>>) -> i32 { return v[0].len(); } \
     fn main() -> i32 { let vv: Vec<Vec<i32>> = Vec::new(); \
       let a: Vec<i32> = Vec::new(); a.push(1); a.push(2); \
       vv.push(a); let n: i32 = take(vv[0]); \
       return n + peek(&vv) + vv[0].len(); }"
    6;
  expect_run "274check borrow field extract sibling live"
    "struct Holder { items: Vec<i32>, tag: i32 } \
     fn take(v: Vec<i32>) -> i32 { return v.len(); } \
     fn probe(h: &Holder) -> i32 { let n: i32 = take(h.items); \
       return n + h.tag + h.items.len(); } \
     fn main() -> i32 { let items: Vec<i32> = Vec::new(); \
       items.push(1); items.push(2); items.push(3); \
       let h = Holder { items: items, tag: 4 }; \
       return probe(&h); }"
    10;
  expect_sla_error "274check reject index extract after into_iter"
    "fn take(v: Vec<i32>) -> i32 { return v.len(); } \
     fn main() -> i32 { let vv: Vec<Vec<i32>> = Vec::new(); \
       let a: Vec<i32> = Vec::new(); a.push(1); vv.push(a); \
       let x: i32 = vv[0].into_iter().sum(); \
       return x + take(vv[0]); }"
    "UseAfterMove";
  (* CC: [for x in coll] over array/Vec/slice desugars to
     the range loop with a let-extraction element binding
     (borrow iteration: the collection stays live, owned
     elements clone out); break/continue keep range-loop
     semantics.  Demos rosetta 65/66/68/73 shape. *)
  expect_run "cc for-in array struct param"
    "struct Job { ready: bool, cost: i32 } \
     fn scheduled(jobs: [Job; 4]) -> i32 { \
       let done: i32 = 0; \
       for job in jobs { \
         if job.ready { done = done + job.cost; }; } \
       return done; } \
     fn main() -> i32 { \
       let jobs = [Job { ready: true, cost: 1 }, \
         Job { ready: false, cost: 2 }, \
         Job { ready: true, cost: 3 }, \
         Job { ready: true, cost: 4 }]; \
       return scheduled(jobs); }"
    8;
  expect_run "cc for-in vec break continue coll live"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); v.push(4); \
       let s: i32 = 0; \
       for x in v { if x == 2 { continue; }; \
         if x == 4 { break; }; s = s + x; } \
       return s * 10 + v.len(); }"
    44;
  expect_run "cc for-in slice param"
    "fn sum_slice(s: &[i32]) -> i32 { let t: i32 = 0; \
       for x in s { t = t + x; } return t; } \
     fn main() -> i32 { let arr: [i32; 3] = [4, 5, 6]; \
       return sum_slice(&arr); }"
    15;
  expect_run "cc for-in owned elements nested"
    "fn main() -> i32 { let vv: Vec<Vec<i32>> = Vec::new(); \
       let a: Vec<i32> = Vec::new(); a.push(1); a.push(2); \
       vv.push(a); let b: Vec<i32> = Vec::new(); b.push(4); \
       vv.push(b); let s: i32 = 0; \
       for inner in vv { for x in inner { s = s + x; } } \
       return s * 10 + vv.len(); }"
    72;
  expect_run "cc for-in call collection iter wrap"
    "fn mk() -> Vec<i32> { let v: Vec<i32> = Vec::new(); \
       v.push(7); v.push(8); return v; } \
     fn main() -> i32 { let s: i32 = 0; \
       for x in mk() { s = s + x; } \
       let w: Vec<i32> = Vec::new(); w.push(1); w.push(2); \
       for y in w.iter() { s = s + y; } return s; }"
    18;
  (* CD: SLA string consts carry an explicit NUL terminator,
     so a [ptr] array element passed to a [ptr] parameter
     (length by NUL scan) does not read through into the
     adjacent const.  Demo rosetta 68 shape. *)
  expect_run "cd ptr array elem to ptr param str_eq"
    "fn token_value(token: ptr) -> i32 { \
       if unsafe { str_eq(token, \"let\") } { return 10; }; \
       if unsafe { str_eq(token, \"=\") } { return 3; }; \
       if unsafe { str_eq(token, \"x\") } { return 1; }; return 1; } \
     fn token_score(tokens: [ptr; 4]) -> i32 { \
       let score: i32 = 0; \
       for token in tokens { \
         score = score + token_value(token); } \
       return score; } \
     fn main() -> i32 { \
       let tokens = [\"let\", \"x\", \"=\", \"1\"]; \
       return token_score(tokens); }"
    15;
  expect_run "cd ptr param adjacent const len"
    "fn v(tok: ptr) -> i32 { return unsafe { STR_LEN(tok) } as i32; } \
     fn main() -> i32 { let t = [\"let\", \"x\"]; \
       return v(t[0]) * 10 + v(t[1]); }"
    31;
  expect_run "cd ptr param literal still"
    "fn v(tok: ptr) -> i32 { \
       if unsafe { str_eq(tok, \"let\") } { return 10; }; return 1; } \
     fn main() -> i32 { return v(\"let\") + v(\"x\"); }"
    11;
  (* CE: computed strings (format / concat) carry an explicit
     NUL terminator past their length, so a [ptr] parameter
     length scan does not read into the adjacent allocation.
     Native probe before the fix: format("{}","Z"*16) scanned
     19, the next such string 35, the next 51. *)
  expect_run "ce format ptr param len adjacent"
    "fn v(tok: ptr) -> i32 { return unsafe { STR_LEN(tok) } as i32; } \
     fn main() -> i32 { \
       let s: String = format(\"{}{}\", \"le\", \"t\"); \
       let a: String = format(\"{}\", \"ZZZZZZZZZZZZZZZZ\"); \
       let b: String = format(\"{}\", \"YYYYYYYYYYYYYYYY\"); \
       let c: String = format(\"{}\", \"XXXXXXXXXXXXXXXX\"); \
       return v(s) * 100 + v(a) + v(b) + v(c); }"
    348;
  expect_run "ce concat ptr param len adjacent"
    "fn v(tok: ptr) -> i32 { return unsafe { STR_LEN(tok) } as i32; } \
     fn main() -> i32 { \
       let s: String = \"le\" + \"t\"; \
       let a: String = \"ZZZZZZZZ\" + \"ZZZZZZZZ\"; \
       let b: String = \"YYYYYYYY\" + \"YYYYYYYY\"; \
       return v(s) * 100 + v(a) + v(b); }"
    332;
  expect_run "ce format ptr param str_eq"
    "fn v(tok: ptr) -> i32 { \
       if unsafe { str_eq(tok, \"let\") } { return 10; }; \
       return unsafe { STR_LEN(tok) } as i32; } \
     fn main() -> i32 { \
       let s: String = format(\"{}{}\", \"le\", \"t\"); \
       let a: String = format(\"{}\", \"ZZZZZZZZZZZZZZZZ\"); \
       return v(s) + v(a); }"
    26;
  (* CF: copied strings (substring / collect / branch result,
     and the heap copies on escape) carry an explicit NUL
     terminator past their length, like CE computed strings.
     Native probes before the fix: substring triple scanned
     192, collect triple 96, branch triple 96 (expected 48). *)
  expect_run "cf substring ptr param len adjacent"
    "fn v(tok: ptr) -> i32 { return unsafe { STR_LEN(tok) } as i32; } \
     fn main() -> i32 { \
       let m: String = format(\"ZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZ\"); \
       let a: String = m[0..16]; \
       let b: String = m[0..16]; \
       let c: String = m[0..16]; \
       return v(a) + v(b) + v(c); }"
    48;
  expect_run "cf collect ptr param len adjacent"
    "fn v(tok: ptr) -> i32 { return unsafe { STR_LEN(tok) } as i32; } \
     fn main() -> i32 { \
       let arr: [u8; 16] = [90,90,90,90,90,90,90,90,90,90,90,90,90,90,90,90]; \
       let a: String = arr.iter().collect<String>(); \
       let b: String = arr.iter().collect<String>(); \
       let c: String = arr.iter().collect<String>(); \
       return v(a) + v(b) + v(c); }"
    48;
  expect_run "cf branch ptr param len adjacent"
    "fn v(tok: ptr) -> i32 { return unsafe { STR_LEN(tok) } as i32; } \
     fn main() -> i32 { \
       let a: String = if 1 < 2 { format(\"{}\", \"ZZZZZZZZZZZZZZZZ\") } else { format(\"{}\", \"YYYYYYYYYYYYYYYY\") }; \
       let b: String = if 1 < 2 { format(\"{}\", \"ZZZZZZZZZZZZZZZZ\") } else { format(\"{}\", \"YYYYYYYYYYYYYYYY\") }; \
       let c: String = if 1 < 2 { format(\"{}\", \"ZZZZZZZZZZZZZZZZ\") } else { format(\"{}\", \"YYYYYYYYYYYYYYYY\") }; \
       return v(a) + v(b) + v(c); }"
    48;
  (* unsafe boundary (2026-12-26): raw-pointer dereference,
     raw memory access, C-string scans and pointer arithmetic
     require an explicit [unsafe] block; creating or storing
     a pointer stays legal everywhere. *)
  expect_sla_error "reject typed ptr add outside unsafe"
    "fn main() -> i32 { let data: [i32; 4] = [1, 2, 3, 4]; \
       let q = data.as_ptr().add(1); return 0; }"
    "requires an unsafe block";
  expect_sla_error "reject raw memory read outside unsafe"
    "fn main() -> i32 { let p = stack_alloc(8); \
       return PTR_BYTE_AT(p, 0) as i32; }"
    "requires an unsafe block";
  expect_sla_error "reject raw memory write outside unsafe"
    "fn main() -> i32 { let p = stack_alloc(8); \
       PTR_BYTE_PUT(p, 0, 65); return 0; }"
    "requires an unsafe block";
  expect_sla_error "reject c string scan outside unsafe"
    "fn v(tok: ptr) -> i32 { return STR_LEN(tok) as i32; } \
     fn main() -> i32 { return v(\"hi\"); }"
    "requires an unsafe block";
  expect_sla_error "reject len raw ptr outside unsafe"
    "fn main() -> i32 { let p: ptr = \"hi\"; return len(p); }"
    "requires an unsafe block";
  expect_run "unsafe raw memory put at"
    "fn main() -> i32 { let p = stack_alloc(8); \
       unsafe { PTR_BYTE_PUT(p, 0, 65); \
         return PTR_BYTE_AT(p, 0) as i32; }; return 0; }"
    65;
  expect_run "ptr create store outside unsafe"
    "fn main() -> i32 { let data: [i32; 4] = [1, 2, 3, 4]; \
       let q = data.as_ptr(); let p: ptr = \"hi\"; let r = p; \
       return unsafe { *q } + unsafe { len(r) }; }"
    3
let test_bc_rcarc_arena () =
  expect_run "bc rc clone counts and callee drop"
    "struct Counter { n: i32 } \
     fn consume(a: Rc<Counter>) -> i32 { return a.strong_count(); } \
     fn main() -> i32 { \
       let a = Rc::new(Counter { n: 7 }); \
       if a.strong_count() != 1 { return 1; }; \
       if a.weak_count() != 0 { return 2; }; \
       if consume(a.clone()) != 2 { return 3; }; \
       if a.strong_count() != 1 { return 4; }; \
       if (*a).n != 7 { return 5; }; \
       if a.n != 7 { return 6; }; \
       return 10; }"
    10;
  expect_run "bc arc scope move overwrite counts"
    "struct Counter { n: i32 } \
     fn main() -> i32 { \
       let a = Arc::new(Counter { n: 1 }); \
       let keep = a.clone(); \
       if a.strong_count() != 2 { return 1; }; \
       if true { let b = a.clone(); \
         if a.strong_count() != 3 { return 2; }; }; \
       if a.strong_count() != 2 { return 3; }; \
       let moved = keep; \
       if a.strong_count() != 2 { return 4; }; \
       a = Arc::new(Counter { n: 2 }); \
       if moved.strong_count() != 1 { return 5; }; \
       if a.strong_count() != 1 { return 6; }; \
       if a.n != 2 { return 7; }; \
       return 11; }"
    11;
  expect_run "bc arc holder field drop and extract"
    "struct Counter { n: i32 } \
     struct Holder { data: Arc<Counter> } \
     fn extract(h: Holder) -> Arc<Counter> { return h.data; } \
     fn drop_holder(a: Arc<Counter>) -> i32 { \
       let h = Holder { data: a.clone() }; \
       return a.strong_count(); } \
     fn main() -> i32 { \
       let a = Arc::new(Counter { n: 3 }); \
       if drop_holder(a.clone()) != 3 { return 2; }; \
       if a.strong_count() != 1 { return 3; }; \
       let h2 = Holder { data: a.clone() }; \
       let got = extract(h2); \
       if a.strong_count() != 2 { return 4; }; \
       if got.n != 3 { return 5; }; \
       return 12; }"
    12;
  expect_run "bc arc vec elements drop"
    "struct Counter { n: i32 } \
     fn fill(a: Arc<Counter>) -> i32 { \
       let v: Vec<Arc<Counter>> = Vec::new(); \
       v.push(a.clone()); v.push(a.clone()); \
       return a.strong_count(); } \
     fn main() -> i32 { \
       let a = Arc::new(Counter { n: 4 }); \
       if fill(a.clone()) != 4 { return 1; }; \
       if a.strong_count() != 1 { return 2; }; \
       let v: Vec<Arc<Counter>> = Vec::new(); \
       v.push(a.clone()); v.push(a.clone()); \
       if a.strong_count() != 3 { return 3; }; \
       let p = v.pop().unwrap(); \
       if a.strong_count() != 3 { return 4; }; \
       if p.n != 4 { return 5; }; \
       return 13; }"
    13;
  expect_run "bc weak downgrade upgrade"
    "struct Counter { n: i32 } \
     fn main() -> i32 { \
       let a = Rc::new(Counter { n: 9 }); \
       let w = a.downgrade(); \
       if a.weak_count() != 1 { return 1; }; \
       if a.strong_count() != 1 { return 2; }; \
       match w.upgrade() { \
         Some(x) => { if x.strong_count() != 2 { return 3; }; \
                      if x.n != 9 { return 4; }; }, \
         None => { return 5; } }; \
       if a.strong_count() != 1 { return 6; }; \
       let w2 = a.downgrade(); \
       a = Rc::new(Counter { n: 1 }); \
       if w2.upgrade().is_some() { return 7; }; \
       if w.upgrade().is_some() { return 8; }; \
       return 14; }"
    14;
  expect_run "bc rc payload method and struct copy inc"
    "struct Counter { n: i32 } \
     impl Counter { fn get(self) -> i32 { return self.n; } } \
     struct Holder { data: Rc<Counter> } \
     fn main() -> i32 { \
       let a = Rc::new(Counter { n: 21 }); \
       if a.get() != 21 { return 1; }; \
       let h = Holder { data: a.clone() }; \
       let h2 = h; \
       if a.strong_count() != 3 { return 2; }; \
       let h3 = h2.clone(); \
       if a.strong_count() != 4 { return 3; }; \
       return 15; }"
    15;
  expect_run "bc rc array and option payload"
    "fn main() -> i32 { \
       let a = Rc::new(5); \
       let arr = [a.clone(), a.clone()]; \
       if a.strong_count() != 3 { return 1; }; \
       if *arr[0] != 5 { return 2; }; \
       let o: Option<Rc<i32>> = Some(a.clone()); \
       if a.strong_count() != 4 { return 3; }; \
       match o { Some(x) => { if *x != 5 { return 4; }; }, \
                 None => { return 5; } }; \
       return 16; }"
    16;
  expect_run "bc rc branch result"
    "fn pick(c: bool, a: Rc<i32>) -> Rc<i32> { \
       let r = if c { a.clone() } else { Rc::new(8) }; \
       return r; } \
     fn main() -> i32 { \
       let a = Rc::new(6); \
       let x = pick(true, a.clone()); \
       if a.strong_count() != 2 { return 1; }; \
       if *x != 6 { return 2; }; \
       let y = pick(false, a.clone()); \
       if *y != 8 { return 3; }; \
       if a.strong_count() != 2 { return 4; }; \
       return 17; }"
    17;
  expect_run "bc arena borrow and clone out"
    "fn count(^v: Vec<String>) -> i32 { return len(v); } \
     fn clone_vec(^v: Vec<String>) -> Vec<String> { return v.clone(); } \
     fn main() -> i32 { \
       let out: Vec<String> = Vec::new(); \
       arena { \
         let v: Vec<String> = Vec::new(); \
         v.push(\"a\"); v.push(\"b\"); \
         if count(^v) != 2 { return 1; }; \
         out = clone_vec(^v); \
       }; \
       if len(out) != 2 { return 2; }; \
       return 20; }"
    20;
  expect_run "bc arena recursive tree and nested borrow"
    "struct Tree { label: String, kids: Vec<Tree> } \
     struct Pair<T> { a: T, b: T } \
     fn main() -> i32 { \
       arena { \
         let t = Tree { label: \"r\", kids: Vec::new() }; \
         t.kids.push(Tree { label: \"k\", kids: Vec::new() }); \
         let p = Pair<String> { a: \"x\", b: \"y\" }; \
         if len(t.kids) != 1 { return 1; }; \
         arena { \
           let inner: Vec<String> = Vec::new(); \
           inner.push(p.a); \
           if len(t.kids) != 1 { return 2; }; \
           if len(inner) != 1 { return 3; }; \
         }; \
       }; \
       return 21; }"
    21;
  expect_run "bc arena fn"
    "@arena fn total() -> i32 { \
       let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       return len(v); } \
     fn main() -> i32 { return total() + 19; }"
    22;
  expect_sla_error "bc arena unsafe rc"
    "fn main() -> i32 { arena { let a = Rc::new(5); }; return 0; }"
    "ArenaUnsafe";
  expect_sla_error "bc arena unsafe arc field"
    "struct Counter { n: i32 } struct Holder { data: Arc<Counter> } \
     fn main() -> i32 { arena { \
       let h = Holder { data: Arc::new(Counter { n: 1 }) }; }; \
       return 0; }"
    "ArenaUnsafe";
  expect_sla_error "bc arena unsafe box"
    "fn main() -> i32 { arena { let b = Box::new(5); }; return 0; }"
    "ArenaUnsafe";
  expect_sla_error "bc arena unsafe hashmap"
    "fn main() -> i32 { arena { \
       let m: HashMap<String, i32> = HashMap::new(); }; return 0; }"
    "ArenaUnsafe";
  expect_sla_error "bc arena escape return root"
    "fn f() -> Vec<String> { arena { \
       let v: Vec<String> = Vec::new(); return v; }; } \
     fn main() -> i32 { return 0; }"
    "ArenaEscape";
  expect_sla_error "bc arena escape by value arg"
    "fn consume(v: Vec<String>) -> i32 { return len(v); } \
     fn main() -> i32 { arena { \
       let v: Vec<String> = Vec::new(); \
       let n = consume(v); }; return 0; }"
    "ArenaEscape";
  expect_sla_error "bc arena escape store out"
    "fn main() -> i32 { \
       let out: Vec<String> = Vec::new(); \
       arena { let v: Vec<String> = Vec::new(); out = v; }; \
       return 0; }"
    "ArenaEscape";
  expect_sla_error "bc arena escape closure capture"
    "fn main() -> i32 { arena { \
       let v: Vec<String> = Vec::new(); \
       let f = || len(v); \
       let n = f(); }; return 0; }"
    "ArenaEscape";
  expect_sla_error "bc arena domain move in"
    "struct Holder { items: Vec<String> } \
     fn main() -> i32 { \
       let h = Holder { items: Vec::new() }; \
       arena { let inner = h; }; \
       return 0; }"
    "ArenaDomain";
  expect_sla_error "bc arena domain nested cross"
    "fn main() -> i32 { arena { \
       let v: Vec<String> = Vec::new(); \
       arena { let w = v; }; }; return 0; }"
    "ArenaDomain"



let test_bf_rcarc_arena () =
  expect_run "bf static clone and count forms"
    "struct Counter { n: i32 } \
     fn main() -> i32 { \
       let a = Rc::new(Counter { n: 5 }); \
       let b = Rc::clone(&a); \
       if a.strong_count() != 2 { return 1; }; \
       if Rc::strong_count(&a) != 2 { return 2; }; \
       if Rc::weak_count(&a) != 0 { return 3; }; \
       let c = Arc::new(Counter { n: 6 }); \
       let d = Arc::clone(&c); \
       if Arc::strong_count(&c) != 2 { return 4; }; \
       if b.n + d.n != 11 { return 5; }; \
       return 30; }"
    30;
  expect_run "bf holder arg moves and vec arg moves"
    "struct Counter { n: i32 } \
     struct Holder { data: Arc<Counter> } \
     fn extract(h: Holder) -> Arc<Counter> { return h.data; } \
     fn vec_count(v: Vec<Arc<Counter>>) -> i32 { \
       return v[0].strong_count(); } \
     fn main() -> i32 { \
       let a = Arc::new(Counter { n: 3 }); \
       let h = Holder { data: a.clone() }; \
       if a.strong_count() != 2 { return 1; }; \
       let got = extract(h); \
       if a.strong_count() != 2 { return 2; }; \
       if got.n != 3 { return 3; }; \
       let v: Vec<Arc<Counter>> = Vec::new(); \
       v.push(a.clone()); \
       if vec_count(v) != 4 { return 4; }; \
       if a.strong_count() != 2 { return 5; }; \
       return 31; }"
    31;
  expect_sla_error "bf holder use after move arg"
    "struct Counter { n: i32 } struct Holder { data: Arc<Counter> } \
     fn extract(h: Holder) -> Arc<Counter> { return h.data; } \
     fn main() -> i32 { \
       let a = Arc::new(Counter { n: 3 }); \
       let h = Holder { data: a.clone() }; \
       let got = extract(h); \
       return h.data.n; }"
    "UseAfterMove";
  expect_run "bf match binder tail and guard fail drop"
    "struct Counter { n: i32 } \
     fn main() -> i32 { \
       let a = Rc::new(Counter { n: 5 }); \
       let w = a.downgrade(); \
       let got = match w.upgrade() { \
         Some(x) => { x }, \
         None => { Rc::new(Counter { n: 0 }) } }; \
       if a.strong_count() != 2 { return 1; }; \
       if got.n != 5 { return 2; }; \
       let r = match w.upgrade() { \
         Some(x) if x.n > 100 => { 1 }, \
         Some(x) => { x.n }, \
         None => { 0 } }; \
       if r != 5 { return 3; }; \
       if a.strong_count() != 2 { return 4; }; \
       return 32; }"
    32;
  expect_run "bf loop extract churn count stable"
    "struct Counter { n: i32 } \
     struct Holder { data: Arc<Counter> } \
     fn extract(h: Holder) -> Arc<Counter> { return h.data; } \
     fn main() -> i32 { \
       let base = Arc::new(Counter { n: 3 }); \
       let i = 0; let acc = 0; \
       while i < 50 { \
         let h = Holder { data: base.clone() }; \
         let x = extract(h); \
         acc = acc + x.n; \
         i = i + 1; \
       }; \
       if acc != 150 { return 1; }; \
       if base.strong_count() != 1 { return 2; }; \
       return 33; }"
    33;
  expect_run "bf nested rc and weak clone"
    "fn main() -> i32 { \
       let inner = Rc::new(41); \
       let outer = Rc::new(inner.clone()); \
       if inner.strong_count() != 2 { return 1; }; \
       if **outer != 41 { return 2; }; \
       let w = inner.downgrade(); \
       let w2 = w.clone(); \
       if inner.weak_count() != 2 { return 3; }; \
       return 34; }"
    34;
  expect_run_stdout "bf arena defer runs at arena exit"
    "fn mark(v: i64) { println(\"m{}\", v); } \
     fn main() -> i32 { \
       arena { \
         let v: Vec<i32> = Vec::new(); \
         v.push(1); v.push(2); \
         defer mark(7); \
         println(\"arena {}\", len(v)); \
       }; \
       println(\"after\"); \
       return 0; }"
    0 "arena 2\nm7\nafter\n";
  expect_sla_error "bf arena unsafe weak"
    "fn id_weak(x: Weak<i32>) -> Weak<i32> { return x; } \
     fn main() -> i32 { arena { \
       let a = Rc::new(5); }; return 0; }"
    "ArenaUnsafe";
  (* BT async/Rc tail: Pin/waker/Box block_on, Rc<dyn Trait>,
     generic async, Rc across await, thread pool surface. *)
  expect_run "bt pin waker box block_on loop"
    "async fn job(x: i32) -> i32 { \
       let v = future::defer_ready(x).await; \
       let w = future::defer_ready(v * 10).await; return w; } \
     fn block_on(future: future<i32>) -> i32 { \
       let data: ptr = PTR_NULL(); \
       let raw = RAW_WAKER_NEW(data, data); \
       let waker = WAKER_FROM_RAW(raw); \
       let context = CONTEXT_FROM_WAKER(waker); \
       let boxed = Box::new(future); \
       let future_ref = *boxed; \
       let pinned = stack_alloc(); \
       PIN_MUT_NEW(pinned, future_ref); \
       let guard: i32 = 0; \
       while guard < 100 { \
         let poll = FUTURE_READY_POLL_STATE(PIN_MUT_GET_MUT(pinned)); \
         if POLL_IS_READY(poll) == true { \
           let value: i32 = POLL_VALUE(poll); return value; }; \
         THREAD_SLEEP_MS(1); guard = guard + 1; } \
       panic(9600); } \
     fn main() -> i32 { return block_on(job(4)) + 2; }"
    42;
  expect_run "bt rc dyn trait dispatch"
    "trait Identified { fn get_id(&self) -> int; } \
     struct TypeA { id: int, } \
     struct TypeB { id: int, extra: int, } \
     impl Identified for TypeA { \
       fn get_id(&self) -> int { return self.id; } } \
     impl Identified for TypeB { \
       fn get_id(&self) -> int { return self.id + self.extra; } } \
     fn main() -> i32 { \
       let obj: Rc<dyn Identified> = Rc::new(TypeA { id: 42 }); \
       let borrowed: &dyn Identified = &*obj; \
       if borrowed.get_id() != 42 { panic(1); }; \
       let obj2: Rc<dyn Identified> = Rc::new(TypeB { id: 20, extra: 2 }); \
       if obj2.get_id() != 22 { panic(2); }; \
       let obj3: Box<dyn Identified> = Box::new(TypeA { id: 7 }); \
       let b3: &dyn Identified = &*obj3; \
       if b3.get_id() != 7 { panic(3); }; \
       let obj4 = obj.clone(); \
       if obj4.strong_count() != 2 { panic(4); }; \
       return 42; }"
    42;
  expect_run "bt dyn payload drop releases owned fields"
    "trait Identified { fn get_id(&self) -> int; } \
     struct Holder { cell: Rc<i32>, } \
     impl Identified for Holder { \
       fn get_id(&self) -> int { return *self.cell; } } \
     fn main() -> i32 { \
       let cell: Rc<i32> = Rc::new(42); \
       { let obj: Rc<dyn Identified> = \
           Rc::new(Holder { cell: cell.clone() }); \
         if obj.get_id() != 42 { panic(1); }; \
         if cell.strong_count() != 2 { panic(2); }; \
         let obj2 = obj.clone(); \
         if obj2.get_id() != 42 { panic(3); }; } \
       if cell.strong_count() != 1 { panic(4); }; \
       { let bobj: Box<dyn Identified> = \
           Box::new(Holder { cell: cell.clone() }); \
         let bb: &dyn Identified = &*bobj; \
         if bb.get_id() != 42 { panic(5); }; \
         if cell.strong_count() != 2 { panic(6); }; } \
       if cell.strong_count() != 1 { panic(7); }; \
       return 42; }"
    42;
  expect_run "bt generic async monomorphized"
    "async fn ident<T>(x: T) -> T { \
       let v = future::defer_ready(x).await; return v; } \
     fn main() -> i32 { \
       let a = ident(40); \
       let t = task::new(a); \
       let guard: i32 = 0; \
       while task::poll(t) != true { guard = guard + 1; \
         if guard > 10 { panic(1); }; } \
       if task::result(t) != 40 { panic(2); }; \
       let b: i32 = ident::<i32>(2).await; \
       let c: bool = ident::<bool>(true).await; \
       if c != true { panic(3); }; \
       return task::result(t) + b; }"
    42;
  expect_run "bt rc across await drop on completion"
    "async fn job(cell: Rc<i32>) -> i32 { \
       let v = future::defer_ready(1).await; \
       return *cell + v; } \
     async fn make_rc(x: i32) -> Rc<i32> { \
       let cell = Rc::new(x); \
       let v = future::defer_ready(1).await; \
       if v != 1 { panic(1); }; return cell; } \
     fn main() -> i32 { \
       let cell = Rc::new(41); \
       let keep = cell.clone(); \
       let r: i32 = job(cell).await; \
       if r != 42 { panic(2); }; \
       if keep.strong_count() != 1 { panic(3); }; \
       let made: Rc<i32> = make_rc(41).await; \
       if *made != 41 { panic(4); }; \
       if made.strong_count() != 1 { panic(5); }; \
       return r; }"
    42;
  expect_run "bt arc mutex guard unlock"
    "fn main() -> i32 { \
       let cell: Arc<Mutex<i32> > = Arc::new(Mutex::new(1)); \
       { let g = (*cell).lock().unwrap(); *g = *g + 41; } \
       { let g = (*cell).lock().unwrap(); \
         if *g != 42 { panic(1); }; } \
       return 42; }"
    42;
  expect_sla_error "bt dyn without impl rejected"
    "trait T { fn m(&self) -> i32; } struct A { x: i32, } \
     fn main() -> i32 { let o: Rc<dyn T> = Rc::new(A { x: 1 }); \
       return o.m(); }"
    "no impl T for A";
  expect_sla_error "bt generic async uninferred rejected"
    "async fn id<T>(x: T) -> T { return x; } \
     fn main() -> i32 { let f = id(make()); return 0; }"
    "cannot infer type argument";
  expect_sla_error "bt pin get mut non-pinned rejected"
    "fn main() -> i32 { let p = 3; let q = PIN_MUT_GET_MUT(p); \
       return 0; }"
    "PIN_MUT_GET_MUT takes a pinned future slot"


(* BL crate mangling: the SA header carries the export
   surface.  Ordinary definitions stay [@name] (the object
   emitter crate-mangles them); [extern] definitions and
   [@no_mangle] definitions lower to [@export name] so they
   keep the bare ABI symbol. *)
let test_bl_mangling () =
  let contains hay needle =
    let n = String.length hay and m = String.length needle in
    let rec go i =
      i + m <= n && (String.sub hay i m = needle || go (i + 1))
    in
    go 0
  in
  let sa =
    Sla_frontend.compile_to_sa
      "fn helper() -> i64 { return 1; } \
       @no_mangle fn exported_one() -> i64 { return helper(); } \
       extern \"C\" fn exported_two() -> i64 { return 2; } \
       fn main() -> i32 { return 0; }"
  in
  check "bl ordinary definition stays @name"
    (contains sa "@helper(" && not (contains sa "@export helper"));
  check "bl no_mangle definition lowers to @export"
    (contains sa "@export exported_one(");
  check "bl extern definition lowers to @export"
    (contains sa "@export exported_two(");
  check "bl main stays @main" (contains sa "@main(");
  let sa =
    Sla_frontend.compile_to_sa
      "@no_mangle fn id<T>(x: T) -> T { return x; } \
       fn main() -> i32 { return id(3) as i32; }"
  in
  check "bl generic instantiation is not exported"
    (contains sa "@id__" && not (contains sa "@export id__"));
  expect_sla_error "bl reject no_mangle extern block"
    "@no_mangle extern \"C\" { fn f() -> i64; } \
     fn main() -> i32 { return 0; }"
    "@no_mangle on an extern block"
(* BR heap reclaim: Vec/Map/Box/String churn must recycle the
   default arena instead of leaking every generation (whole-
   harness rc235 debt).  Interp route here; native churn probes
   are in the BR evidence. *)
let test_br_heap () =
  expect_run_stdout "br vec churn recycles"
    "fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 20000 { let v: Vec<i64> = Vec::new(); \
         let j: i64 = 0; \
         while j < 100 { v.push(j); j = j + 1; } \
         acc = acc + v[99]; i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "1980000\n";
  expect_run_stdout "br string return churn recycles"
    "fn make(i: i64) -> String { \
       return format(\"hello world this is a fairly long string {}\", i); } \
     fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 20000 { let s: String = make(i); \
         acc = acc + len(s) as i64; i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "908890\n";
  expect_run_stdout "br struct string field drop"
    "struct H { s: String, v: Vec<i64> } \
     fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 5000 { \
         let h: H = H { s: format(\"field-{}\", i), v: Vec::new() }; \
         h.v.push(i); acc = acc + len(h.s) as i64 + h.v[0]; \
         i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "12546390\n";
  expect_run_stdout "br map key churn recycles"
    "fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 200 { let m = HashMap::new(); \
         let j: i64 = 0; \
         while j < 50 { m.insert(format(\"key-{}\", j), j as i32); \
           j = j + 1; } \
         acc = acc + m.get(format(\"key-49\")).copied().unwrap_or_default() as i64; \
         i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "9800\n";
  expect_run_stdout "heap2 enum vec payload churn recycles"
    "enum E { A(Vec<i64>), B(i64) } \
     fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 50000 { let v: Vec<i64> = Vec::new(); \
         let j: i64 = 0; \
         while j < 32 { v.push(j); j = j + 1; } \
         let e: E = E::A(v); \
         match e { E::A(w) => { acc = acc + w[31]; }, \
                   E::B(n) => { acc = acc + n; } } \
         i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "1550000\n";
  expect_run_stdout "heap2 param vec copy churn recycles"
    "struct W { v: Vec<i64>, w: Vec<i64> } \
     fn take(x: W) -> i64 { return x.v[31] + x.w[31]; } \
     fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 50000 { \
         let a: Vec<i64> = Vec::new(); let b: Vec<i64> = Vec::new(); \
         let j: i64 = 0; \
         while j < 32 { a.push(j); b.push(j); j = j + 1; } \
         let s: W = W { v: a, w: b }; \
         acc = acc + take(s); i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "3100000\n";
  expect_run_stdout "heap2 enum string payload churn"
    "enum E { A(String), B(i64) } \
     fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 20000 { \
         let e: E = E::A(format(\"payload-{}-abcdefghijklmnopqrstuvwxyz\", i)); \
         match e { E::A(s) => { acc = acc + len(s) as i64; }, \
                   E::B(n) => { acc = acc + n; } } \
         i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "788890\n";
  expect_run_stdout "heap3 str alias refcount churn recycles"
    "@import \"sa_std/string.sai\"\n@import \"sa_std/fmt.sai\"\n\
     struct Str { ptr: u64, len: u64 } struct H { s: Str } \
     fn mk(s: string) -> Str { let h: u64 = sa_string_from_bytes(STR_PTR(s), STR_LEN(s)); \
       return Str { ptr: sa_fmt_buffer_data(h) as u64, len: sa_fmt_buffer_len(h) }; } \
     fn cat(a: Str, b: Str) -> Str { let h: u64 = sa_string_concat(a.ptr as ptr, a.len, b.ptr as ptr, b.len); \
       return Str { ptr: sa_fmt_buffer_data(h) as u64, len: sa_fmt_buffer_len(h) }; } \
     fn take(x: Str) -> i64 { return x.len as i64; } \
     fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 200000 { \
         let a: Str = cat(mk(\"payload-\"), mk(\"abcdefghijklmnopqrstuvwxyz0123456789\")); \
         let b: Str = a; let h: H = H { s: b }; \
         let v: Vec<Str> = Vec::new(); v.push(h.s); v.push(a); \
         let c: Str = v[0]; acc = acc + c.len as i64 + take(b); \
         let d: Str = mk(\"x\"); d = a; acc = acc + d.len as i64; \
         i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "26400000\n";
  expect_run_stdout "heap4 str temporary churn recycles"
    "@import \"sa_std/string.sai\"\n@import \"sa_std/fmt.sai\"\n\
     struct Str { ptr: u64, len: u64 } struct H { s: Str, n: i64 } \
     enum E { A(Str), B(i64) } \
     fn mk(s: string) -> Str { let h: u64 = sa_string_from_bytes(STR_PTR(s), STR_LEN(s)); \
       return Str { ptr: sa_fmt_buffer_data(h) as u64, len: sa_fmt_buffer_len(h) }; } \
     fn cat(a: Str, b: Str) -> Str { let h: u64 = sa_string_concat(a.ptr as ptr, a.len, b.ptr as ptr, b.len); \
       return Str { ptr: sa_fmt_buffer_data(h) as u64, len: sa_fmt_buffer_len(h) }; } \
     fn take(x: Str) -> i64 { return x.len as i64; } \
     fn mkh() -> H { return H { s: cat(mk(\"payload-\"), mk(\"abcdefghijklmnopqrstuvwxyz0123456789\")), n: 7 }; } \
     fn mkv() -> Vec<Str> { let v: Vec<Str> = Vec::new(); \
       v.push(cat(mk(\"payload-\"), mk(\"abcdefghijklmnopqrstuvwxyz0123456789\"))); return v; } \
     fn retopt() -> Option<Str> { return Some(cat(mk(\"payload-\"), mk(\"abcdefghijklmnopqrstuvwxyz0123456789\"))); } \
     fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 100000 { \
         acc = acc + take(cat(mk(\"payload-\"), mk(\"abcdefghijklmnopqrstuvwxyz0123456789\"))); \
         acc = acc + take(mkh().s); \
         acc = acc + mkh().s.len as i64; \
         acc = acc + mkv().len() as i64; \
         for s in mkv() { acc = acc + s.len as i64; } \
         let x: i64 = match retopt() { Some(s) => { s.len as i64 }, None => { 0 } }; \
         acc = acc + x; \
         let h: H = H { n: 9, ..mkh() }; acc = acc + h.s.len as i64; \
         i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "26500000\n";
  expect_run_stdout "heap5 string concat churn reuses stack area"
    "fn mks() -> string { return \"payload-abcdefghijklmnopqrstuvwxyz0123456789\"; } \
     fn main() -> i32 { let i: i64 = 0; let acc: i64 = 0; \
       while i < 120000 { let s: string = mks() + mks(); \
         acc = acc + len(s) as i64; i = i + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "10560000\n";
  expect_run_stdout "heap6 vec param assign churn recycles"
    "fn push_n(out: Vec<u8>, n: i64) -> Vec<u8> { \
       let i: i64 = 0; \
       while i < n { out.push(65 as u8); i = i + 1; } \
       return out; } \
     fn fill(out: Vec<u8>) -> Vec<u8> { \
       let k: i64 = 0; \
       while k < 500 { out = push_n(out, 16); k = k + 1; } \
       return out; } \
     fn main() -> i32 { let r: i64 = 0; let acc: i64 = 0; \
       while r < 100 { \
         let out: Vec<u8> = Vec::new(); \
         let res: Vec<u8> = fill(out); \
         acc = acc + res.len() as i64; r = r + 1; } \
       println(\"{}\", acc); return 0; }"
    0 "800000\n"

(* Optional chaining / nullish coalescing / nullish
   assignment (2026-12-24): [?.] field/method/index steps
   over a builtin [Option] payload with plain-step
   absorption and [Option] flattening, [??] with payload or
   [Option] right operand, [??=] over [Option] places.
   Short-circuiting is pinned by side-effect prints. *)
let test_optchain () =
  expect_run_stdout "optchain field method none defaults"
    "struct Point { x: i32, y: i32 } \
     impl Point { fn sum(self) -> i32 { return self.x + self.y; } } \
     fn main() -> i32 { \
       let o: Option<Point> = Some(Point { x: 3, y: 4 }); \
       let n: Option<Point> = None; \
       println(\"{},{},{},{}\", o?.x ?? 0, n?.x ?? 7, \
         o?.sum() ?? 0, n?.sum() ?? 9); return 0; }"
    0 "3,7,7,9\n";
  expect_run_stdout "optchain absorbed plain steps and nesting"
    "struct Point { x: i32, y: i32 } \
     impl Point { \
       fn scaled(self, k: i32) -> Point { \
         return Point { x: self.x * k, y: self.y * k }; } } \
     struct Inner { v: Option<i32> } \
     struct Outer { inner: Option<Inner> } \
     fn main() -> i32 { \
       let o: Option<Point> = Some(Point { x: 3, y: 4 }); \
       let a: Option<Outer> = \
         Some(Outer { inner: Some(Inner { v: Some(11) }) }); \
       let b: Option<Outer> = Some(Outer { inner: None }); \
       println(\"{},{},{}\", o?.scaled(2).x ?? 0, \
         a?.inner?.v ?? 0, b?.inner?.v ?? 6); return 0; }"
    0 "6,11,6\n";
  expect_run_stdout "optchain index forms and slice"
    "fn main() -> i32 { \
       let oa: Option<[i32; 3]> = Some([10, 20, 30]); \
       let os: Option<string> = Some(\"hello\"); \
       println(\"{},{},{}\", oa?.[1] ?? 0, oa?[2] ?? 0, \
         os?.[0..2]?.len() ?? 0); return 0; }"
    0 "20,30,2\n";
  expect_run_stdout "optchain flattening option results"
    "struct Point { x: i32 } \
     impl Point { fn maybe(self) -> Option<i32> { \
       if self.x > 0 { return Some(self.x); } return None; } } \
     fn main() -> i32 { \
       let o: Option<Point> = Some(Point { x: 3 }); \
       let n: Option<Point> = None; \
       let oo: Option<Option<i32>> = Some(Some(21)); \
       println(\"{},{},{}\", o?.maybe() ?? 0, n?.maybe() ?? 5, \
         oo?.unwrap() ?? 0); return 0; }"
    0 "3,5,21\n";
  expect_run_stdout "optchain void method only on some"
    "struct Point { x: i32 } \
     impl Point { fn shout(self) { println(\"shout {}\", self.x); } } \
     fn main() -> i32 { \
       let o: Option<Point> = Some(Point { x: 3 }); \
       let n: Option<Point> = None; \
       o?.shout(); n?.shout(); return 0; }"
    0 "shout 3\n";
  expect_run_stdout "nullish forms and short circuit"
    "fn side(v: i32) -> i32 { println(\"side {}\", v); return v; } \
     fn main() -> i32 { \
       let p: Option<i32> = Some(61); \
       let q: Option<i32> = p ?? Some(62); \
       let r: Option<i32> = None ?? p; \
       let a: Option<i32> = None; \
       let b: Option<i32> = None; \
       println(\"{},{},{}\", q ?? 0, r ?? 0, a ?? b ?? 91); \
       println(\"{}\", a ?? side(71)); \
       println(\"{}\", p ?? side(72)); return 0; }"
    0 "61,61,91\nside 71\n71\n61\n";
  expect_run_stdout "nullish assign places and short circuit"
    "fn side(v: i32) -> i32 { println(\"side {}\", v); return v; } \
     struct Wrap { n: Option<i32> } \
     fn main() -> i32 { \
       let a: Option<i32> = None; \
       a ??= 51; a ??= side(99); \
       let w = Wrap { n: None }; \
       w.n ??= 8; w.n ??= side(98); \
       let arr: [Option<i32>; 2] = [Some(11), None]; \
       arr[1] ??= 13; \
       println(\"{},{},{}\", a ?? 0, w.n ?? 0, arr[1] ?? 0); \
       return 0; }"
    0 "51,8,13\n";
  expect_run_stdout "optchain ternary and try coexistence"
    "struct Point { x: i32 } \
     fn try_inc(o: Option<i32>) -> Option<i32> { \
       let v = o?; return Some(v + 1); } \
     fn chain_try(o: Option<Point>) -> Option<i32> { \
       let v = o?.x?; return Some(v + 1); } \
     fn main() -> i32 { \
       let o: Option<Point> = Some(Point { x: 3 }); \
       let t = true ? [1, 2][0] : 3; \
       let t2 = false ? o?.x ?? 1 : 2; \
       println(\"{},{},{},{}\", t, t2, try_inc(Some(1)) ?? 0, \
         chain_try(o) ?? 0); return 0; }"
    0 "1,2,2,4\n";
  expect_run_stdout "optchain generic holder and collections"
    "struct Holder<T> { v: T } \
     fn hv<T>(o: Option<Holder<T>>) -> Option<T> { return o?.v; } \
     fn main() -> i32 { \
       let h: Option<Holder<i32>> = Some(Holder<i32> { v: 41 }); \
       let m = HashMap::new(); m.insert(\"a\", 51); \
       let om: Option<HashMap<string, i32>> = Some(m); \
       let nm: Option<HashMap<string, i32>> = None; \
       println(\"{},{},{},{}\", hv(h) ?? 0, om?.len() ?? 0, \
         om?.get(\"a\").copied().unwrap_or(0) ?? 0, \
         nm?.len() ?? 61); return 0; }"
    0 "41,1,51,61\n";
  expect_run_stdout "optchain receiver once arg short circuit"
    "struct Point { x: i32 } \
     impl Point { fn add(self, k: i32) -> i32 { \
       return self.x + k; } } \
     fn side(v: i32) -> i32 { println(\"side {}\", v); return v; } \
     fn make(v: i32) -> Option<Point> { \
       println(\"make {}\", v); return Some(Point { x: v }); } \
     fn main() -> i32 { \
       let n: Option<Point> = None; \
       println(\"{}\", n?.add(side(31)) ?? 0); \
       println(\"{}\", make(21)?.x ?? 0); return 0; }"
    0 "0\nmake 21\n21\n";
  expect_sla_error "reject optchain non-option receiver"
    "struct P { x: i32 } fn main() -> i32 { \
       let p = P { x: 1 }; return p?.x ?? 0; }"
    "optional chaining (?.) requires an Option operand, got P";
  expect_sla_error "reject nullish non-option lhs"
    "fn main() -> i32 { return 5 ?? 6; }"
    "nullish coalescing (??) requires an Option operand, got i32";
  expect_sla_error "reject nullish assign non-option place"
    "fn main() -> i32 { let x = 5; x ??= 6; return x; }"
    "nullish assignment (??=) requires an Option operand";
  expect_sla_error "reject optional call non-callable payload"
    "fn main() -> i32 { let o: Option<i32> = Some(1); \
       return o?.() ?? 0; }"
    "optional call ?.() requires a callable Option payload";
  expect_sla_error "reject optchain unknown field"
    "struct P { x: i32 } fn main() -> i32 { \
       let o: Option<P> = Some(P { x: 1 }); return o?.zz ?? 0; }"
    "cannot infer the result type of optional chain step '.zz'";
  expect_sla_error "reject assign to optional chain"
    "struct P { x: i32 } fn main() -> i32 { \
       let o: Option<P> = Some(P { x: 1 }); o?.x = 2; return 0; }"
    "assignment target must be";
  expect_sla_error "reject optchain bare none"
    "struct P { x: i32 } fn main() -> i32 { return None?.x ?? 0; }"
    "optional chaining (?.) on a bare None";
  expect_sla_error "reject optchain user option type"
    "struct Option<T> { has: bool, v: T } \
     fn main() -> i32 { let o = Option<i32> { has: true, v: 1 }; \
       return o?.v ?? 0; }"
    "needs the builtin Option surface";
  expect_sla_error "reject plain step over inner option"
    "struct I { v: Option<i32> } struct O { inner: Option<I> } \
     fn main() -> i32 { \
       let o: Option<O> = Some(O { inner: Some(I { v: Some(1) }) }); \
       return o?.inner.v ?? 0; }"
    "does not unwrap an inner Option";
  expect_sla_error "reject chained nullish assign"
    "fn main() -> i32 { let a: Option<i32> = None; \
       let b: Option<i32> = None; a ??= b ??= 3; return a ?? 0; }"
    "expected ';'"

(* BK cold-build unit: concrete-function grouping in the
   monomorphizer is hash-table based (was a quadratic
   association list) and the template-validation context is
   skipped when a program declares no generics.  Group and
   member order, redeclaration diagnostics, the unbound
   type-variable error and unused-template validation must
   be unchanged. *)
let test_bk_mono_grouping () =
  let buf = Buffer.create 8192 in
  for i = 0 to 199 do
    Printf.bprintf buf "fn bk_f%d(x: i32) -> i32 { return x + %d; } " i i
  done;
  Buffer.add_string buf
    "fn bk_pick(x: i32) -> i32 { return 1; } \
     fn bk_pick(x: f64) -> i32 { return 2; } \
     fn bk_pick(x: i32, y: i32) -> i32 { return x + y; } \
     fn main() -> i32 { let b: f64 = 2.5; \
     return bk_f0(0) + bk_f199(0) - 199 + bk_pick(7) + bk_pick(b) \
       + bk_pick(20, 19); }";
  expect_run "bk grouping order over many concrete fns"
    (Buffer.contents buf) 42;
  expect_sla_error "bk redeclaration identical signature"
    "fn f(x: i32) -> i32 { return x; } \
     fn f(x: i32) -> i32 { return x + 1; } \
     fn main() -> i32 { return f(1); }"
    "duplicate function `f` is already defined";
  expect_sla_error "bk redeclaration return type only"
    "fn f(x: i32) -> i32 { return x; } \
     fn f(x: i32) -> i64 { return x as i64; } \
     fn main() -> i32 { return f(1); }"
    "may not differ by return type only";
  expect_sla_error "bk unbound type variable without generics"
    "fn f(x: T) -> i32 { return 0; } \
     fn main() -> i32 { return 0; }"
    "type 'T' is not declared in this program";
  expect_sla_error "bk unused generic template still validated"
    "struct S<T> { a: Nope } \
     fn main() -> i32 { return 0; }"
    "type 'Nope' is not declared in this program"

(* AY sa-volume: single-space instruction indent and no
   jmp-to-immediately-following-label in generated SA. *)
let test_ay_sa_volume () =
  let src =
    "fn pick(x: i64) -> i64 { if x > 3 { return x + 1; } \
     else { return x - 1; } } \
     fn main() -> i64 { let t: i64 = 0; let i: i64 = 0; \
     while i < 10 { t = t + pick(i); i = i + 1; } return t; }"
  in
  (match (try `Ok (Sla_frontend.compile_to_sa src)
          with Sla_error.Error (_, msg) -> `Err msg) with
   | `Err msg -> report "ay sa volume shape" false ("compile error: " ^ msg)
   | `Ok sa ->
       let lines = String.split_on_char '\n' sa in
       let deep_indent =
         List.exists
           (fun l ->
              String.length l >= 4 && String.sub l 0 4 = "    ")
           lines
       in
       let rec jmp_next = function
         | a :: (b :: _ as rest) ->
             let t = String.trim a in
             (String.length t > 4 && String.sub t 0 4 = "jmp "
              && String.trim b = String.sub t 4 (String.length t - 4) ^ ":")
             || jmp_next rest
         | _ -> false
       in
       report "ay sa volume shape"
         (not deep_indent && not (jmp_next lines))
         ("SA was:\n" ^ sa));
  expect_run "ay sa volume semantics" src 47

(* BG CLI tool surface: sla build-js/build-wasm/build-c subset
   backends, lint and init mirroring the referee plugin
   (plugin_commands/plugin_cli/plugin_file_lint).  Generated
   JS/C/WASM are executed against the native build in the BG
   evidence probes; here the emitted shapes, subset rejections
   and lint/init semantics are pinned. *)
let bg_contains hay needle =
  let n = String.length needle and m = String.length hay in
  let rec go i =
    i + n <= m && (String.sub hay i n = needle || go (i + 1))
  in
  go 0

let bg_expect_unsupported name f needle =
  match (try ignore (f ()); `Ok
         with Sla_cli.Unsupported msg -> `Err msg) with
  | `Err msg -> report name (bg_contains msg needle) ("error was: " ^ msg)
  | `Ok -> report name false "emitted but Unsupported was expected"

let test_bg_cli () =
  let prog =
    "fn fib(n: i64) -> i64 { if n < 2 { return n; }; \
     return fib(n - 1) + fib(n - 2); } \
     fn main() -> i32 { println(\"fib={}\", fib(10)); return 7; }"
  in
  let js = Sla_cli.emit_js ~filename:"<test>" ~format:`Esm prog in
  check "bg js esm shape"
    (bg_contains js "function sla_fib"
     && bg_contains js "console.log"
     && bg_contains js "process.exitCode = sla_main() | 0"
     && bg_contains js "export {");
  let cjs = Sla_cli.emit_js ~filename:"<test>" ~format:`Cjs prog in
  check "bg js cjs shape" (bg_contains cjs "module.exports");
  let c = Sla_cli.emit_c ~filename:"<test>" prog in
  check "bg c shape"
    (bg_contains c "#include <stdint.h>"
     && bg_contains c "int64_t sla_fib"
     && bg_contains c "printf("
     && bg_contains c "int main(void)");
  let wasm = Sla_cli.emit_wasm ~filename:"<test>" prog in
  check "bg wasm magic and exports"
    (String.length wasm > 8
     && String.sub wasm 0 4 = "\x00asm"
     && bg_contains wasm "sla_print_i64"
     && bg_contains wasm "main"
     && bg_contains wasm "memory");
  let pure =
    "fn add(a: i64, b: i64) -> i64 { return a + b; } \
     fn main() -> i32 { return add(1, 2); }"
  in
  let wasm_pure = Sla_cli.emit_wasm ~filename:"<test>" pure in
  check "bg wasm pure module imports nothing"
    (not (bg_contains wasm_pure "sla_print"));
  bg_expect_unsupported "bg js rejects Vec"
    (fun () ->
       Sla_cli.emit_js ~filename:"<test>" ~format:`Esm
         "fn main() -> i32 { let v: Vec<i64> = Vec::new(); \
          v.push(1); return 0; }")
    "Vec<T> is outside the JS CLI subset";
  bg_expect_unsupported "bg wasm rejects string variable"
    (fun () ->
       Sla_cli.emit_wasm ~filename:"<test>"
         "fn main() -> i32 { let s = \"hi\"; println(s); return 0; }")
    "WASM CLI subset";
  bg_expect_unsupported "bg c rejects string concat"
    (fun () ->
       Sla_cli.emit_c ~filename:"<test>"
         "fn main() -> i32 { let s = \"a\" + \"b\"; \
          println(s); return 0; }")
    "string concatenation is outside the C CLI subset";
  (* unsafe is a boundary marker only: the subset backends emit
     the inner block transparently (expression, statement and
     tail position), while subset-outside constructs inside it
     stay loudly rejected. *)
  let unsafe_prog =
    "fn add(a: i64, b: i64) -> i64 { unsafe { let s = a + b; \
     s * 2 } } \
     fn main() -> i32 { let x = unsafe { add(20, 1) }; \
     unsafe { println(\"x={}\", x); }; \
     let y = 0; \
     while y < 3 { unsafe { y = y + 1; \
     if y == 2 { break; }; }; } \
     return (x + y) as i32; }"
  in
  let ujs = Sla_cli.emit_js ~filename:"<test>" ~format:`Esm unsafe_prog in
  check "bg js unsafe transparent"
    (bg_contains ujs "function sla_add"
     && bg_contains ujs "console.log"
     && bg_contains ujs "break;"
     && not (bg_contains ujs "unsafe"));
  let uc = Sla_cli.emit_c ~filename:"<test>" unsafe_prog in
  check "bg c unsafe transparent"
    (bg_contains uc "int64_t sla_add"
     && bg_contains uc "printf("
     && bg_contains uc "break;"
     && not (bg_contains uc "unsafe"));
  let uwasm = Sla_cli.emit_wasm ~filename:"<test>" unsafe_prog in
  check "bg wasm unsafe transparent"
    (String.length uwasm > 8
     && String.sub uwasm 0 4 = "\x00asm"
     (* println only inside unsafe: imports must still be found *)
     && bg_contains uwasm "sla_print_i64"
     && bg_contains uwasm "main");
  let unsafe_prog2 =
    "fn whole(c: bool) -> i64 { unsafe { \
     if c { return 1; }; 2 } } \
     fn nested() -> i64 { \
     return unsafe { unsafe { let a = 1; a + 1 } }; } \
     fn main() -> i32 { \
     let arr: [i64; 3] = unsafe { [1, 2, 3] }; \
     let v = 1 + unsafe { let t = 2; t * 3 }; \
     if unsafe { v == 7 } { return (whole(true) + nested() \
     + v + arr[2]) as i32; }; return 0; }"
  in
  check "bg js unsafe whole-body/nested/operand"
    (bg_contains
       (Sla_cli.emit_js ~filename:"<test>" ~format:`Esm unsafe_prog2)
       "function sla_whole");
  check "bg c unsafe whole-body/nested/operand/array-let"
    (bg_contains (Sla_cli.emit_c ~filename:"<test>" unsafe_prog2)
       "int64_t sla_whole");
  let bg_unsafe_neg name prog needle =
    bg_expect_unsupported ("bg js unsafe rejects " ^ name)
      (fun () -> Sla_cli.emit_js ~filename:"<test>" ~format:`Esm prog)
      needle;
    bg_expect_unsupported ("bg wasm unsafe rejects " ^ name)
      (fun () -> Sla_cli.emit_wasm ~filename:"<test>" prog)
      needle;
    bg_expect_unsupported ("bg c unsafe rejects " ^ name)
      (fun () -> Sla_cli.emit_c ~filename:"<test>" prog)
      needle
  in
  bg_unsafe_neg "Vec"
    "fn main() -> i32 { \
     return unsafe { let v: Vec<i64> = Vec::new(); 1 }; }"
    "Vec<T> is outside the";
  bg_unsafe_neg "deref"
    "fn main() -> i32 { let x = 41; \
     return unsafe { *&x } as i32; }"
    "dereference is outside the";
  bg_unsafe_neg "raw memory"
    "fn main() -> i32 { return unsafe { \
     let p = stack_alloc(8); PTR_BYTE_AT(p, 0) as i32 }; }"
    "call to stack_alloc is outside the";
  bg_expect_unsupported "bg js unsafe expr-position return"
    (fun () ->
       Sla_cli.emit_js ~filename:"<test>" ~format:`Esm
         "fn f(c: bool) -> i64 { \
          let x = unsafe { if c { return 1; }; 2 }; return x; } \
          fn main() -> i32 { return f(true) as i32; }")
    "return/break/continue inside an unsafe expression block";
  check "bg lint count physical lines"
    (Sla_cli.count_physical_lines "" = 0
     && Sla_cli.count_physical_lines "fn main() {}" = 1
     && Sla_cli.count_physical_lines "fn main() {}\n" = 1
     && Sla_cli.count_physical_lines "a\nb\nc\n" = 3
     && Sla_cli.count_physical_lines "a\nb\nc" = 3
     && Sla_cli.count_physical_lines "a\r\nb\r\nc\r\nd\r\n" = 4);
  check "bg lint import path from line"
    (Sla_cli.import_path_from_line "@import \"sub/b.sla\""
     = Some "sub/b.sla"
     && Sla_cli.import_path_from_line "  @import sa_std/core/task.sa;"
        = Some "sa_std/core/task.sa"
     && Sla_cli.import_path_from_line "fn main() {}" = None);
  (* init + lint over a real temp tree *)
  let root =
    let f = Filename.temp_file "bg_cli_test" "" in
    Sys.remove f;
    Unix.mkdir f 0o755;
    f
  in
  let sink = open_out (Filename.concat root "sink.txt") in
  let app = Filename.concat root "demo_app" in
  let rc1 = Sla_cli.run_init ~out:sink ~err:sink [ app ] in
  let read path =
    let ic = open_in_bin path in
    let buf = Buffer.create 256 in
    (try while true do Buffer.add_channel buf ic 256 done
     with End_of_file -> ());
    close_in ic;
    Buffer.contents buf
  in
  check "bg init scaffolds project"
    (rc1 = 0
     && bg_contains (read (Filename.concat app "sa.mod"))
          "package \"demo_app\""
     && bg_contains
          (read (Filename.concat (Filename.concat app "src") "main.sla"))
          "fn main() -> i32"
     && bg_contains (read (Filename.concat app ".gitignore"))
          ".sla-cache/");
  check "bg init second run fails"
    (Sla_cli.run_init ~out:sink ~err:sink [ app ] = 1);
  check "bg init unknown option fails"
    (Sla_cli.run_init ~out:sink ~err:sink [ "--bogus" ] = 1);
  let write path text =
    let oc = open_out_bin path in
    output_string oc text;
    close_out oc
  in
  let lintdir = Filename.concat root "lintdir" in
  Unix.mkdir lintdir 0o755;
  Unix.mkdir (Filename.concat lintdir "sub") 0o755;
  write (Filename.concat lintdir "a.sla")
    "@import \"sub/b.sla\"\nfn main() -> i32 { return 0; }\n";
  write (Filename.concat (Filename.concat lintdir "sub") "b.sla")
    "fn b() -> i64 { return 1; }\nfn c() -> i64 { return 2; }\n\
     fn d() -> i64 { return 3; }\n";
  check "bg lint warning mode succeeds over limit"
    (Sla_cli.run_lint ~out:sink ~err:sink
       [ lintdir; "--max-lines"; "2" ] = 0);
  check "bg lint strict rejects over limit"
    (Sla_cli.run_lint ~out:sink ~err:sink
       [ lintdir; "--max-lines=2"; "--strict" ] = 1);
  check "bg lint import closure from single file"
    (Sla_cli.run_lint ~out:sink ~err:sink
       [ Filename.concat lintdir "a.sla"; "--max-lines"; "2";
         "--strict" ] = 1);
  check "bg lint missing target fails"
    (Sla_cli.run_lint ~out:sink ~err:sink
       [ Filename.concat root "nope.sla" ] = 1);
  check "bg lint bad max-lines fails"
    (Sla_cli.run_lint ~out:sink ~err:sink
       [ lintdir; "--max-lines"; "0" ] = 1);
  check "bg lint help succeeds"
    (Sla_cli.run_lint ~out:sink ~err:sink [ "--help" ] = 0);
  close_out sink;
  (* face7 decl-target materialization (referee
     decl_materialize golden corpus shape): native everywhere
     except build-wasm's wasm32, loud named errors, identity
     without markers. *)
  let decl_src =
    "fn flags() -> i32 {\n// @target-begin\n// @target native\n\
     \    return 16418;\n// @target wasm32\n    return 34;\n\
     // @target-end\n}\nfn main() -> i32 { return flags(); }\n"
  in
  check "decl-target native selects native variant"
    (bg_contains
       (Sla_decl_target.materialize Sla_decl_target.Native decl_src)
       "return 16418;"
     && not
          (bg_contains
             (Sla_decl_target.materialize Sla_decl_target.Native
                decl_src)
             "return 34;"));
  check "decl-target wasm32 selects wasm32 variant"
    (bg_contains
       (Sla_decl_target.materialize Sla_decl_target.Wasm32 decl_src)
       "return 34;"
     && not
          (bg_contains
             (Sla_decl_target.materialize Sla_decl_target.Wasm32
                decl_src)
             "16418"));
  check "decl-target identity without markers"
    (Sla_decl_target.materialize Sla_decl_target.Wasm32
       "fn main() -> i32 { return 0; }\n"
     = "fn main() -> i32 { return 0; }\n");
  let decl_err name target src needle =
    match
      (try
         ignore (Sla_decl_target.materialize target src);
         `Ok
       with Sla_error.Error (_, msg) -> `Err msg)
    with
    | `Err msg -> report name (bg_contains msg needle) msg
    | `Ok -> report name false "materialized but error expected"
  in
  decl_err "decl-target missing variant rejected"
    Sla_decl_target.Wasm32
    "// @target-begin\n// @target native\nfn f() -> i32 { return 1; }\n\
     // @target-end\n"
    "MissingTargetVariant";
  decl_err "decl-target duplicate variant rejected"
    Sla_decl_target.Native
    "// @target-begin\n// @target native\nfn f() -> i32 { return 1; }\n\
     // @target native\nfn f() -> i32 { return 1; }\n\
     // @target wasm32\nfn f() -> i32 { return 2; }\n// @target-end\n"
    "DuplicateTargetVariant";
  decl_err "decl-target unknown target rejected"
    Sla_decl_target.Native
    "// @target-begin\n// @target mips\nfn f() -> i32 { return 1; }\n\
     // @target-end\n"
    "UnknownTargetName";
  decl_err "decl-target empty selected section rejected"
    Sla_decl_target.Native
    "// @target-begin\n// @target native\n// @target wasm32\n\
     fn f() -> i32 { return 2; }\n// @target-end\n"
    "EmptyTargetSection";
  decl_err "decl-target stray end rejected" Sla_decl_target.Native
    "// @target-end\n" "EndWithoutTargetBlock";
  decl_err "decl-target unterminated rejected"
    Sla_decl_target.Native
    "// @target-begin\n// @target native\nfn f() -> i32 { return 1; }\n"
    "UnterminatedTargetBlock";
  decl_err "decl-target nested rejected" Sla_decl_target.Native
    "// @target-begin\n// @target-begin\n// @target native\n\
     fn f() -> i32 { return 1; }\n// @target-end\n"
    "NestedTargetBlock";
  decl_err "decl-target content outside section rejected"
    Sla_decl_target.Native
    "// @target-begin\nfn f() -> i32 { return 1; }\n\
     // @target native\nfn f() -> i32 { return 1; }\n\
     // @target wasm32\nfn f() -> i32 { return 2; }\n// @target-end\n"
    "ContentOutsideTargetSection";
  (* End to end: native compile runs the native variant, JS/C
     emit it, WASM emits the wasm32 variant. *)
  let (code, _) = Sla_frontend.run_main decl_src in
  check "decl-target native run exit is native variant"
    (code = 16418 mod 256 || code = 16418);
  check "decl-target js emits native variant"
    (bg_contains
       (Sla_cli.emit_js ~filename:"<test>" ~format:`Esm decl_src)
       "16418");
  check "decl-target c emits native variant"
    (bg_contains (Sla_cli.emit_c ~filename:"<test>" decl_src) "16418");
  let decl_wasm = Sla_cli.emit_wasm ~filename:"<test>" decl_src in
  check "decl-target wasm emits wasm32 variant"
    (String.length decl_wasm > 8
     && String.sub decl_wasm 0 4 = "\x00asm"
     && not (bg_contains decl_wasm "\x12\x40")
     (* 16418 as LEB128 would be 0x92 0x80 0x01; the wasm32
        variant returns 34, so the native constant's bytes
        must be absent *)
     && not (bg_contains decl_wasm "\x92\x80\x01"))
(* BH sublanguage/shader/comptime (referee J-1): registration
   is load-bearing, shader declarations check alongside SLA
   code and lower to no SA, named diagnostics match the
   referee, and i64 comptime const folds reject overflow
   loudly instead of wrapping. *)
let test_bh_sublang () =
  expect_tests_pass "shader declarations check alongside SLA code"
    "@sublanguage shader; \
     @capability(gpu) extern fn gpu_draw() -> i32; \
     shader Base { \
       priority 0; \
       @global struct Camera { view_proj: mat4; } \
       @input position: vec3; \
       @input uv: vec2; \
       @param base_color: vec4; \
       @param tex: sampler2D; \
       var v_uv: vec2; \
       vertex { \
         v_uv = uv; \
         clip_position = Camera.view_proj * vec4(position, 1.0); \
       } \
       fragment { \
         frag_color = tex.get(v_uv) * base_color; \
       } \
     } \
     shader Tint { \
       priority 10; \
       @param tint: vec4; \
       @const USE_TINT: bool = true; \
       var tint_boost: vec4; \
       var tint_pre: vec4; \
       init { \
         tint_pre = tint_boost + tint; \
         tint_boost = tint * 0.5; \
       } \
       fragment { \
         if USE_TINT { \
           frag_color = frag_color * tint_pre; \
         } \
       } \
     } \
     fn meaning() -> i64 { return 42; } \
     @test \"shader declarations check alongside SLA code\"() { \
       if meaning() != 42 { panic(51101); }; \
     }"
    1;
  expect_run_stdout "shader swizzle/mat/construct checks, no SA emitted"
    "@sublanguage shader; \
     @capability(gpu) extern fn gpu_draw() -> i32; \
     shader Swz { \
       @param tint: vec4; \
       @const SCALE: f32 = 0.5; \
       @const COUNT: u32 = 3; \
       var acc: vec3; \
       var m: mat3; \
       init { \
         acc = tint.rgb * SCALE; \
         acc.xy = vec2(1.0); \
         m = mat3(1.0); \
         acc = m * acc + vec3(float(COUNT)); \
       } \
       fragment { frag_color = vec4(acc, 1.0); } \
     } \
     fn main() -> i32 { println(\"ok\"); return 0; }"
    0 "ok\n";
  expect_sla_error "reject unregistered shader declaration"
    "shader Base { priority 0; } fn f() -> i64 { return 0; }"
    "expected a declaration";
  expect_sla_error "reject unbound sublanguage kind"
    "@sublanguage capsule; fn f() -> i64 { return 0; }"
    "SublanguageNotBound";
  expect_sla_error "reject shader stage violation"
    "@sublanguage shader; \
     shader Bad { @input position: vec3; \
       fragment { frag_color = vec4(position, 1.0); } }"
    "ShaderStageViolation";
  expect_sla_error "reject shader dimension mismatch"
    "@sublanguage shader; \
     shader Bad { @param a: vec2; @param b: vec3; var v: vec3; \
       init { v = a + b; } }"
    "ShaderDimensionMismatch";
  expect_sla_error "reject shader duplicate name"
    "@sublanguage shader; \
     shader Bad { @param tint: vec4; @param tint: vec4; }"
    "ShaderDuplicateName";
  expect_sla_error "reject shader reserved output name"
    "@sublanguage shader; \
     shader Bad { var frag_color: vec4; }"
    "ShaderDuplicateName";
  expect_sla_error "reject shader @const type mismatch"
    "@sublanguage shader; \
     shader Bad { @const FLAG: bool = 1; }"
    "ShaderConstTypeMismatch";
  expect_sla_error "reject shader @const negative u32"
    "@sublanguage shader; \
     shader Bad { @const N: u32 = -1; }"
    "ShaderConstTypeMismatch";
  expect_sla_error "reject shader readonly assign"
    "@sublanguage shader; \
     shader Bad { @param tint: vec4; \
       fragment { tint = vec4(1.0); } }"
    "ShaderReadOnlyAssign";
  expect_sla_error "reject shader unknown name"
    "@sublanguage shader; \
     shader Bad { fragment { frag_color = missing; } }"
    "ShaderUnknownName";
  expect_sla_error "reject shader sample of non-sampler"
    "@sublanguage shader; \
     shader Bad { @param tint: vec4; var v: vec2; \
       fragment { frag_color = tint.get(v); } }"
    "ShaderSampleTarget";
  expect_sla_error "reject shader construct arity"
    "@sublanguage shader; \
     shader Bad { var v: vec3; init { v = vec3(1.0, 2.0); } }"
    "ShaderConstructArity";
  expect_sla_error "reject shader invalid swizzle"
    "@sublanguage shader; \
     shader Bad { @param tint: vec4; var v: vec2; \
       init { v = tint.xg; } }"
    "ShaderInvalidSwizzle";
  expect_sla_error "reject shader redeclaring a function"
    "@sublanguage shader; \
     shader thing { priority 0; } \
     fn thing() -> i64 { return 0; }"
    "Redeclaration";
  (* BEAR caliber (2026-12-28): shader execution via
     extern+cap token; no cap loud, GPU handle never a
     raw ptr, caller without the gpu cap loud. *)
  expect_sla_error "reject shader without gpu cap entry"
    "@sublanguage shader; \
     shader Base { priority 0; } \
     fn main() -> i32 { return 0; }"
    "has no extern entry holding @capability(gpu)";
  expect_sla_error "reject gpu extern raw ptr handle"
    "@sublanguage shader; \
     @capability(gpu) extern fn gpu_draw(h: ptr) -> i32; \
     shader Base { priority 0; } \
     fn main() -> i32 { return 0; }"
    "a GPU handle is never a raw ptr";
  expect_sla_error "reject gpu call without cap"
    "@capability(gpu) extern fn gpu_draw() -> i32; \
     fn main() -> i32 { return gpu_draw(); }"
    "requires @capability(gpu)";
  expect_run "gpu cap extern call exit42"
    "@capability(gpu) extern fn gpu_draw() -> i32; \
     @capability(gpu) fn draw() -> i32 { return 42; } \
     @capability(gpu) fn main() -> i32 { return draw(); }"
    42;
  expect_sla_error "reject shader int literal overflow"
    "@sublanguage shader; \
     shader Bad { var n: i32; \
       init { n = 99999999999999999999999999; } }"
    "Overflow";
  expect_run_stdout "comptime const chain folds"
    "const BASE: int = 42; \
     const NEG: int = 0 - BASE; \
     const COMBINED: int = NEG + (0 - 1); \
     const MINV: i64 = -9223372036854775807 - 1; \
     fn main() -> i32 { println(\"{} {}\", COMBINED, MINV + 1); \
       return 0; }"
    0 "-43 -9223372036854775807\n";
  expect_sla_error "reject comptime const add overflow"
    "const BIG: i64 = 9223372036854775807 + 1; \
     fn main() -> i32 { return 0; }"
    "Overflow";
  expect_sla_error "reject comptime const mul overflow"
    "const BIG: int = 3037000500 * 3037000500; \
     fn main() -> i32 { return 0; }"
    "Overflow";
  expect_sla_error "reject comptime const MIN / -1"
    "const MINV: i64 = -9223372036854775807 - 1; \
     const BAD: i64 = MINV / (0 - 1); \
     fn main() -> i32 { return 0; }"
    "Overflow";
  expect_sla_error "reject comptime const MIN % -1"
    "const MINV: i64 = -9223372036854775807 - 1; \
     const BAD: i64 = MINV % (0 - 1); \
     fn main() -> i32 { return 0; }"
    "Overflow";
  expect_sla_error "reject comptime const neg MIN"
    "const MINV: i64 = -9223372036854775807 - 1; \
     const BAD: i64 = -MINV; \
     fn main() -> i32 { return 0; }"
    "Overflow";
  expect_run_stdout "comptime narrow const still wraps to width"
    "const WRAP: i32 = 2147483647 + 1; \
     fn main() -> i32 { println(\"{}\", WRAP); return 0; }"
    0 "-2147483648\n"

(* Face3 ownership audit (original Zig SLA semantics):
   Arc<dyn Trait> construction with an Arc outer handle, and
   Box<Rc/Arc/Weak<T>> handle payloads whose count bumps on
   clone / by-value parameter transfer and decrements exactly
   once per box drop (original test_unit_box_drop_payload
   direct-handle shape, test_unit_rc_dyn_trait). *)
let test_face3_ownership () =
  expect_run "face3 arc dyn trait dispatch and clone"
    "trait T { fn get(&self) -> i64; } \
     struct A { v: Vec<i64>, } \
     impl T for A { fn get(&self) -> i64 { return self.v.len(); } } \
     fn mkv() -> Vec<i64> { let v: Vec<i64> = Vec::new(); \
       v.push(1); v.push(2); return v; } \
     fn main() -> i32 { \
       let o: Arc<dyn T> = Arc::new(A { v: mkv() }); \
       let p = o.clone(); \
       if o.strong_count() != 2 { return 1; }; \
       if p.get() != 2 { return 2; }; \
       let b: &dyn T = &*o; \
       if b.get() != 2 { return 3; }; \
       return 42; }"
    42;
  expect_run "face3 box rc payload drop decrements"
    "fn make_box(a: Rc<i32>) -> i32 { \
       let bx = Box::new(a); \
       return (*bx).strong_count() as i32; } \
     fn main() -> i32 { \
       let probe = Rc::new(5); \
       if make_box(probe.clone()) != 2 { return 1; }; \
       if probe.strong_count() != 1 { return 2; }; \
       return 42; }"
    42;
  expect_run "face3 box rc clone and param transfer counts"
    "fn take(b: Box<Rc<i32>>) -> i32 { \
       return (*b).strong_count() as i32; } \
     fn main() -> i32 { \
       let probe = Rc::new(5); \
       let bx = Box::new(probe.clone()); \
       if probe.strong_count() != 2 { return 1; }; \
       let by = bx.clone(); \
       if probe.strong_count() != 3 { return 2; }; \
       if take(bx) != 4 { return 3; }; \
       if probe.strong_count() != 3 { return 4; }; \
       return 42; }"
    42;
  expect_run "face3 box weak payload clone counts"
    "fn main() -> i32 { \
       let probe = Rc::new(5); \
       let bx = Box::new(probe.downgrade()); \
       if probe.weak_count() != 1 { return 1; }; \
       let by = bx.clone(); \
       if probe.weak_count() != 2 { return 2; }; \
       return 42; }"
    42;
  expect_sla_error "face3 box rc payload use after move rejected"
    "fn main() -> i32 { \
       let probe = Rc::new(5); \
       let bx = Box::new(probe); \
       return probe.strong_count() as i32; }"
    "moved"


(* Face5 zig-copy: macro/attribute/contract surface.
   @check_hook (referee J-5) and @derive referee spellings. *)
let test_face5_macro_attr () =
  expect_tests_pass "face5 check_hook audit passes when params used"
    "@check_hook macro_param_audit; \
     macro add_into(out: i64, x: i64, y: i64) { out = x + y; } \
     @test \"check hook passes\"() { \
       let r: i64 = 0; add_into(r, 20, 22); \
       if r != 42 { panic(61101); }; }"
    1;
  expect_sla_error "face5 check_hook unknown hook rejected"
    "@check_hook no_such_hook; fn f() -> i64 { return 0; }"
    "UnknownCheckHook";
  expect_sla_error "face5 check_hook unused macro param rejected"
    "@check_hook macro_param_audit; \
     macro add_into(out: i64, x: i64, y: i64) { out = x + x; } \
     fn f() -> i64 { let r: i64 = 0; add_into(r, 1, 2); return r; }"
    "MacroParamUnused";
  expect_sla_error "face5 check_hook shadowed param still unused"
    "@check_hook macro_param_audit; \
     macro add_into(out: i64, x: i64) { \
       let x: i64 = 5; out = x + x; } \
     fn f() -> i64 { let r: i64 = 0; add_into(r, 1); return r; }"
    "MacroParamUnused";
  expect_run "face5 unused macro param without hook is opt-in clean"
    "macro add_into(out: i64, x: i64, y: i64) { out = x + x; } \
     fn main() -> i32 { let r: i64 = 0; add_into(r, 3, 9); \
       if r != 6 { return 1; }; return 7; }"
    7;
  expect_run "face5 check_hook for binder shadows, param used after"
    "@check_hook macro_param_audit; \
     macro m(out: i64, x: i64) { \
       let acc: i64 = 0; \
       for x in 0..3 { acc = acc + x; }; \
       out = acc + x; } \
     fn main() -> i32 { let r: i64 = 0; m(r, 39); \
       if r != 42 { return 1; }; return 7; }"
    7;
  expect_run "face5 derive lowercase eq hash debug copy mixed"
    "@derive(copy, eq, hash, debug) \
     struct E { id: i32, gen: i32 } \
     fn main() -> i32 { \
       let a = E { id: 7, gen: 3 }; \
       let b = E { id: 7, gen: 3 }; \
       let c = E { id: 7, gen: 4 }; \
       if !a.eq(b) { return 1; }; \
       if a.eq(c) { return 2; }; \
       if a.hash() != b.hash() { return 3; }; \
       if a.hash() == c.hash() { return 4; }; \
       if len(a.debug()) == 0 { return 5; }; return 7; }"
    7;
  expect_run "face5 derive unknown names are neutral annotations"
    "@derive(Alpha) struct One { value: i32 } \
     @derive(Beta, Gamma) struct Two { left: i32, right: i32 } \
     fn main() -> i32 { \
       let one = One { value: 3 }; \
       let two = Two { left: 5, right: 9 }; \
       if one.value + two.left + two.right != 17 { return 1; }; \
       return 7; }"
    7;
  expect_run "z1 face5 derive ord native not annotated"
    "@derive(ord) struct C { n: i32 } \
     fn main() -> i32 { let a = C { n: 3 }; let b = C { n: 3 }; \
     if a <= b && a >= b && !(a < b) { return 42; } return 1; }"
    42;
  expect_sla_error "face5 derive duplicate after canonicalisation"
    "@derive(eq, EQ) struct C { n: i32 } \
     fn main() -> i32 { return 0; }"
    "duplicate @derive(EQ)"


(* Face6 (Zig stdlib copy): Vec::with_capacity / reserve,
   HashSet.union, HashMap.keys/values + BTreeMap.keys as
   values, String.as_bytes/bytes/as_ptr, slice as_ptr,
   get(k).is_some/is_none, del alias.  Shapes mirror the
   referee p1 corpus (test_unit_p1_hashset_union,
   test_unit_p1_hashmap_keys_values,
   test_unit_p1_btreemap_keys, DEF-2 as_bytes). *)
let test_face6_stdlib () =
  expect_run "face6 vec with_capacity annotated"
    "fn main() -> i32 { let v: Vec<i32> = Vec::with_capacity(4); \
     v.push(10); v.push(20); v.push(30); \
     return v.len() * 100 + v[0] + v[2]; }"
    340;
  expect_run "face6 vec with_capacity inferred then grow past cap"
    "fn main() -> i32 { let v = Vec::with_capacity(2); \
     let i = 0; while i < 10 { v.push(i); i = i + 1; } \
     return v.len() * 100 + v[9]; }"
    1009;
  expect_run "face6 vec with_capacity zero"
    "fn main() -> i32 { let v: Vec<i32> = Vec::with_capacity(0); \
     v.push(7); return v[0]; }"
    7;
  expect_run "face6 vec reserve keeps elements"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     v.push(1); v.push(2); v.reserve(100); v.push(3); \
     v.reserve(0); return v.len() * 100 + v[0] * 10 + v[2]; }"
    313;
  expect_run "face6 vec reserve bare form"
    "fn main() -> i32 { let v: Vec<i32> = Vec::new(); \
     reserve(v, 50); v.push(5); return v[0]; }"
    5;
  expect_run "face6 vec reserve string elements"
    "fn main() -> i32 { let v: Vec<string> = Vec::new(); \
     v.push(\"ab\"); v.reserve(10); v.push(\"cde\"); \
     return len(v[0]) * 10 + len(v[1]); }"
    23;
  expect_run "face6 hashset union"
    "fn main() -> i32 { let s = HashSet::new(); \
     s.insert(5); s.insert(9); let b = HashSet::new(); \
     b.insert(7); b.insert(9); let u = s.union(b); \
     let n = 0; if u.contains(5) { n = n + 1; } \
     if u.contains(7) { n = n + 1; } \
     if u.contains(9) { n = n + 1; } \
     if u.contains(1) { n = n + 10; } \
     return len(u) * 10 + n + len(s); }"
    35;
  expect_run "face6 hashset union string keys operands intact"
    "fn main() -> i32 { let s = HashSet::new(); \
     s.insert(\"a\"); let b = HashSet::new(); \
     b.insert(\"b\"); b.insert(\"a\"); let u = s.union(b); \
     let n = 0; if u.contains(\"a\") { n = n + 1; } \
     if u.contains(\"b\") { n = n + 1; } \
     return len(u) * 10 + n + len(s) + len(b); }"
    25;
  expect_run "face6 hashmap keys values"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.insert(\"b\", 2); \
     let ks = m.keys(); let vs = m.values(); \
     return ks.len() * 100 + vs.len() * 10 + vs.iter().sum(); }"
    223;
  expect_run "face6 hashmap keys content outlives clear"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"alpha\", 1); m.insert(\"beta\", 2); \
     let ks = m.keys(); m.clear(); \
     return len(ks[0]) + len(ks[1]); }"
    9;
  expect_run "face6 hashmap keys values empty"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); m.clear(); \
     let ks = m.keys(); let vs = m.values(); \
     return ks.len() * 10 + vs.len(); }"
    0;
  expect_run "face6 hashmap int keys values bare forms"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(3, 30); m.insert(1, 10); \
     let ks = keys(m); let vs = values(m); \
     return ks.iter().sum() * 100 + vs.iter().sum(); }"
    440;
  expect_run "face6 btreemap keys sorted"
    "fn main() -> i32 { let m = BTreeMap::new(); \
     m.insert(\"b\", 2); m.insert(\"a\", 1); m.insert(\"c\", 3); \
     let ks = m.keys(); \
     return ks.len() * 1000 + len(ks[0]) * 100 \
       + m.get(ks[0]).copied().unwrap_or_default() * 10 \
       + m.get(ks[2]).copied().unwrap_or_default(); }"
    3113;
  expect_sla_error "face6 btreemap values rejected"
    "fn main() -> i32 { let m = BTreeMap::new(); \
     m.insert(\"a\", 1); let vs = m.values(); return vs.len(); }"
    "BTreeMap has no values";
  expect_sla_error "face6 btreeset union rejected"
    "fn main() -> i32 { let s = BTreeSet::new(); \
     s.insert(\"a\"); let u = s.union(s); return len(u); }"
    "BTreeSet has no union";
  expect_run "face6 string as_bytes"
    "fn main() -> i32 { let s = \"hello\"; let bs = s.as_bytes(); \
     return bs.len() * 100 + bs[0] as i32 + bs[4] as i32; }"
    715;
  expect_run "face6 string bytes alias computed"
    "fn main() -> i32 { let s = format(\"a{}\", 42); \
     let bs = s.bytes(); return bs.len() * 10 + bs[1] as i32; }"
    82;
  expect_run "face6 get is_some is_none"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 1); let n = 0; \
     if m.get(\"a\").is_some() { n = n + 1; } \
     if m.get(\"z\").is_none() { n = n + 10; } \
     if m.get(\"z\").is_some() { n = n + 100; } \
     return n; }"
    11;
  expect_run "face6 del alias"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(\"a\", 7); \
     let old = m.del(\"a\").unwrap_or_default(); \
     return old * 10 + len(m); }"
    70;
  expect_run "face6 for keys still iterates"
    "fn main() -> i32 { let m = HashMap::new(); \
     m.insert(1, 10); m.insert(2, 20); let total = 0; \
     for k in m.keys() { total = total + k; } \
     for k in keys(m) { total = total + k; } \
     return total; }"
    6

(* Face1 parser A batch (zig-copy audit 2026-12-26): pure
   parser equivalent-accept items -- parenthesized type,
   bare slice type, [inline fn], generic bound discard,
   [.union] member name, @import token path.  Each accept
   lowers through the same node as the existing spelling;
   the neighbouring loud rejections stay loud. *)
let test_face1_parser () =
  expect_run "face1 parenthesized type"
    "struct P { v: (u64) } \
     fn bump(x: (i32)) -> ((i32)) { let y: (i32) = x + 1; \
       return y; } \
     fn main() -> i32 { let p = P { v: 40 }; \
       return bump(p.v as i32) + 1; }"
    42;
  (* Tuple types were a loud rejection in the face1 batch;
     face4 (go/Chan/select) models [(A, B)] as a generated
     pair struct, so the same shape is now accepted. *)
  expect_run "face1 tuple type accepted by face4"
    "fn f(x: (i32, i32)) -> i32 { return 0; } \
     fn main() -> i32 { return 0; }"
    0;
  expect_run "face1 bare slice type"
    "struct Str { ptr: u64, len: u64 } \
     fn f(b: [u8]) -> i32 { let v: Str = b; \
       return v.len as i32; } \
     fn main() -> i32 { let m: String = format(\"abcd\"); \
       if f(m) != 4 { return 1; }; \
       if f(m[1..3]) != 2 { return 2; }; return 40; }"
    40;
  check "face1 nested bare slice parses"
    (try
       ignore
         (Sla_parser.parse_source
            "fn f(b: [[u8]]) -> i32 { return 0; } \
             fn main() -> i32 { return 0; }");
       true
     with Sla_error.Error _ -> false);
  expect_sla_error "face1 reject nested array type"
    "fn f(b: [[u8; 2]; 2]) -> i32 { return 0; } \
     fn main() -> i32 { return 0; }"
    "nested array types";
  expect_run "face1 inline fn top pub mod"
    "inline fn twice(x: i32) -> i32 { return x + x; } \
     pub inline fn plus1(x: i32) -> i32 { return x + 1; } \
     mod ext { pub inline fn triple(v: i32) -> i32 \
       { return v * 3; } } \
     using ext; \
     fn main() -> i32 { let base: i32 = 6; \
       return plus1(twice(base)) + base.triple() + 11; }"
    42;
  expect_sla_error "face1 reject inline struct"
    "inline struct S { v: i32 } fn main() -> i32 { return 0; }"
    "InlineStructNotAllowed";
  expect_sla_error "face1 reject inline impl"
    "struct S { v: i32 } \
     inline impl S { fn get(self) -> i32 { return self.v; } } \
     fn main() -> i32 { return 0; }"
    "InlineImplNotAllowed";
  expect_sla_error "face1 reject inline macro"
    "inline macro m() { 1 } fn main() -> i32 { return 0; }"
    "InlineMacroNotAllowed";
  expect_run "face1 generic bound discarded"
    "struct Wrap<T: Clone> { v: T } \
     fn ident<T: Clone, U: Debug>(x: T, y: U) -> T \
       { return x; } \
     fn main() -> i32 { let w = Wrap<i32> { v: 40 }; \
       return ident(w.v, 1) + 2; }"
    42;
  expect_sla_error "face1 reject bound without name"
    "fn f<T:>(x: T) -> T { return x; } \
     fn main() -> i32 { return 0; }"
    "a bound name";
  (* Face2 bound locks beyond face1 A3: enum declarations take
     the same discarded bound, the bound name is never
     validated (undeclared names pass, as in the original Zig
     parser.zig:1164), and multi-bounds stay rejected. *)
  expect_run_stdout "generic bound enum accepted"
    "enum E<T: Clone> { A(T), B } \
     fn main() -> i32 { let e = E<int>::A(3); \
     let r = match e { E::A(v) => { v }, E::B => { 0 }, }; \
     println(\"{}\", r); return 0; }"
    0 "3\n";
  expect_run_stdout "generic bound undeclared name unvalidated"
    "fn id<T: NoSuchTraitXYZ>(x: T) -> T { return x; } \
     fn main() -> i32 { println(\"{}\", id(7)); return 0; }"
    0 "7\n";
  expect_sla_error "reject generic multi-bound"
    "fn id<T: Clone + Debug>(x: T) -> T { return x; } \
     fn main() -> i32 { return 0; }"
    "'>' after type parameters";
  check "face1 dot union member parses"
    (try
       ignore
         (Sla_parser.parse_source
            "fn main() -> i32 { let s = HashSet::new(); \
             let t = s.union(s); let u = s.union; return 0; }");
       true
     with Sla_error.Error _ -> false);
  expect_run "face1 import token path"
    "@import sa_std/vec.sa;\n@import sa_std/core/slice.sa;\n\
     fn main() -> i32 { return 42; }"
    42;
  expect_sla_error "face1 reject import glob path loudly"
    "@import sa_std/*.sla;\nfn main() -> i32 { return 0; }"
    "sa_std/*.sla"
(* face4 go/Chan/select: original Zig goroutine syntax
   (test_unit_go_chan / go_spawn / go_select /
   go_async_interop / go_monitor shapes).  The interpreter
   thread model is synchronous, so these cases use shapes
   that complete inline; true rendezvous ping-pong is
   proven by the native probe in the face4 evidence. *)
let test_face4_go_chan () =
  expect_run "face4 chan buffered fifo len cap close drain"
    "fn main() -> i32 { \
       let ch: Chan<u64> = Chan::new(3); \
       if ch.cap() != 3 { return 1; }; \
       ch.send(1); ch.send(2); ch.send(3); \
       if ch.len() != 3 { return 2; }; \
       let (a, closeda) = ch.recv(); \
       if closeda { return 3; }; if a != 1 { return 4; }; \
       ch.close(); \
       let (b, closedb) = ch.recv(); \
       if closedb { return 5; }; if b != 2 { return 6; }; \
       let (c, closedc) = ch.recv(); \
       if closedc { return 7; }; if c != 3 { return 8; }; \
       let (d, closedd) = ch.recv(); \
       if !closedd { return 9; }; if d != 0 { return 10; }; \
       ch.destroy(); return 42; }"
    42;
  expect_run "face4 chan struct tuple string chan payloads"
    "struct PairMsg { a: u64, b: u64 } \
     fn main() -> i32 { \
       let ch: Chan<PairMsg> = Chan::new(1); \
       ch.send(PairMsg { a: 30, b: 12 }); \
       let (m, closed) = ch.recv(); \
       if closed { return 1; }; \
       if m.a != 30 { return 2; }; if m.b != 12 { return 3; }; \
       ch.destroy(); \
       let tc: Chan<(u64, bool)> = Chan::new(1); \
       tc.send((7, true)); \
       let (t, closedt) = tc.recv(); \
       if closedt { return 4; }; \
       if t.0 != 7 { return 5; }; if !t.1 { return 6; }; \
       tc.destroy(); \
       let sc: Chan<String> = Chan::new(1); \
       let s: String = format(\"hello\"); \
       sc.send(s); \
       let (got, closeds) = sc.recv(); \
       if closeds { return 7; }; if len(got) != 5 { return 8; }; \
       sc.destroy(); \
       let inner: Chan<u64> = Chan::new(1); \
       inner.send(99); \
       let outer: Chan<Chan<u64>> = Chan::new(1); \
       outer.send(inner); \
       let (got_ch, closedo) = outer.recv(); \
       if closedo { return 9; }; \
       let (v, closedv) = got_ch.recv(); \
       if closedv { return 10; }; if v != 99 { return 11; }; \
       got_ch.destroy(); outer.destroy(); return 42; }"
    42;
  expect_run "face4 go spawn join and supervised clean"
    "fn worker(ch: Chan<u64>, v: u64) { ch.send(v + 1); } \
     fn main() -> i32 { \
       let ch: Chan<u64> = Chan::new(3); \
       let h = go worker(ch, 10); \
       let st = sa_task_join(h); \
       if st != 0 { return 1; }; \
       go worker(ch, 20); \
       let h2 = go supervised worker(ch, 30); \
       if sa_task_join(h2) != 0 { return 2; }; \
       let (a, ca) = ch.recv(); if ca { return 3; }; \
       if a != 11 { return 4; }; \
       let (b, cb) = ch.recv(); if cb { return 5; }; \
       if b != 21 { return 6; }; \
       let (c, cc) = ch.recv(); if cc { return 7; }; \
       if c != 31 { return 8; }; \
       ch.destroy(); return 42; }"
    42;
  expect_run "face4 select ready default timeout send closed"
    "fn main() -> i32 { \
       let a: Chan<u64> = Chan::new(1); \
       let b: Chan<u64> = Chan::new(1); \
       a.send(7); \
       let hit: u64 = 0; \
       select { \
         case let v = a.recv() { if v != 7 { return 1; }; hit = 1; } \
         case let v = b.recv() { hit = 2; } \
         default { hit = 3; } \
       } \
       if hit != 1 { return 2; }; \
       select { \
         case let v = a.recv() { hit = 4; } \
         default { hit = 5; } \
       } \
       if hit != 5 { return 3; }; \
       select { \
         case let v = a.recv() { hit = 6; } \
         timeout(1000000) { hit = 7; } \
       } \
       if hit != 7 { return 4; }; \
       select { \
         case let v = b.recv() { hit = 8; } \
         case a.send(55) { hit = 9; } \
       } \
       if hit != 9 { return 5; }; \
       let (v, closed) = a.recv(); \
       if closed { return 6; }; if v != 55 { return 7; }; \
       a.close(); \
       select { \
         case let (v2, closed2) = a.recv() { \
           if !closed2 { return 8; }; hit = 10; } \
         default { hit = 11; } \
       } \
       if hit != 10 { return 9; }; \
       a.destroy(); b.destroy(); return 42; }"
    42;
  expect_run "face4 select tail and done chan"
    "fn poll_once(ch: Chan<u64>) -> bool { \
       select { \
         case let (v, closed) = ch.recv() { return true; } \
         default { return false; } \
       } \
     } \
     fn main() -> i32 { \
       let ch: Chan<u64> = Chan::new(1); \
       if poll_once(ch) { return 1; }; \
       ch.send(5); \
       if poll_once(ch) != true { return 2; }; \
       ch.destroy(); \
       let done: Chan<u64> = done_new(); \
       if is_done(done) { return 3; }; \
       done_signal(done); \
       if is_done(done) != true { return 4; }; \
       done.destroy(); return 42; }"
    42;
  expect_run "face4 monitor normal exit"
    "fn mon_worker(ch: Chan<u64>) { ch.send(7); } \
     fn main() -> i32 { \
       let ch: Chan<u64> = Chan::new(1); \
       let h = go mon_worker(ch); \
       let m = monitor(h); \
       if sa_task_join(h) != 0 { return 1; }; \
       let (msg, closed) = m.recv(); \
       if closed { return 2; }; \
       if msg.0 != h { return 3; }; \
       if msg.1 != 0 { return 4; }; \
       m.destroy(); ch.destroy(); return 42; }"
    42;
  expect_run "face4 async interop block_on and select default"
    "async fn go_base() -> i32 { return 40; } \
     async fn go_compute() -> i32 { \
       let b = go_base().await; return b + 2; } \
     async fn go_probe(ch: Chan<u64>) -> i32 { \
       select { \
         case let (v, closed) = ch.recv() { return 1; } \
         default { return 0; } \
       } \
     } \
     fn go_drive(ch: Chan<i32>) { \
       let v = sched_block_on_timeout(go_compute(), 10000); \
       ch.send(v); } \
     fn main() -> i32 { \
       let ch: Chan<i32> = Chan::new(1); \
       let h = go go_drive(ch); \
       if sa_task_join(h) != 0 { return 1; }; \
       let (v, closed) = ch.recv(); \
       if closed { return 2; }; if v != 42 { return 3; }; \
       ch.destroy(); \
       let pc: Chan<u64> = Chan::new(1); \
       let first = sched_block_on_timeout(go_probe(pc), 10000); \
       if first != 0 { return 4; }; \
       pc.send(9); \
       let second = sched_block_on_timeout(go_probe(pc), 10000); \
       if second != 1 { return 5; }; \
       pc.destroy(); return 42; }"
    42;
  expect_panic "face4 send on closed traps 1"
    "fn main() -> i32 { \
       let ch: Chan<u64> = Chan::new(1); ch.close(); \
       ch.send(1); return 0; }"
    1;
  expect_panic "face4 close of closed traps 4"
    "fn main() -> i32 { \
       let ch: Chan<u64> = Chan::new(0); ch.close(); \
       ch.close(); return 0; }"
    4;
  expect_sla_error "face4 go async fn rejected R1"
    "async fn job() -> i32 { return 1; } \
     fn main() -> i32 { let h = go job(); return 0; }"
    "original R1";
  expect_sla_error "face4 blocking recv in async rejected R2"
    "async fn probe(ch: Chan<u64>) -> i32 { \
       let (v, closed) = ch.recv(); return 1; } \
     fn main() -> i32 { return 0; }"
    "original R2";
  expect_sla_error "face4 blocking select in async rejected R2"
    "async fn probe(ch: Chan<u64>) -> i32 { \
       select { case let v = ch.recv() { return 1; } } \
       return 0; } \
     fn main() -> i32 { return 0; }"
    "original R2";
  expect_sla_error "face4 go borrowed param rejected"
    "fn worker(v: &i32) { } \
     fn main() -> i32 { let x = 100; let h = go worker(&x); return 0; }"
    "GoNonWordParam";
  expect_sla_error "face4 chan new unannotated rejected"
    "fn main() -> i32 { let ch = Chan::new(1); return 0; }"
    "cannot infer the Chan element type";
  expect_sla_error "face4 trap info out shape loud"
    "fn worker() { } \
     fn main() -> i32 { \
       let h = go supervised worker(); \
       let code: i32 = 0; \
       let rc = sa_task_trap_info(h, code, &code, &code); \
       return rc; }"
    "out arguments must be &place"




let test_z2_zig_full () =
  (* Z2 operator precedence: plain SLA follows the original
     Zig table ([|] with [||] at 1, [^] with [&&] at 2,
     [&] 3, [==] 4, relational 5, shift 6, additive 7,
     multiplicative 8), so [6 & 3 == 2] reads
     [6 & (3 == 2)] and is a type error, while the
     parenthesized form and [@rattle_compat;] (Rust
     precedence) keep the Rust grouping. *)
  expect_sla_error "z2 precedence bitand looser than eq"
    "fn main() -> i32 { let x = 6 & 3 == 2; return 0; }"
    "arithmetic operands must be integers";
  expect_sla_error "z2 precedence bitor looser than eq"
    "fn main() -> i32 { let x = 1 == 2 | 3; return 0; }"
    "arithmetic operands must be integers";
  expect_run "z2 precedence parenthesized exit42"
    "fn main() -> i32 { \
       if (6 & 3) == 2 { return 42; } return 1; }"
    42;
  expect_run "z2 precedence shift add mul exit42"
    "fn main() -> i32 { return (1 << 5) + 2 * 3 + 4; }"
    42;
  expect_run "z2 precedence rattle keeps rust exit42"
    "@rattle_compat; fn main() -> i32 { \
       if 6 & 3 == 2 { return 42; } return 1; }"
    42;
  (* Z2 supervised trap: held trap, join 100 twice,
     monitor trap code, trap_info code/message/consume,
     panic code/message, clean task nonzero. *)
  expect_run "z2 supervised trap held readback exit42"
    "@import \"sa_std/task.sai\" \
     fn trap_worker(arg: u64) { \
       let ch: Chan<u64> = Chan::new(0); \
       ch.close(); ch.close(); } \
     fn panic_worker(arg: u64) { panic(77); } \
     fn msg_worker(arg: u64) { panic!(\"boom\"); } \
     fn clean_worker(arg: u64) { } \
     fn main() -> i32 { \
       let h = go supervised trap_worker(0); \
       let m = monitor(h); \
       if sa_task_join(h) != 100 { return 1; }; \
       if sa_task_join(h) != 100 { return 2; }; \
       let (msg, closed) = m.recv(); \
       if closed { return 3; }; \
       if msg.0 != h { return 4; }; \
       if msg.1 != 4 { return 5; }; \
       m.destroy(); \
       let code: i32 = 0; \
       let msg_ptr: ptr = PTR_NULL(); \
       let msg_len: u64 = 0; \
       if sa_task_trap_info(h, &code, &msg_ptr, &msg_len) != 0 \
         { return 6; }; \
       if code != 4 { return 7; }; \
       if msg_len != 23 { return 8; }; \
       if msg_ptr == PTR_NULL() { return 9; }; \
       let code2: i32 = 0; \
       let p2: ptr = PTR_NULL(); \
       let l2: u64 = 0; \
       if sa_task_trap_info(h, &code2, &p2, &l2) == 0 \
         { return 10; }; \
       let h2 = go supervised panic_worker(0); \
       if sa_task_join(h2) != 100 { return 11; }; \
       let c3: i32 = 0; let p3: ptr = PTR_NULL(); \
       let l3: u64 = 0; \
       if sa_task_trap_info(h2, &c3, &p3, &l3) != 0 \
         { return 12; }; \
       if c3 != 77 { return 13; }; \
       if l3 != 5 { return 14; }; \
       let h3 = go supervised msg_worker(0); \
       if sa_task_join(h3) != 100 { return 15; }; \
       let c4: i32 = 0; let p4: ptr = PTR_NULL(); \
       let l4: u64 = 0; \
       if sa_task_trap_info(h3, &c4, &p4, &l4) != 0 \
         { return 16; }; \
       if c4 != 101 { return 17; }; \
       if l4 != 4 { return 18; }; \
       let h4 = go supervised clean_worker(0); \
       if sa_task_join(h4) != 0 { return 19; }; \
       let c5: i32 = 0; let p5: ptr = PTR_NULL(); \
       let l5: u64 = 0; \
       if sa_task_trap_info(h4, &c5, &p5, &l5) == 0 \
         { return 20; }; \
       return 42; }"
    42;
  expect_panic "z2 plain go panic still panics"
    "fn panic_worker(arg: u64) { panic(77); } \
     fn main() -> i32 { \
       let h = go panic_worker(0); \
       return sa_task_join(h); }"
    77;
  (* Z2 imported macros over a real temp tree: [@import]
     diamond (registered once), double-move of an owned
     argument through an imported macro stays loud, and
     the Rattle routes ([#[macro_export]] + [use
     crate::mac], sibling [use]/glob/alias,
     [#[macro_use] mod], qualified [crate::m::mac!],
     inline-mod macro via [use]). *)
  let root =
    let f = Filename.temp_file "z2_macro" "" in
    Sys.remove f;
    Unix.mkdir f 0o755;
    f
  in
  let write path text =
    let oc = open_out_bin path in
    output_string oc text;
    close_out oc
  in
  write (Filename.concat root "mac.sla")
    "macro_rules! plus2 { ($e:expr) => {{ $e + 2 }}; }\n\
     macro_rules! dup_push { ($v:expr, $e:expr) => \
       {{ $v.push($e); $v.push($e); }}; }\n";
  write (Filename.concat root "mid.sla")
    "@import \"mac.sla\"\n\
     fn mid() -> i32 { return plus2!(38); }\n";
  write (Filename.concat root "main.sla")
    "@import \"mac.sla\"\n@import \"mid.sla\"\n\
     fn main() -> i32 {\n\
     if plus2!(40) != 42 { return 1; }\n\
     if mid() != 40 { return 2; }\n\
     return 42; }\n";
  let run_file name =
    let path = Filename.concat root name in
    let ic = open_in_bin path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    fst (Sla_frontend.run_main ~filename:path text)
  in
  check "z2 imported macro diamond exit42"
    (run_file "main.sla" = 42);
  expect_sla_error "z2 imported macro double move loud"
    (Printf.sprintf
       "@import \"%s/mac.sla\" \
        fn main() -> i32 { \
          let v: Vec<String> = Vec::new(); \
          let s = format(\"hello\"); \
          dup_push!(v, s); return 42; }"
       root)
    "use of moved String 's'";
  write (Filename.concat root "main.rt")
    "#[macro_use]\nmod mac;\nmod user;\nmod user2;\n\
     fn main() -> i32 {\n\
     if plus2!(40) != 42 { return 1; }\n\
     if user::run() != 42 { return 2; }\n\
     if user2::run() != 42 { return 3; }\n\
     crate::mac::plus2!(40) }\n";
  write (Filename.concat root "mac.rt")
    "#[macro_export]\n\
     macro_rules! plus2 { ($e:expr) => {{ $e + 2 }}; }\n\
     macro_rules! twice { ($e:expr) => {{ $e + $e }}; }\n\
     pub fn base() -> i32 { 40 }\n";
  write (Filename.concat root "user.rt")
    "use crate::mac::plus2 as add2;\nuse crate::mac::*;\n\
     use crate::plus2;\n\
     pub fn run() -> i32 {\n\
     if add2!(20) != 22 { return 1; }\n\
     if twice!(10) != 20 { return 2; }\n\
     plus2!(40) }\n";
  write (Filename.concat root "user2.rt")
    "mod inner {\n\
     macro_rules! plus1 { ($e:expr) => {{ $e + 1 }}; }\n\
     pub fn v() -> i32 { 41 } }\n\
     use inner::plus1;\n\
     pub fn run() -> i32 { plus1!(inner::v()) }\n";
  check "z2 rattle imported macro routes exit42"
    (run_file "main.rt" = 42)


let test_slabob_rattle () =
  (* r5a GHA fix: a call to an ordinary function (whose body
     contains [return]) must not drop following statements;
     only a never-returning callee diverges, and its call
     site still needs an SA terminator. *)
  expect_run "slabob call then continue exit42"
    "fn sink(n: i32) -> void { if n == 0 { panic(1); }; \
       return; } \
     fn main() -> i32 { sink(3); return 42; }"
    42;
  expect_panic "slabob never call stmt panics"
    "fn overflow() -> ! { panic!(7); } \
     fn main() -> i32 { overflow(); return 11; }"
    7;
  expect_panic "slabob never call tail panics"
    "fn overflow() -> ! { panic!(7); } \
     fn f() -> i32 { overflow() } \
     fn main() -> i32 { return f(); }"
    7;
  expect_run "slabob let mut mutable exit42"
    "fn main() -> i32 { let mut a = 41; a = a + 1; return a; }"
    42;
  expect_run "slabob const local readable exit42"
    "fn main() -> i32 { const b = 42; return b; }"
    42;
  expect_sla_error "slabob const local assign rejected"
    "fn main() -> i32 { const b = 1; b = 2; return b; }"
    "cannot assign to immutable binding 'b'";
  expect_run "slabob rattle_compat let mut exit42"
    "@rattle_compat; fn main() -> i32 { let mut a = 41; a = a + 1; let b = a; return b; }"
    42;
  expect_sla_error "slabob rattle_compat let assign rejected"
    "@rattle_compat; fn main() -> i32 { let b = 1; b = 2; return b; }"
    "cannot assign to immutable binding 'b'";
  expect_run "slabob attributes inline derive-drop exit42"
    "#[inline(never)] fn f(x: i32) -> i32 { return x + 1; } #[derive(Drop, Clone)] struct P { v: i32 } #[unconfined] #[total] #[cold] fn main() -> i32 { return f(41); }"
    42;
  expect_sla_error "slabob unknown attribute rejected"
    "#[frobnicate] fn main() -> i32 { return 42; }"
    "unknown attribute #[frobnicate]";
  (* slabob P0-A: panic! + macro_rules! minimal compatibility.
     Differential smoke vs the Rattle oracle (unproved build,
     main -> u8): expr/ident/tt/literal/ty repetitions and the
     nested-tt checked shape all exit 42 there; panic! needs
     the std prelude there, so its oracle arm is the bob
     source shape itself (conv.rt too_big). *)
  expect_panic "slabob panic! msg never fn panic101"
    "@rattle_compat; fn too_big() -> ! { panic!(\"number out of range\") } \
     fn main() -> i32 { too_big(); return 0; }"
    101;
  expect_run "slabob panic! stmt and expr positions exit42"
    "@rattle_compat; fn f(x: i32) -> i32 { \
       if x < 0 { panic!(\"negative\"); } \
       if x == 0 { return panic!(); } return x; } \
     fn main() -> i32 { return f(42); }"
    42;
  expect_sla_error "slabob panic! format args rejected"
    "fn main() -> i32 { panic!(\"x {}\", 1); return 0; }"
    "panic! with format arguments is not in the slabob subset";
  expect_run "slabob macro_rules expr ident tt literal reps exit42"
    "@rattle_compat; \
     macro_rules! add_all { ($($piece:expr),* $(,)?) => {{ \
       let mut out = 0; $( out = out + $piece; )* out }}; } \
     macro_rules! op { ($name:ident, $op:tt) => { \
       fn $name(a: i32, b: i32) -> i32 { a $op b } }; } \
     op!(add2, +); \
     macro_rules! lit { ($v:literal) => { $v }; } \
     macro_rules! sum_idents { ($($x:ident),+) => {{ \
       let mut out = 0; $( out = out + $x; )+ out }}; } \
     fn main() -> i32 { let a = 1; let b = 1; \
       return add_all!(add2(38, 2), sum_idents!(a, b), lit!(0),); }"
    42;
  expect_run "slabob macro_rules ty rep trait impl exit42"
    "@rattle_compat; trait Val { fn val(self) -> i32; } \
     struct A { v: i32 } struct B { v: i32 } \
     macro_rules! vals { ($($T:ty),*) => {$( \
       impl Val for $T { #[inline(always)] \
         fn val(self) -> i32 { return self.v; } } )*}; } \
     vals!(A, B); \
     fn main() -> i32 { let a = A { v: 40 }; let b = B { v: 2 }; \
       return a.val() + b.val(); }"
    42;
  expect_run "slabob macro_rules nested tt checked shape exit42"
    "@rattle_compat; trait Marker { fn mark(self) -> i32; } \
     struct A { v: i32 } struct B { v: i32 } \
     macro_rules! checked { \
       ($($Ty:ty, [$($g:tt)*]);*) => {$( \
         impl Marker for $Ty { \
           fn mark(self) -> i32 { return 21; } } )*}; } \
     checked! { A, [T]; B, [T, U] } \
     fn main() -> i32 { let a = A { v: 0 }; let b = B { v: 0 }; \
       return a.mark() + b.mark(); }"
    42;
  expect_run "slabob macro_rules first expr and multi-arm exit42"
    "@rattle_compat; \
     macro_rules! put { ($out:expr, $($piece:expr),* $(,)?) => {{ \
       $( $out = $out + $piece; )* }}; } \
     macro_rules! choose { (one) => { 1 }; (two) => { 2 }; \
       ($v:expr) => { $v }; } \
     fn main() -> i32 { let mut s = 38; put!(s, 1, 1); \
       return s + choose!(two); }"
    42;
  (* slabob P0-F: w! is a builtin stub now; a truly unknown
     macro still rejects loudly. *)
  expect_sla_error "slabob unknown macro rejected"
    "fn main() -> i32 { return nosuch!(\"x\"); }"
    "unknown macro nosuch!";
  expect_sla_error "slabob macro fragment pat rejected"
    "macro_rules! m { ($p:pat) => { 1 }; } \
     fn main() -> i32 { return m!(x); }"
    "fragment $p:pat is not in the slabob subset";
  expect_sla_error "slabob macro invocation no arm rejected"
    "macro_rules! m { ($v:literal) => { $v }; } \
     fn main() -> i32 { return m!(x + 1); }"
    "does not match any arm";
  (* slabob P0-B: tuple structs, derived PartialOrd in
     rattle mode, generic traits. *)
  expect_run "slabob tuple struct pub fields assign exit42"
    "pub struct P(pub i32, pub i32); \
     fn main() -> i32 { let mut p = P(40, 1); p.1 = 2; \
     p.0 += 0; return p.0 + p.1; }"
    42;
  expect_sla_error "slabob tuple struct arity rejected"
    "struct P(i32); fn main() -> i32 { let p = P(1, 2); return p.0; }"
    "tuple struct 'P' takes 1 field value(s), got 2";
  expect_sla_error "slabob tuple struct field range rejected"
    "struct P(i32); fn main() -> i32 { let p = P(1); return p.5; }"
    "struct 'P' has no field '5'";
  expect_run "slabob rattle derive PartialOrd Real exit42"
    "@rattle_compat; \
     #[derive(Clone, Copy, Debug, PartialEq, PartialOrd)] \
     pub struct Real(pub f64); \
     fn main() -> i32 { let r = Real(1.5); let s = Real(2.5); \
     if !(r < s) { return 1; }; if r >= s { return 2; }; \
     if r == s { return 3; }; if !(s > r) { return 4; }; \
     if !(r <= r) { return 5; }; return 42; }"
    42;
  expect_run "slabob rattle derive PartialOrd lexicographic NaN exit42"
    "@rattle_compat; \
     #[derive(PartialEq, PartialOrd)] struct P(pub i32, pub i32); \
     #[derive(PartialEq, PartialOrd)] struct R(pub f64); \
     fn main() -> i32 { let a = P(1, 9); let b = P(2, 0); \
     if !(a < b) { return 1; }; \
     let nan = R(0.0 / 0.0); let one = R(1.0); \
     if nan < one { return 2; }; if nan >= one { return 3; }; \
     return 42; }"
    42;
  expect_run "z1 slabob derive PartialOrd enum variant order exit42"
    "@rattle_compat; #[derive(PartialOrd)] enum E { A, B } \
     fn main() -> i32 { let a = E::A; let b = E::B; \
     if a < b && b > a && a <= a { return 42; } return 1; }"
    42;
  expect_run "slabob generic trait concrete impl exit42"
    "pub trait Get<T> { fn get(&self, i: usize) -> T; } \
     struct Bag { xs: [i32; 3] } \
     impl Get<i32> for Bag { \
       fn get(&self, i: usize) -> i32 { return self.xs[i]; } } \
     fn main() -> i32 { let b = Bag { xs: [40, 1, 1] }; \
     return b.get(0) + b.get(1) + b.get(2); }"
    42;
  expect_run "slabob generic trait ref return borrow exit42"
    "@rattle_compat; \
     pub trait At<T> { fn at(&self, i: usize) -> &T; } \
     struct Bag { xs: [i32; 3] } \
     impl At<i32> for Bag { \
       fn at(&self, i: usize) -> &i32 { return &self.xs[i]; } } \
     fn main() -> i32 { let b = Bag { xs: [40, 1, 1] }; \
     return *b.at(0) + *b.at(1) + *b.at(2); }"
    42;
  expect_sla_error "slabob ref return local borrow rejected"
    "@rattle_compat; fn bad() -> &i64 { let x = 42; return &x; } \
     fn main() -> i32 { return 0; }"
    "does not provably borrow";
  expect_sla_error "slabob generic trait mut ref return frozen"
    "pub trait AtMut<T> { fn at_mut(&mut self, i: usize) -> &mut T; } \
     struct Bag { xs: [i32; 3] } \
     impl AtMut<i32> for Bag { \
       fn at_mut(&self, i: usize) -> &mut i32 { return &mut self.xs[i]; } } \
     fn main() -> i32 { return 0; }"
    "&mut return values are frozen";
  expect_run "slabob generic trait impl Vec span alias exit42"
    "@rattle_compat; \
     pub trait Span<T> { fn span(&self, lo: usize, hi: usize) -> &[T]; } \
     impl<T> Span<T> for Vec<T> { \
       fn span(&self, lo: usize, hi: usize) -> &[T] { \
         match self.get(lo..hi) { Some(x) => x, \
           None => panic!(\"oob\") } } } \
     fn main() -> i32 { let mut v: Vec<i64> = Vec::new(); \
     v.push(1); v.push(2); v.push(3); let s = v.span(0, 3); \
     v[0] = 40; return (s[0] + s[1]) as i32; }"
    42;
  (* slabob r7a: bob at.rt Span::span -- the None arm calls
     the module-mangled never function [at__out_of_range];
     divergence is proven from its body, not its name, and
     the returned slice is a true borrow (aliasing). *)
  expect_run "slabob span mangled never oor alias exit42"
    "@rattle_compat; \
     pub trait Span<T> { fn span(&self, lo: usize, hi: usize) -> &[T]; } \
     fn at__out_of_range() -> ! { panic!(\"index out of range\") } \
     impl<T> Span<T> for Vec<T> { \
       fn span(&self, lo: usize, hi: usize) -> &[T] { \
         match self.get(lo..hi) { Some(x) => x, \
           None => at__out_of_range() } } } \
     fn main() -> i32 { let mut v: Vec<i64> = Vec::new(); \
     v.push(1); v.push(2); let s = v.span(0, 2); \
     v[0] = 40; return (s[0] + s[1]) as i32; }"
    42;
  expect_run "slabob at mangled never chain exit42"
    "@rattle_compat; \
     pub trait At<T> { fn at(&self, i: usize) -> &T; } \
     fn at__out_of_range() -> ! { panic!(\"index out of range\") } \
     fn at__die() -> ! { at__out_of_range() } \
     impl<T> At<T> for Vec<T> { \
       fn at(&self, i: usize) -> &T { \
         match self.get(i) { Some(x) => x, \
           None => at__die() } } } \
     fn main() -> i32 { let mut v: Vec<i64> = Vec::new(); \
     v.push(40); v.push(2); \
     return (*v.at(0) + *v.at(1)) as i32; }"
    42;
  expect_sla_error "slabob fake out_of_range return rejected"
    "@rattle_compat; \
     pub trait Span<T> { fn span(&self, lo: usize, hi: usize) -> &[T]; } \
     fn out_of_range(x: &[i64]) -> &[i64] { return x; } \
     impl<T> Span<T> for Vec<T> { \
       fn span(&self, lo: usize, hi: usize) -> &[T] { \
         let local: [i64; 1] = [9]; \
         match self.get(lo..hi) { Some(x) => x, \
           None => out_of_range(&local) } } } \
     fn main() -> i32 { return 0; }"
    "does not provably borrow";
  (* slabob r9f: [span_mut] on a Vec inlines to the
     element-range place borrow (the [at_mut] precedent),
     so the bob shape runs and writes land in the receiver;
     the trait/impl declaration itself is never
     instantiated.  Argument form is bob render.rt:5175
     [apart(a.span_mut(o, o.plus(n)), b.span_mut(..), ..)]
     plus [let g = far.span_mut(0, n); apart(g, &mut [])]. *)
  expect_run "slabob span_mut bob shape place inline exit42"
    "@rattle_compat; \
     pub trait SpanMut<T> { \
       fn span_mut(&mut self, lo: usize, hi: usize) -> &mut [T]; } \
     fn at__out_of_range() -> ! { panic!(\"index out of range\") } \
     impl<T> SpanMut<T> for Vec<T> { \
       fn span_mut(&mut self, lo: usize, hi: usize) -> &mut [T] { \
         match self.get_mut(lo..hi) { Some(x) => x, \
           None => at__out_of_range() } } } \
     fn apart(to: &mut [i64], other: &mut [i64]) { \
       to[0] = to[0] + 40; \
       if other.len() > 0 { other[0] = other[0] + 2; } } \
     fn main() -> i32 { let mut v: Vec<i64> = Vec::new(); \
     v.push(1); let s = v.span_mut(0, 1); s[0] = 0; \
     let mut a: Vec<i64> = Vec::new(); a.push(0); a.push(0); \
     let mut b: Vec<i64> = Vec::new(); b.push(0); \
     apart(a.span_mut(1, 2), b.span_mut(0, 1)); \
     let g = a.span_mut(0, 2); apart(g, &mut []); \
     g[1] = g[1] + 1; \
     return (v[0] + a[0] + a[1] + b[0] - 41) as i32; }"
    42;
  expect_panic "slabob span_mut out of range panics"
    "@rattle_compat; \
     pub trait SpanMut<T> { \
       fn span_mut(&mut self, lo: usize, hi: usize) -> &mut [T]; } \
     impl<T> SpanMut<T> for Vec<T> { \
       fn span_mut(&mut self, lo: usize, hi: usize) -> &mut [T] { \
         match self.get_mut(lo..hi) { Some(x) => x, \
           None => panic!(\"oob\") } } } \
     fn main() -> i32 { let mut v: Vec<i64> = Vec::new(); \
     v.push(1); let s = v.span_mut(0, 5); s[0] = 42; \
     return v[0] as i32; }"
    101;
  expect_sla_error "slabob readonly span as mut slice rejected"
    "@rattle_compat; \
     pub trait Span<T> { \
       fn span(&self, lo: usize, hi: usize) -> &[T]; } \
     impl<T> Span<T> for Vec<T> { \
       fn span(&self, lo: usize, hi: usize) -> &[T] { \
         match self.get(lo..hi) { Some(x) => x, \
           None => panic!(\"oob\") } } } \
     fn apart(to: &mut [i64]) { to[0] = 40; } \
     fn main() -> i32 { let mut v: Vec<i64> = Vec::new(); \
     v.push(2); apart(v.span(0, 1)); return v[0] as i32; }"
    "readonly slice view cannot be used as &mut";
  expect_sla_error "slabob span_mut user struct frozen"
    "@rattle_compat; \
     pub trait SpanMut<T> { \
       fn span_mut(&mut self, lo: usize, hi: usize) -> &mut [T]; } \
     struct Bag { xs: Vec<i64> } \
     impl SpanMut<i64> for Bag { \
       fn span_mut(&mut self, lo: usize, hi: usize) -> &mut [i64] { \
         return self.xs.span_mut(lo, hi); } } \
     fn main() -> i32 { return 0; }"
    "&mut return values are frozen";
  expect_sla_error "slabob span_mut return escape frozen"
    "@rattle_compat; \
     pub trait SpanMut<T> { \
       fn span_mut(&mut self, lo: usize, hi: usize) -> &mut [T]; } \
     impl<T> SpanMut<T> for Vec<T> { \
       fn span_mut(&mut self, lo: usize, hi: usize) -> &mut [T] { \
         match self.get_mut(lo..hi) { Some(x) => x, \
           None => panic!(\"oob\") } } } \
     fn f(v: &mut Vec<i64>) -> &mut [i64] { \
       return v.span_mut(0, 1); } \
     fn main() -> i32 { return 0; }"
    "&mut return values are frozen";
  (* slabob r9h: bob render.rt:5226 [out.put(row)] where
     [row = filled(w4.plus(8), 0.0f32)] was first borrowed
     as [&mut [f32]] by [store(&mut row, ..)] and [out] is
     an unannotated [Vec::new()] returned as [Rows =
     Vec<Vec<f32>>].  Two inference faults composed: the
     [0.0f32] suffix was dropped, binding [filled<T>] to
     [f64], and the gen-ann lookahead annotated [row] from
     the slice parameter as [&[f32]]; the put then rejected
     [&[f32]] against [Vec<f64>].  The suffix now types the
     literal, a slice parameter records no binding type,
     and [Vec<f32>] elements lower at f32 width. *)
  expect_run "slabob put row after slice borrow exit42"
    "@rattle_compat; \
     pub trait Put<T> { fn put(&mut self, x: T); } \
     impl<T> Put<T> for Vec<T> { \
       fn put(&mut self, x: T) { self.push(x); } } \
     pub fn filled<T: Copy>(n: usize, v: T) -> Vec<T> { \
       let mut out = Vec::new(); \
       while out.len() < n { out.push(v); } out } \
     pub type Rows = Vec<Vec<f32>>; \
     fn store(v: &mut [f32], i: usize, x: f32) { v[i] = x; } \
     fn band() -> Rows { \
       let kernel = [0.375f32, 0.25, 0.0625]; \
       let mut out = Vec::new(); \
       let mut y = 0; \
       while y < 2 { \
         let mut row = filled(4, 0.1f32); \
         store(&mut row, 0, kernel[0]); \
         store(&mut row, 1, -1.5f32); \
         out.put(row); y += 1; } \
       out } \
     fn main() -> i32 { let r = band(); \
       if r.len() == 2 && r[1][0] == 0.375f32 \
          && r[0][1] == -1.5f32 && r[0][2] == 0.1f32 \
       { return 42; } return 1; }"
    42;
  (* slabob r9h: the suffix alone binds the generic: an
     unsuffixed literal still binds [f64]. *)
  expect_run "slabob float suffix binds generic exit42"
    "@rattle_compat; \
     pub fn filled<T: Copy>(n: usize, v: T) -> Vec<T> { \
       let mut out = Vec::new(); \
       while out.len() < n { out.push(v); } out } \
     fn main() -> i32 { \
       let a: Vec<f32> = filled(2, 0.5f32); \
       let b: Vec<f64> = filled(2, 0.5); \
       if a[1] == 0.5f32 && b[1] == 0.5 { return 42; } \
       return 1; }"
    42;
  (* slabob r9h: a genuinely wrong row type stays loud,
     never silently retyped to the expected element. *)
  expect_sla_error "slabob put f64 row into f32 rows rejected"
    "@rattle_compat; \
     pub trait Put<T> { fn put(&mut self, x: T); } \
     impl<T> Put<T> for Vec<T> { \
       fn put(&mut self, x: T) { self.push(x); } } \
     pub type Rows = Vec<Vec<f32>>; \
     fn band() -> Rows { let mut out: Rows = Vec::new(); \
       let mut row: Vec<f64> = Vec::new(); row.push(1.5); \
       out.put(row); out } \
     fn main() -> i32 { let r = band(); return 0; }"
    "has type Vec<f64>, expected Vec<f32>";
  expect_sla_error "slabob generic trait impl undeclared rejected"
    "struct Bag { xs: [i32; 3] } \
     impl At<i32> for Bag { \
       fn at(&self, i: usize) -> i32 { return self.xs[i]; } } \
     fn main() -> i32 { return 0; }"
    "needs a declared generic trait"
;
  (* slabob r7d: qualified trait paths in impl heads over a
     whole-program crate (bob lang.rt:64
     [impl crate::text::Piece for Line], trait declared in
     text.rt, method name [put_to] with an underscore).
     [crate::]/[self::]/[super::]/[super::super::] spellings
     resolve to the declared trait's mangled name
     ([text__Piece]); a qualified std trait
     ([fmt::Display]) still falls back to the modelled std
     surface; an undeclared qualified trait stays loud
     under its qualified name. *)
  let qroot =
    let f = Filename.temp_file "slabob_r7d" "" in
    Sys.remove f;
    Unix.mkdir f 0o755;
    f
  in
  let qwrite path text =
    let oc = open_out_bin path in
    output_string oc text;
    close_out oc
  in
  let qrun name files expect =
    List.iter
      (fun (file, text) ->
         qwrite (Filename.concat qroot file) text)
      files;
    let main_rt = Filename.concat qroot "main.rt" in
    let src =
      let ic = open_in_bin main_rt in
      let text = really_input_string ic (in_channel_length ic) in
      close_in ic;
      text
    in
    try
      let m =
        Sla_frontend.compile_and_verify ~filename:main_rt src
      in
      let code =
        Interp.run_module m ~argv:[ main_rt ] ~gas_limit:None
          ~stdout:(fun _ -> ()) ~stderr:(fun _ -> ())
      in
      report name (code = expect)
        (Printf.sprintf "exit code %d, expected %d" code expect)
    with
    | Sla_error.Error (span, msg) ->
        report name false
          (Sla_error.format ~filename:main_rt (span, msg))
    | Trap.Trap_exn r ->
        report name false
          ("SA referee trap " ^ Trap.name r.Trap.trap)
  in
  qrun "slabob r7d qualified trait paths exit42"
    [ ("main.rt",
       "mod text;\nmod lang;\nmod outer;\n\
        fn main() -> u8 { lang::run() + outer::run() }\n");
      ("text.rt",
       "pub trait Piece { fn put_to(self, out: &mut u64); }\n\
        pub trait Grab<T> { fn grab_it(self, i: usize) -> T; }\n");
      ("lang.rt",
       "use crate::text::{Piece as _, Grab as _};\n\
        use std::fmt;\n\
        struct Line(usize);\n\
        impl crate::text::Piece for Line {\n\
        fn put_to(self, out: &mut u64) {\n\
        *out = *out + self.0 as u64; } }\n\
        struct TokText<'a>(&'a u64);\n\
        impl<'a> crate::text::Piece for TokText<'a> {\n\
        fn put_to(self, out: &mut u64) {\n\
        *out = *out + *self.0; } }\n\
        impl crate::text::Grab<u64> for u64 {\n\
        fn grab_it(self, i: usize) -> u64 {\n\
        if i == 0 { self } else { 2 } } }\n\
        struct Real(f64);\n\
        impl fmt::Display for Real {\n\
        fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {\n\
        fmt::Display::fmt(&self.0, f) } }\n\
        pub fn run() -> u8 {\n\
        let mut total: u64 = 0;\n\
        Line(10).put_to(&mut total);\n\
        let two: u64 = 2;\n\
        TokText(&two).put_to(&mut total);\n\
        (total + (18 as u64).grab_it(0)\n\
        + (0 as u64).grab_it(1)) as u8 }\n");
      ("outer.rt",
       "pub trait Tag { fn tag_value(self) -> u64; }\n\
        impl self::Tag for u64 {\n\
        fn tag_value(self) -> u64 { self } }\n\
        pub mod inner {\n\
        use super::Tag as _;\n\
        impl super::Tag for u32 {\n\
        fn tag_value(self) -> u64 { self as u64 + 1 } }\n\
        impl crate::outer::Tag for u16 {\n\
        fn tag_value(self) -> u64 { self as u64 + 2 } }\n\
        pub fn inner_total() -> u64 {\n\
        (3 as u32).tag_value() + (1 as u16).tag_value() } }\n\
        pub mod mid { pub mod deep {\n\
        use super::super::Tag as _;\n\
        impl super::super::Tag for u8 {\n\
        fn tag_value(self) -> u64 { self as u64 } }\n\
        pub fn deep_total() -> u64 {\n\
        (1 as u8).tag_value() } } }\n\
        pub fn run() -> u8 {\n\
        ((2 as u64).tag_value() + inner::inner_total()\n\
        + mid::deep::deep_total()) as u8 }\n") ]
    42;
  (* lang::run = 10+2+18+2 = 32, outer::run = 2+4+3+1 = 10 *)
  qwrite (Filename.concat qroot "main.rt")
    "mod lang;\nfn main() -> u8 { lang::run() }\n";
  qwrite (Filename.concat qroot "lang.rt")
    "impl crate::text::Piece for u64 {\n\
     fn put_to(self, out: &mut u64) { *out = self; } }\n\
     pub fn run() -> u8 { 42 }\n";
  (let main_rt = Filename.concat qroot "main.rt" in
   let src =
     let ic = open_in_bin main_rt in
     let text = really_input_string ic (in_channel_length ic) in
     close_in ic;
     text
   in
   try
     ignore
       (Sla_frontend.compile_and_verify ~filename:main_rt src);
     report "slabob r7d undeclared qualified trait rejected"
       false "compiled but should reject"
   with Sla_error.Error (_, msg) ->
     let needle = "trait 'crate::text::Piece' is not declared" in
     let found =
       let n = String.length needle and h = String.length msg in
       let rec go i =
         i + n <= h && (String.sub msg i n = needle || go (i + 1))
       in
       go 0
     in
     report "slabob r7d undeclared qualified trait rejected"
       found msg);
  (* slabob P0-C: Rattle surface compat. *)
  expect_run "slabob mut self writeback and ref self read exit42"
    "struct C { v: u64 } impl C { fn bump(&mut self) { self.v = self.v + 1; } fn get(&self) -> u64 { return self.v; } } fn main() -> i32 { let mut c = C { v: 41 }; c.bump(); return c.get() as i32; }"
    42;
  expect_sla_error "slabob ref self field assign rejected"
    "struct C { v: u64 } impl C { fn bad(&self) { self.v = 1; } } fn main() -> i32 { let mut c = C { v: 41 }; c.bad(); return 42; }"
    "cannot assign to immutable binding 'self'";
  expect_run "slabob enumerate exit42"
    "fn main() -> i32 { let mut v: Vec<u64> = Vec::new(); v.push(10); v.push(20); v.push(12); let mut s: u64 = 0; for (i, x) in v.iter().enumerate() { s = s + x + i as u64; } return (s - 3) as i32; }"
    42;
  expect_run "slabob iter_mut write through exit42"
    "fn main() -> i32 { let mut v: Vec<u64> = Vec::new(); v.push(1); v.push(2); for x in v.iter_mut() { *x = *x + 20; } return (v[0] + v[1] - 1) as i32; }"
    42;
  expect_run "slabob tuple3 return and nested destructure exit42"
    "fn f() -> (u64, u64, u64) { return (10, 20, 12); } fn main() -> i32 { let (a, (b, c)) = (10, (20, 12)); let (x, y, z) = f(); return (a + b + c + x + y + z - 42) as i32; }"
    42;
  expect_run "slabob vec of arrays and slice of arrays exit42"
    "fn sum(tris: &[[u32; 3]]) -> u32 { let mut s: u32 = 0; for t in tris { s = s + t[0] + t[1] + t[2]; } return s; } fn main() -> i32 { let mut v: Vec<[u64; 3]> = Vec::new(); v.push([10, 20, 12]); let mut w: Vec<[u32; 3]> = Vec::new(); w.push([1, 2, 3]); return (v[0][0] + v[0][1] + v[0][2]) as i32 + sum(&w) as i32 - 6; }"
    42;
  expect_run "slabob f64 fields and vec f64 exit42"
    "struct P { x: f64, y: f64 } fn main() -> i32 { let p = P { x: 20.0, y: 22.0 }; let mut v: Vec<f64> = Vec::new(); v.push(1.5); v.push(2.5); let mut s: f64 = 0.0; for x in &v { s = s + x; } return (p.x + p.y + s - 4.0) as i32; }"
    42;
  expect_run "slabob get_mut match and let else get exit42"
    "fn main() -> i32 { let mut v: Vec<usize> = Vec::new(); v.push(41); match v.get_mut(0) { Some(at) => { *at = *at + 1; } None => { return 0; } } let Some(x) = v.get(0) else { return 0; }; return (*x) as i32; }"
    42;
  (* slabob P0-E: trait receivers, builtin-target trait
     dispatch, std surface. *)
  expect_run "slabob trait mut self writeback exit42"
    "@rattle_compat; \
     trait Counter { fn inc(&mut self); fn get(&self) -> i64; } \
     struct C { n: i64 } \
     impl Counter for C { \
       fn inc(&mut self) { self.n = self.n + 1; } \
       fn get(&self) -> i64 { return self.n; } } \
     fn main() -> i32 { let mut c = C { n: 40 }; c.inc(); \
     c.inc(); return c.get() as i32; }"
    42;
  expect_run "slabob builtin trait At Vec slice array strspan exit42"
    "@rattle_compat; \
     pub trait At<T> { fn at(&self, i: usize) -> &T; } \
     pub trait StrSpan { fn span(&self, lo: usize, hi: usize) -> &str; } \
     impl<T> At<T> for Vec<T> { \
       fn at(&self, i: usize) -> &T { \
         match self.get(i) { Some(x) => x, None => panic!(\"oob\") } } } \
     impl<'a, T> At<T> for &'a [T] { \
       fn at(&self, i: usize) -> &T { \
         match self.get(i) { Some(x) => x, None => panic!(\"oob\") } } } \
     impl<T, const N: usize> At<T> for [T; N] { \
       fn at(&self, i: usize) -> &T { \
         match self.get(i) { Some(x) => x, None => panic!(\"oob\") } } } \
     impl<'a> StrSpan for &'a str { \
       fn span(&self, lo: usize, hi: usize) -> &str { \
         match self.get(lo..hi) { Some(x) => x, \
           None => panic!(\"oob\") } } } \
     fn main() -> i32 { let mut v: Vec<i64> = Vec::new(); \
     v.push(10); v.push(20); v.push(12); \
     let arr: [i64; 3] = [1, 2, 39]; \
     let t = \"hello\".span(1, 4); \
     return (*v.at(2) + *arr.at(2) + t.len() as i64 - 12) as i32; }"
    42;
  (* slabob r8a: at_mut/far_mut on Vec/array/slice inlines
     to the element place borrow in mono, so no &mut return
     value exists and the &mut-return freeze is not
     triggered (bob has 310 such calls); a user struct's
     at_mut and the trait/impl declaration stay frozen
     (see the impl-declaration case above). *)
  expect_run "slabob builtin trait at_mut place inline exit42"
    "@rattle_compat; \
     pub trait AtMut<T> { fn at_mut(&mut self, i: usize) -> &mut T; } \
     impl<T> AtMut<T> for Vec<T> { \
       fn at_mut(&mut self, i: usize) -> &mut T { \
         match self.get_mut(i) { Some(x) => x, \
           None => panic!(\"oob\") } } } \
     fn main() -> i32 { let mut v: Vec<i64> = Vec::new(); \
     v.push(1); v.push(2); *v.at_mut(0) = 40; \
     let c = v.at_mut(1); *c = 2; \
     return (v[0] + v[1]) as i32; }"
    42;
  (* slabob r8c-a: bob csg.rt crossings shape -- the read
     form at/far on Vec/array/slice inlines to the element
     place borrow like at_mut and the qualified At::at
     form, so the trait parameter is never bound through
     the generic builtin-target template (keys: Vec<u64>
     beside ord: Vec<usize> from sort_order(&keys), nested
     keys.at of deref ord.at(j), tuple-element boxes/ts receivers,
     and a for-tuple destructure over &Vec whose binders
     are written *b in bob). *)
  expect_run "slabob at crossings shape place inline exit42"
    "@rattle_compat; \
     pub trait At<T> { fn at(&self, i: usize) -> &T; } \
     pub trait Put<T> { fn put(&mut self, x: T); } \
     pub trait Far<T> { fn far(&self, i: usize) -> &T; } \
     impl<T> Far<T> for Vec<T> {        fn far(&self, i: usize) -> &T { return At::at(self, i); } } \
     impl<T> At<T> for Vec<T> { \
       fn at(&self, i: usize) -> &T { \
         match self.get(i) { Some(x) => x, \
           None => panic!(\"oob\") } } } \
     impl<T> Put<T> for Vec<T> { \
       fn put(&mut self, x: T) { self.push(x); } } \
     fn room<T>(n: usize) -> Vec<T> { \
       return Vec::with_capacity(n); } \
     fn sort_order(keys: &Vec<u64>) -> Vec<usize> { \
       let mut idx: Vec<usize> = Vec::new(); \
       let mut i = 0; \
       while i < keys.len() { idx.put(i); i = i + 1; } \
       return idx; } \
     #[derive(Clone, Copy)] struct V3 { x: u64 } \
     impl V3 { \
       fn min(self, o: V3) -> V3 { \
         if self.x < o.x { self } else { o } } \
       fn max(self, o: V3) -> V3 { \
         if self.x > o.x { self } else { o } } } \
     fn enters(a: &(V3, V3, V3), b: &(V3, V3, V3)) -> bool { \
       return a.0.x + b.0.x > 0; } \
     fn crossings(ts: &Vec<(V3, V3, V3)>) -> Vec<usize> { \
       let mut keys: Vec<u64> = room(ts.len()); \
       let mut boxes: Vec<(V3, V3)> = room(ts.len()); \
       for (a, b, c) in ts { \
         let lo = a.min(*b).min(*c); \
         keys.put(lo.x); \
         boxes.put((lo, a.max(*b).max(*c))); } \
       let mut ord = sort_order(&keys); \
       let mut out: Vec<usize> = Vec::new(); \
       let mut a = 0; \
       while a < ord.len() { \
         let i = (*ord.at(a)); \
         let (l, h) = (*boxes.at(i)); \
         a = a + 1; \
         let mut b = a; \
         while b < ord.len() { \
           let j = (*ord.at(b)); \
           let (k, g) = (*boxes.at(j)); \
           if k.x > h.x { break; } \
           if *keys.at(*ord.at(j)) > 0 \
              && enters(ts.at(i), ts.at(j)) { \
             out.put(i); out.put(j); } \
           b = b + 1; } } \
       return out; } \
     fn main() -> i32 { \
       let mut ts: Vec<(V3, V3, V3)> = Vec::new(); \
       ts.push((V3 { x: 1 }, V3 { x: 40 }, V3 { x: 1 })); \
       ts.push((V3 { x: 2 }, V3 { x: 1 }, V3 { x: 1 })); \
       let o = crossings(&ts); \
       return (o.len() + 40 + *o.far(0)) as i32; }"
    42;
  expect_run "slabob get range and get value option exit42"
    "@rattle_compat; \
     fn main() -> i32 { let mut v: Vec<i64> = Vec::new(); \
     v.push(10); v.push(20); v.push(12); \
     let o = v.get(1); \
     let a = match o { Some(x) => *x, None => 0 }; \
     let b = v.get(9).copied().unwrap_or(7); \
     let c = match v.get(1..3) { Some(s) => s[0] + s[1], \
       None => 0 }; \
     let d = match v.get(2..9) { Some(s) => s.len() as i64, \
       None => 5 }; \
     return (a + b + c + d - 22) as i32; }"
    42;
  expect_run "slabob maybenan assoc const operator exit42"
    "@rattle_compat; use std::num::MaybeNan; \
     pub struct Real(pub f64); \
     fn wide(x: f64) -> MaybeNan<f64> { return MaybeNan::new(x); } \
     fn narrow(x: MaybeNan<f64>) -> f64 { \
       return f64::from_bits(x.to_bits()); } \
     impl std::ops::Add for Real { type Output = Real; \
       fn add(self, other: Real) -> Real { \
         return Real(narrow(wide(self.0) + wide(other.0))); } } \
     impl Real { pub const ZERO: Real = Real(0.0); \
       pub const ONE: Real = Real(1.0); } \
     fn main() -> i32 { let a = Real::ZERO + Real::ONE; \
     let nan = 0.0 / 0.0; \
     if !nan.is_nan() { return 1; }; \
     return (a.0 as i32) + 41; }"
    42;
  expect_run "slabob mut params exit42"
    "fn f(mut a: u64, mut b: Vec<u64>) -> u64 { a = a + 1; b.push(a); return b[0]; } fn main() -> i32 { let v: Vec<u64> = Vec::new(); return f(41, v) as i32; }"
    42;
  expect_run "slabob vec resize sort extend truncate exit42"
    "fn main() -> i32 { let mut v: Vec<u64> = Vec::new(); v.resize(3, 7); v[0] = 30; v[1] = 10; v[2] = 2; v.sort_unstable(); let mut out: Vec<u8> = Vec::new(); out.extend_from_slice(&[40 as u8, 2 as u8]); v.truncate(2); return (v[0] + v[1] + out[0] as u64 + out[1] as u64 - 12) as i32; }"
    42;
  (* slabob P0-D: Self type, primitive trait impls and
     receiver dispatch, associated types/consts, and the
     primitive inherent method surface (bob conv.rt). *)
  expect_run "slabob Self trait struct exit42"
    "trait Strict { fn plus(self, other: Self) -> Self; fn up(self) -> Self; } struct N { v: u32 } impl Strict for N { fn plus(self, other: Self) -> Self { N { v: self.v + other.v } } fn up(self) -> Self { self.plus(N { v: 1 }) } } impl N { fn zero() -> Self { N { v: 0 } } fn get(self) -> u32 { self.v } } fn main() -> i32 { let a = N { v: 40 }; let b = N { v: 2 }; return (a.plus(b).get() + a.up().get() + N::zero().get() - 41) as i32; }"
    42;
  expect_run "slabob primitive trait impl conv exit42"
    "pub trait ToF64 { fn f64(self) -> f64; fn f64_in(self) -> f64; } macro_rules! exact { ($t:ty) => { impl ToF64 for $t { fn f64(self) -> f64 { self as f64 } fn f64_in(self) -> f64 { self as f64 } } }; } exact!(u8); exact!(u16); exact!(u32); exact!(i32); impl ToF64 for usize { fn f64(self) -> f64 { self.f64_in() } fn f64_in(self) -> f64 { let hi = (self >> 32) as u32; let lo = self as u32; hi.f64() * 4294967296.0 + lo.f64() } } impl ToF64 for u64 { fn f64(self) -> f64 { self.f64_in() } fn f64_in(self) -> f64 { let hi = (self >> 32) as u32; let lo = self as u32; hi.f64() * 4294967296.0 + lo.f64() } } impl ToF64 for i64 { fn f64(self) -> f64 { if self < 0 { -(self.unsigned_abs().f64_in()) } else { self.unsigned_abs().f64_in() } } fn f64_in(self) -> f64 { self.f64() } } fn main() -> i32 { let a: u8 = 40; let b: u16 = 2; let e: usize = 4294967338; let g: i64 = -42; if e.f64() != 4294967338.0 { return 1; } if g.f64() != -42.0 { return 2; } return (a.f64() + b.f64()) as i32; }"
    42;
  expect_run "slabob strict shift checked exit42"
    "pub trait Strict { fn plus(self, other: Self) -> Self; fn up(self) -> Self; } pub trait Shift { fn lsh(self, n: u32) -> Self; fn rsh(self, n: u32) -> Self; } fn overflow() -> ! { panic!(\"arithmetic overflow\") } macro_rules! strict { ($t:ty) => { impl Strict for $t { fn plus(self, other: Self) -> Self { match self.checked_add(other) { Some(v) => v, None => overflow() } } fn up(self) -> Self { self.plus(1) } } impl Shift for $t { fn lsh(self, n: u32) -> Self { match self.checked_shl(n) { Some(v) => v, None => overflow() } } fn rsh(self, n: u32) -> Self { match self.checked_shr(n) { Some(v) => v, None => overflow() } } } }; } strict!(usize); strict!(u64); strict!(u32); strict!(u8); strict!(i64); fn main() -> i32 { let x: u32 = 40; let y: u8 = 40; let z: i64 = 64; if y.plus(2) != 42 { return 1; } if x.lsh(2) != 160 { return 2; } if z.rsh(2) != 16 { return 3; } return x.plus(2) as i32; }"
    42;
  expect_run "slabob associated type and const exit42"
    "struct Real(pub f64); impl Real { pub const ZERO: Real = Real(0.0); pub const TWO: Real = Real(2.0); fn get(self) -> f64 { self.0 } } trait Add2 { type Output; fn add2(self, other: Self) -> Self::Output; } impl Add2 for Real { type Output = Real; fn add2(self, other: Self) -> Self::Output { Real(self.0 + other.0) } } trait WithDefault { type Item = u32; fn item(self) -> Self::Item; } struct Box2 { v: u32 } impl WithDefault for Box2 { fn item(self) -> Self::Item { self.v } } trait HasConst { const K: u32 = 40; fn k(self) -> u32; } struct S1 { v: u32 } impl HasConst for S1 { fn k(self) -> u32 { self.v } } struct S2 { v: u32 } impl HasConst for S2 { const K: u32 = 2; fn k(self) -> u32 { self.v } } fn main() -> i32 { let r = Real::ZERO.add2(Real::TWO); let p: Real::Output = Real(40.0); let q: <Real as Add2>::Output = Real(2.0); let b = Box2 { v: 42 }; if b.item() != 42 { return 1; } if S1::K + S2::K != 42 { return 2; } return (r.get() + p.get() + q.get() - 2.0) as i32; }"
    42;
  expect_run "slabob checked bounds exit42"
    "fn main() -> i32 { let a: u8 = 255; match a.checked_add(1) { Some(_) => { return 1; } None => {} } let m: i8 = -128; match m.checked_div(-1) { Some(_) => { return 2; } None => {} } let big: u64 = 18446744073709551615; match big.checked_mul(2) { Some(_) => { return 3; } None => {} } let mn: i64 = -9223372036854775808; match mn.checked_mul(-1) { Some(_) => { return 4; } None => {} } let x: u32 = 1; match x.checked_shl(32) { Some(_) => { return 5; } None => {} } let s: i32 = 100000; match s.checked_mul(s) { Some(_) => { return 6; } None => {} } let z: i64 = 40; match z.checked_div(0) { Some(_) => { return 7; } None => {} } return 42; }"
    42;
  expect_run "slabob wrapping saturating rotate exit42"
    "fn main() -> i32 { let a: u8 = 255; if a.wrapping_add(1) != 0 { return 1; } if a.saturating_add(10) != 255 { return 2; } let m: i8 = -128; if m.saturating_sub(1) != -128 { return 3; } let mn: i64 = -9223372036854775808; let exp_abs: u64 = 9223372036854775808; if mn.unsigned_abs() != exp_abs { return 4; } if mn.wrapping_div(-1) != mn { return 5; } if mn.saturating_div(-1) != 9223372036854775807 { return 6; } let x: u32 = 2147483648; if x.rotate_left(1) != 1 { return 7; } if x.rotate_right(1) != 1073741824 { return 8; } let s: i32 = -5; if s.abs() != 5 { return 9; } if s.signum() != -1 { return 10; } if s.min(7) != -5 { return 11; } if s.max(7) != 7 { return 12; } if s.clamp(0, 5) != 0 { return 13; } let w: u32 = 1; if w.wrapping_shl(33) != 2 { return 14; } return 42; }"
    42;
  expect_run "slabob f64 methods and assoc consts exit42"
    "fn main() -> i32 { let x: f64 = -42.0; if x.abs() != 42.0 { return 1; } let a: f64 = 1.5; let b: f64 = 2.5; if a.min(b) != 1.5 { return 2; } if a.max(b) != 2.5 { return 3; } if b.clamp(0.0, 2.0) != 2.0 { return 4; } let nan: f64 = f64::NAN; if !nan.is_nan() { return 5; } if nan.min(a) != 1.5 { return 6; } if !a.is_finite() { return 7; } if !f64::INFINITY.is_infinite() { return 8; } if u32::MAX != 4294967295 { return 9; } let exp_max: u64 = 18446744073709551615; if usize::MAX != exp_max { return 10; } if i64::MIN != -9223372036854775808 { return 11; } let n: u32 = 42; if u64::from(n) != 42 { return 12; } if f64::from(n) != 42.0 { return 13; } return 42; }"
    42;
  expect_run "slabob primitive inherent and ref receiver exit42"
    "impl u8 { fn twice(self) -> u8 { self + self } } trait ToF64 { fn f64(self) -> f64; } impl ToF64 for u32 { fn f64(self) -> f64 { self as f64 } } fn take(r: &u32) -> f64 { r.f64() } fn main() -> i32 { let a: u8 = 21; let x: u32 = 42; let y: u32 = 40; if take(&x) != 42.0 { return 1; } if (&y).checked_add(2).unwrap() != 42 { return 2; } return a.twice() as i32; }"
    42;
  expect_sla_error "slabob Self outside impl rejected"
    "fn f(x: Self) -> u32 { 1 } fn main() -> i32 { return 42; }"
    "Self type outside a trait/impl";
  expect_sla_error "slabob unbound Self assoc rejected"
    "trait Add2 { type Output; fn add2(self, other: Self) -> Self::Output; } struct Real { v: f64 } impl Add2 for Real { fn add2(self, other: Self) -> Self::Output { Real { v: self.v } } } fn main() -> i32 { return 42; }"
    "associated type Self::Output is not bound";
  expect_sla_error "slabob ambiguous trait method rejected"
    "trait A { fn m(self) -> u32; } trait B { fn m(self) -> u32; } impl A for u32 { fn m(self) -> u32 { 1 } } impl B for u32 { fn m(self) -> u32 { 2 } } fn main() -> i32 { let x: u32 = 1; return x.m() as i32; }"
    "is ambiguous in the slabob subset";
  expect_sla_error "slabob primitive mut self rejected"
    "impl u32 { fn inc(&mut self) { *self = *self + 1; } } fn main() -> i32 { return 42; }"
    "&mut self receiver on a";
  expect_sla_error "slabob generic assoc projection rejected"
    "trait Add2 { type Output; } fn f<T>(x: T) -> T::Output { x } fn main() -> i32 { let y: u32 = f(42); return y as i32; }"
    "is not resolved in the slabob subset";
  expect_run "slabob f64 sqrt modelled exit42"
    "fn main() -> i32 { let x: f64 = 4.0; if x.sqrt() == 2.0 { return 42; } return 1; }"
    42;
  (* slabob P0-F: builtin macro fallback (user definitions
     shadow it), single-module stubs for bob crate macros. *)
  expect_run "slabob assert matches vec builtin exit42"
    "@rattle_compat; enum Tok { Nl, Eof, Id(u64) } \
     fn main() -> i32 { assert!(1 < 2); assert!(2 < 3, \"ok\"); \
     let t = Tok::Id(42); \
     let a = if matches!(t, Tok::Nl | Tok::Eof) { 0 } \
       else if matches!(t, Tok::Id(n) if n == 42) { 40 } else { 1 }; \
     let v = vec![1, 1]; let w: Vec<u64> = vec![0 as u64; 3]; \
     let e: Vec<u64> = vec![]; \
     return a + v[0] as i32 + v[1] as i32 + w.len() as i32 \
       + e.len() as i32 - 3; }"
    42;
  expect_panic "slabob assert false panics"
    "@rattle_compat; fn main() -> i32 { assert!(1 > 2, \"bad\"); return 42; }"
    101;
  expect_run "slabob free put cat words w t m stubs exit42"
    "@rattle_compat; fn main() -> i32 { let mut v: Vec<u64> = Vec::new(); \
     v.push(42); free!(v); let mut out = cat!(\"x\", 1); \
     put!(out, t!(\"y\"), m!(\"z\")); \
     let s = words!(w!(\"a\"), \"b\"); \
     return v[0] as i32 + out.len() as i32 + s.len() as i32; }"
    42;
  expect_run "slabob macro_rules shadows builtin free exit42"
    "@rattle_compat; macro_rules! free { ($x:expr) => {{ $x + 1 }}; } \
     fn main() -> i32 { return free!(41); }"
    42;
  expect_sla_error "slabob unknown macro still rejected p0f"
    "@rattle_compat; fn main() -> i32 { return nosuch!(41); }"
    "unknown macro nosuch!"
  ;
  (* slabob P0-G: char/byte literals, opaque cross-module
     types, type alias / pub use / static recorded decls. *)
  expect_run "slabob char byte literals exit42"
    "@rattle_compat; fn main() -> i32 { let a = '{'; \
     let b = b'}'; let c = '\\n'; \
     if a == 123 && b == 125 && c == 10 { return 42; } return 1; }"
    42;
  expect_run "slabob type alias pub use static exit42"
    "@rattle_compat; pub use crate::real::{rl, Real}; \
     type Quadric = [Real; 11]; pub type Place = (Real, Real); \
     static HEAP: u64 = 0; \
     fn area(q: &Quadric) -> u64 { return 42; } \
     fn main() -> i32 { return 42; }"
    42;
  expect_sla_error "slabob opaque type needs rattle compat"
    "fn f(m: Mesh) -> u64 { return 42; } \
     fn main() -> i32 { return 42; }"
    "type 'Mesh' is not declared"
  ;
  (* slabob P0-H: shorthand fields, loop, diverging
     break/continue tails, mod; decl, closure block body,
     keyword fn/method names. *)
  expect_run "slabob shorthand loop closure-block go exit42"
    "@rattle_compat; mod anim; \
     struct P { x: u64, y: u64 } \
     struct C { n: u64 } \
     impl C { fn go(&mut self) -> u64 { self.n = self.n + 1; \
       return self.n; } } \
     fn main() -> i32 { let x = 38; let y = 2; \
     let p = P { x, y }; let mut c = C { n: 0 }; \
     let f = |k: u64| { let d = k + 1; d }; \
     let mut i = 0; \
     loop { i = i + 1; if i < 2 { continue } break }; \
     let s = if i == 2 { 0 } else { return 1 }; \
     return (p.x + p.y + c.go() + f(0) + i as u64 + s) as i32 - 2; }"
    42;
  (* slabob R5-B: whole-program module loading over a real
     temp crate: [mod name;] file loading (sibling and
     stem-directory submodule), root [macro_rules!] visible
     in modules, [use] alias/glob/self, [crate::] paths,
     qualified struct literal, inline [mod] with [super::],
     and same-named functions in different modules. *)
  let root =
    let f = Filename.temp_file "slabob_r5b" "" in
    Sys.remove f;
    Unix.mkdir f 0o755;
    f
  in
  let write path text =
    let oc = open_out_bin path in
    output_string oc text;
    close_out oc
  in
  Unix.mkdir (Filename.concat root "util") 0o755;
  write (Filename.concat root "main.rt")
    "macro_rules! twice { ($e:expr) => {{ let v = $e; v + v }}; }\n\
     mod util;\nmod shapes;\nmod cli;\n\
     fn main() -> i32 { return cli::run(); }\n";
  write (Filename.concat root "cli.rt")
    "use crate::util::{self, helper};\n\
     use crate::shapes::*;\n\
     use crate::util::inner::bonus;\n\
     pub fn run() -> i32 {\n\
     let p = crate::shapes::Point { x: 10, y: 5 };\n\
     let q = Point { x: 1, y: 2 };\n\
     let s = Shape::Dot(p.x + q.x);\n\
     let base = match s { Shape::Dot(v) => v, Shape::Empty => 0 };\n\
     let r = Point { x: 2, y: 3 };\n\
     return twice!(base) + util::twice_it(3) + helper::assist()\
     + bonus() + area(&r); }\n";
  write (Filename.concat root "util.rt")
    "pub mod helper;\n\
     pub fn twice_it(v: i32) -> i32 { return v * 2; }\n\
     fn area(v: i32) -> i32 { return v + 100; }\n\
     pub mod inner {\n\
     pub fn bonus() -> i32 { return super::twice_it(1) + 1; } }\n";
  write
    (Filename.concat (Filename.concat root "util") "helper.rt")
    "pub fn assist() -> i32 { return 4; }\n\
     fn area(v: i32) -> i32 { return v + 200; }\n";
  write (Filename.concat root "shapes.rt")
    "pub struct Point { pub x: i32, pub y: i32 }\n\
     pub enum Shape { Dot(i32), Empty }\n\
     pub fn area(p: &Point) -> i32 { return p.x * p.y; }\n";
  let main_rt = Filename.concat root "main.rt" in
  let src =
    let ic = open_in_bin main_rt in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    text
  in
  (try
     let m = Sla_frontend.compile_and_verify ~filename:main_rt src in
     let code =
       Interp.run_module m ~argv:[ main_rt ] ~gas_limit:None
         ~stdout:(fun _ -> ()) ~stderr:(fun _ -> ())
     in
     report "slabob r5b whole-program modules exit41" (code = 41)
       (Printf.sprintf "exit code %d, expected 41" code)
   with
   | Sla_error.Error (span, msg) ->
       report "slabob r5b whole-program modules exit41" false
         (Sla_error.format ~filename:main_rt (span, msg))
   | Trap.Trap_exn r ->
       report "slabob r5b whole-program modules exit41" false
         ("SA referee trap " ^ Trap.name r.Trap.trap));
  (* slabob R5-C: println!/print!/eprintln!/format! macros,
     compound shift/xor assignment, \x/\u escapes, extended
     match patterns, let array destructuring, uninitialized
     let, tuple assignment, dyn Fn / u128 / SIMD parse
     surface.  eprintln! writes to stdout in this subset
     (no stderr extern on the SA runtime surface). *)
  expect_run_stdout "slabob println! print! eprintln! format!"
    "@rattle_compat; fn main() -> i32 { \
     println!(\"hello {} {:?}\", 42, true); \
     print!(\"no-nl {}\", 7); eprintln!(\" err {}\", 1); \
     println!(); let s = format!(\"v={}\", 42); \
     println!(\"{}\", s); return 42; }"
    42 "hello 42 true\nno-nl 7 err 1\n\nv=42\n";
  expect_run "slabob compound shift xor assign exit42"
    "@rattle_compat; fn main() -> i32 { let mut x = 168; \
     x >>= 2; x <<= 1; x ^= 10; return (x - 52) as i32; }"
    42;
  expect_run_stdout "slabob hex and unicode escapes"
    "@rattle_compat; fn main() -> i32 { \
     println!(\"{}\", \"\\x2a\\u{41}\"); return 42; }"
    42 "*A\n";
  expect_sla_error "slabob bad hex escape rejected"
    "@rattle_compat; fn main() -> i32 { let s = \"\\xzz\"; \
     return 42; }"
    "needs two hex digits";
  expect_run "slabob match literal string const char or range"
    "@rattle_compat; const K: i64 = 7; \
     fn main() -> i32 { let x = 7; \
     let a = match x { 1 => 1, K => 40, _ => 0 }; \
     let s = \"hi\"; \
     let b = match s { \"hi\" => 1, _ => 0 }; \
     let c = match 46 { 46 | 47 => 1, _ => 0 }; \
     let d = match x { 3..=9 => 0, _ => 9 }; \
     return (a + b + c + d) as i32; }"
    42;
  expect_run "slabob match tuple array some-literal guard at"
    "@rattle_compat; const OP_EQ: i64 = 3; \
     const OP_GE: i64 = 9; \
     fn main() -> i32 { let p = (1, 41); \
     let a = match p { (1, b) if b > 40 => 1, _ => 0 }; \
     let arr = [40, 2]; \
     let b = match arr { [x, 2] => x, _ => 0 }; \
     let o: Option<i64> = Some(5); \
     let c = match o { Some(5) => 1, Some(v) => v, \
       None => 0 }; \
     let d = match 5 { op @ OP_EQ..=OP_GE => op - 5, \
       _ => 9 }; \
     return (a + b + c + d) as i32; }"
    42;
  expect_run "slabob match slice rest pattern exit42"
    "@rattle_compat; fn main() -> i32 { \
     let a = [40, 1, 1, 0]; \
     let x = match a { [h, .., t] => h + t, _ => 0 }; \
     let b = [1, 41]; \
     let y = match b { [.., last] => last, _ => 0 }; \
     let c = [2, 9, 9]; \
     let z = match c { [first, rest @ ..] => first + rest[0] - 9, \
       _ => 0 }; \
     return (x + y + z - 41) as i32; }"
    42;
  expect_run "slabob if-let tuple pattern exit42"
    "@rattle_compat; fn main() -> i32 { let p = (40, 2); \
     if let (a, b) = p { return (a + b) as i32; } \
     return 0; }"
    42;
  expect_run "slabob let array destructure exit42"
    "@rattle_compat; fn main() -> i32 { \
     let a = [10, 20, 12]; let [x, y, z] = a; \
     let [mut m, n] = [0, 0]; m = x + y + z + n; \
     return m as i32; }"
    42;
  expect_run "slabob let uninitialized then assign exit42"
    "@rattle_compat; fn main() -> i32 { let mut x: i64; \
     x = 40; let y; y = 2; return (x + y) as i32; }"
    42;
  expect_run "slabob tuple assignment swap exit42"
    "@rattle_compat; fn main() -> i32 { let mut a = 1; \
     let mut b = 41; (a, b) = (b, a); \
     return (a + b) as i32; }"
    42;
  (* slabob R7-B: dyn Fn passing defunctionalizes in mono
     (helper + clone, direct calls only) and generic
     methods instantiate per call site. *)
  expect_run "slabob dyn Fn closure capture fnitem exit42"
    "@rattle_compat; \
     fn inc(x: i64) -> i64 { return x + 2; } \
     fn apply(f: &dyn Fn(i64) -> i64, x: i64) -> i64 { \
       return f(x); } \
     fn main() -> i32 { let k = 9; \
       let a = apply(&|x: i64| x + k, 11); \
       let g = |x: i64| x + 2; \
       return (a + apply(&inc, 10) + apply(&g, 8)) as i32; }"
    42;
  expect_run "slabob dyn Fn forward clock local exit42"
    "@rattle_compat; \
     fn inc(x: i64) -> i64 { return x + 2; } \
     fn apply(f: &dyn Fn(i64) -> i64, x: i64) -> i64 { \
       return f(x); } \
     fn twice(f: &dyn Fn(i64) -> i64, x: i64) -> i64 { \
       return apply(f, apply(f, x)); } \
     fn clock() -> &'static (dyn Fn(i64) -> i64) { \
       return &inc; } \
     fn main() -> i32 { let k = 38; \
       let q: &dyn Fn(i64) -> i64 = &|x: i64| x + k; \
       return (twice(&|x: i64| x + 1, 1) + apply(clock(), 0) \
         + q(2) - 3) as i32; }"
    42;
  expect_run "slabob dyn Fn struct void block exit42"
    "@rattle_compat; \
     struct V { x: i64, y: i64 } \
     fn apply(f: &dyn Fn(V, i64) -> V, v: V, t: i64) -> V { \
       return f(v, t); } \
     fn run(f: &(dyn Fn() -> i64)) -> i64 { return f() + f(); } \
     fn main() -> i32 { let base = V { x: 18, y: 0 }; \
       let r = apply(&|p: V, t: i64| \
         V { x: p.x + t, y: base.y + 1 }, base, 1); \
       let k = 0; \
       return (r.x + r.y + run(&|| { let mut n = k + 10; \
         n = n + 1; n })) as i32; }"
    42;
  expect_sla_error "slabob dyn Fn mut capture loud"
    "@rattle_compat; \
     fn run(f: &(dyn Fn())) { f(); } \
     fn main() -> i32 { let mut n = 0; \
       run(&|| { n = 42; }); return n as i32; }"
    "FnMut capture write-back is not modelled";
  (* Slabob R8-C: dyn Fn is a (fn, env) pair handle with
     SA call_indirect dispatch (fn item env = null), not
     defunctionalization: a dyn Fn value forwards, stores,
     and is captured by a nested closure. *)
  expect_run "slabob dyn Fn pair shadow clock nested exit42"
    "@rattle_compat; \
     fn inc(x: i64) -> i64 { return x + 2; } \
     fn render(clock: &(dyn Fn(i64) -> i64), start: i64) \
       -> i64 { let clock = || clock(start); \
       return clock() + clock(); } \
     fn clock() -> &'static (dyn Fn(i64) -> i64) { \
       return &inc; } \
     fn main() -> i32 { return render(clock(), 19) as i32; }"
    42;
  expect_run "slabob dyn Fn pair placeholder tuple struct exit42"
    "@rattle_compat; \
     struct V { x: f64, y: f64 } \
     fn main() -> i32 { \
       let mut ring: Vec<i64> = Vec::new(); \
       ring.push(10); ring.push(20); \
       let mut last: Vec<usize> = Vec::new(); \
       last.push(1); last.push(0); \
       let q: &dyn Fn(usize) -> _ = \
         &|i: usize| (*ring.at((*last.at(i)))); \
       let root = 2.0; \
       let point: &dyn Fn((f64, f64)) -> _ = \
         &|p: (f64, f64)| V { x: p.0 / root, y: p.1 / root }; \
       let v = point((40.0, 44.0)); \
       return (q(0) + q(1) - 30 + v.x as i64 + v.y as i64) \
         as i32; }"
    42;
  expect_run "slabob dyn Fn pair crew stored capture exit42"
    "@rattle_compat; \
     struct Holder { f: &dyn Fn(i64) -> i64 } \
     fn crew(threads: usize, \
       f: &(dyn Fn() + Sync + Unconditional)) { \
       for t in 0..threads { let g = || f(); g(); } } \
     fn apply(f: &dyn Fn(i64) -> i64, x: i64) -> i64 { \
       return f(x); } \
     fn main() -> i32 { \
       let mut xs: Vec<i64> = Vec::new(); xs.push(40); \
       let k = 1; \
       crew(2, &|| { let _ = xs.len() + k as usize; }); \
       let h = Holder { f: &|x: i64| x + k }; \
       let g = h.f; \
       return (g(20) + apply(h.f, 20)) as i32; }"
    42;
  expect_run "slabob dyn Fn pair capture dyn mutref exit42"
    "@rattle_compat; \
     fn apply(f: &dyn Fn(i64) -> i64, x: i64) -> i64 { \
       return f(x); } \
     fn main() -> i32 { \
       let mut xs: Vec<i64> = Vec::new(); \
       xs.push(0); xs.push(1); \
       let base: &dyn Fn(i64) -> i64 = &|x: i64| x + 20; \
       let r = apply(&|x: i64| base(x) + xs[1], 0); \
       return (r + make(&mut xs)) as i32; } \
     fn make(xs: &mut Vec<i64>) -> i64 { \
       let bump: &dyn Fn() = &|| { *xs.at_mut(0) = 21; }; \
       bump(); return xs[0]; }"
    42;
  (* Slabob r9d: a [dyn Fn] closure capturing a let-bound
     plain closure (bob mesh.rt [holds] inside the
     [g.first] argument closure) models the capture as an
     inner (fn, env) pair in the outer environment slot,
     recursively, resolved against the definition-point
     closure scope so a later shadow cannot substitute. *)
  expect_run "slabob dyn Fn nested plain capture exit42"
    "@rattle_compat; \
     fn first(f: &dyn Fn(usize) -> bool, n: usize) \
       -> usize { let mut k = 0; \
       while k < n { if f(k) { return k; } k = k + 1; } \
       return n; } \
     fn main() -> i32 { \
       let mut ps: Vec<i64> = Vec::new(); \
       ps.push(5); ps.push(9); ps.push(20); \
       let mut ids: Vec<usize> = Vec::new(); \
       ids.push(0); ids.push(2); ids.push(1); \
       let wide = true; let lo = 8; \
       let holds = |i: usize| { let p = *ps.at(i); \
         (!wide || p >= lo) && p != 20 }; \
       if !holds(1) { return 1; } \
       let k = first(&|k: usize| holds(*ids.at(k)), \
         ids.len()); \
       return (*ids.at(k) + 41) as i32; }"
    42;
  expect_run "slabob dyn Fn nested plain deep shadow exit42"
    "@rattle_compat; \
     fn apply(f: &dyn Fn(i64) -> i64, x: i64) -> i64 { \
       return f(x); } \
     fn main() -> i32 { let base = 10; \
       let inner = |x: i64| x + base; \
       let mid = |x: i64| inner(x) * 2; \
       let g = |x: i64| mid(x) + 1; \
       let mut r = 0; \
       { let inner = |x: i64| x + 1000; \
         r = apply(&g, 5) + inner(0) - 1000; } \
       return (r + 11) as i32; }"
    42;
  (* gapfix-c (RattleDemos 41/56/57): a sub-64-bit [dyn Fn]
     return leaked the non-ephemeral [call_indirect]
     destination when the invoke wrapper's exit wrap
     truncated it into a fresh register (i64 returns were
     exempt as the returned register itself); and
     [Box<dyn Fn>] binds the pair inline in its heap block
     (storage [Box<__SlaDynFn>], call on [*f], box drop
     frees the block), across let/parameter/return and
     forwarding to a plain [dyn Fn] parameter. *)
  expect_run "gapfix-c dyn Fn i32 return no leak exit42"
    "@rattle_compat; \
     fn apply(f: &dyn Fn(i32) -> i32, x: i32) -> i32 { f(x) } \
     fn main() -> i32 { let k = 40; apply(&|x| x + k, 2) }"
    42;
  expect_run "gapfix-c impl Fn i32 return no leak exit42"
    "@rattle_compat; \
     fn make() -> impl Fn(i32) -> i32 { |x| x + 40 } \
     fn main() -> i32 { let f = make(); f(2) }"
    42;
  expect_run "gapfix-c Box dyn Fn let param return exit42"
    "@rattle_compat; \
     fn apply(f: Box<dyn Fn(i32) -> i32>, x: i32) -> i32 { f(x) } \
     fn make() -> Box<dyn Fn(i32) -> i32> { \
       Box::new(|x| x + 40) } \
     fn main() -> i32 { \
       let k = 40; \
       let f: Box<dyn Fn(i32) -> i32> = Box::new(|x| x + k); \
       let g = make(); \
       f(0) + apply(Box::new(|x| x + 1), 0) + g(0) - 39 }"
    42;
  expect_run "gapfix-c Box dyn Fn forward capture exit42"
    "@rattle_compat; \
     fn apply(f: &dyn Fn(i32) -> i32, x: i32) -> i32 { f(x) } \
     fn go(f: Box<dyn Fn(i32) -> i32>) -> i32 { apply(&f, 2) } \
     fn main() -> i32 { \
       let k = 40; \
       let f: Box<dyn Fn(i32) -> i32> = Box::new(|x| x + k); \
       apply(&|x| f(x), 0) + go(Box::new(|x| x + k)) - 40 }"
    42;
  expect_run "slabob generic method fail types exit42"
    "@rattle_compat; \
     struct P { bad: i64 } \
     impl P { fn fail<T>(&self, e: i64, x: T) -> T { \
       return x; } } \
     struct V { x: i64, y: i64 } \
     fn main() -> i32 { let p = P { bad: 0 }; \
       let a = p.fail(1, true); \
       let v = p.fail(2, V { x: 40, y: 2 }); \
       if a { return (v.x + v.y) as i32; } return 0; }"
    42;
  expect_run "slabob generic method genimpl option exit42"
    "@rattle_compat; \
     struct Wrap<T> { v: T } \
     impl<T> Wrap<T> { \
       fn id<U>(&self, x: U) -> U { return x; } \
       fn get(&self) -> T { return self.v; } } \
     struct P { bad: i64 } \
     impl P { fn opt<T>(&self, x: Option<T>) -> Option<T> { \
       return x; } } \
     fn main() -> i32 { let w = Wrap<i64> { v: 40 }; \
       let p = P { bad: 0 }; \
       let o = p.opt(Some(2)); \
       match o { Some(v) => return (w.get() + w.id(v)) as i32, \
         None => return 0 } }"
    42;
  expect_sla_error "slabob generic method return-only loud"
    "@rattle_compat; \
     struct P { bad: i64 } \
     impl P { fn make<T>(&self) -> T { return self.bad; } } \
     fn main() -> i32 { let p = P { bad: 42 }; \
       return p.make(); }"
    "cannot infer type argument 'T' for generic method";
  (* slabob r9: [fail<T>(&self, e, x: T) -> T] with an
     argument that does not infer alone ([Vec::new()]):
     [T] binds from the expected type (match sibling arm
     / annotated binding), as in Rust; without an
     expected type it stays loud. *)
  expect_run "slabob generic method fail vecnew expected exit42"
    "@rattle_compat; \
     struct P { bad: i64 } \
     impl P { fn fail<T>(&self, e: i64, x: T) -> T { \
       return x; } } \
     fn pick(p: &P, o: Option<Vec<i64>>) -> Vec<i64> { \
       match o { Some(l) => l, \
         None => p.fail(1, Vec::new()) } } \
     fn main() -> i32 { let p = P { bad: 0 }; \
       let mut v: Vec<i64> = Vec::new(); v.push(42); \
       let a = pick(&p, Some(v)); \
       let b = pick(&p, None); \
       let mut c: Vec<i64> = p.fail(2, Vec::new()); \
       c.push(0); \
       return (a[0] + b.len() as i64 + c[0]) as i32; }"
    42;
  expect_sla_error "slabob generic method fail vecnew noexpected loud"
    "@rattle_compat; \
     struct P { bad: i64 } \
     impl P { fn fail<T>(&self, e: i64, x: T) -> T { \
       return x; } } \
     fn main() -> i32 { let p = P { bad: 0 }; \
       let v = p.fail(1, Vec::new()); return 0; }"
    "cannot infer type argument 'T' for generic method";
  (* slabob R6: u128 is the pair struct now, not a loud
     undeclared type (see the const-eval cases below) *)
  expect_run "slabob u128 param pair struct exit42"
    "@rattle_compat; fn f(x: u128) -> i64 { \
       return (x & 255u128) as i64; } \
     fn main() -> i32 { return f(42u128) as i32; }"
    42;
  expect_run "slabob block comment radix return-arm empty bytes"
    "@rattle_compat; fn f(x: i64) -> i64 {      return match x { /* one */ 1 => 0o52, _ => return 0 }; }      fn main() -> i32 { /* outer /* inner */ still */      let s = b\"\"; return (f(1) + 0b0) as i32; }"
    42;
  (* slabob R7-C: SIMD lane types are modelled by scalar
     fallback; see the R7-C cases at the end *)
  expect_run "slabob simd type param exit42"
    "@rattle_compat; fn f(x: f64x4) -> i64 { \
       return x.to_array()[0] as i64; } \
     fn main() -> i32 { return f(f64x4::splat(42.0)) as i32; }"
    42;
  (* slabob R5-D batch1: block-tail assignment, enum payload
     extended patterns (op @ range, literal, nested @),
     slice rest patterns, const &[u8] byte string. *)
  expect_run "slabob assign block tail exit42"
    "@rattle_compat; fn main() -> i32 { let mut lo = 0; \
     let mut hi = 10; let mut i = 0; \
     while i < 3 { if i < 2 { lo = lo + 1 } \
       else { hi = hi - 1 } i = i + 1; } \
     return (lo + hi + 31) as i32; }"
    42;
  expect_run "slabob enum payload at-range lit nested exit42"
    "@rattle_compat; enum E { Bin(i64, i64), Num(i64) } \
     fn f(e: E) -> i64 { match e { E::Bin(1, x) => x, \
       E::Bin(op @ 2..=5, x) => op + x, E::Num(n) => n, \
       _ => 0 } } \
     fn main() -> i32 { let v = Some(E::Num(2)); \
     let a = match v { Some(x @ E::Num(n)) => n, _ => 0 }; \
     return (f(E::Bin(3, 37)) + a) as i32; }"
    42;
  expect_run "slabob slice rest pattern exit42"
    "@rattle_compat; fn f(s: &[i64]) -> i64 { \
       match s { [a, .., b] => a + b, _ => 0 } } \
     fn g(s: &[i64]) -> i64 { match s { [.., b] => b, \
       _ => 0 } } \
     fn main() -> i32 { let v = [38, 9, 2]; \
     return (f(&v) + g(&v)) as i32; }"
    42;
  expect_run "slabob const byte slice exit42"
    "@rattle_compat; const DATA: &[u8] = b\"\\x28\\x02\\x00\"; \
     fn f(s: &[u8]) -> i64 { return s.len() as i64 \
       + s[0] as i64 + s[1] as i64; } \
     fn main() -> i32 { return (f(DATA) + DATA[1] as i64 \
       - 5) as i32; }"
    42;
  (* slabob R5-D batch2: destructuring parameters, let-else
     with block-tail return, None payload inference from
     later assignments, generic inherent/trait impls. *)
  expect_run "slabob param destructure let-else exit42"
    "@rattle_compat; fn f([a, b, c]: [i64; 3]) -> i64 { \
       return a + b + c; } \
     fn g(x: Option<i64>) -> i64 { \
       let Some(v) = x else { return 2 }; return v; } \
     struct P { n: i64 } \
     impl P { fn add(&self, (a, b): (i64, i64)) -> i64 { \
       return self.n + a + b; } } \
     fn main() -> i32 { let p = P { n: 36 }; \
     return (f([30, 1, 1]) + g(Some(4)) + g(None) \
       + p.add((1, 1)) - 34) as i32; }"
    42;
  expect_run "slabob none inference exit42"
    "@rattle_compat; \
     fn renew(slot: &mut Option<i64>, v: Option<i64>) { \
       *slot = v; } \
     fn main() -> i32 { let mut a = None; let mut b = None; \
     if true { a = Some(40); } renew(&mut b, Some(2)); \
     let x = match a { Some(v) => v, None => 0 }; \
     let y = match b { Some(v) => v, None => 0 }; \
     return (x + y) as i32; }"
    42;
  expect_run "slabob generic impl trait enum exit42"
    "@rattle_compat; trait Get<T> { fn get(&self) -> T; } \
     struct Wrap<T> { v: T } \
     impl<T> Get<T> for Wrap<T> { \
       fn get(&self) -> T { return self.v; } } \
     impl<T> Wrap<T> { fn twice(&self) -> T { \
       return self.v; } } \
     enum E<T> { A(T), B } \
     impl<T> E<T> { fn val(&self) -> i64 { \
       match self { E::A(_) => 2, E::B => 0 } } } \
     fn main() -> i32 { let w = Wrap<i64> { v: 40 }; \
     let e = E<i64>::A(1); \
     return (w.get() + e.val()) as i32; }"
    42;
  (* slabob R5-D batch3: nested derive(Copy) over
     struct/generic fields, array lengths by const name. *)
  expect_run "slabob derive copy nested array len const exit42"
    "@rattle_compat; \
     #[derive(Clone, Copy)] struct Real(pub f64); \
     #[derive(Clone, Copy)] \
     struct V3 { x: Real, y: Real } \
     #[derive(Clone, Copy)] \
     struct Spring { hz: Real, sag: V3 } \
     #[derive(Clone, Copy)] struct Wrap<T> { v: T } \
     #[derive(Clone, Copy)] \
     struct Outer { w: Wrap<i64>, n: i64 } \
     const STACK: usize = 4; \
     const KEPT: usize = STACK - 2; \
     fn main() -> i32 { \
     let s = Spring { hz: Real(38.0), \
       sag: V3 { x: Real(1.0), y: Real(1.0) } }; \
     let o = Outer { w: Wrap<i64> { v: 2 }, n: 1 }; \
     let a: [i64; STACK] = [1, 0, 0, 0]; \
     let b = [1; KEPT]; \
     return (s.hz.0 + s.sag.x.0 + s.sag.y.0) as i32 \
       + (o.w.v + o.n + a[0] + b[0] - 3) as i32; }"
    42;
  (* slabob R6 const-eval wall: const tuple field as array
     length, const fn calls in const context, const-generic
     [first<const N>], u128 pack/message shapes (bob t!/w!/m!).
     Differential probes c1-c11 in r6-probes; Rattle oracle
     limits recorded in the round report. *)
  expect_run "slabob const tuple field array len exit42"
    "@rattle_compat; \
     const S: ([u8; 4], usize) = ([40, 1, 1, 0], 3); \
     fn main() -> i32 { let b: [u8; S.1] = \
       [S.0[0], S.0[1], S.0[2]]; \
       return (b[0] + b[1] + b[2]) as i32; }"
    42;
  expect_run "slabob const fn squeeze first tight exit42"
    "@rattle_compat; \
     const PAIRS: &[u8; 4] = b\"abxy\"; \
     pub const fn squeeze(s: &str) -> ([u8; 256], usize) { \
       let b = s.as_bytes(); \
       assert!(b.len() <= 256); \
       let (mut a, mut n, mut seen) = \
         ([0u8; 256], 0, [false; 256]); \
       while n < b.len() && n < 256 { \
         a[n] = b[n]; seen[b[n] as usize] = true; n += 1; } \
       let mut k = 0; \
       while k < 2 { \
         let (x, y) = (PAIRS[k * 2], PAIRS[k * 2 + 1]); \
         if seen[x as usize] && seen[y as usize] { \
           let mut i = 0; \
           while i < 255 && i + 1 < n \
             && !(a[i] == x && a[i + 1] == y) { i += 1; } \
           let mut to = i; \
           while i < n && i < 256 && to < 256 { \
             a[to] = a[i]; \
             if a[i] == x && i < 255 && i + 1 < n \
               && a[i + 1] == y { \
               a[to] = 128 + k as u8; i += 1; } \
             i += 1; to += 1; } \
           n = to; } \
         k += 1; } \
       (a, n) } \
     pub const fn first<const N: usize>(a: &[u8; 256]) \
       -> [u8; N] { \
       let mut out = [0u8; N]; let mut i = 0; \
       while i < N && i < 256 { out[i] = a[i]; i += 1; } \
       out } \
     struct Tight(pub &'static [u8]); \
     macro_rules! t { ($text:literal) => {{ \
       const S: ([u8; 256], usize) = squeeze($text); \
       const B: [u8; S.1] = first(&S.0); Tight(&B) }}; } \
     fn main() -> i32 { let tight = t!(\"ab\"); \
       return (tight.0.len() as i32 - 1 \
         + tight.0[0] as i32 - 128 + 42); }"
    42;
  expect_run "slabob const fn pack word u128 exit42"
    "@rattle_compat; \
     struct Word(pub u128); \
     pub const fn pack(s: &str) -> u128 { \
       let b = s.as_bytes(); \
       assert!(b.len() <= 16); \
       let (mut v, mut i) = (0u128, 0); \
       while i < b.len() && i < 16 { \
         assert!(b[i] != 0 && b[i] < 128); \
         v |= (b[i] as u128) << (i * 8); i += 1; } \
       v } \
     impl Word { \
       fn len(self) -> usize { \
         16 - (self.0.leading_zeros() >> 3) as usize } \
       fn byte(self, i: usize) -> u8 { \
         (self.0 >> ((i & 15) * 8) as u32 & 255) as u8 } } \
     macro_rules! w { ($text:literal) => {{ \
       const W: u128 = pack($text); Word(W) }}; } \
     fn main() -> i32 { let word = w!(\"*+\"); \
       return (word.byte(0) as i32 - 42 \
         + word.byte(1) as i32 - 43 \
         + word.len() as i32 - 2 + 42); }"
    42;
  expect_run "slabob const fn message packed exit42"
    "@rattle_compat; \
     const ALL: &str = \"xxhello\"; \
     pub const fn message(s: &str) -> u32 { \
       let (all, s) = (ALL.as_bytes(), s.as_bytes()); \
       let (mut i, mut k) = (0, 0); \
       while k < s.len() { \
         if all[i + k] == s[k] { k += 1; } \
         else { (i, k) = (i + 1, 0); } } \
       i as u32 | (k as u32) << 16 } \
     struct Packed(pub u32); \
     macro_rules! m { ($text:literal) => {{ \
       const P: u32 = message($text); Packed(P) }}; } \
     fn main() -> i32 { let packed = m!(\"hello\"); \
       return ((packed.0 & 65535) as i32 - 2 \
         + (packed.0 >> 16) as i32 - 5 + 42); }"
    42;
  expect_run "slabob u128 runtime ops exit42"
    "@rattle_compat; fn main() -> i32 { \
       let a: u128 = 0xffff_ffff_ffff_ffffu128; \
       let b = a + 1u128; let c = b >> 64; \
       let d = c.wrapping_mul(41u128).wrapping_sub(1u128); \
       let e = d & 255u128 | 0u128; \
       let f = if e > 1u128 && e == 40u128 { 40u128 } \
         else { 0u128 }; \
       let g = f.leading_zeros(); \
       let h = (1u128 << 127).trailing_zeros(); \
       return (f as i32 + (g - 120) as i32 \
         + (h - 127) as i32); }"
    42;
  expect_run "slabob const struct rl exit42"
    "@rattle_compat; struct Real(pub f64); \
     pub const fn rl(x: f64) -> Real { Real(x) } \
     const EPS: Real = rl(40.0); \
     fn main() -> i32 { return (EPS.0 + rl(2.0).0) as i32; }"
    42;
  expect_run "slabob r6 match arm assign tuple unit let-else exit42"
    "@rattle_compat; \
     enum Stmt { Assign(String, i32, usize), Other } \
     struct Opts { json: bool, full: bool, n: i32 } \
     fn f(st: &Stmt) -> i32 { \
       let Stmt::Assign(name, e, _) = st else { return 1; }; \
       e + name.len() as i32 } \
     fn g() -> Result<(), i32> { Ok(()) } \
     fn main() -> i32 { \
       let mut o = Opts { json: false, full: false, n: 0 }; \
       let k = 1; \
       match k { 0 => o.json = true, 1 => (o.json, o.full) = (true, true), _ => o.n = 9 } \
       let mut s = 0; \
       for i in (2..6).rev() { if i == 4 { continue; } s += i; } \
       let o2 = Stmt::Other; \
       let s2 = Stmt::Assign(\"abcd\", 20, 0); \
       let r = match g() { Ok(_) => 2, Err(_) => 0 }; \
       let c = 'A' as i32; \
       if o.json && o.full { f(&s2) + f(&o2) + s + r + c - 60 } else { 0 } }"
    42;
  expect_run "slabob r6 closure mut ref tuple param float suffix exit42"
    "@rattle_compat; \
     fn main() -> i32 { \
       let v = vec![1, 2, 3]; \
       let a = v[1] == 2; \
       let pair = (20, 22); let &(x, y) = &pair; \
       let total = x + y; \
       let f = |mut n: i32| -> i32 { n += 1; n }; \
       let d = 0.0f64; \
       if a && d == 0.0 { total + f(0) - 1 } else { 0 } }"
    42;
  (* slabob r7e: Mutex<T> non-scalar elements (bob cli
     Film tuple / render Rows).  The payload rides in a
     generated holder behind Rc::into_raw; guard field,
     index and method access resolve on the payload place,
     try_lock is a real non-blocking acquire returning
     Ok(guard)/Err, into_inner copies the payload out.
     Uninferrable elements and unknown Mutex methods reject
     loudly. *)
  expect_run "slabob mutex tuple element exit42"
    "fn main() -> i32 { \
       let m = Mutex::new((0, 41)); \
       { let g = m.lock(); if g.0 != 0 { return 1; } \
         g.1 = g.1 + 1; } \
       let t = m.into_inner(); return t.1 as i32; }"
    42;
  expect_run "slabob mutex vec element exit42"
    "fn main() -> i32 { \
       let m: Mutex<Vec<i64>> = Mutex::new(Vec::new()); \
       { let g = m.lock(); g.push(42); } \
       let v = m.into_inner(); return v[0] as i32; }"
    42;
  expect_run "slabob mutex string element exit42"
    "fn main() -> i32 { \
       let m = Mutex::new(\"hi\"); \
       { let g = m.lock(); if g.len() != 2 { return 1; } } \
       return (m.into_inner().len() + 40) as i32; }"
    42;
  expect_run "slabob mutex result tuple element exit42"
    "fn main() -> i32 { \
       let m: Mutex<(i64, Result<String, i64>)> = \
         Mutex::new((0, Ok(\"hi\"))); \
       { let g = m.lock(); if g.1.is_err() { return 1; } \
         g.0 = 42; } \
       return m.into_inner().0 as i32; }"
    42;
  expect_run "slabob mutex try_lock ref tuple exit42"
    "fn bump(film: &Mutex<(u64, Result<String, i64>)>) -> i32 { \
       if let Ok(g) = film.try_lock() { \
         if g.1.is_err() { return 1; } \
         g.0 = g.0 + 42; return g.0 as i32; } \
       return 2; } \
     fn main() -> i32 { \
       let film: Mutex<(u64, Result<String, i64>)> = \
         Mutex::new((0, Ok(\"hi\"))); \
       let r = bump(&film); \
       if r != 42 { return r; } \
       return film.into_inner().0 as i32; }"
    42;
  expect_run "slabob mutex try_lock contended exit42"
    "fn main() -> i32 { \
       let m = Mutex::new((40, 2)); \
       { let g = m.lock(); \
         if m.try_lock().is_ok() { return 1; } \
         g.0 = g.0 + g.1; } \
       if let Ok(g) = m.try_lock() { return g.0 as i32; } \
       return 2; }"
    42;
  expect_run "slabob mutex vec of vec element exit42"
    "fn main() -> i32 { \
       let rows: Vec<Vec<i64>> = Vec::new(); \
       let a: Vec<i64> = Vec::new(); a.push(40); rows.push(a); \
       let b: Vec<i64> = Vec::new(); b.push(2); rows.push(b); \
       let m = Mutex::new(rows); \
       { let g = m.lock(); if g.len() != 2 { return 1; } } \
       let out = m.into_inner(); \
       return (out[0][0] + out[1][0]) as i32; }"
    42;
  expect_sla_error "slabob mutex uninferrable element rejected"
    "fn main() -> i32 { let m = Mutex::new(Vec::new()); \
       return 0; }"
    "cannot infer the Mutex element type";
  expect_sla_error "slabob mutex unknown method rejected"
    "fn main() -> i32 { let m = Mutex::new((1, 2)); \
       let x = m.get_mut(); return 0; }"
    "Mutex has no method 'get_mut'";
  expect_sla_error "slabob mutex into_inner through ref rejected"
    "fn take(m: &Mutex<(i64, i64)>) -> i64 { \
       return m.into_inner().0; } \
     fn main() -> i32 { let m = Mutex::new((42, 0)); \
       return take(&m) as i32; }"
    "into_inner through a reference";
  (* slabob r7f: array [.map] with a constructor value
     (bob render.rt:496 [[(b1, from, sides[0], Vec::new()),
     (..)].map(Mutex::new)]).  The map expands to per-element
     applications, so [Mutex::new] sees each tuple literal;
     a [Vec::new()] field takes its element type from a
     later guard assignment/push in the same block
     (cross-use-site inference) or rejects loudly. *)
  expect_run "slabob array map mutex scalar exit42"
    "fn main() -> i32 { \
       let jobs = [40, 2].map(Mutex::new); \
       { let g = jobs[0].lock(); if *g != 40 { return 1; } } \
       let vals = jobs.map(|job| job.into_inner()); \
       return vals[0] as i32 + vals[1] as i32; }"
    42;
  expect_run "slabob array map mutex tuple crossuse exit42"
    "struct Node { v: i64 } \
     fn make() -> Vec<Node> { \
       let v: Vec<Node> = Vec::new(); \
       v.push(Node { v: 21 }); return v; } \
     fn main() -> i32 { \
       let jobs = [(20, Vec::new()), (22, Vec::new())] \
         .map(Mutex::new); \
       { let g = jobs[0].lock(); g.1 = make(); \
         if g.1[0].v != 21 { return 1; } } \
       { let g = jobs[1].lock(); g.1 = make(); \
         if g.1[0].v != 21 { return 2; } } \
       let sides = jobs.map(|job| job.into_inner().0); \
       return sides[0] as i32 + sides[1] as i32; }"
    42;
  expect_run "slabob array map mutex push hint exit42"
    "fn main() -> i32 { \
       let jobs = [(0, Vec::new()), (0, Vec::new())] \
         .map(Mutex::new); \
       { let g = jobs[0].lock(); g.1.push(40); } \
       { let g = jobs[1].lock(); g.1.push(2); } \
       let vals = jobs.map(|job| job.into_inner().1[0]); \
       return vals[0] as i32 + vals[1] as i32; }"
    42;
  expect_run "slabob mutex direct crossuse exit42"
    "struct Node { v: i64 } \
     fn make() -> Vec<Node> { \
       let v: Vec<Node> = Vec::new(); \
       v.push(Node { v: 42 }); return v; } \
     fn main() -> i32 { \
       let m = Mutex::new(Vec::new()); \
       { let g = m.lock(); *g = make(); } \
       return m.into_inner()[0].v as i32; }"
    42;
  expect_run "slabob array map ident and fn name exit42"
    "fn inc(x: i64) -> i64 { return x + 1; } \
     fn main() -> i32 { \
       let t: [i64; 3] = [39, 1, 1]; \
       let a = t.map(|x| x + 0); \
       let b = [0, 0].map(inc); \
       return a[0] as i32 + a[1] as i32 + a[2] as i32 \
         + b[0] as i32; }"
    42;
  expect_run "slabob array map tuple multiuse exit42"
    "fn main() -> i32 { \
       let a = [(40, 0), (2, 0)].map(|t| t.0 + t.1); \
       return a[0] as i32 + a[1] as i32; }"
    42;
  expect_sla_error "slabob array map mutex field uninferrable rejected"
    "fn main() -> i32 { \
       let jobs = [(40, Vec::new()), (2, Vec::new())] \
         .map(Mutex::new); \
       return 0; }"
    "cannot infer the Mutex tuple field 1 type";
  expect_sla_error "slabob array map empty rejected"
    "fn main() -> i32 { let a = [].map(|x| x + 1); return 0; }"
    "cannot infer the array map result element type";
  expect_sla_error "slabob mutex conflicting crossuse rejected"
    "struct Node { v: i64 } \
     fn make() -> Vec<Node> { \
       let v: Vec<Node> = Vec::new(); return v; } \
     fn main() -> i32 { \
       let jobs = [(0, Vec::new()), (0, Vec::new())] \
         .map(Mutex::new); \
       { let g = jobs[0].lock(); g.1 = make(); } \
       { let g = jobs[1].lock(); g.1.push(2); } \
       return 0; }"
    "conflicting cross-use types";
  expect_sla_error "slabob array repeat map impure rejected"
    "fn f() -> i64 { return 40; } \
     fn main() -> i32 { \
       let a = [f(); 2].map(|x| x + 1); return 0; }"
    "array repeat element is not a pure copy";
  expect_sla_error "slabob const assert fails loudly"
    "@rattle_compat; \
     pub const fn pack(s: &str) -> u128 { \
       assert!(s.as_bytes().len() <= 2); 0u128 } \
     fn main() -> i32 { const W: u128 = pack(\"toolong\"); \
       return (W & 255u128) as i32; }"
    "const evaluation panicked";
  (* slabob R7-C: const array lowering, u128 div/rem plus
     checked surface, SIMD lane scalar fallback, lifetime
     impl semantics.  All frontend lowering; the SA backend
     is untouched. *)
  expect_run "slabob r7c const nested array exit42"
    "@rattle_compat; const Y: [[usize; 3]; 2] = \
       [[1, 2, 3], [4, 5, 6]]; \
     fn main() -> i32 { let i = 1usize; \
       return (Y[i][2] + Y[0][2] + 33) as i32; }"
    42;
  expect_run "slabob r7c const tuple str array exit42"
    "@rattle_compat; const M: [(&str, f64, f64); 2] = \
       [(\"a\", 1.0, 2.0), (\"bb\", 3.0, 4.0)]; \
     fn main() -> i32 { return (M[1].0.len() + M[0].1 as usize \
       + 39) as i32; }"
    42;
  expect_run "slabob r7c const struct elem array exit42"
    "@rattle_compat; struct V { x: f64 } \
     const fn vf(x: f64) -> V { V { x } } \
     const A: [V; 3] = [vf(1.0), vf(2.0), vf(39.0)]; \
     fn main() -> i32 { return (A[0].x + A[2].x + 2.0) as i32; }"
    42;
  expect_run "slabob r7c u128 div rem exit42"
    "@rattle_compat; fn main() -> i32 { \
       let a = (1u128 << 100) + 12345u128; \
       let b = (1u128 << 64) + 7u128; \
       return ((a / b) % 1000u128 + (a % b) % 100u128 - 709u128) as i32; }"
    42;
  expect_run "slabob r7c u128 checked exit42"
    "@rattle_compat; fn main() -> i32 { \
       let big: u128 = 340282366920938463463374607431768211455u128; \
       let a: u128 = 1000000u128; let q = match a.checked_div(7u128) { \
         Some(v) => v, None => 0u128 }; \
       let q2 = q % 100u128; let five: u128 = 5u128; let z = match five.checked_div(0u128) { \
         Some(_) => 100u128, None => 0u128 }; \
       let o = match big.checked_add(1u128) { \
         Some(_) => 100u128, None => 0u128 }; \
       return (q2 + z + o - 15u128) as i32; }"
    42;
  expect_run "slabob r7c i128 div rem checked exit42"
    "@rattle_compat; fn main() -> i32 { \
       let a = -100i128; \
       let m = match (-170141183460469231731687303715884105728i128) \
           .checked_div(-1i128) { Some(_) => 100i128, None => 0i128 }; \
       return (0i128 - a / 7i128 - a % 7i128 + m + 26i128) as i32; }"
    42;
  expect_run "slabob r7c const u128 div exit42"
    "@rattle_compat; const Q: u128 = ((1u128 << 90) / 3u128) % 1000u128; \
     fn main() -> i32 { return (Q - 699u128) as i32; }"
    42;
  expect_run "slabob r7c simd f64x4 splat add exit42"
    "@rattle_compat; use std::simd::f64x4; \
     fn main() -> i32 { \
       let v = f64x4::from_array([1.0, 2.0, 3.0, 4.0]) \
         + f64x4::splat(10.0); \
       return (v.to_array()[3] + v.reduce_sum() - 22.0) as i32; }"
    42;
  expect_run "slabob r7c simd swizzle select exit42"
    "@rattle_compat; use std::simd::{f32x8, Select}; \
     fn main() -> i32 { \
       let v = f32x8::from_array([0.0, 1.0, 2.0, 3.0, \
         40.0, 5.0, 6.0, 7.0]); \
       let w = simd_swizzle!(v, [4, 5, 6, 7, 0, 1, 2, 3]); \
       let m = w.simd_gt(f32x8::splat(10.0)); \
       let x = m.select(w, f32x8::splat(2.0)); \
       return (x.to_array()[0] as f64 + x.to_array()[1] as f64) as i32; }"
    42;
  expect_run "slabob r7c simd u8x32 bitmask exit42"
    "@rattle_compat; use std::simd::u8x32; \
     fn main() -> i32 { \
       let mut a = [0u8; 32]; a[0] = 7; a[5] = 7; \
       let v = u8x32::from_array(a); \
       let m = v.simd_eq(u8x32::splat(7)); \
       return (m.to_bitmask() + 9) as i32; }"
    42;
  expect_run "slabob r7c simd u32x8 compound closure exit42"
    "@rattle_compat; use std::simd::{u32x8, f32x8, Select}; \
     fn main() -> i32 { \
       let mut v = u32x8::splat(40); v ^= u32x8::splat(2); \
       let lt = |a: f32x8, b: f32x8| a.simd_lt(b).select(a, b); \
       let x = lt(f32x8::splat(0.0), f32x8::splat(1.0)); \
       return (v.to_array()[0] + x.to_array()[0] as u32) as i32; }"
    42;
  expect_sla_error "slabob r7c simd unknown method loud"
    "@rattle_compat; use std::simd::f64x4; \
     fn main() -> i32 { let v = f64x4::splat(1.0); \
       return v.frobnicate() as i32; }"
    "has no method";
  expect_sla_error "slabob r7c simd swizzle oob loud"
    "@rattle_compat; use std::simd::f32x8; \
     fn main() -> i32 { let v = f32x8::splat(1.0); \
       let w = simd_swizzle!(v, [9]); return w.to_array()[0] as i32; }"
    "out of range";
  expect_run "slabob r7c lifetime generic struct lit exit42"
    "@rattle_compat; struct Near<'a, T> { s: &'a str, v: T } \
     impl<'a, T> Near<'a, T> { fn get(&self) -> usize { self.s.len() } } \
     fn main() -> i32 { let n = Near { s: \"hi\", v: 40 }; \
       return (n.get() + n.v) as i32; }"
    42;
  expect_run "slabob r7c lifetime ref targets exit42"
    "@rattle_compat; struct V3 { x: f64 } \
     trait Piece { fn n(&self) -> i64; } \
     impl<'a> Piece for &'a V3 { fn n(&self) -> i64 { self.x as i64 } } \
     impl<'a> Piece for &'a String { \
       fn n(&self) -> i64 { self.len() as i64 } } \
     impl<'a, 'b> Piece for &'a &'b str { \
       fn n(&self) -> i64 { self.len() as i64 } } \
     fn main() -> i32 { let v = V3 { x: 40.0 }; \
       let s = String::from(\"ab\"); let t = \"c\"; let r = &t; \
       return ((&v).n() + (&s).n() + r.n() - 1) as i32; }"
    42;
  expect_run "slabob r7c lifetime slice span exit42"
    "@rattle_compat; trait Span<T> { fn head(&self) -> i64; } \
     impl<'a, T> Span<T> for &'a [T] { fn head(&self) -> i64 { 41 } } \
     impl<'a> Span<u8> for &'a str { \
       fn head(&self) -> i64 { self.len() as i64 } } \
     fn main() -> i32 { let a = [1i64, 2, 3]; \
       let s: &[i64] = &a; return (s.head() + \"x\".head()) as i32; }"
    42;
  expect_run "slabob r7c lifetime tuple struct derive exit42"
    "@rattle_compat; #[derive(Clone, Copy)] \
     struct Xml<'a>(pub &'a str); \
     impl<'a> Xml<'a> { fn len(&self) -> i64 { self.0.len() as i64 } } \
     fn main() -> i32 { let x = Xml(\"hello\"); let y = x; \
       return (y.len() + x.clone().len() + 32) as i32; }"
    42;
  (* slabob r7 merge: lifetime-only generic application
     [Place<'a>] in a field (bob read.rt Model::links)
     resolves to the plain struct regardless of
     declaration order, and every downgrade/proof-omission
     site warns explicitly (lifetime drop, ensures/ghost
     skip, eprintln stdout, SIMD scalar fallback). *)
  expect_run "slabob r7merge lifetime generic field exit42"
    "@rattle_compat; struct Model<'a> { \
       links: Vec<(usize, Place<'a>)> } \
     #[derive(Clone, Copy)] \
     struct Place<'a> { file: &'a str, id: i64 } \
     fn main() -> i32 { let p: Place<'static> = \
       Place { file: \"x\", id: 40 }; \
       let m = Model { links: Vec::new() }; \
       m.links.push((1, p)); \
       return (m.links[0].1.id + 2) as i32; }"
    42;

  (* slabob r8a io wall: std::io/fs modelling and the
     combinator/inference surface bob's whole program
     needed past cli.rt:439. *)
  expect_run "slabob r8a io file roundtrip exit42"
    "@rattle_compat; use std::io::{Read, Write}; \
     fn opened(path: &str, write: bool) -> std::io::Result<std::fs::File> { \
       std::fs::OpenOptions::new().read(!write).write(write) \
         .create(write).truncate(write).open(path) } \
     fn main() -> i32 { \
       let path = \"/tmp/slabob_r8a_io_test.txt\"; \
       let mut data: Vec<u8> = Vec::new(); \
       data.push(104); data.push(105); data.push(33); \
       let w = opened(path, true) \
         .and_then(|mut f| f.write_all(&data)) \
         .map_err(|e| e.raw_os_error().unwrap_or(0)); \
       let mut back: Vec<u8> = Vec::new(); \
       let r = opened(path, false) \
         .and_then(|mut f| f.read_to_end(&mut back)) \
         .map_err(|e| e.raw_os_error().unwrap_or(0)); \
       return match (w, r) { \
         (Ok(_), Ok(n)) => \
           if n == 3 && back[0] == 104 && back[2] == 33 \
           { 42 } else { 1 }, \
         _ => 2 }; }"
    42;
  (* gapfix-a: inline [mod] + [crate::] path calls and the
     [std::fs::write] free function (RattleDemos 21/24). *)
  expect_run "gapfix-a mod inline crate path exit42"
    "@rattle_compat; \
     mod inner { pub fn v() -> i32 { 42 } } \
     fn main() -> i32 { crate::inner::v() }"
    42;
  expect_run "gapfix-a mod nested struct assoc exit42"
    "@rattle_compat; \
     mod a { pub mod b { pub fn v() -> i32 { 40 } } \
       pub struct S { pub x: i32 } \
       impl S { pub fn two() -> i32 { 2 } } } \
     fn main() -> i32 { crate::a::b::v() + a::S::two() }"
    42;
  expect_sla_error "gapfix-a mod crate path native rejected"
    "mod inner { pub fn v() -> i32 { 42 } } \
     fn main() -> i32 { crate::inner::v() }"
    "cannot be resolved";
  expect_run "gapfix-a fs write free fn exit42"
    "@rattle_compat; \
     fn main() -> i32 { \
       std::fs::write(\"/tmp/gapfix_a_fs_write_test.txt\", \"42\") \
         .unwrap(); \
       let mut data: Vec<u8> = Vec::new(); \
       data.push(52); data.push(50); \
       match std::fs::write(\"/tmp/gapfix_a_fs_write_test.txt\", \
           &data) { Ok(_) => 42, Err(_) => 1 } }"
    42;
  expect_sla_error "gapfix-a fs write native rejected"
    "fn main() -> i32 { \
       std::fs::write(\"/tmp/gapfix_a_fs_write_test.txt\", \"42\") \
         .unwrap(); 42 }"
    "qualified trait call";
  expect_run "slabob r8a io open enoent raw_os_error exit42"
    "@rattle_compat; use std::io::Write; \
     fn main() -> i32 { \
       let _ = std::io::Write::write_all( \
         &mut std::io::stdout(), \"hi\".as_bytes()); \
       return match std::fs::OpenOptions::new().read(true) \
           .open(\"/tmp/slabob_r8a_no_such_file_xyz\") { \
         Ok(_) => 1, \
         Err(e) => match e.raw_os_error() { \
           Some(2) => 42, _ => 3 } }; }"
    42;
  expect_run "slabob r8a result option combinators exit42"
    "@rattle_compat; \
     fn inc(x: i64) -> Result<i64, i64> { Ok(x + 1) } \
     fn main() -> i32 { \
       let r: Result<i64, i64> = Ok(40); \
       let a = r.and_then(inc).map(|x| x + 1) \
         .map_err(|e| e + 100).unwrap_or(0); \
       let o: Option<i64> = Some(1); \
       let b = o.as_ref().map(|x| *x).unwrap_or(0); \
       let mut o2: Option<i64> = Some(0); \
       if let Some(p) = o2.as_mut() { *p = 0; } \
       let c = o2.ok_or(9).unwrap_or(0); \
       let d = o.map_or(0, |x| x - 1); \
       let e = o.and(Some(0)).or(Some(0)).unwrap_or(9); \
       return (a + b + c + d + e - 1) as i32; }"
    42;
  (* GHA fix round 4: pure literal combinator results take
     the i32 default mono registers (ok_or above covers
     ok_or(9); here map/ok_or_else/map_err). *)
  expect_run "slabob r8a combinator literal default i32 exit42"
    "@rattle_compat; \
     fn main() -> i32 { \
       let o: Option<i64> = Some(1); \
       let a = o.map(|x| 40).unwrap_or(0); \
       let b = o.ok_or_else(|| 9).unwrap_or(0); \
       let r: Result<i64, i64> = Ok(1); \
       let c = r.map_err(|e| 9).unwrap_or(0); \
       return a + (b as i32) + (c as i32); }"
    42;
  expect_run "slabob r8a alias mem cell exit42"
    "@rattle_compat; use core::cell::Cell; \
     type Words = Vec<i64>; type Fail = Words; \
     fn main() -> i32 { \
       let mut v: Fail = Vec::new(); v.push(40); \
       let old = std::mem::replace(&mut v, Vec::new()); \
       let mut w: Words = Vec::new(); w.push(1); \
       std::mem::swap(&mut v, &mut w); \
       let taken = std::mem::take(&mut w); \
       let c: Cell<i64> = Cell::new(1); \
       c.set(c.get() + taken.len() as i64); \
       return (old[0] + v[0] + c.take()) as i32; }"
    42;
  expect_run "slabob r8a room expected tuple zip rev exit42"
    "@rattle_compat; \
     trait Put<T> { fn put(&mut self, v: T); } \
     impl<T> Put<T> for Vec<T> { \
       fn put(&mut self, v: T) { self.push(v); } } \
     fn room<T>(n: usize) -> Vec<T> { Vec::new() } \
     fn main() -> i32 { \
       let mut r = room(3); r.put(40); r.put(1); \
       let (mut a, mut b) = (0, 0); (a, b) = (r[0], r[1]); \
       let mut s = 0; \
       for (x, y) in r.iter().zip(r.iter()) { s = s + x - y; } \
       let mut t = 0; \
       for v in r.iter().rev() { t = t + *v; } \
       let m = (1.0, usize::MAX); \
       let u = if m.1 == usize::MAX { 1 } else { 0 }; \
       let mut ls; ls = r; \
       return (a + b + s + t + u + ls.len() as i64 - 43) as i32; }"
    42;
  expect_run "slabob r8a std misc from_utf8 string push exit42"
    "@rattle_compat; \
     fn main() -> i32 { \
       let cores = match std::thread::available_parallelism() { \
         Ok(n) => n.get(), Err(_) => 0 }; \
       let t0 = std::time::Instant::now(); \
       std::thread::sleep(std::time::Duration::from_millis(1)); \
       let ms = t0.elapsed().as_millis(); \
       let mut s = String::new(); s.push('h'); s.push_str(\"i\"); \
       let good = match std::str::from_utf8(s.as_bytes()) { \
         Ok(t) => t.len(), Err(_) => 0 }; \
       let mut bad: Vec<u8> = Vec::new(); bad.push(255); \
       let badn = match std::str::from_utf8(&bad) { \
         Ok(_) => 0, Err(e) => e.valid_up_to() + 1 }; \
       return if cores >= 1 && ms < 60000 && good == 2 && badn == 1 \
         { 42 } else { 1 }; }"
    42;
  expect_run "slabob r8a unit struct value exit42"
    "@rattle_compat; struct Sep; \
     trait Piece { fn val(&self) -> i64; } \
     impl Piece for Sep { fn val(&self) -> i64 { 42 } } \
     fn main() -> i32 { return Sep.val() as i32; }"
    42;

  (* slabob r8c-b: Box aggregate payload (bob Box<Mesh> /
     Box<Expr> / Option<Box<..>>): the payload home is
     inline in the block, field/method/index access
     auto-derefs, clone deep-copies, and a Box argument
     coerces to a borrow parameter. *)
  expect_run "slabob r8cb box aggregate struct exit42"
    "@rattle_compat; \
     struct Mesh { a: i64, b: i64, v: Vec<i64> } \
     impl Mesh { \
       fn total(&self) -> i64 { return self.a + self.b; } \
       fn bump(&mut self) { self.a = self.a + 1; } } \
     fn read(m: &Mesh) -> i64 { return m.total(); } \
     fn main() -> i32 { \
       let mut m = Box::new(Mesh { a: 10, b: 20, v: Vec::new() }); \
       m.v.push(3); m.bump(); \
       let mut c = m.clone(); c.a = 100; c.v.push(9); \
       return if m.a == 11 && c.a == 100 && m.v.len() == 1 \
           && c.v.len() == 2 && m.v[0] == 3 \
           && read(m) == 31 && read(&*m) == 31 \
         { 42 } else { 1 }; }"
    42;
  expect_run "slabob r8cb box recursive enum exit42"
    "@rattle_compat; \
     enum Expr { Num(i64), Neg(Box<Expr>), \
       Bin(Box<Expr>, Box<Expr>) } \
     fn eval(e: &Expr) -> i64 { \
       return match e { \
         Expr::Num(n) => *n, \
         Expr::Neg(x) => 0 - eval(x), \
         Expr::Bin(a, b) => eval(a) + eval(b) }; } \
     fn bx(e: Expr) -> Box<Expr> { return Box::new(e); } \
     fn main() -> i32 { \
       let e = Expr::Bin(bx(Expr::Num(50)), \
         bx(Expr::Neg(bx(Expr::Num(8))))); \
       return eval(&e) as i32; }"
    42;
  expect_run "slabob r8cb box option field tuple exit42"
    "@rattle_compat; \
     struct Mesh { a: i64 } \
     struct Holder { inner: Box<Mesh>, tag: i64 } \
     fn main() -> i32 { \
       let h = Holder { inner: Box::new(Mesh { a: 20 }), tag: 1 }; \
       let o: Option<Box<Mesh>> = Some(Box::new(Mesh { a: 21 })); \
       let t = Box::new((String::from(\"hi\"), 40)); \
       let got = match o { Some(m) => m.a, None => 0 }; \
       return if h.inner.a + got == 41 && t.0.len() == 2 \
           && t.1 == 40 { 42 } else { 1 }; }"
    42;
  expect_run "slabob r8cb box string vec array exit42"
    "@rattle_compat; \
     fn main() -> i32 { \
       let mut w = Box::new(String::from(\"hello\")); \
       let mut v = Box::new(Vec::new()); \
       v.push(20); v.push(22); \
       let arr = Box::new([1, 2, 39]); \
       return if w.len() == 5 && w.as_bytes()[1] == 101 \
           && v.len() == 2 && v[0] + v[1] == 42 \
           && arr[0] + arr[1] + arr[2] == 42 \
         { 42 } else { 1 }; }"
    42;
  (* slabob r8c-b: env::args materialises Vec<String>
     (bob cli run collects it the same way). *)
  expect_run "slabob r8cb env args exit42"
    "@rattle_compat; \
     fn main() -> i32 { \
       let mut args: Vec<String> = Vec::new(); \
       for a in std::env::args() { args.push(a); } \
       return if args.len() >= 1 && args[0].len() > 0 \
         { 42 } else { 1 }; }"
    42;
  (* slabob r8c-b: thread::scope serial downgrade (bob
     render crew shape): spawn_with_stack closures run
     inline, once per requested thread. *)
  expect_run "slabob r8cb thread scope crew exit42"
    "@rattle_compat; \
     fn crew(threads: usize, f: &(dyn Fn() + Sync)) { \
       std::thread::scope(|scope| { \
         for t in 0..threads { \
           scope.spawn_with_stack(1 << 23, move || f()); \
         } \
       }); } \
     fn main() -> i32 { \
       let m = Mutex::new((0, 0)); \
       crew(3, &|| { let g = m.lock(); g.0 = g.0 + 14; }); \
       let v = std::thread::scope(|scope| { \
         scope.spawn(|| {}); 42 }); \
       return if m.into_inner().0 == 42 && v == 42 \
         { 42 } else { 1 }; }"
    42;
  (* slabob r8c-b: fstat/as_raw_fd/cast_unsigned (bob cli
     path_key shape) over the SA sa_fstat extern. *)
  expect_run "slabob r8cb fstat path_key exit42"
    "@rattle_compat; \
     fn opened(how: &std::fs::OpenOptions, path: &str) \
         -> std::io::Result<std::fs::File> { how.open(path) } \
     fn path_key(path: &str) -> u64 { \
       use std::os::{fd::AsRawFd, linux::fstat, \
         unix::fs::OpenOptionsExt}; \
       let mut stat = [0u8; 144]; \
       let there = match opened( \
           std::fs::OpenOptions::new().read(true) \
             .custom_flags(1 << 21), path) { \
         Ok(f) => fstat(f.as_raw_fd().cast_unsigned(), \
           &mut stat) == 0, \
         Err(_) => false }; \
       let name = if there { &stat[..16] } \
         else { path.as_bytes() }; \
       return name.iter().fold(5381, \
         |h: u64, b| h.wrapping_mul(33) ^ (*b as u64)); } \
     fn main() -> i32 { \
       let k = path_key(\"/tmp\"); \
       let bad = path_key(\"/tmp/slabob_r8cb_no_such_xyz\"); \
       let neg: i32 = 0 - 1; \
       return if k != 0 && bad != 0 \
           && neg.cast_unsigned() == 4294967295u32 \
           && (4294967295u32).cast_signed() == neg \
         { 42 } else { 1 }; }"
    42;
  (* slabob r8c-d: AtomicUsize/Ordering slot, Mutex tuple
     guard fields, SIMD max/min/clamp/mask-not, u128
     Strict/bytes/MAX surface. *)
  expect_run "slabob r8cd atomic vec exit42"
    "@rattle_compat; use std::sync::atomic::{AtomicUsize, Ordering}; \
     fn main() -> i32 { \
       let next = AtomicUsize::new(0); \
       let a = next.fetch_add(1, Ordering::Relaxed); \
       let b = next.fetch_add(5, Ordering::Relaxed); \
       let mut v: Vec<AtomicUsize> = Vec::new(); \
       v.push(AtomicUsize::new(10)); \
       v.push(AtomicUsize::new(20)); \
       let s = v[0].load(Ordering::Relaxed) \
         + v[1].fetch_add(2, Ordering::Relaxed); \
       return if a == 0 && b == 1 \
         && next.load(Ordering::Relaxed) == 6 && s == 30 \
         { 42 } else { 1 }; }"
    42;
  expect_run "slabob r8cd mutex tuple guard exit42"
    "@rattle_compat; use std::sync::Mutex; \
     type Film<'a> = (usize, &'a mut Vec<String>, Result<String, i32>); \
     fn bump(film: &Mutex<Film>) -> i32 { \
       if let Ok(mut g) = film.try_lock() { \
         if g.0 == 3 { g.0 = 42; g.1.push(String::from(\"x\")); \
           return g.0 as i32; } } \
       return 0; } \
     fn main() -> i32 { \
       let mut written: Vec<String> = Vec::new(); \
       let film = Mutex::new((3, &mut written, Ok(String::new()))); \
       let r = bump(&film); \
       let inner = film.into_inner(); \
       return if r == 42 && inner.0 == 42 && inner.1.len() == 1 \
         { 42 } else { 1 }; }"
    42;
  expect_run "slabob r8cd simd max min clamp mask-not exit42"
    "@rattle_compat; use std::simd::{f32x8, i32x8, Select}; \
     fn main() -> i32 { \
       let a = f32x8::splat(50.0); \
       let b = a.simd_min(f32x8::splat(42.0)) \
         .simd_max(f32x8::splat(1.0)) \
         .clamp(f32x8::splat(0.0), f32x8::splat(42.0)); \
       let m = !(a.simd_lt(f32x8::splat(2.0))) \
         | a.simd_gt(f32x8::splat(9.0)); \
       let c = m.select(b, f32x8::splat(0.0)).to_array(); \
       let d = i32x8::splat(-42).abs().to_array(); \
       return if c[0] == 42.0 && d[0] == 42 { 42 } else { 1 }; }"
    42;
  expect_run "slabob r8cd u128 strict bytes max exit42"
    "@rattle_compat; \
     trait Strict { fn over(self, other: Self) -> Self; \
       fn modulo(self, other: Self) -> Self; } \
     impl Strict for u128 { \
       fn over(self, other: u128) -> u128 { \
         match self.checked_div(other) { \
           Some(v) => v, None => panic!(\"x\") } } \
       fn modulo(self, other: u128) -> u128 { \
         match self.checked_rem(other) { \
           Some(v) => v, None => panic!(\"x\") } } } \
     fn main() -> i32 { \
       let q: u128 = 84u128; let p: u128 = 2u128; \
       let be = q.to_be_bytes(); \
       let back = u128::from_be_bytes(be); \
       let le = u128::from_le_bytes(q.to_le_bytes()); \
       return if q.over(p) == 42u128 && q.modulo(p) == 0u128 \
         && back == q && le == q && u128::MAX > q \
         && u128::MIN == 0u128 { 42 } else { 1 }; }"
    42;
  expect_panic "slabob r8cd u128 div zero panics"
    "@rattle_compat; fn main() -> i32 { \
       let a: u128 = 1u128; let b: u128 = 0u128; \
       return (a / b) as i32; }"
    101;
  (* slabob r9: an unannotated integer binding infers [i32];
     a tuple literal carrying it where the receiver already
     bound the element type to a [usize]-first tuple coerces
     field by field against the expected tuple struct (bob
     export.rt [movers.put((pi, pivot, base_p, &t.path))]),
     instead of rejecting [__SlaTuple4_i32_...] against
     [__SlaTuple4_u64_...].  A genuinely wrong tuple field
     stays loud. *)
  expect_run "slabob r9 tuple int field expected coercion exit42"
    "@rattle_compat; \
     pub trait Put<T> { fn put(&mut self, x: T); } \
     impl<T> Put<T> for Vec<T> { \
       fn put(&mut self, x: T) { self.push(x); } } \
     struct V3 { x: f64 } struct Moved { q: i32 } \
     type Mover = (usize, V3, V3, Vec<Moved>); \
     fn main() -> i32 { \
       let mut movers: Vec<Mover> = Vec::new(); \
       let mut pi = 40; \
       let pivot = V3 { x: 1.0 }; \
       let base = V3 { x: 2.0 }; \
       let path: Vec<Moved> = Vec::new(); \
       movers.put((pi, pivot, base, path)); \
       pi = pi + 1; \
       return if movers.len() == 1 && movers[0].0 == 40 \
         && pi == 41 { 42 } else { 1 }; }"
    42;
  expect_sla_error "slabob r9 tuple wrong field rejected"
    "@rattle_compat; \
     pub trait Put<T> { fn put(&mut self, x: T); } \
     impl<T> Put<T> for Vec<T> { \
       fn put(&mut self, x: T) { self.push(x); } } \
     fn main() -> i32 { \
       let mut v: Vec<(usize, i32, i32)> = Vec::new(); \
       v.put((true, 1, 2)); return 0; }"
    "argument to generic function";
  (* slabob r9c2 std small surface (bob shapes noted per
     case; r9-next-walls.md conclusions 3-5). *)
  expect_run "slabob r9c2 option is_some_and cloned exit42"
    "@rattle_compat; use std::sync::Arc; \
     struct P { x: i32, y: i32 } \
     fn main() -> i32 { \
       let mut v: Vec<P> = Vec::new(); \
       v.push(P { x: 30, y: 12 }); \
       let a = v.get(0).is_some_and(|p| p.x > 15); \
       let b = v.get(9).is_some_and(|p| p.x > 15); \
       let o: Option<i32> = Some(7); \
       let c = o.is_some_and(|x| x == 7); \
       let cloned = v.get(0).cloned(); \
       let none = v.get(5).cloned(); \
       let mut w: Vec<Arc<P>> = Vec::new(); \
       w.push(Arc::new(P { x: 42, y: 0 })); \
       let q = w.get(0).cloned(); \
       return if a && !b && c && none.is_none() \
         && q.unwrap().x == 42 \
         { cloned.unwrap().x + cloned.unwrap().y } \
         else { 1 }; }"
    42;
  expect_run "slabob r9c2 vec retain closure exit42"
    "@rattle_compat; struct F { tag: i32 } \
     fn is(a: &str, b: &str) -> bool { \
       return a.len() == b.len() && a.starts_with(b); } \
     fn main() -> i32 { \
       let keep = 2; \
       let mut v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); v.push(4); \
       v.retain(|x| *x > keep); \
       let mut fs: Vec<F> = Vec::new(); \
       fs.push(F { tag: 1 }); fs.push(F { tag: 9 }); \
       fs.retain(|f| f.tag > 5); \
       let mut used: Vec<String> = Vec::new(); \
       used.push(String::from(\"keep\")); \
       used.push(String::from(\"drop\")); \
       let name = \"drop\"; \
       used.retain(|u| !is(u, name)); \
       return if v.len() == 2 && v[0] == 3 && v[1] == 4 \
         && fs.len() == 1 && fs[0].tag == 9 \
         && used.len() == 1 { 42 } else { 1 }; }"
    42;
  expect_run "slabob r9c2 map collect exit42"
    "@rattle_compat; \
     fn take(v: &Vec<i32>) -> i32 { return v[0] + v[1]; } \
     fn main() -> i32 { \
       let mut v: Vec<(i32, i32)> = Vec::new(); \
       v.push((1, 20)); v.push((2, 22)); \
       let w: Vec<i32> = v.iter().map(|p| p.1).collect(); \
       let it: Vec<i32> = w.iter().collect(); \
       return if it.len() == 2 { take(&w) } else { 1 }; }"
    42;
  expect_sla_error "slabob r9c2 collect on named vec rejected"
    "@rattle_compat; fn main() -> i32 { \
       let mut v: Vec<i32> = Vec::new(); v.push(1); \
       let w = v.collect(); return w[0]; }"
    "collect on a Vec receiver is only modelled";
  expect_run "slabob r9c2 instant elapsed as_secs_f64 exit42"
    "@rattle_compat; use std::time::Instant; \
     fn main() -> i32 { \
       let t = Instant::now(); \
       let s = t.elapsed().as_secs_f64(); \
       let t2 = std::time::Instant::now(); \
       return if s >= 0.0 && s < 60.0 \
         && t2.elapsed().as_secs_f64() >= 0.0 \
         { 42 } else { 1 }; }"
    42;
  expect_run "slabob r9c2 chunks for head exit42"
    "@rattle_compat; struct V { x: i32 } \
     fn main() -> i32 { \
       let mut v: Vec<u8> = Vec::new(); \
       let mut i = 0; \
       while i < 7 { v.push(i as u8); i = i + 1; } \
       let mut total = 0; let mut n = 0; \
       for ch in v.chunks(3) { \
         total = total + ch.len() as i32 + ch[0] as i32; \
         n = n + 1; } \
       let mut vs: Vec<V> = Vec::new(); \
       vs.push(V { x: 1 }); vs.push(V { x: 2 }); \
       vs.push(V { x: 4 }); \
       for c in vs.chunks(2) { total = total + c[0].x; } \
       let empty: Vec<u8> = Vec::new(); \
       for c in empty.chunks(4) { n = n + 100; } \
       return if n == 3 && total == 16 + 1 + 4 \
         { 42 } else { total }; }"
    42;
  expect_run "slabob r9c2 copy_from_slice exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut a = [0u8; 4]; \
       if let Some(to) = a.get_mut(0..4) { \
         to.copy_from_slice(&[10u8, 20u8, 30u8, 40u8]); }; \
       let mut c = [0f32; 2]; \
       c.copy_from_slice(&[1.5f32, 2.5f32]); \
       let mut d = [0u8; 32]; \
       let src = [7u8; 32]; \
       if let Some(b) = src.get(0..32) { \
         d.copy_from_slice(b); }; \
       return if a[0] == 10 && a[3] == 40 && c[1] == 2.5 \
         && d[31] == 7 { 42 } else { 1 }; }"
    42;
  expect_panic "slabob r9c2 copy_from_slice len mismatch panics"
    "@rattle_compat; fn main() -> i32 { \
       let mut a = [0u8; 3]; \
       a.copy_from_slice(&[1u8, 2u8]); return 42; }"
    32;
  expect_run "slabob r9c2 binary_search exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut v: Vec<u64> = Vec::new(); \
       v.push(3); v.push(9); v.push(27); \
       let k: u64 = 9; let k10: u64 = 10; \
       let mut score = 0; \
       match v.binary_search(&k) { \
         Ok(i) => { score = score + i as i32; }, \
         Err(_) => { score = score + 100; } }; \
       match v.binary_search(&k10) { \
         Ok(_) => { score = score + 100; }, \
         Err(i) => { score = score + i as i32 * 10; } }; \
       let a = [3i32, 9i32, 27i32]; \
       let ka = 10; \
       match a.binary_search(&ka) { \
         Ok(_) => { score = score + 100; }, \
         Err(i) => { score = score + i as i32; } }; \
       return if v.binary_search(&k).is_ok() \
         && v.binary_search(&k10).is_err() && score == 23 \
         { 42 } else { score }; }"
    42;
  expect_run "slabob r9c2 into_bytes to_vec starts_with exit42"
    "@rattle_compat; \
     fn kind(w: &str) -> bool { \
       return w.starts_with(\"walk\"); } \
     fn main() -> i32 { \
       let s = String::from(\"hi!\"); \
       let b = s.into_bytes(); \
       let mut v: Vec<i32> = Vec::new(); \
       v.push(5); v.push(37); v.push(9); \
       let w = v.get(1..).unwrap_or(&[]).to_vec(); \
       let mut total = 0; \
       for c in v.chunks(2) { \
         let t = c.to_vec(); \
         total = total + t.len() as i32; } \
       let mut d: Vec<u8> = Vec::new(); \
       d.push(137); d.push(80); d.push(78); d.push(71); \
       return if b.len() == 3 && b[0] == 104 && b[2] == 33 \
         && w.len() == 2 && w[0] + w[1] == 46 && total == 3 \
         && kind(\"walking\") && !kind(\"run\") \
         && d.starts_with(b\"\\x89PNG\") \
         && !d.starts_with(b\"solid\") { 42 } else { 1 }; }"
    42;
  expect_run "slabob r9c2 as_flattened exit42"
    "@rattle_compat; \
     fn total(v: &[u32]) -> i32 { \
       let mut s = 0; \
       for k in v { s = s + *k as i32; } return s; } \
     fn main() -> i32 { \
       let mut ts: Vec<[u32; 3]> = Vec::new(); \
       ts.push([10, 20, 12]); ts.push([1, 2, 3]); \
       let f = ts.as_flattened(); \
       return if f.len() == 6 && f[4] == 2 \
         && total(ts.as_flattened()) == 48 \
         { 42 } else { total(f) }; }"
    42;
  expect_run "slabob r9c2 is_ascii_digit exit42"
    "@rattle_compat; fn main() -> i32 { \
       let name = \"abc123\"; \
       let b = name.as_bytes(); \
       let mut n = 0; let mut i = 0; \
       while i < b.len() { \
         if b[i].is_ascii_digit() { n = n + 1; }; \
         i = i + 1; } \
       let d: u8 = 53; let e: u8 = 65; \
       let first = b.get(3).filter(|x| x.is_ascii_digit()); \
       return if n == 3 && d.is_ascii_digit() \
         && !e.is_ascii_digit() && first.is_some() \
         { 42 } else { n }; }"
    42;
  let warns_of src =
    ignore (Sla_frontend.compile_to_sa src);
    List.map snd (Sla_error.warnings ())
  in
  let has_warn src needle =
    List.exists
      (fun msg ->
         let rec contains i =
           i + String.length needle <= String.length msg
           && (String.sub msg i (String.length needle) = needle
               || contains (i + 1))
         in
         contains 0)
      (warns_of src)
  in
  check "slabob r9d nested plain capture warn"
    (has_warn
       "@rattle_compat; \
        fn apply(f: &dyn Fn(i64) -> i64, x: i64) -> i64 { \
          return f(x); } \
        fn main() -> i32 { let k = 1; \
          let holds = |x: i64| x + k; \
          return apply(&|x: i64| holds(x), 40) as i32; }"
       "captures plain closure 'holds'");
  check "slabob r7merge lifetime drop warns"
    (has_warn
       "@rattle_compat; struct P<'a> { s: &'a str } \
        fn main() -> i32 { return 42; }"
       "lifetime 'a is dropped");
  check "slabob r7merge ensures ghost warn"
    (has_warn
       "@rattle_compat; ghost { fn lemma() {} } \
        fn f(x: i64) -> i64 ensures { x > 0 } { return x; } \
        fn main() -> i32 { return f(42) as i32; }"
       "ensures contract clause is skipped"
     && has_warn
          "@rattle_compat; ghost { fn lemma() {} } \
           fn main() -> i32 { return 42; }"
          "ghost block is skipped");
  check "slabob r8cb env args warn"
    (has_warn
       "@rattle_compat; fn main() -> i32 { \
          let a = std::env::args(); return a.len() as i32; }"
       "std::env::args is materialised as a Vec<String>");
  check "slabob r8cb thread scope serial warn"
    (has_warn
       "@rattle_compat; fn main() -> i32 { \
          std::thread::scope(|scope| { \
            scope.spawn_with_stack(8192, move || {}); }); \
          return 42; }"
       "std::thread::scope is downgraded to serial");
  check "slabob r8cd atomic race warn"
    (has_warn
       "@rattle_compat; use std::sync::atomic::{AtomicUsize, Ordering}; \
        fn main() -> i32 { let n = AtomicUsize::new(0); \
          return n.fetch_add(1, Ordering::Relaxed) as i32; }"
       "races and fetch_add can lose");
  check "slabob r7merge eprintln simd warn"
    (has_warn
       "@rattle_compat; fn main() -> i32 { \
          eprintln!(\"hi\"); return 42; }"
       "eprintln writes to stdout"
     && has_warn
          "@rattle_compat; use std::simd::f64x4; \
           fn main() -> i32 { let v = f64x4::splat(1.0); \
             return v.to_array()[0] as i32; }"
          "scalar fallback");
  (* slabob r9b: iterator any/all/position terminals,
     range receivers, enumerate/zip follow-ons, and for-head
     adaptor combinations.  Expected values are the Rattle
     oracle's (short-circuit counts, position index in
     iteration order, empty any=false / all=true). *)
  expect_run "slabob r9b iter any all position exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       let mut calls = 0; \
       if !v.iter().any(|x| { calls = calls + 1; *x == 2 }) \
         { return 1; } \
       if calls != 2 { return 2; } \
       calls = 0; \
       if v.iter().all(|x| { calls = calls + 1; *x < 2 }) \
         { return 3; } \
       if calls != 2 { return 4; } \
       if v.iter().position(|x| *x == 3).unwrap_or(9) != 2 \
         { return 5; } \
       if v.iter().position(|x| *x == 9).is_some() { return 6; } \
       if v.iter().skip(1).position(|x| *x == 3).unwrap_or(9) != 1 \
         { return 7; } \
       if v.iter().skip(9).any(|x| *x > 0) { return 8; } \
       if !v.iter().skip(9).all(|x| *x > 0) { return 9; } \
       return 42; }"
    42;
  expect_run "slabob r9b range any all fold filter count exit42"
    "@rattle_compat; fn main() -> i32 { \
       if !(0..3).any(|k| k == 2) { return 1; } \
       if !(0..3).all(|k| k < 3) { return 2; } \
       if (0..4).fold(0, |a, k| a + k) != 6 { return 3; } \
       if (0..5).filter(|k| *k % 2 == 0).count() != 3 \
         { return 4; } \
       if (2..2).any(|k| k == 2) { return 5; } \
       return 42; }"
    42;
  expect_run "slabob r9b enumerate zip any all exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut v: Vec<i32> = Vec::new(); \
       v.push(5); v.push(6); v.push(7); \
       let mut w: Vec<i32> = Vec::new(); \
       w.push(5); w.push(6); \
       if !v.iter().enumerate().any(|(i, x)| i == 1 && *x == 6) \
         { return 1; } \
       if !v.iter().zip(w.iter()).all(|(a, b)| *a == *b) \
         { return 2; } \
       if v.iter().zip(w.iter()).position(|(a, b)| *a != *b) \
            .is_some() { return 3; } \
       return 42; }"
    42;
  expect_run "slabob r9b for adaptor combos exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       let mut w: Vec<i32> = Vec::new(); \
       w.push(10); w.push(20); \
       for x in v.iter_mut().skip(1) { *x = *x + 10; } \
       let mut s = 0; \
       for x in v.iter() { s = s + *x; } \
       if s != 26 { return 1; } \
       let mut t = 0; \
       for x in v.iter().chain(w.iter()).step_by(2) \
         { t = t + *x; } \
       if t != 34 { return 2; } \
       let even = true; \
       let mut u = 0; \
       for x in v.iter().filter(|_| even) { u = u + *x; } \
       if u != 26 { return 3; } \
       let mut z = 0; \
       for (a, b) in v.iter().zip(w.iter()).take(1) \
         { z = z + *a + *b; } \
       if z != 11 { return 4; } \
       let mut q = 0; \
       for (k, x) in v.iter().chain(w.iter()).enumerate() \
         { q = q + k as i32 + *x; } \
       if q != 66 { return 5; } \
       let mut r = 0; \
       for x in v.iter().take(2) { r = r + *x; } \
       if r != 13 { return 6; } \
       return 42; }"
    42;
  check "slabob r9b iter_mut materialise warn"
    (has_warn
       "@rattle_compat; fn main() -> i32 { \
          let mut v: Vec<i32> = Vec::new(); v.push(1); \
          let mut s = 0; \
          for (i, x) in v.iter_mut().enumerate().skip(0) \
            { s = s + i as i32 + *x; } \
          return s; }"
       "materialises");
  check "slabob r9c2 as_flattened copy warn"
    (has_warn
       "@rattle_compat; fn main() -> i32 { \
          let mut ts: Vec<[u32; 3]> = Vec::new(); \
          ts.push([1, 2, 3]); \
          return ts.as_flattened().len() as i32; }"
       "as_flattened materialises a packed copy");
  (* slabob r9e: under [@rattle_compat;] a prefix unary
     binds tighter than [as] (Rust precedence): bob mesh.rt
     [rings.put((base, !point as u32))] is [(!point) as u32],
     not [!(point as u32)] whose inferred [i1] rejected the
     tuple against [__SlaPair2_u32_u32].  The same grouping
     covers deref/neg casts and nested [!*p as u32];
     a parenthesised inner cast keeps its own [as]. *)
  expect_run "slabob r9e not-cast tuple put exit42"
    "@rattle_compat; \
     pub trait Put<T> { fn put(&mut self, x: T); } \
     impl<T> Put<T> for Vec<T> { \
       fn put(&mut self, x: T) { self.push(x); } } \
     fn main() -> i32 { \
       let mut rings: Vec<(u32, u32)> = Vec::new(); \
       let point = false; \
       let base: u32 = 40; \
       rings.put((base, !point as u32)); \
       let last = true; \
       let m: u32 = !last as u32; \
       return (rings[0].0 + rings[0].1 + m) as i32 + 1; }"
    42;
  expect_run "slabob r9e unary cast precedence exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut v: Vec<u32> = Vec::new(); \
       v.push(30); v.push(10); \
       let mut s = 0; \
       for k in &v { s = s + *k as i32; } \
       let flag = false; \
       let pf = &flag; \
       let n = !*pf as u32; \
       let w: i32 = 40; \
       let neg = -w as i64; \
       let z = !(-2 as i32); \
       return s + n as i32 + z + (neg + 40) as i32; }"
    42;
  (* Plain SLA keeps the historical grouping: without
     [@rattle_compat;] the operand postfix chain still
     swallows the cast, so the value stays [i1]. *)
  expect_sla_error "slabob r9e plain sla cast grouping kept"
    "fn main() -> i32 { \
       let m: u32 = !true as u32; return m as i32; }"
    "i1";
  (* slabob r9j: builtin container turbofish assoc call
     ([Vec::<u8>::new()], bob render.rt:5394) names its
     element type in the encoded qualifier, and
     [try_reserve_exact] on the temporary really reserves
     (bounded to a 32MiB buffer: at the 8-byte slot
     stride bob's [1 << 26] [u8] reservation would exceed
     the SA heap arena) and yields [Ok(())].  The exact
     forms grow to exactly len+additional below the
     bound, [capacity()] reports the honest buffer, and
     pushes grow on demand past a capped reservation. *)
  expect_run "slabob r9j turbofish try_reserve_exact exit42"
    "@rattle_compat; fn main() -> i32 { \
       let _ = Vec::<u8>::new().try_reserve_exact(1 << 26); \
       let mut v = Vec::<i32>::new(); \
       v.push(40); v.push(2); \
       let mut w: Vec<u8> = Vec::new(); \
       w.reserve_exact(10); \
       if w.capacity() != 10 { return 1; } \
       let r = w.try_reserve_exact(20); \
       if r.is_err() { return 2; } \
       if w.capacity() != 20 { return 3; } \
       w.push(7); \
       if w[0] != 7 { return 4; } \
       let b = Box::<i32>::new(41); \
       let mut big: Vec<u8> = Vec::new(); \
       let r2 = big.try_reserve_exact(1 << 26); \
       if r2.is_err() { return 5; } \
       if big.capacity() != 4194304 { return 6; } \
       big.push(9); \
       if big[0] != 9 { return 7; } \
       return v[0] + v[1] + *b - 41; }"
    42;
  check "slabob r9j try_reserve_exact warn"
    (has_warn
       "@rattle_compat; fn main() -> i32 { \
          let _ = Vec::<u8>::new().try_reserve_exact(4); \
          return 0; }"
       "bounded to a 32MiB buffer");
  (* A turbofish element type disagreeing with the
     annotated binding stays loud, an unknown turbofish
     member stays loud, and plain SLA keeps
     [try_reserve_exact] outside its Vec surface. *)
  expect_sla_error "slabob r9j turbofish mismatch loud"
    "@rattle_compat; fn main() -> i32 { \
       let v: Vec<i32> = Vec::<u8>::new(); \
       return v.len() as i32; }"
    "turbofish";
  expect_sla_error "slabob r9j turbofish unknown member loud"
    "@rattle_compat; fn main() -> i32 { \
       let v = Vec::<u8>::bogus(); return 0; }"
    "no associated function 'bogus'";
  expect_sla_error "slabob r9j plain try_reserve_exact loud"
    "fn main() -> i32 { \
       let mut v: Vec<u8> = Vec::new(); \
       let _ = v.try_reserve_exact(4); return 0; }"
    "try_reserve_exact";
  (* slabob r9l: [get_mut(i)] is [Option<&mut T>] (bob
     render/draw.rt:618 [while let (Some(l), true) =
     (out.get_mut(j), ..)] then [l.put(i)] through the
     [Put] trait's [&mut self] on [Vec<T>]).  The payload
     was typed [Option<&T>], so trait dispatch rejected
     the mutable place as a [&Vec] receiver; the
     extraction match also released the borrowed pointee
     buffer.  Writes land in the receiver bands. *)
  expect_run "slabob r9l get_mut trait put exit42"
    "@rattle_compat; \
     pub trait Put<T> { fn put(&mut self, x: T); } \
     impl<T> Put<T> for Vec<T> { \
       fn put(&mut self, x: T) { self.push(x); } } \
     fn main() -> i32 { \
       let mut out: Vec<Vec<i32>> = Vec::new(); \
       out.put(Vec::new()); out.put(Vec::new()); \
       out.put(Vec::new()); \
       let mut j = 0; \
       while let (Some(l), true) = (out.get_mut(j), j < 3) { \
         l.put(10 + j as i32); j = j + 1; } \
       if out[0].len() != 1 || out[1].len() != 1 \
          || out[2].len() != 1 { return 1; } \
       return out[0][0] + out[1][0] + out[2][0] - 33 + 42; }"
    42;
  check "slabob r9l get_mut downgrade warn"
    (has_warn
       "@rattle_compat; \
        pub trait Put<T> { fn put(&mut self, x: T); } \
        impl<T> Put<T> for Vec<T> { \
          fn put(&mut self, x: T) { self.push(x); } } \
        fn main() -> i32 { \
          let mut out: Vec<Vec<i32>> = Vec::new(); \
          out.put(Vec::new()); \
          let mut j = 0; \
          while let (Some(l), true) = \
              (out.get_mut(j), j < 1) { \
            l.put(1); j = j + 1; } \
          return out[0].len() as i32; }"
       "&mut branch result is downgraded");
  (* The readonly [get] binder is a true [&Vec]: the
     [&mut self] trait method stays loud there. *)
  expect_sla_error "slabob r9l readonly get put loud"
    "@rattle_compat; \
     pub trait Put<T> { fn put(&mut self, x: T); } \
     impl<T> Put<T> for Vec<T> { \
       fn put(&mut self, x: T) { self.push(x); } } \
     fn main() -> i32 { \
       let mut out: Vec<Vec<i32>> = Vec::new(); \
       out.put(Vec::new()); \
       if let Some(l) = out.get(0) { l.put(1); } \
       return 0; }"
    "cannot borrow a &Vec receiver as &mut";
  expect_run "slabob r9l get_mut scalar write exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); \
       let mut j = 0; \
       while let (Some(x), true) = (v.get_mut(j), j < 2) { \
         *x = *x + 10; j = j + 1; } \
       return v[0] + v[1] - 23 + 42; }"
    42;
  (* slabob r9m: try_into target binding.  Bob draw.rt:899
     [if let Ok(a) = to.try_into() { self.near(.., a, ..) }]
     with [to] a [chunks_exact_mut] view: the [Ok] binder's
     use against [near]'s [&mut Near] parameter binds the
     target, the chunk iterator types the source view, and
     the length check runs at runtime.  The same binding
     from an annotation, a turbofish, a return/argument
     [Result] type, [unwrap], and a let-bound result's
     later match; integer conversions range-check. *)
  expect_run "slabob r9m try_into binder use exit42"
    "@rattle_compat; \
     type Near = [f32; 4]; \
     fn near(a: &mut Near) { a[1] = 12.0f32; } \
     fn main() -> i32 { \
       let mut row: Vec<f32> = Vec::new(); \
       row.push(1.0f32); row.push(2.0f32); \
       row.push(3.0f32); row.push(4.0f32); \
       let to = row.span_mut(0, 4); \
       if let Ok(a) = to.try_into() { \
         near(a); return row[1] as i32 + 30; } \
       return 0; }"
    42;
  check "slabob r9m try_into downgrade warn"
    (has_warn
       "@rattle_compat; \
        fn take(a: &mut [i64; 4]) -> i64 { return a[0]; } \
        fn main() -> i32 { \
          let mut row: Vec<i64> = Vec::new(); \
          row.push(42); row.push(0); row.push(0); row.push(0); \
          let to = row.span_mut(0, 4); \
          if let Ok(a) = to.try_into() { \
            return take(a) as i32; } \
          return 0; }"
       "try_into &mut payload is downgraded");
  expect_run "slabob r9m try_into short slice err exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut arr: [i64; 4] = [1, 2, 3, 4]; \
       let s = arr.span_mut(0, 3); \
       let r: Result<&mut [i64; 4], TryFromSliceError> = \
         s.try_into(); \
       match r { Ok(a) => a[0] as i32, Err(_) => 42 } }"
    42;
  expect_run "slabob r9m try_into let bound match exit42"
    "@rattle_compat; \
     fn take(a: &mut [i64; 4]) -> i64 { return a[2]; } \
     fn main() -> i32 { \
       let mut arr: [i64; 4] = [1, 2, 12, 4]; \
       let to = arr.span_mut(0, 4); \
       let r = to.try_into(); \
       if let Ok(a) = r { return (take(a) + 30) as i32; } \
       return 0; }"
    42;
  expect_run "slabob r9m try_into readonly binder exit42"
    "@rattle_compat; \
     fn take(a: &[i64; 4]) -> i64 { return a[3]; } \
     fn main() -> i32 { \
       let arr: [i64; 4] = [1, 2, 3, 34]; \
       let s: &[i64] = &arr[..]; \
       if let Ok(a) = s.try_into() { \
         return (take(a) + 8) as i32; } \
       return 0; }"
    42;
  expect_run "slabob r9m try_into int range exit42"
    "fn conv(v: i64) -> Result<u8, TryFromIntError> { \
       return v.try_into(); } \
     fn take(r: Result<u8, TryFromIntError>) -> i32 { \
       match r { Ok(x) => x as i32, Err(_) => 42 } } \
     fn main() -> i32 { \
       if take(conv(-1)) != 42 { return 1; } \
       if take(conv(300)) != 42 { return 2; } \
       return take(conv(42)); }"
    42;
  expect_run "slabob r9m try_into turbofish unwrap exit42"
    "fn main() -> i32 { \
       let v: i64 = 40; \
       return v.try_into::<u8>().unwrap() as i32 + 2; }"
    42;
  expect_run "slabob r9m try_into user method exit42"
    "@rattle_compat; \
     struct Wrap { v: i64 } \
     impl Wrap { fn try_into(&self) -> i64 { \
       return self.v + 2; } } \
     fn main() -> i32 { \
       let w = Wrap { v: 40 }; \
       return w.try_into() as i32; }"
    42;
  expect_sla_error "slabob r9m try_into readonly upgrade loud"
    "@rattle_compat; fn main() -> i32 { \
       let arr: [i64; 4] = [1, 2, 3, 4]; \
       let s: &[i64] = &arr[..]; \
       let r: Result<&mut [i64; 4], TryFromSliceError> = \
         s.try_into(); \
       match r { Ok(a) => a[0] as i32, Err(_) => 0 } }"
    "try_into cannot upgrade a readonly source";
  expect_sla_error "slabob r9m try_into native mut freeze loud"
    "fn take(s: &mut [i64]) -> i32 { \
       let r: Result<&mut [i64; 4], TryFromSliceError> = \
         s.try_into(); \
       match r { Ok(a) => a[0] as i32, Err(_) => 0 } } \
     fn main() -> i32 { return 0; }"
    "&mut try_into payload is frozen";
  expect_sla_error "slabob r9m try_into unbound target loud"
    "@rattle_compat; fn main() -> i32 { \
       let arr: [i64; 4] = [1, 2, 3, 4]; \
       let s: &[i64] = &arr[..]; \
       if let Ok(a) = s.try_into() { return a[3] as i32; } \
       return 0; }"
    "cannot infer the try_into target type";
  (* slabob r9n: first_chunk/last_chunk length binding.
     Bob uv.rt:252 [if let Some(x) = b.get(from / 8..)
     .and_then(|x| x.first_chunk())] then
     [u64::from_le_bytes] of [x]: the [Some] binder's use
     binds [N = 8] through the [and_then] closure, whose
     expected [Option] type now propagates.  The same
     binding from an annotation, a const turbofish, a
     let-bound result's later match, and [last_chunk]'s
     tail view; a short slice is [None] at runtime. *)
  expect_run "slabob r9n first_chunk binder use exit42"
    "@rattle_compat; fn main() -> i32 { \
       let b: [u8; 10] = [0, 0, 42, 0, 0, 0, 0, 0, 0, 0]; \
       let s: &[u8] = &b[..]; \
       if let Some(x) = s.get(2..).and_then(|x| x.first_chunk()) { \
         return u64::from_le_bytes(*x) as i32; } \
       return 0; }"
    42;
  expect_run "slabob r9n first_chunk annotation short exit42"
    "@rattle_compat; fn main() -> i32 { \
       let b: [u8; 3] = [1, 2, 3]; \
       let s: &[u8] = &b[..]; \
       let c: Option<&[u8; 8]> = s.first_chunk(); \
       match c { Some(x) => x[0] as i32, None => 42 } }"
    42;
  expect_run "slabob r9n last_chunk turbofish exit42"
    "@rattle_compat; fn main() -> i32 { \
       let v: Vec<i64> = Vec::new(); \
       let mut w = v; w.push(1); w.push(2); w.push(40); \
       match w.last_chunk::<2>() { \
         Some(x) => (x[0] + x[1]) as i32, None => 0 } }"
    42;
  expect_run "slabob r9n first_chunk let bound match exit42"
    "@rattle_compat; fn main() -> i32 { \
       let b: [u8; 8] = [42, 0, 0, 0, 0, 0, 0, 0]; \
       let s: &[u8] = &b[..]; \
       let r = s.first_chunk(); \
       if let Some(x) = r { \
         return u64::from_le_bytes(*x) as i32; } \
       return 0; }"
    42;
  expect_run "slabob r9n first_chunk mut write exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut arr: [i64; 4] = [1, 2, 3, 4]; \
       match arr.first_chunk_mut::<2>() { \
         Some(x) => { x[1] = 41; }, None => {} } \
       return (arr[0] + arr[1]) as i32; }"
    42;
  check "slabob r9n first_chunk mut downgrade warn"
    (has_warn
       "@rattle_compat; fn main() -> i32 { \
          let mut arr: [i64; 4] = [42, 0, 0, 0]; \
          match arr.first_chunk_mut::<2>() { \
            Some(x) => x[0] as i32, None => 0 } }"
       "first_chunk_mut &mut payload is downgraded");
  expect_sla_error "slabob r9n first_chunk unbound length loud"
    "@rattle_compat; fn main() -> i32 { \
       let b: [u8; 8] = [42, 0, 0, 0, 0, 0, 0, 0]; \
       let s: &[u8] = &b[..]; \
       if let Some(x) = s.first_chunk() { return x[0] as i32; } \
       return 0; }"
    "cannot infer the first_chunk length";
  expect_sla_error "slabob r9n first_chunk readonly mut loud"
    "@rattle_compat; fn main() -> i32 { \
       let b: [u8; 8] = [42, 0, 0, 0, 0, 0, 0, 0]; \
       let s: &[u8] = &b[..]; \
       match s.first_chunk_mut::<2>() { \
         Some(x) => x[0] as i32, None => 0 } }"
    "cannot upgrade a readonly receiver";
  expect_sla_error "slabob r9n first_chunk native mut freeze loud"
    "fn main() -> i32 { \
       let mut arr: [i64; 4] = [42, 0, 0, 0]; \
       match arr.first_chunk_mut::<2>() { \
         Some(x) => x[0] as i32, None => 0 } }"
    "&mut first_chunk_mut payload is frozen";
  expect_run "slabob r9n int bytes roundtrip exit42"
    "@rattle_compat; fn main() -> i32 { \
       let v: u64 = 42; \
       let b = v.to_le_bytes(); \
       let w = u32::from_be_bytes([0, 0, 0, 42]); \
       return (u64::from_le_bytes(b) + w as u64 - 42) as i32; }"
    42;
  expect_sla_error "slabob r9n and_then unbound result loud"
    "@rattle_compat; fn main() -> i32 { \
       let b: [u8; 8] = [42, 0, 0, 0, 0, 0, 0, 0]; \
       let s: &[u8] = &b[..]; \
       let o = s.get(0..).and_then(|x| x.first_chunk()); \
       match o { Some(x) => x[0] as i32, None => 0 } }"
    "cannot infer the Option.and_then result type";
  (* slabob r9n Vec<&T> borrowed-element container (bob
     cli.rt:698 Vec<&Mesh> family): ptr slots, pointee never
     dropped by the container, lifetime downgrade warning
     at the store site; &mut storage stays frozen. *)
  expect_run "slabob r9n vec ref push iter param exit42"
    "@rattle_compat; struct Mesh { v: i32 } \
     fn total(all: &Vec<&Mesh>) -> i32 { \
       let mut s = 0; \
       for m in all.iter() { s += m.v; } s } \
     fn main() -> i32 { \
       let a = Mesh { v: 10 }; let b = Mesh { v: 32 }; \
       let mut all: Vec<&Mesh> = Vec::new(); \
       all.push(&a); all.push(&b); \
       if all.len() != 2 { return 1; } total(&all) }"
    42;
  expect_run "slabob r9n vec ref str uses paths exit42"
    "@rattle_compat; \
     fn is(a: &str, b: &str) -> bool { str_eq(a, b) } \
     fn uses(all: &mut Vec<&'static str>, name: &'static str) { \
       if !all.iter().any(|x| is(x, name)) { all.push(name); } } \
     fn main() -> i32 { \
       let mut ext: Vec<&'static str> = Vec::new(); \
       uses(&mut ext, \"aa\"); uses(&mut ext, \"bb\"); \
       uses(&mut ext, \"aa\"); \
       if ext.len() != 2 { return 1; } \
       let mut paths: Vec<&str> = Vec::new(); \
       let g = \"hello\"; \
       for i in 1..6 { \
         let p = g.get(..i).unwrap_or(\"\"); \
         if !paths.iter().any(|q| is(q, p)) { paths.push(p); } } \
       let mut s = 0; \
       for (j, q) in paths.iter().enumerate() { s += q.len() + j; } \
       if s != 25 { return 2; } \
       if !str_eq(ext[0], \"aa\") { return 3; } \
       let last = ext.pop().unwrap(); \
       if !str_eq(last, \"bb\") || ext.len() != 1 { return 4; } 42 }"
    42;
  expect_run "slabob r9n vec ref face twin clone remove exit42"
    "@rattle_compat; struct Poly { v: i32, w: i32 } \
     fn face(crossing: &Vec<&Poly>, caps: &mut Vec<&Poly>) -> i32 { \
       let mut s = 0; \
       for q in crossing { s += q.v; caps.push(*q); } s } \
     fn twin(known: &Vec<&Poly>, m: &Poly) -> Option<usize> { \
       let mut i = known.len(); \
       while i > 0 { i = i - 1; let o = *known.at(i); \
         if o.v == m.v { return Some(i); } } None } \
     fn main() -> i32 { \
       let a = Poly { v: 10, w: 1 }; \
       let b = Poly { v: 20, w: 2 }; \
       let c = Poly { v: 12, w: 3 }; \
       let mut crossing: Vec<&Poly> = Vec::new(); \
       crossing.push(&a); crossing.push(&b); \
       let mut caps: Vec<&Poly> = Vec::new(); \
       if face(&crossing, &mut caps) != 30 { return 1; } \
       if caps.len() != 2 || caps[1].w != 2 { return 2; } \
       match twin(&caps, &c) { Some(_) => return 3, None => {} } \
       match twin(&caps, &b) { \
         Some(i) => if i != 1 { return 4; }, None => return 5 } \
       let all = crossing.clone(); \
       if all.len() != 2 || all[0].v != 10 { return 6; } \
       if crossing == caps { } else { return 7; } \
       let r = crossing.remove(0); \
       if r.v != 10 || crossing[0].v != 20 { return 8; } 42 }"
    42;
  expect_run "slabob r9n slice array of refs holder exit42"
    "@rattle_compat; \
     struct Mesh { v: i32, faces: Vec<i32> } \
     impl Mesh { fn score(&self) -> i32 { \
       self.v + self.faces.len() as i32 } } \
     struct Holder { items: Vec<&Mesh> } \
     fn take_slice(parts: &[&Mesh]) -> i32 { \
       let mut s = 0; \
       for m in parts { s += m.score(); } s } \
     fn main() -> i32 { \
       let mut a = Mesh { v: 10, faces: Vec::new() }; \
       a.faces.push(1); a.faces.push(2); \
       let b = Mesh { v: 20, faces: Vec::new() }; \
       let mut all: Vec<&Mesh> = Vec::new(); \
       all.push(&a); all.push(&b); \
       if take_slice(&all) != 32 { return 1; } \
       if take_slice(&[&a]) != 12 { return 2; } \
       let h = Holder { items: all.clone() }; \
       if h.items.len() != 2 || h.items[1].v != 20 { return 3; } \
       if all.iter().all(|m| m.v > 0) { } else { return 4; } \
       match all.iter().position(|m| m.v == 20) { \
         Some(i) => if i != 1 { return 5; }, None => return 6 } \
       match all.first() { \
         Some(m) => if m.v != 10 { return 7; }, None => return 8 } \
       match all.get(1) { \
         Some(m) => if m.v != 20 { return 9; }, None => return 10 } \
       let lit: Vec<&Mesh> = vec![&a, &b]; \
       if lit.len() != 2 || lit[0].v != 10 { return 11; } \
       all.clear(); \
       if !all.is_empty() { return 12; } \
       all.push(&b); all.insert(0, &a); \
       if all.len() != 2 || all[0].v != 10 { return 13; } 42 }"
    42;
  expect_run "slabob r9n vec ref collect return nested exit42"
    "@rattle_compat; struct Mesh { v: i32 } \
     fn collect_refs(src: &Vec<Mesh>) -> Vec<&Mesh> { \
       let mut out: Vec<&Mesh> = Vec::new(); \
       for m in src { out.push(m); } out } \
     fn main() -> i32 { \
       let mut src: Vec<Mesh> = Vec::new(); \
       src.push(Mesh { v: 10 }); src.push(Mesh { v: 20 }); \
       let (mut known, mut reports): (Vec<&Mesh>, Vec<i32>) = \
         (Vec::new(), Vec::new()); \
       for m in &src { known.push(m); reports.push(m.v); } \
       if known.len() != 2 || known[0].v != 10 || reports[1] != 20 \
         { return 1; } \
       let all = collect_refs(&src); \
       if all[0].v + all[1].v != 30 { return 2; } \
       let a = Mesh { v: 12 }; \
       known[0] = &a; \
       if known[0].v != 12 { return 3; } \
       let ra = &a; \
       if known.contains(&ra) { } else { return 4; } \
       let mut nested: Vec<Vec<&Mesh>> = Vec::new(); \
       nested.push(all.clone()); \
       if nested[0][1].v != 20 { return 6; } \
       let mut grouped: Vec<(&str, usize)> = Vec::new(); \
       grouped.push((\"aa\", 3)); grouped.push((\"bb\", 4)); \
       let mut s = 0; \
       for (g, n) in &grouped { s += g.len() + n; } \
       if s != 11 { return 7; } \
       let mut sum = 0; \
       for m in known { sum += m.v; } \
       if sum != 32 { return 8; } 42 }"
    42;
  expect_sla_error "slabob r9n vec ref value push loud"
    "@rattle_compat; struct Mesh { v: i32 } \
     fn main() -> i32 { \
       let a = Mesh { v: 10 }; \
       let mut all: Vec<&Mesh> = Vec::new(); \
       all.push(a); all[0].v }"
    "push argument has type Mesh, expected &Mesh";
  (* slabob r9q Vec<Box<T>>/Vec<RefCell<T>> owned-element
     container (bob Vec<BoxMesh> csg.rt:3096/3122,
     lang.rt:4138, read.rt:709): ptr slots, container drops
     pointee, copies clone the block, grow/shift/reverse
     word-move, pop/remove transfer ownership out. *)
  expect_run "slabob r9q vec box union_all tools model exit42"
    "@rattle_compat; \
     struct Mesh { v: i32, faces: Vec<i32> } \
     impl Mesh { fn bbox(&self) -> i32 { self.v } \
       fn take(&mut self, o: &mut Mesh) { self.v += o.v; } } \
     type BoxMesh = Box<Mesh>; \
     fn all_apart(parts: &Vec<BoxMesh>) -> bool { \
       for p in parts { \
         if p.bbox() <= 0 { return false; } \
         if !p.faces.is_empty() { return false; } } true } \
     fn union_all(mut parts: Vec<BoxMesh>) -> BoxMesh { \
       if parts.is_empty() { \
         return Box::new(Mesh { v: 0, faces: Vec::new() }); } \
       if parts.len() > 2 && all_apart(&parts) { \
         let mut all = Box::new(Mesh { v: 0, faces: Vec::new() }); \
         std::mem::swap(&mut all, parts.at_mut(0)); \
         for p in parts.iter_mut().skip(1) { all.take(p); } \
         return all; } \
       while parts.len() > 1 { \
         let mut next = Vec::new(); \
         parts.reverse(); \
         while let Some(a) = parts.pop() { \
           next.push(match parts.pop() { \
             Some(b) => Box::new(Mesh { v: a.v + b.v, \
               faces: Vec::new() }), \
             None => a }); } \
         parts = next; } \
       parts.pop().unwrap() } \
     struct Model { meshes: Vec<BoxMesh> } \
     fn tools() -> Result<Vec<BoxMesh>, i32> { \
       let mut o = Vec::new(); \
       o.push(Box::new(Mesh { v: 20, faces: Vec::new() })); \
       o.push(Box::new(Mesh { v: 22, faces: Vec::new() })); \
       Ok(o) } \
     fn main() -> i32 { \
       let a = union_all(tools().unwrap()); \
       if a.v != 42 { return 1; } \
       let mut m = Model { meshes: Vec::new() }; \
       m.meshes.push(Box::new(Mesh { v: 10, faces: Vec::new() })); \
       m.meshes.push(Box::new(Mesh { v: 32, faces: Vec::new() })); \
       if let Some(last) = m.meshes.last_mut() { last.v += 0; } \
       m.meshes.at(0).v + m.meshes.at(1).v }"
    42;
  expect_run "slabob r9q vec box clone clear insert retain exit42"
    "@rattle_compat; \
     struct Mesh { v: i32, faces: Vec<i32> } \
     fn mk(v: i32) -> Box<Mesh> { \
       let mut f: Vec<i32> = Vec::new(); f.push(v); \
       Box::new(Mesh { v: v, faces: f }) } \
     fn main() -> i32 { \
       let mut a: Vec<Box<Mesh>> = Vec::new(); \
       for i in 0..20 { a.push(mk(i)); } \
       if a.len() != 20 || a[19].v != 19 { return 1; } \
       let b = a.clone(); \
       a[0].v = 100; \
       if b[0].v != 0 { return 2; } \
       let mut c = b; \
       c.clear(); \
       if !c.is_empty() { return 3; } \
       c.push(mk(5)); c.push(mk(6)); c.push(mk(7)); \
       c.truncate(2); \
       if c.len() != 2 || c[1].v != 6 { return 4; } \
       c.insert(1, mk(50)); \
       if c.len() != 3 || c[1].v != 50 || c[2].v != 6 { return 5; } \
       let r = c.remove(1); \
       if r.v != 50 || c[1].v != 6 { return 6; } \
       c.push(mk(8)); c.push(mk(9)); \
       c.retain(|m| m.v % 2 == 1); \
       if c.len() != 2 || c[0].v != 5 || c[1].v != 9 { return 7; } \
       let probe = mk(5); \
       if !c.contains(&probe) { return 8; } \
       let mut d: Vec<Box<Mesh>> = Vec::new(); \
       d.push(mk(5)); d.push(mk(9)); \
       if c != d { return 9; } \
       match c.first() { \
         Some(m) => if m.v != 5 { return 10; }, None => return 11 } \
       match c.get(1) { \
         Some(m) => if m.v != 9 { return 12; }, None => return 13 } \
       let mut s = 0; \
       for (i, m) in c.iter().enumerate() { s += m.v + i; } \
       if s != 15 { return 14; } \
       if !c.iter().any(|m| m.v == 9) { return 15; } \
       let lit: Vec<Box<Mesh>> = vec![mk(20), mk(22)]; \
       if lit[0].v + lit[1].v != 42 { return 16; } \
       let mut nested: Vec<Vec<Box<Mesh>>> = Vec::new(); \
       nested.push(d.clone()); \
       if nested[0][1].v != 9 { return 17; } \
       let step: (i32, Vec<Box<Mesh>>, usize) = (1, d.clone(), 3); \
       if step.1[0].v != 5 { return 18; } \
       let mut cells: Vec<RefCell<i32>> = Vec::new(); \
       cells.push(RefCell::new(20)); \
       cells.push(RefCell::new(22)); \
       if *cells[0].borrow() + *cells[1].borrow() != 42 \
         { return 19; } \
       let cells2 = cells.clone(); \
       *cells[0].borrow_mut() = 99; \
       if *cells2[0].borrow() != 20 { return 20; } \
       42 }"
    42;
  expect_run "slabob r9q vec box assign slice swap stress exit42"
    "@rattle_compat; \
     struct Mesh { v: i32 } \
     fn mk(v: i32) -> Box<Mesh> { Box::new(Mesh { v: v }) } \
     struct Holder { item: Box<Mesh> } \
     fn take_slice(parts: &[Box<Mesh>]) -> i32 { \
       let mut s = 0; \
       for m in parts { s += m.v; } s + parts[0].v } \
     fn main() -> i32 { \
       let mut a: Vec<Box<Mesh>> = Vec::new(); \
       a.push(mk(1)); a.push(mk(2)); a.push(mk(3)); \
       a[0] = mk(10); \
       if a[0].v != 10 { return 1; } \
       let h = Holder { item: mk(7) }; \
       a.push(h.item); \
       if a[3].v != 7 || h.item.v != 7 { return 2; } \
       a.push(a[1]); \
       if a[4].v != 2 { return 3; } \
       a[1].v = 20; \
       if a[4].v != 2 { return 4; } \
       if take_slice(&a) != 52 { return 5; } \
       let mut s = 0; \
       for m in a { s += m.v; } \
       if s != 42 { return 6; } \
       let mut b: Vec<Box<Mesh>> = vec![mk(30), mk(12)]; \
       b.swap(0, 1); \
       if b[0].v != 12 { return 7; } \
       let r = b.swap_remove(0); \
       if r.v != 12 || b.len() != 1 || b[0].v != 30 { return 8; } \
       let mut total = 0; \
       for round in 0..100 { \
         let mut v: Vec<Box<Mesh>> = Vec::new(); \
         for i in 0..30 { v.push(mk(i)); } \
         v[0] = mk(99); \
         let w = v.clone(); \
         total += w[0].v; \
         v.clear(); \
         v.push(mk(1)); \
         total += v.pop().unwrap().v; } \
       if total != 10000 { return 9; } \
       42 }"
    42;
  (* slabob r9r: Vec<[T; N]> fixed-array elements.  The
     declaration already rewrote to a numeric-field element
     struct; mono-inferred containers (vec!/filled/collect)
     now normalize to the same element type, and standalone
     arrays convert to/from that layout at value positions. *)
  expect_run "slabob r9r vec array vec macro infer exit42"
    "@rattle_compat; fn main() -> i32 { \
       let v = vec![[1u32, 2, 3], [4, 5, 6]]; \
       if v[1][2] == 6 { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r vec array filled generic exit42"
    "@rattle_compat; fn filled<T>(n: usize, v: T) -> Vec<T> { \
       let mut out = Vec::new(); \
       for i in 0..n { out.push(v); } out } \
     fn main() -> i32 { \
       let mut v = filled(3, [9u32, 8, 7, 6]); \
       v[1][0] = 42; \
       if v[1][0] == 42 && v[2][3] == 6 { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r vec array collect closure exit42"
    "@rattle_compat; fn main() -> i32 { \
       let v: Vec<[u32; 3]> = \
         (0..2).map(|i| [i as u32, 2, 3]).collect(); \
       if v[1][0] == 1 && v[1][2] == 3 { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r vec array push standalone readback exit42"
    "@rattle_compat; fn main() -> i32 { \
       let a: [u32; 3] = [40, 1, 1]; \
       let mut v: Vec<[u32; 3]> = Vec::new(); \
       v.push(a); \
       let b: [u32; 3] = v[0]; \
       if a[0] == 40 && b[0] + b[1] + b[2] == 42 { 42 } \
       else { 1 } }"
    42;
  expect_run "slabob r9r vec array insert contains eq exit42"
    "@rattle_compat; fn main() -> i32 { \
       let mut v: Vec<[u32; 3]> = vec![[1, 2, 3], [4, 5, 6]]; \
       v.insert(0, [7, 8, 9]); \
       let removed = v.remove(1); \
       if removed[0] == 1 && v.contains(&[4, 5, 6]) \
          && !v.contains(&[1, 2, 3]) && v[0] == [7, 8, 9] \
          && v[0] != [9, 9, 9] { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r vec array at map exit42"
    "@rattle_compat; fn main() -> i32 { \
       let v: Vec<[u32; 3]> = vec![[32, 2, 3]]; \
       let w = v.at(0).map(|x| x + 10); \
       if w[0] == 42 { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r vec array borrow param exit42"
    "@rattle_compat; fn apart(a: &[u32; 3], b: &[u32; 3]) -> u32 { \
       a[0] + b[1] } \
     fn main() -> i32 { \
       let v: Vec<[u32; 3]> = vec![[40, 2, 3]]; \
       if apart(v.at(0), v.at(0)) == 42 { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r vec array at mut borrow param exit42"
    "@rattle_compat; struct V { x: u32 } \
     fn get(s: &[V; 3]) -> u32 { s[0].x } \
     fn main() -> i32 { \
       let mut slope: Vec<[V; 3]> = \
         vec![[V { x: 42 }, V { x: 1 }, V { x: 2 }]]; \
       let c = slope.at_mut(0); \
       if get(c) == 42 { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r array repeat tuple bind once exit42"
    "@rattle_compat; struct V { x: u32 } struct R(f64); \
     fn main() -> i32 { \
       let from = V { x: 42 }; \
       let mut cs = [(0usize, from, R(1.0)); 8]; \
       if cs[0].1.x == 42 { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r aggregate closure param result exit42"
    "@rattle_compat; struct R(f64); \
     fn main() -> i32 { \
       let f = |d: R| R(d.0 + 1.0); \
       if f(R(41.0)).0 == 42.0 { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r u128 mask literal exit42"
    "@rattle_compat; fn f(x: u128) -> u64 { \
       ((x >> 64) & 0xffff_ffff_ffff_ffff) as u64 } \
     fn main() -> i32 { if f(42u128) == 0 { 42 } else { 1 } }"
    42;
  expect_run "slabob r9r unsigned zero comparison exit42"
    "@rattle_compat; fn main() -> i32 { \
       let x: u64 = 5; if x < 0 { 1 } else { 42 } }"
    42;
  expect_sla_error "slabob r9n vec mut ref store frozen"
    "@rattle_compat; fn main() -> i32 { \
       let x = 1; let v: Vec<&mut i32> = Vec::new(); \
       v.push(&mut x); return *v[0]; }"
    "Vec of references"



(* Zig-full z3: GrowVec/Bytes/collect std surface, std wrap
   verification, shader/SAB inventory.  Wrap核证 (2026-12-28):
   47 wrap families, 1258 sa_* symbols, modelled sai coverage
   1258/1258 with matching arity (Fd(i32) params counted
   once); modelled wrap .sla bodies land for growvec and
   encoding/toml+yaml (the only families whose sai surface
   was missing), other families resolve on disk or through
   their modelled sai directly.  SAB: sab build/workspace/
   disasm stay loud rc1 (no SAB emission/disasm/audit;
   SA text + .o + defcache are the equivalent surface, no
   interop).  Shader: checked only, native warning, BG
   JS/C/WASM loud reject (test_bg_cli covers the CLI side
   through the subset error). *)
let test_z3_std () =
  expect_run "z3 collect<Vec<T>> turbofish"
    "fn main() -> i64 { \
       let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       let out: Vec<i32> = v.iter().collect<Vec<i32>>(); \
       return (out[0] + out[1] * 10 + out[2] * 100) as i64; }"
    321;
  expect_run "z3 collect adaptor chain skip/take/rev"
    "fn main() -> i64 { \
       let v: Vec<u64> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); v.push(4); v.push(5); \
       let out: Vec<u64> = \
         v.iter().skip(1).take(3).rev().take(2).collect<Vec<u64>>(); \
       return (out[0] * 10 + out[1]) as i64; }"
    43;
  expect_run "z3 plain collect() native"
    "fn main() -> i64 { \
       let v: Vec<i32> = Vec::new(); \
       v.push(7); v.push(8); \
       let out = v.iter().collect(); \
       return (out[0] + out[1]) as i64; }"
    15;
  expect_run "z3 map then collect<Vec<T>>"
    "fn main() -> i64 { \
       let v: Vec<i32> = Vec::new(); \
       v.push(1); v.push(2); v.push(3); \
       let m: Vec<i64> = \
         v.iter().map(|x| (x as i64) * 10).collect<Vec<i64>>(); \
       return m[0] + m[2]; }"
    40;
  expect_run_stdout "z3 collect<String> over Vec<u8> packed"
    "fn main() -> i64 { \
       let b: Vec<u8> = Vec::new(); \
       b.push(104); b.push(105); b.push(33); \
       let s: String = b.iter().collect<String>(); \
       println(\"[{}]\", s); \
       return len(s); }"
    3 "[hi!]\n";
  expect_run_stdout "z3 rev collect<String>"
    "fn main() -> i64 { \
       let b: Vec<u8> = Vec::new(); \
       b.push(97); b.push(98); b.push(99); \
       let s: String = b.iter().rev().collect<String>(); \
       println(\"{}\", s); \
       return 0; }"
    0 "cba\n";
  expect_sla_error "z3 collect<Vec<U>> mismatch loud"
    "fn main() -> i64 { \
       let v: Vec<i32> = Vec::new(); v.push(1); \
       let out: Vec<i64> = v.iter().collect<Vec<i64>>(); \
       return out[0]; }"
    "is not modelled";
  expect_sla_error "z3 collect<HashMap> loud"
    "fn main() -> i64 { \
       let v: Vec<i32> = Vec::new(); v.push(1); \
       let out = v.iter().collect<HashMap<i32, i32>>(); \
       return 0; }"
    "is not in the sla subset";
  expect_run_stdout "z3 modelled Bytes surface"
    "@import \"sla_std/bytes.sla\" \
     fn main() -> i64 { \
       let s0 = \"hello\"; \
       let b = bytes_from_str(&s0); \
       let h = bytes_to_hex(&b); \
       println(\"{}\", bytes_to_str(&h)); \
       let s1 = \"aGk=\"; \
       let d = bytes_from_b64(&s1); \
       println(\"{}\", bytes_to_str(&d)); \
       let sl = bytes_slice(&b, 4, 0, -1); \
       println(\"{}\", bytes_to_str(&sl)); \
       return bytes_len(&b); }"
    5 "68656c6c6f\nhi\nolle\n";
  expect_run "z3 bytes_from_hex odd digits panic 9011 (128+51)"
    "@import \"sla_std/bytes.sla\" \
     fn main() -> i64 { \
       let s = \"abc\"; \
       let b = bytes_from_hex(&s); \
       return bytes_len(&b); }"
    179;
  expect_run "z3 modelled GrowVec wrap"
    "@import \"sla_std/wrap/growvec.sla\" \
     fn main() -> i64 { \
       let gv = sla_growvec_new(8, 16); \
       let gv2 = sla_growvec_push(^gv, 42, 8); \
       let gv3 = sla_growvec_push(^gv2, 43, 8); \
       let n = sla_growvec_len(&gv3); \
       let e = sla_growvec_is_empty(&gv3); \
       sla_growvec_free(^gv3); \
       return (n + e as u64) as i64; }"
    2;
  expect_run "z3 growvec sai direct plain handle"
    "@import \"sa_std/growvec.sai\" \
     fn main() -> i64 { \
       let gv = sa_growvec_new(8, 16); \
       let gv2 = sa_growvec_push(gv, 42, 8); \
       let n = sa_growvec_len(gv2); \
       sa_growvec_free(gv2); \
       return n as i64; }"
    1;
  (* gapfix-d: bare Bytes/GrowVec names (RattleDemos 52/58)
     register on the Vec carrier; the modelled import
     surfaces above keep their struct/free-function routes. *)
  expect_run "gapfix-d Bytes::from literal rattle"
    "@rattle_compat; \
     fn main() -> i32 { let b = Bytes::from(\"42\"); \
       if b.len() == 2 { 42 } else { 0 } }"
    42;
  expect_run "gapfix-d GrowVec::new push index rattle"
    "@rattle_compat; \
     fn main() -> i32 { let mut g = GrowVec::new(); \
       g.push(42); return g[0]; }"
    42;
  expect_run "gapfix-d Bytes/GrowVec native annotated"
    "fn main() -> i32 { \
       let b: Bytes = Bytes::from(\"hello\"); \
       let g: GrowVec<i32> = GrowVec::new(); \
       g.push(40); g.push(2); \
       let h = GrowVec::from([10, 20]); \
       let e = Bytes::new(); e.push(7); \
       let s = \"xy\"; let b2 = Bytes::from(s); \
       let v: Vec<u8> = Vec::new(); v.push(65); \
       let b3 = Bytes::from(v); \
       return (b.len() as i32) + g[0] + g[1] + h[1] - 20 \
         + (e[0] as i32) - 7 + (b2.len() as i32) - 2 \
         + (b3[0] as i32) - 65 - 5; }"
    42;
  expect_run "gapfix-d user Bytes struct wins"
    "struct Bytes { n: i32 } \
     impl Bytes { fn make() -> Bytes { \
       return Bytes { n: 42 }; } } \
     fn main() -> i32 { let b: Bytes = Bytes::make(); \
       return b.n; }"
    42;
  expect_sla_error "gapfix-d Bytes unknown assoc loud"
    "fn main() -> i32 { \
       let b = Bytes::frobnicate(\"x\"); return 0; }"
    "Bytes has no associated function";
  expect_sla_error "gapfix-d GrowVec unknown assoc loud"
    "fn main() -> i32 { \
       let g: GrowVec<i32> = GrowVec::frobnicate(); \
       return 0; }"
    "GrowVec has no associated function";
  expect_run "z3 modelled toml wrap"
    "@import \"sla_std/wrap/encoding/toml.sla\" \
     fn main() -> i64 { \
       let src = \"count = 42\\n\"; \
       let doc = sla_toml_parse(src as ptr, len(src) as u64); \
       let out: u64 = 0; \
       let path = \"count\"; \
       let r = sla_toml_get_i64(doc, path as ptr, \
                                len(path) as u64, &out); \
       let fr = sla_toml_free(^doc); \
       return (out + r as u64 + fr as u64) as i64; }"
    42;
  expect_run "z3 modelled yaml sai"
    "@import \"sa_std/encoding/yaml.sai\" \
     fn main() -> i64 { \
       let src = \"count: 42\\n\"; \
       let doc = sa_yaml_parse(src as ptr, len(src) as u64); \
       let out: u64 = 0; \
       let path = \"count\"; \
       let r = sa_yaml_get_i64(doc, path as ptr, \
                               len(path) as u64, &out); \
       return (out + r as u64) as i64; }"
    42


let () =
  match Array.to_list Sys.argv with
  | _ :: "--run-file" :: path :: _ -> run_file path
  | _ :: "--lex-file" :: path :: _ -> lex_file path
  | _ :: "--dump-sa" :: path :: _ -> dump_sa path
  | _ :: "--only-bq" :: _ ->
      (* subset run for the bq iterator group; full suite is GHA *)
      test_bq_demos ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!"
        !passed !failed 0;
      if !failed > 0 then exit 1
  | _ :: "--only-z3" :: _ ->
      (* subset run for zig-full z3; full suite is GHA *)
      test_z3_std ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!"
        !passed !failed 0;
      if !failed > 0 then exit 1
  | _ :: "--only-z1" :: _ ->
      (* subset run for the Z1 line; full suite is GHA *)
      test_z1 ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!"
        !passed !failed 0;
      if !failed > 0 then exit 1
  | _ :: "--only-bh" :: _ ->
      (* subset run for the BH sublanguage/shader line *)
      test_bh_sublang ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!"
        !passed !failed 0;
      if !failed > 0 then exit 1
  | _ :: "--only-z2" :: _ ->
      (* subset run for the Z2 zig-full line; full suite is GHA *)
      test_z2_zig_full ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!"
        !passed !failed 0;
      if !failed > 0 then exit 1
  | _ :: "--only-slabob" :: _ ->
      (* subset run for slabob rounds; the full suite is GHA *)
      test_slabob_rattle ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!"
        !passed !failed 0;
      if !failed > 0 then exit 1
  | _ :: "--only-face3" :: _ ->
      (* Focused existing ownership tests; full suite stays in GHA. *)
      test_face3_ownership ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!"
        !passed !failed 0;
      if !failed > 0 then exit 1
  | _ :: "--only-views" :: _ ->
      (* Existing borrow/view tests affected by return-origin summaries. *)
      test_unit21_s4b4 ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!"
        !passed !failed 0;
      if !failed > 0 then exit 1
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
      test_s4d ();
      test_ba_async ();
      test_be_async ();
      test_unit21_s4b4 ();
      test_cap_contract ();
      test_aw_lower_concat ();
      test_bb_macro ();
      test_bd_defer_borrow ();
      test_bm_demos ();
      test_bq_demos ();
      test_bc_rcarc_arena ();
      test_bf_rcarc_arena ();
      test_bl_mangling ();
      test_br_heap ();
      test_optchain ();
      test_bk_mono_grouping ();
      test_ay_sa_volume ();
      test_bg_cli ();
      test_bh_sublang ();
      test_face1_parser ();
      test_face5_macro_attr ();
      test_face3_ownership ();
      test_face6_stdlib ();
      test_face4_go_chan ();
      test_z2_zig_full ();
      test_slabob_rattle ();
      test_z3_std ();
      test_z1 ();
      Printf.printf "\n%d passed; %d failed; %d skipped\n%!" !passed !failed 0;
      if !failed > 0 then exit 1
