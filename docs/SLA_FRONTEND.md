# SLA frontend (ocaml-sci sla segment, muse 59527)

The SLA frontend compiles `.sla` source to SA text, which then goes
through the existing ocaml-sci Flattener + Referee.  It is the
ocaml-sci counterpart of the referee SLA compiler
(`layola13/sa_plugin_sla`, `src/lexer.zig` / `src/parser.zig` /
`src/ast.zig`), built in small verified units on branch
`xiaomao-sla`.  CB's `cb-ocaml-merge` tree (`ff8af4a`, RESULT-156)
was not on the ocaml-sci remote when unit 1 started, so unit 1 is
written against the referee sources directly; CB's emit work is to
be reconciled when that tree lands.

## Unit 1 (this commit)

Lexer (`lib/sla/sla_lexer.ml`): token-for-token mirror of the
referee lexer tag set, including numeric separators (`1_000`,
`0xFF_FF`), scientific notation folding (`1e5`, `1.5e-3`) with
malformed exponents left split for loud parser rejection, the
`??=`/`?.` longest-match rules, and the template-literal state
machine (nesting cap 8).  Spans carry byte offsets plus 1-based
line/column.

Parser (`lib/sla/sla_parser.ml`): `fn` declarations (optional
`pub`, `extern fn ...;`), `@import` records, `@test "name"()`
declarations; statements `let` (optional `: type`), assignment and
compound assignment, `return`, expression statements, blocks;
expressions: integer/bool/string/float literals, identifiers,
calls, unary `-`/`!`, binary arithmetic, comparisons, bitwise and
shift operators, short-circuit `&&`/`||`, and `if`/`else` (with
`else if`) as statement and expression.  Operator precedence is
Rust-like.  Everything outside this subset (structs, enums,
traits, generics, loops, borrow/move prefixes, field access,
indexing, destructuring, ...) is rejected with a named
"not in the sla unit 1 subset" error at the offending token.

Lowering (`lib/sla/sla_lower.ml`): integer (`i8`..`i64`,
`u8`..`u64`, `int`/`isize`/`usize` aliases) and `bool` functions
lower to plain SA text: one instruction per line, explicit labels,
`trunc` wraps for sub-64-bit widths so i32 overflow wraps and
signed comparisons see sign-extended values, short-circuit
logical operators, `panic(n)` to the SA panic instruction, and
`@test` declarations to SA `@test` functions.  Float/string
values, unresolved imports and calls to undefined functions are
loud errors.  A non-void function that may fall off its end is an
error, not an implicit `return 0`.

Verification: `test/test_sla.ml` checks lexer parity against the
referee lexer's own unit cases, end-to-end runs whose expected
values come from the referee corpus (`demos/basic` 02 arith,
03 max, 07 functions, including their `@test` bodies), width/wrap
edges, and loud-rejection cases.  Every lowered program in the
suite passes the ocaml-sci Referee before it runs.

## Unit 2 (this commit)

String literals, `println`, `str_eq` — scoped to what the referee
`demos/basic/01_hello` needs (muse 59933):

- String literals lower to `@const SLA_STR_n = utf8:"..."` blobs
  (deduplicated by content; escapes `\" \\ \n \t \r`, other control
  bytes as `\xNN`).  A string value is a literal or a let-bound
  literal, so its byte length is always compile-time known.
- `println(s)` is a name-special builtin (like `panic`): it lowers
  to the SA print surface `@extern sa_print_bytes(&msg: ptr,
  len: u64) -> void`, one call for a literal (content + `\n` in a
  single const), two calls for a let-bound variable.  Non-string
  arguments and wrong arity are loud errors.
- `str_eq(a, b)` is a name-special builtin (the referee lowering
  likewise intercepts `str_eq`): it lowers to a generated
  `@__sla_str_eq` SA helper that compares lengths, then bytes via
  `ptr_add`/`load ... as u8`.  `==` on strings stays rejected with
  a pointer to `str_eq`.
- Still loudly rejected: string concatenation, indexing, string
  parameters, string returns, strings in `if` expressions,
  format-style `println("{}", x)`.  `@import` lines remain records;
  the builtins are recognised by name, import resolution is a
  later unit.

Verification: `test/test_sla.ml` gains stdout-checked `println`
runs, `str_eq` equal/unequal/length/let-bound/empty cases, the
01_hello `@test` shape, and negative probes.  The referee
differential (16/16) flips `01_hello` from expected loud rejection
to a full pass (main exit 0, stdout `hello world`, `@test` ok) and
keeps the unit-1 02/03/07 stripped-println arm as the regression
arm, unchanged in caliber.

## Unit 3 (this commit)

Loops — `while`/`for` with `break`/`continue` (muse 60037):

- `while cond { ... }`: the condition is re-evaluated at the loop
  head each iteration.  `while let` patterns stay rejected.
- `for i in lo..hi { ... }`: integer range, `hi` exclusive, no
  step form (the referee grammar has none; `..=` and C-style
  three-part heads are loud errors, as is `for` over collections).
  Bounds are evaluated once before the loop; the counter lives in
  its own SA slot and the loop variable is bound as a
  per-iteration copy of the counter, matching the referee
  codegen — assigning to the loop variable inside the body does
  not steer iteration.  The loop variable shadows any outer
  binding of the same name and goes out of scope at the loop end.
- `break;` / `continue;` target the innermost enclosing loop
  (labels are unsupported in SLA itself).  Outside a loop they
  are loud errors.
- Loop-carried variables (assigned in the body, resolving to an
  outer binding) are pinned to a single SA slot before the loop
  head, so back edges and the condition observe current values;
  straight-line assignments keep the fresh-register form.
  Assignment to a string variable inside a loop is rejected
  (string values are compile-time literal bindings in this
  subset).
- Loops are conservatively may-fall-through for return analysis:
  a non-void function whose body ends in a loop still needs a
  `return` after it, even for `while true { return ...; }`.
- do-while stays loudly rejected (not named by muse for this
  unit).

Verification: `test/test_sla.ml` flips the unit-1 "reject while
loop" probe to a positive and adds loop execution cases (while
sum/zero-iteration, break/continue semantics, for sum/break/
continue/zero-range/negative-range, loop-variable copy and
shadowing semantics, nested and deep breaks, loop-carried reads
after the loop, body-`let` reset per iteration) plus negative
probes (break/continue outside a loop, do-while, `..=`, `for`
over a collection, `while let`, missing return after a loop,
string assignment in a loop, float range bounds).  The referee
differential extends the stripped-println arm to the loop demos
04/05/32/147/202/48/146/161 with their `@test` bodies verbatim.

## Next units (planned)

4. `@import` resolution against `.sai`/`.sal` contracts; format
   `println` and the wider `sa_std` print surface.
5. Structs/enums and field access; arrays/`Vec` surface.
6. Float arithmetic; casts (`as`).
7. Reconcile with CB's `cb-ocaml-merge` emit work once it lands.
