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

## Next units (planned)

2. Loops (`while`, `for .. in` over ranges) with `break`/`continue`.
3. Strings as values (`sa_std` print path) and `@import`
   resolution against `.sai`/`.sal` contracts.
4. Structs/enums and field access; arrays/`Vec` surface.
5. Float arithmetic; casts (`as`).
6. Reconcile with CB's `cb-ocaml-merge` emit work once it lands.
